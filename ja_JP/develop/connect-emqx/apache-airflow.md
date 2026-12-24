# EMQXでApache Airflowを使用する

Apache Airflowを使用して、EMQXがオブジェクトストレージやデータベースに書き込んだMQTTデータのバッチジョブを実行します。どちらの例でも、EMQXのルールとSinkが受信したメッセージを保存し、AirflowのDAGが保存されたデータを読み取ります。

## はじめに

- データ統合が有効なEMQXのデプロイメントとAirflow 3の環境を準備してください。
- EMQXがストレージ先にアクセスでき、Airflowのワーカーもアクセス可能であることを確認してください。EMQXの書き込み用とAirflowの読み取り用で別々の認証情報を使用してください。
- DAGを解析または実行するすべてのAirflowコンポーネントに、Airflowのバージョンに対応したプロバイダーと依存関係をインストールしてください。S3の例では、`apache-airflow-providers-amazon`、`pandas`、`pyarrow`をインストールします。PostgreSQLの場合は、Common SQLプロバイダーに依存する`apache-airflow-providers-postgres`をインストールします。

## Amazon S3からMQTTデータを読み取る

ファイルベースのバッチ処理や分析にこの方法を使用します。

1. [Send MQTT Data to Amazon S3](../data-integration/s3.md) に従ってS3 Sinkを設定します。Parquet形式の**Aggregated Upload**を使用し、Avroスキーマをルールで選択したフィールドに合わせてください。サンプルをパブリッシュし、EMQXがオブジェクトをアップロードするのを待ちます。
2. IDが`emqx_telemetry_s3`の**Amazon Web Services**接続を作成し、テストオブジェクトに対して`s3:GetObject`の権限を付与します。DAGがアップロード完了前に開始される可能性がある場合は、対象バケットに対して`s3:ListBucket`も付与してください。これがないと、Amazon S3は存在しないオブジェクトに対して`403`を返し、センサーが失敗することがあります。S3互換ストレージの場合は、同じAirflow接続でエンドポイントと認証情報を設定してください。
3. 以下のDAGをAirflowのDAGフォルダーに保存します。`BUCKET`と`OBJECT_KEY`をアップロードしたファイルのバケット名と完全なオブジェクトキーに設定してください。キーはバケット名と`s3://`プレフィックスを除いたものです。EMQXのAggregated Uploadは異なるキーの複数ファイルを生成することがあります。

```python
import logging
from io import BytesIO

import pandas as pd
import pendulum
from airflow.providers.amazon.aws.hooks.s3 import S3Hook
from airflow.providers.amazon.aws.sensors.s3 import S3KeySensor
from airflow.sdk import DAG, task

BUCKET = "your-bucket"
OBJECT_KEY = "replace-with-the-object-key-from-emqx.parquet"
AWS_CONN_ID = "emqx_telemetry_s3"

with DAG(
    dag_id="emqx_s3_telemetry",
    start_date=pendulum.datetime(2024, 1, 1, tz="UTC"),
    schedule=None,
    catchup=False,
):
    wait_for_object = S3KeySensor(
        task_id="wait_for_object",
        aws_conn_id=AWS_CONN_ID,
        bucket_name=BUCKET,
        bucket_key=OBJECT_KEY,
        timeout=300,
        poke_interval=15,
        mode="reschedule",
    )

    @task(do_xcom_push=False)
    def inspect_parquet():
        hook = S3Hook(aws_conn_id=AWS_CONN_ID)
        obj = hook.get_key(key=OBJECT_KEY, bucket_name=BUCKET)
        with obj.get()["Body"] as stream:
            data = pd.read_parquet(BytesIO(stream.read()), engine="pyarrow")
        logging.getLogger(__name__).info("Read %s rows from %s", len(data), OBJECT_KEY)

    wait_for_object >> inspect_parquet()
```

DAGを手動でトリガーします。センサーが成功し、`inspect_parquet`タスクのログに期待した行数とオブジェクトキーが表示されることを確認してください。この例はファイル全体をメモリに読み込むため、小さなテストオブジェクトを使用してください。スケジュールされたバッチの場合は、対象期間のすべてのオブジェクトを検出し、すでに処理済みのキーを追跡してください。JSON Linesの場合は対応するJSON Linesリーダーを使用してください。

## PostgreSQLでMQTTデータをクエリする

EMQXがすでにテレメトリをデータベースに書き込み、AirflowでSQL分析を実行する場合にこの方法を使用します。

1. [Send MQTT Data to PostgreSQL](../data-integration/data-bridge-pgsql.md) に従って`mqtt_messages`を作成し、テストイベント`pg-001`を書き込みます。
2. IDが`emqx_telemetry_postgres`の**Postgres**接続を作成します。Airflowがアクセス可能なホスト、ポート、データベースを設定し、アカウントに`mqtt_messages`への`SELECT`権限を付与します。
3. 以下のDAGをAirflowのDAGフォルダーに保存します。異なるテストイベントを使用した場合はイベントIDを変更してください。

```python
import pendulum
from airflow.providers.common.sql.operators.sql import SQLExecuteQueryOperator
from airflow.sdk import DAG

with DAG(
    dag_id="emqx_postgres_telemetry",
    start_date=pendulum.datetime(2024, 1, 1, tz="UTC"),
    schedule=None,
    catchup=False,
):
    SQLExecuteQueryOperator(
        task_id="summarize_telemetry",
        conn_id="emqx_telemetry_postgres",
        sql="""
            SELECT COUNT(*) AS reading_count,
                   AVG(temperature) AS avg_temperature,
                   MAX(temperature) AS max_temperature
            FROM mqtt_messages
            WHERE event_id = %(event_id)s AND temperature IS NOT NULL
        """,
        parameters={"event_id": "pg-001"},
        show_return_value_in_logs=True,
        do_xcom_push=True,
    )
```

DAGを手動でトリガーします。`pg-001`を温度`21.5`で1回パブリッシュしていれば、タスクログにカウント1、平均温度と最大温度が`21.5`と表示されるはずです。

スケジュールされた集計の場合は、各DAG実行で明示的な時間範囲をクエリし、タスクが集計結果を保存する場合は冪等な書き込みを使用してください。[ClickHouse](../data-integration/data-bridge-clickhouse.md)や[TimescaleDB](../data-integration/data-bridge-timescale.md)を使用する場合はクエリを適宜変更し、対応するAirflowオペレーターやフックがサポートする接続実装を使用してください。

## その他の統合オプション

- **Kafka.** [Apache Kafka Sink](../data-integration/data-bridge-kafka.md)を使用し、DAG実行ごとに境界のあるバッチを消費します。リトライ時に意図したレコードの再開や再生ができるようにオフセット管理を設定してください。
- **運用レポート.** [EMQX REST API](../../guides/api.md)を定期的に呼び出してブローカー統計やクライアント情報を取得します。AirflowのHTTP接続と必要な権限を持つEMQX APIキーを使用してください。
