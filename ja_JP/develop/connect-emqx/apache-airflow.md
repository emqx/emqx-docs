# Apache Airflow を EMQX と連携する

Apache Airflow を使用して、EMQX がオブジェクトストレージまたはデータベースに書き込む MQTT データに対してバッチジョブを実行します。両方の例で、EMQX のルールと Sink が受信メッセージを保存し、その後 Airflow の DAG が保存済みデータを読み取ります。

<a id="before-you-begin"></a>

## 前提条件

- データ統合が有効な EMQX 環境と Airflow 3 環境を準備します。
- EMQX からストレージの送信先にアクセスでき、Airflow ワーカーからもアクセスできることを確認します。EMQX の書き込み側と Airflow の読み取り側には別々の認証情報を使用してください。
- DAG を解析または実行するすべての Airflow コンポーネントに、Airflow のバージョンと互換性のあるプロバイダーと依存関係をインストールします。S3 の例では `apache-airflow-providers-amazon`、`pandas`、`pyarrow` をインストールします。PostgreSQL の例では Common SQL プロバイダーに依存する `apache-airflow-providers-postgres` をインストールします。

<a id="read-mqtt-data-from-amazon-s3"></a>

## Amazon S3 から MQTT データを読み取る

ファイルベースのバッチ処理と分析には、この方法を使用します。

1. [MQTT データを Amazon S3 に送信する](../data-integration/s3.md)に従って S3 Sink を設定します。Parquet を使用する **Aggregated Upload** を選択し、ルールで選択したフィールドに Avro スキーマを一致させます。サンプルをパブリッシュし、EMQX がオブジェクトをアップロードするまで待ちます。
2. ID `emqx_telemetry_s3` の **Amazon Web Services** コネクションを作成し、テストオブジェクトに対する `s3:GetObject` 権限を付与します。アップロード完了前に DAG が開始される可能性がある場合は、対象バケットに対する `s3:ListBucket` 権限も付与してください。この権限がない場合、Amazon S3 は存在しないオブジェクトに対して `403` を返し、センサーが失敗することがあります。S3 互換ストレージの場合は、同じ Airflow コネクション内でエンドポイントと認証情報を設定します。
3. 以下の DAG を Airflow の DAG フォルダーに保存します。`BUCKET` と `OBJECT_KEY` を、アップロード済みファイルのバケットと完全なオブジェクトキーに設定します。キーにはバケット名と `s3://` プレフィックスを含めません。EMQX の集約アップロードでは、異なるキーを持つ複数のファイルが生成される場合があります。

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

DAG を手動でトリガーします。センサーが成功し、`inspect_parquet` タスクのログに想定した行数とオブジェクトキーが表示されることを確認します。この例ではファイル全体をメモリに読み込むため、小さなテストオブジェクトを使用してください。スケジュールされたバッチ処理では、対象期間のすべてのオブジェクトを検出し、処理済みのキーを追跡します。JSON Lines の場合は対応する JSON Lines リーダーを使用してください。

<a id="query-mqtt-data-in-postgresql"></a>

## PostgreSQL の MQTT データをクエリする

EMQX がすでにテレメトリをデータベースに書き込んでおり、Airflow で SQL 分析を実行する必要がある場合は、この方法を使用します。

1. [MQTT データを PostgreSQL に送信する](../data-integration/data-bridge-pgsql.md)に従って `mqtt_messages` を作成し、テストイベント `pg-001` を書き込みます。
2. ID `emqx_telemetry_postgres` の **Postgres** コネクションを作成します。Airflow からアクセス可能なホスト、ポート、データベースを設定し、そのアカウントに `mqtt_messages` の `SELECT` 権限を付与します。
3. 以下の DAG を Airflow の DAG フォルダーに保存します。別のテストイベントを使用した場合はイベント ID を変更してください。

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

DAG を手動でトリガーします。`pg-001` を温度 `21.5` で 1 回パブリッシュした場合は、タスクログに件数 1、平均温度と最大温度がそれぞれ `21.5` と表示されるはずです。

スケジュールされた集約処理では、DAG の実行ごとに明示的な時間範囲をクエリし、タスクが集計行を保存する場合は冪等な書き込みを使用します。[ClickHouse](../data-integration/data-bridge-clickhouse.md) や [TimescaleDB](../data-integration/data-bridge-timescale.md) を使用する場合は、クエリを調整して対応する Airflow オペレーターまたはフックがサポートするコネクション実装を使用してください。

<a id="other-integration-options"></a>

## その他の統合オプション

- **Kafka。** [Apache Kafka Sink](../data-integration/data-bridge-kafka.md) を使用して、DAG の実行ごとに範囲を限定したバッチをコンシュームします。再試行時に意図したレコードから処理を再開したり再生したりできるように、オフセット管理を設定してください。
- **運用レポート。** [EMQX REST API](../../guides/api.md) に対してスケジュールされたリクエストを実行し、ブローカーの統計情報やクライアント情報を取得します。Airflow の HTTP コネクションと必要な権限を付与した EMQX API キーを使用してください。
