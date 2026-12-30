---
description: "MQTT データを外部システムに送信したり、外部のレコードを EMQX に取り込んだりします。以下から方向とシステムを選択し、送信先での確認手順を含むタスクを実行します。"
---

# データ統合

MQTT データを外部システムに送信したり、外部のレコードを EMQX に取り込んだりします。以下から方向とシステムを選択し、送信先での確認手順を含むタスクを実行します。

![EMQX を介して MQTT デバイスを HTTP サービス、PostgreSQL、Kafka、時系列データベースに接続するデータ統合アーキテクチャの例](./assets/data-integration-arch.png)

デプロイメントで `EMQX_FEATURES` を明示的に設定している場合は、`data_integration` が有効であることを確認してください。依存する `schema_registry` は自動的に有効になります。デフォルトの `FULL` プリセットでは追加設定は不要です。[機能ゲート](../../get-started/deploy/feature-gates.md)を参照してください。

<a id="how-data-integration-works"></a>

## データ統合の仕組み

EMQX はルールでデータを処理し、Sink で外部システムにデータを送信し、Source で外部システムからデータを受信します。ルールは MQTT メッセージ、ブローカーイベント、Source から入力を選択し、データをフィルタリングまたは変換して、設定された 1 つ以上のアクションに結果を渡します。

データの送信時、Sink はルールの結果を外部システムに送信します。データの受信時、Source は外部メッセージをルールに渡し、ルールは MQTT クライアントに再パブリッシュしたり、別のシステムに送信したりできます。

コネクターは Sink と Source が使用する接続設定と認証設定を提供します。互換性のある Sink や Source がコネクターを共有できます。データ転送を開始するには Sink または Source の設定も必要です。再パブリッシュやコンソール出力などの組み込みアクションにはコネクターは不要です。

詳細は [EMQX のルールの仕組み](rules.md)と[コネクターの管理](connector.md)を参照してください。

<a id="start-with-a-task"></a>

## 最初のタスク

初めてデータ統合を使用する場合は、[HTTP エンドポイントへのメッセージ送信](data-bridge-webhook.md)を試してください。ペイロードを POST するルールを作成し、受信したリクエストを確認して配信を検証します。

HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)では、他のローカルチュートリアルでも再利用できる一時的な EMQX コンテナと Docker ネットワークを作成します。クイックスタートを実施した場合は、以前のブローカーと認証設定を保持しながらローカルポートを解放する方法も説明しています。選択したチュートリアルに必要な準備のみを行ってください。

双方向の連携を確認するには、[Kafka への送信](data-bridge-kafka.md)と[Kafka からの受信](data-bridge-kafka-receive.md)を試します。以下の表から任意のシステムを選択することもできます。タスクは順番に実施する必要はありません。

<a id="choose-an-integration"></a>

## データ統合を選択する

**送信**は EMQX から外部システムへデータを転送します。**受信**は外部システムから EMQX にデータを取り込みます。受信したデータを MQTT クライアントに配信するには、ルールに再パブリッシュアクションを追加します。

「—」はこのセクションに該当項目の受信タスクがないことを示します。利用できる統合方法全体を示すものではありません。

各タスクには要件とバージョンに依存する設定が記載されています。認証情報、バッファサイズ、デプロイメントオプションを選択する前に、リンク先のガイドを参照してください。

| システム | カテゴリ | EMQX から送信 | EMQX で受信 |
| --- | --- | --- | --- |
| AlloyDB | リレーショナルデータベース | [送信](alloydb.md) | — |
| Amazon Timestream for InfluxDB | 時系列データベース | [送信](timestream-for-influxdb.md) | — |
| Apache Doris | 分析・データウェアハウス | [送信](apache-doris.md) | — |
| Apache IoTDB | 時系列データベース | [送信](data-bridge-iotdb.md) | — |
| Apache Kafka | ストリーム・メッセージング | [送信](data-bridge-kafka.md) | [受信](data-bridge-kafka-receive.md) |
| Apache Pulsar | ストリーム・メッセージング | [送信](data-bridge-pulsar.md) | — |
| AWS Kinesis | ストリーム・メッセージング | [送信](data-bridge-kinesis.md) | — |
| AWS Redshift | リレーショナルデータベース | [送信](redshift.md) | — |
| AWS S3 | ファイル・オブジェクトストレージ | [送信](s3.md) | — |
| AWS S3 Tables | ファイル・オブジェクトストレージ | [送信](s3-tables.md) | — |
| AVEVA PI System | HTTP・Webhook | [PI Web API 経由で送信](aveva-pi-system.md) または [PI Connector for MQTT でサブスクライブ](../connect-emqx/aveva-pi-system.md) | — |
| Azure Blob Storage | ファイル・オブジェクトストレージ | [送信](azure-blob-storage.md) | — |
| Azure Event Grid | ストリーム・メッセージング | [送信](azure-event-grid.md) | [受信](azure-event-grid-receive.md) |
| Azure Event Hubs | ストリーム・メッセージング | [送信](data-bridge-azure-event-hub.md) | — |
| BigQuery | 分析・データウェアハウス | [送信](bigquery.md) | — |
| Bigtable | NoSQL・検索 | [送信](bigtable.md) | — |
| Cassandra | NoSQL・検索 | [送信](data-bridge-cassa.md) | — |
| ClickHouse | 分析・データウェアハウス | [送信](data-bridge-clickhouse.md) | — |
| CockroachDB | リレーショナルデータベース | [送信](cockroachdb.md) | — |
| Confluent | ストリーム・メッセージング | [送信](confluent-sink.md) | — |
| Couchbase | NoSQL・検索 | [送信](data-bridge-couchbase.md) | — |
| 達夢 | リレーショナルデータベース | [送信](data-bridge-dameng.md) | — |
| Databricks | 分析・データウェアハウス | [送信](databricks.md) | — |
| Datalayers | 時系列データベース | [送信](data-bridge-datalayers.md) | — |
| Disk Log | ファイル・オブジェクトストレージ | [送信](disk-log.md) | — |
| DynamoDB | NoSQL・検索 | [送信](data-bridge-dynamo.md) | — |
| Elasticsearch | NoSQL・検索 | [送信](elasticsearch.md) | — |
| EMQX Tables | NoSQL・検索 | [送信](emqx-tables.md) | — |
| Google Cloud Pub/Sub | ストリーム・メッセージング | [送信](data-bridge-gcp-pubsub.md) | [受信](data-bridge-gcp-pubsub-receive.md) |
| GreptimeDB | 時系列データベース | [送信](data-bridge-greptimedb.md) | — |
| HTTP エンドポイント | HTTP・Webhook | [送信](data-bridge-webhook.md) | — |
| InfluxDB | 時系列データベース | [送信](data-bridge-influxdb.md) | — |
| Lindorm | リレーショナルデータベース | [送信](lindorm.md) | — |
| Microsoft SQL Server | リレーショナルデータベース | [送信](data-bridge-sqlserver.md) | — |
| MongoDB | NoSQL・検索 | [送信](data-bridge-mongodb.md) | — |
| MQTT | ストリーム・メッセージング | [送信](data-bridge-mqtt.md) | [受信](data-bridge-mqtt-receive.md) |
| MySQL | リレーショナルデータベース | [送信](data-bridge-mysql.md) | — |
| OpenTSDB | 時系列データベース | [送信](data-bridge-opents.md) | — |
| Oracle Database | リレーショナルデータベース | [送信](data-bridge-oracle.md) | — |
| PostgreSQL | リレーショナルデータベース | [送信](data-bridge-pgsql.md) | — |
| QuasarDB | 時系列データベース | [送信](quasardb.md) | — |
| RabbitMQ | ストリーム・メッセージング | [送信](data-bridge-rabbitmq.md) | [受信](data-bridge-rabbitmq-receive.md) |
| Redis | NoSQL・検索 | [送信](data-bridge-redis.md) | — |
| RocketMQ | ストリーム・メッセージング | [送信](data-bridge-rocketmq.md) | — |
| Snowflake | 分析・データウェアハウス | [送信](snowflake.md) | — |
| SysKeeper | ストリーム・メッセージング | [送信](syskeeper.md) | — |
| Tablestore | NoSQL・検索 | [送信](tablestore.md) | — |
| TDengine | 時系列データベース | [送信](data-bridge-tdengine.md) | — |
| TimescaleDB | 時系列データベース | [送信](data-bridge-timescale.md) | — |
| Webhook | HTTP・Webhook | [Webhook の設定](webhook.md) | — |

<a id="configure-data-processing"></a>

## データ処理を設定する

メッセージの処理やデータ統合の管理方法に応じてタスクを選択します。

| 目的 | 参照先 |
| --- | --- |
| トピックやイベントを選択し、レコードをフィルタリングしたりフィールドを整形したりする | [ルールの作成](rule-get-started.md) |
| ペイロードをエンコードまたはデコードしたり、スキーマに対して JSON を検証したりする | [スキーマレジストリ](schema-registry.md) |
| 無効なメッセージを拒否する | [メッセージのスキーマ検証](schema-validation.md) |
| ルーティング前にメッセージのフィールドを変更する | [メッセージ変換](message-transformation.md) |
| 共有接続設定を作成したりトラブルシューティングしたりする | [コネクターの管理](connector.md) |
| データフローを視覚的に作成する | [データフローを視覚的に作成する](../flow-designer/introduction.md) |

ダッシュボードの **Integration** メニューでは、HTTP の簡易設定に **Webhooks**、視覚的なフローの作成に **Flow Designer**、SQL とアクションの管理に **Rules**、共有接続設定に **Connectors** を使用します。検証、変換、コーデックは [Smart Data Hub](smart-data-hub.md) で設定します。

<a id="before-production"></a>

## 本番環境で使用する前に

[確認応答の範囲、バッファリング、有効期限、再試行、メトリクス](delivery.md)を確認してください。送信先での結果と代表的な障害をテストします。Connected バッジだけでは配信を確認できません。認証、TLS、順序、バッチ処理、サービスバージョンの制限については、各コネクターのガイドを参照してください。

<a id="reference"></a>

## リファレンス

- [ルール SQL 構文](rule-sql-syntax.md)
- [データソースとイベントフィールド](rule-sql-events-and-fields.md)
- [組み込み SQL 関数](rule-sql-builtin-functions.md)
- [ルールエンジンの動作](rules.md)
- [配信と失敗時の動作](delivery.md)
