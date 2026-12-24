---
description: "MQTTデータを外部システムに移動するか、外部のレコードをEMQXに取り込むことができます。以下から方向性とシステムを選択し、宛先側の検証ステップを含むタスクに従ってください。"
---

# データ統合

MQTTデータを外部システムに移動するか、外部のレコードをEMQXに取り込むことができます。以下から方向性とシステムを選択し、宛先側の検証ステップを含むタスクに従ってください。

![MQTTデバイスをEMQX経由でHTTPサービス、PostgreSQL、Kafka、時系列データベースに接続するデータ統合アーキテクチャの例](./assets/data-integration-arch.png)

デプロイメントで明示的に`EMQX_FEATURES`を設定している場合は、`data_integration`が有効になっていることを確認してください。これにより依存する`schema_registry`も自動的に有効になります。デフォルトの`FULL`プリセットでは追加設定は不要です。[Feature Gates](../../get-started/deploy/feature-gates.md)を参照してください。

## データ統合の仕組み

EMQXはルールを使ってデータを処理し、Sinkで外部システムへデータを送信し、Sourceで外部システムからデータを受信します。ルールはMQTTメッセージ、ブローカーイベント、またはSourceからの入力を選択し、そのデータをフィルターや変換した上で、1つ以上の設定されたアクションに結果を渡します。

送信データの場合、Sinkはルールの結果を外部システムに送ります。受信データの場合、Sourceは外部メッセージをルールに供給し、それをMQTTクライアントに再パブリッシュしたり、別のシステムに送信したりできます。

ConnectorはSinkやSourceが使用する接続および認証設定を提供します。Connectorは互換性のある複数のSinkやSourceで共有可能ですが、Connectorを作成しただけではデータ転送は開始されません。RepublishやConsole Outputなどの組み込みアクションはConnectorを必要としません。

詳細は[EMQXルールの仕組み](rules.md)および[Connectorの管理](connector.md)を参照してください。

## タスクから始める

最初の統合として、[HTTPエンドポイントへのメッセージ送信](data-bridge-webhook.md)を試してください。ペイロードを投稿するルールを作成し、受信リクエストを確認して配信を検証します。

[HTTPラボの準備](data-bridge-webhook.md#before-you-begin)では、使い捨てのEMQXコンテナとネットワークを作成し、他のローカルチュートリアルでも再利用可能です。クイックスタートから来た場合は、以前のブローカーと認証設定を保持しつつローカルポートを解放する方法が説明されています。選択したチュートリアルに必要なセットアップのみを完了してください。

双方向の統合を試すには、[Kafkaへの送信](data-bridge-kafka.md)と[Kafkaからの受信](data-bridge-kafka-receive.md)をお試しください。以下の表にある任意のシステムを選択できます。タスクは順番に完了する必要はありません。

## 統合の選択

**送信**はEMQXから外部システムへデータを転送します。**受信**は外部システムからEMQXにデータを取り込みます。受信データをMQTTクライアントに配信するには、ルールにRepublishアクションを追加してください。

ダッシュ（—）はその項目に受信タスクがないことを示しており、すべての統合方法における保証ではありません。

各タスクには要件やバージョン依存の設定が記載されています。資格情報、バッファサイズ、デプロイメントオプションを選択する前に、リンク先のガイドを参照してください。

| システム | カテゴリ | EMQXから送信 | EMQXへ受信 |
| --- | --- | --- | --- |
| AlloyDB | リレーショナルデータベース | [送信](alloydb.md) | — |
| Amazon Timestream for InfluxDB | 時系列データベース | [送信](timestream-for-influxdb.md) | — |
| Apache Doris | 分析およびデータウェアハウス | [送信](apache-doris.md) | — |
| Apache IoTDB | 時系列データベース | [送信](data-bridge-iotdb.md) | — |
| Apache Kafka | ストリームおよびメッセージング | [送信](data-bridge-kafka.md) | [受信](data-bridge-kafka-receive.md) |
| Apache Pulsar | ストリームおよびメッセージング | [送信](data-bridge-pulsar.md) | — |
| AWS Kinesis | ストリームおよびメッセージング | [送信](data-bridge-kinesis.md) | — |
| AWS Redshift | リレーショナルデータベース | [送信](redshift.md) | — |
| AWS S3 | ファイルおよびオブジェクトストレージ | [送信](s3.md) | — |
| AWS S3 Tables | ファイルおよびオブジェクトストレージ | [送信](s3-tables.md) | — |
| AVEVA PI System | HTTPおよびWebhook | [PI Web API経由で送信](aveva-pi-system.md) または [PI Connector for MQTTでサブスクライブ](../connect-emqx/aveva-pi-system.md) | — |
| Azure Blob Storage | ファイルおよびオブジェクトストレージ | [送信](azure-blob-storage.md) | — |
| Azure Event Grid | ストリームおよびメッセージング | [送信](azure-event-grid.md) | [受信](azure-event-grid-receive.md) |
| Azure Event Hubs | ストリームおよびメッセージング | [送信](data-bridge-azure-event-hub.md) | — |
| BigQuery | 分析およびデータウェアハウス | [送信](bigquery.md) | — |
| Bigtable | NoSQLおよび検索 | [送信](bigtable.md) | — |
| Cassandra | NoSQLおよび検索 | [送信](data-bridge-cassa.md) | — |
| ClickHouse | 分析およびデータウェアハウス | [送信](data-bridge-clickhouse.md) | — |
| CockroachDB | リレーショナルデータベース | [送信](cockroachdb.md) | — |
| Confluent | ストリームおよびメッセージング | [送信](confluent-sink.md) | — |
| Couchbase | NoSQLおよび検索 | [送信](data-bridge-couchbase.md) | — |
| Databricks | 分析およびデータウェアハウス | [送信](databricks.md) | — |
| Datalayers | 時系列データベース | [送信](data-bridge-datalayers.md) | — |
| Disk Log | ファイルおよびオブジェクトストレージ | [送信](disk-log.md) | — |
| DynamoDB | NoSQLおよび検索 | [送信](data-bridge-dynamo.md) | — |
| Elasticsearch | NoSQLおよび検索 | [送信](elasticsearch.md) | — |
| EMQX Tables | NoSQLおよび検索 | [送信](emqx-tables.md) | — |
| Google Cloud Pub/Sub | ストリームおよびメッセージング | [送信](data-bridge-gcp-pubsub.md) | [受信](data-bridge-gcp-pubsub-receive.md) |
| GreptimeDB | 時系列データベース | [送信](data-bridge-greptimedb.md) | — |
| HTTP endpoint | HTTPおよびWebhook | [送信](data-bridge-webhook.md) | — |
| InfluxDB | 時系列データベース | [送信](data-bridge-influxdb.md) | — |
| Lindorm | リレーショナルデータベース | [送信](lindorm.md) | — |
| Microsoft SQL Server | リレーショナルデータベース | [送信](data-bridge-sqlserver.md) | — |
| MongoDB | NoSQLおよび検索 | [送信](data-bridge-mongodb.md) | — |
| MQTT | ストリームおよびメッセージング | [送信](data-bridge-mqtt.md) | [受信](data-bridge-mqtt-receive.md) |
| MySQL | リレーショナルデータベース | [送信](data-bridge-mysql.md) | — |
| OpenTSDB | 時系列データベース | [送信](data-bridge-opents.md) | — |
| Oracle Database | リレーショナルデータベース | [送信](data-bridge-oracle.md) | — |
| PostgreSQL | リレーショナルデータベース | [送信](data-bridge-pgsql.md) | — |
| QuasarDB | 時系列データベース | [送信](quasardb.md) | — |
| RabbitMQ | ストリームおよびメッセージング | [送信](data-bridge-rabbitmq.md) | [受信](data-bridge-rabbitmq-receive.md) |
| Redis | NoSQLおよび検索 | [送信](data-bridge-redis.md) | — |
| RocketMQ | ストリームおよびメッセージング | [送信](data-bridge-rocketmq.md) | — |
| Snowflake | 分析およびデータウェアハウス | [送信](snowflake.md) | — |
| SysKeeper | ストリームおよびメッセージング | [送信](syskeeper.md) | — |
| Tablestore | NoSQLおよび検索 | [送信](tablestore.md) | — |
| TDengine | 時系列データベース | [送信](data-bridge-tdengine.md) | — |
| TimescaleDB | 時系列データベース | [送信](data-bridge-timescale.md) | — |
| Webhook | HTTPおよびWebhook | [Webhookの設定](webhook.md) | — |

## データ処理の設定

メッセージの処理方法や統合管理のニーズに応じて、以下のタスクから選択してください。

| ニーズ | 開始はこちら |
| --- | --- |
| トピックやイベントの選択、レコードのフィルター、フィールドの再構成 | [ルールの作成](rule-get-started.md) |
| ペイロードのエンコード・デコード、JSONのスキーマ検証 | [スキーマレジストリ](schema-registry.md) |
| 無効なメッセージの拒否 | [メッセージスキーマの検証](schema-validation.md) |
| ルーティング前のメッセージフィールド変更 | [メッセージ変換](message-transformation.md) |
| 共有接続設定の作成またはトラブルシューティング | [Connectorの管理](connector.md) |
| ビジュアルでフローを構築 | [Flowデザイナーでのデータフロー作成](../flow-designer/introduction.md) |

ダッシュボードの**Integration**メニューでは、HTTPのショートカットに**Webhooks**、ビジュアルフローに**Flow Designer**、SQLとアクション管理に**Rules**、共有接続設定に**Connectors**を使用します。検証、変換、コーデックは[Smart Data Hub](smart-data-hub.md)で設定可能です。

## 本番環境前の確認

[アック境界、バッファリング、有効期限、リトライ、メトリクス](delivery.md)を確認してください。宛先の結果と代表的な障害をテストし、Connectedバッジだけで配信が保証されるわけではないことに注意してください。認証、TLS、順序付け、バッチ処理、サービスバージョン制限については、Connector固有のガイドを参照してください。

## リファレンス

- [ルールSQL構文](rule-sql-syntax.md)
- [データソースとイベントフィールド](rule-sql-events-and-fields.md)
- [組み込みSQL関数](rule-sql-builtin-functions.md)
- [ルールエンジンの動作](rules.md)
- [配信と障害時の動作](delivery.md)
