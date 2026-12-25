---
description: "MQTTデータを外部システムに移動するか、外部のレコードをEMQXに取り込みます。以下から方向とシステムを選択し、宛先側の検証ステップを含むタスクに従ってください。"
---

# データ統合

MQTTデータを外部システムに移動するか、外部のレコードをEMQXに取り込みます。以下から方向とシステムを選択し、宛先側の検証ステップを含むタスクに従ってください。

![MQTTデバイスをEMQX経由でHTTPサービス、PostgreSQL、Kafka、時系列データベースに接続するデータ統合アーキテクチャの例](./assets/data-integration-arch.png)

デプロイメントで明示的に `EMQX_FEATURES` を設定している場合は、`data_integration` が有効になっていることを確認してください。これにより依存する `schema_registry` も自動的に有効になります。デフォルトの `FULL` プリセットでは追加設定は不要です。[Feature Gates](../../get-started/deploy/feature-gates.md) を参照してください。

## データ統合の仕組み

EMQXはルールを使ってデータを処理し、Sinkで外部システムにデータを送信し、Sourceで外部システムからデータを受信します。ルールはMQTTメッセージ、ブローカーイベント、またはSourceから入力を選択し、そのデータをフィルタリングまたは変換して、1つ以上の設定されたアクションに結果を渡します。

送信データの場合、Sinkがルールの結果を外部システムに送ります。受信データの場合、Sourceが外部メッセージをルールに供給し、MQTTクライアントに再パブリッシュしたり、別のシステムに送信したりできます。

コネクターはSinkやSourceで使用される接続および認証設定を提供します。コネクターは互換性のある複数のSinkやSourceで共有可能ですが、コネクターを作成しただけではデータ転送は開始されません。RepublishやConsole Outputなどの組み込みアクションはコネクターを必要としません。

詳細は[EMQXルールの仕組み](rules.md)および[コネクターの管理](connector.md)を参照してください。

## タスクから始める

最初の統合として、[HTTPエンドポイントへのメッセージ送信](data-bridge-webhook.md)を試してください。ペイロードをポストするルールを作成し、受信したリクエストを検査して配信を検証します。

HTTPチュートリアルの[共有テスト環境のセットアップ](data-bridge-webhook.md#before-you-begin)では、使い捨てのEMQXコンテナとDockerネットワークを作成し、他のローカルチュートリアルでも再利用可能です。クイックスタートから移行する場合は、以前のブローカーと認証設定を保持しつつローカルポートを解放する方法が説明されています。選択したチュートリアルに必要なセットアップのみを完了してください。

両方向の統合を試すには、[Kafkaへの送信](data-bridge-kafka.md)と[Kafkaからの受信](data-bridge-kafka-receive.md)をお試しください。以下の表から任意のシステムを選択可能で、タスクは順番に完了する必要はありません。

## 統合の選択

**送信**はEMQXから外部システムへデータを転送します。**受信**は外部システムからEMQXへデータを取り込みます。受信したデータをMQTTクライアントに届けるには、ルールにRepublishアクションを追加してください。

ダッシュ（—）は、その項目に受信タスクがないことを示しており、すべての統合方法に受信がないことを保証するものではありません。

各タスクには要件やバージョン依存の設定が記載されています。資格情報、バッファサイズ、デプロイメントオプションを選択する前にリンク先のガイドを参照してください。

| システム | カテゴリー | EMQXから送信 | EMQXへの受信 |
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
| AVEVA PI System | HTTPおよびWebhook | [PI Web API経由で送信](aveva-pi-system.md) または [MQTT用PIコネクターでサブスクライブ](../connect-emqx/aveva-pi-system.md) | — |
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

メッセージの処理方法や統合管理のニーズに応じてタスクを選択してください。

| ニーズ | ここから始める |
| --- | --- |
| トピックやイベントの選択、レコードのフィルタリング、フィールドの再構成 | [ルールの作成](rule-get-started.md) |
| ペイロードのエンコード・デコード、JSONのスキーマ検証 | [スキーマレジストリ](schema-registry.md) |
| 無効なメッセージの拒否 | [メッセージスキーマの検証](schema-validation.md) |
| ルーティング前のメッセージフィールドの変更 | [メッセージ変換](message-transformation.md) |
| 共有接続設定の作成またはトラブルシューティング | [コネクターの管理](connector.md) |
| ビジュアルにフローを構築 | [Flowデザイナーでのデータフロー作成](../flow-designer/introduction.md) |

ダッシュボードの**統合**メニューでは、HTTPショートカット用の**Webhooks**、ビジュアルフロー用の**Flow Designer**、SQLとアクション管理用の**Rules**、共有接続設定用の**Connectors**を使用します。検証、変換、コーデックは[Smart Data Hub](smart-data-hub.md)で設定可能です。

## 本番環境前の確認

[アック境界、バッファリング、有効期限、リトライ、メトリクス](delivery.md)を確認してください。宛先の結果と代表的な障害をテストし、Connectedバッジだけでは配信の証明にならないことに注意してください。認証、TLS、順序付け、バッチ処理、サービスバージョンの制限については、コネクター固有のガイドを参照してください。

## リファレンス

- [ルールSQL構文](rule-sql-syntax.md)
- [データソースとイベントフィールド](rule-sql-events-and-fields.md)
- [組み込みSQL関数](rule-sql-builtin-functions.md)
- [ルールエンジンの動作](rules.md)
- [配信と障害時の動作](delivery.md)
