---
description: "EMQXのProducerコネクターとSinkを使ってMQTTメッセージをApache Kafkaに送信し、レコードを消費して配信を検証します。"
---

# MQTTメッセージをApache Kafkaに送信する

` t/#` から `testtopic-in` へMQTTメッセージを書き込み、Kafkaから一致するレコードを読み取ります。

**テスト環境:** Docker上のEMQX Enterprise 6.3.1とApache Kafka 3.9.1。コネクター、Sink、およびルールはダッシュボードで作成し、2種類の異なるMQTTペイロードをKafkaから読み取りました。KafkaツールはKafkaコンテナ内で実行しています。

## はじめに

- Dockerを起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)をインストールしてください。
- 共有Dockerネットワーク `emqx-integration-network` が既に存在し、EMQXコンテナ `emqx-integration` がその上で稼働している場合は、この共有テスト環境を再利用してください。そうでない場合は、HTTPチュートリアルの[共有テスト環境セットアップ](data-bridge-webhook.md#before-you-begin)に従い、ここに戻ってきてください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。セットアップは別のローカルブローカーを作成し、既存のQuick Startブローカーの認証設定を保持します。
- [ダッシュボード](http://127.0.0.1:18083)を開き、コネクターとルールを作成できるアカウントでログインしてください。分離されたテスト環境は匿名MQTT接続を受け入れます。別のブローカーを使う場合は、そのMQTT認証情報を指定し、クライアントが `t/1` にパブリッシュできることを確認してください。

既にKafkaクラスターをお持ちの場合は、以下のコンテナ作成ではなく、その接続設定とKafkaクライアントツールを使用してください。EMQXはブートストラップホスト**およびKafkaメタデータで返されるすべてのブローカーアドレス**に到達可能である必要があります。クラスターのTLS設定、認証、トピック権限を使用してください。EMQXコンテナ内の `127.0.0.1` は他のコンテナやご自身のPCを指しません。

<a id="1-prepare-the-kafka-topic"></a>

## Kafkaトピックの準備

ご自身のPCで実行してください。受信チュートリアルで `docs-di-kafka` が既に存在する場合は再利用し、コンテナ作成コマンドはスキップしてください。

```bash
docker run -d --name docs-di-kafka --hostname kafka --network emqx-integration-network --network-alias kafka \
  -e KAFKA_NODE_ID=1 \
  -e KAFKA_PROCESS_ROLES=broker,controller \
  -e KAFKA_LISTENERS=PLAINTEXT://:9092,CONTROLLER://:9093 \
  -e KAFKA_ADVERTISED_LISTENERS=PLAINTEXT://kafka:9092 \
  -e KAFKA_LISTENER_SECURITY_PROTOCOL_MAP=PLAINTEXT:PLAINTEXT,CONTROLLER:PLAINTEXT \
  -e KAFKA_CONTROLLER_LISTENER_NAMES=CONTROLLER \
  -e KAFKA_CONTROLLER_QUORUM_VOTERS=1@kafka:9093 \
  -e KAFKA_INTER_BROKER_LISTENER_NAME=PLAINTEXT \
  -e KAFKA_OFFSETS_TOPIC_REPLICATION_FACTOR=1 \
  -e KAFKA_GROUP_INITIAL_REBALANCE_DELAY_MS=0 \
  -e KAFKA_TRANSACTION_STATE_LOG_REPLICATION_FACTOR=1 \
  -e KAFKA_TRANSACTION_STATE_LOG_MIN_ISR=1 \
  apache/kafka:3.9.1
```

このシングルノードKRaftセットアップは[公式Apache Kafkaイメージ](https://kafka.apache.org/39/getting-started/docker/)を使用しています。Kafkaは共有Dockerネットワーク上で `kafka:9092` として利用可能であり、KafkaのポートはPCには公開されません。Kafka認証やTLSは使われておらず、この使い捨てのローカルテスト環境専用です。

Kafkaが起動するのを待ってから、送信トピックを作成します。

```bash
docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --create --if-not-exists --topic testtopic-in --partitions 1 --replication-factor 1
docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --describe --topic testtopic-in
```

トピックにパーティションが1つありリーダーがいることを確認してください。起動中に最初のコマンドがKafkaに到達できない場合は、`docker logs docs-di-kafka` を確認し、起動完了を待ってから再試行してください。`--if-not-exists` オプションによりトピック作成の再試行は安全です。

<a id="2-connect-emqx-to-kafka"></a>

## EMQXをKafkaに接続する

1. ダッシュボードの **Integration -> Connectors -> Create** を開き、**Kafka Producer** を選択して **Next** をクリックします。コネクター一覧が空の場合は、直接 **Kafka Producer** カードを選択してください。**Connector Name** に `my-kafka` を設定し、以下を構成します。

   | フィールド | このテスト環境の値 |
   | --- | --- |
   | Bootstrap Hosts | `kafka:9092`。IPv6アドレスの書式や **IP Family** 設定は[ネットワーク要件](data-bridge-kafka-reference.md#network-requirements)を参照してください。 |
   | Authentication | `None` |
   | Enable TLS | オフ |

2. **Test Connectivity** を選択し成功を確認したら、**Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** を選択し、コネクターが接続済みであることを確認して続行してください。別のKafka環境の場合は[認証方法](data-bridge-kafka-reference.md#authentication-method)を参照してください。

EMQX 6.3.4以降を使用しKafka環境で特定のクライアントIDが必要な場合は、[Kafka ProducerクライアントIDの設定](data-bridge-kafka-reference.md#configure-the-kafka-producer-client-id)を参照してください。

<a id="3-create-the-rule-and-sink"></a>

## ルールとSinkを作成する

1. ダッシュボードの **Integration -> Rules -> Create** を開きます。**ID** に `mqtt-to-kafka` を設定し、以下のSQLを使用します。

   ```sql
   SELECT * FROM "t/#"
   ```

2. **Add Action** を選択します。**Type of Action** に **Kafka Producer** を設定し、**Action** は **Create Action** のままにします。**Name** に `kafka-send` を設定し、以下を構成します。

   | フィールド | 値 |
   | --- | --- |
   | Connectors | `my-kafka` |
   | Kafka Topic | `testtopic-in` |
   | Message Key | `${clientid}` |
   | Message Value | `${payload}` |
   | Message Timestamp | `${timestamp}` |
   | Partition Strategy | `key_dispatch` |

   デフォルトの **Message Value** `${.}` を `${payload}` に置き換え、MQTTペイロードのみを送信します。アクションフォームで **Create** を選択し、`kafka-send` が **Action Outputs** に表示されていることを確認してから、ルールのメインページで **Save** を選択してください。

   テンプレートで使用するすべてのフィールドはSQL結果に含まれている必要があります。`SELECT *` はここで使用するフィールドをすべて含みます。ヘッダー、圧縮、動的トピック、アック、バッファについては[Kafkaリファレンス](data-bridge-kafka-reference.md)を参照してください。

<a id="4-verify-the-kafka-record"></a>

## Kafkaレコードの検証

1. ご自身のPCのターミナルでコンシューマーを起動し、そのまま実行し続けます。

   ```bash
   docker exec docs-di-kafka /opt/kafka/bin/kafka-console-consumer.sh --bootstrap-server kafka:9092 --topic testtopic-in --from-beginning
   ```

   `--from-beginning` は保存済みレコードも表示するため、コンシューマー起動後でもレコードが見えます。テストIDで新しいメッセージを識別してください。

2. 別のターミナルで以下をパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"kafka-001","temperature":25.6}'
   ```

   Kafkaコンシューマーに一致するペイロードが表示されることを確認してください。

   ```json
   {"test_id":"kafka-001","temperature":25.6}
   ```

3. 2つ目のメッセージをパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"kafka-002","temperature":25.6}'
   ```

   新しいレコードに `kafka-002` と `25.6` が含まれていることを確認してください。チュートリアルを繰り返す場合は新しいテストIDを使用してください。ルールのマッチ数と成功したアクション数は障害箇所の特定に役立ち、Kafkaから読み取った一致レコードはKafkaへの配信を確認します。ただし、下流の別アプリケーションがレコードを処理したことまでは証明しません。

## トラブルシュート

| 症状 | 確認事項 |
| --- | --- |
| コネクターが接続できない | 両方のコンテナが `emqx-integration-network` に所属していること。Bootstrap Hosts はこのテスト環境で `kafka:9092` であること。Kafkaの起動ログを確認。 |
| 接続成功後に書き込み失敗 | ブローカーの `advertised.listeners` アドレス、TLS、認証情報、トピック権限を確認。 |
| ルールがマッチしない | パブリッシュトピックは `t/1`、ルールフィルターは `t/#`、ルールが有効であることを確認。 |
| 不明なトピックまたはレンダリングエラー | `testtopic-in` を事前作成し、テンプレートで使用するすべてのフィールドがルール結果に含まれていることを確認。 |
| コンシューマーが古いレコードを表示する | `--from-beginning` は保存済みレコードを含む。ユニークなテストIDを探すか新しいものをパブリッシュ。 |
| 再接続後に重複が発生する | リクエストタイムアウトとアック遅延を確認。下流処理が重複テストIDを許容するように。 |

## クリーンアップ

Ctrl+Cでコンシューマーを停止します。ダッシュボードで `mqtt-to-kafka` を削除し、次に `kafka-send` を削除、未使用であれば `my-kafka` も削除してください。

[KafkaメッセージをMQTTで受信](data-bridge-kafka-receive.md)に進む場合は、`docs-di-kafka` と `emqx-integration` コンテナを稼働させたままにし、`emqx-integration-network` ネットワークも保持してください。受信チュートリアルは別のKafkaトピックとコネクターを使用します。

両方向のKafka連携が完了したら、`kafka-to-mqtt`、`kafka-in`、未使用の `my-kafka-consumer` コネクターを削除し、Kafkaコンテナも削除してください。以下のコマンドでこのテスト環境のKafkaレコードを削除します。

```bash
docker stop docs-di-kafka
docker rm -v docs-di-kafka
```

共有ブローカーとネットワークは他のインテグレーションチュートリアル用に保持してください。すべてのチュートリアルが完了したら、[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。

次へ: [KafkaメッセージをMQTTで受信](data-bridge-kafka-receive.md)、[別のインテグレーションを選択](data-bridges.md)、または[配信動作の確認](delivery.md)。
