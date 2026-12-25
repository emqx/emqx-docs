---
description: "EMQXソースを介してApache Kafkaのレコードを受信し、その値をMQTTサブスクライバーに再パブリッシュします。"
---

# MQTTでApache Kafkaメッセージを受信する

Kafkaソースを通じて`testtopic-out`を消費し、メッセージの値をEMQXの`kafka/incoming`に再パブリッシュします。MQTTサブスクライバーで結果を確認してください。

**テスト環境:** Docker上のEMQX Enterprise 6.3.1およびApache Kafka 3.9.1。コネクター、ソース、ルールはダッシュボードで作成し、2つの異なるKafkaレコードがMQTTX CLIサブスクライバーに届きました。

[Send MQTT messages to Kafka](data-bridge-kafka.md)から続けるか、以下のセットアップから開始できます。

## はじめる前に

- Dockerを起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)をインストールしてください。
- 共有Dockerネットワーク`emqx-integration-network`が既に存在し、EMQXコンテナ`emqx-integration`が稼働している場合は、この共有テスト環境を再利用してください。そうでなければ、HTTPチュートリアルの[共有テスト環境セットアップ](data-bridge-webhook.md#before-you-begin)に従い、その後ここに戻ってください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。
- `docs-di-kafka`が稼働していない場合は、[Kafkaコンテナのセットアップ](data-bridge-kafka.md#1-prepare-the-kafka-topic)を完了し、その後ここに戻ってください。この方向では送信コネクター、シンク、ルールは不要です。
- Connectorsとルールを作成できるアカウントで[ダッシュボード](http://127.0.0.1:18083)を開いてください。ローカルテスト環境は匿名MQTTクライアントを受け入れます。別のブローカーを使う場合は、そのMQTT認証情報を指定し、サブスクライバーが`kafka/incoming`をサブスクライブできることを確認してください。

既存のKafkaクラスターを使用する場合は、到達可能なブートストラップおよび広告されたブローカーアドレス、認証、TLS、クライアントツールを使用してください。`testtopic-out`へのパブリッシュ権限と、EMQXが`emqx-docs-check`グループで消費できる権限が必要です。他のアプリケーションが使用しない専用のテストトピックとグループを使用してください。

<a id="1-prepare-the-kafka-topic-and-connector"></a>

## Kafkaトピックとコネクターの準備

1. コンピューター上でKafkaトピックを作成・確認します。

   ```bash
   docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --create --if-not-exists --topic testtopic-out --partitions 1 --replication-factor 1
   docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --describe --topic testtopic-out
   ```

   トピックにパーティションが1つあり、リーダーが存在することを確認してください。

2. ダッシュボードの **Integration -> Connectors -> Create** を開き、**Kafka Consumer** を選択して **Next** をクリックします。コネクター一覧が空の場合は、直接 **Kafka Consumer** カードを選択してください。
3. コネクターを設定します。

   - **Connector Name**: `my-kafka-consumer`
   - **Bootstrap Hosts**: `kafka:9092`。IPv6アドレスの書式や**IP Family**設定は[Network Requirements](data-bridge-kafka-reference.md#network-requirements)を参照してください。
   - **Authentication**: **None**を選択。
   - **Enable TLS**: このテスト環境ではオフにします。

4. **Test Connectivity**を選択し、成功したら**Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**を選択し、コネクターが接続されていることを確認してください。

ConsumerとProducerは別のコネクタータイプです。別の環境では適切な[認証パラメーター](data-bridge-kafka-reference.md#authentication-method)を使用してください。

<a id="2-create-the-source-and-rule"></a>

## ソースとルールの作成

1. ダッシュボードの **Integration -> Rules -> Create** を開き、**ID**に`kafka-to-mqtt`を設定します。
2. **Data Inputs**でデフォルトの**Message**カードを選択し、**Delete**をクリックして確認します。これにより未保存のルールからMQTT入力が削除されます。
3. **Add Input**を選択し、**Input Type**を**Kafka Consumer**に設定、**Source**は**Create Source**のままにします。
4. **Name**に`kafka-in`、**Connectors**に`my-kafka-consumer`を設定します。
5. **Kafka Topic**に`testtopic-out`、**Group ID**に`emqx-docs-check`、**Key Encoding Mode**と**Value Encoding Mode**はこのUTF-8例のために`None`にします。
6. **Offset Reset Policy**は`latest`のままにします。これはグループに有効なコミット済みオフセットがない場合にのみ適用され、既存のグループ位置はリセットされません。
7. **Create**を選択します。フォームが閉じてソースが**Data Inputs**に追加されます。ダッシュボードが実際のソース名で以下のSQLを生成していることを確認してください。

```sql
SELECT * FROM "$sources/kafka_consumer:kafka-in"
```

<a id="3-republish-the-message-value"></a>

## メッセージ値の再パブリッシュ

**Action Outputs**タブを選択し、**Add Action**をクリックします。**Type of Action**を**Republish**に設定し、以下を構成します。

| フィールド | 値 |
| --- | --- |
| Topic | `kafka/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${value}` |
| Direct Dispatch | `false`（デフォルトのまま） |

**Add**を選択します。**Republish**が**Action Outputs**に表示されていることを確認し、メインのルールページで**Save**を選択します。ソースレコードはアクションがパブリッシュするまでMQTTメッセージになりません。トピック、キー、オフセット、タイムスタンプを含む完全なレコードが必要な場合は`${.}`を使用してください。

<a id="4-verify-the-mqtt-message"></a>

## MQTTメッセージの検証

コンピューターのターミナルでまずサブスクライブし、サブスクライバーを起動したままにします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i kafka-check-sub -t kafka/incoming -q 1
```

サブスクライブ成功とソース接続を待ちます。別のターミナルでコンシューマーグループの状態を確認します。

```bash
docker exec docs-di-kafka /opt/kafka/bin/kafka-consumer-groups.sh --bootstrap-server kafka:9092 --describe --group emqx-docs-check --state
```

このシングルノードテスト環境でグループが`Stable`かつメンバーが1であることを待ちます。次にKafkaプロデューサーを起動します。

```bash
docker exec -it docs-di-kafka /opt/kafka/bin/kafka-console-producer.sh --bootstrap-server kafka:9092 --topic testtopic-out
```

以下の行を入力してEnterを押します。

```json
{"test_id":"kafka-in-001","temperature":25.6}
```

MQTTサブスクライバーが`kafka/incoming`で正確にそのペイロードを受信することを確認してください。Kafkaプロデューサーで2行目を入力してEnterを押します。

```json
{"test_id":"kafka-in-002","temperature":25.6}
```

2つ目のペイロードも届くことを確認してください。チュートリアルを繰り返す際は新しいテストIDを使用してください。接続済みのソースと増加するカウンターは中間チェックポイントであり、対応するMQTTペイロードがこの方向の完全なフローを確認します。

レコードが届かない場合は、ルールが有効で正しいソース名を使っているか、Republishのペイロードが`${value}`かを確認してください。コンシューマーグループの状態を再確認し、`Stable`になったら新しいテストIDをパブリッシュしてください。`latest`ではグループが初めて位置を確立する前に書き込まれたレコードはスキップされる可能性があります。既存のコミット済みオフセットはこのリセットポリシーより優先されます。`emqx-docs-check`を共有する他のコンシューマーがいないか確認し、このチュートリアルのトラブルシューティングのために共有グループのオフセットをリセットしないでください。

## クリーンアップ

KafkaプロデューサーとMQTTサブスクライバーをCtrl+Cで停止します。ダッシュボードで`kafka-to-mqtt`、次に`kafka-in`、最後に未使用の`my-kafka-consumer`コネクターを削除してください。

送信チュートリアルも完了していてまだリソースを削除していない場合は、`mqtt-to-kafka`、`kafka-send`、未使用の`my-kafka`コネクターを削除してください。両方向が終了したらKafkaコンテナを削除します。以下のコマンドはこのテスト環境のKafkaトピック、レコード、コンシューマーグループのオフセットを削除します。

```bash
docker stop docs-di-kafka
docker rm -v docs-di-kafka
```

他のインテグレーションを続ける場合は`emqx-integration`と`emqx-integration-network`を保持してください。そうでなければ、[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。

次へ: [他のインテグレーションを選択](data-bridges.md)、[Send MQTT messages to Kafka](data-bridge-kafka.md)に戻る、または[Kafka設定](data-bridge-kafka-reference.md)と[配信動作](delivery.md)を確認してください。
