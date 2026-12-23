---
description: "EMQX の Source を介して Apache Kafka のレコードを受信し、その値を MQTT サブスクライバーに再パブリッシュします。"
---

# Apache Kafka のメッセージを MQTT で受信する

Kafka Source で `testtopic-out` のレコードを消費し、メッセージの値を EMQX の `kafka/incoming` に再パブリッシュします。MQTT サブスクライバーで結果を確認します。

**テスト済み環境:** Docker 上の EMQX Enterprise 6.3.1 と Apache Kafka 3.9.1。ダッシュボードでコネクター、Source、ルールを作成し、異なる 2 つの Kafka レコードが MQTTX CLI サブスクライバーに到着しました。

[MQTT メッセージを Kafka に送信する](data-bridge-kafka.md)に続けて実行することも、以下の準備から開始することもできます。

<a id="before-you-begin"></a>

## 前提条件

- Docker を起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) をインストールします。
- 共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用します。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。
- `docs-di-kafka` が実行されていない場合は、[Kafka コンテナの準備](data-bridge-kafka.md#1-prepare-the-kafka-topic)を完了してからここに戻ります。この受信方向では送信用のコネクター、Sink、ルールは不要です。
- コネクターとルールを作成できるアカウントで [ダッシュボード](http://127.0.0.1:18083) を開きます。ローカルのテスト環境では匿名の MQTT クライアントを受け入れます。別のブローカーの場合は、MQTT 認証情報を指定し、サブスクライバーが `kafka/incoming` をサブスクライブできることを確認してください。

既存の Kafka クラスターの場合は、アクセス可能なブートストラップアドレスと Broker が通知するアドレス、認証、TLS、クライアントツールを使用します。`testtopic-out` へのプロデュース権限と、EMQX がグループ `emqx-docs-check` でメッセージを消費する権限が必要です。他のアプリケーションが使用していない専用のテストトピックとグループを使用してください。

<a id="1-prepare-the-kafka-topic-and-connector"></a>

<a id="prepare-the-kafka-topic-and-connector"></a>

## Kafka トピックとコネクターを準備する

1. 作業用マシンで Kafka トピックを作成して確認します。

   ```bash
   docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --create --if-not-exists --topic testtopic-out --partitions 1 --replication-factor 1
   docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --describe --topic testtopic-out
   ```

   トピックに 1 つのパーティションがあり、リーダーが選出されていることを確認します。

2. **Integration -> Connectors -> Create** を開き、**Kafka Consumer** を選択して **Next** を選択します。コネクターのリストが空の場合は、**Kafka Consumer** カードを直接選択します。
3. コネクターを設定します。

   - **Connector Name**: `my-kafka-consumer`
   - **Bootstrap Hosts**: `kafka:9092`。IPv6 アドレスの形式と **IP Family** の設定については[ネットワーク要件](data-bridge-kafka-reference.md#network-requirements)を参照してください。
   - **Authentication**: **None** を選択します。
   - **Enable TLS**: このテスト環境では無効にします。

4. **Test Connectivity** を選択します。テストが成功したら **Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、コネクターが接続済みであることを確認します。

Consumer と Producer は異なる種類のコネクターです。他のデプロイメントでは適切な[認証パラメーター](data-bridge-kafka-reference.md#authentication-method)を使用してください。

<a id="2-create-the-source-and-rule"></a>

<a id="create-the-source-and-rule"></a>

## Sourceとルールの作成

1. **Integration -> Rules -> Create** を開き、**ID** を `kafka-to-mqtt` に設定します。
2. **Data Inputs** でデフォルトの **Message** カードを選択し、**Delete** を選択して確認します。この操作により保存前のルールから MQTT 入力が削除されます。
3. **Add Input** を選択します。**Input Type** を **Kafka Consumer** に設定し、**Source** は **Create Source** のままにします。
4. **Name** を `kafka-in`、**Connectors** を `my-kafka-consumer` に設定します。
5. **Kafka Topic** を `testtopic-out`、**Group ID** を `emqx-docs-check` に設定します。この UTF-8 の例では **Key Encoding Mode** と **Value Encoding Mode** を `None` に設定します。
6. **Offset Reset Policy** は `latest` のままにします。この設定はグループに有効なコミット済みオフセットが存在しない場合にのみ適用されます。既存グループの位置をリセットするものではありません。
7. **Create** を選択します。フォームが閉じ、Source が **Data Inputs** に追加されます。ダッシュボードが実際の Source 名を使用した以下の SQL を生成することを確認してください。

```sql
SELECT * FROM "$sources/kafka_consumer:kafka-in"
```

<a id="3-republish-the-message-value"></a>

<a id="republish-the-message-value"></a>

## メッセージの値を再パブリッシュする

**Action Outputs** タブを選択し、**Add Action** を選択します。**Type of Action** を **Republish** に設定し、以下を設定します。

| フィールド | 値 |
| --- | --- |
| Topic | `kafka/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${value}` |
| Direct Dispatch | `false`。デフォルトのままにします |

**Add** を選択します。**Action Outputs** に **Republish** が表示されていることを確認し、ルールのメインページで **Save** を選択します。Source のレコードはアクションがパブリッシュして初めて MQTT メッセージになります。トピック、キー、オフセット、タイムスタンプを含むレコード全体が必要な場合は、代わりに `${.}` を使用します。

<a id="4-verify-the-mqtt-message"></a>

<a id="verify-the-mqtt-message"></a>

## MQTT メッセージを確認する

作業用マシンのターミナルで先にサブスクライブし、サブスクライバーを実行したままにします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i kafka-check-sub -t kafka/incoming -q 1
```

サブスクリプションが成功し、Source が接続されるまで待ちます。作業用マシンの別のターミナルでコンシューマーグループの準備ができていることを確認します。

```bash
docker exec docs-di-kafka /opt/kafka/bin/kafka-consumer-groups.sh --bootstrap-server kafka:9092 --describe --group emqx-docs-check --state
```

この単一ノードのテスト環境では、グループが 1 メンバーの `Stable` 状態になるまで待ちます。その後 Kafka プロデューサーを起動します。

```bash
docker exec -it docs-di-kafka /opt/kafka/bin/kafka-console-producer.sh --bootstrap-server kafka:9092 --topic testtopic-out
```

以下の行を入力して Enter キーを押します。

```json
{"test_id":"kafka-in-001","temperature":25.6}
```

MQTT サブスクライバーが `kafka/incoming` でまったく同じペイロードを受信することを確認します。Kafka プロデューサーで 2 行目を入力し、Enter キーを押します。

```json
{"test_id":"kafka-in-002","temperature":25.6}
```

2 番目のペイロードが到着することを確認します。チュートリアルを繰り返す場合は新しいテスト ID を使用します。Source の接続状態やカウンターの増加は中間的な確認です。この方向のフロー全体は一致する MQTT ペイロードで確認できます。

レコードが届かない場合は、ルールが有効で正しい Source 名を使用していることを確認し、次に再パブリッシュのペイロードが `${value}` であることを確認します。コンシューマーグループの状態を再確認し、`Stable` になってから新しいテスト ID をプロデュースしてください。`latest` の場合、グループが初めて位置を確立する前に書き込まれたレコードはスキップされる可能性があります。既存のコミット済みオフセットはこのリセットポリシーより優先されます。他のコンシューマーが `emqx-docs-check` を共有していないことを確認してください。このチュートリアルの問題解決のために共有グループのオフセットをリセットしないでください。

<a id="clean-up"></a>

## クリーンアップ

Ctrl+C で Kafka プロデューサーと MQTT サブスクライバーを停止します。ダッシュボードで `kafka-to-mqtt`、`kafka-in`、未使用の `my-kafka-consumer` コネクターの順に削除します。

送信チュートリアルも完了し、そのリソースをまだ削除していない場合は、`mqtt-to-kafka`、`kafka-send`、未使用の `my-kafka` コネクターの順に削除します。両方向のタスクが完了したら Kafka コンテナを削除します。以下のコマンドはこのテスト環境の Kafka トピック、レコード、コンシューマーグループのオフセットを削除します。

```bash
docker stop docs-di-kafka
docker rm -v docs-di-kafka
```

別のデータ統合を試す場合は `emqx-integration` と `emqx-integration-network` を保持します。それ以外の場合は[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。

次のステップとして、[別のデータ統合を選択する](data-bridges.md)、[MQTT メッセージを Kafka に送信する](data-bridge-kafka.md)に戻る、または [Kafka の設定](data-bridge-kafka-reference.md)と[配信動作](delivery.md)を確認できます。
