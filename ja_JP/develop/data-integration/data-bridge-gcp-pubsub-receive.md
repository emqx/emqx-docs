---
description: "my-iot-coreからメッセージを取得し、そのデータをEMQXのgcp/incomingへ再パブリッシュします。"
---

# Google Cloud Pub/SubメッセージをMQTTで受信する

`my-iot-core` からメッセージを取得し、そのデータをEMQXの `gcp/incoming` へ再パブリッシュします。

<a id="before-you-begin"></a>

## はじめる前に

- Google Cloudのテストプロジェクトに `my-iot-core` というPub/Subトピックを作成します。パブリッシャーのIDにはこのトピックへのパブリッシュ権限、コンシューマーのIDにはトピックを確認し、EMQXが使用するサブスクリプションを作成してそこからメッセージを取得する権限が必要です。
- [サービスアカウントJSON、Workload Identity Federation、またはアタッチされたサービスアカウント](data-bridge-gcp-pubsub-reference.md#authentication)のいずれかを選択します。対象リソースのIAMを設定し、各EMQXノードからのアウトバウンドHTTPS通信を許可します。
- 既存のEMQX Enterprise環境と、データ統合を管理できるDashboardアカウントを使用します。[MQTTX CLI](https://mqttx.app/cli)をインストールします。ローカルテスト用コマンドではMQTTリスナーを `127.0.0.1:1883` としています。環境に合わせてホスト、TLSおよび認証情報を変更してください。

<a id="1-create-the-consumer-connector"></a>

<a id="create-the-consumer-connector"></a>

## コンシューマーコネクターの作成

**Integration -> Connectors** で、`my-pubsub-consumer` という **Google PubSub Consumer** コネクターを作成します。認証方法を選択し、[認証フィールド](data-bridge-gcp-pubsub-reference.md#authentication)を入力します。**Test Connectivity** を実行し、**Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="2-add-the-source-to-a-rule"></a>

<a id="add-the-source-to-a-rule"></a>

## ルールへのSourceの追加

1. **Integration -> Rules** で `pubsub-to-mqtt` を作成します。
2. **Data Inputs** でデフォルトのMQTT Message入力を削除し、**Add Input -> Google PubSub Consumer -> Create Source** を選択します。
3. Sourceの名前を `pubsub-in` とし、`my-pubsub-consumer` を選択します。
4. **GCP PubSub Topic** を `my-iot-core` に設定します。最初のテストでは **Maximum Messages to Pull** を設定済みの値のままにします。
5. Sourceを作成し、SQLが次のとおりになっていることを確認します。

```sql
SELECT * FROM "$bridges/gcppubsub:pubsub-in"
```

設定したトピックマッピング内で、各Pub/Subトピックは1回のみ指定できます。別プロジェクトのトピックでは完全修飾パスを使用してください。コンシューマーのサブスクリプションはサービスアカウントのプロジェクト内に作成されるため、参照先トピックとサブスクリプションの操作の両方に権限を付与してください。

<a id="3-add-republish"></a>

<a id="add-republish"></a>

## 再パブリッシュの追加

**Action Outputs** で **Republish** アクションを追加します。

| フィールド | 値 |
| --- | --- |
| Topic | `gcp/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${value}` |

ルールを保存します。Pub/Subの受信メッセージにはMQTTのQoSフィールドがありません。新たにパブリッシュするMQTTメッセージに固定のQoSを指定します。Sourceのレコード全体が必要な場合に限り、`${value}` の代わりに `${.}` を使用してください。

<a id="4-verify-the-mqtt-message"></a>

<a id="verify-the-mqtt-message"></a>

## MQTTメッセージの検証

MQTTクライアントを実行するマシンで、まずサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i gcp-check-sub -t gcp/incoming -q 1
```

Sourceとサブスクリプションの接続が完了するのを待ちます。Google Cloudの **Pub/Sub -> Topics -> my-iot-core** で、次のデータをパブリッシュします。

```json
{"test_id":"pubsub-in-001","temperature":25.6}
```

MQTTクライアントが `gcp/incoming` でこのデータをそのまま受信することを確認します。受信できない場合は、Sourceのエラー、サービスアカウントの権限、サブスクリプションのバックログ、再パブリッシュテンプレートを確認してください。テスト中に別のクライアントからEMQXのコンシューマーサブスクリプションのメッセージを取得しないでください。

<a id="clean-up"></a>

## クリーンアップ

EMQX 6.3.4以降では、Sourceのテスト時に作成されたサブスクリプションは、24時間使用されないと自動的に期限切れになります。この有効期限はテスト用に作成されたサブスクリプションにのみ適用されます。

MQTTクライアントを停止し、`pubsub-to-mqtt` を無効にしてからSourceと未使用のコネクターを削除します。リソース削除前にGoogle Cloudプロジェクト内のテスト用コンシューマーサブスクリプションを確認してください。EMQX側のオブジェクトを削除してもリモートリソースが削除されるとは限りません。

[SourceのACKとパラメーター](data-bridge-gcp-pubsub-reference.md)および[配信動作](delivery.md)を参照してください。
