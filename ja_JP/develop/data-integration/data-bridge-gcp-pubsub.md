---
description: "/devices/+/events の MQTT メッセージを my-iot-core にパブリッシュし、Pub/Sub サブスクリプションから読み取ります。"
---

# MQTT メッセージを Google Cloud Pub/Sub に送信する

`/devices/+/events` の MQTT メッセージを `my-iot-core` にパブリッシュし、Pub/Sub サブスクリプションからメッセージを読み取ります。

<a id="before-you-begin"></a>

## 前提条件

- Google Cloud のテストプロジェクトに `my-iot-core` という Pub/Sub トピックを作成します。パブリッシャーの ID にはトピックへのパブリッシュ権限が必要です。コンシューマーの ID にはトピックを確認し、EMQX が使用するサブスクリプションを作成してメッセージを取得する権限が必要です。
- [サービスアカウント JSON、Workload Identity Federation、またはアタッチされたサービスアカウント](data-bridge-gcp-pubsub-reference.md#authentication) を選択します。対象リソースの IAM を設定し、各 EMQX ノードからのアウトバウンド HTTPS 通信を許可します。
- 稼働中の EMQX Enterprise と、データ統合を管理できるダッシュボードアカウントを使用します。[MQTTX CLI](https://mqttx.app/cli) をインストールします。ローカルテストコマンドは MQTT リスナーが `127.0.0.1:1883` であることを前提としています。環境に合わせてホスト、TLS、認証情報を変更してください。

<a id="1-create-the-verification-subscription"></a>

<a id="create-the-verification-subscription"></a>

## 検証用サブスクリプションを作成する

Google Cloud の **Pub/Sub -> Topics** で `my-iot-core` を開き、`emqx-send-check` という **Pull** サブスクリプションを作成します。テストメッセージをパブリッシュする前に作成してください。他のコンシューマーが先にテストレコードを取得しないように、検証専用のサブスクリプションを使用します。

<a id="2-create-the-producer-connector"></a>

<a id="create-the-producer-connector"></a>

## プロデューサーコネクターを作成する

1. EMQX の **Integration -> Connectors** で **Create -> Google PubSub Producer** を選択し、コネクター名を `my-pubsub-producer` に設定します。準備した認証方式を選択し、[必須フィールド](data-bridge-gcp-pubsub-reference.md#authentication) を入力します。
2. **Test Connectivity** をクリックしてから **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules** で、次の SQL を使用して `mqtt-to-pubsub` を作成します。

   ```sql
   SELECT * FROM "/devices/+/events"
   ```

2. **Action Outputs** で **Google PubSub Producer -> Create Action** を追加し、`pubsub-send` と命名します。

   | フィールド | 値 |
   | --- | --- |
   | Connector | `my-pubsub-producer` |
   | GCP PubSub Topic | `my-iot-core` |
   | Payload Template | `${payload}` |
   | Attributes Template | このテストでは空欄にします |
   | Ordering Key Template | このテストでは空欄にします |

   アクションを作成してルールを保存します。別のプロジェクトを使用する場合は `projects/<project-id>/topics/<topic-name>` を入力し、そのプロジェクトで ID にアクセス権限を付与します。トピック名のみを指定すると、コネクターの認証情報に基づくプロジェクトが使用されます。

<a id="4-verify-the-pub-sub-message"></a>

<a id="verify-the-pub-sub-message"></a>

## Pub/Sub メッセージを検証する

1. MQTT クライアントのマシンで、**具体的な**トピックにパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t '/devices/device-001/events' -m '{"test_id":"pubsub-001","temperature":25.6}'
   ```

2. Google Cloud の **Pub/Sub -> Subscriptions -> Messages** で `emqx-send-check` を開き、**Pull** をクリックします。メッセージデータを確認し、`pubsub-001` が含まれることを確認します。`/devices/+/events` はルールのマッチングフィルターです。パブリッシュトピックに `+` は使用できません。

   サブスクリプションが空の場合は、ルールのマッチ回数、プロデューサーアクションのエラー、対象プロジェクトとトピック、パブリッシュ権限を確認します。パブリッシュ前にサブスクリプションが存在していたことを確認します。問題を修正したら `pubsub-002` を送信し、再度 Pull を実行します。

<a id="clean-up"></a>

## クリーンアップ

`mqtt-to-pubsub` を無効化し、`pubsub-send` と未使用のコネクターを削除します。`emqx-send-check` とトピックは、テスト専用リソースである場合に限り削除します。テスト専用に作成した認証情報は、通常の ID 管理プロセスに従って削除します。

次のステップ：[Pub/Sub メッセージを MQTT で受信する](data-bridge-gcp-pubsub-receive.md)、または [配信動作](delivery.md) を参照してください。
