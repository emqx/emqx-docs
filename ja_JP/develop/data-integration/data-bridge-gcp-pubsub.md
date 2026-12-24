---
description: "/devices/+/events から my-iot-core へ MQTT メッセージをパブリッシュし、その後 Pub/Sub サブスクリプションからメッセージを読み取る方法。"
---

# Google Cloud Pub/Sub への MQTT メッセージ送信

`/devices/+/events` から `my-iot-core` へ MQTT メッセージをパブリッシュし、その後 Pub/Sub サブスクリプションからメッセージを読み取ります。

## はじめに

- Google Cloud でテストプロジェクト内に `my-iot-core` という名前の Pub/Sub トピックを作成してください。パブリッシュするアイデンティティはこのトピックにパブリッシュできる必要があり、コンシュームするアイデンティティはトピックの検査および EMQX が使用するサブスクリプションの作成・消費ができる必要があります。
- [サービスアカウント JSON、Workload Identity Federation、またはアタッチされたサービスアカウント](data-bridge-gcp-pubsub-reference.md#authentication) のいずれかを選択し、対象リソースの IAM を設定し、各 EMQX ノードからのアウトバウンド HTTPS を許可してください。
- 既存の EMQX Enterprise デプロイメントと統合を管理できるダッシュボードアカウントを使用してください。[MQTTX CLI](https://mqttx.app/cli) をインストールします。ローカルテストコマンドは MQTT リスナーが `127.0.0.1:1883` であることを前提としています。デプロイ環境に応じてホスト、TLS、認証情報を変更してください。

<a id="1-create-the-verification-subscription"></a>

## 検証用サブスクリプションの作成

Google Cloud の **Pub/Sub -> トピック** で `my-iot-core` を開き、**Pull** サブスクリプション `emqx-send-check` を作成します。テストメッセージのパブリッシュ前に作成してください。検証用に別のサブスクリプションを使用することで、他のコンシューマーがテストレコードを先に取得することを防ぎます。

<a id="2-create-the-producer-connector"></a>

## プロデューサーコネクターの作成

1. EMQX の **統合 -> コネクター** で **作成 -> Google PubSub Producer** を選択し、コネクター名を `my-pubsub-producer` とします。上記で準備した認証方法を選択し、[必要なフィールド](data-bridge-gcp-pubsub-reference.md#authentication)を入力してください。
2. **接続テスト** を実行し、問題がなければ **作成** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **統合 -> ルール** で `mqtt-to-pubsub` を作成し、以下の SQL を設定します。

   ```sql
   SELECT * FROM "/devices/+/events"
   ```

2. **アクション出力** で **Google PubSub Producer -> アクション作成** を追加し、名前を `pubsub-send` とします。

   | フィールド | 値 |
   | --- | --- |
   | コネクター | `my-pubsub-producer` |
   | GCP PubSub トピック | `my-iot-core` |
   | ペイロードテンプレート | `${payload}` |
   | 属性テンプレート | このテストでは空欄のまま |
   | オーダリングキーのテンプレート | このテストでは空欄のまま |

   アクションを作成し、ルールを保存します。別のプロジェクトを使用する場合は `projects/<project-id>/topics/<topic-name>` を入力し、そのプロジェクトでアイデンティティにアクセス権を付与してください。トピック名のみの場合は、コネクターの認証に使用したプロジェクトが適用されます。

<a id="4-verify-the-pub-sub-message"></a>

## Pub/Sub メッセージの検証

1. MQTT クライアントマシンで、**具体的な**トピックにパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t '/devices/device-001/events' -m '{"test_id":"pubsub-001","temperature":25.6}'
   ```

2. Google Cloud の **Pub/Sub -> サブスクリプション -> メッセージ** で `emqx-send-check` を開き、**Pull** を実行します。メッセージデータを確認し、`pubsub-001` が含まれていることを確認してください。`/devices/+/events` はルールのマッチフィルターであり、`+` はパブリッシュトピックには使用できません。

   サブスクリプションが空の場合は、ルールのマッチカウント、プロデューサーアクションのエラー、対象プロジェクト・トピック、パブリッシュ権限を確認してください。サブスクリプションがパブリッシュ前に存在していることを確認し、問題を修正したら `pubsub-002` を送信して再度 Pull してください。

## クリーンアップ

`mqtt-to-pubsub` を無効化し、`pubsub-send` と未使用のコネクターを削除します。`emqx-send-check` とトピックはテスト専用リソースの場合のみ削除してください。テスト用に作成した認証情報は、通常のアイデンティティ管理プロセスで削除してください。

次へ: [Pub/Sub メッセージを MQTT で受信する](data-bridge-gcp-pubsub-receive.md) または [配信動作](delivery.md)。
