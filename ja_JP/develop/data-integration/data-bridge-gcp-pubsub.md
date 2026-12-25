---
description: "MQTTメッセージを/devices/+/eventsからmy-iot-coreにパブリッシュし、その後Pub/Subサブスクリプションからメッセージを読み取ります。"
---

# MQTTメッセージをGoogle Cloud Pub/Subに送信する

`/devices/+/events`から`my-iot-core`にMQTTメッセージをパブリッシュし、その後Pub/Subサブスクリプションからメッセージを読み取ります。

## はじめに

- Google Cloudで、テストプロジェクトに`my-iot-core`というPub/Subトピックを作成します。パブリッシュするIDはこのトピックにパブリッシュ可能である必要があり、消費するIDはトピックの検査およびEMQXが使用するサブスクリプションの作成・消費が可能でなければなりません。
- [サービスアカウントJSON、Workload Identity Federation、またはアタッチされたサービスアカウント](data-bridge-gcp-pubsub-reference.md#authentication)のいずれかを選択します。対象リソースのIAMを設定し、各EMQXノードからのアウトバウンドHTTPSを許可してください。
- 既存のEMQX Enterpriseデプロイメントと統合を管理できるダッシュボードアカウントを使用します。[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。ローカルテストコマンドはMQTTリスナーが`127.0.0.1:1883`であることを前提としています。ホスト、TLS、認証情報はデプロイメントに合わせて変更してください。

<a id="1-create-the-verification-subscription"></a>

## 検証用サブスクリプションの作成

Google Cloudの**Pub/Sub -> トピック**で`my-iot-core`を開き、**Pull**サブスクリプション`emqx-send-check`を作成します。テストメッセージのパブリッシュ前に作成してください。検証用に別のサブスクリプションを使うことで、他のコンシューマーがテストレコードを先に取得することを防ぎます。

<a id="2-create-the-producer-connector"></a>

## プロデューサーコネクターの作成

1. EMQXの**統合 -> コネクター**で**作成 -> Google PubSub Producer**を選択し、コネクター名を`my-pubsub-producer`とします。前述の認証方法を選択し、[必要なフィールド](data-bridge-gcp-pubsub-reference.md#authentication)を入力します。
2. **接続テスト**を実行し、問題なければ**作成**します。作成成功ダイアログで**コネクターリストに戻る**をクリックし、コネクターが**接続済み**であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **統合 -> ルール**で`mqtt-to-pubsub`を作成し、以下のSQLを設定します。

   ```sql
   SELECT * FROM "/devices/+/events"
   ```

2. **アクション出力**で**Google PubSub Producer -> アクション作成**を追加し、名前を`pubsub-send`とします。

   | フィールド | 値 |
   | --- | --- |
   | コネクター | `my-pubsub-producer` |
   | GCP PubSub トピック | `my-iot-core` |
   | ペイロードテンプレート | `${payload}` |
   | 属性テンプレート | 今回のテストでは空欄のまま |
   | オーダーキー テンプレート | 今回のテストでは空欄のまま |

   アクションを作成し、ルールを保存します。別のプロジェクトを使う場合は`projects/<project-id>/topics/<topic-name>`を入力し、そのプロジェクトでIDにアクセス権を付与してください。トピック名のみの場合はコネクター認証のプロジェクトが使われます。

<a id="4-verify-the-pub-sub-message"></a>

## Pub/Subメッセージの検証

1. MQTTクライアントのマシンで、**具体的な**トピックにパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t '/devices/device-001/events' -m '{"test_id":"pubsub-001","temperature":25.6}'
   ```

2. Google Cloudの**Pub/Sub -> サブスクリプション -> メッセージ**で`emqx-send-check`を開き、**Pull**を実行します。メッセージデータを確認し、`pubsub-001`が含まれていることを確認してください。`/devices/+/events`はルールのマッチングフィルターであり、`+`はパブリッシュトピックに含めることはできません。

   サブスクリプションが空の場合は、ルールのマッチカウント、プロデューサーアクションのエラー、対象プロジェクト・トピック、パブリッシュ権限を確認してください。サブスクリプションがパブリッシュ前に存在していることを確認し、問題を修正後に`pubsub-002`を送信して再度Pullしてください。

## クリーンアップ

`mqtt-to-pubsub`を無効化し、`pubsub-send`および未使用のコネクターを削除します。`emqx-send-check`とトピックはテスト専用リソースの場合のみ削除してください。テスト用に作成した認証情報は通常のID管理プロセスで削除してください。

次へ: [Pub/SubメッセージをMQTTで受信する](data-bridge-gcp-pubsub-receive.md) または [配信動作](delivery.md)。
