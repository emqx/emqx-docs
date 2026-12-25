---
description: "ローカルのMQTTペイロードをEvent Grid MQTTネームスペース内のdevices/emqx-docs/messagesにパブリッシュします。"
---

# MQTTメッセージをAzure Event Gridに送信する

ローカルのMQTTペイロードをEvent Grid MQTTネームスペース内の`devices/emqx-docs/messages`にパブリッシュします。

## はじめに

- MQTTが有効なAzure Event Gridネームスペースを準備してください。Azureポータルから実際のMQTTエンドポイントをコピーし、推測される命名パターンから構築しないでください。
- このタスクは**X.509クライアント認証**を使用します。クライアント証明書／秘密鍵をプロビジョニングし、ネームスペースの認証設定に従ってクライアントIDまたはCAチェーンを登録し、トピックスペースおよびパブリッシャー／サブスクライバーの権限バインディングを設定してください。詳細は[Microsoftの証明書認証セットアップ](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-certificate-chain-client-authentication)を参照してください。
- EMQX接続のセッションを置き換えないように、別の認証済みテストクライアントを準備してください。ネームスペースのクライアント認証名と異なるクライアントIDを使用します。
- EMQX Enterprise 6.3を使用してください。ノードがTCPポート`8883`のEvent Grid MQTTエンドポイントに到達できるようにします。以下のMQTTXローカルコマンドはEMQXが`127.0.0.1:1883`で動作していることを想定しています。必要に応じてローカルリスナーの認証情報やTLSを指定してください。

## コネクターの作成

**Integration -> Connectors**で、`my-event-grid`という名前の**Azure Event Grid**コネクターを作成します。

| フィールド | 値 |
| --- | --- |
| Server Host | ポート`8883`付きのネームスペースMQTTエンドポイント |
| MQTT Version | この例では`5.0` |
| Username | 登録済みのクライアント認証名（別のauthentication-nameソースを設定していない場合） |
| Password | このX.509フローでは空欄のまま |
| Enable TLS | 有効。サーバートラスト、クライアント証明書、秘密鍵を設定 |
| Clean Start | 分離テストのため有効 |
| Connection Pool Size | 最初のテストでは`1` |

安定したセッション名が必要な場合は**Static ClientId Entries**を使用します。実際のEMQXノードにエントリーを割り当て、異なるクライアントIDを選び、そのエントリーのUsernameを認証名に設定してください。静的エントリーが存在する場合、明示的に割り当てられたノードのみが接続します。セッション数はネームスペースの制限内に収めてください。

**Test Connectivity** を実行し、問題がなければ **Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。[リファレンス](azure-event-grid-reference.md)には認証、セッション制限、対応MQTT機能の詳細があります。

## 送信ルールの作成

**Integration -> Rules**で、`mqtt-to-event-grid`を作成します。

```sql
SELECT * FROM "t/#"
```

**Action Outputs -> Azure Event Grid -> Create Action**を追加し、名前を`event-grid-send`に設定して以下を指定します。

| フィールド | 値 |
| --- | --- |
| Connector | `my-event-grid` |
| Topic | `devices/emqx-docs/messages` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

アクションを作成し、ルールを保存します。Event GridはQoS 0と1をサポートしており、受信したQoS 2をそのまま転送しないでください。リモートトピックはEMQXのIDのパブリッシャー権限バインディングでカバーされている必要があります。

## リモートメッセージの検証

MQTTX Desktopを別のEvent Gridテストクライアントとして設定します。エンドポイントポートは`8883`、MQTT over TLS、必要に応じてクライアント認証名をUsernameに、異なるクライアントIDとそのクライアント証明書／秘密鍵を使用します。`devices/emqx-docs/messages`をQoS 1でサブスクライブし、サブスクリプション確認を待ちます。

**ローカルのEMQXクライアントマシン**で以下をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-grid-out-001","temperature":25.6}'
```

Event Gridテストクライアントがこのペイロードを受信することを確認してください。Azureポータルのカウンターだけではペイロード配信を証明できません。接続が成功してもメッセージが届かない場合は、両クライアントのトピックスペース権限バインディングとSinkの実際のトピックを確認してください。

## クリーンアップ

テストクライアントを切断し、ルールを無効化し、テスト用アクションを削除します。受信ルートでコネクターを使用している場合はコネクターは残してください。テスト専用のクライアント、証明書、トピック権限、ネームスペースリソースは通常のAzure手順で削除してください。

次へ: [Event Grid MQTTメッセージの受信](azure-event-grid-receive.md) または [配信動作](delivery.md)。
