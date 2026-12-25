---
description: "Event GridのMQTTメッセージをサブスクライブし、EMQXのデプロイメント内でazure/以下に再パブリッシュします。"
---

# Azure Event GridのメッセージをMQTTで受信する

Event GridのMQTTメッセージをサブスクライブし、EMQXのデプロイメント内で`azure/`以下に再パブリッシュします。

## はじめに

- MQTTが有効なAzure Event Gridのネームスペースを準備してください。Azureポータルから実際のMQTTエンドポイントをコピーし、推測される命名規則から構築しないでください。
- 本タスクでは**X.509クライアント認証**を使用します。クライアント証明書／秘密鍵をプロビジョニングし、ネームスペースの認証設定に応じてクライアントIDまたはCAチェーンを登録し、トピックスペースとパブリッシャー／サブスクライバーの権限バインディングを設定してください。詳細は[Microsoftの証明書認証設定](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-certificate-chain-client-authentication)を参照してください。
- EMQX接続のセッションを置き換えないよう、別の認証済みテストクライアントを用意してください。ネームスペースのクライアント認証名と異なるクライアントIDを使用します。
- EMQX Enterprise 6.3を使用してください。ノードがTCPポート`8883`のEvent Grid MQTTエンドポイントに到達できるようにします。以下のMQTTXローカルコマンドはEMQXが`127.0.0.1:1883`で動作している前提です。必要に応じてローカルリスナーの認証情報やTLSを指定してください。

## コネクターの作成

**Integration -> Connectors**で、`my-event-grid`という名前の**Azure Event Grid**コネクターを作成します。

| フィールド | 値 |
| --- | --- |
| Server Host | ポート`8883`付きのネームスペースのMQTTエンドポイント |
| MQTT Version | この例では`5.0` |
| Username | 登録済みのクライアント認証名（別の認証名ソースを設定していない場合） |
| Password | X.509フローのため空欄のまま |
| Enable TLS | 有効。サーバートラスト、クライアント証明書、秘密鍵を設定 |
| Clean Start | 分離テスト用に有効 |
| Connection Pool Size | 最初のテスト用に`1` |

安定したセッション名が必要な場合は**Static ClientId Entries**を使用します。実際のEMQXノードにエントリーを割り当て、異なるクライアントIDを選択し、そのエントリーのユーザー名を認証名に設定します。静的エントリーがある場合は、明示的に割り当てられたノードのみが接続します。セッション数はネームスペースの制限内に収めてください。

**Test Connectivity**を実行し、問題なければ**Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**状態であることを確認してください。[リファレンス](azure-event-grid-reference.md)には認証、セッション制限、対応MQTT機能の説明があります。

## ソースとルールの作成

1. **Integration -> Rules**で`event-grid-to-mqtt`を作成します。
2. **Data Inputs**のデフォルトのMessage入力を削除し、**Add Input -> Azure Event Grid -> Create Source**を選択します。
3. ソース名を`event-grid-in`とし、`my-event-grid`を選択します。
4. **Topic**に`devices/event-grid-test/messages`、**QoS**に`1`を設定します。EMQXのIDはこのトピックスペースのサブスクライブ権限を持っている必要があります。送信元タスクと重複しないトピックを使用し、フィードバックループを防止してください。
5. ソースを作成し、以下のSQLを確認します。

```sql
SELECT * FROM "$bridges/azure_event_grid:event-grid-in"
```

**Action Outputs**に**Republish**を追加します。

| フィールド | 値 |
| --- | --- |
| Topic | `azure/${topic}` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

ルールを保存します。複数のソース接続がある場合は、[共有サブスクリプション](azure-event-grid-reference.md)でメッセージをメンバー間に分散できますが、まずは単一接続の経路を検証してください。

## ローカルメッセージの検証

まずローカルのEMQXクライアントマシンでサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i event-grid-check-sub -t azure/devices/event-grid-test/messages -q 1
```

ローカルのサブスクリプションとソース接続が確立されるまで待ちます。MQTTX Desktopの別のEvent GridテストクライアントでTLS証明書、認証名、ユニークなクライアントIDを使って接続します。`devices/event-grid-test/messages`に`{"test_id":"event-grid-in-001","temperature":25.6}`をQoS 1、Retainオフでパブリッシュしてください。

ローカルのサブスクライバーが`azure/devices/event-grid-test/messages`でペイロードを受信することを確認します。受信しない場合は、テストクライアントのパブリッシャー権限、EMQXのサブスクライバー権限、再パブリッシュのエラーを確認してください。

## クリーンアップ

クライアントを切断し、受信ルールを無効化してソースを削除します。未使用の場合のみコネクターを削除してください。テストIDを削除する前にネームスペースのセッション設定を確認してください。EMQXルールをクリアしただけではリモートのセッションデータが削除されたとは限りません。

詳細は[Event Gridリファレンス](azure-event-grid-reference.md)および[配信動作](delivery.md)を参照してください。
