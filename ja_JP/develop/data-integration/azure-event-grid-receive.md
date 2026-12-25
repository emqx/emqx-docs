---
description: "Event GridのMQTTメッセージをサブスクライブし、EMQX環境内のazure/以下にパブリッシュし直します。"
---

# Azure Event GridのメッセージをMQTTで受信する

Event GridのMQTTメッセージをサブスクライブし、EMQX環境内の`azure/`以下にパブリッシュし直します。

## はじめに

- MQTTが有効化されたAzure Event Gridのネームスペースを準備してください。Azureポータルから実際のMQTTエンドポイントをコピーし、推測した命名規則から構築しないでください。
- このタスクでは**X.509クライアント認証**を使用します。クライアント証明書と秘密鍵をプロビジョニングし、ネームスペースの認証設定に応じてクライアントIDまたはCAチェーンを登録し、トピックスペースおよびパブリッシャー／サブスクライバーの権限バインディングを設定してください。詳細は[Microsoftの証明書認証セットアップ](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-certificate-chain-client-authentication)を参照してください。
- EMQX接続のセッションを置き換えないよう、別の認証済みテストクライアントを用意してください。ネームスペースのクライアント認証名と異なるクライアントIDを使用します。
- EMQX Enterprise 6.3を使用し、ノードがTCPポート`8883`のEvent Grid MQTTエンドポイントに到達できるようにしてください。以下のMQTTXローカルコマンドはEMQXが`127.0.0.1:1883`で動作している前提です。必要に応じてローカルリスナーの認証情報やTLS設定を指定してください。

## コネクターの作成

**Integration -> Connectors**で、`my-event-grid`という名前の**Azure Event Grid**コネクターを作成します。

| フィールド | 値 |
| --- | --- |
| Server Host | ネームスペースのMQTTエンドポイント（ポート`8883`付き） |
| MQTT Version | この例では`5.0` |
| Username | 登録済みのクライアント認証名（別の認証名ソースを設定していない場合） |
| Password | このX.509フローでは空欄 |
| Enable TLS | 有効。サーバートラスト、クライアント証明書、秘密鍵を設定 |
| Clean Start | 独立テスト用に有効 |
| Connection Pool Size | 最初のテストは`1` |

安定したセッション名が必要な場合は**Static ClientId Entries**を使用してください。実際のEMQXノードにエントリーを割り当て、異なるクライアントIDを選択し、そのエントリーのユーザー名を認証名に設定します。静的エントリーがある場合は明示的に割り当てられたノードのみが接続します。セッション数はネームスペースの上限内に収めてください。

**Test Connectivity** を実行し、問題がなければ **Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。[リファレンス](azure-event-grid-reference.md)には認証、セッション制限、対応MQTT機能の詳細があります。

## ソースとルールの作成

1. **Integration -> Rules**で`event-grid-to-mqtt`を作成します。
2. **Data Inputs**のデフォルトのMessage入力を削除し、**Add Input -> Azure Event Grid -> Create Source**を選択します。
3. ソース名を`event-grid-in`にし、`my-event-grid`を選択します。
4. **Topic**に`devices/event-grid-test/messages`、**QoS**に`1`を設定します。EMQXのIDはこのトピックスペースのサブスクライブ権限を持っている必要があります。送信元タスクと重複しないトピックを使い、フィードバックを防止してください。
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

ルールを保存します。複数のソース接続がある場合は[共有サブスクリプション](azure-event-grid-reference.md)でメッセージをメンバー間に分散可能ですが、まずは単一接続の経路を検証してください。

## ローカルメッセージの検証

まずローカルのEMQXクライアントマシンでサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i event-grid-check-sub -t azure/devices/event-grid-test/messages -q 1
```

ローカルのサブスクリプションとソース接続が確立されるまで待ちます。MQTTX Desktopの別のEvent GridテストクライアントをTLS証明書、認証名、ユニークなクライアントIDで接続します。`devices/event-grid-test/messages`に`{"test_id":"event-grid-in-001","temperature":25.6}`をQoS 1、Retainオフでパブリッシュしてください。

ローカルのサブスクライバーが`azure/devices/event-grid-test/messages`のペイロードを受信することを確認します。受信できない場合は、テストクライアントのパブリッシャー権限、EMQXのサブスクライバー権限、Republishのエラーを確認してください。

## クリーンアップ

クライアントを切断し、受信ルールを無効化してソースを削除します。未使用の場合のみコネクターを削除してください。テスト用IDを削除する前にネームスペースのセッション設定を確認してください。EMQXルールのクリアだけではリモートセッションデータが削除されたとは限りません。

詳細は[Event Gridリファレンス](azure-event-grid-reference.md)および[配信動作](delivery.md)を参照してください。
