---
description: "Event GridのMQTTメッセージをサブスクライブし、EMQX環境のazure/配下に再パブリッシュします。"
---

# Azure Event GridのメッセージをMQTTで受信する

Event GridのMQTTメッセージをサブスクライブし、EMQX環境の `azure/` 配下に再パブリッシュします。

<a id="before-you-begin"></a>

## 前提条件

- MQTTが有効になっているAzure Event Gridネームスペースを準備します。Azureポータルから実際のMQTTエンドポイントをコピーしてください。推測した命名パターンからエンドポイントを組み立てないでください。
- この手順では **X.509クライアント認証** を使用します。クライアント証明書と秘密鍵を準備し、ネームスペースの認証設定に従ってクライアントIDまたはCAチェーンを登録し、トピックスペースとパブリッシャー／サブスクライバーの権限バインディングを設定してください。[Microsoftの証明書認証の設定](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-certificate-chain-client-authentication)を参照してください。
- EMQX接続のセッションを置き換えないよう、認証済みの独立したテストクライアントを準備します。ネームスペースのクライアント認証名を使用し、異なるクライアントIDを設定してください。
- EMQX Enterprise 6.3を使用します。EMQXノードからTCPポート `8883` でEvent GridのMQTTエンドポイントにアクセスできるようにしてください。以下のMQTTXローカルコマンドは `127.0.0.1:1883` でEMQXが動作していることを前提としています。必要に応じてローカルリスナーの認証情報とTLS設定を指定してください。

<a id="create-the-connector"></a>

## コネクターの作成

**Integration -> Connectors** で `my-event-grid` という名前の **Azure Event Grid** コネクターを作成します。

| フィールド | 値 |
| --- | --- |
| Server Host | ネームスペースのMQTTエンドポイントとポート `8883` |
| MQTT Version | この例では `5.0` |
| Username | 別の認証名の取得元が設定されていない限り、登録済みのクライアント認証名 |
| Password | このX.509認証の手順では空欄にします。 |
| Enable TLS | 有効にし、サーバーの信頼設定、クライアント証明書とその秘密鍵を設定します。 |
| Clean Start | この独立したテストでは有効にします。 |
| Connection Pool Size | 最初のテストでは `1` |

安定したセッション名が必要な場合は **Static ClientId Entries** を使用します。実際に接続するEMQXノードにエントリを割り当て、一意のクライアントIDを指定し、そのエントリのユーザー名をクライアント認証名に設定してください。静的エントリがある場合は、明示的に割り当てられたノードのみが接続します。セッション数がネームスペースの上限を超えないようにしてください。

**Test Connectivity** を実行してから **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。認証、セッション数の上限、対応するMQTTの機能については[リファレンス](azure-event-grid-reference.md)を参照してください。

<a id="create-the-source-and-rule"></a>

## Sourceとルールの作成

1. **Integration -> Rules** で `event-grid-to-mqtt` を作成します。
2. **Data Inputs** のデフォルトのMessage入力を削除し、**Add Input -> Azure Event Grid -> Create Source** を選択します。
3. Source名を `event-grid-in` に設定し、`my-event-grid` を選択します。
4. **Topic** を `devices/event-grid-test/messages`、**QoS** を `1` に設定します。EMQXのIDには、このトピックスペースのサブスクライバー権限が必要です。フィードバックを防ぐため、送信手順で使用するトピックと重複しないものを使用してください。
5. Sourceを作成し、次の内容を確認します。

```sql
SELECT * FROM "$bridges/azure_event_grid:event-grid-in"
```

**Action Outputs** で **Republish** を追加します。

| フィールド | 値 |
| --- | --- |
| Topic | `azure/${topic}` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

ルールを保存します。Sourceの接続が複数ある場合は、[共有サブスクリプション](azure-event-grid-reference.md)でメンバー間にメッセージを分散できます。まずは単一接続の経路を検証してください。

<a id="verify-the-local-message"></a>

## ローカルメッセージの検証

まず、ローカルのEMQXクライアントが稼働するマシンでサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i event-grid-check-sub -t azure/devices/event-grid-test/messages -q 1
```

ローカルのサブスクリプションとSourceの接続が確立するまで待ちます。MQTTX Desktopで独立したEvent Gridテストクライアントを、TLS証明書、認証名、一意のクライアントIDを使用して接続します。`{"test_id":"event-grid-in-001","temperature":25.6}` を `devices/event-grid-test/messages` にQoS 1、Retain無効でパブリッシュします。

**ローカル**のサブスクライバーが `azure/devices/event-grid-test/messages` でペイロードを受信することを確認します。受信しない場合は、テストクライアントのパブリッシャー権限、EMQXのサブスクライバー権限、Republishのエラーを確認してください。

<a id="clean-up"></a>

## クリーンアップ

クライアントを切断し、受信ルールを無効化してSourceを削除します。コネクターは未使用の場合にのみ削除してください。テスト用IDを削除する前にネームスペースのセッション設定を確認します。EMQXのルールを削除しただけでは、リモート側のセッションデータが削除されたことにはなりません。

[Event Gridリファレンス](azure-event-grid-reference.md)と[配信動作](delivery.md)も参照してください。
