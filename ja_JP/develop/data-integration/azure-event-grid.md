---
description: "ローカルの MQTT ペイロードを Event Grid の MQTT 名前空間の devices/emqx-docs/messages にパブリッシュします。"
---

# MQTT メッセージを Azure Event Grid に送信する

ローカルの MQTT ペイロードを Event Grid の MQTT 名前空間の `devices/emqx-docs/messages` にパブリッシュします。

<a id="before-you-begin"></a>

## 前提条件

- MQTT が有効な Azure Event Grid 名前空間を用意します。Azure ポータルから実際の MQTT エンドポイントをコピーしてください。名前のパターンを推測して作成しないでください。
- この手順では **X.509 クライアント認証**を使用します。クライアント証明書と秘密鍵を用意し、名前空間の認証設定に従ってクライアント ID または CA チェーンを登録し、トピック空間とパブリッシャー／サブスクライバーのアクセス許可バインドを設定します。[Microsoft の証明書認証の設定](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-certificate-chain-client-authentication)を参照してください。
- EMQX の接続セッションを置き換えないよう、認証済みのテストクライアントを別途用意します。名前空間のクライアント認証名と、互いに異なるクライアント ID を使用します。
- EMQX Enterprise 6.3 を使用します。EMQX ノードから TCP ポート `8883` で Event Grid の MQTT エンドポイントにアクセスできるようにします。以下の MQTTX のローカルコマンドでは EMQX のアドレスを `127.0.0.1:1883` としています。必要に応じてローカルリスナーの認証情報と TLS 設定を指定してください。

<a id="create-the-connector"></a>

## コネクターを作成する

**Integration -> Connectors** で、`my-event-grid` という名前の **Azure Event Grid** コネクターを作成します。

| フィールド | 値 |
| --- | --- |
| Server Host | 名前空間の MQTT エンドポイントとポート `8883` |
| MQTT Version | この例では `5.0` |
| Username | 別の認証名の取得元を設定している場合を除き、登録済みのクライアント認証名 |
| Password | この X.509 認証では空欄のままにする |
| Enable TLS | 有効。サーバーの信頼設定、クライアント証明書およびその秘密鍵を設定する |
| Clean Start | 独立したテストのため有効にする |
| Connection Pool Size | 初回のテストでは `1` |

固定のセッション名が必要な場合は **Static ClientId Entries** を使用します。実際の EMQX ノードを割り当て、一意のクライアント ID を選択し、そのエントリーのユーザー名に認証名を設定します。静的エントリーが存在する場合は明示的に割り当てられたノードのみが接続します。セッション数が名前空間の上限を超えないようにしてください。

**Test Connectivity** をクリックし、続いて **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。認証、セッションの上限、対応する MQTT 機能については[設定リファレンス](azure-event-grid-reference.md)を参照してください。

<a id="create-the-sending-rule"></a>

## 送信用のルールを作成する

**Integration -> Rules** で `mqtt-to-event-grid` を作成します。

```sql
SELECT * FROM "t/#"
```

**Action Outputs -> Azure Event Grid -> Create Action** を選択してアクションを追加し、`event-grid-send` という名前を付けて次のように設定します。

| フィールド | 値 |
| --- | --- |
| Connector | `my-event-grid` |
| Topic | `devices/emqx-docs/messages` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

アクションを作成してルールを保存します。Event Grid は QoS 0 と 1 に対応しています。受信した QoS 2 のメッセージをそのまま転送しないでください。リモートのトピックは EMQX のクライアント ID に対応するパブリッシャーのアクセス許可バインドの対象である必要があります。

<a id="verify-the-remote-message"></a>

## リモートメッセージを確認する

MQTTX Desktop を Event Grid の別個のテストクライアントとして設定します。エンドポイントのポートを `8883` に設定し、MQTT over TLS を使用します。また、必要な場合はユーザー名にクライアント認証名を指定し、異なるクライアント ID と、そのクライアントの証明書および秘密鍵を使用します。QoS 1 で `devices/emqx-docs/messages` をサブスクライブし、サブスクリプションの確認を待ちます。

**ローカルの EMQX クライアントマシン**でパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-grid-out-001","temperature":25.6}'
```

Event Grid のテストクライアントがこのペイロードを受信したことを確認します。Azure ポータルのカウンターだけでは、ペイロードが配信されたことを確認できません。接続できてもメッセージが届かない場合は、両方のクライアントのトピック空間のアクセス許可バインドと Sink の実際のトピックを確認してください。

<a id="clean-up"></a>

## クリーンアップ

テストクライアントを切断し、ルールを無効にしてテスト用のアクションを削除します。受信経路でも使用する場合はコネクターを保持します。テスト専用のクライアント、証明書、トピックのアクセス許可、名前空間リソースは通常の Azure の手順に従って削除します。

次のステップ：[Event Grid の MQTT メッセージを受信する](azure-event-grid-receive.md)、または[配信動作](delivery.md)を参照してください。
