---
description: "MQTTX CLI をローカルの EMQX ブローカーに接続し、MQTT 接続が成功することを確認します。"
---

# クライアントを接続する

MQTTX CLI をローカルの EMQX ブローカーに接続し、接続が成功することを確認します。接続の成功だけではトピックへのアクセス権限やメッセージ配信を確認できません。メッセージ配信をテストするには、[パブリッシュとサブスクライブ](publish-subscribe.md)に進んでください。

<a id="prerequisites"></a>

## 前提条件

- [クイックスタート](quick-start.md)を完了し、ローカルブローカーの起動と MQTTX CLI のインストールを行います。ブローカーは起動したままにします。
- 接続テストを始める前に、以前のテストで起動したサブスクライバーがあれば Ctrl+C で停止します。

この例では、認証情報なしでローカルの MQTT 接続を受け付ける一時的なクイックスタート用ブローカーを使用します。学習手順の後半で認証を追加する前に、基本的な練習を完了してください。セキュリティ保護された環境では、その環境に必要な認証情報と TLS 設定を使用します。

<a id="connection-settings"></a>

## 接続設定

ローカルのクイックスタート用ブローカーに以下の設定を使用します。

| 設定 | 値 | CLI オプション |
| --- | --- | --- |
| ブローカーのアドレス | `127.0.0.1` | `-h 127.0.0.1` |
| ホストポート | `1883` | `-p 1883` |
| トランスポート | MQTT over TCP（TLS なし） | `-l mqtt` |
| MQTT バージョン | MQTT 5.0 | `-V 5.0` |
| クライアント ID | `docs-connect` | `-i docs-connect` |
| ユーザー名とパスワード | このローカルブローカーでは不要 | 認証情報のオプションを省略します。 |

クイックスタートで MQTT のホストポートを変更した場合は、`1883` をそのポートに置き換えてください。コマンドは手元のコンピューターで実行します。コンテナ内での `127.0.0.1` はそのコンテナ自体を指します。

トランスポートの互換性、クライアント ID の選択、認証、TLS、Keep Alive の概念については [MQTT の接続設定](../develop/mqtt/basics.md#mqtt-connection-settings)を参照してください。

<a id="connect-and-verify"></a>

## 接続と確認

1. 手元のコンピューターで次のコマンドを実行します。

   ```bash
   mqttx conn -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-connect
   ```

2. MQTTX に **Connected** が表示されるまで待ちます。接続に失敗した場合は、[接続の確認事項](../develop/clients/test-clients.md#if-the-message-does-not-arrive)を参照してください。
3. [任意] EMQX Dashboard を開き、**Monitoring** -> **Clients** に移動します。CLI クライアントが接続されている間にクライアント ID `docs-connect` を探し、対象のブローカーに到達していることを確認します。
4. Ctrl+C でクライアントを切断してから、個別のパブリッシャーとサブスクライバーを使用する手順に進みます。

<a id="continue-learning"></a>

## 学習を続ける

次に、2 つのクライアントを使用して[パブリッシュとサブスクライブ](publish-subscribe.md)を行い、受信したメッセージを確認します。

GUI クライアントについては [MQTTX Desktop](../develop/clients/test-clients.md#test-with-mqttx-desktop) を参照してください。ブラウザーでのテストについては、WebSocket リスナーとブラウザーの要件を含む [MQTTX Web](../develop/clients/test-clients.md#test-with-mqttx-web) を参照してください。

クライアントライブラリを使用してアプリケーションを接続するには、[開発者ガイド](../develop/connect-emqx/introduction.md)に進んでください。
