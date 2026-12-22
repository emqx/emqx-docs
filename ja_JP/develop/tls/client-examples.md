---
description: "MQTT クライアントの信頼設定、ホスト名検証、クライアント証明書を設定し、TLS 接続とメッセージ配信を確認します。"
---

# MQTT クライアントの TLS を設定する

以下のチェックリストで MQTT クライアントの TLS 設定を準備し、各言語の SDK の例に従って証明書の信頼性とメッセージ配信を確認します。ブローカーのエンドポイントが未設定の場合は、[TLS の有効化](enable.md)から始めてください。

<a id="connection-settings"></a>

## 接続設定

MQTT クライアントで以下の設定を行います。リスナーがクライアント証明書を要求しない場合は「片方向 TLS」、要求する場合は「双方向 TLS」の列を参照してください。片方向 TLS ではクライアントのみがサーバー証明書を検証します。双方向 TLS では EMQX もクライアント証明書を検証するため、クライアントは独自の証明書と秘密鍵を指定する必要があります。オプション名は使用するクライアントライブラリによって異なります。

| クライアント設定 | 片方向 TLS | 双方向 TLS |
| --- | --- | --- |
| トランスポートとポート | MQTT over TLS、通常は `8883` | 同左 |
| ホスト名 | サーバー証明書の SAN に記載された DNS 名または IP | 同左 |
| 信頼済み CA | サーバーの証明書チェーンを検証できる CA バンドル | 同左 |
| 証明書とホスト名の検証 | 有効 | 有効 |
| クライアント証明書と秘密鍵 | TLS では不要 | EMQX がクライアント証明書を必須とする場合は必要 |
| MQTT ユーザー名とパスワード | EMQX で設定されている場合は指定 | MQTT 認証で要求される場合は指定 |

ブラウザーアプリケーションでは [WSS](../connect-emqx/mqtt-over-websocket.md) を使用します。ブラウザーの信頼設定はブラウザーまたは OS に依存します。通常、JavaScript は Node.js のように任意の CA ファイルやクライアント秘密鍵を指定できません。

<a id="language-examples"></a>

## 各言語の例

使用する言語の例を選択し、SDK の TLS オプションに上記チェックリストの設定を適用します。

| 言語 | 参照先 | TLS 設定 |
| --- | --- | --- |
| Python | [Paho Python](../connect-emqx/python.md) | `connect()` の前に `tls_set()` を設定し、ホスト名検証を有効にしたままにします。 |
| JavaScript / Node.js | [MQTT.js](../connect-emqx/javascript.md) | `mqtts://`、CA の信頼設定、必要に応じて `cert`/`key` を使用します。無効な証明書の拒否を無効にしないでください。 |
| Java | [Paho Java](../connect-emqx/java.md) | 選択した Paho パッケージに対応する SSL ソケットファクトリーまたはトラストストアを設定します。 |
| Go | [Paho Go](../connect-emqx/go.md) | 信頼済みルート証明書と必要に応じてクライアント識別情報を `tls.Config` に設定します。 |
| C | [Paho C](../connect-emqx/c.md) | TLS サポートを組み込んでビルドし、クライアントライブラリの SSL オプションを設定します。 |

その他の言語やプラットフォームについては、[MQTT-Client-Examples](https://github.com/emqx/MQTT-Client-Examples) のサンプルプロジェクトを参照してください。外部プロジェクトを使用する前に認証情報と依存関係のバージョンを調整し、TLS 設定を確認してください。

- [Android](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Android)
- [Csharp-MqttNet](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Csharp-MqttNet)
- [ESP32](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-ESP32)
- [ESP8266](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-ESP8266)
- [Electron](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Electron)
- [Flutter](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Flutter)
- [Go](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Go)
- [Java](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Java)
- [PHP](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-PHP)
- [Qt](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Qt)
- [SpringBoot](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-SpringBoot)
- [Vue.js](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Vue.js)
- [swift](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-swift)

<a id="verify-both-trust-and-delivery"></a>

## 信頼性と配信の両方を確認する

1. 期待されるホスト名と CA バンドルを使用して接続します。
2. テスト用トピックをサブスクライブし、サブスクリプションが受け入れられるまで待ちます。
3. 識別可能なペイロードをパブリッシュし、サブスクライバーが受信することを確認します。
4. 信頼されていない CA または一致しないホスト名で再度接続を試します。TLS 接続は失敗する必要があります。
5. 双方向 TLS が要求される場合、クライアント証明書なしで再度接続を試します。接続は失敗する必要があります。

[MQTTX の TLS コマンド](enable.md#verify-a-message-exchange)を使用してブローカー設定とアプリケーションコードを切り分けます。証明書検証を無効にした場合にのみ接続できるアプリケーションは、この確認に合格していません。
