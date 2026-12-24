---
description: "MQTTクライアントの信頼設定、ホスト名検証、クライアント証明書を構成し、TLS接続とメッセージ配信を検証します。"
---

# MQTTクライアントでのTLS設定

以下の設定チェックリストを使用してMQTTクライアントのTLS設定を準備し、言語別SDKの例に従って証明書の信頼性とメッセージ配信を検証してください。ブローカーのエンドポイントが準備できていない場合は、まず[Enable TLS](enable.md)をご参照ください。

## 接続設定

MQTTクライアントで以下の設定を行います。リスナーがクライアント証明書を必要としない場合は「片方向TLS」の列を、必要とする場合は「相互TLS」の列を参照してください。片方向TLSではクライアントのみがサーバーの証明書を検証します。相互TLSではEMQXがクライアント証明書も検証するため、クライアントは自身の証明書と秘密鍵を提供する必要があります。具体的なオプション名はクライアントライブラリによって異なります。

| クライアント設定 | 片方向TLS | 相互TLS |
| --- | --- | --- |
| トランスポートとポート | TLS経由のMQTT、一般的に`8883` | 同じ |
| ホスト名 | サーバー証明書のSANに記載されたDNS名またはIP | 同じ |
| 信頼されたCA | サーバーチェーンを検証するCA信頼バンドル | 同じ |
| 証明書とホスト名の検証 | 有効 | 有効 |
| クライアント証明書と秘密鍵 | TLSで不要 | EMQXがクライアント証明書を強制する場合に必要 |
| MQTTユーザー名/パスワード | EMQXで設定されている場合は指定 | MQTT認証が必要な場合は指定 |

ブラウザアプリケーションの場合は[WSS](../connect-emqx/mqtt-over-websocket.md)を使用してください。ブラウザの信頼はブラウザやOSに依存し、JavaScriptは通常Node.jsのように任意のCAファイルやクライアント秘密鍵を提供できません。

## 言語別例

言語に応じた例を選択し、上記のチェックリストの設定をSDKのTLSオプションで適用してください。

| 言語 | 開始はこちら | TLS設定 |
| --- | --- | --- |
| Python | [Paho Python](../connect-emqx/python.md) | `connect()`の前に`tls_set()`を設定し、ホスト名検証を有効に保つ。 |
| JavaScript / Node.js | [MQTT.js](../connect-emqx/javascript.md) | `mqtts://`を使用し、CA信頼と任意の`cert`/`key`を指定。証明書拒否を無効にしない。 |
| Java | [Paho Java](../connect-emqx/java.md) | 選択したPahoパッケージのSSLソケットファクトリ／トラストストアを設定。 |
| Go | [Paho Go](../connect-emqx/go.md) | 信頼されたルートと任意のクライアントIDを含む`tls.Config`を設定。 |
| C | [Paho C](../connect-emqx/c.md) | TLSサポートをビルドし、クライアントライブラリのSSLオプションを設定。 |

その他の言語やプラットフォームについては、[MQTT-Client-Examples](https://github.com/emqx/MQTT-Client-Examples)リポジトリをご参照ください。認証情報や依存関係のバージョンを適宜調整し、TLS設定を検証した上で外部プロジェクトを使用してください。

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

## 信頼性と配信の検証

1. 期待するホスト名とCAバンドルで接続します。  
2. テスト用トピックをサブスクライブし、サブスクライブの承認を待ちます。  
3. 識別可能なペイロードをパブリッシュし、サブスクライバーが受信することを確認します。  
4. 信頼されていないCAやホスト名不一致の場合で繰り返し、TLS接続が失敗することを確認します。  
5. 相互TLSが必要な場合は、クライアント証明書なしで繰り返し接続し、失敗することを確認します。

[MQTTX TLSコマンド](enable.md#verify-a-message-exchange)を使用して、ブローカー設定とアプリケーションコードを切り離して検証してください。証明書検証を無効にしてから接続するアプリケーションは、この検証に合格していません。
