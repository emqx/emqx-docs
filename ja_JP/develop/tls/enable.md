---
description: "EMQXでMQTT TLSまたは相互TLSリスナーを設定し、証明書の信頼性とメッセージ配信を検証します。"
---

# TLSおよび相互TLSの有効化

MQTT TLSリスナーを設定し、証明書検証を有効にした状態でメッセージ交換を検証します。

## はじめに

サーバー証明書チェーン、その秘密鍵、およびクライアントの信頼バンドルを準備してください。サーバー証明書のSubject Alternative Name（SAN）には、クライアントが使用するDNS名またはIPアドレスを含める必要があります。ローカルテストの場合は、[プライベートテストCAの作成](certificates.md#create-a-private-test-ca)に従ってください。作成した証明書には`localhost`および`127.0.0.1`が含まれます。

リスナーを使用するすべてのノードでEMQXプロセスが読み取れるパスを使用してください。ホストパスはコンテナ内で自動的に利用可能にはなりません。Docker経由でTLSポートをマッピングするか、ロードバランサーで公開し、ファイアウォールで許可してください。通常のMQTT TLSポートは`8883`です。実際の[リスナー設定](../../guides/configuration/listener.md)を確認してください。

## 終端ポイントの選択

| デプロイメント | 設定内容 |
| --- | --- |
| クライアントが直接EMQXに接続 | EMQXがサーバー証明書を提示しTLSを処理します。ブローカーのハンドシェイク負荷やサイズを測定してください。 |
| ロードバランサーでTLSを終端 | ロードバランサーが証明書を提示します。バックエンドのEMQXへの接続もTLSにするかどうかを決め、信頼されたIDの転送を別途設定してください。 |

プロキシでTLSを終端しても、バックエンドの接続が自動的に暗号化されるわけではなく、元のクライアント証明書がEMQXに渡るわけでもありません。[ロードバランシング](../../guides/cluster/lb.md)を参照してください。

## サーバー認証の有効化

サーバー認証では、クライアントがEMQXの証明書を検証します。EMQXはクライアント証明書を必須としません。クライアントに認証情報の提供を求める場合は、[MQTT認証](../authentication/index.md)を使用してください。

EMQXはポート`8883`でデフォルトのSSLリスナーを提供しています。テスト用のバンドル済み証明書は、隔離されたテスト環境外でリスナーを公開する前に必ず置き換えてください。

1. EMQXダッシュボードで **管理** -> **リスナー** を開き、SSLリスナーを編集します。
2. **証明書ソース**でサーバー証明書の提供方法を選択します：
   - **手動入力**：**TLS証明書**にサーバー証明書チェーンのファイルパス、**TLSキー**に秘密鍵のファイルパスを設定します。両ファイルは関連する各ノードでEMQXが読み取れる必要があります。
   - **管理証明書から選択**：バンドルの**ネームスペース**（グローバルバンドルの場合は`global`）と**管理証明書バンドル名**を選択します。必要に応じて**管理証明書を作成**をクリックし、[ダッシュボードでのバンドル作成](certificates.md#create-a-bundle-in-the-dashboard)に従ってください。複数証明書の場合は[SNI選択](certificates.md#multiple-certificates-with-sni)を参照してください。
3. サーバーのみの認証の場合は、**ピア検証**および**ピア証明書の強制検証**は無効のままにします。
4. **更新**をクリックしてリスナー設定を保存し、[メッセージ交換の検証](#verify-a-message-exchange)を行います。

同等のパスベース設定は以下の通りです：

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  ssl_options {
    certfile = "etc/certs/server.crt"
    keyfile = "etc/certs/server.key"
    verify = verify_none
    fail_if_no_peer_cert = false
  }
}
```

ここでの`verify_none`は**EMQXがクライアントを検証しない**ことを制御します。クライアントは引き続きEMQXを検証する必要があります。`fail_if_no_peer_cert = true`と組み合わせないでください。EMQXはその組み合わせを拒否します。

ファイル管理型のデプロイメントでは、設定を`base.hocon`に配置し、[設定ワークフロー](../../guides/configuration/configuration.md)を適用してください。ダッシュボードやAPIのオーバーライドはこのファイルより優先される場合があります。必要な再起動を計画し、設定が反映されているか確認してください。

## メッセージ交換の検証

[MQTTX CLI](https://mqttx.app/cli)をインストールします。コンピューターでサブスクライバーを起動し、サブスクリプションの成功を待ちます：

```bash
mqttx sub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-sub --reconnect-period 0 \
  --ca rootCA.crt -t docs/tls -q 1
```

別のターミナルで、同じTLSエンドポイントにパブリッシュします：

```bash
mqttx pub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-pub --reconnect-period 0 \
  --ca rootCA.crt -t docs/tls -q 1 -m 'hello over TLS'
```

サブスクライバーはトピック`docs/tls`とペイロード`hello over TLS`を表示するはずです。認証が有効な場合は、両クライアントに設定したMQTT認証情報を追加してください。このローカル例以外では、実際のホスト名と信頼バンドルを使用してください。

## 相互TLSの必須化

クライアント証明書と秘密鍵を発行し、クライアント証明書を発行するCAをEMQXに提供します。ダッシュボードで同じSSLリスナーを編集します：

1. **手動入力**の場合は、**CA証明書**に信頼するクライアントCAバンドルのファイルパスを設定します。**管理証明書から選択**の場合は、サーバー証明書チェーンとキーに加えてクライアントCAを含むバンドルを選択してください。[ダッシュボードでのバンドル作成](certificates.md#create-a-bundle-in-the-dashboard)を参照してください。
2. **ピア検証**および**ピア証明書の強制検証**を有効にします。
3. **更新**をクリックしてリスナー設定を保存します。

同等のパスベース設定は以下の通りです：

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  ssl_options {
    certfile = "etc/certs/server.crt"
    keyfile = "etc/certs/server.key"
    cacertfile = "etc/certs/rootCA.crt"
    verify = verify_peer
    fail_if_no_peer_cert = true
  }
}
```

両クライアントは証明書と秘密鍵を必要とします。まずこのサブスクライバーを起動し、別のターミナルで以下のパブリッシャーを実行します：

```bash
mqttx sub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-sub --reconnect-period 0 \
  --ca rootCA.crt --cert client.crt --key client.key \
  -t docs/tls -q 1
```

```bash
mqttx pub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-pub --reconnect-period 0 \
  --ca rootCA.crt --cert client.crt --key client.key \
  -t docs/tls -q 1 -m 'hello with mTLS'
```

`hello with mTLS`が表示されるはずです。`--cert`および`--key`なしで繰り返すとTLS接続は失敗します。有効なクライアント証明書だけでは、MQTTのユーザー名、クライアントID、トピック権限は定義されません。[X.509認証](../../guides/access-control/authn/x509.md)を参照してください。

## 管理証明書の利用

参照前にバンドルを作成してください。このグローバルバンドルは前述の3つのパスフィールドに代わり、相互TLS用にサーバー証明書チェーン、秘密鍵、クライアントCAを含む必要があります：

```hocon
listeners.ssl.default.ssl_options {
  managed_certs = { bundle_name = "mqtt-server" }
  verify = verify_peer
  fail_if_no_peer_cert = true
}
```

グローバルバンドルの場合は`namespace`を省略します。テナントバンドルの場合は明示的に`namespace`（例：`tenant-a`）を指定します。複数ドメインの選択については[管理証明書とSNI](certificates.md#multiple-certificates-with-sni)を参照してください。

## TLS設定リファレンス

| `ssl_options`の設定 | 動作 |
| --- | --- |
| `verify` | `verify_peer`はクライアント証明書を検証し、`verify_none`は検証しません。 |
| `fail_if_no_peer_cert` | `true`はクライアント証明書を必須とし、`verify_peer`と組み合わせる必要があります。`verify_peer`と`false`の場合は証明書は任意ですが、提供された場合は検証されます。 |
| `versions` | デフォルトのTLSバージョンは`tlsv1.3`と`tlsv1.2`です。MQTT SSLリスナーはTLSを使用し、DTLSはUDPゲートウェイでサポートされます。 |
| `ciphers` | オプションの許可された暗号スイート。TLSバージョンと証明書に適合したスイートを選択してください。[PSK](psk.md)の別要件も参照。 |
| `depth` | 証明書チェーンの最大深度。デフォルトは`10`です。 |
| `password` | 暗号化された秘密鍵のパスフレーズ。`file://`によるシークレット参照はインラインパスフレーズを避け、各ノードにファイルが存在する必要があります。[ファイルからのシークレット読み込み](../../guides/configuration/secret-from-file.md)を参照してください。 |
| `handshake_timeout` | デフォルトは`15秒`。ネットワークや証明書エラーを確認してから増加させてください。 |
| `enable_crl_check` | クライアント証明書の[失効チェック](crl.md)。デフォルトは無効。 |
| `ocsp` | サーバー証明書の[OCSPステープリング](ocsp.md)。デフォルトは無効。 |

### TLSセッションチケット

`session_tickets`のデフォルトは`disabled`です。`stateless`はTLS 1.3チケットを有効にしますが、再開接続でクライアント証明書情報は保持しません。`stateless_with_cert`は証明書依存の認証のために情報を保持します。いずれのモードも有効にする前に、`node.tls_stateless_tickets_seed`に空でないシークレットを設定し、同じチケットを受け入れるノード間でシードを一貫して管理してください。これらのモードはTLS 1.3にのみ適用されます。TLS 1.2のセッション再利用は`ssl_options.reuse_sessions`で別途制御され、デフォルトは無効（`false`）です。

これらのモードはクライアントの早期データ（0-RTT）を有効にしません。TLSハンドシェイク完了後にMQTTパケットを送信してください。再接続や証明書依存のID処理を検証してから、本番環境での再開を有効にしてください。

## トラブルシューティングとクリーンアップ

| 症状 | 対応 |
| --- | --- |
| ホスト名またはIPが一致しない | SANに含まれる名前で接続するか、正しいSANで証明書を再発行してください。ホスト名検証は有効のままにしてください。 |
| 不明なCA／チェーン不完全 | クライアントに正しいルート信頼バンドルを渡し、サーバーリーフ証明書の後に中間証明書を含めてください。 |
| クライアント証明書が必要 | 有効なクライアント証明書と秘密鍵を提示するか、リスナーのクライアント証明書ポリシーを意図的に変更してください。 |
| TLSは成功するがMQTTが拒否される | MQTT認証情報、クライアントIDポリシー、トピック認可を確認してください。 |
| ファイルが読み取れない | コンテナのマウント、所有権、権限、各ノードのパスを確認してください。 |

テスト用サブスクライバーはCtrl-Cで停止してください。本番環境では秘密鍵を例示ディレクトリに置かず、テストリスナーが参照しなくなったら使い捨てのテスト証明書は削除してください。
