---
description: "EMQX の MQTT TLS または双方向 TLS リスナーを設定し、証明書の信頼性とメッセージ配信を確認します。"
---

# TLS と双方向 TLS を有効にする

MQTT TLS リスナーを設定し、証明書検証を有効にした状態でメッセージの送受信を確認します。

<a id="before-you-begin"></a>

## 前提条件

サーバー証明書チェーン、対応する秘密鍵、クライアントの信頼済み証明書バンドルを用意します。サーバー証明書の Subject Alternative Name (SAN) に、クライアントが使用する DNS 名または IP アドレスが含まれている必要があります。ローカルテストの場合は[プライベートテスト用 CA の作成](certificates.md#create-a-private-test-ca)に従ってください。その証明書には `localhost` と `127.0.0.1` が含まれます。

リスナーを使用するすべてのノードで EMQX プロセスが読み取れるパスを使用します。ホストのパスはコンテナ内で自動的に利用できるわけではありません。Docker で TLS ポートをマッピングするか、ロードバランサー経由で公開し、ファイアウォールで許可します。MQTT TLS の一般的なポートは `8883` です。実際に適用されている[リスナー設定](../../guides/configuration/listener.md)を確認してください。

<a id="choose-a-termination-point"></a>

## TLS 終端ポイントを選択する

| デプロイメント | 設定 |
| --- | --- |
| クライアントが EMQX に直接接続する | EMQX がサーバー証明書を提示して TLS を処理します。ブローカーのハンドシェイク負荷を測定し、必要な容量を確保します。 |
| ロードバランサーが TLS を終端する | ロードバランサーが証明書を提示します。EMQX へのバックエンド接続にも TLS を使用するかを決め、信頼できる識別情報の転送を別途設定します。 |

プロキシで TLS を終端しても、バックエンド接続が自動的に暗号化されたり、元のクライアント証明書が EMQX で利用可能になったりするわけではありません。[ロードバランシング](../../guides/cluster/lb.md)を参照してください。

<a id="enable-server-authentication"></a>

## サーバー認証を有効にする

サーバー認証ではクライアントが EMQX の証明書を検証します。EMQX はクライアント証明書を要求しません。クライアントに認証情報の指定が必要な場合は [MQTT 認証](../authentication/index.md)を使用します。

EMQX はポート `8883` にデフォルトの SSL リスナーを提供します。隔離されたテスト環境の外にリスナーを公開する前に、同梱のテスト用証明書を置き換えてください。

1. EMQX ダッシュボードで **Management** -> **Listeners** を開き、SSL リスナーを編集します。
2. **Certificate Source** でサーバー証明書の指定方法を選択します。
   - **Enter Manually**: **TLS Cert** にサーバー証明書チェーンのファイルパス、**TLS Key** に対応する秘密鍵のファイルパスを設定します。関連する各ノードで EMQX が両方のファイルを読み取れる必要があります。
   - **Select from Managed Certs**: バンドルの **Namespace** (グローバルバンドルの場合は `global`) と **Managed Cert Bundle Name** を選択します。必要に応じて **Create Managed Certs** をクリックし、[ダッシュボードでバンドルを作成する](certificates.md#create-a-bundle-in-the-dashboard)に従ってください。複数の証明書については [SNI による選択](certificates.md#multiple-certificates-with-sni)を参照してください。
3. サーバー認証のみを使用する場合、**Verify Peer** と **Force Verify Peer Certificate** は無効のままにします。
4. **Update** をクリックしてリスナー設定を保存します。その後、[メッセージの送受信を確認](#verify-a-message-exchange)します。

ファイルパスを使用する同等の設定は以下のとおりです。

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

ここでの `verify_none` は **EMQX がクライアントを検証するかどうか**を制御します。クライアント側では引き続き EMQX を検証する必要があります。`fail_if_no_peer_cert = true` と組み合わせると EMQX が設定を拒否するため、併用しないでください。

設定ファイルで管理するデプロイメントの場合は、`base.hocon` に設定を記載し、[設定手順](../../guides/configuration/configuration.md)に従って適用します。ダッシュボードや API の設定がこのファイルの設定よりも優先される場合があります。必要な再起動を計画し、その後に有効なリスナー設定を確認してください。

<a id="verify-a-message-exchange"></a>

## メッセージの送受信を確認する

[MQTTX CLI](https://mqttx.app/cli) をインストールします。作業用マシンでサブスクライバーを起動し、サブスクリプションが成功するまで待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-sub --reconnect-period 0 \
  --ca rootCA.crt -t docs/tls -q 1
```

別のターミナルで同じ TLS エンドポイントを経由してパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-pub --reconnect-period 0 \
  --ca rootCA.crt -t docs/tls -q 1 -m 'hello over TLS'
```

サブスクライバーにトピック `docs/tls` とペイロード `hello over TLS` が表示されることを確認します。認証が有効な場合は、両方のクライアントに設定済みの MQTT 認証情報を追加します。このローカルの例以外では、実際のホスト名と信頼済み証明書バンドルを使用してください。

<a id="require-mutual-tls"></a>

## 双方向 TLS を必須にする

クライアント証明書と鍵を発行し、クライアント証明書に署名する CA を EMQX に指定します。ダッシュボードで同じ SSL リスナーを編集します。

1. **Enter Manually** の場合は **CA Cert** に信頼済みクライアント CA バンドルのファイルパスを設定します。**Select from Managed Certs** の場合は、サーバー証明書チェーンと鍵に加えてクライアント CA を含むバンドルを選択します。[ダッシュボードでバンドルを作成する](certificates.md#create-a-bundle-in-the-dashboard)を参照してください。
2. **Verify Peer** と **Force Verify Peer Certificate** を有効にします。
3. **Update** をクリックしてリスナー設定を保存します。

ファイルパスを使用する同等の設定は以下のとおりです。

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

両方のクライアントに証明書と鍵が必要になります。以下のサブスクライバーを起動し、その後別のターミナルでパブリッシャーを実行します。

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

`hello with mTLS` が受信されることを確認します。`--cert` と `--key` を省略して再試行すると TLS 接続は失敗する必要があります。有効なクライアント証明書だけで MQTT のユーザー名、Client ID、トピック権限が決まるわけではありません。[X.509 認証](../../guides/access-control/authn/x509.md)を参照してください。

<a id="use-managed-certificates"></a>

## マネージド証明書を使用する

バンドルを参照する前に作成してください。このグローバルバンドルは上記の 3 つのパスフィールドを置き換えます。双方向 TLS の場合はサーバー証明書チェーン、鍵、クライアント CA を含める必要があります。

```hocon
listeners.ssl.default.ssl_options {
  managed_certs = { bundle_name = "mqtt-server" }
  verify = verify_peer
  fail_if_no_peer_cert = true
}
```

グローバルバンドルの場合は `namespace` を省略します。テナントのバンドルの場合は `tenant-a` などの `namespace` を明示的に追加します。複数のドメインからの選択については[マネージド証明書と SNI](certificates.md#multiple-certificates-with-sni)を参照してください。

<a id="tls-settings-reference"></a>

## TLS 設定リファレンス

| `ssl_options` 以下の設定 | 動作 |
| --- | --- |
| `verify` | `verify_peer` はクライアント証明書を検証し、`verify_none` は検証しません。 |
| `fail_if_no_peer_cert` | `true` の場合はクライアント証明書が必須であり、`verify_peer` と組み合わせる必要があります。`verify_peer` と `false` の組み合わせでは証明書は任意ですが、提示された場合は検証されます。 |
| `versions` | デフォルトの TLS バージョンは `tlsv1.3` と `tlsv1.2` です。MQTT SSL リスナーでは TLS を使用します。DTLS は対応する UDP ゲートウェイで使用します。 |
| `ciphers` | 許可する暗号スイート (任意)。使用する TLS バージョンと証明書に適合するスイートを選択します。別途必要な要件については [PSK](psk.md) を参照してください。 |
| `depth` | 証明書チェーンの最大深度。デフォルトは `10` です。 |
| `password` | 暗号化された鍵のパスフレーズ。`file://` のシークレット参照を使用するとパスフレーズの直接入力を避けられます。関連する各ノードにファイルが存在する必要があります。ファイルの処理と末尾の空白に関するルールは[ファイルからシークレットを読み込む](../../guides/configuration/secret-from-file.md)を参照してください。 |
| `handshake_timeout` | デフォルトは `15s` です。値を増やす前にネットワークと証明書のエラーを確認してください。 |
| `enable_crl_check` | クライアント証明書の[失効チェック](crl.md)。デフォルトは無効です。 |
| `ocsp` | サーバー証明書の [OCSP Stapling](ocsp.md)。デフォルトは無効です。 |

<a id="tls-session-tickets"></a>

### TLS セッションチケット

`session_tickets` のデフォルトは `disabled` です。`stateless` は再開した接続にクライアント証明書の情報を保持せず TLS 1.3 チケットを有効にします。`stateless_with_cert` は証明書に依存する認証のためにその情報を保持します。どちらのモードを有効にする場合も、事前に `node.tls_stateless_tickets_seed` に空でないシークレットを設定し、同じチケットを受け入れる予定のノード間でシードを一貫して管理してください。これらのチケットモードは TLS 1.3 のみに適用されます。TLS 1.2 セッションの再利用は `ssl_options.reuse_sessions` で個別に制御され、デフォルトでは無効 (`false`) です。

これらのモードはクライアントの早期データ (0-RTT) を有効にはしません。TLS ハンドシェイクが完了してから MQTT パケットを送信してください。本番環境で再開を有効にする前に、再接続と証明書に依存する識別情報の処理を検証します。

<a id="troubleshoot-and-clean-up"></a>

## トラブルシューティングとクリーンアップ

| 症状 | 対処方法 |
| --- | --- |
| ホスト名または IP が一致しない | SAN の名前で接続するか、正しい SAN を含む証明書を再発行します。ホスト名検証を有効にしたままにしてください。 |
| 不明な CA / 不完全な証明書チェーン | クライアントに正しいルート信頼済みバンドルを指定し、サーバーのリーフ証明書の後に中間証明書を含めます。 |
| クライアント証明書が必要 | 有効なクライアント証明書と鍵を提示するか、リスナーのクライアント証明書ポリシーを意図的に変更します。 |
| TLS は成功するが MQTT が拒否される | MQTT 認証情報、Client ID ポリシー、トピックの認可を確認します。 |
| ファイルを読み取れない | コンテナのマウント、所有者、権限、各ノードのパスを確認します。 |

Ctrl-C でテスト用サブスクライバーを停止します。本番用の秘密鍵をサンプルディレクトリに置かず、一時的なテスト証明書はテストリスナーから参照されなくなった後で削除してください。
