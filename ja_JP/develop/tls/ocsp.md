---
description: "EMQX の MQTT TLS リスナーで OCSP Stapling を設定し、サーバー証明書の状態を示すレスポンスを確認します。"
---

# サーバー証明書の OCSP レスポンスを添付する

EMQX がサーバー証明書の OCSP レスポンスを取得して TLS ハンドシェイクに含めるよう設定します。これによりクライアントが**サーバー**証明書の失効状態を確認できます。失効した**クライアント**証明書を拒否するには [CRL チェック](crl.md)を使用します。

<a id="before-you-begin"></a>

## 前提条件

OCSP Stapling は EMQX Enterprise 5.0.3 以降の MQTT `ssl` リスナーでサポートされています。WSS リスナーと QUIC リスナーはこのオプションをサポートしていません。

サーバー証明書と秘密鍵、発行元 CA の証明書、アクセス可能な OCSP レスポンダーの URL を用意します。証明書の Authority Information Access 拡張でレスポンダーを特定できる場合があります。この設定ではサーバーの `certfile` を明示的に指定する必要があります。OCSP Stapling が有効な場合、マネージド証明書リストによる動的選択は拒否されます。

<a id="configure-the-listener"></a>

## リスナーを設定する

**Management** -> **Listeners** で SSL リスナーを編集し、**Enable OCSP Stapling** を有効にします。以下の項目を設定して保存します。

![OCSP Stapling の設定](./assets/OCSP.png)

図は設定例です。更新間隔は 15 分に設定されています。

- **OCSP Responder URL**：OCSP レスポンダーサービスの URL。
- **OCSP Issuer Certificate**：サーバー証明書を発行した CA の証明書（PEM 形式）。
- **OCSP Refresh Interval**：新しい OCSP レスポンスを取得する間隔。デフォルトは 5 分です。
- **OCSP Refresh HTTP Timeout**：OCSP リクエストのタイムアウト。デフォルトは 15 秒です。

設定ファイルを使用する場合の同等の設定を以下に示します。証明書のパスとレスポンダー URL を置き換えてから、[設定手順](../../guides/configuration/configuration.md)に従って適用します。

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  ssl_options {
    certfile = "etc/certs/server.crt"
    keyfile = "etc/certs/server.key"
    verify = verify_none
    fail_if_no_peer_cert = false
    ocsp {
      enable_ocsp_stapling = true
      issuer_pem = "etc/certs/ocsp-issuer.pem"
      responder_url = "http://ocsp.example.com"
      refresh_interval = 5m
      refresh_http_timeout = 15s
    }
  }
}
```

この例ではサーバー認証のみの TLS を維持しています。双方向 TLS も必要な場合は、ピア検証と CA 設定を別途行ってください。

| `ssl_options.ocsp` 以下のフィールド | 値 |
| --- | --- |
| `enable_ocsp_stapling` | 有効化するには `true` を指定します。デフォルトは無効です。 |
| `issuer_pem` | サーバー証明書を発行した CA 証明書を含む PEM ファイル。 |
| `responder_url` | 対象の発行者または証明書の OCSP サービス。 |
| `refresh_interval` | デフォルトは `5m`。レスポンスの有効期間とレスポンダーの制限に適合する間隔を指定します。 |
| `refresh_http_timeout` | デフォルトは `15s`。 |

<a id="verify-the-stapled-response"></a>

## 添付された OCSP レスポンスを確認する

OpenSSL を備えたクライアントから証明書の状態をリクエストし、期待されるホスト名を検証します。

```bash
openssl s_client -connect mqtt.example.com:8883 \
  -servername mqtt.example.com -verify_hostname mqtt.example.com \
  -CAfile rootCA.crt -verify_return_error -status < /dev/null
```

このコマンドはサーバー証明書チェーンとホスト名を検証し、添付された OCSP レスポンスを表示します。このコマンドだけでは OCSP レスポンスの署名を検証したり、その状態に応じて接続を制御したりしません。表示されたレスポンスから、期待される証明書、レスポンスの成功状態、証明書状態 `good`、有効な更新時刻を確認します。TLS ハンドシェイクの成功だけではレスポンスが添付されたことや、MQTT クライアントが OCSP 検証を実施していることを確認できません。

ステージング環境で証明書の更新後、およびレスポンダーが一時的に利用できない場合に、確認を繰り返します。以下のケースを区別してください。

| 条件 | EMQX の動作 | クライアント側の確認事項 |
| --- | --- | --- |
| レスポンダーにアクセスできず、サーバー証明書のレスポンスがキャッシュされている | 更新に失敗してもキャッシュ済みレスポンスは直ちに削除されず、EMQX は添付を続けることができます。 | レスポンスの署名、証明書の一致、状態、有効期間を検証します。キャッシュ済みのレスポンスが有効であるとは限りません。 |
| レスポンダーにアクセスできず、ノードの OCSP レスポンスキャッシュが空 | EMQX は OCSP レスポンスを添付せず TLS ハンドシェイクを続行でき、取得の失敗だけでは接続の拒否は強制されません。 | レスポンスが存在しない場合、クライアントが必要な OCSP ポリシーに従って処理することを確認します。 |

MQTT クライアントは添付されたレスポンスを検証し、レスポンスが欠落、有効期限切れ、または証明書状態が `unknown` や `revoked` と報告された場合に、クライアント自身のポリシーを適用する責任があります。EMQX で Stapling を有効にしてもクライアントのポリシーは設定されません。この機能に依存する前に、ブローカーの取得エラーを確認し、PKI ツールを使用して対象クライアントの拒否動作をテストしてください。

レスポンスが添付されない場合は、発行者証明書ファイル、レスポンダー URL、EMQX からのネットワークアクセス、サーバー証明書設定、ブローカーのログを確認してください。機能を元に戻すには、そのリスナーで Stapling を無効にして通常の TLS 接続を再確認します。
