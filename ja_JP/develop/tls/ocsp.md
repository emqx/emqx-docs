---
description: "EMQX MQTT TLSリスナーでOCSPステープリングを設定し、サーバー証明書のステータス応答を検証します。"
---

# サーバー証明書のOCSPステータスをステープルする

EMQXを設定してサーバー証明書のOCSPレスポンスを取得し、そのレスポンスをTLSハンドシェイクに含めるようにします。これによりクライアントは**サーバー**証明書の失効状況を確認できます。失効した**クライアント**証明書を拒否するには、[CRLチェック](crl.md)を使用してください。

## はじめに

OCSPステープリングはEMQX Enterprise 5.0.3以降のMQTT `ssl`リスナーでサポートされています。WSSおよびQUICリスナーではこのリスナーオプションはサポートされていません。

サーバー証明書／鍵、発行元CAの証明書、および到達可能なOCSPレスポンダーのURLを準備してください。証明書のAuthority Information Access拡張でレスポンダーを特定できます。この設定では明示的なサーバー`certfile`が必要であり、OCSPステープリング有効時は管理証明書リストによる動的選択は拒否されます。

## リスナーの設定

**Management** -> **Listeners**でSSLリスナーを編集し、**Enable OCSP Stapling**を有効にします。以下の項目を設定して保存してください。

![OCSP Stapling configuration](./assets/OCSP.png)

スクリーンショットは15分の更新間隔の例です。

- **OCSP Responder URL**：OCSPレスポンダーサービスのURL
- **OCSP Issuer Certificate**：サーバー証明書を発行したCAのPEM証明書
- **OCSP Refresh Interval**：OCSPレスポンスの更新間隔。デフォルトは5分です。
- **OCSP Refresh HTTP Timeout**：OCSPリクエストのタイムアウト。デフォルトは15秒です。

ファイル管理による同等の設定例は以下の通りです。証明書パスとレスポンダーURLを適宜置き換え、[設定ワークフロー](../../guides/configuration/configuration.md)で適用してください。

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

この例はサーバーのみのTLS認証を維持しています。相互TLSが必要な場合は、ピア検証およびCA設定を別途構成してください。

| `ssl_options.ocsp` 配下の項目 | 内容 |
| --- | --- |
| `enable_ocsp_stapling` | 有効にする場合は`true`。デフォルトは無効。 |
| `issuer_pem` | サーバー証明書を発行したCA証明書のPEMファイル。 |
| `responder_url` | 当該発行者／証明書向けのOCSPサービスURL。 |
| `refresh_interval` | デフォルトは`5m`。レスポンスの有効期間やレスポンダーの制限に合わせて設定。 |
| `refresh_http_timeout` | デフォルトは`15s`。 |

## ステープルされたレスポンスの検証

OpenSSLを使用するクライアントから証明書のステータスをリクエストし、期待するホスト名を検証します。

```bash
openssl s_client -connect mqtt.example.com:8883 \
  -servername mqtt.example.com -verify_hostname mqtt.example.com \
  -CAfile rootCA.crt -verify_return_error -status < /dev/null
```

このコマンドはサーバー証明書チェーンとホスト名を検証し、ステープルされたOCSPレスポンスを表示します。ただしOCSPレスポンスの署名検証やステータスの強制は行いません。表示されたレスポンスに期待する証明書、成功したレスポンスステータス、証明書ステータス`good`、有効な更新時刻が含まれているかを確認してください。TLSハンドシェイクが完了しただけではレスポンスがステープルされていることや、MQTTクライアントがOCSP検証を強制していることの証明にはなりません。

証明書更新後やレスポンダーが一時的に利用不可の場合はステージング環境で繰り返し検証してください。以下のケースを区別してください。

| 状況 | EMQXの動作 | クライアントのチェック |
| --- | --- | --- |
| レスポンダーが到達不能でサーバー証明書のレスポンスがキャッシュされている | 更新失敗でもキャッシュされたレスポンスは直ちに削除されず、EMQXは引き続きステープル可能 | レスポンスの署名、証明書の一致、ステータス、有効期間を検証。キャッシュされたレスポンスが必ずしも有効とは限らない。 |
| レスポンダーが到達不能でノードのOCSPレスポンスキャッシュが空 | EMQXはステープルレスポンスなしでTLSハンドシェイクを継続可能。取得失敗だけで接続拒否はしない | クライアントがレスポンス欠如をポリシー通りに処理するか検証。 |

MQTTクライアントはステープルレスポンスの検証および、レスポンスが欠如・期限切れ、または`unknown`や`revoked`の証明書ステータスの場合のポリシー適用を担当します。EMQXでステープリングを有効にしてもクライアント側のポリシーは設定されません。ブローカーの取得エラーを確認し、PKIツールで意図したクライアントの拒否動作をテストしてから本機能に依存してください。

レスポンスがステープルされない場合は、発行者ファイル、レスポンダーURL、EMQXからのネットワークアクセス、サーバー証明書設定、ブローカーのログを確認してください。機能を元に戻すには該当リスナーでステープリングを無効化し、通常のTLS接続を再確認してください。
