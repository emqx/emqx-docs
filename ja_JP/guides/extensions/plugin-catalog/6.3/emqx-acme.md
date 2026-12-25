# EMQX ACMEプラグイン

EMQX ACMEプラグインは、Let's EncryptなどのACME互換の認証局からTLS証明書を自動的に取得および更新します。これらの証明書は、TLS（SSL）対応のMQTTリスナーやセキュアなWebSocket（WSS）対応のMQTTリスナー、さらにダッシュボードのHTTPSリスナーに使用できます。

EMQXは証明書を管理された証明書バンドルに保存します。更新後、バンドルを使用するリスナーは手動でアップロードやリスナーの再起動を行わずに新しい証明書を自動的に読み込みます。本ガイドでは、EMQX 6.3でのプラグインの設定と使用方法について説明します。

::: warning 重要なお知らせ
EMQXの再デプロイ時に `<data_dir>/certs2/` を永続化してください。プラグインは以下のファイルを `<data_dir>/certs2/global/<cert_bundle_name>/` に保存します。

- `chain.pem` と `key.pem`：発行された証明書バンドルです。これらのファイルを紛失すると、プラグインは次回起動時に新しい証明書を発行します。新しい証明書は、Let's Encryptのドメインごとに週5回までの重複証明書発行制限にカウントされます。
- `acc-key.pem`：Let's Encryptに登録されたアカウントを識別するACMEアカウントキーです。このファイルを紛失すると、再デプロイごとに新しいアカウントが作成されます。これにより、3時間あたりIPアドレスごとに10アカウントまでの制限を消費し、以前のアカウントに関連付けられた証明書の失効ができなくなる可能性があります。

Docker環境では `<data_dir>` は `/opt/emqx/data`、DEB/RPMインストールでは `/var/lib/emqx` です。Dockerでは `data/` ディレクトリ全体、または少なくとも `data/certs2/` をホストボリュームにバインドマウントしてください。Kubernetesでは永続ボリュームクレーム（PVC）を使用してください。初回発行時にプラグインはバンドル内にアカウントキーを生成し、`emqx_managed_certs` を通じてクラスター内の全ノードに複製します。
:::

## 前提条件

- ドメインはEMQXノードのパブリックIPアドレスに解決されている必要があります。
- HTTP-01チャレンジ検証のために、パブリックポート80がインターネットから到達可能である必要があります。`challenge_port` が80以外の場合は、パブリックポート80から設定した `challenge_port` への転送を行ってください。
- EMQX 6.3.4以降では、証明書を発行または更新するノードが `node.trusted_certs` で指定されたCAバンドルファイルを読み取れること、およびファイルに少なくとも1つのCA証明書が含まれていることを確認してください。デフォルト設定の `system_default` では、EMQXはOSのCAバンドルファイルを検出して読み取れる必要があります。
- ステージングテストには、Let's EncryptのステージングURL `https://acme-staging-v02.api.letsencrypt.org/directory` を使用してください。

## クイックスタート

パブリックに解決可能なドメインを持つ単一のEMQXノードでプラグインを設定する手順です。

1. EMQXダッシュボードで **Management** -> **Plugins** をクリックし、プラグインをインストールして有効化します。
2. 以下のフィールドを設定し、その他のフィールドはデフォルト値のままにします。
   - `domains = "mqtt.example.com"`：カンマ区切りのドメインリストを入力します。各ドメインはこのノードにパブリックに解決されている必要があります。
   - `contact = "mailto:admin@example.com"`：証明書の更新や失効通知用の認証局（CA）連絡先アドレスをカンマ区切りで入力します。
   - `challenge_port = 5080`：EMQXがバインド可能な高いポート番号を指定します。リバースプロキシや `iptables` のリダイレクトを設定し、パブリックポート80へのトラフィックをこのポートに転送してください。[ポート80アクセスの設定](#configure-port-80-access)を参照してください。
   - `dir_url`：デフォルトのLet's Encrypt本番URLを使用するか、設定テスト中はステージングURLを使用します。
3. プラグインUIで **Issue / Renew Now** をクリックします。バンドルが空の場合の初回発行時には以下の処理が行われます。
   - 管理された証明書バンドル内にACMEアカウントキーが存在しなければ生成します。
   - HTTP-01チャレンジを通じて証明書を発行します。
   - `listener_ids` にリストされた既存のリスナーのみ設定を更新し、新しいバンドルを使用するようにします。`listener_ids` のデフォルト値は `ssl:default,wss:default` です。
   - `enable_dashboard_https` がデフォルトで `true` のため、同じ証明書でポート `18084` にダッシュボードのHTTPSリスナーを作成します。

   2回目以降の実行ではバンドルファイルのみを更新し、リスナー設定やダッシュボードHTTPS設定は変更しません。Erlang SSL PEMキャッシュが新しい証明書をリスナーの再起動なしに読み込みます。
4. `https://your.domain:18084/` にアクセスしてダッシュボードにログインし、プラグインUIで **Disable Dashboard HTTP Listener** をクリックします。このボタンはプラグインページがHTTPSで開かれている場合のみ表示されます。操作成功後、ポート `18083` の平文HTTPリスナーはクラスター全体で無効化されます。HTTPリスナーを有効のままにするとダッシュボードへの平文アクセスが可能になるため、本番環境ではこの設定を推奨します。

プラグインは `check_interval_hours` で指定された間隔で証明書をチェックし、必要に応じて自動更新します。

## 動作概要

EMQX 6.3.4以降、プラグインは `node.trusted_certs` で設定されたCAバンドルを使用してACMEサーバーのHTTPS証明書を検証し、発行された証明書チェーンを保存前に検証します。

1. 発行時にHTTP-01チャレンジに応答するため、一時的なHTTPリスナーを起動します。
2. 設定されたCAにACMEアカウントを登録（または既存のアカウントを再利用）します。
3. 発行された証明書チェーンと秘密鍵は管理された証明書バンドルに保存されます。デフォルトではACMEアカウントキーもこのバンドルに保存されます。`acc_key` が設定されている場合は、代わりにオペレーター管理のファイルを使用します。詳細は[ACMEアカウントキー](#acme-account-key)を参照してください。
4. SSLリスナーは `ssl_options.managed_certs.bundle_name` でバンドルを参照します。初回発行時にプラグインは `listener_ids` で指定されたリスナーのこの設定を書き換えます。
5. プラグインは `check_interval_hours` で指定された間隔で証明書をチェックし、`renew_before_expiry_days` で指定された期間内に証明書が期限切れとなる場合は更新します。更新はバンドルファイルをインプレースで書き換え、Erlang SSL PEMキャッシュがリスナーの再起動なしに新しい証明書を読み込みます。

## 設定例

プラグインは `config_schema.avsc` からフィールド説明をダッシュボードの設定フォームにレンダリングします。以下のHOCON例は典型的なプラグイン設定例です。ダッシュボードのフィールドラベルにカーソルを合わせると説明が表示されます。

```hocon
dir_url = "https://acme-v02.api.letsencrypt.org/directory"
# 証明書のSANドメインのカンマ区切りリスト
domains = "mqtt.example.com,mqtt2.example.com"
# CA連絡先アドレス（更新・失効通知）のカンマ区切りリスト
contact = "mailto:admin@example.com,mailto:ops@example.com"
cert_bundle_name = "acme"
# 移行対象のリスナーIDのカンマ区切りリスト（"ssl:<name>" または "wss:<name>"）
listener_ids = "ssl:default,wss:default"
cert_type = "ec"
# EMQXがバインド可能な高いポート。リバースプロキシやiptablesで80 -> このポートへ転送
challenge_port = 5080
renew_before_expiry_days = 30
check_interval_hours = 24
enable_dashboard_https = true
dashboard_https_port = 18084
# acc_keyは未設定。プラグインがバンドル内で管理。
```

次に、SSLリスナーをバンドルを使用するよう設定します。`listener_ids` で指定されたリスナーは初回発行時にプラグインがこの設定を書き換えます。

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  ssl_options {
    managed_certs {
      bundle_name = "acme"
    }
  }
}
```

## ACMEアカウントキー

RFC 8555では、ACMEアカウントの秘密鍵がアカウントを識別します。クライアントはローカルで鍵を生成し、その鍵で署名した `newAccount` リクエストを送信します。CAはその後アカウントを作成します。鍵はポータルなどを通じて別途登録されません。

**デフォルト動作：** `acc_key` を未設定のままにします。初回発行時にプラグインはメモリ上でEC P-256鍵（`cert_type = "rsa"` の場合はRSA-2048鍵）を生成します。次に `emqx_managed_certs:add_managed_files/3` を使用して `<data_dir>/certs2/global/<cert_bundle_name>/acc-key.pem` に鍵を書き込み、クラスター内の全ノードに配布します。以降の発行では同じファイルを再利用します。アカウントキーと証明書チェーンの両方を保持するため、データディレクトリはバインドマウントやPVCで永続化してください。本ページ冒頭の永続化警告を参照してください。

**オペレーターによる上書き：** 鍵をバンドル外のパスに置く必要がある場合（例：Kubernetes Secretを既知の場所にマウントしたものや他ソフトウェアと共有する鍵）、`acc_key` にPEMファイルの `file://` URIを設定します。プラグインは発行ごとにファイルを読み込み、上書きしません。ローカルノードにファイルが存在しない場合は、そのノードで生成します。このファイルはクラスター間で複製されないため、各ノードに配布する必要があります。PEMファイルが暗号化されている場合は、`acc_key_password` に平文パスワードファイルの `file://` URIを設定してください。`${EMQX_ETC_DIR}` や `${VAR}` は展開され、DockerやDEB/RPMインストールで同じ設定を使えます。

## ポート80アクセスの設定

ACME認証局は常に検証対象ドメインのポート80に対してHTTP-01チャレンジを実行します。この仕様はRFC 8555で定められており、認証局側で変更できません。EMQXは非rootユーザー `emqx` として動作し、通常1024未満のポートにバインドできません。そのため、`challenge_port = 80` の設定は通常 `eacces` エラーで失敗します。

`challenge_port` をEMQXがバインド可能な高いポート（例：5080）に設定し、以下のいずれかの方法でパブリックポート80から設定した `challenge_port` へトラフィックをルーティングしてください。

- **リバースプロキシ：** NGINX、Caddy、HAProxyをroot権限または `CAP_NET_BIND_SERVICE` 権限で同一ホスト上に起動し、`http://domain/.well-known/acme-challenge/*` へのリクエストを `http://127.0.0.1:<challenge_port>` にプロキシします。他のパスは `404` を返して構いません。
- **ポートフォワーディング：** Linuxでは `iptables` を使い、ポート80への着信トラフィックを高いポートにリダイレクトします。

  ```bash
  iptables -t nat -A PREROUTING -p tcp --dport 80 \
                  -j REDIRECT --to-port 5080
  ```

  または `socat` や `systemd` ソケットアクティベーションを使って2つのポートを橋渡しする方法もあります。
- **カーネル権限付与：** EMQXバイナリに `CAP_NET_BIND_SERVICE` 権限を付与し、直接ポート80にバインド可能にします。

  ```bash
  setcap 'cap_net_bind_service=+ep' \
         /opt/emqx/erts-*/bin/beam.smp
  ```

  ただし、この方法はOSやパッケージング方法に依存し、コンテナ環境では推奨されません。可能な限りリバースプロキシを使用してください。

## APIエンドポイント

以下の表はプラグインAPIゲートウェイ `/api/v5/plugin_api/emqx_acme-<version>/` で利用可能な主なエンドポイントです。

| メソッド | パス | 説明 |
| --- | --- | --- |
| GET | `/status` | 現在の状態を返します。`domains`、`cert_bundle_name`、`in_progress`、`last_result`、`last_check`、`certificate` を含みます。証明書が存在する場合、`certificate` は `exists`、`chain_path`、`key_path`、`expiry` を含みます。存在しない場合は `exists: false` となります。 |
| POST | `/issue` | 発行を非同期で開始します。`202 {"result":"started"}` を返し、結果は `/status` をポーリングして確認します。別の操作が実行中の場合は `409` を返します。 |
| POST | `/renew` | `/issue` と同様の形で更新を開始します。 |
| POST | `/disable_dashboard_http` | クラスター全体で `dashboard.listeners.http.bind = 0` を設定し、平文HTTPリスナーを停止します。ダッシュボードHTTPSリスナーが設定されていない場合は `409 NO_HTTPS_LISTENER` を返します。 |

これらのエンドポイントは主な証明書管理操作をサポートしますが、通常はプラグインUIがこれらの操作を代行するため、直接呼び出す必要はありません。

## トラブルシューティング

### 発行または更新時のCAバンドルエラー <Badge type="tip" text="6.3.4+" />

**症状：** HTTP-01チャレンジリスナー起動前に発行や更新が失敗する。

**原因：** `node.trusted_certs` で指定されたCAバンドルが存在しない、空、または読み取り不可である。

EMQXがCAバンドルファイルのパスを解決できないか、ファイルに証明書が含まれていない場合、`/status` の `last_result` に `no_trusted_ca_certificates` と表示されます。

**対処：** 証明書を発行または更新するノードで `node.trusted_certs` を確認してください。

- **`system_default`：** EMQXがOSのCAバンドルファイルを見つけて読み取れることを確認してください。
- **カスタムCAバンドル：** 設定されたパスがCA証明書を含むPEMファイルを指し、EMQXが読み取れることを確認してください。クラスターでは全ノードで同じパスにファイルを配置してください。

[アウトバウンドTLSの信頼済みCA証明書](../../../network/tls-certificate.md#trusted-ca-certificates-for-outbound-tls)も参照してください。

### Let's Encryptステージングでは成功するが本番で失敗する

**症状：** 証明書発行が以下のようなエラーで失敗する。

> `During secondary validation: DNS problem: query timed out looking up A for ...`

**原因：** セカンダリ検証時のDNSルックアップタイムアウトです。Let's Encryptはステージング・本番ともにマルチパースペクティブ検証を行うため、ステージングで成功しても本番で成功する保証はありません。DNSやネットワークの一時的な問題、DNS応答の不整合、ドメインのDNSレコードに到達不能なアドレスが含まれていることが原因となる場合があります。

**対処：**

- ドメインの権威DNSサーバーが期待通りの `A` および `AAAA` レコードを一貫して返すことを確認してください。例：`dig @8.8.8.8 your.domain` および `dig @1.1.1.1 your.domain` を実行。
- ドメインの `A` および `AAAA` レコードで返されるすべてのアドレスに対してパブリックポート80が到達可能であり、トラフィックが設定した `challenge_port` に届いていることを確認してください。
- [Let's Debug診断サービス](https://letsdebug.net) を使い、外部検証視点からドメインをチェックしてください。
- 繰り返しの再試行は避けてください。Let's Encrypt本番環境では、1アカウントあたり1識別子につき1時間に最大5回の認可失敗が許容されます。DNSやネットワークの問題を解決してから再度証明書を要求してください。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各EMQXリリースのtarball：

| EMQXバージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.3.0 | 0.2.0 | [emqx_acme-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_acme-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_acme-0.2.0.sha256)) |
| 6.3.1 | 0.2.0 | [emqx_acme-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_acme-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_acme-0.2.0.sha256)) |
| 6.3.2 | 0.2.0 | [emqx_acme-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_acme-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_acme-0.2.0.sha256)) |
| 6.3.3 | 0.2.0 | [emqx_acme-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_acme-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_acme-0.2.0.sha256)) |
| 6.3.4 | 0.2.2 | [emqx_acme-0.2.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_acme-0.2.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_acme-0.2.2.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
