# EMQX ACME プラグイン

EMQX ACMEプラグインは、Let's EncryptなどのACME対応認証局からTLS証明書を自動的に取得および更新します。これらの証明書は、TLS（SSL）対応のMQTTおよびセキュアWebSocket（WSS）リスナー、さらにダッシュボードのHTTPSリスナーに利用できます。

EMQXは証明書を管理された証明書バンドルに保存します。更新後は、バンドルを使用するリスナーが手動アップロードやリスナーの再起動なしに新しい証明書を自動的に読み込みます。本ガイドではEMQX 6.3でのプラグインの設定および使用方法を説明します。

::: warning 重要なお知らせ
`<data_dir>/certs2/`をEMQXの再デプロイ間で永続化してください。プラグインは以下のファイルを`<data_dir>/certs2/global/<cert_bundle_name>/`に保存します：

- `chain.pem`および`key.pem`：発行された証明書バンドルです。これらのファイルを紛失すると、プラグインは次回起動時に新しい証明書を発行します。新しい証明書はLet's Encryptのドメインごとの週5回までの重複証明書制限にカウントされます。
- `acc-key.pem`：Let's Encryptに登録されたアカウントを識別するACMEアカウントキーです。このファイルを紛失すると、再デプロイごとに新しいアカウントが作成されます。これにより、3時間ごとにIPアドレスあたり10アカウントの制限を消費し、以前のアカウントに関連付けられた証明書の失効ができなくなる可能性があります。

Docker環境では`<data_dir>`は`/opt/emqx/data`です。DEB/RPMインストールでは`/var/lib/emqx`です。Dockerでは`data/`ディレクトリ全体、または少なくとも`data/certs2/`をホストボリュームにバインドマウントしてください。Kubernetesでは永続ボリュームクレーム（PVC）を使用してください。初回発行時にプラグインはバンドル内でアカウントキーを生成し、`emqx_managed_certs`を通じてクラスター内の全ノードに複製します。
:::

## 前提条件

- ドメインはEMQXノードのパブリックIPアドレスに解決されている必要があります。
- HTTP-01チャレンジ検証のためにパブリックポート80がインターネットから到達可能である必要があります。`challenge_port`が80でない場合は、パブリックポート80から設定した`challenge_port`への転送を行ってください。
- EMQX 6.3.4以降では、証明書を発行または更新するノードが`node.trusted_certs`で指定されたCAバンドルファイルを読み取れること、かつそのファイルに少なくとも1つのCA証明書が含まれていることを確認してください。デフォルト設定の`system_default`では、EMQXはOSのCAバンドルファイルを検出し読み取る必要があります。
- ステージングテストにはLet's EncryptのステージングURL `https://acme-staging-v02.api.letsencrypt.org/directory` を使用してください。

## クイックスタート

パブリックに解決可能なドメインを持つ単一EMQXノードでプラグインを設定する手順：

1. EMQXダッシュボードで **Management** -> **Plugins** をクリックし、プラグインをインストールして有効化します。
2. 以下のフィールドを設定し、その他のフィールドはデフォルト値のままにします：
   - `domains = "mqtt.example.com"`：カンマ区切りのドメインリストを入力します。各ドメインはこのノードにパブリックに解決されている必要があります。
   - `contact = "mailto:admin@example.com"`：証明書認証局（CA）からの更新・失効通知用の連絡先アドレスをカンマ区切りで入力します。
   - `challenge_port = 5080`：EMQXがバインド可能な高いポート番号を入力します。パブリックポート80からこのポートへのトラフィックをリバースプロキシまたは`iptables`リダイレクトで転送するよう設定してください。詳細は[ポート80アクセスの設定](#configure-port-80-access)を参照してください。
   - `dir_url`：デフォルトのLet's Encrypt本番URLを使用するか、設定テスト時はステージングURLを使用してください。
3. プラグインUIで **Issue / Renew Now** をクリックします。初回発行時はバンドルが空のため、以下の処理が行われます：
   - 管理証明書バンドル内にACMEアカウントキーを生成（存在しない場合）。
   - HTTP-01チャレンジを通じて証明書を発行。
   - `listener_ids`にリストされた既存リスナーの設定を更新し、新しいバンドルを使用するように変更。`listener_ids`のデフォルトは`ssl:default,wss:default`です。
   - `enable_dashboard_https`がデフォルトで`true`のため、ポート`18084`で同じ証明書を使うダッシュボードHTTPSリスナーを作成。

   以降の実行ではバンドルファイルのみを更新します。リスナー設定やダッシュボードHTTPS設定は変更されません。Erlang SSL PEMキャッシュが新証明書をリスナー再起動なしに読み込みます。
4. `https://your.domain:18084/`にアクセスしてダッシュボードにログインし、プラグインUIで **Disable Dashboard HTTP Listener** をクリックします。このボタンはプラグインページがHTTPS経由で開かれている場合のみ表示されます。操作成功後、ポート`18083`の平文リスナーがクラスター全体で無効化されます。HTTPリスナーを有効にしたままにするとダッシュボードへの平文アクセスが可能になるため、本番環境ではこの設定を推奨します。

プラグインは`check_interval_hours`で指定された間隔で証明書をチェックし、必要に応じて自動更新します。

## 動作概要

EMQX 6.3.4以降、プラグインは`node.trusted_certs`で設定されたCAバンドルを使い、ACMEサーバーのHTTPS証明書を検証し、発行された証明書チェーンの検証後に保存します。

1. 発行時にHTTP-01チャレンジに応答するため、一時的なHTTPリスナーを起動します。
2. 設定されたCAにACMEアカウントを登録（または既存アカウントを再利用）します。
3. 発行された証明書チェーンと秘密鍵を管理証明書バンドルに保存します。デフォルトではACMEアカウントキーもこのバンドル内に保存します。`acc_key`が設定されている場合は、代わりにオペレーター管理のファイルを使用します。詳細は[ACMEアカウントキー](#acme-account-key)を参照してください。
4. SSLリスナーは`ssl_options.managed_certs.bundle_name`を通じてバンドルを参照します。初回発行時にプラグインは`listener_ids`で指定されたリスナーのこの設定を書き換えます。
5. プラグインは`check_interval_hours`で指定された間隔で証明書をチェックし、`renew_before_expiry_days`で指定された期限前に証明書が切れる場合は更新します。更新はバンドルファイルを上書きし、Erlang SSL PEMキャッシュが新証明書をリスナー再起動なしに読み込みます。

## 設定例

プラグインは`config_schema.avsc`のフィールド説明をダッシュボードの設定フォームに表示します。以下は典型的なHOCON形式のプラグイン設定例です。ダッシュボードでフィールドラベルにカーソルを合わせると説明が表示されます。

```hocon
dir_url = "https://acme-v02.api.letsencrypt.org/directory"
# 証明書のSANドメインのカンマ区切りリスト
domains = "mqtt.example.com,mqtt2.example.com"
# CAからの更新・失効通知用連絡先のカンマ区切りリスト
contact = "mailto:admin@example.com,mailto:ops@example.com"
cert_bundle_name = "acme"
# 移行対象のリスナーIDのカンマ区切りリスト（各要素は "ssl:<name>" または "wss:<name>"）
listener_ids = "ssl:default,wss:default"
cert_type = "ec"
# EMQXがバインド可能な高いポート。リバースプロキシまたはiptablesで80 -> このポートに転送
challenge_port = 5080
renew_before_expiry_days = 30
check_interval_hours = 24
enable_dashboard_https = true
dashboard_https_port = 18084
# acc_keyは未設定。プラグインが証明書バンドル内で管理
```

次にSSLリスナーをバンドル利用に設定します。`listener_ids`で指定されたリスナーは初回発行時にプラグインがこの設定を書き換えます。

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

<a id="acme-account-key"></a>

## ACMEアカウントキー

RFC 8555において、ACMEアカウントの秘密鍵はアカウントを識別します。クライアントはローカルで鍵を生成し、その鍵で署名した`newAccount`リクエストを送信します。CAはこれによりアカウントを作成します。鍵はポータル経由で別途登録されません。

**デフォルト動作：** `acc_key`を未設定にします。初回発行時にプラグインはEC P-256鍵（`cert_type = "rsa"`の場合はRSA-2048鍵）をメモリ上で生成し、`emqx_managed_certs:add_managed_files/3`を使いクラスター内全ノードの`<data_dir>/certs2/global/<cert_bundle_name>/acc-key.pem`に書き込みます。以降の発行では同じファイルを再利用します。アカウントキーと証明書チェーンを保持するため、データディレクトリはバインドマウントまたはPVCで永続化してください。本ページ冒頭の永続化警告を参照してください。

**オペレーターによる上書き：** キーをバンドル外のパスで管理する必要がある場合（例：Kubernetes Secretを既知の場所にマウント、他ソフトウェアと共有する鍵など）は`acc_key`を設定します。`acc_key`にはPEMファイルの`file://` URIを指定します。プラグインは発行ごとにこのファイルを読み込み、上書きしません。ローカルノードにファイルが存在しない場合はそのノードで生成します。このファイルはクラスター間で複製されないため、各ノードに配布する必要があります。PEMファイルが暗号化されている場合は、`acc_key_password`に平文パスワードファイルの`file://` URIを設定してください。`${EMQX_ETC_DIR}`や`${VAR}`は展開され、DockerやDEB/RPMインストールで同一設定が利用可能です。

<a id="configure-port-80-access"></a>

## ポート80アクセスの設定

ACME認証局は常に検証対象ドメインのポート80でHTTP-01チャレンジを実施します。この動作はRFC 8555で定義されており、認証局側で変更できません。EMQXは非rootユーザー`emqx`で動作し、通常1024未満のポートにバインドできません。そのため`challenge_port = 80`は通常`eacces`エラーで失敗します。

`challenge_port`にEMQXがバインド可能な高いポート（例：5080）を設定し、以下のいずれかの方法でパブリックポート80から設定した`challenge_port`へのトラフィックをルーティングしてください：

- **リバースプロキシ：** NGINX、Caddy、HAProxyをroot権限または`CAP_NET_BIND_SERVICE`権限で同一ホストにて起動し、`http://domain/.well-known/acme-challenge/*`を`http://127.0.0.1:<challenge_port>`にプロキシします。他のパスは`404`を返して構いません。
- **ポートフォワーディング：** Linuxで`iptables`を使いポート80への着信を高ポートにリダイレクトします：

  ```bash
  iptables -t nat -A PREROUTING -p tcp --dport 80 \
                  -j REDIRECT --to-port 5080
  ```

  `socat`や`systemd`のソケットアクティベーションで2つのポートをブリッジする方法もあります。
- **カーネル権限付与：** EMQXバイナリに`CAP_NET_BIND_SERVICE`権限を付与し、直接ポート80にバインド可能にします：

  ```bash
  setcap 'cap_net_bind_service=+ep' \
         /opt/emqx/erts-*/bin/beam.smp
  ```

  ただしこの方法はOSやパッケージ方式に依存し、コンテナ環境では推奨されません。可能な限りリバースプロキシを使用してください。

## APIエンドポイント

以下の表はプラグインAPIゲートウェイ`/api/v5/plugin_api/emqx_acme-<version>/`で利用可能な主なエンドポイントを示します：

| メソッド | パス | 説明 |
| --- | --- | --- |
| GET | `/status` | 現在の状態を返します。`domains`、`cert_bundle_name`、`in_progress`、`last_result`、`last_check`、`certificate`を含みます。証明書が存在する場合、`certificate`は`exists`、`chain_path`、`key_path`、`expiry`を含みます。存在しない場合は`exists: false`となります。 |
| POST | `/issue` | 非同期で証明書発行を開始します。`202 {"result":"started"}`を返し、結果は`/status`をポーリングして確認します。別の処理が実行中の場合は`409`を返します。 |
| POST | `/renew` | `/issue`と同様の形状で更新を開始します。 |
| POST | `/disable_dashboard_http` | クラスター全体で`dashboard.listeners.http.bind = 0`を設定し、平文HTTPリスナーを停止します。ダッシュボードHTTPSリスナーが設定されていない場合は`409 NO_HTTPS_LISTENER`を返します。 |

これらのエンドポイントは主な証明書管理操作をサポートしますが、通常はプラグインUIがこれらの操作を代行するため直接呼び出す必要はありません。

## トラブルシューティング

### 発行または更新時のCAバンドルエラー <Badge type="tip" text="6.3.4+" />

**症状：** HTTP-01チャレンジリスナー起動前に発行または更新が失敗する。

**原因：** `node.trusted_certs`で指定されたCAバンドルが存在しない、空、または読み取れない。

EMQXがCAバンドルファイルのパスを解決できないか、ファイルに証明書が含まれていない場合、`/status`の`last_result`に`no_trusted_ca_certificates`が報告されます。

**対処：** 証明書を発行または更新するノードの`node.trusted_certs`を確認してください。

- **`system_default`の場合：** EMQXがOSのCAバンドルファイルを検出し読み取れることを確認してください。
- **カスタムCAバンドルの場合：** 設定されたパスがCA証明書を含むPEMファイルを指し、EMQXが読み取れることを確認してください。クラスターでは全ノードで同じパスにファイルを配置してください。

詳細は[アウトバウンドTLSのための信頼済みCA証明書](../../../network/tls-certificate.md#trusted-ca-certificates-for-outbound-tls)を参照してください。

### Let's Encryptステージングで発行成功、本番で失敗する

**症状：** 発行が以下のようなエラーで失敗する：

> `During secondary validation: DNS problem: query timed out looking up A for ...`

**原因：** 二次検証時のDNSルックアップタイムアウト。Let's Encryptはステージング・本番ともにマルチパースペクティブ検証を行うため、ステージング成功が本番成功を保証しません。DNSやネットワークの一時的な問題、DNS応答の不整合、ドメインのDNSレコードに到達不能なアドレスがあると検証結果が異なることがあります。

**対処：**

- ドメインの権威DNSサーバーが期待通りの`A`および`AAAA`レコードを一貫して返すか確認してください。例：`dig @8.8.8.8 your.domain`や`dig @1.1.1.1 your.domain`を実行。
- ドメインの`A`および`AAAA`レコードで返される全てのアドレスに対してパブリックポート80が到達可能であり、トラフィックが設定した`challenge_port`に届くことを確認してください。
- [Let's Debug診断サービス](https://letsdebug.net)を使い外部検証視点からドメインをチェックしてください。
- 再試行は控えてください。Let's Encrypt本番環境では1アカウントあたり1時間に5回までの認証失敗制限があります。DNSやネットワークの問題を解決してから再度証明書をリクエストしてください。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各EMQXリリース向けのtarball：

| EMQXバージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.3.0 | 0.2.0 | [emqx_acme-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_acme-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_acme-0.2.0.sha256)) |
| 6.3.1 | 0.2.0 | [emqx_acme-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_acme-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_acme-0.2.0.sha256)) |
| 6.3.2 | 0.2.0 | [emqx_acme-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_acme-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_acme-0.2.0.sha256)) |
| 6.3.3 | 0.2.0 | [emqx_acme-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_acme-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_acme-0.2.0.sha256)) |
| 6.3.4 | 0.2.2 | [emqx_acme-0.2.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_acme-0.2.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_acme-0.2.2.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
