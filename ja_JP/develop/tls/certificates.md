---
description: "テスト用証明書を作成し、EMQX で証明書バンドルを管理し、新規接続で確認しながら証明書をローテーションします。"
---

# TLS 証明書の作成、管理、ローテーション

MQTT TLS、WSS、ダッシュボード HTTPS、アウトバウンドサービス用の証明書を準備します。EMQX は PEM ファイルのパスをサポートし、バージョン 6.1 以降では再利用可能なマネージド証明書バンドルもサポートします。

<a id="choose-a-certificate-source"></a>

## 証明書の取得元を選択する

クライアントに既存のトラストストアを通じてパブリックホスト名を信頼させる場合は、パブリック CA を使用します。デバイスやサービスへの信頼設定の配布を管理する場合は、企業内 CA やプライベート CA を使用します。プライベート CA は、証明書発行、鍵の保護、失効、更新のプロセスが要件を満たしていれば本番環境でも使用できます。

`etc/certs` に同梱される証明書はテスト用です。本番のエンドポイントを公開する前に置き換えてください。TLS の相互運用性には証明書の SAN、使用目的、信頼チェーン、秘密鍵が重要です。組織の実在性確認のみではこれらの特性は保証されません。

<a id="create-a-private-test-ca"></a>

## プライベートテスト用 CA を作成する

以下の OpenSSL 3 コマンドは、一時的なローカル CA と `localhost` および `127.0.0.1` 用のサーバー証明書を作成します。新しい非公開ディレクトリで実行してください。CA の秘密鍵は発行者が保持し、EMQX やクライアントにはコピーしないでください。

```bash
umask 077
mkdir emqx-tls-test
cd emqx-tls-test
openssl genrsa -aes256 -out rootCA.key 3072
openssl req -x509 -new -sha256 -days 3650 \
  -key rootCA.key -out rootCA.crt -subj '/CN=EMQX Test CA' \
  -addext 'basicConstraints=critical,CA:TRUE' \
  -addext 'keyUsage=critical,keyCertSign,cRLSign'
```

OpenSSL が CA 鍵のパスフレーズの入力を求めます。この CA 証明書は自己署名されています。以下のリーフ証明書はこの CA によって署名されます。

<a id="issue-a-server-certificate"></a>

## サーバー証明書を発行する

実際のホスト名を使用する場合は SAN の値を置き換えてください。Common Name はサブジェクトを識別するものであり、ホスト名や IP の SAN の代わりにはなりません。

```bash
openssl genrsa -out server.key 2048
openssl req -new -key server.key -out server.csr -subj '/CN=localhost'
cat > server.ext <<'EOF'
basicConstraints=critical,CA:FALSE
keyUsage=critical,digitalSignature,keyEncipherment
extendedKeyUsage=serverAuth
subjectAltName=DNS:localhost,IP:127.0.0.1
EOF
openssl x509 -req -in server.csr -CA rootCA.crt -CAkey rootCA.key \
  -CAcreateserial -out server.crt -days 365 -sha256 -extfile server.ext
openssl verify -CAfile rootCA.crt -verify_hostname localhost server.crt
```

`server.crt: OK` が表示されることを確認します。中間 CA がサーバー証明書を発行する場合は、サーバー証明書チェーンファイルの先頭にリーフ証明書を配置し、その後に中間証明書を配置します。クライアントは信頼済みルート証明書を別途保持します。

<a id="issue-a-client-certificate"></a>

## クライアント証明書を発行する

双方向 TLS では、拡張鍵用途 `clientAuth` を持つ一意のクライアント証明書を発行します。

```bash
openssl genrsa -out client.key 2048
openssl req -new -key client.key -out client.csr -subj '/CN=device-001'
cat > client.ext <<'EOF'
basicConstraints=critical,CA:FALSE
keyUsage=critical,digitalSignature
extendedKeyUsage=clientAuth
EOF
openssl x509 -req -in client.csr -CA rootCA.crt -CAkey rootCA.key \
  -CAcreateserial -out client.crt -days 365 -sha256 -extfile client.ext
openssl verify -CAfile rootCA.crt -purpose sslclient client.crt
```

クライアントには自身の証明書と鍵、サーバー CA の信頼済み証明書バンドルを配布します。EMQX にはサーバー証明書と鍵、クライアントを検証するための CA バンドルを配布します。証明書のサブジェクトと MQTT 識別情報のマッピングは、別途 [X.509 設定](../../guides/access-control/authn/x509.md)で行います。

<a id="path-based-certificates"></a>

## パスベースの証明書

`certfile`、`keyfile`、ピア検証が必要な場合は `cacertfile` でファイルを参照します。関連する各ノードで、EMQX が指定されたパスのファイルを読み取れる必要があります。コンテナには明示的にマウントしてください。

| ファイル | 用途 |
| --- | --- |
| サーバー証明書チェーン | リーフ証明書の後に中間証明書が続きます。 |
| サーバー鍵 | リーフ証明書と一致する秘密鍵。読み取りアクセスを制限してください。 |
| CA バンドル | ピアを検証するための信頼アンカー。サーバー証明書チェーンの代替ではありません。 |

[ TLS リスナーの例](enable.md#enable-server-authentication)に従って適用します。ファイルの配布と更新は独自の証明書管理ツールで行ってください。

<a id="managed-certificates"></a>

## マネージド証明書

証明書の自動発行と更新については [EMQX ACME プラグイン](../../guides/extensions/plugin-catalog/6.3/emqx-acme.md)を参照してください。アウトバウンド TLS クライアントが信頼する証明書については[アウトバウンド TLS 用の信頼済み CA 証明書](../../guides/network/tls-certificate.md#trusted-ca-certificates-for-outbound-tls)を参照してください。

バンドルには名前と、任意のテナントネームスペースがあります。MQTT SSL/WSS リスナー、ダッシュボード HTTPS、対応する TLS コネクターで再利用できます。EMQX はバンドルの内容を `data/certs2/` に保存します。内部ファイルを直接変更せずにダッシュボードまたは API で管理してください。

| バンドル内のファイル | API フィールド | 用途 |
| --- | --- | --- |
| `key.pem` | `key` | 秘密鍵。 |
| `chain.pem` | `chain` | リーフ証明書と中間証明書のチェーン。 |
| `ca.pem` | `ca` | ピア検証用の任意の CA 信頼済み証明書バンドル。 |
| `key-password` | `key_password` | 暗号化された秘密鍵の任意のパスフレーズ。 |

<a id="private-file-permissions"></a>

### 秘密情報を含むファイルの権限

EMQX 6.3.4 以降、REST API を使用してマネージド証明書バンドル内の `key.pem` または `key-password` をアップロードまたは置換すると、EMQX は内容を書き込む前にファイルモードを `0600` に設定します。ファイルの所有者のみが読み書きできます。EMQX がモードを設定できない場合、そのファイルのアップロードは失敗します。`chain.pem` と `ca.pem` のデフォルトの権限処理は引き続き適用されます。

以前のリリースで書き込まれたファイルや、ノードのクラスター参加時にコピーされたファイルの権限は EMQX によって自動修正されません。アップグレードやマネージド証明書バンドルのコピーが完了した後、影響を受ける各ノードで以下のコマンドを実行してください。ノードは EMQX 6.3.4 以降を実行している必要があります。

```bash
emqx eval 'emqx_managed_certs:ensure_private_file_modes().'
```

このコマンドはローカルノード上のグローバルおよびネームスペースのマネージド証明書バンドルを確認し、秘密情報を含むファイルの権限のみを修正します。通常のファイルではないものや、メタデータを読み取れないパスはスキップします。結果が `ok` の場合、実行を試みた権限変更に失敗はありませんが、一部のファイルがスキップされた可能性があります。`{error, ...}` の場合は、権限を変更できなかったファイルとそれぞれの失敗理由が表示されます。

<a id="create-a-bundle-in-the-dashboard"></a>

### ダッシュボードでバンドルを作成する

1. **Management** -> **Certificates** を開き、**Create** を選択します。
2. 名前を入力します。グローバルバンドルの場合はネームスペースのスイッチをオフにしたままにするか、管理権限のあるテナントネームスペースを選択します。
3. TLS 証明書チェーンと対応する鍵を指定します。双方向 TLS またはピアを検証するアウトバウンド接続の場合は CA バンドルを追加し、必要に応じて鍵のパスフレーズを指定します。
4. 保存し、リスナーまたはコネクターでバンドルを選択します。

グローバル管理者はグローバルバンドルとテナントバンドルを管理できます。ネームスペースに限定されたユーザーは自身のネームスペース内のバンドルを管理できます。ネームスペースセレクターで既存のバンドルを探し、編集したり、削除前に依存関係を確認したりできます。

<a id="manage-bundles-through-the-api"></a>

### API でバンドルを管理する

API は **PEM 文字列を含む JSON フィールド**を受け付けます。以下のルートに `/api/v5` をプレフィックスとして付け、操作の権限を持つ API キーで認証してください。

| 操作 | グローバルルート | テナントルート |
| --- | --- | --- |
| 作成または更新 | `POST /certs/global/name/{name}` | `POST /certs/ns/{namespace}/name/{name}` |
| バンドルの一覧 | `GET /certs/global/list` | `GET /certs/ns/{namespace}/list` |
| 利用可能なファイルの種類の一覧 | `GET /certs/global/name/{name}` | `GET /certs/ns/{namespace}/name/{name}` |
| バンドルまたはファイルの削除 | `DELETE /certs/global/name/{name}` | `DELETE /certs/ns/{namespace}/name/{name}` |

Python 3 がない場合はインストールします。上記の例で作成した `server.key`、`server.crt`、`rootCA.crt` を含むディレクトリ (`emqx-tls-test`) で以下のコマンドを実行し、コマンド引数に秘密鍵を渡さずに `bundle.json` を作成します。

```bash
python3 <<'PY'
import json
import os
from pathlib import Path
os.umask(0o077)
Path("bundle.json").write_text(json.dumps({
    "key": Path("server.key").read_text(),
    "chain": Path("server.crt").read_text(),
    "ca": Path("rootCA.crt").read_text(),
}))
PY
```

同じディレクトリで `EMQX_API_KEY` に API キーの識別子を設定します。Curl は API シークレットの入力を求めます。

```bash
curl --fail-with-body --user "$EMQX_API_KEY" \
  --write-out '\nHTTP %{http_code}\n' \
  -H 'Content-Type: application/json' \
  --data-binary @bundle.json \
  http://127.0.0.1:18083/api/v5/certs/global/name/mqtt-server
```

`HTTP 204` が返ることを確認します。リモート管理エンドポイントには HTTPS を使用してください。`bundle.json` には秘密鍵の内容が含まれるため、リクエスト後に削除します。暗号化された鍵の場合は JSON に `key_password` を含めてください。API はアカウント鍵用の `acc_key` も受け付けますが、この手動発行の TLS バンドルには不要です。

1 つのファイルを削除するには、DELETE ルートに `?kind=key`、`chain`、`ca`、`key_password`、`acc_key` のいずれかを追加します。EMQX 6.1.4 以降、いずれかの設定がバンドルを参照している場合は個別ファイルの削除も含めて削除が拒否されます。`400` レスポンスにはネームスペースごとにグループ化された `referencing_configs` が含まれます。表示されたすべての依存関係を更新して再試行してください。`force_delete=true` ではこのチェックを回避できません。

<a id="multiple-certificates-with-sni"></a>

## SNI による複数証明書の使用

まず両方のバンドルを作成し、リスナーを設定します。

```hocon
listeners.ssl.default.ssl_options {
  managed_certs = [
    { bundle_name = "default-cert", sni = "mqtt.example.com" },
    { namespace = "tenant-a", bundle_name = "tenant-cert", sni = "mqtt.tenant-a.example.com" }
  ]
  verify = verify_none
  fail_if_no_peer_cert = false
}
```

EMQX はクライアントの SNI に一致するエントリーを選択し、一致するものがない場合は最初のエントリーを使用します。グローバルバンドルの場合は `namespace` を省略します。各証明書の SAN をホスト名に合わせて設定し、一致する名前を使用する場合と SNI を送信しないクライアントの両方をテストしてください。これは証明書の選択であり、テナントの認可を設定するものではありません。OCSP Stapling とマネージド証明書の選択リストは併用できません。

<a id="rotate-and-verify"></a>

## ローテーションと確認

1. パスまたはバンドルを使用しているすべてのリスナーとコネクターを一覧化します。現在の証明書のフィンガープリントと有効期限を記録し、ロールバックに備えて以前の証明書と鍵を安全に保持します。
2. 適用前に、置換用の証明書チェーン、SAN、鍵の一致、クライアント側の信頼設定を検証します。CA を変更する場合はサーバー証明書を切り替える前に互換性のある信頼アンカーを配布します。
3. ファイルベースの証明書の場合は各ノードで参照されるファイルを一貫して置き換えます。マネージドバンドルの場合はダッシュボードまたは API で内容を更新します。更新はそのバンドルを参照するすべてのリソースに影響します。
4. 各ノードとホスト名に対して**新しい** TLS 接続を確立します。提示された証明書を確認し、アプリケーションのメッセージを検証します。証明書のキャッシュや既存のアウトバウンド接続によって、置換が反映されるタイミングが遅れることがあります。既存の MQTT 接続はファイルが変更されただけではハンドシェイクをやり直しません。
5. 検証に失敗した場合は以前の一致する証明書と鍵を復元し、新しい接続を再確認します。ロールアウトとロールバックの期間が終了してから古い証明書と鍵を削除します。

EMQX はブローカーを再起動せずに証明書ファイルを再読み込みできます。公称キャッシュ間隔を経過しても、すべての既存接続で証明書が置換されたとは限りません。ローテーション手順で使用するリスナーやコネクターの動作をテストしてください。

[TLS リスナー設定](enable.md)、[クライアント証明書の失効確認](crl.md)、または[サーバーの OCSP Stapling](ocsp.md)に進みます。
