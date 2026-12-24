---
description: "EMQXでテスト証明書を作成し、証明書バンドルを管理し、新しい接続検証を伴う証明書のローテーションを行います。"
---

# TLS証明書の作成、管理、およびローテーション

MQTT TLS、WSS、ダッシュボードのHTTPS、またはアウトバウンドサービス用の証明書を準備します。EMQXはPEMファイルパスをサポートし、バージョン6.1以降では再利用可能な管理バンドルにも対応しています。

## 証明書のソースを選択する

クライアントが既存の信頼ストアを通じてパブリックホスト名を信頼すべき場合はパブリックCAを使用してください。デバイスやサービスへの信頼配布を管理する場合は、エンタープライズ／プライベートCAを使用します。プライベートCAは、発行、鍵保護、失効、更新のプロセスが要件を満たす場合に本番環境のデプロイをサポートできます。

`etc/certs`に同梱されている証明書はテスト用です。本番環境でエンドポイントを公開する前に必ず置き換えてください。証明書のSAN、用途、信頼チェーン、秘密鍵はTLSの相互運用性に重要であり、組織の検証だけではこれらの特性は保証されません。

## プライベートテストCAの作成

以下のOpenSSL 3コマンドは、使い捨てのローカルCAと`localhost`および`127.0.0.1`用のサーバー証明書を作成します。新しいプライベートディレクトリで実行してください。CAの秘密鍵は発行者が保持し、EMQXやクライアントにコピーしないでください。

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

OpenSSLはCA鍵のパスフレーズを求めます。このCA証明書は自己署名であり、以下のリーフ証明書はこのCAによって署名されています。

## サーバー証明書の発行

実際のホスト名を使用する場合はSANの値を置き換えてください。Common Nameはサブジェクトを識別しますが、ホスト名/IPのSANの代わりにはなりません。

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

`server.crt: OK`が期待されます。中間CAがサーバー証明書を発行する場合は、リーフ証明書を最初に、中間証明書をその後にサーバーチェーンファイルに含めてください。クライアントは信頼されたルートを別途保持します。

## クライアント証明書の発行

相互TLSの場合は、`clientAuth`の拡張キー使用法を持つ一意のクライアントIDを発行します。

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

クライアントには独自の証明書／鍵とサーバーCAの信頼バンドルを渡します。EMQXにはクライアント検証用のサーバー証明書／鍵とCAバンドルを渡します。証明書のサブジェクトをMQTTのIDにマッピングする方法は別の[X.509設定](../../guides/access-control/authn/x509.md)です。

## パスベースの証明書

`certfile`、`keyfile`、およびピア検証が必要な場合は`cacertfile`を通じてファイルを参照します。ファイルは各関連ノードの設定されたパスでEMQXが読み取れる必要があります。コンテナにマウントする場合は明示的に行ってください。

| ファイル | 用途 |
| --- | --- |
| サーバーチェーン | リーフ証明書の後に中間証明書を続けるチェーン。 |
| サーバー鍵 | リーフ証明書に対応する秘密鍵。読み取り権限を制限してください。 |
| CAバンドル | ピア検証用の信頼アンカー。サーバーチェーンの代わりではありません。 |

[TLSリスナーの例](enable.md#enable-server-authentication)を参照して適用してください。ファイルの展開や更新は独自の証明書管理ツールで行います。

## 管理証明書

自動証明書発行と更新には[EMQX ACMEプラグイン](../../guides/extensions/plugin-catalog/6.3/emqx-acme.md)を参照してください。アウトバウンドTLSクライアントが信頼する証明書は[アウトバウンドTLS用の信頼CA証明書](../../guides/network/tls-certificate.md#trusted-ca-certificates-for-outbound-tls)を参照してください。

バンドルは名前とオプションのテナントネームスペースを持ちます。MQTT SSL/WSSリスナー、ダッシュボードHTTPS、対応するTLSコネクターで再利用可能です。EMQXはバンドルの素材を`data/certs2/`に格納し、内部ファイルを直接変更するのではなくダッシュボードやAPIで管理します。

| バンドル内のファイル | APIフィールド | 用途 |
| --- | --- | --- |
| `key.pem` | `key` | 秘密鍵。 |
| `chain.pem` | `chain` | リーフおよび中間証明書チェーン。 |
| `ca.pem` | `ca` | オプションのCA信頼バンドル（ピア検証用）。 |
| `key-password` | `key_password` | 暗号化された秘密鍵のパスフレーズ（オプション）。 |

### プライベートファイルの権限

EMQX 6.3.4以降、REST API経由で管理証明書バンドルの`key.pem`または`key-password`をアップロードまたは置換すると、EMQXは書き込み前にファイルモードを`0600`に設定します。ファイル所有者のみが読み書き可能です。モード設定に失敗するとアップロードは失敗します。`chain.pem`と`ca.pem`のデフォルトの権限処理は変わりません。

EMQXは以前のリリースで書き込まれたファイルやクラスタ参加時にコピーされたファイルの権限を自動修正しません。アップグレードまたは管理証明書バンドルのコピー完了後、影響を受ける各ノードで以下のコマンドを実行してください。ノードはEMQX 6.3.4以降である必要があります。

```bash
emqx eval 'emqx_managed_certs:ensure_private_file_modes().'
```

このコマンドはローカルノードのグローバルおよびネームスペース管理証明書バンドルをチェックし、プライベートファイルの権限のみを修正します。通常ファイルでないものやメタデータが読めないパスはスキップします。`ok`は権限変更の失敗がなかったことを意味します。`{error, ...}`は権限変更に失敗したファイルと理由を示します。

### ダッシュボードでバンドルを作成する

1. **管理** -> **証明書**を開き、**作成**を選択します。
2. 名前を入力します。グローバルバンドルの場合はネームスペーススイッチをオフのままにし、管理権限のあるテナントネームスペースを選択することもできます。
3. TLS証明書チェーンと対応する鍵を提供します。相互TLSやピア検証が必要なアウトバウンド接続の場合はCAバンドルと鍵のパスフレーズを追加します。
4. 保存し、リスナーやコネクターでバンドルを選択します。

グローバル管理者はグローバルおよびテナントバンドルを管理できます。ネームスペーススコープのユーザーは自分のネームスペース内のバンドルを管理可能です。ネームスペースセレクターで既存バンドルの検索、編集、依存関係の確認ができます。

### API経由でバンドルを管理する

APIはPEM文字列を含む**JSONフィールド**を受け入れます。ルートは`/api/v5`で始まり、操作に許可されたAPIキーで認証します。

| 操作 | グローバルルート | テナントルート |
| --- | --- | --- |
| 作成または更新 | `POST /certs/global/name/{name}` | `POST /certs/ns/{namespace}/name/{name}` |
| バンドル一覧取得 | `GET /certs/global/list` | `GET /certs/ns/{namespace}/list` |
| 利用可能ファイル種別一覧 | `GET /certs/global/name/{name}` | `GET /certs/ns/{namespace}/name/{name}` |
| バンドルまたはファイル削除 | `DELETE /certs/global/name/{name}` | `DELETE /certs/ns/{namespace}/name/{name}` |

Python 3がない場合はインストールしてください。上記例の`server.key`、`server.crt`、`rootCA.crt`があるディレクトリ（`emqx-tls-test`）で、秘密鍵をコマンド引数に含めずに`bundle.json`を作成するには以下を実行します。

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

同じディレクトリにいて、`EMQX_API_KEY`にAPIキー識別子を設定します。CurlはAPIシークレットをプロンプトします。

```bash
curl --fail-with-body --user "$EMQX_API_KEY" \
  --write-out '\nHTTP %{http_code}\n' \
  -H 'Content-Type: application/json' \
  --data-binary @bundle.json \
  http://127.0.0.1:18083/api/v5/certs/global/name/mqtt-server
```

`HTTP 204`が期待されます。リモート管理エンドポイントにはHTTPSを使用してください。秘密鍵を含むためリクエスト後は`bundle.json`を削除してください。暗号化鍵の場合はJSONに`key_password`を含めます。APIは`acc_key`（アカウント鍵）も受け入れますが、この手動発行TLSバンドルでは必須ではありません。

ファイルを1つ削除するにはDELETEルートに`?kind=key`、`chain`、`ca`、`key_password`、または`acc_key`を付加します。EMQX 6.1.4以降、設定がバンドルを参照している場合は削除が拒否されます。`400`レスポンスにはネームスペース別に`referencing_configs`が含まれます。すべての依存関係を更新して再試行してください。`force_delete=true`はこのチェックを回避しません。

## SNIによる複数証明書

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

EMQXはクライアントのSNIに一致するエントリを選択し、一致しない場合は最初のエントリを使用します。グローバルバンドルの場合は`namespace`を省略します。各証明書のSANはホスト名に合わせて設定し、両方の名前にマッチするクライアントとSNIを送信しないクライアントの両方をテストしてください。これは証明書選択であり、テナント認可ではありません。OCSPスタップリングは管理証明書選択リストと併用できません。

## ローテーションと検証

1. パスまたはバンドルを使用するすべてのリスナーとコネクターを一覧化します。現在の証明書のフィンガープリントと有効期限を記録し、ロールバック用に前の素材を安全に保管します。
2. 置換チェーン、SAN、鍵の一致、クライアント信頼を適用前に検証します。CA変更の場合はサーバー証明書切り替え前に互換性のある信頼アンカーを配布してください。
3. ファイルベース証明書は各ノードで参照ファイルを一貫して置換します。管理バンドルはダッシュボード/API経由で内容を更新し、更新はそのバンドルを参照するすべてのリソースに反映されます。
4. 各ノードとホスト名に対して**新しい**TLS接続を確立します。提示された証明書を検査し、アプリケーションメッセージで検証します。証明書キャッシュや既存のアウトバウンド接続により置換が反映されるまで遅延する場合があります。既存のMQTT接続はファイル変更だけでハンドシェイクを再実行しません。
5. 検証に失敗した場合は前の一致する証明書／鍵を復元し、新しい接続を再検査します。ロールアウトとロールバック期間が完了するまで古い素材は削除しないでください。

EMQXはブローカー再起動なしで証明書ファイルをリロードできます。名目上のキャッシュ間隔を既存接続が置換を採用した保証とみなさないでください。ローテーション手順中に特定のリスナーやコネクターの動作をテストしてください。

続けて[TLSリスナー設定](enable.md)、[クライアント失効](crl.md)、または[サーバーOCSPスタップリング](ocsp.md)を参照してください。
