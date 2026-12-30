---
description: "EMQXでテスト証明書を作成し、証明書バンドルを管理し、新しい接続検証を用いた証明書のローテーションを行う方法。"
---

# TLS証明書の作成、管理、およびローテーション

MQTT TLS、WSS、ダッシュボードHTTPS、またはアウトバウンドサービス用の証明書を準備します。EMQXはPEMファイルパスをサポートし、バージョン6.1以降は再利用可能な管理バンドルにも対応しています。

## 証明書のソースを選択する

クライアントが既存の信頼ストアを通じてパブリックホスト名を信頼すべき場合は、パブリックCAを使用します。デバイスやサービスへの信頼配布を管理する場合は、エンタープライズ／プライベートCAを使用します。プライベートCAは、発行、鍵保護、失効、更新のプロセスが要件を満たしている場合に本番環境でのデプロイをサポートします。

`etc/certs`に同梱されている証明書はテスト用です。本番環境のエンドポイント公開前に必ず置き換えてください。証明書のSAN、用途、信頼チェーン、秘密鍵はTLSの相互運用性に重要であり、組織の検証だけではこれらの特性は保証されません。

## プライベートテストCAの作成

以下のOpenSSL 3コマンドは、使い捨てのローカルCAと`localhost`および`127.0.0.1`用のサーバー証明書を作成します。新しいプライベートディレクトリで実行してください。CAの秘密鍵は発行者側に保持し、EMQXやクライアントにコピーしないでください。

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

OpenSSLはCA鍵のパスフレーズを求めます。このCA証明書は自己署名であり、以下のリーフ証明書はこのCAによって署名されます。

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

`server.crt: OK`が期待されます。中間CAがサーバー証明書を発行する場合は、リーフ証明書を先頭に置き、中間証明書をその後に連結したサーバーチェーンファイルを作成してください。クライアントは信頼されたルートを別途保持します。

## クライアント証明書の発行

相互TLSの場合は、`clientAuth`の拡張キー用途を持つユニークなクライアントIDを発行します。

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

クライアントには独自の証明書／鍵とサーバーCAの信頼バンドルを渡します。EMQXにはサーバー証明書／鍵とクライアント検証用のCAバンドルを渡します。証明書サブジェクトをMQTTのIDにマッピングする設定は別の[X.509設定](../../guides/access-control/authn/x509.md)です。

## パスベース証明書

`certfile`、`keyfile`、およびピア検証が必要な場合は`cacertfile`を通じてファイルを参照します。ファイルは各ノードの設定パスでEMQXが読み取り可能でなければなりません。コンテナ内に明示的にマウントしてください。

| ファイル | 用途 |
| --- | --- |
| サーバーチェーン | リーフ証明書に続く中間証明書群 |
| サーバー鍵 | リーフに対応する秘密鍵。読み取り権限を制限すること。 |
| CAバンドル | ピア検証用の信頼アンカー。サーバーチェーンの代替ではありません。 |

[TLSリスナーの例](enable.md#enable-server-authentication)を参照して適用してください。ファイルの配布や更新は独自の証明書ツールで管理します。

## 管理証明書

自動証明書発行と更新については[EMQX ACMEプラグイン](../../guides/extensions/plugin-catalog/6.3/emqx-acme.md)を参照してください。アウトバウンドTLSクライアントが信頼する証明書については[アウトバウンドTLSの信頼CA証明書](../../guides/network/tls-certificate.md#trusted-ca-certificates-for-outbound-tls)を参照してください。

バンドルは名前とオプションのテナントネームスペースを持ちます。MQTT SSL/WSSリスナー、ダッシュボードHTTPS、対応するTLSコネクターで再利用可能です。EMQXは`data/certs2/`にバンドル素材を保存し、内部ファイルを直接変更せずにダッシュボードやAPIで管理します。

| バンドル内のファイル | APIフィールド | 用途 |
| --- | --- | --- |
| `key.pem` | `key` | 秘密鍵 |
| `chain.pem` | `chain` | リーフおよび中間証明書チェーン |
| `ca.pem` | `ca` | オプションのCA信頼バンドル（ピア検証用） |
| `key-password` | `key_password` | 暗号化された秘密鍵のパスフレーズ（オプション） |

### プライベートファイルの権限

REST API経由で管理証明書バンドルの`key.pem`または`key-password`をアップロードまたは置換すると、EMQXは書き込み前にファイルモードを`0600`に設定します。ファイル所有者のみが読み書き可能です。モード設定に失敗するとアップロードは失敗します。`chain.pem`と`ca.pem`のデフォルト権限処理は変わりません。

EMQXは以前のリリースで書き込まれたファイルやクラスター参加時にコピーされたファイルの権限を自動修正しません。アップグレードやバンドルコピー後に影響を受ける各ノードで以下のコマンドを実行してください。ノードはEMQX 6.3.4以降である必要があります。

```bash
emqx eval 'emqx_managed_certs:ensure_private_file_modes().'
```

このコマンドはローカルノードのグローバルおよびネームスペース管理証明書バンドルをチェックし、プライベートファイルの権限のみを修正します。通常ファイル以外やメタデータが読めないパスはスキップします。`ok`は権限変更失敗がなかったことを示し、一部ファイルはスキップされている可能性があります。`{error, ...}`は変更できなかったファイルと理由を示します。

### ダッシュボードでバンドルを作成する

1. **管理** -> **証明書**を開き、**作成**を選択します。
2. 名前を入力します。グローバルバンドルの場合はネームスペーススイッチをオフのままにし、管理権限のあるテナントネームスペースを選択することもできます。
3. TLS証明書チェーンと対応する鍵を提供します。相互TLSやピア検証を行うアウトバウンド接続にはCAバンドルと鍵のパスフレーズを追加してください。
4. 保存後、リスナーやコネクターでバンドルを選択します。

グローバル管理者はグローバルおよびテナントバンドルを管理できます。ネームスペーススコープのユーザーは自分のネームスペース内のバンドルを管理可能です。ネームスペースセレクターで既存バンドルを検索、編集、依存関係の確認、削除前の検査ができます。

### API経由でバンドルを管理する

APIはPEM文字列を含むJSONフィールドを受け付けます。ルートは`/api/v5`で始まり、操作に許可されたAPIキーで認証します。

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

同じディレクトリにいて、`EMQX_API_KEY`をAPIキー識別子に設定します。CurlはAPIシークレットをプロンプトで求めます。

```bash
curl --fail-with-body --user "$EMQX_API_KEY" \
  --write-out '\nHTTP %{http_code}\n' \
  -H 'Content-Type: application/json' \
  --data-binary @bundle.json \
  http://127.0.0.1:18083/api/v5/certs/global/name/mqtt-server
```

`HTTP 204`が期待されます。リモート管理エンドポイントにはHTTPSを使用してください。秘密鍵を含むためリクエスト後は`bundle.json`を削除してください。暗号化鍵の場合はJSONに`key_password`を含めます。APIは`acc_key`（アカウント鍵素材）も受け付けますが、手動発行TLSバンドルでは不要です。

ファイルを1つだけ削除する場合はDELETEルートに`?kind=key`、`chain`、`ca`、`key_password`、または`acc_key`を付加します。EMQX 6.1.4以降、バンドルを参照する設定がある間は削除を拒否します。`400`レスポンスにはネームスペース別に`referencing_configs`が含まれます。依存関係をすべて更新して再試行してください。`force_delete=true`はこのチェックを回避しません。

## SNI対応の複数証明書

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

EMQXはクライアントのSNIに一致するエントリを選択し、一致しない場合は最初のエントリを使用します。グローバルバンドルの場合は`namespace`を省略します。各証明書のSANはホスト名に合わせて設定し、一致する名前とSNIを送信しないクライアントの両方をテストしてください。これは証明書選択であり、テナント認可ではありません。OCSPステープリングは管理証明書選択リストと併用できません。

## ローテーションと検証

1. パスまたはバンドルを使用するすべてのリスナーとコネクターを調査します。現在の証明書のフィンガープリントと有効期限を記録し、ロールバック用に以前の素材を安全に保管します。
2. 置換チェーン、SAN、鍵の一致、クライアント信頼を適用前に検証します。CA変更の場合はサーバー証明書切り替え前に互換性のある信頼アンカーを配布してください。
3. ファイルベース証明書は各ノードで参照ファイルを一貫して置換します。管理バンドルはダッシュボード/API経由で内容を更新し、参照するすべてのリソースに影響します。
4. 各ノードとホスト名に対して**新しい**TLS接続を確立します。提示された証明書を確認し、アプリケーションメッセージで検証します。証明書キャッシュや既存のアウトバウンド接続により置換が反映されるまで遅延することがあります。既存のMQTT接続はファイル変更だけでハンドシェイクを再実行しません。
5. 検証に失敗した場合は以前の証明書／鍵を復元し、新しい接続を再確認します。ロールアウトとロールバック期間が終了するまで古い素材は削除しないでください。

EMQXはブローカー再起動なしで証明書ファイルをリロード可能です。名目上のキャッシュ間隔を既存接続が置換を採用した保証とみなさないでください。ローテーション手順中の特定リスナーやコネクターの動作を必ずテストしてください。

続けて[TLSリスナー設定](enable.md)、[クライアント失効](crl.md)、または[サーバーOCSPステープリング](ocsp.md)をご覧ください。
