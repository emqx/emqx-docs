<span id="mqttファイル転送のクイックスタート"></span>

# ファイルのアップロードと検証

<span id="quick-start-with-mqtt-file-transfer"></span>

手順1～4では、MQTTでファイルをアップロードします。EMQXはセグメントを組み立て、デフォルトで[ローカルディスクにエクスポート](./broker.md#ローカルディスクへのファイルエクスポート)します。次に、EMQX APIでファイルをダウンロードし、元のファイルと比較します。[S3へのエクスポート](./broker.md#s3バケットへのファイルエクスポート)も試すことができます。

## 事前準備

[クイックスタート](../../get-started/quick-start.md)に従って、他の環境から隔離したテスト用インスタンスを用意します。この例では、Python 3.12とPaho MQTT 1.6.1で `emqx-ft` 0.1.1を使用します。

- ローカルに新しいEMQXインスタンスを用意し、ポート1883でTCPリスナーを起動します。リスナーとネームスペースにはマウントポイントを設定しないでください。サンプルクライアントは認証とTLSに対応していません。セキュリティを設定したリスナーに接続する場合は、対応するMQTTライブラリを使って[クライアント側のプロトコル](./client.md)を実装してください。
- Git、Python 3.12、curl 7.76以降、jq、cmp、shasumをインストールします。ディレクトリ構造も確認する場合は、ブローカーのホストにtreeが必要です。ファイル転送の設定、ファイルの一覧取得、ダウンロードには、管理者ロールと `connections` スコープを持つ[グローバルAPIキー](../../guides/api-keys.md)を使用します。シェルで `EMQX_API_KEY` と `EMQX_API_SECRET` を設定してください。Dashboardのパスワードは使用しないでください。
- 変更前に設定を保存し、すべての手順を同じシェルで実行してください。

::: warning 重要

ネームスペースに属するDashboardユーザーとAPIキーでは、ロールやスコープにかかわらず、ファイル転送APIでファイルの一覧を取得したり、ローカルに保存されたファイルをダウンロードしたりすることはできません。グローバルDashboardユーザーまたはグローバルAPIキーで認証してください。S3の場合、EMQXでの認証が必要なのは一覧取得時のみです。ダウンロード時は、返された事前署名URLを使ってS3がアクセスを制御します。

:::

新しい作業ディレクトリでホストのポートを設定します。Dockerの場合は公開ポートを使用してください。

```bash
umask 077
EMQX_BASE_URL='http://127.0.0.1:18083'
MQTT_PORT=1883
```

<span id="upload-a-file-and-store-it-on-local-disk"></span>

<span id="ファイルをアップロードしてローカルディスクに保存する"></span>

## 1. ファイル転送を有効にする

新しいテスト用インスタンスでデフォルト設定を保存し、ファイル転送を有効にします。どちらかのリクエストが失敗した場合は、作業を中断してください。シークレットがマスクされている設定には、このバックアップ方法を使用しないでください。

```bash
curl --fail-with-body --silent --show-error \
  --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  "$EMQX_BASE_URL/api/v5/file_transfer" > file-transfer-before.json &&
curl --fail-with-body --silent --show-error \
  --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  --request PUT --header 'Content-Type: application/json' \
  --data '{"enable":true}' \
  "$EMQX_BASE_URL/api/v5/file_transfer"
```

`enable` が `true` で、ローカルへのエクスポートのみが有効であることを確認します。EMQXはセグメントを `<data_dir>/file_transfer/segments` に保存し、`fin` が成功すると、組み立てたファイルを `<data_dir>/file_transfer/exports` にエクスポートします。

APIリクエストの代わりに、次の設定を `etc/emqx.conf` に追加してインスタンスを起動または再起動することもできます。

```hocon
file_transfer {
  enable = true
}
```

<span id="prepare-the-example-client"></span>

## 2. サンプルクライアントをインストールする

仮想環境にサンプルクライアントをインストールし、小さなテストファイルを作成します。

```bash
git clone https://github.com/emqx/emqx-ft.git
cd emqx-ft
git checkout 0a9b85f1c620496cc23033199b3148bd9748716c
python3 -m venv .venv
. .venv/bin/activate
python -m pip install .
echo "EMQX file transfer verification" > test-file.txt
```

クライアントはファイル全体のSHA-256チェックサムを計算し、`init`、各セグメント、`fin` の順に送信します。ローカルディスクとS3のどちらの例でも、次のオプションを使用します。

| パラメーター | 説明 |
| ---------------- | ------------------------------------------------------------ |
| `--file` | アップロードするファイルのパス。 |
| `--file-id` | アップロードするファイルの一意の識別子。 |
| `--segment-size` | セグメントサイズ（バイト単位）。クライアントはこのサイズでファイルを分割してアップロードします。 |
| `--client-id` | ファイルをアップロードするクライアントを識別するクライアントID。 |
| `--file-name` | アップロード後のファイル名。 |

## 3. ファイルをアップロードする

新たにアップロードするたびに、新しいファイルIDを使用します。この例ではセグメントサイズを10バイトに設定し、テストファイルを複数のセグメントに分割します。

```bash
emqx-ft --host 127.0.0.1 --port "$MQTT_PORT" --file test-file.txt \
  --file-id file-id-1 --segment-size 10 \
  --client-id client-1 --file-name uploaded-test-file.txt
```

## 4. ファイルをダウンロードして比較する

1. エクスポート結果を確認します。サンプルクライアントは最終結果を確認せずに終了します。

   `fin` が成功すると、EMQXによるファイルの組み立てとエクスポートが完了しています。データディレクトリが `/var/lib/emqx` の場合は、ブローカー上で次のようにファイルとマニフェストを確認できます。

   ```bash
   tree /var/lib/emqx/file_transfer/exports
   ```

   ```text
   .../client-1/file-id-1/uploaded-test-file.txt
   .../client-1/file-id-1/uploaded-test-file.txt.MANIFEST.json
   ```

2. 今回の転送情報を取得し、ファイル名、サイズ、タイムスタンプ、メタデータ、ダウンロードURIを確認します。すべてのエクスポート済みファイルを一覧表示するには、パスからクライアントIDとファイルIDを省略します。

   ```bash
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" \
     "$EMQX_BASE_URL/api/v5/file_transfer/files/client-1/file-id-1" > transfer.json
   jq '.files[] | {clientid, fileid, name, size, timestamp, metadata, uri}' transfer.json
   ```

   以下はレスポンスの抜粋です。必ず実際のレスポンスに含まれるURIを使用してください。

   ```json
   {
     "clientid": "client-1",
     "fileid": "file-id-1",
     "name": "uploaded-test-file.txt",
     "size": 32,
     "metadata": {"name": "uploaded-test-file.txt", "checksum": "..."},
     "timestamp": "2026-01-01T00:00:00Z",
     "uri": "/api/v5/file_transfer/file?node=...&fileref=..."
   }
   ```

3. `uploaded-test-file.txt` をダウンロードし、元のファイルと比較します。ノードとファイルの参照情報を含む相対URIを、レスポンスで返されたとおりに使用してください。

   ```bash
   FILE_URI=$(jq -er '.files[0].uri' transfer.json) &&
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" "$EMQX_BASE_URL$FILE_URI" -o downloaded-test-file.txt &&
   cmp test-file.txt downloaded-test-file.txt &&
   shasum -a 256 test-file.txt downloaded-test-file.txt
   ```

   ファイルが一致すると、`cmp` は何も出力せずに終了ステータス `0` を返し、`shasum` は両ファイルに対して同じSHA-256ダイジェストを表示します。

<span id="upload-a-file-and-store-it-on-s3-buckets"></span>

<span id="ファイルをアップロードしてs3バケットに保存する"></span>

## （任意）ファイルをS3にエクスポートする

S3へのエクスポートを試す場合は、最初のインスタンスで[元の設定に戻して](#テスト環境のクリーンアップ)から、インスタンスを停止してポートを解放します。仮想環境は有効にしたまま、手順2のテストファイルも残しておきます。同じポートで新しいインスタンスを起動し、`EMQX_API_KEY` と `EMQX_API_SECRET` を更新します。アップロードとダウンロードのコマンドは `emqx-ft` ディレクトリで実行してください。

Amazon S3またはMinIOの既存のバケットを使用します。オブジェクトの一覧も確認する場合は、[s3cmd](https://github.com/s3tools/s3cmd)を設定してください。例のエンドポイント、バケット、認証情報はご自身の環境に合わせて置き換え、[S3へのエクスポート](./broker.md#s3バケットへのファイルエクスポート)のみを有効にします。

プライベートCAを使用する場合は、各ノードに[TLS設定](./broker.md#s3バケットへのファイルエクスポート)を適用し、ダウンロード先のホストで `CURL_CA_BUNDLE` にCA証明書のパスを設定します。

1. 次の設定を `etc/emqx.conf` に追加し、テスト用インスタンスを起動または再起動します。

   ```hocon
   file_transfer {
     enable = true
     storage.local.exporter.local.enable = false
     storage.local.exporter.s3 {
       enable = true
       host = "s3.us-east-1.amazonaws.com"
       port = 443
       access_key_id = "<ACCESS_KEY_ID>"
       secret_access_key = "<SECRET_ACCESS_KEY>"
       bucket = "my-bucket"
       transport_options {
         ssl.enable = true
         connect_timeout = 15s
       }
     }
   }
   ```

2. 新しいファイルID（`file-id-2`）を使って同じファイルをアップロードします。

   ```bash
   emqx-ft --host 127.0.0.1 --port "$MQTT_PORT" --file test-file.txt \
     --file-id file-id-2 --segment-size 10 \
     --client-id client-1 --file-name uploaded-test-file.txt
   ```

3. エクスポート結果を確認します。サンプルクライアントは最終結果を確認せずに終了します。

   必要に応じて、バケット内のオブジェクトを確認します。

   ```bash
   s3cmd ls -r s3://my-bucket/client-1/file-id-2/
   ```

4. 今回の転送情報を取得します。S3の場合、一覧に `metadata` は含まれません。次のコマンドは事前署名URLを `transfer.json` に保存しますが、画面には表示しません。このファイルは第三者に公開しないでください。すべてのエクスポート済みファイルを一覧表示するには、パスから両方のIDを省略します。

   ```bash
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" \
     "$EMQX_BASE_URL/api/v5/file_transfer/files/client-1/file-id-2" > transfer.json
   jq '.files[] | {clientid, fileid, name, size, timestamp}' transfer.json
   ```

   出力例：

   ```json
   {
     "clientid": "client-1",
     "fileid": "file-id-2",
     "name": "uploaded-test-file.txt",
     "size": 32,
     "timestamp": "2026-01-01T00:00:00Z"
   }
   ```

5. `uploaded-test-file.txt` をダウンロードし、元のファイルと比較します。返された事前署名URL全体をそのまま使用します。URLは第三者に公開せず、EMQXの認証情報は絶対にS3に送信しないでください。

   ```bash
   FILE_URI=$(jq -er '.files[0].uri' transfer.json) &&
   curl -fsS "$FILE_URI" -o downloaded-test-file.txt &&
   cmp test-file.txt downloaded-test-file.txt &&
   shasum -a 256 test-file.txt downloaded-test-file.txt
   ```

   ファイルが一致すると、`cmp` は何も出力せずに終了ステータス `0` を返し、`shasum` は両ファイルに対して同じSHA-256ダイジェストを表示します。

<span id="troubleshoot-and-clean-up"></span>

<span id="if-the-result-is-missing"></span>

## トラブルシューティング

| 症状 | 確認事項 |
| --- | --- |
| APIが `503` を返す。 | ファイル転送が有効で、ストレージにアクセスできることを確認します。S3の場合は権限、エンドポイント、TLS証明書の信頼設定を確認します。 |
| 接続に成功してもファイルが表示されない。 | マウントポイント、実効クライアントID、コマンドのパブリッシュ権限、ブローカーのログを確認します。 |
| ファイルの組み立てに失敗する。 | オフセット、セグメントの欠落や期限切れ、ファイルの総サイズ、チェックサム、ディスクの空き容量を確認します。 |
| ダウンロードに失敗する。 | 転送情報を再取得して新しいURIを取得します。ローカルの場合はノードの稼働状況とAPIキーの権限を、S3の場合はURLの有効期限とCAの信頼設定を確認します。 |
| ファイルが一致しない。 | 元のファイルとログを保管し、[コマンドの実行結果](./client.md#レスポンスメッセージ)を確認します。原因を解消してから新しいファイルIDで再試行します。 |

本番環境では、パブリッシュする前に[レスポンストピックをサブスクライブ](./client.md#コマンド実行結果の取得)してください。コマンドのトピックとパケット識別子を使って各レスポンスを照合します。

<span id="clean-up-and-continue"></span>

## テスト環境のクリーンアップ

インスタンスを切り替える前、またはテストを終了する前に、各インスタンスの設定を元に戻します。`etc/emqx.conf` を編集した場合は、変更を取り消してインスタンスを再起動します。APIでローカルへのエクスポートを有効にした場合は、`file-transfer-before.json` を保存した `emqx-ft` の親ディレクトリから、元のインスタンスに対してのみ次のコマンドを実行してください。

```bash
curl --fail-with-body --silent --show-error \
  --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  --request PUT --header 'Content-Type: application/json' \
  --data-binary @file-transfer-before.json \
  "$EMQX_BASE_URL/api/v5/file_transfer"
```

すべてのテストが終わったら、`unset FILE_URI` を実行し、`emqx-ft` からテストファイルと `transfer.json` を削除して、`deactivate` を実行します。ファイル転送を無効にしても、[エクスポート済みファイル](./broker.md#エクスポート済みファイルの管理)は削除されません。

設定が元に戻ったことを確認してからバックアップを削除します。[ファイルの保持と削除の手順](./broker.md#エクスポート済みファイルの管理)に従い、テストでエクスポートしたファイルだけを削除してください。
