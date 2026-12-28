# ファイルのアップロードと検証

<span id="quick-start-with-mqtt-file-transfer"></span>

ステップ1〜4では、MQTT経由でファイルをアップロードします。EMQXはファイルを組み立て、デフォルトで[ローカルディスクにエクスポート](./broker.md#export-files-to-local-disk)します。その後、EMQXのAPIを通じてファイルをダウンロードし、元のファイルと比較します。[S3へのファイルエクスポート](./broker.md#export-files-to-s3)も試すことができます。

## はじめに

[クイックスタート](../../get-started/quick-start.md)の分離されたインスタンスを使用してください。例では `emqx-ft` 0.1.1、Python 3.12、Paho MQTT 1.6.1を使用しています。

- 新規のローカルEMQXインスタンスを用意し、ポート1883でTCPリスナーを有効にし、リスナーやネームスペースのマウントポイントは設定しないでください。例のクライアントは認証やTLSをサポートしていません。セキュアなリスナーを使う場合は、適切なMQTTライブラリで[クライアントプロトコル](./client.md)を実装してください。
- Git、Python 3.12、curl 7.76以上、jq、cmp、shasumをインストールしてください。オプションのディレクトリ一覧表示にはブローカー側でtreeが必要です。ファイル転送の設定およびファイルの一覧取得・ダウンロードには、管理者ロールかつ`connections`スコープを持つ[グローバルAPIキー](../../guides/api-keys.md)を使い、シェルで`EMQX_API_KEY`と`EMQX_API_SECRET`を設定してください。ダッシュボードのパスワードは使用しないでください。
- 設定変更前に必ず現在の設定を保存し、同じシェル環境を使い続けてください。

::: warning 重要なお知らせ

ネームスペース付きダッシュボードユーザーおよびAPIキーは、ロールやスコープに関わらず、ファイル転送のエンドポイントでファイルの一覧取得やローカル保存ファイルのダウンロードを行えません。グローバルダッシュボードユーザーまたはグローバルAPIキーで認証してください。S3ストレージの場合、ファイル一覧取得にのみEMQX認証が必要で、アクセス制御は返される署名付きURLによってS3側で行われます。

:::

新しい作業ディレクトリでホストのポートを設定します。Dockerの場合は公開ポートを使用してください。

```bash
umask 077
EMQX_BASE_URL='http://127.0.0.1:18083'
MQTT_PORT=1883
```

<span id="upload-a-file-and-store-it-on-local-disk"></span>

## 1. ファイル転送を有効化する

新規テストインスタンスで、デフォルト設定を保存し、ファイル転送を有効にします。いずれかのリクエストが失敗した場合は停止してください。マスクされたシークレットを含む設定にはこのバックアップ手順を使用しないでください。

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

`enable`が`true`で、ローカルエクスポートのみが有効になっていることを確認してください。EMQXはセグメントを`<data_dir>/file_transfer/segments`に保存し、`fin`が成功すると組み立てたファイルを`<data_dir>/file_transfer/exports`にエクスポートします。

または、APIリクエストをスキップして、`etc/emqx.conf`に以下を追加し、インスタンスを起動または再起動してください。

```hocon
file_transfer {
  enable = true
}
```

<span id="prepare-the-example-client"></span>

## 2. 例のクライアントをインストールする

仮想環境に例のクライアントをインストールし、小さなファイルを作成します。

```bash
git clone https://github.com/emqx/emqx-ft.git
cd emqx-ft
git checkout 0a9b85f1c620496cc23033199b3148bd9748716c
python3 -m venv .venv
. .venv/bin/activate
python -m pip install .
echo "EMQX file transfer verification" > test-file.txt
```

クライアントはファイル全体のSHA-256チェックサムを計算し、`init`、セグメント、`fin`を送信します。両方の例で以下のオプションを使用します。

| パラメーター        | 説明                                                         |
| ------------------ | ------------------------------------------------------------ |
| `--file`           | アップロードするファイルのパス。                             |
| `--file-id`        | アップロードするファイルの一意識別子。                       |
| `--segment-size`   | セグメントサイズ（バイト単位）。クライアントはこの値でファイルを分割します。 |
| `--client-id`      | ファイルアップロード操作を行うクライアントのID。             |
| `--file-name`      | アップロード後のファイル名。                                 |

## 3. ファイルをアップロードする

新しいアップロードごとに新しいファイルIDを使用してください。10バイトのセグメントサイズでテストファイルは複数のセグメントに分割されます。

```bash
emqx-ft --host 127.0.0.1 --port "$MQTT_PORT" --file test-file.txt \
  --file-id file-id-1 --segment-size 10 \
  --client-id client-1 --file-name uploaded-test-file.txt
```

## 4. ダウンロードして比較する

1. エクスポートを確認します。例のクライアントは最終結果の検証なしに終了します。

   `fin`が成功すれば、EMQXはファイルを組み立ててエクスポートしています。データディレクトリが`/var/lib/emqx`の場合、ブローカー上でファイルとマニフェストを確認できます。

   ```bash
   tree /var/lib/emqx/file_transfer/exports
   ```

   ```text
   .../client-1/file-id-1/uploaded-test-file.txt
   .../client-1/file-id-1/uploaded-test-file.txt.MANIFEST.json
   ```

2. この転送を一覧表示します。名前、サイズ、タイムスタンプ、メタデータ、ダウンロードURIを確認してください。すべてのエクスポートを一覧表示する場合は、パスからクライアントIDとファイルIDを省略します。

   ```bash
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" \
     "$EMQX_BASE_URL/api/v5/file_transfer/files/client-1/file-id-1" > transfer.json
   jq '.files[] | {clientid, fileid, name, size, timestamp, metadata, uri}' transfer.json
   ```

   例（省略形）。必ずレスポンスの実際のURIを使用してください。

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

3. `uploaded-test-file.txt`をダウンロードし、元のファイルと比較します。ノードとファイル参照を含む返された相対URIを使用してください。

   ```bash
   FILE_URI=$(jq -er '.files[0].uri' transfer.json) &&
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" "$EMQX_BASE_URL$FILE_URI" -o downloaded-test-file.txt &&
   cmp test-file.txt downloaded-test-file.txt &&
   shasum -a 256 test-file.txt downloaded-test-file.txt
   ```

   成功すると、`cmp`はステータス`0`で無音終了し、`shasum`は両ファイルの同じSHA-256ダイジェストを表示します。

<span id="upload-a-file-and-store-it-on-s3-buckets"></span>

## （オプション）ファイルをS3にエクスポートする

このオプションテストでは、最初のインスタンスで[元の設定を復元](#clean-up-the-test-environment)し、ポートを解放するために停止します。仮想環境とステップ2のテストファイルはそのままにします。同じポートで新規インスタンスを起動し、`EMQX_API_KEY`と`EMQX_API_SECRET`を更新して、`emqx-ft`ディレクトリからアップロードとダウンロードコマンドを実行してください。

Amazon S3またはMinIOの既存バケットを使用します。オプションのオブジェクト一覧表示には[s3cmd](https://github.com/s3tools/s3cmd)を設定してください。サンプルのエンドポイント、バケット、認証情報はご自身のものに置き換えてください。[S3エクスポーター](./broker.md#export-files-to-s3)のみを有効にします。

プライベートCAを使う場合は、各ノードに[TLS設定](./broker.md#export-files-to-s3)を適用し、ダウンロードホストで`CURL_CA_BUNDLE`をCA証明書パスに設定してください。

1. `etc/emqx.conf`に以下の設定を適用し、テストインスタンスを起動または再起動します。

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

2. 新しいファイルID（`file-id-2`）で同じファイルをアップロードします。

   ```bash
   emqx-ft --host 127.0.0.1 --port "$MQTT_PORT" --file test-file.txt \
     --file-id file-id-2 --segment-size 10 \
     --client-id client-1 --file-name uploaded-test-file.txt
   ```

3. エクスポートを確認します。例のクライアントは最終結果の検証なしに終了します。

   必要に応じてバケット内のオブジェクトを確認します。

   ```bash
   s3cmd ls -r s3://my-bucket/client-1/file-id-2/
   ```

4. この転送を一覧表示します。S3の一覧表示では`metadata`は省略されます。コマンドは署名付きURLを`transfer.json`に保存しますが、出力には含めません。このファイルは非公開にしてください。すべてのエクスポートを一覧表示する場合は、パスから両IDを省略します。

   ```bash
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" \
     "$EMQX_BASE_URL/api/v5/file_transfer/files/client-1/file-id-2" > transfer.json
   jq '.files[] | {clientid, fileid, name, size, timestamp}' transfer.json
   ```

   例の出力：

   ```json
   {
     "clientid": "client-1",
     "fileid": "file-id-2",
     "name": "uploaded-test-file.txt",
     "size": 32,
     "timestamp": "2026-01-01T00:00:00Z"
   }
   ```

5. `uploaded-test-file.txt`をダウンロードし、元のファイルと比較します。署名付きURLを直接使用してください。非公開に保ち、EMQXの認証情報をS3に送信しないでください。

   ```bash
   FILE_URI=$(jq -er '.files[0].uri' transfer.json) &&
   curl -fsS "$FILE_URI" -o downloaded-test-file.txt &&
   cmp test-file.txt downloaded-test-file.txt &&
   shasum -a 256 test-file.txt downloaded-test-file.txt
   ```

   成功すると、`cmp`はステータス`0`で無音終了し、`shasum`は両ファイルの同じSHA-256ダイジェストを表示します。

<span id="troubleshoot-and-clean-up"></span>

<span id="if-the-result-is-missing"></span>

## トラブルシューティング

| 症状 | 確認事項 |
| --- | --- |
| APIが`503`を返す。 | ファイル転送が有効で、ストレージにアクセス可能か確認してください。S3の場合は権限、エンドポイント、TLSの信頼設定を確認してください。 |
| クライアントは接続するがファイルが現れない。 | マウントポイント、実際のクライアントID、コマンド権限、ブローカーのログを確認してください。 |
| 組み立てに失敗する。 | オフセット、欠損または期限切れのセグメント、総サイズ、チェックサム、ディスク容量を確認してください。 |
| ダウンロードに失敗する。 | 新しいURIを得るためにファイル一覧を再取得してください。ローカルエクスポートの場合はノードの可用性とAPIキーの権限を確認してください。S3の場合はURLの有効期限とCAの信頼を確認してください。 |
| ファイルが異なる。 | 元ファイルとログを保持し、[コマンド結果](./client.md#response-messages)を調査して原因を修正し、新しいファイルIDで再試行してください。 |

本番環境では、パブリッシュ前に[レスポンスのトピックをサブスクライブ](./client.md#read-command-results)し、各レスポンスをコマンドトピックとパケット識別子で対応付けてください。

<span id="clean-up-and-continue"></span>

## テスト環境のクリーンアップ

切り替えや終了前に各インスタンスを復元してください。`etc/emqx.conf`を編集した場合は変更を元に戻し、インスタンスを再起動してください。APIでローカルエクスポートを有効にした場合は、`emqx-ft`の親ディレクトリで保存した`file-transfer-before.json`を使い、元のインスタンスに対して以下のコマンドを実行してください。

```bash
curl --fail-with-body --silent --show-error \
  --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  --request PUT --header 'Content-Type: application/json' \
  --data-binary @file-transfer-before.json \
  "$EMQX_BASE_URL/api/v5/file_transfer"
```

すべてのテスト終了後、`unset FILE_URI`を実行し、`emqx-ft`内のテストファイルと`transfer.json`を削除し、`deactivate`を実行してください。ファイル転送を無効化しても[エクスポート済みファイル](./broker.md#manage-completed-files)は削除されません。

復元設定を確認後、バックアップは削除してください。テストエクスポートのみを削除するには、[ストレージ保持手順](./broker.md#manage-completed-files)に従ってください。
