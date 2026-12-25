# Rule SQL ユーザー定義関数（UDF）

`emqx_rule_udf` プラグインを使用すると、Rule SQL から独自の関数を呼び出せます。たとえば、MQTT メッセージ内の温度をルールアクションに渡す前に変換できます。EMQX はプログラムを保存し、外部の関数サーバーがそれを実行します。このプラグインは EMQX Enterprise 6.3.4 からベータ版として利用可能です。

## クイックスタート

この例では、ダッシュボードで Python 関数を作成・テストし、その関数をルールから呼び出して摂氏から華氏への温度変換を行います。

開始前に、EMQX Enterprise 6.3.4 以降と Docker が同一ホスト上で利用可能であり、EMQX がホスト上で直接稼働していることを確認してください。グローバル管理者としてダッシュボードにサインインします。このロールはプログラムの作成、編集、削除、テストが可能です。プログラムはネームスペース間で共有されます。ネームスペースユーザーはプログラムの読み取りとルールからの呼び出しが可能です。

### プラグインのインストールと起動

ご利用の EMQX リリースに対応した `emqx_rule_udf` パッケージを[ダウンロード](#download)セクションから取得してください。[プラグインのインストールと管理](../../plugin-management.md#install-and-manage-plugins)に従い、クラスタ管理プラグインとしてインストールおよび起動します。カスタムの `EMQX_FEATURES` リストを使用する場合は、`plugins` と `data_integration` を含めてください。

### 関数サーバーの起動

リファレンス関数サーバーのバージョン 0.3.1 以降を起動します。生成されたトークンは次のステップで使用するため控えておいてください。

```bash
UDF_TOKEN="$(openssl rand -hex 32)"
docker run -d --name emqx-rule-udf-server -p 127.0.0.1:8080:8080 \
  -e UDF_TOKEN="$UDF_TOKEN" \
  --read-only --cap-drop ALL --security-opt no-new-privileges \
  --pids-limit 256 --memory 1g \
  ghcr.io/emqx/emqx-rule-udf-wasm-server:0.3.1
```

EMQX が別コンテナで稼働している場合は、プラグイン設定時に `127.0.0.1` の代わりにそのコンテナから到達可能なアドレスを使用してください。マルチノード構成の場合は、[クラスターでの関数サーバーのデプロイ](#deploy-the-function-server-in-a-cluster)を参照してください。

### 関数サーバー接続の設定

ダッシュボードで **管理** -> **プラグイン** に移動し、`emqx_rule_udf` の設定を開きます。ローカル環境の例では、**Function Server URL** に `http://127.0.0.1:8080` を、**Token** に生成した `UDF_TOKEN` の値を入力します。**CA Certificate File** は空欄のままにして設定を保存してください。HTTPS 設定や API の例は[設定リファレンス](#configuration-reference)を参照してください。

### 関数の作成とテスト

1. ダッシュボードで **管理** -> **プラグイン** の `emqx_rule_udf` プログラムエディターを開きます。**新規プログラム** をクリックし、名前に `temp-convert.py` と入力します。
2. `python3` ランタイムを選択し、以下のソースコードを入力します。

   ```python
   def handle(payload):
       return {"temp_f": round(payload["temp_c"] * 9 / 5 + 32, 1)}
   ```

3. **保存** をクリックします。**引数（JSON 配列として）** に `[{"temp_c":30}]` と入力し、**保存済みバージョンを実行** をクリックします。結果に `{"temp_f":86.0}` が含まれます。

プログラムを保存すると、関数サーバーがソースを検証します。最大ソースサイズは 64 KiB です。プログラム名は `A-Z`、`a-z`、`0-9`、`.`、`_`、`-` の文字を 1～64 文字含められます。先頭文字は英字、数字、`_`、または `-` でなければなりません。

### ルールから関数を呼び出す

`udf(...)` の最初の引数は保存済みプログラム名です。EMQX は残りの引数を順にプログラムに渡します。トピックが `sensors/#` にマッチするメッセージに対し、ルールは JSON ペイロードをデコードして関数に渡します。

```sql
SELECT udf('temp-convert.py', json_decode(payload)) AS out FROM "sensors/#"
```

トピック `sensors/1`、ペイロード `{"temp_c":30}` で[ルールテスト](../../../../develop/data-integration/rule-get-started.md#test-the-sql-before-adding-an-action)を実行してください。期待される結果は `{"out":{"temp_f":86.0}}` です。ルールアクションでは変換後の温度を `${out.temp_f}` として参照できます。

## 設定リファレンス

### API での設定保存

API で設定を保存するには、`PUT /api/v5/plugins/emqx_rule_udf-<version>/config` を使用します。`<version>` はインストール済みプラグインのバージョンに置き換え、`<UDF_TOKEN>` は関数サーバートークンに置き換えてください。以下のような設定を送信します。

```json
{
  "server": {
    "url": "http://127.0.0.1:8080",
    "token": "<UDF_TOKEN>",
    "cacertfile": "",
    "pool_size": 8,
    "connect_timeout_ms": 5000,
    "request_timeout_ms": 2000
  }
}
```

- `server.token` と `server.cacertfile` は API 更新時に必ず両方含めてください。どちらかを省略すると HTTP `400` エラーで `BAD_CONFIG` が返ります。関数サーバーに認証がない場合は `token` を空文字 `""` にしてください。HTTP を使用するか HTTPS のデフォルト CA 信頼設定を利用する場合は `cacertfile` を空文字にします。
- `https://` URL の場合、プラグインはサーバー証明書とホスト名を検証します。CA 証明書を指定するには、`cacertfile` にすべての EMQX ノードで利用可能な PEM ファイルのパスを設定してください。空欄の場合は `node.trusted_certs` の CA を使用し、未設定なら OS の CA を使用します。
- `pool_size` はノードあたりの HTTP 接続数を設定します。`request_timeout_ms` は関数サーバーの呼び出しタイムアウトより長く設定してください。

### API で接続確認

接続確認には `GET /api/v5/plugin_api/emqx_rule_udf/server` を送信します。レスポンスの `"reachable": true` はプラグインがサーバーに到達可能であることを示します。レスポンスにはサーバーがサポートするランタイムも含まれます。

### クラスター再起動後のプラグイン設定確認

クラスター全体が停止し、最初に再起動したノードが最後の設定更新を受け取れなかった場合、すべてのノードがオンラインに戻った後に設定を再度保存してください。最初のノードは古い設定を保持し、後続のノードがそれをコピーできます。

EMQX はプラグインバージョンの更新を報告する稼働中ノードに設定更新を送信します。起動時、ノードは同じプラグインバージョンの設定を稼働中のピアから取得しようとします。取得できなければローカル設定を使用し、ローカル設定もなければプラグインパッケージの初期設定を使用します。

## クラスターでの関数サーバーのデプロイ

関数サーバーは各 EMQX ノードに並行して配置するか、ロードバランサーの背後に複数台配置できます。すべての EMQX ノードが到達可能な URL を使用してください。ロードバランサー背後の関数サーバーは共有ストレージなしで稼働可能です。

EMQX は HTTP または HTTPS を介して [emqx-rule-udf/1 プロトコル](https://github.com/emqx/emqx/blob/d2dd12799b16a315cb24b4941923bf35eb947048/plugins/emqx_rule_udf/PROTOCOL.md) で関数サーバーと通信します。リファレンスサーバーは WebAssembly サンドボックス内で Python 3 を実行し、時間とメモリ制限があります。このサンドボックス内のプログラムはファイル、ネットワーク、プロセス、環境変数にアクセスできません。

### 関数サーバー再起動後の関数実行

関数サーバー再起動後もプログラムを手動でリロードせずに関数を呼び出せます。サーバーは再起動後、キャッシュからプログラムを削除した後、または別インスタンスにプログラムがロードされていない場合に `FUNCTION_NOT_FOUND` を返すことがあります。EMQX はこのエラーを受け取ると、保存済みプログラムをリクエストに含めて一度だけ再試行します。

## バックアップとリストア

ダッシュボードおよび `emqx ctl data export` のクラスター全体バックアップには、このプラグインの設定とプログラムは含まれません。別途バックアップしてください。

### 設定とプログラムのバックアップ

1. `GET /api/v5/plugins/emqx_rule_udf-<version>/config` で設定を取得します。トークンが設定されている場合、API は `******` として返すため、実際のトークンは安全な場所に別途保存してください。`server.cacertfile` に PEM ファイルが指定されている場合はそれもバックアップしてください。
2. `GET /api/v5/plugin_api/emqx_rule_udf/programs` でプログラム一覧を取得し、`GET /api/v5/plugin_api/emqx_rule_udf/programs/{name}` で各プログラムのソースコードとランタイム名をバックアップします。EMQX はプログラムをノード間でレプリケートします。ローカルの `<data_dir>/plugins/emqx_rule_udf/programs/` 配下にはソースコードのみが保存されています。

### 設定とプログラムのリストア

1. マスクされた `server.token` の値を実際のトークンに置き換えます。PEM ファイルを設定している場合は、すべての EMQX ノードの設定済みパスに復元してください。
2. `PUT /api/v5/plugins/emqx_rule_udf-<version>/config` で設定を復元します。パスの `<version>` はインストール済みプラグインのバージョンに置き換えます。
3. `PUT /api/v5/plugin_api/emqx_rule_udf/programs/{name}` で各プログラムの `source` と `runtime` を送信して復元します。EMQX は復元済み設定を使って関数サーバーに接続し、プログラムを検証します。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各 EMQX リリース向けの tarball：

| EMQX バージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.3.4 | 0.1.0 | [emqx_rule_udf-0.1.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
