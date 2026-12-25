# ルールSQLユーザー定義関数（UDF）

`emqx_rule_udf`プラグインを使用すると、ルールSQLから独自の関数を呼び出せます。例えば、MQTTメッセージ内の温度をルールアクションに渡す前に変換することが可能です。EMQXはプログラムを保存し、外部の関数サーバーがそれらを実行します。このプラグインはEMQX Enterprise 6.3.4以降でベータ版として利用可能です。

## クイックスタート

この例では、ダッシュボード上でPython関数を作成・テストし、ルールから呼び出して摂氏から華氏への温度変換を行います。

開始前に、EMQX Enterprise 6.3.4以降とDockerが同一ホスト上で利用可能であり、EMQXがホスト上で直接稼働していることを確認してください。グローバル管理者としてダッシュボードにサインインします。このロールはプログラムの作成、編集、削除、テストが可能です。プログラムはネームスペース間で共有されます。ネームスペースユーザーは読み取りとルールからの呼び出しが可能です。

### プラグインのインストールと起動

[Download](#download) セクションからEMQXリリースに対応した `emqx_rule_udf` パッケージをダウンロードしてください。[Install and Manage Plugins](../../plugin-management.md#install-and-manage-plugins) に従い、クラスタ管理プラグインとしてインストールおよび起動します。カスタムの `EMQX_FEATURES` リストを使用する場合は、`plugins` と `data_integration` を含めてください。

### 関数サーバーの起動

リファレンス関数サーバーのバージョン0.3.1以降を実行します。生成されたトークンは次のステップで使用するため控えておいてください。

```bash
UDF_TOKEN="$(openssl rand -hex 32)"
docker run -d --name emqx-rule-udf-server -p 127.0.0.1:8080:8080 \
  -e UDF_TOKEN="$UDF_TOKEN" \
  --read-only --cap-drop ALL --security-opt no-new-privileges \
  --pids-limit 256 --memory 1g \
  ghcr.io/emqx/emqx-rule-udf-wasm-server:0.3.1
```

EMQXが別コンテナで稼働している場合は、プラグイン設定時に `127.0.0.1` の代わりにそのコンテナから到達可能なアドレスを使用してください。マルチノード展開の場合は、[クラスターでの関数サーバーのデプロイ](#deploy-the-function-server-in-a-cluster)を参照してください。

### 関数サーバー接続の設定

ダッシュボードで **Management** -> **Plugins** に移動し、`emqx_rule_udf` の設定を開きます。ローカル環境の例では、**Function Server URL** に `http://127.0.0.1:8080` を、**Token** に生成した `UDF_TOKEN` の値を入力します。**CA Certificate File** は空欄のまま保存してください。HTTPS設定やAPIの例は[設定リファレンス](#configuration-reference)を参照してください。

### 関数の作成とテスト

1. ダッシュボードで **Management** -> **Plugins** から `emqx_rule_udf` のプログラムエディターを開きます。**New program** をクリックし、名前に `temp-convert.py` と入力します。
2. `python3` ランタイムを選択し、以下のソースコードを入力します。

   ```python
   def handle(payload):
       return {"temp_f": round(payload["temp_c"] * 9 / 5 + 32, 1)}
   ```

3. **Save** をクリックします。**Arguments, as a JSON array** に `[{"temp_c":30}]` と入力し、**Run saved version** をクリックします。結果に `{"temp_f":86.0}` が含まれます。

プログラムを保存すると関数サーバーがソースを検証します。最大ソースサイズは64KiBです。プログラム名は `A-Z`、`a-z`、`0-9`、`.`、`_`、`-` の文字を1〜64文字使用可能で、最初の文字は英字、数字、`_`、または `-` でなければなりません。

### ルールから関数を呼び出す

`udf(...)` の最初の引数は保存済みプログラム名です。EMQXは残りの引数を順にプログラムに渡します。トピックが `sensors/#` にマッチするメッセージはJSONペイロードにデコードされ、関数に渡されます。

```sql
SELECT udf('temp-convert.py', json_decode(payload)) AS out FROM "sensors/#"
```

トピック `sensors/1`、ペイロード `{"temp_c":30}` で[ルールテスト](../../../../develop/data-integration/rule-get-started.md#test-the-sql-before-adding-an-action)を実行してください。期待される結果は `{"out":{"temp_f":86.0}}` です。ルールアクションは変換後の温度を `${out.temp_f}` として参照できます。

## 設定リファレンス

### API経由での設定保存

APIで設定を保存するには、`PUT /api/v5/plugins/emqx_rule_udf-<version>/config` を使用します。`<version>` はインストール済みプラグインのバージョンに置き換え、`<UDF_TOKEN>` は関数サーバートークンに置き換えてください。以下のような設定を送信します。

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

- `server.token` と `server.cacertfile` の両方をAPI更新時に必ず含めてください。どちらかを省略するとHTTP `400` エラーで `BAD_CONFIG` が返ります。関数サーバーに認証がない場合は `token` を空文字列 `""` に設定してください。HTTPを使用するかHTTPSのCA信頼設定をデフォルトに任せる場合は `cacertfile` を空文字列にしてください。
- `https://` URLの場合、プラグインはサーバー証明書とホスト名を検証します。CA証明書を指定するには、すべてのEMQXノードで利用可能なPEMファイルのパスを `cacertfile` に設定してください。空の場合は `node.trusted_certs` のCAを使用し、設定がなければOSのCAを使用します。
- `pool_size` はノードごとのHTTP接続数を設定します。`request_timeout_ms` は関数サーバーの呼び出しタイムアウトより長く設定してください。

### API経由での接続確認

接続確認には `GET /api/v5/plugin_api/emqx_rule_udf/server` を送信します。レスポンスに `"reachable": true` が含まれていればプラグインがサーバーに到達可能です。レスポンスにはサーバーがサポートするランタイムも含まれます。

### クラスター再起動後のプラグイン設定確認

クラスター全体が停止し、最初に再起動したノードが最後の設定更新を受け取れなかった場合、全ノードがオンラインになった後に設定を再度保存してください。最初のノードは古い設定を保持し、後続のノードがそれをコピーできます。

EMQXはプラグインバージョンを報告する稼働中ノードに設定更新を送信します。起動時にノードはそのバージョンの設定を稼働中のピアから取得しようとします。取得できなければローカル設定を使用し、ローカルにもなければプラグインパッケージの初期設定を使用します。

## クラスターでの関数サーバーのデプロイ

関数サーバーは各EMQXノードに並行して配置するか、ロードバランサーの背後に複数台配置できます。すべてのEMQXノードから到達可能なURLを使用してください。ロードバランサー背後の関数サーバーは共有ストレージなしで動作可能です。

EMQXはHTTPまたはHTTPSで[emqx-rule-udf/1プロトコル](https://github.com/emqx/emqx/blob/d2dd12799b16a315cb24b4941923bf35eb947048/plugins/emqx_rule_udf/PROTOCOL.md)を介して関数サーバーと通信します。リファレンスサーバーはPython 3をWebAssemblyサンドボックスで実行し、時間とメモリの制限があります。このサンドボックス内のプログラムはファイル、ネットワーク、プロセス、環境変数にアクセスできません。

### 関数サーバー再起動後の関数実行

関数サーバー再起動後もプログラムを手動で再ロードせずに関数を呼び出せます。サーバーは再起動後、キャッシュからプログラムを追い出した後、または別インスタンスに呼び出しが到達した際に `FUNCTION_NOT_FOUND` を返すことがあります。EMQXはこのエラーを受け取ると保存済みプログラムをリクエストに含めて1回だけ再試行します。

## バックアップとリストア

ダッシュボードおよび `emqx ctl data export` のクラスター全体バックアップには、このプラグインの設定とプログラムは含まれません。別途バックアップしてください。

### 設定とプログラムのバックアップ

1. `GET /api/v5/plugins/emqx_rule_udf-<version>/config` で設定を取得します。トークンが設定されている場合、APIは `******` と返すため、実際のトークンは別途安全な場所に保存してください。`server.cacertfile` にPEMファイルが指定されている場合はそれもバックアップしてください。
2. `GET /api/v5/plugin_api/emqx_rule_udf/programs` でプログラム一覧を取得します。各プログラムのソースコードとランタイム名は `GET /api/v5/plugin_api/emqx_rule_udf/programs/{name}` でバックアップします。EMQXはプログラムをノード間でレプリケートします。ローカルの `<data_dir>/plugins/emqx_rule_udf/programs/` 配下にはソースコードのみが保存されています。

### 設定とプログラムのリストア

1. マスクされた `server.token` の値を実際のトークンに置き換えます。PEMファイルを設定している場合は、すべてのEMQXノードの設定パスに復元してください。
2. `PUT /api/v5/plugins/emqx_rule_udf-<version>/config` で設定を復元します。パスの `<version>` はインストール済みプラグインのバージョンに置き換えます。
3. 各プログラムは `PUT /api/v5/plugin_api/emqx_rule_udf/programs/{name}` で `source` と `runtime` を送信して復元します。EMQXは復元済み設定を使って関数サーバーに接続し、プログラムを検証します。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各 EMQX リリースに対応するプラグインパッケージ:

| EMQX バージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.3.4 | 0.1.0 | [emqx_rule_udf-0.1.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
