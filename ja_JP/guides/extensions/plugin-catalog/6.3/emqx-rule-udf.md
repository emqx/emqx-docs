# ルールSQLユーザー定義関数（UDF）

`emqx_rule_udf` プラグインを使用すると、ルールSQLから独自の関数を呼び出せます。例えば、MQTTメッセージ内の温度をルールアクションに渡す前に変換することが可能です。EMQXはプログラムを保存し、外部の関数サーバーがそれらを実行します。このプラグインはEMQX Enterprise 6.3.4以降でベータ版として利用可能です。

## クイックスタート

この例では、ダッシュボード上でPython関数を作成・テストし、ルールから呼び出して摂氏から華氏への温度変換を行います。

開始前に、EMQX Enterprise 6.3.4以降およびDockerが同一ホスト上で利用可能であり、EMQXがホスト上で直接稼働していることを確認してください。グローバル管理者としてダッシュボードにサインインします。このロールはプログラムの作成、編集、削除、テストが可能です。プログラムはネームスペース間で共有されます。ネームスペースユーザーは読み取りとルールからの呼び出しが可能です。

### プラグインのインストールと起動

ご利用の EMQX リリースに対応した `emqx_rule_udf` パッケージを入手してください。[プラグインのインストールと管理](../../plugin-management.md#install-and-manage-plugins)に従い、クラスター管理プラグインとしてインストールおよび起動します。カスタムの`EMQX_FEATURES`リストを使用する場合は、`plugins`と`data_integration`を含めてください。

### 関数サーバーの起動

リファレンス関数サーバーのバージョン0.3.1以降を起動します。生成されたトークンは次のステップで使用します。

```bash
UDF_TOKEN="$(openssl rand -hex 32)"
docker run -d --name emqx-rule-udf-server -p 127.0.0.1:8080:8080 \
  -e UDF_TOKEN="$UDF_TOKEN" \
  --read-only --cap-drop ALL --security-opt no-new-privileges \
  --pids-limit 256 --memory 1g \
  ghcr.io/emqx/emqx-rule-udf-wasm-server:0.3.1
```

EMQXが別コンテナで稼働している場合は、プラグイン設定時に`127.0.0.1`の代わりにそのコンテナから到達可能なアドレスを使用してください。マルチノード展開の場合は[クラスターでの関数サーバーのデプロイ](#deploy-the-function-server-in-a-cluster)を参照してください。

### 関数サーバー接続の設定

ダッシュボードの **管理** -> **プラグイン** で `emqx_rule_udf` の設定を開きます。ローカル環境の例として、**Function Server URL** に `http://127.0.0.1:8080`、**Token** に生成した `UDF_TOKEN` の値を入力します。**CA Certificate File** は空欄のまま保存してください。HTTPS設定やAPI例は[設定リファレンス](#configuration-reference)を参照してください。

### 関数の作成とテスト

1. ダッシュボードの **管理** -> **プラグイン** から `emqx_rule_udf` のプログラムエディターを開きます。**新規プログラム** をクリックし、名前に `temp-convert.py` と入力します。
2. `python3` ランタイムを選択し、以下のソースコードを入力します。

   ```python
   def handle(payload):
       return {"temp_f": round(payload["temp_c"] * 9 / 5 + 32, 1)}
   ```

3. **保存** をクリックします。**引数（JSON配列形式）** に `[{"temp_c":30}]` と入力し、**保存バージョンを実行** をクリックします。結果に `{"temp_f":86.0}` が含まれます。

プログラムを保存すると関数サーバーがソースを検証します。最大ソースサイズは64KiBです。プログラム名は `A-Z`、`a-z`、`0-9`、`.`、`_`、`-` の文字を1～64文字含められます。先頭文字は英字、数字、`_`、`-` のいずれかでなければなりません。

### ルールから関数を呼び出す

`udf(...)` の最初の引数は保存済みプログラム名です。EMQXは残りの引数を順にプログラムに渡します。トピックが `sensors/#` にマッチするメッセージに対し、ルールはJSONペイロードをデコードして関数に渡します。

```sql
SELECT udf('temp-convert.py', json_decode(payload)) AS out FROM "sensors/#"
```

トピック `sensors/1`、ペイロード `{"temp_c":30}` で[ルールテスト](../../../../develop/data-integration/rule-get-started.md#test-the-sql-before-adding-an-action)を行います。期待される結果は `{"out":{"temp_f":86.0}}` です。ルールアクションは変換後の温度を `${out.temp_f}` として参照できます。

<a id="configuration-reference"></a>

## 設定リファレンス

### API経由で設定を保存する

API経由で設定を保存するには、`PUT /api/v5/plugins/emqx_rule_udf-<version>/config` を使用します。`<version>` はインストール済みプラグインのバージョンに置き換え、`<UDF_TOKEN>` は関数サーバーのトークンに置き換えてください。以下のような設定を送信します。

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

- `server.token` と `server.cacertfile` の両方をAPI更新時に必ず含めてください。どちらかを省略するとHTTP `400` エラー（`BAD_CONFIG`）が返ります。関数サーバーに認証がない場合は `token` を空文字列 `""` に設定してください。HTTPを使用するか、HTTPSのCA信頼設定をデフォルトに任せる場合は `cacertfile` を空文字列にします。
- `https://` URLの場合、プラグインはサーバー証明書とホスト名を検証します。CA証明書を指定するには、EMQXノード全てで利用可能なPEMファイルのパスを `cacertfile` に設定してください。空欄の場合、プラグインは `node.trusted_certs` のCAを使用し、未設定時はOSのCAを利用します。
- `pool_size` はノードごとのHTTP接続数を設定します。`request_timeout_ms` は関数サーバーの呼び出しタイムアウトより長く設定してください。

### API経由で接続確認を行う

接続確認には `GET /api/v5/plugin_api/emqx_rule_udf/server` を送信します。レスポンスの `"reachable": true` はプラグインがサーバーに到達可能であることを示します。レスポンスにはサーバーがサポートするランタイムも含まれます。

### クラスター再起動後のプラグイン設定確認

クラスター全体が停止し、最初に再起動したノードが最後の設定更新を受け取れなかった場合、全ノードがオンラインになった後に設定を再保存してください。最初のノードは古い設定を保持し、他のノードがそれをコピーします。

EMQXはプラグインバージョンを報告する稼働中ノードに設定更新を送信します。起動時、ノードは稼働中のピアから該当プラグインバージョンの設定を取得しようとします。取得できない場合はローカル設定を使い、ローカル設定もなければプラグインパッケージの初期設定を使用します。

<a id="deploy-the-function-server-in-a-cluster"></a>

## クラスターでの関数サーバーのデプロイ

関数サーバーは各EMQXノードに並行して配置するか、ロードバランサーの背後で複数台を稼働させることが可能です。すべてのEMQXノードが到達可能なURLを使用してください。ロードバランサー背後の関数サーバーは共有ストレージ不要で動作します。

EMQXはHTTPまたはHTTPSで[emqx-rule-udf/1プロトコル](https://github.com/emqx/emqx/blob/d2dd12799b16a315cb24b4941923bf35eb947048/plugins/emqx_rule_udf/PROTOCOL.md)を使って関数サーバーと通信します。リファレンスサーバーはPython 3をWebAssemblyサンドボックス内で実行し、時間とメモリの制限があります。このサンドボックス内のプログラムはファイル、ネットワーク、プロセス、環境変数にアクセスできません。

### 関数サーバー再起動後の関数呼び出し

関数サーバー再起動後もプログラムを手動で再読み込みせずに関数を呼び出せます。サーバーは再起動後、キャッシュからプログラムを削除した後、または別インスタンスに呼び出しが届いた際に `FUNCTION_NOT_FOUND` を返す場合があります。EMQXはこのエラーを受け取ると保存済みプログラムをリクエストに含めて1回だけ再試行します。

## バックアップとリストア

ダッシュボードおよび `emqx ctl data export` のクラスター全体バックアップには、このプラグインの設定およびプログラムは含まれません。別途バックアップしてください。

### 設定とプログラムのバックアップ

1. `GET /api/v5/plugins/emqx_rule_udf-<version>/config` で設定を取得します。トークンが設定されている場合、APIは `******` と返すため、実際のトークンは別途安全な場所に保存してください。`server.cacertfile` にPEMファイルのパスが設定されている場合は、そのファイルもバックアップしてください。
2. `GET /api/v5/plugin_api/emqx_rule_udf/programs` でプログラム一覧を取得します。各プログラムのソースコードとランタイム名は `GET /api/v5/plugin_api/emqx_rule_udf/programs/{name}` でバックアップします。EMQXはプログラムをノード間でレプリケートします。ローカルの `<data_dir>/plugins/emqx_rule_udf/programs/` 配下にはソースコードのみが保存されています。

### 設定とプログラムのリストア

1. マスクされた `server.token` の値を実際のトークンに置き換えます。PEMファイルを設定している場合は、すべてのEMQXノードの設定済みパスに復元してください。
2. `PUT /api/v5/plugins/emqx_rule_udf-<version>/config` で設定を復元します。パスの `<version>` はインストール済みプラグインのバージョンに置き換えます。
3. 各プログラムは `PUT /api/v5/plugin_api/emqx_rule_udf/programs/{name}` で `source` と `runtime` を送信して復元します。EMQXは復元済み設定を使って関数サーバーに接続し、各プログラムを検証します。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各 EMQX リリースに対応するプラグインパッケージ:

| EMQX バージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.3.4 | 0.1.0 | [emqx_rule_udf-0.1.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
