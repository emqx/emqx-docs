# Mapping Tables

EMQX Mapping Tablesプラグインは、Rule SQL用の名前付きマッピングテーブルを提供します。SQL文中で長い`CASE WHEN`式を維持せずに、安定した識別子、コード、またはバイナリフィールドIDを構造化された値にマッピングする必要があるルールでこのプラグインを使用してください。

このプラグインはEMQX 6.2.3以降で利用可能です。EMQX 6.2.4以降では、Mapping Tablesプラグインのバージョン0.2.0にマッピングテーブルREST APIが追加されています。`maptab_lookup`をRule SQLで使用する前に、プラグインをインストールして起動してください。

マッピングテーブルデータは、[`emqx ctl maptabs` CLI](#cli-commands)または[REST API](#rest-api)を通じてロードします。EMQXはデータをレプリケートされたデータベースに保存します。ルールは`maptab_lookup` SQL関数でテーブルを照会します。関数のシグネチャやSQL例は[組み込みSQL関数](../../../../develop/data-integration/rule-sql-builtin-functions.md)を参照してください。

## Table Files

CLIでJSONファイルをロードすると、`.json`拡張子を除いたファイル名がテーブル名になります。REST APIでテーブルデータをアップロードする場合は、リクエストパスでテーブル名を指定します。テーブル名にはASCIIの英字、数字、アンダースコア、ハイフンのみ使用できます。

JSONファイルは行オブジェクトの配列でなければなりません。各行には必ず`key`フィールドが含まれている必要があります。その他のフィールドは行の値マップを構成します。

例：

```json
[
  {
    "key": 1,
    "signal_name": "temperature_c",
    "start_bit": 17,
    "length": 8,
    "type": "integer",
    "signedness": "signed",
    "endian": "big"
  },
  {
    "key": 2,
    "signal_name": "pressure_kpa",
    "start_bit": 17,
    "length": 32,
    "type": "float",
    "signedness": "unsigned",
    "endian": "big"
  }
]
```

`key`はJSONの整数または文字列でなければなりません。JSONのネイティブ型は保持されるため、整数の`50`と文字列の`"50"`は異なるキーとして扱われます。

ロードはフェイルクローズです。以下の問題があるファイルはEMQXが全体を拒否し、以前のテーブルバージョンを保持します。

- 無効なJSON
- 配列でないトップレベルの値
- オブジェクトでない行
- `key`を含まない行
- 重複したキー
- キーの型が浮動小数点数、ブール値、null、配列、オブジェクトである場合

## CLI Commands

`emqx ctl maptabs` CLIを使ってマッピングテーブルを管理します。

| コマンド | 説明 |
| --- | --- |
| `emqx ctl maptabs list` | ローカルノードにキャッシュされているテーブルの一覧を、行数とバージョンとともに表示します。 |
| `emqx ctl maptabs status` | 全稼働ノードのテーブル一覧を表示します。キャッシュのずれを検出する際に使用します。 |
| `emqx ctl maptabs load <file>` | テーブルJSONファイルを検証し、全ノードにレプリケートします。 |
| `emqx ctl maptabs reload` | 全稼働ノードでストレージからキャッシュを再構築します。キャッシュ同期が必要な場合に使用します。 |
| `emqx ctl maptabs get <name>` | テーブルの保存済みJSONコンテンツを表示します。 |
| `emqx ctl maptabs delete <name>` | 全ノードからテーブルを削除します。 |

すべてのコマンド出力はJSON形式ですが、`emqx ctl maptabs get <name>`はテーブルが存在する場合に保存済みのテーブルJSONを直接出力します。

## REST API

ベースパスは`/api/v5/plugin_api/emqx_maptabs`です。プラグインAPIゲートウェイは`plugin_api`または`system`スコープを受け入れます。APIキー認証時は操作に対応したロールを使用してください。

- `PUT`、`DELETE`、`POST /reload`は**Administrator**ロールのグローバルAPIキーを使用します。
- `GET`リクエストは**Viewer**ロールのAPIキーでも可能で、どちらのスコープでも使用できます。

アップロード例では、制限付きの`plugin_api`スコープを持つグローバル**Administrator** APIキーを使用します。詳細は[APIキーの作成](../../../api.md#create-api-keys)を参照してください。

| メソッドと相対パス | 操作 | 成功レスポンス |
| --- | --- | --- |
| `GET /tables` | 全稼働ノードにキャッシュされているテーブル一覧を取得します。 | `200`、配列形式。各エントリは`node`と、`tables`（テーブルメタデータ）または`error`（ノードのテーブル一覧取得失敗理由）を含みます。 |
| `GET /tables/<name>` | テーブルの保存済みJSONコンテンツを読み取ります。 | `200`、保存済みJSON。 |
| `PUT /tables/<name>` | 新規テーブルのアップロードまたは既存テーブルの完全置換を行います。 | `200`、`name`、`version`、`row_count`、`nodes`を含みます。 |
| `DELETE /tables/<name>` | テーブルを削除します。 | `204`、レスポンスボディなし。ストレージに存在しない場合や全ノードのキャッシュに存在しないことが確認された場合も同様です。 |
| `POST /reload` | 全稼働ノードのキャッシュをレプリケートされたストレージのローカルビューと同期します。 | `200`、全ノードの同期完了後に`nodes`を返します。 |

### テーブルのアップロードまたは置換

[Table Files](#table-files)のJSON配列を`can_signals.json`として保存します。以下のコマンドでファイル内容を`Content-Type: application/json`でリクエストボディとして送信します。`PUT`リクエストは検証、保存、ロードを一括で行います。

```bash
curl -u '<api_key>:<api_secret>' \
  -X PUT \
  -H 'Content-Type: application/json' \
  --data-binary @can_signals.json \
  'http://127.0.0.1:18083/api/v5/plugin_api/emqx_maptabs/tables/can_signals'
```

EMQXはAPIアップロードをコンパクトなJSONとして保存します。入力のフォーマットが変わっても`version`は変わりません。テーブル読み取りは保存済みJSONを返し、フォーマットやオブジェクトのフィールド順序は入力と異なる場合があります。APIアップロードの`max_table_file_bytes`はEMQXが保存するコンパクトJSONに適用されます。

サポートされていないアップロードコンテンツタイプは`415 UNSUPPORTED_MEDIA_TYPE`を返します。無効なテーブル名やデータ、設定上限を超えたアップロードは`400 BAD_REQUEST`を返します。検証エラーに応じて`reason`、`row_number`、`key`、または制限の詳細が含まれます。存在しないテーブルの読み取りは`404 NOT_FOUND`を返します。

### キャッシュ同期とリトライ

`PUT`および`DELETE`では、EMQXはまずレプリケートされたストレージを更新し、その後全稼働ノードが結果を確認するまで待機します。

- `PUT`では、各ノードがキャッシュにアップロードされたバージョンが含まれていることを確認します。
- `DELETE`では、各ノードがキャッシュにテーブルが存在しないことを確認します。

`POST /reload`では、各稼働ノードがキャッシュとローカルのストレージビューを比較します。キャッシュに存在しないかバージョンが異なるテーブルのみ再構築し、ストレージに存在しなくなったキャッシュテーブルは削除します。

APIが期限内に全稼働ノードからの確認を得られない場合、`503 PARTIALLY_APPLIED`を返します。レスポンスは`nodes`に確認済みノード、`failed_nodes`に未確認ノードと理由を含みます。`PUT`や`DELETE`の場合、ストレージの変更は有効なままです。`POST /reload`の場合はどのノードが同期完了したかを示します。

`failed_nodes`の理由を確認し、対処して同じリクエストを再試行してください。

- `PUT`は同じテーブル名とJSON内容を再利用します。バージョンは変わらないため、既に持つノードはキャッシュ再構築なしで確認できます。
- `DELETE`は同じテーブル名を再利用し、全稼働ノードがキャッシュに存在しないことを確認します。

APIは以下のHTTP `503`レスポンスも返す場合があります。これらはストレージ変更の完了を保証しません。

- `SERVICE_UNAVAILABLE`はプラグインの処理失敗（例：プラグインヘルスチェックやストレージ操作失敗）を示します。
- `PLUGIN_API_TIMEOUT`はプラグインAPIゲートウェイのタイムアウトを示します。レスポンスにノード確認情報は含まれません。

## Configuration

プラグインは標準のプラグイン設定API `PUT /api/v5/plugins/<name-vsn>/config`またはプラグイン設定ファイルで設定します。

3つの設定値はすべて正の整数でなければなりません。値が0、負数、整数でない場合はEMQXが設定更新を拒否します。

| 設定項目 | デフォルト | 説明 |
| --- | --- | --- |
| `max_tables` | `100` | マッピングテーブルの最大数。これを超える新規テーブルのロードは拒否されます。既存テーブルの置換は可能です。 |
| `max_rows_per_table` | `10000` | 1テーブルあたりの最大行数。これを超えるファイルは拒否されます。 |
| `max_table_file_bytes` | `10000000` | テーブルJSONファイルの最大サイズ（バイト）。CLIはこれを超えるファイルを読み込み前に拒否します。REST APIアップロードはEMQXが保存するコンパクトJSONに対して適用されます。 |

制限はテーブルロード時にチェックされます。制限変更は既にロード済みのテーブルを削除または切り詰めしません。

## Cluster Behavior

プラグインはテーブル内容をEMQXの組み込みレプリケートデータベースに保存します。テーブルのロードや削除はクラスター内の全ノードにレプリケートされ、各ノードは保存済みテーブル内容からインメモリキャッシュを再構築します。

クラスター内の全ノードにプラグインをインストールして起動してください。テーブルロードや削除時にダウンしていたノードは、再起動時にストレージからキャッシュを再構築して追いつきます。

キャッシュ更新はリーダーに対してアトミックです。ルールのルックアップは古いテーブルバージョンか新しいテーブルバージョンのどちらかを参照し、中途半端な更新は見ません。

## Access and Sharing

管理者はCLIまたは利用可能なREST APIを通じてマッピングテーブルを管理できます。テーブルはテナントのネームスペースを超えて共有されます。ルックアップはクライアントがマルチテナンシーネームスペースに属しているかどうかにかかわらず、同じ行を返します。

テナントごとに行を分ける必要がある場合は、テーブルデータにテナントをエンコードしてください。例えば、ルックアップキーにテナントを含めます。

```sql
maptab_lookup('signals', concat([client_attrs.tns, ':', item_id]))
```

`concat`のリスト形式はすべての要素を順に結合し、文字列でない要素は文字列に変換します。

またはテナントごとに1つのテーブルを使い、ルール内でテーブル名を組み立てることも可能です。テーブル内のすべてのキーとルックアップ箇所に同じ規約を適用してください。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## Download

各EMQXリリースのtarball：

| EMQXバージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.2.3 | 0.1.2 | [emqx_maptabs-0.1.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.2.3/emqx_maptabs-0.1.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.2.3/emqx_maptabs-0.1.2.sha256)) |
| 6.2.4 | 0.2.0 | [emqx_maptabs-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.2.4/emqx_maptabs-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.2.4/emqx_maptabs-0.2.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
