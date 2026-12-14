# Mapping Tables

EMQX Mapping Tablesプラグインは、Rule SQL向けの名前付きマッピングテーブルを提供します。Rule SQLで長い`CASE WHEN`式を維持せずに、安定した識別子、コード、またはバイナリフィールドIDを構造化された値にマッピングする必要がある場合にこのプラグインを使用してください。

このプラグインはEMQX 6.1.5以降で利用可能です。EMQX 6.1.6以降では、Mapping Tablesプラグインのバージョン0.2.0でマッピングテーブルREST APIが利用可能です。Rule SQLで`maptab_lookup`を使用する前に、プラグインをインストールして起動してください。

マッピングテーブルデータは[`emqx ctl maptabs` CLI](#cli-commands)または[REST API](#rest-api)を通じてロードします。EMQXはデータを複製されたデータベースに保存します。ルールは`maptab_lookup` SQL関数でテーブルをクエリします。関数のシグネチャやSQL例については、[組み込みSQL関数](../../../../develop/data-integration/rule-sql-builtin-functions.md)を参照してください。

## Mapping Table Format

CLIでJSONファイルをロードする場合、`.json`拡張子を除いたファイル名がテーブル名になります。REST APIでテーブルデータをアップロードする場合は、リクエストパスでテーブル名を指定します。テーブル名にはASCIIの英字、数字、アンダースコア、ハイフンのみ使用できます。

JSONファイルは行オブジェクトの配列でなければなりません。各行には必ず`key`フィールドが含まれている必要があります。行内のその他のすべてのフィールドがその行の値マップを構成します。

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

ロードはフェイルクローズ方式です。以下のいずれかの問題がある場合、EMQXはファイル全体を拒否し、以前のテーブルバージョンを保持します。

- 無効なJSON
- 配列でないトップレベルの値
- オブジェクトでない行
- `key`がない行
- 重複したキー
- キーの型が浮動小数点数、ブール値、null、配列、またはオブジェクト

## CLI Commands

マッピングテーブルの管理には`emqx ctl maptabs` CLIを使用します。

| コマンド | 説明 |
| --- | --- |
| `emqx ctl maptabs list` | ローカルノードにキャッシュされているテーブルを一覧表示します。行数とバージョンも含みます。 |
| `emqx ctl maptabs status` | 実行中のすべてのノードのテーブルを一覧表示します。キャッシュのずれを検出するために使用します。 |
| `emqx ctl maptabs load <file>` | テーブルJSONファイルを検証し、すべてのノードに複製します。 |
| `emqx ctl maptabs reload` | 実行中のすべてのノードでストレージからキャッシュを再構築します。キャッシュの同期が必要な場合に使用します。 |
| `emqx ctl maptabs get <name>` | テーブルの保存されたJSON内容を表示します。 |
| `emqx ctl maptabs delete <name>` | すべてのノードからテーブルを削除します。 |

すべてのコマンド出力はJSON形式ですが、`emqx ctl maptabs get <name>`はテーブルが存在する場合に保存されたテーブルJSON内容を直接出力します。

## REST API

ベースパスは`/api/v5/plugin_api/emqx_maptabs`です。プラグインAPIゲートウェイは`plugin_api`または`system`スコープを受け入れます。APIキーで認証する場合は、操作に合ったロールを使用してください。

- `PUT`、`DELETE`、および`POST /reload`は、**Administrator**ロールを持つグローバルAPIキーを使用します。
- `GET`リクエストは、**Viewer**ロールといずれかのスコープを持つAPIキーでも使用可能です。

アップロード例では、制限付きの`plugin_api`スコープを持つグローバル**Administrator** APIキーを使用します。詳細は[APIキーの作成](../../../api.md#create-api-keys)を参照してください。

| メソッドと相対パス | 操作 | 成功レスポンス |
| --- | --- | --- |
| `GET /tables` | 実行中の各ノードにキャッシュされているテーブルを一覧表示します。 | `200`で配列を返します。各エントリは`node`と、`tables`（テーブルメタデータ）または`error`（ノードのテーブル一覧取得失敗理由）を含みます。 |
| `GET /tables/<name>` | テーブルの保存されたJSON内容を読み取ります。 | `200`で保存されたJSONを返します。 |
| `PUT /tables/<name>` | 新しいテーブルをアップロードするか、既存のテーブルを完全に置き換えます。 | `200`で`name`、`version`、`row_count`、`nodes`を返します。 |
| `DELETE /tables/<name>` | テーブルを削除します。 | `204`でレスポンスボディなし。ストレージに存在しない場合やすべてのノードのキャッシュに存在しないことが確認された場合も同様です。 |
| `POST /reload` | 実行中の各ノードのキャッシュを複製ストレージのローカルビューと同期します。 | すべてのノードが同期完了後に`200`で`nodes`を返します。 |

### テーブルのアップロードまたは置換

[Mapping Table Format](#mapping-table-format)のJSON配列を`can_signals.json`として保存します。以下のコマンドを実行して、ファイル内容を`Content-Type: application/json`でリクエストボディとして送信します。`PUT`リクエストは検証、保存、ロードを一度に行います。

```bash
curl -u '<api_key>:<api_secret>' \
  -X PUT \
  -H 'Content-Type: application/json' \
  --data-binary @can_signals.json \
  'http://127.0.0.1:18083/api/v5/plugin_api/emqx_maptabs/tables/can_signals'
```

EMQXはAPIアップロードをコンパクトJSONとして保存します。入力のフォーマットが変わっただけの場合、`version`は変わりません。テーブルを読み取ると、保存されたJSONが返され、フォーマットやオブジェクトのフィールド順序は入力と異なる場合があります。APIアップロードでは、`max_table_file_bytes`はEMQXが保存するコンパクトJSONに適用されます。

サポートされていないアップロードのコンテンツタイプは`415 UNSUPPORTED_MEDIA_TYPE`を返します。無効なテーブル名やデータ、設定された制限を超えるアップロードは`400 BAD_REQUEST`を返します。検証エラーに応じて、`reason`、`row_number`、`key`、または制限の詳細が含まれる場合があります。存在しないテーブルの読み取りは`404 NOT_FOUND`を返します。

### キャッシュ同期とリトライ

`PUT`および`DELETE`では、EMQXはまず複製ストレージを更新し、その後すべての実行中ノードが結果を確認するのを待ちます。

- `PUT`では、各ノードがキャッシュにアップロードされたバージョンが含まれていることを確認します。
- `DELETE`では、各ノードがキャッシュにテーブルが存在しないことを確認します。

`POST /reload`では、実行中の各ノードがキャッシュとローカルのストレージビューを比較します。キャッシュに存在しないかバージョンが異なるテーブルのみ再構築し、ストレージに存在しなくなったキャッシュテーブルは削除します。

APIが期限内にすべての実行中ノードからの確認を得られない場合、`503 PARTIALLY_APPLIED`を返します。レスポンスは`nodes`に確認済みノードを、`failed_nodes`に未確認ノードと理由を含みます。`PUT`または`DELETE`ではストレージの変更は有効のままです。`POST /reload`ではキャッシュ同期を完了したノードが記述されます。

`failed_nodes`の理由を確認し、問題を解決して同じリクエストを再試行してください。

- `PUT`では同じテーブル名とJSON内容を再利用します。バージョンは変わらないため、すでに持つノードはキャッシュを再構築せずに確認できます。
- `DELETE`では同じテーブル名を再利用し、すべての実行中ノードがキャッシュにテーブルが存在しないことを確認できます。

APIは以下のHTTP `503`レスポンスも返す場合があります。これらはストレージ変更の完了を確認しません。

- `SERVICE_UNAVAILABLE`は、プラグインのヘルスチェックやストレージ操作の失敗などでプラグインが操作を処理できなかったことを示します。
- `PLUGIN_API_TIMEOUT`はプラグインAPIゲートウェイのタイムアウトを示します。レスポンスにノード確認の詳細は含まれません。

## Configuration

プラグインの設定は標準のプラグイン設定API `PUT /api/v5/plugins/<name-vsn>/config`またはプラグイン設定ファイルで行います。

3つの設定値はすべて正の整数でなければなりません。値が0、負数、または整数でない場合、EMQXは設定更新を拒否します。

| 設定項目 | デフォルト | 説明 |
| --- | --- | --- |
| `max_tables` | `100` | マッピングテーブルの最大数。上限を超える新規テーブルのロードは拒否されます。既存テーブルの置換は許可されます。 |
| `max_rows_per_table` | `10000` | 1テーブルあたりの最大行数。これを超えるファイルは拒否されます。 |
| `max_table_file_bytes` | `10000000` | テーブルJSONファイルの最大サイズ（バイト単位）。CLIはこれを超えるファイルをメモリ読み込み前に拒否します。REST APIアップロードでは、EMQXが保存するコンパクトJSONに適用されます。 |

制限はテーブルロード時にチェックされます。制限変更は既にロード済みのテーブルを削除または切り詰めしません。

## Cluster Behavior

プラグインはテーブル内容をEMQXの組み込み複製データベースに保存します。テーブルのロードや削除はクラスター内のすべてのノードに複製され、各ノードは保存されたテーブル内容からインメモリキャッシュを再構築します。

クラスター内のすべてのノードにプラグインをインストールして起動してください。テーブルロードや削除時にダウンしていたノードは、再起動時にストレージからキャッシュを再構築して追いつきます。

キャッシュの更新はリーダーに対してアトミックです。ルールのルックアップは古いテーブルバージョンか新しいテーブルバージョンのいずれかを参照し、部分的な更新は見ません。

## Access and Sharing

管理者はCLIまたは利用可能なREST APIを通じてマッピングテーブルを管理できます。テーブルはテナントのネームスペースを超えて共有されます。ルックアップはクライアントがマルチテナンシーのネームスペースに属しているかどうかに関わらず、すべてのクライアントに同じ行を返します。

テナントごとに行を分ける必要がある場合は、テーブルデータにテナントをエンコードしてください。例えば、ルックアップキーにテナントを含めます。

```sql
maptab_lookup('signals', concat([client_attrs.tns, ':', item_id]))
```

`concat`のリスト形式はすべての要素を順に連結し、文字列でない要素は文字列表現に変換します。

また、テナントごとに1つのテーブルを使用し、ルール内でテーブル名を構成する方法もあります。テーブル内のすべてのキーとルックアップ箇所に同じ規約を適用してください。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## Download

各EMQXリリースのtarball：

| EMQXバージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.1.5 | 0.1.2 | [emqx_maptabs-0.1.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_maptabs-0.1.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_maptabs-0.1.2.sha256)) |
| 6.1.6 | 0.2.0 | [emqx_maptabs-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_maptabs-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_maptabs-0.2.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
