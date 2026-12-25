# MQTT Agent

MQTT Agentは、EMQXブローカー内で動作するプラグインです。`$evt/`トピックにパブリッシュされたメッセージがワークフローのトリガーフィルターに一致すると、ワークフローが開始されます。例えば、生産ラインが検査準備完了を報告した際に、ワークフローが検査データを取得し、大規模言語モデル（LLM）に評価を依頼し、その結果をパブリッシュまたは保存することが可能です。

- **パイプライン**はトリガーとステップの順序を定義します。一致するイベントごとに1つのパイプラインインスタンスが開始されます。
- **ツール**は、MQTTメッセージのパブリッシュ、デバイスからの応答要求、HTTPエンドポイントの呼び出し、データベースのクエリなどのアクションを実行します。各ツールには入力用のスキーマがあり、設定によりアクセス可能なトピックやリソースを制限できます。
- **セッション**はモデルとの対話履歴と状態を管理します。ワークフローでモデルに判断を求める場合は`llm_loop`ステップを使用し、あらかじめ定義されたアクションを実行する場合は`call_tool`を使用します。`call_tool`のみを使用するワークフローはモデルプロバイダーを必要としません。

## できること

画像検査、イベント分類、メッセージの付加情報追加、アラート送信などの無人タスクにワークフローを活用できます。これらはEMQX内で実行され、MQTTの接続、ルーティング、認証、テレメトリ機能が既に利用可能です。各パイプラインインスタンスはOTPのフォールトアイソレーションを利用し、セッションはモデルの使用状況を追跡します。

## MQTTアクセス制御

MQTT Agentを有効化する前に、MQTTの認証と認可を設定してください。`$evt/#`、`$cap/#`、`$sess/#`、`$pipe/#`に一致するトピックに対して、パブリッシュとサブスクライブのアクセスをデフォルトで拒否する認可ルールを設定してください。`$`プレフィックスはワイルドカードマッチングに影響し、アクセス制御は行いません。

認証済みクライアントには必要な権限のみを付与してください。例えば、デバイスには自身のパイプライントリガートピックへのパブリッシュのみを許可します。ツールの応答、セッション出力、パイプラインイベントはMQTTクライアントに対して読み取り専用にしてください。サンプルACLルールは[プラグインREADME](https://github.com/emqx/emqx/blob/dev-63/plugins/emqx_agent/README.md#mqtt-access-control-acl)をご参照ください。

## クイックスタート

デバイスが完了イベントを送信した際に`processed`を`demo/agent/result/done`にパブリッシュするパイプラインを作成します。この例では固定応答を使うため、LLMやデータベースなしでワークフロー全体を検証できます。

### プラグインのインストールと起動

[プラグインフレームワーク有効化済み](../../plugins.md)のEMQX Enterprise 6.3テストインスタンスを使用します。EMQXバージョンに合ったパッケージを[Download](#download)から取得し、[インストールと起動](../../plugin-management.md)を行ってください。プラグイン管理UIはEMQXダッシュボードのホストとポートの`/api/v5/plugin_api/emqx_agent/ui`にあります。

以下の手順ではプラグインAPIと[MQTTX CLI](https://mqttx.app/cli)を使用します。[EMQX APIキー](../../../api.md#create-api-keys)はプラグインのツールとパイプライン管理権限を持つものを使用してください。例のホスト、ポート、認証情報は適宜置き換えてください。

[MQTTアクセス制御](#mqtt-access-control)を設定後、テストクライアントに`$evt/device/device001/done`へのパブリッシュと`demo/agent/result/done`のサブスクライブを許可します。パイプラインのライフサイクルイベントを監視するため、`$pipe/device-done-demo/inst/+/events`のサブスクライブも許可してください。

### ツールとパイプラインの作成

ツールは設定されたプレフィックス`demo/agent/result/`とパイプラインから渡されるトピックサフィックスを組み合わせます。ペイロードスキーマは文字列を受け付けます。以下のリクエストでツールを作成します。

```bash
curl --fail-with-body -u '<api_key>:<api_secret>' \
  -X POST 'http://127.0.0.1:18083/api/v5/plugin_api/emqx_agent/tools' \
  -H 'Content-Type: application/json' \
  -d '{
  "type": "message__publish",
  "id": "notify-done",
  "desc": "Publish a completion notice",
  "topic_prefix": "demo/agent/result/",
  "payload_schema": "{\"type\":\"string\"}"
}'
```

トリガーフィルター`$evt/device/+/done`を持つアクティブなパイプラインを作成します。唯一のステップは`message__publish@notify-done`を呼び出し、サフィックス`done`とペイロード`processed`を指定します。

```bash
curl --fail-with-body -u '<api_key>:<api_secret>' \
  -X POST 'http://127.0.0.1:18083/api/v5/plugin_api/emqx_agent/pipelines' \
  -H 'Content-Type: application/json' \
  -d '{
  "pipeline_id": "device-done-demo",
  "active": true,
  "trigger": {
    "topic": "$evt/device/+/done"
  },
  "steps": [
    {
      "id": "notify",
      "type": "call_tool",
      "tool": "message__publish@notify-done",
      "args": {
        "topic": "done",
        "payload": "processed"
      },
      "result_path": "$.notify_result"
    }
  ]
}'
```

### テストイベントの送信と結果の確認

結果トピックをサブスクライブし、サブスクライバーを起動したままにします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -t 'demo/agent/result/done' -v
```

別のターミナルで`device001`の完了イベントをパブリッシュします。リスナーが認証やTLSを要求する場合は、両方のMQTTXコマンドに対応するオプションを指定してください。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -t '$evt/device/device001/done' \
  -m '{"device_id":"device001"}'
```

サブスクライバーは`demo/agent/result/done`で`processed`を受信します。パイプラインの完了や失敗を確認するには、別のテストイベントを送信する前に`$pipe/device-done-demo/inst/+/events`をサブスクライブしてください。このフィルターはデモパイプラインの全インスタンスのライフサイクルイベントに一致します。

## モデルステップの追加

結果がデータの解釈に依存する場合、AIプロバイダーを設定し、パイプラインに`llm_loop`ステップを追加します。プロバイダーとモデルを選択し、ステップの指示にタスクを記述し、モデルに渡すデータを指定します。モデルが必要とするツールのみを選択してください。パイプラインはモデルの出力を後続ステップ（データベース書き込みやMQTTパブリッシュなど）の入力として使用できます。モデルとPostgreSQLを使った完全な例は[デモページ](#demo-pages)のApple Box Conveyorをご覧ください。

## MQTT Agentインターフェース

MQTT AgentはMQTTトピックを使って機能を提供します。Agentのトピックは`$`プレフィックスを持つため、MQTTのシステムトピックとして扱われ、通常の`#`サブスクリプションではマッチしません。

## パイプライン

パイプライン定義はID、MQTTトリガー、順序付けられたステップを含みます。アクティブなパイプラインごとに、`$evt/`トピックのメッセージがトリガーフィルターに一致すると新しいインスタンスが開始されます。プラグインはメッセージペイロードをJSONとしてデコードし、結果を`$.event`として利用可能にします。JSONデコードに失敗した場合、`$.event`は空のオブジェクトになります。

例えば、以下のトリガーフィルターは複数デバイスの完了イベントに一致します。

```text
$evt/device/+/done
```

パイプラインのライフサイクルイベントはJSONで以下にパブリッシュされます。

```text
$pipe/<pipeline_id>/inst/<iid>/events
```

EMQX 6.3.4以降、MQTT AgentはパイプラインインスタンスID（`iid`）とパイプライン生成ツールリクエストID（`req_id`）を128ビットのランダム値から生成します。`iid`は`inst-`、`req_id`は`preq-`のプレフィックスに続き、32文字の小文字16進数で表されます。これらのIDはイベントやツール呼び出しの関連付け時に不透明な値として扱ってください。

対応するステップタイプ：

- `call_tool`: MQTTパブリッシュ、HTTP、PostgreSQL、KV、ストリームストレージなどのツールを呼び出し、その結果をコンテキストに書き込みます。
- `llm_loop`: セッションに作業を送り、選択したツールをLLMツールとして公開し、セッションの応答時に最終または構造化結果を保存します。
- `break`: コンテキスト値に基づきパイプラインを早期終了します。

### LLMツール名

EMQX 6.3.4以降、同じ`llm_loop`ステップ内の異なるツール参照は異なるLLMツール名を生成する必要があります。MQTT Agentは`type@id`参照のASCII英数字、`_`、`-`以外のバイトを`_`に置換し、結果が64文字を超える場合は末尾64文字を保持します。

以前保存されたパイプラインは名前衝突があっても読み込み可能ですが、該当する`llm_loop`ステップに到達すると失敗します。アップグレード前に既存ステップの衝突を確認し、変換後も区別可能なツールIDを選択してください。

### パイプラインコンテキスト

パイプラインコンテキストはバイナリキー付きマップで、1つのパイプラインインスタンスの全ステップで共有されます。初期値は`{event: event_payload}`です。ステップの入力は`$.event.device_id`や`$.inspection.status`のようなJSONPath風文字列で前の値を参照でき、出力はステップの`result_path`で指定したパス（例：`$.inspection`）に書き込みます。

### パイプラインロジック

インスタンスがイベント処理を終えると、完了または失敗イベントをパブリッシュして終了します。モデル会話履歴をイベント間で保持するには永続的な[セッション](#sessions)を使用し、ワークフローデータをイベント間で保持するには`kv__*`や`stream__*`ツールを使用してください。

ドラフトパイプラインは保存されますが、有効化後にのみ実行されます。

### LLMステップのキー式

マルチターンダイアログをエミュレートする場合、永続的なLLMセッションを使う`llm_loop`ステップを使用します。この場合、各パイプラインインスタンスはステップのキー式で識別されるセッションIDを使用します。異なるキー式を使うことで、`clientid`やトピックなどの基準で単一セッションを持つことが可能です。

## ツール

ツールはパイプラインステップから直接使われるか、パイプラインのLLMステップに提供される制限付きアクションです。

ツールは`type@id`で指定されます。`type`はHTTPリクエストやデータベースクエリなどの実装を識別し、`id`はその設定済みオプションと制限のセットを識別します。

### ツールトピック

ツール呼び出しはMQTTのリクエスト/レスポンス交換です。呼び出し元はツールインスタンスリクエストトピック（`$cap/<type>/<tool_id>/request/<req_id>`）にJSONリクエストをパブリッシュし、対応するレスポンストピック（`$cap/<type>/<tool_id>/response/<req_id>`）でJSONレスポンスを待ちます。

EMQX 6.3.4（MQTT Agent 1.0.4）以降、`type`、`tool_id`、`req_id`は両トピックで個別にパーセントエンコードされます。ASCII英数字と`-._~`はそのままにし、それ以外のUTF-8バイトは`%`に続く2桁の大文字16進数でエンコードします。例えば、`/`は`%2F`、`:`は`%3A`、`%`は`%25`、空白は`%20`になります。JSONペイロード内の値は元のままです。

例として、IDが`a/b`の`message__publish`ツールをリクエストID`req-42`で呼び出す場合：

- リクエストトピック：`$cap/message__publish/a%2Fb/request/req-42`
- レスポンストピック：`$cap/message__publish/a%2Fb/response/req-42`

プラグインは非正規のエンコードや余分なトピックレベルのリクエストトピックを無視し、レスポンスを返しません。アップグレード前に外部呼び出し元がパブリッシュするトピック、レスポンスのサブスクライブ、影響を受けるトピックに一致するACLルールを更新してください。以下の`message__publish@alerts`例は3つの値すべてが非エンコード文字のみのため動作します。

ツールはリクエストペイロードをデコードし、`args`フィールドをツール入力スキーマに対して検証し、アクションを実行し、同じ`req_id`のレスポンストピックに結果をパブリッシュします。

例えば、`message__publish@alerts`をリクエストID`req-42`で呼び出す場合：

- リクエストトピック：`$cap/message__publish/alerts/request/req-42`
- レスポンストピック：`$cap/message__publish/alerts/response/req-42`

`alerts`インスタンスはトピックプレフィックス`factory/line-1/alerts/`と以下のオブジェクトを受け付けるペイロードスキーマを持つとします。呼び出し元はリクエストトピックに以下をパブリッシュします。

```jsonc
// PUBLISH $cap/message__publish/alerts/request/req-42
{
  "args": {
    "topic": "temperature",
    "payload": {"severity": "warning", "reason": "temperature_high"}
  },
  "iid": "pipeline-instance-id",
  "sid": "session-id",
  "trace_id": "trace-id"
}
```

MQTTメッセージをパブリッシュ後、ツールはレスポンストピックに以下をパブリッシュします。

```jsonc
// PUBLISH $cap/message__publish/alerts/response/req-42
{
  "req_id": "req-42",
  "trace_id": "trace-id",
  "iid": "pipeline-instance-id",
  "sid": "session-id",
  "tool": {"type": "message__publish", "id": "alerts"},
  "response": {
    "status": "ok",
    "result": {"topic": "factory/line-1/alerts/temperature"}
  }
}
```

### タイプ、インスタンス、コンテキスト

ツールタイプは汎用実装を指し、ツールIDはその実装の設定済みインスタンスです。インスタンスは呼び出し時に変更できない固定設定（コンテキスト）を持ちます。

例えば、`postgresql__query`は汎用のPostgreSQLクエリエグゼキューターです。単体ではSQLパラメーターのレンダリング、EMQXのPostgreSQL接続経由でのプリペアドクエリ実行、行の返却のみを行います。設定済みインスタンスはより限定的な機能を持ちます。

```json
{
  "type": "postgresql__query",
  "id": "orders_by_device",
  "desc": "Read recent orders for one device",
  "resource": "pg-main",
  "query": "select id, status, created_at from orders where device_id = ${device_id} order by created_at desc limit 10"
}
```

これによりツール参照`postgresql__query@orders_by_device`が作成されます。パイプラインやLLMステップは`{"device_id": "dev-001"}`で呼び出せますが、別のデータベース接続を選んだり、任意のSQLを実行したり、`where`句を削除したり、制限を変更したりはできません。これら固定部分は`orders_by_device`に関連付けられたインスタンスコンテキストに存在します。

同様のパターンは他のツールタイプにも適用されます。`message__publish`インスタンスはパブリッシュ範囲を固定し、`http`インスタンスはエンドポイント形状を固定し、ストリームやKVインスタンスはストレージターゲットを固定します。

### 組み込みツールタイプ

| ツールタイプ | 用途 |
|---|---|
| `message__publish` | 設定されたトピックプレフィックスでMQTTメッセージをパブリッシュします。 |
| `message__request` | MQTT 5のリクエスト/レスポンスメッセージを送信し、応答を待ちます。 |
| `http` | スキーマ定義された入力で外部HTTPエンドポイントを呼び出します。 |
| `image__fetch` | 設定されたベースURLに対して画像URLを検証し、モデルに添付ファイルとして渡します。プラグインはHTTPリクエストを行いません。 |
| `postgresql__query` | 設定された接続を通じてパラメータ化されたPostgreSQLクエリを実行します。 |
| `stream__write` | EMQXストリームにキー付きデータを書き込みます。 |
| `stream__read` | EMQXストリームからキー付きデータを読み取ります。 |
| `stream__del` | キー付きデータを削除するか、EMQXストリームをクリアします。 |
| `kv__write` | 最終値EMQXストリームにキー・バリューエントリを書き込みます。 |
| `kv__read` | 最終値EMQXストリームからキー・バリューエントリを読み取ります。 |
| `kv__read_all` | 最終値EMQXストリームから全キー・バリューエントリを読み取ります。 |
| `kv__del` | 最終値EMQXストリームから1つのキー・バリューエントリを削除します。 |
| `kv__clear` | 最終値EMQXストリームの全キー・バリューエントリをクリアします。 |

### `message__request`レスポンダーの認可

`message__request`ツールはMQTT 5リクエストをデバイスやサービスに送信します。レスポンダーはMQTT 5リクエストの`Response Topic`プロパティで指定されたトピックに返信をパブリッシュする必要があります。この返信はMQTT Agentが呼び出し元の[ツールレスポンストピック](#ツールトピック)にパブリッシュするツール結果とは別です。

EMQX 6.3.4以降、MQTT Agentは各返信トピックに対して128ビットのランダムな`<nonce>`を生成します。返信トピックの認可グループ化には、プラグインUIの**Response topic scope (optional)**またはツール設定の`response_topic_scope`を設定してください。

レスポンダーにはリクエストトピックのサブスクライブ権限と返信トピックへのパブリッシュ権限を付与します。返信トピックと必要なパブリッシュ権限はスコープに依存します。

- **空スコープ（デフォルト）:** 返信トピックは`$cap/mqtt_response/<nonce>`です。`$cap/mqtt_response/+`へのパブリッシュアクセスを付与してください。これはスコープなしの返信トピックにのみマッチします。
- **指定スコープ:** スコープが`foo/bar`の場合、返信トピックは`$cap/mqtt_response/foo/bar/<nonce>`です。`$cap/mqtt_response/foo/bar/+`へのパブリッシュアクセスを付与してください。同じスコープを共有するツールは対応するパブリッシュ権限も共有します。

各スコープレベルは空でなく、MQTTワイルドカード（`+`と`#`）、NUL文字、前後の空白を含まない必要があります。結果のトピックは有効なMQTTトピック名でなければなりません。

::: warning 重要なお知らせ
EMQX 6.3.4へのアップグレード前に、レスポンダーに適切な`$cap/mqtt_response/`トピックへのパブリッシュアクセスを付与してください。全ノードのアップグレードと未完了リクエストの完了まで、以前の`$cap/tmp/response/+`権限は維持してください。既に正確なMQTT 5 Response Topicにパブリッシュしているレスポンダーはコード変更不要です。
:::

### 画像抽出

`http`および`message__request`ツールはツール応答から画像を抽出し、マルチモーダルデータとしてLLMに安全に渡せます。OpenAI互換APIはツール応答メッセージに直接埋め込まれた画像を受け付けないため、Agentはペイロード中の抽出画像を`Image <id>`プレースホルダーに置換し、画像データは別添として返します。

画像抽出は以下の2モードをサポートします。

- `autodiscover_images`: レスポンスペイロード内の`data:image/...;base64,...`値をスキャンします。
- `images`: `.image_url`や`.`（ルート値）などのパスで画像位置を明示的に指定します。

HTTPツールが`payload_type: "binary"`を使う場合、レスポンスのコンテンツタイプが`image/png`などの画像メディアタイプならバイナリ画像レスポンスも抽出されます。

#### 自動検出の例

HTTPツールがインラインデータURIを含むJSONを返すとします。

```json
{
  "inspection_status": "accepted",
  "image_url": "data:image/png;base64,iVBORw0KGgoAAA...",
  "comment": "front camera frame"
}
```

`autodiscover_images`が有効なら、ツール応答の`response`オブジェクトは画像をプレースホルダーに置換し、抽出添付ファイルを含みます。

```json
{
  "status": "ok",
  "result": {
    "body": {
      "inspection_status": "accepted",
      "image_url": "Image .image_url",
      "comment": "front camera frame"
    },
    "status_code": 200,
    "headers": {"content-type": "application/json"}
  },
  "attachments": [
    {
      "id": ".image_url",
      "type": "image",
      "mime_type": "image/png",
      "data": "iVBORw0KGgoAAA..."
    }
  ]
}
```

`attachments`なしのレスポンスはツール応答としてLLMに渡され、`attachments`は追加のマルチモーダルデータとして渡されます。

#### 明示的パスの例

レスポンスに複数の画像類似フィールドがある場合、モデルが検査すべきものだけを指定します。

```json
{
  "autodiscover_images": false,
  "images": [".inspection.photo"]
}
```

以下のレスポンスでは、

```json
{
  "inspection": {
    "photo": "data:image/jpeg;base64,/9j/4AAQSk...",
    "thumbnail": "data:image/jpeg;base64,/9j/2wBD..."
  }
}
```

`.inspection.photo`のみ抽出され、`thumbnail`は通常のペイロードデータのままです。完全な`response`オブジェクトは以下のようになります。

```json
{
  "status": "ok",
  "result": {
    "body": {
      "inspection": {
        "photo": "Image .inspection.photo",
        "thumbnail": "data:image/jpeg;base64,/9j/2wBD..."
      }
    },
    "status_code": 200,
    "headers": {"content-type": "application/json"}
  },
  "attachments": [
    {
      "id": ".inspection.photo",
      "type": "image",
      "mime_type": "image/jpeg",
      "data": "/9j/4AAQSk..."
    }
  ]
}
```

#### バイナリレスポンスの例

`payload_type: "binary"`で設定されたHTTPツールが`Content-Type: image/png`の生PNGバイトを受け取った場合、バイナリはルート値として扱われます。

```text
Content-Type: image/png

<raw PNG bytes>
```

ルートペイロードは`Image .`で表され、PNGバイトは別添として添付されます。

```json
{
  "status": "ok",
  "result": {
    "body": "Image .",
    "status_code": 200,
    "headers": {"content-type": "image/png"}
  },
  "attachments": [
    {
      "id": ".",
      "type": "image",
      "mime_type": "image/png",
      "data": "iVBORw0KGgoAAA..."
    }
  ]
}
```

### メタツール

メタツールは信頼されたワークフローがAgentのリソース（ツールやパイプライン）を管理するためのものです。EMQX 6.3.4以降、メタツールはデフォルトで無効化されています。使用するにはプラグイン設定で`enable_builder_tools`を`true`にしてください。

- `agent__create_tool`
- `agent__update_tool`
- `agent__delete_tool`
- `agent__query_tools`
- `agent__create_pipeline`
- `agent__update_pipeline`
- `agent__delete_pipeline`
- `agent__query_pipelines`
- `agent__insert_pipeline_step`
- `agent__update_pipeline_step`
- `agent__delete_pipeline_step`
- `agent__query_providers`
- `agent__query_connections`

## セッション

セッションはMQTTトピック経由でルーティングされるアドレス指定可能なLLM状態機械です。セッションは会話履歴、保留中イベント、キューイングされたリクエスト、ツール呼び出し状態、使用カウンターを所有します。

セッションのトラフィックは2つのトピックスキーマを使用します。

- `$sess/in/<sid>`：セッションへのインバウンドフレームを運びます。
- `$sess/out/<sid>`：セッションからのアウトバウンドフレームを運びます。

各セッションは`sid`（セッションID）で識別されます。永続セッションIDはステップのキー式から派生し、非永続セッションIDはパイプラインインスタンスとステップから派生します。

EMQX 6.3.4以降、非永続セッションIDは`pipe-run-`プレフィックスを使用し、これらのセッション専用です。セッションIDはセッショントピックやフレーム処理時に不透明な値として扱ってください。

`$sess/in/<sid>`のインバウンドフレーム：

| フレームタイプ | 用途 |
|---|---|
| `request` | プロバイダー、モデル、指示、入力、ツール、永続化設定でLLM作業を開始します。 |
| `tool_result` | セッションが要求したツール呼び出しの結果を返します。 |
| `event` | 次のLLMターンに新しいイベントコンテキストを追加します。 |
| `stop` | セッションを明示的に終了します。 |

`$sess/out/<sid>`のアウトバウンドフレーム：

| フレームタイプ | 用途 |
|---|---|
| `intermediate` | ターン終了前に中間モデルチャンクをストリームします。`chunk_type`（例：`content`）と`chunk`（チャンクバイト）を含みます。 |
| `tool_request` | 待機中のパイプラインに`$cap/...`経由でツール呼び出しを依頼します。 |
| `final` | 現ターンを終了し、結果と使用カウンターを返します。 |
| `error` | プロバイダー利用不可や履歴圧縮エラーなど、セッション側の障害を報告します。 |

すべてのアウトバウンドフレームは`sid`、`iid`、`trace_id`、累積`usage`を含みます。モデルの推論・思考チャンクはパブリッシュ・保持されず、コンテンツチャンクは`intermediate`フレームとしてパブリッシュされます。

永続化が有効な場合、`final`公開後もセッションは停止せず、さらなるリクエストを受けてマルチターン会話を形成します。

## 管理画面

管理UIはプラグインAPIゲートウェイ経由で提供されます。

```text
/api/v5/plugin_api/emqx_agent/ui
```

同じ管理画面は以下のプラグインAPIパスからも利用可能です。

| パス | 用途 |
|---|---|
| `/tools` | ツールの一覧表示と作成。 |
| `/tools/:type/:id` | ツールの取得、更新、削除。 |
| `/tools/statuses` | 実行時のツール調整状態の確認。 |
| `/connections` | ツール接続の一覧表示と作成。 |
| `/connections/:id` | 接続の取得、更新、削除。 |
| `/connections/:id/start` | 接続の有効化と調整。 |
| `/connections/:id/stop` | 接続の無効化と調整。 |
| `/connections/statuses` | 実行時の接続状態の確認。 |
| `/providers` | 設定済みAIプロバイダーの一覧表示。 |
| `/pipelines` | パイプライン定義の一覧表示と作成。 |
| `/pipelines/:id` | パイプラインの取得、更新、削除。 |

EMQX 6.3.4以降、プラグインAPIの書き込みや全構成更新は、重複するツール参照（`type@id`）、接続ID、パイプラインID、およびステップ内の[LLMツール名の衝突](#llmツール名)を拒否します。

以前保存された構成に重複するツール参照、接続ID、パイプラインIDがある場合、MQTT Agentは構成を読み込み、重複キーの最初のエントリを使用します。APIによるキー検索も最初のエントリを返します。構成変更保存前に重複エントリを削除してください。

## デモページ

Apple Box Conveyorはリンゴ箱の検査をシミュレートするAIワークフローです。EMQX 6.3.4以降、このデモはEMQXソースリポジトリ内の単独HTMLファイルとして利用可能です。

プラグイン稼働中の専用テストインスタンス、アクセス可能なPostgreSQLデータベース、MQTT WebSocketリスナーを用意してください。EMQXソースリポジトリのルートからデモファイルをローカルで配信します。

```bash
python3 -m http.server 8000 --bind 127.0.0.1 --directory plugins/emqx_agent/examples
```

サーバーを起動したままにします。別ターミナルでリポジトリルートにてOpenAI互換モデルプロバイダーのAPIキーを設定します。

```bash
export OPENAI_API_KEY='sk-...'
```

任意の環境変数：

| 変数名 | デフォルト | 用途 |
|---|---|---|
| `EMQX_BASE_URL` | `http://localhost:18083/api/v5/plugin_api/emqx_agent` | MQTT AgentプラグインAPIのベースURL。 |
| `EMQX_CORE_BASE_URL` | `http://localhost:18083/api/v5` | AIプロバイダー管理用EMQXコアAPIのベースURL。 |
| `EMQX_API_CREDS` | `key:secret` | ベーシック認証API資格情報。 |
| `OPENAI_BASE_URL` | `https://api.openai.com/v1` | OpenAI互換APIのベースURL。 |
| `OPENAI_MODEL` | スクリプト固有のデフォルト | デモパイプラインで使用するモデル。 |
| `PGHOST`, `PGPORT`, `PGDATABASE`, `PGUSER`, `PGPASSWORD` | `pgsql`, `5432`, `mqtt`, `root`, `public` | デモツールが使用するPostgreSQL接続。 |

デモセットアップスクリプトを実行します。

```bash
python3 plugins/emqx_agent/demo_apple_box_init.py
```

スクリプトは`apple-inspector`AIプロバイダー、PostgreSQL接続、ツール、データベーステーブル、アクティブな`apple-box-inspection`パイプラインなどのデモリソースを再作成します。

[Apple Box Conveyorページ](http://127.0.0.1:8000/apple-box.html)を開き、**Broker WS**にEMQXのMQTT WebSocket URLを設定して**Connect**を選択します。デフォルトURLは`ws://localhost:8083/mqtt`です。

Pipeline Builderのセットアップやデモのクリーンアップ手順は[プラグインREADME](https://github.com/emqx/emqx/blob/dev-63/plugins/emqx_agent/README.md#demo-pages)をご覧ください。

## ビルドとテスト

リポジトリルートでプラグインをビルドします。

```bash
make plugin-emqx_agent
```

このプラグインのCommon Testスイートを実行します。

```bash
./scripts/ct/run.sh --app plugins/emqx_agent
```

上記コマンドはホストのAPIキー環境変数を渡さないため、LLM対応デモスイートはスキップされます。デフォルトプロバイダーで実行するには、コンテナコマンドに`OPENAI_API_KEY`を渡してください。

```bash
./scripts/ct/run.sh --app plugins/emqx_agent -- env OPENAI_API_KEY="$OPENAI_API_KEY" make plugins/emqx_agent-ct
```

別のプロバイダーを使う場合は`EMQX_AGENT_TEST_LLM_PROVIDER`とそのAPIキーも渡してください。

## 開発

ノードでプラグインをビルド、インストール、有効化、起動します。

```bash
plugins/emqx_agent/script/start_dev.sh
```

管理UIはプラグインAPIゲートウェイ経由で利用可能です。

```text
/api/v5/plugin_api/emqx_agent/ui
```

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各EMQXリリース向けのtarball：

| EMQXバージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.3.0 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_agent-1.0.0.sha256)) |
| 6.3.1 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_agent-1.0.0.sha256)) |
| 6.3.2 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_agent-1.0.0.sha256)) |
| 6.3.3 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_agent-1.0.0.sha256)) |
| 6.3.4 | 1.0.4 | [emqx_agent-1.0.4.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_agent-1.0.4.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_agent-1.0.4.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
