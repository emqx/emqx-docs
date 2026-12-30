# Audit Log

Audit Log機能は、EMQXクラスターにおける重要な運用変更をリアルタイムで追跡することを可能にします。Audit Logを通じて、エンタープライズユーザーは誰がどの重要な操作を、どのように、いつ実行したかを容易に確認できます。これは、エンタープライズユーザーが規制要件に準拠し、運用中のデータセキュリティ監査を確実に行うための重要なツールです。

EMQX Audit Logは、[ダッシュボード](./introduction.md)、[REST API](../api.md)、および[CLI](../cli.md)からの変更関連操作の記録をサポートしています。例えば、ダッシュボードのユーザーログインやクライアント、アクセス制御、データ統合の変更などです。ダッシュボードおよびREST APIについては、メトリクス取得やクライアントリストの照会などの読み取り専用操作は記録されません。CLIコマンドは、データを変更するか否かに関わらず記録されますが、[CLIまたはErlangコンソールからの操作記録](#operation-records-from-cli-or-erlang-console)に記載の例外があります。

EMQXは、エンタープライズユーザーがAudit Logを管理しやすいように、ダッシュボードビューとログシステムとの連携を提供しています。これらの方法を通じて、EMQXは柔軟かつ包括的なAudit Logのサポートを実現し、ユーザーのニーズに応じた最適な管理・閲覧方法を選択可能にしています。

## Audit Logへのアクセス

クラスター全体のAudit Logは、グローバル管理者およびグローバルビューアのみがダッシュボードで閲覧可能であり、`GET /api/v5/audit`を通じて読み取ることができます。Audit Logにはすべてのネームスペースの操作が含まれ、呼び出し元のネームスペースでフィルタリングされません。ネームスペース付きのダッシュボードユーザーやネームスペース付きAPIキーからのリクエストは、役割や割り当てられたスコープに関わらずHTTP `403`の`UNAUTHORIZED_ROLE`エラーが返されます。[`audit`スコープ](../api.md#built-in-api-key-scopes)はこの制限を上書きしません。

## Audit Logの有効化

Audit Log機能は、ダッシュボードおよび設定ファイルの両方から有効化および設定パラメータの調整が可能です。

### ダッシュボードからAudit Logを有効化

ダッシュボードでAudit Logを有効化し、設定パラメータを変更するには、**Management** -> **Logging** -> **Audit Log**、または**System** -> **Audit Log**に移動します。

<img src="./assets/audit_log_config.png" alt="Audit Logの設定" style="zoom:50%;" />

Audit Logに対して以下のオプションを設定できます：

- **Enable Log Handler**：Audit Log処理プロセスの有効化または無効化。デフォルトで有効です。
- **Audit Log File Name**：Audit Logファイルのパスと名前を指定します。デフォルトは`${EMQX_LOG_DIR}/audit.log`で、`${EMQX_LOG_DIR}`は変数でありデフォルトは`./log`です。つまり最終的に`./log/audit.log.1`に保存されます。
- **Maximum Log Files Number**：ローテーションされるログファイルの最大数。デフォルトは`10`です。
- **Rotation Size**：ログファイルのサイズを設定し、指定サイズに達するとログファイルがローテーションされます。無効にするとログファイルは無制限に増加します。テキストボックスに値を入力し、ドロップダウンリストから`MB`、`GB`、`KB`などの単位を選択できます。デフォルトは`50MB`です。
- **Cache Size**：データベースに保存される最大レコード数を決定します。ダッシュボードおよび`/audit` APIを通じてアクセス・取得可能です。デフォルトは`5000`です。

  ::: tip 注意
  `log.audit.max_filter_size`は後方互換性のためのエイリアスとして残されています。
  :::

- **Ignore High Frequency Request**：高頻度リクエストを無視するかどうかを制御します。これにより、パブリッシュ／サブスクライブやクライアントのキックアウトなどのリクエストによるAudit Logの洪水を防ぎます。デフォルトで有効です。
- **Timestamp Format**：ログエントリのタイムスタンプ形式を指定します。選択肢は以下の通りです：
  - `auto`：ログフォーマッターに基づき最適な形式を自動選択。JSONは`epoch`、テキストは`rfc3339`。
  - `epoch`：マイクロ秒単位のUnixエポック時間。
  - `rfc3339`：RFC3339形式。
- **Time Offset**：ログエントリのタイムスタンプをフォーマットする際の時刻オフセット。選択肢は以下の通りです：
  - `system`：ローカルシステムの時刻オフセット。
  - `utc`：UTCの時刻オフセット。
  - `+-[hh]:[mm]`：ユーザー指定の時刻オフセット（例：`"-02:00"`や`"+00:00"`）。

  デフォルトは`system`です。
- **Payload Encode**：ログエントリ内のペイロードデータのエンコード方法。`text`、`hex`、`hidden`から選択可能。デフォルトは`text`です。

### 設定ファイルからAudit Logを有効化

`base.hocon`ファイルの`log.audit`セクションでAudit Logを有効化し、設定オプションを変更することもできます。例は以下の通りです。

```hocon
log.audit {
  path = "./log/audit.log"
  rotation_count = 10
  rotation_size = 50MB
  cache_size = 5000
  ignore_high_frequency_request = true
  timestamp_format = auto
  time_offset = system
  payload_encode = text
}
```

## ダッシュボードでAudit Logを閲覧

Audit Logを有効化すると、ダッシュボードの**System** -> **Audit Log**でログエントリを閲覧できます。

![image-20231214143911786](./assets/audit_log_list.png)

### 検索フィルター

以下の検索キーワードを使って操作ログをフィルタリング・検索できます：

- **開始時間** - **終了時間**：操作が発生した時間範囲。
- **ソースタイプ**：操作を実行した方法。選択肢は`Dashboard`、`REST API`、`CLI`、`Erlang Console`。ここで`Erlang Console`はEMQが提供するオンサイト技術サポート時に使用されるErlang Shellコンソールを指します。
- **オペレーター**：ダッシュボードのユーザー名またはREST API呼び出しに使われたキー名。操作方法がダッシュボードまたはREST APIの場合のみ有効です。
- **IP**：ダッシュボードユーザーまたはREST APIを呼び出したクライアントの送信元IP。操作方法がダッシュボードまたはREST APIの場合のみ表示されます。
- **操作名**：Audit Logがサポートする操作名のドロップダウンリストから選択。
- **操作結果**：`Success`または`Failure`から選択。

### リストの説明

表示されるAudit Logリストの各列の説明は以下の通りです：

- **操作時間**：操作が行われた時間。
- **情報**：
  - ダッシュボードまたはREST APIの場合は操作名を表示。
  - CLIおよびコンソールの場合は実行されたコマンドを記録。
- **オペレーター**：操作方法と対応するオペレーターを含みます。CLIおよびコンソールの操作では、コマンドが実行されたEMQXノード名がオペレーターとなります。
- **IP**：ダッシュボードユーザーまたはREST APIクライアントの送信元IP。操作方法がダッシュボードまたはREST APIの場合のみ表示。
- **操作結果**：`Success`または`Failure`。Failureにはフォーム検証失敗やリソース削除不可などのケースが含まれます。ダッシュボードおよびREST APIの場合のみ表示され、CLIおよびコンソールでは操作結果は記録されません。

## ログファイルでAudit Logを閲覧

EMQXでAudit Logを有効化すると、変更関連操作は`./log/audit.log.1`ファイルにログ形式で保存されます。エンタープライズユーザーはAudit Logの詳細分析を容易に行え、既存のログ管理システムと統合してコンプライアンスやデータセキュリティ要件を満たせます。

::: warning 注意

コマンドライン操作のAudit Logには機密情報が含まれる可能性があるため、ログコレクターに送信する際は注意が必要です。ログ内容のフィルタリングや暗号化通信の利用など、不正な情報漏洩を防ぐ対策を推奨します。

:::

Audit Logに含まれるフィールドは、操作記録のソースによって異なります。

### ダッシュボードまたはREST APIからの操作記録

ダッシュボードまたはREST APIの操作を記録するAudit Logには、操作ユーザー、操作対象、操作結果の情報が含まれます。ログメッセージのフォーマット例は以下の通りです。

```bash
{"time":1702604675872987,"level":"info","source_ip":"127.0.0.1","operation_type":"mqtt","operation_result":"success","http_status_code":204,"http_method":"delete","operation_id":"/mqtt/retainer/message/:topic","duration_ms":4,"auth_type":"jwt_token","from":"dashboard","source":"admin","node":"emqx@127.0.0.1","http_request":{"method":"delete","headers":{"user-agent":"Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/119.0.0.0 Safari/537.36","sec-fetch-site":"same-origin","sec-fetch-mode":"cors","sec-fetch-dest":"empty","sec-ch-ua-platform":"\"macOS\"","sec-ch-ua-mobile":"?0","sec-ch-ua":"\"Google Chrome\";v=\"119\", \"Chromium\";v=\"119\", \"Not?A_Brand\";v=\"24\"","referer":"http://localhost:18083/","origin":"http://localhost:18083","host":"localhost:18083","connection":"keep-alive","authorization":"******","accept-language":"zh-CN,zh;q=0.9,zh-TW;q=0.8,en;q=0.7","accept-encoding":"gzip, deflate, br","accept":"*/*"},"body":{},"bindings":{"topic":"$SYS/brokers/emqx@127.0.0.1/version"}}}
```

以下の表は、ダッシュボードまたはREST API操作で生成されるAudit Logエントリに含まれる可能性のあるフィールドを示します。

| フィールド名           | 型       | 説明                                                                                      |
| ---------------------- | -------- | ----------------------------------------------------------------------------------------- |
| time                   | Integer  | ログ記録のタイムスタンプ（マイクロ秒単位）                                               |
| level                  | String   | ログレベル                                                                                |
| source_ip              | String   | 操作の送信元IPアドレス                                                                   |
| operation_type         | String   | 操作の機能モジュール。REST APIのタグに対応                                               |
| operation_result       | String   | 操作結果。`success`は成功、`failure`は失敗を示す                                        |
| http_status_code       | Integer  | HTTPレスポンスステータスコード                                                            |
| http_method            | String   | HTTPリクエストメソッド                                                                    |
| duration_ms            | Integer  | 操作実行時間（ミリ秒単位）                                                               |
| auth_type              | String   | 認証タイプ。認証に使用された方法や仕組みを示し、ダッシュボードは`jwt_token`、REST APIは`api_key`で固定 |
| from                   | String   | リクエストの発信元。`dashboard`、`rest_api`はそれぞれダッシュボード、REST APIを示す。`cli`、`erlang_console`はCLIまたはErlang Shellの操作を示し、このログ構造は該当しない。 |
| source                 | String   | 操作を行ったダッシュボードのユーザー名またはAPIキー名                                   |
| node                   | String   | 操作が実行されたノード名（ノードまたはサーバー名）                                       |
| operation_id           | String   | リクエストのREST APIパス。詳細は[REST API](../api.md)を参照                              |
| http_request           | Object   | HTTPリクエストの詳細                                                                      |
| http_request.method    | String   | HTTPリクエストメソッド。`post`、`put`、`delete`が可能                                   |
| http_request.bindings  | Object   | `operation_id`内のプレースホルダーに対応するパスパラメータの値                           |
| http_request.headers   | Object   | HTTPリクエストヘッダー。機密と判断されたキーの値はマスクされる                           |
| http_request.body      | Object   | HTTPリクエストボディ。機密と判断されたキーの値はマスクされる                             |
| http_request.query_string | Object | 任意。URLクエリパラメータの解析結果。クエリパラメータがない場合は省略。機密と判断されたキーの値はマスクされる |
| http_request.namespace | String   | 任意。操作対象の解決済みネームスペース。グローバルネームスペースは`global`となる        |

#### ネームスペースとクエリパラメータ

EMQX 6.3.0以降、Audit Logにはデータバックアップリクエストの空でないクエリパラメータが`http_request.query_string`に含まれます。データバックアップ操作では、`http_request.namespace`に解決済みの対象ネームスペースが記録され、リクエストに`namespace`クエリパラメータが含まれているかは問われません。

クエリパラメータの記録は、監査対象のすべてのダッシュボードおよびREST APIリクエストに適用されます。対象ネームスペースを解決する操作は、リクエストに`ns`または`namespace`クエリパラメータが含まれているかに関わらず、`http_request.namespace`に記録されます。以下はグローバル管理者が明示的に`ns2`を対象とした例です。

```json
{
  "http_request": {
    "method": "put",
    "bindings": {"name": "test"},
    "query_string": {"ns": "ns2"},
    "namespace": "ns2"
  }
}
```

ネームスペース管理者が自分のネームスペース内のリソースをクエリパラメータなしで対象とした場合、`http_request.query_string`は省略されますが、解決済みネームスペースは`http_request.namespace`に含まれます。

認証、認可、コネクター、ブリッジ、ルール、トレース、データバックアップ、A2Aレジストリ、トピックメトリクスに関わるネームスペース付き操作では対象ネームスペースが記録されます。対象ネームスペースを解決しない他のエンドポイントは`http_request.namespace`を省略します。

### CLIまたはErlangコンソールからの操作記録

すべてのCLIコマンドはAudit Logに記録されます。読み取り専用コマンド（例：`emqx ctl status`）も含まれます。唯一の例外は、トップレベルの使用法リスト表示です。`emqx ctl`をコマンドなし、または認識されないコマンドで実行すると、利用可能なコマンド一覧が表示され、記録されません。無効な引数を受け取り自身の使用法メッセージを表示するコマンド（例：`emqx ctl status bad-arg`）は、そのコマンドの呼び出しとして記録されます。

CLIまたはErlangコンソールの操作を記録するAudit Logには、実行されたコマンド、呼び出しパラメータなどの情報が含まれます。ログメッセージのフォーマット例は以下の通りです。

```bash
{"time":1695866030977555,"level":"info","msg":"from_cli","from": "cli","node":"emqx@127.0.0.1","duration_ms":0,"cmd":"retainer","args":["clean", "t/1"]}
```

以下の表は上記ログメッセージに含まれるフィールドを示します。

| フィールド名  | 型       | 説明                                                                                   |
| ------------ | -------- | -------------------------------------------------------------------------------------- |
| time         | Integer  | ログ記録のタイムスタンプ（マイクロ秒単位）                                            |
| level        | String   | ログレベル                                                                             |
| msg          | String   | 操作の説明                                                                           |
| from         | String   | リクエストの発信元。`cli`、`erlang_console`はそれぞれCLI、Erlang Shellを示す。`dashboard`、`rest_api`の場合は該当しないログ構造。 |
| node         | String   | 操作が実行されたノード名（ノードまたはサーバー名）                                    |
| duration_ms  | Integer  | 操作の実行時間（ミリ秒単位）                                                          |
| cmd          | String   | 実行された具体的なコマンド。対応するコマンドは[CLI](../cli.md)を参照してください。     |
| args         | Array    | コマンドに付随する追加パラメータ。複数パラメータは配列で区切られます。                |
