---
title: 仕様
---

<span id="specification"></span><span id="仕様"></span>

# MCP over MQTT トランスポートリファレンス

このリファレンスは、トピック権限の実装や、検出、初期化、RPC の通信の診断に使用できます。[2025-03-26 版として公開された MCP over MQTT トランスポートプロファイル](https://www.emqx.com/mqtt-for-ai/mcp-over-mqtt/specification/2025-03-26/basic/mqtt_transport.html)を説明し、関連する SDK の違いを示します。通信する双方は、[MCP 仕様](https://modelcontextprotocol.io/specification/2025-06-18)に従ってプロトコルのバージョンと機能をネゴシエートします。

EMQX Enterprise 6.3.4 は MQTT メッセージをルーティングします。トランスポートの規約があっても、すべての SDK やブローカーがオプションのメタデータ、RBAC、アプリケーションの復旧を自動的に実装するとは限りません。実装例は [SDK ガイド](./overview.md#choose-an-implementation-path)を参照してください。

<span id="terminology"></span><span id="用語"></span>

<span id="mqtt-client-id"></span><span id="mqttクライアントid"></span>

<span id="mcp-server"></span><span id="mcpサーバー"></span>

<span id="mcp-client"></span><span id="mcpクライアント"></span>

## 名前と識別子

| 名前 | 規則 |
| --- | --- |
| `server-name` | `devices/light` などの階層型サービス名です。`/` で階層を区切り、名前に `+` や `#` は使用できません。同等のインスタンスは名前を共有し、異なるサービスには別々の名前を使用します。 |
| `server-name-filter` | サービス名に一致する MQTT フィルターです。許可された箇所で `+` または `#` を使用できます。例：`devices/#` |
| `server-id` | サーバーインスタンスの一意の MQTT クライアント ID です。`/`、`+`、`#` は使用できません。 |
| `mcp-client-id` | クライアント接続の一意の MQTT クライアント ID です。`/`、`+`、`#` は使用できません。 |

公開されたプロファイルでは、初期化のたびに新しいクライアント ID を使用するよう定めています。一方、Python の MQTT 対応フォークのコミット `9088cc3a33b080e0afc7159a1728f921e0d68523` では、接続ごとにクライアント ID を保持し、サーバー名をキーにセッションを管理します。使用するバージョンに固定した SDK が対応する通信相手には、その SDK のライフサイクルに従ってください。プロファイルの記述から、接続中にクライアント ID を変更できると判断しないでください。同じクライアントとサーバーのトピックの組み合わせで複数のセッションを同時に使用することは避けてください。

<span id="mqtt-protocol-version"></span><span id="mqttプロトコルバージョン"></span>

<span id="session-expiry-interval"></span><span id="セッション有効期限"></span>

<span id="mqtt-connection-requirements"></span>

## MQTT 接続の要件

- **MQTT 5.0** を使用します。
- **Session Expiry Interval を 0** に設定します。セッションが失われた場合は、アプリケーション層で再接続し、再初期化します。
- 同時に使用する接続ごとに一意のクライアント ID を割り当てます。
- 接続前に遺言メッセージを設定します。サーバーは空のペイロードで保持されたプレゼンスを消去し、クライアントはクライアントのプレゼンストピックに `notifications/disconnected` を送信します。
- 双方向 RPC トピックをサブスクライブする場合は **No Local** を使用します。

プロファイルで求められる有効期限ゼロの設定は、すべての SDK に共通するデフォルト値ではありません。たとえば、ESP32 SDK のコミット `67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca` では Session Expiry Interval が **10 秒**に設定されています。SDK の接続設定を確認して使用するプロファイルに合わせ、選択した通信相手との切断時と再接続時のクリーンアップをテストしてください。[ESP32 統合ガイド](../sdks/mcp-sdk-esp32-c.md)を参照してください。

ブローカーがサービス名や検出フィルターを提案しない場合、サーバーとクライアントはそれぞれの機能に応じてデフォルト値を選択します。

<span id="user-property"></span>

## ユーザープロパティ

| パケット | プロパティ | プロファイルでの意味 |
| --- | --- | --- |
| CONNECT | `MCP-COMPONENT-TYPE` | 必須のロール文字列です。`mcp-client` または `mcp-server` を指定します。 |
| CONNECT | `MCP-META` | バージョン、実装、場所など、プロファイルで必須の JSON メタデータです。対応状況は SDK によって異なり、ここで使用する Python フォークではこのプロパティが設定されません。 |
| CONNACK | `MCP-SERVER-NAME` | ブローカーが提案できるサーバー名です。対応するサーバーが使用します。ブローカーが CONNECT を送信するのではなく、CONNACK のプロパティに含めます。 |
| CONNACK | `MCP-SERVER-NAME-FILTERS` | 対応するクライアント向けの検出フィルターの JSON 配列です。省略可能です。 |
| CONNACK | `MCP-RBAC` | `server_name` と `role_name` を含むオブジェクトの配列です。省略可能です。メタデータに基づく制御は別途実装する必要があります。 |
| PUBLISH | `MCP-COMPONENT-TYPE` | 必須。送信者のロールです。 |
| PUBLISH | `MCP-MQTT-CLIENT-ID` | 必須。送信者の MQTT クライアント ID です。 |

呼び出し元が指定したプロパティを認証の根拠として信頼しないでください。対応する実装を設定していない状態で、EMQX がオプションの CONNACK プロパティを送信したり、ツールの RBAC を適用したりすることを前提にしないでください。

<span id="message-topics"></span><span id="メッセージトピック"></span>

<span id="mqtt-topics-and-topic-filters"></span><span id="mqttトピックとトピックフィルター"></span>

<span id="topic-contract"></span>

## トピックの規則

表では、`C` は `mcp-client-id`、`S` は `server-id`、`N` は `server-name` を表します。これらの略記は実際の値に置き換えて使用し、トピックの階層にそのまま記述しないでください。

| トピック | 用途 |
| --- | --- |
| `$mcp-server/{S}/{N}` | 最初の `initialize` リクエストを含むサーバー制御。 |
| `$mcp-server/presence/{S}/{N}` | サーバーのオンライン状態を示す保持メタデータ、または削除用の空の保持メッセージ。 |
| `$mcp-server/capability/{S}/{N}` | サーバーの機能一覧の変更とリソースの更新。 |
| `$mcp-client/presence/{C}` | クライアントの切断通知。 |
| `$mcp-client/capability/{C}` | クライアントの機能一覧の変更。 |
| `$mcp-rpc/{C}/{S}/{N}` | 初期化開始後の双方向の JSON-RPC リクエスト、応答、通知。 |

<span id="mcp-server-subscriptions"></span><span id="mcpサーバーのサブスクリプション"></span>

<span id="mcp-server-publications"></span><span id="mcpサーバーのパブリッシュ"></span>

<span id="server-subscriptions-and-publications"></span>

### サーバーのサブスクリプションとパブリッシュ

| 方向 | トピックとオプション |
| --- | --- |
| サブスクライブ | 自身の制御トピック、初期化済みの各クライアントの機能トピックとプレゼンストピック、クライアントとサーバーの各組み合わせの RPC トピック（**No Local** を使用）。 |
| パブリッシュ | 自身のサーバー機能トピック、自身の保持プレゼンス用トピック、クライアントとサーバー間の RPC トピック。 |

サーバーの遺言メッセージには自身のプレゼンストピックと空のペイロードを使用し、**Will Retain を有効**にします。保持されない空のメッセージでは、現在のサブスクライバーに通知できますが、今後のサブスクライバー向けに保持されたプレゼンスメッセージは消去できません。

<span id="mcp-client-subscriptions"></span><span id="mcpクライアントのサブスクリプション"></span>

<span id="mcp-client-publications"></span><span id="mcpクライアントのパブリッシュ"></span>

### クライアントのサブスクリプションとパブリッシュ

| 方向 | トピックとオプション |
| --- | --- |
| 検出用のサブスクライブ | `$mcp-server/presence/+/{server-name-filter}` |
| インスタンス用のサブスクライブ | `$mcp-server/capability/{S}/{server-name-filter}` と `$mcp-rpc/{C}/{S}/{server-name-filter}`。RPC では **No Local** を使用します。可能な場合は選択した名前に限定します。 |
| パブリッシュ | 選択したサーバーの制御トピック、自身のクライアント機能トピックとプレゼンストピック、選択したクライアントとサーバー間の RPC トピック。 |

クライアントの遺言メッセージのペイロードは、[シャットダウン](#shutdown-and-session-cleanup)に示す切断通知です。

<span id="service-discovery"></span><span id="サービスディスカバリー"></span>

<span id="service-registration"></span><span id="サービス登録"></span>

## サービスの登録と検出

サーバーは準備が整うと、自身のプレゼンストピックに `notifications/server/online` を保持メッセージとしてパブリッシュします。検出用メタデータは小さく保ち、ツール、リソース、プロンプトの完全な一覧は初期化後に対応する MCP の一覧取得メソッドで取得します。

```json
{
  "jsonrpc": "2.0",
  "method": "notifications/server/online",
  "params": {
    "server_name": "devices/light",
    "description": "Read and change a light's state.",
    "meta": {}
  }
}
```

オプションの `meta.rbac.roles` エントリにはロールの `name`、`description`、`allowed_methods`、`allowed_tools`、`allowed_resources` を記述できます。これらのエントリが存在するだけでは操作は許可も拒否もされません。

たとえば、車両サービスは `meta` で次のロールを通知できます。

```json
{
  "rbac": {
    "roles": [
      {
        "name": "admin",
        "description": "Administrator role with full access",
        "allowed_methods": [
          "notifications/initialized",
          "ping",
          "tools/list",
          "tools/call",
          "resources/list",
          "resources/read",
          "resources/subscribe",
          "resources/unsubscribe"
        ],
        "allowed_tools": "all",
        "allowed_resources": "all"
      },
      {
        "name": "user",
        "description": "User role with limited access",
        "allowed_methods": [
          "notifications/initialized",
          "ping",
          "tools/list",
          "tools/call",
          "resources/list",
          "resources/read"
        ],
        "allowed_tools": [
          "get_vehicle_status",
          "get_vehicle_location"
        ],
        "allowed_resources": [
          "file:///vehicle/telemetry.data"
        ]
      }
    ]
  }
}
```

たとえば、`$mcp-server/presence/+/devices/light` をサブスクライブして照明を検出し、RPC 権限を `$mcp-rpc/{C}/{S}/devices/light` に限定します。

<span id="service-unregistration"></span><span id="サービス登録解除"></span>

前述の Python SDK リビジョンでは、トピックからサービス名を取得し、ペイロードの `server_name` を省略します。検出を行うクライアントは、オンラインの各インスタンスをサービス名ごとに記録し、空のプレゼンスペイロードを受け取ると該当インスタンスを削除します。同じサービスの他のインスタンスは引き続き利用できる場合があります。登録を解除するには、切断前に同じプレゼンストピックに空のペイロードを**保持メッセージ**としてパブリッシュします。予期しない切断にはサーバーの遺言メッセージで対応します。

<div style="max-width: 1251px; aspect-ratio: 1251 / 817; margin-inline: auto;">

```mermaid
sequenceDiagram
    participant MCP_Server as MCP Server
    participant MQTT_Broker as MQTT Broker
    participant MCP_Client as MCP Client

    MCP_Server ->> MQTT_Broker: Register Service<br/>Topic: $mcp-server/presence/{server-id}/{server-name}<br/>Retain: True
    Note right of MQTT_Broker: Store Retained Messages

    MCP_Client ->> MQTT_Broker: Subscribe Services<br/>Topic Filter: $mcp-server/presence/+/{server-name-filter}

    MQTT_Broker ->> MCP_Client: Description of Service<br/>Topic: $mcp-server/presence/{server-id}/{server-name}<br/>Payload: "notifications/server/online"
    Note left of MCP_Client: Record the server-id for a server-name.

    MCP_Server ->> MQTT_Broker: Unregister Service<br/>Topic: $mcp-server/presence/{server-id}/{server-name}<br/>Retain: True<br/>Payload: Empty
    Note right of MQTT_Broker: Clean Retained Messages

    MQTT_Broker ->> MCP_Client: Description of Service<br/>Topic: $mcp-server/presence/{server-id}/{server-name}<br/>Payload: Empty
    Note left of MCP_Client: Remove the server-id
```

</div>

<span id="initialization"></span><span id="初期化"></span>

## セッションの初期化

1. クライアントはインスタンスを選択し、その RPC トピックとサーバー機能トピックをサブスクライブします。RPC には No Local を設定し、サブスクリプションの成功を示す確認応答を待ちます。
2. クライアントは、JSON-RPC リクエスト ID、サポートするプロトコルのバージョン、クライアントの機能と実装情報を含む `initialize` をサーバーの制御トピックに送信します。
3. 応答する前に、サーバーはそのクライアントの RPC、機能、プレゼンスの各トピックをサブスクライブします。
4. サーバーは同じリクエスト ID、プロトコルのバージョン、自身の機能、サーバー情報を RPC トピックに返します。要求されたバージョンに対応している場合はそのバージョンを、対応していない場合はサポートする別のバージョンを返す必要があります。
5. クライアントが返されたバージョンに対応していない場合は切断します。対応している場合はサーバーの機能を確認し、RPC トピックに `notifications/initialized` を送信します。合意した機能のみを使用してください。

<div style="max-width: 767px; aspect-ratio: 767 / 657; margin-inline: auto;">

```mermaid
sequenceDiagram
  participant MCP_Client as MCP Client
  participant MCP_Server as MCP Server

  Note right of MCP_Client: Subscribe the<br/>server's RPC topic
  MCP_Client ->> MCP_Server: Initialize Request<br/>Topic: $mcp-server/{server-id}/{server-name}
  Note left of MCP_Server: Subscribe the<br/>client's RPC topic
  MCP_Server ->> MCP_Client: Initialize Response<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Client ->> MCP_Server: Initialized<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Client ->> MCP_Server: RPC Req/Resp/Notification<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Server ->> MCP_Client: RPC Req/Resp/Notification<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
```

</div>

たとえば、MCP `2025-06-18` に対応する通信相手同士では、次の初期リクエストを使用できます。インストール済みの双方の実装がサポートするプロトコルバージョンを使用してください。

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "method": "initialize",
  "params": {
    "protocolVersion": "2025-06-18",
    "capabilities": {},
    "clientInfo": {"name": "factory-client", "version": "1.0.0"}
  }
}
```

サーバーの応答例を示します。

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "result": {
    "protocolVersion": "2025-06-18",
    "capabilities": {
      "logging": {},
      "prompts": {
        "listChanged": true
      },
      "resources": {
        "subscribe": true,
        "listChanged": true
      },
      "tools": {
        "listChanged": true
      }
    },
    "serverInfo": {
      "name": "ExampleServer",
      "version": "1.0.0"
    }
  }
}
```

完了通知にはリクエスト ID がありません。

```json
{"jsonrpc":"2.0","method":"notifications/initialized"}
```

MQTT のパブリッシュが成功しても初期化応答を受け取ったことにはなりません。ツールの呼び出し前に JSON-RPC の結果とプロトコルのネゴシエーションを確認してください。バージョンのネゴシエーションと初期化中に許可されるメッセージについては、[MCP ライフサイクルの規則](https://modelcontextprotocol.io/specification/2025-06-18/basic/lifecycle)に従ってください。

<span id="capability-list-changed"></span><span id="機能リスト変更"></span>

## 機能とリソースの更新

サーバー側の変更には `$mcp-server/capability/{S}/{N}`、クライアント側の変更には `$mcp-client/capability/{C}` を使用します。`notifications/tools/list_changed`、`notifications/prompts/list_changed`、`notifications/resources/list_changed`、`notifications/roots/list_changed` のいずれかを受け取ったら、RPC で対応するキャッシュ済みの一覧を更新してください。

<div style="max-width: 767px; aspect-ratio: 767 / 667; margin-inline: auto;">

```mermaid

sequenceDiagram
    participant MCP_Client as MCP Client
    participant MCP_Server as MCP Server

    Note right of MCP_Client: Client subscribes the server's<br/>capability change topic
    MCP_Client ->> MCP_Server: Initialize

    Note left of MCP_Server: Server subscribes the client's<br/>capability change topic
    MCP_Server ->> MCP_Client: Initialize Response
    MCP_Client ->> MCP_Server: Initialized

    MCP_Server -->> MCP_Client: Capability List Changed<br/>Topic: $mcp-server/capability/{server-id}/{server-name}

    MCP_Client ->> MCP_Server: List Capability<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}

    MCP_Server -->> MCP_Client: List Capability Response<br/>$mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
```

</div>

<span id="resource-update"></span><span id="リソース更新"></span>

リソースをサブスクライブするには、まず双方の対応をネゴシエートし、必要な URI に対して MCP の `resources/subscribe` を使用します。機能トピックの MQTT サブスクリプションで可能になるのは通知の受信のみで、別途 MCP のリソースサブスクリプション要求が必要です。`notifications/resources/updated` 通知には URI が含まれ、クライアントは `resources/read` で現在の値を取得します。不要になったサブスクリプションは `resources/unsubscribe` で停止します。

<div style="max-width: 767px; aspect-ratio: 767 / 869; margin-inline: auto;">

```mermaid

sequenceDiagram
    participant MCP_Client as MCP Client
    participant MCP_Server as MCP Server

    MCP_Client ->> MCP_Server: Initialize
    MCP_Server ->> MCP_Client: Initialize Response
    Note right of MCP_Client: Client subscribes the server's<br/>resource update topic
    MCP_Client ->> MCP_Server: Initialized

    MCP_Client ->> MCP_Server: List Resources<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}

    MCP_Server -->> MCP_Client: List Resources Response<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URIs: [{resource-uri}, {resource-uri}, ...]

    MCP_Client ->> MCP_Server: resources/subscribe ({resource-uri})
    MCP_Server -->> MCP_Client: Resource Updated<br/>Topic: $mcp-server/capability/{server-id}/{server-name}<br/>URI: {resource-uri}

    MCP_Client ->> MCP_Server: Read Resource<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: {resource-uri}

    MCP_Server -->> MCP_Client: Read Resource Response<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: {resource-uri}
```

</div>

<span id="shutdown"></span><span id="シャットダウン"></span>

<span id="server-disconnect"></span><span id="サーバー切断"></span>

<span id="client-disconnect"></span><span id="クライアント切断"></span>

<span id="shutdown-and-session-cleanup"></span>

## シャットダウンとセッションのクリーンアップ

```json
{"jsonrpc":"2.0","method":"notifications/disconnected"}
```

| イベント | 必要なクリーンアップ |
| --- | --- |
| サーバー接続の終了 | 正常切断の前に保持されたプレゼンスを消去します。障害に備えて空の保持遺言メッセージを設定します。クライアントはそのインスタンスとセッションを破棄します。 |
| サーバーが 1 つの MCP 通信関係のみを終了 | 対応する RPC トピックに切断通知を送信し、そのクライアントの機能、プレゼンス、RPC の各トピックのサブスクリプションを解除します。 |
| クライアント接続の終了 | 正常切断の前にクライアントのプレゼンストピックに切断通知をパブリッシュします。障害に備えて同じ通知を遺言メッセージに設定します。サーバーはそのクライアントのサブスクリプションとセッションを削除します。 |
| クライアントが 1 つの MCP 通信関係のみを終了 | その通信関係の RPC トピックに切断通知を送信してから、対応するサーバー機能トピックと RPC トピックのサブスクリプションを解除します。 |

サーバーが利用できなくなると、クライアントはキャッシュから該当インスタンスを削除し、その通信関係の機能トピックと RPC トピックのサブスクリプションを解除します。アプリケーションを継続する必要があれば、許可された別のインスタンスで初期化し直します。タイムアウト後に副作用のあるツール呼び出しを確認せずに再実行しないでください。

<span id="health-checks"></span><span id="ヘルスチェック"></span>

<span id="timeouts"></span><span id="タイムアウト"></span>

## ヘルスチェックとタイムアウト

MQTT のキープアライブは接続を確認します。MCP の `ping` はアプリケーションの応答を確認します。リソースを無期限に占有しないように、すべてのリクエストにタイムアウトを設定します。

クライアントの `ping` に対してサーバーがタイムアウトまでに応答しない場合、トランスポートプロファイルに従い、クライアントは `notifications/disconnected` を `$mcp-client/presence/{C}` に送信してから MQTT 接続を切断する必要があります。これにより、その接続を共有するすべての MCP セッションが終了します。再接続後、引き続き必要なセッションをそれぞれ初期化してください。

次の表にトランスポートプロファイルが推奨するタイムアウトを示します。実際のタイムアウトは SDK とアプリケーションの設定によって異なります。

| タイムアウト | リクエスト |
| --- | --- |
| 10 秒 | `ping` |
| 30 秒 | `initialize`、`roots/list`、`resources/list`、`resources/read`、`resources/templates/list`、`resources/subscribe`、`tools/list`、`prompts/list`、`prompts/get`、`logging/setLevel` |
| 60 秒 | `tools/call`、`sampling/createMessage`、`completion/complete` |

進捗通知は通知なので応答タイムアウトはありませんが、元のリクエストにはタスク全体の期限を設けてください。[MCP の ping の動作](https://modelcontextprotocol.io/specification/2025-06-18/basic/utilities/ping)と SDK のタイムアウト設定に基づいて、応答のない通信関係を終了するタイミングを判断します。

<span id="error-handling"></span><span id="エラーハンドリング"></span>

## プロトコルエラーの診断

| 症状 | 確認事項 |
| --- | --- |
| サービスを検出できない | プレゼンストピック、保持フラグ、サービス名フィルター、MQTT 権限、サーバーの準備状況を確認します。 |
| 初期化がタイムアウトする | 送信前にサブスクリプションの確認応答を受信したか、制御トピックと RPC トピックが双方で一致するか、必須の送信者プロパティがあるか、JSON-RPC ID が保持されているかを確認します。 |
| 自身のパブリッシュがリクエストとして返ってくる | RPC サブスクリプションの No Local を確認します。 |
| プロトコルまたは機能がサポートされていない | クライアントが返されたバージョンに対応し、双方が必要な機能に合意したかを確認します。 |
| シャットダウン後も古いサービスが残る | 空のプレゼンスメッセージまたは遺言メッセージが保持され、登録時とまったく同じトピックを使用したかを確認します。 |
| デバイスの動作後にツールがタイムアウトする | 再試行前にアプリケーションの状態または冪等性の記録を確認します。トランスポートでの配信だけでは、実行が厳密に 1 回であったことは証明できません。 |

たとえば、サポートされていないプロトコルバージョンに対して、クライアントが次のエラーを受け取る場合があります。

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "error": {
    "code": -32602,
    "message": "Unsupported protocol version",
    "data": {
      "supported": ["2025-03-26"],
      "requested": "1.0.0"
    }
  }
}
```

調査時には、MQTT クライアントとサーバーの ID、サービス名、RPC トピック、合意したプロトコルバージョン、リクエスト ID、タイムスタンプを記録します。認証情報と機密性の高いツール引数はマスクしてください。
