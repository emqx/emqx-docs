---
title: 仕様
---

<span id="specification"></span>

# MCP over MQTT トランスポートリファレンス

このリファレンスは、トピック権限の実装やディスカバリー、初期化、RPCトラフィックの診断に使用します。これは[2025-03-26に公開されたMCP over MQTTトランスポートプロファイル](https://www.emqx.com/mqtt-for-ai/mcp-over-mqtt/specification/2025-03-26/basic/mqtt_transport.html)を説明し、関連するSDKの違いを示します。ピアは依然として[MCP仕様](https://modelcontextprotocol.io/specification/2025-06-18)に記載された通り、プロトコルバージョンと機能をネゴシエートします。

EMQX EnterpriseはMQTTメッセージをルーティングします。トランスポートの規約は、すべてのSDKやブローカーがオプションのメタデータ、RBAC、またはアプリケーションのリカバリーを自動的に実装することを保証するものではありません。実装例については[SDKガイド](./overview.md#choose-an-implementation-path)を参照してください。

<span id="terminology"></span>

<span id="mqtt-client-id"></span>

<span id="mcp-server"></span>

<span id="mcp-client"></span>

## 名前と識別子

| 名前 | 定義 |
| --- | --- |
| `server-name` | `devices/light` のような階層的なサービス名。`/`はレベルの区切り、`+`や`#`は名前文字として無効です。同じサービス名を共有するインスタンスは同等とみなされ、異なるサービスは異なる名前を使うべきです。 |
| `server-name-filter` | サービス名にマッチするMQTTフィルター。許可された場所に`+`または`#`を使用可能。例：`devices/#`。 |
| `server-id` | サーバーインスタンスの一意なMQTTクライアントID。`/`、`+`、`#`は含められません。 |
| `mcp-client-id` | クライアント接続の一意なMQTTクライアントID。`/`、`+`、`#`は含められません。 |

公開されたプロファイルは初期化ごとに新しいクライアントIDを使うことを推奨しています。コミット`9088cc3a33b080e0afc7159a1728f921e0d68523`のPython MQTTフォークは、代わりに接続レベルのクライアントIDとサーバー名でキー付けされたセッションを維持しています。ピン留めされたSDKのライフサイクルをサポート対象のピアに合わせて使用し、プロファイルの文言が接続済みクライアントのIDをその場で変更できる意味だと仮定しないでください。同じクライアント／サーバートピックの組み合わせで同時セッションを避けてください。

<span id="mqtt-protocol-version"></span>

<span id="session-expiry-interval"></span>

## MQTT接続要件

- MQTT 5.0を使用してください。
- セッション有効期限（Session Expiry Interval）を`0`に設定してください。セッションが失われた場合はアプリケーション層で再接続および再初期化を行います。
- 同時接続ごとに一意のクライアントIDを付与してください。
- 接続前にWillを設定してください。サーバーは空のペイロードで保持されたプレゼンスをクリアし、クライアントは`notifications/disconnected`をクライアントプレゼンスに送信します。
- 双方向RPCトピックのサブスクライブ時はNo Localを使用してください。

プロファイルのゼロ有効期限要件はすべてのSDKのデフォルトではありません。例えばコミット`67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca`のESP32 SDKはSession Expiry Intervalを10秒に設定しています。SDKの接続設定を意図したプロファイルに合わせて見直し、選択したピアとの切断／再接続時のクリーンアップをテストしてください。[ESP32統合ガイド](../sdks/mcp-sdk-esp32-c.md)も参照してください。

ブローカーがサービス名やディスカバリーフィルターを提案しない場合は、サーバーとクライアントがそれぞれの役割に基づいてデフォルトを選択してください。

<span id="user-property"></span>

## ユーザープロパティ

| パケット | プロパティ | プロファイルの意味 |
| --- | --- | --- |
| CONNECT | `MCP-COMPONENT-TYPE` | 必須の役割文字列：`mcp-client` または `mcp-server`。 |
| CONNECT | `MCP-META` | バージョン、実装、場所などプロファイルで要求されるJSONメタデータ。SDKによって対応が異なり、ピン留めされたPythonフォークはこのプロパティを設定しません。 |
| CONNACK | `MCP-SERVER-NAME` | オプションのブローカー提案サーバー名。対応するサーバーが使用します。これはCONNACKプロパティであり、ブローカー発のCONNECTではありません。 |
| CONNACK | `MCP-SERVER-NAME-FILTERS` | 対応クライアント向けのオプションJSON配列のディスカバリーフィルター。 |
| CONNACK | `MCP-RBAC` | `server_name` と `role_name` を含むオブジェクトのオプション配列。メタデータは別途実装された認可が必要です。 |
| PUBLISH | `MCP-COMPONENT-TYPE` | 必須。送信者の役割。 |
| PUBLISH | `MCP-MQTT-CLIENT-ID` | 必須。送信者のMQTTクライアントID。 |

呼び出し元が提供するプロパティを認証として信用しないでください。EMQXがオプションのCONNACKプロパティを発行したり、設定された実装なしにツールのRBACを強制したりするとは限りません。

<span id="message-topics"></span>

<span id="mqtt-topics-and-topic-filters"></span>

## トピック契約

表中の`C`は`mcp-client-id`、`S`は`server-id`、`N`は`server-name`を表します。これらの略称は文字通りのトピックレベルではなく実際の値を指します。

| トピック | 用途 |
| --- | --- |
| `$mcp-server/{S}/{N}` | サーバー制御、初期の`initialize`リクエストを含む。 |
| `$mcp-server/presence/{S}/{N}` | 保持されたサーバーオンラインメタデータ、または空の保持削除。 |
| `$mcp-server/capability/{S}/{N}` | サーバーの機能リスト変更およびリソース更新。 |
| `$mcp-client/presence/{C}` | クライアント切断通知。 |
| `$mcp-client/capability/{C}` | クライアントの機能リスト変更。 |
| `$mcp-rpc/{C}/{S}/{N}` | 初期化開始後の双方向JSON-RPCリクエスト、レスポンス、通知。 |

<span id="mcp-server-subscriptions"></span>

<span id="mcp-server-publications"></span>

### サーバーのサブスクライブとパブリッシュ

| 方向 | トピックとオプション |
| --- | --- |
| サブスクライブ | 自身の制御トピック、初期化済みクライアントの機能およびプレゼンストピック、各クライアント／サーバーRPCトピック（No Local付き）。 |
| パブリッシュ | 自身のサーバー機能トピック、自身の保持されたプレゼンストピック、クライアント／サーバーRPCトピック。 |

サーバーのWillは空ペイロードで保持されたプレゼンストピックを使用します。保持されていない空メッセージは現在のサブスクライバーに通知できますが、将来のサブスクライバーのための保持されたプレゼンスメッセージはクリアしません。

<span id="mcp-client-subscriptions"></span>

<span id="mcp-client-publications"></span>

### クライアントのサブスクライブとパブリッシュ

| 方向 | トピックとオプション |
| --- | --- |
| ディスカバリー用サブスクライブ | `$mcp-server/presence/+/{server-name-filter}`。 |
| インスタンス用サブスクライブ | `$mcp-server/capability/{S}/{server-name-filter}` と `$mcp-rpc/{C}/{S}/{server-name-filter}`。RPCはNo Localを使用。可能な限り選択した名前に絞る。 |
| パブリッシュ | 選択したサーバー制御トピック、自身のクライアント機能およびプレゼンストピック、選択したクライアント／サーバーRPCトピック。 |

クライアントのWillペイロードは[シャットダウン](#shutdown-and-session-cleanup)に示す切断通知です。

<span id="service-discovery"></span>

<span id="service-registration"></span>

## サービスの登録とディスカバリー

準備ができたら、サーバーは保持された`notifications/server/online`メッセージをプレゼンストピックにパブリッシュします。ディスカバリーメタデータは小さく保ち、初期化後に対応するMCPリストメソッドで完全なツール、リソース、プロンプトを取得してください。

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

オプションの`meta.rbac.roles`エントリは、役割の`name`、`description`、`allowed_methods`、`allowed_tools`、`allowed_resources`を記述できます。これらの存在自体は操作の許可や拒否を意味しません。

例えば、車両サービスは`meta`に以下のような役割を広告できます。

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

例えば、`$mcp-server/presence/+/devices/light`をサブスクライブしてライトをディスカバリーし、RPC権限を`$mcp-rpc/{C}/{S}/devices/light`に制限します。

<span id="service-unregistration"></span>

上記Python SDKのリビジョンはトピックからサービス名を導出し、ペイロードから`server_name`を省略します。ディスカバリークライアントはサービス名ごとにオンラインインスタンスを記録し、空のプレゼンスペイロードでそのインスタンスを削除します。同じサービスの他のインスタンスは利用可能なままです。登録解除には、切断前に同じプレゼンストピックに空の保持ペイロードをパブリッシュしてください。サーバーのWillは予期しない切断をカバーします。

<div style="max-width: 1251px; aspect-ratio: 1251 / 817; margin-inline: auto;">

```mermaid
sequenceDiagram
    participant MCP_Server as MCP サーバー
    participant MQTT_Broker as MQTT ブローカー
    participant MCP_Client as MCP クライアント

    MCP_Server ->> MQTT_Broker: サービス登録<br/>トピック: $mcp-server/presence/{server-id}/{server-name}<br/>保持: True
    Note right of MQTT_Broker: 保持メッセージを保存

    MCP_Client ->> MQTT_Broker: サービスサブスクライブ<br/>トピックフィルター: $mcp-server/presence/+/{server-name-filter}

    MQTT_Broker ->> MCP_Client: サービス説明<br/>トピック: $mcp-server/presence/{server-id}/{server-name}<br/>ペイロード: "notifications/server/online"
    Note left of MCP_Client: server-nameごとにserver-idを記録

    MCP_Server ->> MQTT_Broker: サービス登録解除<br/>トピック: $mcp-server/presence/{server-id}/{server-name}<br/>保持: True<br/>ペイロード: 空
    Note right of MQTT_Broker: 保持メッセージを削除

    MQTT_Broker ->> MCP_Client: サービス説明<br/>トピック: $mcp-server/presence/{server-id}/{server-name}<br/>ペイロード: 空
    Note left of MCP_Client: server-idを削除
```

</div>

<span id="initialization"></span>

## セッションの初期化

1. クライアントはインスタンスを選択し、そのRPCおよびサーバー機能トピックをサブスクライブします。RPCにはNo Localを設定し、サブスクライブ成功の確認を待ちます。
2. クライアントはサーバー制御トピックに`initialize`をJSON-RPCリクエストID、サポートするプロトコルバージョン、クライアント機能、クライアント実装情報と共に送信します。
3. サーバーは応答前にそのクライアントのRPC、機能、プレゼンストピックをサブスクライブします。
4. サーバーは同じリクエストIDでRPCトピックに応答し、プロトコルバージョン、機能、サーバー情報を返します。要求されたバージョンをサポートしていればそれを返し、そうでなければサポートする別のバージョンを返します。
5. クライアントが返されたバージョンをサポートしない場合は切断します。そうでなければサーバー機能を確認し、RPCトピックに`notifications/initialized`を送信します。ネゴシエートされた機能のみを使用してください。

<div style="max-width: 767px; aspect-ratio: 767 / 657; margin-inline: auto;">

```mermaid
sequenceDiagram
  participant MCP_Client as MCP クライアント
  participant MCP_Server as MCP サーバー

  Note right of MCP_Client: サーバーのRPCトピックをサブスクライブ
  MCP_Client ->> MCP_Server: 初期化リクエスト<br/>トピック: $mcp-server/{server-id}/{server-name}
  Note left of MCP_Server: クライアントのRPCトピックをサブスクライブ
  MCP_Server ->> MCP_Client: 初期化レスポンス<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Client ->> MCP_Server: 初期化完了通知<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Client ->> MCP_Server: RPCリクエスト/レスポンス/通知<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Server ->> MCP_Client: RPCリクエスト/レスポンス/通知<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
```

</div>

例えば、MCP `2025-06-18`をサポートするピアはこの初期リクエストを交換できます。両方のピアがサポートするプロトコルバージョンを使用してください。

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

サーバーの応答例：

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

完了通知にはリクエストIDはありません。

```json
{"jsonrpc":"2.0","method":"notifications/initialized"}
```

MQTTのパブリッシュ成功は初期化応答ではありません。JSON-RPCの結果とプロトコルネゴシエーションを確認してからツールを呼び出してください。バージョンネゴシエーションと初期化時メッセージの許可については[MCPライフサイクルルール](https://modelcontextprotocol.io/specification/2025-06-18/basic/lifecycle)に従ってください。

<span id="capability-list-changed"></span>

## 機能およびリソースの更新

サーバーの変更は`$mcp-server/capability/{S}/{N}`を使用し、クライアントの変更は`$mcp-client/capability/{C}`を使用します。`notifications/tools/list_changed`、`notifications/prompts/list_changed`、`notifications/resources/list_changed`、`notifications/roots/list_changed`を受信したら、対応するキャッシュリストをRPCで更新してください。

<div style="max-width: 767px; aspect-ratio: 767 / 667; margin-inline: auto;">

```mermaid

sequenceDiagram
    participant MCP_Client as MCP クライアント
    participant MCP_Server as MCP サーバー

    Note right of MCP_Client: クライアントはサーバーの<br/>機能変更トピックをサブスクライブ
    MCP_Client ->> MCP_Server: 初期化

    Note left of MCP_Server: サーバーはクライアントの<br/>機能変更トピックをサブスクライブ
    MCP_Server ->> MCP_Client: 初期化レスポンス
    MCP_Client ->> MCP_Server: 初期化完了

    MCP_Server -->> MCP_Client: 機能リスト変更通知<br/>トピック: $mcp-server/capability/{server-id}/{server-name}

    MCP_Client ->> MCP_Server: 機能リスト要求<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}

    MCP_Server -->> MCP_Client: 機能リスト応答<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
```

</div>

<span id="resource-update"></span>

リソースのサブスクライブは、まずサポートをネゴシエートし、その後必要なURIについてMCPの`resources/subscribe`を使用します。MQTTの機能トピックのサブスクライブは通知を受け取るためだけで、MCPのリソースサブスクライブ要求に代わるものではありません。`notifications/resources/updated`通知はURIを含み、クライアントは`resources/read`で現在の値を取得します。不要になったら`resources/unsubscribe`でサブスクライブを停止してください。

<div style="max-width: 767px; aspect-ratio: 767 / 869; margin-inline: auto;">

```mermaid

sequenceDiagram
    participant MCP_Client as MCP クライアント
    participant MCP_Server as MCP サーバー

    MCP_Client ->> MCP_Server: 初期化
    MCP_Server ->> MCP_Client: 初期化レスポンス
    Note right of MCP_Client: クライアントはサーバーの<br/>リソース更新トピックをサブスクライブ
    MCP_Client ->> MCP_Server: 初期化完了

    MCP_Client ->> MCP_Server: リソースリスト要求<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}

    MCP_Server -->> MCP_Client: リソースリスト応答<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: [{resource-uri}, {resource-uri}, ...]

    MCP_Client ->> MCP_Server: resources/subscribe ({resource-uri})
    MCP_Server -->> MCP_Client: リソース更新通知<br/>トピック: $mcp-server/capability/{server-id}/{server-name}<br/>URI: {resource-uri}

    MCP_Client ->> MCP_Server: リソース読み取り要求<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: {resource-uri}

    MCP_Server -->> MCP_Client: リソース読み取り応答<br/>トピック: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: {resource-uri}
```

</div>

<span id="shutdown"></span>

<span id="server-disconnect"></span>

<span id="client-disconnect"></span>

## シャットダウンとセッションクリーンアップ

```json
{"jsonrpc":"2.0","method":"notifications/disconnected"}
```

| イベント | 必須クリーンアップ |
| --- | --- |
| サーバー接続が閉じる | 正常切断前に保持されたプレゼンスをクリアし、障害時は空の保持されたWillを設定。クライアントはそのインスタンスとセッションを破棄。 |
| サーバーが単一のMCP関係を終了 | RPCトピックに切断通知を送信し、そのクライアントの機能、プレゼンス、RPCトピックのサブスクライブを解除。 |
| クライアント接続が閉じる | 正常切断前にクライアントプレゼンスに切断通知をパブリッシュし、障害時は同じ通知をWillに設定。サーバーはそのクライアントのサブスクライブ／セッションを削除。 |
| クライアントが単一のMCP関係を終了 | その関係のRPCトピックに切断通知を送信し、サーバーの機能およびRPCトピックのサブスクライブを解除。 |

サーバーが消えた後、クライアントはキャッシュからインスタンスを削除し、その関係の機能およびRPCトピックのサブスクライブを解除します。アプリケーションが継続する必要がある場合は別の許可されたインスタンスで再初期化してください。タイムアウト後に副作用のあるツール呼び出しを無条件にリプレイしないでください。

<span id="health-checks"></span>

<span id="timeouts"></span>

## ヘルスチェックとタイムアウト

MQTTのキープアライブは接続をチェックします。MCPの`ping`はアプリケーションの応答をチェックします。リソースを無期限に保持しないよう、すべてのリクエストにタイムアウトを設定してください。

サーバーがクライアントの`ping`にタイムアウト前に応答しない場合、トランスポートプロファイルはクライアントに`notifications/disconnected`を`$mcp-client/presence/{C}`に送信し、その後MQTTから切断することを要求します。これにより、その接続を共有するすべてのMCPセッションが終了します。再接続後、必要なセッションを再初期化してください。

以下の表はトランスポートプロファイルが推奨するタイムアウトです。実際のタイムアウトはSDKやアプリケーション設定に依存します。

| タイムアウト | 対象リクエスト |
| --- | --- |
| 10秒 | `ping` |
| 30秒 | `initialize`、`roots/list`、`resources/list`、`resources/read`、`resources/templates/list`、`resources/subscribe`、`tools/list`、`prompts/list`、`prompts/get`、`logging/setLevel` |
| 60秒 | `tools/call`、`sampling/createMessage`、`completion/complete` |

進捗通知は通知であり応答タイムアウトがないため、基になるリクエストの全体的なタスク期限を保持してください。[MCP pingの挙動](https://modelcontextprotocol.io/specification/2025-06-18/basic/utilities/ping)とSDKのタイムアウト設定を用いて、応答しない関係をいつ終了するか判断してください。

<span id="error-handling"></span>

## プロトコルエラーの診断

| 症状 | チェック項目 |
| --- | --- |
| サービスが発見されない | プレゼンストピック、保持フラグ、サービス名フィルター、MQTT権限、サーバーの準備状態。 |
| 初期化タイムアウト | 送信前にサブスクライブが承認されているか、制御／RPCトピックが一致しているか、必須の送信者プロパティがあるか、JSON-RPC IDが保持されているか。 |
| 自身のパブリッシュがリクエストとして戻る | RPCサブスクライブにNo Localが設定されているか。 |
| サポートされていないプロトコルまたは機能 | クライアントが返されたバージョンをサポートしているか、ピアが必要な機能をネゴシエートしたか。 |
| シャットダウン後に古いサービスが残る | 空のプレゼンスパブリッシュ／Willが保持され、正確な登録トピックを使用しているか。 |
| デバイス操作後のツールタイムアウト | アプリケーション状態や冪等性レコードを確認し、再試行前にチェック。トランスポートの配信は正確に一度の実行を保証しません。 |

例えば、クライアントがサポートされていないプロトコルバージョンでこのエラーを受け取ることがあります。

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

調査時にはMQTTクライアントおよびサーバーID、サービス名、RPCトピック、ネゴシエートされたプロトコルバージョン、リクエストID、タイムスタンプを記録してください。認証情報や機密ツール引数はマスクしてください。
