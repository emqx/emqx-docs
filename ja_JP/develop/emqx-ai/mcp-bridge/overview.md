---
title: MCP ブリッジプラグイン
---

<span id="mcp-bridge-plugin"></span><span id="mcp-ブリッジプラグイン"></span>

# MCP ブリッジプラグインの仕組み

MCP ブリッジを使うと、HTTP MCP クライアントから MQTT 接続デバイスのツールを呼び出せます。プラグインは EMQX 内で動作し、Streamable HTTP と従来の SSE のエンドポイントを公開します。通常の MQTT デバイスや外部サービスを呼び出す Erlang 製のカスタムツールも公開できます。

::: warning EMQX 6.3.4 との互換性
MCP ブリッジ 1.0.15 は EMQX Enterprise 6.3.4 にインストールできますが、起動に失敗します。ツールレジストリが呼び出す `emqx_retainer_dispatcher:dispatch/2` が、このバージョンのブローカーではエクスポートされなくなったためです。[Python SDK](../sdks/mcp-sdk-python.md) を使って MQTT 経由で直接接続してください。HTTP を使う場合は、まず使用するブローカーでプラグインが起動することを確認してください。以下の設定とツール名は、互換性のあるブローカーで 1.0.15 を使用する場合のものです。
:::

[MCP ブリッジプラグイン](https://github.com/emqx/emqx_mcp_bridge/releases/tag/1.0.15) は EMQX とは別にリリースされます。

<span id="how-mcp-bridge-plugin-works"></span>

## リクエストの経路

<div style="max-width: 738px; aspect-ratio: 738 / 303; margin-inline: auto;">

```mermaid
graph LR
    subgraph "EMQX"
        MB[MCP Bridge Plugin]
    end
    subgraph "AI Agents"
        M1[LLM / MCP Client]
        M1 --> |MCP-HTTP| MB
    end
    subgraph "Devices"
        D1[Device 1]
        D2[Device 2]
        D3[Device 3]
        MB --> |MQTT| D1
        MB --> |MQTT| D2
        MB --> |MQTT| D3
    end
```

</div>

たとえば、ホームアシスタントは 1 つの HTTP 接続で複数の照明を制御できます。ブリッジは HTTP MCP セッションを受け入れ、選択されたツールの一覧を返し、各呼び出しを対象の MQTT サーバーまたはカスタム実装に転送します。ブリッジはブローカー内で動作する信頼されたアプリケーションコンポーネントです。HTTP のアクセスポリシーは、通常の MQTT クライアントの権限とは別に検討する必要があります。

<span id="access-devices-using-mcp-over-mqtt"></span><span id="mcp-over-mqtt-を使ったデバイスアクセス"></span>

## デバイスのツールの検出と集約

デバイスは [MCP over MQTT SDK](../mcp-over-mqtt/overview.md#choose-an-implementation-path) を使ってサーバーのプレゼンスをパブリッシュします。ブリッジはオンライン通知を受け取ると、サーバーとの初期化処理を行い、`tools/list` をリクエストします。

MCP サーバー名（`server-name`）が**ツールタイプ**になります。1.0.15 では、公開される名前の形式は `ToolType|--|ServerVersion|--|ToolName` です。たとえば、バージョン `1.0.0` の `devices/light` というサーバーは、`turn_on` を `devices/light|--|1.0.0|--|turn_on` として公開します。`tools/list` が返した名前を正確に使用し、選択した HTTP MCP クライアントとモデルプロバイダーがこの命名形式に対応していることを確認してください。

同じツールタイプを共有するデバイス間では、ツール定義の互換性を保ってください。1.0.15 のレジストリは、そのタイプについて最後に報告されたツール一覧を保存します。デバイスごとに個別のスキーマを保持しません。互換性のないファームウェアやツールシグネチャを同じタイプに混在させないでください。

<span id="select-a-device"></span>

## デバイスの選択

| `get_target_clientid_from` | ルーティングに使用する入力 |
| --- | --- |
| `tool_params` | ブリッジがツールの必須引数 `target-mqtt-client-id` を追加します。1 つの HTTP クライアントが複数のデバイスから対象を選ぶ場合に便利です。 |
| `http_headers` | 1 台のデバイスに関連付けられたクライアントの場合、HTTP リクエストヘッダーから `target-mqtt-client-id` を読み取ります。 |
| `jwt_claims` | リクエストで参照できる JWT クレームから同名のクレームを読み取ります。 |

1.0.15 では、明示的に指定されたツール引数 `target-mqtt-client-id` を先に確認し、指定がなければ設定されたヘッダーまたはクレームを参照します。そのため、ヘッダーまたは JWT モードを選ぶだけでは、呼び出し元が別のデバイスを指定できないとは限りません。信頼できるゲートウェイまたはツール実装で、許可するデバイス ID を制限し、許可されていないデバイスへの呼び出しが拒否されることをテストしてください。

<div style="max-width: 949px; aspect-ratio: 949 / 303; margin-inline: auto;">

```mermaid
graph LR
    subgraph "EMQX"
        MB[MCP Bridge Plugin]
    end
    subgraph "AI Agents"
        M1[LLM / MCP Client]
        M1 --> |MCP tools/call<br>target-mqtt-client-id: aec1| MB
    end
    subgraph "Devices"
        D1[Light: aec1]
        D2[Light: ec82]
        D3[Fan: 3cfa]
        MB --> |MCP over MQTT| D1
        MB -.-> |MCP over MQTT| D2
        MB -.-> |MCP over MQTT| D3
    end
```

</div>

## ツールタイプの選択

`get_tool_types_from` を `http_headers` または `jwt_claims` に設定します。

| 入力 | 形式 |
| --- | --- |
| `Tool-Types` HTTP ヘッダー | カンマ区切りの名前。例：`devices/light,devices/fan` |
| `tool-types` JWT クレーム | 文字列の配列。例：`["devices/light"]` |

フィルターがない場合、ブリッジは利用可能なすべてのツールタイプを返すことがあります。フィルターが制御するのは返される一覧で、任意のツール呼び出しに対する認可を完全には行えません。信頼できるアプリケーションの境界で、一覧に表示するツールと呼び出しの両方を制限してください。

<span id="http-endpoints-and-authentication"></span>

## HTTP エンドポイントと認証

| 設定 | 1.0.15 の動作 |
| --- | --- |
| `listening_address` | スキーム、バインドアドレス、ポート、Streamable HTTP のパスを指定します。パッケージに付属する例は `http://0.0.0.0:9909/mcp` です。 |
| `sse_path` | 同じリスナーで従来の SSE に使用する個別のパスです。デフォルトは `/sse` です。 |
| `certfile`、`keyfile` | HTTPS リスナー用のサーバー証明書と秘密鍵です。 |
| `enable_auth` | デフォルトは `false` です。有効にすると、`jwt_secret` で署名を検証できる JWT を Bearer トークンとして指定する必要があります。 |
| `jwt_secret` | プラグインが署名検証に使用する共有シークレットです。承認済みの設定手順に従って強力なシークレットを指定してください。 |

このリリースでは、`listening_address` のパスを `/sse` に変更して Streamable HTTP を無効にする方法は文書化されていません。エンドポイントごとに異なるパスを設定し、必要に応じて外部からのアクセスを制限してください。プラグインは設定変更を適用し、アドレス、パス、証明書が変わると HTTP リスナーを再起動します。使用中の HTTP セッションが中断されることを考慮してください。

1.0.15 では、署名検証とは別に有効期限、発行者、対象者を必ず検証してください。認証を無効にしている場合、未検証のクレームを信頼しないでください。トークンの有効期間、発行者、対象者、許可された操作を検証する信頼できる認証ゲートウェイを、TLS および必要なデバイスとツールの認可ポリシーと併用してください。

ローカルで試す場合はループバックにバインドします。エンドポイントをリモートに公開する前に、認証付き HTTPS を必須にし、認証情報を信頼できるサーバー側に保管して、未認証のリクエストと禁止されたデバイスへの呼び出しが拒否されることを確認してください。AI アシスタントに担当デバイスを伝えるプロンプトにはアクセス制御の効力はありません。

<span id="access-devices-using-standard-mqtt"></span><span id="標準-mqtt-を使ったデバイスアクセス"></span>

## 通常の MQTT デバイス向けのツールの公開

プラグイン内にツールを実装すれば、デバイス側で MCP を実装する必要はありません。カスタムツールは、アプリケーションの要件に応じて MQTT コマンドのパブリッシュ、デバイスデータの読み取り、HTTP サービスの呼び出し、データベースへの問い合わせを実行できます。

名前が `mcp_bridge_tools_` で始まる Erlang モジュールを作成し、`-mcp_tool_type` 属性と `-mcp_tool_vsn` 属性、および 1 つ以上の `-mcp_tool` 属性を宣言します。コールバックを実装し、`tool_modules` にモジュールを設定します。該当バージョンの[カスタムツールの例](https://github.com/emqx/emqx_mcp_bridge/tree/1.0.15#create-custom-mcp-tools)と[プラグインの開発手順](../../../guides/extensions/plugin-development.md)を参照してください。

<div style="max-width: 959px; aspect-ratio: 959 / 500; margin-inline: auto;">

```mermaid
graph LR
    subgraph "AI Agents"
        M1[LLM / MCP Client]
    end
    subgraph "Devices"
        D1[Device 1]
        D2[Device 2]
        D3[Device 3]
    end
    subgraph EMQX["EMQX"]
        direction BT
        MB[MCP Bridge Plugin]
        CM[User-Provided Module<br>Tools: tool1,tool2,...]
        MB --> |MQTT| D1
        MB -.-> |MQTT| D2
        MB -.-> |MQTT| D3
        M1 --> |MCP tools/call<br>userid=ee| MB
    end
    subgraph TSDB["Time Series Database"]
        R1[Records:<br>t1,device1,status1<br>t2,device2,status2<br>...]
    end
    subgraph "User-Defined Service"
        UDS[HTTP API]
    end
    CM --> |query| TSDB
    TSDB --> |result| CM
    CM --> |Get the device of<br>userid=ee| UDS
    UDS --> |Device 1| CM
```

</div>

カスタムツールは EMQX 内でアプリケーションの権限で実行されます。引数の検証、呼び出し元の権限の確認、外部呼び出しの制限を実装し、コマンドの送信とデバイスの状態確認を区別してください。ツールを登録するだけでは、これらのポリシーは適用されません。

次に、[MCP ブリッジ経由で模擬照明を制御する](./quick-start.md)に進みます。
