---
title: TypeScript SDK
---

<span id="typescript-sdk"></span>

# TypeScript で MCP クライアントとサーバーを構築する

2 つのツール（`add` と `multiply`）と 2 つのリソース（挨拶とサーバーの状態）を提供する Node.js MCP サーバーを実行します。クライアントは MQTT ブローカー経由で初期化、ツールの結果、リソースの内容を確認します。

この例では [`@emqx-ai/mcp-mqtt-sdk`](https://github.com/emqx/mcp-typescript-sdk) 0.2.7、TypeScript 5.9.3、Node.js の ES モジュールを使用します。SDK には Node.js 18 以降が必要です。デプロイにはサポート対象の Node.js リリースを選択してください。

<span id="create-a-demo-project"></span><span id="デモプロジェクトの作成"></span>

<span id="install-dependencies"></span><span id="依存関係のインストール"></span>

<span id="configure-the-project"></span><span id="プロジェクトの設定"></span>

## プロジェクトの作成と設定

[クイックスタート](../../../get-started/quick-start.md)に従って EMQX を起動します。クライアントとサーバーの両方が同じ MQTT 5 リスナーに到達できることを確認します。

サンプルを実行するホストにプロジェクトディレクトリを作成します。

```bash
mkdir mcp-typescript-demo
cd mcp-typescript-demo
```

以下の内容全体を `package.json` として保存します。

```json
{
  "name": "docs-mcp-typescript",
  "private": true,
  "type": "module",
  "scripts": {
    "build": "tsc",
    "server": "node dist/server.js",
    "client": "node dist/client.js"
  },
  "dependencies": {
    "@emqx-ai/mcp-mqtt-sdk": "0.2.7"
  },
  "devDependencies": {
    "typescript": "5.9.3",
    "@types/node": "22.18.10"
  }
}
```

次の内容を `tsconfig.json` として保存します。

```json
{
  "compilerOptions": {
    "target": "ES2022",
    "module": "NodeNext",
    "moduleResolution": "NodeNext",
    "strict": true,
    "skipLibCheck": true,
    "outDir": "dist"
  },
  "include": [
    "*.ts"
  ]
}
```

依存関係をインストールします。

```bash
npm install
```

npm で同じインストールを再現できるように `package-lock.json` を保存します。Yarn または pnpm を使用する場合は、プロジェクト全体でそのツールのインストールコマンドと実行コマンドを使用し、それぞれ `yarn.lock` または `pnpm-lock.yaml` を保存します。

例のデフォルトは `mqtt://127.0.0.1:1883` です。使用するブローカーと公開ポートに合わせて `MQTT_URL` を設定します。必要に応じて `MQTT_USERNAME` と `MQTT_PASSWORD` を使用します。各プロセスに一意のクライアント ID と適切な [MCP トピック権限](../mcp-over-mqtt/specification.md#topic-contract)を付与します。

このページでは Node.js と非公開のテスト用 TCP リスナーを使用します。Vue や React などのブラウザーアプリケーションでは WebSockets を使用し、認証情報を別途提供してください。有効期間の長い認証情報をクライアント側のバンドルに含めないでください。

<span id="create-a-simple-mcp-server"></span><span id="シンプルなmcpサーバーの作成"></span>

## サーバーの作成

次のコードを `server.ts` として保存します。

```typescript
import { McpMqttServer } from "@emqx-ai/mcp-mqtt-sdk";

const server = new McpMqttServer({
  host: process.env.MQTT_URL ?? "mqtt://127.0.0.1:1883",
  username: process.env.MQTT_USERNAME,
  password: process.env.MQTT_PASSWORD,
  serverId: "docs-ts-server",
  serverName: "docs/typescript-calculator",
  name: "Documentation calculator",
  version: "1.0.0",
  capabilities: { tools: {}, resources: {} },
});

const schema = {
  type: "object",
  properties: { a: { type: "number" }, b: { type: "number" } },
  required: ["a", "b"],
};
for (const name of ["add", "multiply"] as const) {
  server.tool(name, name === "add" ? "Add two numbers" : "Multiply two numbers",
    schema, async (args: Record<string, unknown>) => {
      if (typeof args.a !== "number" || typeof args.b !== "number") {
        throw new Error("a and b must be numbers");
      }
      const value = name === "add" ? args.a + args.b : args.a * args.b;
      return { content: [{ type: "text", text: String(value) }] };
    });
}
server.resource("greeting://Alice", "Greeting", async () => ({
  contents: [{ uri: "greeting://Alice", mimeType: "text/plain", text: "Hello, Alice!" }],
}));
server.resource("status://server", "Server status", async () => ({
  contents: [{ uri: "status://server", mimeType: "application/json",
    text: JSON.stringify({ status: "running", uptime: process.uptime() }) }],
}));
server.on("error", console.error);
process.on("SIGINT", async () => { await server.stop(); process.exit(0); });
await server.start();
console.log("Server ready");
```

ハンドラーは数値引数を検証し、MCP のテキストコンテンツを返します。ステータスリソースはリクエスト時に生成されます。同じパターンでリソース URI を追加登録すると、他の名前の挨拶も追加できます。

<span id="create-a-simple-mcp-client"></span><span id="シンプルなmcpクライアントの作成"></span>

## クライアントの作成

次のコードを `client.ts` として保存します。

```typescript
import { McpMqttClient } from "@emqx-ai/mcp-mqtt-sdk";

const client = new McpMqttClient({
  host: process.env.MQTT_URL ?? "mqtt://127.0.0.1:1883",
  username: process.env.MQTT_USERNAME,
  password: process.env.MQTT_PASSWORD,
  clientId: "docs-ts-client",
  name: "Documentation client",
  version: "1.0.0",
});
let started = false;
let complete!: () => void;
let fail!: (error: unknown) => void;
const done = new Promise<void>((resolve, reject) => { complete = resolve; fail = reject; });
client.on("error", fail);
client.on("serverDiscovered", (discovered) => {
  if (discovered.serverName !== "docs/typescript-calculator" || started) return;
  started = true;
  void (async () => {
    const server = await client.initializeServer(discovered.serverId);
    if (!server.capabilities.tools || !server.capabilities.resources) {
      throw new Error("Required capabilities were not negotiated");
    }
    const tools = await client.listTools(server.serverId);
    if (!["add", "multiply"].every(name => tools.some(tool => tool.name === name))) {
      throw new Error("Expected tools are missing");
    }
    for (const [name, a, b, expected] of [
      ["add", 1, 2, "3"], ["multiply", 3, 4, "12"],
    ] as const) {
      const result = await client.callTool(server.serverId, name, { a, b });
      if (result.isError || result.content[0]?.text !== expected) {
        throw new Error(`Unexpected ${name} result: ${JSON.stringify(result)}`);
      }
      console.log(`${name}(${a}, ${b}) = ${expected}`);
    }
    const resources = await client.listResources(server.serverId);
    console.log("Resources:", resources.map(resource => resource.uri));
    const greeting = await client.readResource(server.serverId, "greeting://Alice");
    if (greeting.contents[0]?.text !== "Hello, Alice!") throw new Error("Wrong greeting");
    const status = await client.readResource(server.serverId, "status://server");
    if (JSON.parse(status.contents[0].text).status !== "running") throw new Error("Wrong status");
    console.log("Greeting and status verified");
    complete();
  })().catch(fail);
});
const timeout = setTimeout(() => fail(new Error("MCP task timed out after 30 seconds")), 30_000);
try { await client.connect(); await done; }
finally { clearTimeout(timeout); await client.disconnect(); }
```

クライアントは `initializeServer()` が返した機能を使用します。初期化の成功を示す結果を作り上げたり、検出したすべてのサーバーがツールとリソースに対応していると仮定したりしないでください。

<span id="run-the-demo"></span><span id="デモの実行"></span>

## ビルドと確認

実行前にコンパイルします。

```bash
npm run build
npm run server
```

同じディレクトリで 2 つ目のターミナルを開き、同じ接続設定を指定して次のコマンドを実行します。

```bash
npm run client
```

出力に以下が含まれることを確認します。

```text
add(1, 2) = 3
multiply(3, 4) = 12
Greeting and status verified
```

リソース一覧に `greeting://Alice` と `status://server` が含まれることを確認します。クライアントは成功時に終了し、タイムアウトは 30 秒に設定されています。クライアントを先に起動する場合は、この時間内に検出、初期化、検証が完了できるように余裕を持たせてください。

<span id="conclusion"></span><span id="まとめ"></span>

## トラブルシューティングと停止

| 症状 | 確認事項 |
|---|---|
| TypeScript またはモジュール読み込みのエラー | 正確なパッケージバージョン、`type: module`、NodeNext 設定、ビルド手順 |
| MQTT は接続するが目的のサーバーが初期化されない | ブローカー URL、`serverName`、クライアント ID、検出と RPC の認可 |
| ツールまたはリソースの確認に失敗する | 実際の初期化で取得した機能と返された内容を確認します。接続だけでは成功と判断できません。 |
| 接続が繰り返し切れる | クライアント ID の重複、ブローカーのアクセス制御 |

Ctrl+C でサーバーを停止します。ハンドラーは `server.stop()` を呼び出し、クライアントはクリーンアップ処理で `disconnect()` を呼び出します。モデルからこれらのツールを呼び出すには、AI アプリケーションに MCP クライアントまたはブリッジを統合する必要があります。[MCP アーキテクチャ](../mcp-over-mqtt/architecture.md)を参照してください。
