---
title: TypeScript SDK
---

<span id="typescript-sdk"></span>

# 使用 TypeScript 开发 MCP 客户端和服务器

在 Node.js 中运行 MCP 服务器，提供 `add` 和 `multiply` 两个工具，以及问候语和服务器状态两种资源。客户端通过 EMQX 发现服务器，检查初始化结果，调用工具并读取资源。

## 前提条件

示例使用 [`@emqx-ai/mcp-mqtt-sdk`](https://github.com/emqx/mcp-typescript-sdk) 0.2.7、TypeScript 5.9.3 和 Node.js 的 ES 模块。SDK 要求 Node.js 18 或更高版本。部署时请选择仍受支持的 Node.js 版本。

<span id="创建演示项目"></span>

<span id="安装依赖"></span>

<span id="配置项目"></span>

## 创建和配置项目

按照[快速开始](../../../get-started/quick-start.md)启动 EMQX，确保客户端和服务器都能访问同一个 MQTT 5 监听器。

在运行示例的主机上创建项目目录。

```bash
mkdir mcp-typescript-demo
cd mcp-typescript-demo
```

创建 `package.json`，写入以下内容。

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

创建 `tsconfig.json`，配置 TypeScript 编译选项。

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

安装依赖。

```bash
npm install
```

使用 npm 时，请保留 `package-lock.json`，以便后续安装相同版本的依赖。如果使用 Yarn 或 pnpm，请统一使用相应的安装和运行命令，并分别保留对应的锁文件 `yarn.lock` 或 `pnpm-lock.yaml`。

示例默认连接 `mqtt://127.0.0.1:1883`。请根据 EMQX 的地址和映射端口设置 `MQTT_URL`，如需认证，请设置 `MQTT_USERNAME` 和 `MQTT_PASSWORD`。为每个进程分配唯一的 MQTT 客户端 ID，并授予相应的 [MCP 主题权限](../mcp-over-mqtt/specification.md#主题约定)。

示例使用隔离测试环境中的 TCP 监听器。SDK 也支持浏览器端应用，例如 Vue 或 React 应用。在浏览器中，请使用 WebSocket 连接并单独设计凭据分发方式，避免将长期有效的服务器凭据打包到前端代码中。

<span id="创建简单的-mcp-服务器"></span>

## 创建服务器

将以下代码保存为 `server.ts`。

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

工具处理函数检查参数是否为数值，并以 MCP 文本内容返回结果。服务器在收到请求时生成状态信息。要为其他用户提供问候语，请按相同格式注册更多资源 URI。

<span id="创建简单的-mcp-客户端"></span>

## 创建客户端

将以下代码保存为 `client.ts`。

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

客户端根据 `initializeServer()` 返回的能力判断服务器是否支持工具和资源。发现服务器后，仍需等待初始化成功才能调用工具或读取资源。

<span id="运行演示"></span>

## 编译并验证

编译项目并启动服务器。

```bash
npm run build
npm run server
```

在另一个终端中进入同一目录，设置相同的连接参数后运行客户端。

```bash
npm run client
```

确认输出包含以下内容。

```text
add(1, 2) = 3
multiply(3, 4) = 12
Greeting and status verified
```

资源列表还应包含 `greeting://Alice` 和 `status://server`。客户端验证成功后退出。示例将超时时间设为 30 秒。如果先启动客户端，请确保在超时前完成服务发现、初始化和验证。

## 排查问题并停止示例

| 现象 | 检查方法 |
| --- | --- |
| TypeScript 编译或模块加载失败 | 核对依赖版本、`"type": "module"` 和 NodeNext 配置，确认已编译项目。 |
| 已连接 MQTT，但未初始化目标服务器 | 检查 Broker 地址、`serverName`、客户端 ID 以及服务发现和 RPC 主题权限。 |
| 工具或资源验证失败 | 检查初始化响应中的能力和实际返回的内容。 |
| 连接频繁断开 | 检查客户端 ID 是否重复，以及 Broker 的访问控制设置。 |

按 Ctrl+C 停止服务器，信号处理函数会调用 `server.stop()`。客户端退出时会调用 `disconnect()`。如需让模型调用这些工具，请在 AI 应用中集成 MCP 客户端或使用兼容的桥接服务。详见 [MCP over MQTT 架构](../mcp-over-mqtt/architecture.md)。
