---
title: TypeScript SDK
---

<span id="typescript-sdk"></span>

# Build an MCP Client and Server in TypeScript

Run a Node.js MCP server that provides two tools (`add` and `multiply`) and two resources (a greeting and server status). The client verifies initialization, tool results, and resource content over your MQTT broker.

## Prerequisites

This example uses [`@emqx-ai/mcp-mqtt-sdk`](https://github.com/emqx/mcp-typescript-sdk) 0.2.7, TypeScript 5.9.3, and ES modules in Node.js. The SDK requires Node.js 18 or later. Choose a supported Node.js release for deployment.

<span id="create-a-demo-project"></span>

<span id="install-dependencies"></span>

<span id="configure-the-project"></span>

## Create and Configure the Project

Follow the [Quick Start](../../../get-started/quick-start.md) to start EMQX. Make sure both the client and server can reach the same MQTT 5 listener.

Create a project directory on the host running the example.

```bash
mkdir mcp-typescript-demo
cd mcp-typescript-demo
```

Save this complete `package.json`:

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

Save `tsconfig.json`:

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

Install the dependencies:

```bash
npm install
```

Keep `package-lock.json` for repeatable installs with npm. If you use Yarn or pnpm, use its install and run commands throughout the project and keep `yarn.lock` or `pnpm-lock.yaml`, respectively.

The examples default to `mqtt://127.0.0.1:1883`. Set `MQTT_URL` for your own broker and published port. Use `MQTT_USERNAME` and `MQTT_PASSWORD` if required. Give each process a unique client ID and the appropriate [MCP topic permissions](../mcp-over-mqtt/specification.md#topic-contract).

This page uses Node.js over a private test TCP listener. For browser applications such as Vue or React apps, use WebSockets and provision credentials separately. Keep long-lived credentials out of client-side bundles.

<span id="create-a-simple-mcp-server"></span>

## Create the Server

Save `server.ts`:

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

The handlers validate numeric arguments and return MCP text content. The status resource is generated on request. Add other named greetings by registering additional resource URIs with the same pattern.

<span id="create-a-simple-mcp-client"></span>

## Create the Client

Save `client.ts`:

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

The client uses the capabilities returned by `initializeServer()`. Do not fabricate a successful initialization result or assume that every discovered server supports tools and resources.

<span id="run-the-demo"></span>

## Build and Verify

Compile before running:

```bash
npm run build
npm run server
```

In a second terminal in the same directory, supply the same connection settings and run:

```bash
npm run client
```

Confirm the output includes:

```text
add(1, 2) = 3
multiply(3, 4) = 12
Greeting and status verified
```

The resource list should include `greeting://Alice` and `status://server`. The client exits on success and sets a 30-second timeout. If you start the client first, allow enough time for discovery, initialization, and verification within that window.

<span id="conclusion"></span>

## Troubleshoot and Stop

| Symptom | Check |
|---|---|
| TypeScript or module-loading error | Exact package versions, `type: module`, NodeNext configuration, and the build step |
| MQTT connects but no intended server is initialized | Broker URL, `serverName`, client IDs, and discovery/RPC authorization |
| Tool or resource check fails | Actual initialization capabilities and returned content; connection alone is not acceptance |
| Connection continually drops | Duplicate client IDs or broker access controls |

Stop the server with Ctrl+C. The handler calls `server.stop()`; the client calls `disconnect()` in its cleanup path. An AI application still needs an MCP client/bridge integration before a model can invoke these tools. See [MCP architecture](../mcp-over-mqtt/architecture.md).
