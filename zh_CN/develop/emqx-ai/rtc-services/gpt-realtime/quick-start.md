<span id="使用-emqx-gpt-realtime-构建实时语音智能体"></span>

# 使用 OpenAI Realtime 构建实时语音智能体

本教程先使用浏览器的 WebRTC API 建立语音会话，验证能否听到回复。您还可以接入 EMQX MCP Bridge，审批控制模拟灯具的请求。调用 OpenAI API 可能产生费用。

## 前提条件

- 安装 Node.js 22 或更高版本，使用支持麦克风输入和音频播放的浏览器。
- 在服务端设置环境变量 `OPENAI_API_KEY`。请勿将项目 API 密钥写入 HTML、浏览器脚本或代码仓库。
- 将 `OPENAI_REALTIME_MODEL` 设为项目可使用的 Realtime 模型 ID，例如 `gpt-realtime-2.1`。如需控制设备，请选择支持远程 MCP 工具的模型。OpenAI 已将原示例使用的 [`gpt-realtime` 模型](https://developers.openai.com/api/docs/models/gpt-realtime)标为弃用。

测试语音时，请勿设置 `MCP_SERVER_URL`、`MCP_BEARER_TOKEN` 和 `MCP_DEVICE_ID`。前 3 步无需运行 EMQX。

<span id="获取临时-api-key"></span>

## 1. 为浏览器签发临时凭证

新建目录存放 `server.mjs` 和 `index.html`。将以下代码保存为 `server.mjs`。服务器调用 `POST /v1/realtime/client_secrets`，仅向浏览器返回临时凭证。

```javascript
import { createServer } from 'node:http';
import { readFile } from 'node:fs/promises';

const origin = 'http://localhost:3000';
const apiKey = process.env.OPENAI_API_KEY;
if (!apiKey) throw new Error('Set OPENAI_API_KEY on the server');
const model = process.env.OPENAI_REALTIME_MODEL;
if (!model) throw new Error('Set OPENAI_REALTIME_MODEL on the server');
const mcpUrl = process.env.MCP_SERVER_URL;
if (mcpUrl) {
  const url = new URL(mcpUrl);
  if (url.protocol !== 'https:' || !url.pathname.endsWith('/mcp') ||
      !process.env.MCP_BEARER_TOKEN || !process.env.MCP_DEVICE_ID) {
    throw new Error('Set the HTTPS /mcp URL, gateway token, and device ID');
  }
}
const html = await readFile(new URL('./index.html', import.meta.url));

createServer(async (req, res) => {
  if (req.headers.host !== 'localhost:3000') {
    res.writeHead(403).end();
    return;
  }
  if (req.method === 'GET' && req.url === '/') {
    res.writeHead(200, { 'Content-Type': 'text/html; charset=utf-8' }).end(html);
    return;
  }
  if (req.method !== 'POST' || req.url !== '/token' || req.headers.origin !== origin) {
    res.writeHead(403).end();
    return;
  }
  try {
    const session = {
      type: 'realtime',
      model,
      instructions: 'Be concise. Report device success only after a successful tool result.',
    };
    if (mcpUrl) {
      session.tools = [{
        type: 'mcp',
        server_label: 'emqx_demo',
        server_url: mcpUrl,
        authorization: process.env.MCP_BEARER_TOKEN,
        require_approval: 'always',
      }];
      session.instructions += ` The authorized demo device client ID is ${process.env.MCP_DEVICE_ID}.`;
    }
    const response = await fetch('https://api.openai.com/v1/realtime/client_secrets', {
      method: 'POST',
      headers: { Authorization: `Bearer ${apiKey}`, 'Content-Type': 'application/json' },
      body: JSON.stringify({ session }),
      signal: AbortSignal.timeout(15000),
    });
    const data = await response.json();
    if (!response.ok || !data.value) {
      console.error('Token request failed', response.status, response.headers.get('x-request-id'));
      res.writeHead(502).end('Token request failed; check server logs and model access.');
      return;
    }
    res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' });
    res.end(JSON.stringify({ value: data.value }));
  } catch {
    res.writeHead(502).end('Token request could not complete.');
  }
}).listen(3000, '127.0.0.1', () => console.log(`Open ${origin}`));
```

请妥善保管临时凭证。此服务器仅供本地测试。部署前，请验证用户身份和请求来源，检查会话和设备访问权限，并限制凭证请求频率。详情请参见 [WebRTC 身份验证](https://developers.openai.com/api/docs/guides/voice-webrtc)。

<span id="实现实时语音聊天"></span>

## 2. 连接浏览器并处理事件

将以下代码保存到同一目录下的 `index.html`。浏览器向 `/v1/realtime/calls` 发送 SDP 提议，收到应答后设置远端会话描述。音频通过媒体轨道传输，`oai-events` 数据通道用于传输会话、对话和工具事件。

```html
<!doctype html>
<html lang="en">
<meta charset="utf-8">
<title>EMQX voice demo</title>
<button id="start">Start</button>
<button id="stop" disabled>Stop</button>
<button id="context" disabled>Send device context</button>
<audio id="audio" autoplay controls></audio>
<pre id="status" aria-live="polite">Ready</pre>
<script type="module">
const start = document.querySelector('#start');
const stop = document.querySelector('#stop');
const context = document.querySelector('#context');
const audio = document.querySelector('#audio');
const status = document.querySelector('#status');
let pc, dc, media;
const approvals = new Set();
const required = ['get_state', 'turn_on', 'turn_off'].map(
  name => 'devices/light|--|1.0.0|--|' + name
);
function showResult(item) {
  if (item.error || item.status === 'failed') return note('Tool call failed');
  try {
    const result = JSON.parse(item.output);
    if (result?.isError) return note('Device reported an error');
    const content = result?.content ?? result;
    const text = Array.isArray(content) ? content.find(c => c.type === 'text')?.text : null;
    const state = result?.structuredContent ?? (text ? JSON.parse(text) : result);
    if (typeof state?.on === 'boolean') return note('Reported power: ' + (state.on ? 'on' : 'off'));
  } catch {
    // Never display raw tool output.
  }
  note('No readable power state. Verify with get_state.');
}
function note(text) { status.textContent += '\n' + text; }
function send(event) {
  if (dc?.readyState !== 'open') throw new Error('Data channel is not open');
  dc.send(JSON.stringify(event));
}
function cleanup() {
  media?.getTracks().forEach(track => track.stop());
  dc?.close();
  pc?.close();
  audio.srcObject = null;
  media = dc = pc = undefined;
  approvals.clear();
  start.disabled = false;
  stop.disabled = context.disabled = true;
}
start.onclick = async () => {
  start.disabled = true;
  try {
    media = await navigator.mediaDevices.getUserMedia({ audio: true });
    const tokenResponse = await fetch('/token', { method: 'POST', signal: AbortSignal.timeout(20000) });
    if (!tokenResponse.ok) throw new Error(await tokenResponse.text());
    const { value } = await tokenResponse.json();
    pc = new RTCPeerConnection();
    pc.ontrack = event => {
      audio.srcObject = event.streams[0];
      audio.play().catch(() => note('Click the audio Play control to hear the response.'));
    };
    media.getTracks().forEach(track => pc.addTrack(track, media));
    dc = pc.createDataChannel('oai-events');
    // Register before the SDP exchange so early session events are not missed.
    dc.onopen = () => { context.disabled = false; note('Event channel open'); };
    let imported, complete = false;
    dc.onmessage = ({ data }) => {
      let event;
      try { event = JSON.parse(data); } catch { return; }
      note(event.type);
      if (event.type === 'error') note(event.error?.code || 'Provider error');
      const item = event.item;
      if (event.type === 'mcp_list_tools.failed') {
        complete = false;
        imported = undefined;
        note('Tool import failed. Check the gateway.');
      }
      if (event.type === 'mcp_list_tools.completed') complete = true;
      if (event.type === 'conversation.item.done' && item?.type === 'mcp_list_tools') {
        imported = new Set(item.tools?.map(tool => tool.name) ?? []);
      }
      if (complete && imported && (event.type === 'mcp_list_tools.completed' ||
          (event.type === 'conversation.item.done' && item?.type === 'mcp_list_tools'))) {
        const missing = required.filter(name => !imported.has(name));
        note(missing.length ? 'Missing tools: ' + missing.join(', ') : 'Light tools ready');
      }
      if (event.type === 'conversation.item.done' && item?.type === 'mcp_approval_request' && !approvals.has(item.id)) {
        approvals.add(item.id);
        const approve = complete && required.every(name => imported?.has(name)) &&
          required.includes(item.name) && confirm(`Allow ${item.server_label}: ${item.name}?\n${item.arguments}`);
        send({
          type: 'conversation.item.create',
          item: { type: 'mcp_approval_response', approval_request_id: item.id, approve },
        });
      }
      if (event.type === 'response.mcp_call.failed') note('Tool call failed');
      if (event.type === 'response.output_item.done' && item?.type === 'mcp_call') {
        showResult(item);
      }
    };
    const offer = await pc.createOffer();
    await pc.setLocalDescription(offer);
    const response = await fetch('https://api.openai.com/v1/realtime/calls', {
      method: 'POST',
      headers: { Authorization: `Bearer ${value}`, 'Content-Type': 'application/sdp' },
      body: offer.sdp,
      signal: AbortSignal.timeout(20000),
    });
    if (!response.ok) throw new Error(`SDP exchange failed: HTTP ${response.status}`);
    await pc.setRemoteDescription({ type: 'answer', sdp: await response.text() });
    stop.disabled = false;
    note('Connected. Say hello and verify an audible reply.');
  } catch (error) {
    note(error.message);
    cleanup();
  }
};
context.onclick = () => {
  const clientId = prompt('Authorized demo device client ID:');
  if (!clientId) return;
  send({
    type: 'conversation.item.create',
    item: { type: 'message', role: 'user', content: [{
      type: 'input_text', text: `Use my authorized demo device with client ID ${clientId}.`,
    }] },
  });
  send({ type: 'response.create' });
};
stop.onclick = cleanup;
window.addEventListener('pagehide', cleanup);
</script>
</html>
```

<span id="给模型发送消息"></span>

### 发送设备信息

单击 **Send device context**，在对话中提供客户端 ID。`conversation.item.create` 将文本添加到对话中，`response.create` 请求模型立即回复。语音输入默认使用自动轮次检测。更改文本不应使用户获得其他设备的访问权限。

## 3. 验证语音对话

确认已设置两个 OpenAI 环境变量后，在示例目录下运行以下命令。

```bash
node server.mjs
```

打开 `http://localhost:3000`，单击 **Start** 并允许访问麦克风。看到 **Event channel open** 后，说一句问候语，确认能听到回复。如果浏览器阻止自动播放，请单击音频播放器的播放按钮。单击 **Stop**，确认麦克风使用指示灯熄灭。

<span id="使用-mcp-控制设备"></span>

<span id="_4-通过-mcp-控制模拟灯具-可选"></span>

## 4. [可选] 通过 MCP 控制模拟灯具

::: warning EMQX 6.3.4 兼容性
MCP Bridge 1.0.15 可以在 EMQX Enterprise 6.3.4 上安装，但无法启动。只有确认插件与 EMQX 兼容并能正常运行后，才能继续此步骤。否则，请在完成语音测试后结束教程。
:::

<span id="_1-安装、配置-mcp-桥接插件-并启动-mcp-server-以模拟设备"></span>

### 验证设备和网关

按照 [MCP Bridge 快速开始](../../mcp-bridge/quick-start.md) 启动模拟灯具。请仅使用测试设备。完成桥接教程后，`abc123` 可能仍亮着。请在 HTTP MCP 客户端依次调用 `turn_off` 和 `get_state`，两次调用均传入 `{"target-mqtt-client-id":"abc123"}`。确认返回的 `device_id` 为 `abc123`，`on` 为 `false`。

使用带有域名和受公开信任的证书链的公网 HTTPS 网关，仅开放 Streamable HTTP 端点 `/mcp`。请勿使用旧版 `/sse` 端点。网关应验证 Bearer 令牌，并限制可访问的设备及允许执行的操作。对于模拟灯具，请在网关转发给插件的请求中设置 `Tool-Types: devices/light`。接入 OpenAI 前，请先通过网关验证能否获取工具列表。

<span id="_2-修改前端代码以使用-mcp-工具"></span>

### 启用工具并验证审批流程

停止 Node.js 服务器，在服务端设置以下环境变量。

| 变量 | 值 |
| --- | --- |
| `MCP_SERVER_URL` | 网关的公网地址，例如 `https://mcp.example.com/mcp`。 |
| `MCP_BEARER_TOKEN` | 网关访问令牌，不含 `Bearer` 前缀。 |
| `MCP_DEVICE_ID` | 已授权的 MQTT 客户端 ID，例如 `abc123`。 |

1. 重新运行 `node server.mjs` 并启动新会话。服务端在请求临时凭证时配置工具，无需在收到 `session.created` 后另行发送 `session.update`。等待页面显示 **Light tools ready**。示例会同时检查 `mcp_list_tools.completed` 事件和 `conversation.item.done` 中的工具列表。按照桥接教程的配置，`get_state`、`turn_on` 和 `turn_off` 的工具名均带有 `devices/light|--|1.0.0|--|` 前缀。如果列表为空或缺少工具，请检查网关和工具名称后再启动新会话。
2. 请模型开灯。在审批对话框中检查工具名称和 `target-mqtt-client-id`。只批准对 `abc123` 执行的开灯操作。查看页面是否显示 **Reported power: on**。页面仅显示工具返回的开关状态。如果调用失败或无法解析结果，请勿认定操作成功。请在 HTTP MCP 客户端单独调用 `get_state`，确认 `device_id` 为 `abc123`，`on` 为 `true`。
3. 请模型关灯并拒绝该请求。重新读取状态，确认灯仍亮着。

在三个工具全部就绪前，示例会自动拒绝调用请求。工具就绪后，仍会拒绝调用列表之外的工具。客户端通过请求 ID 将每条 `mcp_approval_response` 与对应的审批请求关联。请保留审批流程。`allowed_tools` 和路由参数都不能替代权限检查。详情请参见 [Realtime 工具和审批](https://developers.openai.com/api/docs/guides/realtime-mcp)。

## 排查连接和工具调用问题

| 现象 | 检查项 |
| --- | --- |
| 请求凭证失败 | API 密钥、项目的模型访问权限、网络连接和服务商请求 ID |
| 无法访问麦克风 | 浏览器权限、音频设备和安全上下文（HTTPS 或 localhost） |
| SDP 交换失败 | 凭证有效期、HTTP 状态和 WebRTC 连接 |
| 收到事件但听不到声音 | 远端音轨、自动播放权限和输出设备 |
| `mcp_list_tools.failed` | 公网 HTTPS 路由、证书链、网关身份验证和 `/mcp` 端点 |
| 工具调用一直等待 | 是否已发送与请求 ID 匹配的批准或拒绝响应 |
| `response.mcp_call.failed` 或工具报错 | 设备访问权限、MQTT 服务发现和连接、工具参数和执行结果 |
| 模型声称操作成功，但设备状态未变 | 实际工具返回结果和设备状态 |

请使用事件类型和请求 ID 排查问题。请勿记录凭证、私人对话或未经脱敏的工具参数。

## 清理测试环境

单击 **Stop** 释放麦克风音轨，关闭数据通道和对等连接。建立连接失败时，示例也会释放本地媒体资源。停止 Node.js 服务器、模拟器和专为测试启动的插件实例。移除临时网关路由并撤销测试凭证。

生产环境中，请处理超时和断线情况，并在服务端跟踪会话清理状态。不要仅依赖浏览器标签页关闭事件。
