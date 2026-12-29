<span id="build-a-real-time-voice-agent-with-emqx-gpt-realtime"></span>

# Build a Real-Time Voice Agent with OpenAI Realtime

Start a WebRTC voice session in a browser and verify that you can hear a reply. Optionally, connect EMQX MCP Bridge and approve a request to control a simulated light. OpenAI API calls may incur charges.

<span id="before-you-begin"></span>

## Prerequisites

- Install Node.js 22 or later and use a browser that supports microphone input and audio playback.
- Set `OPENAI_API_KEY` in the server environment. Never put the project API key in HTML, client code, or source control.
- Set `OPENAI_REALTIME_MODEL` to a Realtime model ID available to your project, for example `gpt-realtime-2.1`. For device control, choose a model that supports remote MCP tools. OpenAI has deprecated the original [`gpt-realtime` model](https://developers.openai.com/api/docs/models/gpt-realtime).

Leave `MCP_SERVER_URL`, `MCP_BEARER_TOKEN`, and `MCP_DEVICE_ID` unset for the voice test. Steps 1–3 do not require EMQX.

<span id="obtain-a-temporary-api-key"></span>

## 1. Issue a Short-Lived Browser Credential

Create a directory for `server.mjs` and `index.html`. Save the following as `server.mjs`. The server calls `POST /v1/realtime/client_secrets` and returns only the temporary credential to the browser.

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

Treat the temporary credential as a secret. This server is for local testing only. Before deployment, authenticate users, authorize sessions, and devices, validate request origins, and rate-limit credential requests. See [WebRTC authentication](https://developers.openai.com/api/docs/guides/voice-webrtc).

<span id="implement-real-time-voice-chat"></span>

## 2. Connect the Browser and Handle Events

Save the following as `index.html` in the same directory. The browser sends an SDP offer to `/v1/realtime/calls` and applies the answer to the peer connection. Audio flows over media tracks. The `oai-events` data channel carries session, conversation, and tool events.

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

<span id="send-messages-to-the-model"></span>

### Send Device Context

Click **Send device context** to supply a client ID during a conversation. `conversation.item.create` adds text to the conversation and `response.create` requests an immediate reply. Voice input uses automatic turn detection by default. Changing the text must never grant access to another device.

## 3. Verify Voice Chat

In the example directory, run the following command with both OpenAI environment variables set.

```bash
node server.mjs
```

Open `http://localhost:3000`, click **Start**, and allow microphone access. Wait for **Event channel open**, then say hello. Listen for a reply. If the browser blocks autoplay, click the audio player’s play button. Click **Stop** and check that the microphone indicator turns off.

<span id="control-devices-using-mcp"></span>

<span id="_4-control-a-simulated-light-with-mcp-optional"></span>

## 4. [Optional] Control a Simulated Light with MCP

::: warning EMQX 6.3.4 Compatibility
MCP Bridge 1.0.15 installs but cannot start on EMQX Enterprise 6.3.4. Continue only with a verified, compatible plugin and broker. Otherwise, stop after the voice test.
:::

### Verify the Device and Gateway

Follow the [MCP Bridge quick start](../../mcp-bridge/quick-start.md) to start the simulated lights. Use only test devices. The bridge tutorial may leave `abc123` on. In your HTTP MCP client, call `turn_off` and then `get_state` with `{"target-mqtt-client-id":"abc123"}` for both calls. Verify that `device_id` is `abc123` and `on` is `false`.

Expose only the Streamable HTTP `/mcp` endpoint through a public HTTPS gateway with a domain name and a publicly trusted certificate chain. Do not use the legacy `/sse` endpoint. Validate the bearer token at the gateway and restrict access to the authorized device and actions. For the light example, have the gateway set `Tool-Types: devices/light` on requests to the bridge. Verify tool discovery through the gateway before connecting OpenAI.

### Enable Tools and Verify Approval

Stop the Node.js server and set these environment variables on the server.

| Variable | Value |
| --- | --- |
| `MCP_SERVER_URL` | Public gateway URL, for example `https://mcp.example.com/mcp`. |
| `MCP_BEARER_TOKEN` | Gateway access token without the `Bearer` prefix. |
| `MCP_DEVICE_ID` | Authorized MQTT client ID, for example `abc123`. |

1. Run `node server.mjs` again and start a new session. The server configures the tools when it requests the credential. You do not need to send `session.update` after `session.created`. Wait for **Light tools ready**. The example checks both `mcp_list_tools.completed` and the tool list in `conversation.item.done`. It expects the bridge tutorial’s `devices/light|--|1.0.0|--|` prefix for `get_state`, `turn_on`, and `turn_off`. If the list is empty or a tool is missing, check the gateway and tool names before starting a new session.
2. Ask the model to turn on the light. Check the tool name and `target-mqtt-client-id` in the approval dialog. Approve only the intended action on `abc123`. Look for **Reported power: on**. The page displays only the power state from the tool result. If the call fails or the result is unreadable, do not assume success. Use your HTTP MCP client to call `get_state` independently and verify `device_id` is `abc123` and `on` is `true`.
3. Ask the model to turn off the light and reject the request. Read the state again and confirm the light is still on.

The example automatically rejects requests until all three tools are available and rejects tools outside this list. It matches each `mcp_approval_response` to the request ID. Keep approval enabled. Neither `allowed_tools` nor a routing argument replaces authorization. See [Realtime tools and approvals](https://developers.openai.com/api/docs/guides/realtime-mcp).

## Troubleshoot Connection and Tool Errors

| Symptom | What to Check |
| --- | --- |
| Token request fails | API key, project access to the model, network connectivity, and provider request ID |
| Microphone access denied | Browser permission, audio device, and secure context (HTTPS or localhost) |
| SDP exchange fails | Credential expiry, HTTP status, and WebRTC connectivity |
| Events arrive without audio | Remote audio track, autoplay permission, and output device |
| `mcp_list_tools.failed` | Public HTTPS route, certificate chain, gateway authentication, and `/mcp` endpoint |
| Tool call stalls | Approval or rejection with the matching request ID |
| `response.mcp_call.failed` or tool error | Device authorization, MQTT discovery, and connectivity, arguments, and execution result |
| Spoken confirmation without a state change | Actual tool result and device state |

Use event types and request IDs for diagnosis. Do not log credentials, private conversations, or unredacted tool arguments.

## Clean Up

Click **Stop** to release microphone tracks and close the data channel and peer connection. The example also releases local media if setup fails. Stop the Node.js server, simulators, and any plugin instance created for the test. Remove temporary gateway routes and revoke test credentials.

In production, handle timeouts and disconnects explicitly and track session cleanup on the server. Closing the browser tab alone is insufficient.
