<span id="build-a-real-time-voice-agent-with-emqx-gpt-realtime"></span><span id="emqx-gpt-realtimeでリアルタイム音声エージェントを構築する"></span>

# OpenAI Realtime でリアルタイム音声エージェントを構築する

ブラウザで WebRTC の音声セッションを開始し、応答が聞こえることを確認します。必要に応じて EMQX MCP ブリッジを接続し、照明シミュレーターを操作するリクエストを承認します。OpenAI API の呼び出しには料金が発生する場合があります。

<span id="before-you-begin"></span>

## 前提条件

- Node.js 22 以降をインストールし、マイク入力と音声再生に対応したブラウザを使用します。
- サーバーの環境変数 `OPENAI_API_KEY` にプロジェクトの API キーを設定します。HTML やブラウザのコードにキーを埋め込んだり、バージョン管理システムに登録したりしないでください。
- `OPENAI_REALTIME_MODEL` にプロジェクトで利用可能な Realtime モデルの ID（例：`gpt-realtime-2.1`）を設定します。デバイスを制御する場合は、リモート MCP ツールに対応したモデルを選択してください。以前の例で使用していた [`gpt-realtime` モデル](https://developers.openai.com/api/docs/models/gpt-realtime)は、OpenAI で非推奨となっています。

音声テストでは `MCP_SERVER_URL`、`MCP_BEARER_TOKEN`、`MCP_DEVICE_ID` を設定しないでください。手順 1～3 では EMQX は不要です。

<span id="obtain-a-temporary-api-key"></span><span id="一時的なapiキーを取得する"></span>

## 1. ブラウザ用の一時認証情報を発行する

`server.mjs` と `index.html` を保存するディレクトリを作成します。以下のコードを `server.mjs` として保存してください。サーバーは `POST /v1/realtime/client_secrets` を呼び出し、一時認証情報だけをブラウザに返します。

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

一時認証情報も機密情報として扱ってください。このサーバーはローカルテスト専用です。本番環境にデプロイする前に、ユーザー認証、セッションとデバイスへのアクセス権の確認、リクエスト元の検証、認証情報の発行頻度の制限を実装してください。詳細は [WebRTC の認証](https://developers.openai.com/api/docs/guides/voice-webrtc)を参照してください。

<span id="implement-real-time-voice-chat"></span><span id="リアルタイム音声チャットを実装する"></span>

## 2. ブラウザから接続してイベントを処理する

以下のコードを同じディレクトリに `index.html` として保存してください。ブラウザは `/v1/realtime/calls` に SDP オファーを送信し、受け取ったアンサーをピア接続に設定します。音声はメディアトラックで送受信し、セッション、対話、ツールのイベントは `oai-events` データチャネルでやり取りします。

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

<span id="send-messages-to-the-model"></span><span id="モデルへのメッセージ送信"></span>

### デバイス情報を送信する

対話中に **Send device context** をクリックすると、クライアント ID を指定できます。`conversation.item.create` で対話にテキストを追加し、`response.create` で即時応答をリクエストします。音声入力では、デフォルトで発話の区切りが自動検出されます。テキストを変更するだけで別のデバイスへのアクセス権を取得できないようにしてください。

## 3. 音声対話を確認する

OpenAI 用の 2 つの環境変数を設定し、サンプルのディレクトリで以下のコマンドを実行します。

```bash
node server.mjs
```

`http://localhost:3000` を開き、**Start** をクリックしてマイクへのアクセスを許可します。**Event channel open** と表示されたら、短い挨拶をして応答が聞こえることを確認します。ブラウザが自動再生をブロックした場合は、オーディオプレーヤーの再生ボタンをクリックします。**Stop** をクリックし、マイクの使用中を示すインジケーターが消えることを確認します。

<span id="control-devices-using-mcp"></span><span id="mcpを使ったデバイス制御"></span>

## 4. MCP で照明シミュレーターを制御する（オプション）

::: warning EMQX 6.3.4 との互換性
EMQX Enterprise 6.3.4 では MCP ブリッジ 1.0.15 をインストールできますが、起動できません。プラグインとブローカーの互換性を確認し、正常に起動できる場合にのみ、この手順に進んでください。それ以外の場合は音声テストで終了してください。
:::



### デバイスとゲートウェイを確認する

[MCP ブリッジのクイックスタート](../../mcp-bridge/quick-start.md)に従って照明シミュレーターを起動します。テスト専用のデバイスを使用してください。ブリッジのチュートリアルを終えた時点で `abc123` が点灯している場合があります。HTTP MCP クライアントから `turn_off`、`get_state` の順に呼び出します。どちらにも `{"target-mqtt-client-id":"abc123"}` を渡し、結果の `device_id` が `abc123`、`on` が `false` であることを確認します。

ドメイン名と公的に信頼された証明書チェーンを使用する公開 HTTPS ゲートウェイを経由して、Streamable HTTP の `/mcp` エンドポイントだけを公開します。従来の `/sse` エンドポイントは使用しないでください。ゲートウェイで Bearer トークンを検証し、許可されたデバイスと操作にアクセスを制限します。照明の例では、ブリッジに転送するリクエストにゲートウェイで `Tool-Types: devices/light` を設定します。OpenAI に接続する前に、ゲートウェイ経由でツール一覧を取得できることを確認してください。



### ツールを有効にして承認の流れを確認する

Node.js サーバーを停止し、サーバー側で以下の環境変数を設定します。

| 変数 | 値 |
| --- | --- |
| `MCP_SERVER_URL` | ゲートウェイの公開 URL（例：`https://mcp.example.com/mcp`）。 |
| `MCP_BEARER_TOKEN` | ゲートウェイのアクセストークン。`Bearer` プレフィックスは含めません。 |
| `MCP_DEVICE_ID` | 操作を許可された MQTT クライアント ID（例：`abc123`）。 |

1. `node server.mjs` を再実行して新しいセッションを開始します。サーバーが一時認証情報のリクエスト時にツールを設定するため、`session.created` の後に `session.update` を送信する必要はありません。**Light tools ready** と表示されるまで待ちます。サンプルでは `mcp_list_tools.completed` イベントと `conversation.item.done` のツール一覧の両方を確認します。ブリッジのチュートリアルと同様に、`get_state`、`turn_on`、`turn_off` のツール名には `devices/light|--|1.0.0|--|` プレフィックスが必要です。一覧が空の場合やツールが不足している場合は、ゲートウェイとツール名を確認してから新しいセッションを開始してください。
2. モデルに照明をつけるよう依頼します。承認ダイアログでツール名と `target-mqtt-client-id` を確認し、`abc123` を点灯する操作だけを承認します。**Reported power: on** と表示されることを確認します。画面にはツールが返した点灯状態だけが表示されます。呼び出しに失敗した場合や結果を読み取れない場合は、成功と判断しないでください。HTTP MCP クライアントから別途 `get_state` を呼び出し、`device_id` が `abc123`、`on` が `true` であることを確認します。
3. モデルに照明を消すよう依頼し、リクエストを拒否します。再度状態を読み取り、照明が点灯したままであることを確認します。

3 つのツールがすべて利用可能になるまで、サンプルは呼び出しを自動的に拒否します。一覧にないツールの呼び出しも拒否します。各 `mcp_approval_response` はリクエスト ID で対応する承認リクエストに関連付けられます。承認を有効にしたままにしてください。`allowed_tools` やルーティング引数だけでは認可を行えません。[Realtime のツールと承認](https://developers.openai.com/api/docs/guides/realtime-mcp)を参照してください。

## 接続とツール呼び出しのトラブルシューティング

| 現象 | 確認項目 |
| --- | --- |
| 認証情報のリクエストに失敗する | API キー、プロジェクトのモデル利用権限、ネットワーク接続、プロバイダーのリクエスト ID |
| マイクへのアクセスが拒否される | ブラウザの権限、オーディオデバイス、セキュアコンテキスト（HTTPS または localhost） |
| SDP 交換に失敗する | 認証情報の有効期限、HTTP ステータス、WebRTC 接続 |
| イベントを受信しても音声が聞こえない | リモート音声トラック、自動再生の許可、出力デバイス |
| `mcp_list_tools.failed` | 公開 HTTPS ルート、証明書チェーン、ゲートウェイ認証、`/mcp` エンドポイント |
| ツール呼び出しが進まない | リクエスト ID に対応する承認または拒否の応答 |
| `response.mcp_call.failed` またはツールエラー | デバイスの認可、MQTT での検出と接続、引数、実行結果 |
| モデルが成功を伝えても状態が変わらない | ツールの実行結果とデバイスの状態 |

診断にはイベントの種類とリクエスト ID を使用してください。認証情報、非公開の対話内容、マスキングしていないツール引数をログに記録しないでください。

## テスト環境のクリーンアップ

**Stop** をクリックしてマイクのトラックを解放し、データチャネルとピア接続を閉じます。接続の確立に失敗した場合もローカルのメディアリソースは解放されます。Node.js サーバー、シミュレーター、テスト用に起動したプラグインを停止します。一時的なゲートウェイルートを削除し、テスト用の認証情報を失効させます。

本番環境ではタイムアウトや切断を明示的に処理し、サーバー側でセッションの終了処理を追跡してください。タブを閉じたときのイベントだけに依存しないでください。
