---
title: Build a Real-Time Voice Agent with EMQX + Volcano Engine RTC
---

<span id="build-a-real-time-voice-agent-with-emqx-volcano-engine-rtc"></span>

# Build a voice agent with Volcengine RTC

Run the EMQX companion demo, speak to its browser device, and verify one device tool changes the displayed state. The demo combines Volcengine RTC, ASR/TTS, a CustomLLM agent, and MCP over MQTT.

This guide targets EMQX Enterprise 6.3.4 and uses demo commit `58f15579ad0b7018383717d4c805e54de798f7ce` with Volcengine API `2024-12-01`. This is an integration demo with external, billable services. A successful local startup alone does not validate voice or device control.

Watch the [demo video](https://www.bilibili.com/video/BV1P2WTzBEu4/) to see the full effect.

<span id="prerequisites"></span><span id="_1-docker-environment"></span><span id="_2-mqtt-broker"></span><span id="_3-llm-api-key"></span><span id="enable-alibaba-cloud-bailian"></span><span id="create-an-api-key"></span><span id="_4-volcano-engine-credentials"></span><span id="permission-configuration"></span><span id="quickly-retrieve-parameters"></span><span id="_5-network-requirements"></span>

## Before you begin

Prepare Docker with Compose, Git, a browser with microphone and speakers, and the following services:

| Service | Required setup |
| --- | --- |
| EMQX | A broker reachable by the app container over MQTT and by the browser over WebSocket; [install EMQX](../../../../get-started/deploy/install-enterprise.md) or use [EMQX Cloud](https://docs.emqx.com/en/cloud/latest/) |
| Model inference | A Bailian/DashScope API key for the demo's `qwen-flash` model, or an OpenAI-compatible model endpoint/key/model combination |
| Volcengine RTC | RTC application ID/key and API signing credentials |
| Volcengine speech | Enabled ASR and TTS applications, TTS token and matching voice resource |
| Provider permissions | Cross-service authorization and permission to start/stop voice tasks |
| Callback ingress | A public HTTPS URL ending in `/chat-stream`, forwarding to the app service with SSE buffering disabled |

Use the [Bailian key console](https://bailian.console.aliyun.com/#/api-key) for model credentials. For Volcengine, enable [RTC](https://console.volcengine.com/rtc), [speech services](https://console.volcengine.com/speech/app), and [cross-service authorization](https://console.volcengine.com/rtc/aigc/iam); obtain signing credentials from [key management](https://console.volcengine.com/iam/keymanage/). A sub-account also needs delegated API permissions. See the [provider prerequisites](https://www.volcengine.com/docs/6348/1315561) for account-specific steps.

Copy the RTC AppId and AppKey from the [RTC application list](https://console.volcengine.com/rtc/aigc/listRTC). Enable streaming speech recognition and speech synthesis in the speech console. Record each application ID, the TTS token, and the resource ID for the chosen voice. You can also run the [provider demo](https://console.volcengine.com/rtc/aigc/run) and compare its API configuration with your settings.

Use a dedicated test identity and broker. Protect the demo proxy: it signs provider calls and returns RTC room tokens, and its supplied HTTP routes do not authenticate callers. Keep it local for this tutorial. A shared deployment needs application authentication and room/device authorization in front of those routes.

<span id="architecture-overview"></span><span id="components"></span><span id="communication-flow"></span><span id="quick-tutorial-voice-interaction-device-control-demo-in-10-minutes"></span><span id="step-1-get-the-code"></span>

## 1. Get the pinned demo

Run on the Docker host, in a new directory:

```bash
git clone --branch volcengine/rtc https://github.com/emqx/mcp-ai-companion-demo.git
cd mcp-ai-companion-demo
git checkout 58f15579ad0b7018383717d4c805e54de798f7ce
cp app/.env.example app/.env
cp volc-server/.env.example volc-server/.env
chmod 600 app/.env volc-server/.env
printf '%s\n' '.env' '.env.*' 'uploads/' >> app/.dockerignore
```

Before building, check that `app/.dockerignore` excludes environment files and uploads so that credentials and photos stay out of the image. Compose loads `app/.env` at runtime through `env_file`.

The three Compose services have different jobs.

| Service | Host endpoint | Role |
| --- | --- | --- |
| `web` | `http://localhost:8080` | Browser device and MCP server; container HTTP port is **80** |
| `app` | `http://localhost:8081/chat-stream` | CustomLLM callback, model inference, and MCP client |
| `volc-server` | `http://localhost:3002` | RTC token generation and signed provider calls |

Audio travels between the browser and Volcengine. Volcengine calls the agent callback; the agent invokes browser device tools through EMQX over MQTT.

The Compose file uses fixed container names `mcp-web`, `mcp-app`, and `mcp-volc-server`. Use a host where those names and ports are free. For the local demo, change each published mapping to a loopback binding (`127.0.0.1:8080:80`, `127.0.0.1:8081:8081`, and `127.0.0.1:3002:3002`) in `docker/docker-compose.web-volc.yml`. Configure the HTTPS ingress to reach the app's loopback port on that host.

```mermaid
sequenceDiagram
    participant B as Browser
    participant P as volc-server
    participant R as Volcengine RTC
    participant A as app
    participant M as EMQX
    B->>P: POST /getScenes
    P-->>B: RTC Token
    B->>R: Join room and publish audio
    B->>P: StartVoiceChat
    P->>R: Signed StartVoiceChat
    R->>A: POST /chat-stream
    A->>M: MCP tool call
    M->>B: MCP tool call
    B-->>M: Tool result
    M-->>A: Tool result
    A-->>R: SSE
    R-->>B: TTS audio
```

<span id="use-other-model-services-optional"></span><span id="step-2-configure-environment-variables"></span><span id="_2-1-configure-the-app-service-ai-agent-backend"></span>

## 2. Configure the agent and broker

Edit `app/.env`. Replace the example values:

```dotenv
DASHSCOPE_API_KEY=replace-with-model-service-key
LLM_MODEL=qwen-flash
CUSTOM_LLM_API_KEY=replace-with-a-random-callback-secret
MQTT_BROKER_HOST=emqx.example.com
MQTT_BROKER_PORT=1883
MQTT_USERNAME=voice-demo-agent
MQTT_PASSWORD=replace-with-agent-mqtt-password
PHOTO_UPLOAD_DIR=uploads
```

Generate the callback secret locally, for example with `openssl rand -hex 32`. Put the same value in `VOLC_LLM_API_KEY` in the next step. Keep these files out of source control.

`MQTT_BROKER_HOST` is resolved **inside the app container**. On Docker Desktop, `host.docker.internal` can reach a broker running on the host. On Linux, use a reachable broker address or explicitly configure a host-gateway mapping. `localhost` inside this container refers to the app container, not your EMQX host.

For another compatible model service, set `LLM_API_BASE`, `LLM_API_KEY`, and `LLM_MODEL` in `app/.env`. `LLM_API_KEY` takes precedence over `DASHSCOPE_API_KEY`. Verify the selected provider supports the model and tool workflow; changing these fields does not configure Volcengine speech services. The photo/vision tool has separate model requirements, so begin with volume or expression control.

<span id="_2-2-configure-the-volc-server-service-volcano-engine-proxy"></span><span id="_2-3-configure-the-web-service-frontend-ui"></span><span id="configuration-mapping-summary"></span>

## 3. Configure Volcengine and the callback

Edit `volc-server/.env`:

```dotenv
VOLC_ACCESS_KEY_ID=replace-with-access-key-id
VOLC_SECRET_KEY=replace-with-signing-secret
VOLC_RTC_APP_ID=replace-with-rtc-app-id
VOLC_RTC_APP_KEY=replace-with-rtc-app-key
VOLC_ASR_APP_ID=replace-with-asr-app-id
VOLC_TTS_APP_ID=replace-with-tts-app-id
VOLC_TTS_APP_TOKEN=replace-with-tts-token
VOLC_TTS_RESOURCE_ID=replace-with-resource-for-selected-voice
VOLC_LLM_URL=https://voice-demo.example.com/chat-stream
VOLC_LLM_API_KEY=replace-with-the-same-random-callback-secret
```

`VOLC_LLM_URL` is called by **Volcengine's cloud service**. Neither `http://app:8081/chat-stream` nor `localhost` is a usable cloud callback address. Use a publicly reachable HTTPS ingress with a valid full certificate chain. Preserve streaming responses and the final `data: [DONE]` event.

Keep provider/model/signing secrets server-side. Only the CustomLLM callback secret is shared between `app` and `volc-server`; it authenticates inbound callbacks, while the model key authorizes outbound inference.

Non-secret settings live in `volc-server/src/config.ts`. Confirm `llmConfig.Mode` is `CustomLLM`, and select compatible ASR/TTS settings. The default demo voice and provider resource must match the services enabled on your account. See [configuration reference](api.md#configure-asr-tts-and-the-model).

The browser proxy URL is a **build-time** setting. For the local demo, retain `http://localhost:3002`. For a remote deployment, set `VITE_AIGC_PROXY_HOST` to the browser-reachable authenticated HTTPS proxy URL before building. An HTTPS page also needs WSS for its MQTT connection.

<span id="step-3-start-the-services"></span><span id="_4-1-open-the-web-ui"></span><span id="_4-2-configure-mqtt-connection-first-use"></span>

## 4. Start the services

From the repository root:

```bash
docker compose -f docker/docker-compose.web-volc.yml up --build -d
docker compose -f docker/docker-compose.web-volc.yml ps
docker compose -f docker/docker-compose.web-volc.yml logs --tail=100 app volc-server
```

Open `http://localhost:8080`. In the browser device's settings, configure its own EMQX WebSocket connection, for example `ws://localhost:8083/mqtt` when EMQX runs on the browser's host. Use the device's MQTT credentials, click **Save**, then click **Confirm**. The page reloads and connects automatically.

The browser's address and the app container's broker address may differ. The browser uses WebSocket/WSS, not the MQTT TCP port. Its generated device ID starts with `web-ui-hardware-controller/`; the agent must discover that same device through MCP over MQTT.

<span id="step-4-validate-functionality"></span><span id="_4-3-start-voice-interaction"></span><span id="_4-4-success-criteria"></span><span id="_4-5-partial-feature-test"></span>

## 5. Verify voice and a device action

1. Click the microphone control and grant microphone access.
2. Say “Hello” and confirm both recognized speech and an audible reply. Room admission alone is not enough.
3. Say “Set the volume to 50 percent.” Confirm the device UI reflects the change and the agent receives the tool result.
4. Request an expression change and confirm the intended device changes, if that tool is enabled.
5. (Optional) Allow camera access and photograph a non-sensitive object. Successful capture alone does not confirm upload or recognition.

   The default web service does not forward photo requests to `app`. To test recognition, configure the web reverse proxy to route `/api/upload` and `/api/download/{file_id}` to `app:8081`. Authenticate uploads and provide the model with a protected, time-limited download URL. Do not expose the demo endpoints directly. Set `DASHSCOPE_API_KEY` in `app/.env` to a DashScope key with access to `qwen-vl-plus`, then recreate the `app` container. The vision tool ignores `LLM_API_KEY`.

If the callback is not publicly reachable, you can still inspect the UI, MQTT connection, and local model/tool APIs. That is a partial test; it does not validate the RTC voice conversation. A direct `/chat-stream` test can invoke a paid model and device tools, so use the same disposable demo and controlled request as the voice test.

<span id="llm-configuration"></span>

## Use Ark without the CustomLLM agent

Create an inference endpoint in the [Ark console](https://console.volcengine.com/ark) and copy its ID.

For a provider-only voice test, edit the existing `llmConfig` object in `volc-server/src/config.ts`:

```typescript
llmConfig: {
  Mode: 'ArkV3',
  EndpointId: 'replace-with-ark-endpoint-id',
  SystemMessage: 'You are a concise voice assistant.',
  HistoryLength: 5,
},
```

Use the exact capitalization shown. If all services are running, end the session in the browser and confirm that `StopVoiceChat` succeeded before stopping `app`. Starting only `volc-server` and `web` leaves an existing `app` running.

```bash
docker compose -f docker/docker-compose.web-volc.yml stop app
docker compose -f docker/docker-compose.web-volc.yml up --build -d volc-server web
```

This path can validate provider conversation with a suitable Ark endpoint. It bypasses the CustomLLM agent and its MCP device tools. Restore `CustomLLM` and the complete configuration before testing device control again.

<span id="faq-and-troubleshooting"></span><span id="common-issues"></span><span id="service-startup-issues"></span><span id="volcano-engine-service-issues"></span><span id="llm-request-issues"></span><span id="mcp-tool-invocation-issues"></span><span id="mqtt-connection-issues"></span><span id="viewing-logs"></span>

## Troubleshoot by checkpoint

| Symptom | Check | Recovery signal |
| --- | --- | --- |
| Container cannot start | Port/container-name conflicts; required `.env` files | All three expected services are running |
| Browser cannot reach proxy | `VITE_AIGC_PROXY_HOST`, published port, HTTPS mixed content | `/getScenes` returns the configured scene |
| Browser cannot connect to EMQX | WS/WSS listener, `/mqtt` path, device credentials and authorization | Device connects and publishes MCP presence |
| Agent cannot find tools | App container broker route, credentials, discovery and exact device ID | Intended device's tools are listed |
| Voice remains in preparing state | Provider API error, permissions, enabled services, quota and model resource | StartVoiceChat succeeds for the intended room/task |
| Callback rejected or unreachable | Both callback secrets, public URL including `/chat-stream`, certificate chain, SSE forwarding | Application receives the authorized callback and streams a response |
| Speech recognized but no answer | Model credentials/access and application logs | Model response reaches the callback stream |
| Text response but no sound | TTS resource/voice match, remote audio subscription, playback permission | Audible reply on the selected device |
| Camera tool fails | Browser permission, upload route, separate vision model requirements | Capture completes and the tool returns a usable result |

Inspect only the relevant logs; remove credentials, tokens, transcripts, and image data before sharing them. For SDK-level checks see [install and test](installation-and-testing.md#troubleshoot-by-checkpoint).

<span id="configuration-adjustments"></span><span id="port-conflicts"></span><span id="enable-https-production"></span><span id="build-images-separately"></span><span id="performance-optimization"></span>

## Change ports or terminate TLS

Keep host and container ports distinct. For example, a web host-port change is `127.0.0.1:8888:80`; the container still listens on port 80. If the proxy host port changes, update `VITE_AIGC_PROXY_HOST` and rebuild `web`.

Prefer HTTPS termination at a configured ingress. If using the app's direct TLS option instead, mount certificate files into the container and set **Compose interpolation** variables `APP_SSL_CERTFILE` and `APP_SSL_KEYFILE` to the container paths. The Compose `environment` entries override values from `app/.env`, including an empty interpolation default. Setting the `.env` entries alone does not enable direct TLS. Keep `/chat-stream` on `VOLC_LLM_URL`.

For isolated builds, use `docker compose -f docker/docker-compose.web-volc.yml build app volc-server web` so the repository's build contexts and arguments remain consistent. Measure actual model, speech, and MQTT latency before changing VAD, voice, or model settings.

<span id="step-5-stop-the-services"></span>

## Stop and clean up

Stop the voice session through the browser control first. Confirm `StopVoiceChat` completes for the active room/task; simply closing the page or stopping Docker is not a reliable provider cleanup check. If the browser lost the session, recover the task identifiers from the proxy's logs and use [StopVoiceChat](api.md#stopvoicechat).

Then run from the same checkout:

```bash
docker compose -f docker/docker-compose.web-volc.yml down
```

Remove the temporary HTTPS route and demo credentials, and delete unneeded photo uploads and test configuration. Retain only redacted diagnostic evidence. Continue with [your own RTC client](installation-and-testing.md) or the [voice control design](scenarios/voice-control-hardware.md).
