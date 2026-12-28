<span id="gpt-realtime-overview"></span>

# Connect OpenAI Realtime to MQTT devices

Use OpenAI’s Realtime API to build a voice application. Start with a browser conversation, then use EMQX MCP Bridge to let the model request actions on MQTT devices.

## Choose an integration

| Goal | Guide |
| --- | --- |
| Test voice and approve a simulated device action | [Build a voice agent](./quick-start.md) |
| Verify MQTT device tools independently | [MCP Bridge quick start](../../mcp-bridge/quick-start.md) |
| Configure speech recognition, a language model, and speech synthesis separately | [Volcengine RTC](../volcengine-rtc/overview.md) |

The application server obtains a short-lived credential for the browser or exchanges the browser’s SDP offer with OpenAI. The browser streams audio directly to OpenAI over [WebRTC](https://developers.openai.com/api/docs/guides/voice-webrtc). EMQX neither hosts the model nor transports the audio.

```text
Audio:    Browser ↔ OpenAI Realtime (WebRTC)
Session:  Browser ↔ Application server ↔ OpenAI
Tools:    OpenAI ↔ HTTPS gateway ↔ EMQX MCP Bridge ↔ MQTT device
```

<span id="traditional-rtc-real-time-voice-pipelines-with-multiple-models"></span>

## Compare voice pipelines

A conventional pipeline transcribes speech, sends the text to a language model, and synthesizes speech from its response.

![Speech recognition, language model, and speech synthesis](./assets/traditional-models-pipeline.png)

<span id="gpt-realtime-unified-capabilities-in-a-single-model"></span>

A speech-to-speech model handles audio input and output directly. This simplifies integration and can reduce latency. Measure end-to-end latency with your network, audio devices, model, and tool calls.

![Speech-to-speech processing](./assets/diagram-speech-to-speech.png)

The Realtime API supports text and audio, interruptions, function calling, and remote MCP tools. Depending on your application, you can use WebRTC, WebSocket, or SIP. The Agents SDK can manage the conversation lifecycle. The quick start uses native browser WebRTC APIs to handle media and events directly.

## Authorize device actions

Use the application, gateway, and device to enforce which users can perform which actions on each device. A client ID in a prompt identifies the target but grants no permissions. Require [approval for tool calls](https://developers.openai.com/api/docs/guides/realtime-mcp) and read the device state after execution. A spoken reply or `response.done` event alone cannot confirm a state change.

## Prepare for the quick start

You need a browser with microphone access and an OpenAI project with access to a Realtime model. Keep the API key on the server. OpenAI sets its own usage limits and charges independently of your EMQX license.

Device control also requires a compatible bridge and an authenticated HTTPS `/mcp` endpoint accessible to OpenAI. MCP Bridge 1.0.15 cannot start on EMQX Enterprise 6.3.4. Check [plugin compatibility](../../mcp-bridge/quick-start.md) before configuring device access.
