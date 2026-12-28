---
title: Volcano Engine Speech Services
---

<span id="volcano-engine-speech-services"></span>

# Connect a voice agent through Volcengine RTC

Use Volcengine RTC to carry device audio, ASR to transcribe speech, and TTS to speak the agent's response. Add EMQX when the agent needs to call device tools or receive MQTT events.

**Scope:** an application integration around EMQX Enterprise. RTC, speech services, model inference, and application code run outside the broker. The EMQX demo uses the Volcengine `2024-12-01` API and a separate CustomLLM backend.

## Choose your starting point

| Your goal | Start here |
| --- | --- |
| Run the browser companion demo and control its simulated device | [Voice agent quick start](quick-start.md) |
| Add RTC to your own web application | [Install and test the integration](installation-and-testing.md) |
| Configure, start, update, or stop a provider session | [Volcengine API integration reference](api.md) |
| Provide voice conversation without device actions | [Voice conversation design](scenarios/voice-chat.md) |
| Execute device commands requested by voice | [Voice control design](scenarios/voice-control-hardware.md) |
| Announce an event received from a device | [Device-triggered announcement design](scenarios/device-triggered-voice.md) |

<span id="what-is-volcano-engine-speech-services"></span><span id="core-components"></span><span id="rtc-real-time-audio-and-video"></span><span id="asr-automatic-speech-recognition"></span><span id="tts-text-to-speech"></span>

## Understand the components

| Component | Responsibility | What you configure |
| --- | --- | --- |
| Device or browser RTC client | Capture the microphone; join a room; play remote audio | RTC SDK, room/user/token, media permissions |
| Volcengine RTC | Media transport and voice-session orchestration | RTC application, API credentials, service permissions |
| ASR | Convert incoming audio into text | Speech application, recognition mode, turn detection |
| LLM | Interpret text, generate replies, and select tools | Ark endpoint or CustomLLM URL and authentication |
| TTS | Convert the generated text into speech | Speech application, voice, compatible resource, synthesis settings |
| Application agent | Apply business logic and invoke MCP tools | Model credentials, device identity, tool policy, error handling |
| EMQX | Carry MQTT messages between the agent and devices | MQTT listeners, authentication, topic authorization |

The speech path and device path are separate:

```text
Speech:  browser → RTC → ASR → application agent → TTS → RTC → browser
Tools:   application agent ↔ MCP over MQTT ↔ EMQX ↔ device tools
Events:  device → MQTT → application agent → UpdateVoiceChat → RTC audio
```

<span id="llm-large-language-models"></span><span id="extended-capabilities"></span>

## Choose the model boundary

Use **CustomLLM** for the EMQX companion demo. Volcengine calls the application's public `/chat-stream` endpoint; the application calls the model and device tools, then returns streaming text. Model API credentials and the callback authentication secret have different purposes.

The backend can use a compatible hosted or local model and retrieve information from a private knowledge base. The application must implement retrieval and control access to that data.

Use **ArkV3** when Volcengine should call an Ark endpoint directly. This removes the demo's CustomLLM agent from the conversation path; it does not automatically preserve the demo's MCP tool calls. A different model endpoint alone does not implement device control.

The provider also offers interruption, subtitles, noise reduction, vision, and function-calling options. Enable only features supported by the selected model, SDK, and API version. Conversation storage and long-term memory belong to your application or configured provider service; EMQX does not add them to RTC sessions.

<span id="pricing"></span>

## Plan deployment and cost

- Keep RTC application keys and API signing credentials on the server. Return room tokens to authenticated clients for their assigned room and user.
- The CustomLLM callback must be reachable **from Volcengine**, over HTTPS. A Docker service name such as `app` is only reachable inside its Docker network.
- For a browser loaded over HTTPS, use HTTPS for the application/proxy and WSS for MQTT. Supply a microphone, speaker, and supported RTC client; optional camera tools also need camera permission.
- Check provider availability, concurrency, and billing before rollout. RTC, ASR/TTS, and model usage have separate costs. See [Volcengine pricing](https://www.volcengine.com/docs/6348/1392584); do not infer a free production allowance from a demo.
- The demo pins the legacy provider API. New provider applications may use `2025-06-01`, which changes application and resource configuration; follow the [provider migration guide](https://docs.volcengine.com/docs/real_time_communication/Migrationguide) before changing the version.

<span id="related-resources"></span>

## Continue

Run the [quick start](quick-start.md), or compare this pipeline with [GPT-Realtime](../gpt-realtime/overview.md).

[Volcengine conversational AI documentation](https://www.volcengine.com/docs/6348/1310537)
