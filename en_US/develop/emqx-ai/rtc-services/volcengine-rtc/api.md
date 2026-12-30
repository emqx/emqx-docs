---
title: API Reference
---

<span id="api-reference"></span>

# Volcengine Voice API Integration

Use these server-side operations to manage the voice task used by the EMQX companion demo. They belong to Volcengine, not to the EMQX Management API.

The demo uses API version `2024-12-01`, matching demo commit `58f15579ad0b7018383717d4c805e54de798f7ce`. Volcengine recommends its newer `2025-06-01` API for new integrations. Follow the [migration guide](https://docs.volcengine.com/docs/real_time_communication/Migrationguide) before changing API version or application/resource identifiers.

<span id="api-overview"></span><span id="response"></span><span id="response-2"></span>

## Request and Response Contract

Send a signed JSON `POST` to `https://rtc.volcengineapi.com`, with `Action` and `Version` query parameters. The demo uses V4 signing, service `rtc`, and region `cn-north-1` through `@volcengine/openapi`. Sign the exact body you send, using server-side credentials. See [provider signing](https://www.volcengine.com/docs/6369/67269).

| Action | Required Task Identity | Purpose |
| --- | --- | --- |
| `StartVoiceChat` | `AppId`, `RoomId`, `TaskId` | Submit a configured voice task |
| `UpdateVoiceChat` | Same three values | Interrupt, provide text/results, or update supported task settings |
| `StopVoiceChat` | Same three values | End the task and release its agent resources |

Check both HTTP status and `ResponseMetadata.Error`. Keep `ResponseMetadata.RequestId` for diagnosis. Do not require `Result` to equal `{}`: provider examples and operations vary, and a successful response can omit operation-specific result fields.

Start acceptance is not proof of room admission, working ASR, or audible output. Use provider task events and an end-to-end spoken turn. A lost HTTP response can leave the operation's outcome unknown; reconcile the known task before starting a duplicate or announcing success.

<span id="request-parameters"></span>

## StartVoiceChat

Endpoint: `POST https://rtc.volcengineapi.com?Action=StartVoiceChat&Version=2024-12-01`.

| Field | Type | Contract |
| --- | --- | --- |
| `AppId` | string | Required RTC application ID; matches the token's application |
| `RoomId` | string | Required room ID; matches the client's joined room |
| `TaskId` | string | Required application-assigned ID, unique within the AppId/RoomId combination; retain for update/stop |
| `AgentConfig` | object | Required agent and target-user configuration |
| `Config` | object | Required selected speech/model configuration |

<span id="agentconfig"></span>

### Agent Configuration

| Field | Type | Use |
| --- | --- | --- |
| `TargetUserId` | string array | Client's RTC UserId; the legacy API supports one target user, distinct from the agent. |
| `UserId` | string | Agent ID; choose distinct IDs across rooms in the same application where provider callbacks require uniqueness |
| `WelcomeMessage` | string | Optional opening speech |
| `EnableConversationStateCallback` | boolean | Request conversation-state callbacks |
| `AnsMode` | integer | Server noise reduction: 0 off, 1 light, 2 medium, 3 strong; choose for the actual audio environment |
| `VoicePrint` | object | Provider voiceprint configuration, including `Mode` and, where supported, `IdList`; consult its restrictions before combining with noise reduction |
| `IdleTimeout` | integer | Seconds to wait before stopping the task after the user specified by `TargetUserId` leaves the room. The default is 180 seconds. Billing continues during this interval. Call `StopVoiceChat` as soon as the session ends. |

The companion demo's default agent ID and room are intended for a single-scene example. A production proxy must allocate room/user/task identities and authorize who may access them.

<span id="config"></span>

### Session Configuration

`Config.ASRConfig`, `Config.TTSConfig`, and `Config.LLMConfig` select the speech/model pipeline described below. `Config.InterruptMode` is not the announcement priority used by UpdateVoiceChat:

| `Config.InterruptMode` | Behavior |
| --- | --- |
| `0` | Allow automatic voice interruption; ASR interruption settings refine the trigger. |
| `1` | Disable automatic voice interruption; voice received while the agent speaks is ignored by that mode. |

Use [manual interruption](#updatevoicechat) when the application must initiate it. Refer to [StartVoiceChat](https://docs.volcengine.com/docs/real_time_communication/StartAIconversationStartVoiceChat) for the complete version-specific contract and provider task callbacks.

<span id="request-parameters-1"></span><span id="response-1"></span>

## StopVoiceChat

Endpoint: `POST https://rtc.volcengineapi.com?Action=StopVoiceChat&Version=2024-12-01`.

The complete task-identification body is:

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id"
}
```

Send this from the trusted server using the same identifiers as StartVoiceChat. Check the response, then release client capture/room resources. If the request fails, still release local media and retain the task identity for cleanup retry. Closing the browser alone can leave the provider task active until its idle policy applies.

See [StopVoiceChat](https://www.volcengine.com/docs/6348/1404672) and the [client cleanup flow](installation-and-testing.md#stop-and-release-resources).

<span id="request-parameters-2"></span><span id="command-types"></span>

## UpdateVoiceChat

Endpoint: `POST https://rtc.volcengineapi.com?Action=UpdateVoiceChat&Version=2024-12-01`.

Every request requires `AppId`, `RoomId`, `TaskId`, and case-sensitive `Command`. Additional fields depend on the command:

| Command | Fields and Behavior |
| --- | --- |
| `interrupt` | Stop current agent output; lowercase spelling is required by the provider contract. |
| `function` | `Message` is an escaped JSON string containing `ToolCallID` and `Content`; the ID must match the received function call. |
| `ExternalTextToSpeech` | Required `Message` and `InterruptMode`; speak supplied text |
| `ExternalPromptsForLLM` | Required `Message`; add context for the next spoken turn without an immediate reply |
| `ExternalTextToLLM` | Text via `Message`, or image input via `ImageConfig`; requires the matching priority and provider image parameters |
| `FinishSpeechRecognition` | End speech recognition for the current turn and trigger the next turn. |
| `UpdateParameters` | `Parameters` contains only provider-supported mutable settings; consult their effect timing |
| `SetTTSContext` | `Message` carries provider-specific encoded TTS context; requires compatible TTS configuration |
| `AudioCtrl` | `AudioConfig.Action` selects `pause` or `play` for the current turn, subject to provider restrictions |
| `UpdateVoicePrintSV` | Update voiceprint noise suppression. Requires `VoicePrint.Mode` set to `1` in `StartVoiceChat`. |
| `UpdateFarfieldConfig` | Update far-field voice suppression. Requires a Doubao Speech large model for speech recognition or voice cloning. |

The companion proxy forwards only `StartVoiceChat`, `StopVoiceChat`, and `GetAccessInfo`. Implement a separately authorized route for these updates; do not add an unrestricted signing proxy.

<span id="interruptmode-priority"></span>

### Announcement Priority

For `ExternalTextToSpeech` and supported `ExternalTextToLLM` requests, `InterruptMode` is required:

| Value | Behavior |
| --- | --- |
| `1` | Terminate the current interaction and execute immediately |
| `2` | Wait for the current interaction to finish. |
| `3` | Drop the request while an interaction is in progress. |

The provider recommends announcements of no more than 200 characters to limit synthesis latency; this is guidance, not a hard limit. Use [device-triggered announcements](scenarios/device-triggered-voice.md) to define application retry and deduplication behavior.

<span id="examples"></span>

### Request Examples

Manual interruption:

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "interrupt"
}
```

An announcement that waits for the current interaction:

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "ExternalTextToSpeech",
  "Message": "Device demo-light has completed its self-test.",
  "InterruptMode": 2
}
```

Return a provider function result:

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "function",
  "Message": "{\"ToolCallID\":\"replace-with-received-call-id\",\"Content\":\"The light state is on.\"}"
}
```

This provider function-result API is distinct from the companion agent's internal MCP request/result exchange. See [UpdateVoiceChat](https://docs.volcengine.com/docs/real_time_communication/UpdateVoiceChat) for complete command-specific fields, including image, configuration, audio, and announcement metadata.

<span id="configuration-details"></span>

## Configure ASR, TTS, and the Model

Keep provider field casing intact. The demo's `runtimeConfig` is an application schema that its scene loader translates into provider fields; it is not identical to the provider request body.

<span id="asrconfig"></span>

### ASR Configuration

| Configuration | Purpose and Constraint |
| --- | --- |
| `Provider` / `ProviderParams` | Select the speech provider and its required resource credentials. |
| `ProviderParams.AppId` | Speech application; distinct from the RTC application |
| `Mode`, `Cluster` | Model/service selection; the pinned demo uses `smallmodel` and `volcengine_streaming_common`, which must be enabled for your account. |
| `AccessToken`, `ApiResourceId`, `StreamMode` | Additional parameters for supported large-model ASR configurations; obtain current values from the provider |
| `context`, `boosting_table_id`, `correct_table_id` | Model-specific hotword and correction settings |
| `VADConfig` | Turn-end configuration, including `SilenceTime`; supported extra VAD fields depend on model/version |
| `VolumeGain` | Input gain; tune against actual capture volume |
| `TurnDetectionMode` | Automatic or application-controlled turn triggering |
| `InterruptConfig` | `InterruptSpeechDuration` and `InterruptKeywords`; their interaction depends on the chosen interruption mode |

The source demo's 600 ms silence threshold, gain 0.5, and 400 ms interruption threshold are specific to the demo. The provider defaults may differ. Do not transfer small-model settings wholesale to a newer ASR resource. Keep advanced VAD options such as `SpeechTime`, `PrefixTime`, `SuffixTime`, `Sensitivity`, and `AIVAD` only when supported by the selected service. Use the provider [ASR configuration guide](https://docs.volcengine.com/docs/real_time_communication/StartAIconversationStartVoiceChat) and its versioned API for current fields.

<span id="ttsconfig"></span>

### TTS Configuration

The demo translates these settings into `TTSConfig.ProviderParams`:

| Setting | Provider Body Location |
| --- | --- |
| TTS application/token/cluster | `app.appid`, `app.token`, and applicable `app.cluster` |
| Voice | `audio.voice_type`; select a voice compatible with `ResourceId` |
| Standard-mode speech/pitch/volume | `audio.speed_ratio`, `audio.pitch_ratio`, `audio.volume_ratio` |
| Demo `bigtts` mode | `audio.speech_ratio`, `audio.pitch_rate`, `audio.volume_ratio` |
| Demo `bidirection` mode | `audio.speech_rate` and the fields emitted by the scene loader |
| Emotion | `audio.emotion` and `audio.emotion_strength`, only for a compatible voice/model |
| Resource and additional behavior | `ResourceId`, mode-specific additions, and `TTSConfig.IgnoreBracketText` at the parent level |

`ttsConfig.Mode` changes the demo's field mapping; it does not automatically select the right provider, voice, or resource. The pinned example uses the legacy standard voice `BV033_streaming`. Do not reuse its values or ranges for a different TTS generation. Choose the resource and fields together using [provider TTS configuration](https://docs.volcengine.com/docs/real_time_communication/ConfigureTextToSpeechTTS) and the [voice catalog](https://www.volcengine.com/docs/6561).

<span id="llmconfig"></span>

### LLM Configuration

| Field | Purpose |
| --- | --- |
| `Mode` | `CustomLLM` for your callback service; `ArkV3` for a provider-hosted endpoint |
| `Url` / `APIKey` | CustomLLM callback HTTPS URL and callback authentication key |
| `EndPointId` | Ark endpoint identifier for this legacy API |
| `ModelName` | Model name forwarded to the custom service where supported |
| `SystemMessages` | System instruction strings |
| `UserPrompts` | Initial history with `Role` / `Content` entries |
| `Temperature`, `TopP`, `MaxTokens` | Model generation controls; supported ranges depend on model/provider |
| `HistoryLength` | Retained conversation history, constrained by model context size |
| `EnableRoundId` | Request provider round identifiers |
| `VisionConfig` | Enable supported visual input and snapshot configuration. |
| `Custom` | JSON-encoded application data passed to the custom backend |

A minimal CustomLLM configuration object is:

```json
{
  "Mode": "CustomLLM",
  "Url": "https://voice-demo.example.com/chat-stream",
  "APIKey": "replace-with-callback-secret",
  "ModelName": "qwen-flash",
  "Custom": "{\"device_id\":\"web-ui-hardware-controller/demo\"}"
}
```

The corresponding Ark object uses `Mode: "ArkV3"` and `EndPointId`. In the demo configuration file, the spelling is `llmConfig.EndpointId`; its loader produces provider `EndPointId`. The demo's generation values (0.5 temperature, 0.9 top-p, 256 tokens, 15 history turns) are explicit application settings, not universal provider defaults.

<span id="customllm-callback"></span><span id="callback-flow"></span><span id="request-format"></span><span id="response-format"></span>

## Implement the CustomLLM Callback

The provider sends a POST containing model conversation input to `LLMConfig.Url`. Authenticate its bearer key before processing. The application must expose this route over public HTTPS and return a streamed completion; a Docker-only address is not reachable by the provider.

Example request body shape:

```json
{
  "messages": [{"role": "user", "content": "What is the light state?"}],
  "stream": true,
  "model": "qwen-flash",
  "custom": {"device_id": "web-ui-hardware-controller/demo"}
}
```

Custom metadata is not a universally top-level `device_id` contract. The pinned demo accepts top-level `device_id` and parses `custom` as an object or encoded JSON; its agent uses the resolved ID. Authorize that identity against the session rather than trusting arbitrary callback content.

Return `Content-Type: text/event-stream`, with JSON completion chunks in `data:` events, a blank line between events, and a final `[DONE]` marker:

```text
data: {"id":"demo-1","object":"chat.completion.chunk","model":"qwen-flash","created":1704355200,"choices":[{"index":0,"delta":{"content":"The light is on."},"finish_reason":null}]}

data: {"id":"demo-1","object":"chat.completion.chunk","model":"qwen-flash","created":1704355200,"choices":[{"index":0,"delta":{},"finish_reason":"stop"}]}

data: [DONE]
```

This is the application/provider streaming contract, not an EMQX MQTT acknowledgment. Ensure the ingress does not buffer the stream, and preserve errors/timeouts for diagnosis. See [CustomLLM requirements](https://www.volcengine.com/docs/6348/1399966).

<span id="rtc-token"></span><span id="token-structure"></span><span id="token-privileges"></span><span id="validity"></span><span id="example"></span>

## RTC Tokens

The pinned helper serializes version `001`, a 24-character AppId, and a base64 binary payload containing the room/user, issue/expiry data, privileges, and HMAC-SHA256 signature. Use the helper or provider library rather than manually assembling that format.

`PrivPublishStream` grants the helper's publish privileges; `PrivSubscribeStream` grants subscription. The demo sets both privilege and token expiry to 24 hours from issuance. Refresh expired tokens and keep the token identity consistent with the joined room/user. See the [server-side token example](installation-and-testing.md#generate-room-tokens-and-sign-calls).

<span id="error-codes"></span><span id="response-format-1"></span><span id="common-error-codes"></span><span id="business-error-codes"></span><span id="related-resources"></span>

## Diagnose Provider Errors

| Failure Class | Examples to Recognize | Check Next |
| --- | --- | --- |
| Missing/invalid request | `MissingParameter`, `InvalidParameter`, `MissingRequestInfo` | Required fields, casing, model/resource-specific body |
| Signing/identity | `InvalidTimestamp`, `InvalidAuthorization`, `InvalidCredential`, `InvalidAccessKey`, `SignatureDoesNotMatch`, `InvalidSecretToken` | Clock, AK/SK, or STS credentials, exact signing inputs |
| Permission | `AccessDenied` | API role and cross-service authorization |
| Endpoint/version | `ServiceNotFound`, `InvalidActionOrVersion` | Host, action, selected API version |
| Throttling | `FlowLimitExceeded` | Account rate/concurrency limits and bounded retry policy |
| Temporary provider failure | `InternalError`, `InternalServiceError`, `ServiceUnavailableTemp`, `InternalServiceTimeout` | Request ID, provider status, ambiguous task outcome before retry |
| Room/task/token mismatch | Room missing, task missing/already started, invalid token | Current AppId/RoomId/TaskId and client token identity/expiry |

Preserve the actual error code and message instead of assuming every service emits the same business-error spelling or HTTP mapping. Never log signing keys, RTC tokens, or callback keys. The [provider common error reference](https://www.volcengine.com/docs/6369/68677) and [client troubleshooting](installation-and-testing.md#troubleshoot-by-checkpoint) provide the next diagnostic step.

[Volcengine voice API documentation](https://www.volcengine.com/docs/6348/1315560)
