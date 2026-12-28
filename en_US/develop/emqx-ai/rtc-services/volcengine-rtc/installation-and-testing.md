---
title: Installation and Testing
---

<span id="installation-and-testing"></span>

# Install and Test a Volcengine RTC Client

Add a web client to the companion demo's RTC proxy. Join the configured room, publish microphone audio, start the voice task, and verify an audible response before adding device tools.

This guide uses `@volcengine/rtc` 4.67.8 and the [pinned companion demo](quick-start.md). The proxy endpoints below belong to that application, not to the EMQX Management API. For native or embedded platforms, use the SDK entries later on this page.

<span id="install-the-sdk"></span>

<span id="prepare-the-server-and-browser"></span>

## Prerequisites

Complete the [provider credentials and callback setup](quick-start.md#before-you-begin). Run one test client against the demo's single shared scene. A multi-user application must allocate and authorize separate room/user/task identities per session.

| Server Secret | Purpose |
| --- | --- |
| RTC `AppKey` | Sign room tokens for the selected application, room, and user |
| `AccessKeyId` / `SecretKey` | Sign provider Start/Stop/Update requests |
| ASR/TTS application settings and token | Select and authorize speech services. |
| CustomLLM callback key | Authenticate provider callbacks to the agent |

Do not send these secrets to a browser. The demo proxy returns an RTC token and room metadata; protect that endpoint before using it outside a local test.

Use HTTPS or localhost for browser media access. Install the SDK in an existing browser application with a JavaScript bundler:

```bash
npm install @volcengine/rtc@4.67.8
```

<span id="authentication-proxy-service"></span><span id="example-api-design"></span><span id="_1-get-scene-configuration"></span>

## Use the Proxy's Actual Routes

| Request | Body | Result |
| --- | --- | --- |
| `POST /getScenes` | `{}` | `Result.scenes[]`, each containing `scene` and `rtc` |
| `POST /proxy?Action=StartVoiceChat&Version=2024-12-01` | `{"SceneID":"...","LLMCustom":{"device_id":"..."}}` | Provider response envelope; inspect HTTP status and `ResponseMetadata.Error` |
| `POST /proxy?Action=StopVoiceChat&Version=2024-12-01` | `{"SceneID":"..."}` | Provider response envelope |

`rtc` contains `AppId`, `RoomId`, `UserId`, and `Token`; `scene.id` identifies the server-side scene. `LLMCustom` is optional and becomes the provider's JSON-encoded `LLMConfig.Custom`. For device tools, pass the actual MCP device ID from your authorized application session.

The demo does not implement `/api/scenes`, `/api/voice/start`, or `/api/voice/stop`. It also does not forward `UpdateVoiceChat`; add a controlled server-side operation for interruptions or announcements that need that API.

<span id="web-integration"></span><span id="basic-integration-flow"></span><span id="_2-create-the-rtc-engine"></span><span id="_3-register-event-listeners"></span><span id="_4-join-the-room"></span><span id="_5-start-the-microphone-and-publish-audio"></span><span id="_6-start-voice-session"></span><span id="receiving-remote-audio-streams"></span>

## Connect, Publish, and Start a Voice Task

[Call Flow](https://lf3-static.bytednsdoc.com/obj/eden-cn/UJjvKJ%5BY/ljhwZthlaukjlkulzlp/1310560_plantuml_diagram2.png) · [Web integration](https://www.volcengine.com/docs/6348/1310560)

Add this function to your browser application. Call it from a user gesture, passing an existing `<audio controls autoplay>` element. Keep the returned cleanup function for your Stop button.

```javascript
import VERTC, { MediaType, RoomProfileType, StreamIndex } from '@volcengine/rtc';

export async function connectVoice(audioElement, deviceId) {
  const proxy = 'http://localhost:3002';
  let engine;
  let sceneId;
  let startAttempted = false;

  async function post(path, body = {}) {
    const response = await fetch(proxy + path, {
      method: 'POST',
      signal: AbortSignal.timeout(15000),
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(body),
    });
    const data = await response.json();
    if (!response.ok || data.ResponseMetadata?.Error) {
      throw new Error(data.ResponseMetadata?.Error?.Message || `HTTP ${response.status}`);
    }
    return data;
  }

  async function stop() {
    let providerError;
    if (startAttempted) {
      try {
        await post('/proxy?Action=StopVoiceChat&Version=2024-12-01', { SceneID: sceneId });
        startAttempted = false;
      } catch (error) {
        providerError = error;
      }
    }
    if (engine) {
      try { await engine.unpublishStream(MediaType.AUDIO); } catch {}
      try { await engine.stopAudioCapture(); } catch {}
      try { await engine.leaveRoom(); } catch {}
      VERTC.destroyEngine(engine);
      engine = undefined;
    }
    audioElement.srcObject = null;
    if (providerError) throw providerError;
  }

  try {
    const data = await post('/getScenes');
    const selected = data.Result?.scenes?.[0];
    if (!selected) throw new Error('No RTC scene is available');
    sceneId = selected.scene.id;
    const { AppId, RoomId, UserId, Token } = selected.rtc;
    engine = VERTC.createEngine(AppId);
    engine.on(VERTC.events.onError, event => console.error('RTC error', event.errorCode));
    engine.on(VERTC.events.onRoomBinaryMessageReceived, event => {
      // Decode event.message with the provider/demo TLV parser for subtitles/status.
      console.debug('RTC binary message received', event.message.byteLength);
    });
    engine.on(VERTC.events.onUserPublishStream, async event => {
      try {
        await engine.subscribeStream(event.userId, event.mediaType);
        const track = engine.getRemoteStreamTrack(
          event.userId, StreamIndex.STREAM_INDEX_MAIN, 'audio'
        );
        if (track) {
          audioElement.srcObject = new MediaStream([track]);
          await audioElement.play();
        }
      } catch (error) {
        console.error('Remote audio subscription/playback failed', error);
      }
    });
    await engine.joinRoom(Token, RoomId, { userId: UserId }, {
      isAutoPublish: false,
      isAutoSubscribeAudio: false,
      roomProfileType: RoomProfileType.chat,
    });
    await engine.startAudioCapture();
    await engine.publishStream(MediaType.AUDIO);
    const request = { SceneID: sceneId };
    if (deviceId) request.LLMCustom = { device_id: deviceId };
    startAttempted = true;
    await post('/proxy?Action=StartVoiceChat&Version=2024-12-01', request);
    return stop;
  } catch (error) {
    try { await stop(); } catch (cleanupError) {
      throw Object.assign(new Error('Start failed and cleanup needs retry', { cause: error }), {
        cleanupError, sceneId, retryStop: stop,
      });
    }
    throw error;
  }
}
```

For an HTTPS application, replace the proxy address with your authenticated HTTPS application endpoint. Handle an audio `play()` rejection by showing a Play control. Do not treat binary RTC messages as plain JSON; the demo contains a TLV parser for subtitles and status.

The example above logs only the message size. To display subtitles, pass `event.message` to `parseAigcBinaryMessage` in `web/src/utils/aigcMessages.ts`. For messages of type `subv`, render the `text` fields in `payload.data`. The parser uses `web/src/utils/tlv.ts`.

Prevent concurrent starts and save the returned cleanup function. Each proxy request in this example times out after 15 seconds. A timed-out start request may still have created a task. If automatic cleanup also fails, save `sceneId` and `retryStop` from the error. Confirm that the proxy still maps the scene to the original room and task, then call `await error.retryStop()` before starting another session.

<span id="generating-an-rtc-token"></span><span id="calling-volcano-engine-openapi"></span>

## Generate Room Tokens and Sign Calls

The demo's server-side `AccessToken` helper supports this usage:

```typescript
import { AccessToken } from './lib/token';

const token = new AccessToken(appId, appKey, roomId, userId);
const expiresAt = Math.floor(Date.now() / 1000) + 24 * 3600;
token.addPrivilege('PrivPublishStream', expiresAt);
token.addPrivilege('PrivSubscribeStream', expiresAt);
token.expireTime(expiresAt);
const serializedToken = token.serialize();
```

This is an integration fragment for the demo's server; the variables come from your application session and server configuration. The demo sets a 24-hour expiry and refreshes the token when preparing a scene. It is not a universal provider token default. Keep the token's AppId/RoomId/UserId consistent with the SDK's join request and choose an expiry appropriate to your application.

Use `@volcengine/openapi` and its `Signer` to sign provider requests server-side with service `rtc`, region `cn-north-1`, and the chosen API version. The demo's `handlers.ts` signs the same JSON body it sends. Never reproduce provider signing with browser credentials. See [API contracts](api.md) and [provider signing](https://www.volcengine.com/docs/6369/67269).

<span id="ai-noise-reduction-optional"></span>

## Add Optional Noise Reduction

The web SDK includes `@volcengine/rtc/extension-ainr`. In your client integration, register the extension and test its support before enabling it:

```javascript
import RTCAIAnsExtension, { AnsMode } from '@volcengine/rtc/extension-ainr';

const extension = new RTCAIAnsExtension();
engine.registerExtension(extension);
if (await extension.isSupported()) {
  await extension.setAnsMode(AnsMode.MEDIUM);
  extension.enable();
}
```

Here `engine` is the RTC instance created by your application. Tune the client extension and server-side `AgentConfig.AnsMode` against real audio conditions; they operate at different points in the media path. Check provider restrictions when combining voiceprint processing and noise reduction.

<span id="testing-and-validation"></span><span id="verify-rtc-connection"></span><span id="verify-speech-recognition"></span><span id="verify-speech-synthesis"></span>

## Verify the Complete Path

| Checkpoint | Observe |
| --- | --- |
| Scene retrieval | Expected application, room, and user; no application/signing secrets in the response |
| RTC admission | Join completes for those same identifiers |
| Microphone | Browser permission granted and audio published |
| ASR | Expected spoken phrase appears in decoded subtitle output |
| Model | Authorized callback reaches the agent and returns streamed text |
| TTS/playback | Remote audio is subscribed and the expected reply is audible |
| Device control, if enabled | Intended tool result and device-state change; see [voice control](scenarios/voice-control-hardware.md) |

Repeat with a denied microphone permission and an invalid/expired token. Confirm the UI identifies the failed checkpoint and releases partial resources; do not report either case as a model failure.

<span id="_7-leave-the-room"></span>

## Stop and Release Resources

Call the cleanup function from the Stop control. It attempts StopVoiceChat and then releases local publication, capture, room membership, and engine resources even if the provider stop fails. Surface that failure and retry with the same task identifiers; local silence alone does not prove the provider task ended.

In a production application, track provider task IDs server-side and provide a bounded cleanup/reconciliation path for lost clients. Do not rely exclusively on a browser unload callback.

<span id="sdks-for-other-platforms"></span><span id="software-applications"></span><span id="hardware-devices"></span><span id="related-resources"></span>

## Choose Another Platform

| Platform | Provider SDK Entry |
| --- | --- |
| Web | [Web RTC SDK](https://www.volcengine.com/docs/6348/104398) |
| iOS | [iOS RTC SDK](https://www.volcengine.com/docs/6348/70080) |
| Android | [Android RTC SDK](https://www.volcengine.com/docs/6348/70082) |
| Windows | [Windows RTC SDK](https://www.volcengine.com/docs/6348/70084) |
| macOS | [macOS RTC SDK](https://www.volcengine.com/docs/6348/70086) |
| Linux | [Linux RTC SDK](https://www.volcengine.com/docs/6348/113623) |
| Flutter | [Flutter RTC SDK](https://www.volcengine.com/docs/6348/113661) |
| Electron | [Electron RTC SDK](https://www.volcengine.com/docs/6348/112063) |
| Embedded hardware | [Hardware integration](https://www.volcengine.com/docs/6348/1438400); obtain the suitable hardware SDK and requirements from the provider |

Check platform-specific media APIs, SDK versions, and support with the provider. Web method names are not interchangeable with native APIs.

[RTC SDK downloads](https://www.volcengine.com/docs/6348/75707) · [Volcengine demo](https://github.com/volcengine/rtc-aigc-demo)

<span id="common-issues"></span><span id="connection-and-authentication"></span><span id="agent-startup"></span><span id="devices-and-media"></span><span id="model-configuration"></span>

## Troubleshoot by Checkpoint

| Symptom | Next Check |
| --- | --- |
| Invalid token or join failure | Expiry and exact AppId/RoomId/UserId; network route and SDK errors |
| Invalid authorization/signature | Server AK/SK, system time, signed service/region/version/body |
| Cross-service failure | RTC cross-service role and ASR/TTS account permissions |
| Task already started | Resolve the existing task, stop it if appropriate, then start once; avoid blind repeated starts |
| Preparing indefinitely | Provider response error, quota/concurrency, selected voice/resource, callback availability |
| Microphone/camera unavailable | Secure context, browser permission, selected input device; [provider media troubleshooting](https://www.volcengine.com/docs/6348/1169947) |
| No ASR output | Capture/publication and speech-service settings |
| No spoken response | Callback stream, TTS settings, subscription, remote track, autoplay permission |
| Avatar or model-specific failure | Separately enabled service, resource, and quota; the minimal client does not configure an avatar. |

Preserve provider request ID, SDK error code, task identifiers, and the failed checkpoint. Redact room tokens, credentials, transcripts, and media before sharing logs.
