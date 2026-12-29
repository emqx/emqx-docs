---
title: 安装与测试
---

<span id="安装与测试"></span>

# 安装并测试火山引擎 RTC 客户端

将 Web 客户端接入陪伴助手的 RTC 代理，加入房间，发布麦克风音频并启动语音任务。确认能听到回复后，再接入设备工具。

本示例使用 `@volcengine/rtc` 4.67.8 和[快速开始](quick-start.md)中的示例项目。以下代理接口由示例应用提供，不属于 EMQX 管理 API。其他平台的 SDK 见下文。

<span id="前置准备"></span><span id="安装-sdk"></span>

<span id="准备服务端和浏览器"></span>

## 前提条件

按照[前置准备](quick-start.md#before-you-begin)配置服务凭证和回调地址，启动示例服务。代理只提供一个共享场景，请使用一个客户端测试。多人使用时，服务端应为每个会话分别分配房间、用户和任务标识，并验证访问权限。

| 服务端凭证 | 用途 |
| --- | --- |
| RTC `AppKey` | 为指定应用、房间和用户签发 Token |
| `AccessKeyId` 和 `SecretKey` | 为启动、停止和更新任务的 API 请求签名 |
| ASR、TTS 应用配置和 Token | 选择并授权语音服务 |
| CustomLLM 回调密钥 | 验证火山引擎发送给智能体的回调请求 |

请勿将上述密钥发送到浏览器。示例代理返回 RTC Token 和房间信息。在本地测试环境以外使用时，请先为该接口配置访问控制。

请通过 HTTPS 或 localhost 访问页面，以便浏览器使用媒体设备。在使用 JavaScript 打包工具的现有 Web 项目中安装 SDK。

```bash
npm install @volcengine/rtc@4.67.8
```

<span id="认证代理服务"></span><span id="api-设计示例"></span><span id="_1-获取场景配置"></span>

## 调用示例代理接口

| 请求 | 请求体 | 返回值 |
| --- | --- | --- |
| `POST /getScenes` | `{}` | `Result.scenes[]`，每项包含 `scene` 和 `rtc` |
| `POST /proxy?Action=StartVoiceChat&Version=2024-12-01` | `{"SceneID":"...","LLMCustom":{"device_id":"..."}}` | 火山引擎响应，请检查 HTTP 状态和 `ResponseMetadata.Error` |
| `POST /proxy?Action=StopVoiceChat&Version=2024-12-01` | `{"SceneID":"..."}` | 火山引擎响应 |

`rtc` 包含 `AppId`、`RoomId`、`UserId` 和 `Token`。`scene.id` 标识服务端场景。代理将可选的 `LLMCustom` 编码为 JSON 字符串，写入 `LLMConfig.Custom`。使用设备工具时，请传入当前会话已获授权的 MCP 设备 ID。

示例未实现 `/api/scenes`、`/api/voice/start` 或 `/api/voice/stop`，也不转发 `UpdateVoiceChat`。如需通过该 API 手动打断对话或播报消息，请在服务端添加有权限校验的接口。

<span id="web-端集成"></span><span id="基础集成流程"></span><span id="_2-创建-rtc-引擎"></span><span id="_3-注册事件监听"></span><span id="_4-加入房间"></span><span id="_5-开启麦克风并发布音频"></span><span id="_6-启动语音会话"></span><span id="获取远端音频流"></span>

## 连接房间、发布音频并启动语音任务

[调用流程](https://lf3-static.bytednsdoc.com/obj/eden-cn/UJjvKJ%5BY/ljhwZthlaukjlkulzlp/1310560_plantuml_diagram2.png) · [软件应用接入指南](https://www.volcengine.com/docs/6348/1310560)

将以下函数添加到 Web 应用。用户点击开始按钮时调用该函数，传入页面中的 `<audio controls autoplay>` 元素。保存返回的清理函数，供停止按钮调用。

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

如果应用使用 HTTPS，请将代理地址替换为启用认证的 HTTPS 接口。如果浏览器拒绝 `play()` 请求，请显示播放按钮。RTC 二进制消息不能直接作为 JSON 解析。示例项目提供了用于解析字幕和状态的 TLV 解析器。

以上示例只记录消息长度。如需显示字幕，请将 `event.message` 传给 `web/src/utils/aigcMessages.ts` 中的 `parseAigcBinaryMessage` 函数。对于类型为 `subv` 的消息，请显示 `payload.data` 中各项的 `text` 字段。解析器依赖 `web/src/utils/tlv.ts`。

界面应防止重复启动并保存返回的清理函数。示例将每次代理请求的超时设为 15 秒。启动请求超时后，云端任务可能已启动。如果自动清理也失败，请保存错误对象中的 `sceneId` 和 `retryStop`。在代理端确认该场景仍对应原房间和任务后，调用 `await error.retryStop()`，再开始新会话。

<span id="生成-rtc-token"></span><span id="调用火山引擎-openapi"></span><span id="generate-room-tokens-and-sign-calls"></span>

## 生成房间 Token 并签名

示例服务端使用 `AccessToken` 生成 Token。

```typescript
import { AccessToken } from './lib/token';

const token = new AccessToken(appId, appKey, roomId, userId);
const expiresAt = Math.floor(Date.now() / 1000) + 24 * 3600;
token.addPrivilege('PrivPublishStream', expiresAt);
token.addPrivilege('PrivSubscribeStream', expiresAt);
token.expireTime(expiresAt);
const serializedToken = token.serialize();
```

以上片段中的变量来自服务端配置和已验证的会话。示例将 Token 有效期设为 24 小时，并在准备场景时刷新 Token。请根据应用需求设置有效期，确保 `AppId`、`RoomId` 和 `UserId` 与客户端加入房间时使用的值一致。

在服务端使用 `@volcengine/openapi` 的 `Signer` 签名。服务名为 `rtc`，区域为 `cn-north-1`，版本与 API 请求一致。示例的 `handlers.ts` 使用实际发送的 JSON 请求体签名。请勿将签名凭证放到浏览器中。详见 [API 参考](api.md)和[签名规范](https://www.volcengine.com/docs/6369/67269)。

<span id="ai-降噪-可选"></span>

## 启用可选的 AI 降噪

Web SDK 提供 `@volcengine/rtc/extension-ainr` 扩展。注册后先检查当前环境是否支持该扩展，再启用降噪。

```javascript
import RTCAIAnsExtension, { AnsMode } from '@volcengine/rtc/extension-ainr';

const extension = new RTCAIAnsExtension();
engine.registerExtension(extension);
if (await extension.isSupported()) {
  await extension.setAnsMode(AnsMode.MEDIUM);
  extension.enable();
}
```

`engine` 为应用创建的 RTC 引擎实例。客户端扩展和服务端 `AgentConfig.AnsMode` 在不同阶段处理音频，请根据实际环境调整。结合声纹处理使用时，请先核对服务限制。

<span id="测试验证"></span><span id="验证-rtc-连接"></span><span id="验证语音识别"></span><span id="验证语音合成"></span>

## 验证完整流程

| 检查项 | 预期结果 |
| --- | --- |
| 获取场景 | 应用、房间和用户与预期一致，响应中不含应用密钥或签名密钥。 |
| 加入房间 | 使用相同标识成功加入房间。 |
| 麦克风 | 浏览器获准使用麦克风，音频已发布。 |
| ASR | 解码后的字幕包含测试语句。 |
| 模型 | 智能体通过回调认证并以流式方式返回文本。 |
| TTS 和播放 | 客户端订阅远端音频并播放预期回复。 |
| 设备控制（可选） | 收到工具返回结果，目标设备状态发生变化。详见[语音控制硬件](scenarios/voice-control-hardware.md)。 |

分别拒绝麦克风权限和使用无效或过期的 Token 进行测试。确认界面能指出失败的步骤并释放已分配的资源，避免将这些问题误判为模型故障。

<span id="_7-离开房间"></span><span id="stop-and-release-resources"></span>

## 停止任务并释放资源

点击停止按钮时调用清理函数。函数先尝试调用 StopVoiceChat，即使请求失败，也会停止发布和采集音频、离开房间并销毁引擎。如果停止任务失败，请显示错误并使用相同的任务标识重试。本地停止播放无法证明云端任务已结束。

生产环境应在服务端跟踪任务 ID，在客户端断开后核查任务状态，并限制清理重试次数。请勿仅依赖页面关闭事件。

<span id="其他端-sdk"></span><span id="软件应用"></span><span id="硬件设备"></span><span id="相关资源"></span>

## 选择其他平台

| 平台 | SDK 文档 |
| --- | --- |
| Web | [Web RTC SDK](https://www.volcengine.com/docs/6348/104398) |
| iOS | [iOS RTC SDK](https://www.volcengine.com/docs/6348/70080) |
| Android | [Android RTC SDK](https://www.volcengine.com/docs/6348/70082) |
| Windows | [Windows RTC SDK](https://www.volcengine.com/docs/6348/70084) |
| macOS | [macOS RTC SDK](https://www.volcengine.com/docs/6348/70086) |
| Linux | [Linux RTC SDK](https://www.volcengine.com/docs/6348/113623) |
| Flutter | [Flutter RTC SDK](https://www.volcengine.com/docs/6348/113661) |
| Electron | [Electron RTC SDK](https://www.volcengine.com/docs/6348/112063) |
| 嵌入式硬件 | [硬件接入](https://www.volcengine.com/docs/6348/1438400)，请向火山引擎获取适用的硬件 SDK 和接入要求 |

请向服务提供商确认各平台的媒体接口、SDK 版本和支持范围。原生 SDK 的方法名可能与 Web SDK 不同。

[RTC SDK 下载](https://www.volcengine.com/docs/6348/75707) · [火山引擎官方示例](https://github.com/volcengine/rtc-aigc-demo)

<span id="常见问题"></span><span id="连接与认证"></span><span id="智能体启动"></span><span id="设备与媒体"></span><span id="模型配置"></span><span id="troubleshoot-by-checkpoint"></span>

## 排查问题

| 现象 | 检查项 |
| --- | --- |
| Token 无效或无法加入房间 | Token 有效期、AppId、RoomId、UserId、网络及 SDK 错误码 |
| 认证或签名失败 | 服务端 AK/SK、系统时间、签名使用的服务名、区域、版本和请求体 |
| 跨服务调用失败 | RTC 跨服务角色和 ASR/TTS 权限 |
| 任务已启动 | 核对已有任务，必要时先停止，再启动一次，避免反复提交 |
| 一直处于准备状态 | API 响应错误、配额、并发限制、音色和资源、回调可达性 |
| 无法使用麦克风或摄像头 | 安全上下文、浏览器权限和输入设备，详见[设备权限排查](https://www.volcengine.com/docs/6348/1169947) |
| 无语音识别结果 | 音频采集、发布和语音服务配置 |
| 听不到回复 | 回调流、TTS 配置、远端订阅、音轨和自动播放权限 |
| 数字人或特定模型异常 | 服务开通状态、资源和配额。上述最小示例未配置数字人。 |

保留请求 ID、SDK 错误码、任务标识及失败步骤。共享日志前请移除房间 Token、凭证、对话文本及媒体内容。
