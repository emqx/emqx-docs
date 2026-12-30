---
title: API 参考文档
---

<span id="api-参考文档"></span>

# 火山引擎语音 API 参考

通过以下服务端接口管理陪伴助手的语音任务。这些接口由火山引擎提供，不属于 EMQX 管理 API。

本文使用与示例提交 `58f15579ad0b7018383717d4c805e54de798f7ce` 一致的 `2024-12-01` 版 API。新项目可参考 `2025-06-01` 版 API。更改版本、应用或资源标识前，请先阅读[迁移指南](https://docs.volcengine.com/docs/real_time_communication/Migrationguide)。

<span id="api-概览"></span><span id="响应"></span><span id="响应-2"></span>

## 发送请求并检查响应

向 `https://rtc.volcengineapi.com` 发送签名的 JSON POST 请求，通过查询参数指定 `Action` 和 `Version`。示例通过 `@volcengine/openapi` 使用 V4 签名，服务名为 `rtc`，区域为 `cn-north-1`。请在服务端使用签名凭证对实际发送的请求体签名。详见[签名规范](https://www.volcengine.com/docs/6369/67269)。

| 操作 | 必填任务标识 | 用途 |
| --- | --- | --- |
| `StartVoiceChat` | `AppId`、`RoomId`、`TaskId` | 提交语音任务和配置 |
| `UpdateVoiceChat` | 与启动时相同 | 打断对话、传入文本或工具结果、更新支持修改的配置 |
| `StopVoiceChat` | 与启动时相同 | 结束任务并释放智能体资源 |

同时检查 HTTP 状态和 `ResponseMetadata.Error`，保留 `ResponseMetadata.RequestId` 以便排查。不同操作返回的字段可能不同，即使请求成功也可能省略部分结果字段，请勿以 `Result` 是否等于 `{}` 判断请求是否成功。

启动请求被接受后，还需检查任务事件，并通过一次完整对话验证入会、语音识别和播放。如果未收到 HTTP 响应，请先核实原任务状态，再决定是否重新启动或报告成功。

<span id="请求参数"></span>

## StartVoiceChat

请求地址为 `POST https://rtc.volcengineapi.com?Action=StartVoiceChat&Version=2024-12-01`。

| 必填字段 | 类型 | 说明 |
| --- | --- | --- |
| `AppId` | string | RTC 应用 ID，须与 Token 中的一致。 |
| `RoomId` | string | 客户端加入的房间 ID。 |
| `TaskId` | string | 应用分配的任务 ID，在同一应用和房间内唯一。更新或停止任务时需使用该值。 |
| `AgentConfig` | object | 智能体和目标用户配置。 |
| `Config` | object | 语音服务和模型配置。 |

<span id="agentconfig"></span>

### 智能体配置

| AgentConfig 字段 | 类型 | 说明 |
| --- | --- | --- |
| `TargetUserId` | string[] | 客户端的 RTC 用户 ID。此版本只支持一个目标用户，且必须与智能体 ID 不同。 |
| `UserId` | string | 智能体 ID。若回调要求在同一应用内唯一，请为不同房间分配不同的 ID。 |
| `WelcomeMessage` | string | 可选的开场白。 |
| `EnableConversationStateCallback` | boolean | 是否启用对话状态回调。 |
| `AnsMode` | integer | 服务端降噪。0 表示关闭，1、2、3 分别表示弱、中、强。 |
| `VoicePrint` | object | 声纹模式 `Mode` 和服务支持的声纹 ID 列表 `IdList`。与降噪一起使用前请确认兼容性。 |
| `IdleTimeout` | integer | `TargetUserId` 指定的用户离开房间后，任务自动停止前的等待时间（秒），默认为 180。等待期间仍会计费，请在会话结束时及时调用 `StopVoiceChat`。 |

示例只使用一个共享场景。生产环境的代理应为各会话分配房间、用户和任务标识，并验证访问权限。

<span id="config"></span>

### 会话配置

`Config.ASRConfig`、`Config.TTSConfig` 和 `Config.LLMConfig` 分别指定语音识别、语音合成和模型配置。`Config.InterruptMode` 控制语音打断，与 UpdateVoiceChat 的播报优先级含义不同。

| `Config.InterruptMode` | 行为 |
| --- | --- |
| `0` | 允许语音自动打断。可通过 ASR 配置细化触发条件。 |
| `1` | 禁用语音自动打断，忽略智能体说话期间收到的语音。 |

如需由应用主动打断，请参见 [UpdateVoiceChat](#updatevoicechat)。完整字段和任务回调参见 [StartVoiceChat](https://docs.volcengine.com/docs/real_time_communication/StartAIconversationStartVoiceChat)。

<span id="请求参数-1"></span><span id="响应-1"></span>

## StopVoiceChat

请求地址为 `POST https://rtc.volcengineapi.com?Action=StopVoiceChat&Version=2024-12-01`。

请求体包含以下三个标识。

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id"
}
```

由服务端使用启动时的标识发送请求。检查响应后停止采集音频并离开房间。即使请求失败也应释放本地媒体资源，保留任务标识以便重试。仅关闭浏览器可能使任务持续运行到空闲超时。

详见 [StopVoiceChat](https://www.volcengine.com/docs/6348/1404672) 和[客户端清理步骤](installation-and-testing.md#stop-and-release-resources)。

<span id="请求参数-2"></span><span id="command-命令类型"></span>

## UpdateVoiceChat

请求地址为 `POST https://rtc.volcengineapi.com?Action=UpdateVoiceChat&Version=2024-12-01`。

每次请求必须包含 `AppId`、`RoomId`、`TaskId` 和区分大小写的 `Command`。其他字段取决于命令。

| Command | 字段和行为 |
| --- | --- |
| `interrupt` | 打断当前输出，命令必须使用小写。 |
| `function` | `Message` 为转义后的 JSON 字符串，包含 `ToolCallID` 和 `Content`。ID 须与收到的函数调用一致。 |
| `ExternalTextToSpeech` | 播报指定文本，须提供 `Message` 和 `InterruptMode`。 |
| `ExternalPromptsForLLM` | 通过必填的 `Message` 为下一轮对话补充上下文，不立即回复。 |
| `ExternalTextToLLM` | 通过 `Message` 传入文本或通过 `ImageConfig` 传入图片，按输入类型设置优先级和图片参数。 |
| `FinishSpeechRecognition` | 强制结束当前轮次的语音识别并触发下一轮对话。 |
| `UpdateParameters` | `Parameters` 只支持可动态修改的字段，请确认各字段的生效时间。 |
| `SetTTSContext` | 通过 `Message` 传递按服务要求编码的合成上下文，需使用兼容的 TTS 配置。 |
| `AudioCtrl` | 将 `AudioConfig.Action` 设为 `pause` 或 `play`，按服务限制暂停或播放当前轮次的音频。 |
| `UpdateVoicePrintSV` | 更新声纹降噪配置。仅当 `StartVoiceChat` 中的 `VoicePrint.Mode` 为 `1` 时生效。 |
| `UpdateFarfieldConfig` | 更新远场人声抑制配置。仅适用于豆包语音的语音识别大模型或声音复刻大模型。 |

示例代理只转发 `StartVoiceChat`、`StopVoiceChat` 和 `GetAccessInfo`。如需更新任务，请增加独立的授权接口，限制可签名的操作。

<span id="interruptmode-优先级"></span>

### 播报优先级

`ExternalTextToSpeech` 和适用的 `ExternalTextToLLM` 请求需要指定 `InterruptMode`。

| 值 | 行为 |
| --- | --- |
| `1` | 结束当前交互并立即执行。 |
| `2` | 等待当前交互结束后执行。 |
| `3` | 如果正在交互，丢弃该请求。 |

为减少合成延迟，建议每次播报不超过 200 个字符。这是建议值，并非硬性上限。重试与去重策略参见[设备事件语音播报](scenarios/device-triggered-voice.md)。

<span id="使用示例"></span>

### 请求示例

手动打断当前对话。

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "interrupt"
}
```

等待当前交互结束后播报。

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

返回函数调用结果。

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "function",
  "Message": "{\"ToolCallID\":\"replace-with-received-call-id\",\"Content\":\"The light state is on.\"}"
}
```

火山引擎的函数结果接口与陪伴助手内部的 MCP 工具调用相互独立。图片、配置、音频和播报元数据等字段参见 [UpdateVoiceChat](https://docs.volcengine.com/docs/real_time_communication/UpdateVoiceChat)。

<span id="配置参数详解"></span><span id="configure-asr-tts-and-the-model"></span>

## 配置 ASR、TTS 和模型

请保留字段名的大小写。示例中的 `runtimeConfig` 是应用配置，场景加载器会将其转换为 API 请求字段，不能直接作为请求体发送。

<span id="asrconfig"></span>

### ASR 配置

| 配置项 | 用途和限制 |
| --- | --- |
| `Provider`、`ProviderParams` | 指定语音服务提供商及所需的资源凭证。 |
| `ProviderParams.AppId` | 语音应用 ID，与 RTC 应用 ID 不同。 |
| `Mode`、`Cluster` | 示例使用 `smallmodel` 和 `volcengine_streaming_common`，需为账号开通对应服务。 |
| `AccessToken`、`ApiResourceId`、`StreamMode` | 部分大模型语音识别服务需要的参数，请向服务提供商确认取值。 |
| `context`、`boosting_table_id`、`correct_table_id` | 模型支持的热词和纠错配置。 |
| `VADConfig` | 通过 `SilenceTime` 等参数判断用户是否说完。可用字段随模型和版本而异。 |
| `VolumeGain` | 输入增益，根据实际采集音量调整。 |
| `TurnDetectionMode` | 自动检测或由应用控制对话轮次。 |
| `InterruptConfig` | 通过 `InterruptSpeechDuration` 和 `InterruptKeywords` 配置打断条件，具体行为取决于打断模式。 |

示例将静音阈值设为 600 毫秒，增益设为 0.5，打断阈值设为 400 毫秒。这些是示例配置。切换语音识别资源时，请重新确认参数。仅在服务支持时使用 `SpeechTime`、`PrefixTime`、`SuffixTime`、`Sensitivity` 和 `AIVAD`。详见 [ASR 配置说明](https://docs.volcengine.com/docs/real_time_communication/StartAIconversationStartVoiceChat)。

<span id="ttsconfig"></span>

### TTS 配置

示例将音色等配置转换为 `TTSConfig.ProviderParams` 下的字段。

| 配置项 | 请求字段 |
| --- | --- |
| 应用、Token 和集群 | `app.appid`、`app.token` 和适用的 `app.cluster` |
| 音色 | `audio.voice_type`，需与 `ResourceId` 匹配 |
| 标准模式的语速、音调和音量 | `audio.speed_ratio`、`audio.pitch_ratio`、`audio.volume_ratio` |
| `bigtts` 模式 | `audio.speech_ratio`、`audio.pitch_rate`、`audio.volume_ratio` |
| `bidirection` 模式 | `audio.speech_rate` 及场景加载器按配置生成的字段 |
| 情感 | `audio.emotion`、`audio.emotion_strength`，需音色和模型支持 |
| 资源和其他行为 | `ResourceId`、特定模式的附加参数，以及上一级的 `TTSConfig.IgnoreBracketText` |

`ttsConfig.Mode` 只改变字段映射。示例使用旧版标准音色 `BV033_streaming`。切换 TTS 服务时，请根据 [TTS 配置说明](https://docs.volcengine.com/docs/real_time_communication/ConfigureTextToSpeechTTS)和[音色列表](https://www.volcengine.com/docs/6561)一起选择服务、音色、资源和参数范围。

<span id="llmconfig"></span>

### LLM 配置

| 字段 | 用途 |
| --- | --- |
| `Mode` | `CustomLLM` 调用自建回调服务，`ArkV3` 调用方舟推理接入点。 |
| `Url`、`APIKey` | CustomLLM 回调的 HTTPS 地址和认证密钥。 |
| `EndPointId` | 此版本 API 使用的方舟推理接入点 ID。 |
| `ModelName` | 转发给支持该字段的自定义服务的模型名称。 |
| `SystemMessages` | 系统提示词字符串列表。 |
| `UserPrompts` | 由 `Role` 和 `Content` 组成的初始历史消息。 |
| `Temperature`、`TopP`、`MaxTokens` | 生成参数，取值范围由模型和服务决定。 |
| `HistoryLength` | 保留的历史轮数，受模型上下文长度限制。 |
| `EnableRoundId` | 请求返回对话轮次 ID。 |
| `VisionConfig` | 启用视觉输入并配置截图。 |
| `Custom` | 编码为 JSON 字符串后传给自定义后端的应用数据。 |

CustomLLM 最小配置示例如下。

```json
{
  "Mode": "CustomLLM",
  "Url": "https://voice-demo.example.com/chat-stream",
  "APIKey": "replace-with-callback-secret",
  "ModelName": "qwen-flash",
  "Custom": "{\"device_id\":\"web-ui-hardware-controller/demo\"}"
}
```

切换到方舟时，设置 `Mode: "ArkV3"` 和 `EndPointId`。示例配置文件中的字段为 `llmConfig.EndpointId`，加载器将其转换为 `EndPointId`。示例将 `Temperature`、`TopP`、`MaxTokens` 和 `HistoryLength` 分别设为 0.5、0.9、256 和 15，这些值并非通用默认值。

<span id="customllm-回调"></span><span id="回调流程"></span><span id="请求格式"></span><span id="响应格式"></span>

## 实现 CustomLLM 回调

火山引擎向 `LLMConfig.Url` 发送包含对话输入的 POST 请求。应用应通过公网 HTTPS 提供该接口，验证 Bearer 密钥后以流式方式返回结果。仅在 Docker 网络中可用的地址无法接收云端回调。

请求体示例如下。

```json
{
  "messages": [{"role": "user", "content": "What is the light state?"}],
  "stream": true,
  "model": "qwen-flash",
  "custom": {"device_id": "web-ui-hardware-controller/demo"}
}
```

设备 ID 不一定在请求体顶层。示例支持顶层的 `device_id`，也能解析对象或 JSON 字符串形式的 `custom`。应用需验证当前会话是否有权操作该设备。

响应设置 `Content-Type: text/event-stream`。每个 `data:` 事件携带一个 JSON 响应片段，事件之间用空行隔开，最后发送 `[DONE]`。

```text
data: {"id":"demo-1","object":"chat.completion.chunk","model":"qwen-flash","created":1704355200,"choices":[{"index":0,"delta":{"content":"The light is on."},"finish_reason":null}]}

data: {"id":"demo-1","object":"chat.completion.chunk","model":"qwen-flash","created":1704355200,"choices":[{"index":0,"delta":{},"finish_reason":"stop"}]}

data: [DONE]
```

这是应用与火山引擎之间的流式响应，与 MQTT 消息确认无关。请关闭入口代理的响应缓冲，并保留错误和超时记录。详见 [CustomLLM 接入要求](https://www.volcengine.com/docs/6348/1399966)。

<span id="token-结构"></span><span id="token-权限"></span><span id="有效期"></span><span id="生成示例"></span>

## RTC Token

示例通过辅助类生成 Token，其中包含版本号 `001`、24 个字符的 AppId，以及经 Base64 编码的二进制数据。数据包含房间、用户、签发时间、过期时间、权限和 HMAC-SHA256 签名。请使用辅助类或官方库生成 Token。

`PrivPublishStream` 授予发布权限，`PrivSubscribeStream` 授予订阅权限。示例中权限和 Token 均在签发 24 小时后过期。请及时更新 Token，确保房间和用户与入会信息一致。详见[服务端 Token 示例](installation-and-testing.md#generate-room-tokens-and-sign-calls)。

<span id="错误码"></span><span id="响应格式-1"></span><span id="公共错误码"></span><span id="业务错误码"></span><span id="相关资源"></span>

## 排查服务端错误

| 错误类型 | 常见错误 | 检查项 |
| --- | --- | --- |
| 请求缺失或无效 | `MissingParameter`、`InvalidParameter`、`MissingRequestInfo` | 必填字段、大小写和资源要求 |
| 签名或身份错误 | `InvalidTimestamp`、`InvalidAuthorization`、`InvalidCredential`、`InvalidAccessKey`、`SignatureDoesNotMatch`、`InvalidSecretToken` | 系统时间、AK/SK 或 STS 凭证和签名输入 |
| 权限不足 | `AccessDenied` | API 角色和跨服务授权 |
| 端点或版本错误 | `ServiceNotFound`、`InvalidActionOrVersion` | 主机、操作和 API 版本 |
| 请求限流 | `FlowLimitExceeded` | 账号速率和并发限制、重试次数 |
| 服务暂时不可用 | `InternalError`、`InternalServiceError`、`ServiceUnavailableTemp`、`InternalServiceTimeout` | 请求 ID 和服务状态，重试前先确认任务执行结果 |
| 房间、任务或 Token 不匹配 | 房间或任务不存在、任务已启动、Token 无效 | 当前 AppId、RoomId、TaskId 及 Token 对应的身份和有效期 |

请保留实际错误码和消息，不同服务的业务错误名称及 HTTP 状态映射可能不同。请勿记录签名密钥、RTC Token 或回调密钥。详见[公共错误码](https://www.volcengine.com/docs/6369/68677)和[客户端排查步骤](installation-and-testing.md#troubleshoot-by-checkpoint)。

[火山引擎实时对话式 AI 接口文档](https://www.volcengine.com/docs/6348/1315560)
