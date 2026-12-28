---
title: 火山引擎语音服务
---

<span id="火山引擎语音服务"></span>

# 通过火山引擎 RTC 接入语音智能体

使用火山引擎 RTC 传输设备音频，通过自动语音识别（ASR）将语音转为文本，再通过语音合成（TTS）播放智能体的回复。如果智能体还需要调用设备工具或接收 MQTT 事件，可通过 EMQX 与设备通信。

RTC、语音服务、模型推理和应用逻辑均在 EMQX 外部运行。EMQX 陪伴助手示例使用火山引擎 `2024-12-01` 版 API 和独立的 CustomLLM 后端。

## 选择接入方式

| 目标 | 参考文档 |
| --- | --- |
| 运行浏览器示例并控制模拟设备 | [快速开始](quick-start.md) |
| 为 Web 应用接入 RTC | [安装与测试](installation-and-testing.md) |
| 配置、启动、更新或停止语音任务 | [API 参考](api.md) |
| 只进行语音交流 | [纯语音对话](scenarios/voice-chat.md) |
| 用语音操作设备 | [语音控制硬件](scenarios/voice-control-hardware.md) |
| 收到设备事件后播报消息 | [设备事件语音播报](scenarios/device-triggered-voice.md) |

<span id="什么是火山引擎语音服务"></span><span id="核心组件"></span><span id="rtc-实时音视频"></span><span id="asr-语音识别"></span><span id="tts-语音合成"></span>

## 了解各组件的职责

| 组件 | 职责 | 配置项 |
| --- | --- | --- |
| 设备或浏览器中的 RTC 客户端 | 采集麦克风音频、加入房间、播放远端音频 | RTC SDK、房间、用户、Token 和媒体权限 |
| 火山引擎 RTC | 传输音视频，管理语音任务 | RTC 应用、API 凭证和服务权限 |
| ASR | 将语音转换为文本 | 语音应用、识别模式和轮次检测 |
| 大语言模型（LLM） | 理解文本、生成回复、选择工具 | 方舟推理接入点或 CustomLLM 回调地址和认证信息 |
| TTS | 将回复文本合成为语音 | 语音应用、音色、配套资源和合成参数 |
| 应用端智能体 | 执行业务逻辑、调用 MCP 工具 | 模型凭证、设备身份、工具调用权限和错误处理 |
| EMQX | 在智能体和设备间传递 MQTT 消息 | MQTT 监听器、认证和主题授权 |

语音、工具调用和设备事件分别通过以下路径传递。

```text
语音：浏览器 → RTC → ASR → 应用端智能体 → TTS → RTC → 浏览器
工具：应用端智能体 ↔ EMQX（MCP over MQTT）↔ 设备工具
事件：设备 → EMQX → 订阅事件的应用 → UpdateVoiceChat → RTC 语音播报
```

<span id="llm-大语言模型"></span><span id="扩展能力"></span>

## 选择模型接入方式

**CustomLLM** 适用于陪伴助手示例。火山引擎调用应用公开的 `/chat-stream` 接口，应用调用模型和设备工具，再以流式方式返回文本。模型 API 密钥用于请求模型服务，回调密钥用于验证来自火山引擎的请求。

自建后端可接入兼容的云端或本地模型，也可查询私有知识库。应用需自行实现检索并控制数据访问权限。

使用 **ArkV3** 时，火山引擎直接调用方舟推理接入点。对话不经过示例中的 CustomLLM 智能体，因此无法直接使用其 MCP 工具控制设备。

火山引擎还提供打断、字幕、降噪、视觉理解和函数调用等功能。请根据模型、SDK 和 API 版本选择支持的功能。对话存储和长期记忆需由应用或已配置的服务提供，EMQX 不会为 RTC 会话自动保存这些信息。

<span id="计费说明"></span>

## 规划部署和费用

- 将 RTC 应用密钥和 API 签名凭证保存在服务端。仅向已认证的客户端签发与其房间和用户身份匹配的 Token。
- 火山引擎必须能通过 HTTPS 访问 CustomLLM 回调地址。Docker 内部服务名（如 `app`）只在对应的容器网络中有效。
- 如果页面使用 HTTPS，应用和代理也应使用 HTTPS，MQTT 连接应使用 WSS。客户端需配备麦克风和扬声器，并支持相应的 RTC SDK。使用摄像头工具还需授予摄像头权限。
- 部署前确认服务可用性、并发配额及费用。RTC、ASR、TTS 和模型推理分别计费，试用额度以账号实际情况为准。详见[计费说明](https://www.volcengine.com/docs/6348/1392584)。
- 示例使用旧版 API。新版 `2025-06-01` 调整了应用和资源配置。切换版本前，请先阅读[迁移指南](https://docs.volcengine.com/docs/real_time_communication/Migrationguide)。

<span id="相关资源"></span>

## 下一步

按照[快速开始](quick-start.md)运行示例，或了解 [OpenAI Realtime](../gpt-realtime/overview.md) 的接入方式。

[火山引擎实时对话式 AI 文档](https://www.volcengine.com/docs/6348/1310537)
