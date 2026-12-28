<span id="gpt-realtime-概述"></span>

# 通过 OpenAI Realtime 控制 MQTT 设备

使用 OpenAI Realtime API 构建语音应用。您可以先在浏览器中进行语音对话，再通过 EMQX MCP Bridge 让模型请求执行设备操作。

## 选择接入方式

| 目标 | 参考文档 |
| --- | --- |
| 测试语音对话并审批模拟设备操作 | [构建实时语音智能体](./quick-start.md) |
| 单独验证 MQTT 设备工具 | [MCP Bridge 快速开始](../../mcp-bridge/quick-start.md) |
| 分别配置语音识别、大语言模型和语音合成服务 | [火山引擎 RTC](../volcengine-rtc/overview.md) |

应用服务器可以为浏览器获取临时凭证，也可以代替浏览器向 OpenAI 发送 SDP 提议并返回应答。浏览器通过 [WebRTC](https://developers.openai.com/api/docs/guides/voice-webrtc) 直接与 OpenAI 传输音频。EMQX 不托管模型，也不转发音频。

```text
Audio:    Browser ↔ OpenAI Realtime (WebRTC)
Session:  Browser ↔ Application server ↔ OpenAI
Tools:    OpenAI ↔ HTTPS gateway ↔ EMQX MCP Bridge ↔ MQTT device
```

<span id="其他串联多种类型模型的-rtc-实时语音方案"></span>

## 比较语音处理方式

传统方案先通过自动语音识别（ASR）将语音转为文本，再由大语言模型生成回复，最后通过语音合成（TTS）将回复转为语音。

![语音识别、大语言模型和语音合成串联处理](./assets/traditional-models-pipeline.png)

<span id="gpt-realtime-将多种能力集成在单一模型中"></span>

端到端语音模型直接接收语音并输出语音，无需分别接入三种服务，有助于降低延迟。请结合实际网络、音频设备、模型和工具调用情况测量端到端延迟。

![端到端语音处理](./assets/diagram-speech-to-speech.png)

Realtime API 支持文本和语音交互、打断对话、函数调用和远程 MCP 工具。您可以根据应用场景选择 WebRTC、WebSocket 或 SIP。使用 Agents SDK 可以简化会话管理。快速开始示例使用浏览器原生 WebRTC API 直接处理媒体流和事件。

## 控制设备访问权限

请在应用、网关和设备端限制每个用户可操作的设备和允许执行的操作。提示词中的客户端 ID 仅用于指定目标设备，不能授予访问权限。请要求用户[审批工具调用](https://developers.openai.com/api/docs/guides/realtime-mcp)，并在执行后读取设备状态。仅凭语音回复或 `response.done` 事件无法确认设备状态是否发生变化。

## 开始前的准备

请使用允许访问麦克风的浏览器，并确认 OpenAI 项目有权使用所选 Realtime 模型。API 密钥应保存在服务端。OpenAI 的用量限制和费用与 EMQX 许可证无关。

控制设备还需要兼容的桥接插件，以及 OpenAI 可访问且启用了身份验证的 HTTPS `/mcp` 端点。MCP Bridge 1.0.15 无法在 EMQX Enterprise 6.3.4 上启动。配置设备访问前，请先确认[插件兼容性](../../mcp-bridge/quick-start.md)。
