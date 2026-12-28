<span id="emqx-助力构建智能物联网系统"></span>

# AI 集成

通过 EMQX，您可以将 MQTT 消息发送给大语言模型（LLM）处理，让 AI 应用调用设备工具，使多个智能体协作，或为设备添加实时语音交互功能。

EMQX 负责 MQTT 消息传输、访问控制和路由。模型推理、音视频处理和设备操作分别由模型服务、音视频服务和设备应用完成。

## 选择集成方式

| 任务 | 从哪里开始 | 需要准备 |
| --- | --- | --- |
| 对 MQTT 消息进行分类、总结或补充信息 | [选择 LLM 处理节点](../flow-designer/llm-based-data-processing.md) | Flow 设计器或规则、模型服务和接收结果的目标。 |
| 让 AI 应用调用设备上的工具 | [MCP over MQTT](mcp-over-mqtt/overview.md) | MCP 主机和客户端，以及使用支持 MQTT 的 SDK 开发的设备端 MCP 服务。 |
| 让使用 HTTP 的 MCP 客户端调用 MQTT 设备工具 | [MCP 桥接](mcp-bridge/overview.md) | 与 EMQX 版本兼容的桥接插件和提供工具的 MQTT 服务端。 |
| 发现智能体并交换任务 | [A2A over MQTT](a2a-over-mqtt/overview.md) | EMQX A2A 注册中心和实现相应传输协议的智能体。 |
| 通过火山引擎 RTC 实现语音交互 | [火山引擎 RTC 快速开始](rtc-services/volcengine-rtc/quick-start.md) | 示例前后端、RTC 和模型服务。可按需接入 MQTT 设备工具。 |
| 通过 OpenAI Realtime 实现语音交互 | [实时语音快速开始](rtc-services/gpt-realtime/quick-start.md) | 创建会话的后端、浏览器或设备端媒体客户端和 Realtime API。 |
| 从设备上传录音、图片或诊断文件 | [文件传输](../file-transfer/introduction.md) | EMQX 文件传输功能、实现文件传输协议的客户端，以及本地磁盘或 S3 兼容存储。 |

如需处理消息，可直接查看 [OpenAI](../flow-designer/openai-node-quick-start.md)、[Anthropic](../flow-designer/anthropic-node-quick-start.md) 或 [Gemini](../flow-designer/gemini-node-quick-start.md) 示例。使用 [Flow 设计器](../flow-designer/introduction.md)连接输入、处理节点和输出。请求参数和失败处理详见 [LLM 处理参考](../flow-designer/llm-processing-reference.md)。

<span id="以-emqx-和-rtc-服务为核心的智能物联网架构"></span>

## 了解各组件的职责

<img src="./assets/overview2.png" alt="设备、MQTT、RTC 和应用层架构" width="1920" height="814" style="height: auto;" />

| 组件 | 职责 | 设计时需要考虑的问题 |
| --- | --- | --- |
| 设备 | 传感器上报状态和事件，麦克风和摄像头采集音视频。 | 需要哪些读数、时间戳、设备标识和上下文？ |
| MQTT 服务 | EMQX 认证客户端、检查主题权限并路由消息。 | 如何分配主题、满足投递要求并隔离租户？ |
| 模型和应用 | 应用或处理节点结合设备数据和允许使用的外部知识调用模型。 | 如何选择模型、限制输入、验证结果和处理失败？ |
| 音视频服务 | RTC 或 Realtime 服务传输和处理媒体流。 | 客户端支持哪些媒体格式？如何鉴权、建立和结束会话？ |
| 设备工具 | MCP 服务端提供具体操作，主机通过客户端调用工具。 | 如何检查调用权限并验证参数？ |
| 智能体 | 通过 Agent Card 发现其他智能体，通过 A2A 传输协议交换请求和结果。 | 如何管理任务状态、超时和处理结果？ |

收到 MQTT 确认、获得模型响应和完成设备操作是三个不同的阶段。控制设备时，应读取实际状态并反馈给调用方。处理事件时，应测量从传感器上报到应用响应的端到端延迟。

<span id="ai-硬件的核心-实时、准确和丰富的上下文感知与多媒体交互"></span><span id="多源数据-让-ai-具备真实世界的理解"></span><span id="实时事件感知-让-ai-在毫秒级理解变化"></span><span id="可感知-emqx-提供构建-ai-世界模型所需的-实时上下文"></span><span id="扩展阅读"></span>

### 为模型提供上下文

随传感器读数提供设备标识、采集时间和单位。仅在任务需要时补充经授权的云端知识或应用上下文。设备连接到 EMQX 后，应用仍需把相关状态传给模型。

通过规则或应用逻辑筛选有意义的状态变化，再调用模型。精确计算和涉及安全的决策应由经过验证的程序完成。在触发设备动作前，先验证模型输出。

<span id="多媒体交互-让-ai-具备自然的人机沟通能力"></span><span id="听得到、看得见、说得出-音、视频流数据接入与处理"></span><span id="扩展阅读-1"></span>

### 区分媒体传输与设备控制

语音示例通过 RTC 或 Realtime 服务传输音频。如果场景涉及设备事件或工具调用，则通过 MQTT 传递事件和控制消息。文件传输适用于已生成的二进制文件，实时音视频需要建立媒体会话。

<span id="构建智能硬件的六个要素"></span><span id="输入能力"></span><span id="输出能力"></span>

### 从设备输入到执行动作

设备可以结合传感器读数、麦克风采集的语音和摄像头采集的图像。例如，边缘应用可以先降噪和消除回声，再识别语音。LLM 可以理解转写文本，视觉语言模型（VLM）还可以结合图像理解文本。应用随后可合成语音回复，或调用工具调节音量、开启摄像头。

<img src="./assets/overview1.png" alt="传感器、语音和视觉输入与设备响应" width="1280" height="820" style="height: auto;" />

<span id="能理解-接入-llm-vlm"></span>

应用侧模型接入可参考[通义千问](https://www.aliyun.com/product/tongyi)和[豆包](https://www.volcengine.com/product/doubao)。使用 Flow 设计器节点前请确认 API 兼容性。

<span id="能行动-mcp-设备控制-ai-与设备的桥梁"></span><span id="扩展阅读-2"></span>

### 控制设备与协调智能体

通过 [MCP over MQTT](mcp-over-mqtt/overview.md) 将设备操作提供为工具。向用户报告成功前，请检查执行结果。

<img src="./assets/overview3.png" alt="MCP 设备控制" width="1920" height="285" style="height: auto;" />

<span id="协同-a2a-over-mqtt-—-agent-间任务协作"></span><span id="扩展阅读-3"></span>

任务涉及多个智能体时，可通过 [A2A over MQTT](a2a-over-mqtt/overview.md) 发现智能体并交换任务。音视频传输参见[火山引擎 RTC](rtc-services/volcengine-rtc/overview.md)。

<span id="智能体交互典型场景"></span>

## 选择语音或设备交互场景

| 场景 | 实现方式 | 验证结果 |
| --- | --- | --- |
| 纯语音对话 | [通过 WebRTC 进行语音交互](rtc-services/volcengine-rtc/scenarios/voice-chat.md) | 用户说话后能收到回复，并能结束会话。 |
| 语音控制硬件 | [调用设备工具](rtc-services/volcengine-rtc/scenarios/voice-control-hardware.md) | 经授权的工具调用改变了目标设备的状态，并返回执行结果。 |
| 设备主动语音反馈 | [通过设备事件触发播报](rtc-services/volcengine-rtc/scenarios/device-triggered-voice.md) | 指定的传感器事件触发预期播报，且不会循环触发。 |

示例使用特定版本的服务和组件。如需增加摄像头输入、更换模型或硬件平台，请先确认服务支持相应的 API，再调整应用。

## 选择 MCP SDK

根据应用语言和设备平台选择开发指南：

- [Python](sdks/mcp-sdk-python.md)
- [TypeScript](sdks/mcp-sdk-typescript.md)
- [Erlang](sdks/mcp-sdk-erlang.md)
- [ESP32 C](sdks/mcp-sdk-esp32-c.md)
- [C 和 Paho MQTT](sdks/mcp-sdk-paho-c.md)
- [Kotlin](sdks/mcp-sdk-kotlin.md)

如需自行实现协议，请参见 [MCP 架构](mcp-over-mqtt/architecture.md)、[传输规范](mcp-over-mqtt/specification.md)和 [A2A 架构](a2a-over-mqtt/architecture.md)。

## 上线前检查

将凭证和权限绑定到设备、智能体或应用身份。模型服务密钥应保存在后端。只授予必要的主题和工具权限，验证模型生成的参数，并在执行敏感操作前取得相应批准。

为模型调用设置超时、并发和费用上限。记录输入和输出的关联标识，避免记录密钥或不必要的消息内容。扩大部署范围前，分别验证正常请求、权限拒绝以及服务或设备故障。参见[安全检查清单](../../guides/access-control/security-checklist.md)和[命名空间](../../guides/multi-tenancy/namespace-overview.md)。
