<span id="基于-llm-的-mqtt-数据处理"></span>

# 选择 LLM 处理节点

使用大语言模型（LLM）节点，可以将 MQTT 消息中的指定内容转换为摘要、分类结果或解释性文本。建议先用低频测试主题验证目标端收到的文本。

如需精确计算、校验数据或路由消息，请使用[规则 SQL](../data-integration/rule-sql-syntax.md)。如需让智能体发现并调用工具，请参见 [MCP over MQTT](../emqx-ai/mcp-over-mqtt/overview.md)。

EMQX 从 5.10.0 开始支持在 Flow 设计器中调用 LLM。可用的 API 取决于 EMQX 版本和模型服务。

<span id="支持的-llm-提供商"></span><span id="快速开始"></span>

## 选择 API 和模型服务提供商

| 服务 | 示例 | EMQX 6.3.4 使用的 API |
| --- | --- | --- |
| OpenAI | [生成传感器读数摘要](openai-node-quick-start.md) | OpenAI 节点创建 `openai_response` 类型的补全配置，调用 `/responses`。 |
| Anthropic | [使用 Claude 处理读数](anthropic-node-quick-start.md) | 使用 `anthropic` 类型，调用 `/messages`。 |
| Google Gemini | [将分析结果发回发布客户端](gemini-node-quick-start.md) | 使用 `openai` 类型，调用 Gemini 兼容 OpenAI 的 `/chat/completions` 接口。 |
| 其他兼容 OpenAI 的服务 | [提供商类型和端点](llm-processing-reference.md#提供商类型和端点) | 根据服务实际支持的接口选择 Responses 或 Chat Completions，两者的请求和响应格式不同。 |

请选择账户有权访问且支持目标 API 的模型。如果无法获取模型列表，Dashboard 可能显示内置列表。请向服务提供商确认模型仍可用且密钥有权访问。

<span id="功能概览"></span><span id="核心概念"></span><span id="工作原理"></span>

## 规划数据流

```mermaid
graph LR
  A[MQTT 消息] --> B[Flow Designer 节点]
  B --> C["Rule SQL (ai_completion)"]
  C --> D[LLM API]
  D --> E[LLM 响应]
  E --> F[下游节点]
```

**提供商**配置保存端点和凭证。**补全配置**指定提供商、模型和提示词。Flow 通过规则 SQL 函数 `ai_completion` 调用模型，将返回的文本赋给别名（如 `summary`），供消息重发布节点、数据库写入动作或其他 Sink 使用。

规则求值时会同步调用模型，处理速度受模型响应时间和服务限额影响。对高吞吐量消息流，应先评估容量，尽可能在调用前过滤或聚合数据。

<span id="配置-llm-处理节点"></span>

## 配置模型节点

在 [Flow 设计器](./introduction.md)中，从 **Processing** 区域拖入节点，连接到**消息**或**数据处理**节点，选择输入字段，例如 `event`、`id`、`clientid`、`username` 或 `payload`。完成[节点配置](llm-processing-reference.md#配置节点字段)后保存节点。

<span id="配置-openai-节点"></span>

### OpenAI

选择支持 Responses 的模型，将输出结果别名设为 `summary`。 [配置 OpenAI 节点](./openai-node-quick-start.md)。

<span id="配置-anthropic-节点"></span>

### Anthropic

分别设置最大令牌数、Anthropic API 版本和模型 ID。 [配置 Anthropic 节点](./anthropic-node-quick-start.md)。

<span id="配置-gemini-节点"></span>

### Gemini

使用兼容 OpenAI 的基础 URL，保留 `clientid` 以便按客户端发送回复。 [配置 Gemini 节点](./gemini-node-quick-start.md)。

## 接入实际流量前的检查

- 只发送允许提供商接收的字段。调试日志或追踪记录可能包含提示词、输入和输出。
- 在将结果用于设备操作、计费或设备保护前，验证输出的格式和内容。
- 在模型响应之外保留原始标识，以便将输出与输入关联。
- 模拟服务调用失败。常见的 HTTP 或网络错误会使补全函数返回空字符串，即使 SQL 执行成功也可能没有有效结果。
- 监控服务错误、耗时和目标端接收情况。过滤空结果，并在应用中处理缺失或未通过验证的结果。

有关默认值、API 类型、SQL 函数签名和失败行为，请参见 [LLM 处理参考](llm-processing-reference.md)。

<span id="更多信息"></span>

[EMQX 5.10 的 LLM 集成功能](https://www.emqx.com/zh/blog/introducing-llm-integration-in-emqx-5-10)
