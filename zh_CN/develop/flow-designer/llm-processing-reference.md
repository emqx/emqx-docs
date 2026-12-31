# LLM 处理参考

配置模型服务提供商和补全配置后，您可以在规则 SQL 中调用模型，根据返回值判断调用结果。

## 提供商类型和端点

| 配置类型 | 追加到基础 URL 的路径 | 默认基础 URL | EMQX 提取的结果 |
| --- | --- | --- | --- |
| `openai_response` | `responses` | `https://api.openai.com/v1` | 当响应状态为 `completed` 时，拼接助手消息中所有 `output_text` 块的文本。 |
| `openai` | `chat/completions` | `https://api.openai.com/v1` | 响应应只包含一个候选项，取 `choices[0].message.content`。 |
| `anthropic` | `messages` | `https://api.anthropic.com/v1` | 取第一个内容块的文本，该块必须为文本类型。 |

Flow 设计器的 **OpenAI** 节点使用 `openai_response`。**Gemini** 节点使用 `openai`，基础 URL 为 `https://generativelanguage.googleapis.com/v1beta/openai/`。EMQX 6.3.4 没有单独的 `gemini` 提供商类型。请勿在基础 URL 中手动追加 `chat/completions`、`responses` 或 `messages`。

自定义端点必须接受所选类型的请求，并按 EMQX 预期的格式返回响应。仅修改地址无法转换 API 格式。参见 Google 的 [OpenAI 兼容接口](https://ai.google.dev/gemini-api/docs/openai)以及 OpenAI 的 [Responses](https://developers.openai.com/api/docs/guides/text) 和 [Chat Completions](https://developers.openai.com/api/reference/resources/chat/subresources/completions/methods/create)。

从 EMQX 6.3.3 开始，AI Completion 的内置 HTTP 客户端通过 `node.trusted_certs` 选择验证服务端证书时使用的默认 CA 证书包。默认值 `system_default` 表示使用操作系统的 CA 证书包。如果模型服务使用私有 CA 签发的证书，请参见[出站 TLS 的受信任 CA 证书](../../guides/network/tls-certificate.md#出站-tls-的受信任-ca-证书)。

## 配置节点字段

| 字段 | 说明 |
| --- | --- |
| **输入** | 选择规则字段或表达式，例如原始 `payload`。传入文本或二进制数据。对于结构化数据，请先序列化。 |
| **系统消息** | 每次调用时使用的提示词，补全配置默认为空字符串。 |
| **模型** | 填写模型 ID。确认账户权限、API 兼容性和模型生命周期。 |
| **API 密钥** | 服务提供商的访问凭证。请勿写入公开示例或客户端消息。 |
| **基础 URL** | EMQX 节点可访问的 API 根地址。留空时使用对应节点的默认地址。 |
| **输出结果别名** | 保存补全文本的变量名，例如 `summary`。在动作模板中使用 `${summary}` 引用。 |
| **最大令牌数** | 仅用于 Anthropic。必须为正整数，默认值为 `100`。 |
| **Anthropic 版本** | 提供商请求头的值为 `2023-06-01`。补全配置中的旧版本字段从 6.0.0 起已弃用。 |

建议使用字母或下划线开头的别名，后续字符可包含字母、数字和下划线。避免使用 SQL 关键字。动作模板引用的名称必须与别名一致。

两种 OpenAI 接口的默认模型均为 `gpt-4o`，Anthropic 的默认模型为 `claude-3-5-sonnet-20240620`。Gemini 表单的预设模型也可能已下线。请显式选择当前账户可用的模型。

## 超时和请求参数

| 提供商传输选项 | 默认值 | 用途 |
| --- | --- | --- |
| `connect_timeout` | `1s` | 建立 HTTP 连接。 |
| `recv_timeout` | `5s` | 等待接收数据。 |
| `checkout_timeout` | `1s` | 从连接池获取连接。 |
| `max_connections` | `50` | HTTP 连接池大小。 |

根据模型响应时间和应用允许的延迟设置超时。请在实际部署中测量并发量和吞吐量，这些配置不保证消息处理时延。

OpenAI Responses 请求包含 `model`、`input` 和 `instructions`。Chat Completions 请求包含 `model`、一条系统消息和一条用户消息。Anthropic 请求包含 `model`、`system`、一条用户消息和 `max_tokens`。节点只支持部分提供商参数，不提供会话历史、流式响应、工具执行或智能体循环。

## 在规则 SQL 中调用补全配置

```sql
SELECT
  clientid,
  ai_completion('sensor_summary', payload) AS summary
FROM "sensors/temp_humid"
WHERE summary != ''
```

`ai_completion` 的第一个参数是补全配置名称，与数据流名称无关。请先创建名为 `sensor_summary` 的补全配置，或使用 Flow 设计器自动生成的配置。在**集成** -> **规则**中打开对应规则，查看生成的 SQL，将示例中的 `sensor_summary` 替换为 `ai_completion` 的第一个参数值。

非空条件可阻止常见服务错误导致的空消息被重新发布，但无法验证生成文本是否正确。

| 函数签名 | 说明 |
| --- | --- |
| `ai_completion(profile_name, data)` | 使用补全配置中的系统提示词。 |
| `ai_completion(profile_name, prompt, data)` | 仅在本次调用中覆盖提示词。 |

三个参数依次为补全配置名称、提示词、数据。如果生成结果会触发重要操作，请勿使用不可信的输入构造提示词。

## 通过 API 管理提供商和补全配置

以下路径均以 `/api/v5` 为前缀。请使用具备相应权限和 `data_integration` 作用域的 EMQX API 密钥。Dashboard 登录凭证和模型服务的 API 密钥不能替代该密钥。

| 资源 | 操作 |
| --- | --- |
| `/ai/providers` | GET 查询列表，POST 创建提供商。 |
| `/ai/providers/{name}` | GET 查询，PUT 更新，DELETE 删除。 |
| `/ai/providers/{name}/models` | GET 获取提供商的模型 ID 列表。 |
| `/ai/models` | POST 提交提供商设置并查询模型，无需保存提供商。 |
| `/ai/completion_profiles` | GET 查询列表，POST 创建补全配置。 |
| `/ai/completion_profiles/{name}` | GET 查询，PUT 更新，DELETE 删除。 |

先创建提供商，再创建补全配置。配置中的 `provider_name` 引用该提供商，`type` 必须与提供商类型一致。配置根路径为 `ai.providers` 和 `ai.completion_profiles`。有关配置优先级和持久化，请参见[配置管理](../../guides/configuration/configuration.md)。

多条规则可以共享提供商和补全配置。修改或删除前请检查引用。清理时，先删除规则或其中的补全表达式，再删除补全配置，最后删除不再使用的提供商。请勿将密钥写入规则表达式。

## 判断调用结果和投递状态

| 情况 | 行为或检查方法 |
| --- | --- |
| HTTP 错误，例如密钥无效或请求被限流 | EMQX 记录错误并返回空字符串。 |
| HTTP 客户端返回连接或接收错误 | EMQX 记录错误并返回空字符串。 |
| 补全配置不存在 | `ai_completion` 触发规则求值错误。 |
| HTTP 请求成功，但响应结构不符合预期 | 规则求值可能失败，不一定返回空字符串。 |
| 返回非空文本 | 在后续操作前检查格式和语义。 |
| MQTT 发布得到确认 | 仍需验证模型结果和目标端是否收到消息。 |

模型请求同步执行。补全函数不提供动作缓冲、专用重试队列或恰好一次的调用保证。应用重发消息可能再次调用模型并产生费用。请同时检查规则错误、服务日志和目标端收到的结果。

完整示例参见 [OpenAI](openai-node-quick-start.md)、[Anthropic](anthropic-node-quick-start.md) 和 [Gemini](gemini-node-quick-start.md)。
