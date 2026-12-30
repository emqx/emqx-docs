---
title: Gemini
---

<span id="快速开始-使用-gemini-节点创建-flow"></span><span id="场景描述"></span>

# 将 Gemini 分析结果发回 MQTT 发布客户端

创建一条数据流，将传感器数据发送给 Gemini，并将模型回复重新发布到包含发布者客户端 ID 的主题。

Gemini 节点使用 Google 提供的 OpenAI 兼容 Chat Completions API。模型输出仅供参考。设备保护应使用确定性规则和经过验证的控制逻辑。

## 前提条件

- 准备一个有权管理数据集成的 EMQX Dashboard 账户。
- 准备 Gemini API 密钥和支持 Google [OpenAI 兼容接口](https://ai.google.dev/gemini-api/docs/openai)的文本模型。
- 检查[模型生命周期](https://ai.google.dev/gemini-api/docs/deprecations)。表单中的预设值 `gemini-2.0-flash` 不保证仍然可用。
- 允许 EMQX 通过 HTTPS 访问 `generativelanguage.googleapis.com`。使用模拟数据，注意模型调用可能产生费用。
- 使用客户端 ID `docs-gemini-001` 连接 MQTT 客户端，授予其发布到 `devices/reading` 和订阅 `devices/docs-gemini-001/reply` 的权限。

路由使用 EMQX 实际采用的 `clientid`，与消息体中的字段或输入主题的最后一层无关。客户端 ID 覆盖和租户前缀可能影响该值。请通过[授权](../authorization/index.md)限制订阅权限，仅按客户端命名主题无法实现访问隔离。

<span id="创建流程"></span>

## 创建数据流

在 EMQX Dashboard 中，进入**集成** -> **Flow 设计器**，点击**创建 Flow**。依次连接**消息** -> **数据处理** -> **Gemini** -> **消息重发布**节点。

1. 在**消息**节点中，将主题设为 `devices/reading`。精确匹配输入主题，避免再次处理 `devices/.../reply` 上的回复。
2. 在**数据处理**节点中选择 `clientid`，转换函数留空，别名设为 `clientid`。这样路由无需依赖模型返回的内容。
3. 配置 **Gemini** 节点。

   | 字段 | 值 |
   | --- | --- |
   | **输入** | `payload` |
   | **系统消息** | `分析振动、温度和压力读数。如果同一条读数中振动大于 8 且温度大于 80，指出两项均超过阈值。只返回一句简短提示，不要断言发生故障或建议自动控制操作。` |
   | **模型** | 账户可用且支持 Chat Completions 的文本模型。 |
   | **API 密钥** | Gemini API 密钥。 |
   | **基础 URL** | `https://generativelanguage.googleapis.com/v1beta/openai/` |
   | **输出结果别名** | `ai_reply` |

4. 在**消息重发布**节点中，将主题设为 `devices/${clientid}/reply`，消息内容设为 `${ai_reply}`，保持 **Retain** 关闭。
5. 保存各节点，将数据流保存为 `gemini_advisory`。
6. 在**集成** -> **规则**中打开对应规则，检查生成的 SQL 和动作。如果没有 `WHERE` 子句，请添加 `WHERE ai_reply != ''`。如果已有条件，请用 `AND` 将 `ai_reply != ''` 与原条件组合。保存规则并刷新数据流。

截图用于说明操作位置。如主题、别名、模型或测试数据与截图不同，请以本例为准。

<img src="./assets/gemini_node_flow.png" alt="数据流节点连接示例" width="2148" height="1196" style="height: auto;" />

<img src="./assets/gemini_node_rule_page.png" alt="Flow 设计器生成的规则" width="2156" height="1438" style="height: auto;" />

<span id="测试-flow"></span>

## 发布消息并验证路由

可使用 [MQTTX](https://mqttx.app/zh)、设备或 Dashboard 中的**诊断工具** -> **WebSocket 客户端**进行测试。

使用客户端 `docs-gemini-001` 先订阅 `devices/docs-gemini-001/reply`，再向 `devices/reading` 发布以下 JSON 消息：

```json
{"vibration":9.5,"temperature":85,"pressure":1.2}
```

确认 `devices/docs-gemini-001/reply` 收到非空提示，准确指出振动和温度都超过阈值。措辞可以不同，但不应出现虚构读数或未经证实的故障判断。

再连接客户端 `docs-gemini-002`，订阅其对应的回复主题并发送另一组读数。确认回复主题使用第二个客户端 ID。此测试仅验证路由，订阅权限需单独验证。

点击**开始测试**可查看消息处理路径。使用**输入模拟数据**时，请显式设置与回复主题对应的 `clientid`，模拟数据不会自动继承真实发布者的身份。测试可能实际调用模型并发布消息。退出编辑模式后，在节点的**概览**页签查看统计信息。

<img src="./assets/gemini_node_test_result.png" alt="数据流测试结果" width="1963" height="1125" style="height: auto;" />

<img src="./assets/gemini_node_statistics.png" alt="节点统计信息" width="1792" height="1216" style="height: auto;" />

## 排查问题并清理测试配置

| 现象 | 检查方法 |
| --- | --- |
| 回复出现在其他主题 | 核对发布者实际使用的客户端 ID、选取的 `clientid` 字段和重新发布主题模板。 |
| 无法获取 Gemini 模型列表 | Dashboard 通过浏览器直接获取模型列表。请检查浏览器能否访问基础 URL 下的 `models` 接口。实际调用模型时，由 EMQX 节点发送请求，请单独检查节点到 Gemini 的网络连接。 |
| Gemini 请求失败 | 检查基础路径 `/v1beta/openai/`、密钥和模型可用性。此节点不能使用原生 `generateContent` 地址。 |
| 过滤空结果后没有回复 | 检查服务错误、配额、限流、模型可用性及请求超时。 |
| 模型输出不符合要求 | 验证结果。需要精确判断阈值时，请改用 SQL。 |

停止测试，停用或删除示例规则。确认没有其他引用后再删除补全配置和提供商。参见 [LLM 处理参考](llm-processing-reference.md)。
