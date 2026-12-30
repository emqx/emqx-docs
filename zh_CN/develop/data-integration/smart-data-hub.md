---
description: "使用 Schema 验证、消息转换和编解码功能，在消息投递或转发到外部系统前检查和处理 MQTT 数据。"
---

# 验证和转换 MQTT 数据

EMQX 提供 Schema 验证、消息转换和编解码功能，可在投递消息或与外部系统集成前检查和处理 MQTT 数据。

在 Dashboard 的 **Smart Data Hub** 中，可以配置 **Schema Registry**、**Schema 验证**和**消息转换**。

| 目标 | 功能 | 效果 |
| --- | --- | --- |
| 拒绝不符合 Schema 或条件的消息正文 | [Schema 验证](schema-validation.md) | 对匹配所配置主题过滤器的发布执行验证。失败时可以丢弃消息或断开发布者的连接。 |
| 在路由前更改正文、主题、QoS、Retain 标志或用户属性 | [消息转换](message-transformation.md) | 后续规则和订阅者接收到转换后的消息。 |
| 编解码结构化消息正文 | [Schema Registry](schema-registry.md) | 存储用于验证、编码和解码的 Schema，也支持来自[外部 Confluent 注册表](schema-registry.md#外部-schema-registry)的 Avro Schema。 |
| 筛选规则输入或调整动作输出字段 | [规则 SQL](rule-get-started.md) | 为动作生成结果。规则筛选不会拒绝原始 MQTT 发布。 |

如果部署显式配置了 `EMQX_FEATURES`，请按任务启用 `schema_validation`、`message_transformation`，或用于规则处理的 `data_integration`。关联依赖会自动启用。使用默认的 `FULL` 预设时，无需额外配置。参见[功能门控](../../get-started/deploy/feature-gates.md)。

## 处理顺序

发布通过授权后，EMQX 先执行匹配的验证，再依次执行匹配的转换，之后进行规则处理和订阅投递。验证或转换失败时，是否继续处理取决于配置的失败动作。

验证检查的是转换前的消息正文，因此验证条件应与发布者发送的数据格式一致。多项转换按配置顺序执行。

## 数据格式与处理示例

- [JSON Schema](schema-registry-example-json.md)：根据已注册的 Schema 筛选规则输入。
- [Avro](schema-registry-example-avro.md)：在二进制记录与 JSON 之间转换。
- [Protobuf](schema-registry-example-protobuf.md)：针对指定的消息类型，在二进制与 JSON 之间转换。
- [Sparkplug B](./sparkplug.md)：解码指标并解析指标别名。
- [自定义 HTTP 编解码器](schema-registry-example-external-http.md)：通过自行部署的服务执行转换。
- [jq](rule-sql-jq.md)：在规则 SQL 中遍历、拆分或过滤 JSON 数据。
