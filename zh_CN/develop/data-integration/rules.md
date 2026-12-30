---
description: "了解 EMQX 规则如何选择输入、转换字段和执行动作，以及重新发布与命名空间的行为。"
---

# EMQX 规则如何工作

规则从 MQTT 消息、服务端事件或集成 Source 中读取数据，通过 SQL 处理数据，再将每条结果交给一个或多个动作。

## 规则 SQL 的处理过程

规则通过 SQL 选择输入、筛选数据并生成结果。EMQX 会对每条结果执行规则配置的动作。

| 环节 | 配置 | 示例 |
| --- | --- | --- |
| 输入 | 在 `FROM` 中指定主题过滤器或事件。 | `"sensors/temperature"` 或 `"$events/client/disconnected"` |
| 输出字段 | 在 `SELECT` 中指定表达式和别名。 | `payload.temperature AS temperature` |
| 输入筛选 | 使用 `WHERE` 判断输入是否满足条件。 | `payload.temperature > 30` |
| 数组处理 | 使用 `FOREACH` 遍历数组。可用 `INCASE` 筛选元素，用 `DO` 定义各保留元素的输出。 | 为每个保留的传感器生成一条结果。 |
| 输出 | 配置一个或多个动作。 | 重新发布到 MQTT 主题、通过 Sink 转发，或输出到控制台进行调试。 |

如果 SQL 未生成结果，EMQX 会跳过该输入的动作。例如，输入不满足 `WHERE` 条件，或没有数组元素满足 `INCASE` 条件。

动作模板以 `${field}` 引用所选字段。例如，执行 `SELECT payload.temperature AS temperature` 后，动作可引用 `${temperature}`。如需其他字段，也应在 SQL 中明确选取。

## 选择动作

| 动作 | 用途 | 行为 |
| --- | --- | --- |
| [重新发布](rule-get-started.md#添加重新发布动作) | 将结果发送到另一个 MQTT 主题。 | 原始消息仍可送达原订阅者。启用直接投递后，会跳过匹配重新发布消息发布事件的规则。匹配消息投递事件的规则仍可能执行。 |
| [通过 Sink 转发](data-bridges.md#选择集成) | 将结果发送到外部系统。 | Sink 定义消息正文映射和投递行为，连接器提供连接设置。 |
| [控制台输出](manage-rules.md#查看控制台输出) | 调试时查看规则选取的数据。 | 调试完成后移除此动作。持续输出可能影响性能。 |

对于每条规则结果，EMQX 按配置顺序调用动作。异步动作可能晚于后续动作完成，因此调用顺序并不保证投递顺序。各目标之间没有共同的事务，也需分别验证下游是否收到结果。请在每个所需目标处检查消息正文，并核对该集成的投递设置。

<a id="example-select-one-field-from-a-clients-messages"></a>

## 示例：从指定客户端的消息中选取字段

```sql
SELECT
  payload.data AS d
FROM "t/#"
WHERE clientid = 'foo'
```

此规则选择客户端 `foo` 发布到匹配 `t/#` 的主题的消息，并将正文中的 `data` 提取为 `d`。动作可引用 `${d}`。

点号语法适用于 JSON 或已解码的映射。二进制正文需要先用 [Schema Registry 函数](schema-registry.md)解码，再选取字段。

## 命名空间行为

自 EMQX 6.0.3 起，`rule_engine.limit_selects_in_namespace` 默认开启。启用命名空间后，其中的规则只能由该命名空间下客户端的消息和客户端相关事件触发。如果规则未匹配，请检查[命名空间隔离机制](../../guides/multi-tenancy/namespace-overview.md#隔离机制)。

自 6.1.5 起，此设置也会限制命名空间内规则的重新发布主题。如果渲染后的主题尚未以 `<namespace>/` 开头，EMQX 会加上该前缀。此行为独立于 `mqtt.namespace_as_mountpoint`。全局规则，以及将 `rule_engine.limit_selects_in_namespace` 设为 `false` 的部署，直接使用渲染后的主题。参见[规则命名空间隔离](../../guides/multi-tenancy/namespace-overview.md#规则命名空间隔离)。

## 下一步

- [筛选并重新发布 MQTT 消息](rule-get-started.md)
- 查阅 [SQL 语法](./rule-sql-syntax.md)、[事件和字段](./rule-sql-events-and-fields.md)或 [SQL 函数](./rule-sql-builtin-functions.md)
- [使用 jq 处理 JSON](rule-sql-jq.md)
- [在路由前验证或转换消息](smart-data-hub.md)
