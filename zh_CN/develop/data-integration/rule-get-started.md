---
description: "创建 EMQX 规则，筛选 MQTT 消息，将选取的字段重新发布到另一个主题并验证结果。"
---

# 筛选并重新发布 MQTT 消息

创建一条规则，选出温度高于 30 的读数，并将所需字段重新发布到 `emqx/integration/alerts`。先订阅输出主题，再发布测试数据，对照输入和收到的消息。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中管理规则。
- 安装 [MQTTX CLI](https://mqttx.app/zh/cli)。示例使用本地服务端 `127.0.0.1:1883`。如有不同，请使用实际的主机、端口、TLS 设置和凭据。
- 确保测试部署中没有其他规则处理所用主题。示例使用全局规则，[命名空间行为](rules.md#命名空间行为)可能改变输出主题。

<a id="1-select-and-filter-fields"></a>

## 选择和筛选字段

在 EMQX Dashboard 中进入**数据集成** -> **规则** -> **创建**。将**规则 ID** 设为 `temperature_alert`，在 **SQL 编辑器**中输入：

```sql
SELECT
  payload.id AS id,
  payload.device_id AS device_id,
  payload.temperature AS temperature
FROM "emqx/integration/temperature"
WHERE payload.temperature > 30
```

MQTT 消息正文需为 JSON。其他格式请先使用 [Schema Registry](schema-registry.md) 解码。

有关其他语句，请参见编辑器下方的 **SQL 示例**或 [SQL 语法](rule-sql-syntax.md)。

### 根据描述生成 SQL

可选。从 EMQX 5.10.0 起提供 SQL 生成器，默认开启，可在 Dashboard 的**设置**中切换。在规则编辑器中点击 **SQL 生成器**，填写**任务描述**，也可以提供**相关主题**、**输入示例（JSON）**和**输出示例（JSON）**。

提供具有代表性的输入和预期输出示例，有助于生成器识别字段和结果结构。生成后，可在预览中编辑 SQL，也可应用后在 SQL 编辑器中继续修改。

本例可填写「从 `emqx/integration/temperature` 上的 JSON 正文中选取 `id`、`device_id` 和 `temperature`，只保留温度高于 30 的消息」。点击**生成**，检查结果，然后选择**应用 SQL** 或**返回表单**。添加动作前，应分别用匹配和不匹配的输入测试生成的 SQL。

### 添加动作前测试 SQL

开启**试一试**，选择 **SQL** 作为测试目标，将数据源设为**消息发布**，将**主题**设为 `emqx/integration/temperature`，填写以下消息正文：

```json
{"id":"rule-001","device_id":"sensor-01","temperature":32.5,"unit":"C"}
```

选择数据源后，测试面板会预填相应字段。例如，选择**消息发布**时，面板会预填客户端 ID、用户名、主题、QoS 和消息正文。如果修改了 SQL，请按规则实际使用的字段调整预填值。

点击**运行测试**，**输出结果**应包含：

```json
{"id":"rule-001","device_id":"sensor-01","temperature":32.5}
```

SQL 只选取了 `id`、`device_id` 和 `temperature`，因此结果中没有 `unit`。将 `temperature` 改为 `25` 后重新测试，应显示 `SQL Not Match`。要验证重新发布的消息是否送达，请执行下方的订阅测试。

<a id="add-republish-action"></a>
<a id="2-add-a-republish-action"></a>

## 添加重新发布动作

::: warning 重要提示
EMQX 不会对重新发布动作发出的消息执行授权检查。重新发布的目标主题可能超出原始发布客户端的权限范围。请使用固定的目标主题，或使用固定的主题前缀并限制变量可生成的后缀。客户端 ID 和消息载荷都可能由原始发布客户端控制。请勿直接用这些值决定目标主题。
:::

点击**添加动作**，将**动作类型**设为**重新发布**，填写以下字段。

| 字段 | 值 |
| --- | --- |
| **主题** | `emqx/integration/alerts` |
| **QoS** | `0` |
| **Retain** | `false` |
| **消息内容** | `${.}` |
| **直接投递** | `true` |

`${.}` 会渲染完整的 SQL 结果。`${temperature}` 则只引用 `temperature` 字段。若要原样重新发布 MQTT 消息正文，请在 SQL 输出中保留 `payload` 字段，并将重发布动作的**消息内容**设为 `${payload}`。

**直接投递**设为 `true` 后，重新发布的消息可以投递给订阅者，同时跳过匹配输出主题发布事件的规则。直接投递还会跳过对重新发布消息的 Schema 验证和消息转换。匹配消息投递事件的规则仍可能执行。点击**添加**，然后点击**保存**。

重新发布后，原始 MQTT 消息仍可送达 `emqx/integration/temperature` 的订阅者。如需拒绝无效的原始消息，请使用 [Schema 验证](schema-validation.md)。

### 重新发布链路与循环保护 <Badge type="tip" text="6.3.4+" />

一条规则重新发布消息时，如果在该动作尚未执行完毕的情况下又触发了另一条规则的重新发布动作，就形成了一条重新发布链路。如果同一条链路中某条规则的重新发布动作仍在执行，EMQX 会跳过该规则新触发的嵌套重新发布动作。规则重新发布的最大嵌套深度为 5 层（包括首次重新发布），EMQX 会跳过超出该深度的重新发布动作。已执行完毕的动作不再计入深度限制。Sink 的备选重新发布动作不计入这个上限。

因上述检查被跳过的动作计入该规则的 `actions.discarded` 指标，同一规则的其他动作仍会执行。如果下游主题没有收到重新发布的消息，请[检查规则的动作指标](manage-rules.md#检查执行情况)。

<a id="mqtt-50-properties"></a>

### MQTT 5.0 属性

可选。启用 **MQTT 5.0 消息属性**后，可在重新发布动作中设置以下属性。

| 属性 | 用途 |
| --- | --- |
| Payload Format Indicator | `false` 表示未指定字节格式，`true` 表示 UTF-8 字符数据。 |
| Message Expiry Interval | 消息可投递的最长时间，以秒为单位。 |
| Content Type | 消息正文的媒体类型，例如 `application/json`。 |
| Response Topic | 响应方应用使用的主题。 |
| Correlation Data | 应用用于匹配请求和响应的值。 |

### 命名空间行为

本例使用全局规则。将规则放到命名空间内时，命名空间可能影响触发行为和重新发布的输出主题。参见[命名空间行为](rules.md#命名空间行为)。

## 其他动作

### 添加控制台输出动作

调试时，可用**控制台输出**检查规则选取的结果。持续输出可能影响性能。参见[查看控制台输出](manage-rules.md#查看控制台输出)。

### 添加 Sink 转发动作

选择 Sink 动作，并选择或新建其连接器。按目标系统的[集成指南](data-bridges.md#选择集成)配置映射、投递行为及接收端验证。

<a id="test-rules"></a>
<a id="test-rule"></a>
<a id="test-the-rule"></a>
<a id="verify-the-result"></a>
<a id="3-verify-the-result"></a>

## 验证结果

在终端 A 订阅并等待确认：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-sub -t emqx/integration/alerts
```

在终端 B 发布一条满足条件的消息：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-001","device_id":"sensor-01","temperature":32.5,"unit":"C"}'
```

终端 A 应在 `emqx/integration/alerts` 上收到 JSON 消息，其中只有 `id`（`rule-001`）、`device_id`（`sensor-01`）和 `temperature`（`32.5`）。确认没有 `unit`。JSON 字段的顺序可能不同。

再发布一条低于阈值的消息：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-002","device_id":"sensor-01","temperature":25}'
```

订阅者应收不到 `rule-002`。继续发布一条满足条件的消息，确认订阅者仍然在线：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-003","device_id":"sensor-01","temperature":32.5,"unit":"C"}'
```

终端 A 应收到 `rule-003`。需同时确认正常消息可以送达，才能据此判断低温消息是否被筛除。

### 检查整条规则

可选。通过 Dashboard [追踪规则执行](manage-rules.md#追踪规则执行)，查看 SQL 和每个动作的结果。动作结果可辅助排查，最终仍需查看订阅者是否收到消息。

## 未收到消息时如何排查

| 现象 | 检查项 |
| --- | --- |
| 没有匹配的执行记录 | 确认主题、启用状态、命名空间以及 `temperature` 是否为数字。 |
| SQL 执行失败 | 检查 JSON 语法和选取的字段名，在 SQL 测试中重用同样的消息正文。 |
| 规则成功但没有收到消息 | 确认订阅者先就绪、连接到同一个服务端，且有输出主题的订阅权限。核对命名空间前缀。 |
| 收到额外或重复消息 | 检查输入和输出主题上是否有其他规则，确认示例动作的直接投递为 `true`。 |

## 清理

按 Ctrl+C 停止订阅者。如果需要保留规则配置，在**数据集成** -> **规则**中关闭示例规则的**启用**开关。也可使用**更多** -> **删除**移除 `temperature_alert`。请保留仍需使用的规则。示例发布均未设置 Retain。

<a id="find-and-maintain-rules"></a>

## 下一步

- [管理和排查规则](manage-rules.md)，查看指标及关联的 Sink 和 Source。
- [向 HTTP 端点发送 MQTT 消息](data-bridge-webhook.md)。
- [选择其他集成](data-bridges.md)。
