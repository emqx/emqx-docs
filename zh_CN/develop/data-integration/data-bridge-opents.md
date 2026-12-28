---
description: "将 MQTT 指标写入 OpenTSDB，并通过查询验证数据点。"
---

# 将 MQTT 指标写入 OpenTSDB

将一条 MQTT 指标写入 OpenTSDB，再在目标端查询该数据点。

本例适用于 EMQX 企业版 6.3.1。原写入和查询示例使用 OpenTSDB 2.4.0，在模拟运行的 x86 本地容器中验证。验证范围限于示例的数据流。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备目标端

准备 EMQX 可访问的 OpenTSDB HTTP 端点，确保指标 `cpu` 和标签策略允许写入。本例显式使用 EMQX 的毫秒级发布时间戳。

如果关闭了指标自动创建且 `cpu` 不存在，请让 OpenTSDB 管理员先创建该指标。对于启用了 UID API 的测试实例，可在可访问 OpenTSDB 的机器上发送以下请求，并按需提供认证和 TLS 选项：

```bash
OPENTSDB_URL=http://127.0.0.1:4242
curl --fail-with-body -X POST "$OPENTSDB_URL/api/uid/assign" \
  -H 'Content-Type: application/json' \
  -d '{"metric":["cpu"],"tagk":["host"]}'
```

分配成功时会返回指标和标签的 UID。如果名称已分配，可能返回 HTTP 400 和 `Name already exists`。请检查具体错误内容。标签策略还须允许测试使用的 `host` 值。参见 [OpenTSDB UID API](https://opentsdb.net/docs/build/html/api_http/uid/assign.html)。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **OpenTSDB**，将名称设为 `docs_opentsdb`。
3. 将**服务器地址**设为实际的 OpenTSDB HTTP 端点，例如 `http://127.0.0.1:4242`。
4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，等待连接器状态为**已连接**，再发布测试消息。

从 EMQX 6.3.3 起，通过 HTTPS 连接 OpenTSDB 时可使用**启用 TLS**配置出站 TLS。服务端证书验证默认开启。如果端点使用私有 CA，请提供签发 CA。参见[出站 TLS](../tls/index.md#出站-tls)。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_opentsdb_send`。
2. 输入：

   ```sql
   SELECT timestamp, payload.metric AS metric, payload.tags AS tags, payload.value AS value
   FROM "t/#"
   ```

3. 点击**添加动作**，选择 **OpenTSDB** 并创建 Sink。命名为 `docs_opentsdb_sink`，选择已创建的连接器。
4. 在**写入数据**中添加一行：**时间戳**使用 `${timestamp}`，**指标**使用 `${metric}`，**标签**使用 `${tags}`，**值**使用 `${value}`。标签直接引用已选取的映射，不要将其写成包含 JSON 的字符串。
5. 创建 Sink 并保存规则。确认动作输出中已列出该 Sink。先验证基本写入，再调整备选动作和性能选项。

<a id="4-publish-and-verify"></a>

## 发布并验证

1. 在 MQTT 客户端所在机器上执行以下命令。将 `MQTT_HOST` 设为可访问的服务端地址，并按监听器要求补充认证和 TLS 设置。

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-opentsdb-001 -t t/opents -m '{"metric":"cpu","tags":{"host":"docs-opentsdb-001"},"value":12}'
   ```

2. 使用部署要求的认证和 TLS 设置，发送以下 JSON 请求体到 OpenTSDB 的 `/api/query` 端点：

   ```json
   {"start":"1h-ago","queries":[{"aggregator":"last","metric":"cpu","tags":{"host":"docs-opentsdb-001"}}]}
   ```

   确认结果的指标为 `cpu`、标签为 `host=docs-opentsdb-001`，且最近的数据点值为 `12`。

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| 没有查到目标数据点 | 检查数值和时间戳单位，确认查询指标为 `cpu`，且主机标签与测试消息一致。 |
| 报告 `No such name for 'metrics': 'cpu'` | 按目标端策略创建指标，验证 Sink 送达数据点后重新查询。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 配置选项与行为

EMQX 的 `timestamp` 使用毫秒。请确保 OpenTSDB 端点接受该单位。规则输出和**写入数据**配置中的指标名、标签映射和数值应一致。请使用明确安装和配置的 OpenTSDB 实例，无需复用早期示例的第三方 Docker 镜像。

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递和失败处理](delivery.md)。请根据实测吞吐量和延迟选择生产配置。
