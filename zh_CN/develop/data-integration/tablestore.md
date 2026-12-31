---
description: "将 MQTT 测量值写入阿里云表格存储的时序表，并核对时序数据。"
---

# 将 MQTT 数据写入 Tablestore

配置表格存储（Tablestore）连接器和 Sink，将 MQTT 测量值写入时序表，并在控制台查询结果。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备时序表

在 Tablestore 控制台创建时序模型实例。在**实例管理**中打开实例的**实例详情**，选择**时序表列表**，点击**创建时序表**，创建 `timeseries_demo_with_data`。记录实例端点和名称，准备具有写入和查询权限的访问凭据。可以在**查询数据**中手动添加时间线，也可以在首次写入时由 Tablestore 创建。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **Tablestore**，将名称设为 `docs_tablestore`。
3. 配置以下字段。

   | 字段 | 本示例的值 |
   | --- | --- |
   | **Endpoint** | Tablestore 实例的访问 URL。 |
   | **实例名称** | Tablestore 实例标识。 |
   | **Access Key ID 和 Access Key Secret** | 有权访问目标表的凭据。 |
   | **存储模型类型** | `TimeSeries` |
   | **探测表名称** | 可选。填写 EMQX 有权访问的已有时序表名称。健康检查时，EMQX 查询指定表的元数据。未设置 `probe_table_name` 时，EMQX 会列出所有时序表。如果实例中有大量时序表，建议指定探测表以降低健康检查开销。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

Tablestore 端点默认使用 HTTPS。自 EMQX 6.3.3 起，可以通过**启用 TLS**自定义 TLS 设置。服务端证书验证默认开启。如果端点使用私有 CA，请提供签发 CA。参见[出站 TLS](../tls/index.md#出站-tls)。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_tablestore_send`。
2. 输入：

   ```sql
   SELECT
     payload.table AS table,
     payload.measurement AS measurement,
     payload.column_name AS column_name,
     payload.value AS value
   FROM "t/#"
   ```

3. 点击**添加动作**，选择 **Tablestore** 并创建 Sink。命名为 `docs_tablestore_sink`，选择已经创建的连接器。
4. 使用 TimeSeries 存储模型，并配置以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **数据源** | 为此数据流指定一个固定的标识。 |
   | **表名** | `${table}` |
   | **度量名称** | `${measurement}` |
   | **时间戳** | `NOW` |
   | **标签** | `location=office1` 和 `device=sensor1`。 |
   | **字段** | **列名**设为 `${column_name}`，**消息值**设为 `${value}`，启用 **Is Int**，关闭 **Is Binary**。 |

5. 创建 Sink 并保存规则。确认 Sink 出现在动作输出列表中。先验证写入，再调整备选动作和性能设置。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在机器上执行以下命令。将 `MQTT_HOST` 设为可访问的服务端地址，并按监听器要求添加认证和 TLS 选项。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-tablestore-001 -t t/1 -m '{"table":"timeseries_demo_with_data","measurement":"docs-tablestore-001","column_name":"cc","value":1}'
```

在 Tablestore 控制台中打开时序表，以**度量名称** `docs-tablestore-001` 和标签 `location=office1`、`device=sensor1` 查询。将当前时刻纳入查询范围。确认列 `cc` 的值为 `1`。

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| Tablestore 无新记录 | 检查规则输出是否包含所用的顶层别名、目标表是否为时序表、整数标志是否开启，以及查询是否包括当前时间。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 配置选项与行为

**表名称**、**度量名称**和字段的**列名**支持占位符。请确保规则 SQL 选出了动作引用的所有值。字段值可以是变量、布尔值、数值或二进制数据。数值默认按浮点数写入，启用 **Is Int** 后按整数写入。启用 **Is Binary** 后以二进制格式存储，否则以字符串存储。通过配置文件设置时，这两个选项也支持占位符。

**时间戳**可填写以微秒为单位的整数、解析为该整数的占位符，或使用 `NOW` 取当前时间。元数据更新模式选用 `MUM_IGNORE` 时跳过更新，选用 `MUM_NORMAL` 时创建缺失的元数据，并可能覆盖冲突的元数据。

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递和失败处理](delivery.md)。请根据实测吞吐量和延迟选择生产配置。
