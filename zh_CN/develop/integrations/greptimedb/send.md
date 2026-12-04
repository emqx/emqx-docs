---
description: "将 MQTT 温湿度读数写入 GreptimeDB，并查询测量表验证结果。"
---

# 将 MQTT 数据写入 GreptimeDB

把 MQTT 温湿度读数写入测量表 `mqtt_readings`，再按客户端 ID 查询目标表。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备目标库

准备 EMQX 可访问的 GreptimeDB gRPC 端点，以及访问目标数据库所需的凭据。本地示例使用端口 `4001`、数据库 `public`。GreptimeCloud 使用服务端点、端口 `443`、服务数据库名称和 TLS。请根据实际部署取得这些参数。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **GreptimeDB**，将名称设为 `docs_greptimedb`。
3. 配置以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **服务器地址** | GreptimeDB gRPC 端点，例如 `127.0.0.1:4001`。 |
   | **数据库** | 实际数据库。本例使用 `public`。 |
   | **用户名和密码** | GreptimeDB 访问凭据。 |
   | **TLS** | 连接 GreptimeCloud 的安全端点时启用。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](../manage-connectors.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在目标端查询结果，确认写入成功。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_greptimedb_send`。
2. 输入以下 SQL：

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **GreptimeDB** 并创建 Sink。将名称设为 `docs_greptimedb_sink`，选择已创建的连接器。
4. 将**时间精度**设为 `millisecond`，将**写入语法**设为以下行协议模板：

   ```text
   mqtt_readings,clientid=${clientid} temp=${payload.temp},hum=${payload.hum} ${timestamp}
   ```

5. 创建 Sink 并保存规则。确认 Sink 已出现在动作输出中。先验证写入，再配置备选动作和性能选项。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在机器执行以下命令。将 `MQTT_HOST` 设为可访问的服务端地址，并按监听器要求添加认证和 TLS 设置。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-greptimedb-001 -t t/1 -m '{"temp":27.5,"hum":41.8}'
```

在 GreptimeDB Dashboard 中选择连接器所用数据库，执行：

```sql
SELECT * FROM mqtt_readings WHERE clientid = 'docs-greptimedb-001';
```

确认新记录包含 `temp=27.5` 和 `hum=41.8`。

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| 查询不到 GreptimeDB 数据 | 确认 MQTT 正文包含行协议所需的字段，并在连接器对应的数据库中查询 `mqtt_readings`。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 配置选项与行为

自 EMQX 6.3.3 起，EMQX 写入前会检查有符号整数、无符号整数及时间戳的取值范围。不带 `i` 或 `u` 后缀的数值按 `float64` 写入。无效消息计入失败，同一批次内的有效消息仍可写入。

本例的 `${timestamp}` 使用毫秒，**时间精度**须为 `millisecond`。模板的字段值遵循行协议。字符串按行协议加引号，有符号整数使用 `i` 后缀，无符号整数使用 `u` 后缀。请确保发布的消息包含模板引用的字段。

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递和失败处理](../delivery.md)。请根据实测吞吐量和延迟选择生产配置。

在连接器的**高级设置**中，使用 **Time-To-Live (TTL)** 设置 GreptimeDB 自动创建的表的数据保留期限。如果查询需要使用指定的时间索引列名，请设置**自定义时间戳列名**。
