---
description: "将 MQTT 消息写入 Apache Doris 的 mqtt.emqx_messages 表，并查询目标端验证投递。"
---

# 将 MQTT 数据写入 Apache Doris

配置连接器和 Sink，将 MQTT 消息写入 `mqtt.emqx_messages`，然后查询实际写入的记录。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备目标库

如果需要搭建本地测试集群，请参见 [Apache Doris Docker Compose 快速开始](https://doris.apache.org/docs/dev/getting-started/quick-start/#quick-deployment-with-docker)。使用 [MySQL 客户端](https://doris.apache.org/docs/dev/getting-started/quick-start/#run-your-first-query)连接 Doris Frontend 的 MySQL 兼容端点。使用有权创建测试数据库和表的账户执行以下 SQL。生产环境应为连接器使用单独的账户，并按需授予表权限。

```sql
CREATE DATABASE mqtt;
USE mqtt;
CREATE TABLE emqx_messages (
  clientid VARCHAR(255),
  topic STRING,
  payload STRING,
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
```

此例使用单副本测试表。生产环境请按集群要求选择副本策略。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 EMQX Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **Doris**，将连接器命名为 `docs_apache_doris`。
3. 配置以下字段。

   | 字段 | 本示例的值 |
   | --- | --- |
   | **服务器地址** | Doris Frontend 的 MySQL 端点，例如 `127.0.0.1:9030`。 |
   | **数据库名称** | `mqtt` |
   | **用户名和密码** | 为此表配置的 Doris 访问账户。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](../manage-connectors.md#排查连接测试失败)，修正后重新测试。
5. 测试通过后点击**创建**。测试连接后，还需要查询目标表验证写入。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_apache_doris_send`。
2. 输入规则 SQL：

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **Apache Doris** 并新建 Sink。命名为 `docs_apache_doris_sink`，选择前面创建的连接器。
4. 将**批量请求大小**设为 `1` 进行首次测试。根据所需行为配置**未定义变量作为 Null**，此选项影响缺失值的存储方式。将 **SQL 模板**设为：

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES(
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

5. 创建 Sink 并保存规则。确认 Sink 出现在规则的动作输出列表。先验证基本写入，再调整备选动作或性能参数。

### SQL 模板兼容性

自 EMQX 6.3.1 起，启用批处理时，EMQX 会在创建 Sink 时解析 SQL 模板，按 Doris 兼容语法转义文本和二进制占位符值，并拒绝不受支持的模板。模板必须是一条仅配置单行值的 Doris `INSERT INTO ... VALUES` 语句。占位符可用作完整的值，也可出现在普通或原始字符串字面量中。

模板不支持 SQL 注释、动态标识符、配置多行值、`INSERT SELECT`、行别名和 `ON DUPLICATE KEY UPDATE`。新版验证可能会拒绝早期版本接受的模板，请在升级前修改不兼容的模板。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在机器上执行下列命令。将 `MQTT_HOST` 设为服务端的可访问地址，并按监听器要求添加认证和 TLS 选项。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-apache-doris-001 -t t/1 -m '{"sample_id":"docs-apache-doris-001","msg":"hello Apache Doris"}'
```

在连接到 Doris 的 MySQL 客户端中查询：

```sql
SELECT clientid, topic, payload FROM mqtt.emqx_messages WHERE clientid = 'docs-apache-doris-001';
```

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| Doris 没有新记录 | 确认使用了 Doris 连接器和数据库 `mqtt`，并检查 INSERT 模板是否受当前 EMQX 版本支持。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 投递行为

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递与失败处理](../delivery.md)。请根据实测吞吐量和延迟选择生产配置。

### 记录客户端事件

可选。此示例使用独立的规则和 Sink，复用连接器。在同一数据库中创建事件表：

```sql
CREATE TABLE emqx_client_events (
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
```

输入规则 SQL：

```sql
SELECT
  *
FROM
  "$events/client/connected", "$events/client/disconnected"
```

使用下列 Sink SQL 模板：

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  FROM_UNIXTIME(${timestamp}/1000)
)
```

保存事件规则后，用测试 MQTT 客户端建立连接再断开。查询事件表，核对客户端 ID 和事件时间：

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-apache-doris-001';
```

预期看到对应的 `client.connected` 和 `client.disconnected` 事件。复用旧客户端 ID 时，查询也可能返回历史事件。当前事件主题使用斜杠，旧的下划线别名仍保留用于兼容。

### 调整连接器和 Sink 参数

可在连接器的**高级设置**中调整连接池大小、启动超时和健康检查间隔。连接池大小按 EMQX 节点计算，参阅[设置连接池大小](../manage-connectors.md#设置连接池大小)。

在 Sink 的**高级设置**中，可调整缓冲池大小、单个缓冲工作进程的队列容量、请求超期时间、批量大小、请求模式和飞行窗口。将批量大小设为 `1` 时逐条写入。启用批量写入前，请核对本页的 SQL 模板兼容性。异步模式下，MQTT 发布成功后仍应检查目标表。
