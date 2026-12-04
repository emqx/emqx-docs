---
description: "将 MQTT 消息写入 Cassandra 表，并查询已存储的消息正文。"
---

# 将 MQTT 数据写入 Cassandra

配置 Cassandra 连接器和 Sink，将 MQTT 消息写入 `mqtt.mqtt_msg`，然后查询目标表核对正文。

## 前提条件

- Cassandra 连接器支持 Cassandra 3.x。Cassandra 4.x 不在支持范围内。
- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备目标库

如果已有 Cassandra 3.x 实例，可直接连接。若 EMQX 在本机运行，可使用 Docker 启动一个仅向本机开放端口的临时 Cassandra 实例。命令会在容器后台启动服务。

```bash
docker run -d --name cassa --rm -p 127.0.0.1:9042:9042 cassandra:3.11.14
docker exec -it cassa cqlsh
```

如果 Cassandra 尚未就绪，稍等片刻后重试 `cqlsh`。如果 EMQX 也在容器中运行，请使用共用容器网络和 EMQX 可访问的 Cassandra 地址。

在已有的 Cassandra 服务上打开 `cqlsh`。执行下面的语句创建测试键空间和表。此处使用单副本的 `SimpleStrategy`。生产环境请使用与拓扑相符的复制策略。

```sql
CREATE KEYSPACE mqtt WITH REPLICATION = {'class': 'SimpleStrategy', 'replication_factor': 1};
CREATE TABLE mqtt.mqtt_msg (
  msgid text, topic text, qos int, payload text, arrived timestamp,
  PRIMARY KEY (msgid, topic)
);
```

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **Cassandra**，将名称设为 `docs_cassandra`。
3. 填写以下连接参数。

   | 字段 | 本示例的值 |
   | --- | --- |
   | **服务器地址** | Cassandra 节点地址，例如 `127.0.0.1:9042`。 |
   | **键空间** | `mqtt` |
   | **认证和 TLS** | 按实际 Cassandra 部署要求配置。参阅[配置出站 TLS](../manage-connectors.md#配置出站-tls)。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](../manage-connectors.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。写入结果需在目标库中验证。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_cassandra_send`。
2. 输入：

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **Cassandra** 并创建 Sink。命名为 `docs_cassandra_sink`，选择已创建的连接器。
4. 将 **CQL 模板**设为以下 INSERT 语句。键空间使用连接器中的配置。

   ```sql
   insert into mqtt_msg(msgid, topic, qos, payload, arrived) values (${id}, ${topic}, ${qos}, ${payload}, ${timestamp})
   ```

5. 创建 Sink 并保存规则。确认 Sink 已在动作输出中列出。先验证写入，再调整备选动作和性能设置。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在机器上运行下列命令。使用可访问的服务端地址作为 `MQTT_HOST`，并按监听器要求添加认证和 TLS 选项。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-cassandra-001 -t t/1 -m '{"sample_id":"docs-cassandra-001","msg":"hello Cassandra"}'
```

在 `cqlsh` 中查询：

```sql
SELECT * FROM mqtt.mqtt_msg;
```

在 `payload` 中查找 `docs-cassandra-001`。主键由 EMQX 消息 ID 和主题组成，请核对这次新增的记录。

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| 写入成功但查询结果为空 | 确认查询所用的键空间和表、查询范围、读取权限及示例标识。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 投递行为

可按写入要求选择[同步或异步请求模式](../delivery.md#同步请求和异步请求)，并在 Sink 写入失败时配置[备选动作](../delivery.md#备选动作)。

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递和失败处理](../delivery.md)。请根据实测吞吐量和延迟选择生产配置。
