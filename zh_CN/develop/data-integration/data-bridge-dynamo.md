---
description: "在 DynamoDB 中使用显式的分区键和排序键存储 MQTT 消息。"
---

# 将 MQTT 数据写入 DynamoDB

使用连接器和 Sink 将 MQTT 消息写入带分区键和排序键的 DynamoDB 表，再查询目标项验证写入结果。

消息写入流程适用于 EMQX 企业版 6.3.1，原示例在 DynamoDB Local 3.1.0 上验证。AWS IAM 角色、区域端点及服务配额应在实际 AWS 部署中验证。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备目标表

准备名为 `mqtt_msg` 的 DynamoDB 表，分区键为 **String** 类型的 `device_id`，排序键为 **Number** 类型的 `timestamp`。使用表所在的 AWS 区域以及有权读写此表的凭据。

### 搭建 DynamoDB Local

启动本地服务，再用 AWS CLI 创建示例表。在连接器中使用相同的区域和测试密钥，并填写 EMQX 可访问的本地端点。这些测试密钥仅用于 DynamoDB Local。使用 `-inMemory` 时，服务停止后会丢弃测试数据。如果启动时未指定 `-sharedDb`，创建表、配置连接器和查询结果时须使用同一个访问密钥 ID 和区域。

```bash
docker run --rm -d --name dynamodb-local -p 8000:8000 amazon/dynamodb-local:3.1.0 -jar DynamoDBLocal.jar -inMemory -sharedDb

export AWS_ACCESS_KEY_ID=local
export AWS_SECRET_ACCESS_KEY=local
export AWS_DEFAULT_REGION=us-west-2

aws dynamodb create-table \
  --endpoint-url http://127.0.0.1:8000 --table-name mqtt_msg \
  --attribute-definitions AttributeName=device_id,AttributeType=S AttributeName=timestamp,AttributeType=N \
  --key-schema AttributeName=device_id,KeyType=HASH AttributeName=timestamp,KeyType=RANGE \
  --billing-mode PAY_PER_REQUEST
```

<a id="2-create-the-connector"></a>

## 创建连接器

1. 进入 Dashboard 的**数据集成** -> **连接器** -> **创建**。
2. 选择 **DynamoDB**，将名称设为 `docs_dynamodb`。
3. 配置以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **DynamoDB 区域** | 表所在的 AWS 区域。 |
   | **DynamoDB 端点** | 实际服务端点，或 DynamoDB Local 的本地端点。 |
   | **AWS Access Key ID 和 AWS Secret Access Key** | 同时填写两个字段。如果部署可使用 ECS 任务角色或 EC2 实例角色，可以同时留空。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_dynamodb_send`。
2. 输入以下 SQL：

   ```sql
   SELECT
     clientid AS device_id,
     timestamp,
     topic,
     payload
   FROM "t/#"
   ```

3. 点击**添加动作**，选择 **DynamoDB** 并创建 Sink。命名为 `docs_dynamodb_sink`，选择此前创建的连接器。
4. 将**表**设为 `mqtt_msg`、**分区键**（Hash Key）设为 `device_id`、**排序键**（Range Key）设为 `timestamp`。将**消息模板**留空，以写入规则选出的全部字段，包括键属性。如果后续添加了可选模板字段，请核对**未定义变量作为 Null**的设置。
5. 创建 Sink 并保存规则。确认 Sink 出现在动作输出中。先验证基本写入，再调整备选动作和性能设置。

<a id="4-publish-and-verify"></a>

## 发布并验证

1. 在 MQTT 客户端所在机器执行以下命令。使用可访问的服务端地址作为 `MQTT_HOST`，并按监听器要求添加认证和 TLS 选项。

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-dynamodb-001 -t t/1 -m '{"sample_id":"docs-dynamodb-001","msg":"hello DynamoDB"}'
   ```

2. 在 DynamoDB 控制台打开 `mqtt_msg`，按分区键 `device_id=docs-dynamodb-001` 查询。检查最新的项，确认 `payload` 中包含 `docs-dynamodb-001`，且 `timestamp` 为数字。对于 DynamoDB Local，请执行 `aws dynamodb scan --table-name mqtt_msg`，并指定本地端点及建表时使用的区域和凭据。

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| 查询不到测试项 | 确认 `device_id` 为字符串、`timestamp` 为数字，且规则结果包含这两个字段。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 配置选项与行为

从 EMQX 6.0.4 起，连接器可使用 ECS 任务角色或 EC2 实例角色的凭据。两个访问密钥字段必须同时填写或同时留空。请为角色授予所需的 DynamoDB 操作权限。EMQX 通过 ECS 任务角色或 EC2 实例元数据获取临时凭据，并在凭据过期前刷新。

分区键和排序键必须填写输出字段名。本例使用规则中显式选取的 `device_id` 和 `timestamp`，而不是 `${clientid}` 等模板。消息模板留空时写入完整规则结果。使用相同的一组分区键和排序键会写入同一项。

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递和失败处理](delivery.md)。请根据实测吞吐量和延迟选择生产配置。

## 记录客户端上下线事件

创建独立的事件表，例如 `mqtt_client_events`，键结构与 `mqtt_msg` 相同。新建 Sink 并复用连接器，将**表**设为事件表，**分区键**和**排序键**仍分别为 `device_id` 和 `timestamp`，**消息模板**留空。规则 SQL 选出事件字段和两个表键。

```sql
SELECT clientid AS device_id, timestamp, event
FROM "$events/client/connected", "$events/client/disconnected"
```

连接并断开一个测试 MQTT 客户端。按客户端 ID 查询事件表，确认其中有 `client.connected` 和 `client.disconnected` 及对应时间戳。如果两条事件的分区键和排序键都相同，它们会写入同一个条目。历史事件主题别名见[事件参考](rule-sql-events-and-fields.md)。
