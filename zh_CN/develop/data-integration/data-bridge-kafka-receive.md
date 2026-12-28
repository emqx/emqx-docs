---
description: "通过 Kafka Source 消费记录，将消息值重新发布给 MQTT 订阅者。"
---

# 通过 MQTT 接收 Apache Kafka 消息

使用 Kafka Source 消费 `testtopic-out` 中的消息，将消息值重新发布到 MQTT 主题 `kafka/incoming`，并在 MQTT 订阅端验证结果。

**测试环境**为 Docker 中运行的 EMQX Enterprise 6.3.1 和 Apache Kafka 3.9.1。连接器、Source 和规则均通过 Dashboard 创建，MQTTX CLI 订阅者收到了两条不同的 Kafka 记录。

## 前提条件

- 启动 Docker 并安装 [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)。
- 如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。
- 如果 `docs-di-kafka` 尚未运行，先按[发送教程](data-bridge-kafka.md#1-prepare-the-kafka-topic)启动 Kafka 容器。本任务可跳过发送用的连接器、Sink 和规则。
- 使用有权创建连接器和规则的账号登录 [Dashboard](http://127.0.0.1:18083)。此本地环境允许匿名 MQTT 连接。使用其他 Broker 时，请提供实际凭证，并确认客户端有权订阅 `kafka/incoming`。

使用现有 Kafka 集群时，请使用可达的引导主机和 Broker 通告地址，并按实际情况配置认证和 TLS，使用与集群匹配的客户端工具。测试发布者需要有权向 `testtopic-out` 写入，EMQX 需要有权通过消费组 `emqx-docs-check` 消费该主题。使用专用的测试主题和消费组。

<a id="1-prepare-the-kafka-topic-and-connector"></a>

## 准备 Kafka 主题和连接器

1. 在本机创建并检查 Kafka 主题。

   ```bash
   docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --create --if-not-exists --topic testtopic-out --partitions 1 --replication-factor 1
   docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --describe --topic testtopic-out
   ```

   确认主题包含一个分区，并已选出分区领导者。

2. 进入**集成** → **连接器** → **创建**，选择 **Kafka Consumer** 并点击**下一步**。列表为空时，直接选择 **Kafka Consumer** 卡片。
3. 配置连接器。

   - **连接器名称**：`my-kafka-consumer`
   - **主机列表**：`kafka:9092`。有关 IPv6 地址格式和 IP 地址族设置，请参见[网络要求](data-bridge-kafka-reference.md#网络要求)。
   - **认证**：选择**无**。
   - **启用 TLS**：本示例中关闭。

4. 点击**测试连接**。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器已连接。

Kafka Consumer 和 Kafka Producer 使用不同类型的连接器。其他部署的配置见[认证方式](data-bridge-kafka-reference.md#authentication-method)。

<a id="2-create-the-source-and-rule"></a>

## 创建 Source 和规则

1. 进入**集成** → **规则** → **创建**，将规则 ID 设为 `kafka-to-mqtt`。
2. 在**数据输入**中选择默认的**消息**卡片，点击**删除**并确认。
3. 点击**添加输入**，将**输入类型**设为 **Kafka Consumer**，保持 **Source** 为**创建 Source**。
4. 将**名称**设为 `kafka-in`，连接器选择 `my-kafka-consumer`。
5. 将 **Kafka 主题名称**设为 `testtopic-out`，**消费组 ID** 设为 `emqx-docs-check`。本示例使用 UTF-8，将 **Key 编码模式**和**编码模式**均设为**无**。
6. 将**偏移重置策略**保留为 `latest`。只有消费组没有有效的已提交偏移量时，才应用该策略。
7. 点击**创建**，确认 Source 已添加到**数据输入**。检查 Dashboard 生成的 SQL 使用实际的 Source 名称。

```sql
SELECT * FROM "$sources/kafka_consumer:kafka-in"
```

<a id="3-republish-the-message-value"></a>

## 重新发布消息值

打开**动作输出**，点击**添加动作**，将**动作类型**设为**消息重发布**，填写以下字段。

| 字段 | 值 |
| --- | --- |
| **主题** | `kafka/incoming` |
| **QoS** | `1` |
| **Retain** | `false` |
| **Payload** | `${value}` |
| **直接派发** | 保持默认值 `false` |

点击**添加**。确认重发布动作已出现在**动作输出**中，再回到规则页面点击**保存**。规则通过此动作将 Source 记录作为 MQTT 消息发布。如果应用需要包含主题、键、偏移量和时间戳在内的整条记录，可使用 `${.}`。

<a id="4-verify-the-mqtt-message"></a>

## 验证 MQTT 消息

在本机的一个终端订阅输出主题，保持订阅运行。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i kafka-check-sub -t kafka/incoming -q 1
```

确认订阅成功，Source 已连接。然后在另一个终端检查消费组状态。

```bash
docker exec docs-di-kafka /opt/kafka/bin/kafka-consumer-groups.sh --bootstrap-server kafka:9092 --describe --group emqx-docs-check --state
```

在此单节点环境中，等待消费组状态变为 `Stable` 且成员数为 1，再启动 Kafka 生产者。

```bash
docker exec -it docs-di-kafka /opt/kafka/bin/kafka-console-producer.sh --bootstrap-server kafka:9092 --topic testtopic-out
```

输入以下内容并按 Enter。

```json
{"test_id":"kafka-in-001","temperature":25.6}
```

确认 MQTT 订阅端在 `kafka/incoming` 收到相同的 payload。再在 Kafka 生产者中输入第二条消息并按 Enter。

```json
{"test_id":"kafka-in-002","temperature":25.6}
```

确认第二条消息已送达。重复测试时请使用新的测试 ID。Source 已连接和计数增加是中间检查点，订阅端收到匹配的 MQTT 消息才能确认整个流程已跑通。

若未收到消息，请检查规则是否启用、Source 名称是否正确，以及重发布的 **Payload** 是否为 `${value}`。重新检查消费组状态，等其进入 `Stable` 后，再用新的测试 ID 发布。使用 `latest` 时，在消费组首次确定消费位置之前写入的消息可能被跳过。已有的有效提交偏移量优先于重置策略。检查是否有其他消费者使用 `emqx-docs-check`，排查本示例时请勿重置共享消费组的偏移量。

## 清理

按 **Ctrl+C** 停止 Kafka 生产者和 MQTT 订阅者。在 Dashboard 中依次删除 `kafka-to-mqtt`、`kafka-in` 和未使用的 `my-kafka-consumer`。

如果也完成了发送教程，请依次删除尚未清理的 `mqtt-to-kafka`、`kafka-send` 和未使用的 `my-kafka`。两个方向都测试完毕后，可删除 Kafka 容器。以下命令会删除测试环境中的主题、记录和消费组偏移量。

```bash
docker stop docs-di-kafka
docker rm -v docs-di-kafka
```

如需继续其他集成测试，请保留 `emqx-integration` 和 `emqx-integration-network`。否则，请按 [HTTP 集成教程的清理步骤](data-bridge-webhook.md#清理)删除共享测试环境。

接下来可以[选择其他集成](data-bridges.md)、[发送消息到 Kafka](data-bridge-kafka.md)，或查看 [Kafka 集成参考](data-bridge-kafka-reference.md)和[投递与失败处理](delivery.md)。
