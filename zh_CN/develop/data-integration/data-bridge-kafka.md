---
description: "通过 Kafka 生产者连接器和 Sink 发送 MQTT 消息，并消费 Kafka 记录以验证投递。"
---

# 将 MQTT 消息发送到 Apache Kafka

将匹配主题过滤器 `t/#` 的 MQTT 消息写入 Kafka 主题 `testtopic-in`，再从 Kafka 读取记录以验证投递。

**测试环境**为 Docker 中运行的 EMQX Enterprise 6.3.1 和 Apache Kafka 3.9.1。通过 Dashboard 创建连接器、Sink 和规则后，使用 Kafka 容器内的工具读取并确认了两条不同的测试消息。

## 前提条件

- 启动 Docker 并安装 [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)。
- 如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。该步骤会启动独立的 EMQX 节点，并保留快速开始教程中原有的认证设置。
- 使用有权创建连接器和规则的账号登录 [Dashboard](http://127.0.0.1:18083)。此隔离环境允许匿名 MQTT 连接。若使用其他 Broker，请提供实际的 MQTT 凭证，并确保客户端有权向 `t/1` 发布。

如果已有 Kafka 集群，请使用实际的连接参数和 Kafka 客户端工具。EMQX 必须能够访问引导主机和 Kafka 元数据中返回的每个 Broker 地址。按集群要求配置认证、TLS 和主题权限。EMQX 容器内的 `127.0.0.1` 指向容器本身。

<a id="1-prepare-the-kafka-topic"></a>

## 准备 Kafka 主题

在本机运行以下命令。如果接收教程已创建 `docs-di-kafka` 容器，可直接复用。

```bash
docker run -d --name docs-di-kafka --hostname kafka --network emqx-integration-network --network-alias kafka \
  -e KAFKA_NODE_ID=1 \
  -e KAFKA_PROCESS_ROLES=broker,controller \
  -e KAFKA_LISTENERS=PLAINTEXT://:9092,CONTROLLER://:9093 \
  -e KAFKA_ADVERTISED_LISTENERS=PLAINTEXT://kafka:9092 \
  -e KAFKA_LISTENER_SECURITY_PROTOCOL_MAP=PLAINTEXT:PLAINTEXT,CONTROLLER:PLAINTEXT \
  -e KAFKA_CONTROLLER_LISTENER_NAMES=CONTROLLER \
  -e KAFKA_CONTROLLER_QUORUM_VOTERS=1@kafka:9093 \
  -e KAFKA_INTER_BROKER_LISTENER_NAME=PLAINTEXT \
  -e KAFKA_OFFSETS_TOPIC_REPLICATION_FACTOR=1 \
  -e KAFKA_GROUP_INITIAL_REBALANCE_DELAY_MS=0 \
  -e KAFKA_TRANSACTION_STATE_LOG_REPLICATION_FACTOR=1 \
  -e KAFKA_TRANSACTION_STATE_LOG_MIN_ISR=1 \
  apache/kafka:3.9.1
```

该单节点 KRaft 环境使用 [Apache Kafka 官方镜像](https://kafka.apache.org/39/getting-started/docker/)。共享 Docker 网络中的容器可通过 `kafka:9092` 访问 Kafka。本机不开放 Kafka 端口。此配置仅用于临时测试，未启用 Kafka 认证或 TLS。

等待 Kafka 启动后，创建发送目标主题。

```bash
docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --create --if-not-exists --topic testtopic-in --partitions 1 --replication-factor 1
docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --describe --topic testtopic-in
```

确认主题包含一个分区，并已选出分区领导者。若启动期间无法连接，请用 `docker logs docs-di-kafka` 查看日志，待启动完成后重试。参数 `--if-not-exists` 可避免重复创建主题。

<a id="2-connect-emqx-to-kafka"></a>

## 将 EMQX 连接到 Kafka

1. 在 Dashboard 中进入**集成** → **连接器** → **创建**，选择 **Kafka Producer**，点击**下一步**。列表为空时，直接选择 **Kafka Producer** 卡片。将**连接器名称**设为 `my-kafka`，填写以下字段。

   | 字段 | 测试值 |
   | --- | --- |
   | **主机列表** | `kafka:9092`。[网络要求](data-bridge-kafka-reference.md#网络要求)介绍了 IPv6 地址格式及 IP 地址族设置。 |
   | **认证** | **无** |
   | **启用 TLS** | 关闭 |

2. 点击**测试连接**。通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器已连接。其他部署的认证配置见[认证方式](data-bridge-kafka-reference.md#authentication-method)。

如果你使用 EMQX 6.3.4 或更高版本，且 Kafka 部署要求使用指定的客户端 ID，请参见[配置 Kafka 生产者客户端 ID](data-bridge-kafka-reference.md#configure-the-kafka-producer-client-id)。

<a id="3-create-the-rule-and-sink"></a>
<a id="create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**，将规则 ID 设为 `mqtt-to-kafka`，输入以下 SQL。

   ```sql
   SELECT * FROM "t/#"
   ```

2. 点击**添加动作**。将**动作类型**设为 **Kafka Producer**，保持**动作**为**创建动作**。将**名称**设为 `kafka-send`，填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **连接器** | `my-kafka` |
   | **Kafka 主题名称** | `testtopic-in` |
   | **消息的键** | `${clientid}` |
   | **消息的值** | `${payload}` |
   | **消息时间戳** | `${timestamp}` |
   | **分区策略** | `key_dispatch` |

   将**消息的值**从默认的 `${.}` 改为 `${payload}`，以便只发送 MQTT 消息的 payload。点击动作表单中的**创建**，确认 `kafka-send` 已出现在**动作输出**中，再回到规则页面点击**保存**。

   SQL 结果中必须包含模板引用的所有字段，示例中的 `SELECT *` 已包含这些字段。消息头、压缩、动态主题、确认和缓冲设置见 [Kafka 集成参考](data-bridge-kafka-reference.md)。

<a id="4-verify-the-kafka-record"></a>

## 验证 Kafka 记录

1. 在本机终端启动 Kafka 消费者，并保持运行。

   ```bash
   docker exec docs-di-kafka /opt/kafka/bin/kafka-console-consumer.sh --bootstrap-server kafka:9092 --topic testtopic-in --from-beginning
   ```

   参数 `--from-beginning` 会读取已存储的记录，即使消费者启动晚于写入也可以看到记录。按测试 ID 找到本次发送的消息。

2. 在另一个终端发布第一条消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"kafka-001","temperature":25.6}'
   ```

   确认 Kafka 消费者输出以下 payload。

   ```json
   {"test_id":"kafka-001","temperature":25.6}
   ```

3. 发布第二条消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"kafka-002","temperature":25.6}'
   ```

   确认新增记录包含 `kafka-002` 和 `25.6`。重复测试时请使用新的测试 ID。规则匹配数和动作成功数可帮助定位故障。以 Kafka 中读取到的匹配记录作为本次投递到 Kafka 的依据。下游应用的处理结果需在该应用中验证。

## 排查问题

| 现象 | 检查项 |
| --- | --- |
| 连接器无法连接 | 确认两个容器均在 `emqx-integration-network` 网络中，引导主机设为 `kafka:9092`，再检查 Kafka 启动日志。 |
| 连接成功但写入失败 | 检查 Broker 的 `advertised.listeners` 地址、TLS、凭证和主题权限。 |
| 规则未匹配 | 确认发布主题为 `t/1`，规则主题过滤器为 `t/#`，且规则已启用。 |
| 主题未知或模板渲染失败 | 预先创建 `testtopic-in`，并在 SQL 结果中保留模板引用的字段。 |
| 消费者打印旧记录 | `--from-beginning` 会读取已存储的记录。按唯一测试 ID 查找，或发布新的测试消息。 |
| 重连后出现重复记录 | 检查请求超时和确认延迟，并让下游能够处理重复的测试 ID。 |

## 清理

按 **Ctrl+C** 停止消费者。在 Dashboard 中删除 `mqtt-to-kafka` 和 `kafka-send`，再删除未使用的 `my-kafka`。

如果要继续[接收 Kafka 消息](data-bridge-kafka-receive.md)，保持 `docs-di-kafka` 和 `emqx-integration` 容器运行，并保留 `emqx-integration-network` 网络。接收教程使用独立的 Kafka 主题和连接器。

两项任务都结束后，若已创建接收端对象，请依次删除 `kafka-to-mqtt`、`kafka-in` 和未使用的 `my-kafka-consumer`。然后移除 Kafka 容器。以下命令会删除测试环境中的 Kafka 记录。

```bash
docker stop docs-di-kafka
docker rm -v docs-di-kafka
```

如需继续测试其他集成，请保留共享 Broker 和网络。全部测试结束后，按 [HTTP 集成教程的清理步骤](data-bridge-webhook.md#清理)删除共享测试环境。

接下来可以[接收 Kafka 消息](data-bridge-kafka-receive.md)、[选择其他集成](data-bridges.md)或查看[投递与失败处理](delivery.md)。
