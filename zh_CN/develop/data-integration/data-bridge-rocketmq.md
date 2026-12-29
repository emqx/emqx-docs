---
description: "将 MQTT 消息发送到 RocketMQ 主题 TopicTest，并按需记录客户端上下线事件。"
---

# 将 MQTT 消息发送到 RocketMQ

将 MQTT 消息转发到 RocketMQ 主题 `TopicTest`，再从消费端验证消息内容。也可以创建独立规则，将客户端上下线事件发送到同一主题。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 准备 EMQX 可访问的 RocketMQ NameServer 和 Broker，以及有权向测试主题发送消息的凭据。已有 RocketMQ 环境时，可以跳过本地安装步骤。
- 在发布测试消息的机器上安装 [MQTTX CLI](https://mqttx.app/zh/cli)。示例使用 `127.0.0.1:1883`，请按部署调整 MQTT 地址、TLS 和认证参数。

## 安装 RocketMQ

本地示例会将 NameServer 和 Broker 端口映射到宿主机。请在隔离的测试环境中运行，并通过网络或防火墙限制访问。

1. 创建 Docker Compose 文件 `rocketmq.yaml`。

   ```yaml
   version: '3.9'

   services:
     mqnamesrv:
       image: apache/rocketmq:4.9.4
       container_name: rocketmq_namesrv
       ports:
         - 9876:9876
       volumes:
         - ./rocketmq/logs:/opt/logs
         - ./rocketmq/store:/opt/store
       command: ./mqnamesrv

     mqbroker:
       image: apache/rocketmq:4.9.4
       container_name: rocketmq_broker
       ports:
         - 10909:10909
         - 10911:10911
       volumes:
         - ./rocketmq/logs:/opt/logs
         - ./rocketmq/store:/opt/store
         - ./rocketmq/conf/broker.conf:/etc/rocketmq/broker.conf
       environment:
           NAMESRV_ADDR: "rocketmq_namesrv:9876"
           JAVA_OPTS: " -Duser.home=/opt"
           JAVA_OPT_EXT: "-server -Xms1024m -Xmx1024m -Xmn1024m"
       command: ./mqbroker -c /etc/rocketmq/broker.conf
       depends_on:
         - mqnamesrv
   ```

2. 创建挂载目录。

   ```bash
   mkdir rocketmq
   mkdir rocketmq/logs
   mkdir rocketmq/store
   mkdir rocketmq/conf
   ```

3. 将以下配置保存到 `rocketmq/conf/broker.conf`。将 `brokerIP1` 替换为 **EMQX 和验证用消费者均可访问的地址**。它是 Broker 向客户端通告的地址。NameServer 可达时，也要确认客户端能访问这个地址和 Broker 端口。

   ```bash
   brokerClusterName=DefaultCluster
   brokerName=broker-a
   brokerId=0

   brokerIP1=change me to your real IP address

   defaultTopicQueueNums=4
   autoCreateTopicEnable=true
   autoCreateSubscriptionGroup=true

   listenPort=10911
   deleteWhen=04

   fileReservedTime=120
   mapedFileSizeCommitLog=1073741824
   mapedFileSizeConsumeQueue=300000
   diskMaxUsedSpaceRatio=100
   maxMessageSize=65536

   brokerRole=ASYNC_MASTER

   flushDiskType=ASYNC_FLUSH
   ```

4. 启动 RocketMQ。

   ```bash
   docker compose -f rocketmq.yaml up
   ```

5. 在另一个终端启动消费者。

   ```
   docker run --rm -e NAMESRV_ADDR=host.docker.internal:9876 apache/rocketmq:4.9.4 ./tools.sh org.apache.rocketmq.example.quickstart.Consumer
   ```

   在 Linux 上，如果容器无法解析 `host.docker.internal`，请将它替换为容器可访问的宿主机地址。

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器** > **创建**。
2. 选择 **RocketMQ**，点击**下一步**，将连接器命名为 `my_rocketmq`。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **服务器列表** | 填写 EMQX 可访问的 NameServer 地址。只有 EMQX 能通过宿主机的回环地址访问 NameServer 时，才使用 `127.0.0.1:9876`。如果两者在不同容器中，请使用共享网络上的服务名或容器可访问的宿主机地址。 |
   | **命名空间** | 如果 RocketMQ 配置了命名空间，请填写对应值，否则留空。 |
   | **Accesskey**、**Secretkey** 和**安全令牌** | 按照 RocketMQ 部署的认证要求填写。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重试。通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建消息存储 Sink 规则

1. 进入**集成** > **规则** > **创建**，将**规则 ID** 设为 `my_rule`，并填写以下 SQL。如果修改 SQL，请确保 `SELECT` 包含动作模板引用的全部字段。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   可先[测试 SQL](rule-get-started.md#添加动作前测试-sql)，确认规则选出了测试消息。

2. 点击**添加动作**，将**动作类型**设为 **RocketMQ**，保留**创建动作**选项。填写 Sink 名称，并选择连接器 `my_rocketmq`。
3. 配置以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **RocketMQ 主题** | `TopicTest` |
   | **标签** | 可选。留空时消息不带标签，也可使用 `${clientid}` 等占位符从规则输出中生成标签。 |
   | **索引** | 可选。用于设置 RocketMQ 消息的 Key，便于按 Key 查找消息。支持引用规则输出的占位符，例如 `${username}`。 |
   | **消息模板** | 填写 `${payload}`，仅发送 MQTT 消息体。也可用固定字符串、JSON 模板及 `${id}`、`${timestamp}` 等占位符。留空时发送完整的规则输出。 |

4. 按需配置[备选动作](delivery.md#备选动作)。可以测试 Sink 的连接，然后创建 Sink。确认它出现在规则的**动作输出**中，再保存规则。

## 创建事件记录 Sink 规则

如需记录客户端上下线，请创建独立的规则和 Sink，复用 `my_rocketmq` 连接器和 `TopicTest` 主题。**消息模板**留空以发送完整的事件记录。

```sql
SELECT
  *
FROM
  "$events/client_connected", "$events/client_disconnected"
```

示例使用兼容的旧事件主题别名。新规则可以使用 `$events/client/connected` 和 `$events/client/disconnected`。

## 验证投递

发布前保持 RocketMQ 消费者运行。要验证内容，请用能显示**消息体**的消费者或消息查询工具。Java 示例消费者输出的 `MessageExt` 摘要只能帮助定位记录。

在 MQTT 客户端所在机器发布测试消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"rocketmq-001","temperature":25.6}'
```

从 `TopicTest` 消费或查询新记录，确认消息体包含 `rocketmq-001`。如果启用了事件规则，另行检查客户端 `emqx-integration-test` 的连接和断开记录。不要用这两条事件记录来判断 MQTT 消息体是否已送达。

## 排查未收到的记录

先检查规则的匹配及失败计数，再查看动作状态和错误。如果规则已匹配，检查主题、命名空间、凭据，以及 EMQX 能否访问 NameServer 返回的 Broker 地址。修正后发布带有新测试标识的消息，再在消费端确认。

## 清理测试资源

先停用测试规则，再移除测试动作和仅供此次测试使用的连接器。只删除本次创建且不再需要的资源。验证结束后，可停止本地测试容器。

## 投递与失败处理

MQTT 发布成功、RocketMQ 接收消息和消费者读到记录是不同的验证环节。有关投递确认、缓冲、重试和备选动作，请参阅[投递与失败处理](delivery.md)。
