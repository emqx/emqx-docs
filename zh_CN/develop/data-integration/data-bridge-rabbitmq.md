---
description: "通过 RabbitMQ 交换机将 MQTT 消息路由到队列，并验证两条测试消息均已送达。"
---

# 将 MQTT 消息发送到 RabbitMQ

本教程将 MQTT 消息的 payload 通过 RabbitMQ 交换机写入队列。发布两条测试消息后，在目标队列中检查消息内容和路由信息。

**测试环境**为 macOS ARM64 上的 Docker、EMQX 6.3.1、RabbitMQ 4.1.8 和 MQTTX CLI 1.13.0。连接器、Sink 和规则均通过 Dashboard 创建，批量大小为 `1`。测试确认两条消息都进入了目标队列，交换机、路由键和持久化模式均符合配置。

## 前提条件

准备可运行 Linux 容器的 Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、`curl` 和 EMQX Dashboard 访问权限。本文使用临时测试环境和公开的示例凭证。使用现有部署时，请确保每个 EMQX 节点都能访问 RabbitMQ，账号拥有所需的虚拟主机权限，并按需配置 TLS。

如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。

打开 [Dashboard](http://127.0.0.1:18083)。此测试 Broker 允许 MQTT 客户端不带凭证连接，其认证和授权配置独立于快速开始教程中的实例。

<a id="prepare-rabbitmq"></a>

## 准备 RabbitMQ

在本机启动 RabbitMQ。AMQP 监听器仅在 Docker 网络内开放，管理 API 绑定到本机端口 `15672`。

```bash
docker run -d --name docs-di-rabbitmq --network emqx-integration-network --network-alias rabbitmq --hostname docs-di-rabbitmq -e RABBITMQ_DEFAULT_USER=setup -e RABBITMQ_DEFAULT_PASS=emqx-root-local-demo -e RABBITMQ_DEFAULT_VHOST=docs-di -p 127.0.0.1:15672:15672 rabbitmq:4.1.8-management
docker exec docs-di-rabbitmq rabbitmq-diagnostics -q ping
```

初始化可能需要一分钟。反复运行就绪检查，直到成功，再确认管理 API 有响应。

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/overview
```

创建 EMQX 连接器使用的应用账号，并配置权限。

```bash
docker exec docs-di-rabbitmq rabbitmqctl add_user emqx emqx-local-demo
docker exec docs-di-rabbitmq rabbitmqctl set_permissions -p docs-di emqx '^$' '^docs_out$' '^docs_incoming$'
```

`emqx` 可以向虚拟主机 `docs-di` 的交换机 `docs_out` 发布消息，并消费队列 `docs_incoming`。此账号没有资源创建或管理权限。使用 `setup` 准备和检查测试资源。以上凭证仅用于本地测试，请勿为 RabbitMQ 默认的 `guest` 账号开放远程访问。

<a id="1-create-the-exchange-and-queue"></a>

## 创建交换机和队列

在本机使用 `setup` 账号创建交换机、队列及绑定。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/exchanges/docs-di/docs_out -d '{"type":"direct","durable":true,"auto_delete":false,"internal":false,"arguments":{}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing -d '{"routing_key":"docs.telemetry","arguments":{}}'
```

创建成功后，响应体可能为空。查询绑定以确认配置。

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing
```

确认来源为 `docs_out`，目标为 `docs_outgoing`，路由键为 `docs.telemetry`。也可使用 `setup` / `emqx-root-local-demo` 登录 [RabbitMQ 管理界面](http://127.0.0.1:15672)，在虚拟主机 `docs-di` 中查看。

测试 Sink 前，请确认交换机、队列及绑定均已创建。持久化交换机仅保存交换机本身的元数据。消息持久化还取决于队列和消息的设置。

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器**。如果列表为空，点击 **RabbitMQ** 卡片。如果已有连接器，点击**创建** → **RabbitMQ** → **下一步**。填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_rabbitmq` |
   | **服务器地址** | `rabbitmq` |
   | **端口** | `5672` |
   | **用户名** | `emqx` |
   | **密码** | `emqx-local-demo` |
   | **虚拟主机** | `docs-di` |
   | **启用 TLS** | 此隔离的本地测试环境中关闭 |

2. 点击**测试连接**。通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认 `docs_rabbitmq` 已连接。

在 EMQX 容器内，`127.0.0.1` 指向容器本身。请使用网络别名 `rabbitmq` 和 AMQP 端口 `5672`。端口 `15672` 用于管理 API。

[接收 RabbitMQ 消息](data-bridge-rabbitmq-receive.md)也可复用此连接器。多节点配置和消息属性见 [RabbitMQ 集成参考](data-bridge-rabbitmq-reference.md)。

<a id="2-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 点击**集成** → **规则** → **创建**，将规则 ID 设为 `docs_rabbitmq_send`，并输入以下 SQL。

   ```sql
   SELECT payload
   FROM "docs/rabbitmq"
   ```

2. 点击**添加动作**。将**动作类型**设为 **RabbitMQ**，保持**动作**为**创建动作**，填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **名称** | `docs_rabbitmq_sink` |
   | **连接器** | `docs_rabbitmq` |
   | **交换机** | `docs_out` |
   | **路由键** | `docs.telemetry` |
   | **消息传递模式** | `persistent` |
   | **等待发布确认** | 启用 |
   | **有效载荷模板** | `${payload}` |

   将 **Headers 模板**和**属性模板**留空。在**高级设置**中将**批量大小**设为 `1`，其余设置保持默认。

3. 点击动作表单中的**创建**。确认 `docs_rabbitmq_sink` 出现在**动作输出**中，再返回规则页面点击**保存**。

   持久化资源和持久化消息模式用于在 RabbitMQ 中保留数据。发布确认表示 RabbitMQ 已接收消息。要确认消费者是否完成处理，需要在消费端验证。

<a id="3-verify-the-queued-message"></a>

## 验证队列中的消息

在本机发布消息并查询目标队列。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-001","temperature":21.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-002","temperature":22.5}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing/get -d '{"count":10,"ackmode":"ack_requeue_true","encoding":"auto","truncate":50000}'
```

确认两个事件 ID 均出现在返回记录的 `payload` 中，温度分别为 `21.5` 和 `22.5`。两条记录的交换机应为 `docs_out`，路由键为 `docs.telemetry`，`properties.delivery_mode` 为 `2`（持久化）。如有需要，等待几秒再查询。重新发布测试消息时，使用新的事件 ID。

此查询会将取出的消息重新入队，因此再次查询可能返回相同记录。也可在 RabbitMQ 管理界面打开 **Queues and Streams** → **docs_outgoing** → **Get messages**，选择会重新入队的确认模式。确认并且不重新入队会移除消息。生产应用应通过 AMQP 消费消息。

缺少消息时，在 Dashboard 中查看规则和 Sink 的计数。连接成功或匹配数增加只能确认中间环节。以目标队列中的记录确认本次投递结果。

## 队列为空时如何排查

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | RabbitMQ 是否就绪、容器是否在同一网络、`rabbitmq:5672`、虚拟主机 `docs-di`、账号权限和 TLS 设置。 |
| 规则未匹配 | 主题是否为 `docs/rabbitmq`，规则是否启用，消息是否发到了运行该规则的 EMQX 实例。 |
| 规则匹配但 Sink 失败 | 交换机是否存在、账号是否有权写入 `docs_out`，以及 Sink 的错误详情。 |
| Sink 成功但队列中没有消息 | 队列绑定、路由键 `docs.telemetry` 和虚拟主机是否匹配，以及消息是否已被其他消费者取走。即使无法路由，发布者也可能收到确认。 |
| 查询再次返回旧记录 | 查询会将消息重新入队。使用新的事件 ID 区分投递结果。 |

<a id="clean-up"></a>

## 清理

如需继续[接收 RabbitMQ 消息](data-bridge-rabbitmq-receive.md)，请保留 RabbitMQ 容器和共享连接器。不再需要发送流程时，先删除规则 `docs_rabbitmq_send`，再删除 Sink `docs_rabbitmq_sink`。

两项测试都结束后，先删除规则、Sink 和 Source，再删除空闲连接器。以下命令会删除本教程创建的容器及其数据、账号、虚拟主机、队列和消息。

```bash
docker stop docs-di-rabbitmq
docker rm -v docs-di-rabbitmq
```

如需继续其他集成测试，请保留 `emqx-integration` 和 `emqx-integration-network`。全部测试结束后，按 [HTTP 集成教程中的清理步骤](data-bridge-webhook.md#清理)移除共享测试环境。跳过未创建的 HTTP 专用资源。

## 下一步

- [接收 RabbitMQ 消息](data-bridge-rabbitmq-receive.md)
- [配置消息 Headers 和属性](data-bridge-rabbitmq-reference.md)
- [了解投递与失败处理](delivery.md)
