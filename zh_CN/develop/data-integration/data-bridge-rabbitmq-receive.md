---
description: "消费 RabbitMQ 队列，将消息体重新发布到 MQTT 主题，并在订阅端验证结果。"
---

# 通过 MQTT 接收 RabbitMQ 消息

从 RabbitMQ 队列消费消息，并将消息体重新发布到 MQTT 主题。先订阅输出主题，再发布两条测试消息，并确认订阅端收到两条消息。

**测试环境**为 macOS ARM64 上的 Docker、EMQX 6.3.1、RabbitMQ 4.1.8 和 MQTTX CLI 1.13.0。测试通过 Dashboard 创建 Source 和规则，复用连接器，并关闭 **No Ack**。提前订阅的客户端以 QoS `1` 收到了两条预期的 JSON 消息。

## 前提条件

复用[发送 MQTT 消息的教程](data-bridge-rabbitmq.md)中的 EMQX Enterprise 6.3.1 和 RabbitMQ 4.1.8 临时测试环境。准备 Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、`curl` 和 Dashboard 访问权限。

如果从本页开始，先按发送教程中的[前提条件](data-bridge-rabbitmq.md#前提条件)、[准备 RabbitMQ](data-bridge-rabbitmq.md#prepare-rabbitmq)和[创建连接器](data-bridge-rabbitmq.md#创建连接器)完成准备。该教程创建的应用账号已有读取接收队列的权限，本任务可以跳过发送用的交换机、队列、Sink 和规则。

使用现有部署时，请使用 EMQX 节点可访问的 AMQP 地址，并填写实际的虚拟主机、队列、凭证和 TLS 配置。远程连接请使用有相应权限的应用账号。

## 创建连接器

如果 `docs_rabbitmq` 已连接，直接复用。否则，请先[创建连接器](data-bridge-rabbitmq.md#创建连接器)。本地测试使用服务器 `rabbitmq`、端口 `5672`、虚拟主机 `docs-di` 和应用账号 `emqx` / `emqx-local-demo`。

发送和接收可以共用连接器。本示例给 Source 和 Sink 使用独立队列，避免消息回到发送流程。多节点及消息属性的配置见 [RabbitMQ 集成参考](data-bridge-rabbitmq-reference.md)。

<a id="1-create-the-incoming-queue"></a>

## 创建接收队列

在本机使用测试环境的 `setup` 账号创建并查询队列。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_incoming -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/queues/docs-di/docs_incoming
```

确认虚拟主机 `docs-di` 下存在 `docs_incoming`。发送教程使用的是 `docs_outgoing`。请先创建接收队列，再配置 Source。

<a id="2-create-the-source-and-rule"></a>

## 创建 Source 和规则

1. 在 Dashboard 中打开**集成** → **规则** → **创建**，将规则 ID 设为 `docs_rabbitmq_receive`。
2. 在**数据输入**中点击默认的**消息**输入卡片，选择**删除**并确认。点击**添加输入**，将**输入类型**设为 **RabbitMQ**，保持 **Source** 为**创建 Source**。
3. 将**名称**设为 `docs_rabbitmq_source`，选择连接器 `docs_rabbitmq`。
4. 将**队列**设为 `docs_incoming`。本示例关闭 **No Ack**。该选项在 EMQX 6.3.1 的表单中默认开启。
5. 创建 Source，并检查 SQL。

```sql
SELECT * FROM "$sources/rabbitmq:docs_rabbitmq_source"
```

启用 **No Ack** 时，RabbitMQ 投递消息后无需等待消费者确认。关闭后，EMQX 在执行规则钩子后发送确认。该确认只覆盖 RabbitMQ 到 EMQX 的消费环节。

<a id="3-republish-the-body"></a>

## 重新发布消息体

点击**添加动作**，选择**消息重发布**并填写以下字段。

| 字段 | 值 |
| --- | --- |
| **主题** | `docs/rabbitmq/incoming` |
| **QoS** | `1` |
| **Retain** | `false` |
| **Payload** | `${payload}` |

点击重发布表单中的**添加**，确认动作出现在**动作输出**中，再回到规则页面点击**保存**。

RabbitMQ 消息不包含 MQTT QoS，请为新发布的消息指定 QoS。使用 `${payload}` 转发消息体。空模板或整条记录模板可能包含 MQTT 应用不需要的元数据。

<a id="4-verify-the-mqtt-message"></a>

## 验证 MQTT 消息

先在本机终端订阅输出主题。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-sub -t docs/rabbitmq/incoming -q 1
```

确认订阅成功，并在 Dashboard 中确认 Source 已连接。保持订阅，在另一个终端通过 RabbitMQ 管理 API 发布两条消息。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-001\",\"temperature\":23.5}","payload_encoding":"string"}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-002\",\"temperature\":24.5}","payload_encoding":"string"}'
```

每个请求应返回 `{"routed":true}`。默认交换机会按 `routing_key` 将消息路由至同名队列。也可以打开 RabbitMQ 管理界面中的 **Queues and Streams** → **docs_incoming** → **Publish message**，通过默认交换机发布相同的 JSON 消息。生产应用请使用 AMQP 客户端发布。

确认订阅端在 `docs/rabbitmq/incoming` 收到两个事件 ID，温度分别为 `23.5` 和 `24.5`。JSON 字段顺序可以不同。消息体应直接包含这些字段。重试时使用新的事件 ID。

如果缺少消息，在 Dashboard 中查看规则 `docs_rabbitmq_receive` 和对应 Source 的统计。以 MQTT 订阅端实际收到的消息确认投递结果。

## 未收到 MQTT 消息时如何排查

| 现象 | 检查项 |
| --- | --- |
| Source 未连接 | 连接器状态、接收队列是否存在、虚拟主机是否匹配、应用账号是否有读取权限。 |
| 发布请求返回 HTTP 405 | RabbitMQ 4.1.8 测试环境中的发布端点应使用 `POST`。 |
| 发布请求返回 `routed:false` | 检查请求中的队列和虚拟主机，确认 RabbitMQ 已完成路由再继续。 |
| 消息仍在队列中 | Source 是否启用并连接、队列消费者，以及 Source 的错误信息。 |
| 消息离开队列但 MQTT 端未收到 | 规则匹配数和重发布错误、目标主题是否一致、订阅是否在发布前建立。启用授权时，检查订阅者的主题权限。 |
| MQTT 消息体包含元数据 | 检查重发布的 **Payload** 是否为 `${payload}`。 |

## 清理

按 **Ctrl+C** 停止订阅。先删除规则 `docs_rabbitmq_receive`，再删除 Source `docs_rabbitmq_source`。连接器仍有 Sink 使用时，请保留该连接器。

完成两项 RabbitMQ 任务后，移除剩余集成对象，并按[发送教程的清理步骤](data-bridge-rabbitmq.md#clean-up)删除测试容器及其队列和消息。如果还要测试其他集成，请保留共享的 EMQX 实例和网络。

## 下一步

- [查看 RabbitMQ 配置参数](data-bridge-rabbitmq-reference.md)
- [了解投递与失败处理](delivery.md)
