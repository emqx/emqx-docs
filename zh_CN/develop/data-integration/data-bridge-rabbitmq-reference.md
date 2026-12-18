---
description: "查询 RabbitMQ 连接故障转移、AMQP 消息属性、Source 字段和确认范围。"
---

# RabbitMQ 集成参考

EMQX Enterprise 6.3 的 RabbitMQ 集成支持发送消息的 Sink 和消费队列的 Source。EMQX 6.3.1 的运行时 API Schema 已包含 RabbitMQ Source。操作步骤见[发送消息](data-bridge-rabbitmq.md)和[接收消息](data-bridge-rabbitmq-receive.md)。

## 连接与故障转移

从 EMQX 6.3.3 起，连接器向 AMQP 客户端传递的 `heartbeat` 以秒为单位。如果升级前空闲连接曾频繁超时或重连，请检查该设置。

**服务器地址**支持用逗号分隔的 `host[:port]`。默认端口为 `5672`。使用加密连接时，配置 TLS 和相应的 RabbitMQ 监听端口。虚拟主机和凭证需与目标 RabbitMQ 部署匹配。

从 EMQX 6.0.4 起，可配置多个 RabbitMQ 节点。连接某一节点失败时，连接池工作进程会尝试列表中的其他节点，不同工作进程从不同位置开始尝试。故障转移发生在建立连接时，已建立的 AMQP 连接不会迁移。原有单节点 `server` 和 `port` 配置仍可使用。

## Sink 参数

| 参数 | 说明 | 默认值 |
| --- | --- | --- |
| `delivery_mode` | 消息传递模式。`non_persistent`（1）为非持久化，`persistent`（2）为持久化。 | `non_persistent` |
| `exchange` | 目标交换机。支持模板，例如 `e-${payload.e}`。留空并将 `routing_key` 设为队列名时，使用 RabbitMQ 默认交换机。 | 空字符串 |
| `headers_template` | 消息 Headers 模板。 | `[]` |
| `payload_template` | 有效载荷模板。支持 `${field1.sub_field}` 等占位符。留空时将整条规则结果序列化为 JSON 文本，等同于 `${.}`。仅发送规则结果的 payload 时，请使用 `${payload}`。 | 空字符串 |
| `properties_template` | 消息属性模板。 | `[]` |
| `publish_confirmation_timeout` | 等待发布确认的超时时间。 | `30s` |
| `routing_key` | 交换机用于路由消息的路由键，支持模板，例如 `k-${payload.r}`。 | — |
| `wait_for_publish_confirmations` | 是否等待 RabbitMQ 发送发布确认。 | `true` |

交换机和路由键模板从规则结果取值。在批量模式下，同一批消息解析出的交换机和路由键必须一致。请提前创建目标交换机和队列绑定。

## Headers 和属性模板

从 EMQX 6.0 起，可在 RabbitMQ Sink 中配置自定义 Headers 和标准 AMQP 消息属性。模板支持从规则 SQL 结果读取字段。模板留空时，EMQX 不添加相应的元数据。

### 配置 Headers 模板

您可以添加一个或多个键值对作为 RabbitMQ Headers。这些 Headers 由用户自定义，可以携带自定义元数据，供 RabbitMQ 消费者解析。

- **键**：Header 名称，必须为字符串。
- **值**：与 Key 关联的值。可以使用静态字符串，也可以使用模板变量的动态值。

例如，要在 Header 中包含来自 MQTT payload 的 `device_id`：

| 键          | 值                     |
| ----------- | ---------------------- |
| `device_id` | `${payload.device_id}` |

### 配置属性模板

RabbitMQ 支持一组标准的消息属性。EMQX 允许您定义这些属性，以提供消息级别的元数据，例如内容类型或关联 ID。

- **键**：从下列预定义的有效属性键中选择（无效的键将被忽略）。
- **值**：设置为静态值，或使用模板变量。

有效的属性键包括：

- `content_type`
- `content_encoding`
- `priority`
- `correlation_id`
- `reply_to`
- `expiration`
- `message_id`
- `timestamp`
- `type`
- `user_id`
- `app_id`
- `cluster_id`

例如，要指定消息内容类型和 `app_id` （应用 ID），可以设置为：

| 键             | 值                 |
| -------------- | ------------------ |
| `content_type` | `application/json` |
| `app_id`       | `my_iot_app`       |

### 配置示例

假设您的 MQTT 消息 payload 如下：

```json
{
  "device_id": "sensor-123",
  "status": "ok"
}
```

您希望设置：

- 一个从 MQTT payload 中提取的 Header `device_id`
- 一个静态值的属性 `app_id`

可以使用以下配置：

**Headers 模板**:

| 键          | 值                     |
| ----------- | ---------------------- |
| `device_id` | `${payload.device_id}` |

**属性模板**:

| 键       | 值       |
| -------- | -------- |
| `app_id` | `my_app` |

该配置确保转发到 RabbitMQ 的每条消息都包含：

- 用于消费者逻辑的自定义元数据（`Headers`）
- 用于消息处理或调试的标准化元数据（`属性`）

## Source 参数和输出字段

| 参数 | 说明 | 默认值 |
| --- | --- | --- |
| `no_ack` | 是否以无需消费者确认的模式接收消息。 | `true` |
| `queue` | RabbitMQ 队列名。 | — |
| `wait_for_publish_confirmations` | Schema 中公开的发布确认设置。消费者确认由 `no_ack` 控制。 | `true` |

| 输出字段 | 说明 |
| --- | --- |
| `payload` | AMQP 消息体。 |
| `event` | Source 事件主题，例如 `$sources/rabbitmq:<source-name>`。 |
| `metadata` | 规则元数据。 |
| `timestamp` | 优先使用发布者设置的 AMQP 时间戳（秒），否则使用 EMQX 事件时间（毫秒）。 |
| `node` | 处理规则事件的 EMQX 节点。 |
| `queue`、`exchange`、`routing_key` | RabbitMQ 投递路径。 |

EMQX 6.3.1 的 Dashboard 为 RabbitMQ Source 生成 `FROM "$sources/rabbitmq:<source-name>"`。旧示例可能使用 `$bridges/rabbitmq:<source-name>`。创建新规则时，请使用 Dashboard 自动生成的主题。

如需统一记录 EMQX 的处理时间，在规则中选择 `now_timestamp('millisecond') AS received_at`。上游消息携带的其他 AMQP 属性也可在规则中使用，例如 `content_type`、`correlation_id`、`message_id` 和 `headers`。时间戳单位见 [RabbitMQ AMQP 类型转换](https://www.rabbitmq.com/docs/4.1/conversions)。

## 投递确认范围

发布确认表示 RabbitMQ 已接收消息。即使消息无法路由至目标队列，RabbitMQ 也可能返回确认。需要在重启后保留消息时，请检查绑定，并同时配置持久化交换机和队列以及持久化消息模式。

Source 配置 `no_ack = true` 时，RabbitMQ 无需等待消费者确认。发布确认、RabbitMQ 消费者确认和 MQTT 订阅端收件是独立的验证环节。参见[投递与失败处理](delivery.md)。
