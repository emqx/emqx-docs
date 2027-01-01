---
description: "了解 MQTT 消息流、连接参数、主题、QoS、会话和 Keep Alive，为开发 EMQX 客户端应用做好准备。"
---

# MQTT 连接与消息传递基础

<a id="mqtt-基础"></a>

MQTT 通过服务端在设备之间传递消息，设备无需与每个接收方建立直连。MQTT 协议开销小，采用发布订阅模式，适用于上传遥测数据、同步设备状态和下发命令。应用仍需确定消息正文格式、主题命名、安全设置和故障恢复方式。

## MQTT 消息如何传递

以下示例展示了 EMQX 如何将发布者发送的温度数据传递给订阅者。

1. 订阅者连接 EMQX，订阅 `factory/line1/temperature`。
2. 发布者连接 EMQX，向该主题发布 `23.5`。
3. EMQX 检查权限，将消息转发给订阅匹配的客户端。
4. 订阅者处理消息正文。如果发布者需要知道处理是否成功，由应用单独发送确认消息。

同一个客户端可以同时发布和订阅。可使用 [MQTTX](../clients/test-clients.md) 验证这一过程。

## MQTT 连接设置

配置服务端地址、监听器端口、传输方式、客户端 ID、认证凭据和协议版本。TCP、TLS 和 WebSocket 连接各自需要相应的监听器。WebSocket 客户端无法连接普通的 MQTT TCP 端口。

恢复会话时，请使用相同的客户端 ID。同时运行多个客户端时，应为它们分配不同的 ID。使用 TLS 时，请配置客户端以验证服务端证书。如果服务端要求身份认证，请提供其[认证链](../authentication/index.md#组合多种认证方式)接受的凭据。认证通过后，客户端仍需具备相应的主题访问权限。

Keep Alive 帮助服务端检测不再活动的连接。Keep Alive 大于零时，如果客户端在该间隔内没有发送其他 MQTT 控制报文，就必须发送 `PINGREQ`。详情请参见 [Keep Alive 设置](../../guides/configuration/mqtt.md#keep-alive-设置)。

## 主题和主题过滤器

使用有明确含义的层级，例如 `factory/<line>/<device>/temperature`。主题名区分大小写，斜杠用于分隔主题层级。主题名中请勿包含认证凭据等敏感信息。

| 主题过滤器 | 匹配范围 |
| --- | --- |
| `factory/line1/temperature` | 仅匹配该主题。 |
| `factory/+/temperature` | 中间恰好有一层，例如 `line1` 或 `line2`。 |
| `factory/#` | `factory` 及其下的所有主题。 |

通配符只能用于订阅的主题过滤器。有关空层级和以 `$` 开头的主题，请参见[选择主题过滤器](wildcard-subscriptions.md#选择主题过滤器)。

## 会话保留与恢复

在 MQTT 5.0 中，**Clean Start** 决定连接时是否创建新会话，**Session Expiry Interval** 决定会话在断开连接后可以保留多久。未指定会话过期间隔时默认为 0。仅将 Clean Start 设为 false 不会使新建会话在断开后继续保留。

需要恢复会话时，将过期间隔设为非零值，并在重连时使用相同的客户端 ID，将 Clean Start 设为 false。检查 CONNACK 报文中的 Session Present 标志。如果该标志为 false，需重新建立所需的订阅。将 Clean Start 设为 true 会丢弃该 ID 的已有会话。

在 MQTT 3.1.1 中，将 Clean Session 设为 false 会同时请求复用和保留会话，EMQX 按配置的会话过期策略处理。如需在服务端重启后恢复会话，请参见[持久会话](../../guides/durability/durability_introduction.md)，并保留服务端数据和节点标识。

## 服务质量（QoS）

| QoS | 报文交互 | 适用场景 |
| --- | --- | --- |
| 0 | PUBLISH | 应用只需要最新的传感器读数，能接受偶尔丢失消息，且希望降低开销。 |
| 1 | PUBLISH → PUBACK | 需要重试投递，且应用能处理重复消息。 |
| 2 | PUBLISH → PUBREC → PUBREL → PUBCOMP | MQTT 交互需要避免重复投递，可以接受额外的协议状态和开销。 |

发布者与服务端之间、服务端与订阅者之间分别进行报文交互。默认情况下，EMQX 按发布 QoS 和服务端授予的订阅 QoS 中较低的等级投递消息。例如，如果发布 QoS 为 2，服务端授予的订阅 QoS 为 1，EMQX 就按 QoS 1 投递消息。

启用 [`mqtt.upgrade_qos`](../../guides/configuration/mqtt.md#会话设置) 后，即使服务端授予的订阅 QoS 高于发布 QoS，EMQX 也会按授予的订阅 QoS 投递消息。

消息过期和资源限制仍然有效。QoS 确认也无法证明接收应用已提交数据库事务。

如果重复执行业务操作会造成问题，请在应用中使用消息 ID，并确保处理过程幂等。同一条消息即使处理多次，也应只产生一次业务效果。设计消息顺序或重连逻辑前，请参见[消息重传](../design/retransmission.md)和[流量控制](../design/inflight-window-and-message-queue.md)。

## 相关资源

- [消息顺序](./message-ordering.md)介绍如何处理消息重传和并发处理带来的顺序问题。
- [发布订阅](../../get-started/messaging/introduction.md)介绍共享订阅、保留消息、遗嘱消息和延迟发布等功能。
- [消息队列](../message-queue/message-queue-concept.md)和[MQTT 消息流](../mqtt-stream/mqtt-stream-concept.md)分别介绍如何消费队列消息和重放流中的消息。
- [MQTT 参考指南](../mqtt-reference.md)介绍协议版本、功能和原因码。

有关 MQTT 概念的更多信息，请参阅以下文章：

- [Mastering MQTT: The Ultimate Beginner's Guide for 2025](https://www.emqx.com/en/blog/the-easiest-guide-to-getting-started-with-mqtt)
- [Introduction to MQTT Publish-Subscribe Pattern](https://www.emqx.com/en/blog/mqtt-5-introduction-to-publish-subscribe-model)
- [How to Set Parameters When Establishing an MQTT Connection?](https://www.emqx.com/en/blog/how-to-set-parameters-when-establishing-an-mqtt-connection)
- [MQTT Topics and Wildcards: A Beginner's Guide](https://www.emqx.com/en/blog/advanced-features-of-mqtt-topics)
- [Introduction to MQTT Clean Start and Session Expiry Interval | MQTT 5 Features](https://www.emqx.com/en/blog/mqtt5-new-feature-clean-start-and-session-expiry-interval)
- [MQTT QoS 0, 1, 2 Explained: A Quickstart Guide](https://www.emqx.com/en/blog/introduction-to-mqtt-qos)
