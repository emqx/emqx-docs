---
description: "根据消息路由、投递、离线接收和数据保留需求选择 EMQX 的 MQTT 消息功能。"
---

# MQTT 消息

通过 MQTT，您可以将设备数据发送给订阅者、在多个消费者之间分配任务，也可以让客户端在重新连接后接收离线期间的消息。选择消息功能时，先确定哪些客户端需要接收消息，以及数据需要保留多久。

## 发送第一条消息

按照[快速开始](../../get-started/quick-start.md)启动 EMQX，然后[使用 MQTT 客户端测试](../clients/test-clients.md)。先用一个客户端订阅主题，再用另一个客户端发布消息，在订阅端核对主题和消息内容。

如果您刚接触 MQTT，请先了解 [MQTT 核心概念](./core-concepts.md)。如需配置连接、恢复会话或选择 QoS 等级，请参见 [MQTT 连接与消息传递基础](./basics.md)。

## 选择消息功能

| 需求 | 功能 | 工作方式 |
| --- | --- | --- |
| 接收多台设备的数据 | [通配符订阅](./wildcard-subscriptions.md) | 使用 `+` 匹配一个主题层级，使用 `#` 匹配零个或多个层级。 |
| 在多个消费者之间分配任务 | [共享订阅](../../get-started/messaging/mqtt-shared-subscription.md) | EMQX 从每个匹配的共享订阅组中选择一个订阅者接收消息。 |
| 让新订阅者获取最新状态 | [保留消息](../../get-started/messaging/mqtt-retained-message.md) | 每个主题最多保存一条保留消息。 |
| 通知其他客户端某个设备意外断开连接 | [遗嘱消息](../../get-started/messaging/mqtt-will-message.md) | 满足发送条件时，EMQX 发布客户端预先设置的遗嘱消息。 |
| 让一个订阅者独占某个主题过滤器 | [排他订阅](../../get-started/messaging/mqtt-exclusive-subscription.md) | EMQX 拒绝对同一主题过滤器发起的第二个排他订阅。 |
| 在指定时间发布消息 | [延迟发布](../../get-started/messaging/mqtt-delayed-publish.md) | 客户端通过特殊主题指定 EMQX 发布消息的时间。 |
| 在客户端连接时自动为其订阅主题 | [自动订阅](../../get-started/messaging/mqtt-auto-subscription.md) | EMQX 根据客户端信息和配置的规则确定订阅主题。 |
| 适配已有的主题层级 | [主题重写](../../get-started/messaging/mqtt-topic-rewrite.md) | EMQX 在发布或订阅时按规则改写主题。 |
| 根据消息属性筛选消息 | [订阅过滤器](../subscription-filter/subscription-filter-concept.md) | EMQX 在匹配主题的基础上，进一步检查 MQTT 5.0 用户属性。 |

排他订阅、延迟发布、自动订阅、主题重写和订阅过滤器是 EMQX 的扩展功能。使用前，请确认已启用并配置相应功能。其他 MQTT 服务端对这些特殊主题和规则的处理方式可能不同。

## 选择断开连接后要保留的数据

| 需求 | 功能 | 数据保留方式 |
| --- | --- | --- |
| 节点重启后恢复订阅和符合条件的待投递消息 | [持久会话](../../guides/durability/durability_introduction.md) | EMQX 按客户端 ID 保存会话状态，会话过期间隔必须大于零。 |
| 在消费者订阅前就开始积累待处理的消息 | [消息队列](../message-queue/message-queue-concept.md) | 每个命名队列都有独立的主题过滤器、生命周期和容量限制。 |
| 让多个消费者分别回放历史消息 | [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md) | 每个消费者可独立选择在指定流中的起始位置。 |
| 只向新订阅者提供最新状态 | [保留消息](../../get-started/messaging/mqtt-retained-message.md) | EMQX 按主题保存最新值，与订阅者的会话无关。 |

网络断开后，内存中的会话仍可保留。如果需要在节点重启后恢复会话状态，请启用并配置持久会话。仅设置 RETAIN 标志、使用 QoS 1 或将会话过期间隔设为非零值，都不会自动启用持久存储。

## 了解消息传递及其限制

MQTT 确认报文只能确认通信双方完成了相应的协议步骤，无法证明下游应用已处理消息或存储事务已提交。如果发布者需要确认业务处理结果，请在应用层实现确认机制。

处理重试时，请了解[消息顺序](./message-ordering.md)和[消息重传](../design/retransmission.md)。如果订阅者处理消息较慢，请检查[飞行窗口和消息队列](../design/inflight-window-and-message-queue.md)。有关消息过期、订阅选项、主题别名、报文大小限制和请求响应模式，请参见 [MQTT 教程](https://www.emqx.com/zh/mqtt-guide)。

## 管理生产环境中的消息

- [配置持久会话](../../guides/durability/management.md)并[管理副本](../../guides/durability/managing-replication.md)。有关底层架构，请参见[持久存储](../design/durable-storage.md)。
- 分别管理[消息队列](../message-queue/message-queue-task.md)、[消息流](../mqtt-stream/mqtt-stream-task.md)和[保留消息](../../guides/dashboard/retained.md)。三者各有独立的数据保留和删除规则。
- 排查消息丢失或延迟问题时，请查看[指标与统计](../../guides/observability/metrics-and-stats.md)。
