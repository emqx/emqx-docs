# 发布/订阅

在[发布订阅模式](./mqtt-concepts.md#发布订阅)下，客户端通过 EMQX 交换消息。例如，传感器向 `factory/line1/temperature` 发布温度读数，EMQX 将消息转发给订阅了匹配主题的客户端。监控应用只需订阅一次，即可持续接收更新，无需轮询传感器。客户端也可以通过这种方式交换状态信息和控制命令。

<img src="./assets/pub-sub-pattern.png" alt="EMQX 将发布者的消息转发给订阅者" style="zoom:35%;" />

先[使用两个客户端发布和订阅消息](../publish-subscribe.md)，再参照 [MQTT 消息](../../develop/mqtt/overview.md)选择消息路由和数据保留方式。

## 扩展的发布/订阅能力

了解 [MQTT 核心概念](./mqtt-concepts.md)后，您可以尝试以下功能：

- [共享订阅](./mqtt-shared-subscription.md)
- [保留消息](./mqtt-retained-message.md)
- [遗嘱消息](./mqtt-will-message.md)
- [主题通配符](./mqtt-wildcard-subscription.md)

### EMQX 中的 MQTT 扩展功能

除了原生 MQTT 特性之外，EMQX 还提供了一些构建在基本发布/订阅模型之上的扩展能力。这些功能旨在处理更复杂的消息模式、离线消息消费、主题管理等需求：

- [排他订阅](./mqtt-exclusive-subscription.md)
- [延迟发布](./mqtt-delayed-publish.md)
- [自动订阅](./mqtt-auto-subscription.md)
- [主题重写](./mqtt-topic-rewrite.md)
- [订阅过滤器](../../develop/subscription-filter/subscription-filter-concept.md)
- [消息队列](../../develop/message-queue/message-queue-concept.md)

### 订阅过滤器（高级功能）

[订阅过滤器](../../develop/subscription-filter/subscription-filter-concept.md)是 EMQX 6.2 引入的一项高级功能，在 MQTT 5.0 发布/订阅模型的基础上增加了订阅层面的内容过滤能力。通过在主题过滤器后附加过滤表达式，订阅方可指示 EMQX 只投递用户属性满足指定条件的消息。

这一机制实现了精确的服务端消息路由，无需独立的主题层级结构，也无需修改发布方：

- 基于任意 MQTT 5.0 用户属性键值对进行过滤
- 通过逻辑与（`&`）组合多个条件
- 完全在服务端执行，客户端无需承担任何过滤逻辑

### 消息队列（高级功能）

[消息队列](../../develop/message-queue/message-queue-concept.md)是 EMQX 6.0 引入的一项高级功能，它在 MQTT 发布/订阅模型的基础上，提供了持久化和异步的消息排队能力。即使订阅者处于离线状态，消息也可以被存储。同时它还支持高级的消息分发策略以及通过最后值语义进行的消息压缩。

与共享订阅或保留消息不同，消息队列提供以下能力：

- 与客户端连接状态无关的持久化消息存储
- 可配置的队列生命周期和消息的 TTL（生存时间）
- 基于队列的消息投递语义，支持细粒度的控制
