# 简介

数据集成是 EMQX 在发布订阅模型的基础之上的数据处理与分发组件，通过简单的、可视化的配置，即可将消息流以及设备事件与 Kafka、RabbitMQ 等消息中间件，以及各类 SQL / NoSQL / 时序数据库等数据系统集成。

EMQX 通过结合**规则**与 **Sink** 两个功能，提供了实时、简洁、高效的数据集成方案。
其中规则用于处理消息或事件，而 Sink 用于对接数据系统。

::: tip
从 EMQX 6.3.0 开始，规则、连接器、动作、Source 和数据桥接由 `data_integration` 功能门控控制。如果手动设置 `EMQX_FEATURES`，启用 `data_integration` 时也会自动启用其依赖的 `schema_registry`。更多信息请参见[功能门控](../../get-started/deploy/feature-gates.md)。
:::

![image](./assets/rules/data-integration-arch.png)

## 规则

EMQX 在发布/订阅模型的基础上提供了规则来处理消息或事件，比如数据格式转换、消息编解码、业务逻辑处理等。
关于规则的详细信息，请参见 [规则](../integrations/rule-engine.md)。

## Sink 

 Sink 是用来对接 EMQX 和外部数据系统的通道，通过 Sink ，用户可以实时地将消息从 EMQX 发送到外部数据系统，
或者从外部数据系统拉取数据并发送到 EMQX 的某个主题。
关于 Sink 的详细信息，请参见[数据集成](../integrations/index.md)。

## 数据流图

创建完成 Sink 和规则之后，我们可以从 Dashboard 上看到数据集成的拓扑图：

![image](./assets/rules/rules/cn_introduction_flow.png)
