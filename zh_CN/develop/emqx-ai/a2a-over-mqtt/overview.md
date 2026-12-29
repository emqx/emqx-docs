---
title: A2A over MQTT
---

<span id="a2a-over-mqtt"></span>

# 使用 A2A over MQTT 连接 Agent

如果多个 Agent 需要通过 MQTT Broker 相互发现并交换任务，可以使用 [Agent2Agent（A2A）协议](https://a2a-protocol.org/latest/)的 MQTT 传输规范。EMQX Enterprise内置 A2A Registry，用于管理描述 Agent 能力的 Agent Card。任务协议和任务执行由 Agent 负责。

本文介绍 EMQX Enterprise 6.3.4 的 A2A Registry 和基于 A2A 1.0.0 的 A2A over MQTT 0.1 传输规范。选型时，请分别确认 Broker 版本和 Agent 支持的协议版本。

<span id="延伸阅读"></span>

## 选择入门指南

| 目标 | 参考资料 |
| --- | --- |
| 注册 Agent，验证其他客户端能否发现它 | [注册和管理 A2A Agent](./manage-agents.md) |
| 设计 Agent 标识、主题、请求与回复机制以及在线状态检测方式 | [A2A over MQTT 架构](./architecture.md) |
| 向 AI 应用提供工具或资源 | [MCP over MQTT](../mcp-over-mqtt/overview.md) |
| 实现完整的 A2A 任务生命周期 | [A2A over MQTT 0.1 传输规范](https://www.emqx.com/mqtt-for-ai/a2a-over-mqtt/specification/0.1/basic/mqtt_transport.html) |

<span id="为什么选择-mqtt-传输-a2a"></span>

## 判断 MQTT 是否适合您的应用

MQTT 协议开销小，适合带宽受限的边缘设备。对于已接入 MQTT Broker 或位于 NAT 后的 Agent，Broker 可以转发消息，双方无需直接连接。响应方将 Agent Card 作为保留消息发布。请求方订阅指定范围的发现主题，选择响应方，再通过 MQTT 5 的响应主题和关联数据交换任务消息。传输 Bearer 令牌时必须使用 TLS。

选择传输方式时，请考虑以下限制。

- 双方都需要支持兼容的 A2A over MQTT 实现。仅支持 HTTP 的 Agent 在注册后仍无法通过 MQTT 处理任务。
- 通过保留消息可以发现已注册的 Agent，但无法据此判断它当前能否完成任务。
- MQTT 确认报文只能反映传输层面的处理情况。请求方仍需匹配回复、处理超时并根据任务状态决定是否重试。
- A2A Registry 负责校验和列出 Agent Card。它不会执行工具、同步 Agent 状态，也不会自动实施 Agent Card 中声明的所有安全扩展。

<span id="主要特性"></span>

## EMQX 的管理范围

A2A Registry 默认关闭。启用时建议保留 Schema 校验，并确保保留消息功能已启用。您可以通过 Dashboard、节点 CLI 或 MQTT 注册、查看和删除 Agent Card。EMQX 在投递发现消息时附加 Agent 的 MQTT 连接状态。

使用 MQTT [认证](../../authentication/index.md)和[授权](../../authorization/index.md)控制对发现、请求、回复和事件主题的访问。将认证身份与允许使用的客户端 ID 和主题绑定。Agent Card 中的自述信息不能作为身份证明。

::: warning 检查监听器挂载点
A2A Registry 只识别无前缀或带一层前缀（如 `acme/`）的 `$a2a/v1/discovery/...` 主题。如果[监听器挂载点](../../../guides/configuration/listener.md#挂载点-mountpoint)使主题不符合该格式，消息仍可能作为普通保留消息存储。客户端不会收到相关错误提示，Registry 也不会校验卡片或附加在线状态。仅添加前缀无法实现租户隔离，详见[挂载点与命名空间](./architecture.md#挂载点与命名空间)。
:::

下一步，请参见[注册和管理 A2A Agent](./manage-agents.md)。
