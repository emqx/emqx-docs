---
prev:
  text: '遥测'
  link: '../guides/telemetry/telemetry'
---

# 开发者指南

开发者指南帮助您将客户端连接到 EMQX、处理 MQTT 消息、集成外部系统，并使用高级功能。

- [客户端连接](./clients/overview.md) 介绍如何选择连接方式、测试 MQTT 连接和消息收发，以及配置 TLS 和双向 TLS 认证。

- [客户端 SDK](./connect-emqx/introduction.md) 提供使用 C、Java、Go、Python 和 JavaScript MQTT 客户端连接 EMQX 的 SDK 示例，并提供 [MQTT 微信小程序示例](./connect-emqx/wechat-miniprogram.md)。

- **客户端工具与应用**介绍如何使用 [curl](./connect-emqx/curl.md)、[Node-RED](./connect-emqx/node-red.md)、[Apache Airflow](./connect-emqx/apache-airflow.md)、[Apache NiFi](./connect-emqx/apache-nifi.md) 和 [PI Connector for MQTT](./connect-emqx/aveva-pi-system.md) 连接 EMQX 或使用 EMQX 的 MQTT 数据。

- [MQTT 消息](./mqtt/overview.md)帮助您选择消息功能、[配置连接和消息传递方式](./mqtt/basics.md)、[处理消息顺序问题](./mqtt/message-ordering.md)和[使用通配符订阅多个主题](./mqtt/wildcard-subscriptions.md)。

- **规则与转换**介绍 [EMQX 规则如何工作](data-integration/rules.md)、[筛选并重新发布 MQTT 消息](data-integration/rule-get-started.md)、[使用 Flow 设计器创建数据流](flow-designer/introduction.md)（企业版功能），以及[验证和转换数据](data-integration/smart-data-hub.md)。还涵盖[规则管理](data-integration/manage-rules.md)、[数据集成的投递和失败处理](data-integration/delivery.md)以及[规则 SQL](data-integration/rule-sql-syntax.md)。

- [连接器](data-integration/data-bridges.md#选择集成)介绍如何通过 Sink 和 Source 组件将 EMQX 与数据库、消息队列和云服务等外部系统连接。

- [实用教程](./tutorial/tutorial.md) 提供 MQTT 编程和常见 EMQX 开发场景的实践指南。

- [高级功能](./advanced-features.md) 介绍订阅过滤器、消息队列、MQTT 消息流、MQTT over WebSocket、MQTT over QUIC、集群连接、多协议网关和客户端属性等高级能力。

- [AI 集成](./emqx-ai/overview.md)介绍如何使用 LLM 处理 MQTT 消息、通过 A2A 和 MCP 连接智能体与设备工具，以及构建实时语音应用。

- [文件传输](./file-transfer/introduction.md) 介绍如何通过 MQTT 上传并验证文件、[配置文件传输](./file-transfer/broker.md)，以及开发文件传输客户端。

- [架构设计](./architecture-introduction.md) 介绍 EMQX 集群、持久化存储、飞行窗口与消息队列，以及消息重传等架构内容。

- [MQTT 参考指南](./mqtt-reference.md) 提供 MQTT 协议版本、术语、功能特性以及原因码等参考信息。
