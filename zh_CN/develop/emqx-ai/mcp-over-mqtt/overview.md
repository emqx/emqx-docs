---
title: MCP over MQTT
---

<span id="mcp-over-mqtt"></span>

# 通过 MCP over MQTT 提供工具

通过 MQTT 传输[模型上下文协议（MCP）](https://modelcontextprotocol.io/docs/getting-started/intro)消息，AI 应用可以发现并调用已连接到 EMQX 的设备或服务提供的工具。客户端和服务器都需要支持 MQTT 传输。EMQX 负责 MQTT 连接认证、主题授权和消息路由。

## 选择实现方式

| 需求 | 参考文档 |
| --- | --- |
| 使用 Python 开发客户端和服务器 | [Python SDK](../sdks/mcp-sdk-python.md) |
| 开发 JavaScript 或 TypeScript 应用 | [TypeScript SDK](../sdks/mcp-sdk-typescript.md) |
| 在 ESP32 设备上提供工具 | [ESP32 C SDK](../sdks/mcp-sdk-esp32-c.md) |
| 使用 Paho 在原生 C 应用中提供工具 | [Paho C SDK](../sdks/mcp-sdk-paho-c.md) |
| 使用 Erlang 开发客户端或服务器 | [Erlang SDK](../sdks/mcp-sdk-erlang.md) |
| 运行 Kotlin MCP 服务器 | [Kotlin SDK](../sdks/mcp-sdk-kotlin.md) |
| 将现有的 HTTP MCP 客户端连接到 MQTT 设备 | [MCP Bridge 教程](../mcp-bridge/quick-start.md)。请先确认兼容性，MCP Bridge 1.0.15 无法在 EMQX 6.3.4 上启动。 |
| 实现传输协议或排查通信问题 | [传输协议参考](./specification.md) |

SDK 和 MCP Bridge 独立于 EMQX 发布。请确认应用使用的 SDK 版本或提交。标准 MCP 软件包未必支持 MQTT 传输。

<span id="为什么使用-mqtt-实现-mcp"></span>

## 判断 MQTT 是否适合您的应用

MQTT 开销小，适合带宽有限的边缘设备。如果工具部署在 NAT 后的设备上，或应用需要复用现有 MQTT 连接、通过保留消息发现在线服务，可以选择 MQTT 传输。宿主应用管理 MCP 客户端，MCP 服务器提供工具和资源。

MCP over MQTT 约定了服务发现、实例选择、RPC 主题、能力变更通知和断开连接的处理方式。各 SDK 支持的角色和能力可能不同，请确认所选 SDK 是否满足应用需求。

<span id="核心特性"></span>

## 规划服务名称和权限

为提供相同服务的实例使用同一个服务名称，例如 `devices/light`。每个在线实例都需要唯一的 MQTT 客户端 ID。客户端发现实例后，先选择一个实例，再初始化会话。有关如何在应用中选择实例，请参见[扩展服务器实例](./architecture.md#扩展服务器实例)。

为在线状态、控制、RPC 和能力通知主题配置[认证](../../authentication/index.md)和[授权](../../authorization/index.md)。服务名称、声明的角色、MQTT 用户属性和发现服务时使用的主题过滤器仅用于路由或传递元数据。可信应用还需检查调用方是否有权使用相应的工具和设备。

<span id="确认操作是否完成"></span>

## 验证操作结果

建立 MQTT 连接只表示可以通信。发现服务表示收到了在线消息。客户端收到兼容的 `initialize` 响应后，还需发送 `notifications/initialized` 完成初始化。调用工具后，请检查返回结果，必要时读取设备状态，确认操作已完成。

您可以先[使用 Python 开发客户端和服务器](../sdks/mcp-sdk-python.md)，再参考[架构说明](./architecture.md)规划部署和故障处理方式。
