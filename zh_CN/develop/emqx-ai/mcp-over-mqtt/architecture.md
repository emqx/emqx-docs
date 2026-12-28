---
title: MCP over MQTT 架构
---

<span id="mcp-over-mqtt-架构"></span>

# MCP over MQTT 传输架构

MCP over MQTT 通过 MQTT 5 Broker 传递服务发现和 JSON-RPC 消息。Broker 在客户端和服务器实例之间转发消息，MCP 应用负责协商能力和执行请求。

标准角色定义请参见 [MCP 核心概念](https://modelcontextprotocol.io/docs/learn/architecture)，主题和会话生命周期请参见[传输协议参考](./specification.md)。SDK 版本、双方协商的 MCP 协议版本和 Broker 版本相互独立。

<span id="核心组件与通信方式"></span>

<span id="host、client-与-server"></span>

<span id="mqtt-broker-的角色"></span>

## 宿主、客户端和服务器

| 组件 | 职责 |
| --- | --- |
| 宿主（Host） | 协调 AI 应用中的客户端、权限、用户交互和上下文。 |
| MCP 客户端 | 发现服务器、选择实例、初始化 MCP 会话并调用双方支持的方法。 |
| MCP 服务器 | 发布在线状态，根据协商的能力提供工具、资源或提示词。 |
| EMQX | 对 MQTT 连接进行认证，检查主题访问权限，保留服务发现消息并转发消息。 |

<div style="max-width: 747px; aspect-ratio: 747 / 326; margin-inline: auto;">

```mermaid
graph LR
    subgraph "Application Host Process"
        H[Host]
        C1[Client 1]
        C2[Client 2]
        C3[Client 3]
        H --> C1
        H --> C2
        H --> C3
    end

    subgraph "MQTT Broker"
        B[Broker]
        C1 --> B
        C2 --> B
        C3 --> B
    end

    subgraph "Servers"
        S1[Server A<br>External APIs]
        R1[("Remote<br>Resource A")]
        B --> S1
        S1 <--> R1
    end

    subgraph "Servers"
        S2[Server B<br>External APIs]
        R2[("Remote<br>Resource B")]
        B --> S2
        S2 <--> R2
    end
```

</div>

如果 SDK 支持，多个 MCP 会话可以共用一条 MQTT 连接。每个会话都有对应的服务器实例、RPC 主题和独立的安全上下文。通信双方为每个会话单独协商支持的能力。

## 发现服务并初始化会话

1. 服务器使用唯一的 `server-id` 连接到 EMQX，订阅自己的控制主题，再以保留消息的形式发布包含 `server-name` 的上线通知。
2. 客户端订阅授权范围内的在线状态主题，记录可用实例。
3. 客户端选择实例，在发送 `initialize` 前订阅用于接收响应的 RPC 主题和服务器能力通知主题。
4. 服务器在响应前订阅与该客户端通信的 RPC 主题，以及客户端的能力通知和在线状态主题。双方订阅双向 RPC 主题时都启用 **禁止本地转发（No Local）**，避免收到自己发布的消息。
5. 客户端收到并确认初始化响应后，发送 `notifications/initialized`，随后即可执行常规 MCP 操作。

保留的在线消息用于发现服务。如果进程无响应或 Broker 尚未检测到连接中断，客户端仍可能看到该实例，因此需要设置响应超时。传输规范要求会话过期间隔为 0，应用需要自行恢复 MCP 会话。

<span id="服务端扩展与负载均衡"></span>

## 扩展服务器实例

提供相同服务的实例共用一个 `server-name`（例如 `factory/diagnostics`），各自使用不同的 `server-id`。客户端选择实例后，通过对应的 RPC 主题与该实例通信。

[Python 客户端（提交 9088cc3）](https://github.com/emqx/mcp-python-sdk/blob/9088cc3a33b080e0afc7159a1728f921e0d68523/src/mcp/client/mqtt.py#L467-L470)默认从同名在线实例中随机选择一个。要控制指定的物理设备，请使用能明确指定目标实例的客户端，或为每台设备分配不同的服务名称。

| 变化 | 对应用的影响 |
| --- | --- |
| 添加实例 | 新实例发布上线通知后，客户端可在初始化时选择该实例。已有会话不会自动迁移。 |
| 移除实例 | 清除该实例的在线保留消息。受影响的客户端需要重新发现并选择实例，再初始化会话。 |
| 调用工具时实例故障 | 调用方可能无法确定操作是否已执行。重试可能改变设备状态的操作前，请通过请求 ID、幂等机制或状态回读确认执行结果。 |
| 实例在本地保存状态 | 使用相同的服务名称不会同步状态。可以使用外部存储，也可以让客户端固定连接到特定实例并制定故障恢复策略。 |

客户端负责选择实例。Broker 不保证请求均衡分配、自动故障转移或状态一致性。即使多台物理设备提供同名工具，也应明确指定目标设备，详见 [MCP Bridge 如何选择设备](../mcp-bridge/overview.md#选择目标设备)。

<div style="max-width: 702px; aspect-ratio: 702 / 368; margin-inline: auto;">

```mermaid
graph LR

    C1["MCP Client1"]
    C2["MCP Client2"]
    C3["MCP Client3"]
    C4["MCP Client4"]

    subgraph "MCP Server Instances (server-name-a)"
        S1[Server Instance 1]
        S2[Server Instance 2]
    end

    C1 <-- "RPC topic of client-1 and server instance 1" --> S1
    C2 <-- "RPC topic of client-2 and server instance 1" --> S1
    C3 <-- "RPC topic of client-3 and server instance 2" --> S2
    C4 <-- "RPC topic of client-4 and server instance 2" --> S2

```

</div>

## 配置服务发现和调用权限

仅订阅所需服务和实例的主题，并为通信双方授予相应控制、RPC 和通知主题的访问权限。能发现服务并不意味着有权调用它。订阅范围过大还可能暴露不必要的元数据。

只有可信组件核实了 MQTT 用户属性和声明的 RBAC 元数据与已认证连接的对应关系后，应用才能信任这些信息。请分别配置主题访问控制和服务器端的工具授权。

接下来可以查阅[传输协议参考](./specification.md)，或[使用 Python 开发客户端和服务器](../sdks/mcp-sdk-python.md)。
