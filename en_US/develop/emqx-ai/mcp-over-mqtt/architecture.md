---
title: MCP over MQTT Architecture
---

<span id="mcp-over-mqtt-architecture"></span>

# Understand MCP over MQTT Transport

MCP over MQTT carries discovery and JSON-RPC messages through an MQTT 5 broker. The broker connects clients to server instances; the MCP applications negotiate capabilities and execute requests.

See [MCP core concepts](https://modelcontextprotocol.io/docs/learn/architecture) for the standard roles. Use the [transport reference](./specification.md) for topic and lifecycle rules. SDK versions and negotiated MCP protocol versions are separate from the broker version.

<span id="core-components-of-the-mqtt-transport"></span>

<span id="role-of-the-mqtt-broker"></span>

## Host, Client, and Server

| Component | Responsibility |
| --- | --- |
| Host | Coordinates an AI application's clients, permissions, user interaction, and context. |
| MCP client | Discovers servers, chooses an instance, initializes an MCP session and invokes supported methods. |
| MCP server | Publishes presence and provides tools, resources, or prompts through its negotiated capabilities. |
| EMQX | Authenticates MQTT connections, authorizes topic access, retains discovery messages and routes publications. |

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

If the SDK supports it, multiple MCP sessions can share one MQTT connection. Each session has its own selected server instance, RPC topic, and security context. The peers negotiate capabilities separately for each session.

## Discovery and Initialization

1. A server subscribes to its control topic after connecting with a unique `server-id`, then publishes a retained online notification under its `server-name`.
2. A client subscribes to the permitted presence filter and collects available instances.
3. The client selects an instance and subscribes to the reply/RPC and capability topics before sending `initialize`.
4. The server subscribes to the client's RPC, capability, and presence topics before replying. Both ends use No Local on the shared RPC topic to avoid receiving their own publications.
5. After the initialize response, the client sends `notifications/initialized`; normal MCP operations can begin.

Retained presence is discovery metadata. A response timeout remains necessary if a process is stalled or its connection has not yet been declared dead. Session expiry is zero for this profile; do not rely on a durable MQTT session to restore an MCP application session.

<span id="server-scaling-and-load-balancing"></span>

## Scale Server Instances

Equivalent instances share a `server-name`, such as `factory/diagnostics`, and use distinct `server-id` values. The client selects an instance and communicates over its RPC topic.

The [Python client at commit 9088cc3](https://github.com/emqx/mcp-python-sdk/blob/9088cc3a33b080e0afc7159a1728f921e0d68523/src/mcp/client/mqtt.py#L467-L470) randomly selects an online instance with the requested service name by default. To control a specific device, use a client that supports explicit instance selection or give each device a distinct service name.

| Change | Effect to Plan For |
| --- | --- |
| Add an instance | It publishes presence. New initialization can choose it; established relationships do not automatically move. |
| Remove an instance | Its retained presence must be cleared. Affected clients must discover/select another instance and initialize again. |
| Instance fails during a tool call | The caller may not know whether the action ran. Use application request IDs, idempotency, or state readback before retrying side effects. |
| Instances hold local state | A shared service name does not synchronize their state. Provide external state or a deliberate affinity/recovery strategy. |

The broker does not guarantee load balancing, automatic failover, or state consistency. A physical device should not be treated as an interchangeable replica merely because it exposes the same tool names; select its identity deliberately, as in [MCP Bridge routing](../mcp-bridge/overview.md#select-a-device).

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

## Keep Discovery and Execution Permissions Aligned

Scope subscriptions to needed server names and instance IDs. Permit the corresponding control, RPC, and notification topics for the intended peer relationship. Seeing a service in discovery does not imply permission to call it, and a broad discovery subscription can disclose unnecessary metadata.

Treat protocol User Properties and advertised RBAC metadata as untrusted input unless a trusted component validates their relationship to the authenticated connection. Topic ACLs and server-side tool authorization remain separate layers.

Continue with [MCP transport details](./specification.md) or [build a Python client and server](../sdks/mcp-sdk-python.md).
