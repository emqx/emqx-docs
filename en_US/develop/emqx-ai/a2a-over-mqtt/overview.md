---
title: A2A over MQTT
---

<span id="a2a-over-mqtt"></span>

# Connect agents with A2A over MQTT

Use the MQTT transport for the [Agent2Agent (A2A) protocol](https://a2a-protocol.org/latest/) when agents need to discover one another and exchange tasks through your MQTT broker. EMQX Enterprise provides an A2A Registry for Agent Cards; the agents implement the task protocol and execute the work.

This section uses EMQX Enterprise **6.3.4** for registry behavior and the **A2A over MQTT 0.1** transport profile, which references **A2A 1.0.0**. A broker version and an agent protocol version are separate compatibility choices.

<span id="learn-more"></span>

## Choose your starting point

| You want to… | Start here |
| --- | --- |
| Register an agent and verify that another client can discover it. | [Register and manage agents](./manage-agents.md) |
| Design identities, topics, request/reply and liveness handling. | [A2A architecture](./architecture.md) |
| Expose tools or resources to an AI application. | [MCP over MQTT](../mcp-over-mqtt/overview.md) |
| Implement the full A2A task lifecycle. | [Versioned transport profile](https://www.emqx.com/mqtt-for-ai/a2a-over-mqtt/specification/0.1/basic/mqtt_transport.html) |

<span id="why-mqtt-for-a2a"></span>

## Decide whether the transport fits

MQTT’s low overhead and broker-mediated routing suit edge devices on constrained networks. Agents do not need direct access to each other’s network addresses. MQTT is useful when agents already connect to a broker, run behind NAT, or need broker-mediated discovery and routing. Responders publish retained Agent Cards; requesters discover them through scoped topic subscriptions and use MQTT 5 response properties to exchange task messages. Connections carrying bearer tokens require TLS.

Account for these boundaries before choosing it:

- Both peers need compatible A2A over MQTT implementations. An HTTP-only A2A agent does not become MQTT-capable when its card is registered.
- Retained discovery identifies a registered agent. It does not prove the agent can complete a task now.
- MQTT acknowledgments cover message handling at the transport boundary. The requester still needs correlated replies, timeouts and task-aware retry handling.
- The Registry validates and lists cards. It does not execute tools, synchronize agent state, or enforce every security extension advertised by an Agent Card.

<span id="key-features"></span>

## What EMQX manages

In 6.3.4, the Registry is disabled by default. Enable it with schema validation and keep retained messages enabled. Operators can register, view and delete cards through the Dashboard, node CLI or MQTT. EMQX annotates delivered discovery messages with connection liveness.

MQTT [authentication](../../authentication/index.md) and [authorization](../../authorization/index.md) govern agent access to discovery, request, reply and event topics. Bind each publishing identity to its permitted agent Client ID and topics; do not treat a self-described Agent Card as proof of identity.

::: warning Check listener mountpoints
Check the [listener mountpoint](../../../guides/configuration/listener.md#mountpoint) before connecting agents. Registry discovery recognizes `$a2a/v1/discovery/...` with no prefix or exactly one prefix level, such as `acme/`. Other listener mountpoints prevent discovery topics from matching the Registry convention. Such messages can remain ordinary retained MQTT messages without Registry validation, liveness annotation or an error reported to the publisher. A prefix alone does not establish tenant isolation; review the [namespace and identity interaction](./architecture.md#mountpoints-and-namespaces).
:::

Continue with [Register and manage A2A agents](./manage-agents.md).
