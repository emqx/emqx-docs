---
title: How A2A over MQTT Works
---

<span id="how-a2a-over-mqtt-works"></span>

# Understand A2A over MQTT communication

A requester discovers a responder's Agent Card, subscribes to its own reply topic, and sends a task through EMQX. The Registry manages discovery metadata; the two agents own task execution, retries and conversation state.

Registry details below apply to **EMQX Enterprise 6.3.4**. Request/reply conventions refer to the [A2A over MQTT 0.1 profile](https://www.emqx.com/mqtt-for-ai/a2a-over-mqtt/specification/0.1/basic/mqtt_transport.html), based on A2A 1.0.0.

<span id="architecture"></span>

## Participants and responsibilities

| Participant | Responsibility |
| --- | --- |
| Responder agent | Publish its card; subscribe to its request topic; validate and execute requests; return results. |
| Requester agent | Discover a suitable responder; subscribe before publishing a request; correlate replies and manage deadlines. An agent can perform both roles. |
| EMQX | Authenticate MQTT connections, authorize topic access, route messages, retain cards and annotate discovery delivery with connection status. |

```mermaid
graph LR
    subgraph "Client Agents (Requesters)"
        CA1[Agent A]
        CA2[Agent B]
    end

    subgraph "EMQX Broker"
        B[A2A Registry + Message Router]
    end

    subgraph "Service Agents (Responders)"
        SA1[Agent X]
        SA2[Agent Y]
        SA3[Agent Z]
    end

    CA1 -- "discover / request" --> B
    CA2 -- "discover / request" --> B
    B -- "reply / event" --> CA1
    B -- "reply / event" --> CA2
    B -- "request" --> SA1
    B -- "request" --> SA2
    B -- "request" --> SA3
    SA1 -- "register / reply" --> B
    SA2 -- "register / reply" --> B
    SA3 -- "register / reply" --> B
```

## Agent identity

Use a reverse domain name such as `com.example` for `org_id`, a team or deployment environment for `unit_id`, and an `agent_id` unique within that unit.

An agent's MQTT Client ID is `{org_id}/{unit_id}/{agent_id}`, for example `com.example/factory-a/iot-ops-agent-001`. Each segment must match `^[A-Za-z0-9_.-]+$`; slashes separate the three segments, and wildcards or whitespace are invalid within a segment.

For MQTT card publication, EMQX 6.3.4 checks that the publishing Client ID matches the three identifiers in the discovery topic. Authentication must also prevent a different client from choosing that same identity. [Bind client IDs to authenticated identities](../../../guides/access-control/authn/authn.md#override-client-ids-from-authentication-results).

<span id="topic-model"></span>

## Topics and discovery scope

| Topic | Use |
| --- | --- |
| `$a2a/v1/discovery/{org_id}/{unit_id}/{agent_id}` | Retained Agent Card. |
| `$a2a/v1/request/{org_id}/{unit_id}/{agent_id}` | Direct task requests. |
| `$a2a/v1/reply/{org_id}/{unit_id}/{agent_id}/{suffix}` | Recommended reply convention; the request's **Response Topic** determines the actual destination. |
| `$a2a/v1/event/{org_id}/{unit_id}/{agent_id}` | Unsolicited events. |
| `$a2a/v1/request/{org_id}/{unit_id}/pool/{pool_id}` | Optional pooled dispatch through shared subscriptions. |

Subscribe to `$a2a/v1/discovery/com.example/+/+` for an organization or `$a2a/v1/discovery/com.example/factory-a/+` for one unit, subject to ACLs. Retained cards arrive when a new subscription matches them; a replacement publication replaces that agent's discovery state.

<span id="agent-card"></span>

## Agent Card contract

Use the [complete card in the registration guide](./manage-agents.md#prepare-an-agent-card). The schema bundled with EMQX 6.3.4 requires these top-level fields:

| Field | Contract |
| --- | --- |
| `name`, `description`, `version` | Strings describing the agent and its implementation version. |
| `supportedInterfaces` | Array of interfaces; each item requires `url`, `protocolBinding` and `protocolVersion`. |
| `capabilities` | Object describing supported optional capabilities, such as `streaming`. |
| `defaultInputModes`, `defaultOutputModes` | Arrays of media-type strings. |
| `skills` | Array of skills; each skill requires `id`, `name`, `description` and `tags`. |

The schema checks document shape. It does not connect to an advertised URL or prove that a skill works. A legacy card containing only `name`, `description`, `version`, `url` and `skills` is insufficient with 6.3.4 validation enabled. See the [A2A specification](https://a2a-protocol.org/latest/specification/) for optional security schemes and extensions. Keep extended fields aligned with the installed schema and the peers' protocol versions.

<span id="agent-liveness"></span>

## Connection liveness

Cards survive agent disconnection because they are retained. In 6.3.4, EMQX checks the stored publishing Client ID when it delivers a matching discovery message and sets the following properties.

| MQTT 5 User Property | Value |
| --- | --- |
| `a2a-status` | `online` when the associated MQTT connection is connected; otherwise `offline`. |
| `a2a-status-source` | `emqx`. EMQX replaces the incoming status properties on delivery. |

This annotation is calculated when a card is delivered. A connection change alone does not promise a new publication to existing subscribers. A CLI-published card is offline until a connection with the matching Client ID exists. An online connection still does not prove the agent's application is responsive.

For proactive offline notification, the transport profile recommends a retained Will on the discovery topic containing the full Agent Card, QoS 1, and `a2a-status=offline` / `a2a-status-source=lwt`. A graceful shutdown can republish the card with offline status before disconnecting. EMQX's delivery-time annotation takes precedence in this version. The Will payload is fixed at CONNECT; reconnect with an updated Will after changing a card if the old payload would be misleading.

## Request, reply and task state

1. The requester subscribes to its reply topic before sending any request.
2. It publishes to the responder's request topic with MQTT 5 **Response Topic** and **Correlation Data**. The profile recommends QoS 1.
3. The responder publishes to that response topic and echoes the Correlation Data on each reply or stream item.
4. The requester accepts only matching responses and handles timeout or protocol errors. A PUBACK is not a task result.

| Identifier | Lifetime and purpose |
| --- | --- |
| MQTT Correlation Data | One request/reply exchange. Generate a fresh value per publish, including retries. |
| `Task.id` / `Message.task_id` | Entire logical task. This MQTT profile requires the requester to generate a UUIDv4 before the first request, unlike base A2A's responder-generated task ID. Reuse it for subsequent task operations. |
| `Task.context_id` / `Message.context_id` | Groups related tasks in a conversation. It is not a transport acknowledgment. |

Deduplicate task-creating retries at the responder; MQTT QoS does not make a device action execute exactly once. Persist the state needed for your recovery policy.

<span id="interaction-patterns"></span>

## Advanced interaction patterns

| Pattern | Design requirement |
| --- | --- |
| Streaming results | Correlate status and artifact updates until a terminal task state; define idle and overall deadlines. |
| Multi-turn conversations | Preserve the context identifier across related tasks and follow the A2A interrupted-task lifecycle. |
| Shared pool dispatch | Use a shared subscription for the pool. Record the `a2a-responder-agent-id` returned for a task and route follow-up operations to that responder. |
| Task handover | A responder may identify another agent with `a2a-responder-agent-id`; retain the same Task ID and use the latest responder identity. |
| OAuth bearer tokens | Send request-scoped `a2a-authorization` only over TLS; the responder must validate the token and must not echo it. |
| End-to-end encryption | The optional `ubsp-v1` profile is an agent interoperability choice. Registering a card does not implement encryption or key validation for the agents. |

Follow the [versioned transport profile](https://www.emqx.com/mqtt-for-ai/a2a-over-mqtt/specification/0.1/basic/mqtt_transport.html) for complete payload, retry, pool and security rules.

## Mountpoints and namespaces

The Registry parser recognizes an unprefixed discovery topic or exactly one prefix level. Other mountpoints make the topic ordinary MQTT traffic for Registry purposes. With a namespace prefix, CLI operations can select `--namespace`; create the managed namespace before administrative registration.

The MQTT Client ID still has to match `{org_id}/{unit_id}/{agent_id}`. A namespace client-ID override that prepends the tenant to that ID can fail Registry identity validation. Do not combine automatic namespace rewriting and the A2A profile without checking the effective Client ID and mounted topic. Review [namespace settings](../../../guides/multi-tenancy/namespace-global-settings.md) and verify registration, discovery and isolation with the actual policy.

<span id="example-workflow-factory-alert-response"></span>

## Example: diagnose a factory alert

A Monitor Agent and a Repair Agent register their cards. The monitor discovers the repair agent in `factory-a`, subscribes to a unique reply topic and sends an abnormal vibration alert for motor `line-7` with a new Task ID. The repair agent replies with progress and a final diagnosis of bearing wear, echoing both the task identifier and transport correlation. The monitor records completion only after the matching terminal reply; an MQTT connection or a retained card alone is insufficient.

```mermaid
sequenceDiagram
    participant M as Monitor Agent
    participant E as EMQX Broker
    participant R as Repair Agent

    M->>E: Publish Agent Card (retained)
    R->>E: Publish Agent Card (retained)
    M->>E: Subscribe to $a2a/v1/discovery/com.example/factory-a/+
    E-->>M: Deliver Repair Agent's card (a2a-status=online)
    M->>E: Subscribe to reply topic
    M->>E: Publish task request (Response Topic + Correlation Data + Task.id)
    E->>R: Forward request
    R-->>E: Stream: "Analyzing vibration signature..."
    E-->>M: Forward update
    R-->>E: Stream: "completed — Bearing wear detected"
    E-->>M: Forward final update
```

Continue with [Register and manage A2A agents](./manage-agents.md).
