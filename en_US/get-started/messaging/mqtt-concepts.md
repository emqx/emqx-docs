# MQTT Core Concepts

MQTT is a lightweight messaging protocol for devices and applications. Use these terms to interpret client settings, subscription results, and delivery metrics. For a practical example, see [Publish and Subscribe](../publish-subscribe.md).

## Publish/Subscribe Pattern

A device publishes a reading to a topic such as `factory/line1/temperature`. The broker matches the topic against subscriptions and forwards the message to eligible subscribers. Publishers and subscribers agree on topic names and payload formats without needing each other's addresses. You can add or remove subscribers independently and deliver messages to one or many clients.

A successful subscription does not guarantee that every matching message reaches the subscriber. Delivery also depends on authorization, message expiry, queue capacity, QoS, and session lifetime.

<a id="mqtt-server"></a>
<a id="mqtt-client"></a>

## Broker and Client

The **broker** is the MQTT server. EMQX accepts connections, checks credentials and topic permissions, and routes messages. An **MQTT client** is a device or application that connects to the broker. A single client can both publish readings and subscribe to commands. Its Client ID identifies the session. Unless you intend to take over an existing session, use a unique Client ID for each active connection.

## Topic and Wildcards

A topic name is a case-sensitive UTF-8 string. A slash (`/`) separates levels. Publishers use a concrete topic name. Subscribers specify a topic filter, which can include `+` for one level or `#` for zero or more levels. For example, `factory/+/temperature` matches the reading above but not `factory/temperature`. See [Wildcard Subscriptions](../../develop/mqtt/wildcard-subscriptions.md).

## Quality of Service (QoS)

QoS describes delivery between two MQTT peers. The publisher and broker complete one exchange, and the broker and subscriber complete another. The two exchanges can use different QoS levels.

| QoS | Delivery | Application Consideration |
| --- | --- | --- |
| 0 | At most once | The sender does not wait for an acknowledgment. A reading can be lost. |
| 1 | At least once | The sender can retransmit a message. Handle duplicates. |
| 2 | Exactly once within the MQTT exchange | Additional protocol steps prevent duplicate delivery within that exchange. |

An acknowledgment does not confirm a downstream business operation. See [MQTT Connection and Delivery Basics](../../develop/mqtt/basics.md) for the packet exchanges and selection criteria.

## Session

A session holds state such as subscriptions and incomplete QoS 1 and 2 exchanges. A connection can start a new session or resume an existing one. A persistent session can span network connections. Recovery after a broker restart also depends on [durable session storage](../../guides/durability/durability_introduction.md).

## Retained Message

A broker can store one [retained message](../../develop/mqtt/retained-messages.md) per topic. A new matching subscription can receive the latest retained value without waiting for another publication. MQTT 5.0 Retain Handling controls whether the broker sends retained messages when a client subscribes.

## Will Message

A client can specify a [Will message](../../develop/mqtt/will-messages.md) when it connects. For example, EMQX can publish an offline status after an unexpected disconnect. In MQTT 5.0, the Will Delay Interval can defer publication. If the client resumes the session before the delay expires, the broker cancels the pending Will. If the session ends first, the broker publishes the Will when the session ends.

## Shared Subscription

With ordinary subscriptions, several clients can each receive a copy of a message. With a [shared subscription](../../develop/mqtt/shared-subscriptions.md), EMQX selects one member of each matching group to receive the message. This lets subscribers share a workload and allows other members to receive new messages when one subscriber disconnects.

Use `$share/<group>/<filter>` to specify the group name and topic filter. For example, if two clients subscribe to `$share/workers/factory/+/temperature`, only one of them receives each matching message. A subscriber in another group, such as `$share/alerts/factory/+/temperature`, can receive a separate copy.

## System Topic

EMQX publishes broker information, such as uptime, connection counts, and client connection events, under `$SYS/`. With appropriate permissions, subscribe to [system topics](../../guides/observability/mqtt-system-topics.md) using an explicit prefix such as `$SYS/#`. A filter beginning with a wildcard does not match topics beginning with `$`.
