---
description: "Choose MQTT messaging features for routing, delivery, offline clients, and message retention in EMQX."
---

# MQTT Messaging

Use MQTT to route device data, distribute work across consumers, and deliver updates to clients that reconnect. Choose a messaging feature based on who needs the message and how long the data must remain available.

## Send Your First Message

Start EMQX with the [Quick Start](../../get-started/quick-start.md). Then [test with MQTT clients](../clients/test-clients.md). Subscribe with one client before publishing with another, and verify the topic and payload at the subscriber.

If you are new to MQTT, review the [core concepts](./core-concepts.md). To configure a connection, resume a session, or choose a QoS level, see [MQTT Connection and Delivery Basics](./basics.md).

## Choose a Messaging Feature

| Goal | Feature | What to Expect |
| --- | --- | --- |
| Receive data from multiple devices | [Wildcard subscriptions](./wildcard-subscriptions.md) | Match one topic level with `+` or zero or more levels with `#`. |
| Distribute work across consumers | [Shared subscriptions](../../get-started/messaging/mqtt-shared-subscription.md) | EMQX selects one subscriber per matching group. |
| Give new subscribers the latest state | [Retained messages](../../get-started/messaging/mqtt-retained-message.md) | Each topic can hold one retained value. |
| Report an unexpected disconnect | [Will messages](../../get-started/messaging/mqtt-will-message.md) | EMQX publishes the Will when the configured conditions are met. |
| Reserve a topic filter for one subscriber | [Exclusive subscriptions](../../get-started/messaging/mqtt-exclusive-subscription.md) | EMQX rejects a second exclusive subscription to the same filter. |
| Publish at a later time | [Delayed publishing](../../get-started/messaging/mqtt-delayed-publish.md) | A special topic tells EMQX when to publish the message. |
| Subscribe clients when they connect | [Auto Subscribe](../../get-started/messaging/mqtt-auto-subscription.md) | EMQX derives subscriptions from client information and configured rules. |
| Adapt an existing topic hierarchy | [Topic rewrite](../../get-started/messaging/mqtt-topic-rewrite.md) | Rules change topics on publish or subscribe. |
| Select messages by metadata | [Subscription filters](../subscription-filter/subscription-filter-concept.md) | EMQX evaluates MQTT 5.0 User Properties in addition to matching the topic. |

Exclusive subscriptions, delayed publishing, Auto Subscribe, topic rewrite, and subscription filters are EMQX extensions. Check that the feature is enabled and configured before using it. Other brokers may handle these topics and rules differently.

## Decide What to Keep After a Disconnect

| Requirement | Use | How EMQX Keeps the Data |
| --- | --- | --- |
| Resume subscriptions and eligible pending messages after a node restart | [Durable sessions](../../guides/durability/durability_introduction.md) | EMQX stores session state for a Client ID with a nonzero session expiry interval. |
| Queue work before a consumer subscribes | [Message Queue](../message-queue/message-queue-concept.md) | A named queue has its own filter, lifetime, and capacity. |
| Let multiple consumers replay history independently | [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md) | Each consumer chooses a starting position in a named stream. |
| Deliver only the latest known state to a new subscriber | [Retained messages](../../get-started/messaging/mqtt-retained-message.md) | EMQX stores the value by topic, independently of the subscriber's session. |

An in-memory session can survive a network disconnect. To recover session state after a node restart, enable and configure durable sessions. Setting the RETAIN flag, using QoS 1, or specifying a nonzero session expiry interval alone does not enable durable storage.

## Understand Delivery and Limits

An MQTT acknowledgment confirms a step in the exchange between two peers. It does not confirm that a downstream application processed the message or that a storage transaction committed. Use application acknowledgments when the publisher needs that confirmation.

Review [message ordering](./message-ordering.md) and [retransmission](../design/retransmission.md) when handling retries. For slow subscribers, check the [inflight window and session queue](../design/inflight-window-and-message-queue.md). See [MQTT 5.0 features](../../get-started/mqtt-advanced.md) for expiry, subscription options, topic aliases, packet limits, and request/response.

## Manage Messages in Production

- [Configure durable sessions](../../guides/durability/management.md) and [manage replicas](../../guides/durability/managing-replication.md). See [Durable Storage](../design/durable-storage.md) for the underlying architecture.
- Manage [queues](../message-queue/message-queue-task.md), [streams](../mqtt-stream/mqtt-stream-task.md), and [retained messages](../../guides/dashboard/retained.md) separately. Each has its own retention and deletion rules.
- Check [metrics and statistics](../../guides/observability/metrics-and-stats.md) when investigating missing or delayed messages.
