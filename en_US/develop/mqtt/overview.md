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
| Receive data from multiple devices | [Wildcard Subscriptions](./wildcard-subscriptions.md) | Match one topic level with `+` or zero or more levels with `#`. |
| Distribute work across consumers | [Shared Subscriptions](./shared-subscriptions.md) | EMQX selects one subscriber per matching group. |
| Give new subscribers the latest state | [Retained Messages](./retained-messages.md) | Each topic can hold one retained value. |
| Report an unexpected disconnect | [Will Messages](./will-messages.md) | EMQX publishes the Will when the configured conditions are met. |
| Reserve a topic filter for one subscriber | [Exclusive Subscriptions](./exclusive-subscriptions.md) | EMQX rejects a second exclusive subscription to the same filter. |
| Publish at a later time | [Delayed Publish](./delayed-publish.md) | A special topic tells EMQX when to publish the message. |
| Subscribe clients when they connect | [Auto Subscribe](./auto-subscribe.md) | EMQX derives subscriptions from client information and configured rules. |
| Adapt an existing topic hierarchy | [Topic Rewrite](./topic-rewrite.md) | Rules change topics on publish or subscribe. |
| Select messages by metadata | [Subscription Filters](../subscription-filter/subscription-filter-concept.md) | EMQX evaluates MQTT 5.0 User Properties in addition to matching the topic. |

Exclusive subscriptions, delayed publishing, Auto Subscribe, topic rewrite, and subscription filters are EMQX extensions. Check that the feature is enabled and configured before using it. Other brokers may handle these topics and rules differently.

## Decide What to Keep After a Disconnect

Use [MQTT Durable Sessions](../../guides/durability/durability_introduction.md) to restore a client's session after a node restart. To store work independently of a client, use [Message Queue](../message-queue/message-queue-concept.md). For independent replay, use [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md).

[Compare delivery and storage models](./advanced-messaging.md) before choosing how long to keep data. If your service processes messages across multiple instances, see [Design Backend MQTT Consumers](./backend-consumers.md).

## Understand Delivery and Limits

An MQTT acknowledgment confirms a step in the exchange between two peers. It does not confirm that a downstream application processed the message or that a storage transaction committed. Use application acknowledgments when the publisher needs that confirmation.

Review [message ordering](./message-ordering.md) and [retransmission](../design/retransmission.md) when handling retries. For slow subscribers, check the [inflight window and session queue](../design/inflight-window-and-message-queue.md). See [MQTT 5.0 features](../../get-started/mqtt-advanced.md) for expiry, subscription options, topic aliases, packet limits, and request/response.

## Manage Messages in Production

- [Configure durable sessions](../../guides/durability/management.md) and [manage replicas](../../guides/durability/managing-replication.md). See [Durable Storage](../design/durable-storage.md) for the underlying architecture.
- Manage [queues](../message-queue/message-queue-task.md), [streams](../mqtt-stream/mqtt-stream-task.md), and [retained messages](../../guides/dashboard/retained.md) separately. Each has its own retention and deletion rules.
- Check [metrics and statistics](../../guides/observability/metrics-and-stats.md) when investigating missing or delayed messages.
