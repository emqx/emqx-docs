---
description: "Learn how EMQX stores, dispatches, and authorizes access to messages in named queues."
---

# Message Queue

Use a message queue to store work in EMQX until a subscriber can process it. Publishers send messages to ordinary MQTT topics. Subscribers use MQTT 5.0 to consume messages from a named queue, even if no subscriber was connected when the messages arrived. Try [Consume Messages from a Queue](./message-queue-quick-start.md).

<a id="what-is-a-message-queue"></a>
<a id="why-use-message-queue"></a>
<a id="limitations-of-mqtt"></a>
<a id="extend-mqtt-with-message-queue"></a>
<a id="use-cases"></a>
<a id="related-features-reference"></a>

## When to Use a Queue

EMQX introduced Message Queue in 6.0. Each queue has its own lifecycle, retention period, capacity limits, and dispatch strategy. You can queue device commands, distribute batch jobs, or buffer sensor readings without deploying a separate messaging service.

A queue persists independently of any [client session](../design/inflight-window-and-message-queue.md). [Shared subscriptions](../mqtt/shared-subscriptions.md) distribute work among group members, but the group has no backlog once its last session expires. For independent replay by multiple clients, use [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md). See [Choose Advanced Messaging Features](../mqtt/advanced-messaging.md) for alternatives, including retained messages and durable sessions.

Message Queue uses embedded Durable Storage. Before enabling Message Queue, ensure that the EMQX data directory uses a local filesystem. [Embedded Durable Storage backends](../design/durable-storage.md#embedded-backends) do not support network filesystems such as NFS and SMB/CIFS.

::: warning Incompatible with Listener Mountpoint
Message Queue does not work for clients connected through a listener with a [mountpoint](../../guides/configuration/listener.md#mountpoint) configured. EMQX applies the mountpoint before it matches the `$queue/` prefix, so the subscription is treated as an ordinary subscription to the mounted literal topic. No error is reported to the client.
:::

<a id="message-queue-concepts"></a>

## Queue Names and Subscriptions

A queue name is case-sensitive. Start with an ASCII letter or digit. Subsequent characters can also include `_`, `-`, and `.`. The topic filter selects incoming messages. You cannot change the name or filter after creation.

| Subscription | Behavior |
| --- | --- |
| `$queue/<name>` | Consume an existing queue, for example, `$queue/orders`. |
| `$queue/<name>/<topic_filter>` | Supply the exact configured filter, for example, `$queue/orders/devices/+/command`. If the queue does not exist and automatic creation is active, EMQX creates it with this filter. |

The queue must exist and Message Queue must be active when EMQX receives the publication. Creating a queue later does not recover earlier messages. Every matching queue can store a copy. An MQTT acknowledgment to the publisher does not guarantee that every matching queue stored the message.

Starting with EMQX 6.3.4, if a client creates or resumes a queue subscription while Message Queue is starting, EMQX waits until the feature is ready before looking up the queue. The client can then receive messages without sending another `SUBSCRIBE` packet.

<img src="./assets/message_queue_routing_overview.png" alt="Route publications to matching queues" style="zoom:50%;" />

<a id="message-queue-core-features"></a>

## Regular and Last-Value Queues

A regular queue stores each matching message separately. Use it when every command matters. A last-value queue replaces an unconsumed message with a newer one that has the same key. The default [queue key expression](./message-queue-task.md#queue-key-expression), `message.from`, keeps the latest configuration per publisher client ID across all matching topics. If key extraction fails, EMQX skips that message for this queue.

## Dispatch and Acknowledgments

EMQX selects one subscriber for each delivery attempt. `random` (default) selects randomly, `round_robin` rotates among available subscribers, and `least_inflight` favors subscribers with fewer unacknowledged messages. Parallel processing, retries, and storage partitions can change the order you observe. When the delivery rate limit is reached, messages wait in the source queue instead of the client’s session queue.

With the default MQTT settings, queue delivery uses QoS 1 for subscriptions at QoS 1 or 2 and QoS 0 for subscriptions at QoS 0, regardless of the publication QoS. Subscribe at QoS 1 for acknowledged delivery. EMQX removes acknowledged messages from pending work. Acknowledgment confirms MQTT delivery only. If the connection fails before acknowledgment, EMQX can redeliver the message. Make processing idempotent so retries have the same effect as a single delivery.

Retention expiry, capacity cleanup, last-value replacement, or queue deletion can remove unconsumed messages. Since EMQX 6.3.3, marking a queue for deletion stops ingestion and dispatch before background cleanup finishes. Plan for [storage replication](../../guides/durability/managing-replication.md) to protect against node failures.

## Security Considerations

EMQX authorizes a queue subscription against the complete subscription topic filter, including the `$queue/` prefix and the queue name. Write authorization rules for that complete filter. A queue subscription also delivers messages that the queue stored before the subscription was created.

### Queue Subscriptions Need Their Own Rules

Rules written for a plain topic space do not cover the corresponding queue subscriptions:

- A rule for `t/#` does not apply to `$queue/orders/t/#`. EMQX treats the two as different topics.
- An authorization topic filter that starts with `#` or `+` does not match a subscription topic filter that starts with `$`. A rule that denies `#`, including the `{eq, "#"}` rule in the default `acl.conf`, does not deny `$queue/orders/#`.

A client that is denied `#` can therefore still subscribe to `$queue/orders/#` and receive every message the queue holds. Add explicit rules for the `$queue/` namespace, and keep them at least as strict as the authorization rules for the ordinary topics covered by the queue's topic filter:

```erlang
%% Allow one consumer to read the pre-created "orders" queue without granting auto-creation.
{allow, {username, "order_worker"}, subscribe, ["$queue/orders"]}.

%% Deny all other queue subscriptions, including the deprecated prefix.
{deny, all, subscribe, ["$queue/#", "$q/#"]}.
```

Keep the deprecated `$q/` prefix in the rules while any client still uses it. See [Deprecated Prefix](#deprecated-prefix).

This behavior differs from [shared subscriptions](../mqtt/shared-subscriptions.md). For `$share/<group>/t/#`, EMQX removes the prefix and authorizes `t/#`. For `$queue/<name>/t/#`, EMQX authorizes the complete subscription topic filter.

### Auto-Creation Allows Client-Specified Topic Filters

When queue auto-creation is enabled, the subscribing client determines the new queue's topic filter. EMQX uses `<topic_filter>` from `$queue/<name>/<topic_filter>` to create the queue. It does not separately check whether the client is authorized to subscribe to `<topic_filter>` directly.

For example, a client allowed to subscribe to `$queue/+/#` can subscribe to `$queue/orders/#`. If the `orders` queue does not exist, EMQX creates it with `#` as its topic filter. The queue then stores messages published to all non-`$` topics. The client might therefore receive messages from topics that it is not authorized to subscribe to directly.

Both automatic creation modes are off by default. With the default `mq.enable = auto`, EMQX activates Message Queue only after at least one queue exists, so a subscription cannot create the first queue. On deployments that accept untrusted clients, allow access only to specific pre-created queues, such as `$queue/orders`, and deny all other subscriptions that match `$queue/#` or `$q/#`. Alternatively, disable auto-creation and create queues from the Dashboard or the REST API. See [Automatically Create Queues via Dashboard](./message-queue-task.md#automatically-create-queues-via-dashboard).

### Namespace Topic Isolation Is Separate

A namespace does not partition the topic space on its own. Topic isolation requires a mountpoint. Without one, clients in different namespaces share a single topic space, and a queue created in one namespace captures messages published in another. For more information, see [Namespace Overview](../../guides/multi-tenancy/namespace-overview.md).

## Compatibility Notes

This section summarizes compatibility considerations introduced in EMQX 6.1.1.

### Named Queues

Starting from EMQX 6.1.1, all queues are explicitly named resources. Queue identity is based on a unique name, not a topic filter.

### Legacy Queues

Previously created unnamed queues are automatically assigned names derived from their topic filters.

Derived name format:

```
/<topic_filter>
```

> This derived name preserves backward compatibility with existing `$q/<topic_filter>` subscriptions.

### Deprecated Prefix

EMQX still supports the deprecated `$q/` prefix for existing legacy queues. Subscriptions with this prefix cannot create queues automatically.

New deployments should use:

```
$queue/<name>
```

### Shared Subscription Restriction

If Message Queue is enabled, the `$queue/` prefix is reserved for queue subscriptions and cannot be used for shared subscriptions.

## How Message Queue Works

The Message Queue feature in EMQX is implemented as a loosely coupled extension and intercepts publish and subscribe operations using internal hooks. These hooks interact with a registry and storage layer to persist and deliver messages reliably.

### Main Components

The following main components are involved:

- **Message Queue Registry**: Manages the lifecycle of all message queues. Responsible for creating, deleting, and looking up queues.
- **Message Queue Message DB**: Stores the actual messages published to queues and is built on EMQX’s [Durable Storage](../../guides/durability/durability_introduction.md#durable-storage-architecture).
- **Message Queue State Storage**: Persists consumption progress and queue metadata (e.g., TTL, properties).
- **Message Queue Consumer**: Retrieves messages from the queue and dispatches them to connected subscribers based on the dispatch strategy.
- **Message Queue Subscription Registry**: Tracks which channels (clients) are subscribed to which queues. Stores subscription state in each channel’s context.
- **Message Queue Hooks**: Hook into publish and subscribe events to intercept messages and route them to queues or consumers.

### Message Queue Data Flow Diagram

The diagram below shows the data flow between major Message Queue components:

![Message Queue data flow](./assets/message_queue_data_flow.png)

### Publishing Workflow

1. A client publishes a message to a regular topic, such as `some/topic`.
2. An internal MQ hook is triggered to process the message.
3. The hook checks the Message Queue Registry for any queues whose topic filter matches the published topic.
4. If a matching queue is found, the message is written to the queue’s message database.

### Subscribing and Consuming Workflow

1. A client subscribes to a queue using `$queue/<name>` or `$queue/<name>/<topic_filter>`.
2. An MQ hook is triggered to handle the subscription.
3. The hook resolves the queue by its name, initializes the subscription within the client session context, and establishes a connection to the Message Queue Consumer.
4. If no consumer process exists for the queue, a new Message Queue Consumer is started.
5. When the consumer starts or resumes reading from storage, it preserves saved acknowledgments and skips messages older than the retention period.
6. The consumer dispatches received messages to the subscriber client sessions according to the configured dispatch strategy.
7. The subscriber client sessions deliver the messages to the clients via standard MQTT mechanisms.

## Next Steps

- [Consume Messages from a Queue](./message-queue-quick-start.md)
- [Manage Message Queues](./message-queue-task.md)
- [Process incoming publications with the Rule Engine](../data-integration/rules.md)
