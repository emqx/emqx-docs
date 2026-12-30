# Message Queue User Guide

This page walks you through the practical usage of the Message Queue feature in EMQX, from creating queues to configuring their behavior and managing them using the Dashboard, REST API, or configuration files.

## Manually Create Queues via Dashboard

Message queues must be explicitly declared/created before they can store or dispatch messages. You can create message queues either manually or automatically. For details about automatic creation, see [Automatically Create Queues via Dashboard](#automatically-create-queues-via-dashboard).

1. Navigate to **Queues** in the left menu.

2. Click the **Create** button on the page.

3. In the **Create Queue** dialog, configure the following options:

   - **Name**: Specifies the unique name of the queue. Queue names may contain only the following:

     - Alphanumeric characters (`A–Z`, `a–z`, `0–9`)
     - Underscores (`_`)
     - Hyphens (`-`)
     - Dots (`.`)

     The queue is identified and managed by this name.

     Clients can consume messages using the following subscription formats:

     - `$queue/<name>` is used when the queue already exists.
     - `$queue/<name>/<topic_filter>` is optional when subscribing to an existing queue. It can be used when auto-creation is enabled. If the queue does not yet exist, EMQX uses the provided `<topic_filter>` to create it automatically.

   - **Topic Filter**: Enter the topic or topic filter (e.g., `t/1`).  It defines which published messages are enqueued based on topic matching. A queue will collect all messages that match this topic filter.

     > The topic filter is part of the queue’s configuration but does not define the queue’s identity.

   - **Dispatch Strategy**: Select how messages should be distributed among subscribers. Available strategies include:

     - `Least Inflight Subscriber`: Prefer subscribers with the fewest unacknowledged messages.
     - `Random`: (default) Select a subscriber at random.
     - `Round Robin`: Rotate delivery evenly across all subscribers.

   - **Data Retention Period**: Specify how long messages should be retained in the queue. You can set the time unit (e.g., days).

   - **Last Value Semantics**: This option is enabled by default. When enabled, a new message with the same queue key will overwrite any previous, unconsumed message with that key in the same queue. This ensures only the most recent message per key is retained. The default key is the client ID of the message publisher. See examples below for how to configure the queue key.

     - **[Queue Key Expression](#queue-key-expression)**: When Last-Value Semantics is enabled, this field defines the expression used to extract the key from each message. The default value is `message.from`, which means the client ID of the message publisher. This field supports configuration using [Variform expressions](../../guides/configuration/configuration.md#variform-expressions).

   - **Max Shard Message Count**: (Optional) Sets the maximum number of messages allowed in each shard of the queue. You can toggle this setting on and enter a custom value, or leave it disabled to allow unlimited messages (`infinity`). This setting is persisted to durable storage.

   - **Max Shard Message Bytes**: (Optional) Sets the maximum total size (in bytes) of messages in each shard of the queue. You can toggle this setting on and enter a value (e.g., `200MB`), or leave it disabled for unlimited size (`infinity`). This setting is persisted to durable storage.

     ::: tip Performance Note

     Queues with size limits may have slower write performance, especially under high throughput conditions.

     :::

4. Click **Create** to save the queue.

The new queue will appear in the Queues list, showing its name, topic filter, dispatch strategy, last-value semantics status, and data retention period. You can edit queue settings or delete queues using the buttons in the **Actions** column.

## Queue Key Expression

The Queue Key Expression specifies how to extract the key used for message deduplication in Last-Value Semantics mode. This expression is evaluated against a message's data and follows the syntax of [Variform expressions](../../guides/configuration/configuration.md#variform-expressions).

The expression is evaluated against a message context that includes fields such as `from`, `topic`, `payload`, `headers.properties`, and more. For example, to use a user property as the key, you could set the expression to:

```
message.headers.properties.User-Property.user-prop
```

If the key cannot be extracted based on the expression (e.g., the field doesn't exist), the message will be discarded and not enqueued.

### Message Context Example

<!--@include: ../shared/key-expression-message-context.md-->

### Queue Key Expression Examples

#### Example 1

Assume you set up a queue with:
- Last-Value Semantics enabled
- Topic Filter set to `t/#`
- Queue Key Expression set to `message.headers.properties.User-Property.mq-key`

Assume the following messages are published to EMQX (and no clients are present to consume them):
| N | Sender | Topic | User Property `mq-key` |
|---|--------|-------|------------------------|
| 1 | `client1` | `t/1` | `keyA` |
| 2 | `client1` | `t/2` | `keyB` |
| 3 | `client2` | `t/3` | `keyA` |
| 4 | `client2` | `t/4` | `keyB` |

When a client connects and subscribes to the queue, the following messages will be delivered:
| N | Sender | Topic | User Property `mq-key` |
|---|--------|-------|------------------------|
| 3 | `client2` | `t/3` | `keyA` |
| 4 | `client2` | `t/4` | `keyB` |

Only the most recent message for each unique `message.headers.properties.User-Property.mq-key` value is retained in the queue. Note that the key expression takes effect for the whole queue across topics: a message with `keyA` published to `t/1` is overwritten by a later message with `keyA` published to `t/3`.

#### Example 2

Assume you set up a queue with:
- Last-Value Semantics enabled
- Topic Filter set to `t/#`
- Queue Key Expression set to `message.from`

Assume the same messages are published to EMQX as in Example 1. When a client connects and subscribes to the queue, the following messages will be delivered:
| N | Sender | Topic | User Property `mq-key` |
|---|--------|-------|------------------------|
| 2 | `client1` | `t/2` | `keyB` |
| 4 | `client2` | `t/4` | `keyB` |

Messages with the same `message.from` value overwrite each other, so only the last message from each sender is retained.

#### Example 3

Assume you set up a queue with:
- Last-Value Semantics enabled
- Topic Filter set to `t/#`
- Queue Key Expression set to `concat(message.headers.properties.User-Property.mq-key, '-', message.topic)`

Assume the following messages are published to EMQX:
| N | Sender | Topic | User Property `mq-key` |
|---|--------|-------|------------------------|
| 1 | `client1` | `t/1` | `keyA` |
| 2 | `client1` | `t/2` | `keyB` |
| 3 | `client1` | `t/1` | `keyB` |
| 4 | `client1` | `t/2` | `keyA` |

When a client connects and subscribes to the queue, all the messages will be delivered because the combination of `message.headers.properties.User-Property.mq-key` and `message.topic` is unique for each message:
| N | Sender | Topic | User Property `mq-key` | Computed Key |
|---|--------|-------|------------------------|--------------|
| 1 | `client1` | `t/1` | `keyA` | `keyA-t/1` |
| 2 | `client1` | `t/2` | `keyB` | `keyB-t/2` |
| 3 | `client1` | `t/1` | `keyB` | `keyB-t/1` |
| 4 | `client1` | `t/2` | `keyA` | `keyA-t/2` |

## Publish Directly to a Queue

Starting from EMQX 7.0, an MQTT client can publish directly to one named queue. The Message Queue feature must be active.

::: tip

With the default `mq.enable = auto` setting, Message Queue becomes active only after at least one queue exists. Direct publishing therefore cannot create the first queue. Create the first queue through the Dashboard or REST API, or explicitly enable Message Queue.

:::

| Publish topic | Behavior |
| --- | --- |
| `$queue/<name>` | Writes to an existing queue. The publish fails if the queue does not exist. |
| `$queue/<name>/<topic>` | Writes to an existing queue when `<topic>` exactly matches its configured topic filter. If the queue does not exist and auto-creation is enabled, EMQX creates it with `<topic>` as its topic filter. |

`<topic>` must be a valid MQTT Topic Name and cannot contain wildcard characters. The stored message retains the complete publish topic, including the `$queue/` prefix.

For example, publish a QoS 1 message to an existing queue named `my_queue`:

```bash
mqttx pub -h localhost -p 1883 -q 1 -t '$queue/my_queue' -m '{"msg":"Hello"}'
```

To allow EMQX to create `my_queue` with `demo/topic` as its topic filter when the queue does not exist, publish to:

```bash
mqttx pub -h localhost -p 1883 -q 1 -t '$queue/my_queue/demo/topic' -m '{"msg":"Hello"}'
```

Direct publishing bypasses normal broker routing. EMQX stores the message only in `my_queue`; regular subscribers, other queues, and streams do not receive it.

For MQTT 5 QoS 1 and QoS 2 publications, EMQX returns the following PUBACK or PUBREC reason codes:

| Reason code | Meaning |
| --- | --- |
| `0x00` Success | The message was stored successfully. |
| `0x83` Implementation specific error | The queue does not exist, queue creation failed, or message storage failed. |
| `0x90` Topic Name invalid | The queue name is invalid, the topic suffix is empty, or it does not match the existing queue's topic filter. |

QoS 0 publications do not receive an acknowledgment. MQTT 3 acknowledgments cannot carry these error reason codes; use MQTT 5 with QoS 1 or 2 when the publisher needs a definitive result.

## Automatically Create Queues via Dashboard

Message queues can be automatically created when clients subscribe or publish directly to a `$queue/`-prefixed topic. This allows queues to be provisioned dynamically without manual setup.

When auto-creation is enabled:

- Subscribing to `$queue/<name>` works only if the queue already exists.
- Subscribing to `$queue/<name>/<topic_filter>` allows EMQX to automatically create the queue using the provided `<topic_filter>` if it does not already exist.
- Publishing to `$queue/<name>/<topic>` provides the topic filter when direct publishing triggers auto-creation.

Queues may be auto-created either as regular queues or last-value semantics queues.

::: tip Note

To ensure proper queue behavior, you can enable either **Auto Create Regular Queue** or **Auto Create Last Value Semantics Queue**, but not both at the same time.

:::

### Auto Create Last Value Semantics Queues

This option is turned on by default in the **Queues** tab under **MQTT Settings**. It allows EMQX to automatically create queues that support Last-Value Semantics, where only the most recent message with a given key is retained.

1. Navigate to **Management** -> **MQTT Settings** -> **Queues** tab.

2. By default, **Enable Auto Create Queue** -> **Last Value Semantics Queue** is enabled.

   Configure the following:

   - **Queue Key Expression**: Required. Defines how to extract a unique key from each message (default: `message.from`).
   - **Dispatch Strategy**: Determines how messages are distributed to subscribers (default: `Random`).
   - **Data Retention Period**: Specifies how long messages should be retained in the queue.

3. Click **Save Changes**.

When a client subscribes to a topic such as `$queue/my_queue/test`, if `my_queue` does not already exist, EMQX automatically creates a Last-Value semantics queue named `my_queue` using `test` as its topic filter. The queue then appears in the **Queues** list.

### Auto Create Regular Queues

This option can be enabled manually if you prefer regular queues where messages are stored independently and not overwritten.

1. Go to **Management** -> **MQTT Settings** -> **Queues** tab.
2. Turn on **Enable Auto Create Queue** -> **Regular Queue**.
3. Configure the following:
   - **Dispatch Strategy**: Determines how messages are distributed to subscribers (default: `Random`).
   - **Data Retention Period**: Specifies how long messages should be retained in the queue.
4. Click **Save Changes**.

## Configure Queue Settings

This section explains how to configure global settings that apply to all message queues in EMQX. These settings control message retention, cleanup intervals, internal queue behavior, and queue auto-creation behavior. You can configure them via the Dashboard, REST API, or configuration file.

### Dashboard

You can update Message Queue settings directly from the EMQX Dashboard without restarting the broker. This is useful for making changes to system-wide behavior at runtime.

1. Go to **Management** -> **MQTT Settings** -> **Queues** tab.

   Alternatively, you can click the **Settings** button in the top-right corner of the **Queues** page.

2. In the **Queues** panel, the following configuration options are available:
   - **Enable Queues**: Enable the Message Queue feature.

     > You can disable Queues only when no queues exist. Delete all queues before turning this option off.

   - **Max Queue Count**: Sets the maximum number of queues that can be created.

   - **GC Interval**: The interval at which expired messages are cleaned up from queues. Default is `1` hour.

   - **Regular Queue Retention Period**: The maximum duration for which messages are retained in regular queues. Default is `7` days.

   - **Find Queue Retry Interval**: When a client subscribes to `$queue/<name>` and the corresponding queue is not found, this setting controls how frequently the subscriber retries to locate the queue. Default is `10` seconds.

   - **Enable Auto Create Queue**: Enables automatic creation of queues when clients subscribe or publish directly to queue topics and no matching queue exists.

   - **Auto Create Queue Type**: Specifies the type of queues to create automatically:

     - **Last Value Semantics Queue** (enabled by default): When a client subscribes to `$queue/<name>/<topic_filter>` or publishes directly to `$queue/<name>/<topic>` and no matching queue exists, EMQX automatically creates a queue with Last-Value Semantics enabled.

       For details of the settings, see [Auto Create Last Value Semantics Queues](#auto-create-last-value-semantics-queues).

     - **Regular Queue**: When enabled, EMQX automatically creates regular (non-overwriting) queues for `$queue/<name>/<topic_filter>` subscriptions or `$queue/<name>/<topic>` direct publications.

       For details of the settings, see [Auto Create Regular Queues](#auto-create-regular-queues).

3. After making changes, click **Save Changes** to apply the new settings.

### REST API

You can also configure global Message Queue settings via the REST API. These settings apply system-wide and affect how all queues are managed internally.

```bash
curl -v -u key:secret -X PUT -H "Content-Type: application/json" http://localhost:18083/api/v5/message_queues/config -d '{"find_queue_retry_interval": "10s", "gc_interval": "1h", "regular_queue_retention_period": "7d"}'
```

### Configuration File

For persistent and version-controlled configuration, you can define Message Queue settings in the EMQX configuration file (`emqx.conf`). Below is an example with key settings:

```hocon
mq {
    gc_interval = 1h
    regular_queue_retention_period = 1d
    find_queue_retry_interval = 10s
    max_queue_count = 100
    }
}
```

#### Configuration Descriptions

- **`gc_interval`**: Defines the interval at which the Message Queues will clean up expired messages.
- **`regular_queue_retention_period`**: Sets the maximum time that messages are retained in a regular queue. After this period, messages will be purged.
- **`find_queue_retry_interval`**: Determines how frequently a subscriber retries to locate a queue when subscribing to a `$queue/<name>` topic that is not yet found.
- **`max_queue_count`**: (Optional) Sets the maximum number of queues that can be created.

## Manage Queues via REST API

EMQX provides a set of REST APIs to manage the lifecycle of Message Queues, including creation, retrieval, update, and deletion.

::: tip Note

All REST API operations require appropriate authentication and permissions. For detailed request and response schemas, refer to the "Message Queue" section in [REST API](../../guides/api.md).

:::

All examples below assume basic authentication using an API key and secret.

### Create a Queue

Create a new message queue by specifying the queue name, topic filter, and queue properties such as whether to enable Last-Value Semantics:

```bash
curl -s -u key:secret -X POST -H "Content-Type: application/json" \
http://localhost:18083/api/v5/message_queues \
-d '{"name": "my_queue", "topic_filter": "t1/#", "is_lastvalue": false, "limits": {"max_shard_message_count": 10000, "max_shard_message_bytes": "200MB"}}' | jq
```

The response includes the details of the newly created queue, including its `name` and configuration.

### List All Queues

Retrieve the list of existing message queues:

```bash
curl -s -u key:secret -X GET -H "Content-Type: application/json" \
http://localhost:18083/api/v5/message_queues | jq
```

Starting from EMQX 6.3.3, the API continues to include queues that are being deleted in its response until their background cleanup finishes. Each such queue includes a `deleted_at` field that records the deletion request time as a Unix timestamp in milliseconds. Queues that are not being deleted do not include this field.

### Update a Queue

Update the properties of an existing queue, such as its dispatch strategy:

```bash
curl -s -u key:secret -X PUT -H "Content-Type: application/json" \
http://localhost:18083/api/v5/message_queues/my_queue \
-d '{"dispatch_strategy": "least_inflight", "limits": {"max_shard_message_count": 5000, "max_shard_message_bytes": "100MB"}}' | jq
```

### Delete a Queue

Send a request to delete a message queue and all messages retained in it:

```bash
curl -s -u key:secret -X DELETE \
http://localhost:18083/api/v5/message_queues/my_queue
```

Starting from EMQX 6.3.3, this operation is asynchronous. EMQX marks the queue for deletion, schedules background cleanup, and returns HTTP status code `204` without waiting for the stored data to be removed.

Until background cleanup finishes:

- EMQX stops writing published messages to the queue. The queue consumer stops and does not restart.
- The queue remains in the queue list with the `deleted_at` field. Requests to get or update the queue return HTTP status code `400`.
- You cannot create another queue with the same name.
- The queue counts toward `max_queue_count` until background cleanup finishes.

If deletion fails or a node stops before the queued cleanup runs, send the `DELETE` request again to reschedule the cleanup.

::: warning Rolling Upgrade Limitation

During a rolling upgrade, nodes that do not recognize the deletion marker may continue to route published messages to the queue and include it in API list responses until background cleanup finishes.

:::

## FAQ and Troubleshooting

### Why aren't messages being enqueued?

- Make sure the topic filter of the declared Message Queue matches the topic of the published message.
- Verify that the queue exists and is properly configured.
- Check the EMQX logs for relevant errors or warnings. Look specifically for entries with the `mq_` prefix to diagnose queue-related issues.

### What happens when queues exceed capacity?

Message Queues in EMQX now support multiple types of capacity limits. If any of these limits are reached, EMQX will remove the oldest messages during garbage collection (GC) until the queue size returns within the configured bounds.

- **Time-based limit**: All queues are still subject to the configured *retention period*. Once messages exceed the retention period, they are no longer eligible for delivery and will be automatically purged during GC.

- **Size-based limits**: You can optionally configure per-shard limits on:

  - **Max number of messages** (`max_shard_message_count`)
  - **Max total size of messages in bytes** (`max_shard_message_bytes`)

  These limits are soft and applied during GC, not in real time. Queues may temporarily exceed the configured thresholds between GC cycles.

  Note that these limits apply per shard in durable storage. For information on how to configure the number of shards, see [Number of Shards](../../guides/durability/managing-replication.md#number-of-shards). In addition, size limits do not account for the [replication factor](../../guides/durability/managing-replication.md#replication-factor); the actual physical storage used by a queue will be multiplied by the replication factor.


