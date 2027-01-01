---
description: "Create and manage EMQX message queues, configure retention, and troubleshoot delivery."
---

# Manage Message Queues

<a id="message-queue-user-guide"></a>

Use the Dashboard or REST API to create, inspect, update, and delete queues. Before you start, check the [storage, listener, and authorization requirements](./message-queue-concept.md).

## Configure Queue Settings

### Dashboard

Open **Management** → **MQTT Settings** → **Queues** or click **Settings** on the **Queues** page. Turn on **Enable Queues** and click **Save Changes**. Check that the queue list is available. With `mq.enable = auto`, EMQX activates the feature when queues already exist. A subscription cannot create the first queue while the feature is inactive.

The following global settings apply at runtime. The Dashboard and API reject attempts to disable the feature while queues exist. Before disabling it at startup, plan how to preserve any pending work.

<a id="configuration-descriptions"></a>

| Dashboard Field | Setting | Description |
| --- | --- | --- |
| **Enable Queues** | `mq.enable` | Use `true` to enable, `false` to disable, or `auto` (default) to activate based on existing queues. |
| **Max Queue Count** | `mq.max_queue_count` | Maximum number of queues. The default is `100`. |
| **GC Interval** | `mq.gc_interval` | Cleanup interval. The default is `1h`. |
| **Regular Queue Retention Period** | `mq.regular_queue_retention_period` | Maximum retention period for regular queues. The default is `7d`. Starting with EMQX 6.3.3, you can set a period longer than 49.71 days. |
| **Find Queue Retry Interval** | `mq.find_queue_retry_interval` | EMQX retries the lookup if the queue is missing or the supplied filter differs from the configured filter. The default interval is `10s`. During startup, the interval is capped at `1s`. |
| **Enable Auto Create Queue** | `mq.auto_create` | Both modes are off by default. Choose at most one type. |

### REST API

Use an [API key and secret](../../guides/api.md) with the required permissions. Set `EMQX_API_KEY` and `EMQX_API_SECRET` in your shell. Inspect the settings before changing them. The following example sets the retry interval to 10 seconds (HTTP 204).

```bash
base=http://127.0.0.1:18083/api/v5
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X GET "$base/queues/config"
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X PUT "$base/queues/config" \
  -H "Content-Type: application/json" -d '{"find_queue_retry_interval":"10s"}'
```

### Configuration File

Dashboard and API changes persist in the cluster configuration. Check [configuration precedence](../../guides/configuration/configuration.md) before restarting. The following startup configuration enables queues and disables automatic creation. Queue definitions and data are stored separately.

```hocon
mq {
  enable = true
  max_queue_count = 100
  gc_interval = 1h
  regular_queue_retention_period = 7d
  find_queue_retry_interval = 10s
  auto_create {
    regular = false
    lastvalue = false
  }
}
```

## Manually Create Queues via Dashboard

On the **Queues** page, click **Create Queue** if the list is empty or **Create** if queues already exist. Configure the following fields in **Create Queue**, then click **Create**. Verify the name and filter in the list before publishing.

| Dashboard Field | Setting | Description |
| --- | --- | --- |
| **Name** | `name` | Enter a unique [queue name](./message-queue-concept.md#queue-names-and-subscriptions), such as `orders`. You cannot rename a queue. |
| **Topic Filter** | `topic_filter` | Select messages to store, for example, `devices/+/command`. You cannot change the filter later. |
| **Dispatch Strategy** | `dispatch_strategy` | Select **Random** (`random`, default), **Round Robin** (`round_robin`), or **Least Inflight Subscriber** (`least_inflight`). |
| **Data Retention Period** | `data_retention_period` | The default is `7d`. A shorter global limit takes precedence for regular queues. |
| **Last Value Semantics** | `is_lastvalue` | Turn off this option to create a regular queue. The queue type is immutable. |
| **Queue Key Expression** | `key_expression` | For last-value queues, use `message.from` (default) or a custom expression. |
| **Max Shard Message Count** | `limits.max_shard_message_count` | Set a positive count per shard or leave unlimited (`infinity`, default). |
| **Max Shard Message Bytes** | `limits.max_shard_message_bytes` | Set a size per shard, such as `200MB`. The default is `infinity`. |

EMQX persists the limits in Durable Storage. Size limits can reduce write throughput. Use **Edit** or **Delete** in the **Actions** column to manage an existing queue.

## Queue Key Expression

In a last-value queue, EMQX evaluates the queue key expression for each message. A new message replaces an unconsumed message with the same key. Use the syntax of [Variform expressions](../../guides/configuration/configuration.md#variform-expressions).

The expression is evaluated against a message context that includes fields such as `from`, `topic`, `payload`, `headers.properties`, and more. For example, to use a user property as the key, you could set the expression to:

```text
message.headers.properties.User-Property.user-prop
```

If the key cannot be extracted based on the expression (e.g., the field doesn't exist), the message will be discarded and not enqueued.

### Message Context Example

The context contains the raw payload and a timestamp in milliseconds. Use unique User Property names because converting them to a map can overwrite repeated keys.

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

## Automatically Create Queues via Dashboard

Starting with EMQX 6.3.3, automatic creation is off by default for both queue types. In 6.3.2, it was on by default for last-value queues. If your clients rely on automatic creation, check `mq.auto_create` when upgrading.

When automatic creation is enabled and Message Queue is active, the subscription format determines whether EMQX can create a queue.

- Subscribing to `$queue/<name>` works only if the queue already exists.
- Subscribing to `$queue/<name>/<topic_filter>` allows EMQX to automatically create the queue using the provided `<topic_filter>` if it does not already exist.

<a id="auto-create-last-value-semantics-queues"></a>
<a id="auto-create-regular-queues"></a>

Under **Management** → **MQTT Settings** → **Queues**, turn on **Enable Auto Create Queue**. Select one **Auto Create Queue Type**, set the dispatch strategy and retention period, and click **Save Changes**.

- **Regular Queue** uses `mq.auto_create.regular = {}` and `mq.auto_create.lastvalue = false`.
- **Last Value Semantics Queue** uses `mq.auto_create.lastvalue = {}` and `mq.auto_create.regular = false`. Set **Queue Key Expression** if you need a key other than `message.from`.

To test, subscribe to `$queue/docs_auto/docs/queue/auto` over MQTT 5.0. Verify that `docs_auto` appears with filter `docs/queue/auto`. Enabling both modes through the API returns HTTP 400. Review [queue authorization](./message-queue-concept.md#security-considerations) before allowing clients to choose filters.

## Manage Queues via REST API

Use the `base` and credentials from [REST API](#rest-api). The examples use a new queue named `jobs_test`. The compatibility paths `/message_queues/queues`, `/message_queues/queues/{name}`, and `/message_queues/config` are also supported.

### Create a Queue

Create a regular queue with per-shard limits. Verify the returned name and settings.

```bash
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X POST "$base/queues" \
  -H "Content-Type: application/json" -d '{"name":"jobs_test","topic_filter":"t1/#","is_lastvalue":false,"limits":{"max_shard_message_count":10000,"max_shard_message_bytes":"200MB"}}'
```

### List All Queues

Read `data` and pass `meta.cursor` as the next `cursor` query parameter while `meta.hasnext` is true. Read the individual queue by name before editing it.

```bash
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X GET "$base/queues"
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X GET "$base/queue/jobs_test"
```

Starting from EMQX 6.3.3, the API continues to include queues that are being deleted in its response until their background cleanup finishes. Each such queue includes a `deleted_at` field that records the deletion request time as a Unix timestamp in milliseconds. Queues that are not being deleted do not include this field.

### Update a Queue

Omit `name` and `topic_filter`. Send all intended mutable settings because omitted fields can revert to defaults. Preserve the queue type. Regular queues cannot switch between limited and unlimited storage. To change an immutable setting, create a replacement and plan the cutover.

```bash
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X PUT "$base/queue/jobs_test" \
  -H "Content-Type: application/json" -d '{"is_lastvalue":false,"dispatch_strategy":"least_inflight","data_retention_period":"7d","limits":{"max_shard_message_count":5000,"max_shard_message_bytes":"100MB"}}'
```

Check the response. After a strategy change, disconnect all subscribers and wait for the consumer to stop (30 seconds of inactivity by default) before reconnecting.

### Delete a Queue

Stop test traffic and disconnect subscribers that could recreate the queue. Verify the name before deleting the queue, its stored messages, and consumption state.

```bash
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X DELETE "$base/queue/jobs_test"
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

<a id="why-aren-t-messages-being-enqueued"></a>
<a id="why-are-messages-missing"></a>

### Diagnose Queue Problems

Check the queue settings and EMQX log entries with the `mq_` prefix.

| Symptom | What to Check |
| --- | --- |
| The subscription succeeds but no messages arrive. | A successful SUBACK alone does not prove that the queue exists or contains messages. Verify the queue name, MQTT 5.0 connection, and permissions for the full queue subscription. Use a listener without a mountpoint. |
| The publisher receives an acknowledgment but the queue has no message. | Check that the queue existed and was active when the message arrived, that the topic matched the filter, and that the message has not expired, been consumed, or been replaced. |
| A last-value queue skips a message. | Look for `mq_message_db_key_expression_error`. Check that the message contains the fields required by the key expression. |
| The API rejects an update. | Omit `name` and `topic_filter`, keep the original queue type, and validate the key expression. For regular queues, keep the existing limited or unlimited storage mode. |
| The previous dispatch strategy still applies. | The existing consumer can retain the old strategy. Disconnect all subscribers and wait for the consumer to stop (30 seconds of inactivity by default) before reconnecting. |
| The API returns HTTP 503. | Check that Message Queue is enabled and Durable Storage is ready. |
| The API returns `ALREADY_EXISTS`. | Inspect the existing queue with the same name. |
| The API returns `MAX_QUEUE_COUNT_REACHED`. | Check the queue count, including queues pending deletion. |

### What Happens When Queues Exceed Capacity?

Message Queues in EMQX now support multiple types of capacity limits. If any of these limits are reached, EMQX will remove the oldest messages during garbage collection (GC) until the queue size returns within the configured bounds.

- **Time-based limit**: All queues are still subject to the configured *retention period*. Once messages exceed the retention period, they are no longer eligible for delivery and will be automatically purged during GC.

- **Size-based limits**: You can optionally configure per-shard limits on:

  - **Max number of messages** (`max_shard_message_count`)
  - **Max total size of messages in bytes** (`max_shard_message_bytes`)

  These limits are soft and applied during GC, not in real time. Queues may temporarily exceed the configured thresholds between GC cycles.

  Note that these limits apply per shard in durable storage. For information on how to configure the number of shards, see [Number of Shards](../../guides/durability/managing-replication.md#number-of-shards). In addition, size limits do not account for the [replication factor](../../guides/durability/managing-replication.md#replication-factor); the actual physical storage used by a queue will be multiplied by the replication factor.
