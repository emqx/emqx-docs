---
description: "Cache the latest MQTT message for each client in Redis and verify sequential updates from an EMQX Sink."
---

# Cache MQTT Messages in Redis

Cache the most recent MQTT message from each client in Redis. Publish two different values from the same client and confirm the second replaces the first.

**Tested environment:** EMQX Enterprise 6.3.1, Redis 7.4.2, and MQTTX CLI 1.13.0 on a macOS ARM64 Docker host. The Connector, Sink, and rule were created in Dashboard. Both messages were read from the same Redis key in sequence, confirming that the second payload and timestamp replaced the first.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and EMQX Dashboard access. This tutorial uses EMQX Enterprise 6.3.1 and Redis 7.4.2 in a disposable local test environment. Redis runs without authentication inside the test network and has no published host port. For an existing deployment, use an address reachable **from every EMQX node**, the configured credentials, and TLS as appropriate.

If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment and continue to [Prepare the Destination](#1-prepare-the-destination) below. You can also continue from [MySQL](data-bridge-mysql.md) using the same environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration.

Use [Dashboard](http://127.0.0.1:18083) for this test environment. The separate EMQX node accepts MQTT clients without credentials and does not inherit authentication or authorization settings from Quick Start. Keep it local; review the [security guide](../../guides/security-guide.md) before exposing a deployment to other computers.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Run on your computer:

```bash
docker run -d --name docs-di-redis --network emqx-integration-network --network-alias redis redis:7.4.2
docker exec docs-di-redis redis-cli PING
```

Wait for `PONG`. No table creation is needed: `HSET` creates the hash on the first write. This task uses **single** mode and database `0`.

For a Redis deployment that requires authentication, the Connector must be allowed to run `HSET`; your verification client needs `HGETALL`. For password-only Redis configured with `requirepass`, use the configured/default user. Do not supply an `admin` username unless you created that ACL user.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In Dashboard, open **Integration -> Connectors**. On an empty list, select the **Redis** card. If Connectors already exist, select **Create -> Redis -> Next**. Enter:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_redis` |
   | Redis Mode | **Single** |
   | Server Host | `redis:6379` |
   | Username / Password | Leave both empty for this isolated local test environment |
   | Database Name | `0` |
   | Enable TLS | Off for this isolated local test environment |

2. Select **Test Connectivity** and confirm it succeeds, then select **Create**. In the **Created Successfully** dialog, select **Back to Connector List**. Confirm `docs_redis` is connected before continuing.

`127.0.0.1` inside the EMQX container refers to that container, not Redis. Use the network alias `redis` in this test environment.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `docs_redis_send` and replace the SQL with:

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/redis"
   ```

2. Select **Add Action**. Set **Type of Action** to **Redis** and leave **Action** at **Create Action**. Set **Name** to `docs_redis_sink` and select `docs_redis` in **Connectors**. Set **Redis Command Template** to:

   ```text
   HSET emqx_messages:${clientid} payload ${payload} timestamp ${timestamp}
   ```

   The key includes the client ID. Each message from the same client updates that key's `payload` and `timestamp` fields.

3. Select **Create** in the Action form. Confirm `docs_redis_sink` appears in **Action Outputs**, then select **Save** on the main rule page. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run on your computer:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-001","temperature":21.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

Confirm `payload` contains `redis-001` and temperature `21.5`, and `timestamp` contains a recent Unix timestamp in milliseconds. With the default asynchronous query mode, the write may not be visible immediately. Wait a few seconds and repeat the read if needed.

After confirming the first value, publish a second event **with the same client ID**, then read the same key:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-002","temperature":22.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

The `payload` must now contain `redis-002` and `22.5`; the timestamp must be updated. The previous `redis-001` value is replaced. This template is a last-value cache, not a message history.

Use new event IDs when repeating the test so a previous value cannot be mistaken for a new write. In Dashboard, inspect `docs_redis_send` and its Sink statistics if a write fails. A connected Connector or an increased matched count is an intermediate check; the changed Redis value confirms the result.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Redis readiness, `redis:6379`, shared Docker network, mode, credentials, and TLS settings. |
| Rule does not match | Exact topic `docs/redis`, rule enabled state, and the EMQX instance receiving the publication. |
| Rule matches but the write fails | Sink error details, selected fields, command arguments, and Redis account permissions. A key of another data type causes a `WRONGTYPE` error; use a dedicated hash key. |
| Read is empty or still shows the first event | Read database `0` and key `emqx_messages:docs-redis-pub` on this Redis instance. Keep the same publishing client ID and allow for asynchronous delivery or batching delay. |

## Clean Up

Delete rule `docs_redis_send`, then Sink `docs_redis_sink`, then Connector `docs_redis` in Dashboard. Check linked resources before removing a Connector used by another integration.

If keeping this Redis container, remove only the tutorial key after stopping the rule:

```bash
docker exec docs-di-redis redis-cli -n 0 DEL emqx_messages:docs-redis-pub
```

If finished with the disposable Redis container, remove it and its data instead:

```bash
docker stop docs-di-redis
docker rm -v docs-di-redis
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with [MQTT bridging](data-bridge-mqtt.md) or another integration. When all integration tutorials are finished, follow the [shared test environment cleanup in the HTTP tutorial](data-bridge-webhook.md#clean-up). Skip HTTP-specific resources you did not create.

## Options and Behavior

The key is based on client ID; every message from that client updates the same hash. Choose a different data model if you need history. This template does not set an expiration time; add an explicit expiration policy if your application requires one.

To count dropped messages per topic, create a separate rule with `SELECT topic FROM "$events/message/dropped"`. Reuse the Redis Connector in a new Sink, and set the **Redis Command Template** to `HINCRBY emqx_message_dropped_count ${topic} 1`. The command increments the hash field for that topic when a matching event reaches Redis. These counts track broker drop events. To inspect a counter, run `HGET emqx_message_dropped_count <topic>`.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). A successful cache update does not establish a delivery guarantee for failures or restarts.


## Next Steps

- [Forward messages to another MQTT broker](data-bridge-mqtt.md), then [receive messages from it](data-bridge-mqtt-receive.md).
- [Store message history in MySQL](data-bridge-mysql.md).
- [Transform or filter rule output](rule-get-started.md).
- [Choose another integration](data-bridges.md).
