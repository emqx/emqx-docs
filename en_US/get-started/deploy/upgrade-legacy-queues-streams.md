# Remove Legacy Queues and Streams Before Upgrading to EMQX 7.0

This page explains how to find and remove legacy message queues and MQTT streams on EMQX 6.1 before you upgrade to EMQX 7.0.

A legacy queue or stream is one that was created before EMQX 6.1.1, when queues and streams had no name of their own. Clients can subscribe to a legacy queue only with `$q/<topic_filter>` and to a legacy stream only with `$s/<offset>/<topic_filter>`. EMQX 7.0 removes the `$q/` and `$s/` prefixes. Complete the steps on this page before you upgrade to EMQX 7.0, while your clients can still use these prefixes.

## Which Clusters Are Affected

If your cluster still contains legacy queues or streams, delete those records before upgrading to EMQX 7.0. Legacy queues can originate in EMQX 6.0.x or 6.1.0, and legacy streams in EMQX 6.1.0. On EMQX 6.1.1 or later, check for names that begin with `/` as described in [Find Legacy Queues and Streams](#find-legacy-queues-and-streams).

A cluster that started on EMQX 6.1.1 or later has no legacy queues or streams. EMQX 6.1.1 and later do not create new legacy records, even when a client subscribes with the `$q/` prefix.

## What Happens If You Upgrade Without Cleanup

When you upgrade to EMQX 7.0 with legacy queues or streams in place:

- The legacy record and its stored messages remain, and they continue to use storage.
- Clients can no longer receive messages from legacy queues or streams through these subscriptions. EMQX 7.0 treats `$q/...` and `$s/...` as ordinary MQTT topic filters.
- You cannot reach the record with the `$queue/<name>` or `$stream/<name>` forms, because a legacy name begins with `/`, and a valid name cannot begin with `/`.

## Prerequisites

- Run EMQX 6.1.1 or later. The commands on this page use the REST API introduced in EMQX 6.1.1. If you run EMQX 6.1.0, upgrade to EMQX 6.1.1 or a later 6.1 patch release first. The upgrade keeps your existing queues and streams.

The REST API commands in this guide, including the final verification, require the following.

- Create an API key with the administrator role. See [Create API Keys](../../guides/api.md#create-api-keys). The examples on this page use `key:secret` as the API key and secret key, and `localhost:18083` as the Dashboard listener address. Replace them with your own values.
- Install [jq](https://jqlang.org/). The examples use it to filter the API responses and to URL-encode names.

## Find Legacy Queues and Streams

EMQX 6.1.1 and later assign each legacy record a name derived from its topic filter: `/<topic_filter>`. For example, a legacy queue on the topic filter `sensor/+/temp` has the name `/sensor/+/temp`.

A name created through the Dashboard, the REST API, or a `$queue/` or `$stream/` subscription may contain only letters, digits, `_`, `-` and `.`. Such a name never begins with `/`. A name that begins with `/` therefore always identifies a legacy record.

List the legacy queues:

```bash
queues_response=$(curl -fsS -u key:secret "http://localhost:18083/api/v5/queues?limit=1000")
printf '%s\n' "$queues_response" \
  | jq -r '.data[] | select(.name | startswith("/")) | [.name, .topic_filter, .is_lastvalue] | @tsv'
printf '%s\n' "$queues_response" | jq '.meta'
```

List the legacy streams:

```bash
streams_response=$(curl -fsS -u key:secret "http://localhost:18083/api/v5/streams?limit=1000")
printf '%s\n' "$streams_response" \
  | jq -r '.data[] | select(.name | startswith("/")) | [.name, .topic_filter, .is_lastvalue] | @tsv'
printf '%s\n' "$streams_response" | jq '.meta'
```

Each matching legacy record appears on one line with its name, topic filter, and whether last-value semantics are enabled. For example:

```
/sensor/+/temp	sensor/+/temp	false
```

Each command also prints the response `meta` object. When no page prints a legacy record and the final page has `meta.hasnext` set to `false`, you have no legacy records of that type.

::: tip

The response field `meta.hasnext` is `true` when another page of records is available. In that case, repeat the corresponding request and add the `cursor` value from `meta` as a query parameter, for example `?limit=1000&cursor=<cursor>`. Continue until `meta.hasnext` is `false`, and check every page for legacy records.

:::

You can also see legacy records in the Dashboard. Open **Queues** or **Streams** in the left menu. A legacy record shows a name that begins with `/`.

## Decide How to Handle Stored Messages

For each legacy record, decide whether to [preserve](#preserve-stored-messages) or [discard](#discard-stored-messages) its stored messages.

### Preserve Stored Messages

A new queue or stream receives only messages published after you create it. EMQX does not copy stored messages from the legacy record.

1. When you [switch client subscriptions](#switch-client-subscriptions), keep at least one consumer on the legacy `$q/` or `$s/` subscription to process the stored messages you still need.
2. Confirm that the legacy consumers have processed the messages you need. For a stream, make sure they have processed the required messages published before the cutover. EMQX removes messages that exceed the data retention period, which defaults to 7 days.
3. [Delete the legacy record](#delete-legacy-queues-and-streams).

### Discard Stored Messages

If you can discard the stored messages, check whether any clients still use the legacy subscription and need to keep receiving messages. [Switch those clients](#switch-client-subscriptions) before deleting the record. If no clients need to switch, skip that step.

Delete the legacy record [from the Dashboard](#delete-from-the-dashboard) or [through the REST API](#delete-one-record). Deletion permanently removes all messages stored in the record.

If a client still uses the legacy subscription after deletion, the subscription succeeds without an error, but the client stops receiving messages on it. EMQX does not recreate the legacy record.

If a `$q/` subscription triggers automatic queue creation and the legacy name fails validation, EMQX logs `mq_auto_create_error` with `reason: invalid_name`. Use this log entry to help identify clients that still use the `$q/` prefix.

## Switch Client Subscriptions

If clients still rely on a legacy subscription, switch them to a named queue or stream before deleting the legacy record.

1. If the named queue or stream does not already exist, create it with the same topic filter and settings as the legacy record.

   To copy the complete configuration of the legacy record, use these REST API commands. They retrieve the configuration, change only the name, and create the named record.

   For the legacy queue `/sensor/+/temp`, create the named queue `sensor_temp`:

   ```bash
   curl -fsS -u key:secret \
     http://localhost:18083/api/v5/queue/%2Fsensor%2F%2B%2Ftemp \
     | jq '.name = "sensor_temp"' \
     | curl -fsS -u key:secret -X POST \
       -H "Content-Type: application/json" \
       http://localhost:18083/api/v5/queues \
       -d @-
   ```

   For the legacy stream `/factory/#`, create the named stream `factory`:

   ```bash
   curl -fsS -u key:secret \
     http://localhost:18083/api/v5/stream/%2Ffactory%2F%23 \
     | jq '.name = "factory"' \
     | curl -fsS -u key:secret -X POST \
       -H "Content-Type: application/json" \
       http://localhost:18083/api/v5/streams \
       -d @-
   ```

   These commands preserve settings such as the data retention period, limits, key expression, and queue dispatch strategy.

   You can also create the replacement manually in the Dashboard. See the [Message Queue User Guide](../../develop/message-queue/message-queue-task.md) or [MQTT Streams User Guide](../../develop/mqtt-stream/mqtt-stream-task.md) for the creation steps.

   After you create the named queue or stream, each new matching message goes to both the legacy record and the named one.

2. If needed, update your authorization rules to allow the new subscription topic filters.

3. For a stream, choose where consumption will switch from the legacy stream to the named stream. The MQTT 5 subscription user property `stream-offset` controls where the named stream starts replaying messages.

   - **Unix timestamp in microseconds**: Replay from the specified time. Use the timestamp that corresponds to the cutover.
   - **`earliest`**: Replay all messages still retained in the named stream.
   - **Omit the property**: The subscription defaults to `latest` and skips messages already stored in the named stream. Use this default only if consumers on the legacy stream will process all required messages published before the new subscription starts.

   If consumers on both streams process messages from the same time range, they may process some messages twice.

4. Change the subscription topic filter in the MQTT client. For example, replace `$q/sensor/+/temp` with `$queue/sensor_temp`, or replace `$s/<offset>/factory/#` with `$stream/factory` and use the replay start position chosen in step 3. See [Message Queue](../../develop/message-queue/message-queue-concept.md) and [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) for the subscription formats.
5. Confirm that the clients receive messages on the new subscriptions.

## Delete Legacy Queues and Streams

Use the Dashboard to find and delete a few legacy records individually. Use the REST API to delete larger batches.

### Delete from the Dashboard

1. Open **Queues** or **Streams** in the left menu.
2. Find the record whose name begins with `/`.
3. Click **Delete** in the **Actions** column, then click **Confirm**.

### Delete Through the REST API

#### URL-Encode the Name

A legacy name contains `/` and can contain `+` and `#`. URL-encode the name before you put it in the request path. Without encoding, EMQX returns `404 Not Found`. In addition, an unencoded `#` starts a URL fragment, which is not sent to the server.

Encode a name with jq:

```bash
jq -rn --arg name '/sensor/+/temp' '$name | @uri'
```

The command prints `%2Fsensor%2F%2B%2Ftemp`. For the stream name `/factory/#`, it prints `%2Ffactory%2F%23`.

#### Delete One Record

Delete the legacy queue `/sensor/+/temp`:

```bash
curl -fsS -u key:secret -X DELETE \
  http://localhost:18083/api/v5/queue/%2Fsensor%2F%2B%2Ftemp
```

Delete the legacy stream `/factory/#`:

```bash
curl -fsS -u key:secret -X DELETE \
  http://localhost:18083/api/v5/stream/%2Ffactory%2F%23
```

A successful request returns HTTP status `204` with no body. When the record does not exist, EMQX returns `404` with the code `NOT_FOUND`.

#### Delete All Legacy Records

::: warning Important Notice

Before running a bulk deletion command, check every record it will delete. Run the command only if you have processed all messages you need or confirmed that you can discard the remaining messages. If any records still have messages you need to process, delete only the records that are ready, one at a time.

:::

Each run deletes only the legacy records returned on the current page.

Delete legacy queues on the current page:

```bash
queues_response=$(curl -fsS -u key:secret "http://localhost:18083/api/v5/queues?limit=1000")
printf '%s\n' "$queues_response" | jq '.meta'
for name in $(printf '%s\n' "$queues_response" \
  | jq -r '.data[] | select(.name | startswith("/")) | .name | @uri'); do
  curl -fsS -u key:secret -X DELETE "http://localhost:18083/api/v5/queue/$name" -w "$name %{http_code}\n"
done
```

Delete legacy streams on the current page:

```bash
streams_response=$(curl -fsS -u key:secret "http://localhost:18083/api/v5/streams?limit=1000")
printf '%s\n' "$streams_response" | jq '.meta'
for name in $(printf '%s\n' "$streams_response" \
  | jq -r '.data[] | select(.name | startswith("/")) | .name | @uri'); do
  curl -fsS -u key:secret -X DELETE "http://localhost:18083/api/v5/stream/$name" -w "$name %{http_code}\n"
done
```

Each block prints the current page's `meta` object. If `meta.hasnext` is `true`, save its `cursor` value, repeat the block with `&cursor=<cursor>` added to the request URL, and continue until `meta.hasnext` is `false`. Each deletion output line shows an encoded name and the HTTP status. Check that every status is `204`.

### Verify

After using either deletion method, run the REST API commands in [Find Legacy Queues and Streams](#find-legacy-queues-and-streams) again and check every page. Confirm that no page returns a legacy record and that `meta.hasnext` is `false` on the last page of both the queue and stream listings. Once both conditions are met, you can continue with the upgrade to EMQX 7.0.
