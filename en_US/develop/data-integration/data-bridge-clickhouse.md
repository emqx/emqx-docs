---
description: "Write MQTT payloads to a ClickHouse MergeTree table. Publish two identifiable messages, then query their contents and arrival times to confirm delivery."
---

# Send MQTT Data to ClickHouse

Write MQTT payloads to a ClickHouse MergeTree table. Publish two identifiable messages, then query their contents and arrival times to confirm delivery.

**Tested environment:** EMQX Enterprise 6.3.1, ClickHouse 25.3.6.56, and MQTTX CLI 1.13.0 on a macOS ARM64 Docker host. The Connector, Sink, and rule were created in Dashboard. Two payloads reached the table with matching event IDs and millisecond timestamps; an apostrophe and backslash were preserved.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and EMQX Dashboard access. This tutorial uses ClickHouse 25.3.6.56 and EMQX Enterprise 6.3.1 in a disposable local test environment.

If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration. You can also continue from [InfluxDB](data-bridge-influxdb.md) using the same environment.

The database below has no published host port. EMQX reaches its HTTP interface through the shared Docker network. For production, use a stable address that resolves from every EMQX node, a database account with the required permissions, and HTTPS where appropriate.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Run on your computer:

```bash
docker run -d --name docs-di-clickhouse --network emqx-integration-network --network-alias clickhouse --ulimit nofile=262144:262144 -e CLICKHOUSE_DB=mqtt_data -e CLICKHOUSE_USER=setup -e CLICKHOUSE_PASSWORD=emqx-root-local-demo -e CLICKHOUSE_DEFAULT_ACCESS_MANAGEMENT=1 clickhouse/clickhouse-server:25.3.6.56
docker exec docs-di-clickhouse clickhouse-client --user setup --password emqx-root-local-demo --query 'SELECT version()'
```

Wait until the second command returns the server version. The passwords in this tutorial are public examples for this isolated test environment.

Use the setup account to create the table and an application account. Run this complete block on your computer:

```bash
docker exec -i docs-di-clickhouse clickhouse-client --user setup --password emqx-root-local-demo --multiquery <<'SQL'
CREATE TABLE mqtt_data.messages (
  data String,
  arrived DateTime64(3, 'UTC')
) ENGINE = MergeTree() ORDER BY arrived;
CREATE USER emqx IDENTIFIED WITH sha256_password BY 'emqx-local-demo';
GRANT INSERT, SELECT ON mqtt_data.messages TO emqx;
SQL
```

`DateTime64(3, 'UTC')` preserves millisecond timestamps. The Connector and verification queries use `emqx`, whose permissions are limited to inserting and selecting rows in this table. Do not rerun the creation block against an existing table or user; continue with those test resources instead.

Get the container's address on the shared Docker network:

```bash
docker inspect --format '{{(index .NetworkSettings.Networks "emqx-integration-network").IPAddress}}' docs-di-clickhouse
```

Copy the returned IPv4 address for the next step. This local test environment uses the address directly because hostname lookup in the Connector's HTTP client timed out on the tested Docker host. If you recreate the ClickHouse container, run this command again and update the Connector URL with its new address.

<a id="2-create-the-connector"></a>

## Create the Connector

1. Open **Integration -> Connectors**. On an empty list, select the **ClickHouse** card. If Connectors already exist, select **Create -> ClickHouse -> Next**. Configure:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_clickhouse` |
   | Server URL | `http://CLICKHOUSE_IP:8123` — replace `CLICKHOUSE_IP` with the address above |
   | Database Name | `mqtt_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |

2. Select **Test Connectivity**, then **Create**. In the **Created Successfully** dialog, select **Back to Connector List** and confirm `docs_clickhouse` is connected before continuing.

The Connector uses ClickHouse's HTTP port `8123`, not its native client port `9000`. `localhost` or `127.0.0.1` in this URL would refer to the EMQX container, not ClickHouse.

For HTTPS connections to ClickHouse, **Enable TLS** lets you configure outbound TLS starting in EMQX 6.3.3. Server certificate verification is enabled by default. Supply the issuing CA if your endpoint uses a private CA. See [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access).

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `docs_clickhouse_send` and replace the SQL with:

   ```sql
   SELECT payload AS data, timestamp
   FROM "docs/clickhouse"
   ```

2. Select **Add Action**. Set **Type of Action** to **ClickHouse**, leave **Action** at **Create Action**, and name the Sink `docs_clickhouse_sink`. Select `docs_clickhouse` in **Connectors** and replace **SQL Template** with:

   ```sql
   INSERT INTO messages(data, arrived) VALUES ('${data}', fromUnixTimestamp64Milli(toInt64(${timestamp})))
   ```

   The rule selects the MQTT payload as `data` and the message timestamp in milliseconds. The ClickHouse conversion preserves those milliseconds in `arrived`; inserting the raw integer into a seconds-based timestamp field would use the wrong unit. EMQX 6.3.1 escapes `${data}` for its SQL string context, so keep the template's single quotes and pass the original payload without manually SQL-escaping it.

   Under **Advanced Settings**, set **Batch Size** to `1` for this first test and leave other settings unchanged. Select **Create** in the Action form, confirm `docs_clickhouse_sink` appears in **Action Outputs**, then select **Save** on the main rule page. Creating the Sink alone does not save the rule.

<a id="4-publish-and-verify"></a>

## Publish and Verify

1. Run on your computer:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-clickhouse-pub -t docs/clickhouse -m '{"event_id":"clickhouse-001","temperature":21.5}'
   docker exec docs-di-clickhouse clickhouse-client --user emqx --password emqx-local-demo --query "SELECT data, arrived FROM mqtt_data.messages WHERE JSONExtractString(data, 'event_id') IN ('clickhouse-001', 'clickhouse-002') ORDER BY arrived FORMAT JSONEachRow"
   ```

   The result must contain `clickhouse-001`, temperature `21.5`, and a recent UTC `arrived` timestamp with millisecond precision. Writes are asynchronous by default; if the result is empty, wait a few seconds and repeat the query.

2. Publish a second payload containing an apostrophe and a JSON-escaped backslash. The quoted block below keeps these characters intact in your shell:

   ```bash
   CLICKHOUSE_TEST_PAYLOAD=$(cat <<'JSON'
   {"event_id":"clickhouse-002","temperature":22.5,"note":"O'Brien","path":"C:\\lab"}
   JSON
   )
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-clickhouse-pub -t docs/clickhouse -m "$CLICKHOUSE_TEST_PAYLOAD"
   unset CLICKHOUSE_TEST_PAYLOAD
   ```

   Repeat the query and confirm both event IDs. To inspect the second payload's decoded values, run:

   ```bash
   docker exec docs-di-clickhouse clickhouse-client --user emqx --password emqx-local-demo --query "SELECT JSONExtractString(data, 'event_id') AS event_id, JSONExtractFloat(data, 'temperature') AS temperature, JSONExtractString(data, 'note') AS note, JSONExtractString(data, 'path') AS path, arrived FROM mqtt_data.messages WHERE JSONExtractString(data, 'event_id') = 'clickhouse-002' FORMAT Vertical"
   ```

   Expect `event_id: clickhouse-002`, `temperature: 22.5`, `note: O'Brien`, and `path: C:\lab`. The timestamp must cover the new publication. Use new event IDs when repeating the test so an older row cannot be mistaken for a new write. This MergeTree example does not implement event-ID deduplication.

   In Dashboard, inspect `docs_clickhouse_send` and its Sink statistics if delivery fails. A connected Connector or an increased matched count is an intermediate check; the matching database rows confirm this flow.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Destination readiness, the current container address on `emqx-integration-network`, port `8123`, credentials, and HTTP/HTTPS settings. |
| A hostname times out but the database is reachable | Compare the Connector with the destination's current IP on the same network. If the IP works, investigate name resolution from EMQX before changing timeouts or choosing a stable production hostname. |
| Rule does not match | Exact topic `docs/clickhouse`, rule enabled state, and the EMQX instance receiving the publication. |
| Rule matches but the write fails | Table and column names, `INSERT` permission, the selected fields used by the template, and Sink error details. |
| Query is empty | Query `mqtt_data.messages` on the same ClickHouse instance. Match the current event ID and allow for asynchronous delivery. |
| Arrival time is wrong | Keep the millisecond conversion in the Sink template and `DateTime64(3, 'UTC')` in the table definition. |
| A quoted payload fails or changes | Use the template above without adding your own SQL escaping. Inspect the stored `data` and Sink errors; JSON escaping and SQL escaping are different layers. |

## Clean Up

Delete this tutorial's rule, then Sink `docs_clickhouse_sink`, then Connector `docs_clickhouse` in Dashboard. Check linked resources before removing a Connector used by another integration.

The following commands remove the test database, its accounts, and its data. Run them only for the container created above:

```bash
docker stop docs-di-clickhouse
docker rm -v docs-di-clickhouse
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with another integration. When all integration tutorials are finished, follow the [shared test environment cleanup in the HTTP tutorial](data-bridge-webhook.md#clean-up). Skip HTTP-specific resources you did not create.

## Options and Behavior

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). A successful sample write does not establish a delivery guarantee for failures or restarts.

### SQL Template Compatibility

Starting from EMQX 6.3.1, EMQX parses the SQL template when creating the Sink, escapes placeholder values based on their SQL context, and rejects unsupported syntax. The template must be a single ClickHouse `INSERT` statement using `VALUES`, `FORMAT Values`, or `FORMAT JSONCompactEachRow`. Placeholders are supported in value positions and inside string literals. SQL comments, additional statements, and placeholders in identifiers are not supported.

This validation can reject templates that earlier versions accepted. Revise any incompatible templates before upgrading. As of EMQX 6.3.1, the legacy **Batch Value Separator** setting is retained for compatibility. The SQL format determines the separator.

### Handle Undefined Variables

**Undefined Vars as Null** (`undefined_vars_as_null`) controls how the SQL template handles missing rule-output fields. In an unquoted value position, enabling it renders SQL `NULL`, and disabling it renders the string `undefined`. In JSON format, the corresponding values are JSON `null` and the string `"undefined"`. Inside a SQL string literal, the rendered text remains part of that string. To write SQL `NULL`, use an unquoted placeholder and check that the destination column is nullable.

### Tune the Connector and Sink

In the Connector’s **Advanced Settings**, adjust the per-node [connection pool size](connector.md#size-a-connection-pool), ClickHouse connection timeout, start timeout, and health check interval. The connection timeout limits the time allowed to establish a connection. The Sink’s request TTL controls how long a buffered request remains valid.

In the Sink’s **Advanced Settings**, adjust the buffer pool size, per-worker buffer capacity, request TTL, batch size, query mode, and inflight window. Set the batch size to `1` to send records individually. Verify writes before tuning [batching](delivery.md#batching) and [buffers and expiry](delivery.md#buffers-and-expiry) for your workload.

## Next Steps

- [Choose another integration](data-bridges.md).
- [Store MQTT documents in MongoDB](data-bridge-mongodb.md) or [time-series readings in InfluxDB](data-bridge-influxdb.md).
- [Transform or filter rule output](rule-get-started.md).
