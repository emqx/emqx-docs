---
description: "Write MQTT readings into an InfluxDB v2 bucket. Publish two identifiable readings, then query their values and timestamps to confirm delivery."
---

# Send MQTT Data to InfluxDB

Write MQTT readings into an InfluxDB v2 bucket. Publish two identifiable readings, then query their values and timestamps to confirm delivery.

**Tested environment:** EMQX Enterprise 6.3.1, InfluxDB OSS 2.7.12, and MQTTX CLI 1.13.0 on a macOS ARM64 Docker host. The Connector, Sink, and rule were created in Dashboard. Two readings reached the bucket with matching event IDs, field values, types, and millisecond timestamps.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and EMQX Dashboard access. This tutorial uses InfluxDB OSS 2.7.12 and EMQX Enterprise 6.3.1 in a disposable local test environment.

If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration. You can also continue from [MongoDB](data-bridge-mongodb.md) using the same environment.

The database below has no published host port. EMQX reaches it through the shared Docker network. For an existing deployment, use an endpoint reachable from every EMQX node, a bucket-scoped token, and the required TLS settings.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Run on your computer to create the local InfluxDB v2 instance:

```bash
docker run -d --name docs-di-influxdb --network emqx-integration-network --network-alias influxdb -e DOCKER_INFLUXDB_INIT_MODE=setup -e DOCKER_INFLUXDB_INIT_USERNAME=emqx -e DOCKER_INFLUXDB_INIT_PASSWORD=emqx-local-demo -e DOCKER_INFLUXDB_INIT_ADMIN_TOKEN=emqx-influx-local-demo-admin-token -e DOCKER_INFLUXDB_INIT_ORG=emqx -e DOCKER_INFLUXDB_INIT_BUCKET=emqx_data influxdb:2.7.12
docker exec docs-di-influxdb influx bucket list --org emqx --name emqx_data --token emqx-influx-local-demo-admin-token
```

Initialization can take a few seconds. Repeat the second command until it lists the `emqx_data` bucket, then copy its **ID**. The password and administrator token above are public examples for this isolated test environment.

Create a separate token limited to reading and writing this bucket. Replace both occurrences of `BUCKET_ID` with the copied ID:

```bash
docker exec docs-di-influxdb influx auth create --org emqx --read-bucket BUCKET_ID --write-bucket BUCKET_ID --description docs-emqx-influxdb --token emqx-influx-local-demo-admin-token
```

Copy the returned **Token** for the Connector and verification query. Do not use the administrator token in the Connector. On your computer, set a variable for the query commands below:

```bash
INFLUX_DEMO_TOKEN='paste-the-bucket-token-here'
```

For production, give the Connector a write-only token and use a separate read token for queries. See [InfluxDB token permissions](https://docs.influxdata.com/influxdb/v2/reference/cli/influx/auth/create/).

<a id="2-create-the-connector"></a>

## Create the Connector

1. Open **Integration -> Connectors**. On an empty list, select the **InfluxDB** card. If Connectors already exist, select **Create -> InfluxDB -> Next**. Configure:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_influxdb` |
   | Server Host | `influxdb:8086` |
   | Version of InfluxDB | `v2` |
   | Token | The bucket-scoped token created above |
   | Organization | `emqx` |
   | Bucket | `emqx_data` |
   | Enable TLS | Off for this test environment |

2. Select **Test Connectivity**, then **Create**. In the **Created Successfully** dialog, select **Back to Connector List** and confirm `docs_influxdb` is connected. The destination query later confirms that the token can write to the intended bucket.

Do not use `127.0.0.1:8086` here: in the EMQX container, it refers to EMQX's own network namespace. The hostname `influxdb` resolves to the destination container on `emqx-integration-network`.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `docs_influxdb_send` and replace the SQL with:

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/influxdb"
   ```

2. Select **Add Action**. Set **Type of Action** to **InfluxDB**, leave **Action** at **Create Action**, and configure:

   | Setting | Value |
   | --- | --- |
   | Name | `docs_influxdb_sink` |
   | Connectors | `docs_influxdb` |
   | Data Format | **Line Protocol** |
   | Time Precision | **millisecond** |

   Replace **Write Syntax** with this line protocol template:

   ```text
   mqtt_readings,clientid=${clientid} event_id="${payload.event_id}",temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   `event_id` is a string field; `temp` and `hum` are floating-point fields. The `i` suffix makes `precip` a signed integer. `${timestamp}` is the MQTT message timestamp in milliseconds. Keep the same field types in subsequent readings.

   Under **Advanced Settings**, set **Batch Size** to `1` for this first test and leave other settings unchanged. Select **Create** in the Action form, confirm `docs_influxdb_sink` appears in **Action Outputs**, then select **Save** on the main rule page. Creating the Sink alone does not save the rule.

<a id="4-publish-and-verify"></a>

## Publish and Verify

1. Run on your computer:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-001","temp":27.5,"hum":41.8,"precip":2}'
   docker exec docs-di-influxdb influx query --org emqx --token "$INFLUX_DEMO_TOKEN" 'from(bucket: "emqx_data") |> range(start: -1h) |> filter(fn: (r) => r._measurement == "mqtt_readings" and r.clientid == "docs-influxdb-pub") |> pivot(rowKey: ["_time"], columnKey: ["_field"], valueColumn: "_value") |> filter(fn: (r) => r.event_id == "influx-001" or r.event_id == "influx-002") |> keep(columns: ["_time", "clientid", "event_id", "temp", "hum", "precip"])'
   ```

   The result must contain `influx-001`, `temp=27.5`, `hum=41.8`, `precip=2`, and a recent `_time`. Writes are asynchronous by default; if the result is empty, wait a few seconds and repeat the query.

2. Publish a second reading:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-002","temp":28.5,"hum":42.8,"precip":3}'
   ```

   Repeat the query. Confirm both event IDs with their respective values and timestamps. To inspect the returned field types, add `--raw` to the query command: its annotated CSV identifies `temp` and `hum` as `double`, and `precip` as `long`.

   Use new event IDs when repeating this test. InfluxDB identifies a point by measurement, tag set, and timestamp; `event_id` is a field here and does not make an otherwise identical point unique. See [duplicate-point behavior](https://docs.influxdata.com/influxdb/v2/reference/syntax/line-protocol/#duplicate-points).

   In Dashboard, inspect `docs_influxdb_send` and its Sink statistics if delivery fails. A connected Connector or an increased matched count is an intermediate check; the matching bucket results confirm this flow.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Destination readiness, `influxdb:8086`, the shared Docker network, version selection, and TLS settings. |
| Rule does not match | Exact topic `docs/influxdb`, rule enabled state, and the EMQX instance receiving the publication. |
| Rule matches but the write fails | Token write permission on `emqx_data`, organization/bucket names, JSON payload fields, line protocol types, and Sink error details. |
| Query is empty | Query the same organization and bucket, use the current event ID and a time range covering the test, and allow for asynchronous delivery. |
| Timestamp is wrong or a field type conflicts | Keep **millisecond** precision and `${timestamp}` together. Use numeric JSON values and keep the `i` suffix on `precip`. |

## Clean Up

Delete this tutorial's rule, then Sink `docs_influxdb_sink`, then Connector `docs_influxdb` in Dashboard. Check linked resources before removing a Connector used by another integration.

The following commands remove the test database, its tokens, and its data. Run them only for the container created above:

```bash
docker stop docs-di-influxdb
docker rm -v docs-di-influxdb
unset INFLUX_DEMO_TOKEN
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with [ClickHouse](data-bridge-clickhouse.md). When all integration tutorials are finished, follow the [shared test environment cleanup in the HTTP tutorial](data-bridge-webhook.md#clean-up). Skip HTTP-specific resources you did not create.

## Options and Behavior

### Connector Settings by InfluxDB Version

The example uses v2. Select the version that matches your deployment and configure the corresponding fields.

| Version | Destination | Authentication |
| --- | --- | --- |
| v1 | **Database Name** | Optional **Username** and **Password** |
| v2 | **Organization** and **Bucket** | **Token** with write access to the bucket |
| v3 | **Database Name** | **Token** with write access to the database |

For InfluxDB Cloud endpoints that use HTTPS on port 443, specify the port in **Server Host** and enable TLS.

### Import Sink Fields from CSV

In the JSON editor, use **Batch Setting** in the **Fields** table to import field mappings.

1. Download the CSV template from **Import Batch Setting**.
2. Fill in the `Field` and `Value` columns. Both accept constants or placeholders such as `${payload.temp}`. To write a signed integer, use a value such as `${payload.precip}i`. Use `u` for unsigned integers. Each CSV file can contain up to 2048 data rows. The optional `Remarks` column is for notes and is skipped on import.
3. Upload the completed file and click **Import**. Review and adjust the imported mappings in the **Fields** table.

### Delivery Behavior

In the Sink’s **Advanced Settings**, use **Batch Size** and **Batch Time** to control when EMQX sends buffered records. In 6.3.3, the defaults are `100` records and `100ms`. Set **Batch Size** to `1` to send records individually. The default **Request TTL** is `45s`. In asynchronous mode, **Inflight Window** limits requests awaiting a response and defaults to `100`.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). A successful sample write does not establish a delivery guarantee for failures or restarts.

## Next Steps

- [Store MQTT payloads in ClickHouse](data-bridge-clickhouse.md), reusing the shared test environment.
- [Store MQTT documents in MongoDB](data-bridge-mongodb.md).
- [Transform or filter rule output](rule-get-started.md).
- [Choose another integration](data-bridges.md).
