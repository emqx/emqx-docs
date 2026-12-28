---
description: "Write MQTT readings to Datalayers using InfluxDB Line Protocol."
---

# Send MQTT Data to Datalayers

Write MQTT readings to Datalayers using InfluxDB Line Protocol.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

If you need a test instance, follow the [Datalayers Docker installation guide](https://docs.datalayers.cn/datalayers/latest/getting-started/docker.html). When the service is ready, open a shell in the container and sign in to the Datalayers CLI. Replace the container name if necessary and use the password for your test account.

```bash
docker exec -it datalayers bash
dlsql -u admin -p '<password>'
```

Use a Datalayers deployment with its HTTP endpoint available to EMQX. Open the Datalayers CLI and create database `mqtt`:

```sql
CREATE DATABASE mqtt;
```

This path uses **InfluxDB Line Protocol** on the HTTP port (the example uses `8361`). It does not require you to pre-create the measurement table.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Datalayers** and name the Connector `docs_datalayers`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Driver Type | `InfluxDB Line Protocol` |
   | Server Host | Your HTTP endpoint; example `127.0.0.1:8361` |
   | Database Name | `mqtt` |
   | Username / Password | Your Datalayers credentials |
   | TLS | Match your endpoint requirements |

   **Arrow Flight SQL** is experimental. Evaluate it in a test deployment. If you select this driver, **Enable Prepared Statements** (`enable_prepared`) defaults to enabled.

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_datalayers_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **Datalayers**, and create a new Action (Sink). Name it `docs_datalayers_sink` and select the Connector created above.
4. Select the Sink for the **InfluxDB Line Protocol** driver. Choose **Line Protocol** and set **Time Precision** to `millisecond`. Enter the template below.

   ```text
   devices,clientid=${clientid} temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   In this template, `devices` is the measurement (the destination table), `clientid` is a tag key, `temp`, `hum`, and `precip` are field keys, and the final `${timestamp}` is the timestamp in milliseconds. Keys and values can use constants or placeholders that refer to rule output. The `i` after `${payload.precip}` stores that value as a signed integer. Datalayers accepts InfluxDB v1 line protocol syntax. See the [InfluxDB v1 line protocol reference](https://docs.influxdata.com/influxdb/v1/write_protocols/line_protocol_reference/).

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

### Use CSV to Batch Configure Fields

CSV import is available for an **InfluxDB Line Protocol** Sink with **Data Format** set to **JSON**. Configure Measurement, Fields, Timestamp, and Tags in the JSON editor. Field keys and values can be constants or placeholders. Field values can also include Line Protocol type suffixes, such as `${payload.precip}i`.

These JSON editor settings produce the same data as the Line Protocol template above. Keep **Time Precision** set to **millisecond**.

| Section | Settings |
| --- | --- |
| **Measurement** | `devices` |
| **Fields** | `temp` = `${payload.temp}`, `hum` = `${payload.hum}`, and `precip` = `${payload.precip}i`. The `i` suffix stores precipitation as an integer. |
| **Timestamp** | `${timestamp}` |
| **Tags** | `clientid` = `${clientid}` |

1. In the **Fields** table, click **Batch Settings** and download the CSV template.
2. Fill in **Field** and **Value**. **Remarks** can hold notes and is skipped during import. A CSV file can contain up to 2048 data rows.
3. Upload the file and click **Import**. Review and edit the imported key-value pairs in the **Fields** table as needed.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-001 -t t/1 -m '{"temp":"23.5","hum":"62","precip":2}'
```

In the Datalayers CLI, run:

```sql
USE mqtt;
SELECT * FROM devices WHERE clientid = 'docs-datalayers-001';
```

Confirm `temp=23.5`, `hum=62`, and `precip=2` for the test client.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## Write Data with Arrow Flight SQL

Use the Arrow Flight SQL driver to insert fields into a table you create first. Evaluate this experimental feature in a test deployment.

### Arrow Flight TLS Requirements

Starting in EMQX 6.3.3, when TLS is enabled for Arrow Flight:

- Keep **TLS Verify** enabled. The default is `verify_peer`. Arrow Flight rejects `verify_none`.
- The default CA setting, `cacertfile = "system_default"`, uses the CA trust store selected by `node.trusted_certs`. Provide the issuing PEM CA certificate in **CA Cert** if it is missing from that trust store.
- For **Certificate Source**, select **Enter Manually**. Leave **TLS Cert** and **TLS Key** empty. Arrow Flight does not support client certificates, client keys, or managed certificate bundles.
- Keep server name indication enabled. The certificate must match the Connector host or the explicitly configured SNI name.

These settings apply to Arrow Flight. The InfluxDB Line Protocol driver's TLS behavior is unchanged.

### Add an Arrow Flight SQL Sink

Reuse the `mqtt` database and create a separate rule and Sink for Arrow Flight SQL.

1. Run the following SQL in the Datalayers CLI. This example sets a retention period of 14 days.

   ```sql
   CREATE TABLE IF NOT EXISTS `t_mqtt_msg` (
       time TIMESTAMP(3) NOT NULL,
       msgid STRING NOT NULL,
       sender STRING NOT NULL,
       topic STRING NOT NULL,
       qos INT8 NOT NULL,
       payload STRING,
       arrived TIMESTAMP(3) NOT NULL,
       timestamp key(time)
   ) PARTITION BY HASH (msgid, sender) PARTITIONS 1
   ENGINE = TimeSeries WITH (ttl = '14d');
   ```

2. Create another Datalayers Connector with the **Arrow Flight** driver, its gRPC endpoint (port `8360` in this example), and database `mqtt`. Keep **Enable Prepared Statements** enabled. For TLS, follow the [Arrow Flight TLS requirements](#arrow-flight-tls-requirements).
3. Create a separate rule using `SELECT * FROM "docs/datalayers/arrow"`. This topic is outside the Line Protocol rule’s `t/#` filter.
4. Add a Datalayers Action and select the Arrow Flight Connector. Set the SQL template as follows. Leave placeholders unquoted and omit the trailing semicolon. Each placeholder must refer to a field selected by the rule.

   ```sql
   insert into t_mqtt_msg(time, msgid, sender, topic, qos, payload, arrived) values (${timestamp}, ${id}, ${clientid}, ${topic}, ${qos}, ${payload}, ${timestamp})
   ```

5. Save the rule. If you are using a new terminal, set `MQTT_HOST` as in [Publish and Verify](#publish-and-verify), and add any authentication and TLS options required by your listener. Publish a test message.

   ```bash
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-arrow-001 \
     -t docs/datalayers/arrow -m 'docs-datalayers-arrow-001'
   ```

6. Query the row in the Datalayers CLI.

   ```sql
   USE mqtt;
   SELECT sender, topic, payload FROM t_mqtt_msg
   WHERE sender = 'docs-datalayers-arrow-001'
     AND payload = 'docs-datalayers-arrow-001';
   ```

   Confirm that a new row contains `docs-datalayers-arrow-001` in both `sender` and `payload`, and `docs/datalayers/arrow` in `topic`. If the query returns no rows, wait briefly and retry. Use a new client ID and payload when repeating the test, and update both query filters.

To write to a different database, qualify the table in the SQL template. The Connector still checks that its configured database exists.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Match Line Protocol driver and HTTP port; Arrow Flight SQL uses a different endpoint and template. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Advanced Settings and Delivery Behavior

The following are common Datalayers Sink settings in EMQX 6.3. In a configuration file, they are under `resource_opts`.

| Setting | Configuration key | 6.3 default | What it controls |
| --- | --- | --- | --- |
| Buffer Pool Size | `worker_pool_size` | `16` | Number of buffer workers processing write requests. |
| Request TTL | `request_ttl` | `45s` | Maximum time from entering the buffer to receiving a response. |
| Health Check Interval | `health_check_interval` | `15s` | Time between health checks. |
| Max Buffer Queue Size | `max_buffer_bytes` | `256MB` | Maximum buffered data per worker. |
| Batch Size | `batch_size` | `100` | Maximum records per write. Set it to `1` to send records individually. |
| Query Mode | `query_mode` | `async` | Select synchronous or asynchronous requests. In async mode, MQTT acknowledgement can precede the database write. |
| Inflight Window | `inflight_window` | `100` | Maximum requests that can be awaiting a response in async mode. |

For tuning, see [Batching](delivery.md#batching), [Buffers and Expiry](delivery.md#buffers-and-expiry), and [Synchronous and Asynchronous Requests](delivery.md#synchronous-and-asynchronous-requests).

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.
