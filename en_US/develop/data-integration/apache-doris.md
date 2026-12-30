---
description: "Write MQTT messages to the mqtt.emqx_messages table."
---

# Send MQTT Data to Apache Doris

Write MQTT messages to the `mqtt.emqx_messages` table.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

For a local test deployment, follow the [Apache Doris Docker Compose quick start](https://doris.apache.org/docs/dev/getting-started/quick-start/#quick-deployment-with-docker). Connect to the Frontend with a [MySQL client](https://doris.apache.org/docs/dev/getting-started/quick-start/#run-your-first-query) to issue the SQL below.

Use an Apache Doris deployment with an accessible MySQL-compatible endpoint. Connect a MySQL client to its Frontend with credentials that can create the test database and table. For production, use a separate account with the table permissions needed by the connector.

```sql
CREATE DATABASE mqtt;
USE mqtt;
CREATE TABLE emqx_messages (
  clientid VARCHAR(255),
  topic STRING,
  payload STRING,
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
```

The replication setting above is for a single-replica test table. Choose a replication policy suitable for your production cluster.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Doris** and name the Connector `docs_apache_doris`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | Doris Frontend MySQL endpoint; example `127.0.0.1:9030` |
   | Database Name | `mqtt` |
   | Username / Password | The Doris account provisioned for this table |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_apache_doris_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **Apache Doris**, and create a new Action (Sink). Name it `docs_apache_doris_sink` and select the Connector created above.
4. Set **SQL Template** to the INSERT below. Set **Batch Size** to `1` for this first test. Configure **Undefined Vars as Null** intentionally; it changes how missing values are stored.

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES(
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

### SQL Template Compatibility

Starting from EMQX 6.3.1, when batch mode is enabled, EMQX parses the SQL template when creating the Sink, escapes text and binary placeholder values with Doris-compatible syntax, and rejects unsupported templates. The template must be a single Apache Doris `INSERT INTO ... VALUES` statement with one configured row. Placeholders are supported as complete values and inside ordinary or raw string literals. SQL comments, dynamic identifiers, multiple configured rows, `INSERT SELECT`, row aliases, and `ON DUPLICATE KEY UPDATE` are not supported.

This validation can reject templates that earlier versions accepted. Revise any incompatible templates before upgrading.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-apache-doris-001 -t t/1 -m '{"sample_id":"docs-apache-doris-001","msg":"hello Apache Doris"}'
```

In the MySQL client connected to Doris, run:

```sql
SELECT clientid, topic, payload FROM mqtt.emqx_messages WHERE clientid = 'docs-apache-doris-001';
```

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Confirm you selected the Doris Connector, database `mqtt`, and an INSERT template supported by your EMQX version. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

### Record Client Events

This optional variant uses a separate rule and Sink. Create its event table in the same database, then reuse the Connector:

```sql
CREATE TABLE emqx_client_events (
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
```

Use this rule SQL:

```sql
SELECT
  *
FROM
  "$events/client/connected", "$events/client/disconnected"
```

Use this Sink SQL template:

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  FROM_UNIXTIME(${timestamp}/1000)
)
```

Connect and disconnect a test MQTT client after saving the event rule. Query the event table and match that client ID and the new event timestamps:

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-apache-doris-001';
```

You should find the corresponding `client.connected` and `client.disconnected` events. Reusing an old client ID can return historical events as well. Current event topic names use slashes; the older underscore aliases remain supported for compatibility.

### Tune the Connector and Sink

Use **Advanced Settings** on the Connector to adjust the connection pool size, startup timeout, and health check interval. Connection pool size is per EMQX node. See [Size a Connection Pool](connector.md#size-a-connection-pool).

On the Sink, adjust the buffer pool size, per-worker queue capacity, request TTL, batch size, query mode, and inflight window. A batch size of `1` sends records individually. Check SQL template compatibility on this page before enabling batching. In asynchronous mode, check the destination table after publishing to confirm delivery.
