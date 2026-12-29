---
description: "Write each MQTT message to emqx_data.t_mqtt_msg and verify the stored payload."
---

# Send MQTT Data to AlloyDB

Write each MQTT message to `emqx_data.t_mqtt_msg` and verify the stored payload.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

For a new deployment, follow the [Google Cloud AlloyDB quickstart](https://cloud.google.com/alloydb/docs/quickstart/create-and-connect) to provision an instance and connect from a network that can reach it. Create the database account during provisioning or later through the Google Cloud console, the `gcloud` CLI, or SQL.

Use a running AlloyDB deployment. Create the database `emqx_data` and a SQL user `emqx_user` with access to it. Use a database administrator to create the table below; the connector account needs permission to write the table. Connect a PostgreSQL-compatible SQL client to `emqx_data`.

```sql
CREATE TABLE t_mqtt_msg (
  id SERIAL primary key,
  msgid character varying(64),
  sender character varying(64),
  topic character varying(255),
  qos integer,
  retain integer,
  payload text,
  arrived timestamp without time zone
);
```

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **AlloyDB** and name the Connector `docs_alloydb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | Your AlloyDB SQL endpoint |
   | Database Name | `emqx_data` |
   | Username / Password | `emqx_user` and its password |
   | TLS | Match the service encryption and CA requirements |

   Start the connector name with a letter or number. It can contain letters, numbers, hyphens, and underscores. If you enable TLS, follow [Configure Outbound TLS](connector.md#configure-outbound-tls) to configure certificate verification. Use **Advanced Settings** to adjust connection pool size, idle timeout, and request timeout as needed.

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_alloydb_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
   *
   FROM
   "t/#"
   ```

3. Click **Add Action**, choose **AlloyDB**, and create a new Action (Sink). Name it `docs_alloydb_sink` and select the Connector created above.
4. Set **SQL Template** to the following INSERT. Leave placeholders unquoted; this connector uses a prepared statement. Do not add a trailing semicolon.

   ```sql
   INSERT INTO t_mqtt_msg(msgid, sender, topic, qos, payload, arrived) VALUES(
     ${id},
     ${clientid},
     ${topic},
     ${qos},
     ${payload},
     TO_TIMESTAMP((${timestamp} :: bigint)/1000)
   )
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-alloydb-001 -t t/1 -m '{"sample_id":"docs-alloydb-001","msg":"hello AlloyDB"}'
```

In the database client, run:

```sql
SELECT topic, payload, arrived FROM t_mqtt_msg WHERE topic = 't/1' ORDER BY arrived DESC;
```

Find the row whose payload contains `docs-alloydb-001`. Compare the payload, not the generated message ID or timestamp.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Write succeeds but query is empty | Confirm the database/table/bucket/index, query time range, read permissions, and sample marker. For indexed systems, allow the relevant index/refresh to catch up. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

If you adapt the SQL template to update or delete rows, grant the application account the corresponding privileges.

### Record Client Events

This optional variant uses a separate rule and Sink. Create its event table in the same database, then reuse the Connector:

```sql
CREATE TABLE emqx_client_events (
  id SERIAL primary key,
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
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
  TO_TIMESTAMP((${timestamp} :: bigint)/1000)
)
```

Connect and disconnect a test MQTT client after saving the event rule. Query the event table and match that client ID and the new event timestamps:

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-alloydb-001';
```

You should find the corresponding `client.connected` and `client.disconnected` events. Reusing an old client ID can return historical events as well. Current event topic names use slashes; the older underscore aliases remain supported for compatibility.
