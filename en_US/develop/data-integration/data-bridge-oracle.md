---
description: "Insert MQTT messages into an Oracle Database table."
---

# Send MQTT Data to Oracle Database

Insert MQTT messages into an Oracle Database table.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use an Oracle Database service, its listener endpoint, database/service name or SID, and an account with permission to insert into the target table. Connect a SQL client as the table owner and create:

```sql
CREATE TABLE t_mqtt_msgs (
  msgid VARCHAR2(64),
  sender VARCHAR2(64),
  topic VARCHAR2(255),
  qos NUMBER(1),
  retain NUMBER(1),
  payload NCLOB,
  arrived TIMESTAMP
);
```

Use the **normal** connection role for a regular application account; this task does not require `sysdba`.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Oracle Database** and name the Connector `docs_oracle`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | Oracle listener endpoint; local example `127.0.0.1:1521` |
   | Database Name / Oracle Database SID | Values for your database; do not assume `XE` |
   | Username / Password | The account with access to the target table |
   | Role | `normal` |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_oracle_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **Oracle Database**, and create a new Action (Sink). Name it `docs_oracle_sink` and select the Connector created above.
4. Set **SQL Template** to the INSERT below. The target schema uses `NCLOB` for the payload.

   ```sql
   INSERT INTO t_mqtt_msgs(msgid, sender, topic, qos, retain, payload, arrived) VALUES(
     ${id},
     ${clientid},
     ${topic},
     ${qos},
     ${flags.retain},
     ${payload},
     TO_TIMESTAMP('1970-01-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS') + NUMTODSINTERVAL(${timestamp}/1000, 'SECOND')
   )
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-oracle-001 -t t/1 -m '{"sample_id":"docs-oracle-001","msg":"hello Oracle Database"}'
```

In your Oracle SQL client, run:

```sql
SELECT sender, topic, payload FROM t_mqtt_msgs WHERE sender = 'docs-oracle-001';
```

Confirm the NCLOB payload contains `docs-oracle-001`.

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

The template stores the MQTT payload in `NCLOB` and converts the EMQX millisecond timestamp to Oracle time. Use the database identifiers and credentials of your deployment; `XE`, `system`, and `oracle` in older local examples are not universal defaults.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

### Record Client Events

This optional variant uses a separate rule and Sink. Create its event table in the same database, then reuse the Connector:

```sql
CREATE TABLE t_emqx_client_events (
  clientid VARCHAR2(255),
  event VARCHAR2(255),
  created_at TIMESTAMP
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
INSERT INTO t_emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  TO_TIMESTAMP('1970-01-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS') + NUMTODSINTERVAL(${timestamp}/1000, 'SECOND')
)
```

Connect and disconnect a test MQTT client after saving the event rule. Query the event table and match that client ID and the new event timestamps:

```sql
SELECT * FROM t_emqx_client_events WHERE clientid = 'docs-oracle-001';
```

You should find the corresponding `client.connected` and `client.disconnected` events. Reusing an old client ID can return historical events as well. Current event topic names use slashes; the older underscore aliases remain supported for compatibility.
