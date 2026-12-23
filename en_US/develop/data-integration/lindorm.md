---
description: "Send MQTT device readings to the Lindorm demo_sensor table through its MySQL-compatible endpoint."
---

# Send MQTT Data to Lindorm

Send MQTT device readings to the Lindorm `demo_sensor` table through its MySQL-compatible endpoint.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use a Lindorm instance with its SQL endpoint enabled. Allow each EMQX node through the instance access whitelist. Use the internal endpoint for a reachable Alibaba Cloud VPC; use a public endpoint only when that is your configured access path.

In a SQL client, create database `emqx_data`, select it, and create:

```sql
CREATE TABLE demo_sensor (
  device_id VARCHAR(255) COMMENT 'TAG',
  time BIGINT,
  msg VARCHAR(255),
  PRIMARY KEY (device_id, time)
);
```

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **MySQL** and name the Connector `docs_lindorm`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | Lindorm MySQL-compatible SQL endpoint and port |
   | Database Name | `emqx_data` |
   | Username / Password | Your Lindorm database account |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_lindorm_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT clientid AS device_id, timestamp AS time, payload.msg AS msg
   FROM "sensor/#"
   ```

3. Click **Add Action**, choose **MySQL**, and create a new Action (Sink). Name it `docs_lindorm_sink` and select the Connector created above.
4. Select **MySQL** as the Action type and configure the SQL template below. Keep the rule output names `device_id`, `time`, and `msg` aligned with its placeholders.

   ```sql
   INSERT INTO demo_sensor(device_id, time, msg) VALUES (
     ${device_id},
     ${time},
     ${msg}
   )
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-lindorm-001 -t sensor/1 -m '{"msg":"docs-lindorm-001"}'
```

In the database client, run:

```sql
SELECT * FROM demo_sensor WHERE device_id = 'docs-lindorm-001';
```

Confirm the row contains `docs-lindorm-001` in `msg`.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Verify the Lindorm access whitelist includes each EMQX node and you used its MySQL-compatible SQL endpoint. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

Select **MySQL** for both the Connector and Action; Lindorm is reached through its MySQL-compatible SQL endpoint. Use the actual endpoint port, database, and credentials from Lindorm. The sample route is limited to `sensor/#`, so unrelated MQTT traffic is not written to this table.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

Use **Undefined Vars as Null** when missing rule values should be written as SQL `NULL`. With this option disabled, missing values can be written as the string `undefined`. Make sure the target column can accept the result.
