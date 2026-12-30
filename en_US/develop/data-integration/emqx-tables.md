---
description: "Write temperature and humidity readings from self-managed EMQX Enterprise into EMQX Tables."
---

# Send MQTT Data to EMQX Tables

Write temperature and humidity readings from self-managed EMQX Enterprise into EMQX Tables.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use **EMQX Enterprise 6.1 or later** and an existing [EMQX Tables deployment](https://docs.emqx.com/en/cloud/latest/emqx_tables/emqx_tables_create_deployment.html). In its Deployment Overview, copy the host, port, database, username, and password. Confirm the endpoint is reachable from EMQX. This is the EMQX Enterprise integration; the destination is managed through EMQX Cloud.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **EMQX Tables** and name the Connector `docs_emqx_tables`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | Host and port from Tables Deployment Overview |
   | Database | Database from the deployment, for example `public` |
   | Username / Password | Credentials from the deployment |
   | Enable TLS | Match the deployment requirements |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_emqx_tables_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     timestamp,
     payload.location AS location,
     payload.temp AS temp,
     payload.hum AS hum
   FROM "temp_hum/emqx"
   ```

3. Click **Add Action**, choose **EMQX Tables**, and create a new Action (Sink). Name it `docs_emqx_tables_sink` and select the Connector created above.
4. Set **Write Syntax** to the Line Protocol template below and **Time Precision** to `millisecond`.

   ```text
   temp_hum,location=${location} temp=${temp},hum=${hum} ${timestamp}
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-emqx-tables-001 -t temp_hum/emqx -m '{"temp":27.5,"hum":41.8,"location":"docs-emqx-tables-001"}'
```

In the EMQX Cloud Console, open your Tables deployment and **Data Explorer**. Run:

```sql
SELECT * FROM "temp_hum" WHERE location = 'docs-emqx-tables-001';
```

Confirm a new row with `temp=27.5` and `hum=41.8`.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Select the same Tables database and a current time range; check `location` and millisecond precision. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

The **Write Syntax** placeholders must match the fields selected by the rule. The Line Protocol measurement determines the destination table name. EMQX Tables can create a missing table on the first successful write.

**Time Precision** defaults to milliseconds (`ms`), which matches the EMQX `timestamp` used here. A numeric field without an integer type suffix is written as a floating-point value, even if the input is a whole number. Append `i` for signed integers and `u` for unsigned integers.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.
