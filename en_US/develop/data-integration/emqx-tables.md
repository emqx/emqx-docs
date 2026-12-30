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

   To write JSON documents to a `JSON2` column, see [Write JSON Data to JSON2 Columns](#write-json-data-to-json2-columns).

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

### Write Syntax

The **Write Syntax** placeholders must match the fields selected by the rule. The Line Protocol measurement determines the destination table name. EMQX Tables can create a missing table on the first successful write.

**Time Precision** defaults to milliseconds (`ms`), which matches the EMQX `timestamp` used here. A numeric field without an integer type suffix is written as a floating-point value, even if the input is a whole number. Append `i` for signed integers and `u` for unsigned integers.

### Write JSON Data to JSON2 Columns <Badge type="tip" text="7.0.0+" />

An EMQX Tables Sink can write JSON documents to `JSON2` columns. This feature requires GreptimeDB 1.2.1 or later.

- **If the table already has a `JSON2` column**, include the column as a field in **Write Syntax**. You do not need to declare its type in **Field Types**.
- **If the table does not exist**, set the field type to `json2` in **Field Types** so that EMQX Tables creates a `JSON2` column. Without this declaration, EMQX Tables creates a `STRING` column for a binary field containing JSON data.

For example, to store the entire MQTT payload in a `JSON2` column in a new `logs` table, select the full payload in the rule SQL:

```sql
SELECT payload
FROM "logs/#"
```

Set **Write Syntax** to `logs payload=${payload}`. In **Field Types**, use `payload` as the key and `json2` as the value. The equivalent Sink parameters in HOCON are:

```hocon
write_syntax = "logs payload=${payload}"
field_types = { payload = json2 }
```

Only EMQX Tables Sinks support `field_types`, and the only supported type is `json2`. Each key must match a static field name in `write_syntax`. You cannot use placeholders in keys.

::: warning Missing JSON2 Fields During Automatic Table Creation

The Sink skips missing fields. If the message that creates the table omits a declared `JSON2` field, EMQX Tables creates the table without that column. The table is not append-only, so subsequent writes cannot add the column.

If the first message might omit the field, pre-create the table with the `JSON2` column and `append_mode = 'true'`.

:::

A `JSON2` value must be a JSON object or JSON `null`. Objects can contain nested objects and arrays. Top-level arrays, strings, numbers, and Boolean values are not supported.

If a value contains invalid JSON or an unsupported JSON document, the Sink reports an unrecoverable error and does not send the batch for the affected table. Writes to other tables in the same Sink batch can still succeed.

### Delivery and Failure Handling

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.
