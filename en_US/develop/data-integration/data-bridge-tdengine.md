---
description: "Write MQTT messages into a TDengine table."
---

# Send MQTT Data to TDengine

Write MQTT messages into a TDengine table.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use a TDengine deployment with its HTTP endpoint reachable from EMQX. Create and select the `mqtt` database with `CREATE DATABASE mqtt;` and `USE mqtt;`. Run the statements in `taos` for a self-hosted deployment, or in **Explorer** for your TDengine Cloud instance.

![Create and select the mqtt database in TDengine Cloud Explorer](./assets/tdengine_cloud_create_db.jpg)

Then create the table.

```sql
CREATE TABLE t_mqtt_msg (
    ts timestamp,
    msgid NCHAR(64),
    mqtt_topic NCHAR(255),
    qos TINYINT,
    payload BINARY(1024),
    arrived timestamp
  );
```

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **TDengine** and name the Connector `docs_tdengine`.
3. Configure the connection settings.

   :::: tabs

   ::: tab Self-hosted TDengine

   | Field | Value for this task |
   | --- | --- |
   | Server Host | TDengine HTTP endpoint; local example `http://127.0.0.1:6041` |
   | Database Name | `mqtt` |
   | Username / Password | Your self-hosted TDengine credentials |
   | Token | Empty for this username/password path |

   :::

   ::: tab TDengine Cloud

   In the TDengine Cloud console, select your instance and open **Programming** → **REST API**. Copy the connection URL and token.

   | Field | Value |
   | --- | --- |
   | Server Host | The `TDENGINE_CLOUD_URL` from the console |
   | Database Name | `mqtt` |
   | Username / Password | Leave both empty |
   | Token | The `TDENGINE_CLOUD_TOKEN` from the console |

   :::

   ::::

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

For HTTPS connections to TDengine, **Enable TLS** lets you configure outbound TLS starting in EMQX 6.3.3. Server certificate verification is enabled by default. Supply the issuing CA if your endpoint uses a private CA. See [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access).

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_tdengine_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *,
     now_timestamp('millisecond')  as ts
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **TDengine**, and create a new Action (Sink). Name it `docs_tdengine_sink` and select the Connector created above.
4. Set **SQL Template** to the INSERT below. Review the EMQX version-specific SQL restrictions before reusing an existing template.

   ```sql
   INSERT INTO t_mqtt_msg(ts, msgid, mqtt_topic, qos, payload, arrived)
       VALUES (${ts}, '${id}', '${topic}', ${qos}, '${payload}', ${timestamp})
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

### SQL Template Compatibility

Starting from EMQX 6.3.1, EMQX parses the SQL template when creating the Sink, escapes placeholder values based on their SQL context, and rejects unsupported syntax. The template must be a single TDengine `INSERT` statement. It supports multi-table `VALUES` inserts and `USING ... TAGS` clauses. A bare or backtick-quoted target table name can contain placeholders, for example, `test_${clientid}`; EMQX renders the complete target as one quoted identifier. SQL comments, `FILE` input, and additional statements are not supported.

In EMQX 6.3.0, put string placeholders inside SQL string literals. Starting in 6.3.1, you can use placeholders as complete values or inside string literals.

This validation can reject templates that earlier versions accepted. Revise any incompatible templates before upgrading.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-tdengine-001 -t t/1 -m '{"sample_id":"docs-tdengine-001","msg":"hello TDengine"}'
```

In `taos` or TDengine Cloud **Explorer**, select the `mqtt` database and run the query below.

```sql
SELECT * FROM t_mqtt_msg WHERE mqtt_topic = 't/1';
```

Find `docs-tdengine-001` in `payload` and a timestamp from this test.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Confirm database `mqtt`, timestamp behavior, and whether you configured password-based access or a cloud token. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

This task uses a self-hosted TDengine endpoint with username and password. For TDengine Cloud, use the cloud URL and Token and leave username and password blank. Keep the database name consistent with the Sink template. The primary timestamp distinguishes rows, so account for collisions when designing the table.

If a rule can omit a field used by the template, enable **Undefined Vars as Null** (`undefined_vars_as_null`) to use SQL `NULL` for missing values. With the default setting disabled, a missing value can be written as the string `undefined`. Check that the target column accepts `NULL` before enabling the setting.

### Import Fields into the SQL Template

1. Below **SQL Template**, click **Batch Setting** and download the CSV template.
2. Fill in **Field** and **Value** with constants or placeholders. For string values, set **Char Value** to `TRUE` or `1` to have EMQX add SQL quotes. For other values, use `FALSE` or `0`. Use up to 2048 data rows. The optional **Remarks** column is skipped on import.
3. Upload the file, click **Import**, and check the generated SQL, including the destination table name.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

### Record Client Events

This optional variant uses a separate rule and Sink. Create its event table in the same database, then reuse the Connector:

```sql
CREATE TABLE emqx_client_events (
    ts timestamp,
    clientid VARCHAR(255),
    event VARCHAR(255)
  );
```

Use this rule SQL:

```sql
SELECT
      *,
      now_timestamp('millisecond')  as ts
    FROM
      "$events/client/connected", "$events/client/disconnected"
```

Use this Sink SQL template:

```sql
INSERT INTO emqx_client_events(ts, clientid, event) VALUES (
      ${ts},
      '${clientid}',
      '${event}'
    )
```

Connect and disconnect a test MQTT client after saving the event rule. Query the event table and match that client ID and the new event timestamps:

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-tdengine-001';
```

You should find the corresponding `client.connected` and `client.disconnected` events. Reusing an old client ID can return historical events as well. Current event topic names use slashes; the older underscore aliases remain supported for compatibility.
