---
description: "Write MQTT messages to an Amazon Redshift table using the Redshift connector."
---

# Send MQTT Data to Amazon Redshift

Write MQTT messages to an Amazon Redshift table using the Redshift connector.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

<!-- Draft: The EMQX configuration and SQL contracts have been reviewed. End-to-end acceptance requires a real Redshift endpoint. Run both the message and client-event examples and confirm the expected rows in Redshift. Destination delivery has not been verified. -->

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use an existing Redshift provisioned cluster or Serverless workgroup. Allow connections from EMQX in the VPC/security group and obtain its SQL endpoint. Create `emqx_data` and a database user with access to the test table. In a SQL client connected to `emqx_data`, create a table that stores the JSON payload as text:

```sql
CREATE TABLE t_mqtt_msg (
  msgid VARCHAR(64),
  topic VARCHAR(255),
  qos INTEGER,
  payload VARCHAR(65535),
  arrived TIMESTAMPTZ
);
```

<a id="2-create-the-connector"></a>

## Create the Connector

For Redshift Serverless, connection-pool health-check queries can incur compute charges even when you publish no messages. Review the workgroup's usage limits and [Serverless billing behavior](https://docs.aws.amazon.com/redshift/latest/mgmt/serverless-billing.html) before creating the Connector. Remove unused test Connectors after checking pending writes.

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Amazon Redshift** and name the Connector `docs_redshift`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | Redshift endpoint and SQL port from AWS |
   | Database Name | `emqx_data` |
   | Username / Password | Your Redshift database user and password |
   | TLS | Match the endpoint requirements and validate its certificate |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_redshift_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
   *
   FROM
   "t/#"
   ```

3. Click **Add Action**, choose **Amazon Redshift**, and create a new Action (Sink). Name it `docs_redshift_sink` and select the Connector created above.
4. Set **SQL Template** to the INSERT below. It stores JSON as text in the `VARCHAR` payload column. Leave prepared-statement placeholders unquoted and omit a trailing semicolon.

   ```sql
   INSERT INTO t_mqtt_msg (
       msgid,
       topic,
       qos,
       payload,
       arrived
   )
   VALUES (
       ${id},
       ${topic},
       ${qos},
       ${payload},
       timestamp 'epoch' + (${timestamp} :: bigint / 1000) * interval '1 second'
   )
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-redshift-001 -t t/1 -m '{"sample_id":"docs-redshift-001","msg":"hello Amazon Redshift"}'
```

In the database client, run:

```sql
SELECT topic, payload, arrived FROM t_mqtt_msg WHERE topic = 't/1' ORDER BY arrived DESC;
```

Find `docs-redshift-001` in the stored payload.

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

This example uses `VARCHAR` for the MQTT payload. A `SUPER` column requires a conversion path appropriate for your Redshift schema; do not change only the column type and assume the text insert is equivalent. Use your Redshift endpoint port and TLS requirements, including those for Serverless workgroups.

For a `SUPER` destination column, create the column as `payload SUPER` and replace the payload value in the INSERT template with `JSON_PARSE(${payload})`. Leave the placeholder unquoted, and publish valid JSON. Query the destination to verify the structured value. See [Redshift JSON_PARSE](https://docs.aws.amazon.com/redshift/latest/dg/JSON_PARSE.html).

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

### Record Client Events

This optional variant uses a separate rule and Sink. Create its event table in the same database, then reuse the Connector:

```sql
CREATE TABLE emqx_client_events (
  id BIGINT GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  clientid  VARCHAR(255),
  event     VARCHAR(255),
  created_at TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP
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
  timestamp 'epoch' + (${timestamp} :: bigint / 1000) * interval '1 second'
)
```

Connect and disconnect a test MQTT client after saving the event rule. Query the event table and match that client ID and the new event timestamps:

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-redshift-001';
```

You should find the corresponding `client.connected` and `client.disconnected` events. Reusing an old client ID can return historical events as well. Current event topic names use slashes; the older underscore aliases remain supported for compatibility.
