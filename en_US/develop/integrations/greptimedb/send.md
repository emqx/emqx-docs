---
description: "Write MQTT temperature readings into GreptimeDB and query the measurement table."
---

# Send MQTT Data to GreptimeDB

Write MQTT temperature readings into GreptimeDB and query the measurement table.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use a GreptimeDB deployment with its gRPC endpoint reachable from EMQX and credentials for the target database. The local example uses port `4001` and database `public`; GreptimeCloud uses its service endpoint, port `443`, service database name, and TLS. Obtain the values for your deployment.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **GreptimeDB** and name the Connector `docs_greptimedb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | GreptimeDB gRPC endpoint; local example `127.0.0.1:4001` |
   | Database | Your database; local example `public` |
   | Username / Password | Your GreptimeDB credentials |
   | TLS | Enable for a GreptimeCloud secure endpoint |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](../manage-connectors.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. This checks the connection; the later destination query checks the write.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_greptimedb_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **GreptimeDB**, and create a new Action (Sink). Name it `docs_greptimedb_sink` and select the Connector created above.
4. Set **Write Syntax** to the Line Protocol template below and **Time Precision** to `millisecond`.

   ```text
   mqtt_readings,clientid=${clientid} temp=${payload.temp},hum=${payload.hum} ${timestamp}
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-greptimedb-001 -t t/1 -m '{"temp":27.5,"hum":41.8}'
```

In GreptimeDB Dashboard, select the connector database and run:

```sql
SELECT * FROM mqtt_readings WHERE clientid = 'docs-greptimedb-001';
```

Confirm the new row contains `temp=27.5` and `hum=41.8`.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Confirm the Line Protocol fields exist in the payload and query the `mqtt_readings` table in the connector database. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

Starting in EMQX 6.3.3, EMQX validates integer, unsigned-integer, and timestamp ranges before writing. A number without an `i` or `u` field suffix is written as `float64`. Invalid messages count as failed, while valid messages in the same batch can still be written.

## Options and Behavior

Set **Time Precision** to `millisecond` for `${timestamp}`. The template uses Line Protocol field values; strings require Line Protocol string quoting. Use `i` for signed integers and `u` for unsigned integers. The test payload deliberately supplies the same fields referenced by the template.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](../delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

In the Connector’s **Advanced Settings**, use **Time-To-Live (TTL)** to set retention for tables created automatically by GreptimeDB. Set **Custom Timestamp Column Name** if queries need a specific name for the time index column.
