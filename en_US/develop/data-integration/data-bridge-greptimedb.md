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

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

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

   For field and tag types, see [Write syntax](#write-syntax).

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
| Rule matches but the write fails | Check the Sink error. Compare the fields selected by the rule SQL with the template variables, then check the destination object names, field types, and account permissions. If a tag type conflict occurs after an upgrade, see [Upgrade compatibility](#upgrade-compatibility). |
| Destination-specific check | Confirm the Line Protocol fields exist in the payload and query the `mqtt_readings` table in the connector database. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

### Write Syntax

Set **Time Precision** to `millisecond` for `${timestamp}`. Starting in EMQX 6.3.3, EMQX validates signed integer, unsigned integer, and timestamp ranges before writing.

- **Field values.** Follow the Line Protocol quoting rules for string field values. Use `i` for signed integers and `u` for unsigned integers. EMQX writes an unquoted field value as `float64` if it consists of a single integer without an `i` or `u` type suffix. Make sure the published message includes the fields referenced by the template.
- **Tag values.** Starting in EMQX 6.3.4, EMQX writes tag values as strings by default. A tag whose entire value is a single placeholder that resolves to a boolean keeps its boolean type. To write an integer tag, place a literal `i` (signed) or `u` (unsigned) immediately after a single value placeholder. For example, `tag=${payload.n}i` writes the integer `65` when `payload.n` is `65`. With `tag=${payload.n}${payload.suffix}`, EMQX writes the string `65i` when `payload.n` is `65` and `payload.suffix` is `i`.

#### Upgrade Compatibility

After an upgrade, an existing numeric or boolean tag column keeps its type. If GreptimeDB rejects a write because the template now produces a string for that column, change the measurement name in **Write Syntax**. On the first successful write to the new measurement, GreptimeDB creates the tag column with the type supplied by the template. Existing rows are not rewritten.

### Automatic Table Creation

In the Connector’s **Advanced Settings**, use **Time-To-Live (TTL)** to set retention for tables created automatically by GreptimeDB. Set **Custom Timestamp Column Name** if queries need a specific name for the time index column.

### Delivery and Failure Handling

Starting in EMQX 6.3.4, EMQX retries writes after transient failures or when the write outcome is uncertain. If GreptimeDB completes a write but EMQX does not receive the acknowledgment, a retry can write the same data twice.

Invalid messages count as write failures, while valid messages in the same batch can still be written. For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.
