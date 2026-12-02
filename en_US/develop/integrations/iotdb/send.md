---
description: "Write one temperature reading to the IoTDB Tree Model and query its time series."
---

# Send MQTT Data to Apache IoTDB

Write one temperature reading to the IoTDB Tree Model and query its time series.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An EMQX Enterprise deployment with Dashboard access to create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use an IoTDB server with its REST service enabled (`enable_rest_service=true`). This path uses **REST API** and **Tree Model**. Create the `root.sg27` database using the [IoTDB Tree Model database instructions](https://iotdb.apache.org/UserGuide/latest/Basic-Concept/Operate-Metadata_apache.html#_1-1-create-database). Keep the Connector and Sink SQL dialect set to **Tree Model**. The example REST endpoint is `http://127.0.0.1:18080` when both processes share the host network.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Apache IoTDB** and name the Connector `docs_iotdb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Driver | `REST API` |
   | IoTDB REST Service Base URL | Your REST endpoint; local example `http://127.0.0.1:18080` |
   | SQL Dialect | `Tree Model` |
   | IoTDB Version | Match your installed IoTDB version |
   | Username / Password | Your IoTDB credentials |
   | TLS | Use the endpoint’s configured TLS settings |

4. Click **Test Connectivity** and resolve any errors.
5. Click **Create**. This checks the connection; the later destination query checks the write.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_iotdb_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "root/#"
   ```

3. Click **Add Action**, choose **Apache IoTDB**, and create a new Action (Sink). Name it `docs_iotdb_sink` and select the Connector created above.
4. Set **SQL Dialect** to **Tree Model** and **Device ID** to `root.sg27`. In **Write Data**, add one row with **Timestamp** `now`, **Measurement** `temp`, **Data Type** `float`, and **Value** `${payload.value}`. Leave **Align Timeseries** disabled for this example.

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-iotdb-001 -t root/sg27 -m '{"value":"37.61","device_id":"root.sg27"}'
```

In the IoTDB CLI connected to your server, run:

```sql
SELECT * FROM root.sg27;
```

Find the new `root.sg27.temp` reading with value `37.61`. Match its timestamp to this publication. Use a different value on each repeat.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Confirm both objects use Tree Model and the configured Device ID is `root.sg27`; check the REST service and payload.value mapping. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

For **Table Model**, create the database and table first, select the same SQL dialect in the Connector and Sink, and specify **Database Name** and **Table**. Tree Model **Device ID** is not a table name. A configured Device ID takes precedence over one supplied by the rule or payload. See the [IoTDB model and field reference](../../data-integration/data-bridge-iotdb.md#add-an-apache-iotdb-sink).

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](../delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

For the complete connector-specific options and alternative deployment instructions, see the [Apache IoTDB configuration reference](../../data-integration/data-bridge-iotdb.md).
