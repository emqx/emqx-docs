---
description: "Write one temperature reading to the IoTDB Tree Model and query its time series."
---

# Send MQTT Data to Apache IoTDB

Write one temperature reading to the IoTDB Tree Model and query its time series.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

To start a local IoTDB 2.0.5 test server with REST enabled, run the following command.

```bash
docker run -d --name docs-iotdb --hostname docs-iotdb \
  -p 127.0.0.1:18080:18080 -p 127.0.0.1:6667:6667 \
  -e enable_rest_service=true \
  -e cn_internal_address=docs-iotdb \
  -e cn_internal_port=10710 \
  -e cn_consensus_port=10720 \
  -e cn_seed_config_node=docs-iotdb:10710 \
  -e dn_rpc_address=docs-iotdb \
  -e dn_internal_address=docs-iotdb \
  -e dn_rpc_port=6667 \
  -e dn_mpp_data_exchange_port=10740 \
  -e dn_schema_region_consensus_port=10750 \
  -e dn_data_region_consensus_port=10760 \
  -e dn_seed_config_node=docs-iotdb:10710 \
  apache/iotdb:2.0.5-standalone
```

Port `18080` is the REST port. Run `curl -fsS http://127.0.0.1:18080/ping` and wait for a response with `"code": 200`. Port `6667` is the IoTDB RPC port, which the CLI can use to create the test database. If EMQX runs in a separate container, put both containers on the same Docker network and use `http://docs-iotdb:18080` as the REST endpoint.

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

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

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

The example uses **REST API**, which takes a REST service base URL. If your deployment uses **Thrift Protocol**, enter the Thrift service address in **Server Host**. Select the installed IoTDB version.

For **Table Model**, create the database and table first, select the same SQL dialect in the Connector and Sink, and specify **Database Name** and **Table**. For **Tree Model**, a fixed **Device ID** overrides the value supplied by the message or rule. **Align Timeseries** is off by default. Enable it to share one timestamp column across a group of aligned time series.

### Import Write Data from CSV

In **Write Data**, open **Batch Setting** and download the template for the selected model. Fill in **Measurement**, **Data Type**, and **Value**. Supported types are `boolean`, `int32`, `int64`, `float`, `double`, and `text`. In Table Model, set **Column Category** to `tag`, `field`, or `attribute`. Tags must be strings. **Timestamp** supports placeholders and `now` or `now_ms` for milliseconds, `now_us` for microseconds, and `now_ns` for nanoseconds. A blank timestamp uses the current time in milliseconds. Keep the CSV under 1 MB and use at most 2000 data rows. **Remarks** is skipped on import. Upload the file, click **Import**, and review the rows in **Write Data**.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.
