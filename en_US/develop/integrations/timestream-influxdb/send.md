---
description: "Write MQTT temperature and humidity readings to a Timestream for InfluxDB bucket."
---

# Send MQTT Data to Amazon Timestream for InfluxDB

Write MQTT temperature and humidity readings to a Timestream for InfluxDB bucket.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An EMQX Enterprise deployment with Dashboard access to create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use EMQX Enterprise **6.1 or later** and a provisioned Amazon Timestream for InfluxDB **v2** instance. Collect the endpoint, port, organization, bucket, and a token that can write to that bucket. Allow EMQX through the instance security group. A private instance must be reached through its VPC. Configure TLS for the HTTPS endpoint.

For provisioning, v2 token creation, and v3 token retrieval, see [Prepare Timestream for InfluxDB](../../data-integration/timestream-for-influxdb.md#prepare-amazon-timestream-for-influxdb).

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Amazon Timestream** and name the Connector `docs_timestream_influxdb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | Timestream for InfluxDB endpoint and port, for example `<endpoint>:8086` |
   | Version of InfluxDB | `v2` |
   | Token | A token with bucket-write access |
   | Organization / Bucket | Exact values from your instance |
   | TLS | Enable for the HTTPS endpoint |

4. Click **Test Connectivity** and resolve any errors.
5. Click **Create**. This checks the connection; the later destination query checks the write.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_timestream_influxdb_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **Amazon Timestream**, and create a new Action (Sink). Name it `docs_timestream_influxdb_sink` and select the Connector created above.
4. Select **Line Protocol** for the data format, set **Time Precision** to `millisecond`, and enter the template below. The `i` suffix stores `precip` as an integer.

   ```text
   sensor_data,device=${clientid},region=us-east temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timestream-influxdb-001 -t t/1 -m '{"temp":"36.5","hum":"70","precip":"12"}'
```

In the InfluxDB v2 UI, open **Data Explorer**. Select the bucket configured on the connector, the `sensor_data` measurement, and `device=docs-timestream-influxdb-001`. Use a time range that includes this test. Confirm fields `temp=36.5`, `hum=70`, and `precip=12`.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Confirm v2, the exact organization and bucket, token permissions, and the Data Explorer time range. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

This task uses the v2 organization/bucket model. For **v3**, select v3 in the connector, use its token and database name, and query the database through its v3 API. Do not apply v2 bucket/organization settings to v3. See the [v3 configuration and query path](../../data-integration/timestream-for-influxdb.md#for-influxdb-v3-instances).

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](../delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

For the complete connector-specific options and alternative deployment instructions, see the [Amazon Timestream for InfluxDB configuration reference](../../data-integration/timestream-for-influxdb.md).
