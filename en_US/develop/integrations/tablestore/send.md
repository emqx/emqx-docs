---
description: "Write MQTT measurements to an Alibaba Cloud Tablestore time-series table."
---

# Send MQTT Data to Tablestore

Write MQTT measurements to an Alibaba Cloud Tablestore time-series table.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An EMQX Enterprise deployment with Dashboard access to create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use a Tablestore instance and a **TimeSeries** table named `timeseries_demo_with_data`. Obtain its endpoint, instance name, and access credentials with the permissions needed to write and query. This connector path supports the TimeSeries model. Create the table using [the Tablestore setup instructions](../../data-integration/tablestore.md#create-a-time-series-table).

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Tablestore** and name the Connector `docs_tablestore`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Endpoint | Your Tablestore access URL |
   | Instance Name | The Tablestore instance identifier |
   | Access Key ID / Access Key Secret | Credentials permitted to access the target table |
   | Storage Model Type | `TimeSeries` |

4. Click **Test Connectivity** and resolve any errors.
5. Click **Create**. This checks the connection; the later destination query checks the write.

Tablestore endpoints use HTTPS by default. Starting in EMQX 6.3.3, use **Enable TLS** to customize TLS settings when needed. Server certificate verification is enabled by default. Supply the issuing CA if your endpoint uses a private CA. See [TLS for External Resource Access](../../../guides/network/overview.md#tls-for-external-resource-access).

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_tablestore_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     payload.table AS table,
     payload.measurement AS measurement,
     payload.column_name AS column_name,
     payload.value AS value
   FROM "t/#"
   ```

3. Click **Add Action**, choose **Tablestore**, and create a new Action (Sink). Name it `docs_tablestore_sink` and select the Connector created above.
4. Set **Data Source** to a fixed identifier for this flow, **Table Name** to `${table}`, **Measurement** to `${measurement}`, and **Timestamp** to `NOW`. Add tags `location=office1` and `device=sensor1`. In **Fields**, set **Column** `${column_name}`, **Message value** `${value}`, **Is Int** enabled, and **Is Binary** disabled. Use the TimeSeries storage model.

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-tablestore-001 -t t/1 -m '{"table":"timeseries_demo_with_data","measurement":"docs-tablestore-001","column_name":"cc","value":1}'
```

In Tablestore Console, open the time-series table and search **Metric Name** `docs-tablestore-001` with tags `location=office1` and `device=sensor1`. Include the current time in the query range. Confirm column `cc` has value `1`.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Check selected top-level aliases, TimeSeries table, integer flag, and current-time query window. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

Tablestore timestamps are integer microseconds; the example selects `NOW` in the action to avoid inserting an old fixed date. Fields are floating point unless **Is Int** is enabled; string/binary behavior is controlled by **Is Binary**. Variable names in the action must be selected by the rule. Configure the metadata update model to match whether series metadata should be updated; see [Tablestore action parameters](../../data-integration/tablestore.md#create-a-rule-with-tablestore-sink).

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](../delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

For the complete connector-specific options and alternative deployment instructions, see the [Tablestore configuration reference](../../data-integration/tablestore.md).
