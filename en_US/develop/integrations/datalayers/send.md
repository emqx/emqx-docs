---
description: "Write MQTT readings to Datalayers using InfluxDB Line Protocol."
---

# Send MQTT Data to Datalayers

Write MQTT readings to Datalayers using InfluxDB Line Protocol.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An EMQX Enterprise deployment with Dashboard access to create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use a Datalayers deployment with its HTTP endpoint available to EMQX. Open the Datalayers CLI and create database `mqtt`:

```sql
CREATE DATABASE mqtt;
```

This path uses **InfluxDB Line Protocol** on the HTTP port (the example uses `8361`). It does not require you to pre-create the measurement table.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Datalayers** and name the Connector `docs_datalayers`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Driver Type | `InfluxDB Line Protocol` |
   | Server Host | Your HTTP endpoint; example `127.0.0.1:8361` |
   | Database Name | `mqtt` |
   | Username / Password | Your Datalayers credentials |
   | TLS | Match your endpoint requirements |

   **Arrow Flight SQL** is experimental. Evaluate it in a test deployment. If you select this driver, **Enable Prepared Statements** (`enable_prepared`) defaults to enabled.

4. Click **Test Connectivity** and resolve any errors.
5. Click **Create**. This checks the connection; the later destination query checks the write.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_datalayers_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **Datalayers**, and create a new Action (Sink). Name it `docs_datalayers_sink` and select the Connector created above.
4. Select the Sink for the **InfluxDB Line Protocol** driver. Choose **Line Protocol** and set **Time Precision** to `millisecond`. Enter the template below.

   ```text
   devices,clientid=${clientid} temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-001 -t t/1 -m '{"temp":"23.5","hum":"62","precip":2}'
```

In the Datalayers CLI, run:

```sql
USE mqtt;
SELECT * FROM devices WHERE clientid = 'docs-datalayers-001';
```

Confirm `temp=23.5`, `hum=62`, and `precip=2` for the test client.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Match Line Protocol driver and HTTP port; Arrow Flight SQL uses a different endpoint and template. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

### Arrow Flight TLS Requirements

Starting in EMQX 6.3.3, when TLS is enabled for Arrow Flight:

- Keep **TLS Verify** enabled. The default is `verify_peer`. Arrow Flight rejects `verify_none`.
- The default CA setting, `cacertfile = "system_default"`, uses the CA trust store selected by `node.trusted_certs`. Provide the issuing PEM CA certificate in **CA Cert** if it is missing from that trust store.
- For **Certificate Source**, select **Enter Manually**. Leave **TLS Cert** and **TLS Key** empty. Arrow Flight does not support client certificates, client keys, or managed certificate bundles.
- Keep server name indication enabled. The certificate must match the Connector host or the explicitly configured SNI name.

These settings apply to Arrow Flight. The InfluxDB Line Protocol driver's TLS behavior is unchanged.

To use **Arrow Flight SQL**, select its driver and gRPC endpoint (the example uses `8360`), pre-create the destination table, and use an SQL template instead of Line Protocol. See the [Arrow Flight SQL task variant](../../data-integration/data-bridge-datalayers.md#add-an-arrow-flight-sql-sink). CSV field imports for the Line Protocol JSON editor are covered in [Batch configure fields](../../data-integration/data-bridge-datalayers.md#use-csv-to-batch-configure-fields).

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](../delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

For the complete connector-specific options and alternative deployment instructions, see the [Datalayers configuration reference](../../data-integration/data-bridge-datalayers.md).
