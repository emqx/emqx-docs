---
description: "Write an MQTT metric to OpenTSDB and query its data point."
---

# Send MQTT Data to OpenTSDB

Write an MQTT metric to OpenTSDB and query its data point.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

Applies to EMQX Enterprise 6.3.1. The write and query below were verified with OpenTSDB 2.4.0. The local backend ran in an x86 container under emulation; this validates the example's data path, not a production platform or capacity recommendation.

## Before You Begin

- An EMQX Enterprise deployment with Dashboard access to create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use an OpenTSDB HTTP endpoint reachable from EMQX. Ensure the `cpu` metric and tag policy allow writes. This example maps the EMQX publish timestamp, in milliseconds, explicitly rather than relying on a timestamp omitted from the payload.

If automatic metric creation is disabled and `cpu` does not exist, have the OpenTSDB administrator create it first. For a test instance with the UID API enabled, send this request from a machine that can reach OpenTSDB, adding its required authentication/TLS options:

```bash
OPENTSDB_URL=http://127.0.0.1:4242
curl --fail-with-body -X POST "$OPENTSDB_URL/api/uid/assign" \
  -H 'Content-Type: application/json' \
  -d '{"metric":["cpu"],"tagk":["host"]}'
```

Successful assignments return the metric and tag UIDs. An already assigned name can return HTTP 400 with a `Name already exists` entry; check that specific response instead of treating every 400 as success. Your tag policy must also permit the test's `host` value. See the [OpenTSDB UID API](https://opentsdb.net/docs/build/html/api_http/uid/assign.html).

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **OpenTSDB** and name the Connector `docs_opentsdb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server | Your OpenTSDB HTTP endpoint; local example `http://127.0.0.1:4242` |

4. Click **Test Connectivity** and resolve any errors.
5. Click **Create**. Wait for the Connector to become **Connected** before publishing. This checks the connection; the later destination query checks the write.

For HTTPS connections to OpenTSDB, **Enable TLS** lets you configure outbound TLS starting in EMQX 6.3.3. Server certificate verification is enabled by default. Supply the issuing CA if your endpoint uses a private CA. See [TLS for External Resource Access](../../../guides/network/overview.md#tls-for-external-resource-access).

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_opentsdb_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT timestamp, payload.metric AS metric, payload.tags AS tags, payload.value AS value
   FROM "t/#"
   ```

3. Click **Add Action**, choose **OpenTSDB**, and create a new Action (Sink). Name it `docs_opentsdb_sink` and select the Connector created above.
4. In **Write Data**, add one entry: **Timestamp** `${timestamp}`, **Metric** `${metric}`, **Tags** `${tags}`, and **Value** `${value}`. Keep Tags as the selected map, not as a literal string containing JSON.

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

1. Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-opentsdb-001 -t t/opents -m '{"metric":"cpu","tags":{"host":"docs-opentsdb-001"},"value":12}'
   ```

2. Query the OpenTSDB `/api/query` endpoint with this JSON body, using the authentication and TLS settings required by your deployment:

   ```json
   {"start":"1h-ago","queries":[{"aggregator":"last","metric":"cpu","tags":{"host":"docs-opentsdb-001"}}]}
   ```

   In the response, confirm `metric=cpu`, `host=docs-opentsdb-001`, and a recent data point with value `12`.

   Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Check numeric value and timestamp units, and use the `cpu` metric and matching host tag in the query. |
| Query reports `No such name for 'metrics': 'cpu'` | Create the metric if required by your policy, confirm the Sink delivered a point, then repeat the query. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

The timestamp unit must be accepted by your OpenTSDB endpoint. EMQX `timestamp` is milliseconds. Keep the metric name, tag map, and numeric value aligned across the rule output and **Write Data** configuration. Use an explicitly installed OpenTSDB service; the original third-party Docker image is not required for this task.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](../delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

For the complete connector-specific options and alternative deployment instructions, see the [OpenTSDB configuration reference](../../data-integration/data-bridge-opents.md).
