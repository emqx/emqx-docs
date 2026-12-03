---
description: "Write MQTT payloads to a Bigtable cell and verify the row key and cell value."
---

# Send MQTT Data to Bigtable

Write MQTT payloads to a Bigtable cell and verify the row key and cell value.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An EMQX Enterprise deployment with Dashboard access to create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Create a Bigtable instance, a table named `mqtt_messages`, and the column family `cf`. Obtain a service account with permission to write and read this table. This path uses **Service Account JSON**; store the key securely and upload it only to the connector. See [Bigtable resource setup](../../data-integration/bigtable.md#create-and-manage-bigtable-resources-in-gcp).

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Bigtable** and name the Connector `docs_bigtable`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Authentication | `Service Account JSON` |
   | GCP Service Account Credentials | Upload the service account key JSON |
   | TLS | Keep TLS and server certificate verification enabled for the Bigtable service connection. Both are enabled by default. |

   The example uses a JSON key. For keyless authentication, choose one of these alternatives:

   - **Workload Identity Federation (WIF)**. Enter the GCP project ID and number, service account email, workload identity pool and provider IDs, and the OIDC token endpoint, client ID, and client secret. Set the request scope or audience if your provider requires them. See the [WIF setup steps](../../data-integration/bigtable.md#set-up-workload-identity-federation-in-gcp).
   - **Attached Service Account**. Run each EMQX node on a Compute Engine instance in the project that contains the target Bigtable instance and table. Attach a service account with IAM permission to access the target resources and use an OAuth access scope that allows Bigtable access, such as `cloud-platform`. EMQX retrieves the project ID and access token from instance metadata. This method requires no additional authentication fields in the Connector.

   For the separate WIF token connection, starting in EMQX 6.3.3, use **Enable TLS** in the Workload Identity Federation initial token configuration to control TLS for requests to the OIDC token endpoint. TLS and server certificate verification are enabled by default. Supply the issuing CA for a private-CA certificate. Subsequent requests to Google token endpoints verify server certificates using the node-wide outbound CA trust store.

4. Click **Test Connectivity** and resolve any errors.
5. Click **Create**. This checks the connection; the later destination query checks the write.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_bigtable_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     clientid AS rk,
     'cf' AS fn,
     '' AS cq,
     payload AS v,
     publish_received_at * 1000 AS tm
   FROM
     "t/bigtable"
   ```

3. Click **Add Action**, choose **Bigtable**, and create a new Action (Sink). Name it `docs_bigtable_sink` and select the Connector created above.
4. Use **Instance ID** from your Bigtable instance and **Table ID** `mqtt_messages` (simple IDs, not resource paths). Set **Row Key** to `rk`. Add one **Set Cell** mutation with **Column Family** `fn`, **Column Qualifier** `cq`, **Timestamp (microseconds)** `tm`, and **Value** `v`. These are field names without `${...}`.

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

1. Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-bigtable-001 -t t/bigtable -m '{"sample_id":"docs-bigtable-001","msg":"hello Bigtable"}'
   ```

2. In the Google Cloud Bigtable console, open `mqtt_messages`. Read the row with key `docs-bigtable-001`, column family `cf`, and an empty column qualifier. Confirm that the newest cell value contains `docs-bigtable-001`. The timestamp is in microseconds.

   Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Use output field names `rk`, `fn`, `cq`, `tm`, and `v`, without placeholder syntax; verify column family `cf` exists. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

The Connector defaults to a connection pool size of `8` per EMQX node. The Sink defaults to a **Batch Size** of `1000`. Tune these settings based on measured request volume and latency.

Bigtable Sink fields are **rule-output field names**, not `${...}` templates: use `rk`, `fn`, `cq`, `tm`, and `v` from the rule SQL above. Only Set Cell mutations are covered here. A later write with the same row key, column, and timestamp can replace the same cell version.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](../delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

For the complete connector-specific options and alternative deployment instructions, see the [Bigtable configuration reference](../../data-integration/bigtable.md).
