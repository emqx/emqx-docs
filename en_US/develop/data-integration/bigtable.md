---
description: "Write MQTT payloads to a Bigtable cell and verify the row key and cell value."
---

# Send MQTT Data to Bigtable

Write MQTT payloads to a Bigtable cell and verify the row key and cell value.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

### Create and Manage Bigtable Resources in GCP

Before configuring the Bigtable data integration in EMQX, create the target Bigtable resources in Google Cloud.

1. In the Google Cloud console, go to the **Bigtable** page.
2. Create or select a Bigtable instance. When creating an instance, **Instance name** is only used as the display name in the Google Cloud console. You can enter a readable name, such as `EMQX MQTT Messages`. **Instance ID** is the value you will use later in EMQX, and should be a simple unique identifier, such as `emqxinst`.
3. Create a table. Note the table ID, for example, `mqtt_messages`.
4. Create at least one column family in the table, for example, `cf`.

   ::: tip

   EMQX uses the **Instance ID** and **Table ID**, not the instance display name in the Google Cloud console or fully qualified resource names such as `projects/<project-id>/instances/<instance-id>`.

   :::

### Create Service Account Key in GCP

To use **Service Account JSON** authentication, create a Google Cloud service account and generate a key in JSON format.

1. Create a [Service Account](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount) in your GCP account.
2. Grant the service account permissions to write to the Bigtable instance and table. For example, assign a Bigtable role that allows data read/write operations on the target table.
3. Click the email address of the service account you created.
4. Click the **Keys** tab. In the **Add key** dropdown list, select **Create new key** and download the key in JSON format.

   ::: tip

   Store the service account key securely. You will use it later when creating the Bigtable connector.

   :::

### Set Up Workload Identity Federation in GCP

Workload Identity Federation (WIF) allows EMQX to access GCP resources without a long-lived service account key file. EMQX exchanges a token from an external identity provider, such as Microsoft Azure, for a temporary GCP token through GCP Security Token Service, then uses it to impersonate a GCP service account. Token renewal is handled automatically.

To use WIF, complete the following in your GCP project before creating the connector:

1. In the Google Cloud console, go to **IAM & Admin** -> **Workload Identity Federation**, create a workload identity pool, and note the **Pool ID** and **Project Number**.
2. Add a provider to the pool and note the **Provider ID**. For OIDC-based authentication, obtain the OAuth 2.0 client credentials from your external identity provider, including the client ID, client secret, token endpoint URI, and request scope.
3. Grant the workload identity pool permission to impersonate the GCP service account with access to the Bigtable instance and table. Note the service account email.
4. Note the **GCP Project ID** of the project that contains the Bigtable resources.

::: tip

See [Configure Workload Identity Federation](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers) for detailed instructions.

:::

Example: Microsoft Azure (Entra ID)

Register an application that exposes an API in [Microsoft Entra ID](https://portal.azure.com/) and create a client secret for it. Use the following values when configuring the connector:

| Connector Field | Value |
| --- | --- |
| **OAuth Token Endpoint URI** | `https://login.microsoftonline.com/<tenant-id>/oauth2/v2.0/token` |
| **OAuth Client ID** | Application (client) ID (GUID) |
| **OAuth Client Secret** | Client secret generated for the application |
| **OAuth Request Scope** | `api://<application-id>/.default` |

::: note

Request the scope for the target application and make sure the token’s `aud` claim satisfies the GCP WIF provider’s audience configuration. When granting service account impersonation, match the subject to the provider’s `google.subject` mapping. If it maps `assertion.oid`, use the service principal’s **Object ID** from **Enterprise applications** in the Azure portal.

:::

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

   - **Workload Identity Federation (WIF)**. Enter the GCP project ID and number, service account email, workload identity pool and provider IDs, and the OIDC token endpoint, client ID, and client secret. Select **OIDC Client Credentials** as the credential type. Set the request scope or audience if your provider requires them. See the [WIF setup steps](#set-up-workload-identity-federation-in-gcp).
   - **Attached Service Account**. Run each EMQX node on a Compute Engine instance in the project that contains the target Bigtable instance and table. Attach a service account with IAM permission to access the target resources and use an OAuth access scope that allows Bigtable access, such as `cloud-platform`. EMQX retrieves the project ID and access token from instance metadata. This method requires no additional authentication fields in the Connector.

   For the separate WIF token connection, starting in EMQX 6.3.3, use **Enable TLS** in the Workload Identity Federation initial token configuration to control TLS for requests to the OIDC token endpoint. TLS and server certificate verification are enabled by default. Supply the issuing CA for a private-CA certificate. Subsequent requests to Google token endpoints verify server certificates using the node-wide outbound CA trust store.

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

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

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

## Advanced Settings

This section describes common advanced settings for the Bigtable connector and Sink.

### Connector Advanced Settings

| Field | Description | Default Value |
| --- | --- | --- |
| **Connection Pool Size** | Number of connections in the connection pool for Bigtable. | `8` |
| **Connect Timeout** | Timeout for establishing a connection to Bigtable. | `5s` |
| **Start Timeout** | Timeout for starting the connector. | `5s` |
| **Health Check Interval** | Interval for checking the health of the Bigtable connection. | `15s` |
| **Health Check Timeout** | Timeout for connector health checks. | `60s` |

### Sink Advanced Settings

| Field | Description | Default Value |
| --- | --- | --- |
| **Buffer Pool Size** | Number of buffer worker processes used to process and send data to Bigtable. | `16` |
| **Dispatch Strategy** | Strategy for dispatching requests to buffer workers. The default strategy dispatches requests by MQTT client ID. | `Per Client ID` |
| **Request TTL** | Maximum time a request can stay valid after entering the buffer. If the request expires before it is sent or acknowledged, it is considered expired. | `45s` |
| **Health Check Interval** | Interval for checking the health of the Bigtable connection. | `15s` |
| **Health Check Interval Jitter** | Random jitter added to the health check interval. | `0ms` |
| **Health Check Timeout** | Timeout for connector health checks. | `60s` |
| **Max Buffer Queue Size** | Maximum buffer queue size for each buffer worker. | `256MB` |
| **Batch Size** | Maximum number of records to write in one batch. Set it to `1` to disable batching. | `1000` |
| **Query Mode** | Request mode. In asynchronous mode, writing to Bigtable does not block MQTT message publishing. | `Async` |
| **Inflight Window** | Maximum number of in-flight requests in asynchronous mode. Set it to `1` to limit asynchronous concurrency. Ordering also depends on dispatch, retries, and destination behavior. | `100` |

Connection pool size is per EMQX node. Tune it together with the buffer pool, dispatch strategy, batch size, and inflight window. Validate the settings with a workload representative of your cluster.
