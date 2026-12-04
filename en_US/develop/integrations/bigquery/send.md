---
description: "Select MQTT fields that match a BigQuery table, insert rows through a Sink, and query the payload to confirm delivery."
---

# Store MQTT Messages in BigQuery

Select MQTT fields that match a BigQuery table, insert rows through a Sink, and query the payload to confirm delivery.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare a Google Cloud project, dataset, table, and a service account authorized to write the table. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Prepare BigQuery

Complete the setup for one authentication method, then create the dataset and table.

### Create Service Account Key in GCP

If you use **Service Account JSON** authentication, create a service account in Google Cloud and generate a key in JSON format.

1. Create a [Service Account](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount) in your GCP account.  Ensure that the Service Account has the necessary permissions to access the datasets and tables you will use. For example, by granting the "BigQuery Data Editor" role to read and write the required datasets or tables, or at least ensuring it has read/write access to their data.

2. Click the email address for the service account you created.

3. Click the **Key** tab. In the **Add key** drop-down list, select **Create new key** to create a Service Account key for that account and download it in JSON format.

   **Keep the downloaded Service Account key file secure, as it will be used later to authenticate EMQX with BigQuery.**

### Set Up Workload Identity Federation in GCP

Workload Identity Federation (WIF) allows EMQX to access GCP resources without a long-lived service account key file. Instead, EMQX exchanges a token from your external identity provider (such as Microsoft Azure) for a temporary GCP token via GCP's Security Token Service, then uses it to impersonate a GCP service account. Token renewal is handled automatically.

To use WIF, complete the following in your GCP project before creating the connector.

1. In the Google Cloud console, go to **IAM & Admin** -> **Workload Identity Federation**, create a workload identity pool, and note the **Pool ID** and **Project Number**.

2. Add a provider to the pool and note the **Provider ID**. For OIDC-based authentication, obtain the OAuth 2.0 client credentials (client ID, client secret, and token endpoint URI) from your external identity provider.

3. Grant the workload identity pool permission to impersonate the GCP service account with access to your BigQuery datasets and tables. The service account email is required when configuring the connector.

   **See [Configure Workload Identity Federation](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers) for detailed instructions.**

**Example: Microsoft Azure (Entra ID)**

In [Microsoft Entra ID](https://portal.azure.com/), register an application that exposes an API and create a client secret for it. Use the following values when configuring the connector:

| Connector field | Value |
|---|---|
| **Endpoint URI** | `https://login.microsoftonline.com/<tenant-id>/oauth2/v2.0/token` |
| **OAuth Client ID** | The Application (client) ID GUID |
| **OAuth Client Secret** | The client secret generated for the application |
| **OAuth Request Scope** | `api://<application-id>/.default` |

**Note**

Request the scope for the target application. The resulting token’s `aud` claim must satisfy the audience configured for the GCP WIF provider. See the [OAuth 2.0 client credentials flow](https://learn.microsoft.com/en-us/entra/identity-platform/v2-oauth2-client-creds-grant-flow) in the Microsoft documentation for details.

When granting the Service Account access to the WIF pool, match the Subject to your provider's `google.subject` attribute mapping; when it maps `assertion.oid`, use the service principal's **Object ID**, not its Application ID. The Object ID is visible on the application's Overview page in the Azure portal under **Enterprise applications**.

### Attached Service Account Prerequisites

To use **Attached Service Account** authentication, EMQX must run on a GCP Compute Engine instance with an attached service account. Make sure the instance's OAuth access scopes allow access to BigQuery. Google recommends using the `cloud-platform` scope (`https://www.googleapis.com/auth/cloud-platform`) and restricting the service account's permissions through IAM roles. The service account must have permission to access the target BigQuery datasets and tables. For more information, see [Service accounts](https://cloud.google.com/compute/docs/access/service-accounts) in the Google Cloud documentation.

In a cluster, every node using attached credentials must run on an appropriately configured Compute Engine instance. This supplies the default project; the Sink's **Project ID** can select another target project when the identity has permission there.

When the connector starts, EMQX automatically retrieves the GCP project ID and an access token from the instance metadata endpoint. You do not need to upload a service account key file.

### Create and Manage Datasets and Tables in GCP

Before configuring the BigQuery data integration on EMQX, you must create the required datasets and tables in GCP.

1. In the Google Cloud console, go to the **BigQuery** -> **Studio** page. For detailed instructions, see [Load and query data](https://cloud.google.com/bigquery/docs/quickstarts/load-data-console) quickstart guide.

   **The Service Account you plan to use must have write permissions for the target table in the dataset.**

2. In the **Explorer** pane, click the kebab icon (⋮), then select **Create dataset**. Define a name for your dataset and click **Create dataset**.

3. After the dataset is created, click on it in the **Explorer** pane, then click **(+) Create table**.

   - Set the source as "Empty Table".

   - Provide a table name.

   - Define the table schema. For example, click the **Edit as text** toggle, and paste the following schema definition into the text field.

     ```
     clientid:string,payload:bytes,topic:string,publish_received_at:timestamp
     ```

   - Click **Create table** to complete the setup.

4. Configure permissions to allow EMQX to write data:

   - Select the dataset and click **Share**.
   - Add your Service Account email as a principal.
   - Assign appropriate roles, such as:
     - "BigQuery Data Viewer" (read access) for the dataset
     - "BigQuery Data Editor" on the target dataset or table

5. Once the table is created, you can verify it by running a query:

   - Click the table, then click **Query**.

   - Run a simple SQL statement to check that the table is accessible:

     ```sql
     SELECT * FROM `my_project.my_dataset.my_tab` LIMIT 1000
     ```

## Create a BigQuery Connector

1. Go to the EMQX Dashboard and click **Integration** -> **Connector**.
2. Click **Create** in the top right corner of the page, select **BigQuery** on the connector selection page, and click **Next**.
3. Enter a name and description, such as `my_bigquery`. The name is used to associate the BigQuery Sink with the connector and must be unique within the cluster.
4. Select one of the following authentication methods from the **Authentication** list and configure the corresponding fields:
   - **Service Account JSON**: Upload the Service Account credentials in JSON format that you exported in [Create Service Account Key in GCP](#create-service-account-key-in-gcp).
   - **Workload Identity Federation (WIF)**: Fill in the following fields. This method does not use a service account JSON file. See [Set Up Workload Identity Federation in GCP](#set-up-workload-identity-federation-in-gcp) for prerequisites.
     - **GCP Project ID**: The Project ID for the resource being accessed by the connector.
     - **GCP Project Number**: The Project Number for the resource being accessed by the connector.
     - **Service Account Email**: The email of the service account that will be impersonated.
     - **Workload Identity Pool ID**: The ID of the Workload Identity Pool used in the WIF token exchange.
     - **Workload Identity Provider ID**: The ID of the Workload Identity Provider used in the WIF token exchange.
     - Under **Initial Token Configuration**, select the credential type and fill in the corresponding fields. Currently, only **OIDC with Client Credentials Grant Type** is supported:
       - **Endpoint URI**: The OAuth Token Endpoint URI from the OIDC provider.
       - **OAuth Client ID**: The client ID used to request a token from the OAuth server.
       - **OAuth Client Secret**: The client secret used to request a token from the OAuth server.
       - **OAuth Request Scope**: The `scope` to provide when requesting the OAuth access token, if required by your provider.
   - **Attached Service Account**: No additional fields are required. EMQX automatically retrieves the GCP project ID and an access token from the instance metadata endpoint. See [Attached Service Account Prerequisites](#attached-service-account-prerequisites) for prerequisites.
5. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can connect to the BigQuery server.
6. Click the **Create** button at the bottom to complete the creation of the connector. In the pop-up dialog, you can click **Back to Connector List** or click **Create Rule** to continue creating a rule with Sink to specify the data to be forwarded to BigQuery. For detailed steps, see [Create a Rule with BigQuery Sink](#create-a-rule-with-bigquery-sink).

Starting in EMQX 6.3.3, use **Enable TLS** in the Workload Identity Federation initial token configuration to control TLS for requests to the OIDC token endpoint. TLS and server certificate verification are enabled by default. Supply the issuing CA for a private-CA certificate. Subsequent requests to Google token endpoints verify server certificates using the node-wide outbound CA trust store.

## Create a Rule with BigQuery Sink

1. Go to EMQX Dashboard, and click **Integration** -> **Rules**.

2. Click **Create** on the top right corner of the page.

3. Enter `my_rule` as the rule ID.

4. Set the rules in the **SQL Editor**. Here if you want to save the MQTT messages under topic `t/bq`  to BigQuery, you can use the SQL syntax below.

   Note: If you want to specify your own SQL syntax, make sure that the `SELECT` part includes all fields required by the payload template in the Sink.

   ```sql
   SELECT
     clientid,
     topic,
     base64_encode(payload) AS payload,
     timestamp/1000 AS publish_received_at
   FROM
     "t/bq"
   ```

   **Note**

   Be sure to select only the fields that are columns in your BigQuery table, otherwise BigQuery will not recognize unknown fields.

   Use [the Dashboard SQL test](../rules/create.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

5. Click the **Add Action** button to define an action that will be triggered by the rule. Select `BigQuery` from the **Type of Action** dropdown list so that EMQX will send the data processed by the rule to BigQuery.

6. Keep the **Action** dropdown box with the value `Create Action`. Or, you also can select a BigQuery Sink previously created. In this demonstration, you create a new Sink and add it to the rule.

7. In the **Name** field, enter a name for the Sink. The name should be a combination of upper/lower case letters and numbers.

8. Select the `my_bigquery` just created from the **Connector** dropdown box. You can also create a new Connector by clicking the button next to the dropdown box. For the configuration parameters, see [Create a Connector](#create-a-bigquery-connector).

9. Configure the following BigQuery resource parameters:
   - **Project ID** (optional): Enter the ID of the GCP project that contains the target dataset and table. If specified, this value overrides the project ID extracted from the selected connector's authentication configuration and applies only to this Sink. If left empty, EMQX uses the project ID obtained from the authentication configuration.
   - **Dataset** and **Table**: Enter the dataset and table names you created in [Create and Manage Datasets and Tables in GCP](#create-and-manage-datasets-and-tables-in-gcp), respectively.

10. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](../delivery.md#fallback-actions) for more details.

11. **Advanced settings (optional)**: Configure the advanced setting options as needed (optional). For more details, refer to [Advanced Settings](#advanced-settings).

12. If the Sink form provides **Test Connectivity**, use it to check the connection.

13. Click the **Create** button to complete the Sink configuration and you will see the new Sink appear under the **Action Outputs** tab.

14. Back on the **Create Rule** page, click **Create** to create the rule.

## Verify Delivery

On the MQTT client machine, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/bq' -m '{"test_id":"bigquery-001","temperature":25.6}'
```

In BigQuery Studio, replace the project and dataset, then run:

```sql
SELECT clientid, topic, CAST(payload AS STRING) AS message, publish_received_at
FROM `my_project.my_dataset.my_tab`
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

Confirm `topic = t/bq` and `bigquery-001` in `message`. The rule Base64-encodes the payload for the BigQuery BYTES input; the query decodes the stored bytes to readable text.

## Advanced Settings

The Sink defaults to a **Batch Size** of `1000` records. Tune the batch size and batch time together when balancing insertion latency and request volume. See [batching](../delivery.md#batching) and [buffer and expiry settings](../delivery.md#buffers-and-expiry).

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at bigquery. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](../delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
