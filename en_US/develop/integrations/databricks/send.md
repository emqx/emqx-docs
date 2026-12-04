---
description: "Write MQTT payloads to an S3 external location and query the JSON files from Databricks. EMQX uses the Amazon S3 connector for this path."
---

# Query MQTT Messages in Databricks

EMQX writes MQTT payloads to S3 as JSON files. This guide shows how to make those files accessible to Databricks and query a test message in a Notebook.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare a Databricks workspace, a writable S3 prefix, and a Unity Catalog external location that grants your query identity access. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Prepare an S3 External Location

This setup uses three Databricks concepts.

- A **Workspace** is where you access Databricks resources and run Notebooks.
- An **External Location** in Unity Catalog associates an S3 path with a Storage Credential. With access to the location, you can query files at that path from Databricks.
- A **Storage Credential** authorizes Databricks to access cloud storage.

1. In your AWS account, create a dedicated private bucket or prefix for this test. The examples below use `s3://emqx-docs-example/emqx-iot-data-new/`; replace `emqx-docs-example` throughout with your bucket name.
2. Grant the EMQX AWS identity permission to upload to that prefix.
3. In Databricks, go to **Catalog** > **Govern** > **External locations**.

   ![Open External locations in the Govern menu](./assets/databricks-external-locations.png)

4. Click **Create location**. Enter an **External location name**, select **S3** as the **Storage type**, enter the test S3 path in **URL**, and select a **Storage credential** that can read the path. Grant the query identity access to the location. See [Create an external location](https://docs.databricks.com/aws/en/connect/unity-catalog/cloud-storage/external-locations).

   ![Fields for creating an S3 external location](./assets/databricks-create-external-locations.png)

5. Select compute that can use this external location. Confirm the storage credential can read the path before configuring EMQX.

EMQX writes ordinary files through S3. This procedure does not create a managed Delta table or write directly into a Databricks internal workspace-storage location.

## Create a Connector

1. Go to the Dashboard **Integration** -> **Connectors** page.
2. Click the **Create** button in the top right corner.
3. Select **Amazon S3** as the connector type and click **Next**.
4. Enter a name for the connector. The name must start with a letter or number and can contain letters, numbers, hyphens, or underscores. In this example, enter `my-databricks`.
5. Enter the connection information:
   - **Host**: Enter the S3 endpoint for the AWS region where the target S3 bucket is located, formatted as `s3.{region}.amazonaws.com`.
   - **Port**: Enter `443` and enable TLS.
   - **Access Key ID** and **Secret Access Key**: Enter the AWS access credentials for the identity granted upload access in [Prepare an S3 External Location](#prepare-an-s3-external-location).
6. Use the default values for the remaining settings.
7. Before clicking **Create**, you can click **Test Connectivity** to verify that EMQX can connect to the S3 service.
8. Click the **Create** button to complete the connector setup. A **Created Successfully** dialog appears asking whether to create a rule now. Click **Create Rule** to proceed directly to rule creation with the connector pre-selected, or click **Back To Connector List** to return and create a rule later.

## Create a Rule with Amazon S3 Sink

1. If you clicked **Create Rule** in the previous step, the **Add Action** panel opens automatically with **Type of Action** set to `Amazon S3` and the connector pre-selected. Skip to step 5. Otherwise, go to the Dashboard **Integration** -> **Rules** page, click **Create** in the top right corner.

2. Enter a rule ID and input the following rule SQL in the SQL editor:

   ```sql
   SELECT
     *
   FROM
       "t/#"
   ```

   Use [the Dashboard SQL test](../rules/create.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

3. Click **+ Add Action** on the right. In the **Add Action** panel, select `Amazon S3` from the **Type of Action** dropdown, keeping the **Action** dropdown at the default `Create Action` value.

4. Select the `my-databricks` connector created earlier from the **Connectors** dropdown. You can also click the create button next to the dropdown to quickly create a new connector in the pop-up box. The required configuration parameters can be found in [Create a Connector](#create-a-connector).

5. Enter a name and optional description for the Sink.

6. Set the **Bucket** by entering `emqx-docs-example`. This field also supports `${var}` format placeholders, but ensure the corresponding bucket exists in S3.

7. Keep objects private and use the bucket's configured access controls. If the bucket uses **Bucket owner enforced**, clear the **ACL** field.

8. Select the **Upload Method**:

   - **Direct Upload**: Each time the rule is triggered, data is uploaded directly to S3 according to the preset object key and content. This method is suitable for storing binary or large text data.
   - **Aggregated Upload**: This method packages the results of multiple rule triggers into a single file (such as a CSV file) and uploads it to S3, making it suitable for storing structured data. It can reduce the number of files and improve write efficiency.

   The configuration parameters differ for each method. Please configure according to the selected method:

   :::: tabs type

   ::: tab Direct Upload

   Direct Upload requires configuring the following fields:

   - **Object Key**: Defines the object's location to be uploaded to the bucket. It supports placeholders in the format of `${var}` and can use `/` to specify storage directories. Here, enter `emqx-iot-data-new/${clientid}_${timestamp}.json`, where `${clientid}` is the client ID and `${timestamp}` is the timestamp of the message.
   - **Object Content**: By default, this is in JSON text format containing all fields. It supports placeholders in the format of `${var}`. Here, enter `${payload}` to use the message body as the object content.

   :::

   ::: tab Aggregate Upload

   Aggregate Upload requires configuring the following parameters:

   - **Object Key**: Used to specify the storage path of the object. The following variables can be used:

     - **`${action}`**: Action name (required).
     - **`${node}`**: Name of the EMQX node performing the upload (required).
     - **`${datetime.{format}}`**: Start date and time of the aggregation, with the format specified by the `{format}` string (required):
       - **`${datetime.rfc3339utc}`**: RFC3339 date and time in UTC format.
       - **`${datetime.rfc3339}`**: RFC3339 date and time in local time zone format.
       - **`${datetime.unix}`**: Unix timestamp.
     - **`${datetime_until.{format}}`**: End date and time of the aggregation, with format options as above.
     - **`${sequence}`**: Sequence number for aggregated uploads within the same time interval (required).

   - **Aggregation Type**: Choose a format supported by your Sink and Databricks reader. For Parquet settings, see [Parquet Format Options](../s3/send.md#parquet-format-options). The following options require no Parquet schema.
     - `CSV`: Data will be written to S3 in comma-separated CSV format.
     - `JSON Lines`: Data will be written to S3 in [JSON Lines](https://jsonlines.org/) format.

   - **Column Order** (applies only when the Aggregation Type is `CSV`): Adjust the order of rule result columns through a dropdown selection.

   - **Max Records**: When the maximum number of records is reached, the aggregation of a single file will be completed and uploaded.

   - **Time Interval**: When the time interval is reached, even if the maximum number of records has not been reached, the aggregation of a single file will be completed and uploaded.

   :::

   ::::

9. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. See [Fallback Actions](../delivery.md#fallback-actions) for more details.

10. Expand **Advanced Settings** and configure the advanced setting options as needed (optional). For more details, refer to [Buffers and Expiry](../delivery.md#buffers-and-expiry).

11. Use the default values for the remaining settings. Before clicking **Create**, you can click **Test Connectivity** to verify that the Sink can connect to the S3 service.

12. Click the **Create** button to complete the Sink creation. After successful creation, the page will return to the rule creation, and the new Sink will be added to the rule actions.

13. Back on the rule creation page, click the **Save** button to complete the entire rule creation process.

## Verify Delivery

1. Use **Direct Upload**, object key `emqx-iot-data-new/${clientid}_${timestamp}.json`, and object content `${payload}` for this example.

2. On the MQTT client machine, publish:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"databricks-001","temperature":25.6}'
   ```

3. In Databricks **Workspace**, select **Create** > **Notebook**. Attach compute that can access the external location and set the cell language to **SQL**. Replace the bucket name and run the following query.

   ```sql
   SELECT * FROM json.`s3://emqx-docs-example/emqx-iot-data-new/`
   WHERE test_id = 'databricks-001';
   ```

   Confirm the row contains `temperature = 25.6`. If S3 contains the file but the query cannot read it, inspect the Databricks storage credential, external-location grants, compute access, and file format.

## Other Upload Formats

For CSV, JSON Lines, Parquet, aggregation templates, multipart sizes, and S3 credentials, see [the S3 integration](../s3/send.md). Choose a Databricks reader that matches the file format.

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at databricks. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](../delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
