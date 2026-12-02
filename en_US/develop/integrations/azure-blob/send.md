---
description: "Write MQTT payloads to blobs in the iot-data container, then download a blob and compare its content."
---

# Store MQTT Messages in Azure Blob Storage

Write MQTT payloads to blobs in the `iot-data` container, then download a blob and compare its content.

## Before You Begin

- Use an EMQX Enterprise 6.3 deployment and an account that can manage **Integration -> Connectors** and **Integration -> Rules**.
- Prepare an Azure Storage account, a private container, and its account key. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

### Create a Container in Azure Storage

1. To access Azure Storage, you'll need an Azure subscription. If you don't already have a subscription, create a [free account](https://azure.microsoft.com/free/) before you begin.

2. All access to Azure Storage takes place through a storage account. For this quickstart, create a storage account using the [Azure portal](https://portal.azure.com/), Azure PowerShell, or Azure CLI. For help creating a storage account, see [Create a storage account](https://learn.microsoft.com/en-us/azure/storage/common/storage-account-create).

3. To create a container in the Azure portal, navigate to your new storage account in the Azure portal. In the left menu for the storage account, scroll to the Data storage section, then select Containers. Select the + **Container** button, use `iot-data` as a name for your new container, and click **Create** to create the container.

4. Navigate to **Security+Networking** -> **Access keys** in the storage account, and copy the **Key**. You will need this key to configure the Sink in EMQX.

## Create a Connector

1. Go to the Dashboard **Integration** -> **Connector** page.
2. Click the **Create** button in the top right corner.
3. Select **Azure Blob Storage** as the connector type and click next.
4. Enter the connector name, a combination of upper and lowercase letters and numbers. Here, enter `my-azure`.
5. Enter the connection information.
   - **Account Name**: Your Storage Account name
   - **Account Key**: Your Storage Account key from previous step
6. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can connect to the Azure Storage.
7. Click the **Create** button at the bottom to complete the connector creation.

## Create a Rule with Azure Blob Storage Sink

1. Go to the Dashboard **Integration** -> **Rules** page.

2. Click the **Create** button in the top right corner.

3. Enter the rule ID `my_rule`, and input the following rule SQL in the SQL editor:

   ```sql
   SELECT
     *
   FROM
       "t/#"
   ```

   Use [the Dashboard SQL test](../rules/create.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

4. Add an action, select `Azure Blob Storage` from the **Action Type** dropdown list, keep the action dropdown as the default `create action` option, or choose a previously created Azure Blob Storage action from the action dropdown. Here, create a new Sink and add it to the rule.

5. Enter the Sink's name and description.

6. Select the `my-azure` connector created earlier from the connector dropdown. You can also click the create button next to the dropdown to quickly create a new connector in the pop-up box. The required configuration parameters can be found in [Create a Connector](#create-a-connector).

7. Set the **Container** by entering `iot-data`.

8. Select the **Upload Method**. The differences between the two methods are as follows:

   - **Direct Upload**: Each time the rule is triggered, data is uploaded directly to Azure Blob Storage according to the preset object key and content. This method is suitable for storing binary or large text data. However, it may generate a large number of files.
   - **Aggregated Upload**: This method packages the results of multiple rule triggers into a single file (such as a CSV file) and uploads it to Azure Blob Storage, making it suitable for storing structured data. It can reduce the number of files and improve write efficiency.

   The configuration parameters differ for each method. Please configure according to the selected method:

   :::: tabs type

   ::: tab Direct Upload

   Direct Upload requires configuring the following fields:

   - **Blob Name**: Defines the object's location to be uploaded to the container. It supports placeholders in the format of `${var}` and can use `/` to specify storage directories. It's also necessary to set the object's suffix for management and differentiation. Here, enter `msgs/${clientid}_${timestamp}.json`, where `${clientid}` is the client ID and `${timestamp}` is the timestamp of the message. Two messages with the same client ID and timestamp can still collide; use a unique identifier when each message needs a distinct object.
   - **Object Content**: By default, this is in JSON text format containing all fields. It supports placeholders in the format of `${var}`. Here, enter `${payload}` to use the message body as the object content. The storage format of the object depends on the format of the message body, supporting compressed files, images, or other binary formats.

   :::

   ::: tab Aggregate Upload

   Aggregate Upload requires configuring the following parameters:

   - **Blob Name**: Used to specify the storage path of the object. The following variables can be used:

     - **`${action}`**: Action name (required).
     - **`${node}`**: Name of the EMQX node performing the upload (required).
     - **`${datetime.{format}}`**: Start date and time of the aggregation, with the format specified by the `{format}` string (required):
       - **`${datetime.rfc3339utc}`**: RFC3339 date and time in UTC format.
       - **`${datetime.rfc3339}`**: RFC3339 date and time in local time zone format.
       - **`${datetime.unix}`**: Unix timestamp.
     - **`${datetime_until.{format}}`**: End date and time of the aggregation, with format options as above.
     - **`${sequence}`**: Sequence number for aggregated uploads within the same time interval (required).

     Note that if all placeholders marked as required are not used in the template, these placeholders will be automatically added to the Blob Name as path suffixes to avoid duplication. All other placeholders are considered invalid.

   - **Aggregation Type**: Defines the format of the data file used to store batched MQTT messages in Azure Storage. Supported values:

      - `CSV`: Data will be written to Azure Blob Storage in comma-separated CSV format.

      - `JSON Lines`: Data will be written to Azure Blob Storage in [JSON Lines](https://jsonlines.org/) format.

      - `parquet`: Data will be written to Azure Blob Storage in [Apache Parquet](https://parquet.apache.org/) format, which is column-based and optimized for analytical queries over large datasets.

        > For detailed configuration options, including schema definition, compression, and row group settings, see [Parquet Format Options](#parquet-format-options).

   - **Column Order** (for `CSV`): Adjust the order of rule result columns through a dropdown selection. The generated CSV file will first be sorted by the selected columns, with unselected columns sorted alphabetically following the selected columns.

   - **Max Records**: When the maximum number of records is reached, the aggregation of a single file will be completed and uploaded, resetting the time interval.

   - **Time Interval**: When the time interval is reached, even if the maximum number of records has not been reached, the aggregation of a single file will be completed and uploaded, resetting the maximum number of records.

   :::

   ::::

10. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](../delivery.md#fallback-actions) for more details.

11. Expand **Advanced Settings** and configure the advanced setting options as needed (optional). For more details, refer to [Advanced Settings](#advanced-settings).

12. Use the default values for the remaining settings. Click the **Create** button to complete the Sink creation. After successful creation, the page will return to the rule creation, and the new Sink will be added to the rule actions.

13. Back on the rule creation page, confirm the Sink appears in **Action Outputs**, then click **Save**.

### Parquet Format Options

When the **Aggregation Type** is set to `parquet`, EMQX stores aggregated rule results in the Apache Parquet format, a columnar, compressed file format optimized for analytical workloads.

#### Parquet Schema (Avro)

This option defines how MQTT message fields are mapped to the columns in the Parquet file. EMQX uses the Apache Avro schema specification to describe the structure of the Parquet data.

You can choose one of the following options:

- **Avro Schema That Lives in Schema Registry**: Use an existing [Avro schema](../data-quality/avro.md) managed in EMQX [Schema Registry](../data-quality/schema-registry.md).

  When this option is chosen, you must also specify a **Schema Name**, which identifies the schema to use for serialization.

  **Use this option if you manage schemas centrally in a registry and want consistent schema evolution across multiple systems.**

- **Avro Schema Defined**: Define the Avro schema directly within EMQX by entering the schema JSON structure in the **Schema Definition** field.

  Example:

  ```json
  {
    "type": "record",
    "name": "MessageRecord",
    "fields": [
      {"name": "clientid", "type": "string"},
      {"name": "timestamp", "type": "long"},
      {"name": "payload", "type": "string"}
    ]
  }
  ```

**Ensure that the field names and data types match the fields returned by your rule SQL. Incorrect or missing fields may cause serialization errors when writing to Parquet.**

#### Parquet Default Compression

This option specifies the compression algorithm applied to Parquet data pages within each row group. Compression helps reduce storage space and can improve I/O efficiency when querying data.

Supported values:

| Value              | Description                                                  |
| ------------------ | ------------------------------------------------------------ |
| `snappy` (default) | A balanced choice offering fast compression and decompression with good compression ratio. Recommended for most cases. |
| `zstd`             | Provides a higher compression ratio with moderate CPU usage. Ideal for large-scale analytical data or long-term storage. |
| `None`             | Disables compression. Suitable only for debugging or when compression is not desired. |

#### Parquet Max Row Group Bytes

This option specifies the maximum size (in bytes) for each Parquet row group, which is the fundamental unit of work for reading and writing data. Once the buffered data size exceeds this threshold, EMQX flushes the current row group and starts a new one.

- **Default value:** `128 MB`

Guidelines:

- **Increase the value** to improve read performance for analytical queries, especially when using Athena or Spark.
- **Reduce the value** to limit memory usage during writing or when using small datasets.

**Parquet readers load data at the row group level. Larger row groups typically reduce metadata overhead and improve analytical query performance.**

## Verify Delivery

For this first check, choose **Direct Upload**, set the content to `${payload}`, and use the key or blob name `msgs/${clientid}_${timestamp}.json`.

1. On the MQTT client machine, publish:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"azure-blob-001","temperature":25.6}'
   ```

2. Open `iot-data` in the storage console, find the new object under `msgs/`, and download it. Confirm that its content contains the test ID above. An object count or successful Action counter is not sufficient.

   For **Aggregated Upload**, wait for the configured **Time Interval** or **Max Records** threshold, download the new file, and inspect a row with the matching test ID. Select fields in the rule that match the configured file schema.

## Advanced Settings

For **Aggregated Upload**, the action resource settings default to a batch size of `100` and a batch time of `10ms`. **Max Records** and **Time Interval** in the upload mode control when EMQX finalizes a blob. See [batching](../delivery.md#batching) and [buffer and expiry settings](../delivery.md#buffers-and-expiry).

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at azure-blob. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](../delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
