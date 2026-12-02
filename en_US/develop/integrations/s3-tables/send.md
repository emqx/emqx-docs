---
description: "Map MQTT JSON fields to an Iceberg table, then query the inserted row in Athena. This integration uses an S3 table bucket, not an ordinary S3 object bucket."
---

# Store MQTT Messages in Amazon S3 Tables

Map MQTT JSON fields to an Iceberg table, then query the inserted row in Athena. This integration uses an S3 table bucket, not an ordinary S3 object bucket.

## Before You Begin

- Use an EMQX Enterprise 6.3 deployment and an account that can manage **Integration -> Connectors** and **Integration -> Rules**.
- Prepare an S3 table bucket, namespace, Iceberg table, and access to query it with Athena. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

### EMQX Concepts

- [Rule Engine](../../data-integration/rules.md): Understand how rules define the logic for extracting and transforming data from MQTT messages.
- [Data Integration](../../data-integration/data-bridges.md): Understand the concept of connectors and sinks in EMQX data integration.

#### AWS Concepts

If you're new to AWS S3 Tables, review the following key terms:

- **EC2**: AWS’s virtual machine service (compute instances).
- **IAM**: AWS Identity and Access Management; an instance role can issue temporary credentials to programs running on that instance.
- **IMDSv2**: EC2’s Instance Metadata Service v2 for retrieving metadata/temporary credentials; token-based and more secure.
- **Table Bucket**: A specialized S3 bucket used for storing Iceberg-based table data and metadata in S3 Tables.
- **Amazon Athena**: A serverless query engine that lets you run SQL queries directly on data stored in Amazon S3. Athena supports standard SQL syntax, including Data Definition Language (DDL) statements such as `CREATE TABLE` to define schema and structure for querying.
- **Catalog**: A metadata container in Athena that organizes databases (namespaces) and tables.
- **Database (Namespace)**: A logical group of tables under a catalog.
- **Iceberg Table**: A high-performance, transactional table format for data lakes. It supports schema evolution, partition pruning, and time travel queries.

### Deployment Prerequisites and Credential Sources

The S3 Tables connector supports two ways to obtain credentials. Choose based on your EMQX deployment environment:

- **Option 1: Manually configure access keys**
  When [creating a connector](#create-a-connector), you need to provide the **Access Key ID** and **Secret Access Key**. These credentials must have the required permissions for the target S3 Tables and Athena. Suitable for local/container/Kubernetes/non-AWS clouds, or EC2 without an attached instance role.

  To create and manage access keys for an IAM user, see the [AWS documentation on managing access keys](https://docs.aws.amazon.com/IAM/latest/UserGuide/id_credentials_access-keys.html).

- **Option 2: Automatically obtain temporary credentials (EC2 only)**
  If EMQX runs on an AWS EC2 instance and the instance has an attached IAM role with the necessary permissions, you can leave **Access Key ID** and **Secret Access Key** blank in the connector. EMQX will use IMDSv2 API to fetch temporary credentials associated with that role.

  To learn how to assign an IAM role to an EC2 instance, see the [AWS documentation on IAM roles for Amazon EC2](https://docs.aws.amazon.com/IAM/latest/UserGuide/id_roles_use_switch-role-ec2.html).

**Note**

- Ensure the instance role has sufficient permissions to the target S3 Tables (bucket/table) and Athena; otherwise, **Test Connectivity** may fail.
- It’s recommended to use an IAM role attached to EC2 instance to manage temporary credentials; if you are not on EC2 or no role is attached, use **Option 1** and enter access keys manually.

### Prepare an S3 Tables Bucket

Before creating a Sink in EMQX, you need to prepare the destination of MQTT data in AWS S3 Tables, including:

- A Table Bucket to store the actual data files.
- A Namespace to logically group related tables.
- An Iceberg-based Table to receive structured MQTT data.

1. Log in to the AWS Management Console.

1. Go to the S3 service. In the left navigation pane, click **Table buckets**.

1. Click **Create table bucket**. Enter a name for your table bucket (e.g., `mybucket`) and click **Create table bucket**.

1. After the bucket is created, click on it to go the the Tables list.

1. Click **Create table with Athena**. A pop-up should appear asking for the namespace.

1. Select **Create a namespace**. Provide a namespace name and confirm creation.

1. After the namespace is created, continue by clicking **Create table with Athena** again.

1. Define your Iceberg table schema:

   - Click **Query table with Athena**. In the **Query editor**:

     - Select your Catalog (e.g., `s3tablescatalog/mybucket`, if your bucket is named `mybucket`) from the **Catalog** selector.
     - Select the namespace you've just created from the **Database** selector.

   - Execute the following DDL to create your table and ensure the table type is set to `ICEBERG`.  For example:

     ```sql
     CREATE TABLE testtable (
       c_str string,
       c_long int )
     TBLPROPERTIES ('table_type' = 'ICEBERG');
     ```

     This defines an Iceberg-based table that will be used to store structured MQTT data from EMQX.

9. Verify the table. To ensure the table has been successfully created and is currently empty, run:

   ```sql
   select * from testtable
   ```

   **Make sure the correct Catalog and Database (namespace) are selected in Athena before executing any SQL. This ensures the table is created in the intended S3 Table Bucket.**

## Create a Connector

1. Go to the Dashboard **Integration** -> **Connector** page.
2. Click the **Create** button in the top right corner.
3. Select **S3 Tables** as the connector type and click next.
4. Enter a name for the connector. The name must start with a letter or number and can contain letters, numbers, hyphens, or underscores. In this example, enter `my-s3-tables`.
5. Provide the required connection details:
   - **S3Tables ARN**: Enter the Amazon Resource Name (ARN) of your S3 Table Bucket. You can find this in the Table buckets section in the AWS Console.
   - **Access Key ID and Secret Access Key** (optional):
     - **Manual configuration:** Enter AWS credentials associated with an IAM user or role that has permission to access S3 Tables and Athena.
     - **Automatic retrieval:** If EMQX is deployed on an AWS EC2 instance and the instance is associated with an IAM role that has the required permissions, you can leave this field blank. EMQX will automatically obtain temporary credentials through IMDSv2. See [Deployment Prerequisites and Credential Sources](#deployment-prerequisites-and-credential-sources) for details.
   - **Enable TLS**: TLS is enabled by default when connecting to S3 Tables. For detailed TLS connection options, see [TLS for External Resource Access](../../../guides/network/overview.md#tls-for-external-resource-access).
   - **Health Check Timeout**: Specify the timeout duration for the connector to perform automatic health checks on its connection with S3 Tables.
7. Use the default values for the remaining settings.
8. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can connect to the S3 Tables service.
9. Click the **Create** button at the bottom to complete the connector creation.

## Create a Rule with Amazon S3 Tables Sink

1. Go to the Dashboard **Integration** -> **Rules** page.

2. Click the **Create** button in the top right corner.

3. Enter the rule ID `my_rule`, and input the following rule SQL in the SQL editor:

   ```sql
   SELECT
     payload.str as c_str,
     payload.int as c_long
   FROM
       "t/#"
   ```

   Use [the Dashboard SQL test](../rules/create.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

   **Ensure that the output fields match the schema defined in your Iceberg table. If a required column is missing or misnamed, data may fail to append to the table.**

4. Add an action, select `S3 Tables` from the **Action Type** dropdown list, keep the action dropdown as the default `create action` option, or choose a previously created S3 Tables action from the action dropdown. Here, create a new Sink and add it to the rule.

5. Provide a Sink name and an optional description.

6. Select the `my-s3-tables` connector created earlier from the **Connector** dropdown. Alternatively, click the **Create** button next to the dropdown to quickly define a new connector. Refer to [Create a Connector](#create-a-connector) for the required configuration parameters.

7. Configure the Sink settings:

   - **Namespace**: The namespace where your table resides. If it includes multiple segments, use dot notation (e.g., `my.name.space`).
   - **Table**: The name of the Iceberg table to append data to (e.g., `testtable`).
   - **Max Records**: The maximum number of records to batch before writing to S3. Once reached, the batch is flushed and uploaded immediately.
   - **Time Interval**: The maximum time (in milliseconds) to wait before flushing data, even if the record count has not reached the Max Records threshold.
   - **Data File Format**: Defines the format of the data file used to store batched MQTT messages in S3. Supported values:
     - `avro`: (Default) Stores records in Avro format, which is row-based and ideal for streaming data and evolving schemas.
     - `parquet`: Stores records in Apache Parquet format, which is column-based and optimized for analytical queries over large datasets.

8. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](../delivery.md#fallback-actions) for more details.

9. Expand **Advanced Settings** and configure the advanced setting options as needed (optional). For more details, refer to [Advanced Settings](#advanced-settings).

10. Use the default values for the remaining settings. Click the **Create** button to complete the Sink creation. After successful creation, the page will return to the rule creation, and the new Sink will be added to the rule actions.

11. Back on the rule creation page, confirm that the Sink appears in **Action Outputs**, then click **Save**.

## Verify Delivery

On the MQTT client machine, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"str":"s3-tables-001","int":123}'
```

Wait for the Sink's **Time Interval** or **Max Records** flush. In Athena, select the configured table bucket catalog and namespace, then run:

```sql
SELECT c_str, c_long FROM testtable WHERE c_str = 's3-tables-001';
```

Expect a row with `c_str = s3-tables-001` and `c_long = 123`. Check schema and column types if uploads succeed but appends fail.

## Advanced Settings

| Field Name                       | Description                                                  | Default Value   |
| -------------------------------- | ------------------------------------------------------------ | --------------- |
| **Min Part Size**                | The minimum part size for multipart uploads.<br/>Uploaded data will be accumulated in memory until this size is reached. | `5` MB          |
| **Max Part Size**                | The maximum part size for multipart uploads.<br/>S3 uploader won't try to upload parts larger than this size. | `5` GB          |

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at s3-tables. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](../delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
