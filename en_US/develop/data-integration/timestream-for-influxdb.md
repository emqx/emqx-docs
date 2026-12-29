---
description: "Write MQTT temperature and humidity readings to a Timestream for InfluxDB bucket."
---

# Send MQTT Data to Amazon Timestream for InfluxDB

Write MQTT temperature and humidity readings to a Timestream for InfluxDB bucket.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks). EMQX supports this integration starting in version 6.1.
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use a provisioned Amazon Timestream for InfluxDB **v2** instance. Collect the endpoint, port, organization, bucket, and a token that can write to that bucket. Allow EMQX through the instance security group. A private instance must be reached through its VPC. Configure TLS for the HTTPS endpoint.

### Prepare Amazon Timestream for InfluxDB

To enable EMQX to send data to your Timestream for InfluxDB instance, complete the following preparation steps in AWS.

::: tip Prerequisite

Ensure you have an AWS account with permissions to create and manage Timestream for InfluxDB resources.

:::

#### Create a Timestream for InfluxDB DB Instance

1. Sign in to the AWS Management Console and open the [Amazon Timestream for InfluxDB console](https://console.aws.amazon.com/timestream/).

2. In the upper-right corner, choose the AWS Region where you want to create the DB instance.

3. In the navigation pane, select **InfluxDB Databases**.

4. Click **Create InfluxDB database**.

5. In **Engine settings**, choose the InfluxDB engine version for your deployment.

   ::: tip Note

   The engine version affects how you later obtain the credentials required for the EMQX Connector. Be sure to select the version that matches your workload and integration needs.

   :::



6. Complete the remaining configuration steps (deployment settings, storage options, networking, logging, etc.) according to your requirements. For detailed explanations of each option, refer to: [Create an InfluxDB DB Instance](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html#timestream-for-influx-getting-started-creating-db-instance-step2).

7. After the database is created, open the instance details page to obtain the AWS-generated endpoint, such as: `c5vasdqn0b-3ksj4dla5nfjhi.timestream-influxdb.us-east-1.on.aws`. You will need this endpoint when configuring the EMQX Connector.

#### Configure Network and Security Groups

To enable EMQX to connect to your Timestream for InfluxDB instance, configure the instance’s VPC security group to permit incoming TCP connections on port 8086 from the network where EMQX is deployed. Use the following settings:

- **Protocol**: TCP
- **Port**: 8086 (the InfluxDB API port used by Timestream for InfluxDB)
- **Source**: The IP address range or security group corresponding to your EMQX deployment environment.

If EMQX is deployed in the same VPC as the Timestream for InfluxDB instance, the connection can occur through private network routes defined within the VPC. If EMQX runs outside AWS, ensure that the security group permits connections from EMQX’s external network. Additionally, verify that no outbound firewall rules in your environment block HTTPS/TCP 8086 traffic from EMQX to the Timestream endpoint.

For more details about connection requirements and security considerations, see the AWS documentation: [Connecting to an Amazon Timestream for InfluxDB DB instance](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-db-connecting.html).

#### Obtain InfluxDB Token, Organization, and Bucket

Token and credential retrieval depend on the **InfluxDB engine version** selected when creating your Timestream for InfluxDB instance.

##### Access Influx UI for InfluxDB v2 DB Instance

1. Open the **Influx UI** using the DB instance endpoint:

   ```
   https://<endpoint>:8086
   ```

   > If your DB instance is not publicly accessible, you must access the InfluxUI from a host within the same VPC (for example, via a bastion host or SSM port forwarding). See the [AWS documentation](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html) for details.

2. Log in using the master user credentials created with the DB instance.

3. Generate or retrieve a personal access token with write permissions to the target bucket.

   This is the token EMQX uses to authenticate with Timestream for InfluxDB.

   ::: tip Note

   Newly created tokens are shown only once. Be sure to copy and save them.

   :::

4. Confirm the **Organization** and **Bucket** values configured for your instance. These values must match exactly when configuring EMQX.

Refer to the AWS official documentation for detailed instructions: [Access the InfluxDB UI](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html#timestream-for-influx-getting-started-creating-db-instance-step-3).

##### Retrieve Authentication Token for **InfluxDB v3** DB Instances

InfluxDB v3 does not issue API tokens through the InfluxDB UI. Instead, AWS stores the authentication parameters, including the API token, in **AWS Secrets Manager** when the DB instance is created.

1. Open the DB cluster details page in the Timestream console. Locate the field labeled: **Authentication properties Secret manager ARN**.

   This ARN points to the Secrets Manager entry that contains the credentials EMQX will use.

2. Go to **AWS Secrets Manager** -> **Secrets** and search for the secret name shown (e.g., `READONLY-InfluxDB-auth-parameters-<cluster-id>`).

3. Open the secret and switch to the **Plaintext** view to retrieve the secret contents.


<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Amazon Timestream** and name the Connector `docs_timestream_influxdb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | Timestream for InfluxDB endpoint and port, for example `<endpoint>:8086` |
   | Version of InfluxDB | Select `v2` for this example. For `v3`, enter the v3 token and the database name specified when you created the instance. |
   | Token | For v2, use a token with write access to the target bucket. For v3, use the `token` value from AWS Secrets Manager. |
   | Organization / Bucket | For v2 only. Use the exact values from your instance. |
   | Database Name | For v3 only. Use the database name specified when creating the instance. |
   | TLS | Enable for the HTTPS endpoint |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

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
4. Select **Line Protocol** for the data format, set **Time Precision** to `millisecond`, and enter the template below. The `i` suffix stores `precip` as an integer. For other ways to define the write template, see [Configure Data Format](#configure-data-format).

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

### Verify Writes to InfluxDB v2

In the InfluxDB v2 UI, open **Data Explorer**. Select the bucket configured on the connector, the `sensor_data` measurement, and `device=docs-timestream-influxdb-001`. Use a time range that includes this test. Confirm fields `temp=36.5`, `hum=70`, and `precip=12`.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

### Verify Writes to InfluxDB v3

InfluxDB v3 does not use a UI for data browsing. Use the InfluxDB v3 SQL Query API to verify the ingested data.

Use the host and port of your instance’s v3 query endpoint. If the instance uses a private CA, supply its certificate with `--cacert`.

```bash
curl -G "https://<v3-query-host>:<port>/api/v3/query_sql" \
  --header "Authorization: Bearer <your-token>" \
  --data-urlencode "db=<your-database-name>" \
  --data-urlencode "q=SELECT * FROM sensor_data" \
  --data-urlencode "format=jsonl"
```

Expected output contains:

```json
{"temp":36.5,"hum":70,"precip":12,"device":"docs-timestream-influxdb-001","region":"us-east"}
```

A successful response returns the inserted data in **JSONL** format.

Refer to the InfluxDB [API documentation](https://docs.influxdata.com/influxdb3/core/api/v3/#tag/Quick-start) for more query examples.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Confirm v2, the exact organization and bucket, token permissions, and the Data Explorer time range. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.


## Configure Data Format

Select **Data Format** as `JSON` or `Line Protocol` for how EMQX should serialize data before writing it to Timestream for InfluxDB instance.

### JSON Format

Use **JSON** format when you prefer structured configuration fields. You need to define structured fields that EMQX automatically converts into InfluxDB line protocol.

- **Measurement**: Specifies the measurement name, for example, `sensor_data`.

  It also supports placeholders, for example:

  - `${topic}`
  - `${payload.measurement}`

- **Timestamp**: (optional) A numeric or placeholder timestamp. If omitted, EMQX uses server time.

  Examples:

  - `${timestamp}`
  - `${payload.ts}`

- **Fields**: Each field is a key–value pair. All key values can be variables or placeholders, and you can also follow the [InfluxDB line protocol](https://docs.influxdata.com/influxdb/v2.5/reference/syntax/line-protocol/) to set them.

  Examples:

  | Key   | Value               |
  | ----- | ------------------- |
  | temp  | `${payload.temp}`   |
  | hum   | `${payload.hum}`    |
  | count | `${payload.count}i` |

  > **Batch Setting:**
  > For large field lists (hundreds of fields), you may import them via CSV; refer to [Batch Setting](#batch-setting).

- **Tags**: Tags must always be strings and are used for indexing or fast queries.

  Examples:

  | Key    | Value         |
  | ------ | ------------- |
  | device | `${clientid}` |
  | region | `us-east`     |

### Line Protocol

Use Line Protocol when you want full control over the final write syntax. Enter a template in the **Write Syntax** box, following the [InfluxDB line protocol](https://docs.influxdata.com/influxdb/v2.3/reference/syntax/line-protocol/) syntax:

```
<measurement>[,<tag-key>=<tag-value>...] <field-key>=<field-value>[,<field-key>=<field-value>...] <timestamp>
```

For example:

```bash
sensor_data,device=${clientid},region=us-east temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
```

**In this example:**

- `sensor_data` represents the measurement.
- `device` and `region` represent tags.
- `temp`, `hum`, and `precip` represent fields.
- `${timestamp}` represents the timestamp and is replaced at runtime.

::: tip

- To write a signed integer type value to InfluxDB 1.x or 2.x, add `i` as the type identifier after the placeholder, for example, `${payload.int}i`. See also [InfluxDB 1.8 write integer value](https://docs.influxdata.com/influxdb/v1.8/write_protocols/line_protocol_reference/#write-the-field-value-1-as-an-integer-to-influxdb).
- To write an unsigned integer type value to InfluxDB 1.x or 2.x, add `u` as the type identifier after the placeholder, for example, `${payload.int}u`. See also [InfluxDB 1.8 write integer value](https://docs.influxdata.com/influxdb/v1.8/write_protocols/line_protocol_reference/#write-the-field-value-1-as-an-integer-to-influxdb).

:::

### Batch Setting

In InfluxDB, a data entry typically includes hundreds of fields, making the setup of data formats a challenging task. To address this, EMQX offers a feature for batch setting of fields.

When setting data formats via JSON, you can use the batch setting feature to import key-value pairs of fields from a CSV file.

1. Click the **Batch Setting** button in the **Fields** table to open the **Import Batch Setting** popup.

2. Follow the instructions to first download the batch setting template file, then fill in the key-value pairs of Fields in the template file. The default template file content is as follows:

   | Field  | Value              | Remarks (Optional)                                           |
   | ------ | ------------------ | ------------------------------------------------------------ |
   | temp   | ${payload.temp}    |                                                              |
   | hum    | ${payload.hum}     |                                                              |
   | precip | ${payload.precip}i | Append an i to the field value to tell InfluxDB to store the number as an integer. |

   - **Field**: Field key, supports constants or ${var} format placeholders.
   - **Value**: Field value, supports constants or placeholders, can append type identifiers according to the line protocol.
   - **Remarks**: Used only for notes within the CSV file, cannot be imported into EMQX.

   Note that the data in the CSV file for batch setting should not exceed 2048 rows.

3. Save the filled template file and upload it to the **Import Batch Setting** popup, then click **Import** to complete the batch setting.

4. After importing, you can further adjust the key-value pairs of fields in the **Fields** setting table.

## Advanced Configurations

Use the Sink’s **Advanced Settings** to adjust these options. In a configuration file, they are under `resource_opts`.

| Setting | Configuration key | Default | What it controls |
| --- | --- | --- | --- |
| Buffer Pool Size | `worker_pool_size` | `16` | Number of workers that buffer writes. |
| Request TTL | `request_ttl` | `45s` | Maximum time a request may remain valid after entering the buffer. |
| Health Check Interval | `health_check_interval` | `15s` | Time between checks. |
| Max Buffer Queue Size | `max_buffer_bytes` | `256MB` | Maximum buffered data per worker. |
| Batch Size | `batch_size` | `1` | Maximum records per batch. Set to `1` to send records individually. |
| Query Mode | `query_mode` | `async` | Synchronous (`sync`) or asynchronous (`async`) requests. |
| Inflight Window | `inflight_window` | `100` | Maximum outstanding requests in asynchronous mode. |

See [Delivery and failure handling](delivery.md) for synchronous and asynchronous requests, buffering, retries, and fallback actions.
