---
description: "Write MQTT messages to the my_stream Kinesis data stream and read a record back. Choose either an existing AWS stream or the isolated LocalStack example."
---

# Send MQTT Messages to Amazon Kinesis

Write MQTT messages to the `my_stream` Kinesis data stream and read a record back. Choose either an existing AWS stream or the isolated LocalStack example.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare a Kinesis stream in the required AWS region, or a LocalStack test instance. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Prepare Amazon Kinesis

Create a stream in AWS or run a local emulator, then choose the credential method for your deployment.

### Create Stream in Amazon Kinesis Data Streams

Follow the steps below to create a Stream via the AWS Management Console (see [this tutorial](https://docs.aws.amazon.com/streams/latest/dev/how-do-i-create-a-stream.html) for more details).

1. Sign in to the AWS Management Console and open the [Kinesis console](https://console.aws.amazon.com/kinesis).

2. In the navigation bar, expand the Region selector and choose a Region.

3. Choose **Create data stream**.

4. On the **Create Kinesis stream** page, enter a name for your data stream and then choose the **On-demand** capacity mode.

### Emulate Amazon Kinesis Data Streams Locally

To facilitate the development and test, you can emulate the Amazon Kinesis Data Streams service locally via [LocalStack](https://localstack.cloud/). With LocalStack, you can run your AWS applications entirely on your local machine without connecting to a remote cloud provider.

1. Install and run it using a Docker Image:

   ```bash
   # To start the LocalStack docker image locally
   docker run --name localstack -p '127.0.0.1:4566:4566' -e 'KINESIS_LATENCY=0' -d localstack/localstack:2.1

   # Access the container
   docker exec -it localstack bash
   ```

2. Create a stream named `my_stream` with only one shard:

   ```bash
   awslocal kinesis create-stream --stream-name "my_stream" --shard-count 1
   ```

### Choose a Credential Method

Starting in EMQX 6.3.3, the Connector can obtain and refresh temporary AWS credentials from an ECS task role or an EC2 instance role through IMDSv2. Grant that role access to the target Kinesis stream and leave both access key fields blank.

To use static credentials, enter both the **AWS Access Key ID** and **AWS Secret Access Key**. For LocalStack, enter a non-empty value in each field. The two fields must both be filled in or both be blank.

### Write to a Stream in Another AWS Account <Badge type="tip" text="6.3.4+" />

To write to a Kinesis stream in another AWS account, specify the target stream's Amazon Resource Name (ARN), such as `arn:aws:kinesis:us-east-1:123456789012:stream/my_stream`. A stream name alone cannot identify a stream in another account.

1. In the AWS account that owns the target stream, configure a resource policy on that stream to grant access to the IAM user or role the EMQX connector uses. Allow `kinesis:PutRecord` for single-record writes, `kinesis:PutRecords` for batch writes, and `kinesis:DescribeStreamSummary` for the Sink health check.
2. In the AWS account of the IAM user or role the connector uses, grant the same permissions on the target stream ARN through an identity-based policy. Also grant that IAM user or role `kinesis:ListStreams` in its own account for the connector health check. The stream's resource-based policy cannot grant this permission.
3. Set **Amazon Kinesis Endpoint** to the endpoint for the target stream's region. In the Sink, enter the stream ARN in **Amazon Kinesis Stream** (`stream_name`).

For details on setting up both policies, see [AWS documentation on cross-account access to Kinesis data streams](https://docs.aws.amazon.com/streams/latest/dev/controlling-access.html#sharing-data-streams).

## Create a Connector

1. Enter the EMQX Dashboard and click **Integration** -> **Connectors**.
2. Click **Create** in the top right corner of the page.
3. On the **Create Connector** page, select **Amazon Kinesis** and then click **Next**.
4. In the **Configuration** step, configure the following information:
   - Enter the connector name, which should be a combination of upper and lower case letters and numbers, for example: `my_kinesis`.
   - **Amazon Kinesis Endpoint**: Enter the [Endpoint](https://docs.aws.amazon.com/general/latest/gr/ak.html) for the Kinesis service. If using [LocalStack](#emulate-amazon-kinesis-data-streams-locally), use `http://127.0.0.1:4566` when EMQX runs on the same host as the published port. When EMQX runs in a separate container, attach both containers to the same user-defined Docker network and use `http://localstack:4566`, where `localstack` is the LocalStack container name.
   - **AWS Access Key ID** and **AWS Secret Access Key**: Follow [Choose a Credential Method](#choose-a-credential-method).
5. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can connect to the Amazon Kinesis Data Streams service.
6. Click the **Create** button at the bottom to complete the creation of the connector. In the pop-up dialog, you can click **Back to Connector List** or click **Create Rule** to continue creating rules and Sink to specify the data to be forwarded to Amazon Kinesis. For detailed steps, see [Create a Rule with Amazon Kinesis Sink](#create-a-rule-with-amazon-kinesis-sink).

## Create a Rule with Amazon Kinesis Sink

1. Go to EMQX Dashboard, click **Integration** -> **Rules**.

2. Click **Create** on the top right corner of the page.

3. Enter `my_rule` as the rule ID.

4. Set the rules in the **SQL Editor**. If you want to save the MQTT messages under topic `t/#` to Amazon Kinesis Data Streams, you can use the SQL syntax below.

   Note: If you want to specify your own SQL syntax, make sure that the `SELECT` part includes all fields required by the payload template in the Sink.

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   Use [the Dashboard SQL test](../rules/create.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

5. Click the + **Add Action** button to define an action that will be triggered by the rule. With this action, EMQX sends the data processed by the rule to Kinesis.

6. Select `Amazon Kinesis` from the **Type of Action** dropdown list. Keep the **Action** dropdown with the default `Create Action` value. You can also select a Sink if you have created one. This demonstration will create a new Sink.

7. Enter a name and description for the Sink. The name should be a combination of upper/lower case letters and numbers.

8. From the **Connector** dropdown box, select `my_kinesis` you created before. You can also create a new Connector by clicking the button next to the dropdown box. For the configuration parameters, see [Create a Connector](#create-a-connector).

9. Enter the following information:

   - **Amazon Kinesis Stream**: Enter the name of the stream you prepared, such as `my_stream`. Starting in EMQX 6.3.4, this field also accepts a stream ARN. For a stream in another AWS account, see [Write to a Stream in Another AWS Account](#write-to-a-stream-in-another-aws-account).
   - **Partition Key**: Enter `${clientid}` to use the publishing client ID. Placeholders of the form `${variable_name}` are allowed (see next step for example on placeholders).

10. In **Payload Template**, enter `${payload}` for this example.

    - If left blank, it will encode all visible inputs from the MQTT message using JSON format, such as clientid, topic, payload, etc.
    - If using the defined template, placeholders of the form `${variable_name}` will be filled with the corresponding value from the MQTT context. For example, `${topic}` will be replaced with `my/topic` if such is the MQTT message topic.

11. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](../delivery.md#fallback-actions) for more details.

12. To tune batching or buffering, see [Advanced Settings](#advanced-settings).

13. Before clicking **Create**, you can click **Test Connectivity** to test that the Sink can be connected to the Amazon Kinesis Data Streams service.

14. Click the **Create** button to complete the Sink configuration. A new Sink will be added to the **Action Outputs.**

15. Back on the **Create Rule** page, verify the configured information. Click the **Create** button to generate the rule.

## Verify Delivery

1. If you use LocalStack, obtain a **new** iterator in the LocalStack shell before publishing. For AWS, proceed to step 2.

   ```bash
   awslocal kinesis get-shard-iterator --stream-name my_stream --shard-id shardId-000000000000 --shard-iterator-type LATEST
   ```

2. On the MQTT client machine, publish:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/my_topic' -m '{"test_id":"kinesis-001","temperature":25.6}'
   ```

3. In AWS, use the Kinesis Data Viewer to read the message from the stream configured in the Sink. In LocalStack, run the following command with the iterator from step 1:

   ```bash
   awslocal kinesis get-records --shard-iterator '<returned-ShardIterator>'
   ```

   Decode the returned record's `Data` field from Base64 and confirm `kinesis-001`. If no record is available yet, use the response's `NextShardIterator` for the next read. Do not reuse an iterator copied from an example transcript.

## Advanced Settings

In EMQX 6.3.3, the Sink accepts a **Batch Size** from `1` to `500` records and defaults to `100`. The default **Batch Time** is `100ms`. See [batching](../delivery.md#batching) and [buffer and expiry settings](../delivery.md#buffers-and-expiry).

`resource_opts` contains these settings. Health-check interval and timeout apply separately to the Connector and the Sink.

| Applies to | Setting | Default | Description |
| --- | --- | --- | --- |
| Connector and Sink | `health_check_interval` | `15s` | Base interval between health checks. |
| Connector and Sink | `health_check_timeout` | `60s` | Maximum wait for one health check. |
| Sink | `health_check_interval_jitter` | `15s` | Adds a random delay to spread out health checks. |
| Sink | `worker_pool_size` | `16` | Number of buffer workers. |
| Sink | `request_ttl` | `45s` | Maximum lifetime of a buffered request. |
| Sink | `max_buffer_bytes` | `256MB` | Buffer capacity per worker. |
| Sink | `query_mode` | `async` | Use `sync` or `async` requests. |
| Sink | `inflight_window` | `100` | Maximum concurrent requests awaiting results in asynchronous mode. |

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the stream name or ARN, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at kinesis. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](../delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
