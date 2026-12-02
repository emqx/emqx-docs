---
description: "Write MQTT messages to DynamoDB items with an explicit partition key and sort key."
---

# Send MQTT Data to DynamoDB

Write MQTT messages to DynamoDB items with an explicit partition key and sort key.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

Applies to EMQX Enterprise 6.3.1. The message path was verified against DynamoDB Local 3.1.0. AWS IAM roles, regional endpoints, and service quotas require validation in your AWS deployment; DynamoDB Local does not reproduce those controls.

## Before You Begin

- An EMQX Enterprise deployment with Dashboard access to create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use an existing DynamoDB table named `mqtt_msg` with partition key **device_id** of type **String** and sort key **timestamp** of type **Number**. Use an AWS region and credentials with permission to write and read this table.

For DynamoDB Local, create the same schema using [the local setup instructions](../../data-integration/data-bridge-dynamo.md#install-dynamodb-local-server-and-create-table). Use the table definition above and the literal key names in step 3. Local dummy credentials are not AWS production credentials. If you start the service without `-sharedDb`, use the same access key and region for table creation, the Connector, and verification. The `-inMemory` option discards all local test data when the service stops. See [DynamoDB Local usage notes](https://docs.aws.amazon.com/amazondynamodb/latest/developerguide/DynamoDBLocal.UsageNotes.html).

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **DynamoDB** and name the Connector `docs_dynamodb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | DynamoDB Region | The table’s AWS region |
   | DynamoDB Endpoint | Your DynamoDB service endpoint, or the local endpoint for DynamoDB Local |
   | AWS Access Key ID / AWS Secret Access Key | Set both, or leave both blank for an eligible ECS/EC2 role-based deployment |

4. Click **Test Connectivity** and resolve any errors.
5. Click **Create**. This checks the connection; the later destination query checks the write.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_dynamodb_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     clientid AS device_id,
     timestamp,
     topic,
     payload
   FROM "t/#"
   ```

3. Click **Add Action**, choose **DynamoDB**, and create a new Action (Sink). Name it `docs_dynamodb_sink` and select the Connector created above.
4. Set **Table** to `mqtt_msg`, **Hash Key** to `device_id`, **Range Key** to `timestamp`, and leave **Message Template** empty. The complete selected rule result is written, including the key attributes. Review **Undefined Vars as Null** if you later add optional template fields.

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

1. Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-dynamodb-001 -t t/1 -m '{"sample_id":"docs-dynamodb-001","msg":"hello DynamoDB"}'
   ```

2. In the DynamoDB console, open `mqtt_msg` and query partition key `device_id=docs-dynamodb-001`. Inspect the newest item and confirm its `payload` contains `docs-dynamodb-001` and `timestamp` is a number. For DynamoDB Local, use `aws dynamodb scan --table-name mqtt_msg` with the local endpoint and the same region/credentials used to create the table.

   Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Check that `device_id` is a String, `timestamp` is a Number, and both are present in the selected output. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

Starting with EMQX 6.0.4, the connector can use ECS task-role or EC2 instance-role credentials. Set both access-key fields or leave both empty for the eligible role-based deployment; setting only one is invalid. The role must allow the DynamoDB operations used.

**Hash Key** and **Range Key** identify output attributes. Here they are `device_id` and `timestamp`; the SQL selects both explicitly. Do not enter `${clientid}` as the name of a table key. The empty Message Template stores the rule result, including the two key fields. Reusing the same partition/sort-key pair targets the same item.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](../delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

For client lifecycle records, use the separate [event-recording variant](../../data-integration/data-bridge-dynamo.md#create-a-rule-with-dynamodb-sink-for-events-recording) and its event table. It is optional and does not need to be configured to complete this message task. For new configurations, use `$events/client/connected` and `$events/client/disconnected`; the [event reference](../../data-integration/rule-sql-events-and-fields.md#mqtt-events) documents the supported historical aliases.

For the complete connector-specific options and alternative deployment instructions, see the [DynamoDB configuration reference](../../data-integration/data-bridge-dynamo.md).
