---
description: "Read messages from my-iot-core and republish their data to gcp/incoming in EMQX."
---

# Receive Google Cloud Pub/Sub Messages in MQTT

Read messages from `my-iot-core` and republish their data to `gcp/incoming` in EMQX.

## Before You Begin

- Create a Pub/Sub topic named `my-iot-core` in your Google Cloud test project. Grant the required permissions to the publisher and EMQX.
  - The **publisher** must be able to publish test messages to the topic.
  - The **identity used by EMQX** must be able to attach a subscription to the topic (`pubsub.topics.attachSubscription`), create and update the subscription, and consume messages from it.
- Choose [Service Account JSON, Workload Identity Federation, or an attached service account](data-bridge-gcp-pubsub-reference.md#authentication). Configure IAM for the target resources and allow outbound HTTPS from each EMQX node. For gRPC, make sure any proxy on the path supports HTTP/2.
- Use an existing EMQX Enterprise deployment and a Dashboard account that can manage integrations. Install [MQTTX CLI](https://mqttx.app/cli). The local test commands assume the MQTT listener is `127.0.0.1:1883`; change the host, TLS, and credentials for your deployment.

## Choose a Consumer

Choose one of the following consumer types. When adding a Source to a rule, select the same consumer type as the connector you created.

| Connector and input type | How EMQX receives messages | Example connector name |
| --- | --- | --- |
| **Google PubSub Consumer** | EMQX sends REST Pull requests and acknowledges messages in separate requests. | `my-pubsub-consumer` |
| **Google PubSub Consumer (gRPC)** | EMQX receives messages and sends acknowledgments over a bidirectional gRPC StreamingPull stream. | `my-pubsub-grpc-consumer` |

<a id="1-create-the-consumer-connector"></a>

## Create the Consumer Connector

1. In the Dashboard, click **Integration** -> **Connectors** -> **Create**. Select the consumer type you chose above.
2. Enter a **Connector Name**. You can use the example name in the table above.
3. Select an **Authentication** method and complete the [authentication fields](data-bridge-gcp-pubsub-reference.md#authentication). For **Service Account JSON**, click **Select file** under **GCP Service Account Credentials** and upload the JSON key.
4. For the gRPC connector, **Enable TLS** is always on in the Dashboard. Review **TLS Verify** and **Hostname Check**. If you need to provide certificates, select **Enter Manually** or **Select from Managed Certs** under **Certificate Source**.
5. Click **Test Connectivity**, then **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="2-add-the-source-to-a-rule"></a>

## Add the Source to a Rule

1. Click **Integration** -> **Rules** and create a rule named `pubsub-to-mqtt`.
2. Under **Data Inputs**, remove the default MQTT message input and click **Add Input**.
3. Set **Input Type** to the same type as your connector. Under **Source**, select **Create Source**.
4. Enter `pubsub-in` in **Name**. Under **Connectors**, select the connector you created.
5. Set **GCP PubSub Topic** to `my-iot-core`. For a topic in another project, enter `projects/<project-id>/topics/<topic-name>` and ensure that EMQX has access to the topic.

   EMQX automatically creates or updates the subscription in the Google Cloud project determined by the connector's authentication settings.

6. Keep the default [flow control settings](data-bridge-gcp-pubsub-reference.md#consumer-flow-control) for this test.

   - **Google PubSub Consumer**: **Maximum Messages to Pull** defaults to `100`.
   - **Google PubSub Consumer (gRPC)**: Expand **Advanced Settings**. **Max Outstanding Messages** defaults to `100`.

7. Click **Test Connectivity**, then **Create**. Check that the **SQL Editor** shows the input for your Source.

For **Google PubSub Consumer**, use the following SQL.

```sql
SELECT * FROM "$sources/gcp_pubsub_consumer:pubsub-in"
```

For **Google PubSub Consumer (gRPC)**, use the following SQL.

```sql
SELECT * FROM "$sources/gcp_pubsub_consumer_grpc:pubsub-in"
```

<a id="3-add-republish"></a>

## Add Republish

Under **Action Outputs**, add a **Republish** action:

| Field | Value |
| --- | --- |
| Topic | `gcp/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${value}` |

Save the rule. Pub/Sub has no incoming MQTT QoS field; use a fixed QoS for the newly published MQTT message. Use `${.}` instead of `${value}` only when you want the complete Source record.

<a id="4-verify-the-mqtt-message"></a>

## Verify the MQTT Message

On the MQTT client machine, subscribe first:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i gcp-check-sub -t gcp/incoming -q 1
```

Wait for the Source and subscription to be connected. In Google Cloud **Pub/Sub -> Topics -> my-iot-core**, publish:

```json
{"test_id":"pubsub-in-001","temperature":25.6}
```

Confirm the MQTT client receives that exact data on `gcp/incoming`. If not, inspect Source errors, service-account permissions, the subscription's backlog, and the Republish template. Do not pull from EMQX's consumer subscription with a separate client while testing.

To verify the [message fields](data-bridge-gcp-pubsub-reference.md#message-mappings), set the Republish **Payload** to `${.}`, save the rule, and publish another test message. Check that `topic` and `publish_time` match the format for your consumer.

## Clean Up

Stop the MQTT client and disable `pubsub-to-mqtt` before removing its Source and unused connector. Inspect the Google Cloud project for the test consumer subscription before deleting resources; do not assume deleting an EMQX object also removes its remote resources.

Review [Source acknowledgments and parameters](data-bridge-gcp-pubsub-reference.md) and [delivery behavior](delivery.md).
