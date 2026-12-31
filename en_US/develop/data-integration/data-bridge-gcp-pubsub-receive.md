---
description: "Read messages from my-iot-core and republish their data to gcp/incoming in EMQX."
---

# Receive Google Cloud Pub/Sub Messages in MQTT

Read messages from `my-iot-core` and republish their data to `gcp/incoming` in EMQX.

## Before You Begin

- In Google Cloud, create a Pub/Sub topic named `my-iot-core` in your test project. The publishing identity must be able to publish to it; the consuming identity must be able to inspect the topic and create/consume the subscription used by EMQX.
- Choose [Service Account JSON, Workload Identity Federation, or an attached service account](data-bridge-gcp-pubsub-reference.md#authentication). Configure IAM for the target resources and allow outbound HTTPS from each EMQX node.
- Use an existing EMQX Enterprise deployment and a Dashboard account that can manage integrations. Install [MQTTX CLI](https://mqttx.app/cli). The local test commands assume the MQTT listener is `127.0.0.1:1883`; change the host, TLS, and credentials for your deployment.

<a id="1-create-the-consumer-connector"></a>

## Create the Consumer Connector

In **Integration -> Connectors**, create a **Google PubSub Consumer** connector named `my-pubsub-consumer`. Select your authentication method and enter the [authentication fields](data-bridge-gcp-pubsub-reference.md#authentication). Use **Test Connectivity** and **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="2-add-the-source-to-a-rule"></a>

## Add the Source to a Rule

1. In **Integration -> Rules**, create `pubsub-to-mqtt`.
2. In **Data Inputs**, remove the default MQTT Message input, then choose **Add Input -> Google PubSub Consumer -> Create Source**.
3. Name the Source `pubsub-in` and select `my-pubsub-consumer`.
4. Set **GCP PubSub Topic** to `my-iot-core`. Leave **Maximum Messages to Pull** at its configured value for the first test.
5. Create the Source and confirm the SQL reads:

```sql
SELECT * FROM "$bridges/gcppubsub:pubsub-in"
```

Each Pub/Sub topic can appear only once in the configured topic mappings. For a cross-project topic, use its fully qualified path. The consumer subscription remains in the service account's project; grant permission for both the referenced topic and subscription operations.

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

## Clean Up

Starting in EMQX 6.3.4, a subscription created when you test a Source expires after 24 hours of inactivity. This expiration policy applies only to subscriptions created for the test.

Stop the MQTT client and disable `pubsub-to-mqtt` before removing its Source and unused connector. Inspect the Google Cloud project for the test consumer subscription before deleting resources; do not assume deleting an EMQX object also removes its remote resources.

Review [Source acknowledgments and parameters](data-bridge-gcp-pubsub-reference.md) and [delivery behavior](delivery.md).
