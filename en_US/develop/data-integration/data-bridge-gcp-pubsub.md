---
description: "Publish MQTT messages from /devices/+/events to my-iot-core, then read the message from a Pub/Sub subscription."
---

# Send MQTT Messages to Google Cloud Pub/Sub

Publish MQTT messages from `/devices/+/events` to `my-iot-core`, then read the message from a Pub/Sub subscription.

## Before You Begin

- In Google Cloud, create a Pub/Sub topic named `my-iot-core` in your test project. The publishing identity must be able to publish to it; the consuming identity must be able to inspect the topic and create/consume the subscription used by EMQX.
- Choose [Service Account JSON, Workload Identity Federation, or an attached service account](data-bridge-gcp-pubsub-reference.md#authentication). Configure IAM for the target resources and allow outbound HTTPS from each EMQX node.
- Use an existing EMQX Enterprise deployment and a Dashboard account that can manage integrations. Install [MQTTX CLI](https://mqttx.app/cli). The local test commands assume the MQTT listener is `127.0.0.1:1883`; change the host, TLS, and credentials for your deployment.

<a id="1-create-the-verification-subscription"></a>

## Create the Verification Subscription

In Google Cloud **Pub/Sub -> Topics**, open `my-iot-core` and create a **Pull** subscription named `emqx-send-check`. Create it before publishing the test message. Use this separate subscription for verification so another consumer cannot take the test record first.

<a id="2-create-the-producer-connector"></a>

## Create the Producer Connector

1. In EMQX **Integration -> Connectors**, select **Create -> Google PubSub Producer** and name the connector `my-pubsub-producer`. Select the authentication method prepared above and enter its [required fields](data-bridge-gcp-pubsub-reference.md#authentication).
2. Use **Test Connectivity**, then **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. In **Integration -> Rules**, create `mqtt-to-pubsub` with:

   ```sql
   SELECT * FROM "/devices/+/events"
   ```

2. Under **Action Outputs**, add **Google PubSub Producer -> Create Action**, named `pubsub-send`:

   | Field | Value |
   | --- | --- |
   | Connector | `my-pubsub-producer` |
   | GCP PubSub Topic | `my-iot-core` |
   | Payload Template | `${payload}` |
   | Attributes Template | Leave empty for this test |
   | Ordering Key Template | Leave empty for this test |

   Create the Action, then save the rule. For another project, enter `projects/<project-id>/topics/<topic-name>` and grant the identity access in that project. A topic name alone uses the project from the connector authentication.

<a id="4-verify-the-pub-sub-message"></a>

## Verify the Pub/Sub Message

1. On the MQTT client machine, publish to a **concrete** topic:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t '/devices/device-001/events' -m '{"test_id":"pubsub-001","temperature":25.6}'
   ```

2. Open `emqx-send-check` in Google Cloud **Pub/Sub -> Subscriptions -> Messages**, then **Pull**. Inspect the message data and confirm `pubsub-001`. `/devices/+/events` is the rule's matching filter; `+` cannot appear in a publish topic.

   If the subscription is empty, inspect the rule's match count, producer Action errors, target project/topic, and publish permission. Confirm the subscription existed before the publish; after fixing the issue, send `pubsub-002` and pull again.

## Clean Up

Disable `mqtt-to-pubsub`, then remove `pubsub-send` and its unused connector. Delete `emqx-send-check` and the topic only if they are test-only resources. Remove credentials created solely for the test through your normal identity-management process.

Next: [Receive Pub/Sub messages in MQTT](data-bridge-gcp-pubsub-receive.md) or [delivery behavior](delivery.md).
