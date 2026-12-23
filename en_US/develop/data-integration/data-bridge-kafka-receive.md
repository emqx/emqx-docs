---
description: "Receive Apache Kafka records through an EMQX Source and republish their values to MQTT subscribers."
---

# Receive Apache Kafka Messages in MQTT

Consume `testtopic-out` through a Kafka Source and republish the message value to `kafka/incoming` in EMQX. Verify the result in an MQTT subscriber.

**Tested environment:** EMQX Enterprise 6.3.1 and Apache Kafka 3.9.1 in Docker. The Connector, Source, and rule were created in Dashboard, and two distinct Kafka records reached an MQTTX CLI subscriber.

You can continue from [Send MQTT messages to Kafka](data-bridge-kafka.md) or start here with the setup below.

## Before You Begin

- Start Docker and install [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation).
- If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration.
- If `docs-di-kafka` is not running, complete [the Kafka container setup](data-bridge-kafka.md#1-prepare-the-kafka-topic), then return here. You do not need the sending Connector, Sink, or rule for this direction.
- Open [Dashboard](http://127.0.0.1:18083) with an account that can create Connectors and rules. The local test environment accepts anonymous MQTT clients. For another broker, supply its MQTT credentials and ensure the subscriber can subscribe to `kafka/incoming`.

For an existing Kafka cluster, use its reachable bootstrap and advertised broker addresses, authentication, TLS, and client tools. You need permission to produce to `testtopic-out` and for EMQX to consume it with the group `emqx-docs-check`. Use a dedicated test topic and group that no other application uses.

<a id="1-prepare-the-kafka-topic-and-connector"></a>

## Prepare the Kafka Topic and Connector

1. Create and inspect the Kafka topic on your computer.

   ```bash
   docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --create --if-not-exists --topic testtopic-out --partitions 1 --replication-factor 1
   docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --describe --topic testtopic-out
   ```

   Confirm the topic has one partition and a leader.

2. Open **Integration -> Connectors -> Create**, select **Kafka Consumer**, and select **Next**. If the Connector list is empty, select the **Kafka Consumer** card directly.
3. Configure the Connector.

   - **Connector Name**: `my-kafka-consumer`
   - **Bootstrap Hosts**: `kafka:9092`. See [Network Requirements](data-bridge-kafka-reference.md#network-requirements) for IPv6 address formatting and the **IP Family** setting.
   - **Authentication**: Select **None**.
   - **Enable TLS**: Turn it off for this test environment.

4. Select **Test Connectivity**. If the test succeeds, select **Create**. In the **Created Successfully** dialog, select **Back to Connector List** and confirm the Connector is connected.

The Consumer and Producer are separate Connector types. For another deployment, use the appropriate [authentication parameters](data-bridge-kafka-reference.md#authentication-method).

<a id="2-create-the-source-and-rule"></a>

## Create the Source and Rule

1. Open **Integration -> Rules -> Create** and set **ID** to `kafka-to-mqtt`.
2. Under **Data Inputs**, select the default **Message** card, select **Delete**, and confirm. This removes the MQTT input from the unsaved rule.
3. Select **Add Input**. Set **Input Type** to **Kafka Consumer** and leave **Source** at **Create Source**.
4. Set **Name** to `kafka-in` and **Connectors** to `my-kafka-consumer`.
5. Set **Kafka Topic** to `testtopic-out`, **Group ID** to `emqx-docs-check`, and **Key Encoding Mode** and **Value Encoding Mode** to `None` for this UTF-8 example.
6. Leave **Offset Reset Policy** at `latest`. This applies only when the group has no valid committed offset. It does not reset an existing group's position.
7. Select **Create**. The form closes and adds the Source to **Data Inputs**. Confirm that Dashboard generates this SQL with the actual Source name:

```sql
SELECT * FROM "$sources/kafka_consumer:kafka-in"
```

<a id="3-republish-the-message-value"></a>

## Republish the Message Value

Select the **Action Outputs** tab, then **Add Action**. Set **Type of Action** to **Republish** and configure:

| Field | Value |
| --- | --- |
| Topic | `kafka/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${value}` |
| Direct Dispatch | `false`; keep the default |

Select **Add**. Confirm **Republish** appears under **Action Outputs**, then select **Save** on the main rule page. Source records do not become MQTT messages until an Action publishes them. Use `${.}` instead if your application needs the complete record, including topic, key, offset, and timestamp.

<a id="4-verify-the-mqtt-message"></a>

## Verify the MQTT Message

In one terminal on your computer, subscribe first and leave the subscriber running:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i kafka-check-sub -t kafka/incoming -q 1
```

Wait for the subscription to succeed and for the Source to be connected. In another terminal on your computer, check that its consumer group is ready:

```bash
docker exec docs-di-kafka /opt/kafka/bin/kafka-consumer-groups.sh --bootstrap-server kafka:9092 --describe --group emqx-docs-check --state
```

Wait for the group to show `Stable` with one member in this single-node test environment. Then start the Kafka producer:

```bash
docker exec -it docs-di-kafka /opt/kafka/bin/kafka-console-producer.sh --bootstrap-server kafka:9092 --topic testtopic-out
```

Enter the following line and press Enter:

```json
{"test_id":"kafka-in-001","temperature":25.6}
```

Confirm the MQTT subscriber receives that exact payload on `kafka/incoming`. Enter a second line in the Kafka producer and press Enter:

```json
{"test_id":"kafka-in-002","temperature":25.6}
```

Confirm the second payload arrives. Use new test IDs when repeating the tutorial. A connected Source and increasing counters are intermediate checkpoints; the matching MQTT payload confirms this direction's complete flow.

If no record arrives, check that the rule is enabled and uses the correct Source name, then verify the Republish payload is `${value}`. Recheck the consumer group's state and produce a new test ID after it becomes `Stable`. With `latest`, records written before the group first establishes its position may be skipped. An existing committed offset takes precedence over this reset policy. Check that no other consumer shares `emqx-docs-check`; do not reset a shared group's offsets to troubleshoot this tutorial.

## Clean Up

Stop the Kafka producer and MQTT subscriber with Ctrl+C. In Dashboard, delete `kafka-to-mqtt`, then `kafka-in`, and then the unused `my-kafka-consumer` Connector.

If you also completed the sending tutorial and have not already removed its resources, delete `mqtt-to-kafka`, then `kafka-send`, then the unused `my-kafka` Connector. When both directions are finished, remove the Kafka container. These commands delete this test environment's Kafka topics, records, and consumer-group offsets:

```bash
docker stop docs-di-kafka
docker rm -v docs-di-kafka
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with another integration. Otherwise, follow the [shared test environment cleanup](data-bridge-webhook.md#clean-up).

Next: [Choose another integration](data-bridges.md), return to [Send MQTT messages to Kafka](data-bridge-kafka.md), or review [Kafka settings](data-bridge-kafka-reference.md) and [delivery behavior](delivery.md).
