---
description: "Send MQTT messages to Apache Kafka with an EMQX Producer Connector and Sink, then consume the records to verify delivery."
---

# Send MQTT Messages to Apache Kafka

Write MQTT messages from `t/#` to `testtopic-in`, then read the matching records from Kafka.

**Tested environment:** EMQX Enterprise 6.3.1 and Apache Kafka 3.9.1 in Docker. The Connector, Sink, and rule were created in Dashboard, and two distinct MQTT payloads were read back from Kafka. Kafka tools run inside the Kafka container.

## Before You Begin

- Start Docker and install [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation).
- If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration. The setup creates a separate local broker and preserves the authentication settings of any existing Quick Start broker.
- Open [Dashboard](http://127.0.0.1:18083) with an account that can create Connectors and rules. The isolated test environment accepts anonymous MQTT connections. For another broker, supply its MQTT credentials and ensure the client can publish to `t/1`.

If you already have a Kafka cluster, use its connection settings and Kafka client tools instead of creating the container below. EMQX must reach the bootstrap hosts **and every broker address returned in Kafka metadata**. Use the cluster's TLS settings, authentication, and topic permissions. `127.0.0.1` inside the EMQX container does not refer to another container or your computer.

<a id="1-prepare-the-kafka-topic"></a>

## Prepare the Kafka Topic

Run on your computer. If `docs-di-kafka` already exists from the receiving tutorial, reuse it and skip the container creation command:

```bash
docker run -d --name docs-di-kafka --hostname kafka --network emqx-integration-network --network-alias kafka \
  -e KAFKA_NODE_ID=1 \
  -e KAFKA_PROCESS_ROLES=broker,controller \
  -e KAFKA_LISTENERS=PLAINTEXT://:9092,CONTROLLER://:9093 \
  -e KAFKA_ADVERTISED_LISTENERS=PLAINTEXT://kafka:9092 \
  -e KAFKA_LISTENER_SECURITY_PROTOCOL_MAP=PLAINTEXT:PLAINTEXT,CONTROLLER:PLAINTEXT \
  -e KAFKA_CONTROLLER_LISTENER_NAMES=CONTROLLER \
  -e KAFKA_CONTROLLER_QUORUM_VOTERS=1@kafka:9093 \
  -e KAFKA_INTER_BROKER_LISTENER_NAME=PLAINTEXT \
  -e KAFKA_OFFSETS_TOPIC_REPLICATION_FACTOR=1 \
  -e KAFKA_GROUP_INITIAL_REBALANCE_DELAY_MS=0 \
  -e KAFKA_TRANSACTION_STATE_LOG_REPLICATION_FACTOR=1 \
  -e KAFKA_TRANSACTION_STATE_LOG_MIN_ISR=1 \
  apache/kafka:3.9.1
```

This single-node KRaft setup uses the [official Apache Kafka image](https://kafka.apache.org/39/getting-started/docker/). Kafka is available as `kafka:9092` on the shared Docker network; no Kafka port is published to your computer. It uses no Kafka authentication or TLS and is only for this disposable local test environment.

Allow Kafka to start, then create the sending topic:

```bash
docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --create --if-not-exists --topic testtopic-in --partitions 1 --replication-factor 1
docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --describe --topic testtopic-in
```

Confirm the topic has one partition and a leader. If the first command cannot reach Kafka during startup, check `docker logs docs-di-kafka`, wait for startup to finish, and retry. The `--if-not-exists` option makes retrying topic creation safe.

<a id="2-connect-emqx-to-kafka"></a>

## Connect EMQX to Kafka

1. Open **Integration -> Connectors -> Create**, select **Kafka Producer**, and select **Next**. If the Connector list is empty, select the **Kafka Producer** card directly. Set **Connector Name** to `my-kafka` and configure:

   | Field | Value for this test environment |
   | --- | --- |
   | Bootstrap Hosts | `kafka:9092`. See [Network Requirements](data-bridge-kafka-reference.md#network-requirements) for IPv6 address formatting and the **IP Family** setting. |
   | Authentication | `None` |
   | Enable TLS | Off |

2. Select **Test Connectivity** and confirm it succeeds, then select **Create**. In the **Created Successfully** dialog, select **Back to Connector List**. Confirm the Connector is connected before continuing. For another Kafka deployment, see [authentication methods](data-bridge-kafka-reference.md#authentication-method).

If you use EMQX 6.3.4 or later and your Kafka deployment requires a specific client ID, see [Configure the Kafka Producer Client ID](data-bridge-kafka-reference.md#configure-the-kafka-producer-client-id).

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `mqtt-to-kafka` and use this SQL:

   ```sql
   SELECT * FROM "t/#"
   ```

2. Select **Add Action**. Set **Type of Action** to **Kafka Producer** and leave **Action** at **Create Action**. Set **Name** to `kafka-send` and configure:

   | Field | Value |
   | --- | --- |
   | Connectors | `my-kafka` |
   | Kafka Topic | `testtopic-in` |
   | Message Key | `${clientid}` |
   | Message Value | `${payload}` |
   | Message Timestamp | `${timestamp}` |
   | Partition Strategy | `key_dispatch` |

   Replace the default **Message Value** `${.}` with `${payload}` to send only the MQTT payload. Select **Create** in the Action form. Confirm `kafka-send` appears under **Action Outputs**, then select **Save** on the main rule page.

   All fields used by templates must appear in the SQL result; `SELECT *` includes the fields used here. For headers, compression, dynamic topics, acknowledgment, and buffers, see the [Kafka reference](data-bridge-kafka-reference.md).

<a id="4-verify-the-kafka-record"></a>

## Verify the Kafka Record

1. Start a consumer in a terminal on your computer and leave it running:

   ```bash
   docker exec docs-di-kafka /opt/kafka/bin/kafka-console-consumer.sh --bootstrap-server kafka:9092 --topic testtopic-in --from-beginning
   ```

   `--from-beginning` also shows stored records, so a record is still visible if the consumer starts after it was written. Use the test ID to identify your new message.

2. In another terminal on your computer, publish:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"kafka-001","temperature":25.6}'
   ```

   Confirm the Kafka consumer prints the matching payload:

   ```json
   {"test_id":"kafka-001","temperature":25.6}
   ```

3. Publish a second message:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"kafka-002","temperature":25.6}'
   ```

   Confirm a new record contains `kafka-002` and `25.6`. If you repeat the tutorial, use new test IDs. Rule matches and successful Action counts help locate a failure; the matching record read from Kafka confirms delivery to Kafka. It does not prove that another downstream application processed the record.

## Troubleshoot

| Symptom | Check |
| --- | --- |
| Connector cannot connect | Both containers must be on `emqx-integration-network`; Bootstrap Hosts must be `kafka:9092` for this test environment. Check Kafka startup logs. |
| Connection succeeds, then writes fail | Broker `advertised.listeners` addresses, TLS, credentials, and topic permissions. |
| Rule does not match | Publish topic is `t/1`; rule filter is `t/#`; the rule is enabled. |
| Unknown topic or rendering error | Pre-create `testtopic-in` and include each template field in the rule result. |
| Consumer prints older records | `--from-beginning` includes stored records. Find your unique test ID or publish a new one. |
| Duplicates after a reconnect | Check request timeout and acknowledgment delays; make downstream processing tolerate duplicate test IDs. |

## Clean Up

Stop the consumer with Ctrl+C. In Dashboard, delete `mqtt-to-kafka`, then delete `kafka-send`, and remove `my-kafka` if unused.

If continuing to [receive Kafka messages in MQTT](data-bridge-kafka-receive.md), keep the `docs-di-kafka` and `emqx-integration` containers running and retain the `emqx-integration-network` network. The receiving tutorial uses a separate Kafka topic and Connector.

When both Kafka directions are finished, delete `kafka-to-mqtt`, `kafka-in`, and the unused `my-kafka-consumer` Connector if you created them. Then remove the Kafka container. These commands delete this test environment's Kafka records:

```bash
docker stop docs-di-kafka
docker rm -v docs-di-kafka
```

Keep the shared broker and network for other integration tutorials. When all tutorials are complete, follow the [shared test environment cleanup](data-bridge-webhook.md#clean-up).

Next: [Receive Kafka messages in MQTT](data-bridge-kafka-receive.md), [choose another integration](data-bridges.md), or review [delivery behavior](delivery.md).
