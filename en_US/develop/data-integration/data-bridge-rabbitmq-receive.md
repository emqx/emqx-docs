---
description: "Consume a RabbitMQ queue and republish each message body to an MQTT topic. Subscribe first, publish two queue messages, and confirm both arrive at the MQTT client."
---

# Receive RabbitMQ Messages in MQTT

Consume a RabbitMQ queue and republish each message body to an MQTT topic. Subscribe first, publish two queue messages, and confirm both arrive at the MQTT client.

**Tested environment:** EMQX 6.3.1, RabbitMQ 4.1.8, and MQTTX CLI 1.13.0 on a macOS ARM64 Docker host. The Source and rule were created in Dashboard using the shared Connector, with No Ack off. A subscriber connected before publication received both expected JSON bodies on the configured topic at QoS `1`.

## Before You Begin

Use the disposable test environment with EMQX Enterprise 6.3.1 and RabbitMQ 4.1.8 from [Send MQTT messages to RabbitMQ](data-bridge-rabbitmq.md). You need Docker, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), `curl`, and EMQX Dashboard access.

If starting here, complete [Before you begin](data-bridge-rabbitmq.md#before-you-begin), [Prepare RabbitMQ](data-bridge-rabbitmq.md#prepare-rabbitmq), and [Create the connector](data-bridge-rabbitmq.md#create-the-connector) in the send tutorial, then return here. You do not need the outgoing exchange, queue, Sink, or rule for this receive task. The application account prepared there already has read permission on the incoming queue used below.

For an existing deployment, use its reachable AMQP address, virtual host, queue, credentials, and TLS settings. The EMQX nodes must be able to reach RabbitMQ. Do not rely on remote access with RabbitMQ's default `guest` account.

## Create the Connector

Reuse `docs_rabbitmq` if it is already connected. Otherwise, follow [Create the connector](data-bridge-rabbitmq.md#create-the-connector) before continuing. It uses server `rabbitmq`, port `5672`, virtual host `docs-di`, and the application account `emqx` / `emqx-local-demo` in the local test environment.

You can use one Connector for both directions. Source and Sink use separate queues in this example to avoid feeding messages back into the sending route. See the [RabbitMQ reference](data-bridge-rabbitmq-reference.md) for multiple-node settings and message properties.

<a id="1-create-the-incoming-queue"></a>

## Create the Incoming Queue

Run on your computer, using the test setup account:

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_incoming -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/queues/docs-di/docs_incoming
```

Confirm the queue is named `docs_incoming` in virtual host `docs-di`. It is separate from `docs_outgoing` in the sending task. The Source consumes an existing queue; it does not create one.

<a id="2-create-the-source-and-rule"></a>

## Create the Source and Rule

1. Open **Integration -> Rules -> Create** and set **ID** to `docs_rabbitmq_receive`.
2. Under **Data Inputs**, select the default **Message** input card, select **Delete**, and confirm its removal. Then select **Add Input**, set **Input Type** to **RabbitMQ**, and leave **Source** at **Create Source**.
3. Set **Name** to `docs_rabbitmq_source` and select `docs_rabbitmq` in **Connectors**.
4. Set **Queue** to `docs_incoming`. Set **No Ack** to **off** for this example; it is on by default in this EMQX 6.3.1 form.
5. Create the Source and confirm the SQL reads:

```sql
SELECT * FROM "$sources/rabbitmq:docs_rabbitmq_source"
```

With No Ack on, RabbitMQ does not wait for a consumer acknowledgment before considering a message delivered. With it off, EMQX sends an acknowledgment after running the rule hooks; this does not wait for the eventual MQTT subscriber or create an end-to-end transaction.

<a id="3-republish-the-body"></a>

## Republish the Body

Select **Add Action** and choose **Republish**. Configure:

| Field | Value |
| --- | --- |
| Topic | `docs/rabbitmq/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

Select **Add** in the Republish form, confirm the Action appears in **Action Outputs**, then select **Save** on the main rule page. Creating the Source or Action alone does not save the rule.

A RabbitMQ message has no incoming MQTT QoS to substitute into `${qos}`; choose the QoS for the new MQTT publication. `${payload}` forwards the message body. An empty or whole-record template can include metadata that the MQTT application does not expect.

<a id="4-verify-the-mqtt-message"></a>

## Verify the MQTT Message

In a terminal on your computer, subscribe first:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-sub -t docs/rabbitmq/incoming -q 1
```

Wait for the subscription to succeed and confirm the Source is connected in Dashboard. Keep the subscriber running. In another terminal, publish two messages using RabbitMQ's management API:

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-001\",\"temperature\":23.5}","payload_encoding":"string"}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-002\",\"temperature\":24.5}","payload_encoding":"string"}'
```

Each request must return `{"routed":true}`. The default exchange routes the message to the queue named by `routing_key`. This HTTP API is convenient for a small test; use an AMQP publisher for application traffic. Alternatively, open **Queues and Streams -> docs_incoming -> Publish message** in the RabbitMQ management UI and publish the same JSON bodies through the default exchange.

Confirm the MQTT subscriber receives both event IDs with temperatures `23.5` and `24.5` on `docs/rabbitmq/incoming`. JSON field order can change. Match the field values, and confirm the body is not a wrapper containing rule metadata. Use new event IDs when repeating the test.

In Dashboard, inspect `docs_rabbitmq_receive` and its Source statistics if a message is missing. A drained queue or successful HTTP request alone does not prove the MQTT subscriber received the data.

## If the MQTT Message Is Missing

| Symptom | What to check |
| --- | --- |
| Source disconnected | Connected Connector, existing queue `docs_incoming`, matching virtual host, and read permission for the application account. |
| Publish returns HTTP 405 | Use `POST` for the publish endpoint in this RabbitMQ 4.1.8 test environment. |
| Publish returns `routed:false` | Queue name and virtual host in the publish request. Do not proceed until RabbitMQ routes the message. |
| Messages remain queued | Source enabled state and connection, queue consumers, and Source errors. |
| Queue drains but no MQTT message arrives | Rule matches and Republish errors, exact destination topic, and a subscriber connected before publication. In a secured deployment, check the subscriber's topic permission. |
| MQTT body contains metadata | Republish Payload must be `${payload}`. |

## Clean Up

Stop the subscriber with **Ctrl+C**. Delete rule `docs_rabbitmq_receive`, then Source `docs_rabbitmq_source`. Keep the shared Connector while a Sink still uses it.

When both RabbitMQ tasks are finished, remove their remaining integration objects and follow [RabbitMQ test environment cleanup](data-bridge-rabbitmq.md#clean-up). Removing the test container deletes its queues and remaining messages. Keep the shared EMQX broker and network when continuing to another integration.

## Next Steps

- [Review RabbitMQ settings](data-bridge-rabbitmq-reference.md).
- [Understand delivery and failure handling](delivery.md).
