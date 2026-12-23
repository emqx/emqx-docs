---
description: "Route MQTT payloads through a RabbitMQ exchange to a queue. Publish two messages, then inspect the queue to confirm both arrived."
---

# Send MQTT Messages to RabbitMQ

Route MQTT payloads through a RabbitMQ exchange to a queue. Publish two messages, then inspect the queue to confirm both arrived.

**Tested environment:** EMQX 6.3.1, RabbitMQ 4.1.8, and MQTTX CLI 1.13.0 on a macOS ARM64 Docker host. The Connector, Sink, and rule were created in Dashboard with Batch Size `1`. Both payloads were retrieved from the destination queue with the expected exchange, routing key, and persistent delivery mode.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), `curl`, and EMQX Dashboard access. This tutorial uses EMQX Enterprise 6.3.1 and RabbitMQ 4.1.8 in a disposable local test environment with public sample credentials. For an existing deployment, use an address reachable **from every EMQX node**, an account with the required virtual-host permissions, and TLS as appropriate.

If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration.

Open [Dashboard](http://127.0.0.1:18083). This separate test broker accepts MQTT connections without credentials; it does not inherit the authentication and authorization settings from Quick Start.

## Prepare RabbitMQ

Run on your computer. The AMQP listener stays inside the Docker network. The management API is available only on your computer at port `15672`:

```bash
docker run -d --name docs-di-rabbitmq --network emqx-integration-network --network-alias rabbitmq --hostname docs-di-rabbitmq -e RABBITMQ_DEFAULT_USER=setup -e RABBITMQ_DEFAULT_PASS=emqx-root-local-demo -e RABBITMQ_DEFAULT_VHOST=docs-di -p 127.0.0.1:15672:15672 rabbitmq:4.1.8-management
docker exec docs-di-rabbitmq rabbitmq-diagnostics -q ping
```

Initialization can take a minute. Repeat the readiness check until it succeeds, then check that the management API responds:

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/overview
```

Create the application account used by the EMQX Connector:

```bash
docker exec docs-di-rabbitmq rabbitmqctl add_user emqx emqx-local-demo
docker exec docs-di-rabbitmq rabbitmqctl set_permissions -p docs-di emqx '^$' '^docs_out$' '^docs_incoming$'
```

These permissions let `emqx` publish to exchange `docs_out` and consume queue `docs_incoming` in virtual host `docs-di`. The account cannot create resources and does not have management access. The `setup` account prepares and inspects this test environment; do not use it in the Connector. Keep these public credentials in the disposable test environment. Do not enable remote access for RabbitMQ's default `guest` account.

<a id="1-create-the-exchange-and-queue"></a>

## Create the Exchange and Queue

Run on your computer, using the test setup account:

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/exchanges/docs-di/docs_out -d '{"type":"direct","durable":true,"auto_delete":false,"internal":false,"arguments":{}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing -d '{"routing_key":"docs.telemetry","arguments":{}}'
```

Successful creation can return an empty body. Verify the binding:

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing
```

The result must include source `docs_out`, destination `docs_outgoing`, and routing key `docs.telemetry`. Alternatively, open the [RabbitMQ management UI](http://127.0.0.1:15672), sign in with `setup` / `emqx-root-local-demo`, and inspect the same exchange, queue, and binding in virtual host `docs-di`.

The exchange, queue, and binding must exist before testing the Sink. A durable exchange preserves exchange metadata; it does not make every message durable by itself.

## Create the Connector

1. In Dashboard, open **Integration -> Connectors**. On an empty list, select the **RabbitMQ** card. If Connectors already exist, select **Create -> RabbitMQ -> Next**. Enter:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_rabbitmq` |
   | Servers | `rabbitmq` |
   | Port | `5672` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Virtual Host | `docs-di` |
   | Enable TLS | Off for this isolated local test environment |

2. Select **Test Connectivity** and confirm it succeeds, then select **Create**. In the **Created Successfully** dialog, select **Back to Connector List**. Confirm `docs_rabbitmq` is connected.

`127.0.0.1` inside the EMQX container refers to that container, not RabbitMQ. Use the network alias `rabbitmq` and AMQP port `5672`, not management port `15672`.

You can reuse this Connector for the [receive task](data-bridge-rabbitmq-receive.md). The [RabbitMQ reference](data-bridge-rabbitmq-reference.md) covers multiple nodes and message properties.

<a id="2-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `docs_rabbitmq_send` and replace the SQL with:

   ```sql
   SELECT payload
   FROM "docs/rabbitmq"
   ```

2. Select **Add Action**. Set **Type of Action** to **RabbitMQ** and leave **Action** at **Create Action**. Enter:

   | Field | Value |
   | --- | --- |
   | Name | `docs_rabbitmq_sink` |
   | Connectors | `docs_rabbitmq` |
   | Exchange | `docs_out` |
   | Routing Key | `docs.telemetry` |
   | Message Delivery Mode | `persistent` |
   | Wait for Publish Confirmations | On |
   | Payload Template | `${payload}` |

   Leave **Headers Template** and **Properties Template** empty. Under **Advanced Settings**, set **Batch Size** to `1` for this first test. Keep the other settings unchanged.

3. Select **Create** in the Action form. Confirm `docs_rabbitmq_sink` appears in **Action Outputs**, then select **Save** on the main rule page. Creating the Sink alone does not save the rule.

   Persistent mode and durable resources address RabbitMQ persistence. Publisher confirmation is a broker-acceptance checkpoint, not proof that a consumer processed the message.

<a id="3-verify-the-queued-message"></a>

## Verify the Queued Message

Run on your computer:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-001","temperature":21.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-002","temperature":22.5}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing/get -d '{"count":10,"ackmode":"ack_requeue_true","encoding":"auto","truncate":50000}'
```

Confirm the response contains both event IDs in its `payload` fields, with temperatures `21.5` and `22.5`. Each record should show exchange `docs_out`, routing key `docs.telemetry`, and `properties.delivery_mode` equal to `2` (persistent). Allow a few seconds for delivery and repeat the queue query if needed. Use new event IDs when repeating the publication.

The query requeues the fetched messages, so another query can return the same records. It is a development check; use an AMQP consumer for application traffic. Alternatively, open **Queues and Streams -> docs_outgoing -> Get messages** in the RabbitMQ management UI and choose an acknowledgment mode that requeues the test messages. Reading with acknowledgment and no requeue removes them.

In Dashboard, inspect the rule and Sink counters if a message is missing. A connected Connector or increased matched count is an intermediate check; matching queue records confirm this route.

## If the Queue Is Empty

| Symptom | What to check |
| --- | --- |
| Connector disconnected | RabbitMQ readiness, shared Docker network, `rabbitmq:5672`, virtual host `docs-di`, account permissions, and TLS settings. |
| Rule does not match | Exact MQTT topic `docs/rabbitmq`, enabled rule, and the EMQX instance receiving the publication. |
| Rule matches but the Sink fails | Exchange existence, write permission on `docs_out`, and Sink error details. |
| Sink succeeds but no message appears | Queue binding, routing key `docs.telemetry`, matching virtual host, and whether another consumer already removed the messages. Publisher confirms do not prove that an unroutable message reached a queue. |
| Earlier records appear again | This verification query requeues messages. Match a new event ID to distinguish a new delivery. |

## Clean Up

If continuing to [Receive RabbitMQ messages in MQTT](data-bridge-rabbitmq-receive.md), keep the RabbitMQ container and shared Connector. You can delete rule `docs_rabbitmq_send`, then Sink `docs_rabbitmq_sink`, when you no longer need the send flow.

When both RabbitMQ tasks are finished, remove their rules, Sink, and Source before deleting the unused Connector. The following commands delete this test environment's RabbitMQ data, accounts, virtual host, queues, and messages. Run them only for the container created above:

```bash
docker stop docs-di-rabbitmq
docker rm -v docs-di-rabbitmq
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with another integration. When all integration tutorials are finished, follow the [shared test environment cleanup in the HTTP tutorial](data-bridge-webhook.md#clean-up). Skip HTTP-specific resources you did not create.

## Next Steps

- [Receive RabbitMQ messages in MQTT](data-bridge-rabbitmq-receive.md), reusing the Connector and local test environment.
- [Configure message headers and properties](data-bridge-rabbitmq-reference.md).
- [Understand delivery and failure handling](delivery.md).
