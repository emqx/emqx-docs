---
description: "Receive messages from another MQTT broker through an EMQX Source and verify local republishing without forwarding loops."
---

# Receive Messages From Another MQTT Broker

Subscribe to `f/#` on a second broker and republish those messages locally under `sub/`. Confirm delivery in a client connected to the local EMQX broker.

**Tested environment:** Two EMQX Enterprise 6.3.1 brokers in Docker and MQTTX CLI 1.13.0 on a macOS ARM64 host. The Connector, Source, and rule were created in Dashboard. Two distinct messages published to the second broker reached the local subscriber at QoS 1.

You can continue from [Send messages to another MQTT broker](data-bridge-mqtt.md) or start with the setup below.

## Before You Begin

- Start Docker and install [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation).
- If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration.
- If `docs-di-remote` is not running, complete the [second-broker setup](data-bridge-mqtt.md#before-you-begin), then return here. The sending Sink and rule are not required for this direction.
- Open the local [Dashboard](http://127.0.0.1:18083) with an account that can create Connectors and rules. The local test environment accepts anonymous clients; your local subscriber must be allowed to subscribe to `sub/f/1` if you use another deployment.

Clients reach the local broker at `127.0.0.1:1883` and the second broker at `127.0.0.1:1884`. The Connector reaches the second broker within Docker at `mqtt-remote:1883`. For your own remote service, use its reachable TCP/TLS listener and credentials authorized to subscribe to `f/#`. The Connector does not use WebSocket or QUIC.

The sending tutorial uses local `t/#` -> remote `pub/t/#`. This tutorial uses remote `f/#` -> local `sub/f/#`. Keep these inputs and outputs separate when running both directions.

## Create the Shared Connector

Reuse `my-mqtt-bridge` from the sending tutorial. If it does not exist, follow [Create the shared connector](data-bridge-mqtt.md#create-the-shared-connector), then return here. Use `mqtt-remote:1883`, MQTT `5.0`, **Connection Pool Size** `1`, and TLS off for this test environment. Confirm the Connector is connected before adding the Source.

## Create the Source and Rule

1. Open **Integration -> Rules -> Create** and set **ID** to `remote-to-mqtt`.
2. Under **Data Inputs**, select the default **Message** card, select **Delete**, and confirm. This removes the MQTT input from the unsaved rule.
3. Select **Add Input**. Set **Input Type** to **MQTT Broker** and leave **Source** at **Create Source**.
4. Set **Name** to `mqtt-in` and **Connectors** to `my-mqtt-bridge`.
5. Set **Topic** to `f/#` and **QoS** to `1`. Keep **No Local** off and **Retain As Published** on; the separate topic paths prevent reflection through these tutorial rules.
6. Select **Create**. The form closes and adds the Source to **Data Inputs**. Confirm the generated SQL refers to the actual Source name:

```sql
SELECT * FROM "$sources/mqtt:mqtt-in"
```

For a cluster or multiple Connector connections, use `$share/emqx-docs/f/#` if the remote service supports shared subscriptions. Otherwise, each matching subscription can receive its own copy. Confirm the remote service's shared-subscription and authorization behavior before changing the single-connection test environment.

Select **Action Outputs**, then **Add Action**. Set **Type of Action** to **Republish** and configure:

| Field | Value |
| --- | --- |
| Topic | `sub/${topic}` |
| QoS | `${qos}` |
| Retain | `false` |
| Payload | `${payload}` |
| Direct Dispatch | `false`; keep the default |

Select **Add**. Confirm **Republish** appears under **Action Outputs**, then select **Save** on the main rule page. Source data is not published to local MQTT subscribers until the Republish Action runs. The Source's retain flag is `${retain}`; `${flags.retain}` belongs to local MQTT-message input. This tutorial explicitly uses `false` to avoid retaining the republished test messages.

## Verify the Local MQTT Message

In a terminal on your computer, subscribe on the **local** EMQX listener first and leave the subscriber running:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i local-check-sub -t 'sub/f/1' -q 1
```

Wait for the subscription to succeed and for the Source to connect. In another terminal on your computer, publish to the **second broker** on port `1884`:

```bash
mqttx pub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-pub -t 'f/1' -q 1 -m '{"test_id":"mqtt-in-001","temperature":25.6}'
```

Confirm the local subscriber receives `mqtt-in-001` and `25.6` on `sub/f/1`. Publish a second message:

```bash
mqttx pub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-pub -t 'f/1' -q 1 -m '{"test_id":"mqtt-in-002","temperature":25.6}'
```

Confirm `mqtt-in-002` arrives on the same local topic. Use new test IDs when repeating the tutorial. A connected Source or increasing rule counters alone does not confirm that a local subscriber received the message.

If nothing arrives, check that the publisher uses port `1884`, the subscriber uses `1883`, the rule is enabled, and the Republish payload is `${payload}`. For duplicate copies, inspect Connector pool size and cluster subscriptions. If repeated forwarding develops, disable the affected rules and compare both directions' input and output topics. **No Local** is limited to messages published by the same MQTT 5.0 connection; it does not prevent every cross-broker loop.

## Clean Up

Stop the subscriber with Ctrl+C. In Dashboard, delete `remote-to-mqtt`, then `mqtt-in`.

If you also completed the sending tutorial and have not already removed its resources, delete `mqtt-to-remote`, then `mqtt-send`. Delete `my-mqtt-bridge` only after neither direction uses it. For a remote service with persistent sessions, inspect its subscriptions and session expiry according to your Clean Start/session settings.

When finished with both directions, remove the second broker. These commands delete its test data:

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with another integration. Otherwise, follow the [shared test environment cleanup](data-bridge-webhook.md#clean-up) after removing all destination containers.

Next: [Choose another integration](data-bridges.md), return to [Send messages to another MQTT broker](data-bridge-mqtt.md), or review [MQTT Source fields and retain behavior](data-bridge-mqtt-reference.md) and [delivery behavior](delivery.md).
