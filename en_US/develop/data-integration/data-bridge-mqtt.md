---
description: "Forward MQTT messages to another broker with an EMQX Connector and Sink, then verify delivery at the remote subscriber."
---

# Send MQTT Messages to Another MQTT Broker

Publish local `t/#` messages on a second broker with a `pub/` topic prefix. Confirm delivery in a client connected to that second broker.

**Tested environment:** Two EMQX Enterprise 6.3.1 brokers in Docker and MQTTX CLI 1.13.0 on a macOS ARM64 host. The Connector, Sink, and rule were created in Dashboard. Two distinct messages reached the subscriber on the second broker at QoS 1.

You can continue from [Cache messages in Redis](data-bridge-redis.md) or start with the setup below.

## Before You Begin

- Start Docker and install [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation).
- If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration.
- Open the local [Dashboard](http://127.0.0.1:18083) with an account that can create Connectors and rules.

Start a second broker on the shared Docker network. Run on your computer:

```bash
docker run -d --name docs-di-remote --network emqx-integration-network --network-alias mqtt-remote --hostname docs-remote.emqx.local -e EMQX_NODE_NAME=emqx@docs-remote.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1884:1883 emqx/emqx-enterprise:6.3.1
docker exec docs-di-remote emqx ctl status
```

Wait for **is started**. If you already created `docs-di-remote` for the receiving tutorial, keep using it instead of running the creation command again.

| Connection | Address |
| --- | --- |
| MQTT clients -> local EMQX | `127.0.0.1:1883` |
| MQTT clients -> second broker | `127.0.0.1:1884` |
| Local EMQX Connector -> second broker | `mqtt-remote:1883` |

Both brokers accept anonymous MQTT connections in this disposable test environment. The second broker has no published Dashboard port. For your own remote service, use its reachable TCP/TLS listener and credentials authorized for the test topics; this Connector does not use WebSocket or QUIC.

Keep the two directions separate: local `t/#` is sent to remote `pub/t/#`; remote `f/#` is republished as local `sub/f/#`. Neither output matches the other direction's input, preventing a loop through these two tutorial rules.

## Create the Shared Connector

If `my-mqtt-bridge` already exists from the receiving tutorial and points to this second broker, reuse it and continue to [Create the Sending Rule](#create-the-sending-rule).

1. Open **Integration -> Connectors -> Create**, select **MQTT Broker**, and select **Next**. On an empty Connector list, select the **MQTT Broker** card directly. Configure:

   | Field | Value |
   | --- | --- |
   | Connector Name | `my-mqtt-bridge` |
   | Server Host | `mqtt-remote:1883` |
   | MQTT Version | `v5 (5.0)` |
   | Username / Password | Leave empty for this test environment |
   | Enable TLS | Off for this test environment |
   | Clean start | On; keep the default |
   | Advanced Settings -> Connection Pool Size | `1`; replace the default `8` |

   Leave the client ID prefix and static client IDs unset. For a remote TLS listener, enable TLS explicitly and configure its certificate settings; an address prefix alone does not enable TLS.

2. Select **Test Connectivity** and confirm it succeeds, then select **Create**. In the **Created Successfully** dialog, select **Back to Connector List** and confirm the Connector is connected. For a remote platform requiring fixed client IDs, configure [node-specific static client IDs](data-bridge-mqtt-reference.md#configure-static-client-ids). This Connector can be shared by the sending Sink and receiving Source.

## Create the Sending Rule

1. Open **Integration -> Rules -> Create**. Set **ID** to `mqtt-to-remote` and replace the SQL with:

   ```sql
   SELECT * FROM "t/#"
   ```

2. Select **Add Action**. Set **Type of Action** to **MQTT Broker** and leave **Action** at **Create Action**. Configure:

   | Field | Value |
   | --- | --- |
   | Name | `mqtt-send` |
   | Connectors | `my-mqtt-bridge` |
   | Topic | `pub/${topic}` |
   | QoS | `1` |
   | Retain | `false` |
   | Payload | `${payload}` |

3. Select **Create** in the Action form. Confirm `mqtt-send` appears under **Action Outputs**, then select **Save** on the main rule page. This maps `t/1` to `pub/t/1`. To preserve the incoming QoS or retain flag instead, use `${qos}` and `${flags.retain}` only when that behavior is intended and supported by the remote broker.

## Verify Delivery at the Remote Broker

In a terminal on your computer, subscribe to the **second broker** first and leave the subscriber running:

```bash
mqttx sub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-sub -t 'pub/t/1' -q 1
```

After the subscription succeeds, publish to the **local** EMQX listener in another terminal:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-001","temperature":25.6}'
```

Confirm the subscriber receives `mqtt-out-001` and `25.6` on `pub/t/1`. Publish a second message:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-002","temperature":25.6}'
```

Confirm `mqtt-out-002` arrives on the same topic. Use new test IDs if you repeat the test. The Connector's connected state and rule counters are intermediate checkpoints; the remote subscriber's matching payload confirms delivery through this route.

If nothing arrives, check that the rule is enabled, its SQL matches `t/1`, and the Sink uses `${payload}`. Confirm the subscriber connects to port `1884`, not the local broker's port `1883`. For another remote service, also check publish/subscribe authorization and TLS settings.

## Clean Up

Stop the subscriber with Ctrl+C. If continuing to [Receive remote MQTT messages](data-bridge-mqtt-receive.md), keep both brokers and `my-mqtt-bridge`. You can leave the sending rule enabled: its topic filter excludes the receiving tutorial's local output.

When finished with this direction, delete `mqtt-to-remote`, then `mqtt-send`. Delete `my-mqtt-bridge` only if no Source or other Action uses it. This example uses Retain `false`, so it does not intentionally create retained test data.

When neither tutorial needs the second broker, remove it. These commands delete its test data:

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

Keep `emqx-integration` and `emqx-integration-network` for another integration, or follow the [shared test environment cleanup](data-bridge-webhook.md#clean-up) after removing all destination containers.

Next: [Receive remote MQTT messages](data-bridge-mqtt-receive.md), [choose another integration](data-bridges.md), or review [MQTT bridge settings](data-bridge-mqtt-reference.md).
