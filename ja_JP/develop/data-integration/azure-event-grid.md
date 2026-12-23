---
description: "Publish local MQTT payloads to devices/emqx-docs/messages in an Event Grid MQTT namespace."
---

# Send MQTT Messages to Azure Event Grid

Publish local MQTT payloads to `devices/emqx-docs/messages` in an Event Grid MQTT namespace.

## Before You Begin

- Prepare an Azure Event Grid namespace with MQTT enabled. Copy its actual MQTT endpoint from the Azure portal; do not construct it from an assumed naming pattern.
- This task uses **X.509 client authentication**. Provision a client certificate/private key, register the client identity or CA chain according to your namespace authentication configuration, and configure topic spaces plus publisher/subscriber permission bindings. See [Microsoft's certificate authentication setup](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-certificate-chain-client-authentication).
- Prepare a separate authenticated test client so it does not replace the EMQX connection's session. Use the namespace's client authentication names and distinct client IDs.
- Use EMQX Enterprise 6.3. Allow its nodes to reach the Event Grid MQTT endpoint on TCP port `8883`. MQTTX local commands below assume EMQX at `127.0.0.1:1883`; supply your local listener's credentials/TLS if required.

## Create the Connector

In **Integration -> Connectors**, create an **Azure Event Grid** connector named `my-event-grid`:

| Field | Value |
| --- | --- |
| Server Host | Your namespace MQTT endpoint with port `8883` |
| MQTT Version | `5.0` for this example |
| Username | The registered client authentication name, unless an alternative authentication-name source is configured |
| Password | Leave empty for this X.509 flow |
| Enable TLS | Enabled; configure server trust, client certificate, and its private key |
| Clean Start | Enabled for the isolated test |
| Connection Pool Size | `1` for the first test |

Use **Static ClientId Entries** when a stable session name is needed: assign the entry to the actual EMQX node, choose a distinct client ID, and set that entry's username to the authentication name. Only explicitly assigned nodes connect when static entries are present. Keep session counts within the namespace limit.

Use **Test Connectivity**, then **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**. [The reference](azure-event-grid-reference.md) explains authentication, session limits, and supported MQTT features.

## Create the Sending Rule

In **Integration -> Rules**, create `mqtt-to-event-grid`:

```sql
SELECT * FROM "t/#"
```

Add **Action Outputs -> Azure Event Grid -> Create Action**, name it `event-grid-send`, and set:

| Field | Value |
| --- | --- |
| Connector | `my-event-grid` |
| Topic | `devices/emqx-docs/messages` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

Create the Action and save the rule. Event Grid supports QoS 0 and 1; do not forward an incoming QoS 2 unchanged. The remote topic must be covered by the EMQX identity's publisher permission binding.

## Verify the Remote Message

Configure MQTTX Desktop as the separate Event Grid test client: endpoint port `8883`, MQTT over TLS, client authentication name as username when required, distinct client ID, and that client's certificate/private key. Subscribe to `devices/emqx-docs/messages` at QoS 1 and wait for subscription confirmation.

On the **local EMQX client machine**, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-grid-out-001","temperature":25.6}'
```

Confirm the Event Grid test client receives this payload. The Azure portal's counters alone do not establish payload delivery. If the connection succeeds but no message arrives, inspect topic-space permission bindings for both clients and the Sink's actual topic.

## Clean Up

Disconnect the test client, disable the rule, and remove the test Action. Keep the connector if the receiving route uses it. Remove test-only clients, certificates, topic permissions, and namespace resources through your normal Azure process.

Next: [Receive Event Grid MQTT messages](azure-event-grid-receive.md) or [delivery behavior](delivery.md).
