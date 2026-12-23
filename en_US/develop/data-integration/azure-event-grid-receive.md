---
description: "Subscribe to Event Grid MQTT messages and republish them under azure/ in your EMQX deployment."
---

# Receive Azure Event Grid Messages in MQTT

Subscribe to Event Grid MQTT messages and republish them under `azure/` in your EMQX deployment.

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

## Create the Source and Rule

1. In **Integration -> Rules**, create `event-grid-to-mqtt`.
2. Remove the default Message input under **Data Inputs** and choose **Add Input -> Azure Event Grid -> Create Source**.
3. Name the Source `event-grid-in` and select `my-event-grid`.
4. Set **Topic** to `devices/event-grid-test/messages` and **QoS** to `1`. The EMQX identity must have subscriber permission for this topic space. Use a non-overlapping topic from the sending task to prevent feedback.
5. Create the Source and confirm:

```sql
SELECT * FROM "$bridges/azure_event_grid:event-grid-in"
```

Under **Action Outputs**, add **Republish**:

| Field | Value |
| --- | --- |
| Topic | `azure/${topic}` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

Save the rule. For more than one Source connection, [shared subscriptions](azure-event-grid-reference.md) can distribute messages across members; first validate the single-connection path.

## Verify the Local Message

Subscribe on your local EMQX client machine first:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i event-grid-check-sub -t azure/devices/event-grid-test/messages -q 1
```

Wait for the local subscription and Source connection. Connect the separate Event Grid test client in MQTTX Desktop using its TLS certificate, authentication name, and unique client ID. Publish `{"test_id":"event-grid-in-001","temperature":25.6}` to `devices/event-grid-test/messages` at QoS 1, Retain off.

Confirm your **local** subscriber receives the payload on `azure/devices/event-grid-test/messages`. If it does not, check the test client's publisher permission, EMQX's subscriber permission, and Republish errors.

## Clean Up

Disconnect the clients, disable the receiving rule, and remove its Source. Remove the connector only if unused. Inspect namespace session settings before deleting test identities; clearing an EMQX rule does not itself prove remote session data has been removed.

See [Event Grid reference](azure-event-grid-reference.md) and [delivery behavior](delivery.md).
