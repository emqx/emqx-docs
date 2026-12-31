---
title: Manage Agents
---

<span id="manage-agents"></span>

# Register and Manage A2A Agents

Register an Agent Card, discover it from another MQTT client, and verify that EMQX reports the agent's connection state. This guide uses EMQX Enterprise 6.3.4; it tests discovery and administration, not agent task execution.

<span id="before-you-begin"></span>

## Prerequisites

The A2A Registry is available from EMQX 6.2.0.

- Use a private EMQX deployment with administrator access and MQTT 5 clients. The examples assume your own broker at `127.0.0.1:1883`; replace this address for a remote deployment and use its TLS and authentication settings.
- Keep [retained messages](../../../get-started/messaging/mqtt-retained-message.md) enabled. The Registry stores and lists retained Agent Cards.
- Grant the agent access to its discovery topic and the observer permission to subscribe. Bind the agent's MQTT Client ID to its authenticated identity.
- Check [mountpoints and namespace overrides](./architecture.md#mountpoints-and-namespaces). A successful publish to an unrecognized mounted topic does not prove registration.
- Do not run two clients with the same Client ID: a new connection can take over the existing connection.

<span id="enable-the-a2a-registry"></span>

<span id="via-the-dashboard"></span>

## Enable the Registry

In the EMQX Dashboard, go to **A2A Registry** -> **Settings**. Turn on **Enable A2A Registry**, leave **Validate Schema** enabled, and save your changes.

<span id="via-configuration-file"></span>

For configuration-managed deployments, add this to the appropriate [configuration source](../../../guides/configuration/configuration.md), following its precedence and restart requirements:

```hocon
a2a_registry {
  enable = true
  validate_schema = true
}
```

| Setting | 6.3.4 Default | Meaning |
| --- | --- | --- |
| `enable` | `false` | Enables Registry hooks and management operations. |
| `validate_schema` | `true` | Validates card payloads against the bundled Agent Card JSON schema. If disabled, payloads must still be JSON objects. |

These are the Registry's configuration fields in 6.3.4. Configure transport, payload limits, and access control through their respective EMQX features; do not add unsupported Registry fields for registration rate limits or JWKS fetching.

## Prepare an Agent Card

Save the following as `agent-card.json` on the computer where your publishing client runs. The example advertises a local test endpoint; replace the interface address with the actual agent transport endpoint for your deployment.

```json
{
  "name": "IoT Operations Agent",
  "description": "Inspects factory alerts.",
  "supportedInterfaces": [
    {
      "url": "mqtt://127.0.0.1:1883",
      "protocolBinding": "MQTT",
      "protocolVersion": "1.0"
    }
  ],
  "version": "1.0.0",
  "capabilities": {"streaming": true},
  "defaultInputModes": ["text/plain"],
  "defaultOutputModes": ["text/plain"],
  "skills": [
    {
      "id": "inspect",
      "name": "Inspect alert",
      "description": "Inspects a factory alert.",
      "tags": ["diagnostics"]
    }
  ]
}
```

The card describes an agent; it does not create its implementation. Use the [Agent Card reference](./architecture.md#agent-card-contract) when adding capabilities or security metadata.

Choose one of the following three registration methods for this card. The screenshots show the controls. Use the IDs and complete JSON in this guide.

<span id="register-an-agent"></span>

<span id="via-mqttx"></span>

## Register through MQTT

Use [MQTTX Desktop](https://mqttx.app/downloads) to keep the agent connection open while checking online status.

1. Create an observer connection using MQTT 5 and a distinct Client ID such as `a2a-observer-001`.
2. Subscribe the observer to `$a2a/v1/discovery/com.example/factory-a/+` at QoS 1.
3. Create the agent connection with Client ID `com.example/factory-a/iot-ops-agent-001`, using MQTT 5.

   <img src="./assets/register_agent_mqttx_connection.png" alt="MQTTX connection settings" width="1370" height="904" style="max-width: 100%; height: auto;" />

4. Publish the complete `agent-card.json` payload to `$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001`, with **QoS** set to `1` and **Retain** enabled.

   <img src="./assets/register_agent_mqttx_send.png" alt="MQTTX publish settings" width="1462" height="1284" style="max-width: 100%; height: auto;" />

5. Confirm that the observer receives the same card and that **A2A Registry** lists the agent. While the connection is open, the delivered discovery message has `a2a-status=online` and `a2a-status-source=emqx`.

Each identity segment must use only letters, digits, periods, underscores, or hyphens. EMQX checks that the publishing Client ID matches the discovery topic's organization, unit, and agent IDs.

### Use MQTTX CLI for a One-Shot Registration

Run [MQTTX CLI](https://mqttx.app/cli) on a computer that can reach your broker. Stop the Desktop agent connection first if it uses the same Client ID.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'com.example/factory-a/iot-ops-agent-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001' \
  -m "$(cat agent-card.json)" -q 1 -r
```

The one-shot publisher can disconnect after publishing. Its retained card remains registered, but the Registry can then show it as **offline**. Use registry/card readback as the success signal.

::: warning Verify Storage and Delivery
In 6.3.4, an invalid card, a mismatched publishing Client ID or a non-retained card can be blocked by the Registry even when the publisher receives a PUBACK with a non-error reason code. Confirm the expected card in the Registry and at the subscriber. When updating a card, compare its contents; a previous valid card can remain after a rejected update.
:::

<span id="via-the-dashboard-1"></span>

## Register through the Dashboard

1. Check the current namespace in the Dashboard. If no namespace is selected, EMQX registers the agent in the global namespace. Go to **A2A Registry** and click **Register Agent**.
2. Set **Organization ID** to `com.example`, **Unit ID** to `factory-a`, and **Agent ID** to `iot-ops-agent-001`.
3. Paste the complete card into **Agent Card JSON**. Click **Help** to review the required fields and example.
4. Click **Register Agent**.

Administrative registration stores the card without starting the agent. An offline status is expected until its matching MQTT connection is present.

<span id="via-the-cli"></span>

## Register through the Node CLI

Starting in EMQX 6.3.4, if the A2A Registry is disabled, `emqx ctl a2a_registry` commands print a JSON error containing `A2A Registry is not enabled` and exit with a nonzero status.

Place `agent-card.json` on the EMQX node, readable by the EMQX service user. Run the following in the EMQX installation environment:

```bash
emqx ctl a2a_registry register \
  com.example factory-a iot-ops-agent-001 /path/to/agent-card.json
```

Pass the three identifiers as command arguments. The file contains the Agent Card shown above. In Docker, copy the file into the container and run the command there, using the container's file path.

<span id="view-registered-agents"></span>

## View and Discover Agents

<span id="via-the-dashboard-2"></span>

### View Cards in the Dashboard

In **A2A Registry**, filter agents by **Organization ID**, **Unit ID**, and **Agent ID**. All three filters require an exact match. The list also shows the agent’s name, version, namespace, description, and connection status.

Click **Edit** in the agent’s row to view or copy the contents of **Agent Card JSON**. Click **Cancel** to return to the list without making changes, or edit the card and click **Save**.

<img src="./assets/view_agent_via_dashboard.png" alt="Registered agents" width="1585" height="419" style="max-width: 100%; height: auto;" />

<span id="via-the-cli-1"></span>

### Query Cards on an EMQX Node

```bash
emqx ctl a2a_registry list
emqx ctl a2a_registry list --org-id com.example --status online
emqx ctl a2a_registry get com.example factory-a iot-ops-agent-001
emqx ctl a2a_registry stats
```

The `get` command returns the card record or `null` if no matching card exists. The `stats` command counts registered cards in the specified namespace, including cards for offline agents.

These commands query the global namespace by default. To query a managed namespace such as `tenantA`, specify `--namespace`.

```bash
emqx ctl a2a_registry list --namespace tenantA --org-id com.example
emqx ctl a2a_registry get --namespace tenantA com.example factory-a iot-ops-agent-001
emqx ctl a2a_registry stats --namespace tenantA
```

<span id="discover-agents-via-mqtt"></span>

### Discover Agents through MQTT

Choose the narrowest required filter:

| Scope | Topic Filter |
| --- | --- |
| Organization | `$a2a/v1/discovery/com.example/+/+` |
| Unit | `$a2a/v1/discovery/com.example/factory-a/+` |
| One agent | `$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001` |

Run a subscriber from your client computer:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'a2a-observer-cli-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/+' -v
```

After you subscribe, you normally receive the matching retained Agent Cards. Starting in EMQX 6.3.4, if the retained message dispatcher queue is full, a wildcard subscription may receive only some of the cards or none at all. Check the EMQX logs for `retained_read_dropped` warnings or use `emqx ctl a2a_registry list` to check which agents are registered.

`-v` prints the topic with the payload; inspect MQTT 5 properties in a client that exposes them to review liveness. Read the [liveness boundary](./architecture.md#connection-liveness) before treating a card as a health check.

<span id="via-the-dashboard-3"></span>

<span id="via-mqtt"></span>

<span id="via-the-cli-2"></span>

## Remove an Agent

Deleting a card removes discovery state. It does not disconnect the agent or prevent it from registering again. Stop its registration loop first if the removal must persist.

| Interface | Action |
| --- | --- |
| Dashboard | Click **Delete** in the agent’s row. Verify the namespace, organization ID, unit ID, agent ID, and card contents in the confirmation dialog, then click **Delete**. |
| MQTT | From the matching agent Client ID, publish an empty payload to its discovery topic with Retain enabled and QoS 1. |
| Node CLI | Run `emqx ctl a2a_registry delete com.example factory-a iot-ops-agent-001`. Add `--namespace tenantA` before the identifiers for a namespace-specific card. |

For a one-shot MQTT deletion, disconnect any existing client with that same ID first:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'com.example/factory-a/iot-ops-agent-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001' \
  -m '' -q 1 -r
```

Verify that CLI `get` returns `null` and a fresh discovery subscription receives no retained card for the agent. Close test clients and remove the local card file when finished.

## Diagnose Missing or Stale Cards

| Symptom | Check |
| --- | --- |
| Registry reports retained messages are disabled. | Enable retained messages through its supported configuration, then retry. |
| The publisher receives a PUBACK but the new card is absent. | Registry enablement, card schema, Retain flag, exact publishing Client ID and topic/mountpoint. Inspect logs for Registry validation warnings. |
| The old card remains after an update. | Compare the full payload and verify whether the update was rejected. |
| A registered card is offline. | Confirm an active connection with the stored Client ID; CLI/Dashboard registration alone starts no connection. |
| Existing subscribers did not receive a status change. | Connection status is annotated on delivery. Use card republishing/Will behavior or request/reply health checks for proactive detection. |
| A deleted card reappears. | Stop or reconfigure the agent process that republishes it. |

Continue with [A2A request/reply and task state](./architecture.md#request-reply-and-task-state).
