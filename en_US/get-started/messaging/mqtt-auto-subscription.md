# Auto Subscribe

Auto Subscribe lets EMQX subscribe clients to predefined topics when they connect. Clients do not need to send a SUBSCRIBE packet. Before EMQX 5.0, this feature was called Proxy Subscription.

## Check Permissions and Scope

Rules apply to all connecting clients, including publishers. Saving a rule does not update existing connections. To give each device its own command topic, use `factory/${clientid}/command` and verify the resulting filter after the device reconnects.

Under the [`hardened` security profile](../../guides/access-control/security-profile.md), EMQX validates the filter, checks subscription permissions and MQTT capabilities, and runs subscription hooks. Under `legacy`, automatic subscriptions bypass these checks and hooks. The Dashboard warning that automatic subscriptions bypass authorization applies only to `legacy`. A management request to force a subscription is a separate privileged operation.

## Configure Auto Subscribe via Dashboard

1. Sign in to the Dashboard with permission to manage rules. Go to **Management** → **Auto Subscribe** and click **Add**.
2. Configure the following fields and click **Add**. The management API accepts up to 20 rules per update.

   | Field | Example | Options |
   | --- | --- | --- |
   | **Topic** | `factory/${clientid}/command` | Use a fixed filter or [placeholders](#placeholders). |
   | **QoS** (`qos`) | `1` | Request `0` (default), `1`, or `2`. The publication QoS also limits delivery. |
   | **No Local** (`nl`) | `False` | `False` (`0`, default) allows delivery to the publisher. `True` (`1`) excludes it. MQTT 5.0 prohibits No Local for shared subscriptions. |
   | **Retain as Published** (`rap`) | `False` | For live delivery, `False` (`0`, default) clears the RETAIN flag and `True` (`1`) preserves it. Neither affects storage. |
   | **Retain Handling** (`rh`) | `0` | For non-shared subscriptions, EMQX sends matching [retained messages](../../develop/mqtt/retained-messages.md) on every subscription (`0`, default), only for a new subscription (`1`), or never (`2`). Shared subscriptions do not receive retained messages when established. |

Alternatively, add the following rule to your [configuration](../../guides/configuration/configuration.md). Updating the array replaces the entire list. Keep any existing rules you still need.

```hocon
auto_subscribe.topics = [
  {
    topic = "factory/${clientid}/command"
    qos = 1
    nl = 0
    rap = 0
    rh = 0
  }
]
```

<a id="try-auto-subscription-using-mqttx-cli"></a>

## Verify the Subscription with MQTTX CLI

Use [MQTTX CLI](../../develop/clients/test-clients.md) to connect without sending a SUBSCRIBE packet. The examples use a local broker. Adjust the address, credentials, and TLS settings for your deployment.

```bash
mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i auto-device1
```

In **Monitoring** → **Subscriptions**, filter by Client ID `auto-device1`. Verify that the topic is `factory/auto-device1/command` and the QoS is `1`. A successful connection alone does not confirm the subscription. The client receives no SUBACK for this operation.

<a id="try-auto-subscription-using-mqttx-desktop"></a>

## Verify Delivery with MQTTX Desktop

Use the same Client ID as in the CLI example to verify that the device receives commands without explicitly subscribing.

1. Stop `mqttx conn` with Ctrl+C. It does not display incoming payloads. If a new connection uses the same Client ID, EMQX disconnects the existing client.
2. Connect to the same broker in MQTTX Desktop with Client ID `auto-device1`. Do not add a subscription. Verify the automatic subscription in the Dashboard.
3. From a terminal, publish a command to the device.

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i auto-command-publisher \
     -t factory/auto-device1/command -q 1 -m auto-command-001
   ```

4. Verify that `auto-device1` receives `auto-command-001`. The publisher also matches the rule, but its topic is `factory/auto-command-publisher/command`.

### Compare a Fixed Topic

The screenshots below show a separate example with the fixed topic `a/1`. Some labels differ in earlier Dashboard versions. Use this rule only in an isolated test environment because every connecting client subscribes to the same topic.

1. Add `a/1` with the default options. Check that the rule appears in the list.

   ![Add a fixed topic](./assets/config-auto-subscribe-dashboard.png)

   ![Saved rule](./assets/auto-sub-success.png)

2. Connect `Demo` and `Subscriber` with different Client IDs. Publish to `a/1` from `Demo`. With **No Local** set to `False`, both clients receive the message. Check both subscriptions in the Dashboard.

   ![Publisher connection](./assets/Configure-new-connection-general.png)

   ![Two subscriptions to a/1](./assets/view-auto-sub-dashboard.png)

3. Run `mqttx conn -h 127.0.0.1 -p 1883 -i emqx_c` and check that `emqx_c` also subscribes to `a/1`. Press Ctrl+C when finished.

   ![Subscription for emqx_c](./assets/auto-sub-emqx_c.png)

## Placeholders

| Placeholder | Value |
| --- | --- |
| `${clientid}` | Effective Client ID. For example, `a/${clientid}` becomes `a/emqx_c` for `emqx_c`. |
| `${username}` | Username. If undefined, EMQX skips this rule and logs `auto_subscribe_ignored` with reason `username_undefined`. |
| `${host}` | Peer IP address as seen by EMQX. NAT or a proxy can change this address. |
| `${port}` | Peer port. It can change on reconnect. |

Validate the resulting filters and permissions for clients with missing usernames or shared addresses. Client identifiers and addresses alone do not establish tenant isolation.

## Change or Remove Rules

Save the updated list, reconnect a test client, and check its [subscriptions](../../guides/dashboard/subscriptions/overview.md) and received messages. If a subscription is missing, check feature availability, placeholder values, authorization, capability limits, and subscription hooks.

Remove the test rules when finished. Removing a rule does not cancel existing subscriptions. Unsubscribe explicitly or end the affected sessions if you can discard their state.
