---
description: "Forward MQTT messages from EMQX in Security Zone I\u2013II through Nari SysKeeper to a receiving EMQX deployment in Zone III. Confirm arrival with an MQTT subscriber in Zone III."
---

# Send MQTT Messages Through SysKeeper

Forward MQTT messages from EMQX in Security Zone I–II through Nari SysKeeper to a receiving EMQX deployment in Zone III. Confirm arrival with an MQTT subscriber in Zone III.

## Before You Begin

- Two existing EMQX Enterprise deployments and Dashboard access to manage Connectors and rules on each deployment.
- A configured Nari SysKeeper network path between the security zones. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Start a Nari SysKeeper Proxy in Security Zone III

To deliver MQTT messages through Nari SysKeeper, you need to enable a data proxy in Zone III to receive connections from the SysKeeper Forwarder in Zone I-II.

1. Go to Dashboard, and click **Integration** -> **Connector**.

2. Click **Create** on the top right corner of the page. Select the **SysKeeper Proxy** and click **Next**:

3. Enter a name for the Connector. The name should combine upper/lower case letters or numbers, for example, `my_sysk_proxy`.

4. Set **Listen Address** to the receiving Zone III interface on port `9002`. Use `0.0.0.0:9002` only when listening on all interfaces is intended. The SysKeeper Proxy will start a TCP listener. Make sure that the port is not occupied by other processes and that the firewall allows access to this port.

5. Leave the values of other configuration options as default.

6. Click the **Create** button.

Now you have created a Nari SysKeeper Proxy in the Security Zone III. Next, you need to create a Nari SysKeeper Forwarder.

## Create a Connector

1. Go to EMQX Dashboard, and click **Integration** -> **Connector**.

2. Click **Create** on the top right corner of the page. Click to select the **SysKeeper Forwarder** and click **Next**.

3. Enter a name for the Connector. The name should combine upper/lower case letters or numbers, for example, `my_sysk`.

4. Set the **Server** to the address of the SysKeeper proxy server, for example, `172.17.0.1:9002`.

   - The address `172.17.0.1` is the virtual IP address configured by SysKeeper for Security Zone III.
   - The port `9002` is the listening port configured by the SysKeeper Proxy of EMQX in Security Zone III.

5. Before clicking **Create**, you can click **Test Connectivity** to test that the Connector can connect to the SysKeeper Proxy.

6. Click **Create** to complete the creation of the Connector. In the pop-up dialogue, you can click **Back to Connector List** or click **Create Rule** to continue to create a rule and a Sink for specifying the data to be forwarded to SysKeeper. For details steps, refer to [Create a Rule with SysKeeper Forwarder Sink](#create-a-rule-with-syskeeper-forwarder-sink).

## Create a Rule with SysKeeper Forwarder Sink

1. Go to the EMQX Dashboard, and click **Integration -> Rules**.

2. Click **Create** on the top right corner of the page.

3. Enter a rule ID, for example, `my_rule`.

4. Enter the following statement in the SQL editor, which will forward the MQTT messages matching the topic pattern `t/#`:

   ```sql
   SELECT
     *
   FROM
     "t/#"

   ```

   Use [the Dashboard SQL test](../rules/create.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

5. Click the + **Add Action** button to define an action that will be triggered by the rule. With this action, EMQX sends the data processed by the rule to SysKeeper.

6. Select `SysKeeper Forwarder` from the **Type of Action** dropdown list. Keep the **Action** dropdown with the default `Create Action` value. You can also select a Sink if you have created one. This demonstration will create a new Sink.

7. Enter a name for the Sink. The name should combine upper/lower case letters and numbers.

8. Select the `my_sysk` just created from the **Connector** dropdown box.

9. Enter the configuration information:

   - **Topic**: Enter `${topic}` to preserve the original MQTT topic.
   - **QoS**: Enter `1` for this example.
   - **Message Template**: Enter `${payload}` to preserve the MQTT payload.

10. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](../delivery.md#fallback-actions) for more details.

11. Click **Create** to complete the Sink creation. Back on the **Create Rule** page, you will see the new Sink appear under the **Action Outputs** tab.

12. On the **Create Rule** page, verify the configured information. Click the **Create** button to generate the rule.

You can click **Integration** -> **Flow Designer** to view the topology. It can be seen that the messages under the topic `t/#` are published through SysKeeper Forwarder after parsing by the rule `my_rule`.

## Verify Delivery Across the Zones

1. In Zone III, open the **receiving** EMQX Dashboard -> **Diagnose -> WebSocket Client**. Connect using the receiving deployment's listener and credentials, then subscribe to `t/test`.
2. In Zone I–II, open the **sending** deployment's WebSocket Client and connect to that deployment.
3. Publish to `t/test` with QoS `1` and payload `{"test_id":"syskeeper-001","origin":"zone-I-II"}`.
4. Confirm the Zone III subscriber receives that exact test ID and payload. A successful forwarder connection is only an intermediate checkpoint.

If no message arrives, check the virtual IP and forwarded port configured on the SysKeeper device, the Zone III proxy listener and firewall, and the forwarding rule. Validate with both deployment owners before changing a production security-zone route.

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at syskeeper. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](../delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.

If the receiving proxy is unavailable, pending requests can remain in the action buffer. The default buffer mode is `memory_only`. With `volatile_offload`, EMQX can temporarily offload buffered requests to disk. Pending data in either mode is lost when the action or node restarts.
