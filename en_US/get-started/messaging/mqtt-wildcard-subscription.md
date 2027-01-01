# Wildcard Subscription

Use MQTTX Desktop to compare two subscriptions against the same set of temperature readings. Publish to concrete topic names and use [wildcards](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Topic_Names_and) only in subscription filters. A broad filter can increase broker and client load. See [Wildcard Subscriptions](../../develop/mqtt/wildcard-subscriptions.md) for filter design and troubleshooting.

## Single-Level Wildcard

`+` (U+002B) occupies an entire topic level, including an empty level. You can use it at the beginning, middle, or end of a filter, repeat it at different levels, or combine it with a final `#`.

| Filter | Result |
| --- | --- |
| `+`, `sensor/+` | Match one level or one level below `sensor`, respectively. |
| `sensor/+/temperature` | Matches `sensor/1/temperature` and `sensor/2/temperature`, but neither `sensor/temperature` nor `sensor/bedroom/1/temperature`. |
| `sensor+` | Invalid because `+` must occupy an entire level. |

## Multi-Level Wildcard

`#` (U+0023) matches zero or more levels. It must occupy the entire last level. For example, `sensor/#` matches `sensor`, `sensor/temperature`, and `sensor/1/temperature`. Both `sensor/bedroom#` and `sensor/#/temperature` are invalid. A filter starting with `#` or `+` does not match topics starting with `$`.

## Try Wildcard Subscription with MQTTX Client

Use two connections with distinct Client IDs. The publisher needs permission to publish to the test topics, and the subscriber needs permission to subscribe to both filters. The example assumes a local EMQX instance. For another deployment, use its listener address, credentials, and TLS settings.

1. Start EMQX and MQTTX Desktop. Click **New Connection** to create a client connection as a publisher.

   - Enter `Demo` in the **Name** field.
   - Enter the localhost `127.0.0.1` in **Host** to use as an example in this demonstration.
   - Leave other settings as default and click **Connect**.

   ::: tip

   More detailed instructions on creating an MQTT connection are introduced in [MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop).

   :::

   <img src="./assets/Configure-new-connection-general.png" alt="Publisher connection settings" style="zoom:35%;" />

2. Click **+** in **Connections**. Use the same broker settings, set **Name** to `Subscriber`, and click **Connect**.

3. Select `Subscriber` and click **+ New Subscription**. Enter `testtopic/+/temperature` in **Topic**. Click **Confirm** and wait for the subscription to succeed.

   <img src="./assets/wildcard-sub-1.png" alt="Single-level wildcard subscription" style="zoom: 38%;" />

4. Select `Demo`. Choose JSON as the payload format and send `{"msg":"28 degree"}` to `testtopic/room1/temperature`. Send the same payload to `testtopic/room2/temperature`.

   <img src="./assets/wildcard-sub-2.png" alt="Temperature messages for two rooms" style="zoom:40%;" />

5. Select `Subscriber` and verify that both messages arrived. The `+` wildcard matches either `room1` or `room2`.

   <img src="./assets/wildcard-sub-3.png" alt="Messages received from both rooms" style="zoom:40%;" />

6. Click **+ New Subscription**, enter `testtopic/#` in **Topic**, and click **Confirm**. Wait for the subscription to succeed.

7. Select `Demo` and send the same JSON payload to `testtopic/bedroom/room1/temperature`.

8. Select `Subscriber` and verify that only `testtopic/#` matches the new message. The two levels `bedroom/room1` cannot match a single `+`.

   <img src="./assets/wildcard-sub-4.png" alt="Message matching only the multi-level wildcard" style="zoom:40%;" />
