# Delayed Publish

Delayed Publish is an extended MQTT feature supported by EMQX. When a client publishes a message to EMQX with the topic prefix `$delayed/{DelayInteval}`, it triggers the delayed publish feature. The messages will be published after a period of time predefined by the user.

The specific format of the delay-publish topic is as below:

```bash
$delayed/{DelayInterval}/{TopicName}
```

- `$delayed`: Messages prefixed with `$delay` will be treated as messages that need to be delayed. The delay interval is determined by the content of the next topic level.
- `{DelayTime}`: Specify the time interval or timestamp for delaying the publishing of this MQTT message with the unit of seconds. If it's an interval, the maximum allowed interval is 42949669 seconds (about 497 days). If it's a timestamp, it cannot be earlier or later than 42949669 seconds from the current system time. The message is discarded if it fails to parse `{DelayTime}` as an integer or if it's not in the valid range.
- `{TopicName}`: The topic name of the MQTT message.

Example:

- `$delayed/15/x/y`: Publish MQTT message to the topic `x/y` after 15 seconds
- `$delayed/60/a/b`: Publish MQTT message to the topic `a/b` after 1 minute
- `$delayed/1743490800/chat/id`: Publish message to the topic `chat/id` on April 1st, 2025 at 9:00 (Stockholm timezone).
- `$delayed/3600/$SYS/topic`: Publish MQTT message to the topic  `$SYS/topic` after 1 hour

::: warning Incompatible with Listener Mountpoint
Delayed publish does not work for clients connected through a listener with a [mountpoint](../../guides/configuration/listener.md#mountpoint) configured. EMQX applies the mountpoint before it matches the `$delayed/` prefix, so the message is routed immediately as an ordinary message to the mounted literal topic, such as `mp/$delayed/10/t`. No error is reported to the client.
:::

## Configure Delayed Publish via Dashboard

1. Open EMQX Dashboard. In the left navigation menu, click **Management** -> **Delayed Publish**.

2. On the **Delayed Publish** page, you can configure as follows:

   - **Enable**: Enable or disable delayed publish. By default, it is enabled.
   - **Max Delayed Messages**: You can specify the max number of delayed messages.


<img src="./assets/configure-delayed-publish-dashboard.png" alt="configure-delayed-publish-dashboard" style="zoom:45%;" />

## Publish Delayed Messages with MQTTX Desktop

:::tip Prerequisite

Basic publishing and subscribing operations using [MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop)

:::

1. Start EMQX and MQTTX Desktop. Click the **New Connection** to create a client connection as a publisher.

   - Enter `Demo` in the **Name** field.
   - Enter the localhost `127.0.0.1` in **Host** to use as an example in this demonstration.
   - Leave other settings as default and click **Connect**.

   ::: tip

   More detailed instructions on creating an MQTT connection are introduced in [MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop).

   :::

   <img src="./assets/Configure-new-connection-general.png" alt="Configure-new-connection-general" style="zoom:35%;" />

2. Create another MQTT connection. Configure it as a subscriber.

3. Select the connection named `Demo` in the **Connections** pane. Type the topic name `$delayed/10/x/y` in the topic text box and type the message as `Delayed Message`.

   - `$delayed`: Indicates it is a delay message.
   - `10`: Indicates the delayed interval is 10 seconds.
   - `x/y`: Indicates the topic name of the message.

4. Select the connection named `Subscriber`. Click the **New Subscription** button to create a subscription.  Type `x/y` in the **Topic** textbox to subscribe to this topic. Click **Confirm**.

   <img src="./assets/subscribe-delayed-message.png" alt="subscribe-delayed-message" style="zoom:35%;" />

5. Select the connection named `Demo` in the **Connections** pane. Click the send button to send the `Delayed Message` with topic `$delayed/10/x/y`.

6. Wait for 10 seconds. You will see the connection named `Subscriber` receive the delayed message after 10 seconds.

   <img src="./assets/receive-delayed-message.png" alt="receive-delayed-message" style="zoom:35%;" />

## Publish Delayed Messages with MQTTX CLI

::: tip Prerequisite

Basic publishing and subscribing operations using [MQTTX CLI](../../develop/clients/test-clients.md#test-with-mqttx-cli)

:::

1. Create a new connection as a subscriber and subscribe to the topic `t/1`.

   ```bash
   mqttx sub -t t/1 -v
   ```

2. Open a new window in the terminal for the client as publisher. Use the following command to send a delayed message. The subscriber will receive the message after 5 seconds.

   ```bash
   mqttx pub -t "\$delayed/5/t/1" -m "Hello Delayed msg"
   ```

## Clear Retained Messages with Delayed Republish

A Republish action can queue a delayed message with the Retain flag set and an empty payload, even when `retainer.stop_publish_clear_msg` is `true`. The retained message stays available until the delay expires and EMQX processes the clear request. Starting with EMQX 6.3.4, EMQX counts the action as successful when the message enters the queue.
