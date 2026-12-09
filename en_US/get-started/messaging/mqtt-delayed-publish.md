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

Basic publishing and subscribing operations using [MQTTX Desktop](./publish-and-subscribe.md#mqttx-desktop)

:::

1. Start EMQX and MQTTX Desktop. Click the **New Connection** to create a client connection as a publisher.

   - Enter `Demo` in the **Name** field.
   - Enter the localhost `127.0.0.1` in **Host** to use as an example in this demonstration.
   - Leave other settings as default and click **Connect**.

   ::: tip

   More detailed instructions on creating an MQTT connection are introduced in [MQTTX Desktop](./publish-and-subscribe.md#mqttx-desktop).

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

Basic publishing and subscribing operations using [MQTTX CLI](./publish-and-subscribe.md#mqttx-cli)

:::

1. Create a new connection as a subscriber and subscribe to the topic `t/1`.

   ```bash
   mqttx sub -t t/1 -v
   ```

2. Open a new window in the terminal for the client as publisher. Use the following command to send a delayed message. The subscriber will receive the message after 5 seconds.

   ```bash
   mqttx pub -t "\$delayed/5/t/1" -m "Hello Delayed msg"
   ```

## Publish Delayed Messages via HTTP API

When delayed publish is enabled, HTTP publish requests can use the same `$delayed/{DelayInterval}/{TopicName}` topic format.

- **Single message**. To repeat the MQTTX CLI example, set `topic` to `$delayed/5/t/1` and `payload` to `Hello Delayed msg` in the body of `POST /api/v5/publish`. This requests publication to `t/1` after 5 seconds.
- **Batch of messages**. In `POST /api/v5/publish/bulk`, use this format in the `topic` field of each message you want to delay.

For the full request schema, see [REST API](../../guides/api.md).

The following example publishes one message to a local EMQX instance. Keep the MQTTX CLI subscriber to `t/1` running. Replace `<api-key>` and `<api-secret>` with credentials that allow message publishing.

```bash
curl -i -X POST 'http://localhost:18083/api/v5/publish' \
  -u '<api-key>:<api-secret>' \
  -H 'Content-Type: application/json' \
  -d '{"topic":"$delayed/5/t/1","payload":"Hello Delayed msg"}'
```

Starting from EMQX 6.0.6, for a delayed publish request that passes API validation, `POST /api/v5/publish` reports whether EMQX queued the message.

- HTTP `200`. EMQX queued the message for later delivery. The JSON response body contains the message `id`. In the example above, the subscriber receives `Hello Delayed msg` on `t/1` after 5 seconds.
- HTTP `406`. EMQX rejected the message before it entered the queue, for example because the queue was full. The response contains `reason_code` set to `131` and `message` set to `delayed_publish_rejected`.

If request parameters are invalid, the API can return HTTP `400`.

The same responses apply when the message topic is rewritten to a delayed topic during publish processing, for example by a message transformation.

When delayed publish is disabled, EMQX treats `$delayed/...` as an ordinary topic. In the normal publish flow, the API returns HTTP `202` if no subscription matches and EMQX does not persist the message.

To check the result for each message in a valid `POST /api/v5/publish/bulk` request, read the response body. It contains an array with one result per message in request order. Each result is an object with either a message `id` or the error fields `reason_code` and `message`.

The overall HTTP status is the highest per-message status code. A batch with one queued message and one rejected delayed message returns HTTP `406` with both results. If another message in the batch fails with `503`, the overall status is `503`.

## Retained Message Clears and Rejection Logs

Starting from EMQX 6.0.6, when `retainer.stop_publish_clear_msg = true`, EMQX rejects new delayed requests to clear retained messages (messages with the Retain flag set and an empty payload). The retained message on the target topic stays in place. Clear requests queued before the upgrade to EMQX 6.0.6 remain scheduled and can still remove the retained message from the target topic.

If EMQX detects before queueing that a delayed message was already blocked, it does not add the message to the queue. To investigate a publish hook rejection detected at this stage, check the `info` log for the message topic and publisher.
