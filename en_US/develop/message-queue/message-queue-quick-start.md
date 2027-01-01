---
description: "Use MQTTX to consume stored messages, distribute work, and test last-value queues in EMQX."
---

# Consume Messages from a Queue

<a id="message-queue-quick-start"></a>
<a id="objectives"></a>

Use MQTTX to publish messages before any subscriber connects, share work between two subscribers, and keep only the latest configuration per publisher. Use MQTTX Desktop or run the equivalent MQTTX CLI commands in Bash.

## Prerequisites

- Use a test instance of EMQX with [Message Queue enabled](./message-queue-task.md#dashboard) and access to the Dashboard at `http://localhost:18083`.
- Connect [MQTTX](https://mqttx.app/) or another MQTT 5.0 client to `mqtt://127.0.0.1:1883` without a listener mountpoint. The commands assume local access without authentication. Supply credentials if required. In MQTTX Desktop, set **MQTT Version** to **5.0** for each connection.
- Check [queue permissions](./message-queue-concept.md#security-considerations) and use unused queue names and topics.

<a id="test-message-queue-basic-features"></a>
<a id="step-1-create-a-queue"></a>

## 1. Create a Regular Queue

1. Open **Queues** in the Dashboard. Click **Create Queue** if the list is empty or **Create** if queues already exist.
2. Set **Name** to `my_queue` and **Topic Filter** to `demo/topic`.
3. Select **Random** for **Dispatch Strategy**, set **Data Retention Period** to 7 days, and turn off **Last Value Semantics**.
4. Click **Create** and verify that `my_queue` appears in the list.

<a id="step-2-publish-messages"></a>

## 2. Publish Before Subscribing

In MQTTX Desktop, connect a client with the client ID `publisher`. Set **Topic** to `demo/topic`, select **QoS 1** and **Plaintext**, and send `{"msg":"Hello 1"}` and `{"msg":"Hello 2"}` as separate messages. Wait until both messages have been published before subscribing.

To publish the same messages with MQTTX CLI, run the following commands.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i publisher -t demo/topic -m '{"msg":"Hello 1"}'
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i publisher -t demo/topic -m '{"msg":"Hello 2"}'
```

<a id="step-3-subscribe-and-consume-messages"></a>

## 3. Consume Stored Messages

In MQTTX Desktop, connect `worker-a` and click **New Subscription**. Set **Topic** to `$queue/my_queue`, change **QoS** from **0** to **1**, and click **Confirm**. You can also use `$queue/my_queue/demo/topic`.

In MQTTX CLI, enclose the subscription in single quotes to preserve the `$` prefix.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i worker-a -t '$queue/my_queue' -v
```

You should receive both messages on `demo/topic`. Keep this subscriber connected.

<img src="./assets/consume_message.png" alt="Stored messages in MQTTX" style="zoom:67%;" />

<a id="simulate-multiple-subscribers-with-dispatch-strategies"></a>

## 4. Add a Second Subscriber

Connect `worker-b` with the same subscription in MQTTX Desktop or run this command in a second terminal.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i worker-b -t '$queue/my_queue' -v
```

After both subscriptions succeed, publish 10 messages to `demo/topic` from the publisher or a third terminal.

```bash
for i in {1..10}; do
  mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t demo/topic -q 1 -m "message-$i"
done
```

<a id="how-dispatch-strategies-affect-delivery"></a>

Check both clients. Each message goes to one subscriber in this test. Random dispatch can produce an uneven split.

<a id="modify-the-dispatch-strategy"></a>

On the **Queues** page, click **Edit** for `my_queue`, change **Dispatch Strategy** to **Round Robin**, and click **Save**. Disconnect both subscribers and wait for the existing queue consumer to stop (30 seconds of inactivity by default). Reconnect both clients and verify that both subscriptions are active before publishing another batch. With both subscribers available, EMQX dispatches messages to them in turn.

<a id="test-last-value-semantics"></a>
<a id="step-2-create-a-queue-with-last-value-semantics"></a>

## 5. Keep the Latest Value per Publisher

In **Queues**, click **Create** to add a second queue named `config_queue` with the topic filter `device/config`. Keep the same dispatch and retention settings as in step 1. Enable **Last Value Semantics** and set **Queue Key Expression** to `message.from`. Click **Create** to save the queue. See [Queue Key Expression](./message-queue-task.md#queue-key-expression).

<a id="step-3-publish-messages"></a>

Before subscribing, use `publisher` to send `{"ssid":"wifi1"}` and then `{"ssid":"wifi2"}` to `device/config` at QoS 1. Use the same client ID for both updates.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i publisher -t device/config -m '{"ssid":"wifi1"}'
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i publisher -t device/config -m '{"ssid":"wifi2"}'
```

<a id="step-4-subscribe-to-the-queue"></a>

Connect `subscriber` and subscribe to `$queue/config_queue` at QoS 1.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i subscriber -t '$queue/config_queue' -v
```

You should receive only `{"ssid":"wifi2"}`. Both messages had the same key, so the second replaced the first before consumption.

The key applies across all topics that match the queue filter. If a device publishes multiple independent configuration items, include the item ID or topic in the key so that updates to one item do not overwrite another.

<a id="step-1-delete-the-existing-queue"></a>

## Troubleshoot and Clean Up

If messages are missing, check the [queue settings and logs](./message-queue-task.md#faq-and-troubleshooting). Stop the test clients (Ctrl+C in each subscriber terminal). In **Queues**, click **Delete** in the **Actions** column for each test queue and click **Confirm**. Since EMQX 6.3.3, deletion runs in the background. Wait for both names to disappear before reusing them.
