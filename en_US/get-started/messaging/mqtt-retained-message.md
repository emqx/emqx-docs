# Retained Messages

<a id="mqtt-retained-message"></a>

Publish with the RETAIN flag set to store the latest value for a topic. A new matching subscription can receive that value immediately, even if the publisher has disconnected. EMQX keeps at most one retained message per topic. A new retained value replaces the previous one, so subscribers cannot replay a history of values.

<a id="publish-retained-message-with-mqttx-cli"></a>

## Store and Replace a Value with MQTTX CLI

Run the [MQTTX](../../develop/clients/test-clients.md) commands against a local EMQX broker at `127.0.0.1:1883`. For another deployment, adjust the address, credentials, and TLS settings. Check that the clients have permission to publish or subscribe to the test topics.

Use a test topic with no other publishers. Check that EMQX allows retained publications (`mqtt.retain_available = true`) and that the retainer is enabled (`retainer.enable = true`). Publish twice **before** subscribing to distinguish replay from live delivery.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/device1/state -q 1 --retain -m state-001
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/device1/state -q 1 --retain -m state-002
```

Start a new subscriber.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i retained-reader -t 'factory/+/state' -q 1 -v
```

For `factory/device1/state`, expect only `state-002` with RETAIN set. A later publication without RETAIN can reach connected subscribers but does not replace or delete the stored value.

## Remove the Stored Value

In another terminal, publish a zero-byte payload with RETAIN set. Use an empty string, without spaces.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/device1/state -q 1 --retain -m ''
```

The connected subscriber may receive the empty publication. Stop it with Ctrl+C and rerun the subscription command. Verify that EMQX no longer replays `state-002`. Deleting a retained message cannot recall copies already delivered.

<a id="publish-retained-message-with-mqttx-desktop"></a>

## Compare Live and Retained Messages in MQTTX Desktop

1. Connect a publisher named `Demo`. Use test topics with no existing retained messages.

   ![Publisher connection settings](./assets/Configure-new-connection-general.png)

2. Leave **Retain** unchecked and send a message to `sensor/t1`.

   ![Publication without RETAIN](./assets/Publish-message-1.png)

3. Select **Retain** and send `1` and then `2` to `sensor/t2`. Keep **Retain** selected for both messages.

   ![Two retained publications on the same topic](./assets/Publish-message-2.png)

4. Connect `Subscriber` with a different Client ID. Click **New Subscription**, enter `sensor/+` in **Topic**, and click **Confirm**. The filter matches both topics, but only `sensor/t2` has a retained value. Verify that the subscriber receives `2`.

   ![Subscriber receives the latest retained value](./assets/Receive-retained-message.png)

## Control Replay and Expiry

| MQTT 5.0 Option | Effect |
| --- | --- |
| Retain Handling = `0` (default) | Send matching retained messages when subscribing. |
| Retain Handling = `1` | Send them only if the subscription did not already exist. |
| Retain Handling = `2` | Skip retained messages when subscribing. |
| Retain As Published | For live delivery, `1` preserves the original RETAIN flag and `0` (default) clears it. This option does not affect message storage. |
| Message Expiry Interval | Limit the message lifetime in seconds. In MQTTX CLI, use `--message-expiry-interval`. |

By default, EMQX sets no expiry limit (`0s`) and stores retained messages in memory (`ram`). A publication can still expire. To preserve values across a full cluster restart, configure and test disk storage. See [retainer settings](../../guides/dashboard/retained.md#retainer-settings) for storage, expiry, capacity, and rate limits.

Starting with EMQX 6.3.4, exact-topic subscriptions bypass the wildcard dispatcher queue and its delivery rate limit. If the queue is full, a wildcard subscriber may receive only some or none of the retained messages for that subscription request. Check the logs for `retained_read_dropped` warnings.

A retained value belongs to a topic. An offline queue belongs to a [session](../../develop/mqtt/basics.md#session-persistence-and-recovery). A new session can receive a retained value through an ordinary subscription. [Shared subscriptions](../../develop/mqtt/shared-subscriptions.md) do not replay retained messages.

<a id="view-retained-message-in-dashboard"></a>

## Inspect Retained Messages in the Dashboard

<a id="retained-messages-list"></a>

### Find a Message

Open **Monitoring** → **Retained Messages**. Search by topic or wildcard filter. Check the topic, QoS, publication time, and publisher Client ID. Click **Show Payload** to inspect the value, **Refresh** to reload the list, or **Settings** to configure retention.

![Retained messages in the Dashboard](./assets/retained-messages.png)

By default, the list can also include `$SYS/brokers/+/sysdescr` (node description), `$SYS/brokers/+/version` (node version), and `$SYS/brokers` (cluster membership). Here `+` matches the node name.

<a id="delete-retained-message"></a>

### Delete a Test Message

Click **Delete** for the test topic `sensor/t2`. **Clear All** removes retained messages across the cluster.

If live delivery works but replay fails, check RETAIN, Retain Handling, retainer enablement, expiry, and storage limits. A publish acknowledgment alone does not confirm storage.
