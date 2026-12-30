# Exclusive Subscriptions

<a id="exclusive-subscription"></a>

Use the EMQX `$exclusive/<filter>` extension to let one client hold an exclusive subscription to an exact filter. For example, while client A holds `$exclusive/t/1`, EMQX rejects client B's request for the same exclusive subscription.

::: warning Exclusive Subscriptions Do Not Replace Access Control

An exclusive subscription prevents other clients from creating an exclusive subscription to the same topic filter. It does not block subscriptions to other filters that overlap with it.

For example, if client A subscribes to `$exclusive/t/1`, client B can still subscribe to `t/1` without the `$exclusive/` prefix or use an overlapping filter such as `t/+`, provided it has the required permissions.

Use [authorization](../../develop/authorization/index.md) to control which clients can receive messages.

:::

<a id="configure-exclusive-subscription-via-configuration-file"></a>

## Enable Exclusive Subscriptions

The feature is disabled by default. Set the Boolean option in the EMQX configuration file, apply the configuration, and verify that the effective value is `true`.

```hocon
mqtt.exclusive_subscription = true
```

<a id="try-exclusive-subscription-with-mqttx-cli"></a>

## Test Two Subscribers with MQTTX CLI

Run the [MQTTX](../../develop/clients/test-clients.md) commands against a local EMQX broker at `127.0.0.1:1883`. For another deployment, adjust the address, credentials, and TLS settings. Check that the clients have permission to publish or subscribe to the test topics.

In one terminal, subscribe and wait for a successful SUBACK.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i exclusive-owner -t '$exclusive/t/1' -q 1 -v
```

In a second terminal, request the same exclusive subscription with a different Client ID. Reusing the first ID would cause session takeover.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i exclusive-contender -t '$exclusive/t/1' -q 1 -v
```

EMQX rejects the second subscription with MQTT 5.0 reason code `0x97` (decimal `151`). From a third terminal, publish to the original topic. Verify that `exclusive-owner` receives the message.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t t/1 -q 1 -m command-001
```

<a id="try-exclusive-subscription-with-mqttx-desktop"></a>

## Test Exclusive Subscriptions with MQTTX Desktop

1. Connect `Demo`, `Subscriber1`, and `Subscriber2` to the same broker with different Client IDs.

   ![Local connection settings](./assets/Configure-new-connection-general.png)

2. Select `Subscriber1`, click **New Subscription**, enter `$exclusive/t/1` in **Topic**, and click **Confirm**.

   ![First exclusive subscription](./assets/subscribe-exclusive-topic.png)

3. Repeat with `Subscriber2`. Verify that MQTTX reports a subscription failure. The error text depends on the client version.

   ![Second subscription rejected](./assets/fail-to-exclusive-subscription.png)

## Release and Verify the Subscription

Unsubscribe the first client from `$exclusive/t/1`. For the CLI example, stop the first subscriber with Ctrl+C to end its zero-expiry session. A persistent session can outlive the connection, so verify that the subscription has been removed before assigning another client.

Retry the second subscription. If you use MQTTX Desktop, select the `Demo` connection and choose **Plaintext** as the payload format in the message editor. After the subscription succeeds, publish `command-002` to `t/1` and verify that the second client receives it. Remove the test subscriptions and restore the previous setting. Disabling the feature does not confirm that a client finished processing earlier messages.

## Troubleshoot Subscription Failures

| MQTT 5.0 SUBACK Reason Code | What to Check |
| --- | --- |
| `0x8F` (Topic Filter Invalid) | Check the filter syntax and whether exclusive subscriptions are enabled. |
| `0x97` (Quota Exceeded) | Check whether another client holds the exclusive subscription. |
| `0x87` (Not Authorized) | Check the client's subscription permissions. |

MQTT 3.1.1 reports subscription failure with `0x80`. Check the broker logs for details. To distribute messages among several clients, use [shared subscriptions](../../develop/mqtt/shared-subscriptions.md).
