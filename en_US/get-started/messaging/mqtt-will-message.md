# Will Messages

<a id="mqtt-will-message"></a>

A client can register a Will in its CONNECT packet. If the connection ends unexpectedly, EMQX publishes the Will to notify matching subscribers. An offline event indicates that the broker lost the connection. The device itself might still be running.

<a id="publish-will-message-with-mqttx-cli"></a>

## Test an Unexpected Disconnect with MQTTX CLI

Run the [MQTTX](../../develop/clients/test-clients.md) commands against a local EMQX broker at `127.0.0.1:1883`. For another deployment, adjust the address, credentials, and TLS settings. The device needs permission to publish to its Will topic (`factory/device1/status`), and the observer needs permission to subscribe to that topic.

On macOS or Linux, start an observer in the first terminal. Wait for subscription confirmation.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i will-observer -t factory/device1/status -q 1 -v
```

In a second terminal, start a dedicated test client in the background. Save its process ID in the same shell.

```bash
mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i will-device \
  --reconnect-period 0 --will-topic factory/device1/status \
  --will-message offline-001 --will-qos 1 &
will_test_pid=$!
```

Wait for MQTTX to report a successful connection. In the same terminal, terminate only this test process without sending DISCONNECT.

```bash
kill -KILL "$will_test_pid"
```

The observer should receive `offline-001` on `factory/device1/status`. With no Will Delay, EMQX can publish as soon as it detects the disconnect. A network outage can take longer to detect than a closed socket. Check [Keep Alive](../../guides/configuration/mqtt.md#keep-alive-settings) when measuring detection time.

A normal DISCONNECT suppresses the Will. Closing a window may disconnect gracefully. MQTT 5.0 also lets a client explicitly request Will publication with DISCONNECT reason code `0x04` (Disconnect with Will Message).

<a id="will-delay-interval-and-will-message-publication"></a>

## Allow Time to Reconnect

In MQTT 5.0, EMQX publishes a pending Will when the Will Delay Interval expires or the session ends, whichever comes first. If the Session Expiry Interval is zero, the session ends on disconnect. A 10-second Will Delay with a 5-second session lifetime allows at most 5 seconds to resume the session.

Keep the observer running. In the second terminal, set the session lifetime to 30 seconds and the Will Delay to 5 seconds.

```bash
mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i will-device \
  --reconnect-period 0 --session-expiry-interval 30 \
  --will-delay-interval 5 --will-topic factory/device1/status \
  --will-message offline-delayed-001 --will-qos 1 &
will_test_pid=$!
```

After the client connects, run `kill -KILL "$will_test_pid"` again with the updated process ID. Without a reconnect, expect `offline-delayed-001` about 5 seconds after EMQX detects the disconnect. To cancel the pending Will, reconnect before the delay expires with the same Client ID and **Clean Start** set to `false`. Verify that the client resumed the existing session. Starting a new session ends the old one.

<a id="publish-will-message-with-mqttx-desktop"></a>

## Configure a Will in MQTTX Desktop

In this example, `Demo` simulates a device that goes offline unexpectedly, and `Subscriber` listens for its Will message.

1. Connect `Subscriber` and use **New Subscription** to subscribe to `offline`. Wait for confirmation.

   ![Observer subscribed to offline](./assets/Subscribe-will-message.png)

2. Create a separate connection named `Demo`. Select MQTT 5.0. Under **Advanced**, disable **Auto Reconnect** and set **Session Expiry Interval** to 30 seconds.

   ![Device connection settings](./assets/Configure-new-connection-general.png)

3. Under **Last Will and Testament**, configure the following fields and click **Connect**.

   | Field | Value |
   | --- | --- |
   | **Last-Will Topic** | `offline` |
   | **Last-Will Payload** | `I'm offline` |
   | **Last-Will QoS** | `0` |
   | **Last-Will Retain** | Disabled |
   | **Will Delay Interval** | 5 seconds |

   ![Will settings for the device](./assets/Configure-new-connection-will.png)

   ::: tip MQTTX Desktop 1.13.1
   If the connection fails with `Connection refused: Protocol Error` (`0x82`), MQTTX may have sent an empty Response Topic in the Will properties. Set **Response Topic** under **Last Will and Testament** to a valid topic name, such as `test/response`, and reconnect. MQTT 5.0 allows you to omit this property.
   :::

4. Interrupt only the device's network connection. Keep the observer connected. Verify that it receives `I'm offline` after the broker detects the failure and the delay expires. Use the CLI test above if both connections share the same network interface.

   ![Observer receives the Will](./assets/Receive-will-message.png)

## Report Device Status

- Include a device ID and event ID so consumers can identify duplicate events. A QoS acknowledgment does not confirm application processing.
- To provide the latest status to new subscribers, set a [retained](../../develop/mqtt/retained-messages.md) Will of `offline` and publish retained `online` to the same topic after connecting. Before a planned shutdown, publish retained `offline` and disconnect normally.
- EMQX checks publish permissions and ban records when publishing the Will. Permission changes, message expiry, routing, and subscriber availability can affect delivery.
- Stop the test clients. If you retained a test status, clear it with a zero-byte retained publication.
