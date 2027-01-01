---
description: "Understand MQTT message flow, connection settings, topics, QoS, sessions, and Keep Alive when developing EMQX client applications."
---

# MQTT Connection and Delivery Basics

<a id="mqtt-basics"></a>

MQTT lets devices exchange messages through a broker without maintaining direct connections to every recipient. Its small protocol overhead and publish/subscribe model suit telemetry, device state, and commands. Your application still chooses the payload format, topic scheme, security settings, and recovery behavior.

## How MQTT Messages Flow

The following example shows how EMQX delivers a temperature reading from a publisher to a subscriber.

1. A subscriber connects to EMQX and subscribes to `factory/line1/temperature`.
2. A publisher connects and publishes `23.5` to that topic.
3. EMQX checks permissions and routes the publication to the matching subscriber.
4. The subscriber processes the payload. If the publisher must know that processing succeeded, the application sends a separate acknowledgment.

One client can take both roles. Run this exchange with [MQTTX](../clients/test-clients.md).

## MQTT Connection Settings

Configure the broker address and listener port, transport, Client ID, authentication credentials, and protocol version. TCP, TLS, and WebSocket connections need compatible listeners; a WebSocket client cannot use an ordinary TCP port.

Use a stable Client ID to resume a session and distinct IDs for concurrent clients. For TLS connections, configure the client to verify the server certificate. If the broker requires authentication, provide credentials accepted by its [authentication chain](../authentication/index.md). Successful authentication does not automatically authorize every topic.

Keep Alive lets the broker detect an inactive connection. When Keep Alive is nonzero, the client must send a `PINGREQ` if it sends no other MQTT control packets within that interval. See [Keep Alive details](../../get-started/mqtt-advanced.md#keep-alive).

## Topics and Subscription Filters

Use meaningful levels such as `factory/<line>/<device>/temperature`. Topic names are case-sensitive; slashes create levels, not filesystem paths. Do not put credentials or other secrets in topic names.

| Filter | Matches |
| --- | --- |
| `factory/line1/temperature` | That exact topic. |
| `factory/+/temperature` | One intervening level, such as `line1` or `line2`. |
| `factory/#` | `factory` and topics below it. |

Place wildcards only in subscription filters. See [Choose a Filter](wildcard-subscriptions.md#choose-a-filter) before designing filters with empty levels or `$` prefixes.

## Session Persistence and Recovery

In MQTT 5.0, **Clean Start** decides whether the connection begins with a new session. **Session Expiry Interval** decides how long that session may remain after disconnection. Omitting expiry defaults to zero; setting Clean Start to false does not by itself retain a new session.

For a reconnecting client, set a nonzero expiry interval and keep its Client ID. On reconnect, use Clean Start false and inspect the CONNACK Session Present flag. If it is false, recreate the required subscriptions. Clean Start true discards an existing session for that ID.

In MQTT 3.1.1, Clean Session false requests reuse and retention together; EMQX applies the configured session expiry policy. For survival across broker restarts, follow [durable sessions](../../guides/durability/durability_introduction.md) and preserve the broker's data and node identity.

## Quality of Service (QoS)

| QoS | Wire Exchange | Choose It When |
| --- | --- | --- |
| 0 | PUBLISH | The application only needs the latest sensor reading, can accept occasional message loss, and needs low overhead. |
| 1 | PUBLISH → PUBACK | Delivery retries matter and the application can handle duplicates. |
| 2 | PUBLISH → PUBREC → PUBREL → PUBCOMP | The MQTT exchange must suppress duplicate delivery, with additional protocol state and overhead. |

The publisher and broker complete one exchange, and the broker and subscriber complete another. By default, EMQX delivers each message at the lower of the publication QoS and the QoS granted for the subscription. For example, EMQX delivers a QoS 2 message at QoS 1 if it granted QoS 1 for the subscription.

If you enable [`mqtt.upgrade_qos`](../../guides/configuration/mqtt.md#session-settings), EMQX uses the granted subscription QoS even when it exceeds the publication QoS.

QoS does not prevent expiry, override resource limits, or confirm a database transaction in the receiving application.

When duplicate business operations would be harmful, use application message IDs and idempotent processing in your application. Processing the same message again should have no additional business effect. Read [retransmission](../design/retransmission.md) and [flow control](../design/inflight-window-and-message-queue.md) before relying on ordering or reconnect behavior.

## Related Resources

- [Message Ordering](./message-ordering.md) explains how to handle retries and concurrent processing.
- [Publish/Subscribe](../../get-started/messaging/introduction.md) covers shared subscriptions, retained messages, Will messages, and delayed publishing.
- [Message Queue](../message-queue/message-queue-concept.md) and [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md) describe how to consume queued messages and replay messages from a stream.
- [MQTT Reference](../mqtt-reference.md) covers protocol versions, features, and reason codes.

For more information on MQTT concepts, see the following articles:

- [Mastering MQTT: The Ultimate Beginner's Guide for 2025](https://www.emqx.com/en/blog/the-easiest-guide-to-getting-started-with-mqtt)
- [Introduction to MQTT Publish-Subscribe Pattern](https://www.emqx.com/en/blog/mqtt-5-introduction-to-publish-subscribe-model)
- [How to Set Parameters When Establishing an MQTT Connection?](https://www.emqx.com/en/blog/how-to-set-parameters-when-establishing-an-mqtt-connection)
- [MQTT Topics and Wildcards: A Beginner's Guide](https://www.emqx.com/en/blog/advanced-features-of-mqtt-topics)
- [Introduction to MQTT Clean Start and Session Expiry Interval | MQTT 5 Features](https://www.emqx.com/en/blog/mqtt5-new-feature-clean-start-and-session-expiry-interval)
- [MQTT QoS 0, 1, 2 Explained: A Quickstart Guide](https://www.emqx.com/en/blog/introduction-to-mqtt-qos)
