---
description: "Compare MQTT subscriptions, durable sessions, queues, streams, and retained messages by delivery and replay requirements."
---

# Choose Advanced Messaging Features

Start with two questions. Who should receive each message? What should happen if a subscriber is offline or needs to read the data again?

Enabling persistent storage, changing transports, or using a protocol gateway does not automatically strengthen delivery guarantees. Check how QoS, session settings, and storage policies affect delivery for each option.

## Choose a Delivery and Storage Model

| Goal | Use | Check Before You Deploy |
| --- | --- | --- |
| Send live updates to every interested application | [Ordinary subscriptions](../../get-started/publish-subscribe.md) | Subscribe before publishing. Check topic permissions, QoS, and how fast each application can process messages. |
| Divide work among instances of one service | [Shared Subscriptions](./shared-subscriptions.md) | Use the same group and filter. Decide how long to keep disconnected sessions and how to handle duplicates. |
| Resume delivery to the same client after a node restart | [MQTT Durable Sessions](../../guides/durability/durability_introduction.md) | Enable durable sessions and set a nonzero session expiry interval. Resume the session with the same Client ID before it expires. Check storage retention and recovery limits. |
| Collect work even before a subscriber connects | [Message Queue](../message-queue/message-queue-concept.md) | Use an MQTT 5.0 client to subscribe to the queue. Configure the queue filter, retention, capacity, and dispatch strategy. Check when the client acknowledges delivery. A last-value queue can replace pending values with the same key. |
| Let consumers replay stored messages independently | [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md) | Use an MQTT 5.0 client to subscribe to the stream. To specify a replay starting point, set the `stream-offset` User Property in the SUBSCRIBE packet. Check the retention period. Choose a regular stream for history. A last-value stream keeps the latest value per key. Check ordering requirements across keys. |
| Give new subscribers the latest state | [Retained Messages](./retained-messages.md) | EMQX stores at most one retained value per topic. Use a queue for pending work or a regular stream for history. |

To collect jobs before the first consumer subscribes, create the queue with a matching topic filter before publishers start sending jobs. If EMQX automatically creates the queue on the first subscription, it collects matching messages only from that point on. It does not backfill earlier messages.

For example, a dashboard that displays the current temperature needs only the latest reading. An analytics service that recalculates hourly averages needs the individual readings. Use a retained message for the dashboard and a regular stream for replay.

An in-memory session can survive a network disconnect. To recover session state after a node restart, enable and configure durable sessions. Setting the RETAIN flag, using QoS 1, or specifying a nonzero session expiry interval alone does not enable durable storage.

Before you rely on a delivery order or retry policy, review [message ordering](./message-ordering.md), the [inflight window and session queue](../design/inflight-window-and-message-queue.md), and [retransmission](../design/retransmission.md).

## Connect Clients over Other Transports and Protocols

- Use [MQTT over WebSocket](../connect-emqx/mqtt-over-websocket.md) for browsers and other clients that support WebSocket.
- For [MQTT over QUIC](../mqtt-over-quic/introduction.md), check that the client platform, client library, and listener support QUIC.
- For devices that use other protocols, choose a [protocol gateway](../gateway/gateway.md) and verify how it handles messages in both directions.

Configure authentication and authorization for the listener or gateway you use. The transport alone does not establish client identity or grant topic permissions.

## Route Messages Beyond the Broker

- Connect independent clusters with [Cluster Linking](../cluster-linking/introduction.md).
- Upload files in segments with [File Transfer](../file-transfer/introduction.md).
- Use [client attributes](../client-attributes/client-attributes.md) as context for authorization and routing.
- [Design a backend MQTT consumer](./backend-consumers.md) when your service needs to process messages itself.
- Use [data integrations](../data-integration/data-bridges.md) to forward data directly to another platform.

For other tasks, such as scheduling a publication or filtering messages by metadata, see [MQTT Messaging](./overview.md#choose-a-messaging-feature).
