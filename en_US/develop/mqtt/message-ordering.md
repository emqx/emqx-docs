---
description: "Understand MQTT ordering guarantees and test how retries and concurrency affect the order of device updates."
---

# Message Ordering

If a device publishes two readings in sequence, can your application safely apply the second reading last? For an ordinary subscription to an ordered topic, the broker forwards messages from one publishing client on the same topic and at the same QoS in the order it receives them. The application still needs to handle loss, duplicates, and concurrent processing.

## Identify the Ordering Boundary

[MQTT 3.1.1](https://docs.oasis-open.org/mqtt/mqtt/v3.1.1/os/mqtt-v3.1.1-os.html) and [MQTT 5.0](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html) define message ordering in Section 4.6. MQTT 5.0 explicitly scopes the default ordered-topic rule to non-shared subscriptions.

| Scenario | Design Consideration |
| --- | --- |
| One client publishes to one topic at one QoS over an established connection | Use the order in which the broker receives the messages. A missing message can still leave a gap. |
| Several clients publish to the same topic | Messages can interleave. Track each producer separately. |
| One client uses multiple topics or QoS levels | Do not assume a common order across topics or QoS levels, even with a wildcard subscription. |
| Multiple subscribers use a [shared subscription](./shared-subscriptions.md) | The order in which subscribers finish processing messages may differ from the publication order. |
| A rule sends messages to an external system | Check batching, worker concurrency, retries, partitioning, and the destination's ordering guarantees. |
| Consumers use [Message Queue](../message-queue/message-queue-concept.md) or [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md) | Check how the feature uses keys and distributes messages to consumers. |

## Handle Retries and Concurrent Processing

With QoS 1, a subscriber might receive messages `1, 2, 3` and then receive `2, 3` again after a [retransmission](../design/retransmission.md). Applying the second copy of `2` can overwrite newer state. QoS 2 prevents duplicate delivery within the MQTT exchange but cannot make a database update or device action atomic with that exchange.

In MQTT 5.0, a subscriber can set **Receive Maximum** to `1` in CONNECT to allow only one unacknowledged QoS 1 or 2 publication from the broker at a time. EMQX also applies its [inflight window](../design/inflight-window-and-message-queue.md) limit. A smaller window can reduce throughput. It does not limit QoS 0, coordinate multiple connections, or make the client wait for application processing before acknowledging a message.

If operations must finish in sequence, serialize them per device. Different devices can still run in parallel.

## Track Events per Device

Include a stable device identifier, a sequence number, and a unique event ID in each payload.

```json
{"device_id":"sensor-17","sequence":42,"event_id":"sensor-17-42","temperature":23.5}
```

For each device, store the last applied sequence number together with the state update. Ignore event IDs that you have already processed. If the sequence jumps from 40 to 42, decide whether to wait for 41, request a replay, or accept 42 as the latest reading. If a device resets its counter on restart, include a unique boot identifier in the sequence key and event ID.

## Verify End-to-End Ordering

To find where messages fall out of order, compare their sequence numbers at publication, receipt, and completion of processing.

1. Subscribe to a test topic such as `factory/line1/temperature` and wait for a successful SUBACK.
2. Use one publisher and one QoS level to send numbered messages. Log each event ID at publication, receipt, and completion of processing.
3. Before testing reconnection, [configure the subscriber to retain its session](./basics.md#session-persistence-and-recovery). Repeat the test at QoS 1. Disconnect the subscriber while acknowledgments are pending, then reconnect and verify that the subscriber resumed its session.
4. Repeat with multiple publishers, then with multiple consumers. If you use a data integration, test its retry behavior as well.
5. For each publisher or device, compare sequence numbers at publication, receipt, and commit. Check for gaps, duplicate events, and out-of-order commits. Verify that retries cannot overwrite newer state.
