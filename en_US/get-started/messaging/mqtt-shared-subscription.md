# Shared Subscriptions

<a id="mqtt-shared-subscription"></a>

Use a shared subscription to distribute work across clients. EMQX selects one member of each matching shared subscription for each publication. Separate groups can each receive a copy.

<a id="shared-subscription-for-groups"></a>

## Choose a Group and Topic Filter

Subscribe to `$share/<group>/<filter>`. The group name must be nonempty and cannot contain `/`, `+`, or `#`. The filter can include [wildcards](../../develop/mqtt/wildcard-subscriptions.md). Clients share work only if both the group name and filter match. Publish to the underlying topic without the prefix.

For example, clients `s1`, `s2`, and `s3` subscribe to `$share/g1/t1`, and `s4` and `s5` subscribe to `$share/g2/t1`. When a publisher sends `msg1` to `t1`, one client in `g1` and one in `g2` receive it.

![Two groups subscribed to t1](./assets/shared_subscription_group.png)

<a id="try-shared-subscription-with-mqttx-cli"></a>

## Verify Delivery with MQTTX CLI

Run the [MQTTX](../../develop/clients/test-clients.md) commands against a local EMQX broker at `127.0.0.1:1883`. For another deployment, adjust the address, credentials, and TLS settings.

For a shared subscription, EMQX checks subscribe permission on the topic filter without the `$share/<group>/` prefix. In this example, subscribers in both groups need permission to subscribe to `factory/jobs`, and the publisher needs permission to publish to `factory/jobs`.

Enable shared subscriptions and use distinct Client IDs. Run each command in a separate terminal and wait for all four subscriptions to succeed.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i worker-a1 -t '$share/a/factory/jobs' -q 1 -v
```

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i worker-a2 -t '$share/a/factory/jobs' -q 1 -v
```

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i worker-b1 -t '$share/b/factory/jobs' -q 1 -v
```

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i worker-b2 -t '$share/b/factory/jobs' -q 1 -v
```

In a fifth terminal, publish two jobs.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/jobs -q 1 -m job-001
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/jobs -q 1 -m job-002
```

For each job, check that one subscriber in group `a` and one in group `b` receive it. Each publish command opens a new connection, so the same subscriber may receive both jobs. To test rotation, keep one publisher connected. Stop the subscribers with Ctrl+C when finished. These test sessions expire on disconnect.

<a id="try-shared-subscription-with-mqttx-desktop"></a>

## Verify Delivery with MQTTX Desktop

Divide four subscribers into two groups to verify that only one subscriber in each group receives each message.

1. Connect a publisher named `Demo` and four subscribers named `Subscriber1` through `Subscriber4` to the same broker. Give each connection a unique Client ID.

   ![Local publisher connection](./assets/Configure-new-connection-general.png)

2. For each subscriber, click **New Subscription**, enter the filter in **Topic**, and click **Confirm**. Use `$share/a/t/1` for the first two subscribers and `$share/b/t/1` for the other two.

   ![Shared subscription in MQTTX](./assets/New-shared-subscription.png)

3. From `Demo`, publish twice to `t/1`. The screenshots show one possible distribution. The selected clients can differ.

   ![First publication delivered to both groups](./assets/Receive-message-shared-subscription1.png)

   ![Second publication delivered to both groups](./assets/Receive-message-shared-subscription2.png)

<a id="configure-shared-subscription-strategy"></a>

## Choose a Dispatch Strategy

<a id="shared-subscription-dispatch-strategy"></a>

### Compare Strategies

Set `mqtt.shared_subscription_strategy` according to how you want to distribute messages within a group for a given filter.

| Strategy | How EMQX Selects a Subscriber |
| --- | --- |
| `round_robin` (default) | Each publishing process rotates through members independently. Different publishers can select the same member in succession. |
| `round_robin_per_group` | Publishers on the same node share a counter for each group and filter. Each node maintains its own counter. |
| `random` | Selects a member at random. Small samples can be uneven. |
| `sticky` | The publishing process reuses the selected member while available, which helps keep processing state on one subscriber. |
| `local` | Prefers a member on the publishing node to reduce cross-node traffic. If none is available, selects randomly from the cluster. |
| `hash_clientid` | Uses the publisher's Client ID to route messages from the same client to one member. |
| `hash_topic` | Uses the publication topic to route messages on the same topic to one member. |

<a id="initial-sticky-pick"></a>

### Select the Initial Sticky Subscriber

For `sticky`, set `mqtt.shared_subscription_initial_sticky_pick` to `random` (default), `local`, `hash_clientid`, or `hash_topic`. EMQX selects another member when the current one becomes unavailable.

Reconnecting a publisher resets its process-local round-robin and sticky selections. Membership changes can alter hash assignments. No strategy guarantees [global ordering](../../develop/mqtt/message-ordering.md) or exactly-once application processing.

<a id="configure-dispatch-strategy-via-dashboard"></a>

### Configure the Strategy in the Dashboard

1. Navigate to **Management** → **MQTT Settings** → **General**.
2. Ensure **Allowed Shared Subscription** is enabled.
3. Select a **Shared Subscription Strategy**. The default option is `round_robin`.
4. If the selected strategy is `sticky`, choose an appropriate **Shared Subscription Initial Sticky Pick** method. The default option is `random`.
5. Click **Save Changes**.

These settings take effect immediately and allow EMQX to adjust its message dispatching logic without requiring client-side configuration changes.

<a id="shared-subscription-and-session"></a>

<a id="handle-disconnected-workers"></a>

## Handle Disconnected Subscribers

For replaceable subscribers, set Session Expiry Interval to `0` in MQTT 5.0 or Clean Session to `true` in MQTT 3.1.1. To allow brief interruptions, use a short nonzero session expiry interval. A disconnected client with an unexpired in-memory session can still receive assignments. Its [session queue](../../develop/design/inflight-window-and-message-queue.md) can fill up during a prolonged outage.

When an in-memory session expires, EMQX can redistribute queued QoS 1 and 2 shared messages and inflight QoS 1 messages to other members. This excludes QoS 0 and inflight QoS 2 messages. Session takeover and administrative kicks skip this redistribution. These rules apply to in-memory sessions. The group has no independent queue, so once the last session expires, no backlog remains for future subscribers.

A dispatch acknowledgment does not guarantee that the application has finished processing the message. Design subscribers to process messages idempotently. This means that processing the same message multiple times has the same effect as processing it once. For persistent workloads, compare [Message Queue](../../develop/message-queue/message-queue-concept.md) and [MQTT Durable Sessions](../../guides/durability/durability_introduction.md).

<a id="deprecated-queue-prefix"></a>

## Check Compatibility and Troubleshoot Delivery

- Use `$share/` for new subscriptions. The legacy `$queue/` syntax is deprecated. When Message Queue is enabled, it reserves `$queue/`. Otherwise, `$queue/t/1` is equivalent to `$share/$queue/t/1`.
- Shared subscriptions do not replay retained messages. Use an ordinary subscription for initial state. MQTT 5.0 prohibits enabling **No Local** for shared subscriptions.
- If multiple members receive the same publication, check for ordinary or overlapping subscriptions. If no member receives it, check SUBACK, the group and filter, permissions, shared subscription settings, and offline sessions.
- Starting with EMQX 6.3.4, when you use the default v3 routing schema, Core nodes remove shared subscription members registered on nodes that have left the cluster or on Replicant nodes that have been down for 15 minutes. When a network partition between Core nodes heals, each node restores its local shared subscription memberships.
