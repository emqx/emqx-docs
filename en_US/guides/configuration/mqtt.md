# MQTT Configuration

[MQTT](https://mqtt.org/) is a lightweight publish/subscribe messaging protocol for connecting Internet of Things (IoT) devices. EMQX supports MQTT 3.1, 3.1.1, and 5.0.

This page describes how to configure MQTT protocol behavior in EMQX, including packet validation and limits, subscriptions, delayed publishing, Keep Alive handling, and sessions.

## Basic MQTT Configurations

This section will introduce the configuration settings that determine how the MQTT protocol will behave in terms of packet size, client ID length, topic levels, quality of service (QoS), topic alias, and retention. 

:::tip

You can also find the corresponding configuration items in the EMQX Dashboard (**Management** -> **MQTT Settings** -> **General**). Once you have configured these items with the Dashboard, your settings will override the same configuration items in config files.
If you want to configure MQTT from config files, it is recommended to use `base.hocon` instead of `emqx.conf`.
This is because if the configuration is set in emqx.conf, any changes made through the Dashboard will only be temporary and will be lost when EMQX restarts.

:::

**Example Code:**

```hocon
mqtt {
  max_packet_size = 1MB
  max_connect_packet_size = 1MB
  max_connect_user_properties = 100
  max_clientid_len = 65535
  max_topic_levels = 128
  max_qos_allowed = 2
  max_topic_alias = 65535
  retain_available = true
  strict_mode = true
}  
```

Where, 

| **Configuration Items** | Dashboard UI         | **Description**                                              | **Default value** | **Optional Values** |
| ----------------------- | -------------------- | ------------------------------------------------------------ | ----------------- | ------------------- |
| `max_packet_size`       | Max Packet Size      | MQTT packets are used to send messages between MQTT clients and EMQX.<br /><br /> This sets the maximum MQTT packet size allowed. | `1MB`             |                     |
| `max_connect_packet_size` | Max CONNECT Packet Size | Sets the maximum size of a CONNECT packet. A CONNECT packet must stay within the limits set by both `max_connect_packet_size` and `max_packet_size`. EMQX closes the connection if either limit is exceeded. Available since EMQX 6.3.3. | `1MB` | |
| `max_connect_user_properties` <Badge type="tip" text="6.3.3+" /> | Max CONNECT User Properties | Sets the maximum number of MQTT 5.0 User Property pairs in each of the CONNECT and Will property sections of a CONNECT packet. If either section exceeds the limit, EMQX rejects the CONNECT packet and closes the connection. The count limit applies only to CONNECT packets. CONNECT packet size is subject to both `max_connect_packet_size` and `max_packet_size`.<br /><br />Set this option to `infinity` to disable the count limit. Runtime changes may apply only to connections established after the change. | `100` | Non-negative integer, `infinity` |
| `max_clientid_len`      | Max Client ID Length | This sets the maximum length of an MQTT client ID.<br /><br />It can help to prevent clients from using excessively long client IDs that could cause issues. | `65535`           | `23` - `65535`      |
| `max_topic_levels`      | Max Topic Levels     | MQTT topics are used to organize and categorize messages. <br /><br />This sets the maximum number of levels allowed in an MQTT topic. | `128`             | `1` - `35`          |
| `max_qos_allowed`       | Max QoS              | QoS levels determine the level of reliability and delivery assurance for messages.<br /><br /> This sets maximum quality of service (QoS) level that is allowed for MQTT messages. |                   |                     |
| `max_topic_alias`       | Max Topic Alias      | Topic aliases are a way to reduce the size of MQTT packets by using a shorter alias instead of the full topic name.<br /><br /> This sets the maximum number of topic aliases that can be used in an MQTT session. | `65535`           | `1` - `65535`       |
| `retain_available`      | Retain Available     | Retained messages are used to store the last message published to a topic, so that new subscribers to the topic can receive the most recent message.<br /><br /> This sets whether to enable retained messages feature in MQTT. | `true`            | `true`, `false`     |
| `strict_mode`           | Strict Mode          | This sets whether to apply additional protocol compliance checks to incoming MQTT packets. Packets that fail these checks cause the client connection to be closed. | `true` | `true`, `false` |

### Strict MQTT Packet Validation

Starting from EMQX 6.3.0, strict MQTT packet validation is enabled by default. With `strict_mode = true`, EMQX rejects malformed MQTT packets, including packets with:

- Invalid MQTT fixed-header flag combinations.
- In an MQTT 3.1.1 CONNECT packet, a Password Flag without a Username Flag.
- Invalid UTF-8 strings in fields such as the client ID, topic name, username, password, Will Topic, or MQTT 5.0 string properties. This includes null characters and other prohibited control characters.
- A zero Packet Identifier where the MQTT protocol requires a non-zero value.

When a malformed packet is detected, EMQX closes the client connection and records a `frame_parse_error` log at the `info` level with the specific reason. For MQTT 5.0 clients, EMQX also sends a CONNACK or DISCONNECT packet with reason code `0x81` (Malformed Packet) when possible. MQTT 3.1 and MQTT 3.1.1 clients are disconnected without a reason code for malformed packets.

::: warning Strict Mode Requires UTF-8-Encoded Passwords

The MQTT specification defines the password field in a CONNECT packet as binary data, which may contain arbitrary bytes. When strict mode is enabled, EMQX validates this field as a UTF-8 string. If the password contains invalid UTF-8 or control characters, EMQX rejects the CONNECT packet and closes the network connection.

If affected clients must send binary passwords, such as raw hash bytes or binary tokens, use the dedicated zone and listener configuration shown below to disable strict mode only for those clients. Disabling strict mode also disables the other checks that EMQX applies only in strict mode.

:::

If an existing client does not conform to these MQTT protocol requirements, you can temporarily disable the protocol compliance checks that are enforced only in strict mode:

```bash
mqtt.strict_mode = false
```

To disable strict-mode checks only for specific legacy clients, configure a zone and associate it with a dedicated listener:

```bash
zones.legacy_clients {
  mqtt.strict_mode = false
}

listeners.tcp.legacy {
  bind = "0.0.0.0:1884"
  zone = legacy_clients
}
```

Clients connected through other listeners continue to use strict validation. For more information about zones, see [Zone Override](./configuration.md#zone-override).

### Client Statistics Refresh Interval <Badge type="tip" text="6.3.4+" />

`mqtt.stats_emit_interval` controls how often EMQX refreshes certain statistics for active MQTT connections. The default is `15s`. Previously, EMQX used `mqtt.idle_timeout` for this interval, with a default of `15s`. Starting with EMQX 6.3.4, `mqtt.idle_timeout` only limits how long EMQX waits for a `CONNECT` packet on a new connection.

EMQX uses this interval to refresh session metrics that the Dashboard and REST API report, such as the message queue length (`mqueue_len`) and the number of inflight messages (`inflight_cnt`).

For TCP/TLS connections, EMQX also uses this interval to update the byte counters (`recv_oct` and `send_oct`). For WebSocket connections, EMQX updates the byte counters as it sends or receives data. Packet and message counters still update as EMQX sends or receives packets.

If you previously set `mqtt.idle_timeout` to customize the refresh interval, set `mqtt.stats_emit_interval` to the desired interval in `etc/base.hocon` on each applicable node. For example, the following setting shortens the interval to 10 seconds. A shorter interval increases how often EMQX queries socket statistics for active TCP/TLS connections.

```hocon
mqtt.stats_emit_interval = 10s
```

### Minimum Heap Size for MQTT Connection Processes <Badge type="tip" text="6.3.4+" />

`mqtt.min_heap_size` sets the minimum heap size for each new MQTT connection process on TCP and TLS listeners. You can set it globally or per [zone](./configuration.md#zone-override). The default is `233` words. The Erlang runtime rounds the value up to a supported heap size. Changes apply only to new connections.

### Minor Garbage Collection for MQTT Connection Processes

You can configure minor garbage collection (minor GC) globally or per [zone](./configuration.md#zone-override). Changes apply only to new connections. Neither setting affects WebSocket connections.

| Setting | Default | Description |
| --- | --- | --- |
| `mqtt.minor_gc_every` <Badge type="tip" text="6.3.4+" /> | `4` | Triggers a minor GC after the connection process handles the specified number of internal messages and has no pending messages. Applies to TCP, TLS, and QUIC connections. |
| `mqtt.minor_gc_after` <Badge type="tip" text="6.3.2+" /> | `infinity` | Triggers a minor GC if the connection process receives no internal messages for the specified duration. Applies only to TCP connections using the `socket` backend. In EMQX 6.3.4, the default changed from `10ms` to `infinity`. |

Set either option to `infinity` to disable the corresponding trigger.

A single MQTT packet can involve multiple internal messages. Lowering `mqtt.minor_gc_every` typically reduces memory usage at the cost of higher CPU usage.

## Subscription Settings

In EMQX, subscription refers to the process of a client subscribing to a topic on EMQX. When a client subscribes to a topic, it indicates that it wants to receive messages published to that topic.

This section introduces how to configure shared, wildcard, and exclusive subscriptions. 

:::tip

You can also find the corresponding configuration items in the EMQX Dashboard (**Management** -> **MQTT Settings** -> **General**). Once you have configured these items with the Dashboard, your settings will override the same configuration items in config files.
If you want to configure MQTT from config files, it is recommended to use `base.hocon` instead of `emqx.conf`.
This is because if the configuration is set in emqx.conf, any changes made through the Dashboard will only be temporary and will be lost when EMQX restarts.

:::

**Example code:** <!--code to be reviewed-->

```bash
mqtt {
	wildcard_subscription = true
  exclusive_subscription = false
  shared_subscription = true
  shared_subscription_strategy  =  round_robin
}
```

Where, 

| **Configuration Items**        | Dashboard UI                    | **Description**                                              | **Default value** | Optional Values                                              |
| ------------------------------ | ------------------------------- | ------------------------------------------------------------ | ----------------- | ------------------------------------------------------------ |
| `wildcard_subscription`        | Wildcard Subscription Available | Wildcard subscriptions allow MQTT clients to subscribe to multiple topics using a single subscription, using wildcards such as `+` and `#`. <br /><br />This sets whether to enable wildcard subscription. | `true`            | `true`, `false`                                              |
| `exclusive_subscription`       | Exclusive Subscription          | Exclusive subscriptions allow only one MQTT client to subscribe to a topic at a time.<br /><br />This sets whether to enable exclusive subscriptions. | `true`            | `true`, `false`                                              |
| `shared_subscription`          | Shared Subscription Available   | Shared subscriptions allow multiple MQTT clients to share a subscription to a topic. <br /><br />This sets whether to enable shared subscriptions in MQTT. | `true`            | `true`, `false`                                              |
| `shared_subscription_strategy` |                                 | This setting defines the strategy for distributing messages among MQTT clients that share a subscription.<br /><br />Needed only `shared_subscription` is set to `true`. | `round_robin`     | - `random` (Dispatch the message to a random selected subscriber) <br /><br />- `round_robin` (Select the subscribers in a round-robin manner) <br /><br />-  `sticky` (Always use the last selected subscriber to dispatch, until the subscriber disconnects.)<br /><br />- `hash` (Select the subscribers by the hash of `clientIds`)<br /> |

## Delayed Publish Settings

The Delayed Publish feature allows clients to delay the publishing of a message to a topic for a specified amount of time. This feature is useful for scenarios where messages need to be published at specific times or when a certain condition is met.

This section introduces how to enable delayed publishing and how to set the maximum number of delayed messages allowed:

**Example code:**

```bash
delay {
  delayed_publish_enabled = true
  max_delayed_messages = 0
}
```

Where, 

- `delayed_publish_enabled` sets whether to enable the Delayed Publish feature in EMQX; default value: `true`, optional values: `true`, `false`.
- `max_delayed_messages` sets the maximum number of delayed messages allowed; default value: `0`.

## Keep Alive Settings

The Keep Alive is a two-byte integer, a time interval measured in seconds. It is a mechanism to ensure that an MQTT client and EMQX connection remain active even if no data is transmitted. When an MQTT client establishes a connection with EMQX, setting a non-zero value in the Keep Alive variable header field of the CONNECT packet can enable the Keep Alive mechanism between both parties. For details about how Keep Alive works, see [What is the MQTT Keep Alive parameter for?](https://www.emqx.com/en/blog/mqtt-keep-alive).

According to the MQTT 5.0 protocol, for clients with Keep Alive enabled, if the server does not receive an MQTT Control Packet from the client within 1.5 times the Keep Alive duration, it must close the network connection with the client. Therefore, EMQX introduces a configuration option `keepalive_multiplier` to periodically check clients' Keep Alive timeout status. The default value for `keepalive_multiplier` is `1.5`:

```bash
keepalive_multiplier = 1.5
```

The timeout calculation formula is as follows:
$$
\text{Keep Alive} \times \text{keepalive\_multiplier}
$$

### Dynamic Keep Alive Adjustment

In scenarios such as vehicle networking (T-Box) and mobile IoT, MQTT clients need to switch between an **active state** (frequent communication) and a **sleep state** (low-power idle). A single fixed keepalive value cannot satisfy both needs simultaneously:

- A short keepalive keeps disconnection detection fast during active use but causes excessive heartbeat traffic and battery drain when the device is parked or idle.
- A long keepalive reduces traffic during sleep but delays disconnection detection during active use.

EMQX supports dynamic, per-client keepalive adjustment through a set of `$SETOPTS/` system topics. A client can publish to these topics to update its own broker-side keepalive tolerance, or a privileged backend service can update multiple clients at once, all without disconnecting or renegotiating the MQTT connection. The adjustment is applied in-memory to the active session only and is not persisted.

::: warning Incompatible with Listener Mountpoint
Dynamic keepalive adjustment does not work for clients connected through a listener with a [mountpoint](./listener.md#mountpoint) configured. EMQX applies the mountpoint before it matches the `$SETOPTS/` prefix, so the update is routed as an ordinary message to the mounted literal topic. No error is reported to the client.
:::

#### Single-Client Update: `$SETOPTS/mqtt/keepalive`

A client publishes to this topic to update its own broker-side keepalive timeout. EMQX derives the client ID from the publishing session automatically.

**Payload:** A string representation of a non-negative integer, in seconds.

```text
300
```

**Valid range:** `0`–`65535` seconds. `0` disables the keepalive check for that session. Values above `65535` are clamped to `65535`. If `mqtt.server_keepalive` is configured for the client's zone, the effective value is the minimum of the two.

**Example use case:** When a vehicle enters a parked state, the T-Box client publishes `300` to `$SETOPTS/mqtt/keepalive`. EMQX extends the broker-side keepalive tolerance to 300 s (450 s effective idle timeout with the default `1.5×` multiplier), keeping the MQTT connection alive for remote command delivery. Note that this only adjusts the broker's timeout; the client's actual PINGREQ interval is unchanged. To reduce heartbeat traffic, the client must also lengthen its own keepalive interval accordingly.

#### Batch Update: `$SETOPTS/mqtt/keepalive-bulk`

A backend service publishes to this topic to update keepalive for multiple clients in a single message.

**Payload:** A JSON array. Each element must contain:

| Field | Type | Required | Description |
|---|---|---|---|
| `clientid` | String | Yes | Target MQTT client identifier |
| `keepalive` | Integer | Yes | New keepalive interval in seconds (0–65535) |

```json
[
  { "clientid": "tbox-001", "keepalive": 300 },
  { "clientid": "tbox-002", "keepalive": 60 }
]
```

Batch updates are processed asynchronously and are cluster-aware: EMQX locates the node hosting each target client and applies the update via inter-node RPC. If more than 10 batch requests are queued internally, additional requests are dropped and a warning is logged.

#### Access Control

The two topics are intentionally separate to support fine-grained ACL:

- Allow authenticated clients to publish to `$SETOPTS/mqtt/keepalive` so each device can self-adjust its keepalive.
- Restrict `$SETOPTS/mqtt/keepalive-bulk` to trusted backend services only.

:::tip
Avoid granting publish access to `$SETOPTS/mqtt/keepalive` for untrusted clients. A client that sets keepalive to `0` disables the keepalive check entirely for its session, and excessively large values can allow stale connections to linger and consume broker resources.
:::

Messages published to either topic are intercepted and consumed by EMQX before routing. They are never delivered to subscribers.

## Session Settings

In MQTT, a session refers to the connection between a client and a broker. As in EMQX, when a client connects to EMQX, it establishes a session that allows it to subscribe to topics and receive messages, as well as publish messages to EMQX.

This section introduces how to configure sessions.

**Example code:**

```hocon
mqtt {
    max_subscriptions = infinity
    upgrade_qos = false
    max_inflight = 32
    retry_interval = infinity
    max_awaiting_rel = 100
    await_rel_timeout = 300s
    session_expiry_interval = 2h
    max_session_expiry_interval = infinity
    max_mqueue_len = 1000
    mqueue_priorities = disabled
    mqueue_default_priority = lowest
    mqueue_store_qos0 = true
    force_shutdown {
      max_mailbox_size = 1000
      max_heap_size = 32MB
    }
    force_gc {
      count  =  16000
      bytes  =  16MB
    }
  }
```

Where, 

| **Configuration Item**            | Dashboard UI                | **Description**                                              | **Default Value**                                            | **Optional Values**                 |
| --------------------------------- | --------------------------- | ------------------------------------------------------------ | ------------------------------------------------------------ | ----------------------------------- |
| `max_subscriptions`               | Max Subscriptions           | This sets the maximum number of subscriptions that the client is allowed to have | `infinity`                                                   | `1` - `infinity`                    |
| `upgrade_qos`                     | Upgrade QoS                 | This sets whether the client is allowed to upgrade the QoS (Quality of Service) level of a message after it has been published. | `false` (disabled)                                           | `true`, `false`                     |
| `max_inflight`                    | Max Inflight                | Limits the number of unacknowledged QoS 1 and QoS 2 messages that EMQX can deliver concurrently. For MQTT 5.0 clients, the lower of this value and the client's `Receive Maximum` applies. For details, see [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior). | `32`                                                         | `1` - `65535`                       |
| `retry_interval`                  | Retry Interval              | Interval for retransmitting unacknowledged QoS 1 and QoS 2 messages while the client is connected. For details, see [Message Retransmission](../../develop/design/retransmission.md#basic-configuration). | `infinity`                                                   | duration<br />or<br />`infinity`    |
| `max_awaiting_rel`                | Max Awaiting PUBREL         | This sets the pending QoS 2 messages in each session until either `PUBREL` is received or timed out. After reaching this limit, new QoS 2 `PUBLISH` requests will be rejected with error code `147(0x93)`.<br />In MQTT, `PUBREL` is a control packet used in the message flow for QoS  2, which provides guaranteed message delivery. | `100`                                                        | `1` - `infinity`                    |
| `await_rel_timeout`               | Max Awaiting PUBREL TIMEOUT | This sets the amount of time to wait for a release of a QoS 2 message before receiving `PUBREL`.  After reaching this limit, EMQX will release the packet ID and also generate a warning level log. <br />Note:  ﻿EMQX will forwarding of the received QoS 2 message whether it has received the `PUBREL`﻿ or not. | `300s`<br />unit: s                                          | --                                  |
| `session_expiry_interval`         | Session Expiry Interval     | This sets how long EMQX keeps a session after the client disconnects. It applies to MQTT 3.1 and 3.1.1 clients that connect with `Clean Session = false`. MQTT 5.0 clients set their own value with the `Session-Expiry-Interval` CONNECT property; see `max_session_expiry_interval`.<br />With the default in-memory session store, a disconnected session stays in memory for the whole interval. See the warning after this table. | `2h`                                                         | --                                  |
| `max_session_expiry_interval`     | Max Session Expiry Interval | This caps the session expiry interval that an MQTT 5.0 client can request with the `Session-Expiry-Interval` property of the CONNECT and DISCONNECT packets. When a client requests a longer value at connect, EMQX clamps it to this limit and returns the clamped value in the `Session-Expiry-Interval` property of CONNACK (MQTT 5.0 section 3.2.2.3.2). A longer value in a DISCONNECT packet is clamped to the same limit. It has no effect on MQTT 3.1 and 3.1.1 clients, whose session expiry is set by `session_expiry_interval`.<br />Available since EMQX 6.3.0. | `infinity` (no limit)                                        | duration<br />or<br />`infinity`    |
| `max_mqueue_len`                  | Max Message Queue Length    | Maximum number of messages in an in-memory session's Message Queue. For details, see [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior). | `1000`                                                       | `0` - `infinity`                    |
| `mqueue_priorities`               | Topic Priorities            | This sets the topic priorities, the configuration here will override that defined in `mqueue_default_priority`. | `disabled` <br />The session uses the priority set by `mqueue_default_priority`. | `disabled`<br />or<br />`1` - `255` |
| `mqueue_default_priority`         | Default Topic Priorities    | This sets the default topic priority.                        | `lowest`                                                     | `highest`， `lowest`                |
| `mqueue_store_qos0`               | Store QoS 0 Message         | Controls whether EMQX stores QoS 0 messages in an in-memory session's Message Queue while the client is disconnected or its connection is congested. For details, see [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior). | `true`                                                       | `true`, `false`                     |
| `force_shutdown`                  | Enable Force Shutdown       | This sets whether to enable the force shutdown feature. The client connection process will be forcibly shut down if the mailbox queue length (`max_mailbox_size`) or heap size (`max_heap_size`) reaches the specified value. | `true`                                                       | `true`, `false`                     |
| `force_shutdown.max_mailbox_size` | Max Mailbox Size            | This sets the maximum mailbox queue length to trigger a forced shutdown. | `1000`                                                       | `1` - `infinity`                    |
| `force_shutdown.max_heap_size`    | Max Heap Size               | This sets the maximum heap size to trigger a forced shutdown. | `32MB`                                                       | --                                  |
| `force_gc`                        | --                          | This sets whether to enable forced garbage collection if the specified message number (`count`) or byte received (`bytes`)  is reached: | `true`                                                       | `true`, `false`                     |
| `force_gc.count`                  | --                          | This sets the received message number that will trigger the forced garbage collection. | `16000`                                                      | `0` - `infinity`                    |
| `force_gc.bytes`                  | --                          | This sets the received byte number that will trigger the forced garbage collection. | `16MB`<br />Unit: `MB`                                       | --                                  |

::: warning Memory Cost of Disconnected Sessions

With the default in-memory session store, a session whose expiry interval is greater than zero is not removed when the client disconnects. EMQX keeps the session, its subscriptions, and its message queue in memory until the client reconnects or the interval elapses. If clients do not reconnect before their sessions expire, the number of disconnected sessions on a node is roughly the client disconnect rate multiplied by the expiry interval.

Session retention after a client disconnects is the intended behavior of persistent sessions. Allocate enough memory for your workload, or use [durable sessions](../durability/durability_introduction.md), which store session state on disk.

:::

:::tip

To configure MQTT settings via Dashboard,  click **Management** -> **MQTT Settings** on the left navigation menu of the Dashboard. Once you have configured these items with the Dashboard, your settings will override the same configuration items in config files.
If you want to configure MQTT from config files, it is recommended to use `base.hocon` instead of `emqx.conf`.
This is because if the configuration is set in emqx.conf, any changes made through the Dashboard will only be temporary and will be lost when EMQX restarts.

:::

::: tip

EMQX offers more configuration items to better serve customized needs. For details, see the [EMQX Enterprise Configuration Manual for Enterprise](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/).

:::
