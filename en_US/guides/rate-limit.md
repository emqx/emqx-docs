# Rate Limit

EMQX allows for specifying limits on connection speed and messaging speed, using a backpressure scheme that avoids system overload at the entry point and guarantees system stability with predictable throughput.

## Listener-Level Limiters

Limiters can operate at the listener level. EMQX uses the following types of limiters to specify the rate limits:

| Type                         | Dashboard UI                                           | Description                                                  | Post-Overload Behavior          |
| :--------------------------- | ------------------------------------------------------ | :----------------------------------------------------------- | :------------------------------ |
| bytes_rate                   | Max Message Publishing Traffic (Per Client)            | The size of messages in bytes published per second by a single client. | Pause receiving client messages |
| bytes_burst                  | Max Message Publishing Traffic Burst (Per Client)      | Number of bytes that can be sent in a burst by a single client, based on the regular `Data Publishing Rate`. | Pause receiving client messages |
| messages_rate                | Max Message Publishing Rate (Per Client)               | The number of messages published per second by a single client. | Pause receiving client messages |
| messages_burst               | Max Message Publishing Burst (Per Client)              | Number of messages that can be sent in a burst by a single client, on top of regular `Messages Publish Rate`. | Pause receiving client messages |
| subscribes_rate              | Subscribes Rate                                        | The maximum number of `SUBSCRIBE` packets a client connection can send within the configured interval. | Do not process the packet or create its subscriptions. Return a failure code in the `SUBACK` for each topic filter. |
| subscribes_burst             | Subscribes Burst                                       | The number of additional `SUBSCRIBE` packets that a client connection can send in a burst. | Same as above |
| max_conn_rate                | Max Connection Rate (Listener)                         | The listener's regular rate for accepting new connections. | Rejects new connections when the connection quota is exhausted. |
| max_conn_burst               | Max Connection Burst (Listener)                        | The number of additional connections the listener can accept in bursts above the regular rate. | Rejects new connections when the connection quota is exhausted. |

MQTT TCP and SSL/TLS listeners close connections rejected by the connection rate limit immediately by default. Starting with EMQX 6.3.4, you can delay closing these connections whether the limit is set at the listener or zone level. See [Delay Closing Rate-Limited Connections](./configuration/listener.md#delay-closing-rate-limited-connections).

For delivery rate limiters, which also operate at the listener level but have different overload behavior, see [Delivery Rate Limiters](#delivery-rate-limiters).

### Configure Listener-Level Limiters

You can set rate limits for each listener on the **Management** -> **Listeners** page in the Dashboard.

Alternatively, you can configure them through the configuration file. For example, to set limiters for the default TCP listener, configure it in the `emqx.conf` file as follows:

```bash
listeners.tcp.default {
  bind = "0.0.0.0:1883"
  max_conn_rate = "1000/s"
  max_conn_burst = "10000/60m"
  messages_rate = "1000/s"
  messages_burst = "10000/60m"
  subscribes_rate = "120/1m"
  subscribes_burst = "10/10s"
  bytes_rate = "1MB/s"
  bytes_burst = "100MB/60m"
}
```

This configuration implies:

- The listener's regular rate for accepting new connections is 1,000 per second.
- The listener has a burst quota of 10,000 connections on top of its regular rate, with a refill interval of 60 minutes.
- The maximum publishing rate for messages is 1000 per second per client.
- The listener allows a burst of up to 10,000 messages within a short period every 60 minutes.
- Each client can send up to 120 `SUBSCRIBE` packets per minute, with up to 10 additional packets allowed in a burst every 10 seconds.
- The maximum publishing rate for data is 1MB per second per client.
- The listener allows a burst of up to 100MB within a short period every 60 minutes.

### Subscribe Packet Rate Limiters

The subscribe packet rate limit applies independently to each client connection.

The limiter counts `SUBSCRIBE` packets, not the number of topic filters in a packet. A `SUBSCRIBE` packet containing multiple topic filters consumes one quota unit. When the limit is reached, EMQX does not process the packet or create its subscriptions, but keeps the client connected. For MQTT 5.0, EMQX returns a `SUBACK` in which every topic filter has the `Quota Exceeded` reason code (0x97). For MQTT 3.x, EMQX returns the `SUBACK` failure return code (0x80) for every topic filter.

The default value of `subscribes_rate` is `infinity`, which disables the limit. When configured for a managed namespace, the namespace-level subscribe packet rate limit overrides the listener-level subscribe packet rate limit for clients in that namespace. For details, see [Configure and Manage Namespaces](multi-tenancy/configure-manage-namespace.md#namespace-rate-limits).

## Node-Level Limiters

Limiters can also operate at the node level, limiting the speed of individual client connections to each EMQX node and the rate at which messages or data are published to the node. EMQX nodes use the following types of limiters to specify rate limits:

| Type           | Dashboard UI             | Description                                                  | Post-Overload Behavior                                       |
| -------------- | ------------------------ | ------------------------------------------------------------ | ------------------------------------------------------------ |
| bytes_rate     | Data Publish Rate        | The amount of data (in bytes) published by a single client to each EMQX node. | When the limit is reached, EMQX will drop QoS 0 messages and reject QoS 1 and QoS 2 messages with a "Quota Exceeded" error (0x97). |
| bytes_burst    | Data Publish Burst       | The burst amount of data allowed per client, based on the regular `data publish rate`. | When the limit is reached, EMQX will drop QoS 0 messages and reject QoS 1 and QoS 2 messages with a "Quota Exceeded" error (0x97). |
| messages_rate  | Message Publish Rate     | The rate at which a single client publishes messages to each EMQX node. | When the limit is reached, EMQX will drop QoS 0 messages and reject QoS 1 and QoS 2 messages with a "Quota Exceeded" error (0x97). |
| messages_burst | Message Publish Burst    | The number of messages allowed to be published per node in bursts, based on the regular `message publishing rate`. | When the limit is reached, EMQX will drop QoS 0 messages and reject QoS 1 and QoS 2 messages with a "Quota Exceeded" error (0x97). |
| max_conn_rate  | Maximum Connection Rate  | The rate at which new connections are accepted per node.     | When the limit is reached, EMQX will pause processing connections in the Accept queue, delaying or rejecting new connections. |
| max_conn_burst | Maximum Connection Burst | The maximum number of connections that a node can accept in bursts. | Pause receiving new connections                              |

### Configuring Node-Level Limiters

You can configure rate limits for each node on the **Management** -> **MQTT Configuration** page in the Dashboard.

Alternatively, you can configure them through the configuration file. For example, you can configure the following in `emqx.conf`:

```bash
mqtt.limiter {
  max_conn_rate = "1000/s"
  max_conn_burst = "10000/60m"
  messages_rate = "500/10s"
  messages_burst = "10000/60m"
  bytes_rate = "500KB/s"
  bytes_burst = "100MB/60m"
}
```

Zone-level limiters can be embedded in the `zone` section as follows:

```bash
zones.my_zone.mqtt {
  limiter {...}
}
```

- The node can receive a maximum of 500 messages every 10 seconds, and any excess will be dropped/rejected.
- The node allows a burst of up to 10,000 messages within a short period every 60 minutes.
- The node can receive a maximum of 500MB of data every 10 seconds, and any excess will be dropped/rejected.
- The node allows a burst of up to 100MB within a short period every 60 minutes.

## Delivery Rate Limiters

In addition to the publish-side limiters above, EMQX supports subscriber-side delivery rate limiting. These limiters control how fast EMQX delivers messages to a subscribing client, regardless of which clients published those messages.

| Type                    | Dashboard UI                              | Description                                                  | Post-Overload Behavior                                       |
| ----------------------- | ----------------------------------------- | ------------------------------------------------------------ | ------------------------------------------------------------ |
| delivery_messages_rate  | Max Message Delivery Rate (Per Client)          | The maximum rate at which messages are delivered to a single subscriber per node. | QoS 0 messages are dropped. QoS 1 and QoS 2 messages are queued internally and retried after a delay derived from the limiter configuration. |
| delivery_messages_burst | Max Message Delivery Burst (Per Client)         | Burst allowance on top of `delivery_messages_rate`.          | Same as above.                                               |
| delivery_bytes_rate     | Max Message Delivery Traffic (Per Client)       | The maximum rate (in bytes) at which data is delivered to a single subscriber per node. | QoS 0 messages are dropped. QoS 1 and QoS 2 messages are queued internally and retried after a delay derived from the limiter configuration. |
| delivery_bytes_burst    | Max Message Delivery Traffic Burst (Per Client) | Burst allowance on top of `delivery_bytes_rate`.             | Same as above.                                               |

When a delivery rate limit blocks a QoS 1 or QoS 2 message, EMQX queues that message and subsequent QoS 1 and QoS 2 messages together. This prevents the delivery rate limiter itself from causing later messages to overtake earlier messages.

Unlike publish-side limiters, delivery limiters are channel-only. They apply per client connection and are not shared across zones or listener groups.

::: tip
Delivery rate limiters are only supported for memory sessions (`durable_sessions.enable = false`). They have no effect when durable sessions are enabled.
:::

### Configure Delivery Rate Limiters

You can set delivery rate limits for each listener on the **Management** -> **Listeners** page in the Dashboard.

Alternatively, you can configure them through the configuration file. For example, to set delivery rate limits for the default TCP listener, configure it in the `emqx.conf` file as follows:

```bash
listeners.tcp.default {
  bind = "0.0.0.0:1883"
  delivery_messages_rate = "100/s"
  delivery_messages_burst = "500/10s"
  delivery_bytes_rate = "1MB/s"
  delivery_bytes_burst = "10MB/10s"
}
```

This configuration implies:

- Each subscriber receives at most 100 messages per second from EMQX; QoS 0 messages exceeding this rate are dropped, and QoS 1/2 messages are queued and retried.
- Each subscriber receives at most 1 MB of message data per second; overflow behavior is the same as above.

If unspecified, the default values are `infinity`, maintaining backward compatibility with deployments that do not require delivery-side rate limiting.

## Rate Unit

### Time Unit

The supported time unit in the rate value could be:

- **s** : Second
- **m** : Minute
- **h** : Hour
- **d** : Day

The time unit also can be an interval value, like `1000/10s` means setting the limit to 1000 per every 10 seconds.

### Size Unit

The supported size unit in the rate value could be:

- **KB** : Kilobyte
- **MB** : Megabyte
- **GB** : Gigabyte
