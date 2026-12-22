---
description: "Look up EMQX MQTT broker integration transport, client IDs, publishing templates, Source fields, and reliability boundaries."
---

# MQTT Broker Integration Reference

Configure transport, client identities, MQTT properties, and the fields exposed by an MQTT Source.

## Connection Contract

Starting in EMQX 6.3.3, the Connector applies `retry_interval` in seconds for QoS 1 and QoS 2 retransmissions. Earlier versions could delay retransmission beyond the configured interval.

The connector acts as an MQTT client of the remote broker. It supports MQTT 3.1, 3.1.1, and 5.0 over TCP/TLS. WebSocket and QUIC are not supported by this connector.

Addresses accept `host:port`, `[IPv6]:port`, `mqtt://host:port`, and `mqtts://host:port` (including bracketed IPv6 variants). An omitted port resolves to `1883`. The URI scheme is parsed as an address, so enable TLS separately when connecting to a TLS listener.

Supply the remote credentials and a keepalive supported by the service. Confirm remote limits on connections, sessions, topic permissions, shared subscriptions, and QoS before increasing the pool or enabling both directions.

## Connection Pool and Client ID Generation Rules

EMQX enables multiple clients to connect to the bridged MQTT service simultaneously. When creating a Connector, you can set up an MQTT client connection pool and configure its size to indicate the number of client connections in the pool. The connection pool maximizes server resources for greater message throughput and better concurrent performance, which is crucial for handling high-load, high-concurrency scenarios.

As the MQTT protocol requires clients connected to an MQTT server to have a unique client ID, and since EMQX can be deployed in a cluster, each client in MQTT bridging is assigned a unique client ID. EMQX automatically generates client IDs according to the following pattern:

```bash
[Client ID Prefix]:{Connector Name}{8-digit Random String}:{Connection Sequence Number in the Pool}
```

For example, if the client ID prefix is `myprefix` and the Connector name is `foo`, an actual client ID might be:

```bash
myprefix:foo2bd61c44:1
```

Starting from version 5.4.1, EMQX has limited the MQTT client ID length to 23 bytes. If the client ID exceeds this length, it will be replaced with a hashed value. This can result in a poor user experience when the prefix or connector name is too long.

To address this issue, from version 5.7.1 onwards, EMQX has implemented the following rules:

- **No prefix**: Behavior remains unchanged; EMQX will hash the long (> 23 bytes) client ID into a 23-byte space.
- **With prefix**:
  - **Prefix up to 19 bytes**: The prefix is preserved, and the remainder of the client ID is hashed into a 4-byte space capping the length within 23 bytes.
  - **Prefix of 20 bytes or more**: EMQX will use the configured prefix, and no longer attempts to shorten the client ID.

## Configure Static Client IDs

In some use cases, you only have a finite set of client IDs to use in an integration. In this case, it is possible to assign static client ID sets to individual nodes while configuring the connector. To configure static client IDs, provide a list of client IDs for each node in your EMQX cluster. For each client ID, you can specify the corresponding username and password. This is particularly useful for scenarios like connecting to Azure IoT Hubs, where each device (client ID) requires a unique set of credentials.

To configure static client IDs, follow these steps:

1. In the **Static ClientId Entries** section, click the **Add** button to add a new static client ID entry. You can add multiple entries of different nodes as needed.

2. For each entry, fill in the following fields:

   - **Node Name**: Specify the node where the client ID will be assigned. For example, `emqx@10.0.0.1`.
   - **Client ID**: Enter the static client ID. For example, `device1`. You can add multiple client IDs for a node as needed by clicking **Add**.
     - **Username**: (optional) Provide the username associated with this client ID for authentication.
     - **Password**: (optional) Enter the password associated with this client ID. This is the credential used to authenticate the device or client, which may be a device-specific key, secret, or certificate, depending on the platform (e.g., an authentication key in Azure IoT Hubs).

   **Configuration Example**:

   | Node            | Client ID   | Username (optional) | Password (optional) |
   | --------------- | ----------- | ------------------- | ------------------- |
   | `emqx@10.0.0.1` | `clientid1` | `username1`         | `secret1`           |
   |                 | `clientid3` |                     |                     |
   | `emqx@10.0.0.2` | `clientid2` | `username2`         |                     |
   | `emqx@10.0.0.3` | `clientid4` |                     |                     |
   |                 | `clientid5` |                     |                     |

You can also define the `static_clientids` parameter for each node individually in configuration files.

If static client IDs are configured, only MQTT connections using these client IDs will be started. Any configurations for dynamic client IDs, such as `pool_size` or `clientid_prefix`, will not take effect.

## Publishing Fields

| Sink field | Contract |
| --- | --- |
| Topic | Static name or template, such as `pub/${topic}`; the result must be a valid publish topic |
| QoS | `0`, `1`, `2`, or a rule-result template; the remote service must support it |
| Retain | Boolean or template such as `${flags.retain}` for a local MQTT message |
| Payload | `${payload}` forwards only the payload; empty forwards the selected rule output |

For MQTT 5.0, include `pub_props` in the rule result to forward incoming publish properties. `SELECT *` does so. For example, add a user property from the payload:

```sql
SELECT *,
  map_put(concat('User-Property.', payload.extra_key), payload.extra_value, pub_props) AS pub_props
FROM "t/#"
```

## Source Fields and Subscription Options

| Field | Meaning |
| --- | --- |
| `topic`, `server` | Original topic and remote server address |
| `payload`, `qos` | Received payload and MQTT QoS |
| `retain` | Retain flag received from upstream |
| `pub_props` | MQTT 5.0 publish properties |
| `pub_props.User-Property-Pairs` | User properties as key/value pairs |
| `pub_props.User-Property` | User properties as an object |
| `message_received_at` | Receive timestamp in milliseconds |
| `id`, `dup` | Message ID and duplicate flag |

Source subscriptions allow `+` and `#` filters. The EMQX 6.3.1 Dashboard offers subscription QoS `0` or `1`. **No Local** is disabled by default and applies only with MQTT 5.0; enable it when avoiding reflection of messages sent by the same connection. It is not a general defense against loops through other connections or brokers.

**Retain As Published** is enabled by default and applies to MQTT 5.0. To carry the received retain flag into local republishing, use `${retain}`. `${flags.retain}` refers to the local MQTT-message input structure and is not the equivalent Source field.

## Reliability Boundary

Starting in EMQX 6.3.3, connection-level failures are recoverable for buffered MQTT sends. The Connector health check sends `PINGREQ` and waits for `PINGRESP` for up to half the configured health-check timeout.

Each MQTT connection has its own acknowledgment and session state. Remote receipt, EMQX Source processing, and local subscriber delivery are separate events. Shared subscriptions distribute work; they do not create an exactly-once guarantee. Review [delivery behavior](delivery.md) and verify the [send](data-bridge-mqtt.md) and [receive](data-bridge-mqtt-receive.md) flows independently.
