# Choose a Connection Type

Choose a connection type based on the client environment, encryption requirements, and network access. Configure the client to use the transport, address, and port of the corresponding EMQX listener.

| Connection type | When to use it | Configuration |
| --- | --- | --- |
| MQTT over TCP | Use for native MQTT clients in a local test or a trusted network where encryption is unnecessary. | [Connect a Client](../../get-started/connect-client.md) |
| MQTT over TLS | Use for native MQTT clients when you need encrypted traffic and broker certificate verification. Use mutual TLS when the broker also needs to verify client certificates. | [Enable TLS and Mutual TLS](../tls/enable.md) and [Client TLS Settings](../tls/client-examples.md) |
| MQTT over WebSocket | Use for browser clients. For a client served over HTTPS, use secure WebSocket (`wss://`). Check the listener port and WebSocket path. | [MQTT over WebSocket](../connect-emqx/mqtt-over-websocket.md) |
| MQTT over QUIC | Consider for mobile clients on unstable networks. Check that the client supports MQTT over QUIC and that the network allows UDP traffic to the QUIC listener. | [Use MQTT over QUIC](../mqtt-over-quic/getting-started.md) |

For IPv6 addresses, see [IPv6](../../guides/network/ipv6.md). When preparing a deployment, check how [Security Profiles](../../guides/access-control/security-profile.md) affect listener exposure and client access. See [Rate Limit](../../guides/rate-limit.md) for connection and message rate limits.

After configuring the listener and client, [test the connection and message delivery](./test-clients.md). If the connection succeeds but publishing or subscribing fails, check the permissions for the topic.
