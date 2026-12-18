---
description: "Configure certificate authentication, session identities, topic permissions, and EMQX connection settings."
---

# Azure Event Grid MQTT Integration Reference

Configure certificate authentication, session identities, topic permissions, and EMQX connection settings.

## Scope

This integration uses Event Grid's **MQTT namespace broker**. It is separate from Azure Event Hubs and from HTTP Event Grid event publishing. Both a Sink and a Source are available; follow [send](azure-event-grid.md) or [receive](azure-event-grid-receive.md).

## Authentication and Sessions

For the documented X.509 path, generate or provision the client certificate/private key in your certificate system, then register the matching client identity or CA chain with Event Grid. The namespace does not export a client's private key.

Supply the client authentication name in MQTT **Username** unless the namespace is configured to derive it from an alternative certificate field. **Client ID** identifies the session and must be unique across concurrent sessions. It is not interchangeable with the authentication name. Use stable client IDs when required by session retention, and ensure the allowed sessions per authentication name cover the configured EMQX nodes and pool.

Event Grid requires TLS on its MQTT TCP listener. EMQX's connector supports TCP/TLS even though Event Grid also offers other client transports. For current authentication alternatives and constraints, see [Microsoft's MQTT authentication](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-client-authentication) and [MQTT support](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-support).

## Topic Permissions and QoS

Topic spaces and their permission bindings independently authorize publishing and subscribing. Test both identities against the exact topic used in the example. Event Grid supports MQTT 3.1.1 and MQTT 5.0 with QoS 0 and 1; a generic MQTT control displaying QoS 2 does not make it valid for this service.

For multiple Source connections, use a shared-subscription group such as `$share/emqx-docs/devices/event-grid-test/messages` where the topic-space configuration permits it. Shared subscriptions distribute delivery; ordinary subscriptions on multiple connections each receive a copy. Avoid routing received messages back into a matching outgoing filter.

## Client IDs and Message Mapping

The connector follows the [MQTT connector's generated and static client-ID rules](data-bridge-mqtt-reference.md#configure-static-client-ids). Only nodes explicitly assigned static IDs start those connections. For a Sink, `${payload}` preserves the payload and `${topic}` is the local MQTT topic. For a Source, Republish with `azure/${topic}` and `${payload}` preserves the remote topic under a local prefix.

## Advanced Settings

### Connector Advanced Settings

| Field Name | Description | Default Value |
| --- | --- | --- |
| Message Retry Interval | Time between retry attempts when a message delivery fails. | `15` seconds |
| Bridge Mode | When enabled, the connector uses MQTT bridge mode, which notifies the remote broker that the connection is a bridge. | Disabled |
| Max Inflight | Maximum number of unacknowledged messages in flight at any given time per connection. | `32` |
| Connection Pool Size | Number of concurrent MQTT connections to maintain to Azure Event Grid. Increase this value to improve throughput. | `8` |
| Connect Timeout | Maximum time to wait when establishing a TCP connection to Azure Event Grid. | `10` seconds |
| Start Timeout | Maximum time the connector waits for an auto-started resource to become healthy before accepting requests. | `5` seconds |
| Health Check Interval | How often the connector runs an automated health check on the connection. | `15` seconds |
| Health Check Timeout | Maximum time allowed for each health check to complete. | `60` seconds |

### Sink Advanced Settings

| Field Name | Description | Default Value |
| --- | --- | --- |
| Buffer Pool Size | Number of buffer worker processes that handle data flow between EMQX and Azure Event Grid. Increase this value to improve throughput under high load. | `16` |
| Request TTL | Maximum time a request remains valid in the buffer. Requests that exceed this duration, whether still queued or sent without acknowledgment, are discarded. | `45` seconds |
| Health Check Interval | How often the Sink runs an automated health check on the connection. | `15` seconds |
| Health Check Interval Jitter | Random delay added to the health check interval to prevent multiple nodes from checking simultaneously. Useful when multiple Actions or Sources share the same Connector. | `0` milliseconds |
| Health Check Timeout | Maximum time allowed for each Sink health check to complete. | `60` seconds |
| Max Buffer Queue Size | Maximum bytes each buffer worker can hold. Increase this value if your workload produces bursts that exceed default capacity. | `256` MB |
| Query Mode | `async` lets EMQX continue publishing without waiting for Azure Event Grid to confirm each write; `sync` waits for confirmation before proceeding. Async mode offers higher throughput but may result in out-of-order delivery. | `Async` |
| Inflight Window | Maximum number of unacknowledged requests allowed in flight at once. When **Query Mode** is `async`, setting this to `1` limits concurrent requests in this layer; it does not guarantee ordering across multiple connections or routes. | `100` |

### Source Advanced Settings

| Field Name | Description | Default Value |
| --- | --- | --- |
| Health Check Interval | How often the Source runs an automated health check on the connection. | `15` seconds |
| Health Check Interval Jitter | Random delay added to the health check interval to prevent multiple nodes from checking simultaneously. Useful when multiple Actions or Sources share the same Connector. | `0` milliseconds |
| Health Check Timeout | Maximum time allowed for each Source health check to complete. | `60` seconds |

## Delivery Boundaries

QoS describes each MQTT hop. Acknowledgment by Event Grid, Source processing in EMQX, and delivery to the final MQTT subscriber are different checkpoints. Multiple connections, retries, or sessions can affect duplicates and order. See [shared delivery behavior](delivery.md).
