---
title: Specification
---

<span id="specification"></span>

# MCP over MQTT transport reference

Use this reference to implement topic permissions or diagnose discovery, initialization and RPC traffic. It describes the [MCP over MQTT transport profile published under 2025-03-26](https://www.emqx.com/mqtt-for-ai/mcp-over-mqtt/specification/2025-03-26/basic/mqtt_transport.html) and identifies relevant SDK differences. The peers still negotiate a protocol version and capabilities as described in the [MCP specification](https://modelcontextprotocol.io/specification/2025-06-18).

EMQX Enterprise 6.3.4 routes the MQTT messages. A transport convention is not a promise that every SDK or broker automatically implements optional metadata, RBAC or application recovery. See the [SDK guides](./overview.md#choose-an-implementation-path) for implementation examples.

<span id="terminology"></span>

<span id="mqtt-client-id"></span>

<span id="mcp-server"></span>

<span id="mcp-client"></span>

## Names and identifiers

| Name | Contract |
| --- | --- |
| `server-name` | Hierarchical service name such as `devices/light`; `/` separates levels, and `+`/`#` are not valid name characters. Equivalent instances share a name; different services should use distinct names. |
| `server-name-filter` | MQTT filter matching a service name, with `+` or `#` where permitted. For example `devices/#`. |
| `server-id` | Unique MQTT Client ID of a server instance; cannot contain `/`, `+` or `#`. |
| `mcp-client-id` | Unique MQTT Client ID of a client connection; cannot contain `/`, `+` or `#`. |

The published profile says to use a new client ID for each initialization. The Python MQTT fork at commit `9088cc3a33b080e0afc7159a1728f921e0d68523` instead maintains a connection-level client ID and sessions keyed by server name. Use the pinned SDK's lifecycle for its supported peers; do not assume the profile's wording means a connected client's ID can be changed in place. Avoid simultaneous sessions with the same client/server topic tuple.

<span id="mqtt-protocol-version"></span>

<span id="session-expiry-interval"></span>

## MQTT connection requirements

- Use **MQTT 5.0**.
- Set **Session Expiry Interval to 0**. Reconnect and reinitialize at the application layer after losing a session.
- Give each concurrent connection a unique Client ID.
- Configure the Will before connecting: servers clear retained presence with an empty payload; clients send `notifications/disconnected` to client presence.
- Use **No Local** when subscribing to the bidirectional RPC topic.

The profile's zero-expiry requirement is not a universal SDK default. For example, the ESP32 SDK at commit `67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca` configures Session Expiry Interval as **10 seconds**. Review and align the SDK's connection settings with your intended profile, and test disconnect/reconnect cleanup with the chosen peers. See the [ESP32 integration guide](../sdks/mcp-sdk-esp32-c.md).

If the broker suggests no service name or discovery filter, the server and client should choose defaults based on their respective functions.

<span id="user-property"></span>

## User Properties

| Packet | Property | Profile meaning |
| --- | --- | --- |
| CONNECT | `MCP-COMPONENT-TYPE` | Required role string: `mcp-client` or `mcp-server`. |
| CONNECT | `MCP-META` | JSON metadata required by the profile, such as version, implementation and location. SDK support varies; the pinned Python fork does not populate this property. |
| CONNACK | `MCP-SERVER-NAME` | Optional broker-suggested server name; a supporting server uses it. This is a CONNACK property, not a broker-originated CONNECT. |
| CONNACK | `MCP-SERVER-NAME-FILTERS` | Optional JSON array of discovery filters for a supporting client. |
| CONNACK | `MCP-RBAC` | Optional array of objects containing `server_name` and `role_name`. Metadata requires a separate enforcement implementation. |
| PUBLISH | `MCP-COMPONENT-TYPE` | Required. Sender role. |
| PUBLISH | `MCP-MQTT-CLIENT-ID` | Required. Sender's MQTT Client ID. |

Do not trust a caller-supplied property as authentication. Do not assume EMQX emits the optional CONNACK properties or enforces tool RBAC without a configured implementation.

<span id="message-topics"></span>

<span id="mqtt-topics-and-topic-filters"></span>

## Topic contract

In the tables, `C` means `mcp-client-id`, `S` means `server-id`, and `N` means `server-name`. These abbreviations stand for actual values, not literal topic levels.

| Topic | Purpose |
| --- | --- |
| `$mcp-server/{S}/{N}` | Server control, including initial `initialize` requests. |
| `$mcp-server/presence/{S}/{N}` | Retained server online metadata, or empty retained deletion. |
| `$mcp-server/capability/{S}/{N}` | Server capability-list changes and resource updates. |
| `$mcp-client/presence/{C}` | Client disconnected notification. |
| `$mcp-client/capability/{C}` | Client capability-list changes. |
| `$mcp-rpc/{C}/{S}/{N}` | Bidirectional JSON-RPC requests, responses and notifications after initialization starts. |

<span id="mcp-server-subscriptions"></span>

<span id="mcp-server-publications"></span>

### Server subscriptions and publications

| Direction | Topics and options |
| --- | --- |
| Subscribe | Own control topic; each initialized client's capability and presence topics; each client/server RPC topic with **No Local**. |
| Publish | Own server capability topic; own retained presence topic; the client/server RPC topic. |

The server's Will uses its presence topic with empty payload and **Will Retain enabled**. A non-retained empty message can notify current subscribers but does not clear a retained presence message for future subscribers.

<span id="mcp-client-subscriptions"></span>

<span id="mcp-client-publications"></span>

### Client subscriptions and publications

| Direction | Topics and options |
| --- | --- |
| Subscribe for discovery | `$mcp-server/presence/+/{server-name-filter}`. |
| Subscribe for an instance | `$mcp-server/capability/{S}/{server-name-filter}` and `$mcp-rpc/{C}/{S}/{server-name-filter}`; use **No Local** for RPC. Narrow to the selected name when possible. |
| Publish | Selected server control topic; own client capability and presence topics; selected client/server RPC topic. |

The client's Will payload is the disconnected notification shown under [shutdown](#shutdown-and-session-cleanup).

<span id="service-discovery"></span>

<span id="service-registration"></span>

## Register and discover services

When ready, a server publishes a retained `notifications/server/online` message to its presence topic. Keep discovery metadata small; fetch full tools, resources and prompts through the corresponding MCP list methods after initialization.

```json
{
  "jsonrpc": "2.0",
  "method": "notifications/server/online",
  "params": {
    "server_name": "devices/light",
    "description": "Read and change a light's state.",
    "meta": {}
  }
}
```

Optional `meta.rbac.roles` entries can describe role `name`, `description`, `allowed_methods`, `allowed_tools` and `allowed_resources`. Their presence does not itself authorize or deny operations.

For example, a vehicle service can advertise these roles in `meta`.

```json
{
  "rbac": {
    "roles": [
      {
        "name": "admin",
        "description": "Administrator role with full access",
        "allowed_methods": [
          "notifications/initialized",
          "ping",
          "tools/list",
          "tools/call",
          "resources/list",
          "resources/read",
          "resources/subscribe",
          "resources/unsubscribe"
        ],
        "allowed_tools": "all",
        "allowed_resources": "all"
      },
      {
        "name": "user",
        "description": "User role with limited access",
        "allowed_methods": [
          "notifications/initialized",
          "ping",
          "tools/list",
          "tools/call",
          "resources/list",
          "resources/read"
        ],
        "allowed_tools": [
          "get_vehicle_status",
          "get_vehicle_location"
        ],
        "allowed_resources": [
          "file:///vehicle/telemetry.data"
        ]
      }
    ]
  }
}
```

For example, subscribe to `$mcp-server/presence/+/devices/light` to discover lights and limit RPC permissions to `$mcp-rpc/{C}/{S}/devices/light`.

<span id="service-unregistration"></span>

The Python SDK revision above derives the service name from the topic and omits `server_name` from the payload. A discovery client records each online instance under its service name. On an empty presence payload, it removes that instance. Other instances of the same service can remain available. To unregister, publish an empty **retained** payload to the same presence topic before disconnecting; the server Will covers an unexpected disconnect.

<div style="max-width: 1251px; aspect-ratio: 1251 / 817; margin-inline: auto;">

```mermaid
sequenceDiagram
    participant MCP_Server as MCP Server
    participant MQTT_Broker as MQTT Broker
    participant MCP_Client as MCP Client

    MCP_Server ->> MQTT_Broker: Register Service<br/>Topic: $mcp-server/presence/{server-id}/{server-name}<br/>Retain: True
    Note right of MQTT_Broker: Store Retained Messages

    MCP_Client ->> MQTT_Broker: Subscribe Services<br/>Topic Filter: $mcp-server/presence/+/{server-name-filter}

    MQTT_Broker ->> MCP_Client: Description of Service<br/>Topic: $mcp-server/presence/{server-id}/{server-name}<br/>Payload: "notifications/server/online"
    Note left of MCP_Client: Record the server-id for a server-name.

    MCP_Server ->> MQTT_Broker: Unregister Service<br/>Topic: $mcp-server/presence/{server-id}/{server-name}<br/>Retain: True<br/>Payload: Empty
    Note right of MQTT_Broker: Clean Retained Messages

    MQTT_Broker ->> MCP_Client: Description of Service<br/>Topic: $mcp-server/presence/{server-id}/{server-name}<br/>Payload: Empty
    Note left of MCP_Client: Remove the server-id
```

</div>

<span id="initialization"></span>

## Initialize a session

1. The client selects an instance and subscribes to its RPC and server capability topics. Set No Local on RPC and wait for successful subscription acknowledgment.
2. The client sends `initialize` to the server control topic, with a JSON-RPC request ID, supported protocol version, client capabilities and client implementation information.
3. Before replying, the server subscribes to that client's RPC, capability and presence topics.
4. The server replies on the RPC topic with the same request ID, a protocol version, its capabilities and server information. It must return the requested version if it supports it. Otherwise, it must return another version it supports.
5. If the client does not support the returned version, it should disconnect. Otherwise, it checks the server capabilities and sends `notifications/initialized` on the RPC topic. Use only the negotiated capabilities.

<div style="max-width: 767px; aspect-ratio: 767 / 657; margin-inline: auto;">

```mermaid
sequenceDiagram
  participant MCP_Client as MCP Client
  participant MCP_Server as MCP Server

  Note right of MCP_Client: Subscribe the<br/>server's RPC topic
  MCP_Client ->> MCP_Server: Initialize Request<br/>Topic: $mcp-server/{server-id}/{server-name}
  Note left of MCP_Server: Subscribe the<br/>client's RPC topic
  MCP_Server ->> MCP_Client: Initialize Response<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Client ->> MCP_Server: Initialized<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Client ->> MCP_Server: RPC Req/Resp/Notification<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
  MCP_Server ->> MCP_Client: RPC Req/Resp/Notification<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
```

</div>

For example, peers that support MCP `2025-06-18` can exchange this initial request; use a protocol version both installed peers support:

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "method": "initialize",
  "params": {
    "protocolVersion": "2025-06-18",
    "capabilities": {},
    "clientInfo": {"name": "factory-client", "version": "1.0.0"}
  }
}
```

Example server response:

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "result": {
    "protocolVersion": "2025-06-18",
    "capabilities": {
      "logging": {},
      "prompts": {
        "listChanged": true
      },
      "resources": {
        "subscribe": true,
        "listChanged": true
      },
      "tools": {
        "listChanged": true
      }
    },
    "serverInfo": {
      "name": "ExampleServer",
      "version": "1.0.0"
    }
  }
}
```

The completion notification has no request ID.

```json
{"jsonrpc":"2.0","method":"notifications/initialized"}
```

A successful MQTT publication is not an initialize response. Check the JSON-RPC result and protocol negotiation before calling tools. Follow [MCP lifecycle rules](https://modelcontextprotocol.io/specification/2025-06-18/basic/lifecycle) for version negotiation and allowed initialization-time messages.

<span id="capability-list-changed"></span>

## Capability and resource updates

Server changes use `$mcp-server/capability/{S}/{N}`; client changes use `$mcp-client/capability/{C}`. When you receive `notifications/tools/list_changed`, `notifications/prompts/list_changed`, `notifications/resources/list_changed` or `notifications/roots/list_changed`, refresh the corresponding cached list over RPC.

<div style="max-width: 767px; aspect-ratio: 767 / 667; margin-inline: auto;">

```mermaid

sequenceDiagram
    participant MCP_Client as MCP Client
    participant MCP_Server as MCP Server

    Note right of MCP_Client: Client subscribes the server's<br/>capability change topic
    MCP_Client ->> MCP_Server: Initialize

    Note left of MCP_Server: Server subscribes the client's<br/>capability change topic
    MCP_Server ->> MCP_Client: Initialize Response
    MCP_Client ->> MCP_Server: Initialized

    MCP_Server -->> MCP_Client: Capability List Changed<br/>Topic: $mcp-server/capability/{server-id}/{server-name}

    MCP_Client ->> MCP_Server: List Capability<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}

    MCP_Server -->> MCP_Client: List Capability Response<br/>$mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
```

</div>

<span id="resource-update"></span>

For resource subscriptions, first negotiate support, then use MCP `resources/subscribe` for the required URI. An MQTT subscription to the capability topic only makes notifications reachable; it does not replace the MCP resource-subscription request. `notifications/resources/updated` notifications carry the URI, and the client uses `resources/read` to retrieve its current value. Stop subscriptions with `resources/unsubscribe` when no longer needed.

<div style="max-width: 767px; aspect-ratio: 767 / 869; margin-inline: auto;">

```mermaid

sequenceDiagram
    participant MCP_Client as MCP Client
    participant MCP_Server as MCP Server

    MCP_Client ->> MCP_Server: Initialize
    MCP_Server ->> MCP_Client: Initialize Response
    Note right of MCP_Client: Client subscribes the server's<br/>resource update topic
    MCP_Client ->> MCP_Server: Initialized

    MCP_Client ->> MCP_Server: List Resources<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}

    MCP_Server -->> MCP_Client: List Resources Response<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URIs: [{resource-uri}, {resource-uri}, ...]

    MCP_Client ->> MCP_Server: resources/subscribe ({resource-uri})
    MCP_Server -->> MCP_Client: Resource Updated<br/>Topic: $mcp-server/capability/{server-id}/{server-name}<br/>URI: {resource-uri}

    MCP_Client ->> MCP_Server: Read Resource<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: {resource-uri}

    MCP_Server -->> MCP_Client: Read Resource Response<br/>Topic: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: {resource-uri}
```

</div>

<span id="shutdown"></span>

<span id="server-disconnect"></span>

<span id="client-disconnect"></span>

## Shutdown and session cleanup

```json
{"jsonrpc":"2.0","method":"notifications/disconnected"}
```

| Event | Required cleanup |
| --- | --- |
| Server connection closes | Clear its retained presence before graceful disconnect; configure an empty retained Will for failure. Clients discard that instance and its sessions. |
| Server ends only one MCP relationship | Send disconnected on its RPC topic; unsubscribe from that client's capability, presence and RPC topics. |
| Client connection closes | Publish disconnected to its client-presence topic before graceful disconnect; configure the same notification as its Will for failure. Servers remove that client's subscriptions/session. |
| Client ends only one MCP relationship | Send disconnected on that relationship's RPC topic, then unsubscribe from its server capability and RPC topics. |

After a server disappears, a client removes the instance from its cache and unsubscribes from that relationship's capability and RPC topics. Reinitialize with another permitted instance if the application needs to continue. Do not replay a side-effecting tool call blindly after a timeout.

<span id="health-checks"></span>

<span id="timeouts"></span>

## Health checks and timeouts

MQTT keepalive checks the connection. MCP `ping` checks whether the application responds. Set a timeout for every request to avoid holding resources indefinitely.

If the server does not respond to a client’s `ping` before the timeout, the transport profile requires the client to send `notifications/disconnected` to `$mcp-client/presence/{C}` and then disconnect from MQTT. This ends all MCP sessions sharing that connection. After reconnecting, initialize each session you still need.

The table lists the timeouts recommended by the transport profile. Actual timeouts depend on the SDK and application settings.

| Timeout | Requests |
| --- | --- |
| 10 seconds | `ping` |
| 30 seconds | `initialize`, `roots/list`, `resources/list`, `resources/read`, `resources/templates/list`, `resources/subscribe`, `tools/list`, `prompts/list`, `prompts/get`, `logging/setLevel` |
| 60 seconds | `tools/call`, `sampling/createMessage`, `completion/complete` |

Progress notifications have no response timeout because they are notifications; retain an overall task deadline for the underlying request. Use [MCP ping behavior](https://modelcontextprotocol.io/specification/2025-06-18/basic/utilities/ping) and your SDK's timeout settings to decide when to terminate an unresponsive relationship.

<span id="error-handling"></span>

## Diagnose protocol errors

| Symptom | Check |
| --- | --- |
| No service discovered | Presence topic, retained flag, service-name filter, MQTT permissions and server readiness. |
| Initialize timeout | Subscriptions acknowledged before sending; control/RPC topics agree; required sender properties present; JSON-RPC ID preserved. |
| Own publications return as requests | No Local on the RPC subscription. |
| Unsupported protocol or capability | Check that the client supports the returned version and that the peers negotiated the required capability. |
| Stale service after shutdown | Empty presence publication/Will was retained, and it used the exact registration topic. |
| Tool timeout after device action | Check application state or an idempotency record before retrying. Transport delivery is not proof of exactly-once execution. |

For example, a client might receive this error for an unsupported protocol version:

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "error": {
    "code": -32602,
    "message": "Unsupported protocol version",
    "data": {
      "supported": ["2025-03-26"],
      "requested": "1.0.0"
    }
  }
}
```

Record the MQTT client and server IDs, service name, RPC topic, negotiated protocol version, request ID and timestamps when investigating. Redact credentials and sensitive tool arguments.
