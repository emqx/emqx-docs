---
title: MCP Bridge Plugin
---

<span id="mcp-bridge-plugin"></span>

# Understand the MCP Bridge Plugin

MCP Bridge lets an HTTP MCP client invoke tools on MQTT-connected devices. The plugin runs inside EMQX and exposes Streamable HTTP and legacy SSE endpoints. It can also expose custom Erlang tools that call ordinary MQTT devices or external services.

::: warning EMQX 6.3.4 Compatibility
MCP Bridge 1.0.15 installs on EMQX Enterprise 6.3.4 but fails to start. Its tool registry calls `emqx_retainer_dispatcher:dispatch/2`, which this broker version no longer exports. Use the [Python SDK](../sdks/mcp-sdk-python.md) to connect directly over MQTT. To use HTTP, first verify that the plugin starts on your broker. The settings and tool names below describe 1.0.15 on a compatible broker.
:::

The [MCP Bridge plugin](https://github.com/emqx/emqx_mcp_bridge/releases/tag/1.0.15) is released separately from EMQX.

<span id="how-mcp-bridge-plugin-works"></span>

## Request Path

<div style="max-width: 738px; aspect-ratio: 738 / 303; margin-inline: auto;">

```mermaid
graph LR
    subgraph "EMQX"
        MB[MCP Bridge Plugin]
    end
    subgraph "AI Agents"
        M1[LLM / MCP Client]
        M1 --> |MCP-HTTP| MB
    end
    subgraph "Devices"
        D1[Device 1]
        D2[Device 2]
        D3[Device 3]
        MB --> |MQTT| D1
        MB --> |MQTT| D2
        MB --> |MQTT| D3
    end
```

</div>

For example, a home assistant can control several lights through one HTTP connection. The Bridge accepts an HTTP MCP session, lists the selected tools and routes each call to the target MQTT server or custom implementation. The bridge is a trusted application component running inside the broker; its HTTP access policy needs separate attention from normal MQTT client permissions.

<span id="access-devices-using-mcp-over-mqtt"></span>

## Discover and Combine Device Tools

A device uses an [MCP over MQTT SDK](../mcp-over-mqtt/overview.md#choose-an-implementation-path) and publishes its server presence. The Bridge reacts to the online notification, initializes with the server and requests `tools/list`.

The MCP server name (`server-name`) becomes the tool type. In 1.0.15, the exposed name has the form `ToolType|--|ServerVersion|--|ToolName`. For example, version `1.0.0` of a server named `devices/light` exposes `turn_on` as `devices/light|--|1.0.0|--|turn_on`. Use the exact name returned by `tools/list`; check that the chosen HTTP MCP client and model provider accept this naming format.

For devices sharing a tool type, keep tool definitions compatible: the 1.0.15 registry stores the most recently reported tool list for that type. It does not keep a separate schema per device. Do not mix incompatible firmware/tool signatures under one shared type.

## Select a Device

| `get_target_clientid_from` | Intended Routing Input |
| --- | --- |
| `tool_params` | Bridge adds the required `target-mqtt-client-id` tool argument. Useful when one HTTP client chooses among devices. |
| `http_headers` | Read `target-mqtt-client-id` from the HTTP request header for a client associated with one device. |
| `jwt_claims` | Read the same claim from the JWT claims exposed to the request. |

In 1.0.15, an explicitly supplied `target-mqtt-client-id` tool argument is checked before the configured header/claim fallback. Therefore, selecting header or JWT mode does not by itself prove that a caller cannot target another device. Enforce permitted device identities at a trusted gateway or tool implementation and test a denied-device call.

<div style="max-width: 949px; aspect-ratio: 949 / 303; margin-inline: auto;">

```mermaid
graph LR
    subgraph "EMQX"
        MB[MCP Bridge Plugin]
    end
    subgraph "AI Agents"
        M1[LLM / MCP Client]
        M1 --> |MCP tools/call<br>target-mqtt-client-id: aec1| MB
    end
    subgraph "Devices"
        D1[Light: aec1]
        D2[Light: ec82]
        D3[Fan: 3cfa]
        MB --> |MCP over MQTT| D1
        MB -.-> |MCP over MQTT| D2
        MB -.-> |MCP over MQTT| D3
    end
```

</div>

## Select Tool Types

Set `get_tool_types_from` to `http_headers` or `jwt_claims`:

| Input | Format |
| --- | --- |
| `Tool-Types` HTTP header | Comma-separated names, for example `devices/light,devices/fan`. |
| `tool-types` JWT claim | Array of strings, for example `["devices/light"]`. |

Without a filter, the Bridge can return all available tool types. The filter controls the returned list; it is not a complete authorization rule for arbitrary tool calls. Restrict both listed tools and calls at your trusted application boundary.

## HTTP Endpoints and Authentication

| Setting | 1.0.15 Behavior |
| --- | --- |
| `listening_address` | Scheme, bind address, port, and Streamable HTTP path; packaged example is `http://0.0.0.0:9909/mcp`. |
| `sse_path` | Separate legacy SSE path on the same listener; default `/sse`. |
| `certfile`, `keyfile` | Server certificate and private key for an HTTPS listener. |
| `enable_auth` | Defaults to `false`. When enabled, requires a Bearer JWT whose signature verifies with `jwt_secret`. |
| `jwt_secret` | Shared secret used by the plugin's signature verification. Supply a strong secret through your approved configuration process. |

Changing the path of `listening_address` to `/sse` is not the documented way to disable Streamable HTTP in this release. Configure distinct endpoint paths and restrict external access as needed. The plugin applies configuration changes and restarts its HTTP listener for address/path/certificate changes; plan for interruption of active HTTP sessions.

For 1.0.15, enforce expiration, issuer, and audience checks separately from signature verification. Never trust unverified claims when authentication is disabled. Use a trusted authentication gateway that enforces token lifetime, issuer, audience, and allowed operations, together with TLS and the required device/tool authorization policy.

For a local experiment, bind to loopback. Before exposing the endpoint remotely, require authenticated HTTPS, keep credentials on the trusted server side and verify that an unauthenticated request and a forbidden device call are rejected. A prompt telling an AI assistant which devices it owns is not an access-control rule.

<span id="access-devices-using-standard-mqtt"></span>

## Expose Tools for Ordinary MQTT Devices

Devices do not need to implement MCP if you implement the tool in the plugin. A custom tool can publish MQTT commands, read device data, call an HTTP service, or query a database according to your application's requirements.

Create an Erlang module whose name starts with `mcp_bridge_tools_`, declare `-mcp_tool_type` and `-mcp_tool_vsn` attributes and one or more `-mcp_tool` attributes, implement the callbacks, and configure the module in `tool_modules`. See the versioned [custom-tool example](https://github.com/emqx/emqx_mcp_bridge/tree/1.0.15#create-custom-mcp-tools) and the [plugin development workflow](../../../guides/extensions/plugin-development.md).

<div style="max-width: 959px; aspect-ratio: 959 / 500; margin-inline: auto;">

```mermaid
graph LR
    subgraph "AI Agents"
        M1[LLM / MCP Client]
    end
    subgraph "Devices"
        D1[Device 1]
        D2[Device 2]
        D3[Device 3]
    end
    subgraph EMQX["EMQX"]
        direction BT
        MB[MCP Bridge Plugin]
        CM[User-Provided Module<br>Tools: tool1,tool2,...]
        MB --> |MQTT| D1
        MB -.-> |MQTT| D2
        MB -.-> |MQTT| D3
        M1 --> |MCP tools/call<br>userid=ee| MB
    end
    subgraph TSDB["Time Series Database"]
        R1[Records:<br>t1,device1,status1<br>t2,device2,status2<br>...]
    end
    subgraph "User-Defined Service"
        UDS[HTTP API]
    end
    CM --> |query| TSDB
    TSDB --> |result| CM
    CM --> |Get the device of<br>userid=ee| UDS
    UDS --> |Device 1| CM
```

</div>

Custom tools run with application privileges inside EMQX. Validate arguments, enforce caller permissions, bound external calls, and distinguish command dispatch from confirmed device state. Tool registration alone does not provide those policies.

Continue with [Control a simulated light through MCP Bridge](./quick-start.md).
