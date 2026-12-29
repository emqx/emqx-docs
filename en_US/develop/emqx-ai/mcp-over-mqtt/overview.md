---
title: MCP over MQTT
---

<span id="mcp-over-mqtt"></span>

# Expose Tools with MCP over MQTT

Use the [Model Context Protocol (MCP)](https://modelcontextprotocol.io/docs/getting-started/intro) over MQTT to let AI applications discover and invoke tools on devices or services connected to your broker. Both ends use an MQTT-capable MCP implementation; EMQX routes their messages and applies MQTT authentication and topic authorization.

## Choose an Implementation Path

| Your Application | Start Here |
| --- | --- |
| Build a client and server in Python. | [Python SDK](../sdks/mcp-sdk-python.md) |
| Build a JavaScript or TypeScript application. | [TypeScript SDK](../sdks/mcp-sdk-typescript.md) |
| Expose tools on an ESP32 device. | [ESP32 C SDK](../sdks/mcp-sdk-esp32-c.md) |
| Expose tools from a native C application using Paho. | [Paho C SDK](../sdks/mcp-sdk-paho-c.md) |
| Build an Erlang client or server. | [Erlang SDK](../sdks/mcp-sdk-erlang.md) |
| Run a Kotlin MCP server. | [Kotlin SDK](../sdks/mcp-sdk-kotlin.md) |
| Connect an existing HTTP MCP client to MQTT devices. | [MCP Bridge tutorial](../mcp-bridge/quick-start.md) — check compatibility first. MCP Bridge 1.0.15 cannot start on EMQX 6.3.4. |
| Implement or diagnose the wire protocol. | [Transport reference](./specification.md) |

The SDK and Bridge versions are independent of the EMQX release. Check which SDK release or commit your application uses. Installing the standard MCP package alone does not imply that it includes MQTT transport.

<span id="why-use-mqtt-for-mcp"></span>

## Decide Whether MQTT Fits

MQTT’s low overhead suits edge devices on low-bandwidth networks. Choose this transport when your tools run behind NAT, use existing MQTT connections, or need discovery through retained presence messages. The application host owns its MCP clients; tools and resources remain on the MCP servers.

The transport provides conventions for server discovery, instance selection, RPC topics, capability changes, and disconnect handling. It does not make all MCP features available in every SDK. Check the selected SDK's supported client/server roles and capabilities.

<span id="key-features"></span>

## Plan Service Names and Permissions

Use a service name such as `devices/light` for equivalent server instances. Give every connected instance a unique MQTT Client ID. A client discovers instance IDs and chooses one before initializing a session; [scaling behavior](./architecture.md#scale-server-instances) is an application responsibility.

Configure [authentication](../../authentication/index.md) and [authorization](../../authorization/index.md) for presence, control, RPC, and capability topics. A service name, advertised role, MQTT User Property, or discovery filter describes routing or metadata; it is not proof that a caller may execute a tool. Enforce tool and device permissions at the trusted application boundary as well.

<span id="know-the-completion-boundary"></span>

## Verify the Operation Result

An MQTT connection confirms transport access. Discovery confirms that a presence message exists. After a compatible `initialize` response, send `notifications/initialized` to complete initialization. Confirm the tool's returned result—and device state when applicable—to prove the requested operation completed.

Start with the [Python client/server walkthrough](../sdks/mcp-sdk-python.md), then use the [architecture reference](./architecture.md) for deployment and failure handling.
