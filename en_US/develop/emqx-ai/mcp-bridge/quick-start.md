---
title: Access IoT Devices Using the EMQX MCP Bridge
---

<span id="access-iot-devices-using-the-emqx-mcp-bridge"></span>

# Control a Simulated Light through MCP Bridge

Expose two Python light simulators as MCP tools, route a call to one device, and read both devices' state to verify the result. An HTTP MCP client can perform the deterministic test without an LLM account; a conversational client is an optional final step.

::: warning EMQX 6.3.4 Compatibility
MCP Bridge 1.0.15 installs on EMQX Enterprise 6.3.4 but fails to start. Its tool registry calls `emqx_retainer_dispatcher:dispatch/2`, which this broker version no longer exports. Use the [Python SDK](../sdks/mcp-sdk-python.md) to connect directly over MQTT. To use HTTP, first verify that the plugin starts on your broker. The settings and tool names below describe 1.0.15 on a compatible broker.
:::

<span id="before-you-begin"></span>

## Prerequisites

- Use an isolated EMQX installation with an explicitly supported plugin package and permission to install and start it. The package metadata (`~> 5.7`) does not establish compatibility with 6.3.4.
- Use Python 3.10 or later, Git, and `uv` on the client computer. The device examples use the MQTT fork, not the unmodified upstream MCP package.
- Run the example client processes and broker on the same machine, or replace the broker address appropriately. Container `localhost` refers to that container.
- Keep this unauthenticated demo bound to loopback. For remote access, configure HTTPS and the [Bridge authentication and authorization boundary](./overview.md#http-endpoints-and-authentication) before connecting a hosted client.
- Allow each simulator to publish retained messages to its presence topic, subscribe to its control topic and the MCP client’s presence and capability topics, and publish and subscribe to the corresponding RPC topic. See [Server subscriptions and publications](../mcp-over-mqtt/specification.md#server-subscriptions-and-publications). If MQTT authentication is enabled, supply credentials through environment variables.

<span id="install-and-configure-the-mcp-bridge-plugin"></span>

## Install and Configure the Plugin

On a compatible broker, download `mcp_bridge-1.0.15.tar.gz` from the [1.0.15 release](https://github.com/emqx/emqx_mcp_bridge/releases/tag/1.0.15). Verify its SHA-256 checksum (`362a36024351ffa1c424a97d514dd369cd92c31b8282cae8350df80019482235`). Follow the [plugin installation procedure](../../../guides/extensions/plugin-management.md) for your broker version, including any required installation grants.

In the EMQX Dashboard, go to **Management** -> **Plugins** and select MCP Bridge. By default, the plugin listens on all interfaces (`0.0.0.0`) with authentication disabled. Apply the local test settings below before the first start. If your version requires the plugin to be running before you can configure it, restrict port `9909` to local connections at the network level before starting it.

| Setting | Value |
| --- | --- |
| **Listening Address** | `http://127.0.0.1:9909/mcp` |
| **SSE Path** | `/sse` |
| **Method to Get Target MQTT Client ID** | **Tool Parameters** (`tool_params`) |
| **Method to Get Tool Types** | **HTTP Headers** (`http_headers`) |
| **Enable Authentication** | Disabled only for this loopback experiment. |

This screenshot illustrates an earlier version. Use the settings in the table for this local test.

<img src="./assets/mcp-bridge-config.png" width="2872" height="1662" alt="MCP Bridge settings" style="max-width: 100%; height: auto;" />

Save the settings and start the plugin if needed. Confirm that it is running before starting the simulators. The plugin exposes `/mcp` for Streamable HTTP and `/sse` for legacy SSE on the same listener. Address and certificate changes can interrupt HTTP sessions; reconnect the HTTP client afterward.

If the broker is in Docker, a loopback listener inside the container is not reachable through a normal published port. Use an appropriate container bind address and publish the port only on the host's loopback interface, following your deployment's network configuration.

<span id="simulate-devices-using-the-mcp-over-mqtt-sdk"></span>

## Create the Light Simulator

Run these commands on the client computer in a new project directory:

```bash
uv init smart-light
cd smart-light
uv add 'mcp[cli] @ git+https://github.com/emqx/mcp-python-sdk@9088cc3a33b080e0afc7159a1728f921e0d68523'
uv add 'anyio==4.9.0'
```

Keep the resulting lockfile. This example pins AnyIO for reproducibility. See the [Python SDK guide](../sdks/mcp-sdk-python.md) for the client and server APIs.

Save this as `smart_light.py` in the project directory:

```python
import os
from mcp.server.fastmcp import FastMCP

device_id = os.environ["MQTT_CLIENT_ID"]
state = {"on": False, "brightness": 0}
options = {
    "host": os.getenv("MQTT_HOST", "127.0.0.1"),
    "port": int(os.getenv("MQTT_PORT", "1883")),
}
if os.getenv("MQTT_USERNAME"):
    options["username"] = os.environ["MQTT_USERNAME"]
    options["password"] = os.environ["MQTT_PASSWORD"]

mcp = FastMCP(
    "devices/light",
    mqtt_client_id=device_id,
    server_version="1.0.0",
    mqtt_server_description="Read or change a simulated light.",
    mqtt_options=options,
)

@mcp.tool()
def get_state() -> dict:
    """Return this light's device ID, power and brightness."""
    return {"device_id": device_id, **state}

@mcp.tool()
def turn_on() -> dict:
    """Turn this light on and return its state."""
    state["on"] = True
    return get_state()

@mcp.tool()
def turn_off() -> dict:
    """Turn this light off and return its state."""
    state["on"] = False
    return get_state()

@mcp.tool()
def change_brightness(level: int) -> dict:
    """Set brightness from 0 to 100 and return this light's state."""
    if not 0 <= level <= 100:
        raise ValueError("level must be between 0 and 100")
    state["brightness"] = level
    return get_state()

if __name__ == "__main__":
    mcp.run(transport="mqtt")
```

This program changes in-memory simulator state; it does not control physical hardware. A process restart resets the state.

## Start Two Devices

Open two terminals in the project directory. Run one command in each:

```bash
MQTT_CLIENT_ID=abc123 uv run python smart_light.py
```

```bash
MQTT_CLIENT_ID=abc456 uv run python smart_light.py
```

Both devices advertise `devices/light`, so they must expose the same tool schema. Their MQTT Client IDs distinguish the target devices. Confirm both MQTT connections are present in EMQX; this is an intermediate check, not yet a successful tool call.

## Verify a Tool Call and Its Target

In an HTTP MCP client, create a **Streamable HTTP** connection to `http://127.0.0.1:9909/mcp` and add the header `Tool-Types: devices/light`. Complete MCP initialization and list the tools. Use a client's explicit tool-call interface for this check so model behavior does not determine the outcome.

1. Confirm the tool list includes `devices/light|--|1.0.0|--|get_state`, `devices/light|--|1.0.0|--|turn_on`, `devices/light|--|1.0.0|--|turn_off` and `devices/light|--|1.0.0|--|change_brightness`, each with `target-mqtt-client-id` as required by Tool Parameters mode.
2. Call `devices/light|--|1.0.0|--|get_state` with `{"target-mqtt-client-id":"abc123"}`, then with `abc456`. Both new processes should report `on: false` and `brightness: 0`.
3. Call `devices/light|--|1.0.0|--|turn_on` with `{"target-mqtt-client-id":"abc123"}`.
4. Call `devices/light|--|1.0.0|--|change_brightness` with `{"target-mqtt-client-id":"abc456","level":75}`.
5. Read both states again. `abc123` should be on with brightness 0; `abc456` should be off with brightness 75. Match the returned `device_id` to each target.
6. Call `change_brightness` with `level: 101`; expect a tool error and confirm the device's brightness did not change.

Check both device IDs and states to verify that each command reached the intended device and took effect. Tool discovery, a client connection, or the text of a model answer alone does not.

<span id="test-with-the-cherry-studio-client"></span>

## Try Conversational Control with Cherry Studio

Install [Cherry Studio](https://docs.cherry-ai.com/), configure a model provider that supports tool calling, and store the credential in the client’s secret settings.

Under **MCP** -> **MCP Servers**, add a server. Set **Type** to **Streamable HTTP**, enter `http://127.0.0.1:9909/mcp` in **URL**, and enter `Tool-Types=devices/light` in **Headers**. Save and enable the server.

<img src="./assets/cherry-studio-mcp-config-model-providers.png" width="2534" height="1722" alt="Model provider settings" style="max-width: 100%; height: auto;" />

The screenshot shows an earlier example with three tools. The simulator in this tutorial provides four, including `get_state` to check the device state.

<img src="./assets/cherry-studio-mcp-config-mcp-bridge.png" width="2534" height="1722" alt="MCP server settings" style="max-width: 100%; height: auto;" />

Create a Device Assistant and set its system prompt to answer only questions about device access and control. Start an MQTT Device Control conversation, enable the MCP server and include this mapping in the conversation prompt:

```text
Living room light: abc123
Bedroom light: abc456
Ask before invoking a tool that changes a device.
After a change, read the device state and report the returned device ID and values.
```

<img src="./assets/cherry-studio-mcp-control-devices.png" width="2534" height="1722" alt="Device assistant settings" style="max-width: 100%; height: auto;" />

Ask “Turn on the living room light” or “Set the bedroom light brightness to 75.” Review the proposed tool name and target ID before approving, then compare the returned state. This mapping helps the assistant select a target; it does not replace authorization enforced outside the prompt.

<img src="./assets/cherry-studio-mcp-control-devices-chat.png" width="2534" height="1722" alt="Example tool call in a conversation" style="max-width: 100%; height: auto;" />

For a hosted MCP client, `127.0.0.1` refers to that client's environment and cannot reach your local plugin. Configure a reachable authenticated HTTPS endpoint with the required access policy before trying that deployment.

## Diagnose Failures

| Symptom | Check |
| --- | --- |
| Plugin fails to start | Package compatibility, EMQX/plugin logs, bind address, and port conflicts. |
| Startup reports undefined `emqx_retainer_dispatcher:dispatch/2` | Use a plugin release verified with your broker. Reinstalling 1.0.15 or changing the simulator cannot restore this missing API. |
| HTTP client cannot connect | Correct Streamable HTTP `/mcp` or legacy `/sse` transport; reachability from the actual client; proxy/TLS requirements. |
| No light tools appear | Devices connected and published presence; correct `Tool-Types` header; matching server name; plugin received registration/tool-list response. |
| Tool call cannot find a target | Exact live MQTT Client ID and required target argument; no duplicate Client ID takeover. |
| Tool schema changes unexpectedly | Devices with the same tool type must use compatible definitions; latest registration supplies the shared type's list. |
| Model claims success without state change | Inspect the actual MCP call and response, then run `get_state` directly. |

## Clean Up

Stop both simulator processes with Ctrl+C and remove the MCP server from the test client. Confirm the device connections disappear; remove stale retained presence for only these test devices if necessary. Stop or uninstall the test plugin through the [plugin management workflow](../../../guides/extensions/plugin-management.md) if it is no longer needed. Revoke temporary credentials and remove only the test project's files.

For production design, review [tool routing and HTTP access boundaries](./overview.md).
