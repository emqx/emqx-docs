---
title: Python SDK
---

<span id="python-sdk"></span>

# Build an MCP Client and Server in Python

Expose an `add` tool and a greeting resource over MQTT. Run a client that discovers the server, initializes MCP, calls the tool, and verifies the returned values. No language-model API is required.

This example uses Python 3.12, the [EMQX MCP Python SDK](https://github.com/emqx/mcp-python-sdk/tree/9088cc3a33b080e0afc7159a1728f921e0d68523) at commit `9088cc3`, and AnyIO 4.9.0. The SDK requires Python 3.10 or later. Install the fork specified below for its MQTT extension.

<span id="create-a-demo-project"></span>

<span id="prepare-the-environment"></span>

## Prerequisites

Start [EMQX](../../../get-started/quick-start.md) and make sure both processes can reach the same MQTT 5 listener. The example defaults to `127.0.0.1:1883`, as seen from the machine running Python. For a broker in a container, use its published host port. On a remote machine, `127.0.0.1` refers to that machine.

Install Git, then create and activate a virtual environment on the host running the example.

```bash
mkdir mcp-python-demo
cd mcp-python-demo
python3 -m venv .venv
source .venv/bin/activate
python -m pip install 'mcp[cli] @ git+https://github.com/emqx/mcp-python-sdk@9088cc3a33b080e0afc7159a1728f921e0d68523' 'anyio==4.9.0'
```

If you use [uv](https://docs.astral.sh/uv/), you can create the environment with `uv venv`, activate it, and use `uv pip install` with the same package specifications.

Set `MQTT_HOST` and `MQTT_PORT` if different. Supply `MQTT_USERNAME` and `MQTT_PASSWORD` through your local secret-handling process when the broker requires authentication. The MQTT identities must have the [MCP topic permissions](../mcp-over-mqtt/specification.md#topic-contract) needed for discovery and RPC.

Use a private test listener for this plain-TCP example. For TLS, configure `MqttOptions` with `tls_enabled=True` and a trusted CA in `ca_certs`; verify the server certificate and use the appropriate listener. Do not turn off verification to resolve certificate errors.

<span id="create-a-simple-mcp-server"></span>

## Create the Server

Save this as `server.py` in the project. The server name `docs/calculator` is a discovery name; `docs-python-server` is its MQTT client ID. Change fixed IDs if running another copy.

```python
import os
from mcp.server.fastmcp import FastMCP

mcp = FastMCP(
    "docs/calculator",
    mqtt_client_id="docs-python-server",
    mqtt_server_description="Documentation calculator",
    mqtt_options={
        "host": os.getenv("MQTT_HOST", "127.0.0.1"),
        "port": int(os.getenv("MQTT_PORT", "1883")),
        "username": os.getenv("MQTT_USERNAME"),
        "password": os.getenv("MQTT_PASSWORD"),
    },
)

@mcp.tool()
def add(a: int, b: int) -> int:
    """Add two integers."""
    return a + b

@mcp.resource("greeting://{name}")
def greeting(name: str) -> str:
    """Return a greeting."""
    return f"Hello, {name}!"

if __name__ == "__main__":
    mcp.run(transport="mqtt")
```

The tool's integer annotations define its arguments. The resource template exposes `greeting://Alice` and other names. Advertise only the capabilities your server implements.

<span id="create-a-simple-mcp-client"></span>

## Create the Client

Save this as `client.py`. The client restricts discovery to the intended server, uses the actual initialization response, and checks the result rather than treating connection as success.

```python
import os
import anyio
from datetime import timedelta
from mcp.client.mqtt import MqttTransportClient, MqttOptions

SERVER_NAME = os.getenv("MCP_SERVER_NAME", "docs/calculator")

async def main():
    done = anyio.Event()
    failures = []

    async def connected(client, server_name, result):
        try:
            status, initialized = result
            if status == "error":
                raise RuntimeError(str(initialized))
            if not initialized.capabilities.tools:
                raise RuntimeError("Server did not advertise tools")
            tools = await client.list_tools(server_name)
            if not any(tool.name == "add" for tool in tools.tools):
                raise RuntimeError("The add tool is missing")
            response = await client.call_tool(server_name, "add", {"a": 1, "b": 2})
            texts = [item.text for item in response.content if item.type == "text"]
            if response.isError or texts != ["3"]:
                raise RuntimeError(f"Unexpected tool response: {response}")
            print("add(1, 2) = 3", flush=True)
            if not initialized.capabilities.resources:
                raise RuntimeError("Server did not advertise resources")
            await client.list_resources(server_name)
            await client.list_resource_templates(server_name)
            resource = await client.read_resource(server_name, "greeting://Alice")
            if not resource.contents or getattr(resource.contents[0], "text", None) != "Hello, Alice!":
                raise RuntimeError(f"Unexpected greeting: {resource}")
            print("greeting://Alice = Hello, Alice!", flush=True)
        except Exception as exc:
            failures.append(exc)
        finally:
            done.set()

    async with MqttTransportClient(
        "docs-python-client",
        client_id="docs-python-client",
        server_name_filter=SERVER_NAME,
        auto_connect_to_mcp_server=True,
        on_mcp_connect=connected,
        mqtt_options=MqttOptions(
            host=os.getenv("MQTT_HOST", "127.0.0.1"),
            port=int(os.getenv("MQTT_PORT", "1883")),
            username=os.getenv("MQTT_USERNAME"),
            password=os.getenv("MQTT_PASSWORD"),
        ),
    ) as client:
        status = await client.start(timeout=timedelta(seconds=10))
        if status is not True:
            raise RuntimeError(f"MQTT connection failed: {status}")
        with anyio.fail_after(30):
            await done.wait()
    if failures:
        raise failures[0]

if __name__ == "__main__":
    anyio.run(main)
```

`start()` is asynchronous and must be awaited. With automatic connection enabled, do not also initialize the same server from the discovery callback.

<span id="run-the-demo"></span>

## Run and Verify

In one terminal, with the virtual environment active:

```bash
python server.py
```

In a second terminal in the same project, run `source .venv/bin/activate`, supply the same MQTT connection settings, then run:

```bash
python client.py
```

Success is both output lines followed by a zero exit status:

```text
add(1, 2) = 3
greeting://Alice = Hello, Alice!
```

The client can also start before the server. It waits up to 30 seconds after connecting to the broker. Discovery and initialization must complete before tool calls. To use the client with another server, change `MCP_SERVER_NAME` and adapt the expected tool, arguments, and result checks; the calculator assertions are specific to this server.

## Call a Tool on Another SDK Server

This probe requests MCP `2025-11-25`. To test the [Erlang example](./mcp-sdk-erlang.md#start-both-sides-and-verify), use its Erlang client because the server accepts only `2025-03-26` and `2024-11-05`.

After setting up the same environment, save this reusable client as `probe.py`. Set the server name, tool, and JSON arguments explicitly; inspect the printed MCP content against the expected result in the server guide.

```python
import json
import os
import anyio
from datetime import timedelta
from mcp.client.mqtt import MqttOptions, MqttTransportClient

async def main():
    done = anyio.Event()
    failures = []
    async def connected(client, name, result):
        try:
            status, initialized = result
            if status == "error" or not initialized.capabilities.tools:
                raise RuntimeError(f"Initialization failed: {result}")
            tool_name = os.environ["MCP_TOOL"]
            tools = await client.list_tools(name)
            if not any(tool.name == tool_name for tool in tools.tools):
                raise RuntimeError(f"Tool not found: {tool_name}")
            response = await client.call_tool(
                name, tool_name, json.loads(os.getenv("MCP_ARGUMENTS", "{}"))
            )
            if response.isError:
                raise RuntimeError(str(response))
            print(response.model_dump_json(indent=2), flush=True)
        except Exception as exc:
            failures.append(exc)
        finally:
            done.set()
    async with MqttTransportClient(
        "docs-tool-probe", server_name_filter=os.environ["MCP_SERVER_NAME"],
        auto_connect_to_mcp_server=True, on_mcp_connect=connected,
        mqtt_options=MqttOptions(
            host=os.getenv("MQTT_HOST", "127.0.0.1"),
            port=int(os.getenv("MQTT_PORT", "1883")),
            username=os.getenv("MQTT_USERNAME"), password=os.getenv("MQTT_PASSWORD"),
        ),
    ) as client:
        status = await client.start(timeout=timedelta(seconds=10))
        if status is not True:
            raise RuntimeError(str(status))
        with anyio.fail_after(30):
            await done.wait()
    if failures:
        raise failures[0]

if __name__ == "__main__":
    anyio.run(main)
```

For example, with the calculator server still running:

```bash
MCP_SERVER_NAME=docs/calculator MCP_TOOL=add MCP_ARGUMENTS='{"a":1,"b":2}' python probe.py
```

The returned text content must be `3` and `isError` must be false.

## Troubleshoot and Stop

| Symptom | Check |
|---|---|
| `mcp.client.mqtt` cannot be imported | Install the pinned EMQX fork in the active environment; a later installation of upstream `mcp` can replace it. |
| MQTT connects but discovery times out | Same broker, exact server name, unique client IDs, and permissions for `$mcp-...` topics |
| Coroutine was never awaited | Call `await client.start(...)`. |
| Cancel-scope errors with a newer AnyIO | Recreate the example environment using its pinned AnyIO version |
| Missing tools or wrong output | Inspect the negotiated capabilities and tools list; check the actual server implementation. |

The client closes its transport on exit. Stop the server with Ctrl+C. Keep real tools scoped to their authenticated caller; automatic discovery alone does not grant authorization.
