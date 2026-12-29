---
title: Kotlin SDK
---

<span id="kotlin-sdk"></span>

# Run an MCP Server in Kotlin

Run the Kotlin example's calculator and light-control tools over MQTT, then call them from a Python client. The light tool simulates a response without controlling a physical lamp.

This example uses [Kotlin MCP server demo](https://github.com/terry-xiaoyu/kotlin-mcp-server-demo/tree/48306588b5978b38272f5e3861afd85cfa694d63) at commit `4830658`. It depends on the MQTT-enabled fork `com.github.terry-xiaoyu.kotlin-sdk:kotlin-sdk-jvm:0.8.1.3`. Use this [Kotlin SDK fork](https://github.com/terry-xiaoyu/kotlin-sdk) for MQTT support.

<span id="environment-setup"></span>

<span id="install-the-kotlin-toolchain"></span>

<span id="install-and-run-emqx"></span>

<span id="prepare-the-environment"></span>

## Prerequisites

Use the Gradle wrapper included in the project. It uses Gradle 9.2.0, Kotlin plugin 2.2.21 and a JDK 17 compilation toolchain. Install JDK 17 (for example, with [SDKMAN!](https://sdkman.io/)) or run the wrapper with a compatible JDK and let the resolver download the compilation toolchain. You do not need a separate Gradle or Kotlin installation. Allow access to the configured repositories, including JitPack.

Follow the [Quick Start](../../../get-started/quick-start.md) to run EMQX locally with an MQTT 5 listener at `localhost:1883`. The pinned example hardcodes this address and `tls = null` in `runMcpServerUsingMqttBroker()`; command-line arguments change the MQTT client ID and server name, not the broker address. For a different address, credentials, or TLS, update the `MQTTClient` construction in `src/main/kotlin/io/modelcontextprotocol/sample/server/server.kt` to match your environment before running it.

<span id="download-and-run-the-mcp-server-example"></span>

## Download and Run the Server

On the Kotlin host:

```bash
git clone https://github.com/terry-xiaoyu/kotlin-mcp-server-demo.git
cd kotlin-mcp-server-demo
git checkout 48306588b5978b38272f5e3861afd85cfa694d63
./gradlew run --args="--mqtt docs-kotlin-server demo/kotlin-mcp-server"
```

The command uses the following arguments.

| Argument | Meaning |
|---|---|
| `--mqtt` | Select the MQTT server transport. |
| `docs-kotlin-server` | MQTT client ID; keep it unique. |
| `demo/kotlin-mcp-server` | MCP discovery name used by the client |

The project also contains stdio and SSE examples. Those transports are separate entry points and do not verify the MQTT setup.

## Inspect the Tool Contracts

Tool registration is in the pinned [`server.kt`](https://github.com/terry-xiaoyu/kotlin-mcp-server-demo/blob/48306588b5978b38272f5e3861afd85cfa694d63/src/main/kotlin/io/modelcontextprotocol/sample/server/server.kt).

| Tool | Arguments | Behavior |
|---|---|---|
| `calculator` | Numbers `num1` and `num2` and a single-character string `op` (`+`, `-`, `*`, or `/`) | Returns the result as text. The handler reads only the first character of `op`. It reports an error for invalid operands, a missing or empty `op`, an unsupported first character, or division by zero. |
| `set_light_brightness` | `value`, described as a number 0–100 or `last_value` | This demo returns `Light brightness set to: ...%`; it does not validate the full range, restore a previous value or control a physical light |

Before connecting a real actuator, implement input validation, state handling, and caller authorization in its handler. A schema description alone does not perform those checks.

<span id="test-with-an-mcp-client"></span>

## Call the Tools from Python

Set up the [Python environment and reusable `probe.py`](./mcp-sdk-python.md#call-a-tool-on-another-sdk-server). Leave the Kotlin server running. In another terminal, activate the Python environment and point the client at the same broker.

In the Python project directory:

```bash
MCP_SERVER_NAME=demo/kotlin-mcp-server MCP_TOOL=calculator MCP_ARGUMENTS='{"num1":1,"num2":2,"op":"+"}' python probe.py
```

Confirm the MCP text content is `The result is: 3.0` and the result is not an error. Then exercise the light demonstration:

```bash
MCP_SERVER_NAME=demo/kotlin-mcp-server MCP_TOOL=set_light_brightness MCP_ARGUMENTS='{"value":50}' python probe.py
```

Expect `Light brightness set to: 50%`. This verifies an RPC response, not a physical light's brightness. The client checks actual initialization and tools before invoking them.

## Troubleshoot and Stop

| Symptom | Check |
|---|---|
| Gradle cannot resolve the SDK | Pinned dependency coordinate, JitPack reachability, and local repository overrides |
| Java/toolchain error | Wrapper version, installed launcher JDK, and configured JDK 17 toolchain |
| Server starts but Python cannot discover it | Hardcoded broker address, effective listener port, server name, and MQTT discovery/RPC permissions |
| Tool response differs | Actual registered handler and input types; check errors rather than assuming an accepted connection means success. |

Stop the Gradle process with Ctrl+C after testing. Keep credentials out of committed source when adapting the MQTT connection for deployment.
