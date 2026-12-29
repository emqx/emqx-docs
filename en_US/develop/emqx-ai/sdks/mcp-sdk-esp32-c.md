---
title: ESP32 C SDK
---

<span id="esp32-c-sdk"></span>

# Expose an MCP Tool on ESP32

Add a `get_temperature` MCP tool to an ESP-IDF application, then call it from a Python client through your MQTT broker. This SDK supports only the server role. Your application sets up networking and implements device operations.

This example uses [`mqtt-ai/esp-mcp-over-mqtt`](https://github.com/mqtt-ai/esp-mcp-over-mqtt/tree/67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca) at commit `67a3a05`. Integrate the example into an existing ESP-IDF application configured for your board.

<span id="use-mcp-server-in-an-esp-idf-project"></span>

## Prerequisites

Use an ESP32 board and a working ESP-IDF project with Wi-Fi or Ethernet connectivity. The SDK uses ESP-IDF's MQTT 5 APIs and the `mqtt` and `json` components; enable MQTT 5 support in your project's MQTT configuration.

## Prepare the ESP-IDF Project

From your ESP-IDF project root:

```bash
mkdir -p components
git clone https://github.com/mqtt-ai/esp-mcp-over-mqtt.git components/mcp-over-mqtt
git -C components/mcp-over-mqtt checkout 67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca
```

Use a broker URI that the board can reach, such as `mqtt://192.0.2.10:1883`. Replace the example IP address with your broker address. `localhost` on an ESP32 does not refer to your laptop. Keep credentials in your project's provisioning or secret configuration.

This revision sets the MQTT Session Expiry Interval to 10 seconds. The [transport profile](../mcp-over-mqtt/specification.md#mqtt-connection-requirements) specifies 0. Check session cleanup when testing reconnects.

The initialization API's final `cert` argument is wired to an ESP-IDF client certificate field in this revision. It is not a server CA-verification setting and does not by itself configure mutual TLS. For production TLS, configure the MQTT client's trust and client-key settings explicitly in your integration and verify them against your broker's [TLS requirements](../../tls/index.md).

<span id="create-an-mcp-server"></span>

## Add the Tool and Startup Function

Save this as `main/mcp_server_example.c`:

```c
#include <stddef.h>
#include "mcp_server_example.h"

static const char *get_temperature(int count, property_t *args) {
    (void)count; (void)args;
    return "{\"temperature\":25.5}";
}
static mcp_tool_t tools[] = {{
    .name = "get_temperature",
    .description = "Return a fixed sample temperature",
    .property_count = 0, .properties = NULL, .call = get_temperature
}};

/* Call once after your ESP-IDF application's network is ready. */
mcp_server_t *start_sensor_server(const char *broker_uri,
                                  const char *username,
                                  const char *password) {
    mcp_server_t *server = mcp_server_init(
        "docs/esp32-sensor", "ESP32 documentation sensor", broker_uri,
        "docs-esp32-server", username, password, NULL);
    if (!server) return NULL;
    if (mcp_server_register_tool(server, 1, tools) != 0 ||
        mcp_server_run(server) != 0) {
        mcp_server_close(server);
        return NULL;
    }
    return server;
}
```

Add the file to the `SRCS` of your existing `main/CMakeLists.txt`, and add `mcp-over-mqtt` to its component dependencies. Preserve your existing source files and dependencies.

Declare the function in `main/mcp_server_example.h`.

```c
#pragma once
#include "mcp_server.h"

mcp_server_t *start_sensor_server(const char *broker_uri,
                                  const char *username,
                                  const char *password);
```

In your application, call `start_sensor_server()` once after the network is ready. Pass the broker URI and credentials from your project configuration. For example, add the following code to your application source file and call `on_network_ready()` from your existing network setup code.

```c
#include <stddef.h>
#include "mcp_server_example.h"

static mcp_server_t *sensor_server;

int on_network_ready(const char *uri, const char *username, const char *password) {
    if (!sensor_server) {
        sensor_server = start_sensor_server(uri, username, password);
    }
    return sensor_server ? 0 : -1;
}
```

A return value of `-1` indicates startup failure. Keep the existing instance across reconnects. Before shutdown or reinitialization, call `mcp_server_close(sensor_server)` if the pointer is non-null, then set it to `NULL`.

The tool returns fixed test data. After the transport test succeeds, replace the callback body with a real sensor read, preserve the result's lifetime after return, and handle invalid or unavailable readings explicitly.

## Build, Flash, and Verify

Use your project's existing target, serial-port, and network configuration. From its root, with the ESP-IDF environment active:

```bash
idf.py build
idf.py -p /dev/your-serial-port flash monitor
```

Replace the serial-port placeholder with your board's actual port. Confirm that the board joins the network and connects to the intended broker with client ID `docs-esp32-server`.

On the host, prepare the [Python environment and `probe.py`](./mcp-sdk-python.md#call-a-tool-on-another-sdk-server). Use the same broker, then run:

```bash
MCP_SERVER_NAME=docs/esp32-sensor MCP_TOOL=get_temperature MCP_ARGUMENTS='{}' python probe.py
```

Success is a tool reply containing `{"temperature":25.5}` with no MCP error. Network connectivity alone is not enough. Use a distinct client ID for every board.

## Diagnose and Extend

| Symptom | Check |
|---|---|
| ESP-IDF build cannot find MQTT 5 symbols | ESP-IDF/component compatibility and MQTT 5 configuration |
| Board cannot reach the broker | Wi-Fi/Ethernet readiness, reachable broker address, port, and firewall |
| Connected but the tool is not discovered | Exact server name, MQTT 5, and MCP discovery/RPC topic permissions |
| Actual sensor output is invalid | Callback implementation, encoding, result buffer lifetime, and input validation |

The [ESP32 tutorial project](https://github.com/mqtt-ai/esp32-mcp-mqtt-tutorial/tree/ec121cd0ae2592b4b5a3fb7e7e6d8b1316dba13f/samples/blog_3) provides a fuller application to study alongside your board's network and hardware setup. Its bundled component may differ from the standalone SDK revision pinned above; keep one deliberate dependency choice.
