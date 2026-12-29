---
title: C SDK with Paho MQTT
---

<span id="c-sdk-with-paho-mqtt"></span>

# Build an MCP Server with Paho C

Expose a sample `get_temperature` tool from a C process, then call it with the Python MCP client. This SDK implements the server side; use a separate client for discovery and tool calls.

This example uses [`mqtt-ai/paho-mcp-over-mqtt`](https://github.com/mqtt-ai/paho-mcp-over-mqtt/tree/2c71eeef716d60c52b8d46dd2d8e5355b3be83aa) at commit `2c71eee`.

<span id="prepare-a-local-test"></span>

## Prerequisites

This example uses POSIX `unistd.h` and `sleep()`. You need a C99 compiler, CMake 3.13 or later, Eclipse Paho MQTT C with the asynchronous MQTT 5 API, cJSON, and your own MQTT 5 broker. Make the dependencies discoverable to CMake; the [SDK build instructions](https://github.com/mqtt-ai/paho-mcp-over-mqtt/blob/2c71eeef716d60c52b8d46dd2d8e5355b3be83aa/README.md#installation-and-dependencies) identify the upstream dependency projects.

::: warning Use Only an Isolated Local Test Listener
This SDK links `paho-mqtt3a`. Although the initialization function accepts a username, password, and certificate, this revision does not apply them to the Paho connection options. Passing them does not enable authentication or TLS. For secure connections, use an implementation that configures and verifies those settings. See [MQTT over TLS](../../tls/index.md) for broker configuration.
:::

<span id="create-an-mcp-server"></span>

## Create the Server

In a new project directory, fetch the exact SDK revision:

```bash
git clone https://github.com/mqtt-ai/paho-mcp-over-mqtt.git
git -C paho-mcp-over-mqtt checkout 2c71eeef716d60c52b8d46dd2d8e5355b3be83aa
```

Save this complete program as `demo_mcp_server.c` beside the SDK directory. If your broker uses a different port, update `tcp://127.0.0.1:1883` before building.

```c
#include <signal.h>
#include <stdio.h>
#include <unistd.h>
#include "mcp_server.h"

static volatile sig_atomic_t running = 1;
static void stop(int signal_number) { (void)signal_number; running = 0; }
static const char *get_temperature(int count, property_t *args) {
    (void)count; (void)args;
    return "{\"temperature\":25.5}";
}
static mcp_tool_t tools[] = {{
    .name = "get_temperature",
    .description = "Return a fixed sample temperature",
    .property_count = 0, .properties = NULL, .call = get_temperature
}};
int main(void) {
    signal(SIGINT, stop);
    signal(SIGTERM, stop);
    mcp_server_t *server = mcp_server_init(
        "docs/paho-sensor", "Documentation sensor",
        "tcp://127.0.0.1:1883", "docs-paho-server", NULL, NULL, NULL);
    if (!server) return 1;
    if (mcp_server_register_tool(server, 1, tools) != 0 ||
        mcp_server_run(server) != 0) {
        mcp_server_close(server);
        return 1;
    }
    while (running) sleep(1);
    mcp_server_close(server);
    return 0;
}
```

The callback returns the fixed test value `25.5`. Replace it with your sensor implementation after validating transport and tool invocation. The static reply remains valid after the callback returns. The process stays alive after `mcp_server_run()` starts the MQTT client.

<span id="build-and-compile-the-mcp-server-with-cmake"></span>

## Build and Run

Save this project `CMakeLists.txt` beside `demo_mcp_server.c`:

```cmake
cmake_minimum_required(VERSION 3.13)
project(docs_mcp_server C)
set(CMAKE_C_STANDARD 99)
add_subdirectory(paho-mcp-over-mqtt)
add_executable(demo_mcp_server demo_mcp_server.c)
target_include_directories(demo_mcp_server PRIVATE paho-mcp-over-mqtt/include)
target_link_libraries(demo_mcp_server PRIVATE mcp-over-mqtt)
```

From that project directory:

```bash
cmake -S . -B build
cmake --build build --target demo_mcp_server
./build/demo_mcp_server
```

After the server connects, verify the tool call from a client.

<span id="create-and-run-an-mcp-client-with-python-sdk"></span>

## Verify from a Python Client

Prepare the pinned [Python environment and `probe.py`](./mcp-sdk-python.md#call-a-tool-on-another-sdk-server). In another terminal, open the Python project, activate its environment and point the client at the same broker. Run the following command.

```bash
MCP_SERVER_NAME=docs/paho-sensor MCP_TOOL=get_temperature MCP_ARGUMENTS='{}' python probe.py
```

The response must contain text representing `{"temperature":25.5}` and must not report `isError: true`. If it times out, check the broker address, unique `docs-paho-server` client ID and the discovery/RPC topic permissions. If CMake fails, inspect which Paho and cJSON packages it resolved before changing SDK source.

Stop the C server with Ctrl+C; it closes the MCP server. The sample's fixed result verifies the RPC path, not a sensor or a secure production connection.
