---
title: C SDK with Paho MQTT
---

<span id="c-sdk-with-paho-mqtt"></span>

# 使用 Paho C 开发 MCP 服务器

本示例在 C 程序中提供 `get_temperature` 工具，再使用 Python 客户端发现服务器并调用工具。该 SDK 仅支持服务器端。

示例使用 [`mqtt-ai/paho-mcp-over-mqtt`](https://github.com/mqtt-ai/paho-mcp-over-mqtt/tree/2c71eeef716d60c52b8d46dd2d8e5355b3be83aa)（提交 `2c71eee`）。

<span id="准备本地测试环境"></span>

## 前提条件

示例使用 POSIX 的 `unistd.h` 和 `sleep()`。请准备支持 C99 的编译器、CMake 3.13 或更高版本、支持异步 MQTT 5 API 的 Eclipse Paho MQTT C、cJSON 和支持 MQTT 5 的 EMQX。确保 CMake 能找到依赖库，安装方法请参见 [SDK 构建说明](https://github.com/mqtt-ai/paho-mcp-over-mqtt/blob/2c71eeef716d60c52b8d46dd2d8e5355b3be83aa/README.md#installation-and-dependencies)。

::: warning 仅限隔离的本地测试环境
该版本链接 `paho-mqtt3a`。虽然初始化函数接受用户名、密码和证书参数，但 SDK 未将这些参数应用到 Paho 连接配置中，无法通过传入这些参数启用认证或 TLS。部署到需要安全连接的环境时，请使用能够配置和验证这些选项的实现。EMQX 端配置请参见 [MQTT over TLS](../../tls/index.md)。
:::

<span id="创建-mcp-服务器"></span>

## 创建服务器

在新建的项目目录中下载指定版本的 SDK。

```bash
git clone https://github.com/mqtt-ai/paho-mcp-over-mqtt.git
git -C paho-mcp-over-mqtt checkout 2c71eeef716d60c52b8d46dd2d8e5355b3be83aa
```

在项目根目录下创建 `demo_mcp_server.c`，与 `paho-mcp-over-mqtt` 目录同级。如果 EMQX 使用其他端口，请在编译前修改代码中的 `tcp://127.0.0.1:1883`。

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

回调函数返回固定测试值 `25.5`。字符串常量在回调返回后仍然有效。`mcp_server_run()` 启动 MQTT 客户端后，主循环使进程保持运行。验证工具调用成功后，可以将回调替换为实际的传感器读取逻辑。

<span id="使用-cmake-构建并编译-mcp-服务器"></span>

## 编译并运行

在 `demo_mcp_server.c` 所在目录中创建 `CMakeLists.txt`。

```cmake
cmake_minimum_required(VERSION 3.13)
project(docs_mcp_server C)
set(CMAKE_C_STANDARD 99)
add_subdirectory(paho-mcp-over-mqtt)
add_executable(demo_mcp_server demo_mcp_server.c)
target_include_directories(demo_mcp_server PRIVATE paho-mcp-over-mqtt/include)
target_link_libraries(demo_mcp_server PRIVATE mcp-over-mqtt)
```

在该目录中执行以下命令。

```bash
cmake -S . -B build
cmake --build build --target demo_mcp_server
./build/demo_mcp_server
```

编译完成并建立 MQTT 连接后，还需从客户端验证工具调用结果。

<span id="使用-python-sdk-创建-mcp-客户端并运行"></span>

## 使用 Python 客户端验证

按照 [Python SDK 指南](./mcp-sdk-python.md#调用其他-sdk-服务器的工具)准备虚拟环境和 `probe.py`。在另一个终端中进入 Python 项目目录，激活虚拟环境，连接同一个 Broker，然后执行以下命令。

```bash
MCP_SERVER_NAME=docs/paho-sensor MCP_TOOL=get_temperature MCP_ARGUMENTS='{}' python probe.py
```

确认响应中 `content` 的文本为 `{"temperature":25.5}`，且 `isError` 为 `false`。如果调用超时，请检查 Broker 地址、客户端 ID `docs-paho-server` 是否唯一，以及服务发现和 RPC 主题权限。如果 CMake 构建失败，请先检查实际使用的 Paho 和 cJSON 依赖。

按 Ctrl+C 停止 C 程序并关闭 MCP 服务器。固定返回值只能验证 RPC 调用，无法验证传感器读数或生产环境的连接安全性。
