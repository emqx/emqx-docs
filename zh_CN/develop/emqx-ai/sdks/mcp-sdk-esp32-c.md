---
title: ESP32 C SDK
---

<span id="esp32-c-sdk"></span>

# 在 ESP32 上提供 MCP 工具

在 ESP-IDF 应用中添加 `get_temperature` 工具，再使用 Python 客户端通过 EMQX 调用该工具。此 SDK 仅实现 MCP 服务器端的 MQTT 传输。应用负责建立网络连接和实现设备操作。

示例使用 [`mqtt-ai/esp-mcp-over-mqtt`](https://github.com/mqtt-ai/esp-mcp-over-mqtt/tree/67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca)（提交 `67a3a05`）。以下步骤说明如何集成到现有项目，需根据开发板配置网络和硬件。

<span id="基于-esp-idf-构建的项目中使用-mcp-服务器"></span>

## 前提条件

准备一块 ESP32 开发板和一个能够通过 Wi-Fi 或以太网连接网络的 ESP-IDF 项目。SDK 依赖 ESP-IDF 的 MQTT 5 API 以及 `mqtt` 和 `json` 组件。请在项目的 MQTT 配置中启用 MQTT 5 支持。

## 准备 ESP-IDF 项目

在 ESP-IDF 项目根目录执行以下命令。

```bash
mkdir -p components
git clone https://github.com/mqtt-ai/esp-mcp-over-mqtt.git components/mcp-over-mqtt
git -C components/mcp-over-mqtt checkout 67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca
```

请使用开发板可以访问的 Broker URI，例如 `mqtt://192.0.2.10:1883`。请将示例 IP 地址替换为实际地址。开发板上的 `localhost` 指向开发板自身。通过项目的设备配网或密钥管理机制提供凭据。

此版本将 MQTT 会话过期间隔设为 10 秒，而[传输规范](../mcp-over-mqtt/specification.md#mqtt-连接要求)要求设为 0。请在重连测试中检查会话是否正常清理。

此版本将初始化函数的最后一个参数 `cert` 传给 ESP-IDF 的客户端证书字段。该参数不用于设置验证服务器证书的 CA 证书，单独传入此参数也无法启用双向 TLS。如需在生产环境使用 TLS，请显式配置 MQTT 客户端的信任链和客户端私钥，并核对 [EMQX 的 TLS 配置](../../tls/index.md)。

<span id="创建-mcp-服务器"></span>

## 添加工具和启动函数

将以下代码保存为 `main/mcp_server_example.c`。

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

在现有的 `main/CMakeLists.txt` 中，将 `mcp_server_example.c` 添加到 `SRCS`，将 `mcp-over-mqtt` 添加到组件依赖列表。保留原有源文件和依赖项。

在 `main/mcp_server_example.h` 中声明启动函数。

```c
#pragma once
#include "mcp_server.h"

mcp_server_t *start_sensor_server(const char *broker_uri,
                                  const char *username,
                                  const char *password);
```

网络就绪后，调用一次 `start_sensor_server()`，传入项目中配置的 Broker URI、用户名和密码。例如，将以下代码添加到应用源文件中，在现有的网络初始化代码中确认网络就绪后调用 `on_network_ready()`。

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

如果 `on_network_ready()` 返回 `-1`，表示启动失败。网络重连时复用已有实例。应用关闭或重新初始化前，如果 `sensor_server` 非空，请调用 `mcp_server_close(sensor_server)`，再将指针设为 `NULL`。

工具返回固定测试值。验证通信成功后，请将回调替换为传感器读取逻辑，确保回调返回后结果缓冲区仍然有效，并处理读数无效或无法读取的情况。

## 构建、烧录并验证

启用 ESP-IDF 开发环境，沿用项目的目标芯片、串口和网络设置。在项目根目录执行以下命令。

```bash
idf.py build
idf.py -p /dev/your-serial-port flash monitor
```

将串口占位符替换为开发板的实际串口。确认开发板已接入网络，并使用客户端 ID `docs-esp32-server` 连接到指定的 Broker。

在主机上按照 [Python SDK 指南](./mcp-sdk-python.md#调用其他-sdk-服务器的工具)准备虚拟环境和 `probe.py`。在 Python 项目目录中激活虚拟环境，连接同一个 Broker，再运行以下命令。

```bash
MCP_SERVER_NAME=docs/esp32-sensor MCP_TOOL=get_temperature MCP_ARGUMENTS='{}' python probe.py
```

确认工具返回的文本为 `{"temperature":25.5}`，且没有 MCP 错误。仅建立网络连接无法确认工具调用成功。使用多块开发板时，请为每块板分配唯一的客户端 ID。

## 排查问题和扩展示例

| 现象 | 检查方法 |
| --- | --- |
| ESP-IDF 构建时找不到 MQTT 5 相关符号 | 检查 ESP-IDF 与组件版本是否兼容，以及是否启用了 MQTT 5。 |
| 开发板无法连接 Broker | 检查 Wi-Fi 或以太网连接、Broker 地址、端口和防火墙。 |
| 已建立连接但找不到工具 | 核对服务名称、MQTT 版本以及服务发现和 RPC 主题权限。 |
| 传感器输出无效 | 检查回调逻辑、编码、结果缓冲区的生命周期和输入校验。 |

[ESP32 教程项目](https://github.com/mqtt-ai/esp32-mcp-mqtt-tutorial/tree/ec121cd0ae2592b4b5a3fb7e7e6d8b1316dba13f/samples/blog_3)提供了更完整的应用示例，可用于参考网络和硬件配置。该项目自带的组件可能与本文指定版本不同，请避免同时引入两个版本。
