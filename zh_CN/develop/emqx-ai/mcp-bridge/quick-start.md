---
title: 使用 EMQX MCP 桥接访问物联网设备
---

<span id="使用-emqx-mcp-桥接访问物联网设备"></span>

# 通过 MCP Bridge 控制模拟灯具

本教程使用两个 Python 进程模拟两盏灯，通过 MCP 工具控制指定的灯，再读取两盏灯的状态验证结果。直接从 HTTP MCP 客户端调用工具无需大语言模型账号。完成验证后，您还可以尝试通过对话控制灯具。

::: warning EMQX 6.3.4 兼容性
MCP Bridge 1.0.15 可以在 EMQX Enterprise 6.3.4 上安装，但无法启动。插件注册工具时调用的 `emqx_retainer_dispatcher:dispatch/2` 接口在该版本中已不再导出。您可以使用 [Python SDK](../sdks/mcp-sdk-python.md) 通过 MQTT 直接连接。如需使用 HTTP，请先确认插件可以在您的 Broker 上启动。以下配置和工具名称适用于在兼容环境中运行的 1.0.15。
:::

<span id="前置条件"></span>

<span id="准备工作"></span>

## 前提条件

- 准备隔离的 EMQX 环境，确认插件包与 EMQX 版本兼容，并取得安装和启动权限。仅凭插件包声明的 `~> 5.7` 无法确定它支持 6.3.4。
- 在客户端计算机上安装 Python 3.10 或更高版本、Git 和 `uv`。示例使用支持 MQTT 的 MCP Python SDK 分支。
- 在同一台计算机上运行示例客户端和 Broker，或按实际部署修改 Broker 地址。容器内的 `localhost` 指向容器自身。
- 本示例未启用 HTTP 认证，请仅监听回环地址。远程访问前，请配置 HTTPS 和 [MCP Bridge 认证及访问控制](./overview.md#http-端点和认证)。
- 允许模拟设备向自身的在线状态主题发布保留消息，订阅自身的控制主题及 MCP 客户端的在线状态和能力通知主题，并在对应的 RPC 主题上发布和订阅消息。详见[服务器订阅和发布](../mcp-over-mqtt/specification.md#服务器订阅和发布)。如果启用了 MQTT 认证，请通过环境变量提供凭据。

<span id="安装和配置-mcp-桥接插件"></span>

## 安装和配置插件

在兼容的环境中，从 [1.0.15 发布页](https://github.com/emqx/emqx_mcp_bridge/releases/tag/1.0.15)下载 `mcp_bridge-1.0.15.tar.gz`，核对 SHA-256 校验值（`362a36024351ffa1c424a97d514dd369cd92c31b8282cae8350df80019482235`）。按照当前版本的[插件安装说明](../../../guides/extensions/plugin-management.md)完成必要的授权和安装。

在 EMQX Dashboard 中进入**管理** -> **插件**，选择 MCP Bridge。插件默认监听所有网络接口（`0.0.0.0`），且未启用认证。首次启动前，请按下表配置本地测试环境。如果当前版本要求先启动插件才能配置，请先在网络层限制对端口 `9909` 的访问，仅允许本机连接。

| 配置项 | 值 |
| --- | --- |
| **监听地址** | `http://127.0.0.1:9909/mcp` |
| **SSE 路径** | `/sse` |
| **获取目标 MQTT 客户端 ID 的方式** | **工具参数**（`tool_params`） |
| **获取工具类型的方式** | **HTTP 头**（`http_headers`） |
| **启用认证** | 仅在本地回环测试时关闭。 |

下图为早期版本的配置示例。本地测试请使用上表中的设置。

<img src="./assets/mcp-bridge-config.png" width="2872" height="1670" alt="MCP Bridge 配置" style="max-width: 100%; height: auto;" />

保存配置。如果插件尚未启动，请启动插件。确认插件正在运行后，再启动模拟器。插件在同一监听器上提供 Streamable HTTP 端点 `/mcp` 和旧版 SSE 端点 `/sse`。更改地址或证书可能中断 HTTP 会话，请重新连接客户端。

如果 Broker 在 Docker 中运行，通过常规端口映射无法访问容器内仅绑定回环地址的监听器。请根据容器网络配置选择合适的监听地址，并将端口仅映射到宿主机的回环地址。

<span id="使用-mcp-over-mqtt-sdk-模拟设备"></span>

## 创建灯具模拟器

在客户端计算机上运行以下命令创建项目。

```bash
uv init smart-light
cd smart-light
uv add 'mcp[cli] @ git+https://github.com/emqx/mcp-python-sdk@9088cc3a33b080e0afc7159a1728f921e0d68523'
uv add 'anyio==4.9.0'
```

保留生成的锁文件。示例固定了 AnyIO 版本，方便复现。客户端和服务器 API 详见 [Python SDK 指南](../sdks/mcp-sdk-python.md)。

将以下代码保存为项目目录中的 `smart_light.py`。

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

程序只修改内存中的模拟状态，不控制真实设备。重启进程后，状态会重置。

## 启动两台设备

在项目目录打开两个终端，分别执行以下命令。

```bash
MQTT_CLIENT_ID=abc123 uv run python smart_light.py
```

```bash
MQTT_CLIENT_ID=abc456 uv run python smart_light.py
```

两台设备都使用 `devices/light` 作为服务名称，因此必须提供一致的工具定义。插件通过 MQTT 客户端 ID 区分设备。请在 EMQX 中确认两台设备均已连接，接下来还需验证工具调用。

## 验证工具调用和目标设备

在 HTTP MCP 客户端中，使用 **Streamable HTTP** 连接到 `http://127.0.0.1:9909/mcp`，添加请求头 `Tool-Types: devices/light`。完成 MCP 初始化并获取工具列表。为避免模型行为影响验证结果，请使用客户端的工具调用界面直接执行以下操作。

1. 确认列表中包含 `devices/light|--|1.0.0|--|get_state`、`devices/light|--|1.0.0|--|turn_on`、`devices/light|--|1.0.0|--|turn_off` 和 `devices/light|--|1.0.0|--|change_brightness`。在**工具参数**模式下，每个工具都应要求提供 `target-mqtt-client-id`。
2. 使用 `{"target-mqtt-client-id":"abc123"}` 调用 `devices/light|--|1.0.0|--|get_state`，再将 ID 改为 `abc456` 重复调用。两个新进程均应返回 `on: false` 和 `brightness: 0`。
3. 使用 `{"target-mqtt-client-id":"abc123"}` 调用 `devices/light|--|1.0.0|--|turn_on`。
4. 使用 `{"target-mqtt-client-id":"abc456","level":75}` 调用 `devices/light|--|1.0.0|--|change_brightness`。
5. 再次读取两台设备的状态，并核对返回的 `device_id`。`abc123` 应已开启，亮度为 0。`abc456` 应仍处于关闭状态，亮度为 75。
6. 将 `level` 设为 `101`，再次调用亮度调节工具。应返回工具错误，且设备亮度保持不变。

只有读取到的设备状态与预期一致，才能确认请求到达了指定的设备并已执行。仅凭工具列表、连接状态或模型的回答无法确认结果。

<span id="使用-cherry-studio-客户端测试"></span>

## 使用 Cherry Studio 通过对话控制设备

安装 [Cherry Studio](https://docs.cherry-ai.com/)，配置支持工具调用的模型提供商，并将凭据保存在客户端的密钥设置中。

在 **MCP** -> **MCP Servers** 中添加服务器，将 **Type** 设为 **Streamable HTTP**，在 **URL** 中填写 `http://127.0.0.1:9909/mcp`，在 **Headers** 中填写 `Tool-Types=devices/light`。保存并启用服务器。

<img src="./assets/cherry-studio-mcp-config-model-providers.png" width="2534" height="1722" alt="模型提供商设置" style="max-width: 100%; height: auto;" />

下图使用旧版示例，显示 3 个工具。本教程的模拟器提供 4 个工具，包括用于读取设备状态的 `get_state`。

<img src="./assets/cherry-studio-mcp-config-mcp-bridge.png" width="2534" height="1722" alt="MCP 服务器设置" style="max-width: 100%; height: auto;" />

创建“设备助手”，在系统提示词中限定助手只回答设备访问和控制相关的问题。新建“MQTT 设备控制”会话，启用该 MCP 服务器，并在会话提示词中提供以下设备映射。

```text
客厅灯：abc123
卧室灯：abc456
调用会改变设备状态的工具前，请先征得我的同意。
操作后读取设备状态，并报告返回的设备 ID 和状态值。
```

<img src="./assets/cherry-studio-mcp-control-devices.png" width="2534" height="1722" alt="设备助手设置" style="max-width: 100%; height: auto;" />

尝试输入“打开客厅灯”或“将卧室灯的亮度调到 75”。批准调用前，请核对工具名称和目标 ID，操作后检查返回的状态。设备映射用于帮助助手选择设备，仍需在提示词之外执行权限检查。

<img src="./assets/cherry-studio-mcp-control-devices-chat.png" width="2534" height="1722" alt="对话中的工具调用示例" style="max-width: 100%; height: auto;" />

如果使用托管的 MCP 客户端，`127.0.0.1` 指向该客户端所在的环境，无法访问本地插件。请先配置客户端可访问的 HTTPS 端点，启用认证并设置访问策略。

## 排查故障

| 现象 | 检查项 |
| --- | --- |
| 插件无法启动 | 检查版本兼容性、EMQX 和插件日志、绑定地址以及端口冲突。 |
| 启动时提示 `emqx_retainer_dispatcher:dispatch/2` 未定义 | 使用已验证与 Broker 兼容的插件版本。重新安装 1.0.15 或修改模拟器都无法恢复缺失的接口。 |
| HTTP 客户端无法连接 | 核对 Streamable HTTP 的 `/mcp` 或旧版 SSE 的 `/sse` 路径，检查客户端网络、代理和 TLS 设置。 |
| 未发现灯具工具 | 确认设备已连接并发布上线通知，`Tool-Types` 与服务名称一致，插件已收到注册消息和工具列表响应。 |
| 调用工具时找不到设备 | 核对在线设备的 MQTT 客户端 ID 和目标参数，检查是否有其他连接使用相同 ID 导致原连接断开。 |
| 工具定义意外变化 | 同一工具类型下的设备应使用兼容的定义。该类型的工具列表以最后一次注册为准。 |
| 模型报告成功但状态未变 | 检查实际的 MCP 请求和响应，再直接调用 `get_state`。 |

## 清理测试环境

在两个终端中按 Ctrl+C 停止模拟器，从测试客户端移除 MCP 服务器。确认设备连接已断开，必要时仅清除这两台测试设备残留的在线保留消息。如果不再使用测试插件，请按照[插件管理说明](../../../guides/extensions/plugin-management.md)停止或卸载插件。撤销临时凭据，删除文件时仅清理测试项目。

部署到生产环境前，请查阅[工具路由和 HTTP 访问控制说明](./overview.md)。
