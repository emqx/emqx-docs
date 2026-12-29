---
title: Python SDK
---

<span id="python-sdk"></span>

# 使用 Python 开发 MCP 客户端和服务器

本示例通过 MQTT 提供加法工具 `add` 和问候语资源。客户端发现服务器并初始化 MCP 会话后，调用工具、读取资源并验证结果。整个过程无需调用大语言模型 API。

示例使用 Python 3.12、[支持 MQTT 的 MCP Python SDK](https://github.com/emqx/mcp-python-sdk/tree/9088cc3a33b080e0afc7159a1728f921e0d68523)（提交 `9088cc3`）和 AnyIO 4.9.0。该 SDK 要求 Python 3.10 或更高版本。请安装下文指定的 EMQX 分支版本，示例依赖其中的 MQTT 扩展。

<span id="创建一个演示项目"></span>

<span id="准备环境"></span>

## 前提条件

启动 [EMQX](../../../get-started/quick-start.md)，确保客户端和服务器均可访问同一个 MQTT 5 监听器。示例默认连接 `127.0.0.1:1883`。如果 EMQX 在容器中运行，请使用映射到宿主机的端口。如果在远程主机运行示例，`127.0.0.1` 指向该远程主机。

确认已安装 Git。在运行示例的主机上打开终端，创建并激活虚拟环境，然后安装依赖。

```bash
mkdir mcp-python-demo
cd mcp-python-demo
python3 -m venv .venv
source .venv/bin/activate
python -m pip install 'mcp[cli] @ git+https://github.com/emqx/mcp-python-sdk@9088cc3a33b080e0afc7159a1728f921e0d68523' 'anyio==4.9.0'
```

如果使用 [uv](https://docs.astral.sh/uv/)，也可以通过 `uv venv` 创建虚拟环境，激活后使用 `uv pip install` 安装相同版本的依赖。

如需更改地址和端口，请设置 `MQTT_HOST` 和 `MQTT_PORT`。如果启用了认证，请通过安全的方式设置 `MQTT_USERNAME` 和 `MQTT_PASSWORD`。为双方授予服务发现和 RPC 所需的 [MCP 主题权限](../mcp-over-mqtt/specification.md#主题约定)。

示例使用明文 TCP 连接，请仅在隔离的测试环境中运行。如需使用 TLS，请在 `MqttOptions` 中设置 `tls_enabled=True`，通过 `ca_certs` 指定可信 CA 证书，并连接到对应的 TLS 监听器。如果证书验证失败，请检查证书和信任链，勿关闭验证。

<span id="创建一个简单的-mcp-服务器"></span>

## 创建服务器

将以下代码保存为项目目录中的 `server.py`。客户端通过服务名称 `docs/calculator` 发现服务器。`docs-python-server` 是服务器的 MQTT 客户端 ID，同时运行多个实例时请为每个实例指定不同的 ID。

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

`add` 的类型注解将两个参数定义为整数。资源模板支持 `greeting://Alice` 等 URI。服务器只应声明已实现的能力。

<span id="创建一个简单的-mcp-客户端"></span>

## 创建客户端

将以下代码保存为 `client.py`。客户端只查找指定的服务，根据初始化响应确认服务器的能力，再检查工具和资源返回的内容。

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

`start()` 是异步方法，需要使用 `await` 等待其完成。启用自动连接后，无需在服务发现回调中再次初始化同一服务器。

<span id="运行演示"></span>

## 运行并验证

在已激活虚拟环境的终端中启动服务器。

```bash
python server.py
```

在第二个终端中进入同一项目目录，执行 `source .venv/bin/activate`，设置相同的 MQTT 连接参数，再启动客户端。

```bash
python client.py
```

确认客户端输出以下两行内容并以状态码 0 退出。

```text
add(1, 2) = 3
greeting://Alice = Hello, Alice!
```

也可以先启动客户端。示例在连接到 Broker 后最多等待 30 秒，客户端必须先完成服务发现和初始化才能调用工具。如需连接其他服务器，请设置 `MCP_SERVER_NAME`，并相应修改工具名称、参数和结果检查逻辑。

## 调用其他 SDK 服务器的工具

此客户端请求的 MCP 协议版本为 `2025-11-25`。[Erlang 示例](./mcp-sdk-erlang.md#启动并验证)中的服务器仅支持 `2025-03-26` 和 `2024-11-05`，请使用该示例中的 Erlang 客户端进行验证。

在同一项目中将以下通用客户端保存为 `probe.py`。通过环境变量指定服务名称、工具名称和 JSON 格式的参数，再将输出的 MCP 响应与相应服务器教程中的预期结果进行比较。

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

例如，保持计算器服务器运行，执行以下命令。

```bash
MCP_SERVER_NAME=docs/calculator MCP_TOOL=add MCP_ARGUMENTS='{"a":1,"b":2}' python probe.py
```

确认返回的文本内容为 `3`，且 `isError` 为 `false`。

## 排查问题并停止示例

| 现象 | 检查方法 |
| --- | --- |
| 无法导入 `mcp.client.mqtt` | 确认当前虚拟环境安装了指定的 EMQX 分支版本。后续安装上游 `mcp` 包可能会覆盖它。 |
| 已连接 MQTT，但服务发现超时 | 确认双方连接到同一 Broker，服务名称一致，客户端 ID 唯一，并具有相应的 MCP 主题权限。 |
| 提示协程未等待 | 使用 `await client.start(...)` 启动客户端。 |
| 新版 AnyIO 报取消作用域错误 | 使用示例指定的 AnyIO 版本重新创建虚拟环境。 |
| 找不到工具或输出不符 | 检查协商的能力、工具列表和服务器的实际实现。 |

客户端退出时会关闭连接。在服务器终端中按 Ctrl+C 停止服务器。实际部署时，仍需根据调用方的身份检查工具调用权限。
