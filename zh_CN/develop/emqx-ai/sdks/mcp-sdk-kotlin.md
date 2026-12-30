---
title: Kotlin SDK
---

<span id="kotlin-sdk"></span>

# 使用 Kotlin 运行 MCP 服务器

本示例通过 MQTT 提供计算器和灯光控制工具，再通过 Python 客户端调用这两个工具。灯光控制工具仅返回模拟结果，不会改变真实灯具的亮度。

[Kotlin MCP 服务器示例](https://github.com/terry-xiaoyu/kotlin-mcp-server-demo/tree/48306588b5978b38272f5e3861afd85cfa694d63)（提交 `4830658`）使用支持 MQTT 的 [Kotlin SDK 分支](https://github.com/terry-xiaoyu/kotlin-sdk)，依赖坐标为 `com.github.terry-xiaoyu.kotlin-sdk:kotlin-sdk-jvm:0.8.1.3`。请使用项目指定的分支版本，以确保支持 MQTT 传输。

<span id="环境准备"></span>

<span id="安装-kotlin-编译环境"></span>

<span id="安装和运行-emqx"></span>

<span id="准备环境"></span>

## 前提条件

项目使用 Gradle 9.2.0、Kotlin 插件 2.2.21 和 JDK 17 编译工具链。建议安装 JDK 17（可使用 [SDKMAN!](https://sdkman.io/) 安装），使用项目自带的 Gradle Wrapper，无需全局安装 Kotlin 或 Gradle。也可以使用能运行该 Wrapper 的其他 JDK，由工具链解析器下载编译所需的 JDK。确保主机能访问项目配置的依赖仓库，包括 JitPack。

按照[快速开始](../../../get-started/quick-start.md)在本地启动 EMQX，确保 MQTT 5 监听器可通过 `localhost:1883` 访问。示例在 `runMcpServerUsingMqttBroker()` 中固定使用此地址，并设置 `tls = null`。命令行参数只能更改 MQTT 客户端 ID 和服务名称。如需使用其他地址、认证或 TLS，请先修改 `src/main/kotlin/io/modelcontextprotocol/sample/server/server.kt` 中创建 `MQTTClient` 的代码。

<span id="下载并运行-mcp-server-示例源码"></span>

## 下载并运行服务器

在运行 Kotlin 的主机上执行以下命令。

```bash
git clone https://github.com/terry-xiaoyu/kotlin-mcp-server-demo.git
cd kotlin-mcp-server-demo
git checkout 48306588b5978b38272f5e3861afd85cfa694d63
./gradlew run --args="--mqtt docs-kotlin-server demo/kotlin-mcp-server"
```

| 参数 | 说明 |
| --- | --- |
| `--mqtt` | 使用 MQTT 传输。 |
| `docs-kotlin-server` | MQTT 客户端 ID，必须唯一。 |
| `demo/kotlin-mcp-server` | 客户端发现服务器时使用的服务名称。 |

项目还提供了 stdio 和 SSE 示例。请使用 `--mqtt` 启动服务器以验证 MQTT 连接。

## 查看工具参数和返回值

工具在 [`server.kt`](https://github.com/terry-xiaoyu/kotlin-mcp-server-demo/blob/48306588b5978b38272f5e3861afd85cfa694d63/src/main/kotlin/io/modelcontextprotocol/sample/server/server.kt) 中注册。

| 工具 | 参数 | 行为 |
| --- | --- | --- |
| `calculator` | 数值 `num1` 和 `num2`，以及单字符字符串 `op`（`+`、`-`、`*` 或 `/`）。 | 返回文本形式的计算结果。处理函数只读取 `op` 的首字符。操作数无效、`op` 缺失或为空、首字符不是支持的运算符或除数为零时，均会报错。 |
| `set_light_brightness` | `value`，工具描述中指定为 0 到 100 的数值或字符串 `last_value`。 | 返回 `Light brightness set to: ...%`。示例未校验完整的取值范围，也不会恢复之前的亮度或控制实际设备。 |

接入真实设备前，请在处理函数中校验输入、管理设备状态并检查调用权限。仅在工具描述中注明限制无法完成这些检查。

<span id="使用-mcp-客户端测试"></span>

## 通过 Python 调用工具

按照 [Python SDK 指南](./mcp-sdk-python.md#调用其他-sdk-服务器的工具)准备虚拟环境和 `probe.py`。保持 Kotlin 服务器运行，在另一个终端中进入 Python 项目目录，激活虚拟环境，确认客户端连接同一个 Broker。

执行以下命令调用计算器。

```bash
MCP_SERVER_NAME=demo/kotlin-mcp-server MCP_TOOL=calculator MCP_ARGUMENTS='{"num1":1,"num2":2,"op":"+"}' python probe.py
```

确认返回的文本为 `The result is: 3.0`，且 `isError` 为 `false`。然后调用灯光控制工具。

```bash
MCP_SERVER_NAME=demo/kotlin-mcp-server MCP_TOOL=set_light_brightness MCP_ARGUMENTS='{"value":50}' python probe.py
```

预期返回 `Light brightness set to: 50%`。客户端在调用前会确认初始化结果和工具列表。该响应仅表示 RPC 调用成功，无法验证真实灯具的亮度。

## 排查问题并停止示例

| 现象 | 检查方法 |
| --- | --- |
| Gradle 无法解析 SDK 依赖 | 核对依赖坐标，检查能否访问 JitPack，以及本地仓库是否覆盖了指定的依赖。 |
| Java 或工具链报错 | 检查 Wrapper 版本、运行 Wrapper 的 JDK 和项目配置的 JDK 17 工具链。 |
| 服务器已启动，但 Python 客户端无法发现服务 | 核对代码中的 Broker 地址、监听端口、服务名称以及服务发现和 RPC 主题权限。 |
| 工具响应与预期不符 | 检查注册的处理函数、输入类型和响应中的错误信息。 |

测试完成后，按 Ctrl+C 停止 Gradle 进程。修改 MQTT 连接配置时，请勿将凭据提交到代码仓库。
