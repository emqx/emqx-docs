---
title: MCP 桥接插件
---

<span id="mcp-桥接插件"></span>

# MCP Bridge 插件

MCP Bridge 让 HTTP MCP 客户端可以调用 MQTT 设备提供的工具。插件运行在 EMQX 中，提供 Streamable HTTP 和旧版 SSE 端点。您也可以通过自定义 Erlang 工具访问普通 MQTT 设备或外部服务。

::: warning EMQX 6.3.4 兼容性
MCP Bridge 1.0.15 可以在 EMQX Enterprise 6.3.4 上安装，但无法启动。插件注册工具时调用的 `emqx_retainer_dispatcher:dispatch/2` 接口在该版本中已不再导出。您可以使用 [Python SDK](../sdks/mcp-sdk-python.md) 通过 MQTT 直接连接。如需使用 HTTP，请先确认插件可以在您的 Broker 上启动。以下配置和工具名称适用于在兼容环境中运行的 1.0.15。
:::

[MCP Bridge 插件](https://github.com/emqx/emqx_mcp_bridge/releases/tag/1.0.15)独立于 EMQX 发布。

<span id="mcp-桥接插件是如何工作的"></span>

## 请求流程

<div style="max-width: 738px; aspect-ratio: 738 / 303; margin-inline: auto;">

```mermaid
graph LR
    subgraph "EMQX"
        MB[MCP Bridge Plugin]
    end
    subgraph "AI Agents"
        M1[LLM / MCP Client]
        M1 --> |MCP-HTTP| MB
    end
    subgraph "Devices"
        D1[Device 1]
        D2[Device 2]
        D3[Device 3]
        MB --> |MQTT| D1
        MB --> |MQTT| D2
        MB --> |MQTT| D3
    end
```

</div>

例如，家庭助手可以通过一条 HTTP 连接控制多盏灯。MCP Bridge 接受 HTTP MCP 会话请求，列出符合条件的工具，再将调用转发给目标 MQTT 服务器或自定义工具。插件在 Broker 内部运行，需要单独配置 HTTP 访问控制。

<span id="使用-mcp-over-mqtt-协议访问设备"></span>

## 发现和汇总设备工具

设备使用 [MCP over MQTT SDK](../mcp-over-mqtt/overview.md#选择实现方式) 发布服务器在线状态。MCP Bridge 收到上线通知后，与服务器初始化会话，再调用 `tools/list` 获取工具列表。

MCP 服务器名称（`server-name`）对应工具类型。在 1.0.15 中，工具名称格式为 `ToolType|--|ServerVersion|--|ToolName`。例如，名称为 `devices/light`、版本为 `1.0.0` 的服务器提供的 `turn_on` 工具会显示为 `devices/light|--|1.0.0|--|turn_on`。请使用 `tools/list` 返回的完整名称，并确认 HTTP MCP 客户端和模型提供商支持这种格式。

同一工具类型下的设备必须提供兼容的工具定义。1.0.15 只保留该类型最近一次上报的工具列表，不为每台设备单独保存工具定义。请为工具参数不兼容的固件版本分配不同的工具类型。

## 选择目标设备

| `get_target_clientid_from` | 目标设备 ID 的来源 |
| --- | --- |
| `tool_params` | 插件为工具添加必填参数 `target-mqtt-client-id`，适用于一个 HTTP 客户端控制多台设备的场景。 |
| `http_headers` | 从 HTTP 请求头 `target-mqtt-client-id` 读取，适用于客户端与设备一一对应的场景。 |
| `jwt_claims` | 从请求携带的 JWT 中读取同名声明。 |

在 1.0.15 中，插件优先使用工具参数中显式指定的 `target-mqtt-client-id`，未提供时才按配置读取请求头或 JWT 声明。请在可信网关或工具实现中校验调用方有权访问的设备，并测试能否拒绝越权调用。

<div style="max-width: 949px; aspect-ratio: 949 / 303; margin-inline: auto;">

```mermaid
graph LR
    subgraph "EMQX"
        MB[MCP Bridge Plugin]
    end
    subgraph "AI Agents"
        M1[LLM / MCP Client]
        M1 --> |MCP tools/call<br>target-mqtt-client-id: aec1| MB
    end
    subgraph "Devices"
        D1[Light: aec1]
        D2[Light: ec82]
        D3[Fan: 3cfa]
        MB --> |MCP over MQTT| D1
        MB -.-> |MCP over MQTT| D2
        MB -.-> |MCP over MQTT| D3
    end
```

</div>

## 选择工具类型

将 `get_tool_types_from` 设为 `http_headers` 或 `jwt_claims`。

| 来源 | 格式 |
| --- | --- |
| HTTP 请求头 `Tool-Types` | 用逗号分隔的名称，例如 `devices/light,devices/fan`。 |
| JWT 声明 `tool-types` | 字符串数组，例如 `["devices/light"]`。 |

未指定过滤条件时，插件可能返回所有可用的工具类型。过滤条件只控制返回的列表。请在可信应用中分别限制工具的可见范围和调用权限。

## HTTP 端点和认证

| 配置项 | 1.0.15 中的行为 |
| --- | --- |
| `listening_address` | 包含协议、监听地址、端口和 Streamable HTTP 路径。插件包中的示例为 `http://0.0.0.0:9909/mcp`。 |
| `sse_path` | 同一监听器上供旧版 SSE 使用的独立路径，默认为 `/sse`。 |
| `certfile`、`keyfile` | HTTPS 监听器使用的服务器证书和私钥。 |
| `enable_auth` | 默认为 `false`。启用后，请求必须携带 Bearer JWT，且签名须通过 `jwt_secret` 验证。 |
| `jwt_secret` | 用于验证签名的共享密钥。请通过安全的配置流程设置高强度密钥。 |

请为两种传输方式设置不同的路径，并按需限制外部访问。不要通过将 `listening_address` 的路径改为 `/sse` 来禁用 Streamable HTTP。更改地址、路径或证书时，插件会重启 HTTP 监听器，现有 HTTP 会话可能中断。

使用 1.0.15 时，除验证签名外，还需通过可信认证网关检查令牌有效期、签发者、受众和允许的操作，并配合 TLS 及设备和工具授权策略。关闭认证时，请勿信任未经验证的声明。

本地测试时请绑定回环地址。开放远程访问前，请启用 HTTPS 和认证，仅在可信服务器端保存凭据，并确认未认证请求和越权设备调用均会被拒绝。仅在提示词中指定助手可用的设备无法限制访问权限。

<span id="使用标准-mqtt-协议访问设备"></span>

## 为普通 MQTT 设备提供工具

您可以在插件中实现工具，让无需支持 MCP 的设备也能接入。自定义工具可以发布 MQTT 命令、读取设备数据、调用 HTTP 服务或查询数据库。

创建以 `mcp_bridge_tools_` 开头的 Erlang 模块，声明 `-mcp_tool_type`、`-mcp_tool_vsn` 和一个或多个 `-mcp_tool` 属性，实现回调函数，再将模块添加到 `tool_modules`。详见 [1.0.15 自定义工具示例](https://github.com/emqx/emqx_mcp_bridge/tree/1.0.15#create-custom-mcp-tools)和[插件开发指南](../../../guides/extensions/plugin-development.md)。

<div style="max-width: 959px; aspect-ratio: 959 / 500; margin-inline: auto;">

```mermaid
graph LR
    subgraph "AI Agents"
        M1[LLM / MCP Client]
    end
    subgraph "Devices"
        D1[Device 1]
        D2[Device 2]
        D3[Device 3]
    end
    subgraph EMQX["EMQX"]
        direction BT
        MB[MCP Bridge Plugin]
        CM[User-Provided Module<br>Tools: tool1,tool2,...]
        MB --> |MQTT| D1
        MB -.-> |MQTT| D2
        MB -.-> |MQTT| D3
        M1 --> |MCP tools/call<br>userid=ee| MB
    end
    subgraph TSDB["Time Series Database"]
        R1[Records:<br>t1,device1,status1<br>t2,device2,status2<br>...]
    end
    subgraph "User-Defined Service"
        UDS[HTTP API]
        
    end
    CM --> |query| TSDB
    TSDB --> |result| CM
    CM --> |Get the device of<br>userid=ee| UDS
    UDS --> |Device 1| CM
```

</div>

自定义工具在 EMQX 内部以应用权限运行。请在工具中校验参数、检查调用方权限、限制外部调用时间，并区分命令已发送和设备状态已确认这两种结果。注册工具不会自动完成这些检查。

接下来可以尝试[通过 MCP Bridge 控制模拟灯具](./quick-start.md)。
