---
title: 协议规范
---

<span id="协议规范"></span>

# MCP over MQTT 传输协议参考

本文介绍如何配置主题权限，排查服务发现、初始化和 RPC 通信问题。内容依据 [MCP over MQTT 传输规范（2025-03-26）](https://www.emqx.com/mqtt-for-ai/mcp-over-mqtt/specification/2025-03-26/basic/mqtt_transport.html)，并注明部分 SDK 的实现差异。通信双方仍需按照 [MCP 规范](https://modelcontextprotocol.io/specification/2025-06-18)协商协议版本和能力。

EMQX 企业版 6.3.4 负责转发 MQTT 消息。可选元数据、基于角色的访问控制（RBAC）和应用恢复机制需要 SDK、Broker 或应用提供相应支持。示例请参见 [SDK 指南](./overview.md#选择实现方式)。

<span id="术语"></span>

<span id="mqtt-client-id"></span>

<span id="mcp-服务器"></span>

<span id="mcp-客户端"></span>

## 名称和标识符

| 名称 | 说明 |
| --- | --- |
| `server-name` | 分层服务名称，例如 `devices/light`。用 `/` 分隔各层，不能包含 `+` 或 `#`。提供相同服务的实例共用名称，不同服务应使用不同名称。 |
| `server-name-filter` | 匹配服务名称的 MQTT 主题过滤器，可按 MQTT 规则使用 `+` 和 `#`，例如 `devices/#`。 |
| `server-id` | 服务器实例唯一的 MQTT 客户端 ID，不能包含 `/`、`+` 或 `#`。 |
| `mcp-client-id` | 客户端连接唯一的 MQTT 客户端 ID，不能包含 `/`、`+` 或 `#`。 |

传输规范要求每次初始化时使用新的客户端 ID。支持 MQTT 的 Python SDK（提交 `9088cc3a33b080e0afc7159a1728f921e0d68523`）为每条连接保留一个客户端 ID，按服务名称管理会话。请遵循所用 SDK 的会话管理方式。已建立连接的客户端无法直接更换 ID。避免多个并发会话使用相同的 RPC 主题。

<span id="mqtt-协议版本"></span>

<span id="会话过期时间"></span>

## MQTT 连接要求

- 使用 **MQTT 5.0**。
- 将**会话过期间隔**设为 **0**。会话丢失后，由应用重新连接并初始化。
- 为每条并发连接分配唯一的客户端 ID。
- 连接前配置遗嘱消息。服务器使用空载荷清除在线保留消息，客户端向自己的在线状态主题发送 `notifications/disconnected`。
- 订阅双向 RPC 主题时启用**禁止本地转发（No Local）**。

部分 SDK 的默认设置与规范不同。例如，ESP32 SDK（提交 `67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca`）将会话过期间隔设为 **10 秒**。请核对并调整 SDK 的连接配置，测试断开和重新连接时会话能否正常清理。详见 [ESP32 集成指南](../sdks/mcp-sdk-esp32-c.md)。

如果 Broker 未建议服务名称或发现过滤器，服务器和客户端应根据各自的功能选择默认名称和过滤器。

## 用户属性

| 报文 | 属性 | 说明 |
| --- | --- | --- |
| CONNECT | `MCP-COMPONENT-TYPE` | 必填。角色为 `mcp-client` 或 `mcp-server`。 |
| CONNECT | `MCP-META` | 规范要求提供 JSON 元数据，例如版本、实现和位置。上述 Python SDK 未设置此属性。 |
| CONNACK | `MCP-SERVER-NAME` | 可选。Broker 建议的服务名称，支持此属性的服务器应采用该名称。 |
| CONNACK | `MCP-SERVER-NAME-FILTERS` | 可选。供客户端发现服务的主题过滤器列表，格式为 JSON 数组。 |
| CONNACK | `MCP-RBAC` | 可选。由包含 `server_name` 和 `role_name` 的对象组成的数组。需另行实现权限检查。 |
| PUBLISH | `MCP-COMPONENT-TYPE` | 必填。发送方的角色。 |
| PUBLISH | `MCP-MQTT-CLIENT-ID` | 必填。发送方的 MQTT 客户端 ID。 |

不要将调用方提供的属性用作身份凭证。使用前请确认是否已配置相应机制，让 EMQX 返回可选的 CONNACK 属性或按角色限制工具调用。

<span id="消息主题"></span>

<span id="mqtt-主题与过滤器"></span>

## 主题约定

下表中，`C`、`S` 和 `N` 分别代表 `mcp-client-id`、`server-id` 和 `server-name`。使用时请将占位符替换为实际值。

| 主题 | 用途 |
| --- | --- |
| `$mcp-server/{S}/{N}` | 服务器控制消息，包括 `initialize` 请求。 |
| `$mcp-server/presence/{S}/{N}` | 服务器上线时发布保留消息，下线时用空载荷清除该消息。 |
| `$mcp-server/capability/{S}/{N}` | 服务器能力列表变更和资源更新通知。 |
| `$mcp-client/presence/{C}` | 客户端断开连接通知。 |
| `$mcp-client/capability/{C}` | 客户端能力列表变更通知。 |
| `$mcp-rpc/{C}/{S}/{N}` | 初始化开始后双方交换的 JSON-RPC 请求、响应和通知。 |

<span id="mcp-服务器订阅"></span>

<span id="mcp-服务器发布"></span>

### 服务器订阅和发布

| 操作 | 主题和选项 |
| --- | --- |
| 订阅 | 自身的控制主题，各初始化客户端的能力通知和在线状态主题，以及与各客户端通信的 RPC 主题。订阅 RPC 主题时启用 **No Local**。 |
| 发布 | 自身的能力通知主题和在线状态主题，以及与客户端通信的 RPC 主题。在线状态消息需保留。 |

服务器应将遗嘱主题设为自己的在线状态主题，载荷留空并启用 **Will Retain**。不保留的空消息只能通知当前订阅者，后续订阅者仍会收到原来的在线保留消息。

<span id="mcp-客户端订阅"></span>

<span id="mcp-客户端发布"></span>

### 客户端订阅和发布

| 操作 | 主题和选项 |
| --- | --- |
| 订阅以发现服务 | `$mcp-server/presence/+/{server-name-filter}`。 |
| 订阅指定实例的消息 | `$mcp-server/capability/{S}/{server-name-filter}` 和 `$mcp-rpc/{C}/{S}/{server-name-filter}`。订阅 RPC 主题时启用 **No Local**。尽量使用选定的服务名称缩小订阅范围。 |
| 发布 | 所选服务器的控制主题、自身的能力通知和在线状态主题，以及与所选服务器通信的 RPC 主题。 |

客户端的遗嘱消息载荷请参见[断开连接和清理会话](#断开连接和清理会话)。

<span id="服务发现"></span>

<span id="服务注册"></span>

## 注册和发现服务

服务器就绪后，向自己的在线状态主题发布保留的 `notifications/server/online` 消息。尽量精简服务发现元数据，初始化后再调用相应的 MCP 列表方法获取完整的工具、资源和提示词列表。

```json
{
  "jsonrpc": "2.0",
  "method": "notifications/server/online",
  "params": {
    "server_name": "devices/light",
    "description": "Read and change a light's state.",
    "meta": {}
  }
}
```

可选的 `meta.rbac.roles` 可包含角色名称 `name`、描述 `description`、允许的方法 `allowed_methods`、工具 `allowed_tools` 和资源 `allowed_resources`。仅声明角色不会自动授予或拒绝权限。

例如，车辆服务可以在 `meta` 中声明以下角色。

```json
{
  "rbac": {
    "roles": [
      {
        "name": "admin",
        "description": "管理员角色，拥有全部权限",
        "allowed_methods": [
          "notifications/initialized",
          "ping",
          "tools/list",
          "tools/call",
          "resources/list",
          "resources/read",
          "resources/subscribe",
          "resources/unsubscribe"
        ],
        "allowed_tools": "all",
        "allowed_resources": "all"
      },
      {
        "name": "user",
        "description": "普通用户角色，权限有限",
        "allowed_methods": [
          "notifications/initialized",
          "ping",
          "tools/list",
          "tools/call",
          "resources/list",
          "resources/read"
        ],
        "allowed_tools": [
          "get_vehicle_status",
          "get_vehicle_location"
        ],
        "allowed_resources": [
          "file:///vehicle/telemetry.data"
        ]
      }
    ]
  }
}
```

例如，要发现灯具，可订阅 `$mcp-server/presence/+/devices/light`，并将 RPC 权限限制在 `$mcp-rpc/{C}/{S}/devices/light`。

<span id="服务注销"></span>

上述 Python SDK 从主题中获取服务名称，载荷中省略 `server_name`。客户端按服务名称记录在线实例，收到空载荷后只移除对应实例，同一服务的其他实例仍可用。服务器正常断开前，应向原在线状态主题发布空载荷的**保留消息**注销服务。异常断开时由遗嘱消息完成清理。

<div style="max-width: 1254px; aspect-ratio: 1254 / 817; margin-inline: auto;">

```mermaid
sequenceDiagram
    participant MCP_Server as MCP 服务器
    participant MQTT_Broker as MQTT Broker
    participant MCP_Client as MCP 客户端

    MCP_Server ->> MQTT_Broker: 注册服务<br/>主题: $mcp-server/presence/{server-id}/{server-name}<br/>Retain: True
    Note right of MQTT_Broker: 存储保留消息

    MCP_Client ->> MQTT_Broker: 订阅服务<br/>主题过滤器: $mcp-server/presence/+/{server-name-filter}

    MQTT_Broker ->> MCP_Client: 服务描述<br/>主题: $mcp-server/presence/{server-id}/{server-name}<br/>负载: "notifications/server/online"
    Note left of MCP_Client: 记录 server-id

    MCP_Server ->> MQTT_Broker: 注销服务<br/>主题: $mcp-server/presence/{server-id}/{server-name}<br/>Retain: True<br/>负载: 空
    Note right of MQTT_Broker: 清除保留消息

    MQTT_Broker ->> MCP_Client: 服务描述<br/>主题: $mcp-server/presence/{server-id}/{server-name}<br/>负载: 空
    Note left of MCP_Client: 移除 server-id
```

</div>

<span id="初始化"></span>

## 初始化会话

1. 客户端选择实例，订阅 RPC 主题和服务器能力通知主题。订阅 RPC 主题时启用 No Local，等待订阅成功确认。
2. 客户端向服务器控制主题发送 `initialize` 请求，包含 JSON-RPC 请求 ID、支持的协议版本、客户端能力和实现信息。
3. 服务器在响应前订阅对应的 RPC 主题，以及客户端的能力通知和在线状态主题。
4. 服务器通过 RPC 主题发送响应，其中包含与请求相同的 ID、协议版本、服务器能力和服务器信息。如果服务器支持客户端请求的版本，必须返回该版本，否则必须返回自己支持的另一个版本。
5. 如果客户端不支持服务器返回的版本，应断开连接。否则，客户端确认服务器能力后，向 RPC 主题发送 `notifications/initialized`。后续操作只能使用双方协商的能力。

<div style="max-width: 765px; aspect-ratio: 765 / 619; margin-inline: auto;">

```mermaid
sequenceDiagram
    participant MCP_Client as MCP 客户端
    participant MCP_Server as MCP 服务器

    Note right of MCP_Client: 订阅服务器 RPC 主题
    MCP_Client ->> MCP_Server: 初始化请求<br/>主题: $mcp-server/{server-id}/{server-name}
    Note left of MCP_Server: 订阅客户端 RPC 主题
    MCP_Server ->> MCP_Client: 初始化响应<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
    MCP_Client ->> MCP_Server: 已初始化通知<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
    MCP_Client ->> MCP_Server: RPC 请求/响应/通知<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
    MCP_Server ->> MCP_Client: RPC 请求/响应/通知<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
```

</div>

以下示例假设双方均支持 MCP `2025-06-18`。请根据实际支持的版本发送初始化请求。

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "method": "initialize",
  "params": {
    "protocolVersion": "2025-06-18",
    "capabilities": {},
    "clientInfo": {"name": "factory-client", "version": "1.0.0"}
  }
}
```

服务器响应示例：

```json
{
    "jsonrpc": "2.0",
    "id": 1,
    "result": {
        "protocolVersion": "2025-06-18",
        "capabilities": {
            "logging": {},
            "prompts": {
                "listChanged": true
            },
            "resources": {
                "subscribe": true,
                "listChanged": true
            },
            "tools": {
                "listChanged": true
            }
        },
        "serverInfo": {
            "name": "ExampleServer",
            "version": "1.0.0"
        }
    }
}
```

初始化完成通知不包含请求 ID。

```json
{"jsonrpc":"2.0","method":"notifications/initialized"}
```

MQTT 消息发布成功不代表初始化成功。调用工具前，请检查 JSON-RPC 响应和协议协商结果。有关版本协商及初始化期间允许发送的消息，详见 [MCP 生命周期](https://modelcontextprotocol.io/specification/2025-06-18/basic/lifecycle)。

<span id="能力列表变更"></span>

## 能力变更和资源更新

服务器使用 `$mcp-server/capability/{S}/{N}`，客户端使用 `$mcp-client/capability/{C}`。收到 `notifications/tools/list_changed`、`notifications/prompts/list_changed`、`notifications/resources/list_changed` 或 `notifications/roots/list_changed` 后，通过 RPC 刷新相应的缓存列表。

<div style="max-width: 765px; aspect-ratio: 765 / 629; margin-inline: auto;">

```mermaid

sequenceDiagram
    participant MCP_Client as MCP 客户端
    participant MCP_Server as MCP 服务器

    Note right of MCP_Client: 客户端订阅服务器能力变更主题
    MCP_Client ->> MCP_Server: 初始化

    Note left of MCP_Server: 服务器订阅客户端能力变更主题
    MCP_Server ->> MCP_Client: 初始化响应
    MCP_Client ->> MCP_Server: 已初始化

    MCP_Server -->> MCP_Client: 能力列表变更<br/>主题: $mcp-server/capability/{server-id}/{server-name}

    MCP_Client ->> MCP_Server: 获取能力列表<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}

    MCP_Server -->> MCP_Client: 能力列表响应<br/>$mcp-rpc/{mcp-client-id}/{server-id}/{server-name}
```

</div>

<span id="资源更新"></span>

订阅资源前，先确认双方已协商支持该能力，再调用 `resources/subscribe` 订阅指定 URI。仅订阅 MQTT 能力通知主题无法代替 MCP 资源订阅请求。客户端收到 `notifications/resources/updated` 后，根据通知中的 URI 调用 `resources/read` 获取最新值。不再需要时，调用 `resources/unsubscribe` 取消订阅。

<div style="max-width: 765px; aspect-ratio: 765 / 850; margin-inline: auto;">

```mermaid

sequenceDiagram
    participant MCP_Client as MCP 客户端
    participant MCP_Server as MCP 服务器

    MCP_Client ->> MCP_Server: 初始化
    MCP_Server ->> MCP_Client: 初始化响应
    Note right of MCP_Client: 客户端订阅服务器资源更新主题
    MCP_Client ->> MCP_Server: 已初始化

    MCP_Client ->> MCP_Server: 获取资源列表<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}

    MCP_Server -->> MCP_Client: 资源列表响应<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URIs: [{resource-uri}, {resource-uri}, ...]

    MCP_Client ->> MCP_Server: resources/subscribe ({resource-uri})
    MCP_Server -->> MCP_Client: 资源更新通知<br/>主题: $mcp-server/capability/{server-id}/{server-name}<br/>URI: {resource-uri}

    MCP_Client ->> MCP_Server: 读取资源<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: {resource-uri}

    MCP_Server -->> MCP_Client: 读取资源响应<br/>主题: $mcp-rpc/{mcp-client-id}/{server-id}/{server-name}<br/>URI: {resource-uri}
```

</div>

<span id="关闭流程"></span>

<span id="服务器断开"></span>

<span id="客户端断开"></span>

## 断开连接和清理会话

```json
{"jsonrpc":"2.0","method":"notifications/disconnected"}
```

| 事件 | 清理操作 |
| --- | --- |
| 服务器断开连接 | 正常断开前清除在线保留消息。为异常断开配置空载荷的保留遗嘱消息。客户端移除该实例及其会话。 |
| 服务器仅结束一个 MCP 会话 | 向对应的 RPC 主题发送断开通知，取消订阅该客户端的能力通知、在线状态和 RPC 主题。 |
| 客户端断开连接 | 正常断开前向自身的在线状态主题发送断开通知。将相同的通知设为遗嘱消息，以便异常断开时发送。服务器清理该客户端的订阅和会话。 |
| 客户端仅结束一个 MCP 会话 | 向对应的 RPC 主题发送断开通知，再取消订阅相应的服务器能力通知和 RPC 主题。 |

服务器下线后，客户端从缓存中移除该实例，并取消订阅对应的能力通知和 RPC 主题。如需继续操作，请选择另一个有权访问的实例并重新初始化。可能改变设备状态的工具调用超时后，请先核实结果再重试。

<span id="健康检查"></span>

<span id="超时设置"></span>

## 健康检查和超时设置

MQTT 保活机制检查连接是否正常，MCP `ping` 检查应用是否响应。请为所有请求设置超时，避免长期占用资源。

根据传输规范，如果客户端未在规定时间内收到服务器的 `ping` 响应，必须向 `$mcp-client/presence/{C}` 发送 `notifications/disconnected`，然后断开 MQTT 连接。这会结束共用该连接的所有 MCP 会话。重新连接后，请逐一初始化仍需使用的会话。

下表列出传输规范建议的超时时间。实际超时时间取决于 SDK 和应用配置。

| 超时时间 | 请求 |
| --- | --- |
| 10 秒 | `ping` |
| 30 秒 | `initialize`, `roots/list`, `resources/list`, `resources/read`, `resources/templates/list`, `resources/subscribe`, `tools/list`, `prompts/list`, `prompts/get`, `logging/setLevel` |
| 60 秒 | `tools/call`, `sampling/createMessage`, `completion/complete` |

进度通知无需等待响应，但仍应为原请求设置总时限。请根据 [MCP ping 机制](https://modelcontextprotocol.io/specification/2025-06-18/basic/utilities/ping)和 SDK 超时设置决定何时结束无响应的会话。

<span id="错误处理"></span>

## 排查协议错误

| 现象 | 检查项 |
| --- | --- |
| 未发现服务 | 在线状态主题、保留标志、服务名称过滤器、MQTT 权限和服务器就绪状态。 |
| 初始化超时 | 发送请求前是否已收到订阅确认，控制和 RPC 主题是否匹配，发送方属性是否齐全，请求 ID 是否一致。 |
| 收到自己发布的请求 | 订阅 RPC 主题时是否启用了 No Local。 |
| 协议或能力不兼容 | 检查客户端是否支持服务器返回的版本，以及双方是否已协商支持所需的能力。 |
| 服务器下线后仍可被发现 | 空载荷消息或遗嘱消息是否设置了保留标志，主题是否与注册时完全一致。 |
| 设备已执行操作但调用超时 | 重试前检查应用状态或幂等记录。消息送达无法保证操作只执行一次。 |

协议版本不兼容时，客户端可能收到以下错误响应：

```json
{
    "jsonrpc": "2.0",
    "id": 1,
    "error": {
        "code": -32602,
        "message": "不支持的协议版本",
        "data": {
            "supported": ["2025-03-26"],
            "requested": "1.0.0"
        }
    }
}
```

排查问题时，请记录双方的 MQTT 客户端 ID、服务名称、RPC 主题、协商的协议版本、请求 ID 和时间戳。隐去凭据和敏感的工具参数。
