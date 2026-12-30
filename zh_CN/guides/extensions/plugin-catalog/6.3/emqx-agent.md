# MQTT Agent

MQTT Agent 是运行在 EMQX Broker 内的插件。发布到 `$evt/` 主题下的消息匹配触发过滤器时，插件会启动相应的工作流。例如，产线上报待检事件后，工作流可以获取质检数据，交给大语言模型（LLM）判断，再发布或保存结果。

- **流水线（Pipeline）**定义触发条件和步骤顺序。每条匹配的事件都会启动一个流水线实例。
- **工具（Tool）**执行具体操作，例如发布 MQTT 消息、向设备请求响应、调用 HTTP 接口或查询数据库。工具通过 Schema 约束输入，并可通过配置限定可访问的主题或资源。
- **会话（Session）**管理模型交互的历史和状态。需要模型判断时，使用 `llm_loop` 步骤。执行预定义的操作时，使用 `call_tool` 步骤。只使用 `call_tool` 的工作流无需配置模型提供方。

## 能力概览

流水线适合执行图像检测、事件分类、消息补全或告警发布等无人值守任务。工作流在 EMQX 内运行，可利用已有的 MQTT 连接、路由、授权和遥测能力。流水线实例使用 OTP 进行故障隔离，会话可以跟踪模型用量。

## MQTT 访问控制

启用 MQTT Agent 前，请配置 MQTT 认证和授权。请在授权规则中默认拒绝客户端向匹配 `$evt/#`、`$cap/#`、`$sess/#` 或 `$pipe/#` 的主题发布消息，也拒绝客户端订阅这些主题。`$` 前缀影响通配符匹配，本身不限制访问。

仅向已认证的客户端授予所需权限。例如，只允许设备向对应的流水线触发主题发布消息。工具响应、会话输出和流水线事件主题应对 MQTT 客户端保持只读。有关 ACL 规则示例，请参阅[插件 README](https://github.com/emqx/emqx/blob/dev-63/plugins/emqx_agent/README.md#mqtt-access-control-acl)。

## 快速开始

创建一条流水线，在收到设备完成事件后，将 `processed` 发布到 `demo/agent/result/done`。本示例使用固定的结果消息，无需 LLM 或数据库即可验证完整流程。

### 安装并启动插件

准备一个已启用[插件框架](../../plugins.md)的 EMQX 企业版 6.3 测试环境。从[下载](#下载)获取与 EMQX 版本对应的插件包，并[安装和启动插件](../../plugin-management.md)。插件管理界面与 EMQX Dashboard 使用相同的主机和端口，路径为 `/api/v5/plugin_api/emqx_agent/ui`。

以下步骤使用插件 API 和 [MQTTX CLI](https://mqttx.app/cli)。请使用有权管理工具和流水线的 [EMQX API 密钥](../../../api.md#创建-api-密钥)，并将示例中的主机、端口和凭据替换为实际值。

配置 [MQTT 访问控制](#mqtt-访问控制)后，允许测试客户端向 `$evt/device/device001/done` 发布消息，并订阅 `demo/agent/result/done`。如需查看流水线生命周期事件，再允许客户端订阅 `$pipe/device-done-demo/inst/+/events`。

### 创建工具和流水线

工具将配置中的前缀 `demo/agent/result/` 与流水线传入的主题后缀拼接成发布主题。工具的负载 Schema 接受字符串。执行以下请求创建工具。

```bash
curl --fail-with-body -u '<api_key>:<api_secret>' \
  -X POST 'http://127.0.0.1:18083/api/v5/plugin_api/emqx_agent/tools' \
  -H 'Content-Type: application/json' \
  -d '{
  "type": "message__publish",
  "id": "notify-done",
  "desc": "Publish a completion notice",
  "topic_prefix": "demo/agent/result/",
  "payload_schema": "{\"type\":\"string\"}"
}'
```

创建并启用一条流水线，触发过滤器为 `$evt/device/+/done`。流水线只有一步，调用 `message__publish@notify-done`，传入主题后缀 `done` 和负载 `processed`。

```bash
curl --fail-with-body -u '<api_key>:<api_secret>' \
  -X POST 'http://127.0.0.1:18083/api/v5/plugin_api/emqx_agent/pipelines' \
  -H 'Content-Type: application/json' \
  -d '{
  "pipeline_id": "device-done-demo",
  "active": true,
  "trigger": {
    "topic": "$evt/device/+/done"
  },
  "steps": [
    {
      "id": "notify",
      "type": "call_tool",
      "tool": "message__publish@notify-done",
      "args": {
        "topic": "done",
        "payload": "processed"
      },
      "result_path": "$.notify_result"
    }
  ]
}'
```

### 发送测试事件并验证结果

订阅结果主题，并保持订阅客户端运行。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -t 'demo/agent/result/done' -v
```

在另一个终端发布 `device001` 的完成事件。如果监听器要求认证或 TLS，请在两条 MQTTX 命令中添加相应选项。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -t '$evt/device/device001/done' \
  -m '{"device_id":"device001"}'
```

订阅客户端会在 `demo/agent/result/done` 收到 `processed`。如需查看流水线是完成还是失败，可在再次发送测试事件前订阅 `$pipe/device-done-demo/inst/+/events`。该过滤器匹配示例流水线所有实例的生命周期事件。

## 添加模型步骤

当处理结果需要根据数据内容判断时，可配置 AI 提供方，并在流水线中添加 `llm_loop` 步骤。选择提供方和模型，在步骤指令中描述任务，并传入模型要处理的数据。只选择模型完成任务所需的工具。流水线可将模型输出传给后续步骤，例如写入数据库或发布 MQTT 消息。带模型和 PostgreSQL 的完整示例见[演示页面](#演示页面)中的 Apple Box Conveyor。

## MQTT Agent 接口

MQTT Agent 使用 MQTT 主题来提供功能。Agent 相关主题使用 `$` 前缀，因此它们属于 MQTT 系统主题，不会被普通的 `#` 订阅匹配到。

## 流水线

流水线定义包含 ID、MQTT 触发条件和按顺序执行的步骤。对于每条已激活的流水线，当 `$evt/` 下的消息匹配其触发过滤器时，插件会启动一个新的流水线实例。插件将消息负载解析为 JSON，并通过 `$.event` 提供解析结果。解析失败时，`$.event` 为空对象。

例如，以下触发过滤器匹配多个设备上报的完成事件：

```text
$evt/device/+/done
```

流水线生命周期事件会以 JSON 形式发布到：

```text
$pipe/<pipeline_id>/inst/<iid>/events
```

从 EMQX 6.3.4 起，MQTT Agent 使用 128 位随机值生成流水线实例 ID（`iid`）和流水线发起的工具请求 ID（`req_id`）。两者的前缀分别为 `inst-` 和 `preq-`，后接 32 个小写十六进制字符。关联事件和工具调用时，请直接使用这些 ID 的完整值，避免依赖其内部格式。

支持的步骤类型：

- `call_tool`：调用一个工具（例如 MQTT 发布、HTTP、PostgreSQL、KV 或流存储），并将其结果写入上下文。
- `llm_loop`：将工作发送给一个会话，将选定的工具作为 LLM 工具暴露出去，并在会话返回结果时保存最终结果或结构化结果。
- `break`：根据上下文中的某个值提前终止流水线。

### LLM 工具名称

从 EMQX 6.3.4 起，同一个 `llm_loop` 步骤中的不同工具引用必须生成不同的 LLM 工具名称。MQTT Agent 将 `type@id` 中除 ASCII 字母、数字、`_` 和 `-` 之外的每个字节替换为 `_`。结果超过 64 个字符时，仅保留最后 64 个字符。

已保存的流水线可能正常加载，但如果某个 `llm_loop` 步骤存在工具名称冲突，执行到该步骤时流水线会失败。升级前，请检查现有步骤是否存在冲突，并选择转换后仍能区分的工具 ID。

### 流水线上下文

流水线上下文是一个在同一流水线实例的所有步骤间共享的、以二进制为键的映射。它以 `{event: event_payload}` 起始。步骤输入可以使用类似 JSONPath 的字符串（例如 `$.event.device_id` 或 `$.inspection.status`）引用先前的值；步骤输出则通过该步骤设置的 `result_path` 写入，例如 `$.inspection`。

### 流水线逻辑

流水线实例处理完事件后，会发布完成或失败事件并退出。要在多次事件之间保留模型对话历史，可使用持久[会话](#会话)。要跨事件保存工作流数据，可使用 `kv__*` 或 `stream__*` 工具。

草稿流水线会被保存，激活后才会运行。

### LLM 步骤的键表达式

为了模拟多轮对话，仍然可以在 `llm_loop` 步骤中使用持久化的 LLM 会话。此时，该步骤会为每个流水线实例使用由该步骤的 _键表达式（key expression）_ 所决定的会话标识符。通过使用不同的键表达式，可以按 `clientid`、主题或其他条件各自维护独立的会话。

## 工具

工具是受限的动作，可以直接被流水线的某一步骤使用，也可以提供给流水线中 LLM 步骤使用。

工具通过类型和 ID 进行寻址：`type@id`。类型标识工具的具体实现，例如发起一次 HTTP 请求或执行一次数据库查询；`id` 标识该工具的一组已配置的选项与限制。

### 工具主题

工具调用是一次 MQTT 请求/响应交换。调用方将 JSON 请求发布到工具实例的请求主题（`$cap/<type>/<tool_id>/request/<req_id>`），并在对应的响应主题（`$cap/<type>/<tool_id>/response/<req_id>`）上等待 JSON 响应。

从 EMQX 6.3.4（MQTT Agent 1.0.4）起，构造请求和响应主题时，需分别对 `type`、`tool_id` 和 `req_id` 进行百分号编码。ASCII 字母、数字和 `-._~` 保持原样，其他 UTF-8 字节均编码为 `%` 加两位大写十六进制数字。例如，`/` 编码为 `%2F`，`:` 编码为 `%3A`，`%` 编码为 `%25`，空格编码为 `%20`。JSON 负载中的值保持原样。

假设 `message__publish` 工具的 ID 配置为 `a/b`，调用该工具时使用的请求 ID 为 `req-42`。

- 请求主题：`$cap/message__publish/a%2Fb/request/req-42`
- 响应主题：`$cap/message__publish/a%2Fb/response/req-42`

插件会忽略编码不符合上述规则或包含额外层级的请求主题，且不会返回响应。升级前，请更新外部调用方使用的发布主题和响应订阅，以及精确匹配这些主题的 ACL 规则。下方的 `message__publish@alerts` 示例仍然适用，因为这三个值都只包含无需编码的字符。

工具会解码请求负载，依据工具的输入 Schema 校验 `args` 字段，执行相应动作，并将结果发布到带有相同 `req_id` 的响应主题上。

例如，以请求 ID `req-42` 调用 `message__publish@alerts` 时使用：

- 请求主题为 `$cap/message__publish/alerts/request/req-42`
- 响应主题为 `$cap/message__publish/alerts/response/req-42`

假设 `alerts` 实例配置了主题前缀 `factory/line-1/alerts/`，且其负载 Schema 接受以下对象。调用方将以下请求负载发布到请求主题：

```jsonc
// PUBLISH $cap/message__publish/alerts/request/req-42
{
  "args": {
    "topic": "temperature",
    "payload": {"severity": "warning", "reason": "temperature_high"}
  },
  "iid": "pipeline-instance-id",
  "sid": "session-id",
  "trace_id": "trace-id"
}
```

发布该 MQTT 消息后，工具会将以下响应负载发布到响应主题：

```jsonc
// PUBLISH $cap/message__publish/alerts/response/req-42
{
  "req_id": "req-42",
  "trace_id": "trace-id",
  "iid": "pipeline-instance-id",
  "sid": "session-id",
  "tool": {"type": "message__publish", "id": "alerts"},
  "response": {
    "status": "ok",
    "result": {"topic": "factory/line-1/alerts/temperature"}
  }
}
```

### 类型、实例与上下文

工具类型是通用的实现。工具 ID 是该实现的一个已配置实例。该实例携带一个上下文：调用方在调用时无法更改的固定配置。

例如，`postgresql__query` 是一个通用的 PostgreSQL 查询执行器。就其本身而言，它只知道如何渲染 SQL 参数、通过一个 EMQX PostgreSQL 连接运行预置查询并返回行数据。而一个已配置的实例会将其收窄为一个更具体的能力：

```json
{
  "type": "postgresql__query",
  "id": "orders_by_device",
  "desc": "Read recent orders for one device",
  "resource": "pg-main",
  "query": "select id, status, created_at from orders where device_id = ${device_id} order by created_at desc limit 10"
}
```

这会创建工具引用 `postgresql__query@orders_by_device`。流水线或 LLM 步骤可以携带 `{"device_id": "dev-001"}` 调用该引用，但不能选择其他数据库连接、执行任意 SQL、移除 `where` 子句或修改 `limit`。这些固定的部分保存在与 `orders_by_device` 关联的实例上下文中。

其他工具类型也遵循同样的模式：`message__publish` 实例固定了发布边界，`http` 实例固定了端点形态，stream 或 KV 实例固定了存储目标。

### 内置工具类型

| 工具类型 | 用途 |
|---|---|
| `message__publish` | 在配置的主题前缀下发布 MQTT 消息。 |
| `message__request` | 发送 MQTT 5 请求/响应消息并等待响应。 |
| `http` | 使用 Schema 定义的输入调用外部 HTTP 端点。 |
| `image__fetch` | 根据配置的基础 URL 校验图像 URL，并将其作为附件传递给模型。插件不会发起 HTTP 请求。 |
| `postgresql__query` | 通过已配置的连接执行带参数的 PostgreSQL 查询。 |
| `stream__write` | 向 EMQX 流写入带键数据。 |
| `stream__read` | 从 EMQX 流读取带键数据。 |
| `stream__del` | 删除带键数据或清空一个 EMQX 流。 |
| `kv__write` | 向 EMQX 的 last-value 流写入一条键值数据。 |
| `kv__read` | 从 EMQX 的 last-value 流读取一条键值数据。 |
| `kv__read_all` | 从 EMQX 的 last-value 流读取全部键值数据。 |
| `kv__del` | 从 EMQX 的 last-value 流删除一条键值数据。 |
| `kv__clear` | 清空 EMQX 的 last-value 流中的全部键值数据。 |

### 为 `message__request` 响应端授权

`message__request` 工具向设备或服务发送 MQTT 5 请求。响应端必须将回复发布到 MQTT 5 请求中 `Response Topic` 属性指定的主题。MQTT Agent 再通过[工具响应主题](#工具主题)向调用方返回工具执行结果。

从 EMQX 6.3.4 起，MQTT Agent 为每个响应主题生成一个 128 位随机值 `<nonce>`。要按组授予响应主题的发布权限，可在插件界面填写 **Response topic scope (optional)**，或在工具配置中设置 `response_topic_scope`。

为响应端授予请求主题的订阅权限和响应主题的发布权限。响应主题及其所需的发布权限取决于作用域。

- **作用域为空（默认）：** 响应主题为 `$cap/mqtt_response/<nonce>`。授予 `$cap/mqtt_response/+` 的发布权限，该过滤器只匹配未设置作用域的响应主题。
- **指定作用域：** 以 `foo/bar` 为例，响应主题为 `$cap/mqtt_response/foo/bar/<nonce>`。授予 `$cap/mqtt_response/foo/bar/+` 的发布权限。使用同一作用域的工具共享对应的发布权限。

作用域的每个主题层级都不能为空，不能包含 MQTT 通配符（`+` 和 `#`）或 NUL 字符，也不能以空白字符开头或结尾。生成的主题必须是有效的 MQTT 主题名。

::: warning 重要提示
升级至 EMQX 6.3.4 前，请先为响应端授予相应 `$cap/mqtt_response/` 主题的发布权限。请在所有节点完成升级且在途请求全部结束后，再移除原有的 `$cap/tmp/response/+` 授权规则。已按 MQTT 5 Response Topic 属性指定的确切主题发布响应的响应端无需修改代码。
:::

### 图像提取

`http` 和 `message__request` 工具可以从工具响应中提取图像，以便安全地将多模态数据传递给 LLM。兼容 OpenAI 的 API 不接受直接嵌入在工具响应消息中的图像，因此 Agent 会将负载中提取出的图像替换为 `Image <id>` 占位符，并将图像数据作为独立的附件返回。

图像提取支持两种模式：

- `autodiscover_images`：扫描响应负载，查找 `data:image/...;base64,...` 形式的值。
- `images`：使用如 `.image_url` 或 `.`（表示根值）这样的路径显式指定图像位置。

当 HTTP 工具使用 `payload_type: "binary"`，且响应的内容类型为图像媒体类型（例如 `image/png`）时，也可以提取二进制图像响应。

#### 自动发现示例

假设一个 HTTP 工具返回如下包含内联 data URI 的 JSON：

```json
{
  "inspection_status": "accepted",
  "image_url": "data:image/png;base64,iVBORw0KGgoAAA...",
  "comment": "front camera frame"
}
```

启用 `autodiscover_images` 后，工具回复的 `response` 对象中会包含将图像替换为占位符后的结果，以及提取出的附件：

```json
{
  "status": "ok",
  "result": {
    "body": {
      "inspection_status": "accepted",
      "image_url": "Image .image_url",
      "comment": "front camera frame"
    },
    "status_code": 200,
    "headers": {"content-type": "application/json"}
  },
  "attachments": [
    {
      "id": ".image_url",
      "type": "image",
      "mime_type": "image/png",
      "data": "iVBORw0KGgoAAA..."
    }
  ]
}
```

移除 `attachments` 后的响应会作为工具响应传递给 LLM，`attachments` 则作为额外的多模态数据传递。

#### 显式路径示例

如果响应中有多个类似图像的字段，可以只配置需要模型检查的那一个：

```json
{
  "autodiscover_images": false,
  "images": [".inspection.photo"]
}
```

对于以下响应：

```json
{
  "inspection": {
    "photo": "data:image/jpeg;base64,/9j/4AAQSk...",
    "thumbnail": "data:image/jpeg;base64,/9j/2wBD..."
  }
}
```

只有 `.inspection.photo` 会被提取；`thumbnail` 保持为普通的负载数据。完整的 `response` 对象如下：

```json
{
  "status": "ok",
  "result": {
    "body": {
      "inspection": {
        "photo": "Image .inspection.photo",
        "thumbnail": "data:image/jpeg;base64,/9j/2wBD..."
      }
    },
    "status_code": 200,
    "headers": {"content-type": "application/json"}
  },
  "attachments": [
    {
      "id": ".inspection.photo",
      "type": "image",
      "mime_type": "image/jpeg",
      "data": "/9j/4AAQSk..."
    }
  ]
}
```

#### 二进制响应示例

如果配置了 `payload_type: "binary"` 的 HTTP 工具收到以 `Content-Type: image/png` 返回的原始 PNG 字节，该二进制数据会被视为根 “value”：

```text
Content-Type: image/png

<raw PNG bytes>
```

根负载会被表示为 `Image .`，PNG 字节会作为独立附件返回：

```json
{
  "status": "ok",
  "result": {
    "body": "Image .",
    "status_code": 200,
    "headers": {"content-type": "image/png"}
  },
  "attachments": [
    {
      "id": ".",
      "type": "image",
      "mime_type": "image/png",
      "data": "iVBORw0KGgoAAA..."
    }
  ]
}
```

### 元工具（Meta-Tools）

受信任的工作流可以使用元工具管理工具和流水线等 Agent 资源。从 EMQX 6.3.4 起，元工具默认禁用。要使用元工具，请在插件配置中将 `enable_builder_tools` 设为 `true`。

- `agent__create_tool`
- `agent__update_tool`
- `agent__delete_tool`
- `agent__query_tools`
- `agent__create_pipeline`
- `agent__update_pipeline`
- `agent__delete_pipeline`
- `agent__query_pipelines`
- `agent__insert_pipeline_step`
- `agent__update_pipeline_step`
- `agent__delete_pipeline_step`
- `agent__query_providers`
- `agent__query_connections`

## 会话

会话是通过 MQTT 主题路由的可寻址 LLM 状态机。一个会话保存对话历史、待处理事件、排队中的请求、工具调用状态以及用量计数。

会话流量使用两种主题格式：

- `$sess/in/<sid>` 用于传输发往会话的入站帧。
- `$sess/out/<sid>` 用于传输来自会话的出站帧。

每个会话由 `sid`（会话 ID）标识。持久会话的 ID 由步骤的键表达式派生；非持久会话的 ID 由流水线实例和步骤派生。

从 EMQX 6.3.4 起，非持久会话 ID 使用专属前缀 `pipe-run-`。处理会话主题和帧时，请直接使用会话 ID 的完整值，避免依赖其内部格式。

`$sess/in/<sid>` 上的入站帧：

| 帧类型 | 用途 |
|---|---|
| `request` | 携带 provider、model、instructions、input、tools 及持久化设置，启动一次 LLM 处理。 |
| `tool_result` | 返回会话所请求的工具调用结果。 |
| `event` | 为下一轮 LLM 对话添加新的事件上下文。 |
| `stop` | 显式终止该会话。 |

`$sess/out/<sid>` 上的出站帧：

| 帧类型 | 用途 |
|---|---|
| `intermediate` | 在本轮结束前流式返回一个中间模型输出块。携带 `chunk_type`（例如 `content`）以及 `chunk` 中的数据块。 |
| `tool_request` | 请求等待中的流水线通过 `$cap/...` 调用一个工具。 |
| `final` | 结束当前这一轮 LLM 对话，返回结果及用量计数。 |
| `error` | 报告会话侧的失败，例如 provider 不可用或历史压缩出错。 |

每个出站帧都包含 `sid`、`iid`、`trace_id` 以及累计的 `usage`。模型的推理/思考数据块不会被发布或保留；内容数据块会以 `intermediate` 帧的形式发布。

启用持久化后，会话不会在 `final` 发布后终止，而是继续存在，可以接收后续请求，形成多轮对话。

## 管理入口

主管理界面通过插件 API 网关提供：

```text
/api/v5/plugin_api/emqx_agent/ui
```

同一管理入口也可以通过 `/api/v5/plugin_api/emqx_agent` 下的插件 API 路径访问：

| 路径 | 用途 |
|---|---|
| `/tools` | 列出并创建工具。 |
| `/tools/:type/:id` | 获取、更新或删除一个工具。 |
| `/tools/statuses` | 查看工具运行时协调状态。 |
| `/connections` | 列出并创建工具连接。 |
| `/connections/:id` | 获取、更新或删除一个连接。 |
| `/connections/:id/start` | 启用并协调一个连接。 |
| `/connections/:id/stop` | 停用并协调一个连接。 |
| `/connections/statuses` | 查看连接运行时状态。 |
| `/providers` | 列出已配置的 AI provider。 |
| `/pipelines` | 列出并创建流水线定义。 |
| `/pipelines/:id` | 获取、更新或删除一个流水线。 |

从 EMQX 6.3.4 起，插件 API 写入和整份配置更新都会拒绝重复的工具引用（`type@id`）、连接 ID 或流水线 ID，也会拒绝同一步骤中的 [LLM 工具名称冲突](#llm-工具名称)。

如果已保存的配置包含重复的工具引用、连接 ID 或流水线 ID，MQTT Agent 仍会加载配置，并对每个重复的标识符使用第一条配置。通过 API 查询该标识符时，也会返回同一条配置。请在保存配置变更前清理重复项。

## 演示页面

Apple Box Conveyor 演示如何使用 AI 工作流检查苹果箱。从 EMQX 6.3.4 起，演示以独立 HTML 文件的形式提供，位于 EMQX 源码仓库中。

请使用独立的测试实例，并确保插件已启动、PostgreSQL 数据库可访问且 MQTT WebSocket 监听器已启用。在 EMQX 源码仓库根目录启动本地服务器，提供演示页面。

```bash
python3 -m http.server 8000 --bind 127.0.0.1 --directory plugins/emqx_agent/examples
```

保持服务器运行。在另一个终端中进入源码仓库根目录，并设置兼容 OpenAI 的模型提供方的 API 密钥。

```bash
export OPENAI_API_KEY='sk-...'
```

可选的环境变量：

| 变量 | 默认值 | 用途 |
|---|---|---|
| `EMQX_BASE_URL` | `http://localhost:18083/api/v5/plugin_api/emqx_agent` | MQTT Agent 插件 API 的基础 URL。 |
| `EMQX_CORE_BASE_URL` | `http://localhost:18083/api/v5` | 用于 AI provider 管理的 EMQX 核心 API 基础 URL。 |
| `EMQX_API_CREDS` | `key:secret` | Basic Auth API 凭证。 |
| `OPENAI_BASE_URL` | `https://api.openai.com/v1` | 兼容 OpenAI 的 API 基础 URL。 |
| `OPENAI_MODEL` | 脚本各自的默认值 | 演示流水线使用的模型。 |
| `PGHOST`、`PGPORT`、`PGDATABASE`、`PGUSER`、`PGPASSWORD` | `pgsql`、`5432`、`mqtt`、`root`、`public` | 演示工具使用的 PostgreSQL 连接信息。 |

运行演示初始化脚本。

```bash
python3 plugins/emqx_agent/demo_apple_box_init.py
```

脚本会重新创建指定的演示资源，包括 `apple-inspector` AI 提供方、PostgreSQL 连接、工具、数据库表，以及已激活的 `apple-box-inspection` 流水线。

打开 [Apple Box Conveyor 页面](http://127.0.0.1:8000/apple-box.html)。将 **Broker WS** 设为 EMQX 的 MQTT WebSocket URL，然后点击 **Connect**。默认 URL 为 `ws://localhost:8083/mqtt`。

Pipeline Builder 的配置和演示清理步骤见[插件 README](https://github.com/emqx/emqx/blob/dev-63/plugins/emqx_agent/README.md#demo-pages)。

## 构建与测试

从代码仓库根目录构建该插件：

```bash
make plugin-emqx_agent
```

运行该插件的 Common Test 测试套件：

```bash
./scripts/ct/run.sh --app plugins/emqx_agent
```

上述命令不会将宿主机上的 API Key 环境变量传入容器，因此依赖 LLM 的演示测试套件会被跳过。要使用默认 provider 运行这些测试，请将 `OPENAI_API_KEY` 传入容器命令：

```bash
./scripts/ct/run.sh --app plugins/emqx_agent -- env OPENAI_API_KEY="$OPENAI_API_KEY" make plugins/emqx_agent-ct
```

使用其他 provider 时，还需传入 `EMQX_AGENT_TEST_LLM_PROVIDER` 及对应的 API Key。

## 开发

在节点中构建、安装、启用并启动该插件：

```bash
plugins/emqx_agent/script/start_dev.sh
```

管理界面可通过插件 API 网关访问：

```text
/api/v5/plugin_api/emqx_agent/ui
```

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## 下载

各 EMQX 版本对应的插件安装包：

| EMQX 版本 | 插件版本 | 安装包 |
|---|---|---|
| 6.3.0 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_agent-1.0.0.sha256)) |
| 6.3.1 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_agent-1.0.0.sha256)) |
| 6.3.2 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_agent-1.0.0.sha256)) |
| 6.3.3 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_agent-1.0.0.sha256)) |
| 6.3.4 | 1.0.4 | [emqx_agent-1.0.4.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_agent-1.0.4.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_agent-1.0.4.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
