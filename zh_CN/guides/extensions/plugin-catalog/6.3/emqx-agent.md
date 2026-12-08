# MQTT Agent

MQTT Agent 是 EMQX 的 MQTT 原生 AI 编排插件。它利用 EMQX 的连接能力响应客户端事件，并触发相应的 AI 工作流。

该插件面向无人值守的自动化场景，可处理大量设备和并发工作流，限制对外部系统的访问，并支持审计工具调用。

该插件将消息代理、API 网关、无服务器运行时、AI 服务、工作流引擎和集成平台的相关能力整合到同一个 MQTT 原生运行时中。

以下三项基础能力可通过 MQTT 主题组合使用：

- **工具（Tools）**：可复用、经过 Schema 校验的能力，用于 MQTT 发布、MQTT 请求/响应、HTTP 调用、数据库查询等。
- **会话（Sessions）**：通过 MQTT 主题路由的可寻址 LLM 对话。会话是上下文的保存者：它保存对话历史、待处理事件、排队中的请求、工具调用状态以及用量计数。
- **流水线（Pipelines）**：事件触发的工作流实例，编排工具与会话的调用以处理 MQTT 事件。

联网设备产生的事件可以在 EMQX 中直接触发安全的 AI 工作流。LLM 只能看到被授权的工具，工具可以限定主题与资源边界，会话可以跟踪用量，流水线可以借助 OTP 的故障隔离能力在 EMQX 中大规模运行。

## 能力概览

- **将 AI 引入 MQTT 运维场景**：连接设备产生的事件可以直接触发模型辅助的决策、信息补全、检测、分类以及后续动作。
- **让自动化贴近 Broker**：工作流运行在 MQTT 连接、路由、授权边界与运维遥测已经具备的位置。
- **限定 AI 的可执行范围**：LLM 只能获得被授权的工具，且每个工具都可以被限定在特定的主题、端点、数据库或流上。
- **应对机器规模的事件流**：该能力面向大量设备与大量并发工作流设计，而非面向单一的人类聊天会话。

## MQTT Agent 接口

MQTT Agent 使用 MQTT 主题来提供功能。Agent 相关主题使用 `$` 前缀，因此它们属于 MQTT 系统主题，不会被普通的 `#` 订阅匹配到。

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

### 图像处理机制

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

启用 `autodiscover_images` 后，工具回复的 `response` 对象中会包含脱敏后的结果以及提取出的附件：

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

元工具允许构建用于修改 Agent 配置本身的流水线。它们本质上也是普通工具，但通常只暴露给受信任的构建类工作流。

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

## 流水线

一个流水线定义包含一个 ID、一个 MQTT 触发条件以及若干有序步骤。当一条到来的 MQTT 消息匹配触发主题过滤器时，MQTT Agent 会启动一个流水线实例，该消息会作为流水线上下文中的 `$.event` 提供给该实例。

流水线的触发主题是普通的 MQTT 主题过滤器，匹配 `$evt/...` 事件主题，例如：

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

流水线是单轮处理器：一个触发事件创建一个流水线实例，该实例针对这一事件协调有序的工作，发布完成或失败结果，然后终止。它不是一个长时间运行、面向人类的 Agent 循环。

这是有意为之的设计。面向人类的 Agent 通常依赖人类不断向主会话中补充带反馈的提示，因此以轮次为单位的对话是其天然的外层模型。而 MQTT Agent 面向的是无人值守场景：事件来自设备、Broker 钩子、订阅、规则、外部系统及其他自动化来源，没有单一的人类对话需要维系。取而代之，流水线负责处理单个事件，会话在需要时提供 LLM 层面的连续性，而 `kv_*` 或 `stream_*` 工具则在多个事件之间提供显式的工作流记忆。

流水线可以处于激活或草稿状态；草稿流水线会被保存，但在被激活前不会运行。

### LLM 步骤的键表达式

为了模拟多轮对话，仍然可以在 `llm_loop` 步骤中使用持久化的 LLM 会话。此时，该步骤会为每个流水线实例使用由该步骤的 _键表达式（key expression）_ 所决定的会话标识符。通过使用不同的键表达式，可以按 `clientid`、主题或其他条件各自维护独立的会话。

## 管理入口

主管理界面通过插件 API 网关提供：

```text
/api/v5/plugin_api/emqx_agent/ui
```

其他页面：

```text
/api/v5/plugin_api/emqx_agent/builder/ui
/api/v5/plugin_api/emqx_agent/apple-box/ui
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

该插件包含两个浏览器端演示：

- **Pipeline Builder**（位于 `/builder/ui`）：一个聊天式界面，用于构建事件驱动的 AI 工作流。
- **Apple Box Conveyor**（位于 `/apple-box/ui`）：一个模拟苹果箱质检流程的 MQTT/AI 工作流演示。

在 EMQX 启动并启用该插件后，从代码仓库根目录预置演示资源。两个演示都需要一个兼容 OpenAI 的 API Key：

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

预置 Apple Box Conveyor 演示：

```bash
python3 plugins/emqx_agent/demo_apple_box_init.py
```

该脚本会创建 `apple-inspector` AI provider、PostgreSQL 连接、apple-box 相关工具、数据库表，以及处于激活状态的 `apple-box-inspection` 流水线。在以下地址打开界面：

```text
/api/v5/plugin_api/emqx_agent/apple-box/ui
```

预置 Pipeline Builder 演示：

```bash
python3 plugins/emqx_agent/demo_builder_init.py
```

该脚本会创建 builder AI provider、PostgreSQL 连接、builder 相关元工具、回复工具、数据库表，以及处于激活状态的 `pipeline-builder` 流水线。在以下地址打开界面：

```text
/api/v5/plugin_api/emqx_agent/builder/ui
```

Apple Box 初始化脚本会重新创建其具名演示资源。Pipeline Builder 初始化脚本和清理脚本会删除所有已配置的 Agent 流水线、工具和连接，包括与演示无关的资源。运行清理脚本：

```bash
python3 plugins/emqx_agent/demo_teardown.py
```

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

<!-- PLUGIN-DOWNLOADS:END -->
