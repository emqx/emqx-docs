# 升级到 EMQX 7.0 前删除旧版队列和消息流

本页介绍如何在 EMQX 6.1 上查找并删除旧版消息队列和 MQTT 消息流，以便之后升级到 EMQX 7.0。

旧版队列或消息流是指在 EMQX 6.1.1 之前创建的队列或消息流。当时队列和消息流没有自己的名称。客户端只能用 `$q/<topic_filter>` 订阅旧版队列，只能用 `$s/<offset>/<topic_filter>` 订阅旧版消息流。EMQX 7.0 移除了 `$q/` 和 `$s/` 前缀。请在升级到 EMQX 7.0 之前、客户端仍可使用这两个前缀时，完成本页中的步骤。

## 哪些集群受影响

如果集群仍有旧版队列或消息流，请在升级到 EMQX 7.0 前删除这些旧版记录。旧版队列可能创建于 EMQX 6.0.x 或 6.1.0，旧版消息流则创建于 EMQX 6.1.0。在 EMQX 6.1.1 或更高版本上，请按[查找旧版队列和消息流](#查找旧版队列和消息流)中的步骤检查是否存在名称以 `/` 开头的记录。

从 EMQX 6.1.1 或更高版本开始部署的集群没有旧版队列或消息流。EMQX 6.1.1 及更高版本不会创建新的旧版记录，即使客户端使用 `$q/` 前缀订阅也不会。

## 不清理就升级的后果

如果在存在旧版队列或消息流的情况下升级到 EMQX 7.0：

- 旧版记录及其存储的消息仍然保留，并继续占用存储空间。
- 客户端无法再通过旧订阅接收旧版队列或消息流中的消息。EMQX 7.0 会将 `$q/...` 和 `$s/...` 当作普通 MQTT 主题过滤器处理。
- 客户端也无法通过 `$queue/<name>` 或 `$stream/<name>` 形式访问该记录，因为旧版名称以 `/` 开头，而有效名称不能以 `/` 开头。

## 前提条件

- 运行 EMQX 6.1.1 或更高版本。本页中的命令使用 EMQX 6.1.1 引入的 REST API。如果您运行的是 EMQX 6.1.0，请先升级到 EMQX 6.1.1 或更高的 6.1 补丁版本。升级会保留现有的队列和消息流。

本页的 REST API 命令（包括最终验证）需要以下准备。

- 创建一个具有管理员角色的 API 密钥。参见[创建 API 密钥](../../guides/api.md#创建-api-密钥)。本页示例使用 `key:secret` 作为 API Key 和 Secret Key，使用 `localhost:18083` 作为 Dashboard 监听地址。请替换为您自己的值。
- 安装 [jq](https://jqlang.org/)。示例使用 jq 过滤 API 响应，并对名称进行 URL 编码。

## 查找旧版队列和消息流

EMQX 6.1.1 及更高版本会根据主题过滤器为每条旧版记录生成名称：`/<topic_filter>`。例如，主题过滤器为 `sensor/+/temp` 的旧版队列，其名称为 `/sensor/+/temp`。

通过 Dashboard、REST API 或 `$queue/`、`$stream/` 订阅创建的名称只能包含字母、数字、`_`、`-` 和 `.`，因此不会以 `/` 开头。名称以 `/` 开头的队列或消息流属于旧版记录。

列出旧版队列：

```bash
queues_response=$(curl -fsS -u key:secret "http://localhost:18083/api/v5/queues?limit=1000")
printf '%s\n' "$queues_response" \
  | jq -r '.data[] | select(.name | startswith("/")) | [.name, .topic_filter, .is_lastvalue] | @tsv'
printf '%s\n' "$queues_response" | jq '.meta'
```

列出旧版消息流：

```bash
streams_response=$(curl -fsS -u key:secret "http://localhost:18083/api/v5/streams?limit=1000")
printf '%s\n' "$streams_response" \
  | jq -r '.data[] | select(.name | startswith("/")) | [.name, .topic_filter, .is_lastvalue] | @tsv'
printf '%s\n' "$streams_response" | jq '.meta'
```

每条匹配的旧版记录占一行，依次显示名称、主题过滤器和是否启用最后值语义。例如：

```
/sensor/+/temp	sensor/+/temp	false
```

每个命令还会输出响应中的 `meta` 对象。如果所有页面都没有输出旧版记录，且最后一页的 `meta.hasnext` 为 `false`，则说明不存在该类型的旧版记录。

::: tip

当还有下一页记录时，响应字段 `meta.hasnext` 为 `true`。此时请重复相应的请求，并将 `meta` 中的 `cursor` 值作为查询参数，例如 `?limit=1000&cursor=<cursor>`。请继续请求，直到 `meta.hasnext` 为 `false`，并检查每一页是否存在旧版记录。

:::

您也可以在 Dashboard 中查看旧版记录。在左侧菜单中进入**队列**或**流**页面。旧版记录的名称以 `/` 开头。

## 确定如何处理已存储的消息

对于每条旧版记录，请确定是[保留](#保留已存储的消息)还是[丢弃](#丢弃已存储的消息)其中存储的消息。

### 保留已存储的消息

新建的队列或消息流只接收创建之后发布的消息。EMQX 不会从旧版记录中复制已存储的消息。

1. [切换客户端订阅](#切换客户端订阅)时，至少保留一个使用旧版 `$q/` 或 `$s/` 订阅的消费者，继续处理需要保留的消息。
2. 确认旧版订阅的消费者已处理完所需的存储消息。对于消息流，请确认这些消费者已处理完切换点之前发布且仍需消费的消息。EMQX 会删除超过数据保留期的消息，默认数据保留期为 7 天。
3. [删除旧版记录](#删除旧版队列和消息流)。

### 丢弃已存储的消息

如果可以丢弃已存储的消息，请确认是否还有客户端在使用旧订阅且需要继续接收消息。如有，请先[切换这些客户端的订阅](#切换客户端订阅)。如果没有需要切换的客户端，可以跳过切换步骤。

接下来，[通过 Dashboard](#通过-dashboard-删除)或 [REST API](#删除单条记录) 删除旧版记录。删除操作会永久移除其中存储的所有消息。

如果删除后客户端仍使用旧版订阅，订阅会成功且不会报错，但客户端不会再通过该订阅收到消息。EMQX 不会重新创建旧版记录。

如果 `$q/` 订阅触发队列自动创建，且旧版名称未通过校验，EMQX 会记录一条 `mq_auto_create_error` 日志，其中 `reason` 为 `invalid_name`。可通过该日志排查仍在使用 `$q/` 前缀的客户端。

## 切换客户端订阅

如果客户端仍使用旧订阅且需要继续接收消息，请在删除旧版记录前，将其订阅切换到命名队列或消息流。

1. 如果命名队列或消息流尚未创建，请创建一个与旧版记录具有相同主题过滤器和设置的命名队列或消息流。

   如需复制旧版记录的完整配置，请使用以下 REST API 命令。命令会获取旧版记录的配置，仅修改名称，然后创建命名队列或消息流。

   对于旧版队列 `/sensor/+/temp`，创建名为 `sensor_temp` 的队列：

   ```bash
   curl -fsS -u key:secret \
     http://localhost:18083/api/v5/queue/%2Fsensor%2F%2B%2Ftemp \
     | jq '.name = "sensor_temp"' \
     | curl -fsS -u key:secret -X POST \
       -H "Content-Type: application/json" \
       http://localhost:18083/api/v5/queues \
       -d @-
   ```

   对于旧版消息流 `/factory/#`，创建名为 `factory` 的消息流：

   ```bash
   curl -fsS -u key:secret \
     http://localhost:18083/api/v5/stream/%2Ffactory%2F%23 \
     | jq '.name = "factory"' \
     | curl -fsS -u key:secret -X POST \
       -H "Content-Type: application/json" \
       http://localhost:18083/api/v5/streams \
       -d @-
   ```

   这些命令会保留数据保留期、容量限制、键表达式以及队列派发策略等设置。

   您也可以在 Dashboard 的**队列**或**流**页面手动创建。创建步骤参见[消息队列用户指南](../../develop/message-queue/message-queue-task.md)或 [MQTT 消息流用户指南](../../develop/mqtt-stream/mqtt-stream-task.md)。

   创建命名队列或消息流后，每条新的匹配消息都会同时进入旧版记录和新建的记录。

2. 如有需要，更新授权规则，允许新的订阅主题过滤器。

3. 对于消息流，先确定从旧版消息流切换到命名消息流的时间点。MQTT 5 订阅用户属性 `stream-offset` 控制命名消息流的回放起点。

   - **Unix 微秒时间戳**：从指定时间开始回放。使用与切换点对应的时间戳。
   - **`earliest`**：回放命名消息流中仍保留的所有消息。
   - **省略该属性**：默认从 `latest` 开始，跳过命名消息流中已存储的消息。只有在旧版消息流的消费者会处理完新订阅开始前发布且仍需消费的消息时，才使用此默认值。

   如果新旧消息流的消费者处理同一时间范围内的消息，部分消息可能被重复处理。

4. 在 MQTT 客户端中修改订阅主题过滤器。例如，将 `$q/sensor/+/temp` 改为 `$queue/sensor_temp`，或将 `$s/<offset>/factory/#` 改为 `$stream/factory`，并使用第 3 步选定的回放起点。订阅格式参见[消息队列](../../develop/message-queue/message-queue-concept.md)和 [MQTT 消息流](../../develop/mqtt-stream/mqtt-stream-concept.md)。
5. 确认客户端能通过新订阅收到消息。

## 删除旧版队列和消息流

如果只需删除少量旧版记录，可以在 Dashboard 中查找并逐条删除。如果需要批量删除，请使用 REST API。

### 通过 Dashboard 删除

1. 在左侧菜单中进入**队列**或**流**页面。
2. 找到名称以 `/` 开头的记录。
3. 点击**操作**栏中的**删除**，然后点击**确认**。

### 通过 REST API 删除

#### 对名称进行 URL 编码

旧版名称包含 `/`，还可能包含 `+` 和 `#`。将名称放入请求路径之前，必须先进行 URL 编码。不编码时，EMQX 会返回 `404 Not Found`。此外，未经编码的 `#` 表示 URL 片段的开始，该片段不会发送到服务器。

使用 jq 对名称编码：

```bash
jq -rn --arg name '/sensor/+/temp' '$name | @uri'
```

该命令输出 `%2Fsensor%2F%2B%2Ftemp`。对于消息流名称 `/factory/#`，输出为 `%2Ffactory%2F%23`。

#### 删除单条记录

删除旧版队列 `/sensor/+/temp`：

```bash
curl -fsS -u key:secret -X DELETE \
  http://localhost:18083/api/v5/queue/%2Fsensor%2F%2B%2Ftemp
```

删除旧版消息流 `/factory/#`：

```bash
curl -fsS -u key:secret -X DELETE \
  http://localhost:18083/api/v5/stream/%2Ffactory%2F%23
```

请求成功时返回 HTTP 状态码 `204`，没有响应体。记录不存在时，EMQX 返回 `404`，错误码为 `NOT_FOUND`。

#### 删除全部旧版记录

::: warning 重要提示

运行批量删除命令前，请检查该命令将删除的每条记录。仅当所需消息均已处理完毕，或已确认可以丢弃剩余消息时，才运行该命令。如果部分记录仍有待处理的消息，请逐条删除已满足条件的记录。

:::

每次运行只删除当前页返回的旧版记录。

删除当前页的旧版队列：

```bash
queues_response=$(curl -fsS -u key:secret "http://localhost:18083/api/v5/queues?limit=1000")
printf '%s\n' "$queues_response" | jq '.meta'
for name in $(printf '%s\n' "$queues_response" \
  | jq -r '.data[] | select(.name | startswith("/")) | .name | @uri'); do
  curl -fsS -u key:secret -X DELETE "http://localhost:18083/api/v5/queue/$name" -w "$name %{http_code}\n"
done
```

删除当前页的旧版消息流：

```bash
streams_response=$(curl -fsS -u key:secret "http://localhost:18083/api/v5/streams?limit=1000")
printf '%s\n' "$streams_response" | jq '.meta'
for name in $(printf '%s\n' "$streams_response" \
  | jq -r '.data[] | select(.name | startswith("/")) | .name | @uri'); do
  curl -fsS -u key:secret -X DELETE "http://localhost:18083/api/v5/stream/$name" -w "$name %{http_code}\n"
done
```

每个代码块会输出当前页的 `meta` 对象。如果 `meta.hasnext` 为 `true`，请保存其中的 `cursor` 值，在请求 URL 中添加 `&cursor=<cursor>` 后重复运行该代码块，直到 `meta.hasnext` 为 `false`。每条删除操作的输出为编码后的名称和 HTTP 状态码。请确认所有状态码均为 `204`。

### 验证

通过 Dashboard 或 REST API 删除记录后，均需再次运行[查找旧版队列和消息流](#查找旧版队列和消息流)中的 REST API 命令，并检查所有分页。确认所有分页均未返回旧版记录，并且队列列表和消息流列表最后一页的 `meta.hasnext` 均为 `false`。满足这两个条件后，可以继续升级到 EMQX 7.0。
