---
description: "创建和管理 EMQX 消息队列，配置保留期并排查投递问题。"
---

# 管理消息队列

<a id="消息队列用户指南"></a>

使用 Dashboard 或 REST API 创建、查看、更新和删除队列。开始前，请检查[存储、监听器和授权要求](./message-queue-concept.md)。

<a id="配置队列设置"></a>

## 配置全局队列参数

### Dashboard

进入**管理** → **MQTT 配置** → **队列**，或在**队列**页面点击**设置**。打开**启用队列**开关，点击**保存修改**，确认可以查看队列列表。`mq.enable = auto` 时，EMQX 在已有队列时激活该功能。功能未激活时，无法通过订阅创建第一个队列。

以下全局配置在运行时生效。仍有队列时，无法通过 Dashboard 或 API 禁用该功能。如果计划通过启动配置禁用该功能，请先安排好待处理消息的保存方式。

<a id="配置项说明"></a>

| Dashboard 字段 | 配置项 | 说明 |
| --- | --- | --- |
| **启用队列** | `mq.enable` | `true` 表示启用，`false` 表示禁用，默认值 `auto` 表示根据已有队列决定是否激活。 |
| **最大队列数** | `mq.max_queue_count` | 队列数量上限，默认为 `100`。 |
| **垃圾回收间隔** | `mq.gc_interval` | 清理间隔，默认为 `1h`。 |
| **常规队列保留周期** | `mq.regular_queue_retention_period` | 常规队列的保留期上限，默认为 `7d`。从 EMQX 6.3.3 开始，可以设置超过 49.71 天的保留期。 |
| **查找队列重试间隔** | `mq.find_queue_retry_interval` | 未找到队列或订阅指定的主题过滤器与队列配置不一致时，EMQX 会重试查找。间隔默认为 `10s`，消息队列功能启动期间最长为 `1s`。 |
| **启用自动创建队列** | `mq.auto_create` | 两种模式默认均关闭，最多可启用一种。 |

### REST API

使用具有相应权限的 [API Key 和 Secret](../../guides/api.md)，在终端设置 `EMQX_API_KEY` 和 `EMQX_API_SECRET`。更改前先查看当前配置。以下示例将重试间隔设为 10 秒，成功时返回 HTTP 204。

```bash
base=http://127.0.0.1:18083/api/v5
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X GET "$base/queues/config"
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X PUT "$base/queues/config" \
  -H "Content-Type: application/json" -d '{"find_queue_retry_interval":"10s"}'
```

### 配置文件

Dashboard 和 API 的更改会保存到集群配置中。重启前请检查[配置优先级](../../guides/configuration/configuration.md)。以下启动配置启用消息队列并关闭自动创建。队列定义和数据单独存储。

```hocon
mq {
  enable = true
  max_queue_count = 100
  gc_interval = 1h
  regular_queue_retention_period = 7d
  find_queue_retry_interval = 10s
  auto_create {
    regular = false
    lastvalue = false
  }
}
```

## 通过 Dashboard 手动创建队列

打开**队列**页面。如果列表为空，点击**创建队列**。如果已有队列，点击**创建**。在**创建队列**对话框中配置以下字段，点击**创建**。发布消息前，在列表中核对名称和过滤主题。

| Dashboard 字段 | 配置项 | 说明 |
| --- | --- | --- |
| **名称** | `name` | 填写唯一的[队列名称](./message-queue-concept.md#队列名称和订阅方式)，例如 `orders`。创建后不可更改。 |
| **过滤主题** | `topic_filter` | 指定要保存的消息，例如使用 `devices/+/command`。创建后不可更改。 |
| **派发策略** | `dispatch_strategy` | 选择**随机**（`random`，默认）、**轮询**（`round_robin`）或**最少未确认消息订阅者**（`least_inflight`）。 |
| **数据保留期** | `data_retention_period` | 默认为 `7d`。常规队列还受全局保留期上限约束，以较短者为准。 |
| **最后值语义** | `is_lastvalue` | 关闭后创建常规队列。创建后无法更改队列类型。 |
| **队列键表达式** | `key_expression` | 最后值语义队列使用默认值 `message.from` 或自定义表达式。 |
| **最大分片消息数量** | `limits.max_shard_message_count` | 指定每个分片的消息数量上限（正整数），默认不限（`infinity`）。 |
| **最大分片消息字节数** | `limits.max_shard_message_bytes` | 指定每个分片的消息总大小上限，例如 `200MB`。默认不限（`infinity`）。 |

EMQX 将容量限制保存到持久存储中。设置容量限制可能降低写入吞吐量。可在**操作**列点击**编辑**或**删除**来管理已有队列。

## 队列键表达式

启用最后值语义后，EMQX 对每条消息计算队列键。新消息会覆盖键相同且尚未消费的旧消息。队列键表达式遵循 [Variform 表达式](../../guides/configuration/configuration.md#variform-表达式)的语法。

该表达式会在包含 `from`、`topic`、`payload`、`headers.properties` 等字段的消息上下文中进行求值。例如，如果希望使用用户属性（User Property）作为键，可以将表达式设置为：

```text
message.headers.properties.User-Property.user-prop
```

如果无法根据表达式提取出队列键（例如字段不存在），该消息将被丢弃，不会被加入队列。

### 消息上下文示例

上下文包含原始载荷和毫秒时间戳。请使用唯一的用户属性名，以免转换为映射时同名属性被覆盖。

<!--@include: ../shared/key-expression-message-context.md-->

### 队列键表达式示例

#### 示例 1

假设已创建如下队列：
- 启用最后值语义
- 过滤主题设置为 `t/#`
- 队列键表达式设置为 `message.headers.properties.User-Property.mq-key`

假设以下消息被发布到 EMQX（期间无客户端消费）：
| 编号 | 发送方 | 主题 | 用户属性 `mq-key` |
|------|--------|------|-------------------|
| 1 | `client1` | `t/1` | `keyA` |
| 2 | `client1` | `t/2` | `keyB` |
| 3 | `client2` | `t/3` | `keyA` |
| 4 | `client2` | `t/4` | `keyB` |

当客户端连接并订阅该队列时，将收到以下消息：
| 编号 | 发送方 | 主题 | 用户属性 `mq-key` |
|------|--------|------|-------------------|
| 3 | `client2` | `t/3` | `keyA` |
| 4 | `client2` | `t/4` | `keyB` |

队列中每个唯一 `message.headers.properties.User-Property.mq-key` 值只保留最新一条消息。注意，键表达式对整个队列跨主题生效：发布到 `t/1` 的 `keyA` 消息会被后续发布到 `t/3` 的 `keyA` 消息覆盖。

#### 示例 2

假设已创建如下队列：
- 启用最后值语义
- 过滤主题设置为 `t/#`
- 队列键表达式设置为 `message.from`

假设发布与示例 1 相同的消息。当客户端连接并订阅该队列时，将收到以下消息：
| 编号 | 发送方 | 主题 | 用户属性 `mq-key` |
|------|--------|------|-------------------|
| 2 | `client1` | `t/2` | `keyB` |
| 4 | `client2` | `t/4` | `keyB` |

`message.from` 值相同的消息相互覆盖，每个发送方只保留最后一条消息。

#### 示例 3

假设已创建如下队列：
- 启用最后值语义
- 过滤主题设置为 `t/#`
- 队列键表达式设置为 `concat(message.headers.properties.User-Property.mq-key, '-', message.topic)`

假设以下消息被发布到 EMQX：
| 编号 | 发送方 | 主题 | 用户属性 `mq-key` |
|------|--------|------|-------------------|
| 1 | `client1` | `t/1` | `keyA` |
| 2 | `client1` | `t/2` | `keyB` |
| 3 | `client1` | `t/1` | `keyB` |
| 4 | `client1` | `t/2` | `keyA` |

由于每条消息的 `message.headers.properties.User-Property.mq-key` 与 `message.topic` 的组合唯一，客户端连接并订阅队列后，所有消息均会被投递：
| 编号 | 发送方 | 主题 | 用户属性 `mq-key` | 计算键 |
|------|--------|------|-------------------|--------|
| 1 | `client1` | `t/1` | `keyA` | `keyA-t/1` |
| 2 | `client1` | `t/2` | `keyB` | `keyB-t/2` |
| 3 | `client1` | `t/1` | `keyB` | `keyB-t/1` |
| 4 | `client1` | `t/2` | `keyA` | `keyA-t/2` |

## 通过 Dashboard 自动创建队列

从 EMQX 6.3.3 开始，两种队列的自动创建功能均默认关闭。在 6.3.2 中，最后值语义队列默认启用自动创建。如果客户端依赖自动创建功能，请在升级时检查 `mq.auto_create` 配置。

消息队列功能已激活且已启用自动创建时，EMQX 能否创建队列取决于订阅格式。

- 订阅 `$queue/<name>` 仅在队列已存在时有效。
- 订阅 `$queue/<name>/<topic_filter>` 时，如果队列尚不存在，EMQX 将使用提供的 `<topic_filter>` 自动创建该队列。

<a id="自动创建最后值语义队列"></a>
<a id="自动创建常规队列"></a>

在**管理** → **MQTT 配置** → **队列**中打开**启用自动创建队列**开关。选择一种**自动创建队列类型**，设置派发策略和数据保留期，点击**保存修改**。

- **常规队列**对应 `mq.auto_create.regular = {}` 和 `mq.auto_create.lastvalue = false`。
- **最后值语义队列**对应 `mq.auto_create.lastvalue = {}` 和 `mq.auto_create.regular = false`。如需使用 `message.from` 以外的键，请设置**队列键表达式**。

使用 MQTT 5.0 订阅 `$queue/docs_auto/docs/queue/auto`，确认列表中出现 `docs_auto`，过滤主题为 `docs/queue/auto`。通过 API 同时启用两种模式会返回 HTTP 400。允许客户端指定过滤器前，请检查[队列授权规则](./message-queue-concept.md#安全注意事项)。

## 通过 REST API 管理队列

沿用 [REST API](#rest-api) 中的 `base` 和凭据。示例使用新队列 `jobs_test`。兼容路径 `/message_queues/queues`、`/message_queues/queues/{name}` 和 `/message_queues/config` 仍可使用。

### 创建队列

创建设置了分片容量限制的常规队列，核对响应中的名称和配置。

```bash
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X POST "$base/queues" \
  -H "Content-Type: application/json" -d '{"name":"jobs_test","topic_filter":"t1/#","is_lastvalue":false,"limits":{"max_shard_message_count":10000,"max_shard_message_bytes":"200MB"}}'
```

### 列出所有队列

查看 `data`。如果 `meta.hasnext` 为 `true`，将 `meta.cursor` 作为下一次请求的 `cursor` 查询参数，直至读完所有页。编辑前按名称查询队列。

```bash
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X GET "$base/queues"
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X GET "$base/queue/jobs_test"
```

从 EMQX 6.3.3 开始，该 API 的响应仍包含处于待删除状态的队列，直到后台清理完成。此时，队列包含 `deleted_at` 字段，其值为删除请求时间对应的 Unix 毫秒时间戳。未处于待删除状态的队列不包含此字段。

### 更新队列

请求中不要包含 `name` 和 `topic_filter`。请提交完整的可更改配置，省略的字段可能恢复为默认值。保留原队列类型。常规队列不能在限制容量和不限容量之间切换。如需修改不可变配置，请新建队列并规划切换。

```bash
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X PUT "$base/queue/jobs_test" \
  -H "Content-Type: application/json" -d '{"is_lastvalue":false,"dispatch_strategy":"least_inflight","data_retention_period":"7d","limits":{"max_shard_message_count":5000,"max_shard_message_bytes":"100MB"}}'
```

检查响应。更改派发策略后，请断开所有订阅者的连接，等待队列消费者停止（默认空闲时间为 30 秒）后再重新连接。

### 删除队列

停止测试流量，断开可能自动创建队列的订阅者。删除队列及其存储的消息和消费状态前，请核对队列名称。

```bash
curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" -X DELETE "$base/queue/jobs_test"
```

从 EMQX 6.3.3 开始，该操作采用异步方式执行。EMQX 将队列标记为待删除，调度后台清理任务，并立即返回 HTTP 状态码 `204`，不会等待已存储的数据删除完成。

后台清理完成前：

- EMQX 不再将发布的消息写入该队列。队列消费者会停止，且不会重新启动。
- 队列仍显示在队列列表中，并包含 `deleted_at` 字段。查询或更新该队列的请求会返回 HTTP 状态码 `400`。
- 无法创建同名队列。
- 该队列仍计入 `max_queue_count`，直到后台清理完成。

如果删除失败，或节点在执行已排队的清理任务前停止，请再次发送 `DELETE` 请求以重新调度清理任务。

::: warning 滚动升级限制

滚动升级期间，在后台清理完成前，无法识别待删除标记的节点可能仍会将发布的消息路由到该队列，并在 API 列表响应中包含该队列。

:::

## 常见问题与故障排查

<a id="为什么消息没有被入队"></a>

### 排查队列问题

请检查队列配置，并查看 EMQX 日志中以 `mq_` 开头的日志项。

| 现象 | 排查方法 |
| --- | --- |
| 订阅成功但未收到消息。 | 收到表示订阅成功的 SUBACK 报文，并不能确认队列已存在或已存储消息。请核对队列名称，确认客户端使用 MQTT 5.0，且有权订阅完整的队列主题。使用未配置挂载点的监听器。 |
| 发布者收到确认，但队列中没有该消息。 | 确认消息到达时队列已存在、消息队列功能已启用，且发布主题匹配队列的主题过滤器。检查消息是否已过期、被消费或被覆盖。 |
| 消息未写入最后值语义队列。 | 查找 `mq_message_db_key_expression_error` 日志，确认消息包含队列键表达式所需的字段。 |
| API 拒绝更新队列。 | 请求中不要包含 `name` 和 `topic_filter`。保留原队列类型，并检查队列键表达式是否有效。常规队列不能在限制容量和不限容量之间切换。 |
| 仍按原策略派发消息。 | 已运行的消费者可能继续使用原策略。断开所有订阅者的连接，等待消费者停止（默认空闲时间为 30 秒）后再重新连接。 |
| API 返回 HTTP 503。 | 确认消息队列功能已启用，持久存储已就绪。 |
| API 返回 `ALREADY_EXISTS`。 | 查看已有的同名队列。 |
| API 返回 `MAX_QUEUE_COUNT_REACHED`。 | 检查队列数量，包括待删除的队列。 |

### 队列容量超过后会发生什么？

EMQX 中的消息队列现在支持多种容量限制。当队列达到任一限制时，EMQX 会在垃圾回收（GC）期间删除最旧的消息，直到队列大小恢复到配置的范围内。

- **基于时间的限制**：所有队列仍受配置的*保留周期（retention period）* 限制。超过保留时间的消息将不再具备投递资格，并会在 GC 期间被自动清除。

- **基于大小的限制**：您可以为每个队列分片可选地配置以下限制：

  - **最大消息数量**（`max_shard_message_count`）
  - **最大消息总大小（字节）**（`max_shard_message_bytes`）

  这些限制为软性限制，仅在 GC 期间生效，而非实时强制执行。在两次 GC 之间，队列可能会暂时超过配置的阈值。
  
  请注意，这些限制是按持久存储的分片（shard）应用的。有关如何配置分片数量的信息，请参见：[分片数量](../../guides/durability/managing-replication.md#分片-shard-数量)。
  
  此外，大小限制不包含[副本因子（replication factor）](../../guides/durability/managing-replication.md#复制因子-replication-factor)的影响；队列实际占用的物理存储空间将乘以副本因子。
