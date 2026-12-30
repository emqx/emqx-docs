---
description: "查阅 Google Cloud Pub/Sub 的凭据、资源命名、消息字段、属性和确认设置。"
---

# Google Cloud Pub/Sub 集成参考

本页介绍 Pub/Sub 连接器的认证和资源要求、消息映射、高级选项与确认行为。

## 认证

生产者和两种消费者的连接器均支持以下认证方式。每个参与集成的 EMQX 节点都必须能使用相应凭据。

| 方式 | 前提 | 连接器字段 |
| --- | --- | --- |
| 服务账号 JSON | 创建服务账号并下载 JSON 密钥，仅授予所需的 Pub/Sub 权限。 | 在 **GCP 服务账户凭证**下上传 JSON 密钥文件并妥善保管。 |
| 工作负载身份联合 | 准备工作负载身份池和提供方，允许对应的外部身份，授予服务账号模拟权限及该账号的 Pub/Sub 访问权限。 | GCP 项目 ID、项目编号、服务账号邮箱、工作负载身份池 ID 和提供方 ID，以及初始 OIDC 令牌端点 URI、OAuth 客户端 ID、OAuth 客户端密钥和可选的请求范围（Scope）。 |
| 附加服务账号 | EMQX 运行在 Compute Engine 上，实例附加服务账号，并配置所需的 OAuth 访问范围和 IAM 权限。 | 无需上传密钥。EMQX 从实例元数据获取项目和令牌。 |

工作负载身份联合的初始令牌请求支持使用 **OIDC 客户端凭据授权类型**。创建连接器前，请配置提供方的属性映射、允许的受众以及服务账号模拟绑定。参见 [Google 的 WIF 配置指南](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers)。

对于 Microsoft Entra ID，**OAuth 客户端 ID** 是应用的客户端 ID GUID。Scope 中的 `api://<resource-application-id>/.default` 使用的是资源应用 ID URI。请使签发令牌的受众与 GCP 提供方匹配，并使 IAM Subject 与提供方的 `google.subject` 映射匹配。映射使用 `assertion.oid` 时，请使用服务主体的对象 ID。参见 [Microsoft 客户端凭据流程](https://learn.microsoft.com/en-us/entra/identity-platform/v2-oauth2-client-creds-grant-flow)。

附加服务账号时，每个 Compute Engine 节点都需要访问实例元数据。可使用 `cloud-platform` OAuth 范围并搭配受限的 IAM 角色。

EMQX 根据连接器的认证方式确定创建订阅的 Google Cloud 项目。

- **服务账号 JSON**：使用 JSON 凭据中 `project_id` 指定的项目。
- **工作负载身份联合**：使用连接器中 `gcp_project_id` 指定的项目。
- **附加服务账号**：使用 Compute Engine 实例元数据中的项目 ID。

如果只填写主题名称，EMQX 会在该项目中解析主题名称。如果有相应权限，您可以使用完整路径引用其他项目中的主题。订阅所属的项目保持不变。

自 EMQX 6.3.3 起，工作负载身份联合的初始令牌配置中可通过**启用 TLS**控制到 OIDC 令牌端点的请求。TLS 和服务端证书验证默认开启。端点使用私有 CA 证书时，请提供签发 CA。后续访问 Google 令牌端点时，使用节点级出站 CA 信任库验证服务端证书。

## 消息映射

生产者的**消息内容模板**设为 `${payload}` 时，只转发 MQTT 正文。留空时会序列化规则选出的所有字段。属性的键和值均可使用模板。渲染结果为空的键会被省略。排序键渲染为空时省略 `orderingKey`。端到端顺序还取决于下游消费方式。

| Source 字段 | 含义 |
| --- | --- |
| `attributes` | 可选的字符串键值属性。 |
| `message_id` | Pub/Sub 分配的消息 ID。 |
| `ordering_key` | 可选排序键。 |
| `publish_time` | REST 返回时间戳字符串。gRPC 返回包含 `seconds` 和 `nanos` 两个整数字段的对象。 |
| `topic` | REST 返回配置时输入的主题。gRPC 始终返回完整路径 `projects/<project-id>/topics/<topic-name>`。 |
| `value` | 可选的消息数据。 |

`${value}` 提取消息数据，`${attributes.h1}` 提取属性值。模板值缺失时会变为空字符串，请在配置动作前确保包含必需字段。

以下示例展示 REST 和 gRPC 消费者接收同一条消息时，`topic` 和 `publish_time` 字段的差异。两个 Source 均使用项目 `my-project` 中的主题 `my-iot-core`。

**REST**

```json
{
  "topic": "my-iot-core",
  "publish_time": "2023-08-18T14:15:18.470Z"
}
```

**gRPC**

```json
{
  "topic": "projects/my-project/topics/my-iot-core",
  "publish_time": {"seconds": 1692368118, "nanos": 470000000}
}
```

### 从 REST 消费者切换到 gRPC 消费者

创建 **Google PubSub 消费者 (gRPC)** 连接器和对应的 Source，然后更新[规则输入](data-bridge-gcp-pubsub-receive.md#2-add-the-source-to-a-rule)。

**检查 SQL 过滤条件和模板**

- `topic`：如果使用主题短名称（例如 `my-iot-core`）过滤消息，请改用完整路径 `projects/my-project/topics/my-iot-core`。
- `publish_time`：通过 `publish_time.seconds` 和 `publish_time.nanos` 分别获取时间戳的秒和纳秒部分。
- 如果重新发布动作的消息内容模板仅使用 `${value}`，则无需修改。

**检查订阅**

两种消费者都根据 Source 名称和主题短名称生成订阅 ID。例如，Source 名称为 `pubsub-in`、主题为 `my-iot-core` 时，订阅 ID 为 `emqx-sub-pubsub-in-my-iot-core`。

- **订阅 ID 相同**：在同一个 Google Cloud 项目中，两个消费者共享订阅。Pub/Sub 会在两者之间分发消息，因此每个消费者可能只收到部分消息。
- **Source 名称不同**：EMQX 生成不同的订阅 ID，并在对应的订阅不存在时自动创建订阅。如需独立测试 gRPC 消费者，请使用不同的 Source 名称。

切换前，请检查原订阅中的积压消息，并确定如何处理剩余消息。Pub/Sub 不会将原订阅中尚未确认的消息自动转移到新订阅。

## 高级设置

### 连接器设置

生产者和 REST 消费者使用 HTTP。从 EMQX 7.0.0 起，您还可以使用 gRPC 消费者。该连接器默认启用 TLS，Dashboard 不显示其连接池大小。

| 字段 | 说明 | 生产者和 REST 消费者默认值 | gRPC 消费者默认值 |
| --- | --- | --- | --- |
| **HTTP 流水线** | 无需逐条等待响应即可发出的 HTTP 请求数上限。设为 `1` 时，每次收到响应后才发出下一条请求。 | `100` | 不适用 |
| **连接池大小** | 池中维护的连接数。 | `8` | `1` |
| **连接超时** | 等待连接建立的最长时间。 | 15 秒 | 10 秒 |
| **最大空闲时间** | HTTP 客户端尝试重连前允许的最长无活动时间。 | 10 秒 | 不适用 |
| **最大重试次数** | 发送请求出错后允许的最大重试次数。 | `2` | 不适用 |
| **启动超时** | 创建连接器后，等待连接器达到健康状态的最长时间。 | 5 秒 | 5 秒 |
| **健康检查间隔** | 两次连接器健康检查之间的间隔。 | 15 秒 | 15 秒 |
| **健康检查超时** | 等待健康检查结果的最长时间。超时后连接器视为已断开。 | 60 秒 | 60 秒 |

### 生产者 Sink 和消费者 Source 的通用设置

**请求超期**的作用范围取决于组件。

- **生产者 Sink**：从请求进入缓冲区时开始计时。如果在指定时间内未收到响应或确认，请求就会过期。
- **REST Source**：适用于订阅管理和消息确认请求。Pull 请求的超时时间由**消息确认截止时间**决定。
- **gRPC Source**：适用于创建和更新订阅的请求，不限制 StreamingPull 的持续时间。即使将 `request_ttl` 设置为 `infinity`，这些请求的超时时间仍为 60 秒。

| 字段 | 说明 | 生产者 Sink 默认值 | REST Source 默认值 | gRPC Source 默认值 |
| --- | --- | --- | --- | --- |
| **请求超期** | 请求超时时间，适用范围见上文。 | 45 秒 | 45 秒 | 45 秒 |
| **健康检查间隔** | Sink 或 Source 的健康检查间隔。 | 15 秒 | 30 秒 | 15 秒 |
| **健康检查间隔抖动** | 在间隔上加入均匀分布的随机延迟，使共享连接器的动作和 Source 不会同时进行检查。 | 0 毫秒 | 0 毫秒 | 0 毫秒 |
| **健康检查超时** | 等待健康检查结果的最长时间。超时后 Sink 或 Source 视为已断开。 | 60 秒 | 60 秒 | 60 秒 |

### 生产者 Sink 专用设置

| 字段 | 说明 | 默认值 |
| --- | --- | --- |
| **缓冲池大小** | 发送到 Pub/Sub 之前存储和处理数据的缓冲进程数。 | `16` |
| **分发策略** | 将没有显式选择键的请求分配给缓冲进程的方式。`Per Client ID` 把同一客户端的请求交给同一进程，`Random` 随机分配。 | `Per Client ID` |
| **最大缓冲队列大小** | 每个缓冲进程最多可保存的数据量。 | 256 MB |
| **批量请求大小** | 一批最多包含的请求数。设为 `1` 时关闭批处理。 | `1` |
| **查询模式** | 控制同步或异步发送。`Async` 模式无需等待 Pub/Sub 响应即可继续处理消息。 | `Async` |
| **飞行窗口** | 异步模式下，可以同时发出但尚未收到响应的最大请求数。设为 `1` 可限制此层的并发。有顺序要求时，请另行配置 Pub/Sub 排序键和下游消费者。 | `100` |

### 消费者 Source 专用设置

两种消费者均支持设置**消息确认截止时间**（`ack_deadline`）。

| 字段 | 说明 | 默认值 |
| --- | --- | --- |
| **消息确认截止时间**（Ack Deadline） | Pub/Sub 等待 Source 确认消息的大致时长。达到该时间后，Pub/Sub 可能重新投递消息。支持 10 至 600 秒。 | 60 秒 |

### 消费者流量控制

| 消费者 | 设置 | 说明 | 默认值 |
| --- | --- | --- | --- |
| REST | **拉取的最大消息数**（`pull_max_messages`） | 单次 Pull 请求最多可拉取的消息数。实际返回的消息数可能更少。 | `100` |
| gRPC | **最大未确认消息数**（`max_outstanding_messages`） | 单个流中已发送但尚未确认的消息数上限。达到上限时，Pub/Sub 暂停发送消息，未确认消息数低于上限后恢复发送。设为 `0` 表示不限制。 | `100` |

## 确认和重新投递

如果 Pub/Sub 在**消息确认截止时间**内未收到确认，可能会重新投递消息。EMQX 向 Pub/Sub 确认收到消息，并不表示 MQTT 订阅者已收到重新发布的消息。请分别检查规则是否执行成功、EMQX 是否重新发布了消息，以及订阅者是否收到消息。

请确保消费者能够处理重复消息，并使用消息 ID 或应用 ID 验证投递结果。参见[投递行为](delivery.md)。

完整操作请参见[发送](data-bridge-gcp-pubsub.md)及[接收](data-bridge-gcp-pubsub-receive.md)指南。
