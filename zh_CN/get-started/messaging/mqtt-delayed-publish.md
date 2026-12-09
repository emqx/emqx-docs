# 延迟发布

延迟发布是 EMQX 支持的 MQTT 扩展功能。当客户端使用特殊主题前缀 `$delayed/{DelayInteval}` 发布消息时，将触发延迟发布功能，可以实现按照用户配置的时间间隔延迟发布消息。

延迟发布主题的具体格式如下：

```bash
$delayed/{DelayInterval}/{TopicName}
```

- `$delayed`：使用 `$delay` 作为主题前缀的消息都将被视为需要延迟发布的消息。延迟间隔由下一主题层级中的内容决定。
- `{DelayTime}`：指定该 MQTT 消息延迟发布的时间间间隔或时间戳，单位是秒，允许的最大间隔是 42949669 秒（大约497天）。如果 `{DelayTime}` 无法被解析为一个整型数字，或者不在允许的范围内，EMQX 将丢弃该消息，客户端不会收到任何信息。
- `{TopicName}`：MQTT 消息的主题名称。

例如:

- `$delayed/15/x/y`：15 秒后将 MQTT 消息发布到主题 `x/y`。
- `$delayed/60/a/b`：1 分钟后将 MQTT 消息发布到 `a/b`。
- `$delayed/1743490800/chat/id`：在瑞典时间2025年4月1日9点发布消息到 `chat/id`。
- `$delayed/3600/$SYS/topic`：1 小时后将 MQTT 消息发布到 `$SYS/topic`。

::: warning 与监听器挂载点不兼容
对于通过带有[挂载点](../../guides/configuration/listener.md#挂载点mountpoint)的监听器连接的客户端，延迟发布不生效。EMQX 会先应用挂载点，再匹配 `$delayed/` 前缀，因此消息会作为普通消息立即路由到挂载后的字面主题，例如 `mp/$delayed/10/t`。此过程不会向客户端报告任何错误。
:::

## 通过 Dashboard 配置延迟发布

1. 打开 EMQX Dashboard，在左侧导航菜单中，点击**管理**-> **延迟发布**。

2. 在**延迟发布**页面，您可以进行以下配置：

   - **启用**: 启用或禁用延迟发布。默认情况下，已启用。
   - **最大延迟消息数**：可以指定延迟消息的最大数量。


<img src="./assets/delay-publish-dashboard.png" alt="delay-publish-dashboard" style="zoom:45%;" />

## 使用 MQTTX Desktop 延迟发布

::: tip 前置准备

能使用 [MQTTX Desktop](./publish-and-subscribe.md#mqttx-desktop) 进行基本的发布和订阅操作。

:::

1. 启动 EMQX 和 MQTTX Desktop。点击**新建连接**创建一个名为 `Demo` 的客户端连接作为发布者。

   - 在**名称**栏中输入`Demo`。
   - 在本演示中，**服务器地址**使用本地主机 `127.0.0.1` 作为示例。
   - 其它设置保持默认，点击**连接**。

   ::: tip

   [MQTTX Desktop](./publish-and-subscribe.md#mqttx-desktop) 中介绍了更多详细的连接创建信息。

   :::

   <img src="./assets/retain-message-new-connection.png" alt="retain-message-new-connection-general" style="zoom:35%;" />

2. 创建另一个 MQTT 客户端连接作为订阅者，将名称设为 `Subscriber`。

3. 在**连接**窗格中选择客户端 `Demo` 。在**Topic**文本框中输入主题名 `$delayed/10/x/y`，并将消息内容输入为 `Delayed Message`。

   - `$delayed`: 表示这是一条延迟消息。
   - `10`: 表示延迟间隔为 10 秒。
   - `x/y`: 表示消息的主题名。

4. 在**连接**窗格中选择客户端 `Subscriber`。点击**新建订阅**按钮创建一个订阅。在**主题**文本框中输入 `x/y`，以订阅该主题。点击**确定**。

   <img src="./assets/delay-publish-sub.png" alt="delay-publish-sub" style="zoom:40%;" />

5. 在**连接**窗格中选择客户端 `Demo`。点击发送按钮，发送带有主题 `$delayed/10/x/y` 的 `Delayed Message`。

6. 等待 10 秒钟。您将看到客户端 `Subscriber` 在 10 秒后接收到延迟消息。

   <img src="./assets/receive-delayed-message.png" alt="receive-delayed-message" style="zoom:38%;" />

## 使用 MQTTX CLI 延迟发布

::: tip 前置准备

能使用 [MQTTX CLI](./publish-and-subscribe.md#mqttx-cli) 进行基本的发布和订阅操作。

:::

1. 创建一个新的连接作为订阅者，并订阅主题 `t/1`。

   ```bash
   mqttx sub -t t/1 -v
   ```

2. 在终端中为客户端打开一个新的窗口，用以下命令发送一条延迟消息。订阅者将在 5 秒后接收到该消息。

   ```bash
   mqttx pub -t "\$delayed/5/t/1" -m "Hello Delayed msg"
   ```

## 使用 HTTP API 延迟发布

启用延迟发布后，HTTP 发布请求也可以使用 `$delayed/{DelayInterval}/{TopicName}` 主题格式。

- **单条发布**。沿用上面的 MQTTX CLI 示例，在 `POST /api/v5/publish` 的请求体中，将 `topic` 设为 `$delayed/5/t/1`，将 `payload` 设为 `Hello Delayed msg`，即可请求在 5 秒后将消息发布到 `t/1`。
- **批量发布**。使用 `POST /api/v5/publish/bulk` 时，在每条需要延迟发布的消息的 `topic` 字段中使用上述格式。

完整请求参数请参见 [REST API](../../guides/api.md)。

以下示例向本地 EMQX 实例发布一条消息。请保持前面订阅 `t/1` 的 MQTTX CLI 客户端运行，并将 `<api-key>` 和 `<api-secret>` 替换为具有消息发布权限的 API 密钥凭据。

```bash
curl -i -X POST 'http://localhost:18083/api/v5/publish' \
  -u '<api-key>:<api-secret>' \
  -H 'Content-Type: application/json' \
  -d '{"topic":"$delayed/5/t/1","payload":"Hello Delayed msg"}'
```

从 EMQX 6.1.6 开始，对于通过 API 校验的延迟发布请求，`POST /api/v5/publish` 会返回消息的入队结果。

- HTTP `200`。EMQX 已将消息加入队列，等待后续投递。JSON 响应体包含消息 `id`。在上述示例中，订阅者会在 5 秒后通过 `t/1` 收到 `Hello Delayed msg`。
- HTTP `406`。EMQX 拒绝将消息加入队列，例如延迟队列已满。响应中的 `reason_code` 为 `131`，`message` 为 `delayed_publish_rejected`。

如果请求参数无效，接口可能返回 HTTP `400`。

如果消息主题在发布过程中被改写为延迟主题（例如通过消息转换），接口也按相同规则返回结果。

禁用延迟发布时，EMQX 将 `$delayed/...` 作为普通主题处理。在普通发布流程中，如果没有匹配的订阅且 EMQX 未持久化该消息，发布接口返回 HTTP `202`。

要确认有效的 `POST /api/v5/publish/bulk` 请求中每条消息的结果，请查看响应体。响应体是一个数组，按请求顺序列出每条消息的结果。每个结果都是一个对象，包含消息 `id` 或错误字段 `reason_code` 和 `message`。

整个请求的 HTTP 状态码取逐条状态码中的最大值。如果批次中一条消息成功入队，另一条延迟消息被拒绝，接口返回 HTTP `406`，响应体包含两条消息的结果。如果同一批次中另有消息发布失败且对应状态码为 `503`，整个请求返回 `503`。

## 保留消息清除与拒绝日志

从 EMQX 6.1.6 开始，当 `retainer.stop_publish_clear_msg = true` 时，EMQX 会拒绝新提交的延迟保留消息清除请求（设置了 Retain 标志且 Payload 为空的消息）。目标主题上的保留消息会保留。升级到 EMQX 6.1.6 前已入队的清除请求会按原计划执行，仍可能删除目标主题上的保留消息。

EMQX 在入队前发现延迟消息已被阻止时，不会将其加入队列。排查这类未入队的消息时，如果阻止消息的是发布 Hook，可以在 `info` 级别的日志中查看消息主题和发布者。
