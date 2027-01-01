# 延迟发布

向 `$delayed/<time>/<topic>` 发布消息，EMQX 会在指定时间将消息发布到 `<topic>`。订阅者只需订阅不带前缀的最终主题。此功能是 EMQX 的 MQTT 扩展，与[遗嘱延迟](../../develop/mqtt/will-messages.md)和会话队列相互独立。

请启用延迟发布，并分别授予客户端对最终主题的发布和订阅权限。[MQTTX](../../develop/clients/test-clients.md) 示例使用本机的 EMQX（`127.0.0.1:1883`）。请根据部署环境调整地址、认证凭据和 TLS 设置。

## 使用 MQTTX CLI 延迟发布

在第一个终端中订阅最终主题，等待订阅成功。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i delayed-reader \
  -t factory/device1/command -q 1 -v
```

在第二个终端中发送一条延迟 5 秒发布的消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 \
  -t '$delayed/5/factory/device1/command' -q 1 -m delayed-command-001
```

约 5 秒后，确认订阅者在 `factory/device1/command` 上收到 `delayed-command-001`。发布者收到确认或消息从待发布列表中消失，都不能证明订阅者已收到消息。按 Ctrl+C 停止订阅客户端。

## 使用 MQTTX Desktop 延迟发布

1. 使用不同的客户端 ID 将 `Demo` 和 `Subscriber` 连接到同一服务端。

   ![发布者连接设置](./assets/retain-message-new-connection.png)

2. 选择 `Subscriber`，点击**添加订阅**，在 **Topic** 中输入 `x/y`，点击**确定**。

   ![订阅 x/y](./assets/delay-publish-sub.png)

3. 选择 `Demo`，在消息编辑器中选择 **Plaintext**，向 `$delayed/10/x/y` 发布 `Delayed Message`。
4. 约 10 秒后，确认 `Subscriber` 在 `x/y` 上收到该消息。

   ![收到延迟消息](./assets/receive-delayed-message.png)

## 指定发布时间

| `<time>` 的取值 | 调度方式 |
| --- | --- |
| `0` 至 `42949669` | 从消息时间戳起算的延迟秒数，最长约 497 天。`0` 表示消息可立即发布。 |
| 大于或等于 `42949670` | Unix 时间戳（秒），与服务端当前时间之差的绝对值不得超过 `42949670` 秒。有效的过去时间表示消息已到期。 |

例如，`$delayed/60/a/b` 表示 1 分钟后向 `a/b` 发布消息。如需指定绝对时间，请将 `$delayed/<time>/chat/id` 中的 `<time>` 替换为有效范围内的时间戳。请同步各节点的时钟。服务端负载可能影响实际投递时间。

如果时间值缺失、为负数、不是整数或超出范围，或者最终主题为空，EMQX 会拒绝该请求。

## 通过 Dashboard 配置延迟发布

::: warning 待发布的消息
禁用延迟发布会清除受影响节点上待发布的消息。禁用前，请在**监控** → [延迟发布](../../guides/dashboard/delay-pub.md)中检查这些消息，等待发布完成或手动取消。
:::

1. 在 Dashboard 中，进入**管理** → **延迟发布**，或点击待发布消息列表中的**设置**。
2. 打开**启用延迟发布**开关。
3. 如需限制待发布的消息数量，打开**最大延迟消息数**开关并输入上限，例如 `100`。
4. 点击**保存修改**。

![延迟发布设置](./assets/delay-publish-dashboard.png)

以下 HOCON 配置展示了默认值。

```hocon
delayed {
  enable = true
  max_delayed_messages = 0
}
```

`0` 表示不限制消息数量。请根据节点资源设置上限。队列满后，EMQX 无法存储新的延迟消息，并记录 `store_delayed_message_fail`。请确认启动时已加载该功能，并检查[生效配置](../../guides/configuration/configuration.md)。

## 检查路由和投递

- **挂载点**：EMQX 先解析 `$delayed/`，再执行授权检查并应用[监听器挂载点](../../guides/configuration/listener.md#挂载点-mountpoint)。挂载点为 `mp/` 时，向 `$delayed/5/t` 发布消息会将最终主题挂载为 `mp/t`。同一监听器上的客户端订阅 `t` 即可。
- **存储**：待发布消息存储在各节点的本地磁盘上，其他节点不会接管。重启时请保留节点数据。
- **授权**：使用 [`hardened` 安全配置](../../guides/access-control/security-profile.md)时，EMQX 在到期发布时使用保存的客户端上下文检查黑名单，并绕过授权缓存重新检查最终主题的发布权限。缺少上下文的旧记录会被丢弃。使用 `legacy` 时，此阶段仅检查发布者的客户端 ID 是否在黑名单中。
- **投递**：EMQX 将到期消息交给异步发布流程后即删除待发布记录。请检查消息所在节点、日志、最终主题、订阅、QoS、消息过期时间和会话状态。延迟发布不会创建离线订阅。如需确认处理结果，可考虑使用[消息队列](../../develop/message-queue/message-queue-concept.md)。
- **慢订阅**：从 EMQX 6.3.4 开始，慢订阅统计不计入配置的延迟时间。
- **消息过期**：从 EMQX 6.3.4 开始，MQTT 5.0 消息过期间隔（Message Expiry Interval）从 EMQX 重新发布消息时开始计算。即使延迟时间超过该间隔，EMQX 仍可能投递消息。滚动升级期间，运行旧版本的节点仍使用原始发布时间戳。
- **会话恢复**：在 EMQX 6.3.4 中，订阅者恢复[持久会话](../../guides/durability/management.md)后，仍可能通过非共享订阅收到已过期的 QoS 1 或 QoS 2 消息。对于有时限要求的命令，请在消息载荷中指定绝对截止时间，并在订阅端执行命令前检查是否已超过该时间。

## 通过延迟重新发布清除保留消息

即使 `retainer.stop_publish_clear_msg` 为 `true`，重新发布动作仍可将设置了 RETAIN 标志且载荷为空的延迟消息加入队列。在消息到期且 EMQX 处理清除请求之前，[保留消息](../../develop/mqtt/retained-messages.md)仍然存在。

从 EMQX 6.3.4 开始，延迟消息成功入队时，EMQX 将重新发布动作计为成功。如果 EMQX 阻止发布或队列已满，则将该动作计为失败。成功入队的消息会计入接收消息数，可能触发 TPS 告警。
