# 共享订阅

使用共享订阅让多个客户端分担工作。每次发布消息时，EMQX 从每个匹配的共享订阅中选择一个成员接收消息。不同组可以分别收到同一条消息。

<a id="带群组的共享订阅"></a>

## 选择组名和主题过滤器

订阅 `$share/<group>/<filter>`。组名不能为空，也不能包含 `/`、`+` 或 `#`。主题过滤器可以包含[通配符](../../develop/mqtt/wildcard-subscriptions.md)。只有组名和主题过滤器都相同的客户端才会分担同一份工作。发布消息时使用不带共享订阅前缀的原始主题。

例如，`s1`、`s2` 和 `s3` 订阅 `$share/g1/t1`，`s4` 和 `s5` 订阅 `$share/g2/t1`。发布者向 `t1` 发送 `msg1` 时，`g1` 和 `g2` 各有一个客户端收到消息。

![两个组订阅同一主题 t1](./assets/shared_subscription_group.png)

<a id="使用-mqttx-cli-尝试共享订阅"></a>

## 使用 MQTTX CLI 验证消息投递

以下 [MQTTX](../../develop/clients/test-clients.md) 命令连接本机的 EMQX（`127.0.0.1:1883`）。如使用其他部署环境，请调整地址、认证凭据和 TLS 设置。

对于共享订阅，EMQX 会去掉 `$share/<group>/` 前缀，再检查客户端对实际主题过滤器的订阅权限。本例中，两个组的订阅者都需具备订阅 `factory/jobs` 的权限，发布者须有权向该主题发布消息。

启用共享订阅，并为每个客户端指定不同的客户端 ID。分别在四个终端中运行以下命令，等待所有订阅成功。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i worker-a1 -t '$share/a/factory/jobs' -q 1 -v
```

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i worker-a2 -t '$share/a/factory/jobs' -q 1 -v
```

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i worker-b1 -t '$share/b/factory/jobs' -q 1 -v
```

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i worker-b2 -t '$share/b/factory/jobs' -q 1 -v
```

在第五个终端中发布两条任务消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/jobs -q 1 -m job-001
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/jobs -q 1 -m job-002
```

确认每条任务消息在 `a` 组和 `b` 组中各有一个订阅者收到。每条发布命令都会新建连接，因此同一个订阅者可能收到两条消息。如需验证轮询，请保持发布者连接。测试后按 Ctrl+C 停止订阅者。示例中的会话会在断开连接时过期。

<a id="使用-mqttx-desktop-尝试共享订阅"></a>

## 使用 MQTTX Desktop 验证消息投递

本示例将四个订阅者分成两组。每发布一条消息，每组应各有一个订阅者收到该消息。

1. 将发布者 `Demo` 和四个订阅者 `Subscriber1` 至 `Subscriber4` 连接到同一服务端，为每个连接设置不同的客户端 ID。

   ![本地发布者连接](./assets/retain-message-new-connection.png)

2. 依次选择各订阅者，点击**添加订阅**，在 **Topic** 中输入过滤器并点击**确定**。前两个订阅者使用 `$share/a/t/1`，后两个使用 `$share/b/t/1`。

   ![在 MQTTX 中添加共享订阅](./assets/shared-subscription.png)

3. 使用 `Demo` 向 `t/1` 发布两次消息。下图展示了一种可能的分配结果，实际接收消息的客户端可能不同。

   ![两个组接收第一条消息](./assets/shared-subscription-1.png)

   ![两个组接收第二条消息](./assets/shared-subscription-2.png)

<a id="配置共享订阅策略"></a>

## 选择调度策略

<a id="共享订阅调度策略"></a>

### 比较调度策略

要控制同一组内使用相同过滤器的订阅者如何分担消息，请设置 `mqtt.shared_subscription_strategy`。

| 策略 | EMQX 选择订阅者的方式 |
| --- | --- |
| `round_robin`（默认） | 每个发布进程独立轮询组内成员。不同发布者可能连续选中同一成员。 |
| `round_robin_per_group` | 同一节点上的发布者按组名和过滤器共用轮询计数器。各节点独立计数。 |
| `random` | 随机选择成员。消息量较小时分配可能不均。 |
| `sticky` | 只要已选成员仍可用，发布进程就继续向该成员投递，便于在同一订阅者上维护处理状态。 |
| `local` | 优先选择发布节点上的成员，以减少跨节点流量。如果本地没有可用成员，则从集群中随机选择。 |
| `hash_clientid` | 根据发布者的客户端 ID 计算哈希值，将同一客户端的消息分配给同一成员。 |
| `hash_topic` | 根据发布主题计算哈希值，将同一主题的消息分配给同一成员。 |

<a id="初始-sticky-选择策略"></a>

### 选择初始 Sticky 订阅者

使用 `sticky` 时，可将 `mqtt.shared_subscription_initial_sticky_pick` 设为 `random`（默认）、`local`、`hash_clientid` 或 `hash_topic`。当前成员不可用时，EMQX 会重新选择。

发布者重连会重置其发布进程维护的轮询进度和 Sticky 选择。成员变化可能改变哈希分配结果。以上策略均无法保证[全局消息顺序](../../develop/mqtt/message-ordering.md)或应用恰好处理一次消息。

<a id="通过-dashboard-配置策略"></a>

### 在 Dashboard 中配置策略

1. 导航至 **管理** → **MQTT 配置** → **通用**。
2. 确保**允许共享订阅**已启用。
3. 从下拉列表中选择所需的**共享订阅策略**。默认为 `round_robin`。
4. 如果选择了 `sticky`，需配置合适的**共享订阅初始 Sticky 选择策略**。默认为 `random`。
5. 点击**保存修改**。

这些设置会立即生效，使 EMQX 能够调整消息调度逻辑，而无需客户端进行任何额外配置。

<a id="共享订阅与会话"></a>

<a id="处理消费者断开连接的情况"></a>

## 处理订阅者断开连接的情况

如果其他订阅者可以接替工作，请在 MQTT 5.0 中将会话过期间隔设为 `0`，或在 MQTT 3.1.1 中将 Clean Session 设为 `true`。如需允许短暂中断，可设置较短的非零会话过期间隔。客户端断开后，尚未过期的内存会话仍可能被分配到消息。长时间离线可能导致[会话队列](../../develop/design/inflight-window-and-message-queue.md)溢出。

内存会话过期时，EMQX 可将队列中的 QoS 1 和 QoS 2 共享消息以及飞行窗口中的 QoS 1 共享消息重新分配给其他成员。此机制不适用于 QoS 0 消息或飞行窗口中的 QoS 2 消息。会话接管和管理员踢出客户端不会触发此类重新分配。上述重新分配规则适用于内存会话。共享订阅组没有独立的消息队列，因此最后一个会话过期后，组内不会为后续订阅者保留积压消息。

调度确认并不意味着应用已完成消息处理。订阅者应支持幂等处理，即多次处理同一条消息与仅处理一次产生相同的业务结果。如需持久存储任务，请比较[消息队列](../../develop/message-queue/message-queue-concept.md)和[持久会话](../../guides/durability/durability_introduction.md)。

<a id="已废弃的-queue-前缀"></a>

## 检查兼容性并排查投递问题

- 新建共享订阅时使用 `$share/`。旧语法 `$queue/` 已废弃。启用消息队列后，`$queue/` 由该功能专用。未启用时，`$queue/t/1` 等同于 `$share/$queue/t/1`。
- 共享订阅不会回放保留消息。如需获取初始状态，请使用普通订阅。MQTT 5.0 禁止为共享订阅启用 **No Local**。
- 如果多个成员收到同一条消息，请检查普通订阅或重叠的过滤器。如果无人收到消息，请检查 SUBACK、组名、过滤器、权限、共享订阅设置和离线会话。
- 从 EMQX 6.3.4 开始，使用默认的 v3 路由模式时，Core 节点会清理已离开集群的节点或已离线 15 分钟的 Replicant 节点上注册的共享订阅成员。Core 节点之间的网络分区恢复后，各节点会恢复本地的共享订阅成员关系。
