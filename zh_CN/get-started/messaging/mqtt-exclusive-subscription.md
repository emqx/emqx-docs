# 排他订阅

<a id="排它订阅"></a>

使用 EMQX 的 `$exclusive/<filter>` 扩展，可将同一过滤器的排他订阅限定给一个客户端。例如，客户端 A 持有 `$exclusive/t/1` 时，EMQX 会拒绝客户端 B 对同一过滤器的排他订阅请求。

::: warning 排他订阅不能替代访问控制

排他订阅仅阻止其他客户端对完全相同的主题过滤器建立排他订阅，不会阻止它们使用匹配范围重叠的其他主题过滤器。

例如，当客户端 A 订阅 `$exclusive/t/1` 时，具有相应权限的客户端 B 仍可直接订阅不带 `$exclusive/` 前缀的 `t/1`，也可使用 `t/+` 等匹配范围重叠的主题过滤器。

如需限制哪些客户端可以接收消息，请配置[授权规则](../../develop/authorization/index.md)。

:::

<a id="通过配置文件配置排它订阅"></a>

## 启用排他订阅

排他订阅默认禁用。在 EMQX 配置文件中设置以下布尔配置项，应用配置后确认生效值为 `true`。

```hocon
mqtt.exclusive_subscription = true
```

<a id="使用-mqttx-cli-尝试排它订阅"></a>

## 使用 MQTTX CLI 测试两个订阅者

以下 [MQTTX](../../develop/clients/test-clients.md) 命令连接本机的 EMQX（`127.0.0.1:1883`）。如使用其他部署环境，请调整地址、认证凭据和 TLS 设置。请确认客户端具备相应的测试主题发布或订阅权限。

在第一个终端中订阅，等待 SUBACK 确认订阅成功。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i exclusive-owner -t '$exclusive/t/1' -q 1 -v
```

在第二个终端中使用不同的客户端 ID 请求相同的排他订阅。复用第一个客户端 ID 会导致会话接管。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i exclusive-contender -t '$exclusive/t/1' -q 1 -v
```

EMQX 会拒绝第二个订阅请求，并返回 MQTT 5.0 原因码 `0x97`（十进制 `151`）。在第三个终端中向原始主题发布消息，确认 `exclusive-owner` 收到消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t t/1 -q 1 -m command-001
```

<a id="使用-mqttx-desktop-尝试排它订阅"></a>

## 使用 MQTTX Desktop 测试排他订阅

1. 使用不同的客户端 ID 将 `Demo`、`Subscriber1` 和 `Subscriber2` 连接到同一服务端。

   ![本地连接设置](./assets/retain-message-new-connection.png)

2. 选择 `Subscriber1`，点击**添加订阅**，在 **Topic** 中输入 `$exclusive/t/1`，点击**确定**。

   ![第一个排他订阅](./assets/exclusive-sub-1.png)

3. 使用 `Subscriber2` 重复上述操作，确认 MQTTX 提示订阅失败。错误提示文字可能因客户端版本而异。

   ![第二个订阅请求被拒绝](./assets/exclusive-sub-2.png)

## 释放并验证排他订阅

使用第一个客户端取消订阅 `$exclusive/t/1`。在 CLI 示例中，可按 Ctrl+C 停止第一个订阅者，其会话过期间隔为零，断开后会话立即结束。持久会话可在连接断开后继续存在，因此在更换客户端前，请确认已移除原订阅。

使用第二个客户端重新订阅。如果使用 MQTTX Desktop，请选择 `Demo` 连接，在消息编辑器中将消息格式设为 **Plaintext**。订阅成功后，向 `t/1` 发布 `command-002`，确认第二个客户端收到消息。删除测试订阅并恢复原配置。禁用此功能无法证明客户端已处理完之前的消息。

<a id="订阅失败错误码"></a>

## 排查订阅失败问题

| MQTT 5.0 SUBACK 原因码 | 检查项 |
| --- | --- |
| `0x8F`（主题过滤器无效） | 检查过滤器语法以及是否启用了排他订阅。 |
| `0x97`（超出配额） | 检查其他客户端是否已持有该排他订阅。 |
| `0x87`（未授权） | 检查客户端的订阅权限。 |

MQTT 3.1.1 使用 `0x80` 表示订阅失败。请查看服务端日志了解原因。如需在多个客户端之间分配消息，请使用[共享订阅](../../develop/mqtt/shared-subscriptions.md)。
