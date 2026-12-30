# 自动订阅

自动订阅是 EMQX 的 MQTT 扩展。客户端连接成功后，EMQX 按规则为其订阅指定主题，客户端无需发送 SUBSCRIBE 报文。在 EMQX 5.0 之前，此功能称为代理订阅。

## 检查权限和适用范围

规则适用于所有新建立的连接，包括发布者的连接。保存规则不会更新已有连接。要为每台设备分配独立的命令主题，可使用 `factory/${clientid}/command`，并在设备重新连接后检查实际的主题过滤器。

使用 [`hardened` 安全配置](../../guides/access-control/security-profile.md)时，EMQX 会验证主题过滤器、检查订阅权限和 MQTT 能力，并执行订阅钩子。使用 `legacy` 时，自动订阅会跳过这些检查和钩子。Dashboard 中关于自动订阅不检查权限的提示仅适用于 `legacy`。通过管理接口强制订阅是单独的特权操作。

## 通过 Dashboard 配置自动订阅

1. 使用有权管理规则的账号登录 Dashboard，进入**管理** → **自动订阅**，点击**添加**。
2. 按下表配置各字段，点击**添加**。管理 API 每次更新最多接受 20 条规则。

   | 字段 | 示例值 | 说明 |
   | --- | --- | --- |
   | **主题** | `factory/${clientid}/command` | 可使用固定主题过滤器或[占位符](#占位符)。 |
   | **QoS**（`qos`） | `1` | 可请求 `0`（默认）、`1` 或 `2`。投递 QoS 还受发布 QoS 限制。 |
   | **禁止本地转发**（`nl`） | `False` | `False`（`0`，默认）允许客户端收到自己发布的消息，`True`（`1`）则禁止。MQTT 5.0 不允许对共享订阅启用此选项。 |
   | **发布时状态保留**（`rap`） | `False` | 实时投递时，`False`（`0`，默认）清除 RETAIN 标志，`True`（`1`）保留该标志。此选项不影响消息存储。 |
   | **保留消息处理**（`rh`） | `0` | 对于普通订阅，`0`（默认）表示每次订阅都发送匹配的[保留消息](../../develop/mqtt/retained-messages.md)，`1` 表示仅在新建订阅时发送，`2` 表示不发送。建立共享订阅时，EMQX 不发送保留消息。 |

也可通过[配置文件](../../guides/configuration/configuration.md)添加以下规则。更新数组会替换整个列表，请保留仍需使用的规则。

```hocon
auto_subscribe.topics = [
  {
    topic = "factory/${clientid}/command"
    qos = 1
    nl = 0
    rap = 0
    rh = 0
  }
]
```

<a id="使用-mqttx-cli-尝试自动订阅"></a>

## 使用 MQTTX CLI 验证订阅

使用 [MQTTX CLI](../../develop/clients/test-clients.md) 建立连接，不发送 SUBSCRIBE 报文。示例使用本机的 EMQX，请根据部署环境调整地址、认证凭据和 TLS 设置。

```bash
mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i auto-device1
```

在**监控** → **订阅管理**中，按客户端 ID `auto-device1` 筛选，确认主题为 `factory/auto-device1/command`，QoS 为 `1`。连接成功并不代表订阅成功。客户端不会收到此次自动订阅的 SUBACK 报文。

<a id="使用-mqttx-desktop-尝试自动订阅"></a>

## 使用 MQTTX Desktop 验证消息投递

沿用 CLI 示例中的客户端 ID，验证设备能否在不主动订阅的情况下收到命令。

1. 按 Ctrl+C 停止 `mqttx conn`。该命令不显示收到的消息载荷。如果新连接使用相同的客户端 ID，EMQX 会断开原有连接。
2. 在 MQTTX Desktop 中使用客户端 ID `auto-device1` 连接到同一服务端，无需手动添加订阅。在 Dashboard 中确认自动订阅已生效。
3. 在终端中向设备发布命令。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i auto-command-publisher \
     -t factory/auto-device1/command -q 1 -m auto-command-001
   ```

4. 确认 `auto-device1` 收到 `auto-command-001`。发布者也匹配该规则，但它订阅的是 `factory/auto-command-publisher/command`。

### 对比固定主题

以下截图展示了另一个使用固定主题 `a/1` 的示例。早期版本的 Dashboard 部分字段名称有所不同。由于所有新连接的客户端都会订阅同一主题，请仅在隔离的测试环境中使用此规则。

1. 添加主题 `a/1`，其他选项保持默认值。确认规则出现在列表中。

   ![添加固定主题](./assets/auto-sub-dashboard.png)

   ![已保存的规则](./assets/auto-sub-dashboard-create.png)

2. 使用不同的客户端 ID 连接 `Demo` 和 `Subscriber`。通过 `Demo` 向 `a/1` 发布消息。由于**禁止本地转发**为 `False`，两个客户端都会收到消息。在 Dashboard 中检查这两个订阅。

   ![发布者连接设置](./assets/retain-message-new-connection.png)

   ![两个客户端订阅 a/1](./assets/auto-sub-dashboard-view.png)

3. 运行 `mqttx conn -h 127.0.0.1 -p 1883 -i emqx_c`，确认 `emqx_c` 也订阅了 `a/1`。测试后按 Ctrl+C 停止客户端。

   ![emqx_c 的订阅](./assets/auto-sub-emqx_c.png)

## 占位符

| 占位符 | 值 |
| --- | --- |
| `${clientid}` | 生效的客户端 ID。例如，客户端 ID 为 `emqx_c` 时，`a/${clientid}` 会解析为 `a/emqx_c`。 |
| `${username}` | 用户名。用户名未定义时，EMQX 跳过该规则并记录 `auto_subscribe_ignored`，原因为 `username_undefined`。 |
| `${host}` | EMQX 看到的对端 IP 地址，可能经过 NAT 或代理转换。 |
| `${port}` | 对端端口，重连后可能变化。 |

请验证未提供用户名或共用地址的客户端实际订阅的过滤器及权限。仅凭客户端标识或地址无法保证租户隔离。

## 修改或删除规则

保存更新后的列表，重新连接测试客户端，检查其[订阅](../../guides/dashboard/subscriptions/overview.md)和收到的消息。如果未生成订阅，请检查功能是否已启用、占位符取值、授权、能力限制和订阅钩子。

测试后删除测试规则。删除规则不会取消已有订阅。请显式取消订阅，或在确认无需保留会话状态后结束相关会话。
