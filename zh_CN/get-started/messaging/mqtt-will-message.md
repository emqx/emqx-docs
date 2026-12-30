# 遗嘱消息

客户端可在 CONNECT 报文中设置遗嘱消息。连接异常断开时，EMQX 发布遗嘱消息，通知匹配的订阅者。离线事件表示服务端失去了与设备的连接，此时设备本身可能仍在运行。

<a id="使用-mqttx-cli-发布遗嘱消息"></a>

## 使用 MQTTX CLI 测试异常断开

以下 [MQTTX](../../develop/clients/test-clients.md) 命令连接本机的 EMQX（`127.0.0.1:1883`）。如使用其他部署环境，请调整地址、认证凭据和 TLS 设置。请确认设备有权向遗嘱主题 `factory/device1/status` 发布消息，观察客户端有权订阅该主题。

在 macOS 或 Linux 系统的第一个终端中启动观察客户端，等待订阅成功。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i will-observer -t factory/device1/status -q 1 -v
```

在第二个终端中启动专用的后台测试客户端，在当前 Shell 中保存其进程 ID。

```bash
mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i will-device \
  --reconnect-period 0 --will-topic factory/device1/status \
  --will-message offline-001 --will-qos 1 &
will_test_pid=$!
```

等待 MQTTX 提示连接成功。在同一终端中仅终止刚启动的测试进程，使其不发送 DISCONNECT 报文。

```bash
kill -KILL "$will_test_pid"
```

观察客户端应在 `factory/device1/status` 上收到 `offline-001`。未设置遗嘱延迟间隔时，EMQX 检测到异常断开后即可发布遗嘱消息。与套接字关闭相比，网络中断可能需要更长时间才能被检测到。评估检测时间时，请检查 [Keep Alive 设置](../../guides/configuration/mqtt.md#keep-alive-设置)。

正常断开连接时发送的 DISCONNECT 报文会取消遗嘱消息。关闭窗口也可能触发正常断开。在 MQTT 5.0 中，客户端还可在 DISCONNECT 报文中指定原因码 `0x04`（Disconnect with Will Message），明确要求发布遗嘱消息。

<a id="遗嘱延迟间隔与遗嘱消息发布"></a>

## 为重连预留时间

在 MQTT 5.0 中，遗嘱延迟间隔到期或会话结束时，EMQX 会发布待发送的遗嘱消息，以先发生的事件为准。会话过期间隔为零时，断开连接后会话立即结束。例如，遗嘱延迟间隔为 10 秒、会话过期间隔为 5 秒时，客户端最多有 5 秒时间恢复会话。

保持观察客户端在线。在第二个终端中将会话过期间隔设为 30 秒，遗嘱延迟间隔设为 5 秒。

```bash
mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i will-device \
  --reconnect-period 0 --session-expiry-interval 30 \
  --will-delay-interval 5 --will-topic factory/device1/status \
  --will-message offline-delayed-001 --will-qos 1 &
will_test_pid=$!
```

连接成功后，使用新保存的进程 ID 再次运行 `kill -KILL "$will_test_pid"`。如果客户端没有重连，观察客户端应在 EMQX 检测到断开约 5 秒后收到 `offline-delayed-001`。如需取消待发送的遗嘱消息，请在延迟间隔到期前使用相同的客户端 ID 重连，将 **Clean Start** 设为 `false`，并确认已恢复原会话。创建新会话会结束原会话。

<a id="使用-mqttx-desktop-发布遗嘱消息"></a>

## 在 MQTTX Desktop 中配置遗嘱消息

本示例使用 `Demo` 模拟意外离线的设备，使用 `Subscriber` 接收该设备的遗嘱消息。

1. 连接 `Subscriber`，点击**添加订阅**，订阅 `offline`，等待订阅成功。

   ![观察客户端订阅 offline](./assets/will-message-sub.png)

2. 新建另一个名为 `Demo` 的连接。选择 MQTT 5.0，在 **Advanced** 中关闭 **Auto Reconnect**（自动重连），将 **Session Expiry Interval**（会话过期间隔）设为 30 秒。

   ![设备连接设置](./assets/retain-message-new-connection.png)

3. 在 **Last Will and Testament** 区域配置以下字段，然后点击**连接**。

   | 字段 | 值 |
   | --- | --- |
   | **遗嘱消息主题** | `offline` |
   | **遗嘱消息** | `I'm offline` |
   | **遗嘱消息 QoS** | `0` |
   | **遗嘱消息保留标志** | 禁用 |
   | **Will Delay Interval**（遗嘱延迟间隔） | 5 秒 |

   ![设备的遗嘱消息设置](./assets/will-message-config.png)

   ::: tip MQTTX Desktop 1.13.1
   如果连接失败并提示 `Connection refused: Protocol Error`（`0x82`），可能是 MQTTX 在遗嘱属性中发送了空的响应主题。请在 **Last Will and Testament** 中将 **Response Topic** 设为有效的主题名，例如 `test/response`，然后重新连接。MQTT 5.0 允许省略此属性。
   :::

4. 仅中断设备的网络连接。保持观察客户端在线，确认服务端检测到异常且延迟间隔到期后，观察客户端收到 `I'm offline`。如果两个连接使用同一网络接口，请使用上述 CLI 测试方法。

   ![观察客户端收到遗嘱消息](./assets/will-message-pub.png)

## 上报设备状态

- 在消息中加入设备 ID 和事件 ID，便于消费者识别重复事件。QoS 确认无法证明应用已完成处理。
- 如需让新订阅者获取最新状态，请将遗嘱消息设为 `offline` 并启用[消息保留](../../develop/mqtt/retained-messages.md)。连接成功后，向同一主题发布保留消息 `online`。计划停机前，先发布保留消息 `offline`，再正常断开。
- EMQX 发布遗嘱消息时会检查发布权限和封禁记录。权限变化、消息过期、路由和订阅者在线情况都可能影响投递。
- 停止测试客户端。如果保留了测试状态，请向同一主题发布有效载荷为零字节的保留消息以清除该状态。
