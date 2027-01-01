---
description: "使用 MQTTX 消费队列消息、分担任务并验证最后值语义。"
---

# 从消息队列消费消息

<a id="消息队列快速开始"></a>
<a id="目标"></a>

使用 MQTTX 在没有订阅者时发布消息，再让两个订阅者分担任务，最后验证如何为每个发布者保留最新配置。每项测试可使用 MQTTX Desktop，也可在 Bash 中运行对应的 MQTTX CLI 命令。

## 前置条件

- 在 EMQX 测试实例中[启用消息队列](./message-queue-task.md#dashboard)，并确保可以访问 Dashboard（`http://localhost:18083`）。
- 使用 [MQTTX](https://mqttx.app/zh) 或其他 MQTT 5.0 客户端连接到 `mqtt://127.0.0.1:1883`。监听器不能配置挂载点。示例命令假设本地连接无需认证，如需认证，请提供凭据。在 MQTTX Desktop 中创建连接时，请将 **MQTT Version** 设为 **5.0**。
- 检查[队列访问权限](./message-queue-concept.md#安全注意事项)，并使用未占用的队列名称和主题。

<a id="测试消息队列核心功能"></a>
<a id="步骤-1-创建一个队列"></a>

## 1. 创建常规队列

1. 在 Dashboard 中打开**队列**页面。如果列表为空，点击**创建队列**。如果已有队列，点击**创建**。
2. 将**名称**设为 `my_queue`，将**过滤主题**设为 `demo/topic`。
3. 在**派发策略**中选择**随机**，将**数据保留期**设为 7 天，关闭**最后值语义**。
4. 点击**创建**，确认列表中出现 `my_queue`。

<a id="步骤-2-发布消息"></a>

## 2. 在订阅前发布消息

在 MQTTX Desktop 中连接客户端 ID 为 `publisher` 的发布者。将 **Topic** 设为 `demo/topic`，选择 **QoS 1** 和 **Plaintext**，在消息编辑区依次输入 `{"msg":"Hello 1"}` 和 `{"msg":"Hello 2"}`，分别发送。两条消息都发布完成后再订阅队列。

如果使用 MQTTX CLI，请运行以下命令发布这两条消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i publisher -t demo/topic -m '{"msg":"Hello 1"}'
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i publisher -t demo/topic -m '{"msg":"Hello 2"}'
```

<a id="步骤-3-订阅并消费消息"></a>

## 3. 消费已存储的消息

在 MQTTX Desktop 中连接 `worker-a`，点击 **New Subscription**。将 **Topic** 设为 `$queue/my_queue`，将 **QoS** 从 **0** 改为 **1**，点击 **Confirm**。您也可以订阅 `$queue/my_queue/demo/topic`。

使用 MQTTX CLI 时，请用单引号括起订阅主题，以保留 `$` 前缀。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i worker-a -t '$queue/my_queue' -v
```

您应在 `demo/topic` 上收到这两条消息。请保持该订阅者在线。

<img src="./assets/consume_message.png" alt="MQTTX 收到的队列消息" style="zoom:67%;" />

<a id="模拟多订阅者与派发策略"></a>

## 4. 添加第二个订阅者

在 MQTTX Desktop 中连接 `worker-b` 并添加相同的订阅，或在第二个终端运行以下命令。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i worker-b -t '$queue/my_queue' -v
```

两个客户端都订阅成功后，使用发布者或第三个终端向 `demo/topic` 发布 10 条消息。

```bash
for i in {1..10}; do
  mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t demo/topic -q 1 -m "message-$i"
done
```

<a id="派发策略对投递的影响"></a>

查看两个客户端收到的消息。本次测试中，每条消息只发给一个订阅者。随机派发时，两个订阅者收到的消息数量可能不同。

<a id="修改派发策略"></a>

在**队列**页面点击 `my_queue` 对应的**编辑**，将**派发策略**改为**轮询**，点击**保存**。断开两个订阅者的连接，等待原队列消费者停止（默认空闲时间为 30 秒）。重新连接两个客户端，确认两个订阅均已生效后，再发布一批消息。当两个订阅者均可用时，EMQX 会轮流向它们派发消息。

<a id="测试最后值语义"></a>
<a id="步骤-2-创建带最后值语义的队列"></a>

## 5. 为每个发布者保留最新值

在**队列**页面点击**创建**，添加另一个队列 `config_queue`，将**过滤主题**设为 `device/config`。派发策略和数据保留期与第 1 步相同。开启**最后值语义**，将**队列键表达式**设为 `message.from`。点击**创建**保存队列。详情见[队列键表达式](./message-queue-task.md#队列键表达式)。

<a id="步骤-3-发布消息"></a>

订阅前，使用 `publisher` 以 QoS 1 向 `device/config` 依次发送 `{"ssid":"wifi1"}` 和 `{"ssid":"wifi2"}`。两次发布必须使用相同的客户端 ID。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i publisher -t device/config -m '{"ssid":"wifi1"}'
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i publisher -t device/config -m '{"ssid":"wifi2"}'
```

<a id="步骤-4-订阅该队列"></a>

连接 `subscriber`，以 QoS 1 订阅 `$queue/config_queue`。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i subscriber -t '$queue/config_queue' -v
```

您应只收到 `{"ssid":"wifi2"}`。两条消息的键相同，因此第二条消息在第一条被消费前将其覆盖。

队列键对所有匹配的主题生效。如果设备发布多个相互独立的配置项，请在队列键中包含配置项标识或主题，避免不同配置项的更新相互覆盖。

<a id="步骤-1-删除已有队列"></a>

## 排查问题并清理测试资源

如果未收到预期消息，请检查[队列配置和日志](./message-queue-task.md#常见问题与故障排查)。停止测试客户端（在各订阅终端按 Ctrl+C）。在**队列**页面分别点击两个测试队列对应的**操作**列中的**删除**，再点击**确定**。从 EMQX 6.3.3 开始，删除操作在后台执行。请等队列从列表中消失后再复用名称。
