# 遗嘱消息

EMQX 实现了 MQTT 的遗嘱消息功能。如果为客户端设置了遗嘱消息，在客户端意外断开连接时，EMQX 将把遗嘱消息发送给相关的订阅者，以便订阅者可以得知并更新客户端状态。

您可以使用客户端工具在 EMQX 中尝试此消息服务。本节介绍了如何使用 [MQTTX Desktop ](https://mqttx.app/zh)和 [MQTTX CLI](https://mqttx.app/zh/cli) 来模拟客户端尝试遗嘱消息的发布和接收。

## 遗嘱延迟间隔与遗嘱消息发布

在 MQTT 5.0 中，如果客户端在遗嘱延迟间隔到期前重连并恢复原会话，EMQX 不会发布待发送的遗嘱消息。要恢复原会话，客户端必须使用相同的客户端 ID，将 Clean Start 设为 false，且重连时原会话仍须存在。

如果原会话在遗嘱延迟间隔到期前终止，EMQX 会在会话终止时发布待发送的遗嘱消息。例如，如果遗嘱延迟间隔为 10 秒，会话过期间隔为 5 秒，且客户端未恢复会话，则原会话会在 5 秒后过期，EMQX 随即发布遗嘱消息。

:::tip 前置准备

- 了解 MQTT 的[遗嘱消息](./mqtt-concepts.md#遗嘱消息)。
- 能使用 [MQTTX](../../develop/clients/test-clients.md) 进行基本的发布和订阅操作。

:::

## 使用 MQTTX Desktop 发布遗嘱消息

1. 启动 EMQX 和 MQTTX Desktop。点击**新建连接**创建一个名为 `Demo` 的客户端连接作为发布者。

   - 在**名称**栏中输入 `Demo`。
   - 在本演示中，**服务器地址**使用本地主机 `127.0.0.1` 作为示例。

   ::: tip

   [MQTTX Desktop](../../develop/clients/test-clients.md#使用-mqttx-desktop-测试) 中介绍了更多详细的连接创建信息。

   :::

   <img src="./assets/retain-message-new-connection.png" alt="retain-message-new-connection-general" style="zoom:35%;" />

   将页面下拉，在 **Last Will and Testament** 部分，填写遗嘱消息的配置。

   - **遗嘱消息主题**：输入 `offline`。
   - **遗嘱消息 QoS**：保持默认值 `0`。
   - **遗嘱消息保留标志**：默认禁用。如果启用，遗嘱消息也将是一个保留消息。
   - **遗嘱消息**：输入 `I'm offline`。
   - **遗嘱消息延迟时间**：设置为 `5` 秒。

   其他设置保持默认。点击**连接**按钮。

   <img src="./assets/will-message-config.png" alt="will-message-config" style="zoom:35%;" />

2. 在**连接**窗格点击**+** -> **新建连接**，新建一个客户端连接作为订阅者。将**名称**设置为 `Subscriber`，**服务器地址**为 `127.0.0.1`，其他连接信息均保留默认值，点击**连接**。

3. 在 **Subscriber** 窗格中，点击**添加订阅**。在 **Topic** 文本框中输入 `offline`。其他设置保持默认，点击**确定**。

   <img src="./assets/will-message-sub.png" alt="will-message-sub" style="zoom:35%;" />

4. 在**连接**窗格中选择客户端 `Demo`。右键点击并选择**新建窗口**。在新窗口中，点击**连接**。

   <img src="./assets/will-message-new-window.png" alt="will-message-new-window" style="zoom:35%;" />

5. 关闭新窗口并等待 5 秒钟。客户端 `Subscriber` 将接收到遗嘱消息 `I'm offline`。

   <img src="./assets/will-message-pub.png" alt="will-message-pub" style="zoom:35%;" />

## 使用 MQTTX CLI 发布遗嘱消息

1. 使用一个客户端发起连接请求。将主题设置为 `t/1`，payload 设置为 `A will message from MQTTX CLI`：

   ```bash
   $ mqttx conn -h 'localhost' -p 1883 --will-topic 't/1' --will-message 'A will message from MQTTX CLI'
   Connected
   ```

2. 使用另一个客户端订阅主题 `t/1`，以接收遗嘱消息：

   ```bash
   mqttx sub -t 't/1' -h 'localhost' -p 1883 -v
   ```

3. 断开步骤 1 中指定的客户端连接，然后步骤 2 中指定的客户端将接收到遗嘱消息：

   ```bash
   topic:  t/1
   payload:  A will message from MQTTX CLI
   ```







