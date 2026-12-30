# 通配符订阅

使用 MQTTX Desktop 比较两种订阅对同一组温度读数的匹配结果。发布消息时请指定具体的主题名，仅在订阅的主题过滤器中使用[通配符](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Topic_Names_and)。匹配范围过宽可能增加服务端和客户端的负载。有关过滤器设计和故障排查，请参见[通配符订阅](../../develop/mqtt/wildcard-subscriptions.md)。

## 单层通配符

`+`（U+002B）占据一个完整的主题层级，可以匹配空层级。它可以出现在过滤器的开头、中间或末尾，也可以在多个层级重复使用，或与末尾的 `#` 组合使用。

| 主题过滤器 | 匹配结果 |
| --- | --- |
| `+`、`sensor/+` | 分别匹配单层主题和 `sensor` 下恰好有一个层级的主题。 |
| `sensor/+/temperature` | 匹配 `sensor/1/temperature` 和 `sensor/2/temperature`，不匹配 `sensor/temperature` 或 `sensor/bedroom/1/temperature`。 |
| `sensor+` | 无效。通配符 `+` 必须占据一个完整的层级。 |

## 多层通配符

`#`（U+0023）匹配零个或多个层级，必须占据最后一个完整的层级。例如，`sensor/#` 匹配 `sensor`、`sensor/temperature` 和 `sensor/1/temperature`。`sensor/bedroom#` 和 `sensor/#/temperature` 均为无效过滤器。以 `#` 或 `+` 开头的过滤器无法匹配以 `$` 开头的主题。

## 使用 MQTTX Desktop 尝试通配符订阅

创建两个客户端 ID 不同的连接。发布者需要有权向测试主题发布消息，订阅者需要有权订阅两个主题过滤器。以下示例假设 EMQX 在本机运行。如果使用其他部署环境，请根据实际情况设置监听器地址、认证凭据和 TLS 参数。

1. 启动 EMQX 和 MQTTX Desktop。点击**新建连接**创建一个名为 `Demo` 的客户端连接作为发布者。

   - 在**名称**栏中输入 `Demo`。
   - 在本演示中，**服务器地址**使用本地主机 `127.0.0.1` 作为示例。
   - 其它设置保持默认，点击**连接**。

   ::: tip

   [MQTTX Desktop](../../develop/clients/test-clients.md#使用-mqttx-desktop-测试) 中介绍了更多详细的连接创建信息。

   :::

   <img src="./assets/new-connection.png" alt="发布者连接设置" style="zoom:40%;" />

2. 在**连接**区域点击 **+**。使用相同的服务器设置，将**名称**设为 `Subscriber`，点击**连接**。

3. 选择 `Subscriber`，点击 **+ 添加订阅**。在 **Topic** 中输入 `testtopic/+/temperature`，点击**确定**，等待订阅成功。

   <img src="./assets/wildcard-sub-1.png" alt="单层通配符订阅" style="zoom: 40%;" />

4. 选择 `Demo`，将消息格式设为 JSON，向主题 `testtopic/room1/temperature` 发送 `{"msg":"28 degree"}`，再向主题 `testtopic/room2/temperature` 发送相同的消息。

   <img src="./assets/wildcard-sub-2.png" alt="向两个房间的主题发布温度消息" style="zoom:38%;" />

5. 选择 `Subscriber`，确认收到了两条消息。单层通配符 `+` 可以匹配 `room1` 或 `room2`。

   <img src="./assets/wildcard-sub-3.png" alt="订阅者收到两个房间的温度消息" style="zoom:40%;" />

6. 点击 **+ 添加订阅**，在 **Topic** 中输入 `testtopic/#`，点击**确定**，等待订阅成功。

7. 选择 `Demo`，向主题 `testtopic/bedroom/room1/temperature` 发送相同的 JSON 消息。

8. 选择 `Subscriber`，确认只有 `testtopic/#` 匹配新消息的主题。`bedroom/room1` 占两个主题层级，一个 `+` 只能匹配一层。

   <img src="./assets/wildcard-sub-4.png" alt="仅匹配多层通配符的消息" style="zoom:40%;" />
