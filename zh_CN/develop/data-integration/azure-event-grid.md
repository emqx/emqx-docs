---
description: "将本地 MQTT 消息正文发布到 Event Grid MQTT 命名空间的 devices/emqx-docs/messages 主题。"
---

# 将 MQTT 消息发送到 Azure Event Grid

将本地 MQTT 消息正文发送到 Event Grid MQTT 命名空间中的 `devices/emqx-docs/messages`，并在远端订阅客户端验证接收结果。

## 前提条件

- 准备已启用 MQTT 的 Azure Event Grid 命名空间。从 Azure 门户复制实际 MQTT 端点。
- 本例使用 **X.509 客户端认证**。准备客户端证书和私钥，按命名空间的认证配置注册客户端身份或 CA 证书链，并配置主题空间及发布、订阅权限绑定。参见 [Microsoft 证书认证配置](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-certificate-chain-client-authentication)。
- 准备独立的已认证测试客户端，避免替换 EMQX 的连接会话。使用已注册的客户端认证名称，并为两个连接设置不同的客户端 ID。
- 使用 EMQX 企业版 6.3，确保各节点可以通过 TCP 端口 `8883` 访问 Event Grid MQTT 端点。下文 MQTTX 命令使用本地 EMQX 的 `127.0.0.1:1883`，如有需要请添加本地监听器要求的凭据和 TLS 设置。

## 创建连接器

在**数据集成** -> **连接器**中创建 **Azure Event Grid** 连接器，将其命名为 `my-event-grid`。

| 字段 | 值 |
| --- | --- |
| **服务器地址** | 命名空间的 MQTT 端点，端口为 `8883`。 |
| **MQTT 版本** | 本例使用 `5.0`。 |
| **用户名** | 已注册的客户端认证名称。如果已配置其他认证名称来源，则按实际设置填写。 |
| **密码** | 此 X.509 认证示例中留空。 |
| **启用 TLS** | 启用，配置用于验证服务端的 CA、客户端证书和对应的私钥。 |
| **清除会话**（Clean Start） | 本次隔离测试中启用。 |
| **连接池大小** | 首次测试设为 `1`。 |

如需固定的会话标识，请配置**静态客户端 ID 条目**。将条目分配给实际运行连接的 EMQX 节点，使用独立的客户端 ID，并将该条目的用户名设为客户端认证名称。配置静态条目后，只有显式分配到的节点会建立连接。请确保会话数未超出命名空间限制。

点击**测试连接**，再点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。有关认证、会话限制及支持的 MQTT 功能，请参见[配置参考](azure-event-grid-reference.md)。

## 创建发送规则

在**数据集成** -> **规则**中创建 `mqtt-to-event-grid`，输入：

```sql
SELECT * FROM "t/#"
```

在**动作输出**中选择 **Azure Event Grid** 并创建动作。将动作命名为 `event-grid-send`，填写：

| 字段 | 值 |
| --- | --- |
| **连接器** | `my-event-grid` |
| **主题** | `devices/emqx-docs/messages` |
| **QoS** | `1` |
| **Retain** | `false` |
| **消息内容** | `${payload}` |

创建动作并保存规则。Event Grid 支持 QoS 0 和 1，不能原样转发输入的 QoS 2。目标主题必须属于 EMQX 身份有权发布的主题空间。

## 验证远端消息

在 MQTTX Desktop 中配置独立的 Event Grid 测试客户端。使用端口 `8883` 和 MQTT over TLS，按要求将用户名设为客户端认证名称，并填入独立的客户端 ID、证书和私钥。以 QoS 1 订阅 `devices/emqx-docs/messages`，等待订阅成功。

在**本地 EMQX 客户端**所在机器上发布：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-grid-out-001","temperature":25.6}'
```

确认 Event Grid 测试客户端收到了该消息正文。消息是否送达以客户端结果为准。如果连接已成功但未收到消息，请检查两个客户端的主题空间权限绑定，以及 Sink 实际使用的发布主题。

## 清理

断开测试客户端，停用规则并移除测试动作。如果接收流程仍在使用该连接器，请保留连接器。按 Azure 的资源管理流程移除本次测试专用的客户端、证书、主题权限或命名空间资源。

接下来可[接收 Event Grid 消息](azure-event-grid-receive.md)，或查看[投递行为](delivery.md)。
