---
description: "订阅 Event Grid MQTT 消息，并在本地 EMQX 中重新发布到带 azure/ 前缀的主题。"
---

# 将 Azure Event Grid 消息接收到 EMQX

订阅 Event Grid MQTT 消息，并将其重新发布到本地 EMQX 中带 `azure/` 前缀的主题。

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

## 创建 Source 和规则

1. 在**数据集成** -> **规则**中创建 `event-grid-to-mqtt`。
2. 在**数据输入**中移除默认的**消息**输入，选择**添加输入** -> **Azure Event Grid** -> **创建 Source**。
3. 将 Source 命名为 `event-grid-in`，选择连接器 `my-event-grid`。
4. 将**主题**填为 `devices/event-grid-test/messages`，**QoS** 设为 `1`。EMQX 身份须有权订阅此主题空间。请使用与发送示例不重叠的主题，避免消息循环。
5. 创建 Source，并确认 SQL 为：

```sql
SELECT * FROM "$bridges/azure_event_grid:event-grid-in"
```

在**动作输出**中添加**重新发布**：

| 字段 | 值 |
| --- | --- |
| **主题** | `azure/${topic}` |
| **QoS** | `1` |
| **Retain** | `false` |
| **消息内容** | `${payload}` |

保存规则。需要多个 Source 连接时，可用[共享订阅](azure-event-grid-reference.md#主题权限和-qos)在成员间分发消息。建议先验证单连接流程。

## 验证本地消息

在本地 EMQX 客户端所在的机器上先订阅：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i event-grid-check-sub -t azure/devices/event-grid-test/messages -q 1
```

等待本地订阅成功且 Source 已连接。使用 MQTTX Desktop 连接独立的 Event Grid 测试客户端，配置其 TLS 证书、客户端认证名称和唯一的客户端 ID。以 QoS 1 向 `devices/event-grid-test/messages` 发布 `{"test_id":"event-grid-in-001","temperature":25.6}`，关闭 Retain。

确认**本地**订阅者在 `azure/devices/event-grid-test/messages` 上收到该正文。否则，请检查测试客户端的发布权限、EMQX 的订阅权限和重新发布错误。

## 清理

断开测试客户端，停用接收规则并移除 Source。只有连接器已无依赖时，才移除它。删除测试身份前，请检查命名空间的会话设置。若要清除远端会话数据，应在远端核对实际的会话状态。

参见 [Event Grid 配置参考](azure-event-grid-reference.md)和[投递行为](delivery.md)。
