---
description: "从 Google Cloud Pub/Sub 接收消息，并将数据重新发布到 EMQX 的 gcp/incoming 主题。"
---

# 将 Google Cloud Pub/Sub 消息接收到 EMQX

从 Pub/Sub 的 `my-iot-core` 读取消息，并将数据重新发布到本地 EMQX 的 `gcp/incoming`。

## 前提条件

- 在 Google Cloud 测试项目中创建 Pub/Sub 主题 `my-iot-core`。发布身份须有权向该主题发布消息。消费身份须有权查看主题，以及创建和消费 EMQX 使用的订阅。
- 选择[服务账号 JSON、工作负载身份联合或附加服务账号](data-bridge-gcp-pubsub-reference.md#认证)。配置目标资源的 IAM 权限，并允许各 EMQX 节点发起出站 HTTPS 请求。
- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中管理数据集成。在运行测试命令的机器上安装 [MQTTX CLI](https://mqttx.app/zh/cli)。示例使用 MQTT 端口 `127.0.0.1:1883`，请按实际部署调整地址、TLS 设置和凭据。

<a id="1-create-the-consumer-connector"></a>

## 创建消费者连接器

在**数据集成** -> **连接器**中创建 **Google PubSub Consumer** 连接器，命名为 `my-pubsub-consumer`。选择已准备好的认证方式并填写[认证字段](data-bridge-gcp-pubsub-reference.md#认证)，点击**测试连接**和**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="2-add-the-source-to-a-rule"></a>

## 为规则添加 Source

1. 在**数据集成** -> **规则**中创建 `pubsub-to-mqtt`。
2. 在**数据输入**中移除默认的 MQTT 消息输入，选择**添加输入** -> **Google PubSub Consumer** -> **创建 Source**。
3. 将 Source 命名为 `pubsub-in`，选择 `my-pubsub-consumer`。
4. 将 **GCP PubSub 主题**设为 `my-iot-core`。首次测试请保持**最大拉取消息数**的现有配置。
5. 创建 Source 并确认 SQL 为：

```sql
SELECT * FROM "$bridges/gcppubsub:pubsub-in"
```

每个 Pub/Sub 主题在主题映射中只能配置一次。跨项目时，请使用完整的主题资源路径。消费订阅仍会在服务账号所属项目中创建，因此应同时授予访问目标主题与执行订阅操作的权限。

<a id="3-add-republish"></a>

## 添加重新发布动作

在**动作输出**中添加**重新发布**动作。

| 字段 | 值 |
| --- | --- |
| **主题** | `gcp/incoming` |
| **QoS** | `1` |
| **Retain** | `false` |
| **消息内容** | `${value}` |

保存规则。Pub/Sub 的输入数据没有 MQTT QoS 字段，请为新发布的 MQTT 消息指定固定的 QoS。仅在需要完整 Source 记录时，将 `${value}` 换为 `${.}`。

<a id="4-verify-the-mqtt-message"></a>

## 验证 MQTT 消息

先在 MQTT 客户端所在机器上启动订阅：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i gcp-check-sub -t gcp/incoming -q 1
```

等待订阅成功和 Source 连接成功。在 Google Cloud 的 **Pub/Sub** -> **主题** -> **my-iot-core** 中发布：

```json
{"test_id":"pubsub-in-001","temperature":25.6}
```

确认 MQTT 客户端在 `gcp/incoming` 上收到完全一致的数据。否则，请检查 Source 错误、服务账号权限、订阅积压和重新发布模板。测试时，请勿用另一个客户端从 EMQX 的消费者订阅中拉取消息。

## 清理

从 EMQX 6.3.4 开始，测试 Source 时创建的订阅在连续 24 小时未使用后自动过期。此过期策略仅适用于为测试创建的订阅。

停止 MQTT 客户端，先停用 `pubsub-to-mqtt`，再移除其 Source 和无依赖的连接器。删除云端资源前，请在 Google Cloud 项目中核对测试消费订阅。删除 EMQX 对象后，还需确认远端资源的实际状态。

参见 [Source 确认与参数](data-bridge-gcp-pubsub-reference.md)和[投递行为](delivery.md)。
