---
description: "从 Google Cloud Pub/Sub 接收消息，并将数据重新发布到 EMQX 的 gcp/incoming 主题。"
---

# 将 Google Cloud Pub/Sub 消息接收到 EMQX

从 Pub/Sub 的 `my-iot-core` 读取消息，并将数据重新发布到本地 EMQX 的 `gcp/incoming`。

## 前提条件

- 在 Google Cloud 测试项目中创建名为 `my-iot-core` 的 Pub/Sub 主题，并为发布者和 EMQX 配置所需权限。
  - **发布者**必须有权向该主题发布测试消息。
  - **EMQX 使用的身份**必须有权将订阅关联到该主题（`pubsub.topics.attachSubscription`）、创建和更新订阅，以及从订阅中消费消息。
- 选择[服务账号 JSON、工作负载身份联合或附加服务账号](data-bridge-gcp-pubsub-reference.md#认证)。配置目标资源的 IAM 权限，并允许各 EMQX 节点发起出站 HTTPS 请求。如果使用 gRPC，请确保链路上的代理支持 HTTP/2。
- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中管理数据集成。在运行测试命令的机器上安装 [MQTTX CLI](https://mqttx.app/zh/cli)。示例使用 MQTT 端口 `127.0.0.1:1883`，请按实际部署调整地址、TLS 设置和凭据。

## 选择消费者类型

您可以选择以下任一消费者类型。为规则添加 Source 时，请选择与已创建的连接器相同的消费者类型。

| 连接器类型和输入类型 | 消息接收方式 | 连接器名称示例 |
| --- | --- | --- |
| **Google PubSub 消费者** | EMQX 通过 REST Pull 请求拉取消息，并单独发送请求确认消息。 | `my-pubsub-consumer` |
| **Google PubSub 消费者 (gRPC)** | EMQX 通过 gRPC StreamingPull 双向流持续接收消息并发送确认。 | `my-pubsub-grpc-consumer` |

<a id="1-create-the-consumer-connector"></a>

## 创建消费者连接器

1. 在 Dashboard 中，点击**集成** -> **连接器** -> **创建**，选择上表中的一种消费者类型。
2. 输入**连接器名称**，可使用上表中的示例名称。
3. 在**认证**中选择认证方式，并填写[认证字段](data-bridge-gcp-pubsub-reference.md#认证)。如果选择**服务账号 JSON**，请在 **GCP 服务账户凭证**下点击**选择文件**，上传 JSON 密钥文件。
4. 对于 gRPC 连接器，Dashboard 中的**启用 TLS** 开关始终开启。请检查**验证服务器证书**和**主机名校验**设置。如需提供证书，请在**证书来源**中选择**手动输入**或**从托管证书中选择**。
5. 点击**测试连接**，再点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="2-add-the-source-to-a-rule"></a>

## 为规则添加 Source

1. 点击**集成** -> **规则**，创建名为 `pubsub-to-mqtt` 的规则。
2. 在**数据输入**中移除默认的 MQTT 消息输入，点击**添加输入**。
3. 在**输入类型**中选择与连接器相同的消费者类型，在 **Source** 中选择**创建 Source**。
4. 在**名称**中输入 `pubsub-in`，在**连接器**中选择刚创建的连接器。
5. 将 **GCP PubSub 主题**设为 `my-iot-core`。如果主题位于其他项目，请输入完整路径 `projects/<project-id>/topics/<topic-name>`，并确保 EMQX 有权访问该主题。

   EMQX 根据连接器的认证配置确定 Google Cloud 项目，并在该项目中自动创建或更新订阅。

6. 首次测试时，请保留默认的[流量控制设置](data-bridge-gcp-pubsub-reference.md#消费者流量控制)。

   - **Google PubSub 消费者**：**拉取的最大消息数**默认为 `100`。
   - **Google PubSub 消费者 (gRPC)**：展开**高级设置**。**最大未确认消息数**默认为 `100`。

7. 点击**测试连接**，再点击**创建**。在 **SQL 编辑器**中确认规则使用了对应的 Source。

如果选择 **Google PubSub 消费者**，请使用以下 SQL。

```sql
SELECT * FROM "$sources/gcp_pubsub_consumer:pubsub-in"
```

如果选择 **Google PubSub 消费者 (gRPC)**，请使用以下 SQL。

```sql
SELECT * FROM "$sources/gcp_pubsub_consumer_grpc:pubsub-in"
```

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

如需验证[消息字段](data-bridge-gcp-pubsub-reference.md#消息映射)，请将重新发布动作的**消息内容**改为 `${.}`，保存规则并再次发布测试消息。检查收到的 `topic` 和 `publish_time` 是否符合所选消费者的格式。

## 清理

停止 MQTT 客户端，先停用 `pubsub-to-mqtt`，再移除其 Source 和无依赖的连接器。删除云端资源前，请在 Google Cloud 项目中核对测试消费订阅。删除 EMQX 对象后，还需确认远端资源的实际状态。

参见 [Source 确认与参数](data-bridge-gcp-pubsub-reference.md)和[投递行为](delivery.md)。
