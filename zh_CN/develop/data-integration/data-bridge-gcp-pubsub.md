---
description: "将 MQTT 消息转发到 Google Cloud Pub/Sub，并通过独立订阅读取消息。"
---

# 将 MQTT 消息发送到 Google Cloud Pub/Sub

将匹配 `/devices/+/events` 的 MQTT 消息转发到 `my-iot-core`，再从 Pub/Sub 订阅读取测试消息。

## 前提条件

- 在 Google Cloud 测试项目中创建 Pub/Sub 主题 `my-iot-core`。发布身份须有权向该主题发布消息。消费身份须有权查看主题，以及创建和消费 EMQX 使用的订阅。
- 选择[服务账号 JSON、工作负载身份联合或附加服务账号](data-bridge-gcp-pubsub-reference.md#认证)。配置目标资源的 IAM 权限，并允许各 EMQX 节点发起出站 HTTPS 请求。
- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中管理数据集成。在运行测试命令的机器上安装 [MQTTX CLI](https://mqttx.app/zh/cli)。示例使用 MQTT 端口 `127.0.0.1:1883`，请按实际部署调整地址、TLS 设置和凭据。

<a id="1-create-the-verification-subscription"></a>

## 创建验证用订阅

在 Google Cloud 的 **Pub/Sub** -> **主题**中打开 `my-iot-core`，创建名为 `emqx-send-check` 的 **Pull** 订阅。请在发布测试消息前创建此独立订阅，以免其他消费者先取走测试记录。

<a id="2-create-the-producer-connector"></a>

## 创建生产者连接器

1. 在 EMQX 的**数据集成** -> **连接器**中选择**创建** -> **Google PubSub Producer**。命名为 `my-pubsub-producer`，选择已准备好的认证方式并填写[所需字段](data-bridge-gcp-pubsub-reference.md#认证)。
2. 点击**测试连接**，再点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 在**数据集成** -> **规则**中创建 `mqtt-to-pubsub`，输入：

   ```sql
   SELECT * FROM "/devices/+/events"
   ```

2. 在**动作输出**中选择 **Google PubSub Producer** -> **创建动作**，命名为 `pubsub-send`。

   | 字段 | 值 |
   | --- | --- |
   | **连接器** | `my-pubsub-producer` |
   | **GCP PubSub 主题** | `my-iot-core` |
   | **消息内容模板** | `${payload}` |
   | **属性模板** | 测试时留空。 |
   | **排序键模板** | 测试时留空。 |

   创建动作并保存规则。跨项目时，请输入 `projects/<project-id>/topics/<topic-name>` 并授予相应身份访问该项目的权限。只填主题名称时，使用连接器认证信息指定的项目。

<a id="4-verify-the-pub-sub-message"></a>

## 验证 Pub/Sub 消息

1. 在 MQTT 客户端所在机器上向**具体主题**发布：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t '/devices/device-001/events' -m '{"test_id":"pubsub-001","temperature":25.6}'
   ```

2. 进入 Google Cloud 的 **Pub/Sub** -> **订阅** -> **消息**，打开 `emqx-send-check` 并点击 **Pull**。检查消息数据中是否包含 `pubsub-001`。`/devices/+/events` 是规则的主题过滤器，发布主题不能包含 `+`。

   如果订阅没有消息，请检查规则匹配计数、生产者动作错误、目标项目和主题以及发布权限。确认发布前已经创建订阅。修复后发送 `pubsub-002` 并再次拉取。

## 清理

先停用 `mqtt-to-pubsub`，再移除 `pubsub-send` 和已无依赖的连接器。仅当 `emqx-send-check` 和主题均为本次测试专用资源时才删除它们。按现有凭据管理流程移除测试专用凭据。

接下来可以[接收 Pub/Sub 消息](data-bridge-gcp-pubsub-receive.md)，也可以查看[投递和失败处理](delivery.md)。
