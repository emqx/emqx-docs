---
description: "将 MQTT 消息写入 Amazon Kinesis 数据流，并在 AWS 或 LocalStack 中读回记录。"
---

# 将 MQTT 消息发送到 Amazon Kinesis

将 MQTT 消息写入 Kinesis 数据流 `my_stream`，并在目标端读回记录。可使用现有的 AWS 数据流，或搭建隔离的 LocalStack 测试环境。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 在需要的 AWS 区域准备测试数据流，或准备 LocalStack 实例，并取得有权访问目标的凭据。
- 确认运行此集成的每个 EMQX 节点均能访问目标。连接器中的 `127.0.0.1` 指 EMQX 所在节点或容器。两个独立容器之间可使用共享网络和服务名。如果服务运行在宿主机，请使用容器可达的地址。
- 在运行测试命令的机器上安装 [MQTTX CLI](https://mqttx.app/zh/cli)。命令使用 `127.0.0.1:1883`，如有不同，请提供实际监听器地址、TLS 设置和凭据。

## 准备 Amazon Kinesis

在 AWS 上创建数据流或在本地运行模拟服务，再选择适合当前部署的凭据方式。

### 在 Amazon Kinesis Data Streams 上创建数据流

1. 登录 [AWS Kinesis 控制台](https://console.aws.amazon.com/kinesis)。
2. 在导航栏选择区域。
3. 点击 **Create data stream**。
4. 填写数据流名称并选择 **On-demand** 容量模式。详见 [AWS 创建数据流教程](https://docs.aws.amazon.com/streams/latest/dev/how-do-i-create-a-stream.html)。

### 在本地模拟 Kinesis Data Streams

使用 [LocalStack](https://localstack.cloud/) 在本地运行与 AWS 服务兼容的测试环境。

1. 启动 LocalStack 容器并进入其 Shell：

   ```bash
   # To start the LocalStack docker image locally
   docker run --name localstack -p '127.0.0.1:4566:4566' -e 'KINESIS_LATENCY=0' -d localstack/localstack:2.1

   # Access the container
   docker exec -it localstack bash
   ```

2. 创建名为 `my_stream`、只有一个分片的数据流：

   ```bash
   awslocal kinesis create-stream --stream-name "my_stream" --shard-count 1
   ```

### 选择凭据方式

自 EMQX 6.3.3 起，连接器可通过 ECS 任务角色，或通过 IMDSv2 从 EC2 实例角色获取并刷新临时 AWS 凭据。为角色授予目标数据流的访问权限，并将两个访问密钥字段同时留空。

如果使用静态凭据，请同时填写 **AWS Access Key ID** 和 **AWS Secret Access Key**。LocalStack 测试时，两项均需填写非空值。

<a id="write-to-a-stream-in-another-aws-account"></a>

### 写入其他 AWS 账号的数据流 <Badge type="tip" text="6.3.4+" />

要写入另一个 AWS 账号的 Kinesis 数据流，请填写目标数据流的 Amazon 资源名称（ARN），例如 `arn:aws:kinesis:us-east-1:123456789012:stream/my_stream`。仅填写数据流名称无法指定另一个账号中的数据流。

1. 在目标数据流所属的 AWS 账号中，为该数据流配置资源策略，允许 EMQX 连接器使用的 IAM 用户或角色访问该数据流。授予单条写入所需的 `kinesis:PutRecord`、批量写入所需的 `kinesis:PutRecords`，以及 Sink 健康检查所需的 `kinesis:DescribeStreamSummary` 权限。
2. 在连接器所用 IAM 用户或角色所属的 AWS 账号中，通过基于身份的策略授予对目标数据流 ARN 的相同权限。还需向该 IAM 用户或角色授予其所属账号下的 `kinesis:ListStreams` 权限，用于连接器健康检查。数据流的资源策略无法授予此权限。
3. 将 **Amazon Kinesis 端点**设为目标数据流所在区域的端点。在 Sink 的 **Amazon Kinesis 数据流**字段（`stream_name`）中填写数据流 ARN。

有关这两类策略的配置方法，请参见 [AWS Kinesis 数据流跨账号访问文档](https://docs.aws.amazon.com/streams/latest/dev/controlling-access.html#sharing-data-streams)。

## 创建连接器

1. 在 Dashboard 中进入**数据集成** -> **连接器**，点击**创建**。
2. 选择 **Amazon Kinesis** 并点击**下一步**。填写连接器名称，例如 `my_kinesis`，以及以下字段：
   - **Amazon Kinesis 端点**：填写服务的 [AWS 端点](https://docs.aws.amazon.com/general/latest/gr/ak.html)。如果 EMQX 运行在 LocalStack 映射端口的同一台主机上，可使用 `http://127.0.0.1:4566`。如果 EMQX 在独立容器中，请将两个容器连接到同一个用户定义的 Docker 网络，并使用 `http://localstack:4566`。
   - **AWS Access Key ID** 和 **AWS Secret Access Key**：按[凭据方式](#选择凭据方式)填写。
3. 点击**测试连接**检查可达性，再点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建规则和 Amazon Kinesis Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `my_rule`。
2. 在 SQL 编辑器中输入以下语句，以转发匹配 `t/#` 的消息。如自行编写 SQL，请确保 `SELECT` 包含动作模板需要的全部字段。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   可先用 [Dashboard 的 SQL 测试](rule-get-started.md#添加动作前测试-sql)验证示例输入。

3. 点击**添加动作**，将**动作类型**设为 **Amazon Kinesis**。可以选择已有 Sink，本例保留**创建动作**。
4. 输入名称和描述。名称可包含大小写字母和数字。选择已创建的连接器 `my_kinesis`。
5. 配置以下字段：
   - **Amazon Kinesis 数据流**：填写已准备的数据流名称，例如 `my_stream`。从 EMQX 6.3.4 起，此字段也接受数据流 ARN。跨账号场景请参见[写入其他 AWS 账号的数据流](#write-to-a-stream-in-another-aws-account)。
   - **分区键**：填写 `${clientid}`，使用发布客户端 ID。支持 `${variable_name}` 形式的占位符。
   - **消息内容模板**：本例使用 `${payload}`。留空时，将客户端 ID、主题和正文等可见输入编码为 JSON。使用模板时，占位符由消息上下文中的值替换，例如消息主题为 `my/topic` 时，`${topic}` 将替换为该值。
6. 按需配置[备选动作](delivery.md#备选动作)，在主 Sink 处理失败时触发。需要调整批量或缓冲时，请参见[高级设置](#高级设置)。
7. 可先点击**测试连接**，再点击**创建**。确认 Sink 已出现在**动作输出**中，然后在规则创建页面核对配置并保存。

## 验证投递

1. 如果使用 LocalStack，发布前在其 Shell 中获取一个**新的**分片迭代器。使用 AWS 时，直接执行下一步。

   ```bash
   awslocal kinesis get-shard-iterator --stream-name my_stream --shard-id shardId-000000000000 --shard-iterator-type LATEST
   ```

2. 在 MQTT 客户端所在的机器上发布：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/my_topic' -m '{"test_id":"kinesis-001","temperature":25.6}'
   ```

3. 在 AWS 中，可用 Kinesis Data Viewer 从 Sink 配置的目标数据流读取消息。在 LocalStack 中，使用第一步返回的迭代器执行：

   ```bash
   awslocal kinesis get-records --shard-iterator '<returned-ShardIterator>'
   ```

   对返回记录的 `Data` 字段执行 Base64 解码，确认包含 `kinesis-001`。如果暂未读到记录，请使用响应中的 `NextShardIterator` 继续读取。请使用当前测试返回的迭代器。

## 高级设置

在 EMQX 6.3.3 中，Sink 的**批量请求大小**为 `1` 至 `500` 条，默认 `100`。**批量请求间隔**默认为 `100ms`。参见[批量写入](delivery.md#批量写入)和[缓冲和过期](delivery.md#缓冲和过期)。

以下配置项位于 `resource_opts` 下。健康检查间隔和超时分别在连接器和 Sink 上生效。

| 适用对象 | 配置项 | 默认值 | 说明 |
| --- | --- | --- | --- |
| 连接器和 Sink | `health_check_interval` | `15s` | 健康检查的基础间隔。 |
| 连接器和 Sink | `health_check_timeout` | `60s` | 单次健康检查的最长等待时间。 |
| Sink | `health_check_interval_jitter` | `15s` | 增加随机延迟，错开健康检查。 |
| Sink | `worker_pool_size` | `16` | 缓冲区工作进程数。 |
| Sink | `request_ttl` | `45s` | 缓冲请求的最长有效时间。 |
| Sink | `max_buffer_bytes` | `256MB` | 每个缓冲区工作进程的容量上限。 |
| Sink | `query_mode` | `async` | 可使用同步（`sync`）或异步（`async`）请求。 |
| Sink | `inflight_window` | `100` | 异步模式下同时等待结果的请求数上限。 |

## 未收到记录时如何排查

先检查规则的匹配与失败计数，再检查动作状态和错误详情。没有匹配时，核对 MQTT 主题和 SQL 过滤器。有匹配却未收到时，检查数据流名称或 ARN、凭据、网络和消息正文或 Schema 错误。处理后使用新的测试 ID 发布，并在 Kinesis 端确认。

## 清理

先停用测试规则，再移除动作及仅供本次测试使用的连接器。保留其他应用仍在使用的目标和凭据。验证完成后停止本地测试容器。AWS 测试资源如不再使用，请移除，以免继续产生费用。

## 投递和失败处理

参见[投递、缓冲、重试和备选动作](delivery.md)。MQTT 发布成功、目标系统接受记录和应用消费结果分别需要验证。按各环节的实际行为设计重试、去重、容量限制和恢复流程。
