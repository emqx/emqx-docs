---
description: "将 MQTT 消息体写入 Confluent Cloud 的 Kafka 主题，并通过消费记录验证投递。"
---

# 将 MQTT 消息发送到 Confluent

创建连接器和规则，将 MQTT 消息体写入 Confluent Cloud 的 Kafka 主题，再从该主题消费记录，验证消息是否送达。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 准备 Confluent Cloud 集群、测试主题、Bootstrap 地址，以及获得授权的 API Key 或 OAuth 身份。
- 确保每个运行此集成的 EMQX 节点都能访问目标地址。连接器中的 `127.0.0.1` 指向 EMQX 进程或容器自身。连接独立容器时，可通过共享网络使用服务名。连接宿主机上的服务时，使用容器可访问的地址。
- 在执行测试命令的机器上安装 [MQTTX CLI](https://mqttx.app/cli)。示例使用 `127.0.0.1:1883`，请按实际部署调整监听地址、TLS 参数和凭据。

## 准备 Confluent Cloud

在已有集群中创建测试主题 `testtopic-in`，并从 **Cluster settings** 复制 Bootstrap 端点。为服务账号创建有权写入该主题的 Kafka 集群 API Key，另为验证准备有权消费该主题的身份。请使用 Kafka 集群 API Key，Cloud 管理 API 的密钥用途不同。

安装 [Confluent CLI](https://docs.confluent.io/confluent-cli/current/install.html)，登录并选择环境和 Kafka 集群，然后按提示保存集群 API Key。

```bash
confluent login
confluent environment list
confluent environment use '<environment-id>'
confluent kafka cluster list
confluent kafka cluster use '<cluster-id>'
confluent api-key store --resource '<cluster-id>'
confluent api-key use '<api-key>' --resource '<cluster-id>'
confluent kafka topic create testtopic-in
```

请替换尖括号中的示例值。`confluent api-key store` 会提示输入 Key 和 Secret。如果主题已存在，跳过创建主题的命令。

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器**，点击**创建**。
2. 选择 **Confluent 生产者**，点击**下一步**。
3. 输入连接器名称（例如 `my-confluent`）和描述。名称用于关联 Sink，且在 EMQX 集群内须唯一。
4. 配置连接参数。

   - **主机列表**：填写 Confluent Cloud 集群设置页 **Endpoints** 中的端点。从 EMQX 6.3.3 起，连接器支持仅能解析为 IPv6 地址的 Broker 主机名，以及通告 IPv6 地址的 Broker。若直接在 `bootstrap_hosts` 中填写 IPv6 地址，请使用方括号，例如 `[2001:db8::5]:9092`。
   - **IP 地址族**（`socket_opts.ip_family`）：从 EMQX 6.3.3 起可选。
     - **自动**（`auto`，默认）：直接填写 IP 地址时使用该地址的地址族。填写主机名时先尝试 IPv4，连接失败后再尝试 IPv6。
     - **IPv4**（`ipv4`）：仅使用 IPv4。
     - **IPv6**（`ipv6`）：仅使用 IPv6。
   - **认证**：使用 **基础认证** 时，将 Confluent Cloud 的 API Key 和 API Secret 分别填入**用户名**和**密码**。使用 **OAuth** 时，根据集群的 OAuth 或 OIDC 配置填写 Token 端点、客户端 ID 和客户端密钥等参数。参阅 Kafka 的[认证方式](data-bridge-kafka-reference.md#认证方式)。
   - **请求超时**：EMQX 等待 Confluent 返回待处理请求响应的最长时间，默认为 `30` 秒。超时后，EMQX 会重新建立连接。如果 Confluent 已接收批次但尚未返回确认，重新连接后可能重发批次，导致重复消息并增加下游数据量。
   - 连接 Confluent Cloud 时，保持 TLS 和服务器证书验证开启。

5. 点击**创建**。连接器会自动连接到 Confluent Cloud。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建规则和 Sink

1. 进入**集成** → **规则**，点击**创建**，输入规则 ID，例如 `my_rule`。
2. 输入以下 SQL。使用自定义 SQL 时，确保 `SELECT` 选出了 Sink 模板所需的所有字段。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，将动作类型设为 **Confluent 生产者**。创建新动作并填写名称和描述，也可以选择已有动作。
4. 选择前面创建的 `my-confluent` 连接器。也可在连接器下拉框旁快速创建连接器。
5. 配置以下 Sink 参数。

   - **Kafka 主题**：设为 `testtopic-in`。从 EMQX 5.7.2 起，该字段支持[动态 Kafka 主题](data-bridge-kafka-reference.md#配置-kafka-动态主题)。
   - **Kafka 消息头**（可选）：为 Kafka 消息添加元数据。占位符须解析为对象。可选择消息头值的编码方式，并点击**添加**补充键值对。
   - **消息的键**：可使用普通字符串或包含 `${var}` 占位符的字符串。
   - **消息的值**：本例设为 `${payload}`。
   - **分区选择策略**：决定生产者如何将消息分发到 Kafka 分区。
   - **压缩**：决定是否使用压缩算法处理 Kafka 消息记录。

6. 按需配置[备选动作](delivery.md#备选动作)和[高级设置](#高级设置)。主 Sink 处理失败后，可触发备选动作。
7. 点击**创建**保存 Sink。返回规则页后，确认 Sink 已出现在动作输出列表中，再保存规则。

## 验证投递

1. 在安装 Confluent CLI 的机器上，以具有消费权限的身份启动消费者。

   ```bash
   confluent kafka topic consume -b testtopic-in
   ```

2. 在 MQTT 客户端所在的机器上发布消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"confluent-001","temperature":25.6}'
   ```

3. 确认消费到的记录包含 `confluent-001`。`-b` 会从主题开头读取，结果中可能包含历史记录。

## 高级设置

Confluent 使用 Kafka 的生产者参数控制分区、确认、重试、批量发送和缓冲。参阅 [Kafka 集成配置](data-bridge-kafka-reference.md)了解这些参数的行为。

连接器也提供自动创建主题、连接超时、启动超时、健康检查间隔、最小元数据刷新间隔、元数据请求超时、套接字收发缓冲区大小、No Delay 和 TCP Keepalive。请根据集群和网络情况配置。本教程使用预先创建的主题。

**请求超时**与重试次数是独立配置。如果 Confluent 接收了批次，但 EMQX 在超时前未收到响应，则可能重发该批次。增加飞行中的请求数可以提高吞吐量，但可能影响消息顺序。共用缓冲区容量有限，写满后可能丢弃较早的记录。

## 排查未送达的记录

先查看规则的匹配和失败计数，再检查动作状态和错误详情。规则未匹配时，核对发布主题和 SQL 过滤条件。规则已匹配时，检查目标主题、权限、网络，以及消息体和 Schema 是否符合要求。修正后使用新的测试 ID 发布，并在消费者中核对记录。是否送达以目标主题中的记录为准。

## 清理测试资源

先停用测试规则，再移除其动作和仅供本次测试使用的连接器。仅删除本次测试创建的记录和资源，保留其他应用仍使用的主题和凭据。停止为本次测试启动的本地容器。云资源保留期间可能继续计费。

## 投递与失败处理

有关确认、缓冲、重试和备选动作，请参阅[投递与失败处理](delivery.md)。MQTT 发布、目标系统接收以及应用消费是三个验证环节，应分别考虑重试、重复消息、容量和故障恢复。
