---
description: "通过 Kafka 端点将 MQTT 消息体写入 Azure Event Hubs，并在 Kafka 消费端验证。"
---

# 将 MQTT 消息发送到 Azure Event Hubs

通过事件中心的 Kafka 端点写入 MQTT 消息体，再使用 Kafka 客户端消费记录，确认消息送达。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 准备支持 Kafka 的 Azure Event Hubs 命名空间、测试事件中心，以及具有发送权限的连接字符串。验证时另需具有监听权限的连接字符串。
- 确认每个运行集成的 EMQX 节点都能访问目标端点。连接器中的 `127.0.0.1` 指向进程或容器自身。连接其他容器时，可通过共享网络使用服务名。连接宿主机服务时，请填写容器可访问的地址。
- 在测试机器上安装 [MQTTX CLI](https://mqttx.app/cli)。示例使用 `127.0.0.1:1883`，请根据实际部署调整 MQTT 监听地址、TLS 和认证参数。

## 准备 Azure Event Hubs

在 Azure 账户中创建命名空间和事件中心，获取命名空间连接字符串。参阅以下 Microsoft 文档。

- [在 Azure 门户中创建事件中心](https://learn.microsoft.com/zh-cn/azure/event-hubs/event-hubs-create)。
- [通过 Apache Kafka 向 Azure Event Hubs 流式传输数据](https://learn.microsoft.com/zh-cn/azure/event-hubs/event-hubs-quickstart-kafka-enabled-event-hubs?tabs=connection-string)。请查看其中使用连接字符串的说明。
- [获取事件中心连接字符串](https://learn.microsoft.com/zh-cn/azure/event-hubs/event-hubs-get-connection-string)。
- [Azure Event Hubs 的 Kafka 接口](https://learn.microsoft.com/zh-cn/azure/event-hubs/azure-event-hubs-kafka-overview)。

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器**，点击**创建**。
2. 选择 **Azure Event Hubs**，点击**下一步**。
3. 输入连接器名称（如 `my-azure-event-hubs`）和描述。名称支持字母和数字。
4. 填写以下字段。

   - **引导主机**：填写命名空间的主机名，默认端口为 `9093`。从 EMQX 6.3.3 起，连接器支持仅能解析为 IPv6 地址的 Broker 主机名，以及通告 IPv6 地址的 Broker。若直接在 `bootstrap_hosts` 中填写 IPv6 地址，请使用方括号，例如 `[2001:db8::5]:9093`。
   - **IP 地址族**（`socket_opts.ip_family`）：从 EMQX 6.3.3 起可选。
     - **自动**（`auto`，默认）：直接填写 IP 地址时使用该地址的地址族。填写主机名时先尝试 IPv4，连接失败后再尝试 IPv6。
     - **IPv4**（`ipv4`）：仅使用 IPv4。
     - **IPv6**（`ipv6`）：仅使用 IPv6。
   - **连接字符串**：在命名空间的共享访问策略中复制**连接字符串 - 主键**，确认该策略具有发送权限。
   - **启用 TLS**：连接 Azure Event Hubs 时默认开启。参阅[启用 TLS 加密访问外部资源](../../guides/network/overview.md#启用-tls-加密访问外部资源)。
   - **请求超时**：EMQX 等待待处理请求响应的最长时间，默认为 `30` 秒。超时后 EMQX 会重建连接。如果 Azure Event Hubs 已接收批次，但确认返回较晚，EMQX 重连后可能重发批次，产生重复消息并增加下游数据量。

5. 点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建规则和 Sink

1. 在 Dashboard 中进入**集成** → **规则**，点击**创建**。输入规则 ID，例如 `my_rule`。
2. 输入以下 SQL，匹配 `t/#` 下的 MQTT 消息。使用自定义 SQL 时，确保 `SELECT` 选出了 Sink 配置所引用的字段。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，将动作类型设为 **Azure Event Hubs**。选择创建新动作并填写名称和描述，也可以选择已有动作。
4. 选择前面创建的 `my-azure-event-hubs` 连接器，也可通过下拉框旁的按钮创建新连接器。
5. 配置 Sink 参数。

   - **事件中心名称**：填入目标事件中心的名称。从 EMQX 5.7.2 起，此字段支持[动态主题](data-bridge-kafka-reference.md#配置-kafka-动态主题)。
   - **Azure Event Hub 头部**：填写占位符，为发布到事件中心的消息添加标头。
   - **Azure Event Hub 头部值编码模式**：选择 `none` 或 `json`。
   - **额外的 Azure Event Hub 头部信息**：点击**添加**录入更多标头键值对。
   - **消息键**：填写普通字符串或包含 `${var}` 占位符的字符串。
   - **消息值**：本例填写 `${payload}`。
   - **分区策略**：`random` 为每条消息随机选择分区，`key_dispatch` 根据消息键计算分区。默认值为 `random`。
   - **分区限制**：限制生产者可以发送消息的最大分区数。默认关闭，允许发往所有分区。

6. 按需配置[备选动作](delivery.md#备选动作)以及[同步或异步请求模式](delivery.md#同步请求和异步请求)。
7. 创建 Sink。回到规则页后，确认 Sink 出现在动作输出中，再保存规则。

## 验证投递

1. 发布前先为目标事件中心启动 Kafka 消费者。将 Bootstrap 地址设为 `<namespace>.servicebus.windows.net:9093`，使用 TLS 和 SASL/PLAIN。用户名为 `$ConnectionString`，密码使用有监听权限的连接字符串。仅具有发送权限的凭据无法用于消费。参照 [Microsoft Kafka CLI 示例](https://github.com/Azure/azure-event-hubs-for-kafka/tree/master/quickstart/kafka-cli)创建客户端属性文件。
2. 在 Kafka 客户端的安装目录执行以下命令，替换命名空间和事件中心名称。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server '<namespace>.servicebus.windows.net:9093' --consumer.config client.properties --topic '<event-hub-name>'
   ```

3. 在 MQTT 客户端机器的另一个终端发布消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-hubs-001","temperature":25.6}'
   ```

4. 确认 Kafka 消费者收到包含 `event-hubs-001` 的记录。

## 高级配置

### 连接器配置

| 字段                     | 描述                                                         | 推荐值   |
| ------------------------ | ------------------------------------------------------------ | -------- |
| 允许自动创建主题         | （仅用于生产者）启用该选项后，当客户端发送元数据请求且目标主题不存在时，EMQX 将允许自动创建该主题。 | `不启用` |
| 连接超时                 | 等待 TCP 连接建立的最大时间，包括启用时的认证时间。          | `5`秒    |
| 启动超时时间             | 确定连接器在回应资源创建请求之前等待自动启动的资源达到健康状态的最长时间间隔（以秒为单位）。资源达到健康状态后，连接器才开始处理写入。 | `5`秒    |
| 健康检查间隔             | 检查连接器运行状态的时间间隔。                               | `15`秒   |
| 健康检查超时             | 指定对与 Azure Event Hubs 服务的连接执行自动健康检查的超时时间。 | `60` 秒  |
| 元数据刷新最小间隔       | 客户端在刷新 Azure Event Hubs Kafka 代理和主题元数据之前必须等待的最短时间间隔。将此值设置得太小可能会不必要地增加 Kafka 服务器的负载。 | `3`秒    |
| 元数据请求超时           | 连接器从 Kafka 请求元数据时的最大等待时长。                  | `5`秒    |
| Socket 发送/收包缓存大小 | 管理 TCP socket 发送/收包缓存大小以优化网络传输性能。        | `1024`KB |
| 是否关闭延迟发送         | 选择是否让系统内核立即或延迟发送 TCP socket。打开切换开关即关闭延迟发送，可以让系统内核立即发送，否则当需要发送的内容很少时，可能会有一定延迟（默认 40 毫秒）。 | `开启` |
| TCP Keepalive            | 此配置为连接器启用 TCP 保活机制，以维护持续连接的有效性，防止由长时间不活动导致的连接中断。该值应以逗号分隔的三个数字格式提供，格式为 `Idle, Interval, Probes`：<br />Idle：服务器发起保活探测前连接必须保持空闲的秒数。Linux 上的默认值是 7200 秒。<br />Interval：每个 TCP 保活探测之间的秒数。Linux 上的默认值是 75 秒。<br />Probes：在将连接视为关闭之前，发送的最大 TCP 保活探测次数（如果对端没有响应）。Linux 上的默认值是 9 次探测。<br />例如，如果您将值设置为 `240,30,5`，则意味着在 240 秒的空闲时间后将发送 TCP 保活探测，随后每 30 秒发送一次探测。如果连续 5 次探测尝试没有响应，连接将被标记为关闭。 | `none`   |

### Azure Event Hubs 生产者 Sink 配置

| 字段                | 描述                                                         | 推荐值     |
| ------------------- | ------------------------------------------------------------ | ---------- |
| 最大批次存留时间    | 消息在生产者缓存中停留的最长时间。超过此时间后，EMQX 将丢弃消息，而不是将其发送到 Azure Event Hubs。仅当一个批次中的所有消息都超过此时间时，EMQX 才会丢弃该批次。此限制适用于仍在队列中的消息，包括断连期间缓存的消息，以及连接断开时正在等待确认的消息。每条被丢弃的消息都会计入 `dropped.expired` 指标。默认值 `infinity` 表示消息不会过期，但缓存溢出时仍可能被丢弃。 | `infinity` |
| 最大重试次数        | Azure Event Hubs 返回可重试错误（例如分区 leader 发生变化）后，EMQX 重试发送消息批次的最大次数。如果首次发送和所有重试均失败，EMQX 将丢弃该批次，并将每条消息计入 `failed` 指标。只有 Azure Event Hubs 明确返回错误码时才会增加重试计数；断连导致的重发不计入重试次数，而是受 `max_batch_age` 限制。默认值 `infinity` 表示不限制重试次数。 | `infinity` |
| 重连等待时间        | 连接断开后，生产者再次尝试连接 Azure Event Hubs 前的等待时间。断连期间，消息会继续进入缓存，并受缓存容量和 `max_batch_age` 限制。默认值为 `2` 秒。 | `2` 秒      |
| 最大延迟时间        | 每个分区生产者为积累更多消息并组成更大批次而等待的最长时间。此参数适用于所有缓存模式。默认值 `0` 表示不等待，可优化消息时延。如果业务允许较短的等待时间，可以配置此参数以减少发往 Azure Event Hubs 的请求数。积累的数据达到完整批次大小时，等待会提前结束。使用磁盘缓存时，等待发生在批次写入缓存之前；建议配置至少 `5ms` 以减少磁盘 IOPS。 | `0` 毫秒    |
| 最大延迟字节数      | 每个分区生产者在等待期间积累的最大字节数。达到此值后，生产者停止等待并发送批次。 | `10` MB     |

生产者缓冲、确认和分区相关参数见 [Kafka 集成配置](data-bridge-kafka-reference.md)。

## 排查未送达的记录

先检查规则的匹配和失败计数，再查看动作状态和错误详情。规则未匹配时，检查发布主题和 SQL 过滤条件。如果规则匹配但消息未送达，核对目标事件中心、发送和监听权限、网络，以及消息体与 Schema。修正后，使用新的测试 ID 再次发布，并在消费者中核对记录。

## 清理测试资源

先停用测试规则，再移除其动作和仅供测试使用的连接器。仅清理本次测试创建的资源或记录，并保留其他应用仍在使用的目标和凭据。验证结束后，可停止为本次测试启动的容器。云资源在保留期间可能继续计费。

## 投递与失败处理

有关缓冲、重试和备选动作，请参阅[投递与失败处理](delivery.md)。在 MQTT 发布、目标系统接收和消费者读取三个环节分别验证结果，并根据业务要求配置重试、去重与容量。
