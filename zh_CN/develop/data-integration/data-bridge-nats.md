# 将 MQTT 消息发送到 NATS

您可以通过 NATS Sink 将规则处理结果发布到外部 NATS 服务器。本例将匹配 MQTT 主题过滤器 `sensor/+/data` 的消息体转发到 NATS 主题（Subject）`emqx.events`。

如果需要让 NATS 客户端直接接入 EMQX 并与 MQTT 客户端互通，请使用 [NATS 网关](../gateway/nats.md)。使用 Sink 无需启用网关。

## 前提条件

- 准备可在 EMQX Dashboard 中创建连接器、规则和动作的账号。
- 安装 [NATS CLI](https://github.com/nats-io/natscli) 和 [MQTTX CLI](https://mqttx.app/cli)。本例使用 Docker 启动本地 NATS 服务器，假设 EMQX 运行在宿主机上，MQTT 监听器地址为 `127.0.0.1:1883`。
- 如果使用现有 NATS 服务，请确保每个 EMQX 节点均可访问该服务。连接器使用的 NATS 账号必须有权向目标 Subject 发布消息，并订阅客户端的回复主题（`_INBOX.enats.>`）。请按实际环境调整示例中的地址、凭据和 TLS 设置。在容器中，`127.0.0.1` 指向容器自身。

## 准备 NATS

根据消息存储和发布确认需求选择投递模式。

| 模式 | 适用场景 | EMQX 如何确认发布结果 |
| --- | --- | --- |
| Core NATS（`core`，默认） | 向在线订阅者实时推送事件，支持批量发送。 | EMQX 每批执行一次 flush，等待服务器处理完此前发送的命令。此操作无法确认消息是否已存储或被消费。 |
| JetStream（`jetstream`） | 将事件存入 Stream，供后续消费或回放。 | EMQX 逐条等待 Stream 返回发布确认（PubAck）。必须将 `resource_opts.batch_size` 设为 `1`。 |

启动启用了 JetStream 的测试服务器。该服务器支持两种模式。为避免与本机 NATS 网关的 `4222` 端口冲突，示例使用宿主机端口 `14222`。

```bash
docker run --rm -d --name emqx-nats-test -p 127.0.0.1:14222:4222 nats:2.10 -js
```

仅在使用 **JetStream** 时，执行以下命令创建接收目标 Subject 消息的 Stream。如果使用现有 Stream，请确认其 Subject 过滤器能匹配 `emqx.events`。

```bash
nats --server nats://127.0.0.1:14222 stream add EMQX_TEST --subjects emqx.events --storage file --defaults
```

## 创建连接器

1. 在 Dashboard 中，进入**集成** -> **连接器**，点击**创建**。
2. 选择 **NATS**，点击**下一步**，将连接器命名为 `my_nats`。
3. 配置测试服务器的连接参数。

   | 配置项 | 示例及说明 |
   | --- | --- |
   | 服务器地址（`servers`） | 填写 `127.0.0.1:14222`。默认端口为 `4222`。如需故障转移，可填写多个地址，以逗号分隔。连接池中的每个连接都从第一个地址开始尝试，失败后再尝试下一个地址。服务器列表仅用于故障转移，不提供负载均衡。 |
   | 连接池大小（`pool_size`） | 连接池中的 NATS 客户端连接数，默认为 `8`。多个动作共享同一连接器时，可根据并发发布需求调大此值。 |
   | 连接超时（`connect_timeout`） | 与单个服务器建立连接的最长时间，包括协议握手和认证，默认为 `5s`。 |
   | 认证方式（`authentication`） | 本例使用 `none`。也可使用用户名和密码（`user_password`）、`token`、`nkey`（用户的 NKey 种子）或 `jwt`（NATS `.creds` 文件的完整内容）。 |
   | TLS（`ssl.enable`） | 默认启用。本地测试服务器使用明文连接，请关闭 TLS。使用 TLS 时，默认握手方式 `starttls` 在收到 NATS `INFO` 帧后将连接升级为 TLS。仅当服务器支持 TLS-first 时才选择 `first`。 |

4. 点击**测试连接**。测试通过后，点击**创建**，确认连接器状态为**已连接**。

## 创建规则和 NATS Sink

1. 进入**集成** -> **规则**，点击**创建**，将规则 ID 设为 `forward_to_nats`。
2. 输入以下 SQL，选取消息体和原始 MQTT 主题。

   ```sql
   SELECT payload, topic
   FROM "sensor/+/data"
   ```

3. 点击**添加动作**，选择 **NATS**，创建名为 `nats_events` 的 Sink，选择连接器 `my_nats`。
4. 配置发布参数。模板引用的字段都应包含在规则的 `SELECT` 子句中。

   | 参数 | 取值 |
   | --- | --- |
   | 目标 Subject（`subject`） | 填写 `emqx.events`。如果使用模板，渲染结果必须是有效的 NATS 发布 Subject。 |
   | 消息体模板（`payload_template`） | 保留默认值 `${.payload}`，转发 MQTT 消息体。如需将完整的规则处理结果序列化后发送，请使用 `${.}`。 |
   | 消息头（`headers`） | 可选。如需保留原始 MQTT 主题，添加键为 `x-topic`、值为 `${.topic}` 的消息头。键和值均支持模板。服务器须支持消息头。 |
   | 投递模式（`delivery_mode`） | 选择 `core` 或 `jetstream`。使用 JetStream 时，批量大小（`resource_opts.batch_size`）必须为 `1`。 |
   | 消息 ID 模板（`msg_id_template`） | 本例留空。仅 JetStream 使用此字段进行消息去重。 |

5. 点击**创建**，添加 Sink。确认规则的**动作输出**中已列出 `nats_events`，再点击**创建**保存规则。

## 验证投递

1. 使用 Core NATS 时，请在发布消息**之前**启动订阅端，等待 CLI 提示订阅成功。使用 JetStream 时，直接执行第 2 步。

   ```bash
   nats --server nats://127.0.0.1:14222 sub emqx.events --count 1
   ```

2. 在另一个终端向 EMQX 发布测试消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -t 'sensor/1/data' -m '{"test_id":"nats-001","temperature":25.6}'
   ```

3. 根据投递模式检查结果。

   - **Core NATS**：订阅端应输出包含 `nats-001` 的消息体并退出。
   - **JetStream**：执行以下命令，查看新建 Stream 的消息数并读取第一条消息。应看到一条消息，Subject 为 `emqx.events`，消息体包含 `nats-001`。

     ```bash
     nats --server nats://127.0.0.1:14222 stream info EMQX_TEST
     nats --server nats://127.0.0.1:14222 stream get EMQX_TEST 1
     ```

     如果使用已有 Stream 或重复执行测试，请使用新的测试 ID 发布消息。将上述命令中的 Stream 名称替换为实际名称，并将 `1` 替换为新消息在 Stream 中的序列号。确认消息体包含新的测试 ID。

## 排查未收到的消息

- **规则未命中**：查看规则指标，确认 MQTT 主题匹配 `sensor/+/data`。
- **规则已命中，但动作执行失败**：查看 [Sink 的状态与指标](./data-bridges.md#sink-的状态与指标)，检查连接器地址、TLS 设置和发布权限。检查规则输出是否包含 Subject、消息体、消息头和消息 ID 模板引用的所有字段。确认渲染后的 Subject 有效。使用 JetStream 时，还需确认有匹配该 Subject 的 Stream 且能返回 PubAck。
- **动作执行成功，但 Core NATS 订阅端未收到消息**：确认订阅端连接到同一台服务器，并在消息发布前订阅了正确的 Subject。更换测试 ID 后重新发布。

## 清理测试资源

停用并删除测试规则。确认没有其他规则或动作使用测试 Sink 和连接器后，将其删除。无需保留测试数据时，执行以下命令停止临时容器。

```bash
docker stop emqx-nats-test
```

## 投递与失败处理

MQTT 确认表示 EMQX 已收到消息。请分别检查 Sink 和接收端，确认发布和消费结果。每次发布尝试的超时时间取 5 秒和请求 TTL 中的较小值。发布超时时，NATS 可能已经收到消息，重试可能导致重复投递。

对于连接中断、发布超时和 JetStream 暂时不可用等临时故障，EMQX 可以重试。对于模板渲染失败的消息，EMQX 不会重试。请检查规则输出，修正规则或 Sink 模板后重新发布消息。

如需启用 JetStream 去重，请将 `msg_id_template` 设为每个事件唯一且重试时保持不变的标识。例如，规则返回 `event_id` 字段时，可填写 `${.event_id}`。EMQX 将渲染结果写入 `Nats-Msg-Id` 消息头。在[去重窗口](https://docs.nats.io/reference/jetstream/api/headers/)内，Stream 对相同 ID 的消息只存储一次。模板留空时，EMQX 不发送该消息头。Core NATS 忽略此设置。

如需处理 Sink 投递失败的消息，可配置[备选动作](./data-bridges.md#备选动作)。
