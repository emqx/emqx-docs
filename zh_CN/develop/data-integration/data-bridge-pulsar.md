---
description: "将 MQTT 消息发送到 Apache Pulsar，并从目标主题消费消息以确认投递。"
---

# 将 MQTT 消息发送到 Apache Pulsar

本示例将 `t/#` 下的 MQTT 消息转发到 Pulsar 主题 `persistent://public/default/my-topic`，并通过 Pulsar 消费端验证投递结果。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 准备 Pulsar 服务、专用测试主题，以及有权向该主题生产消息的凭据。
- 确保每个运行此集成的 EMQX 节点都能访问 Pulsar。连接器中的 `127.0.0.1` 指向 EMQX 进程或容器自身。如果两个服务分别运行在容器中，请使用共享网络和服务名。如果 Pulsar 运行在宿主机上，请使用容器可访问的地址。
- 在发布测试消息的机器上安装 [MQTTX CLI](https://mqttx.app/cli)。示例使用 `127.0.0.1:1883`，请按实际部署调整 MQTT 监听地址、TLS 和认证参数。

## 准备 Apache Pulsar

### 启动 Pulsar

使用 Docker 启动本地 Pulsar 测试实例。

```bash
docker run --rm -it -p 127.0.0.1:6650:6650 --name pulsar apachepulsar/pulsar:2.11.0 bin/pulsar standalone -nfw -nss
```

如需了解部署步骤，请参阅 [Pulsar 快速开始](https://pulsar.apache.org/docs/2.11.x/getting-started-home/)。

### 创建目标主题

在租户 `public` 的命名空间 `default` 中，创建有 1 个分区的持久化主题 `my-topic`。

```bash
docker exec -it pulsar bin/pulsar-admin topics create-partitioned-topic persistent://public/default/my-topic -p 1
```

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器** > **创建**。
2. 选择 **Pulsar**，将连接器命名为 `my_pulsar`。
3. 配置以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **桥接角色** | 保持默认值**生产者**。 |
   | **服务器地址** | 本地示例使用 `pulsar://localhost:6650`。请填写 EMQX 节点可访问的 Pulsar 服务地址。 |
   | **客户端认证** | 可选择无认证、**基础认证**或 **Token**。使用基础认证时，EMQX 用冒号拼接用户名和密码，再将认证字符串发送给 Pulsar。 |
   | **启用 TLS** | 如果使用加密连接，请配置[出站 TLS](../tls/index.md#出站-tls)。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重试。
5. 测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建规则和 Pulsar Sink

1. 进入**集成** > **规则** > **创建**，设置**规则 ID**，例如 `my_rule`。
2. 输入以下 SQL。自行修改 SQL 时，请确保 `SELECT` 包含 Sink 所需的全部字段。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **Pulsar**，创建一个 Sink 并选择连接器 `my_pulsar`。
4. 配置以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **Pulsar 主题名称** | `persistent://public/default/my-topic`。此字段不支持变量。 |
   | **分区策略** | 可用值为 `random`、`roundrobin` 和 `key_dispatch`。 |
   | **压缩** | 可用值为 `no_compression`、`snappy` 和 `zlib`。 |
   | **消息保留时间** | 控制 EMQX 与 Pulsar 断开期间的消息缓冲时长，默认值为 `infinity`。Pulsar 主题自身的保留时间在 Pulsar 中配置。 |
   | **消息键** | 可填写固定字符串，也可在字符串中使用 `${var}` 形式的占位符。 |
   | **消息值** | 填写 `${payload}`，发送 MQTT 消息体。 |

5. 按需配置[备选动作](delivery.md#备选动作)和[生产者设置](#生产者设置)。可以先点击**测试连接**，再点击**创建**。
6. 确认 Sink 出现在规则的**动作输出**中，然后创建规则。

## 验证投递

1. 发布前，在 Docker 宿主机上启动 Pulsar 消费端。

   ```bash
   docker exec -it pulsar bin/pulsar-client consume -n 0 -s emqx-docs-check persistent://public/default/my-topic
   ```

2. 在另一个终端发布测试消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"pulsar-001","temperature":25.6}'
   ```

   确认消费端收到包含 `pulsar-001` 的消息，然后按 Ctrl+C 停止消费端。

## 生产者设置

从 EMQX 6.3.3 起，Pulsar 连接器的内部健康检查超时由 `resource_opts.health_check_timeout` 控制，默认为 10 秒。

以下资源配置项分别控制健康检查频率和启动等待时间。

| 配置项 | 适用对象 | 说明 | 默认值 |
| --- | --- | --- | --- |
| `resource_opts.health_check_interval` | 连接器和 Sink | 两次健康检查之间的间隔。 | `15s` |
| `resource_opts.start_timeout` | 连接器 | 启动时等待连接器达到健康状态的最长时间。 | `5s` |

| 参数 | 说明 | 默认值 |
| --- | --- | --- |
| `batch_size` | 每个 Pulsar 消息批次包含的最大请求数。 | `100` |
| `buffer` | 当生产速度超过 Pulsar 的处理能力，或 Pulsar 暂不可用时的缓冲设置。 | — |
| `compression` | 压缩方式。 | `no_compression` |
| `max_batch_bytes` | 单批最大数据量。设置批次大小时，请在 Pulsar Broker 的消息大小上限内为编码开销留出余量。单条消息超过此值时，仍会单独作为一个批次发送。 | `900KB` |
| `max_inflight` | 每个分区可同时等待回执的最大批次数。提高该值可增加吞吐量。 | `10` |
| `message` | 生成 Pulsar 消息的模板。 | — |
| `pulsar_topic` | Pulsar 主题名称。 | — |
| `retention_period` | Pulsar 断开期间的缓冲时长。时间越长，可能占用越多内存或磁盘空间。 | `infinity` |
| `send_buffer` | Socket 发送缓冲区大小。 | `1MB` |
| `strategy` | `random` 随机选择分区，`roundrobin` 轮流选择可用的生产者，`key_dispatch` 对批次中首条消息的键取哈希来选择分区。 | `random` |
| `resource_opts.query_mode` | 使用 `async` 异步发送，或使用 `sync` 等待 Pulsar 回执。 | `async` |
| `sync_timeout` | 同步发送时等待 Pulsar 回执的最长时间。 | `3s` |

| 缓冲参数 | 说明 | 默认值 |
| --- | --- | --- |
| `memory_overload_protection` | 仅适用于 Linux 上的内存缓冲模式。内存使用率达到 `sysmon.os.sysmem_high_watermark` 配置的阈值后，EMQX 会丢弃较早的缓冲消息。 | `false` |
| `mode` | `memory` 将消息缓存在内存，节点重启后会丢失。 `disk` 将消息缓存在磁盘，节点重启后可以恢复。 `hybrid` 先写内存，达到阈值后再写磁盘，节点重启时仍在内存中的消息会丢失。 | `memory` |
| `per_partition_limit` | 每个 Pulsar 分区的缓冲容量上限。达到上限后，丢弃较早的消息，为新消息腾出空间。 | `256MB` |
| `segment_bytes` | 在 `disk` 或 `hybrid` 模式下，单个磁盘缓冲文件的大小。 | `100MB` |

## 排查未收到的消息

先查看规则的匹配和失败计数，再检查动作状态和错误详情。规则未匹配时，核对发布主题与 SQL 过滤条件。规则匹配但消费端未收到时，检查目标主题、凭据、网络和消息格式。修正后使用新的测试标识发布消息，并在 Pulsar 消费端确认结果。

## 清理测试资源

先停用测试规则，再移除测试动作以及仅供本次测试使用的连接器。仅删除本次创建且无需保留的主题或其他资源。验证完成后停止本地测试容器。云资源在删除前可能继续产生费用。

## 投递与失败处理

MQTT 发布成功、Pulsar 接收消息和订阅端消费是三个验证环节。有关投递确认、重试、重复消息、缓冲及故障恢复，请参阅[投递与失败处理](delivery.md)。
