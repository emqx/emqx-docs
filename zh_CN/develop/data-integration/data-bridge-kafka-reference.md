---
description: "查询 Kafka 的认证、动态主题、生产者缓冲、消费偏移量和确认机制。"
---

# Kafka 集成参考

## 数据流向

Kafka Producer 连接器与 Sink 将规则结果写入 Kafka。Kafka Consumer 连接器与 Source 从 Kafka 读取记录，再由单独的动作向 MQTT 发布消息。发送和接收分别配置连接和凭证，消费组设置只用于接收。

完整操作见[向 Kafka 发送消息](data-bridge-kafka.md)和[通过 MQTT 接收 Kafka 消息](data-bridge-kafka-receive.md)。调整参数时，请以部署版本的配置 Schema 为准。

## 网络要求

从 EMQX 6.3.3 起，Kafka 连接器支持连接 IPv6 Broker，并允许指定连接使用的 IP 地址族。

`bootstrap_hosts` 支持方括号括起的 IPv6 地址，例如 `[::1]:9092`，也支持在逗号分隔的 Broker 列表中使用此格式。连接器还支持仅解析到 IPv6 的 DNS 名称和 Broker 通告的 IPv6 地址。

通过连接器的 **IP 地址族**（`socket_opts.ip_family`）字段指定地址族。默认值为**自动**（`auto`）。直接填写 IP 地址时，EMQX 使用该地址的地址族。填写主机名时，EMQX 先尝试 IPv4，连接失败后再尝试 IPv6。选择 **IPv4**（`ipv4`）或 **IPv6**（`ipv6`）可限定连接使用的地址族。

EMQX 必须能访问引导主机和 Kafka 元数据通告的每个 Broker 地址。请根据 EMQX 所在网络配置 Kafka 的 `advertised.listeners`。引导主机 TCP 连接成功后，仍需确认各分区领导者的地址可达。TLS 和 SASL 认证分别配置。

<a id="authentication-method"></a>

## 认证方式

在 EMQX 中创建 Kafka 连接器时，可根据 Kafka 集群的安全配置选择不同的认证方式：

- **无**：无需认证。

- **MSK IAM**：适用于将 EMQX 部署在 Amazon EC2 实例上，并连接到 Amazon MSK 集群的场景。

  此方法使用 AWS EC2 实例的元数据服务，根据绑定到实例的 IAM 策略生成认证令牌。

  ::: warning 重要提示

  MSK IAM 认证仅适用于运行在 EC2 实例上的 EMQX 节点连接到 MSK 集群，因为该方式依赖于 EC2 实例元数据服务。

  如果您使用 `iptables` 或 `nftables` 配置宿主机出站访问控制，请不要阻止 `169.254.169.254`。EMQX 需要访问实例元数据服务，以获取用于 MSK IAM 认证的凭据。同样的例外也适用于其他通过 EC2 实例元数据获取 AWS 凭据的连接器，例如 S3、S3 Tables、DynamoDB 和 Kinesis。参见[结合规则引擎策略与防火墙规则防御 SSRF](../../guides/cluster/security.md#结合规则引擎策略与防火墙规则防御-ssrf)。

  :::

- **MSK IAM Roles Anywhere**：适用于 EMQX 部署在 EC2 以外的环境（例如本地数据中心），并通过 AWS IAM Roles Anywhere 凭证助手连接到 Amazon MSK 集群的场景。

  在该模式下，AWS IAM Roles Anywhere 凭证助手必须以 `serve` 模式运行，并将其 HTTP API 暴露给 EMQX。EMQX 通过该 API 获取临时 AWS 凭据，并使用这些凭据生成用于 MSK IAM 认证的 SASL/OAUTHBEARER 令牌。

  该认证方式需要配置以下参数：

  - **Roles Anywhere 端点**：AWS IAM Roles Anywhere 凭证助手提供 API 的端点。请输入包含协议和端口的完整 HTTP 端点，例如 `http://127.0.0.1:9911`。
  - **AWS 区域**：MSK 集群运行所在的 AWS 区域。

- **OAuth**：使用基于 OAuth 2.0 的身份认证方式，将 EMQX 连接到支持 OAuth 或 OIDC 的 Kafka 集群（例如 Confluent Cloud，或启用了 OAuth 的自建 Kafka 集群）。

  在该模式下，EMQX 作为 OAuth 2.0 客户端，定期从 OAuth 授权服务器获取访问令牌，并通过 SASL/OAUTHBEARER 机制使用该令牌向 Kafka Broker 进行身份认证。

  该认证方式需要配置以下参数：

  - **OAuth Grant Type**：用于获取访问令牌的 OAuth 2.0 授权类型。当前仅支持 `client_credentials`。

  - **OAuth Token Endpoint URI**：OAuth/OIDC 提供方的令牌端点地址。EMQX 会向该地址发送请求以获取访问令牌。

  - **OAuth Client ID**：在 OAuth 授权服务器中注册的客户端 ID。

  - **OAuth Client Secret**：与客户端 ID 对应的客户端密钥。EMQX 在请求访问令牌时使用该密钥进行身份验证。

  - **OAuth Request Scope**（可选）：如果 OAuth 提供方要求，可指定在令牌请求中携带的 scope。若未指定，则不会在请求中发送 scope 参数。

  - **SASL Extensions**（高级，可选）：在认证过程中作为 SASL 扩展发送的额外键值对。某些 Kafka 服务提供方（例如 Confluent Cloud）要求通过这些扩展参数传递额外的元数据，例如：

    - `logicalCluster`
    - `identityPoolId`

    具体需要哪些扩展参数及其取值，取决于 Kafka 集群及 OAuth 提供方的配置。有关 Confluent Cloud 中 OAuth / OIDC 认证的完整说明，请参考其[官方文档](https://docs.confluent.io/cloud/current/security/authenticate/workload-identities/identity-providers/oauth/overview.html)。

- **基础认证**：通过用户名和密码进行认证。

  选择此方式时，必须填写以下信息：

  - **认证方法**：可选择 `plain`、`scram_sha_256` 或 `scram_sha_512`。
  - **用户名**和**密码**：用于连接 Kafka 集群的凭据。

- **Kerberos**：使用 Kerberos GSSAPI 进行认证。

  该方式需要提供：

  - **Kerberos Principal**：用于认证的 Kerberos 身份标识。
  - **Kerberos Keytab 文件**：用于无交互认证的 Keytab 文件路径。

  ::: warning 重要提示

  Kerberos Keytab 文件必须在所有 EMQX 节点上的路径保持一致，并且运行 EMQX 服务的用户需要具备该文件的读取权限。

  :::

<a id="configure-the-kafka-producer-client-id"></a>

## 配置 Kafka 生产者客户端 ID <Badge type="tip" text="6.3.4+" />

在 Kafka Producer 连接器中设置 `kafka_client_id`，指定 EMQX 向 Kafka 发送请求时使用的客户端 ID。在 HOCON 中，配置项为 `connectors.kafka_producer.<name>.kafka_client_id`，其中 `<name>` 为连接器名称。

客户端 ID 的 UTF-8 编码长度最多为 32,767 字节。省略此字段或将其设为空字符串时，EMQX 使用连接器的资源 ID。多个连接器可以使用相同的客户端 ID，并各自保持独立连接。

## 配置 Kafka 动态主题

从 EMQX 5.7.2 起，可以使用环境变量或变量模板动态设置 Kafka Producer Sink 的目标主题。

### 使用环境变量

在规则 SQL 中使用 [`getenv` 函数](rule-sql-builtin-functions.md#系统函数)读取[环境变量](../../guides/configuration/configuration.md#环境变量)，将值写入规则结果，再在 Kafka 主题模板中引用该字段。规则引擎只读取带 `EMQXVAR_` 前缀的变量。例如，`getenv('KAFKA_TOPIC')` 读取 `EMQXVAR_KAFKA_TOPIC`。

1. 启动 Kafka 并[预先创建主题](data-bridge-kafka.md#1-prepare-the-kafka-topic) `testtopic-in`。
2. 设置环境变量并启动 EMQX。以下命令适用于从 ZIP 包安装的实例。

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. [创建 Kafka 生产者连接器](data-bridge-kafka.md#2-connect-emqx-to-kafka) `my-kafka`。
4. 创建规则并输入以下 SQL。

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

5. 测试 SQL，确认结果中的 `kafka_topic` 为 `testtopic-in`。
6. 添加 Kafka Producer 动作。选择连接器 `my-kafka`，将 **Kafka 主题名称**设为 `${kafka_topic}`。
7. 参考[创建规则和 Sink](data-bridge-kafka.md#3-create-the-rule-and-sink)完成配置，先创建动作，再保存规则。模板引用的字段必须出现在 SQL 结果中。如果使用该教程中的键和时间戳模板，请在 SQL 中一并选择 `clientid` 和 `timestamp`。

### 使用变量模板

可在 **Kafka 主题名称**中填写模板 `device-${payload.device}`，按设备 ID 路由到 `device-1` 等主题。例如，传入的规则数据包含以下字段。

```json
{
    "topic": "t/devices/data",
    "payload": {
        "device": "1",
        "temperature": 25.6,
        "humidity": 60.2
    }
}
```

缺少 `device` 会导致渲染失败，消息因不可恢复错误而丢弃。请在 Kafka 中预先创建所有可能的目标主题，例如 `device-1` 和 `device-2`。渲染出的主题不存在时，消息也会因不可恢复错误被丢弃。

## 生产者参数

下表使用配置文件和 API 字段名。Dashboard 将这些字段分布在 Sink 表单和高级设置中。破折号表示表中未指定默认值。

| 参数 | 说明 | 默认值 |
| --- | --- | --- |
| `buffer` | Kafka 无法跟上写入速度或不可用时，生产者使用的消息缓冲配置。 | — |
| `compression` | 消息压缩方式。 | `no_compression` |
| `kafka_ext_headers` | 额外的消息头键值对。发送前与 `kafka_headers` 的结果合并。 | — |
| `kafka_header_value_encode_mode` | `none` 仅添加字符串类型的消息头值，`json` 将值编码为 JSON 字符串。 | `none` |
| `kafka_headers` | 消息头占位符，例如 `${pub_props}`。值必须为对象（如 `{"foo":"bar"}`）或键值对数组（如 `[{"key":"foo","value":"bar"}]`）。 | — |
| `max_batch_age` | 批次中所有消息在缓冲区停留的时间均超出此值时，整个批次被丢弃。适用于仍在排队的消息，以及连接丢失时正在等待确认的消息。每条丢弃消息计入 `dropped.expired`。设为 `infinity` 时，缓冲记录不会因超时过期，但仍可能因缓冲区溢出而丢弃。 | `infinity` |
| `max_batch_bytes` | 批次收集的最大字节数。默认值低于 Kafka Broker 常用的 1 MB 上限，为编码开销预留空间。超出该值的单条消息仍会作为单独批次发送。 | `896KB` |
| `max_inflight` | 每个分区同时等待确认的最大批次数。提高该值可提高吞吐量，超过 `1` 时可能出现重排。 | `10` |
| `max_linger_bytes` | 每个分区的生产者等待聚合时，达到该字节数即停止等待并发送。 | `10MB` |
| `max_linger_time` | 每个分区的生产者等待更多消息的最长时间。`0ms` 表示立即发送，批次积满时会提前结束等待。使用磁盘缓冲时，等待发生在写盘前，可设为至少 `5ms` 以减少磁盘 IOPS。 | `0ms` |
| `max_retries` | Kafka 明确返回可重试错误后，批次最多重试的次数。初次发送和所有重试均失败后丢弃批次，每条消息计入失败指标。连接中断后的重发不计入此项，受 `max_batch_age` 限制。`infinity` 表示重试次数不限。 | `infinity` |
| `message` | 消息渲染模板。 | — |
| `partition_count_refresh_interval` | 发现新增分区的间隔。发现后，EMQX 按所选分区策略将新增分区纳入分发。 | `60s` |
| `partition_strategy` | `random` 为每条消息随机选择分区，`key_dispatch` 按消息键的哈希值分配分区。 | `random` |
| `partitions_limit` | 限制向主题中的多少个分区写入。可设为 `all_partitions`。大于实际分区数时无额外效果。 | `all_partitions` |
| `query_mode` | 请求模式，可选 `sync` 或 `async`。 | `async` |
| `reconnect_delay` | 连接丢失后尝试重连前的等待时间。断线期间继续缓冲消息，受容量和 `max_batch_age` 限制。 | `2s` |
| `required_acks` | Kafka 确认条件。`all_isr` 要求所有同步副本确认，`leader_only` 仅要求分区领导者确认，`none` 无需 Kafka 确认。 | `all_isr` |
| `sync_query_timeout` | 同步请求超时时间，仅在 `query_mode` 为 `sync` 时生效。 | `5s` |
| `topic` | Kafka 主题名，支持模板，例如 `t-${payload.t}`。 | — |

## 生产者缓冲

| 参数 | 说明 | 默认值 |
| --- | --- | --- |
| `memory_overload_protection` | 仅在 Linux 上的内存缓冲模式下生效。系统内存压力过大时丢弃较早的缓冲消息。阈值由 `sysmon.os.sysmem_high_watermark` 控制。 | `true` |
| `mode` | `memory` 将消息缓存在内存，节点重启会丢失这些消息。`disk` 将消息缓存在磁盘，已落盘的消息可在节点重启后保留。`hybrid` 先使用内存，达到由 `segment_bytes` 控制的阈值后再写盘。节点重启可能丢失内存中的消息。 | `memory` |
| `per_partition_limit` | 每个分区的缓冲字节上限。超出后丢弃旧消息，为新消息腾出空间。 | `256MB` |
| `segment_bytes` | 磁盘和混合模式下每个磁盘缓冲文件的大小。 | `10MB` |

磁盘缓冲的恢复能力取决于磁盘和节点能否恢复，以及消息是否超出缓冲容量或投递时限。

## 消费者参数

| 参数 | 说明 | 默认值 |
| --- | --- | --- |
| `group_id` | Source 使用的消费组标识。未指定时根据 Source 名称生成。 | — |
| `key_encoding_mode` | `none` 保留原始键，要求其为有效 UTF-8 字符串。`base64` 对收到的键进行 Base64 编码。 | `none` |
| `max_batch_bytes` | 单次拉取请求的目标字节上限。为保证消费能够继续，若首个非空分区中的首批记录超过该值，仍会返回该批。对延迟敏感时可设为 `1`。 | `896KB` |
| `max_wait_time` | 等待 Kafka Broker 返回拉取响应的最长时间。 | `1s` |
| `offset_commit_interval_seconds` | 每个消费组提交偏移量的间隔。 | `5s` |
| `offset_reset_policy` | 无已提交偏移量或已提交偏移量失效时，决定起始消费位置。 | `latest` |
| `topic` | 要消费的 Kafka 主题。 | — |
| `value_encoding_mode` | `none` 保留原始值，要求其为有效 UTF-8 字符串。`base64` 对收到的值进行 Base64 编码。 | `none` |

Source 记录提供 `ts_type`、`topic`、`ts`、`event`、`headers`、`key`、`metadata`、`value`、`timestamp`、`offset` 和 `node`。请在 SQL 中选择重发布模板引用的所有字段。键或值为二进制数据时，可使用 `base64`。

## 确认、重放与顺序

- `required_acks` 决定 Kafka Broker 的确认条件。下游消费结果需单独验证。
- 请求超时过短时，即使 Kafka 已接收批次，EMQX 也可能在收到确认前重连并重发。
- `max_retries` 仅统计 Kafka 明确返回可重试错误的次数。断线重发取决于连接恢复和 `max_batch_age`。
- 分区键影响分区选择。跨分区、客户端或主题的全局顺序没有保证。`max_inflight` 大于 `1` 时可能重排。
- 已提交偏移量和重置策略决定消费从哪里恢复。MQTT 订阅端收件是后续独立的验证环节。

配置数据保留和备选动作前，请参阅[投递与失败处理](delivery.md)。
