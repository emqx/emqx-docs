---
description: "选择数据集成方向和目标系统，使用规则处理数据并在接收端验证投递结果。"
---

# 数据集成

EMQX 可以将 MQTT 数据发送到外部系统，也可以接收外部数据并交给规则处理。选择集成方向和系统后，按对应指南配置，并到接收端验证结果。

![EMQX 将设备的 MQTT 数据发送到 HTTP 服务、PostgreSQL、Kafka 和时序数据库的架构示例](./assets/data-integration-arch.png)

如果部署显式配置了 `EMQX_FEATURES`，请确认已启用 `data_integration`。该功能会自动启用依赖的 `schema_registry`。使用默认的 `FULL` 预设时无需额外配置。参见[功能门控](../../get-started/deploy/feature-gates.md)。

## 数据集成如何工作

EMQX 使用规则处理数据，用 Sink 将数据发送到外部系统，用 Source 接收外部数据。规则可以读取 MQTT 消息、服务端事件或 Source 的数据，筛选或转换后，将结果交给一个或多个动作。

发送数据时，Sink 将规则的结果写入外部系统。接收数据时，Source 将外部消息交给规则。规则可以将结果重新发布给 MQTT 客户端，也可以将其转发到其他系统。

连接器保存 Sink 和 Source 使用的连接与认证设置，可以在多个兼容的 Sink 或 Source 之间共享。创建连接器本身不会开始传输数据。重新发布和控制台输出等内置动作也可独立使用。

详见 [EMQX 规则如何工作](rules.md)和[管理数据集成连接器](connector.md)。

## 从一项任务开始

第一次配置时，可以尝试[向 HTTP Server 发送消息](data-bridge-webhook.md)。创建一条规则并转发消息，到目标端查看收到的 HTTP 请求。

HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)会创建临时 EMQX 容器和 Docker 网络，供其他本地集成教程复用。如果此前完成了快速开始，该节也介绍如何在保留原有 EMQX 实例及认证设置的情况下释放本地端口。只需完成所选教程需要的准备步骤。

也可以使用 Apache Kafka 练习[发送](data-bridge-kafka.md)和[接收](data-bridge-kafka-receive.md)，或直接选择下表中的系统。

## 选择集成

**发送**表示将数据从 EMQX 转发到外部系统，**接收**表示将外部数据引入 EMQX。要把接收到的数据投递给 MQTT 客户端，请在规则中添加重新发布动作。

表格中的「—」表示此处没有相应的接收指南。配置凭据、缓冲区或部署选项前，请先阅读对应指南中的版本要求和限制。

| 系统 | 类别 | 从 EMQX 发送 | 接收到 EMQX |
| --- | --- | --- | --- |
| AlloyDB | 关系型数据库 | [发送](alloydb.md) | — |
| Amazon Timestream for InfluxDB | 时序数据库 | [发送](timestream-for-influxdb.md) | — |
| Apache Doris | 分析与数据仓库 | [发送](apache-doris.md) | — |
| Apache IoTDB | 时序数据库 | [发送](data-bridge-iotdb.md) | — |
| Apache Kafka | 流处理与消息系统 | [发送](data-bridge-kafka.md) | [接收](data-bridge-kafka-receive.md) |
| Apache Pulsar | 流处理与消息系统 | [发送](data-bridge-pulsar.md) | — |
| AWS Kinesis | 流处理与消息系统 | [发送](data-bridge-kinesis.md) | — |
| AWS Redshift | 关系型数据库 | [发送](redshift.md) | — |
| AWS S3 | 文件与对象存储 | [发送](s3.md) | — |
| AWS S3 Tables | 文件与对象存储 | [发送](s3-tables.md) | — |
| AVEVA PI System | HTTP 与 Webhook | [通过 PI Web API 写入](aveva-pi-system.md)或[使用 PI Connector for MQTT 订阅](../connect-emqx/aveva-pi-system.md) | — |
| Azure Blob Storage | 文件与对象存储 | [发送](azure-blob-storage.md) | — |
| Azure Event Grid | 流处理与消息系统 | [发送](azure-event-grid.md) | [接收](azure-event-grid-receive.md) |
| Azure Event Hubs | 流处理与消息系统 | [发送](data-bridge-azure-event-hub.md) | — |
| BigQuery | 分析与数据仓库 | [发送](bigquery.md) | — |
| Bigtable | NoSQL 与搜索 | [发送](bigtable.md) | — |
| Cassandra | NoSQL 与搜索 | [发送](data-bridge-cassa.md) | — |
| ClickHouse | 分析与数据仓库 | [发送](data-bridge-clickhouse.md) | — |
| CockroachDB | 关系型数据库 | [发送](cockroachdb.md) | — |
| Confluent | 流处理与消息系统 | [发送](confluent-sink.md) | — |
| Couchbase | NoSQL 与搜索 | [发送](data-bridge-couchbase.md) | — |
| Databricks | 分析与数据仓库 | [发送](databricks.md) | — |
| Databricks Zerobus | 分析与数据仓库 | [发送](databricks-zerobus.md) | — |
| Datalayers | 时序数据库 | [发送](data-bridge-datalayers.md) | — |
| Disk Log | 文件与对象存储 | [发送](disk-log.md) | — |
| DynamoDB | NoSQL 与搜索 | [发送](data-bridge-dynamo.md) | — |
| Elasticsearch | NoSQL 与搜索 | [发送](elasticsearch.md) | — |
| Google Cloud Pub/Sub | 流处理与消息系统 | [发送](data-bridge-gcp-pubsub.md) | [接收](data-bridge-gcp-pubsub-receive.md) |
| GreptimeDB | 时序数据库 | [发送](data-bridge-greptimedb.md) | — |
| HTTP Server | HTTP 与 Webhook | [发送](data-bridge-webhook.md) | — |
| InfluxDB | 时序数据库 | [发送](data-bridge-influxdb.md) | — |
| Lindorm | 关系型数据库 | [发送](lindorm.md) | — |
| Microsoft SQL Server | 关系型数据库 | [发送](data-bridge-sqlserver.md) | — |
| MongoDB | NoSQL 与搜索 | [发送](data-bridge-mongodb.md) | — |
| MQTT | 流处理与消息系统 | [发送](data-bridge-mqtt.md) | [接收](data-bridge-mqtt-receive.md) |
| MySQL | 关系型数据库 | [发送](data-bridge-mysql.md) | — |
| OpenTSDB | 时序数据库 | [发送](data-bridge-opents.md) | — |
| Oracle Database | 关系型数据库 | [发送](data-bridge-oracle.md) | — |
| PostgreSQL | 关系型数据库 | [发送](data-bridge-pgsql.md) | — |
| QuasarDB | 时序数据库 | [发送](quasardb.md) | — |
| RabbitMQ | 流处理与消息系统 | [发送](data-bridge-rabbitmq.md) | [接收](data-bridge-rabbitmq-receive.md) |
| Redis | NoSQL 与搜索 | [发送](data-bridge-redis.md) | — |
| RocketMQ | 流处理与消息系统 | [发送](data-bridge-rocketmq.md) | — |
| Snowflake | 分析与数据仓库 | [发送](./snowflake.md) | — |
| SysKeeper | 流处理与消息系统 | [发送](syskeeper.md) | — |
| Tablestore | NoSQL 与搜索 | [发送](tablestore.md) | — |
| TDengine | 时序数据库 | [发送](data-bridge-tdengine.md) | — |
| TimescaleDB | 时序数据库 | [发送](data-bridge-timescale.md) | — |
| Webhook | HTTP 与 Webhook | [配置](webhook.md) | — |

## 配置数据处理

| 目标 | 操作指南 |
| --- | --- |
| 根据主题或事件选取数据，筛选记录或调整输出字段 | [筛选并重新发布 MQTT 消息](rule-get-started.md) |
| 编码、解码或使用 Schema 校验 JSON | [Schema Registry](schema-registry.md) |
| 拒绝不符合要求的消息 | [Schema 验证](schema-validation.md) |
| 在路由之前更改消息字段 | [消息转换](message-transformation.md) |
| 创建或排查共享连接设置 | [管理数据集成连接器](connector.md) |
| 在画布上创建数据流 | [Flow 设计器](../flow-designer/introduction.md) |

在 Dashboard 的**数据集成**菜单中，使用 **Webhook** 快速配置 HTTP 转发，使用 **Flow 设计器**可视化编排数据流，使用**规则**管理 SQL 和动作，使用**连接器**管理共享连接设置。通过 [Smart Data Hub](smart-data-hub.md) 配置消息验证、转换和编解码。

## 上线前检查

核对[投递确认、缓冲、过期、重试和指标](delivery.md)。在接收端验证结果，并测试一种具有代表性的失败场景。连接器显示已连接只说明健康检查通过。有关认证、TLS、顺序、批量和服务版本要求，请以具体的连接器指南为准。

## 参考资料

- [规则 SQL 语法](./rule-sql-syntax.md)
- [数据源和事件字段](./rule-sql-events-and-fields.md)
- [内置 SQL 函数](./rule-sql-builtin-functions.md)
- [EMQX 规则如何工作](rules.md)
- [投递和失败处理](delivery.md)
