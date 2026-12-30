---
title: Databricks Zerobus
description: "使用 EMQX 的 Databricks Zerobus 连接器和 Sink 将 MQTT 数据直接写入 Delta 表，并通过 SQL 验证写入结果。"
---

# 通过 Databricks Zerobus 写入 MQTT 数据

Databricks Zerobus Sink 将 EMQX 规则选出的字段直接写入 Databricks Delta 表。本教程使用 REST 和 JSON 写入一条温度记录，并通过 SQL 验证写入结果。如果需要将文件存储在 S3 中并通过外部位置查询，请参阅[通过 Amazon S3 将 MQTT 数据导入 Databricks](./databricks.md)。

## 前提条件

- 准备 EMQX 企业版 7.0 环境，并确保 Dashboard 账号有权创建连接器、规则和动作。
- 准备支持 Zerobus Ingest 和 Unity Catalog 的 Databricks 工作区。确保您有权创建和查询测试表，并向服务主体授予权限。
- 确保运行连接器的每个 EMQX 节点均可通过 HTTPS 访问工作区和 Zerobus Ingest 端点。
- 在发布测试消息的机器上安装 [MQTTX CLI](https://mqttx.app/cli)。

## 准备 Databricks

1. 参照 [Databricks Zerobus Ingest 指南](https://docs.databricks.com/aws/en/ingestion/zerobus-ingest) 获取工作区 URL、工作区 ID 和 Zerobus 端点。本示例使用 AWS 上的 Databricks。
2. 创建具有 **Workspace access** 权限的服务主体。生成 OAuth 密钥，并妥善保存密钥和应用程序（客户端）ID。
3. 在 Databricks SQL 编辑器中创建托管 Delta 表。请将本教程中的 `main` 和 `default` 替换为可用于测试的现有目录（Catalog）和模式（Schema）。

   ```sql
   CREATE TABLE main.default.mqtt_readings (
     reading_id STRING,
     temperature DOUBLE
   ) USING DELTA;
   ```

4. 将 `<client-id>` 替换为服务主体的应用程序 ID，授予该服务主体访问目录、模式和表所需的权限。

   ```sql
   GRANT USE CATALOG ON CATALOG main TO `<client-id>`;
   GRANT USE SCHEMA ON SCHEMA main.default TO `<client-id>`;
   GRANT SELECT, MODIFY ON TABLE main.default.mqtt_readings TO `<client-id>`;
   ```

## 创建连接器

1. 在 Dashboard 中，进入**集成** -> **连接器**，点击**创建**。选择 Databricks Zerobus，点击**下一步**。
2. 在**连接器名称**中输入 `zerobus_rest`，并配置以下字段。

   | 字段 | 配置项 | 值 |
   | --- | --- | --- |
   | **Zerobus 服务地址** | `zerobus_endpoint` | 必须包含端口，例如 `https://<workspace-id>.zerobus.<region>.cloud.databricks.com:443`。 |
   | **工作区 ID** | `authentication.workspace_id` | 输入数字形式的工作区 ID。 |
   | **工作区 URL** | `authentication.workspace_url` | 输入工作区基础 URL，例如 `https://<workspace-host>`，不包含末尾斜杠、路径或查询参数。 |
   | **客户端 ID** | `authentication.client_id` | 输入服务主体的应用程序 ID。 |
   | **客户端密钥** | `authentication.client_secret` | 输入为服务主体生成的 OAuth 密钥。 |
   | **Token 请求超时** | `authentication.timeout` | 保留 OAuth 令牌请求的默认超时时间 `5s`。 |
   | **认证 TLS** | `authentication.ssl` | 保留 OAuth 令牌请求的默认 TLS 设置。工作区 URL 使用 HTTPS 时，EMQX 会启用 TLS。 |
   | **传输协议** | `transport.type` | 本示例选择 REST（`rest`）。 |
   | **启用 TLS** | `ssl.enable` | 打开**传输协议**下方的**启用 TLS** 开关，通过 HTTPS 连接到 Zerobus 服务地址。 |

   EMQX 在工作区 URL 后追加 `/oidc/v1/token`，为目标表请求 OAuth 令牌。无需手动设置令牌端点或作用域。

3. 点击**测试连接**。测试通过后，点击**创建**，再点击**返回连接器列表**，确认连接器状态为**已连接**。

连接测试通过表示 EMQX 可以连接到 Zerobus 端点。创建 Sink 后，请写入一条测试记录并查询目标表，确认服务主体具有所需的写入权限。

## 创建规则和 Zerobus Sink

1. 进入**集成** -> **规则**，点击**创建**。将规则 ID 设为 `write_readings`。输入以下 SQL，从主题 `sensors/temperature` 上每条消息的 JSON 消息体中提取两个字段。字段别名与目标表的列名一致。

   ```sql
   SELECT
     payload.id AS reading_id,
     payload.temp AS temperature
   FROM "sensors/temperature"
   ```

   确保规则输出的字段名和数据类型与目标表的列名和数据类型匹配。规则输出发生变化时，Zerobus Ingest 不会自动更新目标表结构。

2. 点击**添加动作**，将**动作类型**设为 **Databricks Zerobus**，在**动作**下拉列表中保留默认选项**创建动作**。
3. 在**名称**中输入 `send_readings`，在**连接器**下拉列表中选择 `zerobus_rest`。
4. 配置写入目标和记录格式。将表的完整名称拆分到以下对应字段中。

   | 字段 | 配置项 | 示例 |
   | --- | --- | --- |
   | **目录** | `parameters.catalog` | `main` |
   | **模式** | `parameters.schema` | `default` |
   | **表** | `parameters.table` | `mqtt_readings` |
   | **记录类型** | `parameters.record.type` | JSON（`json`） |

5. 可先点击**测试连接**检查 Sink 的连接状态，再点击**创建**。
6. 返回规则创建页面，确认 `send_readings` 已出现在**动作输出**中，然后点击**保存**。

## 验证写入结果

1. 发布一条测试消息。请根据部署环境调整监听器地址、端口、TLS 设置和认证参数。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -t sensors/temperature -q 1 -m '{"id":"reading-001","temp":23.5}'
   ```

2. 在 Databricks SQL 编辑器中执行以下查询。

   ```sql
   SELECT reading_id, temperature
   FROM main.default.mqtt_readings
   WHERE reading_id = 'reading-001';
   ```

   查询结果应包含一行数据，列值分别为 `reading-001` 和 `23.5`。记录写入后可能需要几秒钟才能在 Delta 表中查询到。如果查询结果为空，请稍等片刻后重新执行查询，再排查投递问题。

   再次测试时，请在消息和查询中使用相同的新 ID。

## 高级设置

### 选择传输类型和记录类型

REST 仅支持 JSON。如需通过 gRPC 发送 JSON 或 Protobuf 记录，请在连接器中选择 gRPC（`grpc`）。使用 Protobuf 时，先在 EMQX 中[注册 Protobuf Schema](./schema-registry-example-protobuf.md)，再配置以下 Sink 参数。

- 将记录类型（`parameters.record.type`）设为 Protobuf（`proto`）。
- 将 Schema 名称（`parameters.record.schema_name`）设为在 EMQX 中注册的名称。此处的 Schema 用于编码，与目标表所属的 Databricks 模式（`parameters.schema`）含义不同。
- 将消息类型（`parameters.record.message_type`）设为顶层消息名称，不包含包名前缀。例如，如果 Schema 中定义了 `package air_quality` 和 `message table_air_quality`，请输入 `table_air_quality`。确保消息字段和类型与规则输出及目标表匹配。

### 调整连接和批量发送设置

| 组件 | 配置项 | 默认值 | 说明 |
| --- | --- | --- | --- |
| 连接器 | `authentication.timeout` | `5s` | OAuth 令牌请求的超时时间。 |
| 连接器 | `authentication.ssl` | `enable = false` | OAuth 令牌请求的 TLS 设置。工作区 URL 使用 HTTPS 时，EMQX 始终启用 TLS。Zerobus 端点的 TLS 设置通过 `ssl` 单独配置。 |
| 连接器 | `transport.connect_timeout` | `10s` | 建立连接的超时时间。 |
| 连接器 | `transport.pool_size` | `8` | 连接池中的连接数。 |
| 连接器（仅 REST） | `transport.pipelining` | `100` | 每个连接上可同时等待响应的最大请求数。 |
| 连接器（仅 REST） | `transport.max_inactive` | `10s` | 连接关闭前允许的最长空闲时间。 |
| Sink | `resource_opts.batch_size` | `1000` | 每批最多发送的记录数。设为 `1` 可逐条发送。 |
| Sink | `resource_opts.batch_time` | `500ms` | 等待批次填满的最长时间。达到批量大小时，EMQX 立即发送该批记录。 |

## 排查查询不到记录的问题

- **规则未命中消息**。检查发布主题是否与 SQL 中的主题过滤器匹配。使用示例消息体测试 SQL，确认输出包含 `reading_id` 和 `temperature`。
- **连接测试失败**。在每个 EMQX 节点上检查端点主机名、区域、端口和 TLS 设置。
- **连接器已连接，但 Sink 报告授权错误**。检查工作区 ID 和 URL、OAuth 凭据，以及服务主体对 Sink 指定的目录、模式和表是否具有所需权限。
- **Sink 报告编码错误**。检查记录类型和规则输出。如果使用 Protobuf，请确认已注册的 Schema 仍然存在，且包含配置的消息类型。

## 清理测试资源

停用并删除测试规则，再删除测试用的 Sink 和连接器。仅当目标表和 OAuth 密钥专用于本次测试时，才删除该表并撤销密钥。

## 投递与失败处理

MQTT 确认报文表示 EMQX 已收到消息。请查看 [Sink 的指标和健康状态](delivery.md#指标和健康状态)排查投递失败，并查询目标表确认记录已写入。

- **临时连接故障**。EMQX 可能会重试失败的请求。如果请求超时或确认丢失，Zerobus 可能已接收记录，重试可能导致重复写入。如果业务需要去重，请在下游使用 `reading_id` 等唯一标识去重。
- **数据无效**。对于不可恢复的错误，例如 Zerobus 因字段类型错误而拒绝写入 JSON 记录，EMQX 不会重试。请修正规则输出的数据格式或字段类型，再重新发布受影响的记录。
- **Protobuf 编码失败**。批量发送时，如果任意一条记录编码失败，EMQX 会将整个批次的编码失败视为不可恢复的错误，不会自动重试该批次。请修正字段映射后重新发布该批次的所有记录。

有关详细信息，请参阅[缓冲和过期](delivery.md#缓冲和过期)和[备选动作](delivery.md#备选动作)。
