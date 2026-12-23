---
description: "将 MQTT 读数写入 InfluxDB v2 Bucket，并查询两条记录的值、类型和时间戳。"
---

# 将 MQTT 数据写入 InfluxDB

使用 EMQX 规则和 Sink 将 MQTT 读数写入 InfluxDB v2 Bucket。发布两条带有不同事件 ID 的读数，然后通过查询核对字段值和时间戳。

**示例验证环境**为运行 Docker 的 macOS ARM64 主机、EMQX Enterprise 6.3.1、InfluxDB OSS 2.7.12 和 MQTTX CLI 1.13.0。连接器、Sink 和规则均通过 Dashboard 创建。查询确认两条读数的事件 ID、字段值、类型和毫秒时间戳符合预期。

## 前提条件

准备可运行 Linux 容器的 Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) 和 EMQX Dashboard 访问权限。本教程使用临时的本地测试环境。

如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。也可以复用 [MongoDB 教程](data-bridge-mongodb.md)中的共享测试环境。

示例中的数据库端口仅通过共用 Docker 网络访问。若使用现有部署，请使用每个 EMQX 节点都可访问的端点、限定到目标 Bucket 的 Token，并按服务要求配置 TLS。

<a id="1-prepare-the-destination"></a>

## 准备 InfluxDB

在本机运行以下命令，创建 InfluxDB v2 实例。

```bash
docker run -d --name docs-di-influxdb --network emqx-integration-network --network-alias influxdb -e DOCKER_INFLUXDB_INIT_MODE=setup -e DOCKER_INFLUXDB_INIT_USERNAME=emqx -e DOCKER_INFLUXDB_INIT_PASSWORD=emqx-local-demo -e DOCKER_INFLUXDB_INIT_ADMIN_TOKEN=emqx-influx-local-demo-admin-token -e DOCKER_INFLUXDB_INIT_ORG=emqx -e DOCKER_INFLUXDB_INIT_BUCKET=emqx_data influxdb:2.7.12
docker exec docs-di-influxdb influx bucket list --org emqx --name emqx_data --token emqx-influx-local-demo-admin-token
```

初始化可能需要几秒。重复执行第二条命令，直到结果列出 `emqx_data` Bucket，然后复制其 **ID**。这里的密码和管理员 Token 是专用于隔离测试环境的公开示例。

创建权限仅限于读写该 Bucket 的 Token。将命令中的两处 `BUCKET_ID` 替换为刚复制的 ID。

```bash
docker exec docs-di-influxdb influx auth create --org emqx --read-bucket BUCKET_ID --write-bucket BUCKET_ID --description docs-emqx-influxdb --token emqx-influx-local-demo-admin-token
```

复制返回的 **Token**，用于配置连接器和验证查询。连接器应使用这枚限定权限的 Token。在本机设置以下变量，供后续查询使用。

```bash
INFLUX_DEMO_TOKEN='paste-the-bucket-token-here'
```

在生产环境中，为连接器分配只写 Token，并使用单独的只读 Token 查询。参阅 [InfluxDB Token 权限](https://docs.influxdata.com/influxdb/v2/reference/cli/influx/auth/create/)。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器**。如果列表为空，选择 **InfluxDB** 卡片。如果已有连接器，点击**创建**，选择 **InfluxDB**，点击**下一步**。填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_influxdb` |
   | **服务器地址** | `influxdb:8086` |
   | **InfluxDB 版本** | `v2` |
   | **Token** | 前面创建的 Bucket 专用 Token |
   | **组织** | `emqx` |
   | **Bucket** | `emqx_data` |
   | **启用 TLS** | 本地隔离测试环境中关闭。 |

2. 点击**测试连接**，然后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认 `docs_influxdb` 已连接。Token 能否写入目标 Bucket 将在后续步骤中验证。

EMQX 容器中的 `127.0.0.1:8086` 指向容器自身。此处使用主机名 `influxdb`，通过 `emqx-integration-network` 访问目标容器。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**。将规则 ID 设为 `docs_influxdb_send`，输入以下 SQL。

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/influxdb"
   ```

2. 点击**添加动作**，将动作类型设为 **InfluxDB**，保留**创建动作**选项，并填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **名称** | `docs_influxdb_sink` |
   | **连接器** | `docs_influxdb` |
   | **数据格式** | **Line Protocol** |
   | **时间精度** | **毫秒** |

   将**写入语法**替换为以下行协议模板。

   ```text
   mqtt_readings,clientid=${clientid} event_id="${payload.event_id}",temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   `event_id` 为字符串，`temp` 和 `hum` 为浮点数，后缀 `i` 将 `precip` 写为有符号整数。`${timestamp}` 是 MQTT 消息的毫秒时间戳。后续写入时应保持字段类型一致。

3. 展开**高级设置**，将**批量大小**设为 `1`，首次测试保留其他设置的默认值。
4. 点击**创建**保存动作。确认 `docs_influxdb_sink` 出现在规则的动作输出中，再点击**保存**完成规则创建。

<a id="4-publish-and-verify"></a>

## 发布并验证

1. 在本机发布第一条读数并运行查询。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-001","temp":27.5,"hum":41.8,"precip":2}'
   docker exec docs-di-influxdb influx query --org emqx --token "$INFLUX_DEMO_TOKEN" 'from(bucket: "emqx_data") |> range(start: -1h) |> filter(fn: (r) => r._measurement == "mqtt_readings" and r.clientid == "docs-influxdb-pub") |> pivot(rowKey: ["_time"], columnKey: ["_field"], valueColumn: "_value") |> filter(fn: (r) => r.event_id == "influx-001" or r.event_id == "influx-002") |> keep(columns: ["_time", "clientid", "event_id", "temp", "hum", "precip"])'
   ```

   结果应包含 `influx-001`、`temp=27.5`、`hum=41.8`、`precip=2`，以及与测试时间相符的 `_time`。默认使用异步写入。如果结果为空，等待几秒后重新查询。

2. 发布第二条读数。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-002","temp":28.5,"hum":42.8,"precip":3}'
   ```

3. 重新运行步骤 1 中的查询命令，核对两个事件 ID 各自的值和时间戳。如需查看返回的字段类型，在查询命令中添加 `--raw`。带注解的 CSV 会将 `temp` 和 `hum` 标为 `double`，将 `precip` 标为 `long`。

复测时请使用新的事件 ID。InfluxDB 通过 measurement、tag 集合和时间戳标识一个数据点。本例的 `event_id` 是字段，仅修改它无法使其他标识相同的数据点成为独立记录。参阅[重复数据点的处理方式](https://docs.influxdata.com/influxdb/v2/reference/syntax/line-protocol/#duplicate-points)。

投递失败时可在 Dashboard 中查看 `docs_influxdb_send` 的规则和 Sink 指标。连接状态和匹配计数用于定位问题，投递结果以 Bucket 中的查询为准。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 确认数据库已就绪，核对 `influxdb:8086`、共用 Docker 网络、版本和 TLS 设置。 |
| 规则未匹配 | 核对主题 `docs/influxdb`，确认规则已启用，并检查客户端实际连接的 EMQX 实例。 |
| 规则匹配但写入失败 | 查看 Sink 错误，检查 Token 是否可写入 `emqx_data`，并核对组织名、Bucket 名、JSON 字段和行协议类型。 |
| 查询无结果 | 查询与连接器相同的组织和 Bucket，使用本次的事件 ID 和时间范围，并留出异步写入时间。 |
| 时间戳不正确或字段类型冲突 | 使用毫秒精度和 `${timestamp}`，确认 JSON 中使用数值，并保留 `precip` 的 `i` 后缀。 |

## 清理

在 Dashboard 中依次删除本教程的规则、Sink `docs_influxdb_sink` 和连接器 `docs_influxdb`。删除连接器前，先检查其他集成是否仍在使用它。

以下命令会移除本教程的数据库容器、Token 和数据，仅对本次创建的容器执行。

```bash
docker stop docs-di-influxdb
docker rm -v docs-di-influxdb
unset INFLUX_DEMO_TOKEN
```

若继续配置 [ClickHouse](data-bridge-clickhouse.md)，请保留 `emqx-integration` 和 `emqx-integration-network`。所有集成教程完成后，参照 [HTTP 教程的清理步骤](data-bridge-webhook.md#清理)移除共享测试环境中的资源。跳过未创建的 HTTP 专用资源。

## 配置选项和投递行为

### 各版本的连接器配置

本示例使用 v2。请按部署所用的 InfluxDB 版本填写相应字段。

| 版本 | 写入目标 | 认证 |
| --- | --- | --- |
| v1 | **数据库名称** | **用户名**和**密码**均为可选项 |
| v2 | **组织**和 **Bucket** | 具有目标 Bucket 写入权限的 **Token** |
| v3 | **数据库名称** | 具有目标数据库写入权限的 **Token** |

如果 InfluxDB Cloud 端点使用 443 端口提供 HTTPS 服务，请在**服务器地址**中填写端口并启用 TLS。

### 从 CSV 导入 Sink 字段

使用 JSON 编辑器时，可通过**字段**表格中的**批量设置**导入字段映射。

1. 在**导入批量设置**对话框中下载 CSV 模板。
2. 填写 `Field` 和 `Value` 两列。两列都支持常量和 `${payload.temp}` 等占位符。写入有符号整数时，在值后加 `i`，例如 `${payload.precip}i`。写入无符号整数时使用 `u`。每个 CSV 文件最多可包含 2048 行数据。可选的 `Remarks` 列用于记录备注，导入时会跳过。
3. 上传填写好的文件并点击**导入**。导入后可在**字段**表格中核对和调整映射。

### 投递行为

在 Sink 的**高级设置**中，使用**批量请求大小**和**批量请求间隔**控制缓冲记录的发送时机。6.3.3 的默认值分别为 `100` 条和 `100ms`。将批量请求大小设为 `1` 可逐条发送。**请求过期时间**默认为 `45s`。异步模式下，**请求飞行队列窗口**限制等待响应的请求数，默认为 `100`。

关于确认时机、重试、重复投递、缓冲和备选动作，请参阅[投递与失败处理](delivery.md)。示例验证的是本次写入，生产环境还需根据故障和重启时的投递要求配置。

## 下一步

- [将 MQTT 数据写入 ClickHouse](data-bridge-clickhouse.md)。
- [将 MQTT 数据写入 MongoDB](data-bridge-mongodb.md)。
- [筛选或调整规则输出](rule-get-started.md)。
- [选择其他集成](data-bridges.md)。
