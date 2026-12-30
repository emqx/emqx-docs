---
description: "将 MQTT 传感器读数写入 Amazon Timestream for InfluxDB，并在 Data Explorer 中验证。"
---

# 将 MQTT 数据写入 Amazon Timestream for InfluxDB

创建连接器和规则，将 MQTT 温度、湿度和降水量读数写入 Timestream for InfluxDB。发布测试消息后，在目标 Bucket 中查询写入结果。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。EMQX 从 6.1 起支持此集成。
- 准备 Amazon Timestream for InfluxDB **v2** 实例。获取实例端点、端口、组织、Bucket 和具有写入该 Bucket 权限的 Token。使用单独的测试 Bucket，或确认有权向现有 Bucket 写入测试数据。
- 在实例安全组中允许每个运行该集成的 EMQX 节点访问。私有实例通过其 VPC 访问，HTTPS 端点需要配置 TLS。
- 准备 MQTTX CLI 等客户端，并确保有权向测试主题发布消息。示例使用本地明文监听器端口 `1883`，请按实际部署调整地址、端口、认证和 TLS 选项。容器内的 `127.0.0.1` 指向该容器自身。只有共享网络命名空间的容器才能通过该地址相互访问。

<a id="1-prepare-the-destination"></a>

## 准备 Amazon Timestream for InfluxDB

为使 EMQX 能向 Timestream for InfluxDB 写入数据，请先在 AWS 中完成以下准备步骤。

::: tip 前提条件

请确保您拥有 AWS 账号，并具备创建和管理 Timestream for InfluxDB 资源的权限。

:::

### 创建 Timestream for InfluxDB 数据库实例

1. 登录 AWS 管理控制台，并打开 [Amazon Timestream for InfluxDB 控制台](https://console.aws.amazon.com/timestream/)。

2. 在右上角选择要创建数据库实例的 AWS 区域。

3. 在左侧导航栏中选择 **InfluxDB 数据库**。

4. 点击**创建 InfluxDB 数据库**。

5. 在**引擎设置**中，选择要使用的 InfluxDB 引擎版本。

   ::: tip 注意

   不同的 InfluxDB 引擎版本会影响后续 EMQX 连接器所需凭据的获取方式，请根据实际使用场景选择合适的版本。

   :::

6. 根据需求完成其余配置（部署方式、存储、网络、日志等）。详细说明请参考 AWS 官方文档：[创建 InfluxDB 数据库实例](https://docs.aws.amazon.com/zh_cn/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html)。
7. 数据库创建完成后，进入实例详情页，获取 AWS 自动分配的数据库端点，例如：`c5vasdqn0b-3ksj4dla5nfjhi.timestream-influxdb.us-east-1.on.aws`。该端点将在后续配置 EMQX 连接器时使用。

### 配置网络与安全组

为允许 EMQX 连接 Timestream for InfluxDB，请在实例所属的 VPC 安全组中配置入站规则，允许来自 EMQX 部署环境的 TCP 8086 端口访问：

- **协议**：TCP
- **端口**：8086（Timestream for InfluxDB 使用的 InfluxDB API 端口）
- **来源**：EMQX 所在网络的 IP 段或安全组

如果 EMQX 与 Timestream for InfluxDB 位于同一 VPC，可通过私有网络直接通信；若 EMQX 部署在 AWS 外部，则需确保安全组允许来自 EMQX 公网地址的访问，同时确认 EMQX 侧不存在阻断 HTTPS/TCP 8086 出站流量的防火墙规则。

更多信息请参考 AWS 官方文档：[连接到 Amazon Timestream for InfluxDB 数据库实例](https://docs.aws.amazon.com/zh_cn/timestream/latest/developerguide/timestream-for-influx-db-connecting.html)。

### 获取 InfluxDB 令牌、组织与 Bucket

获取令牌（Token）与凭据的方式取决于创建实例时选择的 **InfluxDB 引擎版本**。

#### InfluxDB v2：通过 InfluxDB UI 获取

1. 使用数据库端点访问 **InfluxDB UI**：

   ```
   https://<endpoint>:8086
   ```

   > 如果数据库实例未启用公网访问，请通过同一 VPC 内的主机（如跳板机或 SSM 端口转发）访问 InfluxDB UI。

2. 使用创建实例时设置的管理员用户登录。

3. 创建或获取一个对目标 Bucket 具有写权限的个人访问令牌。该令牌将用于 EMQX 与 Timestream for InfluxDB 的认证。

   ::: tip

   令牌仅在创建时显示一次，请务必妥善保存。
   :::

4. 确认 **Organization** 与 **Bucket** 名称，后续配置 EMQX 时需完全一致。

#### InfluxDB v3：从 AWS Secrets Manager 获取

InfluxDB v3 不通过 UI 创建 Token。AWS 会在实例创建时，将认证信息自动存储到 **AWS Secrets Manager** 中。

1. 在 Timestream 控制台的实例详情页，找到**身份验证属性 Secret manager ARN**。

2. 打开 **AWS Secrets Manager** -> **密钥**，找到对应的密钥。

3. 查看**明文**内容，获取密钥的值。


<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器** → **创建**。
2. 选择 **Amazon Timestream**，将连接器命名为 `docs_timestream_influxdb`。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **服务器地址** | Timestream for InfluxDB 的端点和端口，例如 `<endpoint>:8086` |
   | **InfluxDB 版本** | 本例选择 `v2`。若使用 `v3`，请填写 v3 Token 和创建实例时指定的数据库名。 |
   | **Token** | v2 使用具有目标 Bucket 写入权限的 Token。v3 使用 AWS Secrets Manager 中的 `token` 值。 |
   | **组织**和 **Bucket** | 仅 v2 使用，须与实例配置一致。 |
   | **数据库名称** | 仅 v3 使用，填写创建实例时指定的数据库名。 |
   | **启用 TLS** | 使用 HTTPS 端点时启用。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**，将规则 ID 设为 `docs_timestream_influxdb_send`。
2. 输入以下规则 SQL。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **Amazon Timestream**，创建名为 `docs_timestream_influxdb_sink` 的动作，并选择前面创建的连接器。
4. 将**数据格式**设为 **Line Protocol**，将**时间精度**设为**毫秒**，输入以下模板。后缀 `i` 表示将 `precip` 存为整数。如需使用其他方式定义写入模板，请参阅[配置数据格式](#配置数据格式)。

   ```text
   sensor_data,device=${clientid},region=us-east temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

5. 创建 Sink，确认其出现在规则的动作输出中，然后保存规则。先验证基本写入，再按需调整备选动作和性能参数。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在的机器上执行以下命令。将 `MQTT_HOST` 设为客户端可访问的 EMQX 地址，并按监听器配置补充认证和 TLS 参数。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timestream-influxdb-001 -t t/1 -m '{"temp":"36.5","hum":"70","precip":"12"}'
```

### 验证 InfluxDB v2 写入结果

在 InfluxDB v2 界面中打开 **Data Explorer**，选择连接器使用的 Bucket 和 `sensor_data` measurement，筛选 `device=docs-timestream-influxdb-001`，并将时间范围设为包含本次测试。确认 `temp` 为 `36.5`、`hum` 为 `70`、`precip` 为 `12`。复测时更换测试客户端 ID 或读数，以区分新旧记录。

### 验证 InfluxDB v3 写入结果

InfluxDB v3 不提供用于数据浏览的 UI，需要使用 InfluxDB v3 SQL 查询 API 来验证数据是否成功写入。

将主机名和端口替换为实例的 v3 查询端点。如果实例使用私有 CA，请通过 `--cacert` 提供 CA 证书。

```bash
curl -G "https://<v3-query-host>:<port>/api/v3/query_sql" \
  --header "Authorization: Bearer <your-token>" \
  --data-urlencode "db=<your-database-name>" \
  --data-urlencode "q=SELECT * FROM sensor_data" \
  --data-urlencode "format=jsonl"
```

预期返回结果示例如下：

```json
{"temp":36.5,"hum":70,"precip":12,"device":"docs-timestream-influxdb-001","region":"us-east"}
```

成功的请求将以 JSONL 格式返回已写入的数据。

更多查询示例请参考 InfluxDB 官方文档：[API 文档](https://docs.influxdata.com/influxdb3/core/api/v3/#tag/Quick-start)。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点检查可达性、服务端点、凭据、TLS 证书及所需客户端库。 |
| 规则未匹配 | 确认消息发布到了当前 EMQX，规则已启用，并核对主题过滤器及客户端所在命名空间。 |
| 规则已匹配但写入失败 | 检查 Sink 错误、规则选出的字段、模板变量、数据类型和写入权限。 |
| Data Explorer 查不到记录 | 核对 InfluxDB 版本是否为 v2，并检查组织、Bucket、Token 权限和查询时间范围。 |

## 清理测试资源

停止测试发布端并停用测试规则。检查待处理请求及投递结果后再移除 Sink。确认其他动作和 Source 均未使用该连接器后，再移除连接器。删除规则不会删除已写入的数据。仅清理本次测试创建且无需保留的数据或对象。


## 配置数据格式

在**数据格式**中选择 `JSON` 或 `Line Protocol`，用于定义 EMQX 在将消息写入 AWS Timestream for InfluxDB 前，如何对数据进行序列化和转换。

### JSON

当您希望通过结构化配置来映射数据时，选择 `JSON` 格式。EMQX 会根据配置内容自动生成 InfluxDB Line Protocol 并写入数据库。

需要配置以下字段：

- **Measurement**

  指定写入 InfluxDB 的测量名称（measurement），例如 `sensor_data`。支持使用占位符，例如：

  - `${topic}`
  - `${payload.measurement}`

- **Timestamp**（可选）

  指定时间戳字段，可以是数值或占位符。如果不填写，EMQX 将使用服务器当前时间。

  示例：

  - `${timestamp}`
  - `${payload.ts}`

- **Fields**

  定义要写入的字段键值对。字段值支持常量或占位符，并可按照 InfluxDB Line Protocol 规则指定数据类型。

  示例：

  | 键     | 值                   |
  | ------ | -------------------- |
  | temp   | `${payload.temp}`    |
  | hum    | `${payload.hum}`     |
  | precip | `${payload.precip}i` |

  > 当字段数量较多时，可以点击**批量设置**，通过 CSV 文件一次性导入 Fields 配置，详见下方[批量设置](#批量设置)。

- **Tags**

  定义标签键值对。标签值必须为字符串类型，常用于索引和快速查询。

  示例：

  | 键     | 值            |
  | ------ | ------------- |
  | device | `${clientid}` |
  | region | `us-east`     |

### Line Protocol

当你希望完全控制最终写入 InfluxDB 的内容时，选择 `Line Protocol` 格式。

在**写语句**输入框中，直接填写符合 [InfluxDB Line Protocol](https://docs.influxdata.com/influxdb/v2.3/reference/syntax/line-protocol/) 语法的模板：

```
<measurement>[,<tag-key>=<tag-value>...] <field-key>=<field-value>[,<field-key>=<field-value>...] <timestamp>
```

示例：

```bash
sensor_data,device=${clientid},region=us-east temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
```

该示例中：

- `sensor_data` 为 measurement。
- `device`、`region` 为 tags。
- `temp`、`hum`、`precip` 为 fields。
- `${timestamp}` 为时间戳，占位符会在运行时替换。

::: tip

- 如希望输入带符号的整型值，请在占位符后添加 `i` 作为类型标识，例如 `${payload.int}i`。参见 [InfluxDB 1.8 写入整型值](https://docs.influxdata.com/influxdb/v1.8/write_protocols/line_protocol_reference/#write-the-field-value-1-as-an-integer-to-influxdb)。
- 对于 InfluxDB 2.x 中支持的无符号整型值，请在占位符后添加 `u` 作为类型标识，例如 `${payload.uint}u`。参见 [InfluxDB 2.6 无符号整型](https://docs.influxdata.com/influxdb/v2.6/reference/syntax/line-protocol/#uinteger)。

:::

### 批量设置

在 InfluxDB 中，一个数据条目通常包含数百个字段（Fields），这使得数据格式的设置变得具有挑战性。为了解决这个问题，EMQX 提供了批量设置字段的功能。

当通过 JSON 设置数据格式时，您可以使用批量设置功能，从 CSV 文件中导入字段的键值对。

1. 点击 **Fields** 表格中的**批量设置**按钮，打开**导入批量设置**弹窗。

2. 根据指引，先下载批量设置模板文件，然后在模板文件中填入 Fields 键值对，默认的模板文件内容如下：

   | Field  | Value              | Remarks (Optional)                                    |
   | ------ | ------------------ | ----------------------------------------------------- |
   | temp   | ${payload.temp}    |                                                       |
   | hum    | ${payload.hum}     |                                                       |
   | precip | ${payload.precip}i | 在字段值后追加 i，InfluxDB 则将该数值存储为整数类型。 |

     - **Field**: 字段键，支持常量或 ${var} 格式的占位符。
     - **Value**: 字段值，支持常量或占位符，可以按照行协议追加类型标识。
     - **Remarks**: 仅用于 CSV 文件内字段的备注，无法导入到 EMQX 中。

     注意，批量设置 CSV 文件中数据不能超过 2048 行。

3. 将填好的模板文件保存并上传到**导入批量设置**弹窗中，点击**导入**完成批量设置。

4. 导入完成后，您可以在 **Fields** 设置表格中进一步调整字段的键值对。

## 高级设置

在 Sink 的**高级设置**中调整以下参数。配置文件中，这些字段位于 `resource_opts` 下。

| 参数 | 配置项 | 默认值 | 说明 |
| --- | --- | --- | --- |
| 缓冲池大小 | `worker_pool_size` | `16` | 缓冲写入请求的工作进程数。 |
| 请求超期 | `request_ttl` | `45s` | 请求进入缓冲区后的最长有效时间。 |
| 健康检查间隔 | `health_check_interval` | `15s` | 两次健康检查之间的间隔。 |
| 最大缓冲队列大小 | `max_buffer_bytes` | `256MB` | 每个缓冲工作进程可缓存的数据上限。 |
| 批量大小 | `batch_size` | `1` | 单批最多包含的记录数。设为 `1` 时逐条发送。 |
| 请求模式 | `query_mode` | `async` | 同步（`sync`）或异步（`async`）请求。 |
| 飞行窗口 | `inflight_window` | `100` | 异步模式下同时等待响应的请求数上限。 |

有关同步和异步请求、缓冲、重试及备选动作，请参阅[投递与失败处理](delivery.md)。
