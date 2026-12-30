---
description: "通过 InfluxDB 行协议将 MQTT 读数写入 Datalayers，并查询写入结果。"
---

# 将 MQTT 数据写入 Datalayers

创建连接器和规则，通过 InfluxDB 行协议将 MQTT 读数写入 Datalayers。发布测试消息后，查询目标数据库验证结果。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 每个 EMQX 节点均可访问 Datalayers 端点，并满足认证和 TLS 要求。连接器中的 `127.0.0.1` 指向 EMQX 进程或容器本身。只有共享网络命名空间的容器才能通过该地址相互访问。
- 准备 MQTTX CLI 等客户端，并确保客户端有权向测试主题发布消息。示例使用本地明文监听器端口 `1883`，请根据部署调整地址、端口、认证和 TLS 选项。
- 准备专用测试库，或确认有权向现有数据库写入测试记录。使用管理员账号创建数据库，再使用应用账号建立连接。

<a id="1-prepare-the-destination"></a>

## 准备 Datalayers

如需启动测试实例，请参阅 [Datalayers 的 Docker 安装指南](https://docs.datalayers.cn/datalayers/latest/getting-started/docker.html)。服务就绪后，进入容器并登录 Datalayers CLI。如果容器名不是 `datalayers`，请替换为实际名称。将 `<password>` 替换为你的测试账号密码。

```bash
docker exec -it datalayers bash
dlsql -u admin -p '<password>'
```

在 Datalayers CLI 中创建数据库 `mqtt`。

```sql
CREATE DATABASE mqtt;
```

本例使用 HTTP 端点的 InfluxDB 行协议（示例端口为 `8361`），写入时会自动创建表。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器** → **创建**。
2. 选择 **Datalayers**，将连接器命名为 `docs_datalayers`。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **驱动类型** | `InfluxDB 行协议` |
   | **服务器地址** | Datalayers 的 HTTP 端点，例如 `127.0.0.1:8361` |
   | **数据库名字** | `mqtt` |
   | **用户名**和**密码** | Datalayers 账号的凭据 |
   | **启用 TLS** | 按服务端的连接要求配置。 |

   **Arrow Flight SQL** 是实验性功能，请先在测试环境中评估。使用该驱动时，**启用预处理语句**（`enable_prepared`）默认开启。

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**，将规则 ID 设为 `docs_datalayers_send`。
2. 输入以下规则 SQL。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **Datalayers**，创建名为 `docs_datalayers_sink` 的动作，并选择前面创建的连接器。
4. 选择使用 **InfluxDB 行协议**驱动的 Sink，将数据格式设为 **Line Protocol**，时间精度设为**毫秒**，填写以下模板。

   ```text
   devices,clientid=${clientid} temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   模板中的 `devices` 是 Measurement（目标表名），`clientid` 是标签键，`temp`、`hum` 和 `precip` 是字段键，最后的 `${timestamp}` 是毫秒时间戳。键和值可使用常量，也可使用引用规则输出的占位符。`${payload.precip}` 后的 `i` 表示将该值写为有符号整数。Datalayers 支持 InfluxDB v1 行协议语法，具体格式请参阅 [InfluxDB v1 行协议参考](https://docs.influxdata.com/influxdb/v1/write_protocols/line_protocol_reference/)。

5. 创建 Sink，确认其出现在规则的动作输出中，然后保存规则。先验证基本写入，再按需调整备选动作和性能参数。

### 使用 CSV 批量设置字段

CSV 导入适用于使用 **InfluxDB 行协议**驱动且数据格式为 **JSON** 的 Sink。在 JSON 编辑器中填写 Measurement、Fields、Timestamp 和 Tags。字段键和值支持常量或占位符，字段值也可以使用行协议类型后缀，例如 `${payload.precip}i`。

以下 JSON 编辑器设置与上面的行协议模板等价。时间精度仍设为**毫秒**。

| 区域 | 配置 |
| --- | --- |
| **Measurement** | `devices` |
| **Fields** | `temp` = `${payload.temp}`、`hum` = `${payload.hum}`、`precip` = `${payload.precip}i`。后缀 `i` 将降水量存为整数。 |
| **Timestamp** | `${timestamp}` |
| **Tags** | `clientid` = `${clientid}` |

1. 在 **Fields** 表中点击**批量设置**，下载 CSV 模板。
2. 填写 **Field** 和 **Value** 两列。**Remarks** 仅用于备注，导入时会忽略。每个 CSV 文件最多包含 2048 行数据。
3. 上传文件并点击**导入**。在 **Fields** 表中检查导入结果，并按需修改键值对。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在的机器上执行以下命令。将 `MQTT_HOST` 设为客户端可访问的 EMQX 地址，并按监听器配置补充认证和 TLS 参数。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-001 -t t/1 -m '{"temp":"23.5","hum":"62","precip":2}'
```

在 Datalayers CLI 中查询写入的记录。

```sql
USE mqtt;
SELECT * FROM devices WHERE clientid = 'docs-datalayers-001';
```

确认该客户端对应的结果中 `temp` 为 `23.5`、`hum` 为 `62`、`precip` 为 `2`。复测时更换客户端 ID 或读数，以区分新旧记录。规则和 Sink 指标可辅助排查，写入结果以数据库查询为准。

## 使用 Arrow Flight SQL 写入数据

如果需要用 SQL 将字段写入预先创建的表，可使用 Arrow Flight SQL 驱动。请在测试环境中评估这一实验性功能。

### Arrow Flight 的 TLS 要求

从 EMQX 6.3.3 起，为 Arrow Flight 启用 TLS 时，请按以下要求配置。

- 保持 **验证服务器证书**开启。默认值为 `verify_peer`，Arrow Flight 会拒绝 `verify_none`。
- 默认设置 `cacertfile = "system_default"` 使用 `node.trusted_certs` 选定的 CA 信任库。如果信任库中没有签发服务端证书的 CA，请在 **CA Cert**中提供相应的 PEM 证书。
- **证书来源**选择**手动输入**，**TLS Cert** 和 **TLS Key**留空。Arrow Flight 不支持客户端证书、客户端私钥和托管证书包。
- 保持 SNI 开启。证书必须与连接器的主机名或显式配置的 SNI 名称匹配。

以上要求适用于 Arrow Flight。InfluxDB 行协议驱动的 TLS 行为保持不变。

### 添加 Arrow Flight SQL Sink

以下步骤沿用 `mqtt` 数据库，并为 Arrow Flight SQL 单独创建规则和 Sink。

1. 在 Datalayers CLI 中执行以下 SQL。示例表的保留时间为 14 天。

   ```sql
   CREATE TABLE IF NOT EXISTS `t_mqtt_msg` (
        time TIMESTAMP(3) NOT NULL,
        msgid STRING NOT NULL,
        sender STRING NOT NULL,
        topic STRING NOT NULL,
        qos INT8 NOT NULL,
        payload STRING,
        arrived TIMESTAMP(3) NOT NULL,
        timestamp key(time)
    ) PARTITION BY HASH (msgid, sender) PARTITIONS 1
    ENGINE = TimeSeries WITH (ttl = '14d');
   ```

2. 创建另一个 Datalayers 连接器，将驱动设为 **Arrow Flight**，填写 gRPC 端点（示例端口为 `8360`）和数据库 `mqtt`。保留**启用预处理语句**。启用 TLS 时，参阅[Arrow Flight 的 TLS 要求](#arrow-flight-的-tls-要求)。
3. 创建单独的规则，使用 `SELECT * FROM "docs/datalayers/arrow"`。此主题不匹配行协议规则的 `t/#`。
4. 添加 Datalayers 动作，选择使用 Arrow Flight 的连接器。填写以下 SQL 模板。请勿给占位符加引号，也不要在语句末尾加分号。每个占位符都须对应规则选出的字段。

   ```sql
   insert into t_mqtt_msg(time, msgid, sender, topic, qos, payload, arrived) values (${timestamp}, ${id}, ${clientid}, ${topic}, ${qos}, ${payload}, ${timestamp})
   ```

5. 保存规则。如果在新的终端执行测试，请先按[行协议验证步骤](#发布并验证)设置 `MQTT_HOST`，并按监听器配置补充认证和 TLS 参数。发布一条测试消息。

   ```bash
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-arrow-001 \
     -t docs/datalayers/arrow -m 'docs-datalayers-arrow-001'
   ```

6. 在 Datalayers CLI 中查询记录。

   ```sql
   USE mqtt;
   SELECT sender, topic, payload FROM t_mqtt_msg
   WHERE sender = 'docs-datalayers-arrow-001'
     AND payload = 'docs-datalayers-arrow-001';
   ```

   确认结果包含一条本次写入的记录，`sender` 和 `payload` 均为 `docs-datalayers-arrow-001`，`topic` 为 `docs/datalayers/arrow`。如果结果为空，请稍等后重试。复测时更换客户端 ID 和消息体，并相应更新查询条件。

跨库写入时，请在模板中明确指定目标数据库。连接器仍会检查其配置的数据库是否存在。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点检查可达性，再核对端点、凭据、TLS 证书和所需客户端库。 |
| 规则未匹配 | 确认消息发布到了当前 EMQX，规则已启用，并核对主题过滤器和客户端所在命名空间。 |
| 规则已匹配但 Sink 写入失败 | 查看 Sink 错误，核对规则输出字段、模板变量、表名、字段类型和账号权限。 |
| 驱动配置不匹配 | 行协议使用 HTTP 端点和行协议模板。使用 Arrow Flight SQL 时，检查其 gRPC 端点和 SQL 模板。 |

## 清理测试资源

停止测试发布端并停用测试规则。移除 Sink 前，检查待处理请求和投递结果。确认没有其他动作或 Source 使用该连接器后再移除它。删除规则不会删除已写入的数据。仅清理本次测试创建且无需保留的数据或对象。

## 高级设置和投递行为

下表列出 EMQX 6.3 中 Datalayers Sink 常用的高级参数。配置文件中使用 `resource_opts` 下的字段。

| 参数 | 配置项 | 6.3 默认值 | 说明 |
| --- | --- | --- | --- |
| 缓冲池大小 | `worker_pool_size` | `16` | 用于处理写入请求的缓冲工作进程数。 |
| 请求超期 | `request_ttl` | `45s` | 从请求进入缓冲区起，到收到响应前允许的最长时间。 |
| 健康检查间隔 | `health_check_interval` | `15s` | 两次健康检查之间的间隔。 |
| 最大缓冲队列大小 | `max_buffer_bytes` | `256MB` | 每个缓冲工作进程可缓存的数据上限。 |
| 批量大小 | `batch_size` | `100` | 单次写入的最大记录数。设为 `1` 时逐条写入。 |
| 请求模式 | `query_mode` | `async` | 可选同步或异步。异步模式下，发布端可能在数据写入前收到 MQTT 确认。 |
| 飞行窗口 | `inflight_window` | `100` | 异步模式下同时等待响应的请求数上限。 |

有关参数之间的关系和调优方法，参阅[批量写入](delivery.md#批量写入)、[缓冲和过期](delivery.md#缓冲和过期)及[同步请求和异步请求](delivery.md#同步请求和异步请求)。
