---
description: "使用 EMQX 规则和 Sink 将 MQTT 读数写入 TimescaleDB 超表。"
---

# 将 MQTT 数据写入 TimescaleDB

通过 EMQX 连接器和规则将 MQTT 读数写入 TimescaleDB 超表，然后查询数据库验证结果。

本示例适用于 EMQX Enterprise 6.3.1。建表、转换为超表和写入 MQTT 数据均已在 PostgreSQL 16.6 与 TimescaleDB 2.17.2 上验证。使用其他版本时，请先核对该版本的超表 API。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 每个 EMQX 节点均可访问数据库端口，并满足认证和 TLS 要求。连接器中的 `127.0.0.1` 指向 EMQX 进程或容器自身。只有共享网络命名空间的容器才能通过该地址相互访问。
- 准备 MQTTX CLI 等客户端，并确保有权向测试主题发布消息。以下命令使用本地明文监听器端口 `1883`，请根据部署调整地址、端口、认证和 TLS 选项。
- 使用单独的测试目标，或确认有权向现有数据库写入测试数据。使用管理员账号创建数据库对象，再使用应用账号建立连接。

<a id="1-prepare-the-destination"></a>

## 准备 TimescaleDB

使用托管服务时，在 Tiger Data 控制台创建服务，保存密码，并从服务概览获取数据库名称、主机、端口和用户名。通过 `psql` 使用带有 `sslmode=require` 的服务连接 URI 连接，再运行下方 SQL。使用自建部署时，请先安装并启动 TimescaleDB。

通过 PostgreSQL 客户端连接目标数据库（本例为 `tsdb`）。以数据库管理员身份运行以下语句，启用已安装的 TimescaleDB 扩展，创建数据表并将其转换为超表。

```sql
CREATE EXTENSION IF NOT EXISTS timescaledb;
CREATE TABLE sensor_data (
  time TIMESTAMPTZ NOT NULL,
  location TEXT NOT NULL,
  temperature DOUBLE PRECISION,
  humidity DOUBLE PRECISION
);
SELECT create_hypertable('sensor_data', 'time');
```

创建 EMQX 连接器前，查询并确认超表已经存在。

```sql
SELECT hypertable_schema, hypertable_name
FROM timescaledb_information.hypertables
WHERE hypertable_name = 'sensor_data';
```

使用默认 Schema 时，结果应包含 `public` 和 `sensor_data`。连接器账号需要具备该表的插入权限，可以使用独立于扩展安装账号的应用账号。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器** → **创建**。
2. 选择 **TimescaleDB**，将连接器命名为 `docs_timescaledb`。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **服务器地址** | TimescaleDB 的 SQL 端点及端口 |
   | **数据库名字** | `tsdb` |
   | **用户名**和**密码** | TimescaleDB 数据库账号的凭据 |
   | **启用 TLS** | 按服务端的连接要求配置。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**，将规则 ID 设为 `docs_timescaledb_send`。
2. 输入以下规则 SQL。

   ```sql
   SELECT
     payload.temp as temp,
     payload.humidity as humidity,
     payload.location as location
   FROM
       "t/#"
   ```

3. 点击**添加动作**，选择 **TimescaleDB**，创建名为 `docs_timescaledb_sink` 的动作，并选择前面创建的连接器。
4. 填写以下 SQL 模板。`time` 列使用数据库时钟。直接使用预处理语句占位符，省略引号和末尾分号。

   ```sql
   INSERT INTO
   sensor_data (time, location, temperature, humidity)
    VALUES
     (NOW(), ${location}, ${temp}, ${humidity})
   ```

5. 创建 Sink，确认其出现在规则的动作输出中，然后保存规则。先验证基本写入，再按需调整备选动作和性能参数。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在的机器上执行以下命令。将 `MQTT_HOST` 设置为客户端可访问的 EMQX 地址，并按监听器配置补充认证和 TLS 参数。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timescaledb-001 -t t/1 -m '{"temp":24,"humidity":30,"location":"docs-timescaledb-001"}'
```

在数据库客户端中查询写入的记录。

```sql
SELECT * FROM sensor_data WHERE location = 'docs-timescaledb-001' ORDER BY time DESC;
```

确认结果中 `temperature` 为 `24`、`humidity` 为 `30`。复测时更换测试标记，例如为 `location` 使用不同的值，避免将历史记录误认为本次写入。规则和 Sink 指标可用于排查，写入结果以数据库查询为准。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点检查可达性，并检查端点、凭据、TLS 证书和所需客户端库。 |
| 规则未匹配 | 确认消息发布到了当前 EMQX，规则已启用，并核对主题过滤器和客户端所在命名空间。 |
| 规则已匹配但 Sink 写入失败 | 查看 Sink 错误，核对 SQL 选出的字段、模板变量、表名、字段类型和账号权限。 |
| 查询未找到记录 | 确认连接到 `tsdb` 并查询 `public.sensor_data`。按时间查询时，注意 `NOW()` 使用数据库的写入时间。 |

## 清理测试资源

停止测试发布端并停用测试规则。移除 Sink 前，检查待处理请求和投递结果。确认没有其他动作或 Source 使用该连接器后再移除它。删除规则不会删除已写入的记录。仅清理本次测试创建且无需保留的数据或对象。

## 配置选项和投递行为

示例中的 `NOW()` 记录写入时间。如需记录设备采样时间，请以设备上报的时间字段为准。连接托管服务时，使用服务提供的端点、端口、凭据和 TLS 设置。托管服务的默认账号由服务配置决定。

有关确认时机、重试、重复投递、缓冲和备选动作，请参阅[投递与失败处理](delivery.md)。根据实际负载和投递要求选择生产配置。
