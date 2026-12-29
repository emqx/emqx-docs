---
description: "将 MQTT 消息写入 TDengine 表，并查询写入结果。"
---

# 将 MQTT 数据写入 TDengine

通过规则和 Sink 将 MQTT 消息写入 TDengine。发布一条测试消息后，在目标表中查询写入结果。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点都能访问 TDengine 端点，并满足端口、认证和 TLS 要求。连接器中的 `127.0.0.1` 指向 EMQX 进程或容器自身。
- 准备 MQTTX CLI 等客户端，并确保可以向测试主题发布消息。示例使用本地明文监听器端口 `1883`，请按实际部署调整地址、端口、认证和 TLS 参数。
- 准备专用测试库，或确认有权在现有库中添加测试数据。用管理账号建表，再为连接器配置有相应写入权限的应用账号。

<a id="1-prepare-the-destination"></a>

## 准备目标库

准备 EMQX 可访问的 TDengine HTTP 端点。执行 `CREATE DATABASE mqtt;` 和 `USE mqtt;` 创建并选中数据库。自建实例使用 `taos` 客户端，TDengine Cloud 实例使用控制台的 **Explorer**。

![在 TDengine Cloud 的 Explorer 中创建并选中 mqtt 数据库](./assets/tdengine_cloud_create_db.jpg)

然后执行以下建表语句。

```sql
CREATE TABLE t_mqtt_msg (
    ts timestamp,
    msgid NCHAR(64),
    mqtt_topic NCHAR(255),
    qos TINYINT,
    payload BINARY(1024),
    arrived timestamp
  );
```

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器** > **创建**。
2. 选择 **TDengine**，将连接器命名为 `docs_tdengine`。
3. 按部署方式填写连接参数。

   :::: tabs

   ::: tab 自建 TDengine

   | 字段 | 值 |
   | --- | --- |
   | **服务器地址** | TDengine HTTP 端点，例如 `http://127.0.0.1:6041` |
   | **数据库名称** | `mqtt` |
   | **用户名**和**密码** | 自建实例的凭据 |
   | **Token** | 留空 |

   :::

   ::: tab TDengine Cloud

   在 TDengine Cloud 控制台中选择实例，打开 **Programming** > **REST API**，复制连接 URL 和 Token。

   | 字段 | 值 |
   | --- | --- |
   | **服务器地址** | 控制台提供的 `TDENGINE_CLOUD_URL` |
   | **数据库名称** | `mqtt` |
   | **用户名**和**密码** | 均留空 |
   | **Token** | 控制台提供的 `TDENGINE_CLOUD_TOKEN` |

   :::

   ::::

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重试。
5. 测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

从 EMQX 6.3.3 起，连接 HTTPS 端点时可使用**启用 TLS**配置[出站 TLS](../tls/index.md#出站-tls)。服务端证书验证默认开启。如果端点使用私有 CA，请提供签发 CA。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** > **规则** > **创建**，将**规则 ID** 设为 `docs_tdengine_send`。
2. 输入以下规则 SQL，为每条记录生成毫秒时间戳。

   ```sql
   SELECT
     *,
     now_timestamp('millisecond')  as ts
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **TDengine**，创建名为 `docs_tdengine_sink` 的 Sink，并选择上一步创建的连接器。
4. 在 **SQL 模板**中填入以下插入语句。复用现有模板前，请核对当前 EMQX 版本支持的语法。

   ```sql
   INSERT INTO t_mqtt_msg(ts, msgid, mqtt_topic, qos, payload, arrived)
       VALUES (${ts}, '${id}', '${topic}', ${qos}, '${payload}', ${timestamp})
   ```

5. 创建 Sink，确认它出现在规则的**动作输出**中，然后保存规则。先验证基本写入，再按需配置备选动作和性能参数。

### SQL 模板兼容性

从 EMQX 6.3.1 起，EMQX 在创建 Sink 时解析 SQL 模板，按占位符所在的 SQL 上下文转义替换值，并拒绝不支持的语法。模板须为单条 TDengine `INSERT` 语句，支持通过 `VALUES` 写入多张表，也支持 `USING ... TAGS` 子句。未加引号或使用反引号包围的目标表名可以包含占位符，例如 `test_${clientid}`。EMQX 会将替换后的完整表名作为一个带引号的标识符输出。模板不支持 SQL 注释、`FILE` 输入或附加语句。

在 EMQX 6.3.0 中，字符串占位符须放在 SQL 字符串字面量内。从 6.3.1 起，占位符可作为完整值，也可放在字符串字面量内。

升级前，请检查旧模板是否符合上述限制。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在的机器上执行以下命令。将 `MQTT_HOST` 设为客户端可访问的 EMQX 地址，并根据监听器配置补充认证和 TLS 参数。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-tdengine-001 -t t/1 -m '{"sample_id":"docs-tdengine-001","msg":"hello TDengine"}'
```

在 `taos` 或 TDengine Cloud 的 **Explorer** 中选择数据库 `mqtt`，然后执行查询。

```sql
SELECT * FROM t_mqtt_msg WHERE mqtt_topic = 't/1';
```

确认新记录的 `payload` 包含 `docs-tdengine-001`，且时间戳属于本次测试。复测时更换测试标识或测试值，以区分新旧记录。如果查询不到记录，可以查看 EMQX 的规则和 Sink 计数定位问题。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试端点是否可达，并检查认证、TLS 证书及运行环境所需的库。 |
| 规则未匹配 | 确认消息已发布到此 EMQX，规则已启用，主题过滤器和命名空间与发布客户端相符。 |
| 规则已匹配但写入失败 | 查看 Sink 错误，核对规则输出字段、模板占位符、表名、字段类型和写入权限。 |
| 目标表查不到记录 | 核对数据库 `mqtt`、记录时间戳，以及凭据是否与自建实例或云实例匹配。 |

## 清理测试资源

停止测试发布端并停用测试规则。移除 Sink 前检查待处理请求和投递结果，确认连接器没有被其他动作或 Source 使用后再移除。仅清理本次测试创建且无需保留的数据或数据库对象。删除规则后，已写入的记录仍会保留。

## 配置选项和投递行为

写入模板使用连接器配置的数据库。主时间戳用于区分记录，设计表结构时应考虑多条记录使用同一时间戳的情况。关于确认时机、重试、重复投递、缓冲和备选动作，请参阅[投递与失败处理](delivery.md)。

如果规则可能缺少模板引用的字段，可启用**未定义变量作为 NULL**（`undefined_vars_as_null`），使缺失值按 SQL `NULL` 处理。此选项默认关闭，缺失值可能以字符串 `undefined` 写入。启用前，请确认目标列允许写入 `NULL`。

### 从 CSV 导入 SQL 模板字段

1. 点击 **SQL 模板**下方的**批量设置**，下载 CSV 模板。
2. 在 `Field` 和 `Value` 中填写常量或占位符。对于字符串值，将 `Char Value` 设为 `TRUE` 或 `1`，由 EMQX 在生成 SQL 时添加引号。其他值使用 `FALSE` 或 `0`。CSV 最多可包含 2048 行数据，导入时会跳过可选的 `Remarks` 列。
3. 上传文件并点击**导入**，核对生成的 SQL 和目标表名。

### 记录客户端上下线事件

如需记录客户端连接和断开事件，请使用独立的规则和 Sink。先在同一数据库中创建事件表，然后复用前面创建的连接器。

```sql
CREATE TABLE emqx_client_events (
    ts timestamp,
    clientid VARCHAR(255),
    event VARCHAR(255)
  );
```

使用以下规则 SQL。

```sql
SELECT
      *,
      now_timestamp('millisecond')  as ts
    FROM
      "$events/client/connected", "$events/client/disconnected"
```

使用以下 Sink SQL 模板。

```sql
INSERT INTO emqx_client_events(ts, clientid, event) VALUES (
      ${ts},
      '${clientid}',
      '${event}'
    )
```

保存规则后，连接并断开一个测试 MQTT 客户端，然后按该客户端 ID 查询事件表。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-tdengine-001';
```

确认返回 `client.connected` 和 `client.disconnected` 事件，且时间戳与本次测试相符。如果复用了客户端 ID，查询结果可能包含历史事件。新规则使用带斜杠的事件主题，旧版下划线别名仍可用于兼容现有规则。
