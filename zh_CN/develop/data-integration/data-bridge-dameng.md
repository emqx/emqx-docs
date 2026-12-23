---
description: "使用 EMQX 规则和达梦 Sink 将 MQTT 消息写入达梦数据库（DM8）。"
---

# 将 MQTT 数据写入达梦数据库

使用 EMQX 规则和达梦 Sink 将 MQTT 消息写入[达梦数据库（DM8）](https://www.dameng.com/)。

[规则引擎](rules.md)从主题 `docs/dameng` 的消息中选取字段，Sink 通过 ODBC 将这些字段写入 `SYSDBA.t_mqtt_msg`。您还可以通过规则 SQL 在写入前转换数据。发布两条测试消息后，查询目标表，验证两条记录是否都已写入。

## 前提条件

使用 EMQX Enterprise 7.0 或更高版本，确保有权在 Dashboard 中管理连接器和规则。
安装 `mosquitto_pub`。示例通过 `127.0.0.1:1883` 免认证向 `docs/dameng` 发布消息。请根据部署环境调整地址和认证信息。
准备 DM8 客户端和每个 EMQX 节点都能访问的 DM8 实例。本例使用 `SYSDBA` 测试。生产环境请使用有权读取列信息并插入记录的专用账号，并根据实际情况统一替换 SQL 示例中的模式名。

## 安装并配置 ODBC 驱动

在每个 EMQX 节点上安装 unixODBC 和达梦 ODBC 驱动，在 `/etc/odbcinst.ini` 中注册驱动。请根据安装位置调整驱动路径。

```ini
[DM8 ODBC DRIVER]
Description = ODBC DRIVER FOR DM8
Driver = /opt/dmdbms/bin/libdodbc.so
```

检查配置文件路径和驱动注册信息。Erlang/OTP 的 `odbcserver` 进程从 `/etc/` 读取配置。如果文件位于 `/usr/local/etc/`，请在 `/etc/` 下创建指向相应文件的符号链接。

```bash
odbcinst -j
odbcinst -q -d -n "DM8 ODBC DRIVER"
```

## 准备目标数据库

在 DM8 客户端中，使用有权在 `SYSDBA` 模式下建表的账号执行以下 SQL。创建 Sink 时 EMQX 会检查列类型，因此请先创建目标表。

```sql
CREATE TABLE SYSDBA.t_mqtt_msg (
    msgid VARCHAR(64),
    topic VARCHAR(255),
    qos INTEGER,
    payload VARCHAR(1024)
);
```

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器**。如果列表为空，选择**达梦数据库**。如果已有连接器，点击**创建**，选择**达梦数据库**，再点击**下一步**。
2. 在**配置信息**中填写以下字段。请根据实际环境填写 DM8 的服务器地址、监听端口和登录凭据。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `dameng` |
   | **ODBC DSN** | 留空，直接指定服务器地址。 |
   | **服务器地址** | `192.168.1.10` |
   | **服务器端口** | 本例使用 `5237`，默认值为 `5236`。 |
   | **ODBC 驱动** | `DM8 ODBC DRIVER` |
   | **用户名** | `SYSDBA` |
   | **密码** | DM8 账号的密码 |
   | **字符集** | `utf8` |

   如果 DM8 要求提供证书文件，请在 **SSL 证书目录**中填写各 EMQX 节点上的证书目录路径。如果客户端私钥已加密，请在 **SSL 证书密码**中填写私钥密码。

3. 展开**高级设置**，将**健康检查间隔**从默认的 15 秒调整为 20 秒。
4. 点击**测试连接**。测试通过后，点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器 `dameng` 的状态为已连接。

## 创建规则和 Sink

1. 进入**集成** > **规则** > **创建**，将规则 ID 设为 `write_to_dameng`，在 **SQL 编辑器**中输入以下语句。

   ```sql
   SELECT id, topic, qos, payload
   FROM "docs/dameng"
   ```

2. 点击**添加动作**，将**动作类型**设为**达梦数据库**，在**动作**中保留**创建动作**。
3. 在**名称**中输入 `dameng`，在**连接器**中选择刚创建的 `dameng`。保持**未定义变量作为 NULL** 关闭。
4. 在 **SQL 模板**中，将默认表名替换为 `SYSDBA.t_mqtt_msg`。模板将规则输出的 `id` 写入 `msgid` 列，其余字段写入同名列。不要给占位符加引号。

   ```sql
   INSERT INTO SYSDBA.t_mqtt_msg(msgid, topic, qos, payload)
   VALUES (${id}, ${topic}, ${qos}, ${payload})
   ```

5. 展开**高级设置**，将**请求模式**从默认的异步（`async`）改为同步（`sync`）。
6. 点击**测试连接**。测试通过后，点击**创建**。返回规则页面，确认动作已添加，再点击**保存**。

## 发布并验证

以 QoS 0 发布两条消息，使用不同的消息体区分这两次写入。

```bash
mosquitto_pub -h 127.0.0.1 -p 1883 -t docs/dameng -q 0 -m 'dm8-001'
mosquitto_pub -h 127.0.0.1 -p 1883 -t docs/dameng -q 0 -m 'dm8-002'
```

在 DM8 客户端中查询连接器所连接的实例。

```sql
SELECT msgid, topic, qos, payload
FROM SYSDBA.t_mqtt_msg
WHERE topic = 'docs/dameng' AND payload IN ('dm8-001', 'dm8-002')
ORDER BY payload;
```

确认 `dm8-001` 和 `dm8-002` 各对应一条记录，消息 ID 不同，主题均为 `docs/dameng`，QoS 均为 `0`。每次投递都会插入新记录。复测时，请同步更换发布命令和查询条件中的消息体。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 检查每个节点的驱动注册信息、服务器地址、端口和凭据。 |
| 规则未匹配 | 确认规则已启用，客户端向正确的 MQTT 服务器发布消息，主题为 `docs/dameng`。 |
| 规则匹配但写入失败 | 检查目标表权限、列类型和模板引用的规则输出字段。 |
| 查询结果为空 | 等待批量写入完成后重试，并核对实例、模式和消息体筛选条件。 |

## 清理测试资源

在 Dashboard 中删除测试规则 `write_to_dameng`，再依次删除 Sink `dameng` 和连接器 `dameng`。保留其他集成仍在使用的资源。仅当 `SYSDBA.t_mqtt_msg` 是本次测试专用表且无需保留数据时，才可删除该表。

## 配置选项和投递行为

### 连接设置

| 参数 | 说明 |
| --- | --- |
| `server` | DM8 主机（`host` 或 `host:port`）。未设置 `dsn` 时必填。 |
| `port` | DM8 端口，默认 `5236`；仅在 `server` 未携带端口时使用。设置 `dsn` 后忽略。 |
| `username` / `password` | 登录凭据。未设置 `dsn` 时用户名默认为 `SYSDBA`；使用 `dsn` 时可省略，以使用 DSN 中的凭据。 |
| `driver` | ODBC 驱动名（如 `DM8 ODBC DRIVER`，需 `/etc/odbcinst.ini` 已配置）或驱动 `.so` 绝对路径（如 `/opt/dmdbms/bin/libdodbc.so`）。 |
| `dsn` | 可选，使用 `odbc.ini` 中的 DSN。优先于 `server`、`port`、`driver` 和 `charset`。 |
| `charset` | 字符集（透传给 `Charset=`，如 `utf8`）。 |
| `pool_size` | 连接池大小，默认 `8`。 |

连接器没有 `database` 参数。使用 `server`/`port` 或 `dsn` 选择 DM8 实例，并在 INSERT 模板中使用带 schema 的表名。

如需使用 DSN，请在每个节点的 `/etc/odbc.ini` 中添加以下配置并限制文件访问权限。用户名或密码含分号时，请使用这种方式。

```ini
[dm8]
Description = DM ODBC DSN
Driver = DM8 ODBC DRIVER
SERVER = 192.168.1.10
UID = SYSDBA
PWD = your-password
TCP_PORT = 5237
```

运行 `isql dm8`，确认执行 `SELECT 1;` 返回 `1`。在 Dashboard 的连接器配置中，将 **ODBC DSN** 设为 `dm8`。如需使用 DSN 中的凭据，请将**用户名**和**密码**留空。

### SQL 模板兼容性

本版本的动作模板仅支持 `INSERT INTO ... (columns) VALUES (...)`。模板必须显式列出目标列，并在 `VALUES` 中为每列提供一个 `${...}` 占位符。表名和列名必须为静态名称，SQL 关键字不区分大小写。

创建或更新动作时，`SELECT`、`UPDATE`、`DELETE`、`MERGE` 及其他语句类型会被拒绝，错误信息为 `Only INSERT statements are supported`。同样不支持 `INSERT ... SELECT`、多条语句和 `ON` 子句。

单条和批量写入均将消息值作为独立参数绑定到 SQL。引号、反斜杠以及类似 SQL 的载荷内容都会作为数据处理，从而防止通过消息值进行 SQL 注入。

此限制仅针对达梦动作的 SQL 模板。规则引擎仍然使用 `SELECT` 筛选 MQTT 消息，连接器也会使用固定的 `SELECT 1` 检查连接状态。数据库管理和数据查询可以直接在数据库客户端执行。

支持字符、数值、布尔和时间戳列。创建动作时会拒绝二进制、CLOB/NCLOB 和 interval 列；写入时会拒绝超出列大小的值，以及包含 NUL 字节的字符值。二进制数据可先编码为 Base64 等文本，再写入支持的字符列。

### 批量写入和缺失字段

| 参数 | 说明 |
| --- | --- |
| `sql` | 仅接受 `INSERT` SQL 模板。必须显式列出目标列，并在 `VALUES` 中使用 `${...}` 占位符。创建动作时检查目标列类型。 |
| `undefined_vars_as_null` | 为 `true` 时，未匹配到的变量按 `null` 写入；为 `false`（默认）时，未匹配变量按错误处理。 |
| `resource_opts.batch_size` | 批量行数，默认 `100`。 |
| `resource_opts.batch_time` | 批量聚合时间，默认 `100ms`。 |

批量写入可以在一次请求中写入多行数据，从而减少与 DM8 之间的网络往返次数。单条和批量写入都使用 `odbc:param_query`。同一批次中每行的列数必须一致。无需手动转义消息值。

如需记录客户端事件，请另建规则，选择[事件字段](rule-sql-events-and-fields.md)，并根据规则输出配置 Sink 模板。

如需通过 API 管理连接器、规则和 Sink（动作），请参阅 [REST API](../../guides/api.md)。在当前 EMQX Dashboard 地址后追加 `/api-spec.html`，即可查看对应版本的接口和参数。
