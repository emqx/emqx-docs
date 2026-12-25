---
description: "通过安装了 ODBC 驱动的 EMQX 将 MQTT 消息体写入 Microsoft SQL Server。"
---

# 将 MQTT 数据写入 Microsoft SQL Server

配置 EMQX 的 ODBC 驱动、连接器和规则，将 MQTT 消息体写入 SQL Server，再查询目标表确认结果。

本例适用于 EMQX Enterprise 6.3.1。普通消息写入、客户端事件和 Unicode 示例已在 FreeTDS 1.3.17 和 SQL Server 2022 CU15 上验证。验证时使用原生 ARM64 EMQX 和通过模拟运行的 x86 SQL Server 容器。Microsoft 的生产支持范围以其部署要求为准。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 每个 EMQX 节点均可访问 SQL Server 端口，并满足认证和 TLS 要求。连接器中的 `127.0.0.1` 指向 EMQX 进程或容器自身。只有共享网络命名空间的容器才能通过该地址相互访问。
- 准备 MQTTX CLI 等客户端，并确保有权向测试主题发布消息。以下示例使用本地明文监听器端口 `1883`，请按实际部署调整地址、端口、认证和 TLS 参数。
- 使用单独的测试目标，或确认有权写入测试数据。通过管理员账号创建数据库对象，再由应用账号连接。

<a id="1-prepare-the-destination"></a>

## 准备 SQL Server 和 ODBC 驱动

在每个节点的 EMQX 运行环境中安装 Microsoft ODBC Driver 18 或 FreeTDS。使用容器部署时，应将驱动安装在容器镜像内。在 `odbcinst.ini` 中将驱动注册为区分大小写的 `ms-sql`，也可以选用其他名称，但连接器字段必须与注册名称一致。EMQX 镜像未预装 Microsoft ODBC Driver 18。安装前请查阅驱动许可和 [Microsoft 安装说明](https://learn.microsoft.com/en-us/sql/connect/odbc/linux-mac/installing-the-microsoft-odbc-driver-for-sql-server)。

请选择 Microsoft 支持的 SQL Server 主机。其 Linux 容器要求 Intel 或 AMD x86-64 Linux 主机。[Microsoft 的支持范围](https://learn.microsoft.com/en-us/sql/linux/sql-server-linux-docker-container-deployment)不包括 Rosetta、QEMU 等模拟环境。ODBC 客户端驱动须匹配 EMQX 进程的架构，数据库服务器可使用不同架构。

扩展官方 EMQX 6.3.1 容器时，先检查基础镜像。加固后的 Debian 运行镜像不含包管理器，也没有 `root` 用户条目。请在兼容的构建阶段提供 ODBC 驱动和依赖，或使用受支持的软件包部署方式安装驱动。旧版示例中使用 `USER root` 和 `apt-get` 的 Dockerfile 需要根据当前镜像调整。

通过 SQL Server 客户端连接测试数据库，创建消息表。

```sql
CREATE TABLE dbo.t_mqtt_msg (id int PRIMARY KEY IDENTITY(1000000001,1) NOT NULL,
                             msgid   VARCHAR(64) NULL,
                             topic   VARCHAR(100) NULL,
                             qos     tinyint NOT NULL DEFAULT 0,
                             payload VARCHAR(100) NULL,
                             arrived DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP);
GO
```

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器** → **创建**。
2. 选择 **Microsoft SQL Server**，将连接器命名为 `docs_sqlserver`。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **服务器地址** | SQL Server 主机名和明确的端口。命名实例也需要填写端口。 |
   | **数据库名称** | 包含 `dbo.t_mqtt_msg` 的数据库 |
   | **用户名**和**密码** | SQL Server 应用账号的凭据 |
   | **SQL Server 驱动名称** | `ms-sql`，与安装时注册的名称一致。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**，将规则 ID 设为 `docs_sqlserver_send`。
2. 输入以下规则 SQL。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **Microsoft SQL Server**，创建名为 `docs_sqlserver_sink` 的动作，并选择前面创建的连接器。
4. 输入以下 **SQL 模板**。本例使用普通文本，使用中日韩字符或表情符号时可参照[存储 Unicode 消息体](#存储-unicode-消息体)。

   ```sql
   INSERT INTO dbo.t_mqtt_msg(msgid, topic, qos, payload)
   VALUES (${id}, ${topic}, ${qos}, ${payload})
   ```

5. 创建 Sink，确认其出现在规则的动作输出中，然后保存规则。先验证基本写入，再按需调整备选动作和性能参数。

### SQL 模板兼容性

从 EMQX 6.3.1 起，EMQX 会在创建 Sink 时解析 SQL 模板，根据占位符所在的 SQL 上下文转义其值，并拒绝不支持的语法。模板须为单条 SQL Server `INSERT INTO ... VALUES` 语句，且只在模板中配置一行。占位符可以出现在值的位置或字符串字面量中。模板不支持 SQL 注释、额外的语句、多行值，或在标识符中使用占位符。

校验可能会拒绝旧版本曾接受的模板。请在升级前修订不兼容的模板。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在的机器上执行以下命令。将 `MQTT_HOST` 设为客户端可访问的 EMQX 地址，并按监听器配置补充认证和 TLS 参数。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-001 -t t/1 -m '{"sample_id":"docs-sqlserver-001","msg":"hello Microsoft SQL Server"}'
```

使用 `sqlcmd` 连接配置的数据库，查询记录。

```sql
SELECT topic, payload FROM dbo.t_mqtt_msg WHERE topic = 't/1';
GO
```

确认查询结果中存在包含 `docs-sqlserver-001` 的消息体。复测时更换测试标记或测试值，以区分历史记录。规则和 Sink 指标可用于排查，写入结果以数据库查询为准。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点检查可达性，并核对目标端点、凭据和所需的 TLS 证书。确认每个节点的运行环境都已安装 ODBC 驱动，连接器中的驱动名称和注册名称大小写一致。 |
| 规则未匹配 | 确认消息发布到了当前 EMQX，规则已启用，且发布主题和客户端命名空间匹配规则。 |
| 规则已匹配但 Sink 写入失败 | 查看 Sink 错误，并核对规则输出字段、模板变量、表名、字段类型和写入权限。 |

## 清理测试资源

停止测试发布端并停用测试规则。移除 Sink 前先检查待处理请求和投递结果。确认没有其他动作或 Source 使用该连接器后再移除它。删除规则不会删除已写入的数据。仅清理本次测试创建且无需保留的数据或对象。

## 配置选项和投递行为

为命名实例填写**服务器地址**时，请指定端口。使用 FreeTDS 时，请安装与 EMQX 运行环境架构匹配的 unixODBC 和 FreeTDS ODBC 驱动。在 `odbcinst.ini` 的 `[ms-sql]` 节中，将 `Driver` 设为已安装的 `libtdsodbc.so` 的路径。如果发行版提供单独的 Setup 库，请将 `Setup` 指向该库。节名称区分大小写，须与连接器设置一致。

关于确认时机、重试、重复投递、缓冲和备选动作，请参阅[投递与失败处理](delivery.md)。请根据实际负载和投递要求选择生产配置。

### 记录客户端事件

如需记录连接和断开事件，可另建规则和 Sink，并复用连接器。先在同一数据库中创建事件表。

```sql
CREATE TABLE dbo.t_mqtt_events (id int PRIMARY KEY IDENTITY(1000000001,1) NOT NULL,
                                clientid VARCHAR(255) NULL,
                                event_type VARCHAR(255) NULL,
                                event_time DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP);
GO
```

使用以下规则 SQL。

```sql
SELECT
  *,
  floor(timestamp / 1000) as s_shift,
  timestamp mod 1000 as ms_shift
FROM
  "$events/client/connected", "$events/client/disconnected"
```

填写以下 Sink SQL 模板。

```sql
insert into dbo.t_mqtt_events(clientid, event_type, event_time) values ( ${clientid}, ${event}, DATEADD(MS, ${ms_shift}, DATEADD(S, ${s_shift}, '19700101 00:00:00:000') ) )
```

保存事件规则后，连接并断开测试客户端，再按客户端 ID 查询事件表，按本次测试时间核对结果。

```sql
SELECT * FROM dbo.t_mqtt_events WHERE clientid = 'docs-sqlserver-001';
```

应查到 `client.connected` 和 `client.disconnected` 事件。复用客户端 ID 时，查询也可能返回历史事件。当前事件主题使用斜杠，EMQX 仍兼容早期的下划线别名。

### 存储 Unicode 消息体

如需存储中日韩字符或表情符号，使用 `NVARCHAR` 列，并在规则中将 MQTT 消息体转换为 UTF-16 小端字节。本例使用独立主题，位于主规则的 `t/#` 匹配范围之外。

在同一数据库中创建目标表。

```sql
CREATE TABLE dbo.t_mqtt_unicode (
  id int IDENTITY PRIMARY KEY,
  payload NVARCHAR(100)
);
GO
```

使用以下 SQL 创建单独的规则，复用现有连接器创建一个新的 SQL Server Sink。

```sql
SELECT sqlserver_bin2hexstr(str_utf16_le(payload)) AS payload
FROM "docs/sqlserver/unicode"
```

填写 SQL 模板。十六进制值的占位符不加引号，以便 SQL Server 接收二进制数据。

```sql
INSERT INTO dbo.t_mqtt_unicode(payload)
VALUES (CONVERT(NVARCHAR(100), ${payload}))
```

从 MQTT 客户端所在的机器发布测试消息。连接设置与前面的示例相同。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-unicode-001 \
  -t docs/sqlserver/unicode -m '温度🌡️'
```

查询最新记录。

```sql
SELECT TOP (1) payload,
  CONVERT(VARCHAR(MAX), CONVERT(VARBINARY(MAX), payload), 2) AS utf16_hex
FROM dbo.t_mqtt_unicode
ORDER BY id DESC;
GO
```

确认 `payload` 为 `温度🌡️`，`utf16_hex` 为 `296EA65E3CD821DF0FFE`。如果终端无法显示这些字符，可通过十六进制值核对结果。需要存储更长的消息体时，请同时增加列长度和转换长度。测试结束后移除该示例的规则和 Sink。
