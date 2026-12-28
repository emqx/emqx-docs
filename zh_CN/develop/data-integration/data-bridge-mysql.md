---
description: "使用 EMQX 规则和 Sink 将 MQTT 消息体写入 MySQL，再查询目标记录以验证投递。"
---

# 将 MQTT 数据写入 MySQL

通过 EMQX 规则和 Sink 将 MQTT 消息体写入 MySQL。发布两条带有不同事件标识的测试消息，再查询目标表验证写入结果。

**实测环境**为 macOS ARM64 Docker 宿主机，以及 EMQX Enterprise 6.3.1、MySQL 8.4.5 和 MQTTX CLI 1.13.0。连接器、Sink 和规则均通过 Dashboard 创建，批量大小设为 `1`。查询结果中的消息体、客户端 ID、主题和时间戳均符合预期。

## 前提条件

准备可运行 Linux 容器的 Docker 环境、[MQTTX CLI](https://mqttx.app/zh/docs/cli/downloading-and-installation) 和 EMQX Dashboard 访问权限。示例使用临时本地环境和公开测试凭据。如果使用现有部署，请填写每个 EMQX 节点均可访问的 MySQL 地址，配置具有目标表权限的账号，并按部署要求启用 TLS。

如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境，继续[准备目标数据库](#1-prepare-the-destination)。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。该步骤会启动共用的 EMQX 节点，并保留已有快速开始容器的数据。

本地示例使用 [Dashboard](http://127.0.0.1:18083)。该独立节点接受无凭据的 MQTT 连接，并且不会继承快速入门中的认证和授权设置。请将此环境限制在本地。对外提供访问前，请参阅[安全指南](../../guides/security-guide.md)。

<a id="1-prepare-the-destination"></a>

## 准备目标数据库

在宿主机上运行以下命令。MySQL 仅通过共享网络 `emqx-integration-network` 提供服务，容器首次启动时会创建数据库 `emqx_data` 和应用账号 `emqx`。

```bash
docker run -d --name docs-di-mysql --network emqx-integration-network --network-alias mysql -e MYSQL_ROOT_PASSWORD=emqx-root-local-demo -e MYSQL_DATABASE=emqx_data -e MYSQL_USER=emqx -e MYSQL_PASSWORD=emqx-local-demo mysql:8.4.5 --character-set-server=utf8mb4 --collation-server=utf8mb4_unicode_ci
```

使用应用账号检查服务是否就绪。

```bash
docker exec docs-di-mysql mysql --protocol=TCP -h 127.0.0.1 -u emqx -pemqx-local-demo -D emqx_data -e "SELECT 1;"
```

初始化可能需要约一分钟。如果连接失败，请稍候重试。查询返回 `1` 后再继续。本地示例会显示命令行密码警告。实际部署请按现有凭据管理流程提供密码。

打开 MySQL 命令行客户端。

```bash
docker exec -it docs-di-mysql mysql -u emqx -p emqx_data
```

按提示输入 `emqx-local-demo`，然后创建目标表。

```sql
CREATE TABLE emqx_messages (
  id INT AUTO_INCREMENT PRIMARY KEY,
  clientid VARCHAR(255),
  topic VARCHAR(255),
  payload TEXT,
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

输入 `exit` 退出。示例使用文本列存储 JSON 消息体。如果要写入二进制消息体，可选用 `BLOB` 等适合的列类型，并用实际消息验证模板。

本地示例的应用账号可以在 `emqx_data` 中建表。生产环境应由管理账号创建数据库对象，连接器账号仅需拥有执行目标 SQL 语句所需的权限。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器**。如果列表为空，选择 **MySQL**。如果已有连接器，点击**创建**，选择 **MySQL**，再点击**下一步**。填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_mysql` |
   | **服务器地址** | `mysql:3306` |
   | **数据库名称** | `emqx_data` |
   | **用户名** | `emqx` |
   | **密码** | `emqx-local-demo` |
   | **启用 TLS** | 本地隔离测试环境中关闭。 |

2. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重试。通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为已连接。

EMQX 容器中的 `127.0.0.1` 指向容器自身。本例使用 MySQL 容器在共享网络中的别名 `mysql`。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** > **规则** > **创建**，将**规则 ID** 设为 `docs_mysql_send`，并输入以下 SQL。

   ```sql
   SELECT clientid, topic, payload, timestamp
   FROM "docs/mysql"
   ```

2. 点击**添加动作**，将**动作类型**设为 **MySQL**，保留**创建动作**选项。将 Sink 命名为 `docs_mysql_sink`，选择连接器 `docs_mysql`，在 **SQL 模板**中填入下方语句。

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES (
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

   在**高级设置**中将**批量大小**设为 `1`，其余字段保持默认值。此模式使用预处理语句。占位符外不要加引号，语句末尾不要添加分号。

3. 点击动作表单中的**创建**，确认 Sink 显示在规则的**动作输出**中，再在规则页面点击**保存**。

<a id="4-publish-and-verify"></a>

## 发布并验证

1. 在宿主机上发布第一条测试消息并查询对应记录。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mysql-pub -t docs/mysql -m '{"event_id":"mysql-001","temperature":21.5}'
   docker exec docs-di-mysql mysql -u emqx -pemqx-local-demo -D emqx_data -e "SELECT clientid, topic, payload, created_at FROM emqx_messages WHERE JSON_UNQUOTE(JSON_EXTRACT(payload, '$.event_id')) = 'mysql-001';"
   ```

   确认客户端 ID 为 `docs-mysql-pub`、主题为 `docs/mysql`、事件标识为 `mysql-001`、温度为 `21.5`，且 `created_at` 是近期的时间戳。默认请求模式为异步。如果暂时查询不到该记录，请等待几秒后重试。

2. 发布第二条测试消息，再按两个事件标识查询。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mysql-pub -t docs/mysql -m '{"event_id":"mysql-002","temperature":22.5}'
   docker exec docs-di-mysql mysql -u emqx -pemqx-local-demo -D emqx_data -e "SELECT clientid, topic, payload, created_at FROM emqx_messages WHERE JSON_UNQUOTE(JSON_EXTRACT(payload, '$.event_id')) IN ('mysql-001', 'mysql-002') ORDER BY id;"
   ```

   确认两个事件标识及各自对应的温度均出现在结果中。复测时请更换事件标识，以区分新旧数据。此示例会插入每次收到的记录。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 检查 MySQL 是否就绪，并核对 `mysql:3306`、Docker 共享网络、数据库名、凭据和 TLS 设置。 |
| 规则未匹配 | 确认规则已启用，并向运行该规则的 EMQX 节点发布到 `docs/mysql`。 |
| 规则匹配但写入失败 | 检查 Sink 错误，以及表名、列名、应用账号权限和 SQL 模板引用的规则输出字段。 |
| 写入成功但查询为空 | 在同一 MySQL 实例上查询 `emqx_data.emqx_messages`，核对本次事件标识，并考虑异步写入或批量等待时间。 |
| 出现重复记录 | 检查重试和客户端重发。需要去重时，可使用稳定的业务事件 ID，并按需设置唯一键或更新插入逻辑。 |

## 清理测试资源

在 Dashboard 中依次删除测试规则、Sink `docs_mysql_sink` 和连接器 `docs_mysql`。如果创建了下方的客户端事件规则，请先移除该规则及其 Sink。如果其他集成仍使用连接器，请保留该连接器。

仅在不再需要本地测试数据库及其数据时，执行以下命令。

```bash
docker stop docs-di-mysql
docker rm -v docs-di-mysql
```

如果还要继续 [Redis 教程](data-bridge-redis.md)或其他集成示例，请保留 `emqx-integration` 和 `emqx-integration-network`。完成所有测试后，参照 [HTTP 教程的清理步骤](data-bridge-webhook.md#清理)移除共享测试环境中的资源，跳过未创建的 HTTP 专用资源。

## 配置选项和投递行为

有关投递确认、重试、重复消息、缓冲和备选动作，请参阅[投递与失败处理](delivery.md)。

### SQL 模板兼容性

从 EMQX 6.3.1 起，启用批量模式时，EMQX 会在创建 Sink 时使用受限的 SQL 解析器校验模板。模板须为单条 MySQL `INSERT INTO ... VALUES` 语句，且只配置一行值。支持常量、字符串字面量中的占位符、算术表达式、函数、条件表达式和 `ON DUPLICATE KEY UPDATE`。该子句的赋值表达式不能包含占位符。模板不支持 SQL 注释、附加语句或在标识符中使用占位符。

EMQX 会在创建的 MySQL 连接中禁用 `ANSI_QUOTES` 和 `NO_BACKSLASH_ESCAPES`，包括会重新启用它们的复合 SQL 模式。升级前，请检查并修改依赖这些模式或使用不支持语法的模板。

如果规则输出可能缺少模板引用的字段，可以启用**未定义变量作为 NULL**。启用后，缺失值按 SQL `NULL` 处理。此选项默认关闭，缺失值可能以字符串 `undefined` 写入。启用前，请确认目标列允许写入 `NULL`。

### 记录客户端上下线事件

如需记录上下线事件，请使用独立的规则和 Sink。先在 `emqx_data` 中创建事件表，然后复用 MySQL 连接器。

```sql
CREATE TABLE emqx_client_events (
  id INT AUTO_INCREMENT PRIMARY KEY,
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

使用以下规则 SQL。

```sql
SELECT clientid, event, timestamp
FROM "$events/client/connected", "$events/client/disconnected"
```

在 Sink 中填写以下 SQL 模板。

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  FROM_UNIXTIME(${timestamp}/1000)
)
```

保存规则后，连接并断开一个测试 MQTT 客户端，再按该客户端 ID 查询事件表。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-mysql-pub';
```

确认结果包含 `client.connected` 和 `client.disconnected`，且时间戳属于本次测试。复用客户端 ID 时，查询可能返回历史记录。新规则使用带斜杠的事件主题，旧版下划线别名仍可用于兼容现有规则。参见[事件与字段参考](rule-sql-events-and-fields.md)。
