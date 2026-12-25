---
description: "使用 EMQX 规则和 Sink 将 MQTT 消息写入 PostgreSQL，并查询目标表验证结果。"
---

# 将 MQTT 消息写入 PostgreSQL

创建一条规则，将 JSON 遥测数据写入 PostgreSQL。发布测试消息后，查询目标表确认消息是否写入。

**示例验证环境**为 macOS ARM64、Docker Engine 29.8.2、EMQX Enterprise 6.3.1、PostgreSQL 17.9 和 MQTTX CLI 1.13.0。连接器、Sink 和规则均通过 Dashboard 创建。数据库中查到了两条测试消息，字段和时间戳符合预期。

## 前提条件

准备可运行 Linux 容器的 Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) 和 EMQX Dashboard 访问权限。本教程使用临时本地网络和示例凭据。若使用现有部署，请使用 EMQX 可访问的数据库地址、具备相应表权限的数据库账号，并按需配置 TLS。

如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境，继续[准备 PostgreSQL](#1-prepare-postgresql)。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。该步骤会启动共用的 EMQX 节点，并保留已有快速开始容器的数据。

通过 [Dashboard](http://127.0.0.1:18083) 管理测试节点。该节点允许客户端无凭据连接，不沿用快速入门节点的认证和授权设置。请将它限制在本地使用。若要向其他机器开放部署，请先参阅[安全指南](../../guides/security-guide.md)。

<a id="1-prepare-postgresql"></a>

## 准备 PostgreSQL

在本机运行以下命令。同一 `emqx-integration-network` 网络内的容器可访问 PostgreSQL，示例不会向宿主机发布数据库端口。

```bash
docker run -d --name docs-di-postgres --network emqx-integration-network --network-alias postgres -e POSTGRES_USER=emqx -e POSTGRES_PASSWORD=emqx-local-demo -e POSTGRES_DB=emqx_data postgres:17.9
docker exec docs-di-postgres pg_isready -U emqx -d emqx_data
```

看到 `accepting connections` 后，打开数据库终端。

```bash
docker exec -it docs-di-postgres psql -U emqx -d emqx_data
```

在 `psql` 中创建数据表。

```sql
CREATE TABLE mqtt_messages (
  id BIGSERIAL PRIMARY KEY,
  event_id TEXT NOT NULL,
  client_id TEXT,
  topic TEXT,
  temperature DOUBLE PRECISION,
  received_at TIMESTAMPTZ NOT NULL
);
```

输入 `\q` 退出 `psql`。应用提供的 `event_id` 便于查询测试消息。示例未配置去重。

<a id="2-connect-emqx-to-postgresql"></a>

## 创建 PostgreSQL 连接器

1. 在 Dashboard 中进入**集成** → **连接器**。如果列表为空，选择 **PostgreSQL** 卡片。如果已有连接器，点击**创建**，选择 **PostgreSQL** 并点击**下一步**。填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_postgres` |
   | **服务器地址** | `postgres:5432` |
   | **数据库名字** | `emqx_data` |
   | **用户名** | `emqx` |
   | **密码** | `emqx-local-demo` |
   | **启用 TLS** | 在隔离的本地测试环境中关闭。 |

2. 点击**测试连接**，确认成功后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认 `docs_postgres` 已连接。

EMQX 容器中的 `127.0.0.1` 指向容器自身。本示例使用 PostgreSQL 容器的网络别名 `postgres`。

<a id="3-route-messages-to-the-table"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**。将规则 ID 设为 `docs_postgres_rule`，输入以下 SQL。

   ```sql
   SELECT
     payload.event_id AS event_id,
     payload.temperature AS temperature,
     clientid,
     topic,
     timestamp
   FROM "docs/postgresql"
   ```

2. 点击**添加动作**，选择 **PostgreSQL**，保留**创建动作**选项。将名称设为 `docs_postgres_sink`，选择连接器 `docs_postgres`，输入以下 SQL 模板。

   ```sql
   INSERT INTO mqtt_messages(event_id, client_id, topic, temperature, received_at)
   VALUES (${event_id}, ${clientid}, ${topic}, ${temperature}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
   ```

   模板占位符会绑定为预处理语句的参数。直接使用占位符，省略引号和语句末尾的分号。规则必须选出模板引用的每个字段。

3. 点击**创建**保存动作。确认 `docs_postgres_sink` 出现在规则的动作输出中，然后保存规则。

<a id="4-publish-and-verify"></a>

## 发布并验证

1. 在本机发布测试消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-001","temperature":21.5}'
   ```

2. 查询第一条记录。

   ```bash
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id = 'pg-001';"
   ```

   结果应包含 `pg-001`、`docs-integration-pub`、`docs/postgresql` 和 `21.5`。示例使用异步写入。如果没有立即查到记录，等待几秒后重试。如已配置批量写入，也请等待相应的批处理延迟。

3. 发布第二条事件，并查询两个事件 ID。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-002","temperature":21.5}'
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id IN ('pg-001', 'pg-002') ORDER BY id;"
   ```

   结果应包含两个事件 ID，且客户端 ID、主题和温度均符合预期。连接器状态和规则指标可用于排查问题，写入结果以数据库记录为准。

## 排查未写入的记录

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 检查数据库是否就绪、`postgres:5432`、共用的 Docker 网络、数据库名、凭据和 TLS 设置。 |
| 规则匹配计数未增加 | 核对主题 `docs/postgresql`，确认规则已启用，并检查消息实际发布到哪个 EMQX 实例。 |
| 规则已匹配但 Sink 写入失败 | 查看 Sink 错误，核对表名、列名、账号权限、规则字段别名和数据库的预处理语句支持情况。 |
| 出现重复记录 | 检查重试和应用重发。需要去重时，使用稳定的业务事件 ID，并按业务要求配置唯一约束或 UPSERT。 |

## 记录连接事件

为客户端事件另建规则和 Sink，以便独立配置事件字段。在 `emqx_data` 中创建事件表。

```sql
CREATE TABLE emqx_client_events (
  id BIGSERIAL PRIMARY KEY,
  client_id TEXT,
  event TEXT,
  occurred_at TIMESTAMPTZ
);
```

使用以下规则 SQL。

```sql
SELECT clientid, event, timestamp
FROM "$events/client/connected", "$events/client/disconnected"
```

复用现有连接器，配置以下 Sink SQL 模板。

```sql
INSERT INTO emqx_client_events(client_id, event, occurred_at)
VALUES (${clientid}, ${event}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

使用可识别的客户端 ID 连接和断开测试客户端，然后在 `emqx_client_events` 中按该 ID 查询。新规则使用上例中的事件主题，旧版别名仍可使用。更多字段见[事件和字段](rule-sql-events-and-fields.md)。

## 生产配置

- 给数据库账号授予 SQL 所需的最小权限，并按需[启用 TLS 加密访问外部资源](../../guides/network/overview.md#启用-tls-加密访问外部资源)。
- EMQX 5.7.1 起提供**禁用预处理语句**选项。仅在数据库服务或连接池要求时启用。请根据实际部署的服务和连接池版本核对兼容性，例如 PgBouncer 事务池模式下的能力取决于版本及配置。
- PostgreSQL 集成也适用于 MatrixDB。部署前请确认 SQL 和服务兼容性。
- 根据投递要求配置[缓冲、过期、重试和备选动作](delivery.md)。是否写入并提交，以数据库结果为准。

## 清理

在 Dashboard 中依次删除本教程创建的规则、Sink 和 `docs_postgres` 连接器。删除连接器前，先确认没有其他集成正在使用它。

以下命令会删除测试数据库容器和关联的数据卷，仅对本教程创建的容器执行。

```bash
docker stop docs-di-postgres
docker rm -v docs-di-postgres
```

若继续做 [Kafka 集成](data-bridge-kafka.md)或其他集成教程，请保留 `emqx-integration` 和 `emqx-integration-network`。所有教程完成后，按 [HTTP 教程的清理步骤](data-bridge-webhook.md#清理)移除共用节点和网络，并重新启动此前保留的快速入门容器。如果未创建 HTTP 集成，跳过只用于 HTTP 的清理步骤。

## 下一步

- 了解 [Kafka 的发送和接收配置](data-bridge-kafka.md)。
- [将消息发送到 HTTP 端点](data-bridge-webhook.md)。
- [筛选或调整规则输出](rule-get-started.md)。
- [查看投递指标和健康状态](delivery.md#指标和健康状态)。
- [选择其他集成](data-bridges.md)。
