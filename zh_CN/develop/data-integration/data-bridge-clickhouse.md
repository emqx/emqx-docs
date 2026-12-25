---
description: "将两条 MQTT 消息写入 ClickHouse MergeTree 表，并查询消息内容和毫秒时间戳。"
---

# 将 MQTT 数据写入 ClickHouse

使用 EMQX 规则和 Sink 将 MQTT 消息体写入 ClickHouse MergeTree 表。发布两条带有不同事件 ID 的消息，再查询消息内容和时间戳。

**示例验证环境**为运行 Docker 的 macOS ARM64 主机、EMQX Enterprise 6.3.1、ClickHouse 25.3.6.56 和 MQTTX CLI 1.13.0。连接器、Sink 和规则均通过 Dashboard 创建。数据库中查到了两条消息，事件 ID 和毫秒时间戳均符合预期，单引号和反斜杠也得到保留。

## 前提条件

准备可运行 Linux 容器的 Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) 和 EMQX Dashboard 访问权限。本教程使用临时本地环境中的 ClickHouse 25.3.6.56 和 EMQX Enterprise 6.3.1。

如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。也可以复用 [InfluxDB 教程](data-bridge-influxdb.md)中的共享测试环境。

数据库端口不会发布到宿主机，EMQX 通过共用 Docker 网络访问其 HTTP 接口。生产环境应使用各 EMQX 节点均能解析和访问的稳定地址，为数据库账号授予所需权限，并按需启用 HTTPS。

<a id="1-prepare-the-destination"></a>

## 准备 ClickHouse

在本机运行以下命令。等待第二条命令返回服务端版本。命令中的密码是用于隔离测试环境的公开示例。

```bash
docker run -d --name docs-di-clickhouse --network emqx-integration-network --network-alias clickhouse --ulimit nofile=262144:262144 -e CLICKHOUSE_DB=mqtt_data -e CLICKHOUSE_USER=setup -e CLICKHOUSE_PASSWORD=emqx-root-local-demo -e CLICKHOUSE_DEFAULT_ACCESS_MANAGEMENT=1 clickhouse/clickhouse-server:25.3.6.56
docker exec docs-di-clickhouse clickhouse-client --user setup --password emqx-root-local-demo --query 'SELECT version()'
```

使用初始化账号创建表和应用账号，在本机完整执行以下命令。

```bash
docker exec -i docs-di-clickhouse clickhouse-client --user setup --password emqx-root-local-demo --multiquery <<'SQL'
CREATE TABLE mqtt_data.messages (
  data String,
  arrived DateTime64(3, 'UTC')
) ENGINE = MergeTree() ORDER BY arrived;
CREATE USER emqx IDENTIFIED WITH sha256_password BY 'emqx-local-demo';
GRANT INSERT, SELECT ON mqtt_data.messages TO emqx;
SQL
```

`DateTime64(3, 'UTC')` 保留毫秒精度。连接器和验证查询均使用 `emqx` 账号，该账号仅能向此表插入数据和查询记录。如果表和账号已在本次测试环境中创建，可直接复用。

获取 ClickHouse 容器在共用网络中的地址。

```bash
docker inspect --format '{{(index .NetworkSettings.Networks "emqx-integration-network").IPAddress}}' docs-di-clickhouse
```

复制返回的 IPv4 地址。验证示例时，连接器的 HTTP 客户端在所用 Docker 主机上解析主机名超时，因此示例直接使用容器 IP。重新创建 ClickHouse 容器后，请再次查询地址并更新连接器 URL。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器**。如果列表为空，选择 **ClickHouse** 卡片。如果已有连接器，点击**创建**，选择 **ClickHouse**，点击**下一步**，然后填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_clickhouse` |
   | **服务器 URL** | `http://CLICKHOUSE_IP:8123`，将 `CLICKHOUSE_IP` 替换为上一步获取的地址。 |
   | **数据库名称** | `mqtt_data` |
   | **用户名** | `emqx` |
   | **密码** | `emqx-local-demo` |

2. 点击**测试连接**，然后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认 `docs_clickhouse` 已连接。

连接器使用 ClickHouse 的 HTTP 端口 `8123`。端口 `9000` 用于原生客户端。在连接器 URL 中，`localhost` 或 `127.0.0.1` 指向 EMQX 容器自身。

从 EMQX 6.3.3 起，可通过**启用 TLS**配置连接 ClickHouse 的出站 HTTPS。默认启用服务端证书验证。若端点的证书由私有 CA 签发，请提供相应的 CA 证书。参阅[启用 TLS 加密访问外部资源](../../guides/network/overview.md#启用-tls-加密访问外部资源)。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**。将规则 ID 设为 `docs_clickhouse_send`，并输入以下 SQL。

   ```sql
   SELECT payload AS data, timestamp
   FROM "docs/clickhouse"
   ```

2. 点击**添加动作**，将动作类型设为 **ClickHouse**，保留**创建动作**选项。将名称设为 `docs_clickhouse_sink`，选择连接器 `docs_clickhouse`，再填写以下 **SQL 模板**。

   ```sql
   INSERT INTO messages(data, arrived) VALUES ('${data}', fromUnixTimestamp64Milli(toInt64(${timestamp})))
   ```

   规则将 MQTT 消息体选为 `data`，并选取毫秒时间戳。模板将毫秒时间戳转换为 `arrived` 列所用的类型。若将原始毫秒整数直接用作秒级时间戳，时间将不正确。EMQX 6.3.1 会按 SQL 字符串上下文转义 `${data}`。请保留模板中的单引号，并传入原始消息体，无需手动做 SQL 转义。

3. 展开**高级设置**，将**批量大小**设为 `1`，其余设置沿用默认值。点击**创建**保存动作，确认 `docs_clickhouse_sink` 出现在规则的动作输出中，再保存规则。

<a id="4-publish-and-verify"></a>

## 发布并验证

1. 在本机发布第一条消息并查询结果。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-clickhouse-pub -t docs/clickhouse -m '{"event_id":"clickhouse-001","temperature":21.5}'
   docker exec docs-di-clickhouse clickhouse-client --user emqx --password emqx-local-demo --query "SELECT data, arrived FROM mqtt_data.messages WHERE JSONExtractString(data, 'event_id') IN ('clickhouse-001', 'clickhouse-002') ORDER BY arrived FORMAT JSONEachRow"
   ```

   结果应包含事件 ID `clickhouse-001`、温度 `21.5`，以及与测试时间相符且精确到毫秒的 UTC 时间戳 `arrived`。默认使用异步写入。如果查询为空，等待几秒后重试。

2. 发布包含单引号和 JSON 转义反斜杠的第二条消息。下面的带引号 here-document 会保留这些字符。

   ```bash
   CLICKHOUSE_TEST_PAYLOAD=$(cat <<'JSON'
   {"event_id":"clickhouse-002","temperature":22.5,"note":"O'Brien","path":"C:\\lab"}
   JSON
   )
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-clickhouse-pub -t docs/clickhouse -m "$CLICKHOUSE_TEST_PAYLOAD"
   unset CLICKHOUSE_TEST_PAYLOAD
   ```

3. 再次运行步骤 1 中的查询命令，确认两个事件 ID 均已写入。运行以下命令，查看第二条消息解码后的字段。

   ```bash
   docker exec docs-di-clickhouse clickhouse-client --user emqx --password emqx-local-demo --query "SELECT JSONExtractString(data, 'event_id') AS event_id, JSONExtractFloat(data, 'temperature') AS temperature, JSONExtractString(data, 'note') AS note, JSONExtractString(data, 'path') AS path, arrived FROM mqtt_data.messages WHERE JSONExtractString(data, 'event_id') = 'clickhouse-002' FORMAT Vertical"
   ```

   预期结果为 `event_id: clickhouse-002`、`temperature: 22.5`、`note: O'Brien`、`path: C:\lab`，时间戳应与本次发布相符。复测时请更换事件 ID，以免将旧记录当成新写入。本例使用的 MergeTree 表未按事件 ID 配置去重。

投递失败时，可查看 Dashboard 中 `docs_clickhouse_send` 的规则和 Sink 指标。最终以目标表中的查询结果确认投递。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 检查 ClickHouse 是否就绪、容器在 `emqx-integration-network` 中的当前地址、端口 `8123`、凭据和 HTTP 或 HTTPS 设置。 |
| 主机名解析超时 | 在同一网络上改用目标容器当前的 IP 测试。如果 IP 可用，应先诊断 EMQX 侧的名称解析，再调整超时或选择稳定的生产主机名。 |
| 规则未匹配 | 核对主题 `docs/clickhouse`，确认规则已启用，并检查客户端实际发布到哪个 EMQX 实例。 |
| 规则匹配但写入失败 | 查看 Sink 错误，并核对表名、列名、`INSERT` 权限以及模板所引用的规则输出字段。 |
| 查询无结果 | 确认在同一 ClickHouse 实例中查询 `mqtt_data.messages`，使用本次的事件 ID，并留出异步写入时间。 |
| 时间戳不正确 | 保留 Sink 模板中的毫秒转换，以及表定义中的 `DateTime64(3, 'UTC')`。 |
| 带引号的消息写入失败或内容发生变化 | 使用上面的模板，无需手动做 SQL 转义。检查存储的 `data` 和 Sink 错误，分别排查 JSON 与 SQL 层的转义。 |

## 清理

在 Dashboard 中依次删除本教程创建的规则、Sink `docs_clickhouse_sink` 和连接器 `docs_clickhouse`。删除连接器前，先确认其他集成是否仍在使用它。

以下命令会移除本教程的数据库容器、账号和数据，仅对本次创建的容器执行。

```bash
docker stop docs-di-clickhouse
docker rm -v docs-di-clickhouse
```

若继续其他集成教程，请保留 `emqx-integration` 和 `emqx-integration-network`。全部教程完成后，参照 [HTTP 教程的清理步骤](data-bridge-webhook.md#清理)移除共享测试环境中的资源。跳过未创建的 HTTP 专用资源。

## 配置选项和投递行为

关于确认时机、重试、重复投递、缓冲和备选动作，请参阅[投递与失败处理](delivery.md)。示例验证的是本次写入，生产环境还需根据故障和重启时的投递要求配置。

### SQL 模板兼容性

从 EMQX 6.3.1 起，EMQX 会在创建 Sink 时解析 SQL 模板，根据占位符所在的 SQL 上下文转义其值，并拒绝不支持的语法。模板须为单条 ClickHouse `INSERT` 语句，使用 `VALUES`、`FORMAT Values` 或 `FORMAT JSONCompactEachRow`。占位符可出现在值的位置或字符串字面量内。模板不支持 SQL 注释、额外的语句，或在标识符中使用占位符。

校验可能会拒绝旧版本曾接受的模板。请在升级前修订不兼容的模板。启用批量写入时，EMQX 会根据 SQL 格式推导分隔符，旧的**批量值分隔符**配置仅供兼容，已不再生效。

### 处理未定义变量

**未定义变量作为 NULL**（`undefined_vars_as_null`）控制模板中缺少对应规则输出字段时的行为。在未加引号的值位置，开启时使用 SQL `NULL`，关闭时使用字符串 `undefined`。JSON 格式中分别使用 JSON `null` 和字符串 `"undefined"`。如果占位符位于 SQL 字符串字面量内，替换结果仍是字符串的一部分。需要写入 SQL `NULL` 时，请使用未加引号的占位符，并确认目标列可为空。

### 调整连接器和 Sink 参数

连接器的**高级设置**可调整每个 EMQX 节点的[连接池大小](connector.md#设置连接池大小)、ClickHouse 连接超时、启动超时和健康检查间隔。连接超时控制建立连接的最长等待时间，与 Sink 缓冲请求的有效期分别配置。

在 Sink 的**高级设置**中，可调整缓冲池大小、每个工作进程的缓冲容量、请求超期、批量大小、请求模式和飞行窗口。批量大小设为 `1` 时逐条发送。先验证写入，再按请求量和延迟要求调整[批量写入](delivery.md#批量写入)与[缓冲和过期](delivery.md#缓冲和过期)。

## 下一步

- [选择其他集成](data-bridges.md)。
- [将 MQTT 文档写入 MongoDB](data-bridge-mongodb.md)或[将时序读数写入 InfluxDB](data-bridge-influxdb.md)。
- [筛选或调整规则输出](rule-get-started.md)。
