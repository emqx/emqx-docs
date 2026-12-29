---
description: "将两条 MQTT 消息写入 MongoDB 集合，按事件 ID 查询并验证字段类型。"
---

# 将 MQTT 数据写入 MongoDB

通过 EMQX 规则和 Sink 将 MQTT 消息写入 MongoDB 集合。发布两条消息后，按事件 ID 查询并核对字段值和类型。

**示例验证环境**为运行 Docker 的 macOS ARM64 主机、EMQX Enterprise 6.3.1 和 MongoDB 7.0.17。连接器、Sink 和规则均通过 Dashboard 创建，写入模式设为 `safe`。使用应用账号成功查到两条记录，并核对了嵌套消息体、客户端 ID、主题、数值型 QoS 和 BSON 64 位整数时间戳。

## 前提条件

准备可运行 Linux 容器的 Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) 和 EMQX Dashboard 访问权限。示例使用临时本地环境和公开示例凭据。若使用现有部署，请使用每个 EMQX 节点都可访问的地址、具有相应集合权限的账号，并按需配置 TLS。

如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境，继续[准备 MongoDB](#1-prepare-the-destination)。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。该步骤会启动共用的 EMQX 节点，并保留已有快速开始容器的数据。

通过 [Dashboard](http://127.0.0.1:18083) 管理测试节点。此节点允许客户端无凭据连接，不沿用快速入门节点的认证和授权设置。请将其限制在本地使用。若要向其他机器开放部署，请先参阅[安全指南](../../guides/security-guide.md)。

<a id="1-prepare-the-destination"></a>

## 准备 MongoDB

在本机运行以下命令。MongoDB 可通过共用网络 `emqx-integration-network` 访问，端口不会发布到宿主机。示例环境变量仅在新容器首次启动时创建初始管理员并启用认证。

```bash
docker run -d --name docs-di-mongodb --network emqx-integration-network --network-alias mongodb -e MONGO_INITDB_ROOT_USERNAME=root -e MONGO_INITDB_ROOT_PASSWORD=emqx-root-local-demo mongo:7.0.17
```

检查 MongoDB 是否已就绪。

```bash
docker exec docs-di-mongodb mongosh --quiet -u root -p emqx-root-local-demo --authenticationDatabase admin --eval 'db.adminCommand({ping: 1})'
```

初始化可能需要一分钟。如果连接失败，等待后重试。看到 `ok: 1` 后，以初始管理员身份打开 MongoDB Shell。

```bash
docker exec -it docs-di-mongodb mongosh -u root -p emqx-root-local-demo --authenticationDatabase admin emqx_data
```

创建集合和应用账号。此账号只具有在该集合中插入和查询文档的权限。

```javascript
db.createCollection('emqx_messages')
db.createRole({
  role: 'docs_message_writer',
  privileges: [{
    resource: {db: 'emqx_data', collection: 'emqx_messages'},
    actions: ['insert', 'find']
  }],
  roles: []
})
db.createUser({
  user: 'emqx',
  pwd: 'emqx-local-demo',
  roles: [{role: 'docs_message_writer', db: 'emqx_data'}]
})
```

输入 `exit` 退出 Shell，使用应用账号查询集合。

```bash
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.countDocuments({})'
```

发布前应返回 `0`。应用账号创建在 `emqx_data` 数据库，连接器的**认证源**应填写 `emqx_data`。初始管理员的认证数据库为 `admin`，仅用于初始化。生产环境请通过常规的密钥管理方式提供凭据。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器**。如果列表为空，选择 **MongoDB** 卡片。如果已有连接器，点击**创建**，选择 **MongoDB**，点击**下一步**。填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_mongodb` |
   | **部署模式** | **Single** |
   | **服务器地址** | `mongodb:27017` |
   | **数据库名字** | `emqx_data` |
   | **写模式** | `safe` |
   | **用户名** | `emqx` |
   | **密码** | `emqx-local-demo` |
   | **认证源** | `emqx_data` |
   | **使用旧协议** | **Auto** |
   | **Srv 记录** | 关闭 |
   | **启用 TLS** | 在本地隔离测试环境中关闭。 |

2. 点击**测试连接**。确认成功后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认 `docs_mongodb` 已连接。

EMQX 容器中的 `127.0.0.1` 指向容器自身。此处使用 MongoDB 容器在共用网络中的别名 `mongodb`。本例将写入模式从默认的 `unsafe` 改为等待数据库确认的 `safe`。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**，将规则 ID 设为 `docs_mongodb_send`，输入以下 SQL。

   ```sql
   SELECT clientid, topic, qos, timestamp, payload
   FROM "docs/mongodb"
   ```

2. 点击**添加动作**，将动作类型设为 **MongoDB**，保留**创建动作**选项。将名称设为 `docs_mongodb_sink`，选择连接器 `docs_mongodb`，将**集合**设为 `emqx_messages`，并填写以下**有效载荷模板**。

   ```text
   {
     "clientid": "${clientid}",
     "topic": "${topic}",
     "qos": ${qos},
     "timestamp": ${timestamp},
     "payload": ${payload}
   }
   ```

   请保留模板中引号的位置。客户端 ID 和主题是字符串，QoS 和时间戳是数值，JSON 消息体作为嵌套文档写入。EMQX 先渲染模板，再解析生成的 JSON。本例要求客户端发布的消息体为 JSON 对象。

3. 保留其他设置的默认值，点击**创建**保存动作。确认 `docs_mongodb_sink` 出现在规则的动作输出中，然后保存规则。

<a id="4-publish-and-verify"></a>

## 发布并验证

在本机发布第一条测试消息，再使用应用账号查询。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-001","temperature":21.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": "mongodb-001"}, {_id: 0}).pretty()'
```

结果应包含客户端 ID `docs-mongodb-pub`、主题 `docs/mongodb`、QoS `0`、与测试时间相符的毫秒时间戳，以及以下嵌套消息体。

```json
{"event_id":"mongodb-001","temperature":21.5}
```

`mongosh` 可能将时间戳显示为 `Long('...')`，其类型为 BSON 64 位整数。若无法立即查到文档，等待几秒后重新查询。

发布第二条测试消息，再查询两个事件 ID。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-002","temperature":22.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": {$in: ["mongodb-001", "mongodb-002"]}}, {_id: 0}).sort({"payload.event_id": 1}).pretty()'
```

确认两条记录的事件 ID 及各自的温度值。消息体应为嵌套对象，其中 `temperature` 为数值。复测时更换事件 ID，以区分新旧文档。示例未配置去重。

投递失败时，可在 Dashboard 中查看 `docs_mongodb_send` 的规则和 Sink 指标。是否实际写入，以 MongoDB 查询出的文档为准。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 确认 MongoDB 已就绪，并检查 `mongodb:27017`、共用 Docker 网络、凭据、认证源 `emqx_data` 和 TLS 设置。 |
| 规则未匹配 | 核对主题 `docs/mongodb`，确认已启用规则，并检查客户端实际连接的 EMQX 实例。 |
| 规则匹配但写入失败 | 检查集合名称、应用账号的插入权限、规则选出的字段，以及模板渲染后是否为有效 JSON。 |
| 查询无结果 | 在同一 MongoDB 实例中查询 `emqx_data.emqx_messages`，使用本次的事件 ID，并留出异步写入时间。 |
| 消息体或字段类型不符 | 检查模板中引号的位置和规则中的转换。本例通过不加引号的 `${payload}` 写入 JSON 对象。 |
| 出现重复文档 | 检查重试和应用端重发。需要去重时，使用稳定的业务事件 ID，并按业务要求设置唯一性约束。 |

## 清理

在 Dashboard 中依次删除本教程创建的规则、Sink `docs_mongodb_sink` 和连接器 `docs_mongodb`。删除连接器前，检查其他集成是否仍在使用它。

以下命令会移除本教程的 MongoDB 容器、用户和数据，仅对本次创建的测试容器执行。

```bash
docker stop docs-di-mongodb
docker rm -v docs-di-mongodb
```

若继续做 [InfluxDB 集成](data-bridge-influxdb.md)或其他集成教程，请保留 `emqx-integration` 和 `emqx-integration-network`。所有教程完成后，参照 [HTTP 教程的清理步骤](data-bridge-webhook.md#清理)移除共享测试环境中的资源，跳过未创建的 HTTP 专用资源。

## 配置选项和投递行为

本例将 MQTT 时间戳保存为数值，将 JSON 消息体保存为嵌套文档。如需分别存为 BSON 日期和 JSON 字符串，请在规则 SQL 中使用 `mongo_date(timestamp) AS timestamp` 和 `json_encode(payload) AS payload`。在 Sink 模板中直接使用对应的占位符 `${timestamp}` 和 `${payload}`，以保留规则输出的值类型。

根据 MongoDB 拓扑选择部署模式、旧协议、SRV 和写入模式。`safe` 等待数据库确认，`unsafe` 不等待确认。要确认文档已存储，请查询目标集合。本例使用独立实例，验证范围限于该实例的写入和查询。生产环境还应验证副本集的持久性和故障转移是否符合要求。

根据部署选择 **MongoDB 模式**。单节点用 `single`，副本集用 `rs`，分片集群用 `sharded`。通过 DNS SRV 发现服务器时，请启用 **SRV 记录**。**使用旧版协议**默认为 `auto`，由 EMQX 根据服务器版本选择通信协议。**认证源**填写定义用户凭据的数据库。

在**高级设置**中，连接超时用于建立连接，套接字超时用于套接字操作，等待队列超时用于等待从连接池获取连接。最大溢出工作进程数用于限制连接池繁忙时可以额外创建的工作进程数。心跳周期和最小心跳周期用于控制拓扑检查频率。

在**写入模式**中，`safe` 等待数据库确认，`unsafe` 直接返回。请在 MongoDB 中查询目标文档以确认写入。有关确认时机、重试、重复投递、缓冲和备选动作，请参阅[投递与失败处理](delivery.md)。

## 下一步

- [将时序数据写入 InfluxDB](data-bridge-influxdb.md)，可复用本教程的 EMQX 环境。
- [将 MQTT 数据写入 ClickHouse](data-bridge-clickhouse.md)。
- [筛选或调整规则输出](rule-get-started.md)。
- [选择其他集成](data-bridges.md)。
