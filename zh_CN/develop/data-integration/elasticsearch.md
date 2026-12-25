---
description: "将 MQTT JSON 消息体写入 Elasticsearch 索引，并查询两条测试记录以验证投递。"
---

# 将 MQTT 数据写入 Elasticsearch

本教程将 MQTT JSON 消息体写入 Elasticsearch 索引。发布两条带有不同标识的消息后，在索引中查询并核对记录。

**实测环境**为 macOS ARM64 Docker 宿主机，以及 EMQX Enterprise 6.3.1、Elasticsearch 8.17.5 和 MQTTX CLI 1.13.0。连接器、Sink 和规则均通过 Dashboard 创建。使用应用账号读回了两条记录，消息体与毫秒时间戳均符合预期。

## 前提条件

准备能够运行 Linux 容器的 Docker 环境、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)，以及可在 EMQX Dashboard 中创建连接器和规则的账号。

如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。也可以复用 [RabbitMQ 接收教程](data-bridge-rabbitmq-receive.md)中的共享测试环境。

Elasticsearch 容器通过共享网络向 EMQX 提供服务，未向宿主机映射端口。此本地测试环境启用了认证，使用明文 HTTP。连接其他部署时，请填写每个 EMQX 节点均可访问的地址，并按部署要求配置认证和 TLS。

<a id="1-prepare-the-destination"></a>

## 准备 Elasticsearch 索引

在宿主机上启动 Elasticsearch，检查服务是否已就绪。

```bash
docker run -d --name docs-di-elasticsearch --network emqx-integration-network --network-alias elasticsearch -m 2g -e discovery.type=single-node -e xpack.security.enabled=true -e xpack.security.http.ssl.enabled=false -e ELASTIC_PASSWORD=emqx-root-local-demo -e 'ES_JAVA_OPTS=-Xms512m -Xmx512m' docker.elastic.co/elasticsearch/elasticsearch:8.17.5
docker exec docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo http://127.0.0.1:9200/
```

重复执行第二条命令，直到响应的 JSON 包含 `version.number`。以下凭据仅供此本地环境使用。管理账号用于创建索引、角色和应用账号。

执行以下命令，创建索引 `device_data` 并定义字段映射。

```bash
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X PUT http://127.0.0.1:9200/device_data -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{
  "mappings": {
    "properties": {
      "ts": {"type": "date", "format": "epoch_millis"},
      "clientid": {"type": "keyword"},
      "payload": {
        "properties": {
          "event_id": {"type": "keyword"},
          "temp": {"type": "double"},
          "humidity": {"type": "double"}
        }
      }
    }
  }
}
JSON
```

确认响应包含 `"acknowledged":true`。

创建连接器和验证查询使用的角色及账号。

```bash
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X PUT http://127.0.0.1:9200/_security/role/docs_di_writer -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"cluster":["monitor"],"indices":[{"names":["device_data"],"privileges":["create_doc","read"]}]}
JSON
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X POST http://127.0.0.1:9200/_security/user/emqx -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"password":"emqx-local-demo","roles":["docs_di_writer"]}
JSON
```

`emqx` 可以在 `device_data` 中创建和读取文档，并读取集群监控信息。修改映射、删除文档和管理用户需要另外授权。如果已有同名索引、角色或用户，请先更换示例名称。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器**，选择 **Elasticsearch**。如果已有其他连接器，请点击**创建**，选择 **Elasticsearch**，再点击**下一步**。
2. 配置下列字段。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_elasticsearch` |
   | **服务器地址** | `elasticsearch:9200` |
   | **用户名** | `emqx` |
   | **密码** | `emqx-local-demo` |
   | **启用 TLS** | 本地测试环境中关闭。 |

   服务器地址填写主机名和端口，无需 `http://` 前缀。这里的 `127.0.0.1` 指 EMQX 容器自身。

3. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认状态为已连接。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** > **规则** > **创建**，将**规则 ID** 设为 `docs_elasticsearch_send`，输入以下 SQL。

   ```sql
   SELECT clientid, timestamp AS ts, payload
   FROM "docs/elasticsearch"
   ```

2. 点击**添加动作**，将**动作类型**设为 **Elasticsearch**，保留**创建动作**。将 Sink 命名为 `docs_elasticsearch_sink`，选择连接器 `docs_elasticsearch`，并填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **操作** | **创建** |
   | **索引名称** | `device_data` |
   | **文档 ID** | 留空，由 Elasticsearch 自动生成。 |
   | **文档模板** | 填写下方模板。 |
   | **是否覆盖文档** | 关闭。 |

   ```text
   {
     "clientid": "${clientid}",
     "ts": ${ts},
     "payload": ${payload}
   }
   ```

   模板中的 `${payload}` 不加引号，使写入值保留为 JSON 对象。加引号会将值改为字符串。`ts` 为 MQTT 消息的毫秒时间戳，对应索引中的 `epoch_millis` 映射。

3. 其余字段保持默认值。点击动作表单中的**创建**，确认 Sink 出现在**动作输出**中，再回到规则页面点击**保存**。

<a id="4-publish-and-verify"></a>

## 发布并验证

1. 在 MQTT 客户端所在机器上发布以下两条消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-001","temp":21.5,"humidity":41}'
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-002","temp":22.5,"humidity":42}'
   ```

2. 使用应用账号查询索引。

   ```bash
   docker exec -i docs-di-elasticsearch curl -fsS -u emqx:emqx-local-demo 'http://127.0.0.1:9200/device_data/_search?pretty' -H 'Content-Type: application/json' --data-binary @- <<'JSON'
   {
     "query": {"terms": {"payload.event_id": ["elasticsearch-001", "elasticsearch-002"]}},
     "sort": [{"ts": "asc"}]
   }
   JSON
   ```

   确认 `hits.total.value` 为 `2`。两条记录的 `_source` 应包含对应的事件标识和温度，`clientid` 应为 `docs-elasticsearch-pub`，`ts` 应为本次测试的毫秒时间戳。索引刷新后才能查到新文档。如果查询为空，请等待几秒再试。

   复测时请更换事件标识。使用自动生成的文档 ID 时，再次发送同一事件会创建另一份文档。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 检查 Docker 共享网络、`elasticsearch:9200`、服务是否就绪，以及 TLS 设置。服务器地址只填写主机名和端口。 |
| 规则未匹配 | 确认已在此 EMQX 节点向 `docs/elasticsearch` 发布消息，并已启用规则。 |
| 写入返回 `401` 或 `403` | 检查应用账号的用户名、密码，以及对 `device_data` 的 `create_doc` 权限。如果手动配置文档 ID，关闭**是否覆盖文档**以保留仅创建权限。 |
| 写入返回映射错误 | 核对 JSON 字段和数值类型是否与映射一致。增加字段时，请由管理账号更新映射。 |
| 规则已匹配但查询为空 | 查看 Sink 错误，核对索引名和测试标识，等待索引刷新后重试。 |

修正后发布一条带有新事件标识的消息，并在索引中确认结果。

## 清理测试资源

停用 `docs_elasticsearch_send`，检查是否还有待写入的请求，再删除规则和 `docs_elasticsearch_sink`。确认没有其他动作使用 `docs_elasticsearch` 后，再移除连接器。

如果不再需要本地测试容器及其数据，执行以下命令。

```bash
docker rm -f -v docs-di-elasticsearch
```

该操作会随容器删除测试索引、用户和角色。如果使用共享 Elasticsearch，请由管理员仅清理此测试创建的记录和资源。如需继续其他教程，可以复用 `emqx-integration` 和 `emqx-integration-network`。结束全部练习后，参照 [HTTP 教程的清理步骤](data-bridge-webhook.md#清理)移除共享测试环境中的资源。

## 配置选项和投递行为

**创建**可由 Elasticsearch 自动生成文档 ID。指定文档 ID 后，如果索引中已有相同 ID，关闭**是否覆盖文档**会使写入返回冲突。**更新**和**删除**需要文档 ID 及对应操作权限。启用**更新插入**后，如果目标文档不存在，更新操作会创建该文档。

**索引名称**可填写索引或索引别名。**索引名称**、**文档 ID** 和**文档模板**均支持占位符。文档模板须能解析为 JSON 对象。使用自定义**路由**时，后续更新或删除该文档时需使用相同的路由值。

在 EMQX 6.3.3 中，**最大重试次数**默认为 `2`，控制单次动作请求中 HTTP 请求失败后的重试次数。动作缓冲区还可以独立重试可恢复错误。有关缓冲、过期和备选动作，请参阅[投递与失败处理](delivery.md)。
