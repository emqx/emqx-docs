---
description: "将 MQTT 消息正文作为 Couchbase 文档写入，并查询文档验证结果。"
---

# 将 MQTT 数据写入 Couchbase

将每条 MQTT 消息的正文写成一条 Couchbase 文档，随后查询验证。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备目标库

如果还没有测试集群，且 EMQX 运行在本机，可启动一个临时 Couchbase Server 容器。以下命令只向本机开放 Web 控制台和 Query 服务端口。

```bash
docker run -d --name docs-couchbase -p 127.0.0.1:8091:8091 -p 127.0.0.1:8093:8093 couchbase/server:enterprise-7.2.0
```

在浏览器中打开 `http://localhost:8091`，选择 **Setup New Cluster**，为本地测试集群设置名称和管理员凭据。接受条款后，可选择 **Finish with Defaults**。确认集群启用了 Data、Query 和 Index 服务。如果 EMQX 在另一容器中运行，请让两者加入共用网络，并使用 EMQX 可访问的 Query 服务地址。

在 Couchbase Web 控制台中进入 **Buckets** → **Add Bucket**，创建名为 `emqx_data` 的 Bucket。使用其 `_default` Scope 和 `_default` Collection。在 Query Workbench 中创建主索引，以便验证查询可以找到文档：

```sql
CREATE PRIMARY INDEX ON default:emqx_data._default._default;
```

请使用有权写入和查询该 Collection 的凭据。整个示例都使用 Bucket 名称 `emqx_data`。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **Couchbase**，将名称设为 `docs_couchbase`。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **服务器地址** | Couchbase Query 服务地址。本地示例为 `127.0.0.1:8093`。 |
   | **用户名和密码** | 有权访问目标 Bucket 的凭据。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](../manage-connectors.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在目标端查询结果，确认写入成功。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_couchbase_send`。
2. 输入以下 SQL：

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **Couchbase** 并创建 Sink。命名为 `docs_couchbase_sink`，选择已创建的连接器。
4. 将 **SQL 模板**设为以下 INSERT 语句。`${.id}` 是 MQTT 消息 ID，`${.payload}` 是其正文。写入和查询均使用 Bucket `emqx_data`。

   ```sql
   insert into emqx_data (key, value) values (${.id}, ${.payload})
   ```

5. 创建 Sink 并保存规则。确认动作输出中已列出该 Sink。先验证写入，再配置备选动作和性能参数。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在机器执行以下命令。将 `MQTT_HOST` 设为可访问的服务端地址，并按监听器要求添加认证和 TLS 设置。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-couchbase-001 -t t/test -m 'docs-couchbase-001'
```

在 Couchbase Query Workbench 中查询：

```sql
SELECT META(d).id, d FROM emqx_data._default._default AS d LIMIT 20;
```

查找值为 `docs-couchbase-001` 的文档。EMQX 生成的消息 ID 用作文档键。若未立即查到，请等待索引刷新。

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| Couchbase 查不到测试文档 | 确认索引、INSERT 语句和查询都使用 `emqx_data`，并等待查询索引更新。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 投递行为

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递和失败处理](../delivery.md)。请根据实测吞吐量和延迟选择生产配置。

### 调整连接器参数

在连接器的**高级设置**中，按负载调整以下参数。

| 参数 | 说明 |
| --- | --- |
| **HTTP 流水线** | 每条 HTTP 连接可连续发送的请求数。设为 `1` 时，连接会等待当前请求的响应，再发送下一条请求。 |
| **连接池大小** | 每个 EMQX 节点的连接数。参阅[设置连接池大小](../manage-connectors.md#设置连接池大小)。 |
| **连接超时** | 等待建立 Couchbase 连接的最长时间。 |
| **启动超时** | 创建连接器时，等待资源达到健康状态的最长时间。 |
| **健康检查间隔** | 两次连接健康检查之间的间隔。 |

如需加密连接，请使用 Couchbase 部署提供的加密 Query 端点，并参阅[配置出站 TLS](../manage-connectors.md#配置出站-tls)。
