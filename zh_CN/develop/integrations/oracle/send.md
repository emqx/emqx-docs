---
description: "将 MQTT 消息写入 Oracle Database 的 t_mqtt_msgs 表，并查询写入结果。"
---

# 将 MQTT 数据发送到 Oracle Database

通过连接器和规则将 MQTT 消息写入 Oracle Database 的 `t_mqtt_msgs` 表。发布一条测试消息后，在数据库中查询其消息体，确认写入成功。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 每个 EMQX 节点均可访问 Oracle Database 的服务端口，并满足认证和 TLS 要求。`127.0.0.1` 指向进程或容器自身。只有共享网络命名空间时，才能通过该地址访问另一个容器。
- 准备 MQTTX CLI 等客户端，并确保客户端有权向测试主题发布消息。以下命令使用本地的明文监听器（端口 `1883`），请按部署情况调整地址、端口、认证和 TLS 选项。
- 准备专用测试数据库，或确认有权写入测试数据。由数据库管理员创建表，再使用应用账号建立连接。

<a id="1-prepare-the-destination"></a>

## 准备数据库

准备 Oracle Database 实例的监听端点、数据库服务名或 SID，以及有权向目标表插入数据的账号。使用 SQL 客户端，以表的所有者身份连接并建表。

```sql
CREATE TABLE t_mqtt_msgs (
  msgid VARCHAR2(64),
  sender VARCHAR2(64),
  topic VARCHAR2(255),
  qos NUMBER(1),
  retain NUMBER(1),
  payload NCLOB,
  arrived TIMESTAMP
);
```

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 EMQX Dashboard 中，进入**数据集成** → **连接器** → **创建**。
2. 选择 **Oracle Database**，将连接器命名为 `docs_oracle`。
3. 填写以下配置。

   | 字段 | 示例值或说明 |
   | --- | --- |
   | **服务器地址** | Oracle 监听端点，本地示例为 `127.0.0.1:1521` |
   | **数据库服务名字**或 **Oracle Database SID** | 实际部署使用的值 |
   | **用户名**和**密码** | 有权写入目标表的应用账号及其密码 |
   | **角色** | `normal`。普通应用账号无需使用 `sysdba`。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](../manage-connectors.md#排查连接测试失败)，修正后重新测试。
5. 测试通过后点击**创建**。连接测试用于确认能否连接数据库，实际写入结果将在后续步骤中查询。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** → **规则** → **创建**，将规则 ID 设为 `docs_oracle_send`。
2. 输入以下规则 SQL。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. 点击**添加动作**，选择 **Oracle Database**，创建名为 `docs_oracle_sink` 的新动作，并选择前面创建的连接器。
4. 将 **SQL 模板**设为以下 INSERT 语句。目标表通过 `NCLOB` 存储消息体。

   ```sql
   INSERT INTO t_mqtt_msgs(msgid, sender, topic, qos, retain, payload, arrived) VALUES(
     ${id},
     ${clientid},
     ${topic},
     ${qos},
     ${flags.retain},
     ${payload},
     TO_TIMESTAMP('1970-01-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS') + NUMTODSINTERVAL(${timestamp}/1000, 'SECOND')
   )
   ```

5. 创建 Sink 并保存规则，确认 Sink 出现在规则的动作输出列表中。先验证基本写入流程，再按需调整备选动作和性能参数。

<a id="4-publish-and-verify"></a>

## 发布并验证

在运行 MQTT 客户端的机器上执行下面的命令。将 `MQTT_HOST` 改为该机器可访问的 EMQX 地址，并按监听器配置补充认证和 TLS 参数。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-oracle-001 -t t/1 -m '{"sample_id":"docs-oracle-001","msg":"hello Oracle Database"}'
```

在数据库客户端中执行以下查询。

```sql
SELECT sender, topic, payload FROM t_mqtt_msgs WHERE sender = 'docs-oracle-001';
```

确认查询结果的 `NCLOB` 消息体中包含 `docs-oracle-001`。每次复测时更换测试标记，以便区分新旧记录。若写入失败，可以先查看规则和 Sink 的统计数据，再到数据库确认实际结果。

## 排查写入问题

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点检查数据库是否可达，再核对服务地址、凭据、TLS 证书及所需的驱动或客户端库。 |
| 规则未匹配 | 确认消息已到达当前 EMQX、规则已启用，并检查主题过滤器和规则所在命名空间。 |
| 规则匹配但写入失败 | 查看 Sink 的错误信息，逐项核对 SQL 选出的字段、模板变量、目标对象名称、字段类型和账号权限。 |
| 写入成功但查询为空 | 核对数据库、表、查询时间范围、查询账号权限和测试标记。若目标系统使用异步更新的索引，等待索引刷新后再查。 |

## 清理测试资源

停止测试发布端。测试结束后停用测试规则，检查待处理的请求和投递结果，再移除 Sink。确认连接器未被其他动作或 Source 使用后，即可移除。仅清理本次测试创建且已无需保留的记录或对象。删除规则不会删除已写入的数据。

## 配置选项和投递行为

模板将 MQTT 消息体写入 `NCLOB`，并将 EMQX 的毫秒时间戳转换成 Oracle 时间。数据库标识和凭据应以部署为准，旧版示例中的 `XE`、`system` 和 `oracle` 是本地示例值。

关于确认时机、重试、重复投递、缓冲和备选动作，请参阅[投递与失败处理](../delivery.md)。生产配置应根据实际负载和投递要求确定。

### 记录客户端事件

如需记录客户端连接和断开事件，可另建规则和 Sink，沿用前面的连接器。先在同一数据库中创建事件表。

```sql
CREATE TABLE t_emqx_client_events (
  clientid VARCHAR2(255),
  event VARCHAR2(255),
  created_at TIMESTAMP
);
```

使用以下规则 SQL。

```sql
SELECT
  *
FROM
  "$events/client/connected", "$events/client/disconnected"
```

将 Sink 的 SQL 模板设为以下内容。

```sql
INSERT INTO t_emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  TO_TIMESTAMP('1970-01-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS') + NUMTODSINTERVAL(${timestamp}/1000, 'SECOND')
)
```

保存规则后，连接并断开一个测试 MQTT 客户端。查询事件表，按客户端 ID 和本次测试时间核对记录。

```sql
SELECT * FROM t_emqx_client_events WHERE clientid = 'docs-oracle-001';
```

查询结果应包含 `client.connected` 和 `client.disconnected` 事件。复用客户端 ID 时，查询也可能返回历史事件。当前事件主题使用斜杠分隔，EMQX 仍兼容早期使用下划线的别名。
