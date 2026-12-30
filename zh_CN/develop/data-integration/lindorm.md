---
description: "通过兼容 MySQL 的 SQL 端点，将 MQTT 设备数据写入 Lindorm。"
---

# 将 MQTT 数据写入 Lindorm

EMQX 通过 Lindorm 兼容 MySQL 的 SQL 端点，将设备读数写入 `demo_sensor` 表。创建连接器和规则后，发布测试消息，再查询数据库验证写入。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 每个 EMQX 节点均可访问数据库服务端口，并满足认证和 TLS 要求。连接器中的 `127.0.0.1` 指向 EMQX 进程或容器本身。只有共享网络命名空间的容器才能通过该地址相互访问。
- 准备 MQTTX CLI 等客户端，并确保有权向测试主题发布消息。示例使用明文监听器端口 `1883`，请根据部署调整地址、端口、认证和 TLS 选项。
- 准备专用测试库，或确认有权向现有数据库写入测试记录。以管理员身份创建数据库对象，并为连接器使用单独的应用账号。

<a id="1-prepare-the-destination"></a>

## 准备 Lindorm

启用 Lindorm 实例的 SQL 端点，并在访问白名单中加入每个 EMQX 节点。EMQX 能通过阿里云 VPC 访问内网端点时，使用内网地址。已配置公网访问时，使用已配置的公网端点。

在 SQL 客户端中创建并选中数据库 `emqx_data`，然后创建下表。

```sql
CREATE TABLE demo_sensor (
  device_id VARCHAR(255) COMMENT 'TAG',
  time BIGINT,
  msg VARCHAR(255),
  PRIMARY KEY (device_id, time)
);
```

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**集成** → **连接器** → **创建**。
2. 选择 **MySQL**，将连接器命名为 `docs_lindorm`。
3. 配置以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **服务器地址** | Lindorm 兼容 MySQL 的 SQL 端点及端口 |
   | **数据库名字** | `emqx_data` |
   | **用户名**和**密码** | Lindorm 数据库账号和密码 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**集成** → **规则** → **创建**，将规则 ID 设为 `docs_lindorm_send`。
2. 输入规则 SQL。

   ```sql
   SELECT clientid AS device_id, timestamp AS time, payload.msg AS msg
   FROM "sensor/#"
   ```

3. 点击**添加动作**，选择 **MySQL**，创建名为 `docs_lindorm_sink` 的动作。选择前面创建的连接器。
4. 填写以下 SQL 模板。模板中的 `device_id`、`time` 和 `msg` 应与规则输出的字段名一致。

   ```sql
   INSERT INTO demo_sensor(device_id, time, msg) VALUES (
     ${device_id},
     ${time},
     ${msg}
   )
   ```

5. 创建 Sink，确认其出现在规则的动作输出中，然后保存规则。先验证基本写入流程，再按需调整备选动作和性能参数。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在的机器上执行以下命令。将 `MQTT_HOST` 设为客户端可访问的 EMQX 地址，并按监听器配置补充认证和 TLS 选项。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-lindorm-001 -t sensor/1 -m '{"msg":"docs-lindorm-001"}'
```

在数据库客户端中查询写入的记录。

```sql
SELECT * FROM demo_sensor WHERE device_id = 'docs-lindorm-001';
```

确认该行的 `msg` 字段为 `docs-lindorm-001`。复测时更换测试标记或客户端 ID，以便区分新旧记录。规则和 Sink 的统计信息可用于排查，最终以目标数据库中的查询结果为准。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 确认各 EMQX 节点均在 Lindorm 访问白名单内，并检查 MySQL 兼容端点、端口、凭据、TLS 证书及所需的客户端库。 |
| 规则未匹配 | 确认消息已发布到当前 EMQX，规则已启用，发布主题匹配规则，客户端位于规则适用的命名空间。 |
| 规则匹配但写入失败 | 查看 Sink 错误，核对规则输出字段与模板变量、表名、字段类型和写入权限。 |

## 清理测试资源

停止测试发布端并停用测试规则。确认待处理请求和投递结果后再移除 Sink。仅在没有其他动作或 Source 使用该连接器时移除它。删除规则不会删除数据库中已写入的记录，如需清理，仅删除本次测试创建且无需保留的对象或记录。

## 配置选项和投递行为

连接器和动作均选择 **MySQL**，端口、数据库和凭据以 Lindorm 的实际配置为准。示例规则仅选取匹配 `sensor/#` 的消息。

关于确认时机、重试、重复投递、缓冲和备选动作，请参阅[投递与失败处理](delivery.md)。请根据实际负载和投递要求选择生产配置。

如果缺失的规则输出值应写成 SQL `NULL`，请启用**未定义变量作为 Null**。关闭时，缺失值可能以字符串 `undefined` 写入。请确认目标列能够接受写入的值。
