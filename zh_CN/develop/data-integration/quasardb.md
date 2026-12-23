---
description: "将 MQTT 温湿度读数写入 QuasarDB 时序表，并在目标端验证结果。"
---

# 将 MQTT 数据写入 QuasarDB

创建 QuasarDB 连接器和 Sink，将 MQTT 温湿度读数写入时序表，并确认目标表出现新记录。

<!-- 验证范围：已启动 QuasarDB 服务端。端到端验收仍需在 EMQX 运行环境中提供兼容的 ODBC 驱动，并在 QuasarDB 中核对写入记录。 -->

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备目标库

准备 QuasarDB 部署，在每个 EMQX 节点的运行环境中安装并注册 ODBC 驱动和 C API 库。驱动的 CPU 架构及共享库依赖必须与 EMQX 运行环境匹配。即使数据库运行在 ARM64 主机上，在 ARM64 EMQX 容器中也无法使用 x86 ODBC 驱动。

在 `odbc.ini` 中定义 `qdb` DSN，指向已注册的驱动。按部署要求准备集群 IP 地址、凭据和公钥。连接器 URI 使用 IP 地址，例如 `qdb://127.0.0.1:2836`。

在每个 EMQX 节点安装适用于运行环境架构的 QuasarDB C API 库和 ODBC 驱动。将驱动解压到 EMQX 可读的持久化目录。在 `odbcinst.ini` 中用 `[qdb_odbc_driver]` 注册驱动，将 `Driver` 和 `Setup` 指向解压后的 `libqdb_odbc_driver.so`。在 `odbc.ini` 中添加数据源，例如创建 `[qdb]` 节并设置 `Driver = qdb_odbc_driver`。在连接器的 **ODBC 数据源名称**中填写 `qdb`。安装包和各平台的安装步骤见 [QuasarDB ODBC 文档](https://doc.quasar.ai/master/user-guide/integration/odbc.html)。

在 QuasarDB Shell 中创建测试表。

```sql
CREATE TABLE temp_hum (temp DOUBLE, hum DOUBLE);
```

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 EMQX Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **QuasarDB**，填入名称 `docs_quasardb`。
3. 配置连接参数。

   | 字段 | 本示例的值 |
   | --- | --- |
   | **服务器 URI** | `qdb://<IP-address>:2836`，替换为实际地址。 |
   | **ODBC 数据源名称** | `qdb` |
   | **用户名和密码** | 如果已配置身份验证，请填写用户名和密钥。 |
   | **集群公钥** | 如果集群配置了公钥，请填入。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。
5. 测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_quasardb_send`。
2. 输入规则 SQL：

   ```sql
   SELECT payload.temp AS temp, payload.hum AS hum
   FROM "t/#"
   ```

3. 点击**添加动作**，选择 **QuasarDB** 并新建 Sink。命名为 `docs_quasardb_sink`，选择上一步创建的连接器。
4. 将**健康检查表**设为 `temp_hum`。EMQX 6.3.1 提供此动作参数，用于探测指定表。将 **SQL 模板**设为：

   ```sql
   INSERT INTO temp_hum($timestamp, temp, hum)
   VALUES (now(), ${temp}, ${hum})
   ```

5. 创建 Sink 并保存规则。确认 Sink 出现在规则的动作输出列表中。先验证基本写入，再调整备选动作或性能参数。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在的机器上执行以下命令。将 `MQTT_HOST` 设为服务端的可访问地址，并按监听器要求添加认证和 TLS 选项。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-quasardb-001 -t t/1 -m '{"temp":27.51,"hum":41.81}'
```

在 QuasarDB Shell 中执行：

```sql
SELECT * FROM temp_hum;
```

找到一条 `temp=27.51`、`hum=41.81` 的新记录，并核对其时间是否与本次测试一致。

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| QuasarDB 无新记录 | 检查 ODBC DSN、驱动路径、集群 IP 地址，以及规则中 `temp`、`hum` 的显式别名。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 配置选项与行为

在 **EMQX 6.3.1** 中，动作会验证 `INSERT INTO ... VALUES (...)` 结构，并根据 SQL 上下文转义输入值。数字占位符不加引号，文本会自动加引号，也可显式使用单引号强制将值视为文本。QuasarDB 查询 API 不支持 NUL 值。请按此连接器的模板规则配置，它只支持 INSERT 模板。

**健康检查表**通过 `SHOW TABLE temp_hum` 探测表是否存在。要确认数据写入成功，请查询表中的实际记录。

连接器的连接池大小默认为 `8`，连接超时和启动超时时间均默认为 `5s`。连接器和 Sink 的健康检查间隔均默认为 `15s`，健康检查超时均默认为 `60s`。Sink 的健康检查间隔抖动默认为 `0ms`。

Sink 默认使用 `16` 个缓冲工作进程，每个进程最多缓冲 `256MB` 数据，请求超期时间默认为 `45s`。Sink 默认使用异步请求模式，最多允许 `100` 个在途请求。单批默认最多包含 `100` 条记录，批量等待时间默认为 `100ms`。将批量大小设为 `1` 可逐条发送记录。

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递和失败处理](delivery.md)。请根据实测吞吐量和延迟选择生产配置。
