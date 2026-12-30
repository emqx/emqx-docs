---
description: "将 MQTT 温度读数写入 Apache IoTDB 的树模型，并查询写入的时间序列。"
---

# 将 MQTT 数据写入 Apache IoTDB

通过 IoTDB Sink 将一条温度读数写入树模型，再查询目标时间序列。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点均能访问目标端口，并满足目标系统的认证和 TLS 要求。`127.0.0.1` 指向当前网络命名空间。只有共享该网络命名空间时，才能通过它访问其他容器。
- 准备 MQTTX CLI 等客户端，并获得向测试主题发布消息的权限。示例使用本地非加密监听器 `1883`，请按部署调整主机、端口、认证和 TLS 设置。
- 使用专用测试目标，或确认可以向现有目标添加测试数据。用管理员账户创建数据库对象，再用应用账户建立连接。

<a id="1-prepare-the-destination"></a>

## 准备目标库

如需在本地启动启用 REST 服务的 IoTDB 2.0.5 测试实例，可运行以下命令。

```bash
docker run -d --name docs-iotdb --hostname docs-iotdb \
  -p 127.0.0.1:18080:18080 -p 127.0.0.1:6667:6667 \
  -e enable_rest_service=true \
  -e cn_internal_address=docs-iotdb \
  -e cn_internal_port=10710 \
  -e cn_consensus_port=10720 \
  -e cn_seed_config_node=docs-iotdb:10710 \
  -e dn_rpc_address=docs-iotdb \
  -e dn_internal_address=docs-iotdb \
  -e dn_rpc_port=6667 \
  -e dn_mpp_data_exchange_port=10740 \
  -e dn_schema_region_consensus_port=10750 \
  -e dn_data_region_consensus_port=10760 \
  -e dn_seed_config_node=docs-iotdb:10710 \
  apache/iotdb:2.0.5-standalone
```

端口 `18080` 用于 REST。运行 `curl -fsS http://127.0.0.1:18080/ping`，确认响应中包含 `"code": 200`。端口 `6667` 用于 IoTDB RPC，可通过 CLI 连接并创建测试数据库。如果 EMQX 运行在独立容器中，请将两个容器接入同一个 Docker 网络，并使用 `http://docs-iotdb:18080` 作为 REST 端点。

启用 IoTDB REST 服务（`enable_rest_service=true`）。本例使用 **REST API** 驱动和**树模型**（Tree Model）。根据 [IoTDB 树模型数据库说明](https://iotdb.apache.org/UserGuide/latest/Basic-Concept/Operate-Metadata_apache.html#_1-1-create-database)创建 `root.sg27`。连接器和 Sink 的 SQL 方言都应选择树模型。当 EMQX 和 IoTDB 共享主机网络时，可使用示例 REST 端点 `http://127.0.0.1:18080`。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **Apache IoTDB**，将名称设为 `docs_iotdb`。
3. 配置连接参数。

   | 字段 | 本示例的值 |
   | --- | --- |
   | **驱动** | `REST API` |
   | **IoTDB REST 服务地址** | 使用实际 REST 端点，例如 `http://127.0.0.1:18080`。 |
   | **SQL 方言** | **树模型**（Tree Model） |
   | **IoTDB 版本** | 与部署的 IoTDB 版本一致。 |
   | **用户名和密码** | IoTDB 的访问凭据。 |
   | **TLS** | 按端点要求配置。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_iotdb_send`。
2. 输入：

   ```sql
   SELECT
     *
   FROM
     "root/#"
   ```

3. 点击**添加动作**，选择 **Apache IoTDB** 并创建 Sink。命名为 `docs_iotdb_sink`，选择已创建的连接器。
4. 将 **SQL 方言**设为**树模型**，将**设备 ID**设为 `root.sg27`。在**写入数据**中添加一行，将**时间戳**设为 `now`、**测量点**设为 `temp`、**数据类型**设为 `float`、**值**设为 `${payload.value}`。保持**对齐时间序列**关闭。
5. 创建 Sink 并保存规则。确认 Sink 已出现在动作输出列表中。先验证基本写入，再调整备选动作和性能设置。

<a id="4-publish-and-verify"></a>

## 发布并验证

在 MQTT 客户端所在机器上执行以下命令。将 `MQTT_HOST` 设为可访问的服务端地址，并按监听器要求添加认证和 TLS 选项。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-iotdb-001 -t root/sg27 -m '{"value":"37.61","device_id":"root.sg27"}'
```

在已连接到 IoTDB 的 CLI 中查询：

```sql
SELECT * FROM root.sg27;
```

查找值为 `37.61` 的新读数 `root.sg27.temp`，核对其时间戳是否与本次发布一致。

重复测试时换用不同的标识或数值，避免把历史记录误认为本次写入。规则和 Sink 指标可辅助排查，是否写入成功以目标系统中的记录为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点测试可达性，检查端点、凭据、TLS 证书及依赖的客户端库或驱动。 |
| 规则未匹配 | 确认消息已到达预期服务端、规则已启用，且其主题过滤器和命名空间匹配当前客户端。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照规则 SQL 核对模板变量，并检查目标对象名称、字段类型和账户权限。 |
| IoTDB 中没有新读数 | 确认连接器和 Sink 均使用树模型，设备 ID 为 `root.sg27`，并检查 REST 服务和 `payload.value` 的映射。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查待处理请求和投递结果。仅当其他动作和 Source 都不依赖此连接器时，才移除连接器。只删除为本次测试创建且不再需要的目标数据或对象。移除规则后，已写入的数据仍会保留。

## 配置选项与行为

本例使用 **REST API**，需填写 REST 服务地址。如果部署使用 **Thrift 协议**，请在**服务器地址**中填写 Thrift 服务地址。选择实际安装的 IoTDB 版本。

使用**表模型**时，请先创建数据库和表，在连接器和 Sink 中选择相同的 SQL 方言，并指定**数据库名称**和**表**。使用**树模型**时，固定的**设备 ID**优先于消息或规则提供的值。**对齐时间序列**默认关闭，启用后一组对齐的时间序列共用一列时间戳。

### 从 CSV 导入写入数据

在**写入数据**中打开**批量设置**，下载所选模型的模板。填写**测点**、**数据类型**和**值**。支持 `boolean`、`int32`、`int64`、`float`、`double` 和 `text`。使用表模型时，将**列类别**设为 `tag`、`field` 或 `attribute`，其中标签须使用字符串。**时间戳**支持占位符，也可用 `now` 或 `now_ms` 取毫秒时间戳，用 `now_us` 取微秒时间戳，用 `now_ns` 取纳秒时间戳。留空时使用当前毫秒时间戳。CSV 文件须小于 1 MB，数据最多 2000 行。导入时会跳过备注列。上传文件并点击**导入**，然后在**写入数据**中核对各行。

有关确认范围、重试、重复投递、缓冲和备选动作，请参见[投递和失败处理](delivery.md)。请根据实测吞吐量和延迟选择生产配置。
