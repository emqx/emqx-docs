---
description: "将 MQTT 消息体写入 Azure Blob Storage，并下载 Blob 验证投递结果。"
---

# 将 MQTT 消息存储到 Azure Blob Storage

本教程将 MQTT 消息体写入 `iot-data` 容器，再下载生成的 Blob，核对文件内容。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 准备 Azure 订阅，并确保有权创建或使用测试存储账户及私有容器，以及获取该账户的访问密钥。
- 确保每个运行此集成的 EMQX 节点均可访问 Azure Storage。
- 在发布测试消息的机器上安装 [MQTTX CLI](https://mqttx.app/zh/cli)。示例使用 `127.0.0.1:1883`，请按实际部署调整监听地址、TLS 和认证参数。

## 在 Azure Storage 中创建容器

1. 在 [Azure 门户](https://portal.azure.com/)打开测试存储账户。如需新建，参见[创建存储账户](https://learn.microsoft.com/zh-cn/azure/storage/common/storage-account-create)。
2. 进入 **Data storage** > **Containers**，点击 **+ Container**。将 **Name** 设为 `iot-data`，保持 **Anonymous access level** 为 **Private (no anonymous access)**，然后点击 **Create**。

   ![在 Azure 门户中创建私有容器 iot-data](./assets/azure-storage-container-create.png)

3. 进入 **Security + networking** > **Access keys**，复制 **Key**，用于配置 EMQX 连接器。

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器** > **创建**。
2. 选择 **Azure Blob Storage**，将连接器命名为 `my-azure`。名称可以包含英文字母和数字。
3. 填写**账户名称**和**访问密钥**，使用前面准备的 Azure 存储账户信息。
4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重试。通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建规则和 Azure Blob Storage Sink

1. 进入**集成** > **规则** > **创建**，将规则 ID 设为 `my_rule`，并在 SQL 编辑器中输入以下语句。

   ```sql
   SELECT
     *
   FROM
       "t/#"
   ```

   可先[测试 SQL](rule-get-started.md#添加动作前测试-sql)，确认规则选出了测试消息。

2. 点击**添加动作**，选择 **Azure Blob Storage**，新建 Sink 并选择连接器 `my-azure`。
3. 将**容器名称**设为 `iot-data`，并选择**上传方式**。首次验证请使用**直接上传**。

   :::: tabs type

   ::: tab 直接上传

   每次规则触发都会生成一个 Blob。此方式适合原始消息体，例如文本、图像或其他二进制数据。

   - **Blob 名称**填写 `msgs/${clientid}_${timestamp}.json`。名称支持占位符，可以用 `/` 指定路径前缀。同一客户端在同一毫秒内发送多条消息时，可能生成相同名称。如需逐条保留，请在名称中使用唯一标识。
   - **对象内容**填写 `${payload}`，直接写入 MQTT 消息体。留空时，EMQX 默认将规则输出的全部字段序列化为 JSON。

   :::

   ::: tab 聚合上传

   聚合上传将多条规则结果写入一个文件，适合存储结构化数据。

   - **Blob 名称**支持 `${action}`（动作名称）、`${node}`（执行上传的 EMQX 节点）、`${datetime.{format}}`（聚合开始时间）和 `${sequence}`（同一时间窗口内的上传序号）。如果省略这些必填占位符，EMQX 会将它们追加为路径后缀。还可使用 `${datetime_until.{format}}` 表示聚合结束时间。时间格式为 `rfc3339utc`（UTC）、`rfc3339`（本地时区）或 `unix`（Unix 时间戳）。其他占位符不适用于聚合名称。
   - **聚合上传文件格式**可选 CSV、JSON Lines 或 Parquet。CSV 可设置**列排序**。选定的列排在前面，其余列按字母顺序排列。使用 Parquet 时，请参阅[Parquet 格式选项](#parquet-格式选项)。
   - **最大记录数**或**时间间隔**先达到任一阈值时，EMQX 会完成并上传当前文件，再为下一文件重新计数和计时。

   :::

   ::::

4. 按需配置[备选动作](delivery.md#备选动作)或[高级设置](#高级设置)。点击**创建**，确认 Sink 出现在规则的**动作输出**中，再点击**保存**。

## 验证投递

1. 使用**直接上传**的示例配置发布测试消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"azure-blob-001","temperature":25.6}'
   ```

2. 在 Azure 门户中打开 `iot-data`，找到 `msgs/` 下新增的 Blob 并下载。确认文件中包含 `test_id` 值 `azure-blob-001` 和温度 `25.6`。
3. 如果测试**聚合上传**，等待达到**时间间隔**或**最大记录数**，再下载生成的文件，确认其中有与测试标识匹配的记录。请确保规则输出字段与文件格式所需的字段一致。

## Parquet 格式选项

Parquet 使用 Avro Schema 定义输出列。请让 Schema 的字段名和类型与规则 SQL 输出一致，否则写入时可能发生序列化错误。

### Parquet Schema (Avro)

可以选择 **Schema Registry 中已添加的 Avro Schema**，在 **Schema 名称**中填写已注册的 Schema 名称。参见 [Schema Registry](schema-registry.md) 和 [Avro Schema 示例](schema-registry-example-avro.md)。

也可以选择 **Avro Schema 定义**，在 **Schema 定义**中输入 JSON。例如：

  ```json
  {
    "type": "record",
    "name": "MessageRecord",
    "fields": [
      {"name": "clientid", "type": "string"},
      {"name": "timestamp", "type": "long"},
      {"name": "payload", "type": "string"}
    ]
  }
  ```

### Parquet 默认压缩算法

支持 `snappy`（默认）、`zstd` 和 `None`。其中 `None` 表示禁用压缩。

### Parquet 最大行组大小

默认值为 `128 MB`。达到大小阈值后，EMQX 会写出当前行组并开始下一个行组。较大的行组通常可降低查询的元数据开销，较小的行组可减少写入时的内存占用。

## 高级设置

使用**聚合上传**时，动作资源配置中的批量大小默认为 `100`，批量等待时间默认为 `10ms`。这两个参数控制动作向 Sink 传递请求的批次。Blob 的生成时机由上传方式中的**最大记录数**和**时间间隔**决定。有关缓冲、请求过期和重试，请参阅[投递与失败处理](delivery.md#缓冲和过期)。

## 排查未收到的记录

先检查规则是否匹配发布主题，再查看动作状态和错误。规则已匹配但无法下载预期文件时，核对目标容器、Blob 名称、访问密钥和网络。如果使用聚合上传，还需检查文件生成阈值、规则输出字段和 Schema。修正后请使用新的测试标识发布消息并重新验证。

## 清理测试资源

先停用测试规则，再移除测试动作及仅供该测试使用的连接器。只删除本次创建且无需保留的 Blob、容器或其他资源。云资源在删除前可能继续产生费用。

## 投递与失败处理

MQTT 发布成功、Blob 上传完成和应用读取是不同的验证环节。有关确认时机、重复投递和故障恢复，请参阅[投递与失败处理](delivery.md)。
