---
description: "将 MQTT 消息体写入 S3，再在 Databricks 中查询生成的 JSON 文件。"
---

# 在 Databricks 中查询 MQTT 消息

EMQX 将 MQTT 消息体作为 JSON 文件写入 S3。本教程介绍如何让 Databricks 访问这些文件，并在 Notebook 中查询一条测试消息。

如果需要将规则输出直接写入 Delta 表，请参阅[通过 Databricks Zerobus 写入 MQTT 数据](databricks-zerobus.md)。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 准备 Databricks 工作区、可供测试的 S3 路径，以及有权配置 Unity Catalog 的 External Location 和查询数据的账号。确认每个运行该集成的 EMQX 节点都能访问对应的 S3 端点。
- 在发布测试消息的机器上安装 [MQTTX CLI](https://mqttx.app/cli)。示例使用 `127.0.0.1:1883`，请根据实际部署调整 MQTT 地址、TLS 和认证参数。

## 配置 S3 External Location

本节涉及三个 Databricks 概念。

- **Workspace** 是访问 Databricks 资源和运行 Notebook 的工作区。
- **External Location** 在 Unity Catalog 中关联 S3 路径与 Storage Credential。获得访问权限后，可以在 Databricks 中查询该路径下的文件。
- **Storage Credential** 用于授权 Databricks 访问云存储。

1. 在 AWS 中创建专用私有存储桶，或在现有存储桶中划出专用测试前缀。示例使用 `s3://emqx-docs-example/emqx-iot-data-new/`，请将 `emqx-docs-example` 替换为实际存储桶名。
2. 为 EMQX 使用的 AWS 身份授予目标前缀的上传权限。使用独立于 Databricks 查询身份的写入凭据。
3. 在 Databricks 中进入 **Catalog** > **Govern** > **External locations**。

   ![在 Catalog 的 Govern 菜单中打开 External locations](./assets/databricks-external-locations.png)

4. 点击 **Create location**。填写 **External location name**，将 **Storage type** 设为 **S3**，在 **URL** 中输入测试 S3 路径，并选择有权读取该路径的 **Storage credential**。为执行查询的身份授予访问权限。参见 [创建 External Location](https://docs.databricks.com/aws/en/connect/unity-catalog/cloud-storage/external-locations)。

   ![创建 S3 External Location 时填写的字段](./assets/databricks-create-external-locations.png)

5. 选择能够访问该 External Location 的计算资源，确认存储凭据可读取目标路径。

EMQX 通过 S3 写入普通文件。Databricks 查询的是 External Location 指向的文件，托管 Delta 表和工作区内部存储不在本示例范围内。

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器** > **创建**。
2. 选择 **Amazon S3**，将连接器命名为 `my-databricks`。名称以字母或数字开头，可以包含字母、数字、连字符和下划线。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **主机** | 目标存储桶所在 AWS 区域的 S3 端点，例如 `s3.us-east-1.amazonaws.com`。 |
   | **端口** | `443`，并启用 TLS。 |
   | **访问密钥 ID** 和 **私有访问密钥** | 配置 External Location 时为 EMQX 配置的 AWS 写入凭据。 |

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重试。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建规则和 Amazon S3 Sink

1. 进入**集成** > **规则** > **创建**，填写**规则 ID**，并输入以下 SQL。可先[测试 SQL](rule-get-started.md#添加动作前测试-sql)，确认能选出示例数据。

   ```sql
   SELECT
     *
   FROM
       "t/#"
   ```

2. 点击**添加动作**，选择 **Amazon S3**，新建 Sink 并选择连接器 `my-databricks`。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **存储桶** | 测试存储桶，例如 `emqx-docs-example`。此字段支持占位符，解析后的存储桶必须已存在。 |
   | **上传方式** | **直接上传**。 |
   | **对象键** | `emqx-iot-data-new/${clientid}_${timestamp}.json`，其中 `${clientid}` 是客户端 ID，`${timestamp}` 是消息时间戳。 |
   | **对象内容** | `${payload}`，将 MQTT 消息体作为对象内容。 |
   | **ACL** | 按存储桶策略配置，保持对象私有。如果存储桶设置了 **Bucket owner enforced**，清空此字段。 |

4. 创建 Sink，确认它出现在规则的**动作输出**中，然后保存规则。

## 验证投递

1. 在 MQTT 客户端所在机器上发布测试消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"databricks-001","temperature":25.6}'
   ```

2. 在 Databricks 的 **Workspace** 中选择 **Create** > **Notebook**。连接可访问 Unity Catalog 的 External Location 的计算资源，将单元格语言设为 **SQL**，替换存储桶名后运行以下查询。

   ```sql
   SELECT * FROM json.`s3://emqx-docs-example/emqx-iot-data-new/`
   WHERE test_id = 'databricks-001';
   ```

   确认结果包含 `test_id = 'databricks-001'` 和 `temperature = 25.6`。复测时更换测试标识，并在查询中使用同一标识。

## 其他上传格式

直接上传会按对象键分别写入文件。对象内容留空时，默认写入包含规则输出字段的 JSON。为每条消息保留独立对象时，请确保对象键唯一。

聚合上传可将多条规则结果写入同一文件。达到**最大记录数**或**时间间隔**任一条件时，EMQX 会完成并上传文件。配置聚合对象键时，可使用 `${action}`、`${node}`、`${sequence}`、`${datetime.{format}}` 和 `${datetime_until.{format}}`。日期格式支持 `rfc3339utc`、`rfc3339` 和 `unix`。缺少必填占位符时，EMQX 会将其追加为对象键的路径后缀。**列排序**仅适用于 CSV。

可用聚合格式和 multipart 上传设置见 [Amazon S3 集成](s3.md#聚合文件设置)。请选择与 CSV、JSON Lines 或 Parquet 等实际文件格式匹配的 Databricks 读取方式。

## 排查查询不到数据的问题

- **S3 中没有文件**：检查规则是否匹配测试主题，再核对 Sink 状态、存储桶、对象键、AWS 凭据及写入权限。
- **S3 中已有文件**：检查 External Location 的路径是否覆盖对象所在前缀，存储凭据是否有读取权限，查询账号和计算资源是否可访问该位置，以及读取格式是否与文件一致。

## 清理测试资源

先停用测试规则，再移除测试 Sink 及仅由此测试使用的连接器。只删除本次创建且不需要保留的测试对象或资源。

## 投递与失败处理

EMQX 接收 MQTT 消息、S3 完成对象写入、Databricks 查询到记录是三个验证环节。有关确认时机、缓冲、过期、重试和[备选动作](delivery.md#备选动作)，请参阅[投递与失败处理](delivery.md)。
