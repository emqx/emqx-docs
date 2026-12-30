---
description: "将 MQTT 消息写入 BigQuery，并通过查询目标表确认消息已送达。"
---

# 将 MQTT 消息写入 BigQuery

创建连接器和规则，选择与 BigQuery 表结构对应的 MQTT 字段，再通过 Sink 写入记录。发布测试消息后，在 BigQuery 中查询写入结果。

## 前提条件

已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。另需准备有权写入 BigQuery 测试表的服务账号。确保每个 EMQX 节点都能访问所需的 Google Cloud 端点。使用容器部署时，连接器中的 `127.0.0.1` 指向 EMQX 容器自身。

在测试机器上安装 [MQTTX CLI](https://mqttx.app/cli)。示例使用 `127.0.0.1:1883`，请按实际部署调整 MQTT 监听地址、TLS 和认证参数。

## 准备 BigQuery

按所选认证方式完成对应配置，再创建数据集和数据表。

### 创建服务账号凭证

使用**服务账号 JSON**认证时，在 Google Cloud 中创建[服务账号](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount)，为其授予目标表所需的权限，例如 **BigQuery Data Editor**。在该账号的**密钥**页选择**添加密钥** → **创建新密钥**，下载 JSON 文件并妥善保存。

### 配置工作负载身份联合

工作负载身份联合（WIF）通过 Google Cloud Security Token Service（STS）将外部身份提供商发出的令牌换成临时 Google Cloud 令牌，再模拟已授权的服务账号。EMQX 自动续期，无需上传长期服务账号密钥。

1. 在 Google Cloud 控制台进入 **IAM 和管理** → **工作负载身份联合**，创建工作负载身份池，记录池 ID 和项目编号。
2. 添加身份提供商并记录其 ID。使用 OIDC 时，从外部身份提供商获取 OAuth 2.0 客户端 ID、客户端密钥和令牌端点 URI。
3. 授权外部身份模拟有权访问 BigQuery 数据集和表的服务账号，并记录该账号的邮箱。具体步骤见 [Google Cloud WIF 配置指南](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers)。

以 [Microsoft Entra ID](https://portal.azure.com/) 为例，注册公开 API 的应用并创建客户端密钥。配置连接器时使用以下值。

| 连接器字段 | 值 |
| --- | --- |
| **OAuth Token 端点 URI** | `https://login.microsoftonline.com/<tenant-id>/oauth2/v2.0/token` |
| **OAuth 客户端 ID** | 应用程序（客户端）ID，格式为 GUID |
| **OAuth 客户端密钥** | 为该应用创建的客户端密钥 |
| **OAuth 请求范围** | `api://<application-id>/.default` |

请求目标应用的 scope，并确保令牌的 `aud` 声明符合 GCP WIF 提供商的受众配置。参阅 [Microsoft OAuth 2.0 客户端凭证流](https://learn.microsoft.com/zh-cn/entra/identity-platform/v2-oauth2-client-creds-grant-flow)。

授权模拟服务账号时，按提供商的 `google.subject` 属性映射填写主体。如果映射到 `assertion.oid`，请使用 Azure 门户**企业应用程序**中服务主体的**对象 ID**。

### 附加服务账号前提条件

使用**附加服务账号**认证时，每个使用该凭据的 EMQX 节点都须运行在已附加服务账号的 Compute Engine 实例上。实例 OAuth 访问范围须允许访问 BigQuery。可使用 `cloud-platform` 范围，再通过 IAM 角色限制服务账号的权限。参阅 [Google Cloud 服务账号](https://cloud.google.com/compute/docs/access/service-accounts?hl=zh-cn)。

EMQX 会从实例元数据端点获取项目 ID 和访问令牌。此项目用作默认项目。如果服务账号有权访问其他项目，可通过 Sink 的**项目 ID**选择该项目。

### 在 GCP 中创建数据集和数据表

1. 在 Google Cloud 控制台进入 **BigQuery** → **Studio**。在**探索器**中打开项目菜单，选择**创建数据集**。
2. 选择新建的数据集，点击**创建表**。将数据源设为**空表**，输入表名，并以文本方式输入以下架构。

     ```
     clientid:string,payload:bytes,topic:string,publish_received_at:timestamp
     ```

3. 创建表后，通过数据集的**共享**入口添加服务账号邮箱，授予目标表所需的写权限。用于验证的账号还需读取权限。
4. 选择目标表并点击**查询**，运行以下 SQL 检查表是否可访问。请替换示例中的项目、数据集和表名。

   ```sql
     SELECT * FROM `my_project.my_dataset.my_tab` LIMIT 1000
     ```

更多步骤见 [BigQuery 控制台快速入门](https://cloud.google.com/bigquery/docs/quickstarts/load-data-console)。

## 创建 BigQuery 连接器

1. 在 Dashboard 中进入**集成** → **连接器** → **创建**，选择 **BigQuery** 并点击**下一步**。
2. 输入集群内唯一的连接器名称（如 `my_bigquery`）和描述。
3. 在**认证**中选择一种方式。

   - **服务账号 JSON**：上传前面下载的 JSON 密钥文件。
   - **工作负载身份联合（WIF）**：填写 GCP 项目 ID、项目编号、要模拟的服务账号邮箱、工作负载身份池 ID 和提供商 ID。在初始令牌配置中选择 **OIDC 客户端凭证**，填写 OAuth Token 端点 URI、客户端 ID 和密钥。提供商要求时填写请求范围。
   - **附加服务账号**：无需输入凭据。EMQX 使用实例元数据端点提供的项目 ID 和访问令牌。

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

自 EMQX 6.3.3 起，WIF 初始令牌配置中的**启用 TLS**控制对 OIDC Token 端点的请求。TLS 和服务端证书验证默认开启。若该端点的证书由私有 CA 签发，请提供相应的 CA 证书。随后对 Google 令牌端点的请求使用节点级[出站 CA 信任库](connector.md#配置出站-tls)验证服务端证书。

## 创建 BigQuery Sink 规则

1. 在 Dashboard 中进入**集成** → **规则** → **创建**，将规则 ID 设为 `my_rule`。
2. 输入以下 SQL。自定义查询时，确保选出的字段与表列及 Sink 所需字段一致。可在[添加动作前测试 SQL](rule-get-started.md#添加动作前测试-sql)。

   ```sql
   SELECT
     clientid,
     topic,
     base64_encode(payload) AS payload,
     timestamp/1000 AS publish_received_at
   FROM
     "t/bq"
   ```

3. 点击**添加动作**，选择 **BigQuery**，为新动作输入名称并选择刚创建的连接器。
4. 填写目标**数据集**和**表**。如果目标表位于其他项目，在**项目 ID**中指定该项目。该值仅覆盖此 Sink 的目标项目。留空时使用连接器从认证配置取得的项目 ID。
5. 按需配置[备选动作](delivery.md#备选动作)和[高级设置](#高级设置)。创建 Sink 后，确认其出现在规则的动作输出中，再保存规则。

## 验证投递

在 MQTT 客户端所在的机器上发布测试消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/bq' -m '{"test_id":"bigquery-001","temperature":25.6}'
```

在 BigQuery Studio 中替换项目、数据集和表名，然后运行以下查询。

```sql
SELECT clientid, topic, CAST(payload AS STRING) AS message, publish_received_at
FROM `my_project.my_dataset.my_tab`
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

确认 `topic` 为 `t/bq`，且 `message` 包含 `bigquery-001`。规则对消息体进行 Base64 编码，作为 BigQuery 的 `BYTES` 列输入。查询将存储的字节转换为可读文本。

## 高级设置

Sink 的默认**批量大小**为 `1000` 条记录。按写入延迟和请求数量一起调整批量大小与批量等待时间。参阅[批量写入](delivery.md#批量写入)及[缓冲和过期](delivery.md#缓冲和过期)。

## 排查未送达的记录

检查规则的匹配和失败计数，以及动作状态和错误详情。规则未匹配时，核对发布主题和 SQL 过滤条件。如果规则已匹配，检查目标项目、数据集、表、服务账号权限、网络和表架构。修正后用新的测试 ID 发布，并在目标表中查询确认。

## 清理测试资源

先停用测试规则，再移除测试动作和仅供该测试使用的连接器。仅清理本次测试创建的资源和记录。云资源在保留期间可能继续计费。

## 投递与失败处理

关于批量写入、缓冲、重试和备选动作，请参阅[投递与失败处理](delivery.md)。发布消息、BigQuery 接收记录和查询结果是三个验证环节。
