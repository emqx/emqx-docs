---
description: "将 MQTT JSON 字段写入 Amazon S3 Tables 的 Iceberg 表，再通过 Athena 查询写入结果。"
---

# 将 MQTT 消息写入 Amazon S3 Tables

本教程将 MQTT JSON 字段映射到 S3 表存储桶中的 Iceberg 表，并在 Athena 中查询测试记录。目标资源是 S3 Tables 的表存储桶和表。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 准备可供测试的 AWS 账号和资源，且有权在 S3 Tables 中创建表存储桶和命名空间，并通过 Athena 创建和查询表。
- 确保每个运行此集成的 EMQX 节点都能访问 AWS 服务端点。
- 在测试机器上安装 [MQTTX CLI](https://mqttx.app/zh/cli)。示例使用 `127.0.0.1:1883`，请按实际部署调整 MQTT 监听地址、TLS 设置和凭据。

## 选择 AWS 凭证

如果 EMQX 不在 EC2 上运行，或 EC2 实例没有绑定具备所需权限的 IAM 角色，请手动配置访问密钥。

- **手动配置访问密钥**。在连接器中填写**访问密钥 ID**和**访问密钥**。该凭据对应的 IAM 身份必须具备访问目标 S3 Tables 资源和 Athena 所需的权限。参见 [AWS 的访问密钥管理说明](https://docs.aws.amazon.com/IAM/latest/UserGuide/id_credentials_access-keys.html)。
- **通过 EC2 实例角色获取临时凭证**。如果 EMQX 运行在 EC2 上且实例已绑定获授权的 IAM 角色，可将两个访问密钥字段都留空。EMQX 通过 IMDSv2 获取该角色的临时凭证。参见 [Amazon EC2 的 IAM 角色](https://docs.aws.amazon.com/IAM/latest/UserGuide/id_roles_use_switch-role-ec2.html)。

## 准备 S3 表存储桶

表存储桶保存 Iceberg 表的数据和元数据。命名空间用于组织同一存储桶中的表。在 Athena 中，**Catalog** 对应表存储桶的目录，**Database** 对应其中的命名空间。

1. 在 AWS 管理控制台打开 S3，选择 **Table buckets**。
2. 点击 **Create table bucket**，输入表存储桶名称，例如 `mybucket`，再确认创建。
3. 在新建的表存储桶中选择 **Create table with Athena**。如果还没有命名空间，请选择 **Create a namespace**，输入名称并确认，再次选择 **Create table with Athena**。
4. 在 Athena 的 **Query editor** 中，将 **Catalog** 设为此表存储桶对应的目录，例如 `s3tablescatalog/mybucket`，将 **Database** 设为上一步创建的命名空间。确认选择正确后，执行以下 DDL。

     ```sql
     CREATE TABLE testtable (
       c_str string,
       c_long int )
     TBLPROPERTIES ('table_type' = 'ICEBERG');
     ```

5. 查询 `testtable`，确认表已创建且当前为空。

   ```sql
   select * from testtable
   ```

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器** > **创建**。
2. 选择 **S3 Tables**，将连接器命名为 `my-s3-tables`。名称以字母或数字开头，可包含字母、数字、连字符和下划线。
3. 填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **表资源名称（ARN）** | AWS 控制台 **Table buckets** 中显示的目标表存储桶 ARN。 |
   | **访问密钥 ID** 和**访问密钥** | 使用[已选定的 AWS 凭证方式](#选择-aws-凭证)。手动配置时填写两个字段，使用 EC2 实例角色时均留空。 |
   | **启用 TLS** | 默认启用。需要自定义时，参阅[出站 TLS](../tls/index.md#出站-tls)。 |
   | **健康检查超时** | 等待 S3 Tables 连接检查返回结果的最长时间。 |

4. 点击**测试连接**。如果失败，请检查表存储桶 ARN、IAM 权限和网络，或参阅[排查连接测试失败](connector.md#排查连接测试失败)。测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建规则和 S3 Tables Sink

1. 在**集成** > **规则** > **创建**中填写规则 ID，例如 `my_rule`，然后输入以下 SQL。

   ```sql
   SELECT
     payload.str as c_str,
     payload.int as c_long
   FROM
       "t/#"
   ```

   可先[测试 SQL](rule-get-started.md#添加动作前测试-sql)。请确保输出列名和类型与 Iceberg 表定义相符。本例将 `payload.str` 和 `payload.int` 映射为 `c_str` 和 `c_long`。

2. 点击**添加动作**。选择 **S3 Tables**，创建 Sink，并选择连接器 `my-s3-tables`。
3. 配置以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **命名空间** | 在 S3 Tables 中创建的命名空间。如果是多级命名空间，请用点号分隔，例如 `my.name.space`。 |
   | **表** | `testtable` |
   | **最大记录数** | 单个聚合文件可包含的记录数上限，默认 `100000`。 |
   | **时间间隔** | 每个节点在上传前聚合记录的时长，默认 `120s`。达到此时长或记录数上限时，EMQX 完成当前文件并上传。 |
   | **数据文件格式** | `avro`（默认，行式）或 `parquet`（列式）。 |

4. 按需配置[备选动作](delivery.md#备选动作)和[高级设置](#高级设置)。点击**创建**，确认 Sink 出现在规则的**动作输出**中，然后点击**保存**。

## 验证投递

在 MQTT 客户端所在的机器上发布测试消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"str":"s3-tables-001","int":123}'
```

等待达到**时间间隔**或**最大记录数**。在 Athena 中选择配置好的 **Catalog** 和 **Database**，然后执行查询。

```sql
SELECT c_str, c_long FROM testtable WHERE c_str = 's3-tables-001';
```

确认查询结果包含 `c_str = s3-tables-001` 和 `c_long = 123`。复测时请在消息和查询中使用相同的新标识。

## 高级设置

| 字段 | 说明 | 默认值 |
| --- | --- | --- |
| **最小分块大小** | 分块上传的最小块大小。数据会先在内存中累积，直至达到此大小。 | `5 MB` |
| **最大分块大小** | 单个上传分块的大小上限。 | `5 GB` |

## 排查未查询到的记录

- 如果规则未匹配，检查发布主题是否符合规则的主题过滤器。
- 如果动作失败，核对表存储桶 ARN、命名空间、表名、AWS 凭据和 IAM 权限，并查看动作错误。
- 如果上传成功但追加数据失败，检查规则输出的列名和类型是否匹配 Iceberg 表。
- 如果查询不到新记录，先等待达到文件上传阈值，再核对 Athena 的目录、命名空间和测试标识。

## 清理测试资源

停用测试规则，再移除测试动作及仅供此测试使用的连接器。仅清理本次创建、无需保留的测试数据和云资源。云资源在删除前可能继续产生费用。

## 投递与失败处理

MQTT 发布成功、文件上传完成和 Athena 查询到记录是不同的验证环节。有关确认时机、重试、缓冲和故障恢复，请参阅[投递与失败处理](delivery.md)。
