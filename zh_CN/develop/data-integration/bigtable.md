---
description: "将 MQTT 消息正文写入 Bigtable 单元格，并验证行键和单元格值。"
---

# 将 MQTT 数据写入 Bigtable

创建连接器和规则，将 MQTT 消息正文写入 Bigtable，再在目标表中检查行键及单元格值。

## 前提条件

- 已有可用的 EMQX Enterprise 部署，并有权在 Dashboard 中创建连接器、规则和动作（Sink）。
- 确认每个 EMQX 节点都能访问目标端点，并满足端口、认证和 TLS 要求。`127.0.0.1` 指向当前进程所在的网络命名空间，只有共享同一网络命名空间时才能用它访问另一容器。
- 准备 MQTTX CLI 等客户端，并确保有权向示例主题发布消息。命令使用本地的非加密监听器 `1883`，请按部署调整主机、端口、凭据和 TLS 设置。
- 使用专用测试目标，或确认允许向现有目标添加测试数据。用管理员身份创建数据库对象，再为连接器配置应用账户。

<a id="1-prepare-the-destination"></a>

## 准备目标表

### 在 GCP 中创建和管理 Bigtable 资源

在 EMQX 中配置 Bigtable 数据集成前，请先在 Google Cloud 中创建目标 Bigtable 资源。

1. 在 Google Cloud 控制台中，进入 **Bigtable** 页面。
2. 创建或选择一个 Bigtable 实例。创建实例时，**实例名称**仅用于在 Google Cloud 控制台中显示，可填写易于识别的名称，例如 `EMQX MQTT Messages`；**实例 ID** 是后续在 EMQX 中配置的值，建议使用简单的唯一标识，例如 `emqxinst`。
3. 创建一张表，并记录表 ID，例如 `mqtt_messages`。
4. 在表中创建至少一个列族，例如 `cf`。

   ::: tip

   EMQX 中使用的是**实例 ID** 和**表 ID**，不是 Google Cloud 控制台中的实例显示名称，也不是 `projects/<project-id>/instances/<instance-id>` 这类完整资源名称。

   :::

### 创建服务账号凭证

如需使用**服务账号 JSON**认证方式，您需要在 Google Cloud 中创建一个服务账号，并生成 JSON 格式的密钥。

1. 在您的 GCP 账户中创建一个[服务账号](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount)。
2. 授予该服务账号写入 Bigtable 实例和表所需的权限。例如，分配允许对目标表执行数据读写操作的 Bigtable 角色。
3. 点击已创建服务账号的电子邮件地址。
4. 点击**密钥**选项卡，在**添加密钥**下拉列表中选择**创建新密钥**，并以 JSON 格式下载密钥。

   ::: tip

   请妥善保存服务账号密钥。后续创建 Bigtable 连接器时需要使用该密钥。

   :::

### 配置工作负载身份联合

工作负载身份联合（WIF）允许 EMQX 无需持有长期有效的服务账号密钥文件即可访问 GCP 资源。EMQX 会将从外部身份提供商（如 Microsoft Azure）获取的 token 通过 GCP Security Token Service 交换为临时 GCP token，再使用该 token 模拟指定的 GCP 服务账号。Token 续期由 EMQX 自动处理。

如需使用 WIF，请在创建连接器前在 GCP 项目中完成以下配置：

1. 在 Google Cloud 控制台中，进入 **IAM 和管理** -> **工作负载身份联合**，创建工作负载身份池，并记录**池 ID** 和**项目编号**。
2. 向该池添加提供商并记录**提供商 ID**。如使用基于 OIDC 的认证，请从外部身份提供商获取 OAuth 2.0 客户端凭证，包括客户端 ID、客户端密钥、令牌端点 URI 和请求范围。
3. 授予工作负载身份池权限，使其能够模拟具有 Bigtable 实例和表访问权限的 GCP 服务账号，并记录服务账号邮箱。
4. 记录 Bigtable 资源所在项目的 **GCP 项目 ID**。

::: tip

详细配置步骤请参阅[配置工作负载身份联合](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers?hl=zh-cn)。

:::

示例：Microsoft Azure（Entra ID）

在 [Microsoft Entra ID](https://portal.azure.com/) 中注册一个公开 API 的应用程序，并为其创建客户端密钥。配置连接器时使用以下值：

| 连接器字段 | 值 |
| --- | --- |
| **OAuth Token 端点 URI** | `https://login.microsoftonline.com/<租户 ID>/oauth2/v2.0/token` |
| **OAuth 客户端 ID** | 应用程序（客户端）ID，格式为 GUID |
| **OAuth 客户端密钥** | 为该应用程序生成的客户端密钥 |
| **OAuth 请求范围** | `api://<应用程序 ID>/.default` |

::: note

请求目标应用的 `scope`，并确保返回令牌的 `aud` 声明符合 GCP WIF 提供商的受众配置。授予服务账号模拟权限时，须按提供商的 `google.subject` 属性映射填写主体。如果映射到 `assertion.oid`，请使用 Azure 门户**企业应用程序**中的服务主体**对象 ID**。

:::

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 EMQX Dashboard 中进入**数据集成** -> **连接器** -> **创建**。
2. 选择 **Bigtable**，将连接器命名为 `docs_bigtable`。
3. 配置连接参数。

   | 字段 | 本示例的设置 |
   | --- | --- |
   | **认证方式** | **服务账号 JSON**（Service Account JSON） |
   | **GCP 服务账号凭据** | 上传服务账号密钥 JSON 文件。 |
   | **TLS** | 保持 Bigtable 服务连接的 TLS 和服务端证书验证开启。两项默认开启。 |

   如需避免使用服务账号密钥，可以选择：

   - **工作负载身份联合（WIF）**。填写 GCP 项目 ID 和项目编号、服务账号邮箱、工作负载身份池和提供方 ID，以及 OIDC 令牌端点、客户端 ID 和客户端密钥。凭证类型选择 **OIDC 客户端凭证**。如果提供方有要求，还需设置请求范围或受众。参见 [Bigtable 的 WIF 配置](#配置工作负载身份联合)。
   - **附加服务账号**。在目标 Bigtable 实例和表所属项目的 Compute Engine 实例上运行每个 EMQX 节点。为实例附加具有目标资源 IAM 访问权限的服务账号，并为实例设置可访问 Bigtable 的 OAuth 访问范围，例如 `cloud-platform`。EMQX 从实例元数据获取项目 ID 和访问令牌，连接器无需填写其他认证字段。

   自 EMQX 6.3.3 起，通过 WIF 初始令牌配置中的**启用 TLS**控制向 OIDC 令牌端点发起的请求是否使用 TLS。TLS 和服务端证书验证默认开启。如果端点使用私有 CA 签发的证书，请提供签发者的 CA。后续访问 Google 令牌端点时，使用节点级的出站 CA 信任库验证服务端证书。

4. 点击**测试连接**。如果测试失败，请参阅[排查连接测试失败](connector.md#排查连接测试失败)，修正后重新测试。
5. 测试通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**，将规则 ID 设为 `docs_bigtable_send`。
2. 输入以下规则 SQL：

   ```sql
   SELECT
     clientid AS rk,
     'cf' AS fn,
     '' AS cq,
     payload AS v,
     publish_received_at * 1000 AS tm
   FROM
     "t/bigtable"
   ```

3. 点击**添加动作**，选择 **Bigtable** 并新建 Sink 动作。将其命名为 `docs_bigtable_sink`，选择前面创建的连接器。
4. 将**实例 ID**设为 Bigtable 实例的 ID，**表 ID**设为 `mqtt_messages`。两项均填写短 ID。将**行键**设为 `rk`。添加一个 **Set Cell** 变更，将**列族**设为 `fn`、**列限定符**设为 `cq`、**时间戳（微秒）**设为 `tm`、**值**设为 `v`。直接填写规则输出字段名，无需使用 `${...}`。
5. 创建 Sink 后保存规则，确认 Sink 出现在规则的动作输出列表中。先验证基本写入，再调整可选的备选动作和性能参数。

<a id="4-publish-and-verify"></a>

## 发布并验证

1. 在 MQTT 客户端所在机器执行命令。将 `MQTT_HOST` 设为可访问的服务端地址，按监听器要求添加认证和 TLS 选项。

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-bigtable-001 -t t/bigtable -m '{"sample_id":"docs-bigtable-001","msg":"hello Bigtable"}'
   ```

2. 在 Google Cloud Bigtable 控制台打开 `mqtt_messages`，读取行键为 `docs-bigtable-001`、列族为 `cf`、列限定符为空的单元格。确认最新单元格值包含 `docs-bigtable-001`。时间戳单位为微秒。

   重复测试时换用不同的样本 ID 或测试值，以便区分新旧写入。EMQX 规则和 Sink 统计可辅助定位故障，验收时请核对目标表中的记录。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器未连接 | 从 EMQX 节点验证可达性，检查端点、凭据、TLS 证书及所需的驱动或客户端库。 |
| 规则未匹配 | 确认消息发布到预期服务端、规则已启用、主题过滤器和命名空间均匹配。 |
| 规则匹配但写入失败 | 查看 Sink 错误，对照 SQL 输出字段和动作字段，检查目标对象名称、字段类型和账户权限。 |
| Bigtable 写入异常 | 直接使用输出字段名 `rk`、`fn`、`cq`、`tm`、`v`，并检查列族 `cf` 是否存在。 |

## 清理

停止测试发布者，停用不再需要的测试规则。移除 Sink 前，检查未完成请求和投递结果。仅在没有其他动作或 Source 依赖连接器时移除它。只删除为本次测试创建且不再需要的记录或对象。删除规则后，已经写入的数据仍保留。

## 配置选项与行为

每个 EMQX 节点上的连接器池大小默认为 `8`。Sink 的**批量请求大小**默认为 `1000`。请根据实测请求量和延迟调整。

Bigtable Sink 字段使用规则输出字段名 `rk`、`fn`、`cq`、`tm` 和 `v`。本例使用 Set Cell。后续写入如果使用相同的行键、列和时间戳，可能替换同一单元格版本。

有关确认范围、重试、重复、缓冲和备选动作，请参见[投递和失败处理](delivery.md)。一次示例写入成功只能验证当前配置。生产环境的参数应根据实测需求选择。

## 高级设置

本节介绍 Bigtable 连接器和 Sink 的常用高级设置。

### 连接器高级设置

| 字段 | 说明 | 默认值 |
| --- | --- | --- |
| **连接池大小** | 连接到 Bigtable 的连接池大小。 | `8` |
| **连接超时** | 建立 Bigtable 连接的超时时间。 | `5s` |
| **启动超时时间** | 启动连接器的超时时间。 | `5s` |
| **健康检查间隔** | Bigtable 连接健康检查间隔。 | `15s` |
| **健康检查超时** | 连接器健康检查超时时间。 | `60s` |

### Sink 高级设置

| 字段 | 说明 | 默认值 |
| --- | --- | --- |
| **缓存池大小** | 用于处理并发送数据到 Bigtable 的缓存工作进程数量。 | `16` |
| **调度策略** | 将请求分发到缓存工作进程的策略。默认策略按 MQTT 客户端 ID 分发请求。 | `按客户端 ID` |
| **请求超期** | 请求进入缓存区后的最长有效时间。如果请求在发送或收到确认前过期，则视为已过期。 | `45s` |
| **健康检查间隔** | Bigtable 连接健康检查间隔。 | `15s` |
| **健康检查间隔抖动** | 添加到健康检查间隔的随机抖动时间。 | `0ms` |
| **健康检查超时** | 连接器健康检查超时时间。 | `60s` |
| **缓存队列最大长度** | 每个缓存工作进程的最大缓存队列大小。 | `256MB` |
| **最大批量请求大小** | 单次批量写入的最大记录数。设置为 `1` 可禁用批量写入。 | `1000` |
| **请求模式** | 请求模式。异步模式下，写入 Bigtable 不会阻塞 MQTT 消息发布流程。 | `异步` |
| **请求飞行队列窗口** | 异步模式下允许的最大飞行请求数。需要限制异步并发时，将其设为 `1`。顺序还受调度策略、重试和目标端行为影响。 | `100` |

连接池大小按 EMQX 节点计算。请根据集群负载一起调整连接池、缓存池、调度策略、批量大小和飞行窗口，并用接近实际场景的负载验证配置。
