# 认证

身份认证是物联网应用的重要组成部分，可以帮助有效阻止非法客户端的连接。为了提供更好的安全保障，EMQX 支持多种认证机制，此外，EMQX 还支持 TLS 的双向认证（X.509 证书认证）和基于 PSK 的 TLS/DTLS 认证，在一定程度上满足了客户端和服务端之间的身份验证要求。

本节将向您介绍 EMQX 认证的基本概念和使用方式。

:::tip
EMQX 默认未开启认证功能，即允许所有客户端链接，如在生产环境中使用，请提前配置好至少一种认证方法。
:::

## 认证机制

EMQX 支持的认证机制包括 X.509 证书认证、JWT 认证、密码认证、基于 MQTT 5.0 协议的增强认证以及 PSK 认证。

### X.509 证书认证

EMQX 支持使用 [X.509 证书认证](./x509.md) 进行客户端认证。通过在 EMQX 中使用 X.509 证书认证，客户端和服务器可以通过 TLS/SSL 建立安全连接，确保通信双方的真实性和传输数据的完整性。EMQX 支持单向和双向认证：单向认证中，只有服务器被客户端认证；双向认证中，客户端和服务器相互验证对方的证书。这种灵活性适应了不同级别的安全需求和部署场景。

### JWT 认证

[JSON Web Token（JWT）](https://jwt.io/) 是一种基于 Token 的认证机制，它不需要服务器来保留客户端的认证信息或会话信息。客户端可以在密码或用户名中携带 Token，EMQX 通过预先配置的密钥或公钥对 JWT 签名进行验证。

此外，如果用户配置了 JWKS 端点，EMQX 也支持通过从 JWKS 端点查询到的公钥列表对 JWT 签名进行验证，从而能够批量为客户端签发认证信息。

### 密码认证

密码认证是最简单，也是使用最多的认证方式。此时，客户端需要提供能够表明身份的凭据，例如用户名、客户端 ID 以及对应的密码，或是 TLS 证书中的一些字段（例如证书公用名称）。这些身份凭据会提前存储到特定数据源（数据库）中，密码通常都会以加盐后散列的形式存储。

EMQX 支持通过密码进行身份验证。启用密码认证后，当客户端尝试连接时，需按要求提供身份凭证信息，EMQX 会在数据库中发起查询，并将返回得到的密码与客户端提供的信息进行匹配，匹配成功后，EMQX 将接受该客户端的连接请求。

<img src="./assets/emqx-authn-flow.png" alt="EMQX 密码认证流程" style="zoom:67%;" />

除简单便捷的内置数据库外，EMQX 还支持通过与多类后端数据库的集成提供密码认证，包括 MySQL、PostgreSQL、MongoDB 和 Redis。

此外，EMQX 也支持通过 HTTP 方式对接用户自己开发的服务，借此实现更复杂的认证逻辑。

### MQTT 5.0 增强认证

[MQTT 5.0 增强认证](https://www.emqx.com/zh/blog/mqtt5-enhanced-authentication)是对密码认证的扩展，增强认证特性允许使用各种更安全的认证机制，例如 SCRAM 认证、Kerberos 认证等。目前 EMQX 具体实施了 SCRAM 认证，并支持将认证数据存储在内置数据库中或通过 REST API 访问外部 HTTP 服务获取认证数据。

### PSK 认证

EMQX 的[预共享密钥（PSK）认证](../../../develop/tls/psk.md)使用客户端和 EMQX 共享的密钥对 TLS 连接进行认证。使用兼容的无证书 PSK 密码套件时，客户端和 EMQX 无需证书即可建立 TLS 连接，有助于降低资源受限环境中的证书管理开销。使用 RSA-PSK 密码套件时，仍需提供 RSA 服务端证书及其私钥。

## EMQX 认证器

按照认证方式和数据源来划分，EMQX 内置了以下认证器：

| 认证方式 | 数据源      | 说明                                                |
| -------- | ----------- | --------------------------------------------------- |
| 密码认证 | 内置数据库  | [使用内置数据库（Mnesia）进行密码认证](./mnesia.md) |
| 密码认证 | MySQL       | [使用 MySQL 进行密码认证](./mysql.md)                 |
| 密码认证 | PostgreSQL  | [使用 PostgreSQL 进行密码认证](./postgresql.md)       |
| 密码认证 | MongoDB     | [使用 MongoDB 进行密码认证](./mongodb.md)           |
| 密码认证 | Redis       | [使用 Redis 进行密码认证](./redis.md)               |
| 密码认证 | LDAP        | [使用 LDAP 进行密码认证](./ldap.md)                 |
| 密码认证 | HTTP Server | [使用 HTTP 服务进行密码认证](./http.md)             |
| JWT      | --          | [JWT 认证](./jwt.md)                                |
| 增强认证 | 内置数据库  | [MQTT 5.0 增强认证（SCRAM 认证）](./scram.md)       |
| 增强认证 | HTTP 服务   | [基于 REST API 的 MQTT 5.0 增强认证 （SCRAM 认证）](./scram_restapi.md) |
| 增强认证 | Kerberos    | [MQTT 5.0 增强认证 - Kerberos](./kerberos.md)          |
| 规则认证 | --          | [Client-info 认证](./cinfo.md)                      |

## 认证链

EMQX 允许创建多个认证器构成一条认证链，认证器将按照在链中的位置顺序执行，如果在当前认证器中未检索到身份凭证，将会切换至链上的下一个启用的认证器继续认证。认证链中的每个认证器必须是不同类型的（例如，一个 HTTP，一个 LDAP，一个内置数据库）。

::: tip

当前，EMQX 仅支持为 MQTT 客户端创建认证链。网关不支持认证链，仅支持使用单个认证器。

:::

### 认证链的工作机制

当启用认证链后，EMQX 会按照配置的顺序依次执行认证器，直到认证成功或所有认证器都执行完毕。

以密码认证为例，其执行流程如下：

1. **评估调用条件（如已配置）：**
    如果某个认证器配置了[调用条件](#认证器调用条件)，EMQX 会首先基于客户端属性信息（如 `listener`、`clientid`、`username` 等）评估该表达式。
   - 若表达式计算结果为 `true`，则执行该认证器；
   - 否则跳过此认证器。
2. **执行认证器：**
   - 如果找到了凭证且验证通过（如密码正确），则认证成功，允许客户端连接；
   - 如果找到了凭证但验证失败，则拒绝连接；
   - 如果未找到凭证，则继续尝试下一个认证器。
3. **处理已禁用的认证器和后端故障：**
    EMQX 会跳过已禁用的认证器。认证器后端发生故障（例如数据库不可用）时，EMQX 根据[后端故障处理配置](#配置认证后端故障处理)，继续执行下一个认证器或拒绝客户端。
4. **回退行为：**
    如果所有认证器都被跳过或均未能认证成功，EMQX 默认会拒绝客户端连接。

![EMQX 认证链](./assets/authn-chain.png)

### 认证器调用条件

从 EMQX 5.9 开始，您可以为每个认证器配置一个调用条件，用于判断是否应触发该认证器来认证当前客户端。

调用条件是一个 [Variform 表达式](../../configuration/configuration.md#variform-表达式)，可基于客户端属性信息（例如 `listener`, `username`, `clientid` 等）进行逻辑判断。如果表达式的计算结果不是 `true`，该认证器将被跳过。

此功能在认证链中实现更灵活的认证逻辑。它允许对认证逻辑进行细粒度控制，例如根据客户端连接的不同监听器或客户端属性应用不同的认证器。这样，EMQX 只在合适的情况下调用认证器，避免了对外部系统的无谓请求。

#### 调用条件中支持的客户端属性

调用条件中支持的客户端属性包括：

- `username`：客户端的用户名
- `password`：客户端的密码
- `clientid`：客户端的客户端 ID
- `client_attrs.*`：客户端的自定义属性
- `cert_common_name`：客户端 TLS 证书中的主体字段
- `cert_subject`：客户端 TLS 证书中的公共名称（CN）
- `peersni`：TLS 客户端发送的 SNI（服务器名称指示）
- `listener`：监听器 ID（例如 `tcp:default`）
- `zone`：关联的配置区

#### 调用条件示例

- 仅对通过 `tcp:default` 监听器连接的客户端启用 HTTP 认证器：

  ```
  str_eq(listener, 'tcp:default')
  ```

- 仅对通过 `ssl:default` 监听器连接的客户端启用 PostgreSQL 认证器：

  ```
  str_eq(listener, 'ssl:default')
  ```

如果需要在同一认证链中同时使用 JWT 认证器和密码认证器，可以为 JWT 认证器配置以下调用条件：

```
is_jwt(password)
```

从 EMQX 6.3.0 开始，仅当密码在结构上是 JWT 时，该调用条件才返回 `true`。对于 JWT 密码，EMQX 会执行 JWT 认证器。如果密码不是 JWT 或未提供密码，EMQX 会跳过 JWT 认证器，并继续执行认证链中的下一个认证器。

### 配置认证后端故障处理 <Badge type="tip" text="6.3.3+" />

`authentication_settings.ignore_backend_failures` 配置项决定 EMQX 如何处理认证后端故障。此类故障包括后端错误、后端响应格式错误、前置条件求值错误、JWT 验证密钥不可用、数据库不可达和请求超时。该配置项在两种[安全配置方案](../security-profile.md)下均生效：

| 取值 | `legacy` | `hardened` |
| --- | --- | --- |
| `per_security_profile`（默认值） | 忽略故障并继续执行下一个认证器。 | 拒绝客户端。 |
| `true` | 忽略故障并继续执行下一个认证器。 | 忽略故障并继续执行下一个认证器。 |
| `false` | 拒绝客户端。 | 拒绝客户端。 |

例如，如果没有更高优先级的配置源覆盖该配置项，可在 `base.hocon` 中添加以下配置，使处理方式遵循当前安全配置方案：

```hocon
authentication_settings.ignore_backend_failures = per_security_profile
```

`GET /api/v5/authentication/settings` 返回的 `ignore_backend_failures` 可以是 JSON 字符串 `"per_security_profile"`，也可以是 JSON 布尔值 `true` 或 `false`。`PUT /api/v5/authentication/settings` 接受相同的值。未配置该字段时，`GET` 请求返回 `"per_security_profile"`。在 EMQX 6.3.3 之前，该字段为布尔类型，默认返回值为 `false`。

::: warning 升级后检查已存储的配置值
在 EMQX 6.3.3 之前，`GET /api/v5/authentication/settings` 默认返回 `ignore_backend_failures: false`。如果 API 客户端将完整响应作为 `PUT` 请求体重新提交，即使用户没有主动设置该字段，EMQX 也可能已经将 `false` 持久化。升级到 EMQX 6.3.3 后，已存储的 `false` 会导致 `legacy` 方案在认证后端故障时拒绝客户端。要保留原有的 `legacy` 行为，请在所有节点完成升级后将该值设置为 `per_security_profile`。

滚动升级期间，请遵循[滚动升级注意事项](../security-profile.md#滚动升级)。
:::

## 外部资源缓存

EMQX 提供认证结果缓存机制，用于提升性能并减少对外部认证后端（如 MySQL、MongoDB 和 Redis）的访问压力。该缓存功能会存储认证结果，避免重复查询外部资源，特别适用于高并发场景。

::: tip 注意

外部资源缓存仅针对外部数据源，对于本地数据源，如内置数据库等 EMQX 不进行缓存。

:::

### 外部资源缓存的工作原理

外部资源缓存以节点为单位存储认证结果，这些缓存结果在同一节点上的所有客户端会话中共享，可有效避免对外部认证后端的重复查询。

1. 客户端连接并触发认证操作。
2. EMQX 检查缓存中是否已有对应的认证结果：
   - 如果找到了有效的缓存结果，则视为**缓存命中**，无需访问外部后端；
   - 如果未找到缓存结果，则视为**缓存未命中**，EMQX 会向外部后端发起查询。
3. 从后端返回的认证结果将被存入缓存，用于后续请求，并计入**缓存写入**指标。

该机制有助于降低认证延迟、减少外部资源调用，并在高负载下维持系统响应能力。

### 启用并配置外部资源缓存

您可以通过 EMQX Dashboard 启用并配置外部资源缓存：

1. 进入**访问控制** -> **认证**页面。

2. 点击页面右上角的**外部资源缓存设置**按钮，右侧将弹出设置面板。

3. 在面板中，使用**启用外部资源缓存**开关启用或关闭缓存功能。启用后，您可以配置以下缓存参数：

   | 字段名称         | 描述                                                      |
   | ---------------- | --------------------------------------------------------- |
   | **最大缓存数量** | 每个节点允许缓存的最大认证结果条数。默认值：`1,000,000`。 |
   | **最大内存**     | 缓存允许使用的最大内存。默认值：`100 MB`。                |
   | **缓存过期时间** | 每条缓存数据的有效时长。默认值：`1 分钟`。                |

4. 点击**更新**以应用设置。

以上配置将在整个集群范围内生效，确保所有节点行为一致。

### 查看外部资源缓存状态

<!--@include: ../monitor-cache-status.md-->

## 超级用户与权限

通常情况下，认证只是验证了客户端的身份是否合法，而该客户端是否具备发布、订阅某些主题的权限，还需要由授权系统来判断。

EMQX 允许在认证阶段为客户端设置**超级用户**角色以及预设**权限**，用于后续的发布订阅权限检查。

::: tip

目前 JWT 认证和 HTTP 认证支持权限预设，允许通过 JWT Payload 和 HTTP 响应体携带当前客户端拥有的发布订阅[权限列表](./acl.md)，并在认证成功后预设到客户端。

:::

超级用户的判定发生在认证阶段，由数据库查询结果、HTTP 响应或者 JWT 声明中的 `is_superuser` 字段来指示。

## 通过认证结果覆盖客户端 ID

对于 MQTT 客户端，认证后端可以在认证成功结果中返回 `clientid_override`。该字段必须是包含完整替代客户端 ID 的非空字符串。EMQX 在认证后、打开客户端会话前应用该值。如果该字段不存在或值为空，EMQX 将继续使用此前确定的客户端 ID。

当替代客户端 ID 依赖仅在认证后可用的可信信息（例如认证后端返回的租户标识）时，请使用此机制。在多租户部署中，可以将租户标识纳入有效客户端 ID，避免不同租户使用相同原始客户端 ID 时发生会话冲突。如果 EMQX 可以在认证前根据连接信息生成替代客户端 ID，请改用 `mqtt.clientid_override`。有关多租户部署中如何选择机制、具体执行顺序和失败处理行为，参见[客户端 ID 隔离](../../multi-tenancy/namespace-global-settings.md#客户端-id-隔离)。

一个 MQTT 连接只应使用一种客户端 ID 覆盖机制。如果同时配置两种机制，认证结果覆盖会在稍后执行，并替换 `mqtt.clientid_override` 生成的客户端 ID。

::: warning

从 EMQX 6.3.1 开始，网关协议不支持通过认证结果覆盖客户端 ID。对于通过网关接入的客户端，EMQX 会忽略 `clientid_override`，保留由网关协议确定的客户端 ID，并记录包含 `gateway_authn_clientid_override_not_supported` 的警告日志。

:::

### 配置认证后端

`clientid_override` 是认证结果字段，不是所有认证器共用的 Dashboard 配置项。请根据使用的认证后端进行配置：

| 认证后端 | 提供 `clientid_override` 的方式 |
| --- | --- |
| [HTTP](./http.md) | 在认证成功的 JSON 响应中，将 `clientid_override` 作为顶层字符串字段返回。 |
| [JWT](./jwt.md) | 在 JWT Payload 中，将 `clientid_override` 添加为顶层字符串声明。 |
| [LDAP](./ldap.md) | 将该值保存在 LDAP 属性中，并将 **Client ID 覆盖属性**设置为该属性的名称。默认属性名为 `clientIdOverride`。 |
| [MongoDB](./mongodb.md) | 将该值保存在文档字段中，并将 **Client ID 覆盖字段名**设置为该字段的名称。默认字段名为 `clientid_override`。 |
| [MySQL](./mysql.md) | 在查询结果中通过名为 `clientid_override` 的列返回该值。 |
| [PostgreSQL](./postgresql.md) | 在查询结果中通过名为 `clientid_override` 的列返回该值。 |
| [Redis](./redis.md) | 将该值保存在 `clientid_override` 字段中，并在查询命令中包含该字段。 |

如果将替代客户端 ID 用于客户端 ID 隔离，请确保该值全局唯一。

## 将客户端身份与凭据绑定

认证可以证明客户端持有有效的凭据，例如密码、令牌或证书，但不能据此证明连接中的每个身份字段都与该凭据相绑定。认证器只验证其实际检查的字段。客户端提供的身份字段值如果未经该认证器检查，就没有得到该认证器的验证。

认证完成后，EMQX 将身份字段用于以下用途：

- **会话**：EMQX 仅通过客户端 ID 标识会话。当客户端使用某个已有会话的客户端 ID 连接时，EMQX 会断开该会话的现有连接。如果新连接设置 `Clean Start = 0`，它会恢复该会话，包括 EMQX 为原所有者授权的订阅。
- **授权**：授权规则以及 `${clientid}`、`${username}` 和 `${client_attrs.NAME}` 占位符使用这些字段的值。
- **租户隔离**：在[多租户](../../multi-tenancy/namespace-overview.md)场景中，`client_attrs.tns` 属性决定客户端所属的命名空间。

请确保您的部署在上述用途中依赖的每个身份字段，要么来自可信来源，要么经过认证器验证。

### 身份字段的来源

下表列出了各身份字段的来源，以及在何种条件下可以信任该字段。

| 身份字段 | 来源 | 可信条件 |
| --- | --- | --- |
| 客户端 ID | `CONNECT` 报文，除非 EMQX 设置了其他值，例如通过 `mqtt.use_username_as_clientid` 或 `peer_cert_as_clientid`。如果报文中的客户端 ID 为空，且尚未设置其他值，EMQX 会生成一个客户端 ID。 | 认证器验证该客户端 ID 与该凭据绑定，或者 EMQX 将其替换为经过验证的值 |
| 用户名 | `CONNECT` 报文，除非 EMQX 通过 `peer_cert_as_username` 将其替换 | 密码认证器根据用户名查找凭据并成功校验密码。认证器也可以通过检查 JWT 声明等方式验证用户名与凭据的绑定关系，或者由 EMQX 将可信的证书字段映射为用户名。证书字段的可信条件见表中的“证书字段”一行。 |
| 证书字段（由 `peer_cert_as_username`、`peer_cert_as_clientid` 和证书占位符使用） | 客户端直接向 EMQX 出示的证书，或由终止 TLS 的代理通过 Proxy Protocol v2 转发的受支持证书字段（例如通用名称） | 当 EMQX 直接终止 TLS 时，EMQX 要求客户端提供证书，并使用您掌控的 CA 验证证书。代理终止 TLS 时，可信代理必须要求客户端出示证书，并在转发证书字段前验证证书。EMQX 监听器仅允许该代理访问。详见[证书信息映射](./x509.md#证书信息映射)。 |
| 客户端地址（`${peerhost}`，已在[认证模板](#认证占位符)中弃用） | TCP 对端地址，或通过 Proxy Protocol 或 WebSocket 转发请求头提供的地址 | 启用 Proxy Protocol 或使用转发请求头的监听器仅允许可信代理访问。转发 WebSocket 请求时，代理还必须按实际观察到的客户端地址重写地址头，覆盖客户端提供的值。 |
| 通过 `mqtt.client_attrs_init` 提取的客户端属性 | 在认证之前从用户名、客户端 ID 或客户端证书等字段中提取 | 提取属性所用的字段可信 |
| 认证器返回的客户端属性 | 已验证的 JWT 或成功的 HTTP 认证响应中的 `client_attrs` 对象 | 可信的 JWT 签发方或 HTTP 认证服务根据已验证的身份设置或校验属性值。应保护与 HTTP 认证服务之间的连接。 |

### 绑定客户端 ID 和用户名

使用以下任一方法，确保客户端只能使用与其凭据绑定的客户端 ID 建立连接：

- **使用用户名作为客户端 ID**：设置 `mqtt.use_username_as_clientid = true`。EMQX 会将客户端 ID 替换为用户名，并由密码认证器验证该用户名。
- **内置数据库**：将 **UserID 类型**（`user_id_type`）设置为 `clientid`，EMQX 将根据客户端 ID 查找凭据。详见[使用内置数据库进行密码认证](./mnesia.md)。
- **数据库认证器**：在查询中包含 `${clientid}`，使查询仅对匹配的用户名与客户端 ID 组合返回凭据。以 MySQL 为例：

  ```sql
  SELECT password_hash, salt FROM mqtt_user WHERE username = ${username} AND clientid = ${clientid} LIMIT 1
  ```

- **HTTP 服务**：将 `${clientid}` 与凭据一起发送给认证服务。如果客户端 ID 未与该凭据绑定，认证服务将返回 `deny`。详见[使用 HTTP 服务进行密码认证](./http.md)。
- **JWT**：添加一项 JWT 声明校验，将期望值设为 `${clientid}`。例如，可以校验 `clientid` 声明。在 Dashboard 的 **Payload** 下添加该校验，或在配置文件的 `verify_claims` 中添加。详见 [JWT 认证](./jwt.md)。
- **X.509 证书**：在强制启用双向 TLS 的监听器上，设置 `peer_cert_as_clientid`，将证书字段映射为客户端 ID。详见[证书信息映射](./x509.md#证书信息映射)。
- **Client-Info**：添加一项检查，在客户端 ID 与经过验证的值不一致时拒绝连接。例如，在强制启用双向 TLS 的监听器上，条件 `str_neq(clientid, cert_common_name)` 配合结果 `deny`，会拒绝客户端 ID 与其证书通用名称不一致的客户端。请将 Client-Info 认证器放在验证凭据的认证器之前。详见 [Client-Info 认证](./cinfo.md)。

当认证器不检查用户名时，请以同样的方式绑定用户名。例如，添加期望值为 `${username}` 的 JWT 声明校验，或通过 `peer_cert_as_username` 从经过验证的证书映射用户名。

### 绑定网关客户端身份

同样的规则也适用于通过网关连接的客户端。客户端 ID 的来源因网关而异，详见下表。在支持 `${clientid}` 占位符的认证配置中，可以用它引用该网关客户端的 ID。

| 网关 | 客户端 ID 来源 | 认证器可用的凭据 |
| --- | --- | --- |
| [MQTT-SN](../../../develop/gateway/mqttsn.md) | `CONNECT` 消息中的 Client ID 字段 | 无。`CONNECT` 消息不携带用户名或密码。 |
| [CoAP](../../../develop/gateway/coap.md)（连接模式） | 创建连接请求中的 `clientid` 参数 | 同一请求中的 `username` 和 `password` 参数 |
| [LwM2M](../../../develop/gateway/lwm2m.md) | Endpoint Name，或非标准注册参数 `device_id` | 标准注册请求中没有凭据 |
| [Stomp](../../../develop/gateway/stomp.md) | 由 EMQX 生成 | `login` 和 `passcode` 头部 |
| [OCPP](../../../develop/gateway/ocpp.md) | 连接 URL 路径中的充电桩标识 | HTTP Basic 认证中的用户名和密码 |
| [GB/T 32960](../../../develop/gateway/gbt32960.md) | 登录命令中的车辆识别代码（VIN） | 无。VIN 同时用作用户名。 |
| [JT/T 808](../../../develop/gateway/jt808.md) | 终端手机号 | 注册服务颁发的鉴权码 |
| [NATS](../../../develop/gateway/nats.md) | 默认由 EMQX 生成 | `CONNECT` 消息中的 `user` 和 `pass` 字段 |

请遵循以下建议：

- 当客户端既设置客户端 ID 又发送凭据时（例如 CoAP 和 OCPP），请配置认证器验证客户端 ID 是否与该凭据绑定。详见[绑定客户端 ID 和用户名](#绑定客户端-id-和用户名)。
- 当协议报文不携带密码等秘密凭据时（例如 MQTT-SN、标准 LwM2M 注册和 GB/T 32960），认证器可以检查客户端声明的值，但无法仅凭这些值验证客户端身份。请通过监听器的 `access_rules` 配置和网络防火墙规则，仅允许可信网络访问这些监听器。
- 对于 JT/T 808，请让注册服务为每个手机号单独颁发鉴权码，并在鉴权时验证手机号与鉴权码的组合。

### 使用可信的客户端属性

如果授权规则或多租户使用了[客户端属性](../../../develop/client-attributes/client-attributes.md)，请检查每个属性的来源。EMQX 在认证前从客户端提供的字段中提取 `mqtt.client_attrs_init` 中配置的属性。仅在来源字段经过验证时使用提取的属性，例如强制启用双向 TLS 的监听器上的证书字段，或经过密码认证器验证的用户名。

如果来源字段未经验证，请由可信的 JWT 签发方或 HTTP 认证服务根据已验证的身份设置或校验该属性。认证成功后，认证器返回的属性会覆盖同名的提取属性。

## 密码散列

通过明文存储密码会有非常高的密码泄漏风险。因此 EMQX 支持多种密码散列算法以满足不同用户的安全性要求，同时我们建议生成一个随机的盐，数据库中存储盐与对密码加盐后散列得到的值（password_hash）。

### 工作原理

密码散列算法配置在认证时的原理如下：

1. 认证器使用配置的查询语句从数据库中查询符合条件的身份凭证，包括散列密码和盐值；
2. 根据认证器配置的散列算法和查询到的盐值，对客户端连接时提供的密码进行散列；
3. 将第 1 步从数据库查询到的散列密码和第 2 步计算出的散列值进行比较，一致则说明客户端的身份合法。

以下为 EMQX 目前支持的散列算法：

```hcl
# simple algorithms
password_hash_algorithm {
  name = sha256             # plain, md5, sha, sha512
  salt_position = suffix    # prefix, disable
}

# bcrypt
password_hash_algorithm {
  name = bcrypt
}

# pbkdf2
password_hash_algorithm {
  name = pbkdf2
  mac_fun = sha256          # md4, md5, ripemd160, sha, sha224, sha384, sha512
  iterations = 4096
  dk_length = 32           # optional, Unit: Byte
}
```

注意，不同散列算法之间可能存在较大的性能差异，请酌情选择。作为参考，以下是在 4 核 8GB 的机器中将各散列算法运行 100 次后取得的平均运行时间：

![](./assets/hash-compare.png)

## 认证占位符

EMQX 允许使用占位符动态构造认证数据查询语句、HTTP 请求，占位符会在认证器执行时替换为真实的客户端信息，以构造出与当前客户端匹配的查询语句或 HTTP 请求。

一个有效的占位符格式为 ${PATH.TO.VALUE}，其中 PATH.TO.VALUE 是对象中值的点符号路径。允许的字符包括字母、数字、点（`.`）和下划线（`_`）。
如果占位符中包含不支持的字符，将被视为普通文本处理。

以 MySQL 认证器为例，默认的查询 SQL 中使用了 `${username}` 占位符：

```sql
SELECT password_hash, salt FROM mqtt_user where username = ${username} LIMIT 1
```

当用户名为 `emqx_u` 的客户端连接认证时，实际执行认证数据查询 SQL 将被替换为：

```sql
SELECT password_hash, salt FROM mqtt_user where username = 'emqx_u' LIMIT 1
```

目前 EMQX 支持以下占位符：

- `${clientid}`：将在运行时被替换为客户端 ID。客户端 ID 一般由客户端在 `CONNECT` 报文中显式指定，如果启用了 `use_username_as_clientid` 或 `peer_cert_as_clientid`，则会在连接时被用户名、证书中的字段或证书内容所覆盖。

- `${username}`：将在运行时被替换为用户名。用户名来自 `CONNECT` 报文中的 `Username` 字段。如果启用了 `peer_cert_as_username`，则会在连接时被证书中的字段或证书内容所覆盖。

- `${password}`：将在运行时被替换为密码。密码来自 `CONNECT` 报文中的 `Password` 字段。

- `${peerhost}`：将在运行时被替换为客户端的源 IP 地址。启用 [Proxy Protocol](http://www.haproxy.org/download/1.8/doc/proxy-protocol.txt) 时，该占位符使用代理报告的源 IP 地址。

- `${peerport}`：从 EMQX 6.3.0 开始，将在运行时被替换为客户端的源端口，例如 `51544`。启用 Proxy Protocol 时，该占位符使用代理报告的源端口。

- `${peername}`：从 EMQX 6.3.0 开始，将在运行时被替换为客户端的源 IP 地址和端口。对于 IPv4 地址，其格式为 `IP:port`，例如 `192.168.0.1:51544`。对于 IPv6 地址，地址部分不使用方括号，例如 `2001:db8::1:51544`。启用 Proxy Protocol 时，该占位符使用代理报告的源 IP 地址和端口。

- `${cert_subject}`：将在运行时被替换为客户端 TLS 证书的主题（Subject）。如果证书信息是从负载均衡器发送到 EMQX 的 TCP 端口，需要确保负载均衡器使用的是 Proxy Protocol v2。

- `${cert_common_name}`：将在运行时被替换为客户端 TLS 证书的通用名称（Common Name）。如果证书信息是从负载均衡器发送到 EMQX 的 TCP 端口，需要确保负载均衡器使用的是 Proxy Protocol v2。

- `${client_attrs.NAME}`：某个客户端属性。`NAME` 将在运行时根据预定义配置替换为属性名称。有客户端属性的详细信息，请参见 [MQTT 客户端属性](../../../develop/client-attributes/client-attributes.md)。

- `${zone}`：在运行时将替换为客户端的 Zone。`${zone}` 占位符可以直接用于认证模板中，简化规则创建，并支持基于 Zone 的特定配置。有关 Zone 的详细配置信息，请参见 [Zone 覆盖](../../configuration/configuration.md#zone-覆盖)。

  例如，以下 ACL 规则使用 `${zone}` 根据客户端的指定 zone 动态应用权限：

  ```
  {allow, all, all, ["${zone}/${username}/#"]}
  ```

::: tip
`${peerhost}` 和 `${peerport}` 占位符已弃用。为兼容现有模板，EMQX 仍支持这些占位符。对于新模板，请在支持的场景中改用 `${peername}`。
:::

## 认证配置方式

EMQX 提供了三种使用认证的配置方式，分别为：Dashboard、配置文件和 HTTP API。

### 通过 Dashboard 配置认证

Dashboard 底层调用了 HTTP API，提供了相对更加易用的可视化操作页面。在 Dashboard 中可以方便的查看认证器状态、调整认证器在认证链中的位置，如下图所示，我们已经成功添加了基于内置数据库和 JWT 两种认证机制。

![Dashboard 认证器列表](./assets/authn-dashboard-2.png)

### 通过配置文件配置认证

EMQX 支持为 MQTT 客户端配置多个认证器以组成认证链 <!--连接到对应概念-->，如以下代码示例中的 `authentication` 字段所示，认证器在数组中的顺序便是在认证链中执行的顺序：

```hcl
# Specific global authentication chain for all MQTT listeners
authentication = [
  ...
]

listeners.tcp.default {
  ...
  enable_authn = true
  # Specific authentication chain for the specified MQTT listener
  authentication = [
    ...
  ]
}

gateway.stomp {
  ...
  enable_authn = true
  # Specific global authenticator for all STOMP listeners
  authentication = {
    ...
  }

}
```

不同类型的认证器有着不同的配置项要求。关于各配置项的具体配置方法，可参考配置说明文档 <!--连接到对应文件-->，其中包含了每种认证器的所有配置字段的详细说明。

### 通过 HTTP API 配置认证

<!-- TODO 链接到 API 文档具体 API 上-->

与配置文件相比，HTTP API 支持运行时更新，能够自动将配置改动同步至整个集群，使用起来更加方便。

EMQX 提供的认证 API 允许对认证链和认证器进行管理，例如为全局认证创建一个认证器，以及更新指定认证器的配置。

- `/api/v5/authentication`: 管理 MQTT 全局认证
- `/api/v5/gateway/{protocol}/authentication`: 管理网关的全局认证
- `/api/v5/gateway/{protocol}/listeners/{listener_id}/authentication`: 管理网关监听器认证

#### 认证器 ID

如果想要对指定认证器进行操作，则需要在上面这些端点后面追加一个认证器 ID，例如 `/api/v5/authentication/{id}`。为了便于维护，这里的 ID 并不是 EMQX 自动生成然后由 API 返回的，而是遵循了一套预先定义的规范：

```bash
<mechanism>:<backend>
```

或者仅仅只有：

```bash
<mechanism>
```

例如：

1. `password_based:built_in_database`
2. `jwt`
3. `scram:built_in_database`

同样，对于监听器 ID，我们也有一套类似的约定，MQTT 监听器 ID 的格式为：

```bash
<transport_protocol>:<name>
```

网关监听器 ID 的格式为：

```bash
<protocol>:<transport_protocol>:<name>
```

我们可以把 MQTT 监听器 ID 看作是默认省略了最前面的协议名。

注意，不管是认证器 ID，还是监听器 ID，当它们在 URL 中使用时，都需要遵循 URL 编码规范。最直接的，我们需要将 `:` 替换为 `%3A`，示例：

```bash
PUT /api/v5/authentication/password_based%3Abuilt_in_database
```

#### 数据操作 API

对于通过内置数据库存储认证数据的认证方式，例如 [使用内置数据库进行密码认证](./mnesia.md) 和 [MQTT 5.0 增强认证](./scram.md)，EMQX 提供了相关的 HTTP API 来管理认证数据，如创建、更新、删除和查看等操作，具体可阅读 [通过 HTTP API 管理用户](./user_management.md)。

详细的请求方式与参数请参考 [HTTP API](../../api.md)。
