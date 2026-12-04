---
description: "选择验证 MQTT 客户端密码的后端，了解配置密码认证前需要准备的内容。"
---

# 选择密码认证后端

如果 MQTT 客户端使用用户名或客户端 ID 配合密码进行认证，请选择 EMQX 用于验证这些凭据的后端，并按对应指南配置。密码认证用于确认客户端身份。要控制发布和订阅权限，还需配置[授权](../authorization/index.md)。

## 选择凭据存储方式

| 使用场景 | 配置指南 | EMQX 检查的内容 |
| --- | --- | --- |
| 由 EMQX 存储和管理 MQTT 用户 | [内置数据库](built-in-database.md) | 将客户端提供的密码与通过 EMQX Dashboard 或 REST API 管理的凭据进行比对。 |
| 应用已将凭据存入 MySQL | [MySQL](../../guides/access-control/authn/mysql.md) | SQL 查询返回的密码散列值。 |
| 应用已将凭据存入 PostgreSQL | [PostgreSQL](../../guides/access-control/authn/postgresql.md) | SQL 查询返回的密码散列值。 |
| 凭据存储在 MongoDB 文档中 | [MongoDB](../../guides/access-control/authn/mongodb.md) | 按文档过滤条件查找密码散列值，字段名可配置。 |
| 凭据存储在 Redis 哈希中 | [Redis](../../guides/access-control/authn/redis.md) | `HGET` 或 `HMGET` 返回的字段。 |
| 用户记录存储在 LDAP 目录中 | [LDAP](../../guides/access-control/authn/ldap.md) | 使用客户端密码执行 LDAP 绑定，或从目录读取受支持的密码散列值。 |
| 由应用作出认证决定 | [HTTP 服务](../../guides/access-control/authn/http.md) | HTTP 服务按 EMQX 约定返回的认证结果。 |

连接外部数据库时，数据库用户名是 EMQX 访问数据库使用的服务账户。MQTT 用户名用于识别待认证的设备或应用。

## 启用后端前的准备

1. 根据身份模型选择认证字段。用户名标识认证账户，客户端 ID 标识 MQTT 客户端及其会话。内置数据库支持选择其中一个字段。外部后端通过查询语句、过滤条件或请求模板指定字段。
2. 匹配现有凭据格式。如果 EMQX 在本地比对密码，则散列算法和加盐设置必须与已存储的凭据一致。EMQX 不会创建或更新外部用户记录。参见[密码散列](../../guides/access-control/authn/authn.md#密码散列)和[认证占位符](../../guides/access-control/authn/authn.md#认证占位符)。
3. 保护客户端到 EMQX、EMQX 到外部服务的两段网络连接。密码认证本身不加密这些连接。
4. 确定认证链顺序、调用条件和后端故障处理方式。用户不存在、密码错误和后端不可用会产生不同的结果。组合多个后端前，请了解[认证链的工作机制](../../guides/access-control/authn/authn.md#认证链)。故障处理还取决于[安全配置方案](../../guides/access-control/security-profile.md#认证)和 `authentication_settings.ignore_backend_failures`。
5. 保持普通账户的超级用户权限关闭。认证结果中的 `is_superuser = true` 允许该客户端跳过主题授权检查，与 Dashboard 管理员权限无关。

首次配置时，请使用隔离的测试监听器或实例。在切换现有客户端前，分别测试有效用户、错误密码、未知用户和后端不可用的情况。再使用一个允许访问的主题和一个禁止访问的主题验证授权。

## 其他认证方式

有关 JWT、X.509 证书和 MQTT 5.0 增强认证，请参见 [MQTT 客户端认证](index.md)。使用这些方式无需将凭据迁移到密码数据库。
