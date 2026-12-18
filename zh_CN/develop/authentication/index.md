---
description: "为 MQTT 客户端选择认证方式，了解 EMQX 认证链的执行顺序和配置要求。"
---

# MQTT 客户端认证

EMQX 在建立 MQTT 会话前验证客户端身份。选择合适的认证方式后，再配置[授权](../authorization/index.md)，控制客户端可以发布或订阅哪些主题。

如果是首次在本地配置认证，请从[使用用户名和密码认证](../../get-started/password-authentication.md)开始。如果已有身份服务，请在下表中查找对应的方式。

## 配置前的准备

- 确认 EMQX 版本和当前的[安全配置方案](../../guides/access-control/security-profile.md)。认证链为空或所有认证器均禁用时，`legacy` 方案接受连接，`hardened` 方案拒绝连接。监听器显式设置 `enable_authn = false` 时会跳过 MQTT 认证。
- 通过网络传输凭据时，请使用 TLS。密码认证本身不加密连接。
- 使用临时测试节点。更改共享认证链会影响其作用范围内的新连接。
- 为普通测试用户设置 `is_superuser = false`。超级用户可以跳过主题授权检查，与 Dashboard 管理员是两类账户。

## 选择认证方式

| 身份来源或认证要求 | 配置指南 | 检查阶段 |
| --- | --- | --- |
| 用户名或客户端 ID 与密码 | [密码认证](password-backends.md) | MQTT 认证链 |
| 身份服务签发的令牌 | [JWT](../../guides/access-control/authn/jwt.md) | MQTT 认证链 |
| 使用 SCRAM 执行 MQTT 5.0 质询和响应 | [基于内置数据库的 SCRAM](../../guides/access-control/authn/scram.md)或[基于 HTTP 的 SCRAM](../../guides/access-control/authn/scram_restapi.md) | MQTT 增强认证 |
| Kerberos 票据和支持该方式的 MQTT 5.0 客户端 | [Kerberos](../../guides/access-control/authn/kerberos.md) | MQTT 增强认证 |
| 根据连接元数据执行规则 | [客户端信息认证](../../guides/access-control/authn/cinfo.md) | MQTT 认证链 |
| 受信任的 CA 签发的客户端证书 | [X.509 客户端证书](../../guides/access-control/authn/x509.md) | MQTT 认证前的 TLS 握手 |
| 客户端支持 TLS 预共享密钥 | [TLS-PSK](../tls/psk.md) | MQTT 认证前的 TLS 握手 |

## 组合多种认证方式

认证链按顺序调用认证器。某个认证器通过或明确拒绝客户端时，认证链即结束。配置两种方式时，客户端无需依次通过两次认证。

先了解[认证链的工作机制](../../guides/access-control/authn/authn.md#认证链)，再[配置认证器](../../guides/access-control/authn/authn.md#认证配置方式)。如果 JWT 和普通密码都通过 MQTT 的 `password` 字段传入，可将 JWT 认证器的调用条件设为 `is_jwt(password)`，使使用普通密码的客户端跳过 JWT 认证器，由后续的密码认证器处理。

后端故障、用户不存在和认证器显式返回 `ignore` 是不同的情况。自 EMQX 6.3.3 起，`authentication_settings.ignore_backend_failures` 的默认值为 `per_security_profile`。`legacy` 方案跳过故障后端并继续调用下一个认证器，`hardened` 方案拒绝客户端。若已显式保存为 `false`，两种方案都会拒绝客户端。升级行为和 API 用法请参见[配置认证后端故障处理](../../guides/access-control/authn/authn.md#配置认证后端故障处理)。

## 验证连接是否符合预期

对每种方式，分别测试有效身份、错误凭据和未知身份。如果使用了认证链，还需测试缺少凭据、因调用条件不满足而跳过认证器，以及后端不可用等情况。确认认证失败时，不会因后续认证器的条件过宽而意外允许连接。

MQTT 连接成功只说明认证通过。请按[授权指南](../authorization/index.md)验证普通客户端能够收发允许的消息，同时无法发布或订阅超出权限范围的主题。

## 管理认证

- [创建认证器、调整顺序和查看状态](../../guides/access-control/authn/authn.md#认证配置方式)
- [通过 API 管理内置数据库中的用户](../../guides/access-control/authn/user_management.md)
- [配置认证外部资源缓存](../../guides/access-control/authn/authn.md#外部资源缓存)
- [通过认证结果覆盖客户端 ID](../../guides/access-control/authn/authn.md#通过认证结果覆盖客户端-id)
- [通过 HTTP 认证或 JWT 返回客户端权限](../../guides/access-control/authn/acl.md)
