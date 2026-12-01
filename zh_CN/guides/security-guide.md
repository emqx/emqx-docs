# 安全指南

安全是所有开发者需要重点去关注的内容，本章节旨在帮助您在 EMQX 部署中实现安全、可靠的连接，重点关注访问控制、授权和使用传输层安全性 (TLS) 的网络安全性。以下是本章节涵盖的主要内容：

- [安全检查清单](./access-control/security-checklist.md)

  以生产环境为目标，对监听器暴露面、TLS、认证、授权、机密信息管理以及监控与运维进行分层检查。

- [网络与 TLS](./network/overview.md)

  介绍了 EMQX 如何支持端对端加密通信，包括如何启用 SSL/TLS 连接和获取 SSL/TLS 证书。

- [从文件加载 Secret](./configuration/secret-from-file.md)

  在全局配置的 secret 类型字段中使用 `file://` 引用，可避免将敏感值直接写入 `emqx.conf` 或 API 请求。EMQX 会在启动和每次配置重载时从文件读取实际值。从 EMQX 6.0.5 开始，命名空间配置中的 secret 字段必须直接填写实际值。

- [认证](./access-control/authn/authn.md)

  身份认证是物联网应用的重要组成部分，可以帮助有效阻止非法客户端的连接。为了提供更好的安全保障，EMQX 支持多种认证机制，如 X.509 证书认证、密码认证、JWT 认证、基于 MQTT 5.0 协议的增强认证以及 PSK 认证。本节介绍了这些认证机制的工作方式和配置方法。

- [授权](./access-control/authz/authz.md)

  在 EMQX 中，授权是指对 MQTT 客户端的发布和订阅操作进行权限控制。本节将介绍如何通过内置数据库、文件、或通过集成 MySQL、PostgreSQL、MongoDB 和 Redis 进行授权相关操作。

- [黑名单](./access-control/blacklist.md)

  EMQX 为用户提供了黑名单功能，用户可以通过 Dashboard 和 HTTP API 将指定客户端加入黑名单以拒绝该客户端访问，除了客户端标识符以外，还支持直接封禁用户名甚至 IP 地址。

- [连接抖动检测](./access-control/flapping-detect.md)

  EMQX 支持自动封禁那些被检测到短时间内频繁登录的客户端，并且在一段时间内拒绝这些客户端的登录，以避免此类客户端过多占用服务器资源而影响其他客户端的正常使用。
