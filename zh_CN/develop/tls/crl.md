---
description: "在 EMQX MQTT TLS 监听器上启用 CRL 检查，并验证已吊销的客户端证书会被拒绝。"
---

# 使用 CRL 拒绝已吊销的客户端证书

如果 MQTT TLS 监听器需要拒绝被签发机构吊销的客户端证书，请启用证书吊销列表（CRL）检查。

## 前提条件

从 EMQX 5.0.3 起，MQTT `ssl` 监听器支持 CRL 检查。此设置不适用于 WSS 或 QUIC 监听器。启用前，请先配置并验证[双向 TLS 认证](enable.md#启用双向-tls-认证)。

客户端证书必须包含使用 HTTP 或 HTTPS 的 CRL 分发点（CDP）。签发机构提供的 CRL 必须包含 **Issuing Distribution Point** 扩展（[RFC 3280 第 5.2.5 节](https://www.rfc-editor.org/rfc/rfc3280#section-5.2.5)）。EMQX 根据客户端证书中的 CDP 获取 CRL，因此每个接受连接的节点都必须能够访问该 HTTP 或 HTTPS 地址。其他 CDP 协议不受支持。

## 启用 CRL 检查

在**管理** -> **监听器**中编辑 SSL 监听器，开启对端验证，强制验证对端证书，然后开启**启用 CRL 检查**。如果通过配置文件管理监听器，请按[配置管理流程](../../guides/configuration/configuration.md)应用以下配置：

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  ssl_options {
    certfile = "etc/certs/server.crt"
    keyfile = "etc/certs/server.key"
    cacertfile = "etc/certs/rootCA.crt"
    verify = verify_peer
    fail_if_no_peer_cert = true
    enable_crl_check = true
  }
}
```

将示例路径替换为服务端证书、私钥和用于验证客户端的 CA 证书包路径。[证书管理](certificates.md)的本地 CA 示例只签发基础测试证书。请另行准备 CRL 分发服务和带 CDP 的客户端证书。

## CRL 缓存与刷新

EMQX 首次遇到一个 CRL 分发地址时，会获取 CRL 并在本节点缓存。默认缓存刷新间隔为 `15m`，HTTP 获取超时为 `15s`。签发机构新增的吊销记录可能要等到对应缓存刷新后才会生效。

刷新失败后，EMQX 仍可使用当前有效的缓存，并重试刷新。连续失败达到 `crl_cache.failure_threshold` 后，EMQX 会移除缓存条目，后续连接需要重新获取 CRL。既没有可用的缓存，又无法成功获取有效 CRL 时，EMQX 会拒绝 TLS 握手。缓存刷新间隔和 CRL 有效期各自独立，使用缓存时仍须确认 CRL 有效。

排查连接失败前，先检查客户端证书的分发点和签发者：

```bash
openssl x509 -in client.crt -noout -issuer -serial -text
```

使用 CA 工具检查 CRL 签名、有效期、扩展字段和分发点的可达性。CDP 位于客户端证书中，Issuing Distribution Point 位于 CRL 中。

## 验证吊销检查

对每个接收客户端连接的节点，分别使用新连接验证以下情况。

| 测试场景 | 预期结果 |
| --- | --- |
| 客户端证书有效且 CRL 有效 | TLS 握手成功，获得授权的 MQTT 消息可正常收发。 |
| 客户端证书已被吊销，且 CRL 已刷新 | TLS 握手被拒绝。 |
| 未提供客户端证书 | TLS 握手被拒绝。 |
| 没有缓存 CRL，且 HTTP 或 HTTPS 分发点不可达 | 无法获取 CRL，TLS 握手被拒绝。 |
| 客户端证书有效且未被吊销，分发点不可达，但仍有有效且未被移除的缓存 CRL | TLS 仍可能使用缓存 CRL 完成握手。 |
| 刷新持续失败，缓存条目已移除，且分发点仍不可达 | 新连接无法获取 CRL，TLS 握手被拒绝。 |
| 缓存 CRL 已过期，且无法获取有效的替代 CRL | 无法验证吊销状态，TLS 握手被拒绝。 |

握手被拒绝时，请查看服务端的 TLS 和 CRL 日志。验收时应覆盖刷新时机和分发点不可用的情况。

如需回退本次配置，请恢复监听器原有的 CRL 设置，并保留预期的对端验证策略。吊销检查发生在建立连接时，已有连接不会直接因该设置而全部断开。
