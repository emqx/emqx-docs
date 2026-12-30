---
description: "为 EMQX 的客户端和服务连接选择 TLS 设置，管理证书并配置证书吊销检查。"
---

# 使用 TLS 保护客户端和服务连接

先确定需要保护哪一段连接，再配置两端的证书信任。代理、EMQX 和下游服务之间可能有多段独立的连接，每段都需单独配置 TLS。

## 选择 TLS 配置任务

| 连接 | 配置指南 | 验证要点 |
| --- | --- | --- |
| MQTT 客户端到 EMQX | [启用单向或双向 TLS 认证](enable.md) | 客户端信任服务端 CA，且证书与连接时使用的主机名匹配。 |
| 浏览器到 EMQX | [通过 WebSocket 连接](../connect-emqx/mqtt-over-websocket.md) | HTTPS 页面使用 WSS，且浏览器信任服务端证书。 |
| EMQX 到 HTTP 服务、数据库或消息服务端 | [配置出站 TLS](#出站-tls) | EMQX 验证外部服务端证书。如对方要求客户端证书，请提供对应的证书和私钥。 |
| EMQX 节点之间 | [保护集群通信](../../guides/cluster/security.md) | 保护集群协调和数据转发。 |
| 客户端经负载均衡器连接 EMQX | [选择 TLS 终止位置](enable.md#选择-tls-终止位置) | 分别检查每段连接是否加密，以及客户端身份如何传递。 |

## 证书与吊销检查

通过[证书管理](certificates.md)，可以签发测试证书、引用 PEM 文件、创建托管证书包、按 SNI 选择证书或轮换证书。EMQX 6.1 起支持托管证书包。

单向 TLS 认证由客户端验证 EMQX 的证书。双向 TLS 认证还要求 EMQX 验证客户端证书。启用传输加密后，仍需根据应用要求配置 MQTT 认证和主题授权。

| 需求 | 功能 | 适用范围 |
| --- | --- | --- |
| 拒绝已吊销的客户端证书 | [CRL 检查](crl.md) | 用于 MQTT SSL 监听器，要求启用客户端证书验证。 |
| 向客户端提供服务端证书状态 | [OCSP Stapling](ocsp.md) | 用于 MQTT SSL 监听器。客户端负责检查和验证随握手返回的响应。 |
| 让应用通过 TLS 接入 | [客户端 TLS 配置](client-examples.md) | 配置 CA 信任、主机名验证和可选的客户端证书。 |

CRL 和 OCSP 监听器选项不适用于 WSS 或 QUIC 监听器。

## 出站 TLS

打开认证后端或数据集成连接器的配置，启用 TLS 并填写下列设置。配置路径因后端或连接器而异，完整示例请参见对应的[认证配置](../authentication/index.md)或[数据集成](../data-integration/data-bridges.md)指南。

| 设置 | 配置说明 |
| --- | --- |
| `ssl.enable` | 为出站连接启用 TLS。 |
| `ssl.verify` | 使用 `verify_peer` 验证外部服务端的证书链。 |
| `ssl.cacertfile` | 包含该服务端受信任 CA 证书的 PEM 证书包。 |
| SNI 或 `server_name_indication` | 根据连接器支持情况填写预期的服务端主机名。SNI 用于选择虚拟主机。请保持对端验证开启，并确认连接器会校验主机名。 |
| `ssl.certfile` 和 `ssl.keyfile` | 外部服务端要求双向 TLS 认证时，提供客户端证书链及匹配的私钥。 |
| 证书来源 | 手动提供 PEM 文件，或选择一个已有的[托管证书包](certificates.md#托管证书)。连接器只引用一个证书包，监听器则可以配置按 SNI 选择证书的列表。 |
| 中间设备兼容模式（Middle Box Compatibility Mode） | 兼容无法正常处理 TLS 1.3 握手的中间网络设备。仅在排查这类设备时修改。 |

如果连接内部服务，请将其 CA 证书分发给 EMQX。遇到未知 CA 或主机名不匹配时，请修正信任配置或证书，并保持验证开启。保存后测试连接器，确认实际请求成功或消息已送达。TCP 端口可达只说明网络可连通。

## 网络地址与下一步

如需为客户端、Dashboard、集群或出站连接配置 IPv6 地址，请参见 [IPv6 配置](../../guides/network/ipv6.md)。然后使用[对应语言的客户端库](../connect-emqx/introduction.md)，经配置好的安全端点订阅并接收一条内容已知的消息。
