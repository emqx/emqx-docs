# 选择连接方式

根据客户端运行环境、加密要求和网络条件选择连接方式。配置客户端时，请使用与 EMQX 对应监听器一致的传输方式、地址和端口。

| 连接方式 | 适用场景 | 配置指南 |
| --- | --- | --- |
| MQTT over TCP | 适用于本地测试或无需加密的可信网络中的原生 MQTT 客户端。 | [连接 MQTT 客户端](../../get-started/connect-client.md) |
| MQTT over TLS | 适用于需要加密通信并验证服务端证书的原生 MQTT 客户端。如果服务端也需要验证客户端证书，请使用双向 TLS。 | [启用 TLS 和双向 TLS 认证](../tls/enable.md)及[客户端 TLS 配置](../tls/client-examples.md) |
| MQTT over WebSocket | 适用于浏览器客户端。页面通过 HTTPS 提供时，请使用安全 WebSocket（`wss://`）。连接前请核对监听端口和 WebSocket 路径。 | [MQTT over WebSocket](../connect-emqx/mqtt-over-websocket.md) |
| MQTT over QUIC | 可用于网络不稳定的移动客户端。请确认客户端支持 MQTT over QUIC，且网络允许 UDP 流量访问 QUIC 监听器。 | [使用 MQTT over QUIC](../mqtt-over-quic/getting-started.md) |

如果使用 IPv6 地址，请参见 [IPv6](../../guides/network/ipv6.md)。部署前，请核对[安全配置方案](../../guides/access-control/security-profile.md)对监听器暴露范围和客户端访问的影响。有关连接和消息的速率限制，请参见[速率限制](../../guides/rate-limit.md)。

配置监听器和客户端后，请[测试 MQTT 连接和消息收发](./test-clients.md)。如果连接成功但无法发布或订阅，请检查相应的主题权限。
