---
description: "在 EMQX MQTT TLS 监听器上配置 OCSP Stapling，并验证服务端证书状态响应。"
---

# 使用 OCSP Stapling 提供服务端证书状态

启用 OCSP Stapling 后，EMQX 会获取其服务端证书对应的 OCSP 响应，并在 TLS 握手时将响应一并发给客户端。客户端可据此检查**服务端证书**是否已吊销。如需拒绝已吊销的**客户端证书**，请使用 [CRL 检查](crl.md)。

## 前提条件

从 EMQX 企业版 5.0.3 起，MQTT `ssl` 监听器支持 OCSP Stapling。此选项不适用于 WSS 或 QUIC 监听器。

准备服务端证书及私钥、签发该证书的 CA 证书，以及 EMQX 可访问的 OCSP 响应服务器地址。可以在证书的 Authority Information Access 扩展中查找响应服务器地址。启用 OCSP Stapling 时，必须显式指定服务端证书的 `certfile`。监听器不接受使用托管证书列表动态选择证书的配置。

## 配置监听器

在**管理** -> **监听器**中编辑 SSL 监听器，打开**启用 OCSP Stapling**。配置以下字段并保存。

![OCSP Stapling 配置](./assets/OCSP.png)

截图为配置示例，其中刷新间隔设为 15 分钟。

- **OCSP 响应服务器 URL**：OCSP 响应服务器的地址。
- **OCSP 签发者证书**：签发服务端证书的 CA 证书（PEM 格式）。
- **OCSP 刷新间隔**：获取新 OCSP 响应的时间间隔，默认为 5 分钟。
- **OCSP 刷新 HTTP 超时**：OCSP 请求的超时时间，默认为 15 秒。

如果使用配置文件，请参考以下等效配置。替换证书路径和响应服务器地址后，按[配置管理流程](../../guides/configuration/configuration.md)应用配置。

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  ssl_options {
    certfile = "etc/certs/server.crt"
    keyfile = "etc/certs/server.key"
    verify = verify_none
    fail_if_no_peer_cert = false
    ocsp {
      enable_ocsp_stapling = true
      issuer_pem = "etc/certs/ocsp-issuer.pem"
      responder_url = "http://ocsp.example.com"
      refresh_interval = 5m
      refresh_http_timeout = 15s
    }
  }
}
```

示例采用单向 TLS 认证。如需双向 TLS 认证，请另行配置对端验证和受信任的 CA。

| `ssl_options.ocsp` 下的字段 | 取值 |
| --- | --- |
| `enable_ocsp_stapling` | 设为 `true` 启用，默认关闭。 |
| `issuer_pem` | 包含服务端证书签发者 CA 证书的 PEM 文件。 |
| `responder_url` | 对应签发者或证书的 OCSP 响应服务器地址。 |
| `refresh_interval` | 默认 `5m`。根据响应有效期和响应服务器的限制设置间隔。 |
| `refresh_http_timeout` | 默认 `15s`。 |

## 验证握手中附带的响应

在装有 OpenSSL 的客户端上，请求证书状态并验证预期主机名：

```bash
openssl s_client -connect mqtt.example.com:8883 \
  -servername mqtt.example.com -verify_hostname mqtt.example.com \
  -CAfile rootCA.crt -verify_return_error -status < /dev/null
```

此命令验证服务端证书链和主机名，并显示握手中附带的 OCSP 响应。命令本身不会验证 OCSP 响应的签名，也不会根据证书状态执行拒绝策略。检查输出中的证书是否符合预期、响应是否成功、证书状态是否为 `good`，以及更新时间是否处于有效范围。TLS 握手成功只说明连接已建立，仍需检查是否附带了响应，并单独测试 MQTT 客户端是否执行 OCSP 验证。

证书续期后，请重新测试。在预发布环境中让响应服务器暂时不可达，分别验证以下情况。

| 条件 | EMQX 行为 | 客户端检查 |
| --- | --- | --- |
| 响应服务器不可达，且缓存中有该服务端证书对应的响应 | 刷新失败后，EMQX 不会立即移除缓存响应，仍可能继续将其附在握手中。 | 验证响应签名、响应与证书是否匹配、证书状态以及响应有效期。缓存中有响应并不保证该响应仍然有效。 |
| 响应服务器不可达，且该节点的 OCSP 响应缓存为空 | EMQX 可以在不附带 OCSP 响应的情况下继续 TLS 握手。获取失败本身不会强制拒绝连接。 | 验证客户端是否按要求的 OCSP 策略处理响应缺失。 |

MQTT 客户端负责验证握手附带的响应，并在响应缺失、过期，或证书状态为 `unknown` 或 `revoked` 时执行自己的策略。EMQX 上的 Stapling 设置只控制服务端行为。将此功能用于生产前，请查看服务端的获取错误，并使用 PKI 工具验证实际客户端的拒绝行为。

如果握手未附带响应，请检查签发者证书文件、响应服务器地址、从 EMQX 到响应服务器的网络连通性、服务端证书配置和服务端日志。如需回退，在该监听器上关闭 OCSP Stapling，并重新验证普通 TLS 连接。
