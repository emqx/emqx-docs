---
description: "在 EMQX 中配置单向或双向 TLS 认证的 MQTT 监听器，并验证证书信任和消息投递。"
---

# 启用 TLS 和双向 TLS 认证

为 MQTT 配置 TLS 监听器，并在保持证书验证开启的情况下测试消息收发。

## 前提条件

准备服务端证书链、匹配的私钥和供客户端使用的受信任 CA 证书包。服务端证书的主题备用名称（SAN）必须包含客户端实际使用的 DNS 名称或 IP 地址。本地测试请参见[创建私有测试 CA](certificates.md#创建私有测试-ca)，其中签发的服务端证书涵盖 `localhost` 和 `127.0.0.1`。

证书文件的路径必须在每个运行该监听器的节点上对 EMQX 进程可读。使用容器时，需将相应文件挂载到容器内。请通过 Docker 映射 TLS 端口或通过负载均衡器开放该端口，并放行防火墙流量。MQTT TLS 通常使用端口 `8883`，以实际生效的[监听器配置](../../guides/configuration/listener.md)为准。

## 选择 TLS 终止位置

| 部署方式 | 配置要点 |
| --- | --- |
| 客户端直连 EMQX | 由 EMQX 提供服务端证书并处理 TLS 握手。请估算并测量服务端的握手负载。 |
| 在负载均衡器上终止 TLS | 由负载均衡器提供证书。确定负载均衡器到 EMQX 之间是否也使用 TLS，并单独配置受信任的客户端身份转发。 |

在代理上终止 TLS 后，需单独配置代理到 EMQX 的连接加密。如果 EMQX 需要原客户端身份，还需配置相应的转发方式。参见[负载均衡](../../guides/cluster/lb.md)。

## 启用单向 TLS 认证

单向认证时，客户端验证 EMQX 的证书，EMQX 不要求客户端提供证书。如需验证客户端凭据，请配置 [MQTT 认证](../authentication/index.md)。

默认 SSL 监听器使用端口 `8883`。请在向隔离测试环境以外开放该监听器之前，更换自带的测试证书。

1. 在 EMQX Dashboard 中，进入**管理** -> **监听器**，编辑 SSL 监听器。
2. 在**证书来源**下选择服务端证书的提供方式：
   - **手动输入**：将 **TLS Cert** 和 **TLS Key** 分别设为服务端证书链和私钥的文件路径。确保 EMQX 在所有相关节点上都能读取这两个文件。
   - **从托管证书中选择**：选择证书包的**命名空间**（全局证书包选择**全局**）和**托管证书包名称**。如需新建，点击**创建托管证书**并[通过 Dashboard 创建证书包](certificates.md#通过-dashboard-创建托管证书包)。有关多个证书包的配置，请参见[使用 SNI 选择证书](certificates.md#使用-sni-选择证书)。
3. 保持**双向认证**（Verify Peer）和**强制验证对端证书**关闭。
4. 点击**更新**保存配置，然后[验证消息收发](#验证消息收发)。

基于文件路径的等效配置如下：

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  ssl_options {
    certfile = "etc/certs/server.crt"
    keyfile = "etc/certs/server.key"
    verify = verify_none
    fail_if_no_peer_cert = false
  }
}
```

此处的 `verify_none` 表示 EMQX 不验证客户端证书。客户端仍须验证 EMQX 的证书。EMQX 会拒绝同时设置 `verify_none` 和 `fail_if_no_peer_cert = true` 的配置。

如果通过文件管理部署，请将配置写入 `base.hocon` 并按[配置管理流程](../../guides/configuration/configuration.md)应用。Dashboard 或 API 设置的优先级可能高于该文件。请安排所需的重启，并验证实际生效的监听器配置。

## 验证消息收发

安装 [MQTTX CLI](https://mqttx.app/zh/cli)。在本机启动订阅客户端，并等待订阅成功：

```bash
mqttx sub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-sub --reconnect-period 0 \
  --ca rootCA.crt -t docs/tls -q 1
```

在另一个终端中，通过同一个 TLS 端点发布消息：

```bash
mqttx pub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-pub --reconnect-period 0 \
  --ca rootCA.crt -t docs/tls -q 1 -m 'hello over TLS'
```

订阅者应显示主题 `docs/tls` 和正文 `hello over TLS`。启用 MQTT 认证时，请为两个客户端都添加所需的 MQTT 凭据。使用非本地部署时，请使用实际的主机名和 CA 证书包。

## 启用双向 TLS 认证

签发客户端证书并准备匹配的私钥，向 EMQX 提供签发客户端证书的 CA。在 Dashboard 中编辑同一个 SSL 监听器：

1. 如果选择**手动输入**，将 **CA Cert** 设为受信任的客户端 CA 证书包路径。如果选择**从托管证书中选择**，请使用同时包含服务端证书链、服务端私钥和客户端 CA 的证书包。参见[通过 Dashboard 创建托管证书包](certificates.md#通过-dashboard-创建托管证书包)。
2. 启用**双向认证**和**强制验证对端证书**。
3. 点击**更新**保存监听器配置。

基于文件路径的等效配置如下：

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  ssl_options {
    certfile = "etc/certs/server.crt"
    keyfile = "etc/certs/server.key"
    cacertfile = "etc/certs/rootCA.crt"
    verify = verify_peer
    fail_if_no_peer_cert = true
  }
}
```

发布和订阅客户端都需要证书和私钥。先启动订阅者，再在另一个终端启动发布者：

```bash
mqttx sub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-sub --reconnect-period 0 \
  --ca rootCA.crt --cert client.crt --key client.key \
  -t docs/tls -q 1
```

```bash
mqttx pub -h 127.0.0.1 -p 8883 -l mqtts -V 5.0 -i tls-pub --reconnect-period 0 \
  --ca rootCA.crt --cert client.crt --key client.key \
  -t docs/tls -q 1 -m 'hello with mTLS'
```

订阅者应收到 `hello with mTLS`。去掉 `--cert` 和 `--key` 后重新测试，TLS 连接应失败。若需将证书主体映射为 MQTT 用户名或客户端 ID，请参见 [X.509 证书认证](../../guides/access-control/authn/x509.md)。主题权限仍由授权策略决定。

## 使用托管证书

先创建证书包，再在监听器中引用。以下配置使用全局证书包代替上述三个路径字段。双向认证所用的证书包必须包含服务端证书链、私钥和客户端 CA 证书：

```hocon
listeners.ssl.default.ssl_options {
  managed_certs = { bundle_name = "mqtt-server" }
  verify = verify_peer
  fail_if_no_peer_cert = true
}
```

使用全局证书包时省略 `namespace`。使用租户证书包时，显式指定 `namespace`，例如 `tenant-a`。如需按域名选择不同证书，请参见[使用 SNI 选择证书](certificates.md#使用-sni-选择证书)。

## TLS 配置参考

| `ssl_options` 下的设置 | 说明 |
| --- | --- |
| `verify` | `verify_peer` 验证客户端证书，`verify_none` 不验证客户端证书。 |
| `fail_if_no_peer_cert` | 设为 `true` 时，客户端必须提供证书，且必须配合 `verify_peer` 使用。设为 `false` 并使用 `verify_peer` 时，客户端可不提供证书。如果提供了证书，EMQX 仍会验证。 |
| `versions` | 默认启用 `tlsv1.3` 和 `tlsv1.2`。MQTT SSL 监听器使用 TLS，DTLS 用于支持它的 UDP 网关。 |
| `ciphers` | 可选的密码套件列表。请选择与 TLS 版本和证书兼容的套件。有关 PSK 的单独要求，请参见 [TLS-PSK](psk.md)。 |
| `depth` | 证书链最大深度，默认值为 `10`。 |
| `password` | 加密私钥的口令。可使用 `file://` 引用文件来避免在配置中直接填写口令。文件必须存在于每个相关节点上。文件读取规则和末尾空白处理请参见[从文件加载 Secret](../../guides/configuration/secret-from-file.md)。 |
| `handshake_timeout` | 默认值为 `15s`。增大超时前，请先检查网络和证书错误。 |
| `enable_crl_check` | 客户端证书的 [CRL 检查](crl.md)，默认关闭。 |
| `ocsp` | 服务端证书的 [OCSP Stapling](ocsp.md)，默认关闭。 |

### TLS 会话票据

`session_tickets` 默认为 `disabled`。`stateless` 启用 TLS 1.3 会话票据，但恢复后的连接不保留客户端证书信息。`stateless_with_cert` 保留该信息，可用于依赖客户端证书的认证。启用任一模式前，请为 `node.tls_stateless_tickets_seed` 设置非空密钥。需要接受同一票据的节点应使用一致的密钥。上述模式只适用于 TLS 1.3。TLS 1.2 会话复用由 `ssl_options.reuse_sessions` 单独控制，默认关闭（`false`）。

这些模式不会启用客户端早期数据（0-RTT）。请在 TLS 握手完成后再发送 MQTT 报文。生产环境启用会话恢复前，请验证客户端重连和依赖证书的身份处理。

## 排查和清理

| 现象 | 排查方法 |
| --- | --- |
| 主机名或 IP 地址不匹配 | 使用 SAN 中的名称或地址连接，或重新签发包含正确 SAN 的证书。保持主机名验证开启。 |
| 未知 CA 或证书链不完整 | 为客户端提供正确的受信任根 CA 证书包。如果服务端证书由中间 CA 签发，将中间证书放在服务端终端实体证书之后。 |
| 服务端要求客户端证书 | 提供有效的客户端证书及私钥，或按实际安全要求调整监听器的客户端证书验证策略。 |
| TLS 握手成功，但 MQTT 请求被拒绝 | 检查 MQTT 凭据、客户端 ID 策略和主题授权。 |
| 文件不可读 | 检查各节点上的容器挂载、文件所有者、权限和路径。 |

按 Ctrl+C 停止测试订阅者。请勿将生产私钥存入示例目录。确认测试监听器已不再引用测试证书后，再移除这些证书。
