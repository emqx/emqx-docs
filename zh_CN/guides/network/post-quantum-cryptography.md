# 为 MQTT 连接启用后量子密码算法

对于需要长期保密的 MQTT 数据，后量子密码学（PQC）有助于防范攻击者收集加密流量、日后再解密的风险。本文介绍两种互补的安全能力：

- **混合密钥交换**：保护 MQTT 流量的长期机密性。在 TLS 1.3 握手中，`X25519MLKEM768` 组结合传统的 X25519 与后量子算法 ML-KEM-768 来协商会话密钥。有关混合密钥交换的定义，请参阅 [RFC 10024](https://www.rfc-editor.org/rfc/rfc10024.html)。
- **后量子数字签名**：使用 ML-DSA 证书对 TLS 通信双方进行身份认证。

这两种能力可以独立部署。例如，您可以在使用 RSA 或 ECDSA 证书的同时采用混合密钥交换，并单独将证书认证迁移到 ML-DSA。

## 直接连接 EMQX

1. 官方 Docker 镜像 `emqx/emqx-enterprise:6.3.3` 支持 `X25519MLKEM768`。如需检查已安装的 EMQX 是否支持该组，请在每个接收通过 TLS 建立的 MQTT 连接的 EMQX 6.3 节点上运行以下命令。您也可以从客户端[验证 TLS 握手](#验证-tls-握手)。

   ```bash
   emqx eval 'lists:member(x25519mlkem768, ssl:groups(default)).'
   ```

   如果返回 `true`，该节点可以直接协商此混合组。如果返回 `false`，您可以使用上述 Docker 镜像，或[在支持该组的负载均衡器上终结 TLS](#在负载均衡器上强制使用混合密钥交换)。

2. 使用允许 TLS 1.3 连接的监听器。默认的 SSL 监听器（端口 `8883`）已启用 TLS 1.3。如需将该监听器限制为仅接受 TLS 1.3，请在 `base.hocon` 中设置 `listeners.ssl.default.ssl_options.versions = ["tlsv1.3"]`，然后重启节点。监听器的 `ciphers` 设置用于选择 TLS 记录的加密算法。

   如果客户端在 TLS 1.3 的 `ClientHello` 中同时发送 `X25519MLKEM768` 和 `X25519` 的密钥份额，即使客户端将混合组列在首位，EMQX 6.3.3 的默认监听器也会选择传统的 `X25519`。如果客户端声明支持这两个组，但仅发送混合组的密钥份额，监听器就会选择 `X25519MLKEM768`。

3. EMQX 6.3.3 的 MQTT 监听器没有限制 TLS 1.3 密钥交换组的配置项。如需强制使用混合密钥交换，可以将每个客户端配置为仅使用 TLS 1.3 并且仅提供 `X25519MLKEM768` 组，也可以[在负载均衡器上终结 TLS，只接受使用该组的连接](#在负载均衡器上强制使用混合密钥交换)。

## 在 MQTT.js 客户端强制使用混合密钥交换

将 `minVersion` 设为 `TLSv1.3`，并将 `ecdhCurve` 设为 `X25519MLKEM768`，即可要求客户端使用混合密钥交换。Node.js 会验证服务器证书，并检查证书是否与主机名匹配。如果服务器无法协商该组，TLS 握手就会失败。

运行 `node -p process.versions.openssl`，确认 Node.js 使用的 OpenSSL 版本为 3.5 或更高，然后运行 `npm install mqtt@5` 安装 MQTT.js。

要连接自己的 MQTT 服务器，请将示例保存为 `publish.mjs`，将 `mqtt.connectAsync` 中的地址替换为该服务器 TLS 监听器的 `mqtts://` 地址，然后运行 `node publish.mjs`。脚本会先打印其用户名，收到服务器对 QoS 1 消息的发布确认后，再打印对应的主题。

```javascript
import { randomBytes, randomUUID } from 'node:crypto'
import mqtt from 'mqtt'

// broker.emqx.io 为每个用户名提供独立的主题空间。
// 需要与此客户端互通消息的所有客户端都应使用此用户名。
const username = `emqx-${randomBytes(8).toString('hex')}`
console.log(`Username: ${username}`)

const client = await mqtt.connectAsync('mqtts://broker.emqx.io:8883', {
  username,
  minVersion: 'TLSv1.3',
  ecdhCurve: 'X25519MLKEM768',
  reconnectPeriod: 0
})

try {
  const topic = `examples/pqc/${randomUUID()}`
  await client.publishAsync(topic, 'hello', { qos: 1 })
  console.log(`Broker acknowledged the publish to ${topic}`)
} finally {
  await client.endAsync()
}
```

## 在负载均衡器上强制使用混合密钥交换

采用 TLS 透传时，客户端与 EMQX 协商密钥交换组。如需在负载均衡器上强制使用混合密钥交换，请在该负载均衡器上终结 TLS。例如，使用集成 OpenSSL 3.5 或更高版本的 NGINX，在 `stream` 模块中找到监听 `8883` 端口的 `server` 块，替换其中的 `ssl_protocols` 指令并设置 `ssl_ecdh_curve`。证书和上游服务器的配置请参阅[配置反向代理 MQTT SSL](../cluster/lb-nginx.md#配置反向代理-mqtt-ssl)。

```nginx
ssl_protocols TLSv1.3;
ssl_ecdh_curve X25519MLKEM768;
```

运行 `nginx -t` 验证配置，通过后重新加载 NGINX。仅支持传统密钥交换组的客户端将无法与该端点完成 TLS 握手。TLS 在 NGINX 上终结，因此上述设置保护的是客户端到 NGINX 的连接。如果 NGINX 到 EMQX 的链路也需要保护，请单独配置并验证该链路的 TLS 连接。

## 检查监听器的证书链

使用 OpenSSL 3.5 或更高版本检查 MQTT 客户端收到的证书链。如果 TLS 在负载均衡器上终结，客户端收到的是负载均衡器的证书链。

1. 将以下命令中的 `mqtt.example.com` 和 `8883` 替换为客户端实际连接的主机名和端口。如果使用私有 CA，请添加 `-CAfile root-ca.pem`，指定客户端信任的 CA 证书。如果使用双向 TLS，还需添加 `-cert client.pem -key client.key`。

   ```bash
   broker_host=mqtt.example.com
   openssl s_client -connect "${broker_host}:8883" -servername "$broker_host" \
     -verify_hostname "$broker_host" -verify_return_error </dev/null
   ```

   如需同时查看监听器发送的每张证书的 PEM 内容，请添加 `-showcerts`。

2. 在输出的 `Certificate chain` 部分，检查编号为 `0` 的服务器证书（叶证书）和每张中间 CA 证书。`PKEY` 表示证书主体的公钥算法，`sigalg` 表示签发者为该证书签名时使用的算法。以下示例中的叶证书使用 ML-DSA-65 公钥，但仍依赖签发者的 ECDSA 签名。

   ```text
   a:PKEY: ML-DSA-65, 15616 (bit); sigalg: ecdsa-with-SHA256
   ```

3. 检查根 CA 的公钥。监听器通常省略根证书，因此请使用客户端信任库中对应的根证书。如需离线检查 EMQX 监听器配置的证书链，可将以下命令中的 `root-ca.pem` 替换为该监听器的 `ssl_options.certfile` 指定的 PEM 文件。

   ```bash
   openssl storeutl -certs -noout -text root-ca.pem |
     grep -E 'Issuer:|Subject:|Public Key Algorithm:|Signature Algorithm:'
   ```

如果整条认证路径都使用 ML-DSA，从叶证书到受信任的根 CA，各级公钥都应使用 ML-DSA，叶证书和每张中间 CA 证书的签发者签名也应使用 ML-DSA。证书链仍使用 RSA 或 ECDSA 的监听器也可以协商混合组 `X25519MLKEM768`。请单独[验证 TLS 握手](#验证-tls-握手)，确认实际协商的组。

## 使用 ML-DSA 证书进行身份认证

如果监听器仅提供 ML-DSA-65 服务器证书，客户端必须支持 TLS 1.3 并能验证 ML-DSA-65 签名才能连接。如果部分设备尚不支持 ML-DSA-65，可以保留使用 RSA 或 ECDSA 证书的现有监听器，并在单独的监听器上部署 ML-DSA 证书。只要客户端和现有监听器都支持 `X25519MLKEM768`，就可以协商使用该组。

向 CA 申请 ML-DSA-65 服务器证书，并确保整条 CA 证书链都使用 ML-DSA 密钥和签名。在支持 ML-DSA-65 的 EMQX 节点上，将该监听器的 `ssl_options.certfile` 指向 PEM 格式的证书链，`ssl_options.keyfile` 指向匹配的私钥，并在客户端配置受信任的根 CA 证书。有关 ML-DSA 在 X.509 证书中的用法，请参阅 [RFC 9881](https://www.rfc-editor.org/rfc/rfc9881.html)。

如需为 EMQX 监听器启用双向 TLS，请为每台设备签发 ML-DSA-65 证书，并通过 MQTT.js 的 `cert` 和 `key` 选项提供设备证书和私钥。在监听器上，将 `ssl_options.cacertfile` 指向验证客户端证书所用的 CA 证书包，并启用强制客户端证书验证。参阅[启用双向认证](../../develop/tls/enable.md#启用双向-tls-认证)。

## 验证 TLS 握手

使用 OpenSSL 3.5 或更高版本检查监听器能否协商 `X25519MLKEM768`。测试自己的监听器时，请在 `-connect`、`-servername` 和 `-verify_hostname` 中使用监听器的主机名，并在 `-connect` 中指定端口。

```bash
openssl s_client -connect broker.emqx.io:8883 -servername broker.emqx.io \
  -verify_hostname broker.emqx.io -verify_return_error \
  -tls1_3 -groups X25519MLKEM768 -brief -no_ign_eof </dev/null
```

示例的输出包含以下几行。

```text
Protocol version: TLSv1.3
Verification: OK
Negotiated TLS1.3 group: X25519MLKEM768
```

对于私有 CA，请使用 `-CAfile` 指定 CA 证书路径。对于双向 TLS，还需使用 `-cert` 和 `-key` 指定客户端证书和私钥。如果端点强制使用混合密钥交换，请将参数改为 `-groups X25519` 后再次测试，确认握手失败。

如需验证服务器的 ML-DSA-65 握手签名，请指定相应的 CA 文件，并在命令中添加 `-sigalgs mldsa65`。确认同一次握手的输出包含 `Signature type: mldsa65`。对于双向 TLS，请使用设备证书发布一条 QoS 1 消息，并确认收到 EMQX 的发布确认。

## 制定后量子密码学迁移计划

混合密钥交换会增大 TLS 握手报文。在所有设备上强制使用该混合密钥交换组之前，请先在有代表性的设备和网络链路上测试握手成功率和耗时。制定迁移计划时，除 TLS 密钥交换外，还应盘点证书签名、固件签名和硬件信任根。有关 `X25519MLKEM768` 对握手报文大小的影响，请参阅中国联通研究院的[《2025 中国联通后量子密码白皮书》](https://www.future-forum.org.cn/cn/leon/a/upfiles/file/202509/20250919143959215921.pdf#page=67)。
