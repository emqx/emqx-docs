# 开启 SSL/TLS 连接

SSL/TLS 加密功能会在传输层对网络连接进行加密，它能在提升通信数据安全性的同时，保证数据的完整性。

本章节将向您详细介绍 SSL/TLS 加密连接的功能和优势以及在 EMQX 上开启 SSL/TLS 的步骤。

## 安全优势

启用 SSL/TLS 连接提供了以下安全优势：

1. **强认证**：开启 TLS 连接后，通讯双方将互相检查对方的身份，比如通过检查对方持有的 X.509 数字证书；这类数字证书通常是由受信机构 CA（Certificate Authority）颁发，不可伪造。
2. **机密性**：开启 TLS 连接后，每次会话都会根据双方协商得到的会话密钥进行加密。任何第三方都无法知晓通讯内容，因此即使一次会话的密钥泄露，也不影响其他会话的安全性。
3. **完整性**：加密通讯中的数据被篡改的可能性极低。

## 使用方式对比

您可以为包括 MQTT 在内的所有连接启用 SSL/TLS 加密连接，保证接入与消息传输安全。对于客户端的 SSL/TLS 连接，您可以根据使用场景选择以下两种使用方式之一：

| 使用方式                                  | 优势                                       | 缺点                                                                                                                |
| ----------------------------------------- | ------------------------------------------ | ------------------------------------------------------------------------------------------------------------------- |
| 在 EMQX 上开启 SSL/TLS | 简单易用，不需要额外的组件。               | 会增加 EMQX 的资源消耗，如果连接数量巨大，可能会导致较高的 CPU 和内存消耗。                                         |
| 通过代理或负载均衡终结 TLS 连接           | 不影响 EMQX 性能，同时提供了负载均衡能力。 | 需要额外部署 [HAProxy](../cluster/lb-haproxy.md)、[NGINX](../cluster/lb-nginx.md) 或使用[云厂商负载均衡服务](../cluster/lb.md#公有云厂商-lb-产品)，其中只有部分云厂商支持 TCP SSL/TLS 终结。 |

有关如何通过代理或负载均衡终结 TLS 连接，请参考[集群负载均衡](../cluster/lb.md)。

## 单/双向认证对比

EMQX 提供了非常完整的 SSL/TLS 能力支持，支持通过 X.509 证书实现单向和双向客户端/服务器互信认证：

| 认证方式 | 说明 | 验证方式 | 优缺点 |
| --- |  --- |  --- |  --- |
| 单向认证 | 客户端验证服务器身份，但服务器不验证客户端的身份 | 客户端通常不需要提供证书，仅需验证服务器的证书是否由受信任的证书颁发机构（CA）签发 | 只能实现通信数据的机密性和完整性，但无法保证通信双方的身份 |
| 双向认证 | 服务器和客户端彼此验证对方的身份 | 需要为每个设备签发证书，服务器验证客户端的证书以确认其身份的合法性 | 可以确保服务器和客户端之间的互信关系，并防止中间人攻击 |

## SSL/TLS 证书

在启用 SSL/TLS 连接之前，您需要准备 SSL/TLS 证书，用于对连接进行身份验证并保障通信安全。

EMQX 同时支持传统的基于文件路径的证书管理方式，以及托管证书（EMQX 6.1+）。托管证书提供集中化管理能力，可在多个监听器和[连接器](../../develop/data-integration/connector.md)之间复用<!--，并支持通过自动证书管理环境（Automated Certificate Management Environment，ACME）实现可选的自动证书签发-->。

有关在 EMQX 中获取、管理和使用 SSL/TLS 证书的完整指南，包括托管证书的使用方式，请参阅 [SSL/TLS 证书](./tls-certificate.md)。

## 启用单向认证的 SSl/TLS 连接

默认情况下，EMQX 在端口 `8883` 上启用 SSL/TLS 监听器，并配置为单向认证模式，即：

- 客户端验证服务器证书
- 服务器不验证客户端证书

你可以通过 Dashboard 或配置文件来配置 SSL/TLS 监听器。在这两种方式下，EMQX 都支持以下两种证书提供方式：

- **基于路径的证书**（传统 PEM 文件）：在配置中通过文件路径直接引用证书文件。
- **托管证书**（EMQX 6.1 引入）：将证书作为可复用的资源由 EMQX 统一管理，并通过名称进行引用。

请根据你的部署方式和运维需求选择合适的方式。

### 通过 Dashboard 启用

1. 进入**管理** -> **监听器**。

2. 点击名为 **default** 的 **SSL** 类型监听器，打开**编辑监听器**页面。

3. 配置以下 SSL/TLS 相关选项：

   - **双向认证**：默认关闭（单向认证）。关闭时，EMQX 不会校验客户端证书。
   
   - **强制验证对端证书**：仅在开启**双向认证**时生效。对于单向认证场景，该选项应保持关闭。
   
   - **会话票据**：用于启用 TLS 1.3 的会话恢复功能。启用后，客户端可在重连时使用服务器签发的加密会话票据恢复之前的 TLS 会话，从而避免完整握手，降低连接延迟和 CPU 开销。
   
     - `disabled`：禁用（默认值）。每次客户端连接或重连时都会执行完整的 TLS 握手。
     - `stateless`：启用无状态会话票据。客户端可使用会话票据恢复 TLS 会话，服务器无需保存会话状态，可提升重连性能。但会话恢复后无法获取 TLS 客户端证书信息，适用于不依赖证书进行认证或授权的场景。
     - `stateless_with_cert`：启用携带证书信息的无状态会话票据。会话恢复后仍可获取证书信息。适用于基于证书进行认证或访问控制（如 mTLS）的场景，但会略微增加网络带宽开销。
   
     ::: tip 注意
   
     要生成会话票据，必须将节点级配置项 `node.tls_stateless_tickets_seed` 设置为一个非空字符串（例如：`node.tls_stateless_tickets_seed = "averysecuresecret"`）。如果在监听器中启用了会话票据，但未设置该配置项，则不会生成会话票据。
   
     会话票据仅适用于 TLS 1.3，且仅支持无状态（stateless）机制，以保证在集群环境中的可扩展性。EMQX 不支持 TLS 1.2 的有状态会话恢复。
   
     此外，EMQX 不支持客户端早期数据（0-RTT），客户端必须在 TLS 握手完成后才能发送 MQTT 数据。
   
     :::
   - **证书来源**：选择服务器证书的提供方式：
     - **手动输入**：使用传统的基于路径的证书文件。需要配置以下字段：
     
       - **TLS Cert**：服务器证书文件路径。
       - **TLS Key**：服务器私钥文件路径。
     
     - **从托管证书中选择**：使用 EMQX 托管的证书包（EMQX 6.1+）。需要配置以下字段：
     
       - **命名空间**：托管证书所在的命名空间（默认：`全局`）。
       - **托管证书包名称**：选择一个已有的托管证书包。若需创建新的证书包，可点击**创建托管证书**。详情请参考：[通过 Dashboard 创建托管证书包](./tls-certificate.md#通过-dashboard-创建托管证书包)。
       - **SNI**（可选）：用于在同一监听器上配置多个证书时，根据客户端请求的 SNI 值匹配对应证书。
     
       你可以点击 “**+**” 按钮添加多个托管证书条目。当配置了多个证书时：
     
       - EMQX 会根据客户端发送的 SNI 动态选择证书。
       - 若未匹配到 SNI，则使用列表中的第一个证书作为默认证书。
   
   - **SSL 版本**：支持所有 TLS/DTLS 版本。默认设置为 `tlsv1.3` 和 `tlsv1.2`。如果 PSK 验证中使用了 PSK 密码套件，确保在此处设置 `tlsv1.2` ， `tlsv1.1` 和 `tlsv1`。更多关于 PSK 的内容请参阅 [PSK 认证](./psk-authentication.md)。
   
   - **加密套件**：用于指定允许使用的加密套件。
   
   - **CA 证书深度**：证书链允许的最大深度，默认值为 `10`。
   
   - **密钥文件密码**：如果密钥文件由密码保护，则需要输入密码。如果希望从文件而不是直接在配置中加载密码，可以使用 `file://<文件路径>` 形式；EMQX 将读取该文件的内容（去除末尾空白字符）作为密码。集群部署时，该文件必须在所有 EMQX 节点上都存在。详见[从文件加载 Secret](../configuration/secret-from-file.md)。

   - **启用 OCSP Stapling**: 默认为不启用；如需获取 X.509 数字证书的撤销状态，可以点击切换开关。具体可参阅 [OCSP Stapling](./ocsp.md)。
   
   - **启用 CRL 检查**：默认为不启用；如需设置证书吊销列表（CRL）检查功能，可以点击切换开关。具体可参阅 [CRL 检查](./crl.md)。
   
4. 配置完成后，点击**更新**以应用更改。

### 通过配置文件启用

你也可以通过修改配置文件中的 `listeners.ssl.default` 配置组来启用 SSL/TLS 连接。

1. 将你的 SSL/TLS 证书文件放置到 EMQX 的 `etc/certs` 目录中。

2. 打开配置文件 `base.hocon`（根据安装方式不同，该文件位于 `./etc` 或 `/etc/emqx/etc` 目录中）。

3. 修改 `listeners.ssl.default` 配置组。

   - 如果您选择使用磁盘上的证书文件（基于路径的证书）：将示例中的证书文件替换为您自己的证书。如需启用单向认证，请设置 `verify = verify_none`：

     ```hocon
     listeners.ssl.default {
       bind = "0.0.0.0:8883"
       
       ssl_options {
         cacertfile = "etc/certs/rootCAs.pem"
         certfile = "etc/certs/server-cert.pem"
         keyfile = "etc/certs/server-key.pem"
         
         verify = verify_none
         fail_if_no_peer_cert = true
       }
     }
     ```

     **配置项说明：**

     - **`cacertfile`**：用于验证客户端证书的受信任 CA 证书（PEM 格式）文件路径。对于单向认证，该文件可以为空或不包含任何 CA 证书。
     - **`certfile`**：服务器 SSL/TLS 证书链（PEM 格式）文件路径。如果监听器使用的服务器证书不是由根 CA 直接签发，需要将中间 CA 证书按顺序追加在服务器证书之后，以形成完整的证书链。
     - **`keyfile`**：与服务器证书对应的私钥文件（PEM 格式）路径。
     - **`verify`**：控制 EMQX 是否验证客户端证书：
       - `verify_none`：不验证客户端证书（单向认证）。
       - `verify_peer`：验证客户端证书（双向认证 / mTLS 必需）。
     - **`fail_if_no_peer_cert`**：当客户端未提供证书时的握手行为：
       - `false`：允许客户端不提供证书，仅在客户端提供了无效证书时拒绝连接（单向认证）。
       - `true`：客户端未提供证书时直接拒绝连接（mTLS 必需）。

   - 如果您使用 EMQX 统一管理并通过名称引用的托管证书，配置示例如下：

     > 托管证书包需要事先通过 Dashboard 或 HTTP API 创建。监听器配置中只需引用已存在的托管证书。

     **示例：引用全局（global）命名空间中的证书**
     
     ```hocon
     listeners.ssl.default {
       bind = "0.0.0.0:8883"
     
       ssl_options {
         managed_certs = [
           {
             bundle_name = "example-cert-1"
             sni  = "example.com"
           },
           {
             bundle_name = "example-cert-2"
             sni  = "api.example.com"
           }
         ]
     
         # 单向认证
         verify = verify_none
         fail_if_no_peer_cert = false
       }
     }
     ```

     > 当引用全局（global）命名空间中的托管证书时，`namespace` 字段需要省略。如果省略 `namespace`，EMQX 会默认使用全局命名空间。

     **示例：引用非全局（租户）命名空间中的证书**
     
     ```hocon
     listeners.ssl.default {
       bind = "0.0.0.0:8883"
     
       ssl_options {
         managed_certs = [
           {
             namespace = "tenant-a"
             bundle_name = "mqtt-cert"
             sni       = "mqtt.tenant-a.example.com"
           }
         ]
     
         verify = verify_none
         fail_if_no_peer_cert = false
       }
     }
     ```
     
     > 当使用创建在非全局（租户）命名空间中的托管证书时，必须显式指定 `namespace` 字段。
     
     当配置了多个托管证书时：
     
     - EMQX 会根据客户端发送的 SNI 动态选择匹配的证书。
     - 如果没有匹配到 SNI，则使用列表中的第一个证书作为默认证书。

4. 重启 EMQX 以使配置生效。

完成 SSL/TLS 连接的配置后，您可以通过 MQTT 客户端连接到 EMQX。

## 单向认证客户端测试

您可以使用 [MQTTX CLI](https://mqttx.app/zh/cli) 进行测试，单向认证通常需要客户端提供 CA 证书，以便客户端验证服务器的身份：

```bash
mqttx sub -t 't/1' -h localhost -p 8883 \
  --protocol mqtts \
  --ca certs/rootCA.crt
```

如果服务器证书 CN 与客户端连接时指定的服务器地址不匹配，将会出现以下错误：

```bash
Error [ERR_TLS_CERT_ALTNAME_INVALID]: Hostname/IP does not match certificate's altnames: Host: localhost. is not cert's CN: Server
```

此时可以设置客户端证书 CN 与服务器地址匹配，或者通过 `--insecure` 选项忽略证书 CN 验证：

```bash
mqttx sub -t 't/1' -h localhost -p 8883 \
  --protocol mqtts \
  --ca certs/rootCA.crt \
  --insecure
```

## 启用双向认证

双向认证是在单向认证的基础上，进一步配置 EMQX 对客户端证书进行验证，以确保客户端的身份合法性。

除此之外，您还需要为客户端生成证书，具体操作请参考[签发客户端证书](./tls-certificate.md#签发客户端证书)。

对于 Dashboard 方式，您可以在**验证客户端证书**处选择**启用**，并配置**没有证书则 SSL 失败**选项为 `true` 强制开启双向认证。

您也可以在配置文件添加以下 2 项配置：

```bash
listeners.ssl.default {
  ...
  ssl_options {
    ...
    # 双向认证，验证客户端证书
    verify = verify_peer
    # 如果客户端没有证书，SSL/TLS 连接将被拒绝
    fail_if_no_peer_cert = true
  }
}
```

## 双向认证客户端测试

您可以使用 [MQTTX CLI](https://mqttx.app/zh/cli) 进行测试，双向认证除了需要客户端提供 CA 证书外，还应当提供客户端证书：

```bash
mqttx sub -t 't/1' -h localhost -p 8883 \
  --protocol mqtts \
  --ca certs/rootCA.crt \
  --cert certs/client-0001.crt \
  --key certs/client-0001.key
```

如果服务器证书 CN 与客户端连接时指定的服务器地址不匹配，将会出现以下错误：

```bash
Error [ERR_TLS_CERT_ALTNAME_INVALID]: Hostname/IP does not match certificate's altnames: Host: localhost. is not cert's CN: Server
```

此时可以设置客户端证书 CN 与服务器地址匹配，或者通过 `--insecure` 选项忽略证书 CN 验证：

```bash
mqttx sub -t 't/1' -h localhost -p 8883 \
  --protocol mqtts \
  --ca certs/rootCA.crt \
  --cert certs/client-0001.crt \
  --key certs/client-0001.key \
  --insecure
```

## 为 MQTT 连接启用后量子密码算法

对于需要长期保密的 MQTT 数据，后量子密码学（PQC）有助于防范攻击者收集加密流量、日后再解密的风险。在 TLS 1.3 握手中，`X25519MLKEM768` 组结合传统的 X25519 与后量子算法 ML-KEM-768 来协商会话密钥。使用该组时，可以使用 RSA 或 ECDSA 证书进行身份认证，也可以单独将证书认证迁移到 ML-DSA。有关混合密钥交换的定义，请参阅 [RFC 10024](https://www.rfc-editor.org/rfc/rfc10024.html)。

### 直接连接 EMQX

1. 官方 Docker 镜像 `emqx/emqx-enterprise:6.3.3` 支持 `X25519MLKEM768`。如需检查已安装的 EMQX 是否支持该组，请在每个接收 MQTT over TLS 连接的 EMQX 6.3 节点上运行以下命令。您也可以从客户端[验证 TLS 握手](#验证-tls-握手)。

   ```bash
   emqx eval 'lists:member(x25519mlkem768, ssl:groups(default)).'
   ```

   如果返回 `true`，该节点可以直接协商此混合组。如果返回 `false`，您可以使用上述 Docker 镜像，或[在支持该组的负载均衡器上终结 TLS](#在负载均衡器上强制使用混合密钥交换)。

2. 使用允许 TLS 1.3 连接的监听器。默认的 SSL 监听器（端口 `8883`）已启用 TLS 1.3。如需将该监听器限制为仅接受 TLS 1.3，请在 `base.hocon` 中设置 `listeners.ssl.default.ssl_options.versions = ["tlsv1.3"]`，然后重启节点。监听器的 `ciphers` 设置用于选择 TLS 记录的加密算法。

   如果客户端在 TLS 1.3 的 `ClientHello` 中同时发送 `X25519MLKEM768` 和 `X25519` 的密钥份额，即使客户端将混合组列在首位，EMQX 6.3.3 的默认监听器也会选择传统的 `X25519`。如果客户端声明支持这两个组，仅发送混合组的密钥份额，监听器就会选择 `X25519MLKEM768`。

3. EMQX 6.3.3 的 MQTT 监听器没有限制 TLS 1.3 密钥交换组的配置项。如需强制使用混合密钥交换，可以将每个客户端配置为仅使用 TLS 1.3 并且仅提供 `X25519MLKEM768` 组，也可以[在负载均衡器上终结 TLS，只接受使用该组的连接](#在负载均衡器上强制使用混合密钥交换)。

### 在 MQTT.js 客户端强制使用混合密钥交换

将 `minVersion` 设为 `TLSv1.3`，并将 `ecdhCurve` 设为 `X25519MLKEM768`，即可要求客户端使用混合密钥交换。Node.js 会验证服务器证书，并检查证书是否与主机名匹配。如果服务器无法协商该组，TLS 握手就会失败。

运行 `node -p process.versions.openssl`，确认 Node.js 使用的 OpenSSL 版本为 3.5 或更高，然后运行 `npm install mqtt@5` 安装 MQTT.js。

要连接自己的 MQTT 服务器，请将示例保存为 `publish.mjs`，将 `mqtt.connectAsync` 中的地址替换为该服务器 TLS 监听器的 `mqtts://` 地址，然后运行 `node publish.mjs`。收到服务器对 QoS 1 消息的发布确认后，脚本会打印对应的主题。

```javascript
import { randomUUID } from 'node:crypto'
import mqtt from 'mqtt'

const client = await mqtt.connectAsync('mqtts://broker.emqx.io:8883', {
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

### 使用 ML-DSA 证书进行身份认证

如果监听器仅提供 ML-DSA-65 服务器证书，客户端必须支持 TLS 1.3 并能验证 ML-DSA-65 签名才能连接。如果部分设备尚不支持 ML-DSA-65，可以保留使用 RSA 或 ECDSA 证书的现有监听器，并在单独的监听器上部署 ML-DSA 证书。只要客户端和现有监听器都支持 `X25519MLKEM768`，就可以协商使用该组。

向 CA 申请 ML-DSA-65 服务器证书，并确保整条 CA 证书链都使用 ML-DSA 密钥和签名。在支持 ML-DSA-65 的 EMQX 节点上，将该监听器的 `ssl_options.certfile` 指向 PEM 格式的证书链，`ssl_options.keyfile` 指向匹配的私钥，并在客户端配置受信任的根 CA。有关 ML-DSA 在 X.509 证书中的用法，请参阅 [RFC 9881](https://www.rfc-editor.org/rfc/rfc9881.html)。

如需在自己的监听器上使用双向 TLS，请为每台设备签发 ML-DSA-65 证书，并通过 MQTT.js 的 `cert` 和 `key` 选项提供设备证书和私钥。在监听器上，将 `ssl_options.cacertfile` 指向验证客户端证书所用的 CA 证书包，并启用强制客户端证书验证。参阅[启用双向认证](#启用双向认证)。

### 在负载均衡器上强制使用混合密钥交换

采用 TLS 透传时，客户端与 EMQX 协商密钥交换组。如需在负载均衡器上强制使用混合密钥交换，请在该负载均衡器上终结 TLS。例如，使用集成 OpenSSL 3.5 或更高版本的 NGINX，在 `stream` 模块中找到监听 `8883` 端口的 `server` 块，替换其中的 `ssl_protocols` 指令并设置 `ssl_ecdh_curve`。证书和上游服务器的配置请参阅[配置反向代理 MQTT SSL](../cluster/lb-nginx.md#配置反向代理-mqtt-ssl)。

```nginx
ssl_protocols TLSv1.3;
ssl_ecdh_curve X25519MLKEM768;
```

运行 `nginx -t` 验证配置，通过后重新加载 NGINX。仅支持传统组的客户端会在此端点握手失败。TLS 在 NGINX 上终结，因此上述设置保护的是客户端到 NGINX 的连接。如果 NGINX 到 EMQX 的链路也需要保护，请单独配置并验证该链路的 TLS 连接。

### 验证 TLS 握手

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

制定迁移计划时，除 TLS 密钥交换外，还应盘点证书签名、固件签名和硬件信任根。混合密钥交换会增大 TLS 握手报文。在所有设备上强制启用前，请先用有代表性的设备和网络链路测试握手成功率和耗时。有关 `X25519MLKEM768` 对握手报文大小的影响，请参阅中国联通研究院的[《2025 中国联通后量子密码白皮书》](https://www.future-forum.org.cn/cn/leon/a/upfiles/file/202509/20250919143959215921.pdf#page=67)。
