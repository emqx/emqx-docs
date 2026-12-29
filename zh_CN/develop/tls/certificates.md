---
description: "创建测试证书、管理 EMQX 托管证书包，并通过新连接验证证书轮换结果。"
---

# 创建、管理和轮换 TLS 证书

为 MQTT TLS、WSS、Dashboard HTTPS 或出站连接准备证书。EMQX 支持通过路径引用 PEM 文件，从 6.1 起也支持可复用的托管证书包。

## 选择证书来源

如果客户端需要通过现有的信任库校验公开主机名，请使用公共 CA 签发的证书。如果你能向设备和服务分发信任配置，也可使用企业内部 CA。签发、密钥保护、吊销和续期流程符合要求时，私有 CA 也可用于生产环境。

`etc/certs` 中自带的证书仅用于测试，请在开放生产端点前更换。TLS 能否正常使用还取决于证书的 SAN、用途、信任链和私钥，组织验证本身不能保证这些条件。

## 创建私有测试 CA

以下命令使用 OpenSSL 3 创建临时的本地 CA，后续用它为 `localhost` 和 `127.0.0.1` 签发服务端证书。在新的私有目录中执行命令。CA 私钥只保留在签发端，请勿复制到 EMQX 或客户端。

```bash
umask 077
mkdir emqx-tls-test
cd emqx-tls-test
openssl genrsa -aes256 -out rootCA.key 3072
openssl req -x509 -new -sha256 -days 3650 \
  -key rootCA.key -out rootCA.crt -subj '/CN=EMQX Test CA' \
  -addext 'basicConstraints=critical,CA:TRUE' \
  -addext 'keyUsage=critical,keyCertSign,cRLSign'
```

OpenSSL 会提示输入 CA 私钥的口令。此 CA 证书为自签名证书，下面的终端实体证书均由该 CA 签发。

## 签发服务端证书

如果使用实际的主机名，请替换 SAN 中的值。通用名称（CN）用于标识证书主体，校验主机名或 IP 地址时仍需匹配 SAN。

```bash
openssl genrsa -out server.key 2048
openssl req -new -key server.key -out server.csr -subj '/CN=localhost'
cat > server.ext <<'EOF'
basicConstraints=critical,CA:FALSE
keyUsage=critical,digitalSignature,keyEncipherment
extendedKeyUsage=serverAuth
subjectAltName=DNS:localhost,IP:127.0.0.1
EOF
openssl x509 -req -in server.csr -CA rootCA.crt -CAkey rootCA.key \
  -CAcreateserial -out server.crt -days 365 -sha256 -extfile server.ext
openssl verify -CAfile rootCA.crt -verify_hostname localhost server.crt
```

预期输出为 `server.crt: OK`。如果服务端证书由中间 CA 签发，请在服务端证书链文件中先放服务端证书，再放中间证书。客户端单独持有受信任的根 CA 证书。

## 签发客户端证书

如果使用双向 TLS 认证，请为每个客户端签发独立证书，并设置扩展密钥用途为 `clientAuth`：

```bash
openssl genrsa -out client.key 2048
openssl req -new -key client.key -out client.csr -subj '/CN=device-001'
cat > client.ext <<'EOF'
basicConstraints=critical,CA:FALSE
keyUsage=critical,digitalSignature
extendedKeyUsage=clientAuth
EOF
openssl x509 -req -in client.csr -CA rootCA.crt -CAkey rootCA.key \
  -CAcreateserial -out client.crt -days 365 -sha256 -extfile client.ext
openssl verify -CAfile rootCA.crt -purpose sslclient client.crt
```

将客户端自己的证书和私钥以及服务端的 CA 证书包交给客户端。为 EMQX 配置服务端证书和私钥，以及用于验证客户端的 CA 证书包。若要把证书主体映射为 MQTT 身份，请参见 [X.509 证书认证](../../guides/access-control/authn/x509.md)。

## 基于路径的证书

通过 `certfile` 和 `keyfile` 引用文件。需要验证对端时，还需使用 `cacertfile`。确保 EMQX 能在各相关节点上读取配置路径上的文件。如果使用容器，请显式挂载这些文件。

| 文件 | 用途 |
| --- | --- |
| 服务端证书链 | 先放服务端证书，再放中间证书。 |
| 服务端私钥 | 与服务端证书匹配的私钥，需限制读取权限。 |
| CA 证书包 | 包含验证对端所用的信任锚，需与服务端证书链分别配置。 |

请按 [TLS 监听器示例](enable.md#启用单向-tls-认证)应用配置，并通过自己的证书工具部署和更新文件。

## 托管证书

自动签发和续期请参见 [EMQX ACME 插件](../../guides/extensions/plugin-catalog/6.3/emqx-acme.md)。有关出站 TLS 客户端的证书信任，请参见[出站 TLS 的受信任 CA 证书](../../guides/network/tls-certificate.md#出站-tls-的受信任-ca-证书)。

证书包通过名称标识，也可以归属于特定租户命名空间。MQTT SSL/WSS 监听器、Dashboard HTTPS 及支持 TLS 的连接器可以复用证书包。EMQX 将证书包存储在 `data/certs2/` 下，请使用 Dashboard 或 API 管理。

| 证书包文件 | API 字段 | 用途 |
| --- | --- | --- |
| `key.pem` | `key` | 私钥。 |
| `chain.pem` | `chain` | 终端实体证书及中间证书链。 |
| `ca.pem` | `ca` | 可选，用于验证对端的 CA 证书包。 |
| `key-password` | `key_password` | 可选，加密私钥的口令。 |

### 私密文件权限

从 EMQX 6.3.4 起，通过 REST API 上传或替换托管证书包中的 `key.pem` 或 `key-password` 时，EMQX 会先将文件权限设为 `0600`，再写入内容。只有文件所有者可以读写。如果无法设置权限，该文件上传失败。`chain.pem` 和 `ca.pem` 仍按默认方式设置权限。

EMQX 不会自动修正旧版本写入的文件或节点入群时复制的文件。请在每个需要修正权限的节点上，在节点完成升级或证书包复制后运行以下命令。节点必须运行 EMQX 6.3.4 或更高版本。

```bash
emqx eval 'emqx_managed_certs:ensure_private_file_modes().'
```

该命令检查本节点全局和各命名空间中的托管证书包，仅修正私密文件的权限。它会跳过非普通文件和无法读取文件状态的路径。返回 `ok` 表示尝试修改的权限均已成功设置，仍可能有文件被跳过。返回 `{error, ...}` 时会列出无法修改的文件及原因。

### 通过 Dashboard 创建托管证书包

1. 进入**管理** -> **证书**，点击**创建**。
2. 输入名称。创建全局证书包时，保持命名空间开关关闭。创建租户证书包时，选择自己有权管理的命名空间。
3. 提供 TLS 证书链和匹配的私钥。配置双向 TLS 认证，或出站连接需要验证对端时，添加 CA 证书包。私钥已加密时，提供私钥口令。
4. 保存后，在监听器或连接器中选择该证书包。

全局管理员可管理全局及租户证书包。命名空间用户可管理自身命名空间内的证书包。可以按命名空间筛选证书包，进行编辑或在删除前检查其依赖。

### 通过 API 管理托管证书包

API 接受以 PEM 字符串为值的 JSON 字段。为下列路径添加 `/api/v5` 前缀，并使用对此操作有权限的 API 密钥认证。

| 操作 | 全局路径 | 租户路径 |
| --- | --- | --- |
| 创建或更新 | `POST /certs/global/name/{name}` | `POST /certs/ns/{namespace}/name/{name}` |
| 列出证书包 | `GET /certs/global/list` | `GET /certs/ns/{namespace}/list` |
| 列出可用的文件类型 | `GET /certs/global/name/{name}` | `GET /certs/ns/{namespace}/name/{name}` |
| 删除证书包或文件 | `DELETE /certs/global/name/{name}` | `DELETE /certs/ns/{namespace}/name/{name}` |

如未安装 Python 3，请先安装。在上述示例中存放 `server.key`、`server.crt` 和 `rootCA.crt` 的目录（`emqx-tls-test`）中执行以下命令生成 `bundle.json`，避免在命令参数中传入私钥内容：

```bash
python3 <<'PY'
import json
import os
from pathlib import Path
os.umask(0o077)
Path("bundle.json").write_text(json.dumps({
    "key": Path("server.key").read_text(),
    "chain": Path("server.crt").read_text(),
    "ca": Path("rootCA.crt").read_text(),
}))
PY
```

在同一目录中，将 `EMQX_API_KEY` 设为 API 密钥的标识。运行以下命令后，curl 会提示输入 API Secret：

```bash
curl --fail-with-body --user "$EMQX_API_KEY" \
  --write-out '\nHTTP %{http_code}\n' \
  -H 'Content-Type: application/json' \
  --data-binary @bundle.json \
  http://127.0.0.1:18083/api/v5/certs/global/name/mqtt-server
```

预期返回 `HTTP 204`。如果管理端点位于远程，请使用 HTTPS。完成请求后移除 `bundle.json`，因为文件包含私钥。加密私钥需要在 JSON 中加入 `key_password`。API 还支持通过 `acc_key` 提供账户私钥，本例手动签发的 TLS 证书包无需该字段。

如需删除单个文件，请在 DELETE 路径后添加查询参数 `?kind=key`、`?kind=chain`、`?kind=ca`、`?kind=key_password` 或 `?kind=acc_key`。从 EMQX 6.1.4 起，只要还有配置引用该证书包，EMQX 就会拒绝删除证书包或其中的单个文件。返回的 `400` 响应会按命名空间列出 `referencing_configs`。请更新所有列出的依赖后再试，`force_delete=true` 无法跳过此检查。

## 使用 SNI 选择证书

先创建需要使用的两个证书包，再配置监听器：

```hocon
listeners.ssl.default.ssl_options {
  managed_certs = [
    { bundle_name = "default-cert", sni = "mqtt.example.com" },
    { namespace = "tenant-a", bundle_name = "tenant-cert", sni = "mqtt.tenant-a.example.com" }
  ]
  verify = verify_none
  fail_if_no_peer_cert = false
}
```

EMQX 选择与客户端 SNI 匹配的条目。如果未找到匹配项，则使用第一个条目。使用全局证书包时省略 `namespace`。在每张证书的 SAN 中配置对应的主机名，并分别测试发送匹配主机名和不发送 SNI 的客户端。这项配置只用于选择证书，租户授权仍需单独配置。OCSP Stapling 不能与托管证书选择列表同时启用。

## 轮换并验证证书

1. 列出所有引用这些路径或证书包的监听器和连接器。记录现有证书的指纹和到期时间，并安全保留原证书和私钥以便回退。
2. 应用前，检查新证书链、SAN、私钥是否匹配，以及客户端是否信任新证书。更换 CA 时，请先分发兼容的信任锚，再切换服务端证书。
3. 使用文件路径时，在各节点上一致地替换文件。使用托管证书包时，通过 Dashboard 或 API 更新证书包，更新会影响所有引用它的资源。
4. 对每个节点和主机名建立**新的 TLS 连接**，检查对端出示的证书，并验证应用消息。证书缓存和已有出站连接可能延迟观察到新证书的时间。已有 MQTT 连接不会因文件变更而重新握手。
5. 验证失败时，恢复原来匹配的证书及私钥并重新测试新连接。轮换完成且超过回退期限后，再移除原证书和私钥。

EMQX 可以在无需重启的情况下重新加载证书文件。请在轮换时验证特定监听器或连接器的实际行为。缓存间隔不能用来推断已有连接何时会采用新证书。

接下来可[配置 TLS 监听器](enable.md)、[检查客户端证书吊销状态](crl.md)或[配置服务端 OCSP Stapling](ocsp.md)。
