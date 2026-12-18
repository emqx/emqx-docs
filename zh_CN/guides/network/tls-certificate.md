# SSL/TLS 证书

SSL/TLS 证书是 EMQX 安全体系的重要组成部分，用于在通信过程中提供身份认证、数据加密和完整性保护。在 EMQX 中，以下场景需要使用 SSL/TLS 证书：

- 基于 TLS 的 MQTT 连接（MQTTS）
- 基于安全 WebSocket 的 MQTT 连接（WSS）
- HTTPS 服务与 Dashboard 访问
- 启用 TLS 的外部连接（例如数据集成）

从 EMQX 6.1 开始，证书不再仅仅被视为配置中的文件路径，而是作为可复用的资源进行管理。EMQX 支持以下两种证书管理方式：

1. **基于路径的证书**（传统方式）：在配置中通过文件路径直接引用证书。
2. **托管证书**（EMQX 6.1+）：将证书作为可复用资源进行集中管理，并通过名称进行引用。

这两种方式都使用标准的 PEM 编码文件，并与 EMQX 的 SSL/TLS 实现完全兼容。

本页面将介绍：

- 如何获取 SSL/TLS 证书  
- EMQX 中证书的管理
- EMQX 如何支持多证书配置<!--以及自动化证书管理环境（Automated Certificate Management Environment， ACME）-->
- 更新 SSL/TLS 证书
- 配置出站 TLS 的受信任 CA 证书

## 获取 SSL/TLS 证书

在 EMQX 使用证书之前，必须先从受信任的来源获取 SSL/TLS 证书。选择哪种获取方式取决于您的部署环境和安全需求。

### 获取证书的方式

您可以通过以下方式获取 TLS 证书：

- **自签名证书**

  由您自己创建的证书颁发机构（CA）签发的证书。此类证书存在较多的安全隐患，仅建议用于测试环境或受控环境。

- **申请或购买由受信任 CA 签发的证书**

  从公共 CA 或企业级 CA 获取的证书，例如：

  - [Let's Encrypt](https://letsencrypt.org/zh-cn/)
  - 云服务提供商（例如华为云、腾讯云）
  - 商业 CA（例如 [DigiCert](https://www.digicert.com/)）

  在生产环境和企业级部署中，通常建议使用 OV（组织验证）或更高级别的证书，以获得更高的安全保障。

<!--- **使用 ACME 自动签发证书**-->

  <!--EMQX 支持通过 ACME 协议（例如 Let’s Encrypt）自动获取并续期服务器证书。-->

### 创建自签名 CA 证书

:::tip 前置准备

已安装 [OpenSSL](https://www.openssl.org/)。

:::

1. 运行以下命令生成密钥对，该命令随即会提示您输入密钥保护密码，后续在生成、签发、验证证书时均需要此密码。请妥善保管相关密钥及密码。

```bash
openssl genrsa -des3 -out rootCA.key 2048
```

2. 运行以下命令通过密钥对中的私有密钥生成 CA 证书，该命令随即会提示您设置证书的唯一标识名称 DN（Distinguished Name）。

```bash
openssl req -x509 -new -nodes -key rootCA.key -sha256 -days 3650 -out rootCA.crt
```

### 签发服务器证书

使用 CA 证书来签发服务器证书，用于验证服务器所有者的身份，服务器证书通常颁发给主机名、服务器名称或域名（如 [www.emqx.com](https://www.emqx.com/zh), localhost）。我们需要 CA 密钥（rootCA.key）、CA 证书（ rootCA.crt）和服务端 CSR （server.csr）生成服务器证书。

1. 运行以下命令生成服务器证书密钥对：

```bash
openssl genrsa -out server.key 2048
```

2. 运行以下命令使用 Server 密钥对制作 CSR。经 CA 根证书私钥签名后，CSR 可生成颁发给用户的证书公钥文件。该命令随即也会要求设置证书的唯一标识名称。

```bash
openssl req -new -key server.key -out server.csr
```

  系统将提示以下信息，对应的含义如下：

  ```bash
  You are about to be asked to enter information that will be incorporated
  into your certificate request.
  What you are about to enter is what is called a Distinguished Name or a DN.
  There are quite a few fields but you can leave some blank
  For some fields there will be a default value,
  If you enter '.', the field will be left blank.
  -----
  Country Name (2 letter code) [AU]: # 国家/地区
  State or Province Name (full name) [Some-State]: # 省/市
  Locality Name (eg, city) []: # 城市
  Organization Name (eg, company) [Internet Widgets Pty Ltd]: # 组织机构（或公司名），如 EMQ
  Organizational Unit Name (eg, section) []: # 机构部门，如 EMQX
  Common Name (e.g. server FQDN or YOUR name) []: # 通用名称，此处应当设置为服务器域名如 mqtt.emqx.com
  ...
  ```

3. 使用 CSR 生成服务器证书，此时也可指定证书的有效天数，此处为 365 天：

  ```bash
  openssl x509 -req -in server.csr -CA rootCA.crt -CAkey rootCA.key -CAcreateserial -out server.crt -days 365
  ```

至此您就得到了一组证书。

```bash
.
├── rootCA.crt
├── rootCA.key
├── rootCA.srl
├── server.crt
├── server.csr
└── server.key
```

### 签发客户端证书

签发客户端证书的步骤与签发服务器证书类似，只是在生成 CSR 时，需要将 Common Name 设置为客户端的唯一标识，如用户名、客户端 ID 等。

客户端证书与服务端证书使用相同的 CA 证书签名，因此客户端证书也可以使用上述 CA 证书签名。

## EMQX 中的证书管理

获取证书后，可以在 EMQX 中通过文件路径引用证书，也可以将其作为可复用的证书资源进行管理。

### 基于路径的证书

基于路径的证书通过在监听器或其他组件的 TLS 配置项中显式指定证书文件路径来进行配置，例如：

- `certfile`
- `keyfile`
- `cacertfile`

在使用基于路径的证书时：

- 证书文件完全由用户或外部工具进行管理。
- 监听器直接引用证书文件路径。
- 证书更新通常通过替换磁盘上的证书文件来完成。

EMQX 在 `etc/certs` 目录下提供了一组示例证书，仅用于测试目的。

基于路径的证书在所有 EMQX 版本中均得到完整支持，并保持兼容。

### 托管证书

从 EMQX 6.1 开始，EMQX 引入了托管证书，这是一种集中式管理 TLS 证书文件的机制，可在多个组件之间复用。

托管证书可以在多个资源中复用，包括：

- MQTT SSL 监听器
- WSS 监听器
- HTTPS / Dashboard 监听器
- 启用 TLS 的连接器（用于数据集成）

托管证书可以通过 Dashboard 或 REST API 创建和管理，并存储在 EMQX 数据目录下的 `data/certs2/` 中。

在内部实现上，EMQX 在与 Erlang/OTP 的 SSL 库交互时，仍然使用基于路径的 PEM 文件方式，从而确保：

- 与现有 TLS 行为完全向后兼容
- 证书能够自动重新加载
- 更新证书后无需重启监听器或连接器

#### 托管证书包

托管证书包表示一组逻辑上的 TLS 相关文件，包括：

- 服务器证书
- 私钥
- 可选的 CA 证书

每个证书包由一个名称以及一个可选的命名空间进行标识，并且可以被多个监听器或连接器引用。

托管证书是一种可复用资源。更新某个托管证书包后，所有引用该证书包的监听器或连接器都会自动生效。

#### 证书格式与文件结构

EMQX 中的托管证书继续使用 PEM 编码文件，这与 EMQX 现有的 TLS 证书部署方式保持一致。

使用 PEM 文件具有以下优势：

- **透明性**：证书文件可以使用 `openssl` 等标准工具轻松查看和验证。
- **兼容性**：PEM 格式被 Erlang/OTP 的 SSL 库原生支持，并提供：
  - 基于文件的证书缓存
  - 证书文件更新后的自动重新加载

##### 证书文件结构

每个托管证书包在磁盘上以一个目录的形式存储，该目录由证书名称和命名空间标识。

示例：

```
mqtt.example.com
tenant1/certs1
```

托管证书包可能包含以下文件：

| 文件名             | 是否必需 | 说明                                 |
| ------------------ | -------- | ------------------------------------ |
| `key.pem`          | 是       | 私钥                                 |
| `chain.pem`        | 是       | 证书链，可包含根 CA 证书。           |
| `ca.pem`           | 可选     | 用于验证对端证书的 CA 证书集合。     |
| `key-password`     | 可选     | 用于解密已加密私钥的口令             |

<!--并非所有场景都需要上述所有文件。例如，`acc-key.pem` 仅在证书通过 ACME 签发或管理时才会存在。-->

##### 私钥文件权限

从 EMQX 6.3.4 开始，上传或替换托管证书包中的 `key.pem` 或 `key-password` 文件时，EMQX 会先将文件权限设置为 `0600`，再写入内容。只有文件所有者可以读写该文件。如果无法设置权限，该文件上传失败。证书链（`chain.pem`）和 CA 证书集合（`ca.pem`）仍按原有方式处理文件权限。

对于早期版本写入的文件，以及节点加入集群时复制到该节点的文件，EMQX 不会自动修正权限。请在每个需要修正权限的节点上执行以下命令。执行时，节点必须正在运行 EMQX 6.3.4 或更高版本。

- 升级时，在每个节点完成升级后执行。
- 节点加入集群时，在该节点完成托管证书包复制后执行。

```bash
emqx eval 'emqx_managed_certs:ensure_private_file_modes().'
```

该命令会将本节点全局命名空间和各租户命名空间中需要修正的托管证书包私密文件权限设置为 `0600`。命令保留证书链和 CA 证书集合的文件权限，并跳过无法读取文件状态的路径和非普通文件。

- `ok` 表示没有权限修改失败，仍可能有文件被跳过。
- `{error, ...}` 表示至少有一项权限修改失败，返回结果会列出每个失败的文件路径及原因。

#### 使用 SNI 的多证书支持

当在同一个监听器上配置了多个托管证书包时，EMQX 会基于服务器名称指示（Server Name Indication，SNI）进行动态证书选择。

SNI 是 TLS 的一种扩展，允许客户端在 TLS 握手过程中、在安全连接完全建立之前，指定其要连接的主机名。

##### SNI 的工作方式

- 每个托管证书引用都可以选择性地指定一个 `sni` 值。
- 在 TLS 握手过程中：
  1. 客户端发送 SNI 主机名。
  2. EMQX 将该 SNI 与已配置的证书条目进行匹配。
  3. 如果找到匹配项，则使用对应的证书包。
  4. 如果未找到匹配项，则使用证书列表中的第一个证书作为默认证书。

该机制使得单个监听器可以在同一个 IP 地址和端口上，使用不同的 TLS 证书安全地为多个域名或租户提供服务。

##### 示例

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"

  ssl_options {
    managed_certs = [
      {
        bundle_name = "default-cert"
        sni = "example.com"
      },
      {
        bundle_name = "example-cert-1"
        sni = "mqtt.example.com"
      }
    ]
  }
}
```

## 创建和管理托管证书包

本节介绍了如何通过 Dashboard 和 REST API 创建和管理托管证书包。证书包创建完成后即可被选择，并可在多个监听器或连接器之间复用。

### 通过 Dashboard 创建托管证书包

你可以直接通过 Dashboard 创建托管证书包。

1. 进入**管理** -> **证书**。

2. 点击**创建**。

4. 在**创建托管证书**面板中，填写以下信息：
   - **名称**（必填）：托管证书包的唯一名称。
   
   - **命名空间**：用于控制托管证书包是创建在全局命名空间还是某个租户命名空间中。
     
     默认情况下，该开关处于关闭状态，表示证书包将创建在全局（`global`）命名空间中。开启后，您可以选择一个租户命名空间，并在该命名空间下创建证书包。
     
      - 全局管理员可以在 `global` 命名空间或任意租户（非全局）命名空间中创建证书包。
      - 命名空间级用户只能在其所属的命名空间中创建证书包。
     
   - **TLS Cert**（必填）：PEM 格式的服务器证书，可直接粘贴或上传文件。如客户端有要求，应包含完整证书链。
   
   - **TLS Key**（必填）：与服务器证书对应的私钥（PEM 格式）。
   
   - **私钥密码**：可选。如果私钥被加密，需要填写对应密码。
   
   - **CA Cert**：可选。PEM 格式的 CA 证书，通常在双向 TLS 认证或被需要 CA 证书的连接器复用时使用。
   
5. 点击**创建**保存托管证书包。

### 通过 Dashboard 管理托管证书包

创建证书包后，它会显示在 Dashboard 的证书列表中，您可以在此集中查看和管理所有托管证书包。

- 使用页面顶部的命名空间下拉框，在全局（global）命名空间与指定的租户（非全局）命名空间之间切换，证书列表会根据所选命名空间自动更新。
- 每个证书包都会显示其**名称**以及可用的**操作**。

在该页面中，您可以：

- 查看当前命名空间下的证书包；
- 编辑证书包，以更新证书内容、私钥或 CA 证书；
- 删除不再需要的证书包。

#### 删除证书包

从 EMQX 6.1.4 开始，如果仍有配置引用证书包，则无法删除该证书包。

1. 点击**删除**。Dashboard 将打开**确认删除?**对话框。
2. 点击**取消**关闭对话框，证书包不会被删除；或点击**确定**继续。
3. 点击**确定**后，将出现以下结果之一：
   - 如果没有依赖项，证书包将被删除。
   - 如果存在一个或多个依赖配置，EMQX 将拒绝删除。**证书包正在使用中**对话框会列出引用该证书包的配置。点击**前往页面**，更新或删除这些配置后再重新删除证书包；或点击**取消**关闭对话框，证书包不会被删除。

托管证书包存储在磁盘上，并由 EMQX 自动重新加载。更新托管证书无需重启 EMQX。

![certificate_bundle_list](./assets/certificate_bundle_list.png)

### 通过 REST API 管理托管证书包

除了 Dashboard，EMQX 还提供 REST API 用于管理托管证书包。通过 API 创建的托管证书包与通过 Dashboard 创建的证书包完全一致，并可通过相同方式被监听器和连接器引用。

#### 上传证书文件

要创建或更新托管证书包，请向对应命名空间的端点发送 POST 请求。

- 全局命名空间：`POST /api/v5/certs/global/name/:name`
- 指定的托管命名空间：`POST /api/v5/certs/ns/:namespace/name/:name`

请求体支持 JSON 和 `multipart/form-data`，须包含下表中的一个或多个字段。

| 请求字段 | 内容 |
| --- | --- |
| `chain` | 由一个或多个 PEM 格式的 X.509 证书组成的证书链，可包含根 CA 证书。 |
| `ca` | 用于验证对端证书的 CA 证书集合，包含一个或多个 PEM 格式的 X.509 CA 证书。 |
| `key` | PEM 格式的私钥文件，文件中只能包含一个私钥。 |
| `key_password` | 私钥口令，无需 PEM 编码。 |

如果证书包不用于 ACME 插件，请省略 `acc_key` 字段。

从 EMQX 6.3.4 开始，上传加密私钥时，如果同一请求中提供了非空的 `key_password`，EMQX 会尝试用该口令解密私钥。未提供口令或口令为空字符串时，EMQX 会跳过解密。你也可以先上传加密私钥，再单独上传口令，接口在接收单独上传的口令时不会验证它能否解密已保存的私钥。

上传前，请确认私钥与证书链中的叶证书匹配。上传接口不会检查两者是否匹配，私钥与叶证书不匹配可能导致 TLS 握手失败。

可以使用 OpenSSL 比较两个公钥的 SHA-256 哈希值。示例中的 `cert.pem` 是叶证书文件，`key.pem` 是私钥文件。两条命令都应成功执行，且输出的哈希值应一致。

```bash
openssl x509 -in cert.pem -noout -pubkey | openssl sha256
openssl pkey -in key.pem -pubout | openssl sha256
```

以下示例将证书链及其对应的未加密私钥上传到全局命名空间。请在包含 `chain.pem` 和 `key.pem` 的目录下运行命令。将 `EMQX_API_KEY` 和 `EMQX_API_SECRET` 设置为有权管理该证书包的 API 密钥凭据，并按需替换主机和端口。

```bash
curl --request POST --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  --form 'chain=@chain.pem' \
  --form 'key=@key.pem' \
  'http://localhost:18083/api/v5/certs/global/name/my-bundle'
```

上传成功时，接口返回 HTTP `204 No Content`。

从 EMQX 6.3.4 开始，EMQX 会先校验请求中的证书和私钥文件，通过校验后才写入文件。对于 `chain` 和 `ca`，其中的每个 PEM 条目都必须能解码为 X.509 证书。只要有一个文件未通过校验，接口就会返回 HTTP `400 Bad Request`，证书包保持不变。错误消息会指出文件类型和失败原因，且不会包含上传的内容。

#### 列出托管证书包

- 列出指定命名空间下的证书包：

  ```
  GET /certs/ns/:namespace/list
  ```

- 列出全局命名空间下的证书包：

  ```
  GET /certs/global/list
  ```

#### 删除托管证书包

从 EMQX 6.1.4 开始，如果所有命名空间中有任意配置引用托管证书包，EMQX 将拒绝删除整个证书包或包内的单个文件。请求将返回 `400 BAD_REQUEST` 错误。

从指定命名空间删除：

```text
DELETE /certs/ns/:namespace/name/:name
```

从全局命名空间删除：

```text
DELETE /certs/global/name/:name
```

如需删除证书包中的单个文件，请使用相同的端点，并通过 `kind` 查询参数指定文件。依赖检查同时适用于整个证书包和包内的单个文件。

`force_delete` 查询参数已从 API schema 中移除，无法再绕过依赖检查。如果现有客户端仍发送 `force_delete=true`，EMQX 将忽略该参数，并按普通删除请求处理。

当删除请求被拒绝时，`400` 响应体中会包含 `referencing_configs` 字段，按命名空间列出引用该证书包的配置路径。示例：

```json
{
  "code": "BAD_REQUEST",
  "message": "Cannot delete file or bundle while configurations are depending on it",
  "referencing_configs": {
    "global": [
      ["connectors", "http", "my-connector"]
    ]
  }
}
```

重新发起删除请求前，请更新或删除 `referencing_configs` 中列出的所有配置，使这些配置不再引用该证书包。

<!--## 使用 ACME 自动签发托管证书

EMQX 支持通过 ACME 协议（例如 Let’s Encrypt）自动签发和续期服务器端 TLS 证书。该功能是可选的，适用于客户端通过 TLS 直接连接到 EMQX、并且使用公网可访问域名的部署场景。当 TLS 由负载均衡器终止，或仅使用私有/内部主机名时，则不适合使用该功能。

ACME 需要由 EMQX 管理员通过配置文件进行启用和配置，无法通过 Dashboard 启用，也不对命名空间级用户开放。

在 EMQX 中，ACME 仅适用于服务器证书，包括用于 MQTTS、HTTPS/Dashboard 和 WSS 监听器的证书，不适用于客户端证书。

### ACME 与托管证书的集成方式

当启用 ACME 后：

1. EMQX 作为 ACME 客户端，向配置的 ACME CA 请求证书。
2. 证书会在过期前自动续期。
3. 生成的文件会写入托管证书目录中，证书包包含：
   - `key.pem`
   - `chain.pem`
   - `acc-key.pem`（如适用）
4. EMQX 会自动创建对应的托管证书包。

通过 ACME 签发的证书在行为上与手动上传的托管证书完全一致。用户在配置监听器时只需选择或引用生成的托管证书包，无需手动上传证书。

### 通过配置文件启用 ACME

该操作需要：

- 访问 EMQX 主机
- 具备修改 EMQX 配置文件的权限
- 对部署环境拥有管理员级控制权限

示例配置：

```hocon
## ACME CA 目录 URL（例如 Let’s Encrypt）
acme.directory_url = "https://acme-v02.api.letsencrypt.org/directory"

## 用于 ACME 账户注册的联系邮箱
acme.contact_email = "admin@example.com"

## 证书中包含的域名
## 域名所有权通过 HTTP-01 校验方式进行验证
acme.domains = ["mqtt1.example.com", "mqtt2.example.com"]

## 用于存储已签发证书的目录
## 该目录与托管证书机制集成
acme.cert_dir = "${EMQX_MANAGED_CERTS_DIR}"
```

-->

## 更新 SSL/TLS 证书

为确保连接的安全性，SSL/TLS 证书必须在过期之前进行更新。在 EMQX 中，证书的更新方式取决于所使用的证书管理方式。

### 更新基于路径的证书

基于路径的证书是在配置中通过文件路径直接引用的证书（例如 `certfile`、`keyfile` 和 `cacertfile`）。

更新基于路径的证书时，请按以下步骤操作：

1. 使用新的证书文件、私钥文件或 CA 证书文件，替换 `./etc` 或 `/etc/emqx/etc` 目录中现有的证书文件。
2. 确保配置中引用的证书文件路径保持不变。

EMQX 会自动重新加载更新后的证书文件：

- EMQX 会定期检查并重新加载证书文件。
- 默认情况下，证书每 120 秒重新加载一次。
- 在大多数情况下，无需重启监听器。

### 更新托管证书

托管证书通过更新证书包的方式进行更新。

要更新托管证书，可以通过 Dashboard 或托管证书 API，向已有的托管证书包中上传新的证书、私钥或 CA 证书。

证书包更新完成后：

- 所有引用该托管证书的监听器和启用 TLS 的组件都会自动使用更新后的证书。
- 无需重启监听器或 EMQX。

托管证书被设计为可复用资源。更新某个证书包会影响所有引用该证书包的资源。

<!--### 使用 ACME 自动续期（仅适用于托管证书）

对于通过 ACME 签发的托管证书：

- EMQX 会在证书过期前自动完成续期。
- 续期后的证书文件会写入托管证书目录。
- 相应的托管证书包会自动更新。

在启用并配置 ACME 后：

- 无需手动上传证书。
- 监听器继续引用同一个托管证书包。
- 证书轮换过程不会中断服务连接。-->

## 出站 TLS 的受信任 CA 证书 <Badge text="6.3.3" />

`node.trusted_certs` 配置项用于指定受支持的出站 TLS 客户端默认使用的 CA 证书包。默认值 `system_default` 使用操作系统 CA 证书包。也可以配置 PEM 格式的自定义 CA 证书包。

### 默认 CA 证书包的使用方式

当出站客户端使用 `verify_peer` 校验服务器且未显式配置 `cacertfile` 或 `cacerts` 时，EMQX 会自动使用默认 CA 证书包。显式配置的 CA 证书优先级更高，包括托管证书包中提供的 CA 证书。使用 `verify_none` 的连接不会自动使用默认 CA 证书包。

出站 TLS 客户端也可以将 `cacertfile` 设置为 `system_default`，以使用 `node.trusted_certs` 选择的 CA 证书包。监听器不支持将 `cacertfile` 设置为 `system_default`。

### 支持的客户端

| 使用方式 | 客户端 |
| --- | --- |
| 启用 `verify_peer` 且未配置 `cacertfile` 或 `cacerts` 时，自动使用 `node.trusted_certs` | AI Completion、ClickHouse、OpenTSDB、TDengine、Tablestore、HTTP 认证与授权以及 S3 等功能使用的内置 HTTP 客户端；HTTP 连接器；其他使用 EMQX 通用 TLS 配置的客户端 |
| 仅在显式配置 `cacertfile = system_default` 时使用 `node.trusted_certs` | GreptimeDB 和 Datalayers Arrow Flight 连接器 |
| 不支持 `node.trusted_certs` | DynamoDB 和 Kinesis |

### `system_default` 的解析方式

每个 EMQX 节点启动时，会从 Erlang/OTP 检查的路径中选择第一个可读的 CA 证书包文件。例如，在 Debian 和 Ubuntu 中检查 `/etc/ssl/certs/ca-certificates.crt`，在 RHEL 中检查 `/etc/pki/tls/certs/ca-bundle.crt`。如果未找到 CA 证书包文件，EMQX 将记录 `system_ca_bundle_file_not_found` 警告。能够直接从操作系统加载 CA 证书的客户端会回退到自身的 CA 加载机制。其他出站 TLS 连接可能因没有可用的 CA 证书包文件而失败。

对于 Docker 部署，官方镜像提供系统 CA 证书包的方式参见[受信任 CA 证书包](../../get-started/deploy/install-docker.md#受信任-ca-证书包)。

### 配置自定义 CA 证书包

如需使用自定义 CA 证书包，请在启动 EMQX 前，在 `etc/emqx.conf` 中设置 `node.trusted_certs`：

```hocon
node.trusted_certs = "file:///absolute/path/to/ca-bundle.pem"
```

必须使用绝对路径，且运行 EMQX 的用户必须能够读取该文件。在集群中，该文件必须位于每个节点上的相同路径。EMQX 不会在节点之间复制该文件。CA 证书包内容发生变化后，EMQX 会重新加载该文件，因此替换相同路径下的文件无需重启 EMQX。

## 下一步

一旦您获得了 SSL/TLS 证书，您便可以启用客户端的 SSL/TLS 连接。

- [启用 SSL/TLS 连接](../../develop/tls/enable.md)
