# 从文件加载 Secret

EMQX 的许多配置项保存敏感信息：SSL 监听器密钥口令、桥接/连接器的密码、OIDC 客户端密钥、S3 访问密钥、API Key 等。为了避免将这些值直接写入 `emqx.conf` 或 API 请求中，EMQX 在所有 secret 类型字段上支持 `file://` URL 前缀。组件使用该 Secret 时，EMQX 会从引用的文件读取实际值。

## 语法

任何文档中标注为 secret（或 Dashboard 提示提到 `file://` 选项）的字段都支持以下形式：

```text
file://<文件路径>
```

路径可以是绝对路径，也可以是相对于 EMQX 工作目录的相对路径。从 EMQX 6.3.4 开始，secret 类型字段中的 `file://` 引用必须满足以下要求：

- 路径必须指向普通文件。如果路径包含符号链接，EMQX 会跟随链接并检查目标文件。
- 文件必须包含有效的 UTF-8 文本。控制字符仅允许制表符、回车符和换行符。
- 文件大小不得超过 `node.secret_file_max_size`，默认值为 `1MB`（1,048,576 字节）。EMQX 在去除末尾空白字符之前检查原始文件大小。修改此配置项后，需重启节点才能生效。

EMQX 会去除文件末尾的空白字符（如换行符、回车符、空格和制表符），再将剩余内容用作 Secret 值。文件开头和中间的内容原样保留。

示例：

```hocon
# 从文件加载 SSL 监听器密钥口令
listeners.ssl.default.ssl_options.password = "file://etc/certs/key-passphrase"

# 从文件加载 MQTT 桥接器密码
bridges.mqtt.upstream.password = "file:///run/secrets/upstream-mqtt-password"
```

## 集群部署注意事项

在 EMQX 集群中，每个节点都需要能够解析文件路径：

- 该文件必须在每个 EMQX 节点上都存在。同一路径对应每个节点的本地文件；EMQX 不会自动在节点之间复制文件。
- 各节点上的文件内容应保持一致；否则同一配置项在不同节点上将得到不同的 secret 值。
- 通过 Dashboard 或 REST API 更新配置时，EMQX 会将 `file://...` 引用分发到所有节点。每个节点上的组件使用该 Secret 时，EMQX 会读取该节点的本地文件。

常见做法是借助部署工具（Kubernetes Secrets、Ansible、配置管理工具等）在 EMQX 启动前以相同路径将 secret 文件分发到每个节点。

## 适用范围

全局配置中的 secret 类型字段支持 `file://` 引用。典型示例：

- **SSL/TLS 监听器**：`listeners.<type>.<name>.ssl_options.password`（密钥口令）。详见 [启用 SSL/TLS](../network/emqx-mqtt-tls.md)。
- **桥接和连接器**：密码、API Key、Secret Access Key、JWT Token，以及 `service_account_json` 等服务账户 JSON 凭证。
- **集群连接（Cluster Linking）**：`cluster.links[].password`。
- **Dashboard SSO（OIDC）**：`dashboard.sso.oidc.secret`。
- **许可证**：`license.key`（许可证字符串本身）。详见 [License 配置](./license.md)。
- **AI 补全**：`ai.completion_profile.api_key`。

这些字段的 Dashboard 提示会注明支持 `file://` 格式。

### 命名空间配置 <Badge type="tip" text="6.3.4+" />

EMQX 会拒绝命名空间配置中 secret 类型字段的 `file://` 引用，包括连接器、动作和 Source 中的此类字段。如果命名空间用户通过 REST API 创建、更新或测试配置时提交了此类引用，EMQX 会返回 `400 BAD_REQUEST` 并指出对应字段。

EMQX 会校验本次更新涉及的整个配置段。例如，一个连接器的 secret 字段使用了文件引用，就可能导致同一命名空间内另一个连接器更新失败。

- **升级到 6.3.4 前**，将命名空间 secret 字段中的每个文件引用替换为去除末尾空白字符后的文件内容。
- **升级后**，已有的连接器、动作和 Source 可以继续使用原有的文件引用。EMQX 会在更新配置时检查这些引用。
  - 如果一个配置段中剩余的引用都在同一个资源中，请编辑该资源，在一次更新中将所有引用替换为实际的 secret 值。
  - 如果引用分布在同一配置段（如 `connectors`、`actions` 或 `sources`）的多个资源中，逐个更新会失败，因为配置段中仍有其他引用。准备一个包含这些资源配置的 HOCON 文件，在文件中直接填写 secret 值，然后执行 `emqx ctl conf load --namespace <namespace> --merge <file>` 加载该文件。也可以导入一份已替换该配置段中所有剩余引用的备份。更新成功后，再重试原操作。
- **导入备份前**，替换备份中 secret 字段的文件引用，并检查目标命名空间中是否有合并后仍会保留的引用。

  如果合并后的配置段仍包含 `file://` secret，EMQX 会拒绝应用该配置段，即使执行导入的是全局管理员。导入 API 会返回 `400 BAD_REQUEST`。其他配置段仍可能生效。

## 从文件加载节点 Cookie

从 EMQX 6.3.0 开始，`node.cookie` 及其环境变量覆盖项 `EMQX_NODE__COOKIE` 支持 `file://`。这是对普通 `string` 字段默认行为的明确例外。

为避免在 `emqx.conf` 中以明文保存节点 Cookie，可将 `node.cookie` 设置为文件 URL：

```hocon
node.cookie = "file:///run/secrets/emqx-cookie"
```

也可以设置 `EMQX_NODE__COOKIE`：

```bash
export EMQX_NODE__COOKIE='file:///run/secrets/emqx-cookie'
```

该路径可以指向普通文件或 FIFO（命名管道）。EMQX 仅在节点启动时解析一次 Cookie。配置重载不会再次读取文件或 FIFO。

使用 FIFO 时，编排系统必须在每次启动时将 Cookie 写入 FIFO，并且写入操作应先于 `emqx ctl` 等其他 `emqx` 命令。节点启动后的命令会从运行中的节点获取 Cookie，而不会再次读取 FIFO。

启动脚本会删除文件内容末尾的换行符。如果路径不存在、文件为空，或者解析出的 Cookie 包含反斜杠、单引号、双引号或空格，节点将无法启动。

EMQX 将解析出的 Cookie 直接传递给 Erlang VM，不会写入生成的 `data/configs/vm.*.args` 文件。在集群部署中，需要在每个节点上分发该文件或 FIFO，并确保所有节点读取到相同的 Cookie。更多信息，参见[设置节点 Cookie](../cluster/security.md#设置节点-cookie)。

## 日志与脱敏

EMQX 会对日志和 HTTP API 响应中的 secret 类型字段值进行脱敏。对于 `file://` 值，EMQX 仅记录文件路径，不记录文件内容。解析出的 secret 值不会写入日志。

## 排查 Secret 文件加载失败

如果文件未通过校验，EMQX 会拒绝使用该文件中的值。连接器的状态原因中可能会显示 `secret_file_rejected`。如果错误中包含文件路径和 `reason`，请先按路径找到文件，再根据 `reason` 查找下方对应的处理方法。

- `not_regular_file`：使用普通文件。如果路径包含符号链接，请检查其目标文件。
- `too_large`：检查文件大小是否超过 `node.secret_file_max_size`。末尾空白字符也计入文件大小。
- `invalid_utf8`：将文件保存为有效的 UTF-8 文本。
- `control_character`：移除制表符、回车符和换行符以外的控制字符。

如果看到 `failed_to_read_secret_file`，请检查路径是否指向现有文件，以及 EMQX 是否有权读取该文件。在集群中，请在使用该 Secret 的每个节点上检查本地文件。

## 不适用情况

除 `node.cookie` 等文档明确说明支持的字段外，普通 `string` 字段会将 `file://` 值作为字面字符串处理，而不是文件引用。使用前请根据字段的 schema 类型和文档确认是否支持 `file://`。
