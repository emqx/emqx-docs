# 从文件加载 Secret

EMQX 的许多配置项保存敏感信息，包括 SSL 监听器密钥口令、连接器密码、OIDC 客户端密钥、S3 访问密钥和 API Key。在全局配置中，可以在 secret 类型字段中使用 `file://` 引用，避免将这些值直接写入 `emqx.conf` 或 API 请求。EMQX 会在启动和每次配置重载时从指定文件读取实际值。从 EMQX 6.0.5 开始，命名空间配置中的 secret 字段必须直接填写实际值。

## 语法

对于支持文件引用的 secret 类型字段，使用以下格式：

```text
file://<文件路径>
```

路径可以是绝对路径，也可以是相对于 EMQX 工作目录的相对路径。文件内容将被作为 secret 值整体使用，但会做一项转换：

- 末尾空白字符被去除。末尾的换行、回车、空格、制表符会被去掉。开头及中间内容会原样保留。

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
- 通过 Dashboard 或 REST API 为支持该用法的字段设置文件引用时，EMQX 将文件引用随配置更新分发到所有节点。每个节点从本地文件副本读取 secret 值。

常见做法是借助部署工具（Kubernetes Secrets、Ansible、配置管理工具等）在 EMQX 启动前以相同路径将 secret 文件分发到每个节点。

## 适用范围

全局配置中的 secret 类型字段支持 `file://`。典型示例：

- **SSL/TLS 监听器**：`listeners.<type>.<name>.ssl_options.password`（密钥口令）。详见 [启用 SSL/TLS](../network/emqx-mqtt-tls.md)。
- **桥接和连接器**：密码、API Key、Secret Access Key、JWT Token，以及 `service_account_json` 等服务账户 JSON 凭证。
- **集群连接（Cluster Linking）**：`cluster.links[].password`。
- **Dashboard SSO（OIDC）**：`dashboard.sso.oidc.secret`。
- **许可证**：`license.key`（许可证字符串本身）。详见 [License 配置](./license.md)。
- **AI 补全**：`ai.completion_profile.api_key`。

Dashboard 的字段提示可能会标明该字段支持 `file://`。使用文件引用前，请确认是否适用以下命名空间限制。

### 命名空间配置 <Badge type="tip" text="6.0.5+" />

EMQX 会拒绝命名空间配置中 secret 类型字段的 `file://` 引用，包括连接器、动作和 Source 中的此类字段。如果命名空间用户通过 REST API 创建、更新或测试配置时提交了此类引用，EMQX 会返回 `400 BAD_REQUEST` 并指出对应字段。

EMQX 会校验本次更新涉及的整个配置段。例如，一个连接器的 secret 字段使用了文件引用，就可能导致同一命名空间内另一个连接器更新失败。

- **升级到 6.0.5 前**，将命名空间 secret 字段中的每个文件引用替换为去除末尾空白字符后的文件内容。
- **升级后**，已有的连接器、动作和 Source 可以继续使用原有的文件引用。EMQX 会在更新配置时检查这些引用。
  - 如果一个配置段中剩余的引用都在同一个资源中，请编辑该资源，在一次更新中将所有引用替换为实际的 secret 值。
  - 如果引用分布在同一配置段（如 `connectors`、`actions` 或 `sources`）的多个资源中，逐个更新会失败，因为配置段中仍有其他引用。准备一个包含这些资源配置的 HOCON 文件，在文件中直接填写 secret 值，然后执行 `emqx ctl conf load --namespace <namespace> --merge <file>` 加载该文件。也可以导入一份已替换该配置段中所有剩余引用的备份。更新成功后，再重试原操作。
- **导入备份前**，替换备份中 secret 字段的文件引用，并检查目标命名空间中是否有合并后仍会保留的引用。

  如果合并后的配置段仍包含 `file://` secret，EMQX 会拒绝应用该配置段，即使执行导入的是全局管理员。导入 API 会返回 `400 BAD_REQUEST`。其他配置段仍可能生效。

## 日志与脱敏

EMQX 会在日志和 HTTP API 响应中对 secret 值进行脱敏。若 secret 通过 `file://...` URL 配置，EMQX 在日志中记录的是路径本身（不会记录文件内容），便于运维人员排查节点实际读取的是哪个文件。从文件中提取出的真正 secret 值不会出现在任何日志中。

## 不适用情况

如果配置字段类型是普通 `string`（而非 secret 类型），即便加上 `file://` 前缀，也会被作为字面字符串处理，而非文件引用。使用前请确认字段的 schema 类型是否支持 `file://`。
