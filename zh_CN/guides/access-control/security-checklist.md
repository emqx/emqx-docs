# 安全检查清单

本清单可帮助您在正式投入生产环境之前，对整体安全配置进行系统检查。内容按安全层次组织，便于从操作系统层逐层检查至 Dashboard。建议在首次上线前、拓扑发生重大变更后，以及定期安全巡检时使用。

## 阶段 1：基础设施与操作系统

- 根据预期连接规模，提升操作系统文件描述符上限以及服务级别的 `LimitNOFILE` 配置，避免节点在正常流量或恶意连接压力下提前耗尽资源。
- 针对长连接 MQTT 流量加固 TCP 栈和防火墙策略，包括 SYN Flood 防护、连接跟踪容量以及仅在受信任接口上暴露监听器。
- 仅暴露客户端实际需要的监听器。在不可信网络上，优先使用 `8883`、`8084` 等加密监听器，并将 `1883` 等明文监听器限制在内网或过渡性场景中使用。详见[监听器配置](../configuration/listener.md)和[开启 SSL/TLS 连接](../../develop/tls/enable.md)。
- 使用安全组或防火墙规则限制节点间通信端口。关于集群内部使用的端口映射规则，详见[集群安全](../cluster/security.md)。
- 如果节点存在多个网卡接口，应将 Erlang 分布式通信仅绑定到私网接口。
- 如果 EMQX 部署在负载均衡器或 TCP 代理之后，仅应在确实需要获取真实客户端 IP 或客户端证书信息的监听器上启用 [Proxy Protocol](../cluster/lb.md)。
- 如果某个监听器启用了 Proxy Protocol，则该监听地址和端口只应暴露给指定的代理或负载均衡器，不能再直接对公网客户端开放。可在 EMQX 中通过 `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` 进行限制，并结合网络层控制（防火墙、私有网络或 Unix socket）。否则，能直接访问该端口的客户端可以伪造任意对端证书字段的 PROXY v2 帧，从而冒充任意身份。
- 从 EMQX 6.3.0 开始，应将 `proxy_address_header` 和 `proxy_port_header` 保持为默认的空值。仅当 WebSocket 监听器（`ws` 或 `wss`）需要从会覆盖转发请求头的受信任代理获取客户端地址或端口时，才配置这些选项。
- 请在对应路径下配置这些选项：
  - MQTT 监听器：`listeners.{type}.{name}.websocket`。
  - OCPP 和 NATS 网关监听器：`gateway.<gateway-name>.listeners.{type}.{name}.websocket`。
- 如果客户端可以直接访问监听器，就能提供任意已配置的请求头。仅当代理会覆盖客户端提供的值时，才能信任这些请求头；仅追加内容无法防止伪造。如果请求头不存在或值无效，EMQX 使用对应的 TCP 对端地址或端口。详见[WebSocket 监听器的转发客户端地址](../configuration/listener.md#websocket-监听器的转发客户端地址)。

## 阶段 2：Erlang 与集群

- 在所有集群节点上替换默认 Erlang Cookie，并确保所有节点使用相同的高熵机密值。详见[集群安全](../cluster/security.md)。
- 对 `emqx.conf`、ACL 文件、证书、私钥以及其他敏感配置文件设置严格的文件权限，并使用安全的密钥管理流程进行分发和轮换。
- 对于全局配置中的 secret 类型字段，尽可能使用 `file://` 引用。例如，将 SSL 密钥口令或连接器密码设为 `file:///path/to/secret`，EMQX 会在组件使用该 secret 时从文件读取实际值。这样可以避免明文机密出现在配置文件、API 请求体、配置备份和版本控制中。从 EMQX 6.3.4 开始，命名空间配置中的 secret 字段必须直接填写实际值。请妥善保护包含这些值的配置导出文件。详见[从文件加载 Secret](../configuration/secret-from-file.md)。
- 保持集群端口仅在内网开放；当节点间流量经过低信任网络或公有云边界时，应为节点间通信启用 TLS。详见[集群安全](../cluster/security.md)。
- 在新增节点、迁移网络或调整部署拓扑后，应重新检查防火墙规则、证书配置以及集群成员控制策略。

## 阶段 3：传输层安全

- 当流量经过不可信网络时，应为生产环境中的 MQTT 监听器启用 TLS。详见[网络与 TLS](../network/overview.md)。
- 根据组织的安全基线禁用过时的 TLS 协议版本和弱密码套件，并在发布前于测试环境验证监听器的最终配置。
- 使用受信任 CA 或内部 PKI 签发的证书，并在证书到期前完成轮换。
- 当设备身份需要通过客户端证书建立信任时，应启用双向 TLS。在该模式下，需要同时校验证书链以及客户端在 TLS 握手期间是否实际提供证书。详见[X.509 证书认证](./authn/x509.md)。
- 若将对端证书字段映射为 MQTT 用户名或客户端 ID（`peer_cert_as_username` / `peer_cert_as_clientid`），监听器**必须**强制启用 mTLS（`verify = verify_peer`、`fail_if_no_peer_cert = true`），并使用您自己掌控的 CA 证书集合。否则，客户端可以出示一张 CN/DN 任意填写的自签名证书，从而冒充任意身份。针对空用户名场景，可在监听器上同时设置 `listeners.{type}.{name}.enable_authn = quick_deny_anonymous` 作为补充防护。详见[证书信息映射](./authn/x509.md#证书信息映射)。
- 如果您的环境要求校验证书吊销状态，可评估启用 [CRL 检查](../../develop/tls/crl.md)或 [OCSP Stapling](../../develop/tls/ocsp.md)。
- 当 EMQX 连接外部资源（例如 HTTP 认证服务、数据库或其他集成组件）时，也应启用 TLS。

## 阶段 4：客户端访问控制与资源保护

- 在将公共监听器暴露到生产环境之前，至少配置一种认证方式。默认情况下，如果未启用认证，EMQX 将允许所有客户端连接。详见[认证](./authn/authn.md)。
- 优先使用每设备或每应用独立凭据，避免多个客户端共享用户名、密码或证书。
- 会话、授权和租户隔离应仅依赖可信来源或经认证器验证的身份字段值。如果认证器未检查某个客户端提供的字段，请单独验证该字段，或改用可信来源提供的值。详见[将客户端身份与凭据绑定](./authn/authn.md#将客户端身份与凭据绑定)。
- 在认证机制支持时，将 MQTT 客户端 ID 与认证身份绑定。例如，校验 JWT 的 `clientid` 声明、使用 [`peer_cert_as_clientid`](./authn/x509.md#证书信息映射) 映射证书字段、让 HTTP 认证器拒绝不匹配的请求，或将认证器与 [Client-Info](./authn/cinfo.md) 规则配合使用。缺少此类绑定时：
  - 泄露的凭据可能使攻击者使用随机客户端 ID 和较长的[会话过期间隔](../../get-started/messaging/mqtt-concepts.md)不受限制地创建会话，导致空闲持久会话持续累积，直至耗尽 Broker 内存。
  - 持有任意有效凭据的攻击者如果知道受害者的客户端 ID，就可以接管受害者的会话。MQTT 仅使用客户端 ID 标识和恢复会话。当攻击者使用相同的客户端 ID 连接时，EMQX 会断开受害者客户端的连接。对于 MQTT 5.0 客户端，EMQX 会发送原因码为 `0x8E`（`Session taken over`）的 `DISCONNECT` 报文。
  - 当 `Clean Start = 0` 时，攻击者会恢复受害者的会话并继承其已有订阅。EMQX 在创建订阅时执行授权检查，不会根据恢复会话的新身份重新检查继承的订阅。因此，攻击者可能收到其自身授权规则本应拒绝的消息。

  将客户端 ID 与认证身份绑定后，认证机制会在连接阶段拒绝身份不匹配的连接，从而阻止此类会话接管。该订阅继承风险不影响发布操作，因为 EMQX 会根据当前身份对每次发布执行授权检查。
- 当认证器不检查用户名时，请以同样的方式绑定用户名，例如添加针对 `${username}` 的 JWT 声明校验，或在强制启用双向 TLS 的监听器上使用 [`peer_cert_as_username`](./authn/x509.md#证书信息映射)。否则，EMQX 可能会使用客户端自行选择的用户名来匹配基于用户名的授权规则。
- 对于来自不可信网络的客户端，请保持 MQTT 严格模式（`mqtt.strict_mode = true`）启用。从 EMQX 6.3.0 开始，严格模式默认启用。在严格模式下，EMQX 要求客户端 ID、用户名、主题名和密码均采用有效的 UTF-8 编码，且不得包含禁止的控制字符，例如空字符（NUL）、回车符和换行符。关闭严格模式后，EMQX 会跳过这项校验，带来以下安全风险：
  - 客户端 ID 或用户名中的回车符和换行符可被用于在多行文本日志中插入伪造的记录。终端转义序列还可能篡改日志和命令行输出在终端中的显示内容。
  - 踢出单个客户端的 API（`DELETE /api/v5/clients/{clientid}`）会在参数校验时拒绝包含空字符或无效 UTF-8 编码的客户端 ID，即使 URL 路径中的客户端 ID 经过百分号编码也无法通过校验。
  - 如果客户端 ID 包含空字符或无效 UTF-8 编码，则无法通过批量踢出客户端的 API（`POST /api/v5/clients/kickout/bulk`）按其原始值踢出客户端，也无法通过 `POST /api/v5/banned`（`as` 设置为 `clientid`）按该 ID 创建精确封禁规则。包含空字符的客户端 ID 即使在 JSON 中以 `\u0000` 表示，也无法通过参数校验。在 EMQX 6.3.0 至 6.3.2 中，JSON 字符串中的无效 UTF-8 字节序列会在解码时被替换。从 EMQX 6.3.3 开始，包含无效 UTF-8 编码的请求会被拒绝。
  - 包含空字符的客户端 ID 无法作为命令行参数传递给 `emqx ctl clients kick`。

  MQTT 协议规范允许密码字段包含任意字节。如果部分客户端必须使用包含无效 UTF-8 编码或禁止的控制字符的二进制密码，请仅为这些客户端关闭严格模式。配置专用监听器和独立的 [Zone](../configuration/configuration.md#zone-覆盖)，并设置 `zones.<zone_name>.mqtt.strict_mode = false`。配置示例参见 [MQTT 报文严格校验](../configuration/mqtt.md#mqtt-报文严格校验)。将其客户端 ID 与认证身份绑定，并限制客户端 ID 和用户名允许使用的字符。

  例如，在基于密码的认证器之前配置 [Client-Info](./authn/cinfo.md#校验客户端-id-和用户名格式) 认证器，使用 `regex_match(clientid, '^[A-Za-z0-9_-]+\z')` 和 `regex_match(username, '^[A-Za-z0-9_-]+\z')` 校验两者的格式。如果任一字段不符合格式要求，认证器应拒绝连接。
- 对网关客户端应用同样的绑定。网关可以根据协议字段确定客户端 ID，例如 LwM2M 的 Endpoint Name、OCPP 的充电桩标识或 GB/T 32960 的车辆识别代码（VIN）。当协议报文不携带密码等秘密凭据时，请仅允许可信网络访问网关监听器。详见[绑定网关客户端身份](./authn/authn.md#绑定网关客户端身份)。
- 如果授权规则或多租户使用客户端属性，仅在来源字段已验证时使用提取的属性。也可以使用由可信的 JWT 签发方或 HTTP 认证服务根据已验证的身份设置或校验的属性。EMQX 在认证前从客户端提供的字段中提取 `mqtt.client_attrs_init` 中配置的属性。详见[使用可信的客户端属性](./authn/authn.md#使用可信的客户端属性)。
- 根据实际信任模型选择认证机制，例如 X.509、JWT、SCRAM，或基于安全后端数据库的密码认证。
- 使用密码认证时，应存储加盐哈希后的密码，而不是明文密码，并优先采用 `bcrypt`、`pbkdf2` 等强哈希算法。
- 为 EMQX 使用的数据库账户授予只读权限，使其仅能读取认证与授权所需的数据。EMQX 只需要读取这些数据：请将 SQL 后端配置为以预处理语句执行 `SELECT` 查询；MongoDB 后端执行 `find` 查询；Redis 认证与授权的 `cmd` 分别仅接受 `HGET` 和 `HMGET`，以及 `HMGET` 和 `HGETALL`。如果该账户拥有写入或管理权限，获得其凭据的攻击者或错误的自定义查询可能会修改认证数据或授权规则。请使用单独的管理账户创建表并维护记录。详见[认证](./authn/authn.md)与[授权](./authz/authz.md)。
- 尽可能最小化主题权限范围，并谨慎审查通配符规则。详见[授权](./authz/authz.md)。
- 当授权主题模板中包含 `${clientid}`、`${username}` 或 `${client_attrs.X}` 占位符时，除非占位符替换值必须包含相应字符，否则应将 `authorization.topic_template_allow.plus`、`authorization.topic_template_allow.hash` 和 `authorization.topic_template_allow.slash` 保持为 `false`。从 EMQX 6.3.0 开始，这些默认值可防止包含 MQTT 主题通配符（`+`、`#`）或主题层级分隔符（`/`）的客户端相关值扩大规则匹配的主题过滤器范围。例如，将客户端 ID `+` 或 `tenantA/+` 替换到 `clients/${clientid}/data` 中，可能使客户端访问其分配主题子树之外的主题。
- 作为补充防护，在授权主题模板中使用客户端身份值之前，还应校验这些值的格式。可以使用 [Client-Info](./authn/cinfo.md) 规则或 JWT 声明的正则校验来限制格式，也可以配置 HTTP 认证器拒绝不合规的值。有关内置校验和安全配置方案行为，参见[主题占位符](./authz/authz.md#主题占位符)。
- 校验监听器挂载点中来自客户端的占位符值。参见[校验挂载点占位符的值](../configuration/listener.md#挂载点-mountpoint)。如果使用 `${client_attrs.tns}` 作为挂载点来隔离租户，还应设置 `multi_tenancy.allow_only_managed_namespaces = true`，仅接受所属命名空间已由管理员创建的客户端。参见[创建命名空间](../multi-tenancy/create-namespace.md)。
- 检查每个[重新发布动作](../../develop/data-integration/rule-get-started.md#add-republish-action)的**主题**模板。EMQX 不会对重新发布的消息执行授权检查。请使用固定的目标主题，或使用固定前缀并限制变量可生成的后缀。不要直接用客户端可控的值（如消息载荷或客户端 ID）决定目标主题。
- 除非取值已由认证或授权控制，否则不要在出站 HTTP 请求的 URL 路径中使用占位符，其他取值应放在请求体中发送。此要求适用于 HTTP [认证器](./authn/http.md)、HTTP [授权器](./authz/http.md)以及 [HTTP 动作](../../develop/data-integration/data-bridge-webhook.md#使用规则结果构造请求)。路径中的取值可能改变 HTTP 服务器或反向代理所选择的资源。
  - HTTP 认证器：HTTP 认证器先发送请求，再根据响应作出认证决定。客户端提供的值（例如客户端 ID、用户名和密码）以及从未经验证的字段提取的客户端属性均应视为不可信，除非其他机制已验证这些值的来源。
  - HTTP 授权器：`${topic}` 来自客户端，且尚未经过授权。只有当认证器将 `${clientid}` 和 `${username}` 绑定到已认证的身份时，这两个取值才受控。参见上文关于绑定客户端 ID 和用户名的两条建议。
  - HTTP 动作：主题、消息内容和用户属性等消息数据来自发布消息的客户端。此要求同样适用于 URL 的查询字符串。仅当授权将源主题限制为可信的发布者，或规则先对取值进行校验（例如使用匹配严格格式的 `WHERE` 条件）时，才可使用此类占位符。
- 在设计发往外部服务的请求时，包括 HTTP [认证](./authn/http.md)、HTTP [授权](./authz/http.md)，以及数据集成的连接器、桥接与动作，应通过 EMQX 能识别的敏感字段或请求头传递密码、令牌、密钥等敏感信息。这样，当这些数据经过 EMQX 的脱敏处理时，其中的敏感值会在相关日志、追踪和配置 API 响应中显示为 `******`，而不是明文。脱敏是依据字段名或请求头名进行的：对于放在 HTTP 请求头中的凭据，应使用标准的 `Authorization`（或 `Proxy-Authorization`）请求头，EMQX 会始终对其脱敏；对于放在其他配置字段中的密钥，应将字段命名为已识别的敏感键名，例如 `password`、`token`、`secret`、`secret_key` 或 `jwt`。非标准的自定义请求头（例如 `x-custom-secret`）或不符合约定的字段名不会被识别，其值可能在 `debug` 级别日志和错误信息中以明文出现。
- 在生产环境依赖授权能力之前，应移除或调整过于宽松的默认规则。
- 对于基于文件的 ACL，可在适用场景下采用默认拒绝策略，例如以 `{deny, all}` 作为结尾规则，并设置 `authorization.no_match = deny`。详见[使用 ACL 文件](./authz/file.md)。
- 对于暴露在不受信任网络或公共网络中的 Broker，可考虑设置 `authorization.deny_action = disconnect`（默认值为 `ignore`）。如果客户端尝试发布或订阅未授权主题，EMQX 会断开该客户端连接，而不是保持连接打开。配合[连接抖动检测](./flapping-detect.md)使用时，反复重连并触发授权拒绝的客户端会被自动封禁。`deny_action` 是全局配置，因此同样会断开尝试了被拒绝操作的合法客户端。建议在客户端正常只发布和订阅已授权主题的场景下使用。应调整连接抖动检测阈值，避免正常重连风暴导致客户端被封禁。详见[授权](./authz/authz.md)。
- 检查授权缓存配置以及 Authorizer 的执行顺序，确保策略变更能够按预期生效。
- 限制 MQTT 资源使用范围，降低异常客户端或恶意客户端的影响面，例如检查报文大小、主题层级、订阅数量、Inflight 窗口和排队消息等限制。详见[MQTT 配置](../configuration/mqtt.md)。
- 在需要时，对监听器启用速率限制，控制连接突发和消息突发。详见[速率限制器配置](../configuration/limiter.md)。
- 在需要时，使用[黑名单](./blacklist.md)和[连接抖动检测](./flapping-detect.md)抑制异常或不稳定客户端。
- 如果启用了[消息队列](../../develop/message-queue/message-queue-concept.md)或[MQTT 消息流](../../develop/mqtt-stream/mqtt-stream-concept.md)，请分别为 `$queue/` 和 `$stream/` 命名空间配置授权规则，并覆盖已弃用的 `$q/` 和 `$s/` 前缀。EMQX 针对包含前缀的完整订阅主题过滤器执行授权，不会单独检查 `$queue/<name>/` 或 `$stream/<name>/` 后面的 `<topic_filter>` 部分。针对 `#` 或 `+/#` 的规则不会匹配以 `$` 开头的过滤器。启用自动创建时，还需限制这部分 `<topic_filter>`，因为它决定新队列或消息流接收并存储哪些主题的消息。详见[消息队列安全注意事项](../../develop/message-queue/message-queue-concept.md#安全注意事项)与[MQTT 消息流安全注意事项](../../develop/mqtt-stream/mqtt-stream-concept.md#安全注意事项)。
- 如果启用了集群连接（Cluster Linking），请在接收对端连入的监听器上强制认证，将 `$LINK/` 控制命名空间限定给专用的集群连接 ClientID，并拒绝其它任何客户端访问。详见[集群连接安全加固](../../develop/cluster-linking/security.md)。

## 阶段 5：管理面与运维维护

- 在生产环境使用前修改 Dashboard 默认密码，并定期审查谁拥有管理权限。详见[系统](../dashboard/system.md)。
- 仅在受信任网络上暴露 Dashboard。管理员访问应优先使用 HTTPS，并尽可能将 Dashboard 监听器绑定到 localhost、私网地址或受保护的管理网络。详见[Dashboard 配置](../configuration/dashboard.md)。
- 在配置文件中设置 `rule_engine.ssrf`。从 EMQX 6.3.4 起，Dashboard 和 REST API 仅供查看该策略。此策略会在测试、创建或更新 HTTP 和 MQTT 连接器配置时校验目标。如果由受委派的管理员管理规则引擎资源，或需要限制运行时出站连接，请配置主机级出站访问控制。详见[集群安全中的 SSRF 防护指南](../cluster/security.md#结合规则引擎策略与防火墙规则防御-ssrf)。
- 如果开放管理 API，应使用 API Key 而不是 Dashboard 用户凭据进行调用，只授予所需的最小权限，并尽可能设置过期时间。详见[REST API](../api.md)和[系统](../dashboard/system.md#api-密钥)。
- 仅向受信任的服务授予 `POST /api/v5/publish` 和 `POST /api/v5/publish/bulk` 的调用权限。这些 API 通过管理 API 的角色和权限范围控制访问，不检查 MQTT 客户端授权规则。获准调用这些 API 的服务可以向 Broker 中的任意主题发布消息；`publish` 权限范围不限制主题名称。如果应用需要主题级权限限制，应使用受授权规则约束的 MQTT 客户端。详见[REST API](../api.md)。
- 如果您使用的是 EMQX 企业版，可为管理用户配置[单点登录（SSO）](../dashboard/sso.md)，并在身份提供方侧启用 MFA（如果可用）。
- 定期执行备份并演练恢复流程。请注意，若证书或 ACL 文件存放在 EMQX 数据目录之外，则需要单独备份。详见[备份与恢复](../backup-restore.md)。
- 在可用场景下启用审计能力，并将日志与指标统一接入可观测性平台，用于异常检测和事件响应。详见[审计日志](../dashboard/audit-log.md)、[日志配置](../configuration/logs.md)和[日志与可观测性](../observability/overview.md)。

## 变更后重新验证

- 在证书轮换、监听器变更、负载均衡器调整、集群扩容、备份策略变化，或认证与授权链发生变更后，应重新执行本清单。
- 在生产切换前验证关键失败场景是否符合预期，例如匿名客户端被拒绝、无效证书握手失败，以及越权的发布或订阅请求被正确拒绝。
