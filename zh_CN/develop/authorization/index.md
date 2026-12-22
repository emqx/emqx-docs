---
description: "选择 EMQX MQTT 授权方式，并使用 MQTTX CLI 或 MQTTX Desktop 验证允许和拒绝的操作。"
---

# 控制 MQTT 发布和订阅权限

认证用于确认客户端身份。客户端连接后，EMQX 会根据授权策略检查每次发布或订阅请求，判断该客户端是否可以访问相应的主题。

## 选择授权方式

在 EMQX Dashboard 中维护少量规则时，可以使用内置数据库。如果权限数据已存放在其他系统中，或需要由应用决定权限，请选择相应的授权方式。

| 方式 | 适用场景 | 配置指南 |
| --- | --- | --- |
| 内置数据库 | 在 EMQX 中按用户或客户端管理规则，或为所有用户配置通用规则。 | [在 EMQX 中创建规则](built-in-database.md) |
| ACL 文件 | 通过文件维护数量较少且有顺序的规则。 | [使用 ACL 文件](../../guides/access-control/authz/file.md) |
| MySQL | 权限记录存放在 MySQL 中。 | [查询 MySQL 规则](../../guides/access-control/authz/mysql.md) |
| PostgreSQL | 权限记录存放在 PostgreSQL 中。 | [查询 PostgreSQL 规则](../../guides/access-control/authz/postgresql.md) |
| MongoDB | 权限记录存放在 MongoDB 文档中。 | [查询 MongoDB 规则](../../guides/access-control/authz/mongodb.md) |
| Redis | 通过 Redis 哈希维护允许列表。 | [读取 Redis 权限](../../guides/access-control/authz/redis.md) |
| LDAP | 主题权限是 LDAP 目录中的属性。 | [读取 LDAP 权限](../../guides/access-control/authz/ldap.md) |
| HTTP 服务 | 在收到请求时由应用决定是否允许。 | [调用 HTTP 授权服务](../../guides/access-control/authz/http.md) |

可以将多种方式按顺序加入授权链。一旦匹配到允许或拒绝规则，检查即结束。未匹配时，可继续调用下一个授权检查器。参见[授权链](../../guides/access-control/authz/authz.md#授权链)。

自 EMQX 6.3.3 起，`authorization.ignore_backend_failures` 的默认值为 `per_security_profile`。`legacy` 方案跳过故障后端，`hardened` 方案拒绝操作。若已显式保存为 `false`，两种方案都会拒绝操作。有关规则渲染失败和升级行为，请参见[配置授权故障处理](../../guides/access-control/authz/authz.md#配置授权故障处理)。

如果 HTTP 认证器或 JWT 已返回[客户端权限列表](../../guides/access-control/authn/acl.md)，EMQX 会优先匹配这些规则。超级用户跳过授权检查。

## 准备测试环境

请使用开发节点或专用测试部署。更改授权链或未匹配时的默认行为会影响已有连接和新连接。

1. 创建名为 `mqtt-user` 的普通认证用户，或复用[密码认证练习](../../get-started/password-authentication.md)中的账户。保持**是否为超级用户**不勾选，且不要在认证时为该用户下发 ACL。
2. 进入**访问控制** -> **授权**。变更前，记录授权检查器、顺序和启用状态，以及**未匹配时执行**（No Match Action）、**拒绝时执行**（Deny Action）和缓存设置，以便恢复。
3. 打开**设置**，显式将**未匹配时执行**设为 `deny`，将**拒绝时执行**设为 `ignore`，使连接在操作被拒绝后仍保持打开。
4. 在同一设置页面关闭**启用缓存**并保存，使用**清除缓存**清除已有结果。如果使用外部后端，也需关闭外部资源缓存，或在每次更改策略前清除两类缓存。参见[客户端授权缓存](../../guides/access-control/authz/authz.md#客户端授权缓存)。
5. 在测试部署中禁用无关的授权检查器。尤其要检查文件授权器。如果文件最后有一条允许规则且文件授权器处于启用状态，它可能会允许新授权器未匹配的请求。

只有所有授权检查器均未匹配时，`no_match = deny` 才会拒绝该操作。在 `legacy` 安全配置方案下，自带的文件策略会允许其他未匹配的操作。已有文件也可能以 `{allow, all}.` 结尾。请检查实际生效的规则，单独修改默认行为无法覆盖已匹配的允许规则。

## 验证授权规则

先[创建或配置内置数据库授权检查器](built-in-database.md#通过-dashboard-创建授权检查器)，再[添加示例用户名规则](built-in-database.md#添加用户名规则)，然后返回本页验证。

测试策略允许 `mqtt-user` 发布和订阅 `docs/authz/allowed/#` 范围内的主题。其他主题在隔离测试中均被拒绝。请使用 MQTT 5.0 客户端，以便查看授权原因码。

可以使用 MQTTX CLI 或 MQTTX Desktop。两种方式均验证允许的消息能送达，并检查被拒绝的订阅和发布。CLI 每次使用新的连接测试拒绝操作。Desktop 还可以验证**拒绝时执行**设为 `ignore` 后，已有连接是否能继续收发允许的消息。

连接成功只说明认证通过。请核对允许投递的消息正文，并逐项确认被拒绝的操作有明确的错误。仅凭未收到消息无法判断是否被拒绝。

### 使用 MQTTX CLI 验证

示例使用快速开始中安装的 MQTTX CLI、MQTT 5.0，以及本地临时节点的接入地址和测试账户。如果更改了 MQTT 主机端口，请替换每条命令中的 `1883`。如果使用其他部署，请使用其接入地址、凭据和 TLS 设置。

1. 在终端 1 发起订阅，等待显示 `Subscribed`：

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t 'docs/authz/allowed/#' -q 1
   ```

2. 在终端 2 发布消息，在终端 1 核对收到的正文：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-pub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t docs/authz/allowed/check -q 1 -m '{"test_id":"authz-allowed-001"}'
   ```

3. 保持终端 1 运行。在终端 2 逐条测试应被拒绝的订阅：

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-denied-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t 'docs/authz/denied/#' -q 1
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-broad-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t '#' -q 1
   ```

   MQTTX CLI 1.13.0 应显示 `Subscription negated`，错误码为 `135`，即 `0x87` 的十进制表示。

4. 测试应被拒绝的发布：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-denied-pub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t docs/authz/denied/check -q 1 -m '{"test_id":"authz-denied-001"}'
   ```

   预期显示 `Publish error: Not authorized`。仅凭未收到消息无法确认服务端拒绝了发布。

5. 再次向允许的主题发布，将测试 ID 改为 `authz-allowed-002`。确认终端 1 收到新消息，然后按 Ctrl+C 停止订阅者。

如需确认同一个连接在被拒绝后仍可用，请[使用 MQTTX Desktop 验证](#使用-mqttx-desktop-验证)。

### 使用 MQTTX Desktop 验证

在 MQTTX 中创建两个到服务端的连接，使用用户名 `mqtt-user` 和已有密码，客户端 ID 分别为 `docs-authz-sub` 和 `docs-authz-pub`。使用监听器要求的 TLS 设置。在 MQTTX Desktop 1.13.0 中关闭**自动重连**，以便判断原连接是否仍处于连接状态。

1. 连接两个客户端。
2. 使用 `docs-authz-sub` 以 QoS 1 订阅 `docs/authz/allowed/#`，确认订阅成功。
3. 在 `docs-authz-pub` 的发送区将主题改为 `docs/authz/allowed/check`，正文改为 `{"test_id":"authz-allowed-001"}`。以 QoS 1 发布，保持 Retain 关闭。在订阅者的**接收**（Received）选项卡核对正文。
4. 依次尝试订阅 `docs/authz/denied/#` 和 `#`。两次都应失败，MQTT 5.0 原因码为 `0x87`（Not authorized）。Desktop 显示 **Failed to Subscribe** 和 **Not authorized (Code: 135)**。订阅失败后，对话框仍会打开，请先点击**取消**再继续操作。
5. 以 QoS 1 向 `docs/authz/denied/check` 发布 `{"test_id":"authz-denied-001"}`。Desktop 显示 **Error: Publish error: Not authorized**，对应 PUBACK 原因码 `0x87`。**已发布**（Published）选项卡中仍可能出现消息记录，请以服务端的确认为准。
6. 保持两个客户端连接，向 `docs/authz/allowed/check` 发布 `{"test_id":"authz-allowed-002"}`，确认在订阅者的**接收**中看到新消息。**拒绝时执行**设为 `ignore` 后，两条连接都应在操作被拒绝后继续可用。

### 检查服务端结果

在服务端查看授权检查器的**概览**或客户端日志追踪。本策略通过一条规则允许部分主题，由**未匹配时执行** `deny` 拒绝其他主题。被拒绝的请求会增加该授权检查器的**不匹配**计数，此时**拒绝**计数仍可能为零。计数只反映单个检查器的结果，请根据客户端错误或追踪确认授权链最终拒绝了操作。

## 可选：验证其他用户的权限

确认授予 `mqtt-user` 的规则不会让没有匹配规则的其他已认证用户访问相同主题。

创建普通 MQTT 用户 `docs-other`，使用不同的临时密码，不勾选**是否为超级用户**。如果该用户名已存在，请使用一个新的测试用户名。不要为此用户配置主题规则或在认证时下发 ACL。使用此用户的凭据和客户端 ID `docs-authz-other` 连接。连接应成功，但订阅 `docs/authz/allowed/#` 和以 QoS 1 发布到 `docs/authz/allowed/check` 均应被拒绝。CONNECT 失败时，请先排查认证。测试完成后断开客户端，仅删除为此测试创建的认证账户。保留 `mqtt-user` 和密码以继续练习。

MQTT 3.1.1、QoS 0 或将**拒绝时执行**设为 `disconnect` 时，可观察到的行为有所不同。参见[授权](../../guides/access-control/authz/authz.md)。

## 下一步

完成后断开测试客户端。如果只是临时测试，请恢复记录的授权检查器及其顺序、启用状态、**未匹配时执行**、**拒绝时执行**和缓存设置。清除受影响的缓存后再连接，验证预期策略。仅清理自己创建且不再需要的测试规则和账户。

- [调整授权检查器顺序并查看统计指标](../../guides/access-control/authz/authz.md#管理授权检查器)
- [处理策略变更和缓存结果](../../guides/access-control/authz/authz.md#客户端授权缓存)
- [了解主题过滤器、占位符和故障处理](../../guides/access-control/authz/authz.md)
- [选择安全配置方案](../../guides/access-control/security-profile.md)
