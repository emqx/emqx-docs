---
description: "配置 EMQX 内置数据库认证，管理 MQTT 用户凭据并验证连接结果。"
---

# 使用内置数据库认证 MQTT 客户端

在 EMQX 中创建 MQTT 用户，验证正确的密码可以连接，错误的密码会被拒绝。内置数据库存储客户端凭据，可通过 EMQX Dashboard 或 REST API 管理用户。MQTT 用户、Dashboard 管理员和 API 密钥分别用于不同的访问场景。

## 前提条件

- 使用测试实例或监听器，并保留 Dashboard 管理权限。
- 准备 MQTTX 等 MQTT 客户端。远程连接需要传输凭据时，请使用 TLS。
- 检查[认证链](../../guides/access-control/authn/authn.md#认证链)。本测试要求其他认证器无法在内置数据库认证器之前通过同一测试用户的认证。
- 确定用 `username` 还是 `clientid` 标识用户。本示例使用 `username`。

## 创建认证器

在隔离的测试部署中操作。启用尚无用户的认证器可能导致新连接被拒绝。将现有客户端切换到此认证链前，请先创建测试用户并验证连接。

1. 在 Dashboard 中进入**访问控制** -> **认证** -> **创建**。
2. 选择**密码认证**，点击**下一步**。选择**内置数据库**，再点击**下一步**。
3. 将**账号类型**设为 `username`。
4. 将**密码加密方式**设为 `bcrypt`，**Salt Rounds** 设为 `10`。
5. 在本次隔离测试中，将**调用条件**留空，然后点击**创建**。

如果该认证器已存在，请打开其**设置**。使用**用户管理**前，先确认现有设置与上述示例一致。

认证器会对通过用户管理提供的密码计算散列值，然后存储。生成和验证散列值的设置必须与现有用户的凭据一致。若要迁移密码，请参见[密码散列](../../guides/access-control/authn/authn.md#密码散列)中的受支持算法及迁移限制。仅更改算法无法迁移已有密码。

调用条件决定是否执行该认证器。添加调用条件后，如果表达式没有返回字符串 `"true"`，EMQX 会跳过此认证器。调用条件本身不会拒绝客户端。

## 添加 MQTT 用户

在认证器的**操作**列打开**用户管理**，然后点击**添加**。本示例创建全局测试账户，请保持**命名空间**关闭并填写以下字段。

| 字段 | 测试值 |
| --- | --- |
| **用户名** | `mqtt-user` |
| **密码** | `Example-only-password!` |
| **是否为超级用户** | 不勾选（`false`） |

点击**保存**。在**用户管理**中确认列表中出现 `mqtt-user`，且**是否为超级用户**显示为**否**。

示例密码只用于本次测试。生产环境中，请为每个身份单独生成密码。`is_superuser` 允许客户端跳过授权检查，普通用户应保持此项关闭。

如需自动化创建用户，请参见[通过 REST API 管理内置数据库用户](../../guides/access-control/authn/user_management.md)。

## 验证连接成功和拒绝的情况

在本机使用快速开始中安装的 MQTTX CLI 连接临时服务端。如果更改了 MQTT 主机端口，请替换 `1883`。如果使用其他部署，请填写其接入地址、TLS 设置和在该部署中创建的账户。

```bash
mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authn-good \
  -u mqtt-user -P 'Example-only-password!' --reconnect-period 0
```

1. 等待客户端显示 `Connected`，然后按 Ctrl+C 断开连接。
2. 按下表逐项重复测试，每次使用不同的客户端 ID。测试缺少密码时，删除 `-P` 及其值。测试无凭据连接时，同时删除 `-u`、`-P` 及其值。

   | 凭据 | 本测试认证链中的预期结果 |
   | --- | --- |
   | `mqtt-user` / `Example-only-password!` | 连接成功。 |
   | `mqtt-user` / `wrong-password` | 连接被拒绝。 |
   | `mqtt-user` / 不提供密码 | 连接被拒绝。 |
   | `docs-missing` / 任意密码 | 此认证器中没有匹配的用户，其他后端也不得接受该客户端。 |
   | 不提供凭据 | 在本测试的监听器和认证链配置下，连接被拒绝。 |

3. 检查每次被拒绝时的客户端输出。应显示 `Connection refused`，且不应显示 `Connected`。MQTTX CLI 1.13.0 的 `conn` 命令在连接被拒绝后仍可能以退出码 `0` 结束，请以连接结果为准。
4. 恢复正确的凭据，重新连接并确认再次显示 `Connected`，然后按 Ctrl+C 断开。

连接成功仅代表客户端通过了认证。发布和订阅权限需要单独验证。

## 可选：使用 MQTTX Desktop 验证

创建到测试监听器的连接，选择 MQTT 5.0，将客户端 ID 设为 `docs-authn-good`，输入用户名 `mqtt-user` 和测试密码。确认连接成功，并在 Dashboard 客户端列表中查找该客户端。关闭**自动重连**。修改凭据或客户端 ID 前先断开连接，再点击编辑图标或在断开状态下修改连接表单。

按[验证连接成功和拒绝的情况](#验证连接成功和拒绝的情况)逐项测试，每次使用不同的客户端 ID。MQTTX Desktop 1.13.0 在该隔离认证链中的结果如下。

| 凭据 | Desktop 结果 |
| --- | --- |
| 用户名和密码正确 | 连接成功。 |
| 密码错误 | `Connection refused: Bad User Name or Password` |
| 缺少密码 | `Connection refused: Not authorized` |
| 用户名不存在 | `Connection refused: Not authorized` |
| 缺少凭据 | `Connection refused: Not authorized` |

恢复正确的凭据，确认账户仍可连接，然后断开。有关 Desktop 连接步骤，请参见[使用 MQTTX Desktop 测试](../clients/test-clients.md#使用-mqttx-desktop-测试)。

## 部署时从文件加载用户

创建认证器时，可以通过 Bootstrap 文件加载初始用户。后续批量更新应使用运行时导入 API。

下面的 HOCON 配置是 `authentication` 数组中的一项。请将其合并到现有配置中，避免覆盖已有认证链。有关配置文件优先级和变更应用方式，请参见[配置管理](../../guides/configuration/configuration.md)。

```hocon
{
  mechanism = password_based
  backend = built_in_database
  user_id_type = username
  password_hash_algorithm {
    name = bcrypt
    salt_rounds = 10
  }
  bootstrap_file = "${EMQX_ETC_DIR}/auth-built-in-db-bootstrap.csv"
  bootstrap_type = plain
}
```

使用 `bootstrap_type = plain` 时，在 EMQX 主机上创建一个受保护的 CSV 文件：

```csv
user_id,password,is_superuser
mqtt-user,Example-only-password!,false
```

| Bootstrap 类型 | 必填字段 | 可选字段 |
| --- | --- | --- |
| `plain` | `user_id`、`password` | `is_superuser`，默认值为 `false` |
| `hash` | `user_id`、`password_hash` | `salt`，默认为空，`is_superuser`，默认值为 `false` |

`.json` 文件包含一个对象数组，各对象使用相同字段。`plain` 表示 EMQX 对文件提供的密码计算散列值后再存储。`hash` 表示文件中的散列值必须与配置的算法和参数匹配。

Bootstrap 会跳过已有用户 ID，且只在初始化时加载。文件缺失或无效时，认证器可能已经创建，但预期用户并未加载。请检查用户列表和日志，再执行连接成功及连接拒绝测试。按部署流程保护和移除仅用于初始化的明文文件。

## 迁移已有凭据

从原系统导出用户 ID、密码散列值、盐和超级用户标记。为目标认证器配置匹配的散列算法，然后[导入用户](../../guides/access-control/authn/user_management.md#导入用户)。如果散列格式不受支持，请勿将其作为明文密码导入。运行时导入可能覆盖已有记录，导入前请验证导出数据和目标用户 ID。

如果使用命名空间，还需核对用户所属的命名空间。本页的全局用户示例不涉及租户隔离策略。

## 排查和清理

| 现象 | 排查方法 |
| --- | --- |
| 正确的密码被拒绝 | 检查用户 ID 类型、ID 的准确值、命名空间、散列算法，以及前置认证器是否拒绝了该连接。 |
| 未知用户能够连接 | 检查监听器是否绕过认证、认证器是否禁用或被跳过，以及是否有其他认证器接受该客户端。 |
| 可以连接，但无法发布或订阅 | 检查授权规则。验证规则时，应确保该用户不是超级用户。 |
| Bootstrap 未加载用户 | 检查 EMQX 主机或容器内的文件路径、权限、格式和 Bootstrap 警告。应查看用户列表确认导入结果。 |

完成测试后，在用户管理中删除 `mqtt-user`，并移除测试用的 Bootstrap 配置项。尝试重新连接，确认该用户无法再通过此后端认证。如需立即撤销访问，还须主动断开已有连接。
