# Client-Info 认证

Client-info 认证（`cinfo` 类型）是一种轻量级的认证机制，它通过检查客户端的属性和特性，依据用户定义的规则进行验证。这些规则使用 Variform 表达式来定义匹配条件，并在找到匹配时决定认证结果。例如，要快速阻止没有用户名的客户端，可以使用条件 `str_eq(username, '')`，并将结果设置为 `deny`。

## 通过 Dashboard 配置 Client-Info 认证

1. 在 EMQX Dashboard 中，导航到左侧菜单中的**访问控制** -> **认证**，进入**认证**页面。
2. 点击右上角的**创建**，然后选择 **Client Info** 作为**认证方式**，Client Info 认证无需选择数据源，因此您可以继续点击**下一步**进入**配置参数**步骤。
3. 根据以下说明配置 Client-Info 认证后端:
   - **调用条件**：一个 Variform 表达式，用于控制是否将此 Client-Info 认证器应用于客户端连接。该表达式会根据客户端的属性（例如 `username`、`clientid`、`listener` 等）进行评估。如果表达式的结果为字符串 `"true"`，则会触发认证器。否则，认证器将被跳过。有关调用条件的更多信息，请参见[认证器调用条件](./authn.md#认证器调用条件)。
   - 在**检查列表**中点击**添加**。
     - 在**匹配条件**输入框中输入用于匹配客户端信息的 Variform 表达式。当有多个表达式时需分行输入，每行一个表达式。当所有表达式返回 `true` 时，认证器返回相关结果；否则将跳过当前检查。表达式中支持以下变量：
   
       - `username`: 用户名
   
       - `clientid`: 客户端 ID
   
       - `client_attrs.*`: 客户端属性
   
       - `peerhost`: 客户端 IP
   
       - `cert_subject`: TLS 证书主题，即专有名称（DN）。
   
       - `cert_common_name`: TLS 证书通用名称。 
   
     - 从**匹配结果**下拉框中选择 `allow`, `ignore` 或者 `deny`。
4. 点击**创建**完成认证配置。

## 通过配置项配置 Client-Info 认证

认证器配置示例：

```bash
authentication = [
  {
    mechanism = cinfo
    checks = [
      # 允许用户名以 'super-' 开头的客户端
      {
        is_match = "regex_match(username, '^super-.+$')"
        result = allow
      },
      # 拒绝用户名为空且客户端 ID 以 'v1-' 开头的客户端
      {
        # 当 is_match 是数组时，如果所有检查都为 true，则返回 'true'
        is_match = ["str_eq(username, '')", "str_eq(nth(1,tokens(clientid,'-')), 'v1')"]
        result = deny
      }
      # 如果所有检查都没有返回 'allow' 或 'deny'，则继续到下一个认证器
    ]
  },
  # ... 更多认证器 ...
  # ...
  # 如果所有认证器都没有返回 'allow' 或 'deny'，则客户端会被拒绝
]
```

更多匹配表达式示例：

- 匹配所有客户端：`true`
- 匹配 TLS 证书的通用名与用户名相同的客户端：`str_eq(cert_common_name, username)`
- 匹配密码为环境变量 `EMQXVAR_SECRET` 与客户端 ID 连接后的 `sha1` 哈希值的客户端：`str_eq(password, hash(sha1, concat([clientid, getenv('SECRET')])))`
- 匹配客户端属性 `client_attrs.group` 不为 `g0` 的客户端：`str_neq(client_attrs.group, 'g0')`
- 匹配客户端 ID 以 zone 名称开头的客户端：`regex_match(clientid, concat(['^', zone, '.+$']))`

## 校验客户端 ID 和用户名格式

在校验密码之前，可通过 Client-Info 认证器限制客户端 ID 和用户名的格式。关闭 MQTT 严格模式时，此项校验尤为重要。详见[安全检查清单](../security-checklist.md)。

本示例要求客户端 ID 和用户名均非空，且仅包含 ASCII 字母（A-Z、a-z）、数字、下划线和连字符。将以下认证器添加到适用的 MQTT 认证链的 `authentication` 数组首位，紧接着配置基于密码的认证器。

```hocon
{
  mechanism = cinfo
  checks = [
    {
      is_match = [
        "regex_match(clientid, '^[A-Za-z0-9_-]+\\z')",
        "regex_match(username, '^[A-Za-z0-9_-]+\\z')"
      ]
      result = ignore
    },
    {
      is_match = "true"
      result = deny
    }
  ]
}
```

EMQX 按顺序执行检查：

- 如果两个字段均匹配正则表达式，第一条检查返回 `ignore`，EMQX 继续执行基于密码的认证器。
- 如果任一字段不符合格式要求，第二条检查匹配并返回 `deny`，EMQX 拒绝连接。

本示例使用 `\z` 将匹配限定在字符串的实际末尾，因此末尾带有换行符的值也无法通过校验。在 HOCON 双引号字符串中使用 `\\z`，在 Dashboard 匹配条件中使用 `\z`。

Client-Info 校验其执行时的客户端 ID 和用户名，包括认证前分配的客户端 ID。如果后续认证器覆盖客户端 ID，仍需确保覆盖后的 ID 符合相同的格式要求。详见[身份字段的来源](./authn.md#身份字段的来源)。
