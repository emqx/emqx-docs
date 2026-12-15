# MQTT 5.0 增强认证 - Kerberos

Kerberos 是一种网络身份验证协议，它使用“票据”使节点能够在不安全的网络上安全地证明彼此的身份，通过密钥加密为客户端/服务器应用程序提供强身份验证。

EMQX 中的 Kerberos 认证集成遵循 RFC 4422 的 SASL/GSSAPI 机制。通用安全服务应用程序编程接口（GSSAPI）提供了一个标准化的 API，简化了 Kerberos 协议的细节，使得 MQTT 客户端与服务器之间能够进行安全通信，而无需应用程序管理 Kerberos 认证过程的具体细节。

本页面介绍如何在 EMQX 中配置 Kerberos 认证器。

::: tip

MQTT 的增强认证仅在协议版本 5 及以上版本中支持。

由于没有机制协商，客户端必须明确指定 `GSSAPI-KERBEROS` 作为认证机制。

:::

::: warning CONNECT 用户名要求
从 EMQX 6.3.4 开始，Cyrus SASL 返回的规范用户名必须与非空的 MQTT 会话用户名一致，重新认证时也适用。默认情况下，请在 `CONNECT` 报文中发送匹配的用户名。如果通过 `peer_cert_as_username` 从证书提取会话用户名，请使用证书中的用户名完成认证，此时 `CONNECT` 报文中的用户名可省略或使用不同值。

以下示例使用 Cyrus SASL 2.1.28 和 MIT Kerberos。请使用 Cyrus SASL 在您的环境中返回的确切用户名。

| 领域 | 客户端主体 | MQTT `CONNECT` 报文中的 `Username` |
| --- | --- | --- |
| 服务端的默认领域（`EXAMPLE.COM`） | `client1@EXAMPLE.COM` | `client1` |
| 受信任的外部领域（`PARTNER.EXAMPLE.NET`） | `client1@PARTNER.EXAMPLE.NET` | `client1@PARTNER.EXAMPLE.NET` |

:::

## 配置前的准备工作

在 EMQX 中配置 Kerberos 认证器之前，请确保您的环境符合要求，包括安装必要的库和正确设置 Kerberos 系统。

### 安装 Kerberos 库

在配置 Kerberos 认证器之前，您必须在 EMQX 节点上安装 MIT Kerberos 库。

- 在 Debian/Ubuntu 上，所需的软件包是 `libsasl2-2` 和 `libsasl2-modules-gssapi-mit`。
- 在 Redhat 上，所需的软件包是 `krb5-libs` 和 `cyrus-sasl-gssapi`。

### 配置 Kerberos 库

Kerberos 库的配置文件是 `/etc/krb5.conf`。该文件包含 Kerberos 库的配置信息，包括领域（realms）和密钥分发中心（KDCs）。Kerberos 库使用该文件来定位 KDCs 和 realms。

以下是一个 `krb5.conf` 文件的示例：

```ini
[libdefaults]
    default_realm = EXAMPLE.COM
    default_keytab_name = /var/lib/emqx/emqx.keytab

[realms]
   EXAMPLE.COM = {
      kdc = kdc.example.com
      admin_server = kdc.example.com
   }
```

### 密钥表（Keytab）文件

要配置 Kerberos 认证器，您需要一个运行中的 KDC（密钥分发中心）服务器以及服务器和客户端的有效密钥表文件。该文件存储与服务器主体关联的加密密钥。此文件使服务器能够在无需手动输入密码的情况下向 Kerberos KDC 进行身份验证。

EMQX 只能支持默认位置的密钥表文件。您可以使用环境变量 `KRB5_KTNAME` 或通过在 `/etc/krb5.conf` 中设置 `default_keytab_name` 来配置系统默认值。

::: tip 注意

密钥表文件 `/etc/krb5.conf` 必须位于 EMQX 节点上，并且运行 EMQX 服务的用户必须对该文件具有读取权限。

:::

## 通过 Dashboard 配置

1. 在 EMQX Dashboard 中，导航到左侧菜单中的**访问控制** -> **认证**，进入**认证**页面。

2. 点击右上角的**创建**，然后选择 **GSSAPI** 作为**认证方式**，选择 **Kerberos** 作为**数据源**，点击**下一步**进入**配置参数**步骤。

3. 配置以下字段：

   - **主体**：设置服务器的 Kerberos 主体，用于定义服务器在 Kerberos 身份验证系统中的身份。例如，`mqtt/cluster1.example.com@EXAMPLE.COM`。

     注意：使用的领域必须在 EMQX 节点上的 `/etc/krb5.conf` 中配置。

   - **调用条件**：一个 Variform 表达式，用于控制是否将此 Kerberos 认证器应用于客户端连接。该表达式会根据客户端的属性（例如 `username`、`clientid`、`listener` 等）进行评估。如果表达式的结果为字符串 `"true"`，则会触发认证器。否则，认证器将被跳过。有关调用条件的更多信息，请参见[认证器调用条件](./authn.md#认证器调用条件)。

4. 点击**创建**完成配置。

## 通过配置项进行配置

示例配置：

```
 {
    mechanism = gssapi
    backend = kerberos
    principal = "mqtt/cluster1.example.com@EXAMPLE.COM"
  }
```

`principal` 是服务器的主体，必须存在于系统的默认密钥表文件中。

## 认证流程

下图展示了 Kerberos 认证成功时的 MQTT 报文交换过程。

```mermaid
sequenceDiagram
    participant 客户端
    participant 服务器

    客户端->>服务器: CONNECT (Username=规范 SASL 用户名, 认证方法="GSSAPI-KERBEROS", 认证数据=ClientInitialToken)
    服务器-->>客户端: AUTH (原因码=0x18, 认证方法="GSSAPI-KERBEROS", 认证数据=ServerInitialToken)
    loop SASL 质询-响应
        客户端->>服务器: AUTH (原因码=0x18, 认证方法="GSSAPI-KERBEROS", 认证数据=ClientToken)
        服务器-->>客户端: AUTH (原因码=0x18, 认证方法="GSSAPI-KERBEROS", 认证数据=ServerToken)
    end
    客户端->>服务器: AUTH (原因码=0x18, 认证方法="GSSAPI-KERBEROS", 认证数据=ClientFinalToken)
    服务器-->>客户端: CONNACK (原因码=0, 认证方法="GSSAPI-KERBEROS")

```

## 常见问题

以下是一些配置 EMQX 中 Kerberos 身份验证时可能遇到的常见问题的解决指南：

### `enhanced_auth_username_mismatch`

EMQX 会在初次连接时通过 `CONNACK` 报文返回 `Not authorized`（`0x87`），或在重新认证时通过 `DISCONNECT` 报文返回该原因码。`authentication_failure` 日志会记录 `enhanced_auth_username_mismatch` 原因及对应的认证方法。

**原因：** MQTT `CONNECT` 报文中的 `Username` 缺失、为空或与认证身份不一致。

**解决方案：** 配置客户端在 `CONNECT` 报文中发送 Cyrus SASL 返回的规范用户名，并在重新认证时使用同一身份。

### `Keytab contains no suitable keys for mqtt/cluster1.example.com@EXAMPLE.COM`

**原因：** 密钥表文件不包含所需主体的密钥。

**解决方案：**

- 确保正确配置了默认密钥表文件。

- 使用 `klist -k` 命令检查密钥表文件。例如：`klist -kte /etc/krb5.keytab`。

  注意，EMQX 目前仅支持默认位置的密钥表文件。如果出现此错误，系统将在错误消息中返回当前默认密钥表文件的路径。

- 尝试通过使用环境变量 `KRB5_KTNAME` 或在 `/etc/krb5.conf` 中设置 `default_keytab_name` 来配置系统默认密钥表文件路径。

### `invalid_server_principal_string`

**原因：** Kerberos 主体字符串格式错误。

**解决方案：** 确保 Kerberos 主体字符串格式正确：`service/SERVER-FQDN@REALM.NAME`。

### `Cannot find KDC for realm "EXAMPLE.COM"`

**原因：** 指定的 Kerberos 领域（`EXAMPLE.COM`）未在 `/etc/krb5.conf` 文件的 `realms` 部分中列出。

**解决方案：** 将缺少的领域信息添加到 `/etc/krb5.conf` 文件的 `realms` 部分。

### `Cannot contact any KDC for realm "EXAMPLE.COM"`

**原因：** 指定领域的 KDC 服务未运行或无法访问。

**解决方案：** 验证 KDC 服务是否正在运行并且可访问。检查网络连接，并确保 KDC 服务器配置正确。

### `Resource temporarily unavailable`

**原因：** 在 `/etc/krb5.conf` 中配置的 KDC 服务未运行或无法访问。

**解决方案：** 确保 KDC 服务正常运行，并且 EMQX 节点能够与其通信。

### `Preauthentication failed`

**原因：** 服务器票据无效，可能是由于密钥表文件过期。

**解决方案：** 验证密钥表文件是否最新，并包含正确的凭证。
