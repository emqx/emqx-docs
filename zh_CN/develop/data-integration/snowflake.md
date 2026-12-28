---
description: "使用聚合上传或 Snowpipe Streaming API 将 MQTT 消息写入 Snowflake 表。"
---

# 将 MQTT 数据导入 Snowflake

EMQX 可以将 MQTT 消息字段映射到 [Snowflake](https://docs.snowflake.com/en/user-guide/intro-key-concepts) 表。聚合模式先上传 CSV 文件，再由 Snowpipe 加载数据。流式模式通过 Snowpipe Streaming API 直接写入数据行。

## 前提条件

- 准备 EMQX Enterprise 部署，以及有权在 Dashboard 中创建连接器、规则和动作的账号。
- 准备 Snowflake 管理员账号和专用写入账号。使用独立的测试资源，并授予写入账号所需的权限。
- 确保运行此集成的每个 EMQX 节点都可访问 Snowflake。容器部署中的 `127.0.0.1` 指向容器本身，请使用容器可访问的地址。
- 在测试机上安装 [MQTTX CLI](https://mqttx.app/cli)。示例使用 `127.0.0.1:1883`，请按实际部署调整监听地址、TLS 和认证参数。

## 准备 Snowflake

选择上传模式后，再按该模式准备驱动、凭证和 Snowflake 资源。

### 选择上传模式

EMQX 支持两种将数据发送到 Snowflake 的方式：

| 上传模式 | 描述                                                         | 是否需要 ODBC |
| -------- | ------------------------------------------------------------ | ------------- |
| 聚合     | EMQX 将 MQTT 消息缓存在本地文件中，并上传至 Snowflake 的 Stage。然后由配置了 `COPY INTO` 语句的管道 (Pipe) 自动将这些文件加载到目标表中。更多详情可参考 [Snowflake Snowpipe 文档](https://docs.snowflake.com/en/user-guide/data-load-snowpipe-intro)。 | 是            |
| 流式     | 通过 Snowpipe Streaming API 将数据实时发送至 Snowflake 表，逐行写入。 | 否            |

### 为聚合模式初始化 Snowflake ODBC 驱动程序

仅聚合上传需要执行本节。请在每个执行上传的 EMQX 节点上安装 Snowflake ODBC 驱动，并配置 EMQX 服务用户可读取的 DSN。

请参考官方文档 [ODBC Driver](https://docs.snowflake.com/en/developer-guide/odbc/odbc) 页面及 [Snowflake ODBC Driver License Agreement](https://sfc-repo.snowflakecomputing.com/odbc/Snowflake_ODBC_Driver_License_Agreement.pdf) 获取更多信息。

#### Linux

运行以下脚本来安装 Snowflake ODBC 驱动程序并配置 `odbc.ini` 文件：

```bash
scripts/install-snowflake-driver.sh
```

::: tip 注意

该脚本仅用于测试环境，并非生产环境中 ODBC 驱动设置的推荐方式。请参考官方文档 [Installing for Linux](https://docs.snowflake.com/en/developer-guide/odbc/odbc-linux)。

:::

#### macOS

在 macOS 上安装并配置 Snowflake ODBC 驱动程序，请按照以下步骤操作：

1. 安装 unixODBC，例如：

   ```bash
   brew install unixodbc
   ```

2. [下载并安装 iODBC](https://github.com/openlink/iODBC/releases/download/v3.52.16/iODBC-SDK-3.52.16-macOS11.dmg)。

3. [下载并安装 Snowflake ODBC 驱动](https://sfc-repo.snowflakecomputing.com/odbc/macuniversal/3.3.2/snowflake_odbc_mac_64universal-3.3.2.dmg)。

4. 参考 [macOS 上的 ODBC 驱动安装和配置说明](https://docs.snowflake.com/en/developer-guide/odbc/odbc-mac)进行详细的安装和配置。

5. 安装完成后，更新以下配置文件：

   - 更新 Snowflake ODBC 驱动的权限和配置：

     ```bash
     chown $(id -u):$(id -g) /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     echo 'ODBCInstLib=libiodbcinst.dylib' >> /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     ```

   - 创建或更新 `~/.odbc.ini` 文件以配置 ODBC 连接：

     ```bash
     cat << EOF > ~/.odbc.ini
     [ODBC]
     Trace=no
     TraceFile=

     [ODBC Drivers]
     Snowflake = Installed

     [ODBC Data Sources]
     snowflake = Snowflake

     [Snowflake]
     Driver = /opt/snowflake/snowflakeodbc/lib/universal/libSnowflake.dylib
     EOF
     ```

### 创建用户账户设置 Snowflake 资源

无论使用哪种上传模式，你都需要先配置 Snowflake 环境，包括创建用户账户、数据库以及相关的数据接入资源。以下信息在后续配置 EMQX 的 Connector 和 Sink 时将被使用：

| 字段名             | 值                                               | 描述                                                         |
| ------------------ | ------------------------------------------------ | ------------------------------------------------------------ |
| 数据源名称 (DSN)   | `snowflake`（仅适用于聚合模式）                  | 在 `/etc/odbc.ini` 中配置的 ODBC 数据源，用于聚合模式上传。  |
| 用户名             | `snowpipeuser`                                   | 用于连接认证的 Snowflake 用户，在两种模式下都需具备相应权限。 |
| 密码               | `Snowpipeuser99`                                 | 若使用密钥对认证，则该字段为可选。                           |
| 数据库名称         | `testdatabase`                                   | 存储目标表的 Snowflake 数据库。                              |
| 模式 (Schema)      | `public`                                         | 包含目标表和管道的数据库模式。                               |
| 存储区（聚合模式） | `emqx`                                           | Snowflake 中用于临时存放上传文件的 Stage。                   |
| 管道（聚合模式）   | `emqx`                                           | 从存储区加载数据至目标表的管道。                             |
| 管道（流式模式）   | `emqxstreaming`                                  | 通过 `DATA_SOURCE(TYPE => 'STREAMING')` 创建的流式管道。     |
| 私钥               | 完整的 PEM 内容或 `file://<path to snowflake_rsa_key.private.pem>` | 用于签发 JWT 以进行 API 认证的 RSA 私钥。从 EMQX 6.3.4 开始，在命名空间中配置流式连接器或聚合 Sink 时，必须填写完整的 PEM 内容。 |

#### 为管道 API 生成 RSA 密钥对

两种模式都需要准备密钥对。聚合模式可以使用密码完成 ODBC 上传，但 Sink 仍需使用管道用户的 RSA 私钥向 Snowpipe API 发起请求。流式模式在连接器中配置私钥。将密钥放在各节点的同一路径，仅允许 EMQX 服务用户读取。对于加密的私钥，请配置私钥密码。

Snowflake 支持多种认证方式。在 EMQX 中，应根据所选上传模式和连接配置选择合适的认证方式：

| 上传模式      | 支持的认证方式                                               | 是否必须使用密钥对 |
| ------------- | ------------------------------------------------------------ | ------------------ |
| 流式（HTTPS） | RSA 密钥对 + JWT（唯一支持方式）                             | 是                 |
| 聚合（ODBC）  | 用户名/密码（通过 DSN 或直接在 EMQX 中配置）<br />RSA 密钥对 + JWT（可选，仅在 EMQX 中配置） | 否（可选）         |

密钥对认证是流式模式下的唯一认证方式，在该模式中，EMQX 使用私钥签发 JWT，用于安全地向 Snowflake Streaming API 认证。

在聚合模式下，你可以选择用户名/密码或 RSA 密钥对中的任一种方式进行认证。具体方法包括：

- 在 EMQX 控制台的 Connector 配置中填写用户名和密码；
- 或填写私钥路径（使用密钥对认证时）；
- 或者，如果 EMQX 中未配置认证信息，确保系统的 ODBC DSN 文件（如 `/etc/odbc.ini` 或 macOS 上的 `~/.odbc.ini`）中配置了相应的凭证。

::: tip

认证方式二选一：使用密码或私钥，不要同时使用。

如果在 EMQX 中都未配置，则将自动使用 `/etc/odbc.ini` 中的认证信息。

:::

**示例：使用用户名/密码的 ODBC 配置（Linux `/etc/odbc.ini`）**

```ini
[snowflake]
Driver=SnowflakeDSIIDriver
Server=<account>.snowflakecomputing.com
UID=snowpipeuser
PWD=Snowpipeuser99
Database=testdatabase
Schema=public
Warehouse=compute_wh
Role=snowpipe
```

> 采用此方式时，EMQX 可通过配置中的 `DSN`（如 `snowflake`）间接使用认证信息，而无需显式写入用户名和密码。

**如果你使用密钥对认证**

若你选择或必须使用 RSA 密钥对认证（如在流式模式中），可使用以下命令生成密钥：

```bash
# 生成私钥
openssl genrsa 2048 | openssl pkcs8 -topk8 -inform PEM -out snowflake_rsa_key.private.pem -nocrypt

# 生成公钥
openssl rsa -in snowflake_rsa_key.private.pem -pubout -out snowflake_rsa_key.public.pem
```

当 EMQX 使用密钥对认证时（在聚合和流式模式中均支持）：

- EMQX 使用 RSA 私钥签发 JWT 作为安全、可验证的身份凭证；
- Snowflake 使用预先上传的公钥验证该签名的合法性。

如需了解更多信息，请参考官方文档：[Key-pair authentication and key-pair rotation](https://docs.snowflake.com/en/user-guide/key-pair-auth)。

#### 使用 SQL 设置 Snowflake 资源

生成 RSA 密钥对后，你需要使用 SQL 命令为聚合或流式模式设置必要的 Snowflake 对象，包括：

- 创建数据库和数据表
- 创建存储区和管道（用于聚合模式）
- 创建流式管道（用于流式模式）
- 创建用户和角色，并授予访问权限

1. 在 Snowflake 控制台中，打开 SQL 工作表并执行以下 SQL 命令来创建数据库、表、存储区和管道：

   ```sql
   USE ROLE accountadmin;

   -- 创建用于存储数据的数据库（如果不存在）
   CREATE DATABASE IF NOT EXISTS testdatabase;

   -- 创建用于接收 MQTT 数据的表
   CREATE TABLE IF NOT EXISTS testdatabase.public.emqx (
       clientid STRING,
       topic STRING,
       payload STRING,
       publish_received_at TIMESTAMP_LTZ
   );

   -- 创建用于聚合模式的存储区，用于上传文件
   CREATE STAGE IF NOT EXISTS testdatabase.public.emqx
   FILE_FORMAT = (TYPE = CSV PARSE_HEADER = TRUE FIELD_OPTIONALLY_ENCLOSED_BY = '"')
   COPY_OPTIONS = (ON_ERROR = CONTINUE PURGE = TRUE);

   -- 创建用于聚合模式的管道，从存储区中复制数据
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqx AS
   COPY INTO testdatabase.public.emqx
   FROM @testdatabase.public.emqx
   MATCH_BY_COLUMN_NAME = CASE_INSENSITIVE;

   -- 创建用于流式模式的管道，直接摄取数据
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqxstreaming AS
   COPY INTO testdatabase.public.emqx (
       clientid,
       topic,
       payload,
       publish_received_at
   )
   FROM (
       SELECT
           $1:clientid::STRING,
           $1:topic::STRING,
           $1:payload::STRING,
           $1:publish_received_at::TIMESTAMP_LTZ
       FROM TABLE(DATA_SOURCE(TYPE => 'STREAMING'))
   );

   ```

   - `COPY INTO` 语句确保 Snowflake 能自动将存储区或 Streaming 中的数据加载到目标表。
   - 流式管道中的 `$1:字段名` 语法用于从 EMQX 发送的 JSON 数据中提取字段。

2. 创建一个专用于 EMQX 认证的用户（如 `snowpipeuser`），并绑定 RSA 公钥：

   ```sql
   -- Create the user account
   CREATE USER IF NOT EXISTS snowpipeuser
       TYPE = SERVICE;

   -- Bind the RSA public key to the user
   ALTER USER snowpipeuser SET RSA_PUBLIC_KEY = '
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_1>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_2>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_3>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_4>
   ';
   ```

   ::: tip

   请移除 PEM 文件中的 `-----BEGIN PUBLIC KEY-----` 和 `-----END PUBLIC KEY-----` 行，只保留中间的内容并保持换行。

   :::

   上述密钥将上传至 Snowflake 并绑定到指定用户。

3. 创建并分配所需角色，赋予该用户访问 Snowflake 资源的权限：

   ```sql
   CREATE ROLE IF NOT EXISTS snowpipe;

   -- 授权数据库和表的使用与读写权限
   GRANT USAGE ON DATABASE testdatabase TO ROLE snowpipe;
   GRANT USAGE ON SCHEMA testdatabase.public TO ROLE snowpipe;
   GRANT INSERT, SELECT ON testdatabase.public.emqx TO ROLE snowpipe;

   -- 聚合模式需要访问存储区和管道
   GRANT READ, WRITE ON STAGE testdatabase.public.emqx TO ROLE snowpipe;
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqx TO ROLE snowpipe;

   -- 流式模式需要访问流式管道
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqxstreaming TO ROLE snowpipe;

   -- 将角色授予用户，并设置为默认角色
   GRANT ROLE snowpipe TO USER snowpipeuser;
   ALTER USER snowpipeuser SET DEFAULT_ROLE = snowpipe;
   ```

## 创建聚合模式的 Snowflake 连接器

如果您计划在 Snowflake Sink 中使用聚合上传模式，则需要创建一个 Snowflake 连接器，以建立与 Snowflake 环境的连接。该连接器通过 ODBC（使用 DSN）连接到 Snowflake 的存储区（Stage）。

1. 进入 Dashboard **集成** -> **连接器**页面。

2. 点击右上角的**创建**按钮。

3. 选择 **Snowflake** 作为连接器类型，然后点击下一步。

4. 输入连接器名称，由大小写字母和数字组成。这里输入 `my-snowflake`。

5. 输入连接信息：

   - **服务器地址**：服务器地址为 Snowflake 的端点 URL，通常格式为 `<你的 Snowflake 组织 ID>-<你的 Snowflake 账户名>.snowflakecomputing.com`。您需要用自己 Snowflake 实例的子域替换 `<你的 Snowflake 组织 ID>-<你的 Snowflake 账户名称>`。

   - **账户**：输入您的 Snowflake 组织 ID 和账户名，用连字符（`-`）分隔，可以在 Snowflake 控制台中找到该信息，通常也是您访问 Snowflake 平台的 URL 中的一部分。

   - **数据源名称**：输入 `snowflake`，与您在 ODBC 驱动设置中配置的 `.odbc.ini` 文件中的 DSN 名称相对应。

   - **用户名**：输入 `snowpipeuser`，这是之前设置过程中定义的用户名。

   - **密码**：输入用于通过用户名和密码进行 ODBC 连接认证。此字段为可选项，用户可以选择：

     - 在此处填写密码，例如： `Snowpipeuser99`，这是之前设置过程中定义的密码。

     - 或在系统的 `/etc/odbc.ini` 文件中配置；

     - 如果使用密钥对认证（Key-pair authentication），则无需提供密码。

       ::: tip

       使用密码或私钥进行身份验证，而不是两者兼用。如果此处未配置这两种方式，请确保在 `/etc/odbc.ini` 中设置了适当的凭证。

       :::

   - **私钥路径**： 用于通过 ODBC 认证连接 Snowflake 的 RSA 私钥的绝对文件路径。此路径在集群的所有节点上必须保持一致。例如：`/etc/emqx/certs/snowflake_rsa_key.private.pem`。

   - **私钥密码**：用于解密 RSA 私钥文件的密码（如果该私钥已加密）。如果私钥是在未加密的情况下生成的（例如使用 OpenSSL 的 `-nocrypt` 选项），则此字段应留空。

   - **代理**：用于通过 HTTP 代理服务器连接到 Snowflake 的配置。**不支持** HTTPS 代理。默认情况下不使用代理。若需启用代理支持，请选择`开启代理`并填写以下信息：

     - **代理主机**：代理服务器的主机名或 IP 地址。
     - **代理端口**：代理服务器使用的端口号。

6. 为 Snowflake HTTPS 端点启用 TLS。参见[启用 TLS 加密访问外部资源](../../guides/network/overview.md#启用-tls-加密访问外部资源)。流式模式必须启用 TLS，因为通信是通过 HTTPS 进行的。

7. 高级配置（可选），请参考[高级设置](#高级设置)。

8. 在点击**创建**之前，可以点击**测试连接**来测试连接器是否能够连接到 Snowflake。

9. 点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

现在，您已经成功创建了连接器，可以继续创建规则，以指定如何将数据写入 Snowflake。

## 创建 Snowflake Streaming 连接器

如果您计划在 Snowflake Sink 中使用流式上传模式，则需要创建一个 Snowflake Streaming 连接器，以建立与 Snowflake 环境的连接。该连接器通过 HTTPS 和 Snowpipe Streaming REST API 进行连接。

1. 进入 Dashboard **集成** -> **连接器**页面。

2. 点击右上角的**创建**按钮。

3. 选择 **Snowflake** 作为连接器类型，然后点击下一步。

4. 输入连接器名称，由大小写字母和数字组成。这里输入 `my-snowflake-streaming`。

5. 输入连接信息：

   - **服务器地址**：服务器地址为 Snowflake 的端点 URL，通常格式为 `<你的 Snowflake 组织 ID>-<你的 Snowflake 账户名>.snowflakecomputing.com`。您需要用自己 Snowflake 实例的子域替换 `<你的 Snowflake 组织 ID>-<你的 Snowflake 账户名称>`。
   - **账户**：输入您的 Snowflake 组织 ID 和账户名，用连字符（`-`）分隔，可以在 Snowflake 控制台中找到该信息，通常也是您访问 Snowflake 平台的 URL 中的一部分。
   - **用户名**：（可选）如果您在 `odbc.ini` 中已配置，在此输入绑定了 RSA 公钥的 Snowflake 用户名（如 `snowpipeuser`）。
   - **私钥路径**：EMQX 使用此 RSA 私钥签发 JWT，以便向 Snowflake API 进行身份认证。从 EMQX 6.3.4 开始，在命名空间中配置此连接器时，请粘贴完整的 PEM 格式私钥内容。在全局配置中，也可以使用 `file://` 引用，例如 `file:///etc/emqx/certs/snowflake_rsa_key.private.pem`。
   - **私钥密码**：用于解密 RSA 私钥文件的密码（如果该私钥已加密）。如果私钥是在未加密的情况下生成的（例如使用 OpenSSL 的 `-nocrypt` 选项），则此字段应留空。
   - **代理**：用于通过 HTTP 代理服务器连接到 Snowflake 的配置。**不支持** HTTPS 代理。默认情况下不使用代理。若需启用代理支持，请选择`开启代理`并填写以下信息：
     - **代理主机**：代理服务器的主机名或 IP 地址。
     - **代理端口**：代理服务器使用的端口号。

6. 为 Snowflake HTTPS 端点启用 TLS。参见[启用 TLS 加密访问外部资源](../../guides/network/overview.md#启用-tls-加密访问外部资源)。流式模式必须启用 TLS，因为通信是通过 HTTPS 进行的。

7. 高级配置（可选），请参考[高级设置](#高级设置)。

8. 在点击**创建**之前，可以点击 **测试连接** 来测试连接器是否能够连接到 Snowflake。

9. 点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

现在，您已经成功创建了连接器，可以继续创建规则，以指定如何将数据写入 Snowflake。

## 创建 Snowflake 规则

本节演示如何在 EMQX 中创建规则，以处理消息（例如，来自源 MQTT 主题 `t/#`），并通过配置的 Sink 将规则处理结果写入 Snowflake。

### 创建规则并配置规则处理 SQL

1. 进入 Dashboard **集成** -> **规则**页面。

2. 点击右上角的**创建**按钮。

3. 输入规则 ID `my_rule`，并在 SQL 编辑器中输入以下规则 SQL：

   ```sql
   SELECT
     clientid,
     unix_ts_to_rfc3339(publish_received_at, 'millisecond') as publish_received_at,
     topic,
     payload
   FROM
       "t/#"
   ```

   ::: tip

   使用示例数据在 Dashboard 中测试 SQL。参见[添加动作前测试 SQL](rule-get-started.md#添加动作前测试-sql)。

   :::

   ::: tip

   对于 Snowflake 集成，选择的字段必须与在 Snowflake 中定义的表的列名和数量完全匹配，因此避免 SELECT `*` 或添加额外的字段。

   :::

4. 为规则添加动作输出。

   - 如果您想要使用聚合上传模式将规则处理结果写入 Snowflake，参考[添加使用聚合上传模式的 Snowflake Sink](#添加使用聚合上传模式的-snowflake-sink)。
   - 如果您想要使用流式上传模式将规则处理结果写入 Snowflake，参考[添加使用流式上传模式的 Snowflake Sink](#添加使用流式上传模式的-snowflake-sink)。

5. 动作添加完成后，您可以看到新添加的 Sink 出现在**动作输出**栏下。点击**创建规则**页面上的**保存**按钮完成整个规则创建过程。

现在，您已成功创建了规则。您可以在**规则**页面看到新创建的规则，并在**动作 (Sink)** 标签页中查看新创建的 Snowflake Sink。

您还可以点击**集成** -> **Flow 设计器**来查看拓扑图，拓扑图可视化显示了主题 `t/#` 下的消息在经过规则 `my_rule` 解析后如何写入 Snowflake。

### 添加使用聚合上传模式的 Snowflake Sink

本节演示了为规则添加一个使用聚合上传模式的 Sink，将规则处理结果写入 Snowflake。该模式会将多次规则触发的结果合并到一个文件（例如 CSV 文件）中，再上传至 Snowflake，从而减少文件数量并提升写入效率。

1. 在**创建规则**页面右侧点击**添加动作**按钮，从**动作类型**下拉列表中选择 `Snowflake`，将**动作**下拉选项保留为默认的`创建动作`，或从下拉列表中选择之前创建的 Snowflake 动作。此示例将创建一个新的 Sink 并将其添加到规则中。

2. 输入 Sink 的名称（例如 `snowflake_sink`）和简短描述。

3. 从连接器下拉列表中选择之前创建的 `my-snowflake` 连接器。您也可以点击下拉列表旁的创建按钮，在弹出的对话框中快速创建新的连接器。所需的配置参数请参考[创建聚合模式的 Snowflake 连接器](#创建聚合模式的-snowflake-连接器)。

4. 配置以下 Sink 选项：

   - **数据库名字**：输入 `testdatabase`，这是为存储 EMQX 数据而创建的 Snowflake 数据库。
   - **模式**：输入 `public`，这是 `testdatabase` 中的数据表所在的模式 (Schema) 名称。
   - **存储区**：输入 `emqx`，这是在 Snowflake 中预先创建的用于临时存储数据的存储区 (Stage) 名称。
   - **管道**：输入 `emqx`，这是用于将数据从存储区自动加载到表中的管道。
   - **管道用户**：输入 `snowpipeuser`，这是具有管理该管道权限的 Snowflake 用户。
   - **私钥**：管道用户用于安全访问 Snowflake 管道的 RSA 私钥。
     - **明文内容**：直接粘贴完整的 PEM 格式私钥内容，作为字符串填写。从 EMQX 6.3.4 开始，在命名空间中配置 Sink 时必须使用此格式。
     - **文件路径**：在全局配置中配置 Sink 时，可以使用以 `file://` 开头的私钥文件路径，例如 `file:///etc/emqx/certs/snowflake_rsa_key.private.pem`。该路径在集群的所有节点上必须一致，且 EMQX 应用用户必须拥有读取权限。详见[从文件加载 Secret](../../guides/configuration/secret-from-file.md)。
   - **私钥密码**：用于解密 RSA 私钥文件的密码（如果该私钥已加密）。如果私钥是在未加密的情况下生成的（例如使用 OpenSSL 的 `-nocrypt` 选项），则此字段应留空。

   - **聚合上传文件格式**：目前仅支持 `csv`。数据将以逗号分隔的 CSV 格式存储到 Snowflake。
   - **列排序**：从下拉列表中选择列的顺序，生成的 CSV 文件将首先按选定的列排序，未选定的列将按字母顺序排序。
   - **最大记录数**：设置触发聚合前的最大记录数。例如，您可以设置为 `1000`，在收集 1000 条记录后触发上传。当达到最大记录数时，单个文件的聚合将完成并上传，重置时间间隔。
   - **时间间隔**：设置触发聚合的时间间隔（秒）。例如，如果设置为 `60`，即使未达到最大记录数，也将在 60 秒后上传数据，并重置记录数。
   - **代理**：用于通过 HTTP 代理服务器连接到 Snowflake 的配置。**不支持** HTTPS 代理。默认情况下不使用代理。若需启用代理支持，请选择`开启代理`并填写以下信息：
     - **代理主机**：代理服务器的主机名或 IP 地址。
     - **代理端口**：代理服务器使用的端口号。

5. **备选动作（可选）**：如果您希望在消息投递失败时提升系统的可靠性，可以为 Sink 配置一个或多个备选动作。当 Sink 无法成功处理消息时，这些备选动作将被触发。更多信息请参见：[备选动作](delivery.md#备选动作)。

6. 展开**高级设置**，根据需要配置高级设置选项（可选）。更多详细信息请参考[高级设置](#高级设置)。

7. 点击**添加**按钮完成 Sink 创建。成功创建后，页面将返回到规则创建页面，并将新创建的 Sink 添加到规则动作中。

### 添加使用流式上传模式的 Snowflake Sink

本节演示了为规则添加一个使用流式上传模式的 Sink，将规则处理结果写入 Snowflake。此模式使用 Snowpipe Streaming API 实现实时写入。

1. 在**创建规则**页面右侧点击**添加动作**按钮，从**动作类型**下拉列表中选择 `Snowflake-Streaming`，将**动作**下拉选项保留为默认的`创建动作`，或从下拉列表中选择之前创建的 Snowflake 动作。此示例将创建一个新的 Sink 并将其添加到规则中。
2. 输入 Sink 的名称（例如 `snowflake_sink_streaming`）和简短描述。
3. 从连接器下拉列表中选择之前创建的 `my-snowflake-streaming` 连接器。您也可以点击下拉列表旁的创建按钮，在弹出的对话框中快速创建新的连接器。所需的配置参数请参考[创建 Snowflake Streaming 连接器](#创建-snowflake-streaming-连接器)。
4. 配置以下 Sink 选项：

   - **数据库名字**：输入 `testdatabase`，这是为存储 EMQX 数据而创建的 Snowflake 数据库。
   - **模式**：输入 `public`，这是 `testdatabase` 中的数据表所在的模式 (Schema) 名称。
   - **管道**：输入 `emqxstreaming`，该名称需与在 Snowflake 中创建的流式管道名称完全一致。
   - **HTTP 流水线**：在等待响应之前可以发送的最大 HTTP 请求数。默认值：`100`。
   - **连接超时**：建立与 Snowflake 的连接的最长等待时间，超过此时间将中止连接尝试。默认值：`15` 秒。
   - **连接池大小**：EMQX 为此 Sink 与 Snowflake 保持的最大并发连接数。默认值：`8`。
   - **最大空闲时间**：HTTP 客户端尝试重新连接前允许无活动的最长时间。从 EMQX 6.0.4 开始，当连接中有请求正在等待响应，且连续 60 秒未通过该连接发送请求时，EMQX 会重新建立连接。如果**最大空闲时间**大于 60 秒，则以该值为准。如果响应时间可能超过 60 秒，请将**最大空闲时间**设置为不小于最长预期响应时间。默认值：`10` 秒。

5. **备选动作（可选）**：如果您希望在消息投递失败时提升系统的可靠性，可以为 Sink 配置一个或多个备选动作。当 Sink 无法成功处理消息时，这些备选动作将被触发。更多信息请参见：[备选动作](delivery.md#备选动作)。
6. 展开**高级设置**，根据需要配置高级设置选项（可选）。更多详细信息请参考[高级设置](#高级设置)。
7. 其余设置保持默认值，点击**创建**按钮完成 Sink 创建。成功创建后，页面将返回到规则创建页面，并将新创建的 Sink 添加到规则动作中。

## 验证写入结果

1. 在测试机上发布消息。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"snowflake-001","temperature":25.6}'
   ```

2. 如果使用聚合模式，等待达到时间间隔或最大记录数，触发文件上传，再等待管道完成加载。
3. 在 Snowflake 中查询目标表，确认 `payload` 中含有 `snowflake-001`。

   ```sql
   SELECT clientid, topic, payload, publish_received_at
   FROM testdatabase.public.emqx
   WHERE clientid = 'emqx-integration-test'
   ORDER BY publish_received_at DESC
   LIMIT 10;
   ```

## 高级设置

两种 Snowflake Sink 均使用以下动作 `resource_opts` 默认值。可在 Sink 的**高级设置**中调整。

| 配置项 | 默认值 | 说明 |
| --- | --- | --- |
| `worker_pool_size` | `16` | 缓冲工作进程数。 |
| `request_ttl` | `45s` | 缓冲请求的最长有效时间。 |
| `health_check_interval` | `15s` | 健康检查间隔。 |
| `health_check_interval_jitter` | `0ms` | 健康检查间隔中随机延迟的上限。 |
| `health_check_timeout` | `60s` | 单次健康检查的超时时间。 |
| `max_buffer_bytes` | `256MB` | 每个缓冲工作进程可缓存的最大字节数。 |
| `query_mode` | `async` | `sync` 等待动作结果，`async` 异步提交请求。 |
| `batch_size` | `100` | 单批最多包含的记录数。设为 `1` 时逐条提交。 |
| `batch_time` | `10ms` | 等待动作批次积满的最长时间。 |
| `inflight_window` | `100` | 异步模式下，每个缓冲工作进程同时等待响应的请求数上限。 |

在聚合模式下，文件聚合设置独立决定何时结束聚合并上传文件。聚合连接器的 ODBC 健康检查还使用连接器自身的 `resource_opts.health_check_timeout`。参阅[批处理](delivery.md#批量写入)和[缓冲与过期设置](delivery.md#缓冲和过期)。

## 排查写入失败

先检查规则的匹配和失败计数，再检查动作状态及错误详情。规则没有匹配时，检查发布主题和 SQL 的主题过滤条件。规则已匹配时，检查目标表、凭证、网络和列类型。

聚合模式下，如果 Stage 中已有文件但表中没有对应行，请检查管道加载错误和被跳过的记录。`ON_ERROR = CONTINUE` 允许管道跳过无效行。修正后，使用新的测试 ID 发布消息并再次查询。

## 清理测试资源

停用测试规则，移除测试动作和专用于本次测试的连接器。清理本次创建的测试记录和 Snowflake 资源。

## 投递与失败处理

MQTT 发布、Snowflake 接收数据和应用程序读取数据是不同的验证环节。有关缓冲、重试和备选动作，参见[投递与失败处理](delivery.md)。
