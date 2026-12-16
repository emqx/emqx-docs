# 备份与恢复

EMQX 集群能够确保系统的高可用性，并且采用分布式存储将数据复制到所有节点。

尽管如此，我们仍然应当做最坏的打算来确保数据万无一失，本页指导您如何进行 EMQX 数据备份和恢复。

## 功能说明

EMQX 提供了 CLI 命令用于数据导入和导出实现备份与恢复，尽管它与 EMQX 4.x 的命令类似，但导出文件格式与 4.x 是不兼容的：

- EMQX 4.x 中，使用单个 JSON 文件保存 EMQX 配置和内置数据库的所有必要数据。
- EMQX 5.x 中，导出的数据压缩为 tar 格式的文件，这样可以更高效、更有结构地处理潜在的大量用户数据。

除了 CLI 命令之外，EMQX 企业版还在 EMQX Dashboard 中提供了数据备份与恢复页面，您可以在其中导入和导出数据。

EMQX 支持导入和导出的数据包括：

- EMQX [配置重写](./configuration/configuration.md#配置重写)的内容：
  - 认证与授权配置
  - 规则、连接器与 Sink/Source
  - 监听器、网关配置
  - 其他 EMQX 配置
- 内置数据库 (Mnesia) 的数据
  - Dashboard 用户和 REST API 密钥
  - 客户端认证凭证（内置数据库密码认证、增强认证）
  - PSK 认证数据
  - 授权规则
  - 黑名单数据
  - 保留消息
- 存储在 EMQX 数据目录（`node.data_dir`）中的 SSL/TLS 证书
- 存储在 EMQX 数据目录中的授权 acl.conf 文件

::: warning 重要提示

- 与命名空间关联的内置数据库认证凭证和授权规则不能按单个命名空间导出或导入。如需备份或恢复这些记录，请使用全局备份。全局备份会统一处理所有命名空间的相关记录。
- 备份仅包含存储在 EMQX 数据目录中的 SSL/TLS 证书和 `acl.conf` 文件。导入备份前，请将存储在数据目录之外的证书或 `acl.conf` 文件单独复制到相应位置。

:::

::: tip 备份文件说明

- 导出的文件名格式为 `emqx-export-YYYY-MM-DD-HH-mm-ss.sss.tar.gz`，导出目录为 `<EMQX data directory>/backup`。
- 从 EMQX v5.7.1 开始，即使保留消息的存储方式配置为 `ram`（内存），也会进行备份。

:::

### 导出

数据可以从任何运行的集群节点导出。

### 导入

建议在核心节点上运行 `emqx ctl data import <备份文件>` 恢复集群备份。从 EMQX 6.0.6 开始，只有通过 CLI 导入才能恢复备份中的[规则引擎 SSRF 策略](./cluster/security.md#结合规则引擎策略与防火墙规则防御-ssrf)（`rule_engine.ssrf`）。通过 Dashboard 或 REST API 导入时，EMQX 会保留当前策略。

要导入数据，EMQX 节点必须处于运行状态，并且需要满足一些条件才能成功进行导入操作：

- 通过 Dashboard 或 `POST /api/v5/data/import` 导入数据时，集群中所有运行节点的主版本号和次版本号必须相同，补丁版本号可以不同。如果节点版本不满足此要求，或无法获取某个节点的版本，EMQX 会在导入开始前拒绝请求，并返回 HTTP `400` 响应，错误码为 `BAD_REQUEST`。错误消息会列出每个节点及其 `major.minor` 版本；无法获取版本时显示为 `unknown`。重试前，请确保 EMQX 能够获取所有运行节点的版本，并且这些节点的主版本号和次版本号相同。
- 如果启用了[核心节点 + 复制节点](../develop/cluster/mria-introduction.md)模式，数据导入只能在核心节点上进行。这不会影响实际的导入行为，因为数据将被复制到所有集群节点，包括核心节点和复制节点。在核心节点上进行操作可以确保正确导入数据。
- 数据文件不能被重命名。

如果上述任何条件不满足，导入过程将被中止，并显示对应的错误消息。

在数据导入操作期间，数据将被插入（如果在目标 EMQX 集群中不存在）或更新（如果存在冲突）到 EMQX 中。导入过程不会从 EMQX 集群中删除任何现有数据。

#### 命名空间范围内的导入行为

从 EMQX 6.0.4 开始，将备份导入具体命名空间时，EMQX 仅应用该命名空间支持的配置根。如果备份中的命名空间配置包含认证、授权、ExHook、监听器等集群级配置根，EMQX 会跳过这些配置根，不会将其写入全局配置。全局导入仍会应用集群级配置。

EMQX 会记录 `data_import_skipped_global_roots` 警告，其中列出被跳过的配置根，并继续导入同一备份中该命名空间支持的配置根。跳过这些集群级配置根不会导致整个导入失败。通过 CLI 导入时，命令输出也会列出被跳过的配置根；通过 Dashboard 或 REST API 导入时，可在 EMQX 日志中查看该警告。

::: tip 特别提示

在极少数情况下，现有数据可能与导入的数据不兼容。
例如，某个 EMQX 集群使用了内置数据库认证，并设置盐的位置为“后缀”，而导入的数据将相同配置设置为”前缀“。导入之后新的配置将生效，之前创建的旧用户身份凭证将不再起作用。

因此，将数据导入到未清除数据的 EMQX 集群可能需要额外的注意。

:::

## 通过 Dashboard 管理备份文件

全局管理员可以管理全局范围或具体[命名空间](./multi-tenancy/namespace-overview.md)下的备份文件。命名空间管理员可以管理和下载所属命名空间下的备份文件，但不能访问全局范围或其他命名空间下的备份文件。

:::tip

- 通过 Dashboard 备份恢复在 EMQX v5.4.0 及之后版本中可用。
- 通过 CLI 导出的备份文件也可以在 Dashboard 备份恢复页面中进行管理。

:::

1. 登录 Dashboard，进入**系统设置** -> **备份与恢复**。

2. 如果您是全局管理员，在**命名空间**选择器中选择**全局**或具体命名空间。页面会加载选定范围内的备份文件。选择具体命名空间后，确认列表上方的提示中显示了目标命名空间。

   命名空间管理员不会看到此选择器。EMQX 会将其备份操作限制在所属命名空间内。

3. 如需导出数据，点击**创建**。全局管理员只能在**全局**视图中创建备份。全局管理员选择具体命名空间后，**创建**按钮不可用。命名空间管理员可以为所属命名空间创建备份。

   备份文件列表中包含以下信息：
   - **文件名称**：备份文件的名称。
   - **节点名称**：该名称指的是备份文件所存储的节点，并不表示备份仅包含该节点的数据。
   - **创建时间**：备份文件的创建时间。
   - **文件大小**：备份文件的大小。

4. 如需将备份文件添加到选定范围，点击**上传**。上传文件不会恢复其中的数据。上传到具体命名空间时，成功消息中会显示目标命名空间。上传成功后，确认文件已显示在备份文件列表中。

5. 在**操作**列中点击以下按钮，管理备份文件：

   - **下载**：将备份文件下载到本地。从 EMQX 6.0.5 开始，只有管理员可以下载其管理范围内的备份文件。查看者仍可查看备份文件列表。
   - **删除**：从选定范围中删除备份文件。
   - **恢复**：将备份文件导入选定范围。如果选择了具体命名空间，请在确认恢复前核对确认对话框中的目标命名空间。恢复成功后，确认成功消息中显示了目标命名空间。

在具体命名空间视图中，上传、下载、删除和恢复操作均作用于该命名空间。全局管理员可以在此视图中管理和恢复备份文件，但不能创建备份。

### 通过 REST API 管理备份文件

全局管理员可以向以下端点传入可选的 `namespace` 查询参数：

- `GET /api/v5/data/files`：列出备份文件。
- `POST /api/v5/data/files`：上传备份文件。
- `GET /api/v5/data/files/{filename}`：下载备份文件。
- `DELETE /api/v5/data/files/{filename}`：删除备份文件。
- `POST /api/v5/data/import`：导入备份文件。

全局管理员未传入 `namespace` 时，操作作用于全局范围内的备份文件。对于命名空间调用方，EMQX 会忽略该参数，并将操作限制在调用方所属的命名空间内。

## 通过 CLI 操作

本节介绍如何使用 CLI 导入和导出数据。

1. 导出数据，导出成功后将输出文件名称和路径。

   ```bash
   $ ./emqx ctl data export
   Exporting data to "data/backup/emqx-export-2023-06-19-15-14-19.947.tar.gz"...
   Exporting cluster configuration...
   Exporting additional files from EMQX data_dir: "data"...
   Exporting built-in database...
   Exporting emqx_admin database table...
   Exporting emqx_authn_mnesia database table...
   Exporting emqx_enhanced_authn_scram_mnesia database table...
   Exporting emqx_app database table...
   Exporting emqx_acl database table...
   Exporting emqx_psk database table...
   Exporting emqx_banned database table...
   Data has been successfully exported to data/backup/emqx-export-2023-06-19-15-14-19.947.tar.gz.
   ```

2. 导入数据，导入的文件名应指定为绝对路径。如果文件位于 `<EMQX data directory>/backup` 目录中，则也可以使用不带路径的基本名称，例如：

   ```bash
   # 通过绝对路径导入文件：
    $ ./emqx ctl data import /tmp/emqx-export-2023-06-19-15-14-19.947.tar.gz
    Importing data from "/tmp/emqx-export-2023-06-19-15-14-19.947.tar.gz"...
    Importing cluster configuration...
    Importing built-in database...
    Importing emqx_banned database table...
    Importing emqx_psk database table...
    Importing emqx_acl database table...
    Importing emqx_app database table...
    Importing emqx_enhanced_authn_scram_mnesia database table...
    Importing emqx_authn_mnesia database table...
    Importing emqx_admin database table...
    Data has been imported successfully.

    # 通过 EMQX 根目录下的相对路径导入文件：
    $ ./emqx ctl data import ../../../tmp/emqx-export-2023-06-21-13-28-06.418.tar.gz
    Importing data from "../../../tmp/emqx-export-2023-06-21-13-28-06.418.tar.gz"...
    Importing cluster configuration...
    Importing built-in database...
    Importing emqx_enhanced_authn_scram_mnesia database table...
    Importing emqx_authn_mnesia database table...
    Importing emqx_admin database table...
    Importing emqx_acl database table...
    Importing emqx_banned database table...
    Importing emqx_psk database table...
    Importing emqx_app database table...
    Data has been imported successfully.

    # 从 `<EMQX data directory>/backup` 目录导入文件：
    $ cp /tmp/emqx-export-2023-06-21-13-28-06.418.tar.gz /opt/emqx/data/backup/
    $ ./emqx ctl data import emqx-export-2023-06-21-13-28-06.418.tar.gz
    Importing data from "data/backup/emqx-export-2023-06-21-13-28-06.418.tar.gz"...
    Importing cluster configuration...
    Importing built-in database...
    Importing emqx_enhanced_authn_scram_mnesia database table...
    Importing emqx_authn_mnesia database table...
    Importing emqx_admin database table...
    Importing emqx_acl database table...
    Importing emqx_banned database table...
    Importing emqx_psk database table...
    Importing emqx_app database table...
    Data has been imported successfully.
   ```
