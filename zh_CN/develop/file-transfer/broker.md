---
title: 配置文件传输
---

<span id="配置文件传输存储和保留策略"></span><span id="文件传输服务端配置"></span>

# 配置文件传输

您可以通过 [Dashboard](#通过-dashboard-启用和配置文件传输)、配置文件或 REST API 启用和配置文件传输。本文介绍如何配置临时分片存储、选择完整文件的导出方式，以及管理文件保留策略。

更改路径或导出方式前，先完成或暂停上传，并备份当前配置。

## 选择存储和访问方式

<span id="配置文件导出"></span>

启用文件传输后，EMQX 默认将完整文件导出到本地磁盘。本地磁盘和 S3 两种导出方式只能启用一种。要使用 S3，请关闭本地导出。

每个参与传输的节点还需要可写的持久化空间来保存临时分片。规划容量时，请考虑并发上传、中断的传输和清理间隔。

| 导出方式 | 适用场景 | 下载方式 |
| --- | --- | --- |
| [本地磁盘](#将文件导出到本地磁盘) | 导出节点具有持久化存储。集群不会自动复制导出文件。 | 使用 EMQX 下载 API。 |
| [S3](#将文件导出到-s3) | 由对象存储管理文件的可用性和保留期限。 | 使用 EMQX 返回的预签名 URL。 |

切换导出方式不会迁移已有文件。请保留原存储位置的访问方式，详见[管理导出的文件](#管理已完成的文件)。

## 启用并配置文件传输

<span id="启用文件传输"></span>

### 配置文件

文件传输默认关闭。如需通过配置文件启用，请添加以下配置：

```hocon
file_transfer {
  enable = true
}
```

添加此配置后，EMQX 会默认将分片文件存储在 `<data_dir>/file_transfer/segments` 目录下，并启用本地磁盘导出功能，将合并后的文件导出到 `<data_dir>/file_transfer/exports` 目录下。

### REST API 配置

通过 `GET /api/v5/file_transfer` 保存当前设置，使用 `PUT /api/v5/file_transfer` 更新配置，然后重新读取配置并[验证上传](./quick-start.md)。同时使用运行时配置和配置文件时，请检查[配置优先级](../../guides/configuration/configuration.md)。

### 通过 Dashboard 启用和配置文件传输
1. 在 Dashboard 中，进入**管理** → **文件传输**。
2. 打开**启用**开关。
3. 在[常规设置](#常规设置)中选择本地存储或 S3 存储，并检查[高级设置](#高级设置)。
4. 点击**保存修改**。

<img src="./assets/file-transfer-enable.png" alt="file-transfer-enable" style="zoom:67%;" />

#### 常规设置
您可以配置以下常规设置：

- **初始化超时时间**：允许 `init` 存储元数据的最长时间，默认为 `10s`。
- **分片存储目录**：上传文件的临时分片存储的目录路径。选择绝对路径至关重要，最好位于具有高 I/O 性能的磁盘上。这样可以在高负载下有效处理文件分片。
- **文件存储**：选择文件的导出方法，选项包括 `本地存储`和 `S3 存储`。选择 `S3 存储`时，需要进行额外配置：
  - **地址**：填写 S3 端点主机名，不要包含存储桶名称。
  - **端口**：用于连接 S3 服务的端口，例如 `443`，表示安全的 HTTPS 连接。
  - **签名区域（Signing Region）**（EMQX 6.2.4 及以上版本）：如果 EMQX 无法从**地址**推断区域，或需要覆盖推断结果，请填写此项。
  - **存储桶访问方式（Bucket Access Method）**：选择 `path`（默认）或 `vhost`。端点示例、签名区域选择和存储桶寻址方式详见 [S3 和传输设置](#s3-和传输设置)。
  - **访问密钥 ID** 和 **访问密钥**：用于访问 S3 存储桶的凭据。应安全地保存。
  - **存储桶**：存储文件的 S3 存储桶的名称，例如 `my-bucket`。
  - **启用 TLS**：确定是否使用 TLS（传输层安全性）进行安全文件传输。有关更多信息，请参阅[启用 TLS 加密访问外部资源](../../guides/network/overview.md#启用-tls-加密访问外部资源)。
- **文件存储目录**：指定文件存储的目录，需要为绝对路径。当选择 `本地存储` 作为文件存储方法时，此目录用于存储已合并的文件。

#### 高级设置
根据您在常规设置中配置的文件存储方法，可以配置不同的高级设置。

##### 本地存储
如果选择将文件导出到本地存储，您可以配置以下高级设置。

| 字段名称           | 描述                                                         | 默认值    |
| ------------------ | ------------------------------------------------------------ | --------- |
| 分片存储超时时间 | 存储单个分片的最长时间。 | 5m |
| 文件拼接超时时间 | 合并并导出文件的最长时间。 | 5m |
| 存储垃圾回收间隔   | 设置文件存储系统中运行存储垃圾收集过程的间隔。这个过程有助于通过删除不必要的数据来管理存储空间。 | `1` 小时  |
| 分片存储最大有效期 | 未完成传输的分片有效期上限。 | 24h |
| 分片存储最小有效期 | 未完成传输的分片有效期下限。 | 5m |

##### S3 存储
如果选择将文件导出到 S3 存储，除了[本地存储](#本地存储)的分片设置外，还可以配置以下选项。最大分片大小不能小于最小分片大小。

| 字段名称      | 描述                                                         | 默认值   |
| ------------- | ------------------------------------------------------------ | -------- |
| URL 过期时间  (`url_expire_time`) | 确定生成的用于访问 S3 上上传文件的 URL 的有效期。一旦过期，URL 将无法再用于访问文件。 | `1h` |
| 最小分片大小  (`min_part_size`) | 指定将文件分成多个分片上传到 S3 时每个分片的最小大小。较小的分片大小可以增加上传频率，但可能有助于在不稳定连接环境中处理大文件。 | `5 MiB`   |
| 最大分片大小  (`max_part_size`) | 定义多个分片上传到 S3 时每个分片的最大大小限制。更大的分片意味着更少的上传操作，这对于高带宽环境可能有效，但可能消耗更多内存。 | `5 GiB` |
| ACL           (`acl`) | 访问控制列表（ACL）指定上传到 S3 存储桶的对象的权限。不同的 ACL 选项提供不同级别的访问控制：<br />`private`：仅所有者具有完全访问权限。<br />`public_read`：所有人都有读取权限。<br />`public_read_write`：所有人都有读写权限。<br />`authenticated_read`：仅经过身份验证的用户具有读取权限。<br />`bucket_owner_read`：存储桶所有者具有读取权限。<br />`bucket_owner_full_control`：存储桶所有者具有完全控制权。 | -        |
| IPV6 探针     (`transport_options.ipv6_probe`) | 确定是否检查 IPv6 连接。如果您的网络支持 IPv6，则启用此选项可能有利，确保兼容性并可能提高性能。 | `false` |
| 连接超时      (`transport_options.connect_timeout`) | 允许建立到 S3 服务器的连接的最大时间。如果连接时间超过此持续时间，则超时。此设置确保来自服务器的及时响应。 | `15s` |
| 连接池类型    (`transport_options.pool_type`) | 指定用于管理 S3 连接的连接池的类型：<br />`random`：随机选择连接。<br />`hash`：使用哈希函数选择连接。这个选择可能会影响连接到 S3 的性能和可靠性。 | `random` |
| 连接池大小    (`transport_options.pool_size`) | 定义 S3 连接的连接池的大小。更大的池可以处理更多的并发连接，但消耗更多资源。 | `8`      |
| HTTP 管道 (`transport_options.enable_pipelining`) | `enable_pipelining` 自 5.8.2 起已弃用。 | - |
| 请求头        (`transport_options.headers`) | 允许为 S3 请求添加自定义请求头。这可以用于向 S3 服务传递额外信息或控制参数。点击 **添加** 来指定键值对。 | -        |
| 最大重试次数  (`transport_options.max_retries`) | 指定在发送请求错误时 S3 请求的最大重试次数。增加此值可以提高可靠性，但可能导致潜在的延迟。 | `2` |
| HTTP 请求超时 (`transport_options.request_timeout`) | 允许 S3 请求完成的最大时间。如果请求耗时更长，则会超时。     |          |

<span id="配置分片存储"></span>

## 配置分片清理

即使导出到 S3，每个参与传输的节点也需要可写的本地磁盘空间来暂存分片。请使用持久化存储，并为并发和中断的上传预留空间。

导出完成后，EMQX 会清理分片。对于未完成的传输，EMQX 将客户端请求的 `segments_ttl` 限制在配置范围内，未指定时使用最大值。清理任务定期执行，分片过期后可能不会立即删除。

```hocon
file_transfer {
  # 启用文件传输功能
  enable = true

  # 分片存储配置
  storage.local.segments = {
    # 分片存储目录，建议优先设置到高 I/O 性能的磁盘上。
    root = "/var/lib/emqx/file_transfer/segments"
    
    # 定时清理已过期的分片文件
    gc {
      # 清理间隔
      interval = "1h"
      minimum_segments_ttl = "5m"
      maximum_segments_ttl = "24h"
    }
  }
}
```

您需要根据预期的文件大小、并发传输数量和可用磁盘空间设置合理的配置。

| `storage.local.segments` 下的配置项 | 默认值 | 用途 |
| --- | --- | --- |
| `root` | `<data_dir>/file_transfer/segments` | 存储上传的数据。 |
| `gc.interval` | `1h` | 两次清理之间的时间间隔。 |
| `gc.minimum_segments_ttl` | `5m` | 未完成传输的分片有效期下限。 |
| `gc.maximum_segments_ttl` | `24h` | 分片有效期上限，省略 `segments_ttl` 时使用此值。 |

将 `root` 设置为主机或容器内的绝对路径，用于保存元数据、分片和组装期间的临时数据。请在所需分片被清理前续传，否则请使用新的文件 ID 重新上传。

<span id="文件导出到本地磁盘"></span>

<span id="配置本地导出"></span>

## 将文件导出到本地磁盘

将 `storage.local.exporter.local.root` 设置为持久化存储上的目录，并单独管理文件保留期限。元数据中的 `expire_at` 不会触发导出文件删除。

```hocon
file_transfer {
  # 启用文件传输功能
  enable = true


  # 分片存储配置
  # ...

  # 启用本地磁盘文件导出
  storage.local.exporter.local {
    enable = true
    # 导出文件存储目录，建议优先设置到高 I/O 性能的磁盘上。
    root = "/var/lib/emqx/file_transfer/exports"
  }
}
```

<span id="文件导出到-s3-存储桶"></span>

<span id="配置-s3-导出"></span>

## 将文件导出到 S3

请先创建存储桶，授予 EMQX 上传、列出和读取对象的权限，并在所有节点上放置[密钥文件](../../guides/configuration/secret-from-file.md)。

以下配置关闭本地导出，将完整文件导出到 S3 存储桶。EMQX 仍将临时分片保存在本地磁盘上。

```hocon
file_transfer {
  # 启用文件传输功能
  enable = true

  # 分片存储配置
  # ...

  # 启用 s3 存储桶文件导出
  storage.local.exporter.local.enable = false
  storage.local.exporter.s3 {
    enable = true

    host = "s3.us-east-1.amazonaws.com"
    port = 443

    # 可选的签名区域。如果省略，EMQX 将从主机中推断区域。
    region = "us-east-1"

    # 通过请求路径或虚拟主机访问存储桶，默认值为 path。
    access_method = path

    # 用于访问 S3 的凭证
    access_key_id = "<ACCESS_KEY_ID>"
    secret_access_key = "file:///run/secrets/emqx-s3-secret"

    # 导出文件存储桶
    bucket = "my-bucket"

    # 共享 URL 过期时间
    # EMQX 会生成一个临时的共享 URL，用于客户端直接从 S3 中下载文件。此参数用于指定 EMQX 通过 API 返回的文件下载 URL 的过期时间，过期后 URL 将不可用，实际 S3 中文件仍然存在。
    #url_expire_time = "1h"

    # 用于与 S3 的底层 HTTP(S) 连接的设置，允许安全文件上传和连接池管理。
    transport_options {
      ssl.enable = true
      connect_timeout = 15s
    }
  }
}
```

如果 S3 端点使用私有 CA 签发的证书，请在 `storage.local.exporter.s3.transport_options` 中使用以下设置。在每个 EMQX 节点的指定路径放置 CA 证书，并确保端点主机名与服务端证书匹配。下载客户端也需要信任该 CA。

```hocon
ssl.enable = true
ssl.verify = verify_peer
ssl.cacertfile = "/opt/emqx/etc/ca.crt"
```

### S3 和传输设置

在 `file_transfer.storage.local.exporter.s3` 下配置以下参数。

| 配置项 | 说明 | 默认值 |
| --- | --- | --- |
| `host` | S3 端点主机名，不包含存储桶名称。 | 必填 |
| `region` | S3 上传请求和预签名下载 URL 的签名区域。显式设置的值优先于推断结果。从 EMQX 6.2.4 开始支持。 | 省略或留空时从 `host` 推断。无法推断时使用 `us-east-1`。 |
| `access_method` | `path` 将存储桶名称放在请求路径中，`vhost` 将其添加到 `host` 前。 | `path` |

**端点示例**

- **AWS 标准区域端点**：使用 `s3.{region}.amazonaws.com`，例如 `s3.us-east-1.amazonaws.com`。
- **Amazon S3 接口端点（AWS PrivateLink）**：使用区域级或可用区级 DNS 名称，例如 `bucket.vpce-0123456789abcdef0-example.s3.us-west-2.vpce.amazonaws.com`。请保留固定前缀 `bucket`。

**配置注意事项**

- 无论采用哪种寻址方式，都请在 `bucket` 字段中填写实际存储桶名称。
- EMQX 可以从上述两类端点推断区域。如果主机名不含区域标识（例如某些自定义域名），请显式设置 `region`。
- S3 分段上传的分段大小范围为 5 MiB 到 5 GiB。请单独设置 MQTT 分片大小。
- ACL 应符合存储桶策略。客户端使用预签名 URL 下载时，对象可以保持私有。

其他配置项及其默认值请参见 [S3 存储](#s3-存储)。

<span id="配置-mqtt-传输"></span>

## 设置命令超时

初始化默认超时为 `10s`，分片存储和文件拼接的默认超时均为 `5m`。下例缩短了后两项超时时间。请为磁盘写入和 S3 上传留出足够时间。

```hocon
file_transfer {
  enable = true

  init_timeout = "10s"
  store_segment_timeout = "10s"
  assemble_timeout = "60s"
}
```

- `init_timeout`：初始化操作的超时时间。
- `store_segment_timeout`：文件分片存储超时时间。
- `assemble_timeout`：文件分片拼接超时时间。

超时时，请检查[命令结果](./client.md#解读原因代码)中的 `0x80`（`RC_UNSPECIFIED_ERROR`）。异步命令的 PUBACK 可能在操作失败前就已返回。

<span id="管理导出的文件"></span>

## 管理已完成的文件

通过 API 列出和下载文件。请在文件系统或对象存储中移动或删除文件。EMQX 不提供删除导出文件的 API。

### 规划文件保留策略
| 数据 | 清理方式 |
| --- | --- |
| 临时分片 | 文件合并后，EMQX 即可清理分片。对于未完成的传输，EMQX 根据分片修改时间和实际生效的 TTL 定期清理。最小 TTL 不保证合并后的分片仍会保留。 |
| 本地导出文件 | 在导出节点上同时管理文件及其清单。分片清理不会删除这两项。 |
| S3 对象 | 使用存储桶生命周期策略或 S3 工具删除对象。下载 URL 过期只会使该 URL 失效。 |

验证下载结果前请保留原文件。关闭文件传输或设置 `expire_at` 都不会安排自动删除已导出的文件。

### 通过 REST API 管理导出文件
使用具有相应角色和 `connections` 权限范围的[全局 API 密钥](../../guides/api-keys.md)。另请参见 [REST API](../../guides/api.md)。

| 操作 | 接口 |
| --- | --- |
| 读取或更新配置 | `GET` 或 `PUT /api/v5/file_transfer` |
| 列出导出文件 | `GET /api/v5/file_transfer/files`。使用 `limit` 限制每页数量，将返回的 `cursor` 作为 `following` 查询下一页。 |
| 查询一次传输 | `GET /api/v5/file_transfer/files/{clientid}/{fileid}`。分别对两个 ID 进行 URL 编码。 |
| 下载 | 使用返回的 `uri`。下载本地文件时保留节点和文件引用参数。请勿向 S3 预签名 URL 发送 EMQX 凭据。 |

::: warning 重要提示

文件传输使用全局存储，且不支持命名空间隔离。命名空间 Dashboard 用户和 API 密钥无法使用文件传输端点列出文件或下载本地存储的文件，无论其角色或权限范围如何。请使用全局 Dashboard 用户身份或全局 API 密钥进行认证。`/file_transfer` 配置端点不受影响。

:::

<span id="手动管理磁盘导出文件"></span>

### 本地文件布局

请同时保管文件和对应的 `.MANIFEST.json` 清单。移动文件后，原下载 URI 可能失效。传输期间请勿删除分片。

如果您需要直接在磁盘上管理导出的文件，例如进行移动、使用自建的 FTP 或 HTTP 服务下载，可以参考以下说明获取文件存储位置。

为了解决文件名冲突和单个目录下文件数量过多的问题，EMQX 在保存导出文件时，使用了分桶存储方案。该方案工作原理如下：

- EMQX 对序列化后的传输标识（客户端 ID 和文件 ID）计算 SHA-1 哈希值，并以十六进制表示。
- 将文件存储在 6 级目录层次结构中，每一级定义如下：
  1. 哈希的前两个十六进制字符作为第一级目录名称；
  2. 接下来的两个十六进制字符作为第二级目录名称；
  3. 剩余的哈希作为第三级目录名称；
  4. 转义的客户端 ID;
  5. 转义的文件 ID;
  6. 元数据中的文件名作为最后一层。

例如，导出的文件会存储在这样的位置中：`AB/CD/EF01.../{clientid}/{file_id}/{filename}`。

<span id="手动管理-s3-存储桶导出文件"></span>

### S3 对象布局和保留策略

使用存储桶生命周期策略管理保留期限。URL 过期不会删除对象。重新列出文件即可获取新的 URL。

使用 S3 客户端或 S3 REST API 下载或删除对象。对象键的格式为 `{clientid}/{file_id}/{filename}`。EMQX 对客户端 ID 和文件 ID 进行转义，并使用元数据中的文件名。

::: tip

更多关于使用 S3 客户端工具或 REST API 的操作，可以参考以下资源：

-  [Amazon S3](https://aws.amazon.com/cn/s3/) 以及其[用户指南](https://docs.aws.amazon.com/zh_cn/AmazonS3/latest/userguide/Welcome.html)
-  [MinIO 对象存储系统](https://min.io/)

:::

<span id="验证存储配置"></span>

## 验证变更与恢复配置

使用新的文件 ID [上传测试文件](./quick-start.md)。等待最终结果，查询导出的文件并下载，与原文件逐字节比对。检查服务端日志和 API 状态。

如果上传失败，请检查目录权限、磁盘空间、缺失的字节范围、分片过期时间、校验和、S3 权限、端点寻址方式、TLS 信任设置和超时时间。必要时恢复已保存的配置，保留现有文件和分片。从原存储位置恢复已导出的文件。
