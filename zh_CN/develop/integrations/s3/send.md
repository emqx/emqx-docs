---
description: "将 MQTT 消息体写入 Amazon S3 或兼容存储，并下载对象确认投递。"
---

# 将 MQTT 消息写入 Amazon S3

通过直接上传将一条 MQTT 消息写入一个 S3 对象，再下载对象核对内容。需要将多条记录写入同一个 CSV、JSON Lines 或 Parquet 文件时，可以使用聚合上传。

**实测环境**为 macOS ARM64 Docker 宿主机，使用 EMQX Enterprise 6.3.1、MQTTX CLI 1.13.0，以及由 `RELEASE.2025-04-22T22-12-26Z` 和 `RELEASE.2025-04-16T18-13-26Z` 分别构建的 MinIO 和 `mc`。使用应用账号读回了两份匹配的 JSON 对象和两条 CSV 记录。该环境验证的是 MinIO 的 S3 兼容流程，AWS 部署需要单独验证。

## 前提条件

- 对于本地示例，准备可运行 Linux 容器的 Docker、[MQTTX CLI](https://mqttx.app/zh/docs/cli/downloading-and-installation) 和 Dashboard 访问权限。复用 [HTTP 教程的测试环境](../http/send.md#前提条件) `docs-di-lab` 和 `docs-di-emqx`。如果尚未启动该环境，只需完成 HTTP 教程的环境准备步骤。
- 准备私有测试存储桶和有权读写测试数据的身份。确保每个 EMQX 节点均可访问存储端点。连接器中的 `127.0.0.1` 指 EMQX 节点或容器自身。
- AWS 环境通过 IAM 控制访问权限。EC2 实例可通过 IMDSv2 获取其 IAM 实例角色的临时凭据。MinIO 本地示例无需 AWS 账号。

## 准备 S3 存储桶

选择已有的 Amazon S3 或兼容服务，或者按以下步骤搭建 MinIO 测试环境。

如果使用 Google Cloud Storage，请通过其 XML API 和 HMAC 凭据配置 S3 互操作，并在目标存储桶中验证所选上传方式。本教程的直接上传和聚合上传示例均在 MinIO 上验证。 [Google Cloud Storage 互操作性文档](https://docs.cloud.google.com/storage/docs/interoperability)

:::: tabs

::: tab Amazon S3

1. 在目标 AWS 区域[创建存储桶](https://docs.aws.amazon.com/AmazonS3/latest/userguide/creating-bucket.html)，保持 **Block Public Access** 启用。
2. 为 EMQX 使用的身份授予[S3 操作权限](https://docs.aws.amazon.com/AmazonS3/latest/userguide/using-with-s3-policy-actions.html)。直接上传需要写入对象，聚合上传还需要分块上传权限。EMQX 6.3.1 的连接器通过列出存储桶检查连通性，聚合 Sink 则通过列出对象检查目标桶。请为写入身份授予相应检查权限，并为验证身份授予对象读取权限。
3. 为连接器配置访问密钥。如果 EMQX 在绑定了获授权 IAM 角色的 EC2 实例上运行，也可将两个密钥字段同时留空，使用实例角色获取凭据。
4. 如果存储桶的 **Object Ownership** 为 **Bucket owner enforced**，请将 Sink 的 **ACL** 留空。按实际的加密配置和存储桶策略授予其他所需权限。

在下文的连接器、Sink 和验证步骤中，使用实际的 AWS 端点、存储桶及凭据替换 MinIO 示例值。

:::

::: tab MinIO

本示例从固定版本的源代码构建 MinIO 和 `mc`，用于一次性本地验证。原有公开二进制文件和镜像下载路径已不可用。关于源码构建的适用范围，参见 [MinIO 安装说明](https://github.com/minio/minio/blob/RELEASE.2025-04-22T22-12-26Z/README.md#install-from-source)。

在宿主机上新建工作目录，下载源码并校验 SHA-256。

```bash
mkdir emqx-s3-lab
cd emqx-s3-lab
curl -fL https://codeload.github.com/minio/minio/tar.gz/refs/tags/RELEASE.2025-04-22T22-12-26Z -o minio.tar.gz
curl -fL https://codeload.github.com/minio/mc/tar.gz/refs/tags/RELEASE.2025-04-16T18-13-26Z -o mc.tar.gz
shasum -a 256 -c - <<'SHA256'
1a63209927b9d1fb239b2a776b7b01d1902eff19379a108f4bc7005edcc0968c  minio.tar.gz
526ec538e7f83e4bfa631788129b08ec85898ca572ce0523ebf9a597946bea27  mc.tar.gz
SHA256
```

确认两项校验都显示 `OK`，再生成 Dockerfile 并构建镜像。

```bash
cat > Dockerfile <<'DOCKERFILE'
FROM golang:1.24.2-alpine AS build
ENV CGO_ENABLED=0 GOTOOLCHAIN=local GOMAXPROCS=4
WORKDIR /src/minio
COPY minio.tar.gz /tmp/minio.tar.gz
RUN tar -xzf /tmp/minio.tar.gz --strip-components=1 -C /src/minio
RUN go build -p 4 -trimpath -o /out/minio .
WORKDIR /src/mc
COPY mc.tar.gz /tmp/mc.tar.gz
RUN tar -xzf /tmp/mc.tar.gz --strip-components=1 -C /src/mc
RUN go build -p 4 -trimpath -o /out/mc .
FROM alpine:3.21.3
COPY --from=build /out/minio /usr/bin/minio
COPY --from=build /out/mc /usr/bin/mc
COPY --from=build /etc/ssl/certs/ca-certificates.crt /etc/ssl/certs/ca-certificates.crt
ENTRYPOINT ["/usr/bin/minio"]
DOCKERFILE
docker build -t docs-b021-minio:2025-04-22 .
```

首次构建需要下载 Go 依赖，可能耗时数分钟。镜像构建完成后，启动不向宿主机映射端口的 MinIO，创建私有存储桶和应用账号。

```bash
docker run -d --name docs-di-minio --network docs-di-lab --network-alias minio -e MINIO_ROOT_USER=minioadmin -e MINIO_ROOT_PASSWORD=emqx-root-local-demo docs-b021-minio:2025-04-22 server /data --console-address :9001
docker exec docs-di-minio mc alias set setup http://127.0.0.1:9000 minioadmin emqx-root-local-demo
docker exec docs-di-minio mc mb setup/docs-di
docker exec docs-di-minio mc admin user add setup emqx emqx-local-demo
```

服务刚启动时可能暂时无法连接，请等待后重试 `mc alias set`。示例密码仅供此隔离测试环境使用。若已创建存储桶和用户，请跳过相应命令。

为应用账号配置访问策略，将对象访问权限限定在 `docs-di`。连接器健康检查需要的 `ListAllMyBuckets` 只允许列出存储桶名称。

```bash
docker exec -i docs-di-minio sh -c 'cat > /tmp/docs-di-policy.json' <<'JSON'
{
  "Version": "2012-10-17",
  "Statement": [
    {"Effect":"Allow","Action":["s3:ListAllMyBuckets"],"Resource":["*"]},
    {"Effect":"Allow","Action":["s3:GetBucketLocation","s3:ListBucket","s3:ListBucketMultipartUploads"],"Resource":["arn:aws:s3:::docs-di"]},
    {"Effect":"Allow","Action":["s3:PutObject","s3:GetObject","s3:AbortMultipartUpload","s3:ListMultipartUploadParts"],"Resource":["arn:aws:s3:::docs-di/*"]}
  ]
}
JSON
docker exec docs-di-minio mc admin policy create setup docs-di-writer /tmp/docs-di-policy.json
docker exec docs-di-minio mc admin policy attach setup docs-di-writer --user emqx
docker exec docs-di-minio mc alias set lab http://127.0.0.1:9000 emqx emqx-local-demo
```

后续使用 `lab` 别名读取测试对象，该别名与 EMQX 使用同一组应用凭据。此账号没有管理员权限或删除对象的权限。

:::

::::

## 创建连接器

1. 在 Dashboard 中进入**集成** > **连接器**。选择 **Amazon S3**，填写以下字段。

   | 字段 | MinIO 示例值 |
   | --- | --- |
   | **连接器名称** | `docs_s3` |
   | **主机** | `minio` |
   | **端口** | `9000` |
   | **访问方式** | `path`（默认） |
   | **访问密钥 ID** | `emqx` |
   | **访问密钥** | `emqx-local-demo` |
   | **启用 TLS** | 本地隔离环境中关闭。 |

   AWS 部署应填写目标存储桶所在区域的端点，例如 `s3.us-east-1.amazonaws.com`，端口设为 `443`，并启用 TLS。**主机**只填写主机名。

2. 点击**测试连接**。如果失败，参阅[排查连接测试失败](../manage-connectors.md#排查连接测试失败)，修正后重试。通过后点击**创建**，返回连接器列表确认状态为已连接。

## 创建规则和 Amazon S3 Sink

1. 进入**集成** > **规则** > **创建**，将**规则 ID**设为 `docs_s3_send`，输入以下 SQL。

   ```sql
   SELECT clientid, timestamp, payload
   FROM "docs/s3"
   ```

2. 点击**添加动作**，选择 **Amazon S3**。将 Sink 命名为 `docs_s3_sink`，选择连接器 `docs_s3`，填写以下字段。

   | 字段 | 值 |
   | --- | --- |
   | **存储桶** | `docs-di` |
   | **ACL** | 点击下拉框的 **×**，清空默认的 **private**。 |
   | **上传方式** | **直接上传** |
   | **对象键** | `direct/${payload.event_id}.json` |
   | **对象内容** | `${payload}` |

   **对象内容**默认使用 `${.}`，写入规则输出的全部字段。本例填写 `${payload}`，仅写入消息体。

   清空 **ACL** 后，对象访问仍由存储桶策略控制。每条测试消息都使用唯一的 `event_id`。存储桶未启用版本控制时，重复使用同一对象键会替换已有对象。单用客户端 ID 和毫秒时间戳仍可能发生冲突。

3. 点击**创建**，确认 Sink 出现在规则的**动作输出**中，再回到规则页面点击**保存**。

## 验证直接上传

在 MQTT 客户端所在的机器上发布两条消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-s3-pub -t docs/s3 -m '{"event_id":"s3-001","temperature":21.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-s3-pub -t docs/s3 -m '{"event_id":"s3-002","temperature":22.5}'
```

:::: tabs

::: tab Amazon S3

在 [Amazon S3 控制台](https://console.aws.amazon.com/s3/) 打开测试存储桶，从 **Objects** 列表中选中 `direct/` 下的两个对象，然后点击 **Download**。也可通过有读取权限的客户端获取对象。

:::

::: tab MinIO

```bash
docker exec docs-di-minio mc cat lab/docs-di/direct/s3-001.json
docker exec docs-di-minio mc cat lab/docs-di/direct/s3-002.json
```

:::

::::

逐一核对对象内容与发布的 JSON 消息体。如果暂时找不到对象，请等待几秒后重试。复测时更换事件标识。

### 验证聚合上传 CSV

保留直接上传规则。新建 ID 为 `docs_s3_csv_send` 的规则，使用以下 SQL 选择 CSV 所需的列。

```sql
SELECT payload.event_id AS event_id, payload.temperature AS temperature,
       clientid, timestamp
FROM "docs/s3-csv"
```

新建名为 `docs_s3_csv_sink` 的 Amazon S3 Sink，复用连接器 `docs_s3`。

| 字段 | 值 |
| --- | --- |
| **存储桶** | `docs-di` |
| **ACL** | 清空默认的 **private**。 |
| **上传方式** | **聚合上传** |
| **对象键** | `csv/${action}/${node}/${datetime.rfc3339utc}_${sequence}.csv` |
| **聚合上传文件格式** | **CSV**（默认） |
| **列排序** | 依次输入 `event_id`、`temperature`、`clientid`、`timestamp`，每输完一项按回车。 |
| **最大记录数** | `2` |
| **时间间隔** | `10` 秒。将默认的 `30` 分钟同时改为数值 `10` 和单位「秒」。 |

创建 Sink 并保存规则。发布以下两条消息。最后一条命令仅用于 MinIO。在 Amazon S3 上运行示例时，请在控制台中查看 `csv/` 前缀下的对象。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-s3-csv-pub -t docs/s3-csv -m '{"event_id":"s3-csv-001","temperature":31.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-s3-csv-pub -t docs/s3-csv -m '{"event_id":"s3-csv-002","temperature":32.5}'
docker exec docs-di-minio mc ls --recursive lab/docs-di/csv/
```

等待达到记录数或时间间隔阈值，再下载新文件。使用 MinIO 时，将以下命令中的 `OBJECT_PATH` 替换为列表返回的对象在桶内的完整路径。

```bash
docker exec docs-di-minio mc cat 'lab/docs-di/OBJECT_PATH'
```

确认 CSV 中包含两个事件标识、对应的温度 `31.5` 和 `32.5`、客户端 ID `docs-s3-csv-pub` 以及近期的毫秒时间戳。两条记录可能跨过时间窗口边界、分到不同文件，请查看本次测试生成的所有文件。

## 高级设置

### 端点、签名区域和存储桶访问方式

使用 AWS PrivateLink 接口端点时，填写其区域或可用区 DNS 名称，例如 `bucket.vpce-0123456789abcdef0-example.s3.us-west-2.vpce.amazonaws.com`。主机名中的 `bucket` 是固定字面量，实际桶名要另填在 Sink 的**存储桶**字段中。

在 6.3 系列中，**签名区域**和 PrivateLink 区域推断从 6.3.3 起可用。该字段控制请求和预签名 URL 所用的签名区域。留空时，EMQX 根据**主机**推断区域，无法推断时使用 `us-east-1`。如果主机名不含区域信息，请填写区域。

**存储桶访问方式**默认为 `path`，将桶名放在请求路径中。`vhost` 则将桶名前置到请求的主机名。填写连接器的**主机**字段时，无需加入桶名。

### 聚合文件设置

聚合上传达到**最大记录数**或**时间间隔**后完成并上传当前文件。聚合对象键中，`${action}`、`${node}`、`${datetime.{format}}` 和 `${sequence}` 分别表示动作、上传节点、聚合起始时间和同一聚合时段内的序号。EMQX 会将缺少的必填占位符追加到对象键后。也可用 `${datetime_until.{format}}` 表示结束时间。起止时间支持 `rfc3339utc`、`rfc3339` 和 `unix`。聚合对象键仅支持这些聚合占位符。

CSV 按指定的**列排序**排列字段，其他 SQL 输出字段按字母顺序排在后面。JSON Lines 每行写入一个 JSON 值。改用其他格式时，请调整对象键后缀并使用支持该格式的读取工具。

| 字段 | 说明 | 默认值 |
| --- | --- | --- |
| **最小分片大小** | 聚合后分块上传前要累积的最小数据量。 | `5 MB` |
| **最大分片大小** | 单个上传分块的大小上限。 | `5 GB` |

### Parquet 格式选项

在 Sink 中选择**聚合上传**，将**聚合上传文件格式**设为 `parquet`，并使用以 `.parquet` 结尾的对象键。使用 Avro Schema 定义文件列，可选择以下任一方式。

- 选择 **Schema Registry 中已添加的 Avro Schema** 时，在 **Schema 名称**中选择已在 [Schema Registry](../data-quality/schema-registry.md) 注册的 [Avro Schema](../data-quality/avro.md)。
- 选择 **Avro Schema 定义**时，在 **Schema 定义**中填写 JSON，例如：

   ```json
   {
     "type": "record",
     "name": "MessageRecord",
     "fields": [
       {"name": "clientid", "type": "string"},
       {"name": "timestamp", "type": "long"},
       {"name": "payload", "type": "string"}
     ]
   }
   ```

请使 Schema 的字段名和类型与规则 SQL 输出一致，否则可能出现序列化错误。压缩方式支持 `snappy`（默认）、`zstd` 和 `none`，其中 `none` 表示禁用压缩。

Parquet 最大行组大小默认为 `128 MB`。EMQX 根据缓冲数据大小的估算值判断何时写出当前行组并开始新的行组。编码后的行组大小可能与估算值不同。增大行组通常可降低查询的元数据开销，减小行组可减少写入时的内存占用。

#### 验证 Parquet 输出

发布一条符合规则和 Schema 的测试消息。达到记录数或时间间隔阈值并完成上传后，下载生成的 `.parquet` 文件。使用支持 Parquet 的工具打开文件，核对列名、类型和测试值。

## 排查未写入的数据

| 现象 | 检查项 |
| --- | --- |
| 连接器未连接 | 检查端点、端口、网络、TLS、凭据和健康检查所需的 `ListAllMyBuckets` 权限。 |
| 规则未匹配 | 检查规则是否启用，发布主题是否为 `docs/s3` 或 `docs/s3-csv`。 |
| 写入被拒绝 | 核对桶名及写入权限。聚合上传还需检查分块上传和列出对象的权限。禁用了 ACL 的存储桶要求 Sink 的 **ACL** 留空。 |
| 找不到直接上传的对象，或对象被替换 | 检查渲染后的对象键，确认测试消息使用不同的 `event_id`。 |
| 找不到 CSV 文件 | 等待达到上传阈值，检查 Sink 错误，再查看 `csv/` 下的所有测试文件。 |
| CSV 或 Parquet 字段不符合预期 | 核对规则选出的列和类型，确认它们与目标格式和 Schema 一致。 |

修正后请发布带有新事件标识的测试消息，再下载新对象验证。

## 清理测试资源

停用 `docs_s3_send` 和已创建的 `docs_s3_csv_send`。等待待处理的上传结束，再移除测试规则和 Sink。确认没有其他动作使用连接器后，再移除 `docs_s3`。

如果不再需要本地 MinIO 容器及其中的数据，请执行：

```bash
docker rm -f -v docs-di-minio
```

该命令会随容器删除测试桶、应用账号、策略和容器中的 CLI 别名。共用的 EMQX 环境可供其他教程使用。结束全部练习后，可以按 [HTTP 教程的清理步骤](../http/send.md#清理)清理。使用 AWS 或共享服务时，只删除本次测试创建且无需保留的对象、凭据或资源。

## 投递与失败处理

MQTT 发布成功、动作处理完成、对象上传和下游读取是不同的验证环节。有关确认时机、重试、重复消息、缓冲和备选动作，请参阅[投递与失败处理](../delivery.md)。
