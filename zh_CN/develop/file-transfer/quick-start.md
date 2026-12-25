# 上传并验证文件

<span id="快速体验-mqtt-文件传输"></span>

在第 1 至 4 步中，您将通过 MQTT 上传文件。EMQX 组装文件后，默认将其[导出到本地磁盘](./broker.md#将文件导出到本地磁盘)。随后，您将通过 EMQX API 下载文件并与原文件比对。可选示例演示如何[将文件导出到 S3](./broker.md#将文件导出到-s3)。

## 前提条件

参考[快速开始](../../get-started/quick-start.md)准备隔离的测试环境。示例使用 `emqx-ft` 0.1.1、Python 3.12 和 Paho MQTT 1.6.1。

- 准备全新的本地 EMQX 测试实例，使用端口为 1883 的 TCP 监听器，不设置监听器或命名空间挂载点。示例客户端不支持认证或 TLS。如果监听器要求安全连接，请使用合适的 MQTT 客户端库实现[客户端协议](./client.md)。
- 安装 Git、Python 3.12、curl 7.76+、jq、cmp 和 shasum。如需查看导出目录树，请在服务端安装 tree。使用具有管理员角色和 `connections` 权限范围的[全局 API 密钥](../../guides/api-keys.md)，在终端中设置 `EMQX_API_KEY` 和 `EMQX_API_SECRET`。请勿使用 Dashboard 密码。
- 修改前备份配置。以下命令在同一终端中执行。

::: warning 重要提示

命名空间 Dashboard 用户和 API 密钥无法使用文件传输端点列出文件或下载本地存储的文件，无论其角色或权限范围如何。请使用全局 Dashboard 用户身份或全局 API 密钥进行认证。在 S3 存储场景中，只有通过 EMQX 列出文件时需要 EMQX 认证；通过返回的预签名 URL 访问文件由 S3 控制。

:::

在空目录中设置主机端口。如果使用 Docker，请填写映射到主机的端口。

```bash
umask 077
EMQX_BASE_URL='http://127.0.0.1:18083'
MQTT_PORT=1883
```

<span id="上传文件并将其存储在本地磁盘"></span>

## 1. 启用文件传输

在全新的测试实例上保存默认配置并启用文件传输。任一请求失败时，请停止操作。如果配置包含已脱敏的密钥，请勿用此方法备份。

```bash
curl --fail-with-body --silent --show-error \
  --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  "$EMQX_BASE_URL/api/v5/file_transfer" > file-transfer-before.json &&
curl --fail-with-body --silent --show-error \
  --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  --request PUT --header 'Content-Type: application/json' \
  --data '{"enable":true}' \
  "$EMQX_BASE_URL/api/v5/file_transfer"
```

确认 `enable` 为 `true` 且仅启用了本地导出。EMQX 将分片保存在 `<data_dir>/file_transfer/segments` 中。`fin` 成功后，组装好的文件保存在 `<data_dir>/file_transfer/exports` 中。

如果选择通过配置文件启用，请跳过上述 API 请求，在 `etc/emqx.conf` 中添加以下配置并启动或重启实例。

```hocon
file_transfer {
  enable = true
}
```

<span id="准备示例客户端"></span>

## 2. 安装示例客户端

在虚拟环境中安装示例客户端并创建测试文件：

```bash
git clone https://github.com/emqx/emqx-ft.git
cd emqx-ft
git checkout 0a9b85f1c620496cc23033199b3148bd9748716c
python3 -m venv .venv
. .venv/bin/activate
python -m pip install .
echo "EMQX file transfer verification" > test-file.txt
```

示例客户端计算整个文件的 SHA-256 校验和，依次发送 `init`、分片和 `fin`。两种上传方式均使用以下命令行参数：

| 参数             | 含义                                                                   |
| ---------------- | ---------------------------------------------------------------------- |
| `--file`         | 要上传的文件的路径。                                                   |
| `--file-id`      | 上传文件的唯一标识符。                                                 |
| `--segment-size` | 文件的分片大小，以字节为单位，该参数用于将大文件分成较小的段进行上传。 |
| `--client-id`    | 客户端 ID，用于标识进行文件上传操作的客户端。                          |
| `--file-name`    | 上传后的文件名。                                                       |

## 3. 上传文件

上传文件。每次新上传都使用新的文件 ID。示例将分片大小设为 10 字节，以便观察小文件的分片传输。

```bash
emqx-ft --host 127.0.0.1 --port "$MQTT_PORT" --file test-file.txt \
  --file-id file-id-1 --segment-size 10 \
  --client-id client-1 --file-name uploaded-test-file.txt
```

## 4. 下载并比对文件

1. 检查导出结果。示例客户端退出时不会验证最终结果。

   `fin` 成功表示 EMQX 已组装并导出文件。如果数据目录为 `/var/lib/emqx`，可以在服务端查看文件及其清单：

   ```bash
   tree /var/lib/emqx/file_transfer/exports
   ```

   ```text
   .../client-1/file-id-1/uploaded-test-file.txt
   .../client-1/file-id-1/uploaded-test-file.txt.MANIFEST.json
   ```

2. 查询本次传输，核对文件名、大小、时间戳、元数据和下载 URI。如需列出所有导出文件，请省略路径中的客户端 ID 和文件 ID。

   ```bash
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" \
     "$EMQX_BASE_URL/api/v5/file_transfer/files/client-1/file-id-1" > transfer.json
   jq '.files[] | {clientid, fileid, name, size, timestamp, metadata, uri}' transfer.json
   ```

   以下为简化的返回示例。下载时请使用实际响应中的 URI。

   ```json
   {
     "clientid": "client-1",
     "fileid": "file-id-1",
     "name": "uploaded-test-file.txt",
     "size": 32,
     "metadata": {"name": "uploaded-test-file.txt", "checksum": "..."},
     "timestamp": "2026-01-01T00:00:00Z",
     "uri": "/api/v5/file_transfer/file?node=...&fileref=..."
   }
   ```

3. 下载 `uploaded-test-file.txt` 并与原文件比对。使用返回的相对 URI，保留节点和文件引用参数。

   ```bash
   FILE_URI=$(jq -er '.files[0].uri' transfer.json) &&
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" "$EMQX_BASE_URL$FILE_URI" -o downloaded-test-file.txt &&
   cmp test-file.txt downloaded-test-file.txt &&
   shasum -a 256 test-file.txt downloaded-test-file.txt
   ```

   比对成功时，`cmp` 不输出任何内容，退出状态为 `0`，`shasum` 输出的两个 SHA-256 校验和相同。

<span id="上传文件并将其存储在-s3-存储桶"></span>

## （可选）将文件导出到 S3

此测试为可选步骤。先在第一个实例上[恢复原配置](#清理测试环境)，然后停止该实例以释放端口。保持虚拟环境处于激活状态，并保留第 2 步创建的测试文件。使用相同端口启动全新实例，更新 `EMQX_API_KEY` 和 `EMQX_API_SECRET`，然后在 `emqx-ft` 目录中执行上传和下载命令。

在 Amazon S3 或 MinIO 中准备好存储桶。如需列出对象，请配置 [s3cmd](https://github.com/s3tools/s3cmd)。将示例中的端点、存储桶和凭据替换为实际值。仅启用 [S3 导出](./broker.md#将文件导出到-s3)。

如果使用私有 CA，请在每个节点上配置 [TLS 验证](./broker.md#将文件导出到-s3)，并在下载主机上将 `CURL_CA_BUNDLE` 设为 CA 证书路径。

1. 在 `etc/emqx.conf` 中使用以下配置，启动或重启测试实例：

   ```hocon
   file_transfer {
     enable = true
     storage.local.exporter.local.enable = false
     storage.local.exporter.s3 {
       enable = true
       host = "s3.us-east-1.amazonaws.com"
       port = 443
       access_key_id = "<ACCESS_KEY_ID>"
       secret_access_key = "<SECRET_ACCESS_KEY>"
       bucket = "my-bucket"
       transport_options {
         ssl.enable = true
         connect_timeout = 15s
       }
     }
   }
   ```

2. 上传文件。每次新上传都使用新的文件 ID。示例将分片大小设为 10 字节，以便观察小文件的分片传输。

   ```bash
   emqx-ft --host 127.0.0.1 --port "$MQTT_PORT" --file test-file.txt \
     --file-id file-id-2 --segment-size 10 \
     --client-id client-1 --file-name uploaded-test-file.txt
   ```

3. 检查导出结果。示例客户端退出时不会验证最终结果。

   如需确认对象已写入存储桶，请运行：

   ```bash
   s3cmd ls -r s3://my-bucket/client-1/file-id-2/
   ```

4. 查询本次传输。S3 列表不包含 `metadata`。以下命令将预签名 URL 保存在 `transfer.json` 中，不在终端显示。请妥善保管该文件。如需列出所有导出文件，请省略路径中的两个 ID。

   ```bash
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" \
     "$EMQX_BASE_URL/api/v5/file_transfer/files/client-1/file-id-2" > transfer.json
   jq '.files[] | {clientid, fileid, name, size, timestamp}' transfer.json
   ```

   输出示例：

   ```json
   {
     "clientid": "client-1",
     "fileid": "file-id-2",
     "name": "uploaded-test-file.txt",
     "size": 32,
     "timestamp": "2026-01-01T00:00:00Z"
   }
   ```

5. 下载 `uploaded-test-file.txt` 并与原文件比对。直接使用完整的预签名 URL。请妥善保管该 URL，切勿向 S3 发送 EMQX 凭据。

   ```bash
   FILE_URI=$(jq -er '.files[0].uri' transfer.json) &&
   curl -fsS "$FILE_URI" -o downloaded-test-file.txt &&
   cmp test-file.txt downloaded-test-file.txt &&
   shasum -a 256 test-file.txt downloaded-test-file.txt
   ```

   比对成功时，`cmp` 不输出任何内容，退出状态为 `0`，`shasum` 输出的两个 SHA-256 校验和相同。

<span id="排查问题并清理测试数据"></span>

<span id="查不到文件时如何排查"></span>

## 故障排查

| 现象 | 排查方法 |
| --- | --- |
| API 返回 `503` | 确认文件传输已启用且存储可访问。使用 S3 时，检查权限、端点和 TLS 证书信任设置。 |
| 客户端连接成功但查不到文件 | 检查挂载点、实际客户端 ID、命令发布权限和服务端日志。 |
| 文件合并失败 | 检查偏移量、分片是否缺失或过期、文件总大小、校验和及磁盘空间。 |
| 下载失败 | 重新查询文件以获取新的 URI。本地导出请检查节点状态和 API 密钥权限。S3 导出请检查 URL 有效期和 CA 信任设置。 |
| 文件比对失败 | 保留原文件和日志，检查[命令响应](./client.md#响应消息)。排除原因后，使用新的文件 ID 重试。 |

在生产环境中，请先[订阅响应主题](./client.md#读取命令结果)，再发布命令。通过命令主题和报文 ID 匹配响应。

<span id="清理测试环境和后续操作"></span>

## 清理测试环境

切换实例或结束测试前，请恢复当前实例的配置。如果修改了 `etc/emqx.conf`，请还原修改并重启该实例。如果通过 API 启用了本地导出，请在保存 `file-transfer-before.json` 的目录（`emqx-ft` 的上一级目录）中执行以下命令。此命令仅适用于原本地导出实例。

```bash
curl --fail-with-body --silent --show-error \
  --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  --request PUT --header 'Content-Type: application/json' \
  --data-binary @file-transfer-before.json \
  "$EMQX_BASE_URL/api/v5/file_transfer"
```

全部测试结束后，运行 `unset FILE_URI`，清理 `emqx-ft` 目录中的测试文件和 `transfer.json`，然后运行 `deactivate`。关闭文件传输不会删除[已导出的文件](./broker.md#管理已完成的文件)。

确认配置已恢复后，清理备份文件。按照[完整文件管理说明](./broker.md#管理已完成的文件)仅删除本次测试导出的文件。
