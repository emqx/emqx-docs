---
title: 开发文件传输客户端
---

<span id="实现-mqtt-文件传输协议"></span><span id="文件传输客户端开发"></span><span id="文件传输客户端协议"></span>

# 开发文件传输客户端

本文介绍如何使用 MQTT 客户端库开发一个支持向 EMQX 分片上传文件的客户端。您将学习如何以 QoS 1 发布命令、处理响应、在传输中断后续传，以及验证导出的文件。您可以先[上传测试文件](./quick-start.md)验证服务端配置。

<span id="文件传输流程"></span>

## 准备连接和传输标识

使用未配置监听器或命名空间挂载点的连接。将实际客户端 ID 绑定到已认证的设备，并授权设备发布命令和订阅自己的响应主题。EMQX 通过实际客户端 ID 和文件 ID 的组合识别一次传输。文件 ID 不能为空，只能占用一个主题层级，不能包含 `/`、`+` 或 `#`。

订阅默认响应主题 `$file-response/{clientId}`，接收文件传输命令的执行结果。确认订阅成功后，再发布 `init` 命令。

在服务端启用[文件传输](./broker.md)，远程设备请使用 TLS。如果 EMQX 覆盖了客户端 ID，请使用覆盖后的 ID 订阅响应主题和续传文件。

::: warning 与监听器挂载点不兼容
对于通过带有[挂载点](../../guides/configuration/listener.md#挂载点-mountpoint)的监听器连接的客户端，文件传输不生效。EMQX 会先应用挂载点，再匹配 `$file/` 和 `$file-async/` 命令前缀，因此文件传输命令会作为普通消息路由到挂载后的字面主题。对 `$file-response/` 响应主题的订阅也会被添加挂载点，因此客户端无法收到 EMQX 发出的命令结果消息。此过程不会向客户端报告任何错误。
:::

客户端侧文件传输流程如下：

1. **传输前准备**：客户端设备选择要上传的文件，并生成一个唯一的`file_id`，用于标识传输会话。
2. **初始化文件传输**：客户端设备向 `$file/{file_id}/init` 主题发布 `init` 命令。消息内容为 JSON 格式，包含文件的元数据，例如文件名、大小和校验和。
3. **分片文件传输**：客户端通过连续发布消息到 `$file/{file_id}/{offset}[/{checksum}]` 主题来传输文件。消息内容为当前分片的文件数据块，可选的 `checksum` 字段为数据块的校验和。
4. **完成文件传输**：客户端向 `$file/{file_id}/fin/{file_size}[/{checksum}]` 主题发布 `fin` 命令，表示文件传输完成。消息内容为空，`file_size` 参数表示文件的总大小，而 `checksum` 字段为整个文件的校验和。

每个步骤中传输命令详细介绍及注意事项请参照下文。

![EMQX 文件传输流程](./assets/emqx-ft-flow.jpg)

<span id="文件传输命令"></span>

## 选择同步或异步命令

发布每条命令时，使用 QoS 1 并将 Retain 标志设为 `false`。启用文件传输后，EMQX 会直接处理匹配的命令，不会将其转发给其他订阅者。一次传输可以混用两种前缀。

| 前缀 | 何时发送下一条命令 |
| --- | --- |
| `$file/`（同步） | 等待操作完成后再发送依赖该结果的命令。 |
| `$file-async/`（异步，EMQX 5.3.2 起支持） | 等待结果时可以发送相互独立的命令。初始化成功后再上传分片，所有分片存储成功后再结束传输。 |

MQTT 3.1 和 3.1.1 的 PUBACK 不含原因代码，建议使用异步命令并通过[响应消息获取执行结果](#读取命令结果)。

文件组装耗时较长时，可使用异步命令。请记录每个分片的成功结果。命令已受理并不表示操作已完成。

<span id="init-命令"></span>

## 初始化传输

使用 `init` 初始化传输。文件 ID（`file_id`）是主题中的参数，JSON 消息体包含文件元数据。

- 主题：`$file/{file_id}/init` 或 `$file-async/{file_id}/init`

- 消息体：一个带有以下字段的 JSON 对象：

  ```text
  {
    "name": "{name}",
    "size": {size},
    "checksum": "{checksum}",
    "expire_at": {expire_at},
    "segments_ttl": {segments_ttl},
    "user_data": {user_data}
  }
  ```

| 字段           | 描述                                                                                                                                                 |
| -------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------- |
| `name` | 必填。文件名不能为空，UTF-8 编码后最多为 240 字节。不能使用 `.`、`..`，也不能包含路径分隔符、冒号或不可打印字符。 |
| `size`         | 可选，单位为字节。请与 `fin` 中的文件大小保持一致。                                                                                                                                         |
| `checksum`     | 文件的 SHA-256 校验和（可选），如果提供，EMQX 将验证文件的校验和。                                                                                   |
| `expire_at` | 可选，单位为秒的 Unix 时间戳。EMQX 将其作为元数据保存，不会在该时间自动删除导出文件。 |
| `segments_ttl` | 文件分片的有效期（正整数，单位为秒）。此值被限定在 `minimum_segments_ttl` 和 `maximum_segments_ttl` 参数设置的范围内。详见[分片存储](./broker.md#配置分片清理)。 |
| `user_data`    | 可选，用于存储应用元数据的 JSON 值。                                                                                               |

消息体中只有 `name` 为必填字段。例如，文件仅包含 `hello` 这 5 个字节，末尾不带换行符。向 `$file/log-1/init` 发布以下 JSON，其中校验和是这 5 个字节的 SHA-256 摘要，以 64 个十六进制字符表示。

```json
{
  "name": "device-log.txt",
  "size": 5,
  "checksum": "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824",
  "segments_ttl": 600,
  "user_data": {"content_type": "text/plain"}
}
```

EMQX 会对存储路径中的客户端 ID 和文件 ID 进行转义。文件名仍须满足 `name` 的要求。

<span id="segment-命令"></span>

## 上传分片

初始化成功后，向 `$file/log-1/0` 发布原始字节 `hello`，不要包含引号或换行符。本例只有一个分片，因此可选的分片 SHA-256 校验和与文件校验和相同。对于较大的文件，偏移量从 `0` 开始，按已发送的字节数递增。报文大小须满足客户端和服务端限制。重试时，在相同偏移量发送相同的字节。

`segment` 命令用于上传文件的一个数据块。

- 主题：`$file/{file_id}/{offset}[/{checksum}]` 或 `$file-async/{file_id}/{offset}[/{checksum}]`

- 消息体：文件块的二进制数据。

| 字段       | 描述                                                         |
| ---------- | ------------------------------------------------------------ |
| `file_id`  | 文件传输会话的唯一标识符。                                   |
| `offset`   | 文件块应写入的起始偏移量（以字节为单位），从文件的开头计算。 |
| `checksum` | 可选，文件块的 SHA-256 校验和。                               |

确定分片大小时，请为主题和协议头预留空间，并考虑客户端可用内存和服务端报文大小限制。

<span id="fin-命令"></span>

## 完成传输并验证导出文件

分片存储成功后，向 `$file/log-1/fin/5` 发布空消息体。EMQX 使用 `init` 中的校验和。等待最终结果，然后[下载并验证文件](./quick-start.md)。

`fin` 命令用于完成文件传输会话。

- 主题：`$file/{file_id}/fin/{file_size}[/{checksum}]` 或 `$file-async/{file_id}/fin/{file_size}[/{checksum}]`

- 消息体：空消息体。

| 字段        | 描述                                                                                           |
| ----------- | ---------------------------------------------------------------------------------------------- |
| `file_id`   | 文件传输会话的唯一标识符。                                                                     |
| `file_size` | 文件的总大小（以字节为单位）。                                                                 |
| `checksum`  | 可选，整个文件的 SHA-256 校验和。如果指定此值，它将优先于 `init` 命令中提供的 `checksum` 字段。 |

收到 `fin` 后，EMQX 检查所需分片是否齐全，组装文件，并在提供了校验和时进行校验。文件导出完成后，EMQX 才会返回成功结果。任一步骤失败，EMQX 都会返回错误。

`fin` 成功仅表示本次导出已完成，不能保证文件已有副本或在节点故障后仍然可用。删除原文件前，请[查询并下载导出文件](./broker.md#管理已完成的文件)进行验证。

<span id="获取命令执行结果"></span>

## 读取命令结果

使用 MQTT 5 时，请结合 PUBACK 和命令响应判断执行结果。异步命令可能在操作完成前就收到确认。

### 响应消息

使用原命令的主题和报文标识符匹配响应，注意 QoS 1 重复投递和标识符复用。使用 MQTT 5 时，可以指定响应主题（Response Topic）和关联数据（Correlation Data）。请先订阅该主题。EMQX 会在响应中返回相同的关联数据。

- 同步和异步命令的默认响应主题：`$file-response/{clientId}`，其中 `clientId` 为实际客户端 ID。
- 消息：包含响应结果的 JSON 对象。

示例:

```json
{
  "vsn": "0.1",
  "topic": "$file-async/log-1/init",
  "packet_id": 1,
  "reason_code": 0,
  "reason_description": "success"
}
```

| 字段                 | 描述                                                             |
| -------------------- | ---------------------------------------------------------------- |
| `vsn`                | 响应消息格式版本                                                 |
| `topic`              | 响应的命令主题，例如 `$file-async/somefileid/init`               |
| `packet_id`          | 响应的命令消息 MQTT 消息 ID                                      |
| `reason_code`        | 命令的执行结果代码。详细信息请参阅[原因代码](#解读原因代码) |
| `reason_description` | 命令的执行结果描述                                               |

EMQX 以 QoS 1 发布结果。请将响应主题限制在客户端获准使用的范围内。

<span id="puback-原因代码"></span>

### 解读原因代码

| 结果 | 处理方式 |
| --- | --- |
| MQTT 5 同步命令的 PUBACK 为 `0x00` | 该命令成功。只有 `fin` 成功才表示文件已导出。 |
| MQTT 5 异步命令的 PUBACK 为 `0x00` | 已接受命令，请等待最终响应。 |
| `0x80`（未指定的错误） | 检查 `reason_description` 和服务端日志，排除原因后再重试。 |
| MQTT 3.x 的 PUBACK | 通过响应主题确认执行结果。 |

异步命令也可能因即时错误而被拒绝。不要将其他 MQTT 原因代码（如 `0x10`、`0x83`、`0x97`）解读为重传全部分片、取消或暂停文件传输的指令。

<span id="注意事项"></span>

## 续传和故障恢复

保留原文件并记录成功的命令。限制重试次数，并在两次重试之间留出间隔。

| 问题 | 恢复方法 |
| --- | --- |
| 主动暂停或断线 | 恢复连接时使用相同的客户端 ID 和文件 ID，重新订阅响应主题，在分片过期前重发未确认的命令或分片。 |
| 分片校验和不匹配 | 重新计算校验和，仅重传该分片。 |
| 分片不完整 | 补齐缺失的字节范围后重试 `fin`。 |
| 整个文件的校验和不匹配 | 检查偏移量、原始字节、大小和校验和。如果文件内容变更，请使用新的文件 ID。 |
| 未收到 `fin` 响应 | 合并和导出可能耗时较长，等待期间可发送独立命令。使用相同的传输标识重试 `fin`，即使 EMQX 立即返回成功，也要验证导出文件。 |
| 分片已过期或丢失 | 使用新的文件 ID 从原文件重新上传。 |

不要依赖 `abort` 删除数据。请参见[分片清理配置](./broker.md#配置分片清理)。

<span id="客户端代码示例"></span>

## 客户端实现示例

以下是不同语言和客户端库的文件传输客户端代码示例：

- [C - Paho](https://github.com/emqx/MQTT-Client-Examples/blob/master/mqtt-client-C-paho/emqx_file_transfer.c)
- [Python3 - Paho](https://github.com/emqx/MQTT-Client-Examples/blob/master/mqtt-client-Python3/file_transfer.py)
- [Java - Paho](https://github.com/emqx/MQTT-Client-Examples/blob/master/mqtt-client-Java/src/main/java/io/emqx/mqtt/MqttFileTransferSample.java)
- [Golang - Paho](https://github.com/emqx/MQTT-Client-Examples/pull/110/files#diff-ea542153b4dd7109626626beff78b699ed649f9a7c05af362e5d67cce0866a94)
- [Node.js - MQTT.js](https://github.com/emqx/MQTT-Client-Examples/blob/master/mqtt-client-Node.js/emqx-file-transfer.js)

检查依赖版本，并根据部署环境调整认证、TLS 和结果处理方式。请测试校验失败、断线续传、分片不完整和重复命令等情况，并逐字节验证下载结果。
