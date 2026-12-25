---
title: Develop a File Transfer Client
---

<span id="implement-the-mqtt-file-transfer-protocol"></span><span id="file-transfer-clients-development"></span><span id="file-transfer-client-protocol"></span>

# Develop a File Transfer Client

Use an MQTT client library to build a client that uploads files to EMQX in segments. This guide shows how to publish commands at QoS 1, handle responses, resume interrupted uploads, and verify exported files. To test the broker first, [upload a sample file](./quick-start.md).

<span id="file-transfer-process"></span>

## Prepare the Connection and Transfer Identity

Use a connection without a listener or namespace mountpoint. Bind the effective Client ID to the authenticated device and authorize it to publish commands and subscribe to its own results. EMQX identifies a transfer by the pair of effective Client ID and file ID. Use a nonempty file ID with no `/`, `+`, or `#`. It must occupy one topic level.

Subscribe to `$file-response/{clientId}` before publishing `init`. Wait for the subscription to succeed.

Enable [file transfer](./broker.md) on the broker and use TLS for remote devices. If EMQX overrides the Client ID, use the resulting ID for the response topic and when resuming the upload.

::: warning Incompatible with Listener Mountpoint
File transfer does not work for clients connected through a listener with a [mountpoint](../../guides/configuration/listener.md#mountpoint) configured. EMQX applies the mountpoint before it matches the `$file/` and `$file-async/` command prefixes, so file transfer commands are routed as ordinary messages to the mounted literal topics. Subscriptions to the `$file-response/` response topic are also mounted, so clients do not receive command result messages from EMQX. No error is reported to the client.
:::

The client-side file transfer process is as follows:

1. **Preparation for Transfer**: The client device selects the file to be uploaded and generates a unique `file_id` to identify the transfer session.
2. **Initialize File Transfer**: The client device publishes an `init` command to the `$file/{file_id}/init` topic. The message is in JSON format and contains metadata of the file, such as the file name, size, and checksum.
3. **Segmented File Transfer**: The client transfers the file by consecutively publishing messages to the `$file/{file_id}/{offset}[/{checksum}]` topic. The message content is the data block of the current file segment, with an optional `checksum` field for the data block's checksum.
4. **Completing File Transfer**: The client publishes a `fin` command to the `$file/{file_id}/fin/{file_size}[/{checksum}]` topic, indicating the completion of the file transfer. The message content is empty, the `file_size` parameter indicates the total size of the file, and the `checksum` field is the checksum of the entire file.

Verify the exported file before deleting the source.

![EMQX File Transfer Process](./assets/emqx-ft-flow.jpg)

<span id="file-transfer-commands"></span>

## Choose Synchronous or Asynchronous Commands

Publish each command at QoS 1 with the Retain flag set to `false`. EMQX processes matching commands without forwarding them to other subscribers when file transfer is enabled. You can mix both prefixes in one transfer.

| Prefix | When to proceed |
| --- | --- |
| `$file/` (synchronous) | Wait for the operation result before sending a dependent command. |
| `$file-async/` (asynchronous, since EMQX 5.3.2) | You can send independent commands while waiting for results. Confirm initialization before uploading and all segments before finishing. |

For MQTT 3.1 and 3.1.1, prefer asynchronous commands and [check the response messages](#read-command-results). PUBACK in these versions has no reason code.

Asynchronous commands are useful when assembly takes time. Record each successful segment result. An acknowledgement that a command was accepted does not confirm completion.

<span id="init-command"></span>

## Initialize a Transfer

Initialize the transfer with `init`. The file ID (`file_id`) is part of the topic. The JSON payload contains the file metadata.

- Topic: `$file/{file_id}/init` or `$file-async/{file_id}/init`

- Message Body: A JSON object with the following fields:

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

| Field          | Description                                                  |
| -------------- | ------------------------------------------------------------ |
| `name` | Required nonempty filename of up to 240 UTF-8 bytes. Do not use `.`, `..`, path separators, colons, or nonprintable characters. |
| `size`         | Optional size in bytes. Keep it consistent with the size in `fin`.                                            |
| `checksum`     | SHA-256 checksum of the file (optional). If provided, EMQX will verify the file's checksum. |
| `expire_at` | Optional Unix timestamp in seconds. EMQX stores it as metadata and does not automatically delete the export at that time. |
| `segments_ttl` | Positive integer specifying the segment lifetime in seconds. This value is limited to the range set by `minimum_segments_ttl` and `maximum_segments_ttl`. See [Segment Storage](./broker.md#configure-segment-cleanup). |
| `user_data`    | Optional JSON value for application metadata. |

Only `name` is required in the payload. For example, publish the following JSON to `$file/log-1/init` for a file containing exactly the five bytes `hello` with no trailing newline. The checksum is the SHA-256 digest of those bytes in 64 hexadecimal characters.

```json
{
  "name": "device-log.txt",
  "size": 5,
  "checksum": "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824",
  "segments_ttl": 600,
  "user_data": {"content_type": "text/plain"}
}
```

EMQX escapes client and file IDs in storage paths. The filename must still meet the `name` requirements.

<span id="segment-command"></span>

## Upload Segments

After initialization succeeds, publish the raw bytes `hello` to `$file/log-1/0`. Do not include quotes or a newline. This example has one segment, so its optional SHA-256 checksum is the same as the file checksum. For larger files, start at offset `0` and advance by the number of bytes sent. Keep packets within the client and broker limits. Resend the same bytes at the same offset on retry.

The `segment` command is used to upload a data block of the file.

- Topic: `$file/{file_id}/{offset}[/{checksum}]` or `$file-async/{file_id}/{offset}[/{checksum}]`
- Message Body: Binary data of the file block.

| Field      | Description                                                  |
| ---------- | ------------------------------------------------------------ |
| `file_id`  | Unique identifier for the file transfer session.             |
| `offset`   | Starting offset (in bytes) of the file block, calculated from the beginning of the file. |
| `checksum` | Optional SHA-256 checksum of the file block.                  |

Allow room for the topic and protocol headers when sizing segments. Check the client’s available memory as well as the broker’s packet size limit.

<span id="fin-command"></span>

## Finish and Verify the Export

After the segment succeeds, publish an empty payload to `$file/log-1/fin/5`. EMQX uses the checksum from `init`. Wait for the final result, then [download and verify the file](./quick-start.md).

The `fin` command is used to complete the file transfer session.

- Topic: `$file/{file_id}/fin/{file_size}[/{checksum}]` or `$file-async/{file_id}/fin/{file_size}[/{checksum}]`
- Message Body: Empty message body.

| Field       | Description                                                  |
| ----------- | ------------------------------------------------------------ |
| `file_id`   | Unique identifier for the file transfer session.             |
| `file_size` | Total size of the file (in bytes).                           |
| `checksum`  | Optional SHA-256 checksum of the entire file. If specified, it takes precedence over the `checksum` field provided in the `init` command. |

When EMQX receives `fin`, it checks that all required segments are present, assembles the file, and verifies the checksum if provided. It reports success only after export completes. If any step fails, EMQX returns an error.

A successful `fin` confirms export at that time. It does not guarantee replication or protection against node failure. [List and download the export](./broker.md#manage-completed-files) before removing the source.

<span id="retrieve-command-execution-results"></span>

## Read Command Results

Use MQTT 5 PUBACK and the command response together. Acknowledging an asynchronous command can precede completion.

### Response Messages

Match the original command topic and packet identifier. Account for QoS 1 duplicates and packet identifier reuse. With MQTT 5 you can specify a Response Topic and Correlation Data. Subscribe to that topic first. EMQX returns the correlation data with its response.

- Default topic for both command modes: `$file-response/{clientId}`, where `clientId` is the effective Client ID.
- Message: A JSON object containing the response result.

Example:

```json
{
  "vsn": "0.1",
  "topic": "$file-async/log-1/init",
  "packet_id": 1,
  "reason_code": 0,
  "reason_description": "success"
}
```

| Field                | Description                                                  |
| -------------------- | ------------------------------------------------------------ |
| `vsn`                | Version of the response message format                       |
| `topic`              | The command topic being responded to, e.g., `$file-async/somefileid/init` |
| `packet_id`          | MQTT message ID of the command being responded to            |
| `reason_code`        | Execution result code for the command. For details, see [Reason Codes](#interpret-reason-codes) |
| `reason_description` | Description of the execution result                          |

EMQX publishes results at QoS 1. Restrict the choice of response topics to destinations the client is authorized to use.

<span id="puback-reason-codes"></span>

### Interpret Reason Codes

| Result | Action |
| --- | --- |
| Synchronous MQTT 5 PUBACK `0x00` | The command succeeded. Only a successful `fin` confirms export. |
| Asynchronous MQTT 5 PUBACK `0x00` | The command was accepted. Wait for the final response. |
| `0x80` (unspecified error) | Check `reason_description` and broker logs. Resolve the cause before retrying. |
| MQTT 3.x PUBACK | Check the response topic for the outcome. |

An immediate error can reject an asynchronous command. Other MQTT codes such as `0x10`, `0x83`, and `0x97` do not instruct the client to resend all segments, cancel, or pause a file transfer.

<span id="considerations"></span>

## Resume or Recover a Transfer

Keep the original file and a record of successful commands. Limit retries and add a delay between attempts.

| Problem | Recovery |
| --- | --- |
| Upload paused or disconnected | Reconnect with the same Client ID and file ID, resubscribe, and resend unconfirmed commands or segments before they expire. |
| Segment checksum mismatch | Recalculate the checksum and resend only that segment. |
| Incomplete assembly | Supply the missing byte ranges and retry `fin`. |
| Whole-file checksum mismatch | Check offsets, raw bytes, size, and checksum. Use a new file ID for different content. |
| Lost `fin` response | Assembly and export may take time. You can send independent commands while waiting. Retry `fin` with the same identity and verify the export even if EMQX reports success immediately. |
| Expired or lost segments | Restart from the original with a new file ID. |

Do not rely on `abort` to delete data. See [segment cleanup](./broker.md#configure-segment-cleanup).

<span id="client-code-examples"></span>

## Client Implementation Examples

Explore file transfer client code examples in various languages and client libraries:

- [C - Paho](https://github.com/emqx/MQTT-Client-Examples/blob/master/mqtt-client-C-paho/emqx_file_transfer.c)
- [Python3 - Paho](https://github.com/emqx/MQTT-Client-Examples/blob/master/mqtt-client-Python3/file_transfer.py)
- [Java - Paho](https://github.com/emqx/MQTT-Client-Examples/blob/master/mqtt-client-Java/src/main/java/io/emqx/mqtt/MqttFileTransferSample.java)
- [Golang - Paho](https://github.com/emqx/MQTT-Client-Examples/pull/110/files#diff-ea542153b4dd7109626626beff78b699ed649f9a7c05af362e5d67cce0866a94)
- [Node.js - MQTT.js](https://github.com/emqx/MQTT-Client-Examples/blob/master/mqtt-client-Node.js/emqx-file-transfer.js)

Check dependency versions and adapt authentication, TLS, and result handling to your deployment. Test checksum failures, reconnects, incomplete assembly, duplicate commands, and byte-for-byte download verification.
