# Choose File Transfer over MQTT

<span id="file-transfer-over-mqtt"></span>

Use EMQX file transfer to upload a file in segments through an existing MQTT connection, assemble it on the broker, and export it to local disk or S3-compatible storage. Start with [Upload and Verify a File](./quick-start.md).

EMQX defines the file transfer commands at the application layer. You can implement them with a standard MQTT library.

<span id="limitations-of-traditional-methods"></span>

<span id="advantages"></span>

## Decide Whether It Fits Your Application

| Situation | Consider |
| --- | --- |
| The device already has an MQTT stack and needs to upload logs, images, or recordings. | Segmented MQTT uploads can reuse that connection and its authentication and authorization policy. Resource-constrained devices can avoid maintaining a separate HTTP or FTP stack. |
| A device must pause file data while sending higher-priority messages. | Schedule segments in the client to share limited bandwidth with telemetry and control messages. File transfer does not automatically prioritize unrelated application messages. |
| A connection may fail during an upload. | Keep a record of the file ID and segments that EMQX has confirmed it stored. Reconnect with the same effective Client ID and resume before segment expiry to avoid retransmitting confirmed data. |
| The file exceeds the MQTT packet limit (about 256 MB) or a lower deployment limit. | Split it into segments that fit both the client and broker packet limits, allowing for the topic and protocol headers. Total file size remains subject to storage and application constraints. |
| The device already uses HTTP, FTP, or presigned object-store URLs. | MQTT can carry upload events and file references while the existing upload service carries the bytes. Compare network, retry and credential requirements for your deployment. |
| You need live audio or video. | Use the [real-time media services](../emqx-ai/overview.md) for streaming. |

<span id="mqtt-file-transfer-in-emqx"></span>

<span id="features"></span>

## Follow the Upload Lifecycle

1. **Initialize:** subscribe to the default response topic `$file-response/{clientId}` to receive command results. Replace `{clientId}` with the effective Client ID. Then send `init` with a unique file ID and the file metadata.
2. **Upload segments:** publish binary chunks with their byte offsets at QoS 1. Include segment checksums when the client needs per-segment integrity checks.
3. **Finish:** send `fin` with the final size and optionally a whole-file SHA-256 checksum. EMQX assembles the required segments and exports the result.
4. **Verify:** inspect the final command result, list the export, download it, and compare its bytes or checksum with the original.

The transfer identity is the pair **effective MQTT Client ID + file ID**. Reusing only the file ID with a different Client ID starts a different transfer. Bind the Client ID to the authenticated device to prevent another device from taking over the transfer. For details, see [Override Client IDs from Authentication Results](../../guides/access-control/authn/authn.md#override-client-ids-from-authentication-results). If EMQX overrides the Client ID, use the resulting ID for response subscriptions and file queries.

The client can mix synchronous and asynchronous command prefixes within a transfer. For asynchronous completion, a successful PUBACK can mean accepted for processing. Match the response to the command topic and packet identifier to confirm the final result. See [Develop a File Transfer Client](./client.md).

<span id="choose-where-to-store-files"></span>

## Choose Where to Store Exported Files

| Storage | Temporary segments | Completed file | Retrieval |
| --- | --- | --- | --- |
| Local exporter, the default | Broker-local disk | Broker-local export directory | Authenticated EMQX file-download API on the node holding the export. |
| S3 exporter | Broker-local disk | Configured S3-compatible bucket | A returned presigned URL to the object store. Use bucket lifecycle policies for retention. |

S3 export still needs local space for incoming segments. Choose exactly one enabled exporter and provide persistent storage appropriate to the deployment. Local files are not automatically replicated simply because EMQX is clustered. See [Configure File Transfer](./broker.md).

## Check Operational Boundaries

- Enable file transfer explicitly. It is disabled by default.
- Use QoS 1 commands and subscribe to the response topic before uploading. With the feature enabled and matching command prefixes, commands are handled by EMQX rather than forwarded to other subscribers.
- Use a connection without a listener or namespace mountpoint. A mountpoint changes the reserved command topics before file-transfer matching and can make them ordinary messages. A normal PUBACK is then not proof of a file operation.
- Authenticate the device, restrict command publishing and response subscriptions, and protect management downloads. Use TLS for remote connections.
- Keep the original file until final export and integrity verification succeed. Network acknowledgement alone is not evidence of complete file delivery or protection from disk/node loss.
- Manage completed-file retention separately from temporary segment cleanup. The `expire_at` metadata field does not schedule exported-file deletion in this version.

## Next Steps

- [Upload and Verify a File](./quick-start.md)
- [Configure File Transfer](./broker.md)
- [Develop a File Transfer Client](./client.md)
- [File Transfer over MQTT: Transfer Large Payloads via One Protocol with Ease](https://www.emqx.com/en/blog/file-transfer-over-mqtt)
