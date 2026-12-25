---
title: Configure File Transfer
---

<span id="configure-file-transfer-storage-and-retention"></span><span id="configure-file-transfer-server-side-settings"></span>

# Configure File Transfer

You can enable and configure file transfer through the [Dashboard](#enable-and-configure-file-transfer-via-dashboard), the configuration file, or the REST API. This guide explains how to configure temporary segment storage, choose where to export completed files, and manage file retention.

Before changing paths or exporters, finish or pause uploads and save the current settings.

## Choose Storage and Access

<span id="configure-file-export"></span>

When file transfer is enabled, EMQX exports completed files to local disk by default. Only one exporter can be active at a time. To use S3, disable local export.

Each participating node also needs writable, persistent space for temporary segments. Allow for concurrent uploads, interrupted transfers, and the interval between cleanup runs.

| Choose | When to use it | How to retrieve files |
| --- | --- | --- |
| [Local disk](#export-files-to-local-disk) | The exporting node has persistent storage. Cluster membership alone does not replicate exports. | Use the EMQX download API. |
| [S3](#export-files-to-s3) | An object store manages availability and retention. | Use the presigned URL returned by EMQX. |

Changing exporters does not move existing files. Keep access to the original storage. See [Manage Exported Files](#manage-completed-files).

## Enable and Configure File Transfer

<span id="enable-file-transfer"></span>

### Configuration File

File transfer is disabled by default. To enable it in your configuration file, add the following block:

```hocon
file_transfer {
  enable = true
}
```

With this configuration, EMQX will default to storing segment files in the `<data_dir>/file_transfer/segments` directory and enable local disk export, exporting merged files to the `<data_dir>/file_transfer/exports` directory.

### REST API

Save the current settings with `GET /api/v5/file_transfer`, apply changes with `PUT /api/v5/file_transfer`, then read the settings back and [verify an upload](./quick-start.md). Check [configuration precedence](../../guides/configuration/configuration.md) when combining runtime and file settings.

### Enable and Configure File Transfer via Dashboard
1. In the Dashboard, go to **Management** → **File Transfer**.
2. Turn on **Enable**.
3. Choose local or S3 storage in [General Settings](#general-settings) and review the [Advanced Settings](#advanced-settings).
4. Click **Save Changes**.

<img src="./assets/file-transfer-enable.png" alt="file-transfer-enable" style="zoom:67%;" />

#### General Settings
You can configure the following general settings:

- **Init Timeout**: Time allowed for `init` to store metadata. Defaults to `10s`.
- **Segments Root Directory**: The directory path where temporary segments of uploaded files are stored. It's essential to choose an absolute path, preferably located on a disk with high I/O performance. This ensures efficient handling of file segments, especially under heavy load.
- **File Storage**: Select the method for exporting the files. The options include `Local Storage` and `S3 Storage`. When `S3 Storage` is selected, additional configurations are required:
  - **Host**: Enter the S3 endpoint hostname without the bucket name.
  - **Port**: The port used to connect to the S3 service, for example, `443`, indicating a secure HTTPS connection.
  - **Signing Region** (EMQX 6.2.4 and later): Set the region if EMQX cannot infer it from **Host** or you need to override it.
  - **Bucket Access Method**: Choose `path` (default) or `vhost`. See [S3 and Transport Settings](#s3-and-transport-settings) for endpoint examples, region selection, and bucket addressing.
  - **Access Key ID** and **Secret Access Key**: Credentials required for accessing the S3 bucket. These should be securely stored.
  - **Bucket**: The name of the S3 bucket where files are stored, for example, `my-bucket`.
  - **Enable TLS**: Determine whether to use TLS (Transport Layer Security) for secure file transfers. For more information, see [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access).
- **Files Root Directory**: Specify the root directory for file storage, which needs to be an absolute path. This directory is used for storing assembled files when `Local Storage` is selected as the file storage method.

#### Advanced Settings
Based on the file storage methods you have configured in the general settings, there are different advanced settings for configuration.

##### Local Storage
If you select to export the files to the local storage, you can configure the following advanced settings.

| Field Names           | Descriptions                                                 | Default |
| --------------------- | ------------------------------------------------------------ | ------------------ |
| Store Segment Timeout | Time to store a segment. | 5m |
| Assemble Timeout | Time to assemble and export a file. | 5m |
| Storage GC Interval   | Sets the interval for the garbage collection process to run in the file storage system. This process helps in managing storage space by removing unnecessary data. | `1` hour           |
| Maximum Segments TTL | Upper bound for incomplete transfers. | 24h |
| Minimum Segments TTL | Lower bound for incomplete transfers. | 5m |

##### S3 Storage
S3 uses the [local segment settings](#local-storage) and the following additional settings. Set the maximum part size to at least the minimum part size.

| Field Names       | Descriptions                                                 | Default |
| ----------------- | ------------------------------------------------------------ | ------------------ |
| URL Expire Time   (`url_expire_time`) | Determines the duration for which the generated URL for accessing the uploaded file on S3 is valid. Once expired, the URL can no longer be used to access the file. | `1h` |
| Minimum Part Size (`min_part_size`) | Specifies the minimum size of each part when a file is uploaded in multiple parts to S3. Smaller part sizes can increase the upload frequency but might be useful for handling large files in environments with less stable connections. | `5 MiB`             |
| Maximum Part Size (`max_part_size`) | Defines the maximum size limit for each part in a multi-part upload to S3. Larger parts mean fewer upload operations, which can be efficient for high-bandwidth environments but might consume more memory. | `5 GiB` |
| ACL               (`acl`) | Access Control List (ACL) specifies the permissions for the uploaded objects to the S3 bucket. Different ACL options offer varying levels of access control:<br />`private`: Only the owner has full access.<br />`public_read`: Everyone has read access.<br />`public_read_write`: Everyone has read and write access.<br />`authenticated_read`: Only authenticated users have read access.<br />`bucket_owner_read`: Bucket owner has read access.<br />`bucket_owner_full_control`: Bucket owner has full control. | -                  |
| IPV6 Probe        (`transport_options.ipv6_probe`) | Determines whether to check for IPv6 connectivity. Enabling this can be beneficial if your network supports IPv6, ensuring compatibility and potentially better performance. | `false` |
| Connect Timeout   (`transport_options.connect_timeout`) | The maximum time allowed for establishing a connection to the S3 server. If the connection takes longer than this duration, it times out. This setting ensures timely responses from the server. | `15s` |
| Pool Type         (`transport_options.pool_type`) | Specifies the type of connection pool used for managing S3 connections:<br />`random`: Randomly selects a connection.<br />`hash`: Uses a hash function to select a connection. This choice can affect the performance and reliability of connections to S3. | `random`           |
| Pool Size         (`transport_options.pool_size`) | Defines the size of the connection pool for S3 connections. A larger pool can handle more concurrent connections but consumes more resources. | `8`                |
| HTTP Pipelining (`transport_options.enable_pipelining`) | The `enable_pipelining` setting has been deprecated since 5.8.2. | - |
| HTTP Headers      (`transport_options.headers`) | Allows the addition of custom HTTP headers for S3 requests. This can be used to pass additional information or control parameters to the S3 service. Click **Add** to specify Key-Value pairs. | -                  |
| Max Retries        (`transport_options.max_retries`) | Specifies the maximum number of retry attempts for an S3 request in case of errors. Increasing this value can improve reliability at the cost of potential delays. | `2` |
| Request Timeout   (`transport_options.request_timeout`) | The maximum time allowed for an S3 request to complete. If a request takes longer, it times out. | -                  |

<span id="configure-segment-storage"></span>

## Configure Segment Cleanup

Even with S3 export, each participating node needs writable local disk space for segments. Use persistent storage sized for concurrent and interrupted uploads.

EMQX cleans up segments after export. For incomplete transfers, EMQX limits the requested `segments_ttl` to the configured range and uses the maximum if omitted. Cleanup is periodic, so expiry does not imply immediate deletion.

```hocon
file_transfer {
  # Enable file transfer feature
  enable = true

  # Segment storage configuration
  storage.local.segments = {
    # Segment storage directory, preferably set on high I/O performance disks.
    root = "/var/lib/emqx/file_transfer/segments"

    # Scheduled cleaning of expired segment files
    gc {
      # Cleaning interval
      interval = "1h"
      minimum_segments_ttl = "5m"
      maximum_segments_ttl = "24h"
    }
  }
}
```

You need to set a reasonable configuration based on the expected file size, concurrent transmissions, and the available disk space.

| Setting under `storage.local.segments` | Default | Purpose |
| --- | --- | --- |
| `root` | `<data_dir>/file_transfer/segments` | Stores incoming data. |
| `gc.interval` | `1h` | Time between cleanup runs. |
| `gc.minimum_segments_ttl` | `5m` | Minimum lifetime for incomplete transfers. |
| `gc.maximum_segments_ttl` | `24h` | Upper bound and fallback when `segments_ttl` is omitted. |

Use an absolute `root` path on the host or inside the container for metadata, segments, and temporary assembly data. Resume before cleanup removes required segments. Otherwise, restart with a new file ID.

<span id="file-export-to-local-disk"></span>

<span id="configure-the-local-exporter"></span>

## Export Files to Local Disk

Set `storage.local.exporter.local.root` to a directory on persistent storage. Manage retention separately. The `expire_at` metadata field does not delete exports.

```hocon
file_transfer {
  # Enable file transfer feature
  enable = true

  # Segment storage configuration
  # ...

  # Enable local disk file export
  storage.local.exporter.local {
    enable = true
    # Export file storage directory, preferably set on high I/O performance disks.
    root = "/var/lib/emqx/file_transfer/exports"
  }
}
```

<span id="file-export-to-s3-bucket"></span>

<span id="configure-the-s3-exporter"></span>

## Export Files to S3

Create the bucket first. Grant EMQX access to upload, list, and retrieve objects. Place the [secret file](../../guides/configuration/secret-from-file.md) on every node.

The following configuration disables local export and sends completed files to S3. EMQX still stores temporary segments on local disk.

```hocon
file_transfer {
  # Enable file transfer feature
  enable = true

  # Segment storage configuration
  # ...

  storage.local.exporter.local.enable = false
  storage.local.exporter.s3 {
    enable = true

    host = "s3.us-east-1.amazonaws.com"
    port = 443

    # Optional signing region. If omitted, EMQX infers it from the host.
    region = "us-east-1"

    # Access the bucket by request path or virtual host. The default is path.
    access_method = path

    # Credentials for accessing S3
    access_key_id = "<ACCESS_KEY_ID>"
    secret_access_key = "file:///run/secrets/emqx-s3-secret"

    # Export file storage bucket
    bucket = "my-bucket"

    # Shared URL expiration time
    # EMQX generates a temporary shared URL for clients to download files directly from S3. This parameter specifies the expiration time of the file download URL returned by the EMQX API. After expiration, the URL becomes unavailable, although the actual file remains in S3.
    #url_expire_time = "1h"

    # Settings for the underlying HTTP(S) connection with S3, allowing secure file upload and connection pool management.
    transport_options {
      ssl.enable = true
      connect_timeout = 15s
    }
  }
}
```

For an endpoint signed by a private CA, use the following settings inside `storage.local.exporter.s3.transport_options`. Install the CA certificate at the specified path on every EMQX node. The endpoint hostname must match the server certificate. The download client must also trust this CA.

```hocon
ssl.enable = true
ssl.verify = verify_peer
ssl.cacertfile = "/opt/emqx/etc/ca.crt"
```

### S3 and Transport Settings

Configure the following settings under `file_transfer.storage.local.exporter.s3`.

| Setting | Description | Default |
| --- | --- | --- |
| `host` | S3 endpoint hostname without the bucket name. | Required |
| `region` | Signing region for S3 upload requests and presigned download URLs. An explicit value overrides the inferred region. Available since EMQX 6.2.4. | Inferred from `host` if omitted or empty. Falls back to `us-east-1` if inference fails. |
| `access_method` | `path` places the bucket name in the request path. `vhost` prepends it to `host`. | `path` |

**Endpoint examples**

- **Standard AWS Regional endpoint**: Use `s3.{region}.amazonaws.com`, for example, `s3.us-east-1.amazonaws.com`.
- **Amazon S3 interface endpoint (AWS PrivateLink)**: Use the Regional or Zonal DNS name, for example, `bucket.vpce-0123456789abcdef0-example.s3.us-west-2.vpce.amazonaws.com`. Keep the literal `bucket` prefix.

**Configuration notes**

- Specify the actual bucket name in `bucket` for both addressing methods.
- EMQX can infer the region from both endpoint formats above. Set `region` explicitly if the hostname lacks a region identifier, as with some custom domains.
- S3 multipart uploads use part sizes from 5 MiB to 5 GiB. Set the MQTT segment size separately.
- Choose an ACL compatible with the bucket policy. Objects can remain private when clients use presigned download URLs.

See [S3 Storage](#s3-storage) for additional settings and their defaults.

<span id="configure-mqtt-transfer-settings"></span>

## Set Command Timeouts

Defaults are `10s` for initialization and `5m` each for segment storage and assembly. This example shortens the last two timeouts. Allow enough time for storage latency and S3 uploads.

```hocon
file_transfer {
    enable = true
    init_timeout = "10s"
    store_segment_timeout = "10s"
    assemble_timeout = "60s"
}
```

- `init_timeout`: Timeout for initialization operation.
- `store_segment_timeout`: Timeout for storing file segments.
- `assemble_timeout`: Timeout for file assembly.

Check the [command result](./client.md#interpret-reason-codes) for `0x80` (`RC_UNSPECIFIED_ERROR`) on timeout. An asynchronous PUBACK can precede the failure.

<span id="manage-exported-files"></span>

## Manage Completed Files

Use the API to list and download files. Move or delete files through the filesystem or object store. There is no API to delete an export.

### Plan File Retention
| Data | When it is removed |
| --- | --- |
| Temporary segments | EMQX can remove segments after assembly. For unfinished transfers, periodic cleanup uses the segment modification times and the effective TTL. The minimum TTL does not guarantee retention after assembly. |
| Local exports | Manage the file and its manifest together on the exporting node. Segment cleanup does not remove them. |
| S3 objects | Use the bucket lifecycle policy or delete objects with S3 tools. Expiration of a download URL only ends access through that URL. |

Keep the original until you verify the download. Neither disabling file transfer nor setting `expire_at` schedules deletion of completed exports.

### Manage Exported Files via REST API
Use a [global API key](../../guides/api-keys.md) with the required role and `connections` scope. See the [REST API](../../guides/api.md).

| Operation | Endpoint |
| --- | --- |
| Read or update configuration | `GET` or `PUT /api/v5/file_transfer` |
| List exports | `GET /api/v5/file_transfer/files`. Use `limit` and pass the returned `cursor` as `following` for the next page. |
| Find a transfer | `GET /api/v5/file_transfer/files/{clientid}/{fileid}`. URL-encode each ID. |
| Download | Follow the returned `uri`. Keep the node and file reference for local downloads. Never send EMQX credentials to a presigned S3 URL. |

::: warning Important Notice

The File Transfer store is global and is not namespace-aware. Namespaced Dashboard users and API keys cannot use File Transfer endpoints to list files or download locally stored files, regardless of role or scope. Authenticate as a global Dashboard user or with a global API key. The `/file_transfer` configuration endpoint is not affected.

:::

<span id="manually-manage-disk-exported-files"></span>

### Local File Layout

Keep the file and its `.MANIFEST.json` sidecar together. Moving them can invalidate existing download URIs. Do not remove segments during active uploads.

If you need to manage exported files directly on the disk, such as moving files, or using your FTP or HTTP service for download, you can refer to the following instructions for file storage locations.

To address file name conflicts and excessive numbers of files in a single directory, EMQX uses a bucket storage scheme for saving exported files. The working principle of the scheme is as follows:

- EMQX computes a SHA-1 hash of the serialized transfer identity (Client ID and file ID) and encodes it in hexadecimal.
- Store the file in a 6-level directory structure, each defined as follows:
  1. The first two hexadecimal characters of the hash as the first-level directory name;
  2. The next two hexadecimal characters as the second-level directory name;
  3. The remaining hash as the third-level directory name;
  4. Escaped client ID;
  5. Escaped file ID;
  6. The file name from the metadata as the last layer.

For example, an exported file might be stored in a directory structure like this:  `AB/CD/EF01.../{clientid}/{file_id}/{filename}`.

<span id="manually-manage-s3-bucket-exported-files"></span>

### S3 Object Layout and Retention

Use bucket lifecycle policies for retention. URL expiry does not delete the object. List the file again to obtain a fresh URL.

Use an S3 client or the S3 REST API to download or delete objects. The object key is `{clientid}/{file_id}/{filename}`. EMQX escapes the client ID and file ID and uses the filename from the metadata.

::: tip

For more about using S3 client tools or REST API, refer to the following resources:

- [Amazon S3](https://aws.amazon.com/s3/?nc1=h_ls) and its [User Guide](https://docs.aws.amazon.com/AmazonS3/latest/userguide/Welcome.html)
- [MinIO Object Storage System](https://min.io/)

:::

<span id="verify-storage-changes"></span>

## Verify Changes and Recover

[Upload a test file](./quick-start.md) with a new file ID. Wait for the final result, list the export, and compare the downloaded bytes with the original. Check broker logs and API status.

If the upload fails, check directory permissions, disk space, missing offsets, segment expiry, checksums, S3 access, endpoint addressing, TLS trust, and timeouts. If necessary, restore the saved settings without deleting files or segments. Recover existing exports from their original storage.
