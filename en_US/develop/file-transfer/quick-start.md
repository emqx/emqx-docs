# Upload and Verify a File

<span id="quick-start-with-mqtt-file-transfer"></span>

In steps 1–4, you upload a file over MQTT. EMQX assembles the file and [exports it to local disk](./broker.md#export-files-to-local-disk) by default. You then download the file through the EMQX API and compare it with the original. You can also try [exporting files to S3](./broker.md#export-files-to-s3).

## Before You Begin

Use an isolated instance from the [Quick Start](../../get-started/quick-start.md). The example uses `emqx-ft` 0.1.1 with Python 3.12 and Paho MQTT 1.6.1.

- Use a fresh local EMQX instance with a TCP listener on port 1883 and no listener or namespace mountpoint. The example client does not support authentication or TLS. For a secured listener, implement the [client protocol](./client.md) with a suitable MQTT library.
- Install Git, Python 3.12, curl 7.76+, jq, cmp, and shasum. The optional directory listing requires tree on the broker host. Set `EMQX_API_KEY` and `EMQX_API_SECRET` in your shell using a [global API key](../../guides/api-keys.md) with the administrator role and `connections` scope to configure file transfer and list and download files. Do not use your Dashboard password.
- Save your configuration before changing it. Use the same shell throughout.

::: warning Important Notice

Namespaced Dashboard users and API keys cannot use File Transfer endpoints to list files or download locally stored files, regardless of role or scope. Authenticate as a global Dashboard user or with a global API key. For S3 storage, EMQX authentication is required only to list files; S3 controls access through the returned presigned URL.

:::

In a new working directory, set the host ports. For Docker, use the published ports.

```bash
umask 077
EMQX_BASE_URL='http://127.0.0.1:18083'
MQTT_PORT=1883
```

<span id="upload-a-file-and-store-it-on-local-disk"></span>

## 1. Enable File Transfer

On a fresh test instance, save the default settings and enable file transfer. Stop if either request fails. Do not use this backup procedure for a configuration with masked secrets.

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

Check that `enable` is `true` and only local export is enabled. EMQX stores segments in `<data_dir>/file_transfer/segments` and exports the assembled file to `<data_dir>/file_transfer/exports` when `fin` succeeds.

Alternatively, skip the API requests, add the following to `etc/emqx.conf`, and start or restart the instance.

```hocon
file_transfer {
  enable = true
}
```

<span id="prepare-the-example-client"></span>

## 2. Install the Example Client

Install the example client in a virtual environment and create a small file:

```bash
git clone https://github.com/emqx/emqx-ft.git
cd emqx-ft
git checkout 0a9b85f1c620496cc23033199b3148bd9748716c
python3 -m venv .venv
. .venv/bin/activate
python -m pip install .
echo "EMQX file transfer verification" > test-file.txt
```

The client calculates a whole-file SHA-256 checksum and sends `init`, the segments, and `fin`. Both examples use these options:

| Parameter        | Description                                                  |
| ---------------- | ------------------------------------------------------------ |
| `--file`         | The path of the file to be uploaded.                         |
| `--file-id`      | The unique identifier for the file being uploaded.           |
| `--segment-size` | The segment size of the file, in bytes. This parameter is used to divide a large file into smaller segments for uploading. |
| `--client-id`    | The client ID, used to identify the client performing the file upload operation. |
| `--file-name`    | The name of the file after uploading.                        |

## 3. Upload the File

Upload the file. Use a new file ID for each new upload. The 10-byte segments let you observe multiple commands for a small file.

```bash
emqx-ft --host 127.0.0.1 --port "$MQTT_PORT" --file test-file.txt \
  --file-id file-id-1 --segment-size 10 \
  --client-id client-1 --file-name uploaded-test-file.txt
```

## 4. Download and Compare

1. Check the export. The example client exits without verifying the final result.

   A successful `fin` means EMQX has assembled and exported the file. If the data directory is `/var/lib/emqx`, you can inspect the file and its manifest on the broker:

   ```bash
   tree /var/lib/emqx/file_transfer/exports
   ```

   ```text
   .../client-1/file-id-1/uploaded-test-file.txt
   .../client-1/file-id-1/uploaded-test-file.txt.MANIFEST.json
   ```

2. List this transfer. Check the name, size, timestamp, metadata, and download URI. To list all exports, omit the client and file IDs from the path.

   ```bash
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" \
     "$EMQX_BASE_URL/api/v5/file_transfer/files/client-1/file-id-1" > transfer.json
   jq '.files[] | {clientid, fileid, name, size, timestamp, metadata, uri}' transfer.json
   ```

   Example entry (abbreviated). Always use the actual URI from the response.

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

3. Download `uploaded-test-file.txt` and compare it with the original. Use the returned relative URI, including the node and file reference.

   ```bash
   FILE_URI=$(jq -er '.files[0].uri' transfer.json) &&
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" "$EMQX_BASE_URL$FILE_URI" -o downloaded-test-file.txt &&
   cmp test-file.txt downloaded-test-file.txt &&
   shasum -a 256 test-file.txt downloaded-test-file.txt
   ```

   On success, `cmp` exits silently with status `0` and `shasum` prints the same SHA-256 digest for both files.

<span id="upload-a-file-and-store-it-on-s3-buckets"></span>

## (Optional) Export the File to S3

For this optional test, [restore the original configuration](#clean-up-the-test-environment) on the first instance, then stop it to free the ports. Keep the virtual environment active and the test file from step 2. Start a fresh instance on the same ports, update `EMQX_API_KEY` and `EMQX_API_SECRET`, and run the upload and download commands from the `emqx-ft` directory.

Use an existing bucket in Amazon S3 or MinIO. Configure [s3cmd](https://github.com/s3tools/s3cmd) for the optional object listing. Replace the sample endpoint, bucket, and credentials with your own. Enable only the [S3 exporter](./broker.md#export-files-to-s3).

For a private CA, apply the [TLS settings](./broker.md#export-files-to-s3) on each node and set `CURL_CA_BUNDLE` to the CA certificate path on the download host.

1. Apply this configuration in `etc/emqx.conf` and start or restart the test instance:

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

2. Upload the file. Use a new file ID for each new upload. The 10-byte segments let you observe multiple commands for a small file.

   ```bash
   emqx-ft --host 127.0.0.1 --port "$MQTT_PORT" --file test-file.txt \
     --file-id file-id-2 --segment-size 10 \
     --client-id client-1 --file-name uploaded-test-file.txt
   ```

3. Check the export. The example client exits without verifying the final result.

   Optionally, check for the object in your bucket:

   ```bash
   s3cmd ls -r s3://my-bucket/client-1/file-id-2/
   ```

4. List this transfer. The S3 listing omits `metadata`. The command saves the presigned URL in `transfer.json` but excludes it from the output. Keep this file private. Omit both IDs from the path to list all exports.

   ```bash
   curl -fsS -u "$EMQX_API_KEY:$EMQX_API_SECRET" \
     "$EMQX_BASE_URL/api/v5/file_transfer/files/client-1/file-id-2" > transfer.json
   jq '.files[] | {clientid, fileid, name, size, timestamp}' transfer.json
   ```

   Example output:

   ```json
   {
     "clientid": "client-1",
     "fileid": "file-id-2",
     "name": "uploaded-test-file.txt",
     "size": 32,
     "timestamp": "2026-01-01T00:00:00Z"
   }
   ```

5. Download `uploaded-test-file.txt` and compare it with the original. Use the full presigned URL directly. Keep it private and never send EMQX credentials to S3.

   ```bash
   FILE_URI=$(jq -er '.files[0].uri' transfer.json) &&
   curl -fsS "$FILE_URI" -o downloaded-test-file.txt &&
   cmp test-file.txt downloaded-test-file.txt &&
   shasum -a 256 test-file.txt downloaded-test-file.txt
   ```

   On success, `cmp` exits silently with status `0` and `shasum` prints the same SHA-256 digest for both files.

<span id="troubleshoot-and-clean-up"></span>

<span id="if-the-result-is-missing"></span>

## Troubleshooting

| Symptom | What to check |
| --- | --- |
| The API returns `503` | Check that file transfer is enabled and the storage is accessible. For S3, check permissions, the endpoint, and TLS trust. |
| The client connects but no file appears | Check mountpoints, the effective Client ID, command permissions, and broker logs. |
| Assembly fails | Check offsets, missing or expired segments, total size, checksums, and disk space. |
| Download fails | List the file again for a fresh URI. For local exports, check node availability and API key permissions. For S3, check the URL lifetime and CA trust. |
| The files differ | Keep the source and logs. Inspect the [command results](./client.md#response-messages), correct the cause, and retry with a new file ID. |

In production, [subscribe to results](./client.md#read-command-results) before publishing. Match each response to the command topic and packet ID.

<span id="clean-up-and-continue"></span>

## Clean Up the Test Environment

Restore each instance before switching or finishing. If you edited `etc/emqx.conf`, revert your changes and restart that instance. If you enabled local export through the API, run the following command only against the original instance, from the parent directory of `emqx-ft` where you saved `file-transfer-before.json`.

```bash
curl --fail-with-body --silent --show-error \
  --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  --request PUT --header 'Content-Type: application/json' \
  --data-binary @file-transfer-before.json \
  "$EMQX_BASE_URL/api/v5/file_transfer"
```

After all tests, run `unset FILE_URI`, remove the test files and `transfer.json` from `emqx-ft`, and run `deactivate`. Disabling file transfer does not delete [exported files](./broker.md#manage-completed-files).

Remove the backup after verifying the restored configuration. Follow the [storage retention procedure](./broker.md#manage-completed-files) to delete only your test exports.
