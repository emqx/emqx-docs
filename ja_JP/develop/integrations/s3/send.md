---
description: "Upload MQTT payloads as S3 objects, then download and compare their contents. Start with one message per object; use aggregation when you need CSV, JSON Lines, or Parquet files."
---

# Store MQTT Messages in Amazon S3

Upload MQTT payloads as S3 objects, then download and compare their contents. Start with one message per object; use aggregation when you need CSV, JSON Lines, or Parquet files.

**Tested environment:** EMQX Enterprise 6.3.1, MQTTX CLI 1.13.0, and MinIO built from source tag `RELEASE.2025-04-22T22-12-26Z` with `mc` from `RELEASE.2025-04-16T18-13-26Z`, on a macOS ARM64 Docker host. Dashboard configuration delivered two matching JSON objects and two matching CSV rows, downloaded with the application account. This verifies the local S3-compatible flow; it does not verify AWS.

The local walkthrough uses an isolated MinIO service with the Amazon S3 Connector in EMQX Enterprise 6.3.1. This exercises S3-compatible storage. AWS credentials, IAM roles, regional endpoints, and AWS service behavior need a separate check against your AWS environment.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and EMQX Dashboard access. Reuse `docs-di-lab` and `docs-di-emqx` from [the HTTP lab setup](../http/send.md#before-you-begin). If they do not exist, complete only that section, then return here; the HTTP receiver is not required. You can continue from [Elasticsearch](../elasticsearch/send.md) with the same broker.

Use a private test bucket and an application identity with the permissions for the operations below. Every EMQX node must be able to reach the storage endpoint. `127.0.0.1` in a Connector refers to the EMQX node or container, not your computer.

### EMQX Concepts

A [rule](../rules/create.md) selects the message fields. A Connector supplies the storage connection, and its Sink chooses the bucket, object key, and upload format.

### AWS Concepts

For AWS deployments, [IAM](https://docs.aws.amazon.com/IAM/latest/UserGuide/access.html) controls the identity's permissions. An EC2 instance role can supply temporary credentials through [IMDSv2](https://docs.aws.amazon.com/AWSEC2/latest/UserGuide/instance-metadata-security-credentials.html). Neither an EC2 instance nor an AWS account is needed for the local MinIO walkthrough.

## Prepare an S3 Bucket

Choose an existing AWS/S3-compatible service, or prepare the disposable MinIO lab below.

For Google Cloud Storage, use the Cloud Storage XML API and HMAC credentials for S3 interoperability. Verify your chosen upload mode against the target bucket. The direct and aggregated upload examples were tested on MinIO. [Google Cloud Storage interoperability](https://docs.cloud.google.com/storage/docs/interoperability)

:::: tabs

::: tab Amazon S3

1. [Create a bucket](https://docs.aws.amazon.com/AmazonS3/latest/userguide/creating-bucket.html) in your intended AWS Region. Keep Block Public Access enabled.
2. Grant the EMQX identity the required [S3 permissions](https://docs.aws.amazon.com/AmazonS3/latest/userguide/using-with-s3-policy-actions.html). Direct uploads need object writes; aggregated uploads also use multipart upload operations. The EMQX 6.3.1 Connector health check lists buckets, and the aggregated Sink checks its bucket by listing objects. Grant the relevant read checks as well as write permissions. Grant object-read permission to the identity that verifies the result.
3. Supply [access keys](https://docs.aws.amazon.com/IAM/latest/UserGuide/id_credentials_access-keys.html), or, on EC2, attach an [IAM role](https://docs.aws.amazon.com/IAM/latest/UserGuide/id_roles_use_switch-role-ec2.html) and leave the Connector key fields blank to use instance credentials.
4. If the bucket uses the default **Bucket owner enforced** object ownership, [ACLs are disabled](https://docs.aws.amazon.com/AmazonS3/latest/userguide/about-object-ownership.html). Leave the Sink's ACL unset; do not request public access. Add any permissions required by your encryption or bucket policy separately.

Use your bucket and endpoint in place of the local values below. AWS resources can incur charges until removed.

:::

::: tab MinIO

The local lab builds the pinned MinIO and `mc` source releases because the original public binary/image download paths are no longer available. This is a disposable development setup, not a production deployment recommendation. The [official source instructions](https://github.com/minio/minio/blob/RELEASE.2025-04-22T22-12-26Z/README.md#install-from-source) describe this scope.

On your computer, create a new working directory and download the official source archives:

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

Both checks must report `OK`. Save this Dockerfile in that directory:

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

The first build downloads Go dependencies and can take several minutes. Start the service with no published host ports, then create the private bucket and application account:

```bash
docker run -d --name docs-di-minio --network docs-di-lab --network-alias minio -e MINIO_ROOT_USER=minioadmin -e MINIO_ROOT_PASSWORD=emqx-root-local-demo docs-b021-minio:2025-04-22 server /data --console-address :9001
docker exec docs-di-minio mc alias set setup http://127.0.0.1:9000 minioadmin emqx-root-local-demo
docker exec docs-di-minio mc mb setup/docs-di
docker exec docs-di-minio mc admin user add setup emqx emqx-local-demo
```

Wait for startup and repeat the alias command if it initially cannot connect. These passwords are public examples for this isolated lab. Do not rerun bucket/user creation if you already created them.

Create a policy with object access limited to `docs-di`. The additional `ListAllMyBuckets` permission allows the Connector's health check to read bucket names; it does not grant access to other buckets' data.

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

The `lab` alias uses the same application credentials as EMQX for the later read-back checks. The account has no administrator or object-deletion permissions.

:::

::::

## Create a Connector

1. Open **Integration -> Connectors**. On an empty list, select **Amazon S3**; otherwise select **Create -> Amazon S3 -> Next**. Configure:

   | Setting | Local MinIO value |
   | --- | --- |
   | Connector Name | `docs_s3` |
   | Host | `minio` |
   | Port | `9000` |
   | Access Method | **Path** (default) |
   | Access Key ID | `emqx` |
   | Secret Access Key | `emqx-local-demo` |
   | TLS | Disabled inside this disposable lab |

   For AWS, use the endpoint for your bucket's Region, such as `s3.us-east-1.amazonaws.com`, port `443`, TLS enabled, and your AWS identity. Use a host name without a URL scheme. Keep other settings unchanged for this first test.

2. Select **Test Connectivity**, then **Create**. Select **Back to Connector List** in the success dialog and confirm the Connector is connected. This is a connection checkpoint; downloading the object proves the write.

## Create a Rule with Amazon S3 Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `docs_s3_send` and replace the SQL with:

   ```sql
   SELECT clientid, timestamp, payload
   FROM "docs/s3"
   ```

2. Select **Add Action**, choose **Amazon S3** for **Type of Action**, and leave **Action** at **Create Action**. Name the Sink `docs_s3_sink` and select `docs_s3` in **Connectors**. Configure:

   | Setting | Value |
   | --- | --- |
   | Bucket | `docs-di` |
   | ACL | Clear the default **private** value; leave the field unset |
   | Upload Mode | **Direct Upload** |
   | Object Key | `direct/${payload.event_id}.json` |
   | Object Content | `${payload}` |

3. Open the **ACL** dropdown and select its clear (**×**) control. The empty field shows **Select**. Clearing the requested object ACL does not make the bucket public; access remains governed by its policy.

   **Object Content** defaults to `${.}`, which writes all fields in the rule output. This example uses `${payload}` to write the message body.

   Every sample payload supplies a unique `event_id`. Reusing the same key replaces the existing object when bucket versioning is disabled. For your application, choose a key that distinguishes messages; client ID plus a millisecond timestamp can still collide.

4. Select **Create** in the Action form, confirm `docs_s3_sink` appears in **Action Outputs**, then select **Save** on the main rule page. Creating the Sink alone does not save the rule.

## Verify Delivery

Run on your computer:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-s3-pub -t docs/s3 -m '{"event_id":"s3-001","temperature":21.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-s3-pub -t docs/s3 -m '{"event_id":"s3-002","temperature":22.5}'
```

:::: tabs

::: tab Amazon S3

Download the two matching objects from the private bucket using an authorized client or the [S3 console](https://console.aws.amazon.com/s3/).

:::

::: tab MinIO

```bash
docker exec docs-di-minio mc cat lab/docs-di/direct/s3-001.json
docker exec docs-di-minio mc cat lab/docs-di/direct/s3-002.json
```

:::

::::

Compare each downloaded object with its published JSON payload. If an object does not exist yet, wait a few seconds and repeat the read. Use new event IDs for each repeat test.

### Try Aggregated CSV Uploads

Keep the direct-upload rule. Create a separate rule with **ID** `docs_s3_csv_send` and this SQL, which selects flat columns for the CSV file:

```sql
SELECT payload.event_id AS event_id, payload.temperature AS temperature,
       clientid, timestamp
FROM "docs/s3-csv"
```

Add a new Amazon S3 Sink named `docs_s3_csv_sink`, reuse `docs_s3`, and set:

| Setting | Value |
| --- | --- |
| Bucket | `docs-di` |
| ACL | Clear the default **private** value; leave the field unset |
| Upload Mode | **Aggregated Upload** |
| Object Key | `csv/${action}/${node}/${datetime.rfc3339utc}_${sequence}.csv` |
| Aggregation Upload Format | **CSV** (default) |
| Column Order | `event_id`, `temperature`, `clientid`, `timestamp` |
| Max Records | `2` |
| Time Interval | `10`, with **second** selected as the unit |

In **Column Order**, enter each field name and press **Enter** to add it, in the order shown. For **Time Interval**, change both the value and unit from the default `30 minute` to `10 second`.

Create the Sink and select **Save** on the main rule page. Publish the two messages below. Run the last command for MinIO only. On AWS, inspect the objects under `csv/` in the S3 console.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-s3-csv-pub -t docs/s3-csv -m '{"event_id":"s3-csv-001","temperature":31.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-s3-csv-pub -t docs/s3-csv -m '{"event_id":"s3-csv-002","temperature":32.5}'
docker exec docs-di-minio mc ls --recursive lab/docs-di/csv/
```

Wait for the record threshold or time interval, then download the new files. For MinIO, replace `OBJECT_PATH` with the full path of each object within the bucket:

```bash
docker exec docs-di-minio mc cat 'lab/docs-di/OBJECT_PATH'
```

Confirm both event IDs, temperatures `31.5` and `32.5`, client ID `docs-s3-csv-pub`, and recent millisecond timestamps. Records can be split across files at an interval boundary; inspect all files from this test. The CSV header names the columns.

## Advanced Settings

### Endpoint, Signing Region, and Bucket Access

For an AWS PrivateLink interface endpoint, use its Regional or Zonal DNS name, such as `bucket.vpce-0123456789abcdef0-example.s3.us-west-2.vpce.amazonaws.com`. The `bucket` label in the hostname is literal. Enter the actual bucket name separately in the Sink's **Bucket** field.

**Signing Region** overrides the region EMQX uses to sign requests and presigned URLs. In the v6.3 series, this setting and PrivateLink region inference are available starting in 6.3.3. If the setting is empty, EMQX infers the region from **Host** or falls back to `us-east-1`. Specify a region for endpoints whose hostname does not identify it.

**Bucket Access Method** defaults to `path`, which places the bucket name in the request path. With `vhost`, EMQX prepends the bucket name to the endpoint host. Configure **Host** without the bucket name.

Direct Upload stores each rule result in a separate object. Aggregated Upload writes multiple results to a file when **Max Records** or **Time Interval** is reached. Choose production thresholds based on acceptable delay and file sizes.

For aggregated keys, `${action}`, `${node}`, `${datetime.{format}}`, and `${sequence}` distinguish uploads. `${sequence}` numbers successive uploads within an aggregation interval. EMQX appends any missing required placeholders as a path suffix. `${datetime_until.{format}}` represents the aggregation end time. For either timestamp, use `rfc3339utc` for UTC, `rfc3339` for local time, or `unix` for Unix time. Aggregated keys support only the aggregation placeholders listed here.

**Column Order** places selected CSV columns first; other selected SQL fields follow in alphabetical order. **JSON Lines** writes one JSON value per line. **Parquet** requires the schema options below. Changing the format also requires a suitable object-key suffix and a reader that understands the format.

| Field | Purpose | Default |
| --- | --- | --- |
| **Min Part Size** | Minimum chunk size accumulated for multipart uploads after aggregation. | `5 MB` |
| **Max Part Size** | Upper limit for an uploaded part. | `5 GB` |

### Parquet Format Options

In the Sink, select **Aggregated Upload**, set **Aggregation Upload Format** to `parquet`, and use an object key ending in `.parquet`.

#### Parquet Schema (Avro)

This option defines how MQTT message fields are mapped to the columns in the Parquet file. EMQX uses the Apache Avro schema specification to describe the structure of the Parquet data.

You can choose one of the following options:

- **Avro Schema That Lives in Schema Registry**: Use an existing [Avro schema](../data-quality/avro.md) managed in EMQX [Schema Registry](../data-quality/schema-registry.md).

  When this option is chosen, you must also specify a **Schema Name**, which identifies the schema to use for serialization.

  **Use this option if you manage schemas centrally in a registry and want consistent schema evolution across multiple systems.**

- **Avro Schema Defined**: Define the Avro schema directly within EMQX by entering the schema JSON structure in the **Schema Definition** field.

  Example:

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

**Ensure that the field names and data types match the fields returned by your rule SQL. Incorrect or missing fields may cause serialization errors when writing to Parquet.**

#### Parquet Default Compression

This option specifies the compression algorithm applied to Parquet data pages within each row group. Compression helps reduce storage space and can improve I/O efficiency when querying data.

Supported values:

| Value              | Description                                                  |
| ------------------ | ------------------------------------------------------------ |
| `snappy` (default) | A balanced choice offering fast compression and decompression with good compression ratio. Recommended for most cases. |
| `zstd`             | Provides a higher compression ratio with moderate CPU usage. Ideal for large-scale analytical data or long-term storage. |
| `none`             | Disables compression. |

#### Parquet Max Row Group Bytes

EMQX uses the estimated size of buffered data to decide when to flush the current row group and start a new one. The size of the encoded row group can differ from the estimate.

- **Default value:** `128 MB`

Guidelines:

- **Increase the value** to improve read performance for analytical queries, especially when using Athena or Spark.
- **Reduce the value** to limit memory usage during writing or when using small datasets.

**Parquet readers load data at the row group level. Larger row groups typically reduce metadata overhead and improve analytical query performance.**

#### Verify Parquet Output

Publish a test message that matches the rule and Schema. After the record count or time interval triggers an upload, download the generated `.parquet` file. Open it with a Parquet reader and check the column names, types, and test values.

## If the Record Does Not Arrive

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Check the endpoint, network, port, TLS, credentials, and `ListAllMyBuckets` permission used by its health check. |
| Rule does not match | Publish to `docs/s3` for direct upload or `docs/s3-csv` for CSV, and confirm the corresponding rule is enabled. |
| Write is denied | Check the bucket name and object-write policy. Aggregation needs multipart permissions and bucket-list access. Leave ACL unset if the bucket disables ACLs. |
| Direct object is missing or replaced | Check the rendered key and ensure each payload supplies a different `event_id`. Reusing a key can replace an earlier object. |
| CSV has not appeared | Wait for the configured threshold, inspect Sink errors, then check all files under `csv/`. Object creation and Action counters are different checkpoints. |
| CSV or Parquet fields are wrong | Select the expected columns in the rule and match the output schema and data types. A raw JSON payload is not automatically a flat set of CSV columns. |

After correcting the cause, publish new event IDs and download the new objects to confirm recovery.

## Clean Up

Disable `docs_s3_send` and, if created, `docs_s3_csv_send`. Allow pending uploads to finish and inspect their results before deleting the rules and Sinks. Delete `docs_s3` only when no other Action uses it.

For the disposable local service created above, remove the container after you no longer need its objects:

```bash
docker rm -f -v docs-di-minio
```

This removes the bucket, application user, policy, and stored CLI aliases with the container. You can also remove the `emqx-s3-lab` working directory and local image when no longer needed. Keep the shared EMQX broker for other tutorials; follow [the HTTP lab cleanup](../http/send.md#clean-up) when finished.

For a shared or AWS service, remove only objects, credentials, and resources created for this test. Do not delete shared buckets or another application's credentials.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](../delivery.md). MQTT acceptance, Action processing, completed object upload, and downstream reading are separate checkpoints. Plan for retries, duplicate messages, object-key collisions, capacity limits, and recovery. This walkthrough does not exercise network interruptions or production durability.
