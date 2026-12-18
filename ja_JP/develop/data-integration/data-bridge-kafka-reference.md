---
description: "Look up EMQX Kafka authentication, dynamic topics, producer buffers, consumer offsets, and acknowledgment behavior."
---

# Kafka Integration Reference

Look up authentication, message mapping, producer buffers, and consumer offsets without repeating the setup in both directions.

## Scope and Flow

The Producer connector and Sink send rule results to Kafka. The Consumer connector and Source read records from Kafka; a separate Action republishes them to MQTT. These are independent flows with separate credentials and consumer-group behavior.

Use [Send MQTT messages to Kafka](data-bridge-kafka.md) or [Receive Kafka messages in MQTT](data-bridge-kafka-receive.md) for the complete procedure. Check the parameter defaults against your deployment's configuration schema when changing settings.

## Network Requirements

Starting in EMQX 6.3.3, Kafka connectors support IPv6 broker connections and let you select an IP address family.

`bootstrap_hosts` accepts bracketed IPv6 addresses such as `[::1]:9092`, including in comma-separated broker lists. IPv6-only DNS names and IPv6 addresses advertised by brokers are also supported.

Use the connector’s **IP Family** (`socket_opts.ip_family`) setting to select the address family. The default is **Auto** (`auto`). For an IP address, EMQX uses that address family. For a hostname, EMQX tries IPv4 first and falls back to IPv6 if the IPv4 connection fails. Select **IPv4** (`ipv4`) or **IPv6** (`ipv6`) to restrict connections to that address family.

EMQX must reach bootstrap hosts and every broker address advertised in Kafka metadata. Configure Kafka `advertised.listeners` for the network where EMQX runs. A successful bootstrap TCP connection does not validate every partition leader's address. Configure TLS independently from SASL authentication.

## Authentication Method

When creating a Kafka connector in EMQX, you can choose from several authentication methods depending on your Kafka cluster’s security setup:

- **None**: No authentication is required.

- **MSK IAM**: For connecting to Amazon MSK clusters when EMQX is deployed on Amazon EC2 instances.

  This method uses the AWS EC2 instance metadata service to generate authentication tokens based on the IAM policies attached to the instance.

  **Important Notice**

  MSK IAM authentication is supported only when EMQX is running on EC2 instances connecting to MSK clusters, as it relies on the EC2 instance metadata service.

  If you apply host-level egress filtering with `iptables` or `nftables`, do not block `169.254.169.254`. EMQX must reach the instance metadata service to obtain credentials for MSK IAM authentication. The same exception applies to other AWS-based connectors that retrieve credentials from EC2 instance metadata, such as S3, S3 Tables, DynamoDB, and Kinesis. See [Mitigate SSRF with Rule Engine Policy and Firewall Rules](../../guides/cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules).

- **MSK IAM Roles Anywhere**: For connecting to Amazon MSK clusters from environments outside EC2, such as on-premises deployments, by using the AWS IAM Roles Anywhere credential helper.

  With this method, the credential helper process must run in `serve` mode and expose its HTTP API to EMQX. EMQX obtains temporary AWS credentials from this API and uses them to generate SASL/OAUTHBEARER tokens for MSK IAM authentication.

  This method requires:

  - **Roles Anywhere Endpoint**: The endpoint where the AWS IAM Roles Anywhere credential helper serves its API. Enter a full HTTP endpoint with scheme and port, for example, `http://127.0.0.1:9911`.
  - **AWS Region**: The AWS region where the MSK cluster is running.

- **OAuth**: Uses OAuth 2.0–based authentication to connect EMQX to Kafka clusters that support OAuth or OIDC (such as Confluent Cloud or self-managed Kafka with OAuth enabled).

  With this method, EMQX acts as an OAuth 2.0 client and periodically retrieves access tokens from an OAuth authorization server. These tokens are then used to authenticate with the Kafka broker via the SASL/OAUTHBEARER mechanism.

  This method requires:

  - **OAuth Grant Type**: The OAuth 2.0 grant type used to obtain access tokens. (currently, only `client_credentials` is supported).

  - **OAuth Token Endpoint URI**: The token endpoint of the OAuth/OIDC provider. EMQX sends token requests to this endpoint to obtain access tokens.

  - **OAuth Client ID**: The client identifier registered with the OAuth authorization server.

  - **OAuth Client Secret**: The client secret associated with the OAuth client ID. This value is used to authenticate EMQX when requesting tokens.

  - **OAuth Request Scope**: (optional) The scope to include in the token request, if required by the OAuth provider.

  - **SASL Extensions**: (advanced, optional)

  - Additional key-value pairs sent as SASL extensions during authentication. These are required by some Kafka providers (for example, Confluent Cloud) to pass metadata such as:

    - `logicalCluster`
    - `identityPoolId`

    The required extensions and their values depend on the Kafka cluster and OAuth provider configuration. For a complete description of OAuth / OIDC authentication in Confluent Cloud, refer to the [official documentation](https://docs.confluent.io/cloud/current/security/authenticate/workload-identities/identity-providers/oauth/overview.html).
- **Basic Auth**: Uses a username and password for authentication.

  When this method is selected, you must provide:
  - **Mechanism**: Choose from `plain`, `scram_sha_256`, or `scram_sha_512`.
  - **Username** and **Password**: Credentials to authenticate with the Kafka cluster.

- **Kerberos**: Uses Kerberos GSSAPI for authentication.

  This method requires:
  - **Kerberos Principal**: The Kerberos identity used for authentication.
  - **Kerberos Keytab File**: The file path to the keytab used for non-interactive authentication.

  **Important Notice**

  The Kerberos keytab file must be located at the same path on all EMQX nodes, and the EMQX service user must have read permissions for the file.

## Configure the Kafka Producer Client ID <Badge type="tip" text="6.3.4+" />

Set `kafka_client_id` on a Kafka Producer connector to specify the client ID EMQX uses when sending requests to Kafka. In HOCON, use `connectors.kafka_producer.<name>.kafka_client_id`, where `<name>` is the connector name.

The client ID can be up to 32,767 bytes in UTF-8. If the field is omitted or empty, EMQX uses the connector's resource ID. Connectors can share a client ID while keeping separate connections.

## Configure Kafka Dynamic Topics

Starting from EMQX v5.7.2, you can dynamically configure the Kafka topics in the Kafka Producer Sink configuration using the environment variables or variable templates. This section introduces these two use cases in dynamic topic configuration.

### Use Environment Variables

EMQX v5.7.2 introduces a new functionality of dynamically assigning the values retrieved from [environment variables](../../guides/configuration/configuration.md#environment-variables) to a field within messages during the SQL processing phase. This functionality uses the [getenv](rule-sql-builtin-functions.md#system-function) function from the built-in SQL functions of the rule engine to retrieve environment variables from EMQX. The values of the variables are then set into SQL processing results. As an application of this feature, when configuring Kafka topics in Kafka Sink rule actions, you can reference fields from rule output results to set the Kafka topic. The following is a demonstration of this application:

To prevent leakage of other system environment variables, the names of environment variables used by rule engine must have a fixed prefix `EMQXVAR_`. For example, if the variable name read by `getenv` function is `KAFKA_TOPIC`, the environment variable name must be set to `EMQXVAR_KAFKA_TOPIC`.

1. Start Kafka and pre-create a Kafka topic named `testtopic-in`. Use the topic-creation step in the sending task.

2. Start EMQX and configure environment variables. Assuming EMQX is installed via zip, you can directly specify environment variables during startup. For example, set Kafka topic `testtopic-in` as the value of environment variable `EMQXVAR_KAFKA_TOPIC`:

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. Create a connector. Use the connector step in the sending task.

4. Configure a Kafka Sink rule. Enter the following statement in the **SQL Editor**:

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

5. Enable the SQL test. Verify that the environment variable value `testtopic-in` is successfully retrieved.

6. Add an action to the Kafka Producer Sink. Under **Action Outputs** on the right-hand side of the rule, click **Add Action** to proceed.

   - **Connector**: Select the previously created connector `my-kafka`.
   - **Kafka Topic**: Configure using the variable template format `${kafka_topic}` based on the SQL rule output.

7. Complete the remaining settings using [Create the Rule and Sink](data-bridge-kafka.md#create-the-rule-and-sink). Select **Create** in the Action form, then **Save** on the main rule page.

### Use Variable Templates

Except for setting static topic names in the **Kafka Topic** field, you can also generate dynamic topics using variable templates. This enables constructing Kafka topics based on message content, facilitating flexible message processing and distribution. For example, you can specify formats like `device-${payload.device}` in the field to easily send messages from a specific device to topics suffixed with the device ID, such as `device-1`.

For this specific example, ensure that the message payload sent to Kafka contains a `device` key to correctly render the topic. Below is an example payload:

```json
{
    "topic": "t/devices/data",
    "payload": {
        "device": "1",
        "temperature": 25.6,
        "humidity": 60.2
    }
}
```

Failure to include this key will result in topic rendering failure, leading to message drops that cannot be recovered.

You also need to pre-create all resolved topics in Kafka, such as `device-1`, `device-2`, and so on. If the template resolves to a topic name that does not exist in Kafka, messages will also be dropped due to unrecoverable errors.

## Producer Parameters

Fields below are configuration/API names; the Dashboard groups them into Sink and advanced settings. A missing default (—) means this table does not prescribe a value.

| Parameter | Meaning | Default in 6.3.1 |
| --- | --- | --- |
| `buffer` | Configure producer message buffer. Tell Kafka producer how to buffer messages when EMQX has more messages to send than Kafka can keep up, or when Kafka is down. | `—` |
| `compression` | Specify the method of compression. | `no_compression` |
| `kafka_ext_headers` | Provide more key-value pairs for message headers. The key-value pairs here will be combined with the value of kafka_headers field before producing. | `—` |
| `kafka_header_value_encode_mode` | The encoding mode for headers. - `none`: Add only strings are added as header values - `json`: Encode header values as JSON string | `none` |
| `kafka_headers` | Provide a placeholder for message headers. e.g. ${pub_props} Note that the value of the placeholder must be either an object: {"foo": "bar"} or an array of key-value pairs: [{"key": "foo", "value": "bar"}] . | `—` |
| `max_batch_age` | Maximum duration a message may stay in the producer buffer before it is dropped instead of being sent to Kafka. A message batch is dropped only when all of its messages have stayed in the buffer longer than this duration; this applies both to messages still queued (including while the connection is down) and to messages awaiting acknowledgement when the connection is lost. Each dropped message counts towards the dropped.expired metric. When set to infinity , messages never expire (they are retained until sent, or until the buffer overflows). | `infinity` |
| `max_batch_bytes` | Maximum bytes to collect in a Kafka message batch. Most of the Kafka brokers default to a limit of 1 MB batch size. EMQX's default value is less than 1 MB in order to compensate Kafka message encoding overheads (especially when each individual message is very small). When a single message is over the limit, it is still sent (as a single element batch). | `896KB` |
| `max_inflight` | The maximum number of message batches that the producer can send to each partition before it must wait for an acknowledgement. Setting a higher number can enhance throughput. However, value above 1 may lead to potential message reordering risks. | `10` |
| `max_linger_bytes` | Maximum number of bytes a per-partition producer accumulates while waiting before it stops waiting and sends the batch. | `10MB` |
| `max_linger_time` | Maximum duration a per-partition producer waits to accumulate more messages into a larger batch. The default value `0` means no wait (messages are sent as soon as they arrive); it is optimized for messaging latency. If a small delay is acceptable, configuring one is encouraged to help lower the number of requests per second towards Kafka. The wait ends early as soon as a full batch's worth of data has accumulated, so a busy producer is never delayed. When buffering to disk, the wait happens before writing to the buffer; configuring at least `5ms` is advised there to reduce disk IOPS. | `0ms` |
| `max_retries` | Maximum number of times to retry sending a message batch after Kafka responds with a retryable error (for example, when the partition leader has changed). After the initial attempt and this many retries have all failed, the batch is dropped and each of its messages counts towards the failed metric. The retry counter is incremented only when Kafka explicitly responds with an error code; resends triggered by a connection loss do not increment it (those are bounded by max_batch_age ). When set to infinity , retries are unlimited. | `infinity` |
| `message` | Template for rendering a message. | `—` |
| `partition_count_refresh_interval` | The time interval for Kafka producer to discover increased number of partitions. After the number of partitions is increased in Kafka, EMQX will start taking the discovered partitions into account when dispatching messages per partition_strategy . | `60s` |
| `partition_strategy` | Partition strategy is to tell the producer how to dispatch messages to partitions. random : Randomly pick a partition for each message. key_dispatch : Assigns messages to partitions based on a hash of the message key, ensuring consistent partition for messages with the same key. | `random` |
| `partitions_limit` | Limit the number of partitions to produce data for the given topic. The special value `all_partitions` is to utilize all partitions for the topic. Setting this to a value which is greater than the total number of partitions has no effect. | `all_partitions` |
| `query_mode` | Query mode. Optional 'sync' or 'async', default is 'async'. | `async` |
| `reconnect_delay` | Delay before the producer attempts to reconnect to Kafka after a connection loss. While disconnected, messages continue to accumulate in the buffer, subject to the buffer limits and max_batch_age . | `2s` |
| `required_acks` | The acknowledgement criteria for the partition leader. It determines the level of confirmation required from partition replicas before sending an acknowledgement back to the producer. all_isr : Require all in-sync replicas to acknowledge. leader_only : Require only the partition-leader's acknowledgement. none : No need for Kafka to acknowledge at all. | `all_isr` |
| `sync_query_timeout` | This parameter defines the timeout limit for synchronous queries. It applies only when the query mode is configured to 'sync'. | `5s` |
| `topic` | Kafka topic name. Supports templates (e.g.: `t-${payload.t}`). | `—` |

## Producer Buffer

| Parameter | Meaning | Default in 6.3.1 |
| --- | --- | --- |
| `memory_overload_protection` | Applicable when buffer mode is set to memory . EMQX will drop old buffered messages under high memory pressure. The high memory threshold is defined in config sysmon.os.sysmem_high_watermark . NOTE: This config only works on Linux. | `true` |
| `mode` | Message buffer mode. memory : Buffer all messages in memory. The messages will be lost in case of EMQX node restart. disk : Buffer all messages on disk. The messages on disk are able to survive EMQX node restart. hybrid : Buffer message in memory first, when up to certain limit (see segment_bytes config for more information), then start offloading messages to disk. Like memory mode, the messages will be lost in case of EMQX node restart. | `memory` |
| `per_partition_limit` | Number of bytes allowed to buffer for each partition. When this limit is exceeded, older messages will be discarded to make room for new messages to be buffered. | `256MB` |
| `segment_bytes` | Applicable when buffer mode is set to disk or hybrid . This setting specifies the size of each buffer file stored on disk. | `10MB` |

Disk buffering protects data only within its documented storage and restart conditions. It is not a promise that any node loss, disk loss, full buffer, or delivery deadline can be recovered.

## Consumer Parameters

| Parameter | Meaning | Default in 6.3.1 |
| --- | --- | --- |
| `group_id` | Consumer group identifier to be used for this source. If omitted, one based off the source name will be automatically generated. | `—` |
| `key_encoding_mode` | Defines how the key from the Kafka message is encoded before being forwarded via MQTT. none : Uses the key from the Kafka message unchanged. Note: in this case, the key must be a valid UTF-8 string. base64 : Uses base-64 encoding on the received key. | `none` |
| `max_batch_bytes` | Set how many bytes to pull from Kafka in each fetch request. Messages are fetched in batches by the consumer, and if the first record batch in the first non-empty partition of the fetch is larger than this value, the record batch will still be returned to ensure that the consumer can make progress. As such, this is not an absolute maximum. Set `1` for minimal latency. | `896KB` |
| `max_wait_time` | Maximum amount of time that is waited for the Kafka broker to send a fetch response. | `1s` |
| `offset_commit_interval_seconds` | Defines the time interval between two offset commit requests sent for each consumer group. | `5s` |
| `offset_reset_policy` | Defines from which offset a consumer should start fetching when there is no commit history or when the commit history becomes invalid. | `latest` |
| `topic` | Kafka topic to consume from. | `—` |
| `value_encoding_mode` | Defines how the value from the Kafka message is encoded before being forwarded via MQTT. none Uses the value from the Kafka message unchanged. Note: in this case, the value must be a valid UTF-8 string. base64 Uses base-64 encoding on the received value. | `none` |

Consumer records expose `ts_type`, `topic`, `ts`, `event`, `headers`, `key`, `metadata`, `value`, `timestamp`, `offset`, and `node`. Select every field referenced by the Republish template. With encoding `none`, key/value content must be valid UTF-8; use `base64` when needed for binary data.

## Acknowledgment, Replay, and Ordering

- `required_acks` controls the Kafka broker acknowledgment boundary, not downstream consumption.
- A short Request Timeout can trigger reconnection and resend after Kafka accepted a batch but before EMQX saw its acknowledgment.
- `max_retries` counts explicit retryable Kafka error responses. Connection-loss resends are governed by connection recovery and `max_batch_age` instead.
- Partition keys constrain partition selection; they do not establish ordering across all partitions, clients, or topics. Increasing `max_inflight` above 1 can permit reordering.
- Consumer-group committed offsets and reset policy determine where reading resumes. MQTT subscriber receipt is a later, separate checkpoint.

See [shared delivery behavior](delivery.md) before selecting durability and fallback policies.
