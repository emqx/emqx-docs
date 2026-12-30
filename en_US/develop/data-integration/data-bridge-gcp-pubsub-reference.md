---
description: "Look up credentials, resource naming, Source fields, attributes, and acknowledgment settings."
---

# Google Cloud Pub/Sub Integration Reference

Look up credentials, resource naming, Source fields, attributes, and acknowledgment settings.

## Authentication

The producer and both consumers support the following authentication methods. Credentials must be usable from every participating EMQX node.

| Method | Prepare | Connector fields |
| --- | --- | --- |
| Service Account JSON | Create a service account and download a JSON key; grant only the required Pub/Sub permissions | Upload the JSON key under **GCP Service Account Credentials** and keep it secret |
| Workload Identity Federation | A workload identity pool/provider, an allowed external identity, service-account impersonation permission, and Pub/Sub access for that service account | GCP Project ID, Project Number, Service Account Email, Workload Identity Pool ID, Workload Identity Provider ID; initial OIDC token Endpoint URI, OAuth Client ID, OAuth Client Secret, and optional Scope |
| Attached Service Account | EMQX on Compute Engine with an attached service account, suitable OAuth access scopes, and IAM permissions | No key upload; EMQX obtains project and token from instance metadata |

For Workload Identity Federation, the supported initial token flow is **OIDC with Client Credentials Grant Type**. Configure the provider's attribute mapping, allowed audience, and impersonation binding before creating the connector. See [Google's WIF setup](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers).

For Microsoft Entra ID, **OAuth Client ID** is the application's client-ID GUID. It is distinct from the resource application ID URI used in a scope such as `api://<resource-application-id>/.default`. Match the issued token's audience to the GCP provider, and match the IAM Subject to the provider's `google.subject` mapping. When that mapping uses `assertion.oid`, use the service principal's Object ID. See [Microsoft's client credentials flow](https://learn.microsoft.com/en-us/entra/identity-platform/v2-oauth2-client-creds-grant-flow).

Attached credentials require metadata access on each Compute Engine node. The `cloud-platform` OAuth scope together with restricted IAM roles is the documented starting point.

The connector's authentication method determines which Google Cloud project EMQX uses to create subscriptions.

- **Service Account JSON**: EMQX uses the `project_id` in the JSON credentials.
- **Workload Identity Federation**: EMQX uses the `gcp_project_id` configured in the connector.
- **Attached Service Account**: EMQX uses the project ID from the Compute Engine instance metadata.

If you enter only a topic name, EMQX resolves it in that project. With the required permissions, you can use a fully qualified path to reference a topic in another project. The subscription remains in the original project.

Starting in EMQX 6.3.3, use **Enable TLS** in the Workload Identity Federation initial token configuration to control TLS for requests to the OIDC token endpoint. TLS and server certificate verification are enabled by default. Supply the issuing CA for a private-CA certificate. Subsequent requests to Google token endpoints verify server certificates using the node-wide outbound CA trust store.

## Message Mappings

Producer **Payload Template** `${payload}` forwards the MQTT payload. An empty template serializes all selected rule fields. Attributes allow templated keys and values; an empty rendered key is omitted. An empty rendered ordering key omits `orderingKey`; an ordering key alone is not an end-to-end ordering guarantee.

| Source field | Meaning |
| --- | --- |
| `attributes` | Optional string key/value attributes |
| `message_id` | ID assigned by Pub/Sub |
| `ordering_key` | Optional ordering key |
| `publish_time` | REST returns a timestamp string. gRPC returns an object with integer `seconds` and `nanos` fields. |
| `topic` | REST returns the topic as configured. gRPC always returns `projects/<project-id>/topics/<topic-name>`. |
| `value` | Optional message data |

`${value}` extracts the message data; `${attributes.h1}` extracts an attribute. Missing template values become empty strings, so include required fields before configuring the Action.

The following examples show how `topic` and `publish_time` differ between REST and gRPC for the same message. Both Sources use the topic `my-iot-core` in project `my-project`.

**REST**

```json
{
  "topic": "my-iot-core",
  "publish_time": "2023-08-18T14:15:18.470Z"
}
```

**gRPC**

```json
{
  "topic": "projects/my-project/topics/my-iot-core",
  "publish_time": {"seconds": 1692368118, "nanos": 470000000}
}
```

### Switching from REST to gRPC

Create a **Google PubSub Consumer (gRPC)** connector and a matching Source, then update the [rule input](data-bridge-gcp-pubsub-receive.md#2-add-the-source-to-a-rule).

**Check your SQL filters and templates**

- `topic`: If a filter uses a short topic name such as `my-iot-core`, change it to the full path `projects/my-project/topics/my-iot-core`.
- `publish_time`: Use `publish_time.seconds` and `publish_time.nanos` to read the seconds and nanoseconds of the timestamp, respectively.
- Republish payload templates that use only `${value}` require no changes.

**Check your subscriptions**

Both consumers derive the subscription ID from the Source name and the short topic name. For example, `pubsub-in` and `my-iot-core` produce `emqx-sub-pubsub-in-my-iot-core`.

- **Same subscription ID**: Within the same Google Cloud project, both consumers share the subscription. Pub/Sub distributes messages between them, so each may receive only a portion of the messages.
- **Different Source names**: EMQX generates different subscription IDs and creates subscriptions as needed. Use a different Source name to test the gRPC consumer independently.

Before switching, check the backlog of the original subscription and decide how to process any remaining messages. Pub/Sub does not automatically transfer unacknowledged messages to a new subscription.

## Advanced Settings

### Connector Advanced Settings

The producer and REST consumer use HTTP. The gRPC consumer, available since EMQX 7.0.0, uses TLS by default. Its connection pool size is hidden in the Dashboard.

| Field Name | Description | Producer and REST Consumer Default | gRPC Consumer Default |
| --- | --- | --- | --- |
| **HTTP Pipelining** | Maximum number of HTTP requests that can be sent without waiting for each response. Set to `1` to wait for a response before sending the next request. | `100` | Not applicable |
| **Connection Pool Size** | Number of connections maintained in the connection pool. | `8` | `1` |
| **Connect Timeout** | Maximum time to establish a connection. | `15` seconds | `10` seconds |
| **Max Inactive** | Maximum time without activity before the HTTP client attempts to reconnect. | `10` seconds | Not applicable |
| **Max Retries** | Maximum number of retries after an error occurs while sending a request. | `2` | Not applicable |
| **Start Timeout** | Maximum time to wait for the connector to become healthy after it is created. | `5` seconds | `5` seconds |
| **Health Check Interval** | Interval between connector health checks. | `15` seconds | `15` seconds |
| **Health Check Timeout** | Maximum time for a health check to return a result. If the timeout expires, the connector is considered disconnected. | `60` seconds | `60` seconds |

### Advanced Settings Shared by the Producer Sink and Consumer Source

**Request TTL** applies to different operations depending on the component.

- **Producer Sink**: The timer starts when the request enters the buffer. The request expires if it receives no response or acknowledgment within this period.
- **REST Source**: Applies to subscription management and acknowledgment requests. Pull requests use **Ack Deadline** instead.
- **gRPC Source**: Applies to subscription creation and updates without limiting the duration of StreamingPull. Even if you set `request_ttl` to `infinity`, these requests still time out after 60 seconds.

| Field Name | Description | Producer Sink Default | REST Source Default | gRPC Source Default |
| --- | --- | --- | --- | --- |
| **Request TTL** | Request timeout for the operations described above. | `45` seconds | `45` seconds | `45` seconds |
| **Health Check Interval** | Interval between Sink or Source health checks. | `15` seconds | `30` seconds | `15` seconds |
| **Health Check Interval Jitter** | Uniform random delay added to the health check interval so that Actions and Sources sharing a connector do not start health checks simultaneously. | `0` milliseconds | `0` milliseconds | `0` milliseconds |
| **Health Check Timeout** | Maximum time for a health check to return a result. If the timeout expires, the Sink or Source is considered disconnected. | `60` seconds | `60` seconds | `60` seconds |

### Advanced Settings Specific to the Producer Sink

The GCP Pub/Sub Producer Sink provides the following additional advanced settings.

| Field Name | Description | Default Value |
| --- | --- | --- |
| **Buffer Pool Size** | Number of buffer worker processes used to store and process data before sending it to GCP Pub/Sub. | `16` |
| **Dispatch Strategy** | Strategy for assigning requests without an explicit pick key to buffer workers. `Per Client ID` keeps requests from the same client on the same worker; `Random` distributes them across workers. | `Per Client ID` |
| **Max Buffer Queue Size** | Maximum amount of data that each buffer worker can hold. | `256` MB |
| **Batch Size** | Maximum number of requests in one batch. Set to `1` to disable batching. | `1` |
| **Query Mode** | Controls whether requests are sent synchronously or asynchronously. In `Async` mode, EMQX continues processing messages without waiting for a response from GCP Pub/Sub. | `Async` |
| **Inflight Window** | When **Query Mode** is `Async`, specifies the maximum number of requests that can be sent without receiving a response. Setting `1` limits concurrency in this layer; configure the Pub/Sub ordering key and downstream consumer separately when ordering is required. | `100` |

### Advanced Settings Specific to the Consumer Source

Both consumers support **Ack Deadline** (`ack_deadline`).

| Field Name | Description | Default Value |
| --- | --- | --- |
| **Ack Deadline** | Approximate time GCP Pub/Sub waits for the Source to acknowledge a delivered message. After the deadline, GCP Pub/Sub may redeliver the message. The supported range is `10` to `600` seconds. | `60` seconds |

### Consumer Flow Control

| Consumer | Setting | What the limit controls | Default |
| --- | --- | --- | --- |
| REST | **Maximum Messages to Pull** (`pull_max_messages`) | Maximum number of messages per Pull request. Pub/Sub may return fewer messages. | `100` |
| gRPC | **Max Outstanding Messages** (`max_outstanding_messages`) | Maximum number of unacknowledged messages on a stream. Pub/Sub pauses delivery at the limit and resumes when the count drops below it. Set to `0` for no limit. | `100` |

<a id="acknowledgment-and-replay"></a>

## Acknowledgment and Redelivery

If Pub/Sub does not receive an acknowledgment within the **Ack Deadline**, it may redeliver the message. An acknowledgment from EMQX does not guarantee that the MQTT subscriber has received the republished message. Check separately that the rule ran successfully, EMQX republished the message, and the subscriber received it.

Ensure that your consumers can handle duplicate messages. Use message IDs or application IDs to verify delivery. See [delivery behavior](delivery.md).

Use the complete [send](data-bridge-gcp-pubsub.md) and [receive](data-bridge-gcp-pubsub-receive.md) tasks for setup and verification.
