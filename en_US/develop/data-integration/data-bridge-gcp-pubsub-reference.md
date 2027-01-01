---
description: "Look up credentials, resource naming, Source fields, attributes, and acknowledgment settings."
---

# Google Cloud Pub/Sub Integration Reference

Look up credentials, resource naming, Source fields, attributes, and acknowledgment settings.

## Authentication

Both connector types offer these methods. Credentials must be usable from every participating EMQX node.

| Method | Prepare | Connector fields |
| --- | --- | --- |
| Service Account JSON | Create a service account and download a JSON key; grant only the required Pub/Sub permissions | Upload **Service Account JSON**; protect the key as a secret |
| Workload Identity Federation | A workload identity pool/provider, an allowed external identity, service-account impersonation permission, and Pub/Sub access for that service account | GCP Project ID, Project Number, Service Account Email, Workload Identity Pool ID, Workload Identity Provider ID; initial OIDC token Endpoint URI, OAuth Client ID, OAuth Client Secret, and optional Scope |
| Attached Service Account | EMQX on Compute Engine with an attached service account, suitable OAuth access scopes, and IAM permissions | No key upload; EMQX obtains project and token from instance metadata |

For Workload Identity Federation, the supported initial token flow is **OIDC with Client Credentials Grant Type**. Configure the provider's attribute mapping, allowed audience, and impersonation binding before creating the connector. See [Google's WIF setup](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers).

For Microsoft Entra ID, **OAuth Client ID** is the application's client-ID GUID. It is distinct from the resource application ID URI used in a scope such as `api://<resource-application-id>/.default`. Match the issued token's audience to the GCP provider, and match the IAM Subject to the provider's `google.subject` mapping. When that mapping uses `assertion.oid`, use the service principal's Object ID. See [Microsoft's client credentials flow](https://learn.microsoft.com/en-us/entra/identity-platform/v2-oauth2-client-creds-grant-flow).

Attached credentials require metadata access on each Compute Engine node. The `cloud-platform` OAuth scope together with restricted IAM roles is the documented starting point. Topic names resolve within the authentication project. A fully qualified topic path can reference another project when permitted; a consumer subscription is still created in the service account's project.

Starting in EMQX 6.3.3, use **Enable TLS** in the Workload Identity Federation initial token configuration to control TLS for requests to the OIDC token endpoint. TLS and server certificate verification are enabled by default. Supply the issuing CA for a private-CA certificate. Subsequent requests to Google token endpoints verify server certificates using the node-wide outbound CA trust store.

## Message Mappings

Producer **Payload Template** `${payload}` forwards the MQTT payload. An empty template serializes all selected rule fields. Attributes allow templated keys and values; an empty rendered key is omitted. An empty rendered ordering key omits `orderingKey`; an ordering key alone is not an end-to-end ordering guarantee.

| Source field | Meaning |
| --- | --- |
| `attributes` | Optional string key/value attributes |
| `message_id` | ID assigned by Pub/Sub |
| `ordering_key` | Optional ordering key |
| `publishing_time` | Publish timestamp from Pub/Sub |
| `topic` | Originating Pub/Sub topic |
| `value` | Optional message data |

`${value}` extracts the message data; `${attributes.h1}` extracts an attribute. Missing template values become empty strings, so include required fields before configuring the Action.

## Advanced Settings

### Connector Advanced Settings

GCP Pub/Sub Producer and Consumer connectors use the same advanced settings.

| Field Name | Description | Default Value |
| --- | --- | --- |
| **HTTP Pipelining** | Maximum number of HTTP requests that can be sent without waiting for each response. Set to `1` to wait for a response before sending the next request. | `100` |
| **Connection Pool Size** | Number of connections maintained in the connection pool. | `8` |
| **Connect Timeout** | Maximum time to wait for an HTTP connection to be established. | `15` seconds |
| **Max Inactive** | Maximum time without activity before the HTTP client attempts to reconnect. | `10` seconds |
| **Max Retries** | Maximum number of retries after an error occurs while sending a request. | `2` |
| **Start Timeout** | Maximum time to wait for the connector to become healthy after it is created. | `5` seconds |
| **Health Check Interval** | Interval between connector health checks. | `15` seconds |
| **Health Check Timeout** | Maximum time for a health check to return a result. If the timeout expires, the connector is considered disconnected. | `60` seconds |

### Advanced Settings Shared by the Producer Sink and Consumer Source

The Producer Sink and Consumer Source share the following advanced settings. Their default **Health Check Interval** values differ.

| Field Name | Description | Producer Sink Default | Consumer Source Default |
| --- | --- | --- | --- |
| **Request TTL** | Maximum time from when a request enters the buffer until it receives a response or acknowledgment. The request expires if it remains buffered or receives no response or acknowledgment within this interval. | `45` seconds | `45` seconds |
| **Health Check Interval** | Interval between Sink or Source health checks. | `15` seconds | `30` seconds |
| **Health Check Interval Jitter** | Uniform random delay added to the health check interval so that Actions and Sources sharing a connector do not start health checks simultaneously. | `0` milliseconds | `0` milliseconds |
| **Health Check Timeout** | Maximum time for a health check to return a result. If the timeout expires, the Sink or Source is considered disconnected. | `60` seconds | `60` seconds |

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

The GCP Pub/Sub Consumer Source provides the following additional advanced setting.

| Field Name | Description | Default Value |
| --- | --- | --- |
| **Ack Deadline** | Approximate time GCP Pub/Sub waits for the Source to acknowledge a delivered message. After the deadline, GCP Pub/Sub may redeliver the message. The supported range is `10` to `600` seconds. | `60` seconds |

## Acknowledgment and Replay

The acknowledgment deadline is the time Pub/Sub allows before a delivered message can be redelivered; it is not an MQTT subscriber receipt deadline. A Source-to-Republish flow has separate Pub/Sub, rule, broker-publish, and subscriber checkpoints. Design consumers to tolerate duplicates and verify with message IDs or application IDs. See [delivery behavior](delivery.md).

Starting in EMQX 6.3.4, the Producer Sink and Consumer Source handle HTTP errors differently:

- **Producer Sink**: EMQX treats HTTP 429, 500, 502, 503, and 504 as recoverable errors and can retry the publish request even if the response body is empty.
- **Consumer Source**: EMQX slows down pull retries after HTTP 429, 500, 502, 503, or 504. After HTTP 403, EMQX rechecks the subscription to detect revoked permissions.

Use the complete [send](data-bridge-gcp-pubsub.md) and [receive](data-bridge-gcp-pubsub-receive.md) tasks for setup and verification.
