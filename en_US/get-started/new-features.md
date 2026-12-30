---
description: This section lists the new features introduced in EMQX 5.2 and later.
---

# New Features

This page highlights major new features supported in the current release. Note that it does not list every feature provided by EMQX.

## EMQX 6.x Series

### Security Profiles

EMQX 6.3 introduces node-wide security profiles for choosing between backward-compatible defaults and stricter, secure-by-default behavior.

#### Feature Highlights

- **Legacy Compatibility**: The default `legacy` profile preserves the default behavior of earlier EMQX versions.
- **Hardened Defaults**: The `hardened` profile strengthens listener exposure, authentication, authorization, delayed publishing, extensions, and Dashboard access.
- **Cluster Consistency**: View each node's active profile and detect profile differences across the cluster.

Select the profile at startup with `EMQX_SECURITY_PROFILE`. Use the same profile on every node and restart nodes to apply a change. Learn more in [Security Profiles](../guides/access-control/security-profile.md).

### Feature Gates

EMQX 6.3 introduces deployment-time feature gates for starting only the optional capabilities a deployment needs.

#### Feature Highlights

- **Preset or Custom Selection**: Use `FULL`, `ESSENTIAL`, or an explicit feature list through `EMQX_FEATURES`.
- **Automatic Dependencies**: EMQX enables the required dependencies for selected features.
- **Reduced Footprint**: `ESSENTIAL` starts the core MQTT broker and access-control capabilities without optional feature applications.
- **Consistent Deployment**: Feature selection is resolved at startup and should be the same on every cluster node.

Learn more in [Feature Gates](./deploy/feature-gates.md).

### Enhanced Observability

EMQX 6.3 expands operational visibility for MQTT traffic, client sessions, and external observability platforms.

#### Feature Highlights

- **Topic Metrics v2**: Create named metric collections with wildcard topic filters, namespace isolation, REST API management, and Prometheus export.
- **Session Buffer Insights**: Track buffered payload bytes, warn when a session crosses a configured threshold, and identify the largest sessions with `emqx ctl session-top`.
- **Dynatrace Integration**: Export OpenTelemetry traces and logs to Dynatrace using OAuth2 token authentication.

Learn more in [Topic Metrics](../guides/observability/topic-metrics.md), [Production Monitoring Best Practices](../guides/observability/monitoring-best-practices.md), and [Dynatrace Integration](../guides/observability/opentelemetry/dynatrace.md).

### Subscription Filters

EMQX 6.2 introduces Subscription Filters for MQTT 5.0 clients. Subscribers append a filter condition to the topic filter after `?`. Publishers do not include the condition in the topic; they use regular topic names and provide the values to evaluate through MQTT 5.0 User Properties. EMQX delivers a message only when both the topic and condition match.

For example, the subscription `sensor/+/temperature?location=roomA&value>25` matches a message published to `sensor/1/temperature` with the User Properties `location=roomA` and `value=26`.

#### Feature Highlights

- **Deliver Only Matching Messages**: Match the message topic first, then evaluate the condition against its User Properties.
- **Flexible Expressions**: Use equality and numeric comparison operators, and combine multiple conditions with `&`.
- **Reduced Network and Client Load**: Prevent messages that do not match the subscriber's criteria from being delivered to the client.
- **Backward-Compatible Opt-In**: Control the feature with `mqtt.subscription_message_filter`. The feature is disabled by default, and when disabled, EMQX treats `?` as part of the topic filter.
- **Built-In Observability**: Filter mismatches are reported through the `delivery.dropped` event with reason `subscription_filter` and counted by the `delivery.dropped.filter` metric.

Learn more in the [Subscription Filters documentation](../develop/subscription-filter/subscription-filter-concept.md).

### MQTT Streams

::: warning Important Notice
MQTT Streams is currently a Beta feature. Its functionality and interfaces may undergo significant changes.
:::

MQTT Streams introduce a persistent, replayable streaming model to EMQX, extending MQTT’s real-time publish/subscribe paradigm with durable message storage and consumer-controlled replay.

Unlike traditional MQTT delivery, which is transient and depends on subscriber availability, MQTT Streams continuously capture messages matching a topic filter into a named persistent stream. Each stream is identified by a unique name and managed independently of its topic filter.

Consumers subscribe using the `$stream/<name>` or `$stream/<name>/<topic_filter>` format. The replay starting point is specified through the MQTT 5 subscription property `stream-offset`, allowing clients to replay historical messages from a chosen position (for example, a specific timestamp, `earliest`, or `latest`).

This allows EMQX to natively support historical message replay, event tracing, and state recovery based on stored messages, without requiring external streaming systems.

#### Feature Highlights

- **Durable Message Streams**: Persist MQTT messages into explicitly named streams with configurable retention policies.
- **Offset-Based Replay**: Consumers control replay position using the `stream-offset` subscription property.
- **Regular and Last-Value Streams**: Support both full event streams and, when Last-Value semantics are enabled, compacted streams that retain only the latest message per key.
- **Per-Key Ordering**: Messages sharing the same stream key are delivered in strict publish order.
- **MQTT-Native Design**: Requires no changes to existing MQTT publishers or clients.

MQTT Streams make EMQX suitable for both real-time messaging and stream processing workloads, reducing architectural complexity and enabling new classes of IoT and event-driven applications.

Learn more in the [MQTT Streams documentation](../develop/mqtt-stream/mqtt-stream-concept.md).

### Message Queue

Message Queue unifies reliable, real-time MQTT publish/subscribe with asynchronous message queuing within EMQX, eliminating the need for external queuing services.

Unlike traditional MQTT, which depends on subscriber availability, Message Queues decouple publishers and subscribers by buffering messages on the server. Messages matching a configured topic filter are stored persistently in a named queue and can be consumed later using the `$queue/<name>` or `$queue/<name>/<topic_filter>` subscription format.

Each queue is explicitly identified by a unique name, rather than by its topic filter. This allows queues to be managed, monitored, and addressed independently of their filtering rules.

> If Message Queue is enabled, the `$queue/` prefix is reserved for Message Queue subscriptions and can no longer be used for shared subscriptions.

![message_queue_routing_overview](./assets/message_queue_routing_overview.png)

This feature enables MQTT to handle both real-time and delayed workloads, simplifying IoT system architecture by removing the need for external queuing systems like Kafka or RabbitMQ. It’s ideal for scenarios where message durability, reliable delivery, and offline buffering are critical.

#### Feature Highlights
- **Named Persistent Queues**: Messages are stored in explicitly named queues with configurable behavior.
- **Decoupled Delivery**: Publishers and subscribers are fully decoupled through server-side buffering.
- **Offline Storage**: Messages are retained even when subscribers are disconnected.
- **Last-Value Retention**: Optionally keep only the latest message per key (e.g., device ID), perfect for fast-changing data like sensor readings.
- **Flexible Dispatch Strategies**: Choose from Random, Round Robin, or Least Inflight Subscriber to distribute messages efficiently.
- **Guaranteed Delivery**: Supports persistent storage and QoS 1 delivery to ensure no data is lost.

Learn more in the [Message Queue documentation](../develop/message-queue/message-queue-concept.md).

### Multi-Tenancy with Namespaced Roles

EMQX 6.0.0 introduces namespaced roles to enhance [multi-tenancy](../guides/multi-tenancy/namespace-overview.md) and access control across large-scale IoT deployments. Users can manage namespace-aware resources, such as rules, connectors, and actions, within their assigned namespace.

Users can be assigned the namespaced Administrator or Viewer role through the Dashboard, API, or CLI. This helps delegate resource management between trusted teams or business units.

#### Feature Highlights
- **Resource Management**: Users can view and manage namespace-aware resources only within their assigned namespace (e.g., `ns:team_a::administrator`).
- **Metadata Visibility**: Cluster-wide metadata, such as MQTT subscription information, can be viewed across namespaces, subject to the user's role, scopes, and endpoint restrictions.
- **Granular Access Control**: Permitted operations depend on the user's role and scopes. Available cluster-level settings are read-only for namespaced users.
- **Simplified Operations**: Assign a namespaced role when creating a user.
- **Scalability for Enterprises**: Supports trusted internal teams or business units with separate resource management responsibilities.

#### Additional Enhancements
- **Improved Observability**: Dashboard views for namespace-aware resources are filtered by namespace for better focus.
- **Optimized Session Tracking**: Namespaced session counts now refresh on demand (under 1,000 sessions) or every 5 seconds otherwise, ensuring better performance and accuracy.

For detailed instructions, see [Create a User with a Namespaced Role](../guides/dashboard/system.md#create-a-user-with-a-namespaced-role).

### Optimized Durable Storage

EMQX 6.0.0 delivers significant improvements to durable storage, enhancing performance and scalability for high-throughput IoT workloads. By decoupling session data from other broker metadata, EMQX now consumes less RAM and achieves better storage efficiency, allowing more connections per node.

#### Optimized RocksDB Parameters

New configuration options give precise control over memory and performance:

- `durable_storage.messages.rocksdb.write_buffer_size`: Controls per-shard memtable size.
- `durable_storage.messages.rocksdb.cache_size`: Sets block cache size per shard.
- `durable_storage.messages.rocksdb.max_open_files`: Limits file descriptors per shard.
- `durable_storage.messages.layout.wildcard_thresholds`: Optimizes wildcard handling in storage layout.

#### Additional Enhancements

- **Efficient Serialization**: The default serialization format has changed to ASN.1, reducing storage size and improving processing speed.
- **Faster Access & Lower Overhead**: Improved storage layout leads to quicker message retrieval and reduced disk and memory overhead.

These enhancements make EMQX more capable of handling large-scale, persistent MQTT workloads with consistent performance.

### Expanded Support in Data Integration

EMQX 6.x continues to strengthen its data integration capabilities, connecting MQTT data with cloud and database ecosystems for real-time analytics, processing, and storage.

#### New Integrations

The following integrations have been added in the EMQX 6.x series:

- **[Google Bigtable](../develop/data-integration/bigtable.md) (6.3.0)**: Append MQTT data to Bigtable for scalable, low-latency storage and retrieval of operational IoT data.
- **[Google BigQuery](../develop/data-integration/bigquery.md) (6.0.0)**: Integrate MQTT data with BigQuery for large-scale data warehousing and advanced querying, enabling insights from massive IoT datasets.
- **[AWS AlloyDB](../develop/data-integration/alloydb.md) (6.0.0)**, **[CockroachDB](../develop/data-integration/cockroachdb.md) (6.0.0)**, and **[AWS Redshift](../develop/data-integration/redshift.md) (6.0.0)**: Stream MQTT data to these high-performance databases for real-time analytics and scalable storage. Perfect for enterprise-grade IoT analytics.

#### Enhanced Integrations

In addition to new integrations, EMQX 6.x enhances existing integrations with improved authentication, data management, performance, and usability:

- **Cloud-Native Authentication (6.3.0)**: [GCP Pub/Sub](../develop/data-integration/data-bridge-gcp-pubsub-reference.md#authentication) Producer and Consumer connectors and the [BigQuery](../develop/data-integration/bigquery.md#attached-service-account-prerequisites) connector can obtain access tokens through an attached service account. When connecting to Amazon MSK, [Kafka](../develop/data-integration/data-bridge-kafka-reference.md#authentication-method) Producer and Consumer connectors support AWS IAM Roles Anywhere for obtaining temporary AWS credentials through a credential helper.
- **[Disk Log Connector](../develop/data-integration/disk-log.md#rotation-and-retention) (6.3.0)**: Supports hourly or daily file rotation, with configurable retention periods and rotation time zones.
- **[Snowflake Snowpipe Streaming](../develop/data-integration/snowflake.md#create-a-snowflake-streaming-connector) (6.0.0)**: Supports low-latency data ingestion into Snowflake tables via Snowpipe Streaming (preview feature of Snowflake), available for AWS-hosted accounts.
- **RocketMQ Action (6.0.0)**: Adds support for `key` and `tag` templates, plus a `key_dispatch` strategy for flexible message routing and metadata enrichment.
- **[AWS S3](../develop/data-integration/s3.md#prepare-an-s3-bucket) and [AWS S3 Tables](../develop/data-integration/s3-tables.md#deployment-prerequisites-and-credential-sources) Connectors (6.0.0)**: `access_key_id` and `secret_access_key` are optional, with automatic retrieval from EC2 Instance Metadata Service v2 APIs in AWS-hosted environments.
- **[RabbitMQ Sink](../develop/data-integration/data-bridge-rabbitmq-reference.md#headers-and-properties) (6.0.0)**: Allows customization of Headers and Properties Templates to enhance message routing and compatibility within RabbitMQ.

### Other Enhancements

#### Advanced LLM-Based MQTT Data Processing

EMQX 6.0.0 enhances LLM-based data processing with support for [Google Gemini models](../develop/flow-designer/gemini-node-quick-start.md), alongside OpenAI and Anthropic Claude.

#### Enhanced LDAP Support

LDAP authorization now supports extended ACL rules in JSON format, and LDAP authentication can fetch ACL rules directly from LDAP with client-side caching.

#### Improved Tracing

Configurable limits for maximum traces (`trace.max_traces`) and trace file sizes (`trace.max_file_size`). After `max_file_size` is reached, the trace log will rotate to a new file instead of halting.

#### Cluster Management

New `cluster.description` configuration option allows users to set and display custom cluster descriptions in the EMQX Dashboard. For how to add the cluster description on the Dashboard, see [Dashboard -> Management -> Cluster Settings](../guides/dashboard/cluster_settings.md#cluster).

### More Features

In addition to the highlights covered above, recent EMQX updates include many other new features and enhancements. For a complete list, see the [Release Notes](../release-notes/changes-ee-v6.md).

### Breaking Changes

For breaking changes introduced in EMQX 6.3, see [Incompatible Changes in EMQX 6.3](../release-notes/breaking-changes-6.3.md). For migration from EMQX 5.x to 6.0, see [Incompatible Changes between EMQX 5.x and EMQX 6.0](../release-notes/breaking-changes-6.0.0.md).

## EMQX 5.x Series

For a complete list of features and updates in EMQX 5.x, please refer to: [EMQX 5.10 Documentation – What's New](https://docs.emqx.com/en/emqx/v5.10/get-started/new-features.html).
