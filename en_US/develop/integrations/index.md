---
description: "Move MQTT data to an external system, or bring external records into EMQX. Choose a direction and system below, then follow a task with a destination-side verification step."
---

# Data Integration

Move MQTT data to an external system, or bring external records into EMQX. Choose a direction and system below, then follow a task with a destination-side verification step.

![Example data integration architecture connecting MQTT devices through EMQX to HTTP services, PostgreSQL, Kafka, and time-series databases](./assets/data-integration-arch.png)

If your deployment explicitly sets `EMQX_FEATURES`, ensure that `data_integration` is enabled. It automatically enables its `schema_registry` dependency. The default `FULL` preset requires no additional configuration. See [Feature Gates](../../get-started/deploy/feature-gates.md).

## How Data Integration Works

EMQX uses rules to process data, Sinks to send data to external systems, and Sources to receive data from them. Rules select input from MQTT messages, broker events, or Sources, filter or transform that data, and pass the results to one or more configured actions.

For outgoing data, a Sink sends rule results to an external system. For incoming data, a Source supplies external messages to a rule, which can republish them to MQTT clients or send them to another system.

Connectors provide the connection and authentication settings used by Sinks and Sources. A Connector can be shared by compatible Sinks or Sources, but creating one alone does not start data transfer. Built-in actions such as Republish and Console Output do not require a Connector.

For details, see [How EMQX Rules Work](rule-engine.md) and [Manage Connectors](manage-connectors.md).

## Start with a Task

For your first integration, try [sending messages to an HTTP endpoint](http/send.md). Create a rule that posts a payload, then inspect the received request to verify delivery.

The [HTTP lab preparation](http/send.md#before-you-begin) creates a disposable EMQX container and network that you can reuse for other local tutorials. If you are coming from Quick Start, it explains how to free the local ports while preserving your earlier broker and its authentication settings. Complete only the setup required by your chosen tutorial.

To explore both integration directions, try [sending to Kafka](kafka/send.md) and [receiving from Kafka](kafka/receive.md). You can also choose any system from the table below; the tasks do not need to be completed in sequence.

## Choose an Integration

**Send** forwards data from EMQX to an external system. **Receive** brings data from an external system into EMQX. To deliver received data to MQTT clients, add a Republish action to the rule.

A dash means this section has no receiving task for that entry, not a guarantee about every possible integration method.

Each task states its requirements and version-sensitive settings. Start with the linked guide before choosing credentials, buffer sizes, or deployment options.

| System | Category | Send from EMQX | Receive into EMQX |
| --- | --- | --- | --- |
| AlloyDB | Relational databases | [Send](alloydb/send.md) | — |
| Amazon Timestream for InfluxDB | Time-series databases | [Send](timestream-influxdb/send.md) | — |
| Apache Doris | Analytics and warehouses | [Send](apache-doris/send.md) | — |
| Apache IoTDB | Time-series databases | [Send](iotdb/send.md) | — |
| Apache Kafka | Streams and messaging | [Send](kafka/send.md) | [Receive](kafka/receive.md) |
| Apache Pulsar | Streams and messaging | [Send](pulsar/send.md) | — |
| AWS Kinesis | Streams and messaging | [Send](kinesis/send.md) | — |
| AWS Redshift | Relational databases | [Send](redshift/send.md) | — |
| AWS S3 | Files and object storage | [Send](s3/send.md) | — |
| AWS S3 Tables | Files and object storage | [Send](s3-tables/send.md) | — |
| AVEVA PI System | HTTP and webhooks | [Send via PI Web API](aveva-pi-system/send.md) or [subscribe with PI Connector for MQTT](../connect-emqx/aveva-pi-system.md) | — |
| Azure Blob Storage | Files and object storage | [Send](azure-blob/send.md) | — |
| Azure Event Grid | Streams and messaging | [Send](azure-event-grid/send.md) | [Receive](azure-event-grid/receive.md) |
| Azure Event Hubs | Streams and messaging | [Send](azure-event-hubs/send.md) | — |
| BigQuery | Analytics and warehouses | [Send](bigquery/send.md) | — |
| Bigtable | NoSQL and search | [Send](bigtable/send.md) | — |
| Cassandra | NoSQL and search | [Send](cassandra/send.md) | — |
| ClickHouse | Analytics and warehouses | [Send](clickhouse/send.md) | — |
| CockroachDB | Relational databases | [Send](cockroachdb/send.md) | — |
| Confluent | Streams and messaging | [Send](confluent/send.md) | — |
| Couchbase | NoSQL and search | [Send](couchbase/send.md) | — |
| Databricks | Analytics and warehouses | [Send](databricks/send.md) | — |
| Datalayers | Time-series databases | [Send](datalayers/send.md) | — |
| Disk Log | Files and object storage | [Send](disk-log/send.md) | — |
| DynamoDB | NoSQL and search | [Send](dynamodb/send.md) | — |
| Elasticsearch | NoSQL and search | [Send](elasticsearch/send.md) | — |
| EMQX Tables | NoSQL and search | [Send](emqx-tables/send.md) | — |
| Google Cloud Pub/Sub | Streams and messaging | [Send](gcp-pubsub/send.md) | [Receive](gcp-pubsub/receive.md) |
| GreptimeDB | Time-series databases | [Send](greptimedb/send.md) | — |
| HTTP endpoint | HTTP and webhooks | [Send](http/send.md) | — |
| InfluxDB | Time-series databases | [Send](influxdb/send.md) | — |
| Lindorm | Relational databases | [Send](lindorm/send.md) | — |
| Microsoft SQL Server | Relational databases | [Send](sqlserver/send.md) | — |
| MongoDB | NoSQL and search | [Send](mongodb/send.md) | — |
| MQTT | Streams and messaging | [Send](mqtt/send.md) | [Receive](mqtt/receive.md) |
| MySQL | Relational databases | [Send](mysql/send.md) | — |
| OpenTSDB | Time-series databases | [Send](opentsdb/send.md) | — |
| Oracle Database | Relational databases | [Send](oracle/send.md) | — |
| PostgreSQL | Relational databases | [Send](postgresql/send.md) | — |
| QuasarDB | Time-series databases | [Send](quasardb/send.md) | — |
| RabbitMQ | Streams and messaging | [Send](rabbitmq/send.md) | [Receive](rabbitmq/receive.md) |
| Redis | NoSQL and search | [Send](redis/send.md) | — |
| RocketMQ | Streams and messaging | [Send](rocketmq/send.md) | — |
| Snowflake | Analytics and warehouses | [Send](snowflake/send.md) | — |
| SysKeeper | Streams and messaging | [Send](syskeeper/send.md) | — |
| Tablestore | NoSQL and search | [Send](tablestore/send.md) | — |
| TDengine | Time-series databases | [Send](tdengine/send.md) | — |
| TimescaleDB | Time-series databases | [Send](timescaledb/send.md) | — |
| Webhook | HTTP and webhooks | [Configure Webhook](http/webhook.md) | — |

## Configure Data Processing

Choose a task based on how you need to process messages or manage the integration.

| Need | Start here |
| --- | --- |
| Select topics/events, filter records, or reshape fields | [Create a rule](rules/create.md) |
| Encode or decode payloads, or validate JSON against a schema | [Schema Registry](data-quality/schema-registry.md) |
| Reject invalid messages | [Validate message schemas](data-quality/validate.md) |
| Change message fields before routing | [Transform messages](data-quality/transform.md) |
| Create or troubleshoot shared connection settings | [Manage Connectors](manage-connectors.md) |
| Build a flow visually | [Create a Data Flow Visually](./flow-designer/create.md) |

In the Dashboard's **Integration** menu, use **Webhooks** for the HTTP shortcut, **Flow Designer** for a visual flow, **Rules** for SQL and action management, and **Connectors** for shared connection settings. Configure validation, transformation, and codecs through [Smart Data Hub](data-quality/index.md).

## Before Production

Confirm [acknowledgement boundaries, buffering, expiry, retries, and metrics](delivery.md). Test the destination result and a representative failure; a Connected badge alone is not proof of delivery. Use the connector-specific guide for authentication, TLS, ordering, batching, and service-version limits.

## Reference

- [Rule SQL syntax](rule-sql/syntax.md)
- [Data sources and event fields](rule-sql/events-and-fields.md)
- [Built-in SQL functions](rule-sql/functions.md)
- [Rule engine behavior](rule-engine.md)
- [Delivery and failure behavior](delivery.md)
