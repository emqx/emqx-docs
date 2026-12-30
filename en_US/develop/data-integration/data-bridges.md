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

For details, see [How EMQX Rules Work](rules.md) and [Manage Connectors](connector.md).

## Start with a Task

For your first integration, try [sending messages to an HTTP endpoint](data-bridge-webhook.md). Create a rule that posts a payload, then inspect the received request to verify delivery.

The [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial creates a disposable EMQX container and Docker network that you can reuse for other local tutorials. If you are coming from Quick Start, it explains how to free the local ports while preserving your earlier broker and its authentication settings. Complete only the setup required by your chosen tutorial.

To explore both integration directions, try [sending to Kafka](data-bridge-kafka.md) and [receiving from Kafka](data-bridge-kafka-receive.md). You can also choose any system from the table below; the tasks do not need to be completed in sequence.

## Choose an Integration

**Send** forwards data from EMQX to an external system. **Receive** brings data from an external system into EMQX. To deliver received data to MQTT clients, add a Republish action to the rule.

A dash means this section has no receiving task for that entry, not a guarantee about every possible integration method.

Each task states its requirements and version-sensitive settings. Start with the linked guide before choosing credentials, buffer sizes, or deployment options.

| System | Category | Send from EMQX | Receive into EMQX |
| --- | --- | --- | --- |
| AlloyDB | Relational databases | [Send](alloydb.md) | — |
| Amazon Timestream for InfluxDB | Time-series databases | [Send](timestream-for-influxdb.md) | — |
| Apache Doris | Analytics and warehouses | [Send](apache-doris.md) | — |
| Apache IoTDB | Time-series databases | [Send](data-bridge-iotdb.md) | — |
| Apache Kafka | Streams and messaging | [Send](data-bridge-kafka.md) | [Receive](data-bridge-kafka-receive.md) |
| Apache Pulsar | Streams and messaging | [Send](data-bridge-pulsar.md) | — |
| AWS Kinesis | Streams and messaging | [Send](data-bridge-kinesis.md) | — |
| AWS Redshift | Relational databases | [Send](redshift.md) | — |
| AWS S3 | Files and object storage | [Send](s3.md) | — |
| AWS S3 Tables | Files and object storage | [Send](s3-tables.md) | — |
| AVEVA PI System | HTTP and webhooks | [Send via PI Web API](aveva-pi-system.md) or [subscribe with PI Connector for MQTT](../connect-emqx/aveva-pi-system.md) | — |
| Azure Blob Storage | Files and object storage | [Send](azure-blob-storage.md) | — |
| Azure Event Grid | Streams and messaging | [Send](azure-event-grid.md) | [Receive](azure-event-grid-receive.md) |
| Azure Event Hubs | Streams and messaging | [Send](data-bridge-azure-event-hub.md) | — |
| BigQuery | Analytics and warehouses | [Send](bigquery.md) | — |
| Bigtable | NoSQL and search | [Send](bigtable.md) | — |
| Cassandra | NoSQL and search | [Send](data-bridge-cassa.md) | — |
| ClickHouse | Analytics and warehouses | [Send](data-bridge-clickhouse.md) | — |
| CockroachDB | Relational databases | [Send](cockroachdb.md) | — |
| Confluent | Streams and messaging | [Send](confluent-sink.md) | — |
| Couchbase | NoSQL and search | [Send](data-bridge-couchbase.md) | — |
| Databricks | Analytics and warehouses | [Send](databricks.md) | — |
| Databricks Zerobus | Analytics and warehouses | [Send](databricks-zerobus.md) | — |
| Datalayers | Time-series databases | [Send](data-bridge-datalayers.md) | — |
| Disk Log | Files and object storage | [Send](disk-log.md) | — |
| DynamoDB | NoSQL and search | [Send](data-bridge-dynamo.md) | — |
| Elasticsearch | NoSQL and search | [Send](elasticsearch.md) | — |
| EMQX Tables | NoSQL and search | [Send](emqx-tables.md) | — |
| Google Cloud Pub/Sub | Streams and messaging | [Send](data-bridge-gcp-pubsub.md) | [Receive](data-bridge-gcp-pubsub-receive.md) |
| GreptimeDB | Time-series databases | [Send](data-bridge-greptimedb.md) | — |
| HTTP endpoint | HTTP and webhooks | [Send](data-bridge-webhook.md) | — |
| InfluxDB | Time-series databases | [Send](data-bridge-influxdb.md) | — |
| Lindorm | Relational databases | [Send](lindorm.md) | — |
| Microsoft SQL Server | Relational databases | [Send](data-bridge-sqlserver.md) | — |
| MongoDB | NoSQL and search | [Send](data-bridge-mongodb.md) | — |
| MQTT | Streams and messaging | [Send](data-bridge-mqtt.md) | [Receive](data-bridge-mqtt-receive.md) |
| MySQL | Relational databases | [Send](data-bridge-mysql.md) | — |
| OpenTSDB | Time-series databases | [Send](data-bridge-opents.md) | — |
| Oracle Database | Relational databases | [Send](data-bridge-oracle.md) | — |
| PostgreSQL | Relational databases | [Send](data-bridge-pgsql.md) | — |
| QuasarDB | Time-series databases | [Send](quasardb.md) | — |
| RabbitMQ | Streams and messaging | [Send](data-bridge-rabbitmq.md) | [Receive](data-bridge-rabbitmq-receive.md) |
| Redis | NoSQL and search | [Send](data-bridge-redis.md) | — |
| RocketMQ | Streams and messaging | [Send](data-bridge-rocketmq.md) | — |
| Snowflake | Analytics and warehouses | [Send](snowflake.md) | — |
| SysKeeper | Streams and messaging | [Send](syskeeper.md) | — |
| Tablestore | NoSQL and search | [Send](tablestore.md) | — |
| TDengine | Time-series databases | [Send](data-bridge-tdengine.md) | — |
| TimescaleDB | Time-series databases | [Send](data-bridge-timescale.md) | — |
| Webhook | HTTP and webhooks | [Configure Webhook](webhook.md) | — |

## Configure Data Processing

Choose a task based on how you need to process messages or manage the integration.

| Need | Start here |
| --- | --- |
| Select topics/events, filter records, or reshape fields | [Create a rule](rule-get-started.md) |
| Encode or decode payloads, or validate JSON against a schema | [Schema Registry](schema-registry.md) |
| Reject invalid messages | [Validate message schemas](schema-validation.md) |
| Change message fields before routing | [Transform messages](message-transformation.md) |
| Create or troubleshoot shared connection settings | [Manage Connectors](connector.md) |
| Build a flow visually | [Create a Data Flow Visually](../flow-designer/introduction.md) |

In the Dashboard's **Integration** menu, use **Webhooks** for the HTTP shortcut, **Flow Designer** for a visual flow, **Rules** for SQL and action management, and **Connectors** for shared connection settings. Configure validation, transformation, and codecs through [Smart Data Hub](smart-data-hub.md).

## Before Production

Confirm [acknowledgement boundaries, buffering, expiry, retries, and metrics](delivery.md). Test the destination result and a representative failure; a Connected badge alone is not proof of delivery. Use the connector-specific guide for authentication, TLS, ordering, batching, and service-version limits.

## Reference

- [Rule SQL syntax](rule-sql-syntax.md)
- [Data sources and event fields](rule-sql-events-and-fields.md)
- [Built-in SQL functions](rule-sql-builtin-functions.md)
- [Rule engine behavior](rules.md)
- [Delivery and failure behavior](delivery.md)
