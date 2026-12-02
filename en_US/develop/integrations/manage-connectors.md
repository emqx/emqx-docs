---
description: "Create, inspect, update, and remove shared EMQX integration Connectors while accounting for their dependent Sinks and Sources."
---

# Manage Integration Connectors

A Connector holds the connection settings for an external system. Sinks and Sources reuse it; they define what to send or receive. Creating a Connector alone does not move data.

## Create a Connector

1. Open **Integration -> Connectors -> Create** in Dashboard.
2. Choose the external system, then click **Next**.
3. Enter a unique name, an optional description, and the connection settings from the system's [integration guide](index.md#choose-an-integration).
4. If the form provides **Test Connectivity**, run the test and confirm it succeeds.
5. Click **Create**, then return to the Connector list and confirm its status is **Connected**.

When creating a Sink or Source, select an existing compatible Connector or create one from the same form. One Connector can serve several compatible Sinks or Sources. Follow the integration guide to verify a sample message at the destination.

### Configure Outbound TLS

Starting in EMQX 6.3.3, an outbound TLS client that verifies the server and has no explicit CA uses the trust store selected by `node.trusted_certs`. The built-in HTTP client also uses this trust store. To connect to a server signed by a private CA, configure the issuing CA in the Connector or ensure the node-wide trust store includes it. See [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access). An outbound TLS client can also explicitly set `cacertfile = "system_default"` to use this trust store. The default trust store uses the operating system CA bundle.

## Check Status

In Dashboard, open **Integration** → **Connectors** to view the status of each Connector.

| Status | What it tells you | Next check |
| --- | --- | --- |
| **Connecting** | The Connector is attempting to connect or has not completed its initial health check. | Inspect network reachability, service readiness, and connection errors. |
| **Connected** | The connection health check succeeded. | Check the Sink/Source and verify the actual payload at the destination. |
| **Disconnected** | A health check failed. Reconnect attempts depend on the Connector's configuration. | Inspect credentials, endpoint, TLS settings, and external service availability. |
| **Inconsistent** | Cluster nodes report different connection states. | Compare affected nodes' network paths and logs. |

A later health-check failure can move **Connected** to **Connecting** or **Disconnected**. A healthy Connector does not prove that a Sink's query, mapping, or downstream write succeeded.

Starting in EMQX 6.3.3, health checks honor `resource_opts.health_check_timeout` for the Cassandra, DynamoDB, MongoDB, Redis, Couchbase, SQL Server, TDengine, MySQL, and PostgreSQL connectors, the IoTDB Thrift Connector, the Snowflake Aggregated Connector, the Google Cloud Pub/Sub Consumer Source, and PostgreSQL Actions. Inspect the error reported for the failing Connector, Sink, or Source when troubleshooting.

## Manage Connectors

In the Connector list, use the row's **Actions** to edit, enable, disable, duplicate, or delete the Connector, or to create a rule.

### Change Shared Connection Settings

**Updating a Connector reloads the Sinks and Sources that use it and can interrupt processing.** Identify its dependents and plan an appropriate maintenance window before changing a shared endpoint, credential, or connection option. Afterward, check each affected Sink or Source and verify a message at each required destination.

## Size a Connection Pool

Some Connectors use a connection pool to reuse connections across requests. The configured pool size applies **per EMQX node**. Each node creates its own pool.

For example, one Connector with pool size `8` in a three-node cluster creates up to `3 × 8 = 24` pool connections. Account for other Connectors and applications when comparing this with the external system's connection limit.

## Remove a Connector

EMQX blocks deletion while any Sink or Source still uses the Connector.

1. In the Connector list, choose **Delete** from the row's **Actions**. If a warning dialog lists associated Sinks or Sources, select an item to open its rule settings and review the affected rules.
2. Delete each Sink or Source that still uses the Connector after confirming that its data flow can be retired. Removing a Sink from a rule's outputs alone leaves the Sink itself in place.
3. Return to the Connector list and delete the Connector.

Delete only objects you intend to retire. For a temporary test, first disable the relevant data flow and confirm no required traffic uses it.

## Related Tasks

- [Choose an integration](index.md).
- [Create and verify a rule](rules/create.md).
