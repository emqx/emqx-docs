---
description: "Create, inspect, update, and remove shared EMQX integration Connectors while accounting for their dependent Sinks and Sources."
---

# Manage Integration Connectors

A Connector holds the connection settings for an external system. Sinks and Sources reuse it; they define what to send or receive. Creating a Connector alone does not move data.

The diagram uses MySQL as an example to show how a rule can invoke multiple Sinks that share a Connector.

![One rule invokes multiple MySQL Sinks with different SQL templates. The Sinks share a Connector to send requests to the MySQL database.](./assets/connector-sink.png)

## Create a Connector

1. Open **Integration -> Connectors -> Create** in Dashboard.
2. Choose the external system, then click **Next**.
3. Enter a unique name, an optional description, and the connection settings from the system's [integration guide](data-bridges.md#choose-an-integration).
4. If the form provides **Test Connectivity**, run the test. If it fails, [troubleshoot the connection](#troubleshoot-a-failed-connection-test) and retry.
5. Click **Create**. In the **Created Successfully** dialog, choose one of the following options.

   - Select **Create Rule** to open the rule creation page and configure a rule and its actions.
   - Select **Back to Connector List** to confirm that the Connector is **Connected**. You can create a rule later.

When creating a Sink or Source, select an existing compatible Connector or create one from the same form. One Connector can serve several compatible Sinks or Sources. Follow the integration guide to verify a sample message at the destination.

### Troubleshoot a Failed Connection Test

Use the error from **Test Connectivity** to check the connector settings and the external service. After correcting the cause, run the test again. Create the connector after the test passes.

| Test result | What to check |
| --- | --- |
| Hostname does not resolve, connection is refused, or the test times out | Verify the endpoint and port, confirm the service is running, and check DNS and network reachability from the EMQX node running the connector. For containers, also check the container network and firewall rules. |
| Authentication fails or the account lacks permission | Verify the username, password, or token, and confirm that the account can access the configured resource. |
| TLS handshake or certificate verification fails | Check whether the service requires TLS, whether the endpoint hostname matches the certificate, and whether EMQX trusts the issuing CA. See [Configure Outbound TLS](#configure-outbound-tls). |

After the test passes, follow the integration guide to verify a write or receipt at the destination.

### Configure Outbound TLS

Starting in EMQX 6.3.3, `node.trusted_certs` selects the default CA bundle for supported outbound TLS clients. Connectors that use EMQX's common TLS options can use this bundle when server certificate verification is enabled and no explicit CA is set. Some connectors require `cacertfile = "system_default"`. DynamoDB and Kinesis do not support this setting. Check [Trusted CA Certificates for Outbound TLS](../../guides/network/tls-certificate.md#trusted-ca-certificates-for-outbound-tls) for the connector-specific behavior and private CA configuration.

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

- [Choose an integration](data-bridges.md).
- [Create and verify a rule](rule-get-started.md).
