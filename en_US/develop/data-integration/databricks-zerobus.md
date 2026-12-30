---
title: Databricks Zerobus
description: "Use the EMQX Databricks Zerobus connector and Sink to write MQTT data directly to a Delta table and verify the results with SQL."
---

# Ingest MQTT Data with Databricks Zerobus

The Databricks Zerobus Sink writes the fields selected by an EMQX rule directly to a Databricks Delta table. This tutorial uses REST and JSON to write a temperature reading and verify it with SQL. To store files in S3 and query them through an external location, use the [Amazon S3 integration for Databricks](./databricks.md).

## Before You Begin

- Use an EMQX Enterprise 7.0 deployment and a Dashboard account with permission to create connectors, rules, and actions.
- Prepare a Databricks workspace with Zerobus Ingest and Unity Catalog. You need permission to create and query a test table and grant access to a service principal.
- Allow each EMQX node running the connector to reach the workspace and the Zerobus Ingest endpoint over HTTPS.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine you use to publish the test message.

## Prepare Databricks

1. Follow the [Databricks Zerobus Ingest guide](https://docs.databricks.com/aws/en/ingestion/zerobus-ingest) to find your workspace URL, workspace ID, and Zerobus endpoint. This example uses Databricks on AWS.
2. Create a service principal with the **Workspace access** entitlement. Generate an OAuth secret and save it securely along with the application (client) ID.
3. In the Databricks SQL editor, create a managed Delta table. Replace `main` and `default` throughout this tutorial with an existing catalog and schema you can use for testing.

   ```sql
   CREATE TABLE main.default.mqtt_readings (
     reading_id STRING,
     temperature DOUBLE
   ) USING DELTA;
   ```

4. Replace `<client-id>` with the service principal's application ID and grant it access to the table and its parent objects.

   ```sql
   GRANT USE CATALOG ON CATALOG main TO `<client-id>`;
   GRANT USE SCHEMA ON SCHEMA main.default TO `<client-id>`;
   GRANT SELECT, MODIFY ON TABLE main.default.mqtt_readings TO `<client-id>`;
   ```

## Create a Connector

1. In the Dashboard, go to **Integration** -> **Connectors** and click **Create**. Select Databricks Zerobus and click **Next**.
2. Enter `zerobus_rest` in **Connector Name** and configure the following fields.

   | Field | Configuration key | Value |
   | --- | --- | --- |
   | **Zerobus Endpoint** | `zerobus_endpoint` | Include the port, for example, `https://<workspace-id>.zerobus.<region>.cloud.databricks.com:443`. |
   | **Workspace ID** | `authentication.workspace_id` | Enter the numeric workspace ID. |
   | **Workspace URL** | `authentication.workspace_url` | Use the base URL, such as `https://<workspace-host>`, without a trailing slash, path, or query string. |
   | **Client ID** | `authentication.client_id` | Enter the service principal's application ID. |
   | **Client Secret** | `authentication.client_secret` | Enter the OAuth secret generated for the service principal. |
   | **Authentication Timeout** | `authentication.timeout` | Keep the default timeout of `5s` for OAuth token requests. |
   | **Authentication TLS** | `authentication.ssl` | Leave the settings for OAuth token requests at their defaults. EMQX uses TLS for HTTPS workspace URLs. |
   | **Transport Type** | `transport.type` | Select REST (`rest`) for this example. |
   | **Enable TLS** | `ssl.enable` | Turn on the switch below **Transport Type** to connect to the Zerobus endpoint over HTTPS. |

   EMQX appends `/oidc/v1/token` to the workspace URL and requests OAuth tokens for the target table. You do not need to enter the token endpoint or scope.

3. Click **Test Connectivity**. After the test succeeds, click **Create**, then **Back to Connector List**. Verify that the connector is **Connected**.

A successful connection test confirms that EMQX can reach the Zerobus endpoint. After you create the Sink, write a test record and query the table to verify that the service principal can write to the table.

## Create a Rule and a Zerobus Sink

1. Go to **Integration** -> **Rules** and click **Create**. Enter `write_readings` as the rule ID. Use the following SQL to select two fields from the JSON payload of each message on `sensors/temperature`. The aliases match the target column names.

   ```sql
   SELECT
     payload.id AS reading_id,
     payload.temp AS temperature
   FROM "sensors/temperature"
   ```

   Make sure the field names and data types in the rule output match the target table schema. Zerobus Ingest does not automatically update the table schema when the rule output changes.

2. Click **Add Action**. Set **Type of Action** to **Databricks Zerobus** and leave **Action** set to **Create Action**.
3. Enter `send_readings` in **Name** and select `zerobus_rest` from **Connectors**.
4. Configure the destination and record format. Enter each part of the table name separately.

   | Field | Configuration key | Example |
   | --- | --- | --- |
   | **Catalog** | `parameters.catalog` | `main` |
   | **Schema** | `parameters.schema` | `default` |
   | **Table** | `parameters.table` | `mqtt_readings` |
   | **Record Type** | `parameters.record.type` | JSON (`json`) |

5. Optionally, click **Test Connectivity** to check the Sink connection. Click **Create** to create the Sink.
6. On the rule creation page, confirm that `send_readings` appears under **Action Outputs**, then click **Save**.

## Verify the Write

1. Publish a test message. Adjust the listener address, port, TLS settings, and credentials for your deployment.

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -t sensors/temperature -q 1 -m '{"id":"reading-001","temp":23.5}'
   ```

2. In the Databricks SQL editor, run the following query.

   ```sql
   SELECT reading_id, temperature
   FROM main.default.mqtt_readings
   WHERE reading_id = 'reading-001';
   ```

   The result should contain a row with `reading-001` and `23.5`. A record can take a few seconds to appear in the Delta table. If the query returns no rows, wait briefly and run it again before troubleshooting delivery.

   Use a new ID in both the message and the query for each subsequent test.

## Advanced Settings

### Choose a Transport and Record Type

REST supports only JSON. To send JSON or Protobuf over gRPC, select gRPC (`grpc`) on the connector. For Protobuf, [register a Protobuf schema](./schema-registry-example-protobuf.md) in EMQX, then configure the following Sink parameters.

- Set **Record Type** (`parameters.record.type`) to Protobuf (`proto`).
- Set **Schema Name** (`parameters.record.schema_name`) to the name registered in EMQX. This is separate from the Databricks schema (`parameters.schema`) that contains the table.
- Set **Message Type** (`parameters.record.message_type`) to the top-level message name without the package prefix. For example, if the schema declares `package air_quality` and `message table_air_quality`, enter `table_air_quality`. Match the message fields and types to the rule output and target table.

### Tune Connections and Batching

| Component | Configuration key | Default | Description |
| --- | --- | --- | --- |
| Connector | `authentication.timeout` | `5s` | Timeout for OAuth token requests. |
| Connector | `authentication.ssl` | `enable = false` | TLS settings for OAuth token requests. EMQX always uses TLS for an HTTPS workspace URL. Configure TLS for the Zerobus endpoint separately using `ssl`. |
| Connector | `transport.connect_timeout` | `10s` | Time allowed to establish a connection. |
| Connector | `transport.pool_size` | `8` | Number of connections in the pool. |
| Connector (REST only) | `transport.pipelining` | `100` | Maximum number of outstanding requests per connection. |
| Connector (REST only) | `transport.max_inactive` | `10s` | Maximum idle time before an inactive connection closes. |
| Sink | `resource_opts.batch_size` | `1000` | Maximum records per batch. Set to `1` to send each record separately. |
| Sink | `resource_opts.batch_time` | `500ms` | Maximum wait for a batch to fill. EMQX sends a full batch immediately. |

## Troubleshoot Missing Records

- **The rule matches no messages.** Check the published topic against the SQL filter. Test the SQL with the sample payload and confirm that it returns `reading_id` and `temperature`.
- **The connection test fails.** Check the endpoint hostname, region, port, and TLS settings from each EMQX node.
- **The connector is connected but the Sink reports an authorization error.** Check the workspace ID and URL, OAuth credentials, and grants on the exact catalog, schema, and table configured in the Sink.
- **The Sink reports an encoding error.** Check the selected record type and the rule output. For Protobuf, confirm that the registered schema still exists and defines the configured message type.

## Clean Up

Disable and delete the test rule, then delete the test Sink and connector. Remove the test table and revoke the OAuth secret only if you created them exclusively for this test.

## Delivery and Failure Behavior

An MQTT acknowledgment confirms that EMQX received the message. Check the [Sink metrics and health](delivery.md#metrics-and-health) for delivery failures and query the table to verify the row.

- **Transient connection failures**. EMQX can retry failed requests. If a request times out or an acknowledgment is lost, Zerobus may already have accepted the records. A retry can produce duplicate rows. If duplicates matter, use a unique ID such as `reading_id` to deduplicate records downstream.
- **Invalid data**. EMQX does not retry unrecoverable errors such as a rejected JSON record with an invalid field type. Correct the data format or field types in the rule output before republishing the affected records.
- **Protobuf encoding failures**. If any record in a batch fails to encode, EMQX treats the entire batch as an unrecoverable failure and does not automatically retry it. Correct the mapping and republish all affected records.

For details, see [Buffers and Expiry](delivery.md#buffers-and-expiry) and [Fallback Actions](delivery.md#fallback-actions).
