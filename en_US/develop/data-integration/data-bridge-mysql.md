---
description: "Write MQTT payloads to MySQL with an EMQX rule and Sink, then verify the destination records and timestamps."
---

# Send MQTT Data to MySQL

Create a rule that writes MQTT payloads to a MySQL table. Publish two messages, then query their event IDs to confirm both arrived.

**Tested environment:** EMQX Enterprise 6.3.1, MySQL 8.4.5, and MQTTX CLI 1.13.0 on a macOS ARM64 Docker host. The Connector, Sink, and rule were created in Dashboard with Batch Size `1`. Both messages were queried from MySQL with the expected payloads, client ID, topic, and timestamps.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and EMQX Dashboard access. This tutorial uses EMQX Enterprise 6.3.1 and MySQL 8.4.5 in a disposable local test environment with public sample credentials. For an existing deployment, use an address reachable **from every EMQX node**, an account with the required table privileges, and TLS as appropriate.

If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment and continue to [Prepare the Destination](#1-prepare-the-destination) below. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration. The setup starts the shared EMQX broker and preserves the data in any existing Quick Start container.

Use [Dashboard](http://127.0.0.1:18083) for this test environment. The separate EMQX node accepts MQTT clients without credentials and does not inherit authentication or authorization settings from Quick Start. Keep it local; review the [security guide](../../guides/security-guide.md) before exposing a deployment to other computers.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Run on your computer. MySQL is reachable inside `emqx-integration-network`; its port is not published to your host. The image creates database `emqx_data` and application account `emqx` on its first startup:

```bash
docker run -d --name docs-di-mysql --network emqx-integration-network --network-alias mysql -e MYSQL_ROOT_PASSWORD=emqx-root-local-demo -e MYSQL_DATABASE=emqx_data -e MYSQL_USER=emqx -e MYSQL_PASSWORD=emqx-local-demo mysql:8.4.5 --character-set-server=utf8mb4 --collation-server=utf8mb4_unicode_ci
```

Check readiness using the application account:

```bash
docker exec docs-di-mysql mysql --protocol=TCP -h 127.0.0.1 -u emqx -pemqx-local-demo -D emqx_data -e "SELECT 1;"
```

Initialization can take a minute. If the connection fails, wait and repeat the check. Continue when it returns `1`. The command-line password warning is expected for these public local-demo credentials; use your normal secret-handling method in a real deployment.

Open the database shell:

```bash
docker exec -it docs-di-mysql mysql -u emqx -p emqx_data
```

Enter `emqx-local-demo` when prompted, then create the table:

```sql
CREATE TABLE emqx_messages (
  id INT AUTO_INCREMENT PRIMARY KEY,
  clientid VARCHAR(255),
  topic VARCHAR(255),
  payload TEXT,
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

Enter `exit` to leave the shell. This table stores text payloads; the examples below use JSON. For binary payloads, choose an appropriate column such as `BLOB` and verify your template against the actual payload format.

The local account can create tables in `emqx_data`. In production, create database objects with an administrator and give the Connector account only the permissions its statements require.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In Dashboard, open **Integration -> Connectors**. On an empty list, select the **MySQL** card. If Connectors already exist, select **Create -> MySQL -> Next**. Enter:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_mysql` |
   | Server Host | `mysql:3306` |
   | Database Name | `emqx_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Enable TLS | Off for this isolated local test environment |

2. Select **Test Connectivity** and confirm it succeeds, then select **Create**. In the **Created Successfully** dialog, select **Back to Connector List**. Confirm `docs_mysql` is connected before continuing.

`127.0.0.1` inside the EMQX container refers to that container, not MySQL. Use the network alias `mysql` in this test environment.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `docs_mysql_send` and replace the SQL with:

   ```sql
   SELECT clientid, topic, payload, timestamp
   FROM "docs/mysql"
   ```

2. Select **Add Action**. Set **Type of Action** to **MySQL** and leave **Action** at **Create Action**. Set **Name** to `docs_mysql_sink` and select `docs_mysql` in **Connectors**. Replace **SQL Template** with:

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES (
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

   Under **Advanced Settings**, set **Batch Size** to `1` for this first test. Keep other settings unchanged. This mode uses a prepared statement. Leave placeholders unquoted and omit the trailing semicolon.

3. Select **Create** in the Action form. Confirm `docs_mysql_sink` appears in **Action Outputs**, then select **Save** on the main rule page. Creating the Sink alone does not save the rule.

<a id="4-publish-and-verify"></a>

## Publish and Verify

1. Run on your computer:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mysql-pub -t docs/mysql -m '{"event_id":"mysql-001","temperature":21.5}'
   docker exec docs-di-mysql mysql -u emqx -pemqx-local-demo -D emqx_data -e "SELECT clientid, topic, payload, created_at FROM emqx_messages WHERE JSON_UNQUOTE(JSON_EXTRACT(payload, '$.event_id')) = 'mysql-001';"
   ```

   The row must contain client ID `docs-mysql-pub`, topic `docs/mysql`, event ID `mysql-001`, temperature `21.5`, and a recent `created_at` timestamp. Writes are asynchronous with the default query mode. If the row is not visible immediately, wait a few seconds and repeat the query.

2. Publish another event and query both IDs:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mysql-pub -t docs/mysql -m '{"event_id":"mysql-002","temperature":22.5}'
   docker exec docs-di-mysql mysql -u emqx -pemqx-local-demo -D emqx_data -e "SELECT clientid, topic, payload, created_at FROM emqx_messages WHERE JSON_UNQUOTE(JSON_EXTRACT(payload, '$.event_id')) IN ('mysql-001', 'mysql-002') ORDER BY id;"
   ```

   Confirm both event IDs and their respective temperatures appear. Use new event IDs when repeating the test so an earlier row cannot be mistaken for a new write. This example does not implement deduplication.

   In Dashboard, inspect `docs_mysql_send` and its Sink statistics if a write fails. A connected Connector or an increased matched count is an intermediate check; the matching database rows confirm the result.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | MySQL readiness, `mysql:3306`, shared Docker network, database name, credentials, and TLS settings. |
| Rule does not match | Exact topic `docs/mysql`, rule enabled state, and the EMQX instance receiving the publication. |
| Rule matches but the write fails | Table and column names, account privileges, the selected fields used by the SQL template, and Sink error details. |
| Write succeeds but query is empty | Query `emqx_data.emqx_messages` on the same MySQL instance. Match the current event ID and allow for asynchronous delivery or configured batching delay. |
| Duplicate rows | Check retries and application retransmission. Use a stable business event ID and a deliberate uniqueness/upsert strategy if deduplication is required. |

## Clean Up

Delete this tutorial's rule, then Sink `docs_mysql_sink`, then Connector `docs_mysql` in Dashboard. If you created the optional client-event rule below, remove that rule and its Sink first. Check linked resources before removing a Connector used by another integration.

The following commands remove the test database and its data. Run them only for the container created above:

```bash
docker stop docs-di-mysql
docker rm -v docs-di-mysql
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with [Redis](data-bridge-redis.md) or another integration. When all integration tutorials are finished, follow the [shared test environment cleanup in the HTTP tutorial](data-bridge-webhook.md#clean-up). Skip HTTP-specific resources you did not create.

## Options and Behavior

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). A successful sample write does not establish a delivery guarantee for failures or restarts.

### SQL Template Compatibility

Starting from EMQX 6.3.1, batch mode validates SQL templates with a restricted parser when creating the Sink. Use a single MySQL `INSERT INTO ... VALUES` statement with one configured row. Constants, placeholders inside string literals, arithmetic expressions, functions, conditional expressions, and `ON DUPLICATE KEY UPDATE` are supported. Assignment expressions in the `ON DUPLICATE KEY UPDATE` clause cannot contain placeholders. SQL comments, additional statements, and placeholders in identifiers are not supported.

EMQX disables the MySQL `ANSI_QUOTES` and `NO_BACKSLASH_ESCAPES` SQL modes on its connections, including composite modes that re-enable them. Before upgrading, revise templates that depend on these modes or use unsupported syntax.

If the rule can omit a template field, enable **Undefined Vars as Null** to write SQL `NULL` for the missing value. With the default setting disabled, the string `undefined` might be written. Check that the destination column accepts `NULL` before enabling this setting.

### Record Client Events

This optional variant uses a separate rule and Sink. Create its event table in `emqx_data`, then reuse the Connector:

```sql
CREATE TABLE emqx_client_events (
  id INT AUTO_INCREMENT PRIMARY KEY,
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

Use this rule SQL:

```sql
SELECT clientid, event, timestamp
FROM "$events/client/connected", "$events/client/disconnected"
```

Use this Sink SQL template:

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  FROM_UNIXTIME(${timestamp}/1000)
)
```

Connect and disconnect a test MQTT client after saving the event rule. Query the event table and match that client ID and the new event timestamps:

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-mysql-pub';
```

You should find the corresponding `client.connected` and `client.disconnected` events. Reusing an old client ID can return historical events as well. Current event topic names use slashes; older underscore aliases remain supported for compatibility. See the [event field reference](rule-sql-events-and-fields.md).
