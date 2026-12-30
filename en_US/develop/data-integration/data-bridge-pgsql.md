---
description: "Store MQTT messages in PostgreSQL with an EMQX rule and Sink, then query the destination rows to verify delivery."
---

# Store MQTT Messages in PostgreSQL

Create a rule that writes JSON telemetry to a PostgreSQL table. Publish a message, then query the table to confirm its arrival.

**Tested environment:** EMQX Enterprise 6.3.1, PostgreSQL 17.9, and MQTTX CLI 1.13.0 on a macOS ARM64 host with Docker Engine 29.8.2. The Connector, Sink, and rule were created in Dashboard. Both test messages were queried from PostgreSQL with the expected fields and timestamps.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and access to EMQX Dashboard. This tutorial uses a disposable local network and sample credentials. For an existing deployment, use a database address reachable **from EMQX**, a database account with the required table privileges, and TLS as appropriate.

If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment and continue to [Prepare PostgreSQL](#1-prepare-postgresql) below. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration. The setup starts the shared EMQX broker and preserves the data in any existing Quick Start container.

Use [Dashboard](http://127.0.0.1:18083) for this shared test environment. This separate node accepts MQTT clients without credentials; it does not inherit authentication or authorization settings from Quick Start. Keep it local and review the [security guide](../../guides/security-guide.md) before exposing a deployment to other computers.

<a id="1-prepare-postgresql"></a>

## Prepare PostgreSQL

Run on your computer. PostgreSQL is reachable by other containers on `emqx-integration-network`; this command does not publish its port to the host.

```bash
docker run -d --name docs-di-postgres --network emqx-integration-network --network-alias postgres -e POSTGRES_USER=emqx -e POSTGRES_PASSWORD=emqx-local-demo -e POSTGRES_DB=emqx_data postgres:17.9
docker exec docs-di-postgres pg_isready -U emqx -d emqx_data
```

Wait for **accepting connections**, then open the database shell:

```bash
docker exec -it docs-di-postgres psql -U emqx -d emqx_data
```

In `psql`, create the table:

```sql
CREATE TABLE mqtt_messages (
  id BIGSERIAL PRIMARY KEY,
  event_id TEXT NOT NULL,
  client_id TEXT,
  topic TEXT,
  temperature DOUBLE PRECISION,
  received_at TIMESTAMPTZ NOT NULL
);
```

Enter `\q` to leave `psql`. The application-level `event_id` makes the test message easy to find; this example does not implement deduplication.

<a id="2-connect-emqx-to-postgresql"></a>

## Connect EMQX to PostgreSQL

1. In Dashboard, open **Integration -> Connectors**. On an empty list, select the **PostgreSQL** card. If Connectors already exist, select **Create -> PostgreSQL -> Next**. Enter:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_postgres` |
   | Server Host | `postgres:5432` |
   | Database Name | `emqx_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Enable TLS | Off for this isolated local test environment |

2. Select **Test Connectivity** and confirm it succeeds, then select **Create**. In the **Created Successfully** dialog, select **Back to Connector List**. Confirm `docs_postgres` is connected before continuing.

`127.0.0.1` inside the EMQX container refers to that container, not PostgreSQL; use the network alias `postgres` in this test environment.

<a id="3-route-messages-to-the-table"></a>

## Route Messages to the Table

Open **Integration -> Rules -> Create**. Set **ID** to `docs_postgres_rule` and replace the SQL with:

```sql
SELECT
  payload.event_id AS event_id,
  payload.temperature AS temperature,
  clientid,
  topic,
  timestamp
FROM "docs/postgresql"
```

Select **Add Action**. Set **Type of Action** to **PostgreSQL** and leave **Action** at **Create Action**. Set **Name** to `docs_postgres_sink` and select `docs_postgres` in **Connectors**. Set **SQL Template** to:

```sql
INSERT INTO mqtt_messages(event_id, client_id, topic, temperature, received_at)
VALUES (${event_id}, ${clientid}, ${topic}, ${temperature}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

These placeholders are bound as prepared-statement parameters. Do not put quotes around them or add a trailing semicolon. Every placeholder must be selected by the rule.

Select **Create** in the Action form. Confirm `docs_postgres_sink` appears in **Action Outputs**, then select **Save** on the main rule page.

<a id="4-publish-and-verify"></a>

## Publish and Verify

1. Run on your computer:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-001","temperature":21.5}'
   ```

2. Query the target table:

   ```bash
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id = 'pg-001';"
   ```

   The result must contain `pg-001`, `docs-integration-pub`, `docs/postgresql`, and `21.5`. Writes in this test environment are asynchronous. If the row is not visible immediately, wait a few seconds and repeat the query. Allow for any batching delay you configure.

3. Publish a second event and query both IDs to distinguish a new receipt from the first row:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-002","temperature":21.5}'
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id IN ('pg-001', 'pg-002') ORDER BY id;"
   ```

   Both event IDs must appear with the expected client ID, topic, and temperature. Connector status and rule metrics help diagnose delivery; the database rows confirm this task's result.

## If the Row Is Missing

| Symptom | Check |
| --- | --- |
| Connector is disconnected | Database readiness, `postgres:5432`, shared Docker network, database name, credentials, and TLS settings. |
| Rule matched count does not increase | Exact topic `docs/postgresql`, rule enabled state, and the EMQX instance receiving the publication. |
| Rule matches but Sink fails | Table/column names, account privileges, selected aliases, prepared-statement support, and Sink error details. |
| Duplicate rows | Inspect retries and application retransmission. Use a stable business event ID and a deliberate uniqueness/upsert strategy if deduplication is required. |

## Record Connection Events

Use a separate rule and Sink to keep event fields distinct from message fields. In `emqx_data`, create:

```sql
CREATE TABLE emqx_client_events (
  id BIGSERIAL PRIMARY KEY,
  client_id TEXT,
  event TEXT,
  occurred_at TIMESTAMPTZ
);
```

Rule SQL:

```sql
SELECT clientid, event, timestamp
FROM "$events/client/connected", "$events/client/disconnected"
```

Sink SQL template, reusing the same Connector:

```sql
INSERT INTO emqx_client_events(client_id, event, occurred_at)
VALUES (${clientid}, ${event}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

Connect and disconnect a client with an identifiable client ID, then query that ID in `emqx_client_events`. Older event-topic aliases remain supported; use the current names above for new rules. See the [event field reference](rule-sql-events-and-fields.md).

## Production Settings

- Use a database account with only the permissions your SQL requires. Configure [TLS for external resources](../../guides/network/overview.md#tls-for-external-resource-access).
- **Disable Prepared Statements** is available from EMQX 5.7.1. Enable it only when your database service or pooler requires that mode; confirm support for your service and pooler version. Do not assume every PgBouncer transaction-pooling deployment has the same capabilities.
- The PostgreSQL integration also covers MatrixDB in the source documentation; verify its SQL and service compatibility for your deployment.
- Configure [buffering, expiry, retries, and fallback actions](delivery.md) for the required failure behavior. MQTT acknowledgement does not prove a committed database row.

## Clean Up

Delete this tutorial's rules, then their Sinks, then Connector `docs_postgres` in Dashboard. Removing a Connector used elsewhere affects those integrations, so check its linked resources first.

The following command removes the test database and its data. Run it only for the container created above:

```bash
docker stop docs-di-postgres
docker rm -v docs-di-postgres
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with [Kafka](data-bridge-kafka.md) or another integration. When all integration tutorials are finished, follow the [shared test environment cleanup at the end of the HTTP tutorial](data-bridge-webhook.md#clean-up) to remove the test broker and network and restart a preserved Quick Start container. Skip the HTTP-specific cleanup commands if you did not create that integration.

## Next Steps

- [Send messages to Kafka](data-bridge-kafka.md), then [receive Kafka messages in MQTT](data-bridge-kafka-receive.md), reusing the shared test environment.
- [Send messages to HTTP](data-bridge-webhook.md) if you started here and want to try an endpoint next.
- [Transform or filter rule output](rule-get-started.md).
- [Inspect delivery failures and metrics](delivery.md#metrics-and-health).
- [Choose another integration](data-bridges.md).
