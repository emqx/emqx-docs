---
description: "Write MQTT readings to a TimescaleDB hypertable."
---

# Send MQTT Data to TimescaleDB

Write MQTT readings to a TimescaleDB hypertable.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

Applies to EMQX Enterprise 6.3.1. The table creation, hypertable conversion, and MQTT write below were verified with TimescaleDB 2.17.2 on PostgreSQL 16.6. For another version, check its hypertable API before applying the schema.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

For a managed deployment, create a service in the Tiger Data console. Save its password and copy the database name, host, port, and username from the service overview. Connect with `psql` using the service connection URI with `sslmode=require`, then run the SQL below. For a self-hosted deployment, install and start TimescaleDB before running the SQL.

Connect a PostgreSQL client to the target database (`tsdb` in this example). As a database administrator, enable the installed extension if it is not already enabled, then create the table:

```sql
CREATE EXTENSION IF NOT EXISTS timescaledb;
CREATE TABLE sensor_data (
  time TIMESTAMPTZ NOT NULL,
  location TEXT NOT NULL,
  temperature DOUBLE PRECISION,
  humidity DOUBLE PRECISION
);
SELECT create_hypertable('sensor_data', 'time');
```

Confirm that this database contains the hypertable before configuring EMQX:

```sql
SELECT hypertable_schema, hypertable_name
FROM timescaledb_information.hypertables
WHERE hypertable_name = 'sensor_data';
```

Expect `public` and `sensor_data` when using the default schema. Give the Connector's database account permission to insert into this table; it does not need to be the administrator that installed the extension.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **TimescaleDB** and name the Connector `docs_timescaledb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | TimescaleDB SQL endpoint and port |
   | Database Name | `tsdb` |
   | Username / Password | Your TimescaleDB user |
   | TLS | Match the service’s connection requirements |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_timescaledb_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     payload.temp as temp,
     payload.humidity as humidity,
     payload.location as location
   FROM
       "t/#"
   ```

3. Click **Add Action**, choose **TimescaleDB**, and create a new Action (Sink). Name it `docs_timescaledb_sink` and select the Connector created above.
4. Set **SQL Template** to the INSERT below. This example uses the database clock for the `time` column. Leave prepared-statement placeholders unquoted and omit a trailing semicolon.

   ```sql
   INSERT INTO
   sensor_data (time, location, temperature, humidity)
    VALUES
     (NOW(), ${location}, ${temp}, ${humidity})
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timescaledb-001 -t t/1 -m '{"temp":24,"humidity":30,"location":"docs-timescaledb-001"}'
```

In the database client, run:

```sql
SELECT * FROM sensor_data WHERE location = 'docs-timescaledb-001' ORDER BY time DESC;
```

Confirm the row contains `temperature=24` and `humidity=30`.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Connect to database `tsdb`, query `public.sensor_data`, and remember that `NOW()` records the database write time. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

The insertion template uses database `NOW()` for the row time. This is write time, not the original device sampling time. For a managed Timescale service, use its endpoint, port, credentials, and TLS requirements; a local `postgres` account is not a managed-service default.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.
