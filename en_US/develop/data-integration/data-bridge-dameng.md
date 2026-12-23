---
description: "Use an EMQX rule and a Dameng Sink to store MQTT messages in Dameng Database (DM8)."
---

# Send MQTT Data to Dameng

Use an EMQX rule and a Dameng Sink to store MQTT messages in [Dameng Database (DM8)](https://www.dameng.com/).

The [rule engine](rules.md) selects fields from messages on `docs/dameng`. The Sink inserts them into `SYSDBA.t_mqtt_msg` through ODBC. You can also use rule SQL to transform data before writing it to DM8. Publish two messages and query the table to verify both writes.

## Before You Begin

- Use EMQX Enterprise 7.0 or later with Dashboard access to manage connectors and rules.
- Install `mosquitto_pub`. The example publishes to `docs/dameng` on `127.0.0.1:1883` without authentication. Adjust the address and credentials for your deployment.
- Prepare a DM8 client and a DM8 instance accessible from every EMQX node. This example uses `SYSDBA` for testing. In production, use a dedicated account that can read column metadata and insert rows. Update the schema name in all SQL examples as needed.

## Install and Configure the ODBC Driver

Install unixODBC and the DM8 ODBC driver on each EMQX node. Register the driver in `/etc/odbcinst.ini`. Adjust the library path to match your installation.

```ini
[DM8 ODBC DRIVER]
Description = ODBC DRIVER FOR DM8
Driver = /opt/dmdbms/bin/libdodbc.so
```

Check the configuration paths and driver registration. The Erlang/OTP `odbcserver` process looks for these files in `/etc/`. If they are under `/usr/local/etc/`, link them into `/etc/`.

```bash
odbcinst -j
odbcinst -q -d -n "DM8 ODBC DRIVER"
```

## Prepare the Destination

In the DM8 client, use an account with permission to create tables in the `SYSDBA` schema. Create the table before the Sink so EMQX can check the column types.

```sql
CREATE TABLE SYSDBA.t_mqtt_msg (
    msgid VARCHAR(64),
    topic VARCHAR(255),
    qos INTEGER,
    payload VARCHAR(1024)
);
```

## Create the Connector

1. In the Dashboard, go to **Integration** > **Connectors**. If the list is empty, select **DamengDB**. Otherwise, click **Create**, select **DamengDB**, and click **Next**.
2. Under **Configuration**, enter the following settings. Use your DM8 host, listening port, and credentials.

   | Field | Value |
   | --- | --- |
   | **Connector Name** | `dameng` |
   | **ODBC DSN** | Leave blank to connect directly. |
   | **Server Host** | `192.168.1.10` |
   | **Server Port** | `5237` in this example. The default is `5236`. |
   | **ODBC Driver** | `DM8 ODBC DRIVER` |
   | **Username** | `SYSDBA` |
   | **Password** | Password for the DM8 account |
   | **Charset** | `utf8` |

   If DM8 requires certificate files, set **SSL Certificate Directory** to their directory on each EMQX node. If the client private key is encrypted, enter its password in **SSL Certificate Password**.

3. Expand **Advanced Settings** and change **Health Check Interval** from the default of 15 seconds to 20 seconds.
4. Click **Test Connectivity**. When the test succeeds, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List**. Confirm that `dameng` is connected.

## Create the Rule and Sink

1. Go to **Integration** > **Rules** > **Create**. Set the rule ID to `write_to_dameng` and enter the following query in **SQL Editor**.

   ```sql
   SELECT id, topic, qos, payload
   FROM "docs/dameng"
   ```

2. Click **Add Action**. Set **Type of Action** to **DamengDB** and keep **Create Action** selected under **Action**.
3. Enter `dameng` in **Name** and select `dameng` under **Connectors**. Leave **Undefined Vars As Null** off.
4. In **SQL Template**, replace the default table name with `SYSDBA.t_mqtt_msg`. The template maps `id` to `msgid` and the remaining fields to columns of the same name. Leave the placeholders unquoted.

   ```sql
   INSERT INTO SYSDBA.t_mqtt_msg(msgid, topic, qos, payload)
   VALUES (${id}, ${topic}, ${qos}, ${payload})
   ```

5. Expand **Advanced Settings** and change **Query Mode** from the default asynchronous mode (`async`) to synchronous mode (`sync`).
6. Click **Test Connectivity**. When the test succeeds, click **Create**. Return to the rule page, confirm that the action is listed, and click **Save**.

## Publish and Verify

Publish two messages with distinct payloads at QoS 0.

```bash
mosquitto_pub -h 127.0.0.1 -p 1883 -t docs/dameng -q 0 -m 'dm8-001'
mosquitto_pub -h 127.0.0.1 -p 1883 -t docs/dameng -q 0 -m 'dm8-002'
```

In the DM8 client, query the same instance used by the connector.

```sql
SELECT msgid, topic, qos, payload
FROM SYSDBA.t_mqtt_msg
WHERE topic = 'docs/dameng' AND payload IN ('dm8-001', 'dm8-002')
ORDER BY payload;
```

Expect one row each for `dm8-001` and `dm8-002`, with distinct message IDs, topic `docs/dameng`, and QoS `0`. Each delivery inserts a row. Use new payloads in both the commands and the query when repeating the test.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector disconnected | Check driver registration, server address, port, and credentials on each node. |
| No rule matches | Check that the rule is enabled and the client publishes to `docs/dameng` on the correct broker. |
| Rule matches but the Sink fails | Check table permissions, column types, and the rule fields referenced by the template. |
| No rows returned | Wait for the batch to flush, then check the instance, schema, and payload filter. |

## Clean Up

In the Dashboard, delete the test rule `write_to_dameng`, then the `dameng` Sink and finally the `dameng` connector. Keep any shared resources. Remove `SYSDBA.t_mqtt_msg` only if you created it for this test and no longer need its data.

## Options and Behavior

### Connection Settings

| Parameter | Description |
| --- | --- |
| `server` | DM8 host (`host` or `host:port`). Required unless `dsn` is set. |
| `port` | DM8 port, default `5236`; used if `server` has no port. Ignored when `dsn` is set. |
| `username` / `password` | Login credentials. Without `dsn`, the username defaults to `SYSDBA`. With `dsn`, omit these fields to use the DSN credentials. |
| `driver` | ODBC driver name (e.g. `DM8 ODBC DRIVER`, requiring `/etc/odbcinst.ini`) or absolute driver `.so` path (e.g. `/opt/dmdbms/bin/libdodbc.so`). |
| `dsn` | Optional DSN in `odbc.ini`. Takes precedence over `server`, `port`, `driver`, and `charset`. |
| `charset` | Character set (passed to `Charset=`, e.g. `utf8`). |
| `pool_size` | Connection pool size, default `8`. |

There is no `database` connector parameter. Select the DM8 instance with `server`/`port` or `dsn`, and use a schema-qualified table name in the INSERT template.

To use a DSN, add this entry to `/etc/odbc.ini` on each node and restrict file access. Use this method if the username or password contains a semicolon.

```ini
[dm8]
Description = DM ODBC DSN
Driver = DM8 ODBC DRIVER
SERVER = 192.168.1.10
UID = SYSDBA
PWD = your-password
TCP_PORT = 5237
```

Run `isql dm8` and verify that `SELECT 1;` returns `1`. In the Dashboard, enter `dm8` in **ODBC DSN**. Leave **Username** and **Password** blank to use the DSN credentials.

### SQL Template Compatibility

Only `INSERT INTO ... (columns) VALUES (...)` action templates are supported in this release. The template must explicitly list the target columns, with one `${...}` placeholder per column in `VALUES`. Table and column names must be static. SQL keywords are case-insensitive.

`SELECT`, `UPDATE`, `DELETE`, `MERGE`, and other statement types are rejected when creating or updating an action, with the error `Only INSERT statements are supported`. `INSERT ... SELECT`, multiple statements, and `ON` clauses are also unsupported.

For both single-message and batched writes, EMQX binds message values separately from SQL. Quotes, backslashes, and SQL-looking payload text remain data, preventing SQL injection through message values.

The restriction applies to the Dameng action template. The rule engine still uses `SELECT` to select MQTT messages; the connector uses a fixed `SELECT 1` for health checks. You can run SQL directly in a database client to administer or inspect the database.

Character, numeric, boolean, and timestamp columns are supported. Binary, CLOB/NCLOB, and interval columns are rejected when creating the action. Values that exceed the declared column size or contain a NUL byte in character data are rejected. Encode binary data as text, such as Base64, and use a supported character column.

### Batch Writes and Missing Fields

| Parameter | Description |
| --- | --- |
| `sql` | Only an `INSERT` SQL template is accepted. Explicitly list the target columns and use `${...}` placeholders in `VALUES`. Column types are checked when the action is created. |
| `undefined_vars_as_null` | When `true`, unmatched variables are written as `null`; when `false` (default), they are treated as an error. |
| `resource_opts.batch_size` | Batch size, default `100`. |
| `resource_opts.batch_time` | Batch aggregation time, default `100ms`. |

Batch writes can reduce network round trips to DM8 by sending multiple rows in a single request. Single and batched writes use `odbc:param_query`. Each row in a batch must have the same number of columns. Do not escape message values manually.

To store client events, select the [event fields](rule-sql-events-and-fields.md) in a separate rule and match the Sink template to its output.

To manage connectors, rules, and Sinks (actions) programmatically, see [REST API](../../guides/api.md). Open `/api-spec.html` on your EMQX Dashboard host to view the endpoints and parameters for your version.
