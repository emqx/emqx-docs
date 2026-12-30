---
description: "Write MQTT payloads to SQL Server using an ODBC-enabled EMQX deployment."
---

# Send MQTT Data to Microsoft SQL Server

Write MQTT payloads to SQL Server using an ODBC-enabled EMQX deployment.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

Applies to EMQX Enterprise 6.3.1. Message writes, client events, and the Unicode variant below were verified with FreeTDS 1.3.17 and SQL Server 2022 CU15. The test used native ARM64 EMQX with an x86 SQL Server container under emulation. It verifies these examples; Microsoft does not support that emulated database deployment for production.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use a SQL Server deployment and a database user with access to the test table. Install either Microsoft ODBC Driver 18 or FreeTDS **in the EMQX runtime on every node**, including inside the image for a container deployment. Register the driver in `odbcinst.ini` under the case-sensitive name `ms-sql`, or use your chosen name consistently. The EMQX image does not include Microsoft ODBC Driver 18; review the driver license and [Microsoft installation instructions](https://learn.microsoft.com/en-us/sql/connect/odbc/linux-mac/installing-the-microsoft-odbc-driver-for-sql-server).

Choose a SQL Server host supported by Microsoft. Its Linux containers require an Intel or AMD x86-64 Linux host; [Microsoft does not support Rosetta, QEMU, or other emulation environments](https://learn.microsoft.com/en-us/sql/linux/sql-server-linux-docker-container-deployment). The EMQX client driver must match the EMQX process architecture, which can differ from the database server's architecture.

When extending the official EMQX 6.3.1 container, inspect its base image first: the hardened Debian runtime has no package manager or `root` user entry. Use a compatible build stage to supply the ODBC driver and its dependencies, or install the driver alongside a supported package deployment. An older `USER root` / `apt-get` Dockerfile cannot be applied unchanged.

In a SQL Server client connected to your test database, create the message table:

```sql
CREATE TABLE dbo.t_mqtt_msg (id int PRIMARY KEY IDENTITY(1000000001,1) NOT NULL,
                             msgid   VARCHAR(64) NULL,
                             topic   VARCHAR(100) NULL,
                             qos     tinyint NOT NULL DEFAULT 0,
                             payload VARCHAR(100) NULL,
                             arrived DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP);
GO
```

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Microsoft SQL Server** and name the Connector `docs_sqlserver`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server Host | SQL Server hostname and explicit port, including for named instances |
   | Database Name | The database containing `dbo.t_mqtt_msg` |
   | Username / Password | Your SQL Server application account |
   | SQL Server Driver Name | `ms-sql`, matching the installed driver registration |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_sqlserver_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **Microsoft SQL Server**, and create a new Action (Sink). Name it `docs_sqlserver_sink` and select the Connector created above.
4. Set **SQL Template** to the INSERT below. This example uses the ordinary text path. Read the Unicode handling reference before adapting the schema and rule for a different representation.

   ```sql
   INSERT INTO dbo.t_mqtt_msg(msgid, topic, qos, payload)
   VALUES (${id}, ${topic}, ${qos}, ${payload})
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

### SQL Template Compatibility

Starting from EMQX 6.3.1, EMQX parses the SQL template when creating the Sink, escapes placeholder values based on their SQL context, and rejects unsupported syntax. The template must be a single Microsoft SQL Server `INSERT INTO ... VALUES` statement with one configured row. Placeholders are supported in value positions and inside string literals. SQL comments, additional statements, multiple configured rows, and placeholders in identifiers are not supported.

This validation can reject templates that earlier versions accepted. Revise any incompatible templates before upgrading.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-001 -t t/1 -m '{"sample_id":"docs-sqlserver-001","msg":"hello Microsoft SQL Server"}'
```

In `sqlcmd` connected to the configured database, run:

```sql
SELECT topic, payload FROM dbo.t_mqtt_msg WHERE topic = 't/1';
GO
```

Find the exact payload containing `docs-sqlserver-001`.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Confirm the ODBC driver is installed inside the EMQX runtime on every node and `ms-sql` matches its case-sensitive registration. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

For a named SQL Server instance, specify its explicit port in **Server Host**. For FreeTDS, install unixODBC and the FreeTDS ODBC driver for the EMQX runtime architecture. In the `[ms-sql]` section of `odbcinst.ini`, set `Driver` to the installed `libtdsodbc.so` path. If your distribution supplies a separate setup library, set `Setup` to that library. The section name is case-sensitive and must match the Connector setting.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.

### Record Client Events

This optional variant uses a separate rule and Sink. Create its event table in the same database, then reuse the Connector:

```sql
CREATE TABLE dbo.t_mqtt_events (id int PRIMARY KEY IDENTITY(1000000001,1) NOT NULL,
                                clientid VARCHAR(255) NULL,
                                event_type VARCHAR(255) NULL,
                                event_time DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP);
GO
```

Use this rule SQL:

```sql
SELECT
  *,
  floor(timestamp / 1000) as s_shift,
  timestamp mod 1000 as ms_shift
FROM
  "$events/client/connected", "$events/client/disconnected"
```

Use this Sink SQL template:

```sql
insert into dbo.t_mqtt_events(clientid, event_type, event_time) values ( ${clientid}, ${event}, DATEADD(MS, ${ms_shift}, DATEADD(S, ${s_shift}, '19700101 00:00:00:000') ) )
```

Connect and disconnect a test MQTT client after saving the event rule. Query the event table and match that client ID and the new event timestamps:

```sql
SELECT * FROM dbo.t_mqtt_events WHERE clientid = 'docs-sqlserver-001';
```

You should find the corresponding `client.connected` and `client.disconnected` events. Reusing an old client ID can return historical events as well. Current event topic names use slashes; the older underscore aliases remain supported for compatibility.

### Store Unicode Payloads

For CJK characters or emoji, use an `NVARCHAR` column and convert the MQTT payload to UTF-16 little-endian bytes in the rule. This separate example uses a topic outside the main rule's `t/#` filter.

In the same database, create:

```sql
CREATE TABLE dbo.t_mqtt_unicode (
  id int IDENTITY PRIMARY KEY,
  payload NVARCHAR(100)
);
GO
```

Create a separate rule with this SQL, then attach a new SQL Server Sink using the existing Connector:

```sql
SELECT sqlserver_bin2hexstr(str_utf16_le(payload)) AS payload
FROM "docs/sqlserver/unicode"
```

Use this Sink template. Leave the hex-value placeholder unquoted so SQL Server receives binary data:

```sql
INSERT INTO dbo.t_mqtt_unicode(payload)
VALUES (CONVERT(NVARCHAR(100), ${payload}))
```

Publish from your MQTT client machine, using the same broker settings as the main task:

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-unicode-001 \
  -t docs/sqlserver/unicode -m '温度🌡️'
```

Query the newest row in SQL Server:

```sql
SELECT TOP (1) payload,
  CONVERT(VARCHAR(MAX), CONVERT(VARBINARY(MAX), payload), 2) AS utf16_hex
FROM dbo.t_mqtt_unicode
ORDER BY id DESC;
GO
```

Confirm `payload` is `温度🌡️` and `utf16_hex` is `296EA65E3CD821DF0FFE`. The hex check remains useful if your terminal cannot display the characters. Increase the column and conversion lengths together for longer application payloads. Remove this variant's rule and Sink when finished.
