---
description: "Insert MQTT temperature and humidity readings into a QuasarDB time-series table."
---

# Send MQTT Data to QuasarDB

Insert MQTT temperature and humidity readings into a QuasarDB time-series table.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

<!-- Draft: The QuasarDB server was started. End-to-end acceptance requires a compatible ODBC runtime on the EMQX host. Run Publish and Verify and confirm the expected row in QuasarDB. Connector-to-destination delivery has not been verified. -->

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Use a QuasarDB deployment and install/register its ODBC driver and C API library in the EMQX runtime on every node. The driver's CPU architecture and shared-library dependencies must match that runtime; an ARM64 database server does not make an x86 ODBC driver usable inside an ARM64 EMQX container. Define the `qdb` DSN in `odbc.ini`, pointing to the registered driver. Supply the cluster IP address and credentials/public key required by your deployment. The documented connector URI uses an **IP address**, for example `qdb://127.0.0.1:2836`, rather than a hostname.

On every EMQX node, install the QuasarDB C API library and the matching ODBC driver for the runtime architecture. Extract the driver to a persistent directory readable by EMQX. Register it under `[qdb_odbc_driver]` in `odbcinst.ini` and point `Driver` and `Setup` to the extracted `libqdb_odbc_driver.so`. In `odbc.ini`, add a DSN section such as `[qdb]` with `Driver = qdb_odbc_driver`. Enter `qdb` in the Connector’s **ODBC Data Source Name**. For installation packages and platform instructions, see the [QuasarDB ODBC documentation](https://doc.quasar.ai/master/user-guide/integration/odbc.html).

In the QuasarDB shell, create the test table.

```sql
CREATE TABLE temp_hum (temp DOUBLE, hum DOUBLE);
```

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **QuasarDB** and name the Connector `docs_quasardb`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Server URI | `qdb://<IP-address>:2836`, using your actual address |
   | ODBC Data Source Name | `qdb` |
   | Username / Password | User name and secret key, if configured |
   | Cluster Public Key | The cluster public key, if configured |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_quasardb_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT payload.temp AS temp, payload.hum AS hum
   FROM "t/#"
   ```

3. Click **Add Action**, choose **QuasarDB**, and create a new Action (Sink). Name it `docs_quasardb_sink` and select the Connector created above.
4. Set **SQL Template** to the INSERT below. Set **Health Check Table** to `temp_hum`; EMQX 6.3.1 exposes this Action parameter and uses it to probe the table.

   ```sql
   INSERT INTO temp_hum($timestamp, temp, hum)
   VALUES (now(), ${temp}, ${hum})
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-quasardb-001 -t t/1 -m '{"temp":27.51,"hum":41.81}'
```

In the QuasarDB shell, run:

```sql
SELECT * FROM temp_hum;
```

Find a new row with `temp=27.51` and `hum=41.81`. Match its time to this test and use different values for later test runs.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Destination-specific check | Check the ODBC DSN, driver path, cluster IP address, and explicit `temp`/`hum` aliases. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

For **EMQX 6.3.1**, the action validates the `INSERT INTO ... VALUES (...)` structure and escapes values according to their SQL context. Numeric placeholders remain unquoted; text is quoted automatically, or can be explicitly single-quoted to force text. NUL values are unsupported by the QuasarDB query API. Do not infer SQL preparation behavior from another database connector. This Sink supports INSERT templates; UPDATE and DELETE templates are not supported. **Health Check Table** uses `SHOW TABLE temp_hum` to probe table existence; a healthy probe does not prove that a message was inserted.

The connector defaults to a connection pool of `8`, a connection timeout of `5s`, and a startup timeout of `5s`. The connector and Sink both default to a health check interval of `15s` and a health check timeout of `60s`. The Sink's health check jitter defaults to `0ms`.

The Sink defaults to `16` buffer workers, up to `256MB` of buffered data per worker, and a request TTL of `45s`. It uses asynchronous requests by default, with up to `100` requests in flight. The default batch size is `100` records and the default batch time is `100ms`. Set **Batch Size** to `1` to send records individually.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.
