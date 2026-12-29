---
description: "Map MQTT fields to a Snowflake table. Choose staged CSV uploads or the Snowpipe Streaming API before configuring credentials and resources."
---

# Store MQTT Messages in Snowflake

Map MQTT fields to a [Snowflake](https://docs.snowflake.com/en/user-guide/intro-key-concepts) table. Choose staged CSV uploads or the Snowpipe Streaming API before configuring credentials and resources.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare a Snowflake account, an administrator to create dedicated ingestion resources, and an ingestion identity. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Prepare Snowflake

Choose an upload mode first, then prepare the driver and Snowflake resources required for that mode.

### Choose Upload Mode

**Choose the mode first, as it determines how you configure both EMQX and your Snowflake environment.**

EMQX supports two modes for sending data to Snowflake:

| Mode       | Description                                                  | Requires ODBC |
| ---------- | ------------------------------------------------------------ | ------------- |
| Aggregated | EMQX buffers MQTT messages into local files, then uploads them to a Snowflake stage. A pipe, configured with a `COPY INTO` statement, automatically loads those staged files into a target table. For more details, see [Snowflake Snowpipe Documentation](https://docs.snowflake.com/en/user-guide/data-load-snowpipe-intro). | Yes           |
| Streaming | Sends rows through the Snowpipe Streaming HTTPS API. | No |

### Initialize Snowflake ODBC Driver for Aggregated Mode

Complete this subsection only for aggregated uploads. Install the Snowflake ODBC driver on every EMQX node that performs uploads, and configure a DSN readable by the EMQX service user. Streaming mode skips this subsection.

For more information, refer to the official [ODBC Driver](https://docs.snowflake.com/en/developer-guide/odbc/odbc) page and the [license agreement](https://sfc-repo.snowflakecomputing.com/odbc/Snowflake_ODBC_Driver_License_Agreement.pdf).

#### Initialize Snowflake ODBC Driver on Linux

EMQX provides an [installation script](https://github.com/emqx/emqx/blob/master/scripts/install-snowflake-driver.sh) designed specifically for the quick deployment of the Snowflake ODBC driver on Debian-based systems (such as Ubuntu), along with the required system configuration.

**Note**

This script is for testing only, not a recommendation on how to set up the ODBC driver in production environments. You can refer to the official [installation instructions for Linux](https://docs.snowflake.com/en/developer-guide/odbc/odbc-linux).

**Run the Installation Script**

Copy the `scripts/install-snowflake-driver.sh` script to your local machine. Run `chmod a+x` to make the script executable, and run it with `sudo`:

```bash
chmod a+x scripts/install-snowflake-driver.sh
sudo ./scripts/install-snowflake-driver.sh
```

The script automatically downloads the Snowflake ODBC `.deb` installation package (e.g., `snowflake-odbc-3.4.1.x86_64.deb`) to the current working directory. It then installs the driver and updates the following system configuration files:

- `/etc/odbc.ini`: Adds the Snowflake data source configuration
- `/etc/odbcinst.ini`: Registers the Snowflake driver path

**Sample Configuration**

Run the following command to view the configurations in the `/etc/odbc.ini` file:

```
emqx@emqx-0:~$ cat /etc/odbc.ini

[snowflake]
Description=SnowflakeDB
Driver=SnowflakeDSIIDriver
Locale=en-US
PORT=443
SSL=on

[ODBC Data Sources]
snowflake = SnowflakeDSIIDriver
```

Run the following command to view the configurations in the  `/etc/odbcinst.ini` file:

```
emqx@emqx-0:~$ cat /etc/odbcinst.ini

[SnowflakeDSIIDriver]
APILevel=1
ConnectFunctions=YYY
Description=Snowflake DSII
Driver=/usr/lib/snowflake/odbc/lib/libSnowflake.so
DriverODBCVer=03.52
SQLLevel=1
UsageCount=1
```

#### Initialize Snowflake ODBC Driver on MacOS

To install and configure the Snowflake ODBC driver on macOS, follow these steps:

1. Install unixODBC, for example:

   ```
   brew install unixodbc
   ```

2. [Download and install iODBC](https://github.com/openlink/iODBC/releases/download/v3.52.16/iODBC-SDK-3.52.16-macOS11.dmg).

3. [Download and install the Snowflake ODBC driver](https://sfc-repo.snowflakecomputing.com/odbc/macuniversal/3.3.2/snowflake_odbc_mac_64universal-3.3.2.dmg).

4. Refer to [Installing and configuring the ODBC Driver for macOS](https://docs.snowflake.com/en/developer-guide/odbc/odbc-mac) for detailed installation and configuration instructions.

5. After installation, update the following configuration files:

   - Update permissions and configuration for the Snowflake ODBC driver:

     ```bash
     chown $(id -u):$(id -g) /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     echo 'ODBCInstLib=libiodbcinst.dylib' >> /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     ```

   - Create or update the `~/.odbc.ini` file to configure the ODBC connection:

     ```
     ; Merge these entries into the EMQX service user's .odbc.ini; preserve existing DSNs.
     [ODBC]
     Trace=no
     TraceFile=

     [ODBC Drivers]
     Snowflake = Installed

     [ODBC Data Sources]
     snowflake = Snowflake

     [Snowflake]
     Driver = /opt/snowflake/snowflakeodbc/lib/universal/libSnowflake.dylib
     ```

### Create a User Account and Set Up Snowflake Resources

Regardless of upload mode, you must configure your Snowflake environment, such as setting up a user account, database, and related resources for data ingestion. The following credentials will be required later for configuring the Connector and Sink in EMQX:

| Field                  | Value                                            | Description                                                  |
| ---------------------- | ------------------------------------------------ | ------------------------------------------------------------ |
| Data Source Name (DSN) | `snowflake` (aggregated only)                    | ODBC DSN configured in `/etc/odbc.ini`, used for aggregated uploads. |
| Username               | `snowpipeuser`                                   | Snowflake user used to authenticate connections. Must have appropriate privileges for either mode. |
| Password               | a separately managed credential, if used for ODBC                                 | Optional if using key-pair authentication.                   |
| Database Name          | `testdatabase`                                   | Snowflake database where the target table is located.        |
| Schema                 | `public`                                         | Schema within the database containing your table and pipe.   |
| Stage (aggregated)     | `emqx`                                           | Snowflake stage used to hold files before ingestion.         |
| Pipe (aggregated)      | `emqx`                                           | Pipe that loads data from the stage into the target table.   |
| Pipe (streaming)       | `emqxstreaming`                                  | Pipe created using `DATA_SOURCE(TYPE => 'STREAMING')` to ingest data via Snowpipe Streaming API. |
| Private Key            | Full PEM content or `file://<path to snowflake_rsa_key.private.pem>` | RSA private key used to sign JWTs for API authentication. Starting with EMQX 6.3.4, use the full PEM content for a streaming connector or aggregated Sink in a namespace. |

#### Generate an RSA Key Pair for the Pipe API

The aggregated connector can authenticate its **ODBC upload** with a password or key pair. Its Sink still needs the pipe user's RSA private key for Snowpipe API requests. Streaming uses the RSA key in the connector. Prepare a key pair for either end-to-end path.

Use a dedicated ingestion user and role. Keep keys readable only by the EMQX service user, at the same path on each node. For an encrypted key, set **Private Key Password**.

**If You Use Key Pair Authentication**

If you choose or are required to use RSA key pair authentication (e.g. for `streaming` mode), use the commands below to generate and configure the keys:

```bash
# Generate private key
openssl genrsa 2048 | openssl pkcs8 -topk8 -inform PEM -out snowflake_rsa_key.private.pem -nocrypt

# Generate public key
openssl rsa -in snowflake_rsa_key.private.pem -pubout -out snowflake_rsa_key.public.pem
```

When EMQX uses key-pair authentication (supported in both aggregated and streaming modes):

- EMQX uses the private RSA key to sign a JWT, which serves as a secure, verifiable identity token.
- Snowflake verifies the token’s signature using the public key.

For more information, refer to [Key-pair authentication and key-pair rotation](https://docs.snowflake.com/en/user-guide/key-pair-auth).

#### Set Up Snowflake Resources Using SQL

Run the following SQL only in a dedicated test database. Existing objects are not replaced; check their schemas before continuing. After generating the RSA key pair, set up the necessary Snowflake objects for either `aggregated` or `streaming` ingestion using SQL commands.

This includes:

- Creating a database and table
- Creating a stage and pipe (for `aggregated`)
- Creating a streaming pipe (for `streaming`)
- Creating a user and role, and granting access

1. In the Snowflake console, open the SQL Worksheet and execute the following SQL commands to create the database, table, stage, and pipe:

   ```sql
   USE ROLE accountadmin;

   -- Create a database to store your data (if not exists)
   CREATE DATABASE IF NOT EXISTS testdatabase;

   -- Create a table to receive MQTT data
   CREATE TABLE IF NOT EXISTS testdatabase.public.emqx (
       clientid STRING,
       topic STRING,
       payload STRING,
       publish_received_at TIMESTAMP_LTZ
   );

   -- Create a Snowflake stage for uploading files (aggregated mode only)
   CREATE STAGE IF NOT EXISTS testdatabase.public.emqx
   FILE_FORMAT = (TYPE = CSV PARSE_HEADER = TRUE FIELD_OPTIONALLY_ENCLOSED_BY = '"')
   COPY_OPTIONS = (ON_ERROR = CONTINUE PURGE = TRUE);

   -- Create a pipe for aggregated mode that copies from the stage
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqx AS
   COPY INTO testdatabase.public.emqx
   FROM @testdatabase.public.emqx
   MATCH_BY_COLUMN_NAME = CASE_INSENSITIVE;

   -- Create a pipe for streaming mode (direct ingestion)
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqxstreaming AS
   COPY INTO testdatabase.public.emqx (
       clientid,
       topic,
       payload,
       publish_received_at
   )
   FROM (
       SELECT
           $1:clientid::STRING,
           $1:topic::STRING,
           $1:payload::STRING,
           $1:publish_received_at::TIMESTAMP_LTZ
       FROM TABLE(DATA_SOURCE(TYPE => 'STREAMING'))
   );

   ```

   - The `COPY INTO` inside the pipe ensures Snowflake automatically loads staged or streamed data into your table.
   - The `$1:field` syntax in streaming pipes extracts fields from JSON payloads ingested via EMQX.

2. Create a dedicated user (e.g., `snowpipeuser`) for EMQX to authenticate with, and bind the RSA public key for that user:

   ```sql
   -- Create the user account
   CREATE USER IF NOT EXISTS snowpipeuser
       TYPE = SERVICE;

   -- Bind the RSA public key to the user
   ALTER USER snowpipeuser SET RSA_PUBLIC_KEY = '
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_1>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_2>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_3>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_4>
   ';
   ```

   **You need to remove the `-----BEGIN PUBLIC KEY-----` and `-----END PUBLIC KEY-----` lines from the PEM file, and include the remaining content-preserving line breaks.**

   This key is uploaded to the Snowflake user and stored inside Snowflake.

3. Create and assign the required role to the user for managing the Snowflake resources:

   ```sql
   CREATE ROLE IF NOT EXISTS snowpipe;

   -- Grant usage and read/write permissions
   GRANT USAGE ON DATABASE testdatabase TO ROLE snowpipe;
   GRANT USAGE ON SCHEMA testdatabase.public TO ROLE snowpipe;
   GRANT INSERT, SELECT ON testdatabase.public.emqx TO ROLE snowpipe;

   -- Aggregated mode requires access to stage and pipe
   GRANT READ, WRITE ON STAGE testdatabase.public.emqx TO ROLE snowpipe;
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqx TO ROLE snowpipe;

   -- Streaming mode requires permissions on the streaming pipe
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqxstreaming TO ROLE snowpipe;

   -- Link role to the user and set it as default
   GRANT ROLE snowpipe TO USER snowpipeuser;
   ALTER USER snowpipeuser SET DEFAULT_ROLE = snowpipe;
   ```

## Create a Snowflake Connector for Aggregated Mode

If you plan to use the aggregated upload mode in your Snowflake Sink, you need to create a Snowflake Connector to establish the connection with your Snowflake environment. This connector uses ODBC (via DSN) to connect through a stage.

1. Go to the Dashboard **Integration** -> **Connector** page.

2. Click the **Create** button in the top right corner.

3. Select **Snowflake** as the connector type and click next.

4. Enter the connector name, a combination of upper and lowercase letters and numbers. Here, enter `my-snowflake`.

5. Enter the connection information.

   - **Server Host**: The server host is the Snowflake endpoint URL, typically in the format `<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com`. You need to replace `<Your Snowflake Organization ID>-<Your Snowflake Account Name>` with the subdomain specific to your Snowflake instance.

   - **Account**: Enter your Snowflake Organization ID and Snowflake account name separated by a dash (`-`), which is part of the URL you use to access the Snowflake platform and can be found in your Snowflake console.

   - **Data Source Name (DSN)**: Enter `snowflake`, which corresponds to the DSN configured in the `.odbc.ini` file during ODBC driver setup.

   - **Username**: Enter `snowpipeuser`, as defined during the previous setup process.

   - **Password**: The password for authenticating with Snowflake via ODBC using username/password authentication. This field is optional:

     - You may enter the password here, using your managed ODBC credential, as defined during the previous setup process;

     - Or configure it in `/etc/odbc.ini`;

     - If using key-pair authentication instead, leave this field blank.

       **Use either Password or Private Key for authentication, not both. If neither is configured here, ensure the appropriate credentials are set in `/etc/odbc.ini`.**

   - **Private Key Path**: The absolute file path to the private RSA key used for authenticating with Snowflake via ODBC. This path must be consistent across all nodes of the cluster. For example:
      `/etc/emqx/certs/snowflake_rsa_key.private.pem`.

   - **Private Key Password**: The password used to decrypt the private RSA key file, if the key is encrypted. Leave this field blank if the key was generated without encryption (i.e., with the `-nocrypt` option in OpenSSL).

   - **Proxy**: Configuration settings for connecting to Snowflake through an HTTP proxy server. HTTPS proxies are **not** supported. By default, no proxy is used. To enable proxy support, select the `Enable Proxy` and provide the following:

     - **Proxy Host**: The hostname or IP address of the proxy server.
     - **Proxy Port**: The port number used by the proxy server.

6. Enable TLS for the Snowflake HTTPS endpoint. For more information about TLS connection, see [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access). TLS must be enabled for streaming mode, as communication is over HTTPS.

7. Advanced settings (optional): See [Advanced Settings](#advanced-settings).

8. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can connect to the Snowflake.

9. Click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

## Create a Snowflake Streaming Connector

If you plan to use the streaming upload mode in your Snowflake Sink, you need to create a Snowflake Streaming Connector to establish the connection with your Snowflake environment. This connector uses HTTPS and the Snowpipe Streaming REST API.

1. Go to the Dashboard **Integration** -> **Connector** page.
2. Click the **Create** button in the top right corner.
3. Select **Snowflake Streaming** as the connector type and click next.
4. Enter the connector name, a combination of upper and lowercase letters and numbers. Here, enter `my-snowflake-streaming`.
5. Enter the connection information.

   - **Server Host**: The server host is the Snowflake endpoint URL, typically in the format `<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com`. You need to replace `<Your Snowflake Organization ID>-<Your Snowflake Account Name>` with the subdomain specific to your Snowflake instance.
   - **Account**: Enter your Snowflake Organization ID and Snowflake account name separated by a dash (`-`), which is part of the URL you use to access the Snowflake platform and can be found in your Snowflake console.
   - **Pipe User**: The name of a Snowflake user account that has a role with permissions to operate the target Pipe, for example, `snowpipeuser`. The role must have at least the `OPERATE` and `MONITOR` privileges.
   - **Private Key Path**: The RSA private key EMQX uses to sign JWTs for Snowflake API authentication. Starting with EMQX 6.3.4, paste the full PEM-formatted private key content when configuring the connector in a namespace. In global configuration, you can also use a `file://` reference, such as `file:///etc/emqx/certs/snowflake_rsa_key.private.pem`.
   - **Private Key Password**: The password used to decrypt the private RSA key file, if the key is encrypted. Leave this field blank if the key was generated without encryption (i.e., with the `-nocrypt` option in OpenSSL).
   - **Proxy**: Configuration settings for connecting to Snowflake through an HTTP proxy server. HTTPS proxies are **not** supported. By default, no proxy is used. To enable proxy support, select the `Enable Proxy` and provide the following:
     - **Proxy Host**: The hostname or IP address of the proxy server.
     - **Proxy Port**: The port number used by the proxy server.
6. Enable TLS for the Snowflake HTTPS endpoint. For more information about TLS connection, see [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access). TLS must be enabled for streaming mode, as communication is over HTTPS.
7. Advanced settings (optional): See [Advanced Settings](#advanced-settings).
8. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can connect to the Snowflake.
9. Click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

## Create a Rule with Snowflake Sink

### Create a Rule with Defined SQL

1. Go to the Dashboard **Integration** -> **Rules** page.

2. Click the **Create** button in the top right corner.

3. Enter the rule ID `my_rule`, and input the following rule SQL in the SQL editor:

   ```sql
   SELECT
     clientid,
     unix_ts_to_rfc3339(publish_received_at, 'millisecond') as publish_received_at,
     topic,
     payload
   FROM
       "t/#"
   ```

   Use [the Dashboard SQL test](rule-get-started.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

   **For Snowflake integration, it is important that the selected fields exactly match the number of columns and their names of the table defined in Snowflake, so avoid adding extra fields or selecting from `*`.**

4. Add action to the rule by configuring a Sink.
   - If you want to write the rule processing results to Snowflake using the aggregated upload mode, refer to [Add Snowflake Sink with Aggregated Upload Mode](#add-snowflake-sink-with-aggregated-upload-mode).
   - If you want to write the rule processing results to Snowflake using the streaming upload mode, refer to [Add Snowflake Sink with Streaming Upload Mode](#add-snowflake-sink-with-streaming-upload-mode).
5. After the action is added, you will see the newly added Sink appear under the **Action Outputs** section. Click the **Save** button on the **Create Rule** page to complete the entire rule creation process.

### Add Snowflake Sink with Aggregated Upload Mode

1. On the **Create Rule** page, click **Add Action** under the **Action Outputs** section to add an action to the rule.

2. Select `Snowflake` from the **Action Type** dropdown list, keep the **Action** dropdown as the default `Create Action` option, or choose a previously created Snowflake action from the action dropdown. Here, create a new Sink and add it to the rule.

3. Enter the Sink's name (for example, `snowflake_sink`) and a brief description.

4. Select the `my-snowflake` connector created earlier from the **Connectors** dropdown. You can also click the create button next to the dropdown to quickly create a new connector in the pop-up box. The required configuration parameters can be found in [Create a Snowflake Connector for Aggregated Mode](#create-a-snowflake-connector-for-aggregated-mode).

5. Configure the settings for the aggregated upload mode.

   - **Database Name**: Enter `testdatabase`. This is the Snowflake database that was created for storing EMQX data.
   - **Schema**: Enter `public`, the schema within the `testdatabase` where the data table is located.
   - **Stage**: Enter `emqx`, the stage created in Snowflake for holding the data before loading it into the table.
   - **Pipe**: Enter `emqx`, the pipe automating the loading process from the stage to the table.
   - **Pipe User**: Enter `snowpipeuser`, the Snowflake user with the appropriate permissions to manage the pipe.
   - **Private Key**: The RSA private key used by the pipe user to securely access the Snowflake pipe.
     - **Plain Text**: Paste the full PEM-formatted private key content directly as a string. Starting with EMQX 6.3.4, use this format when configuring the Sink in a namespace.
     - **File Path**: For a Sink in global configuration, specify the path to the private key file with a `file://` prefix, for example, `file:///etc/emqx/certs/snowflake_rsa_key.private.pem`. The file path must be the same on all nodes in the cluster, and the EMQX application user must have read access. See [Load Secrets from a File](../../guides/configuration/secret-from-file.md).
   - **Private Key Password**: The password used to decrypt the private RSA key file, if the key is encrypted. Leave this field blank if the key was generated without encryption (i.e., with the `-nocrypt` option in OpenSSL).

   - **Aggregation Upload Format**: Currently, only `csv` is supported. Data will be staged to Snowflake in comma-separated CSV format.
   - **Column Order**: Select the order of the columns from the dropdown list based on your desired arrangement. The generated CSV file will be sorted first by the selected columns, with unselected columns sorted alphabetically afterward.
   - **Max Records**: Set the maximum number of records before aggregation is triggered. For example, you can set it to `1000` to upload after collecting 1000 records. When the maximum number of records is reached, the aggregation of a single file will be completed and uploaded, resetting the time interval.
   - **Time Interval**: Set the time interval (in seconds) at which aggregation occurs. For example, if set to `60`, data will be uploaded every 60 seconds even if the maximum number of records hasn’t been reached, resetting the maximum number of records.
   - **Proxy**: Configuration settings for connecting to Snowflake through an HTTP proxy server. HTTPS proxies are **not** supported. By default, no proxy is used. To enable proxy support, select the `Enable Proxy` and provide the following:
     - **Proxy Host**: The hostname or IP address of the proxy server.
     - **Proxy Port**: The port number used by the proxy server.

6. **Fallback Actions (optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](delivery.md#fallback-actions) for more details.

7. Expand **Advanced Settings** and configure the advanced setting options as needed (optional). For more details, refer to [Advanced Settings](#advanced-settings).

8. Before clicking **Create**, you can click **Test Connectivity** to test that the Sink can be connected to the Snowflake server.

9. Click the **Create** button to complete the Sink creation. After successful creation, the page will return to the rule creation, and the new Sink will be added to the rule actions.

### Add Snowflake Sink with Streaming Upload Mode

1. On the **Create Rule** page, click **Add Action** under the **Action Outputs** section to add an action to the rule.
2. Select `Snowflake Streaming` from the **Action Type** dropdown list, keep the **Action** dropdown as the default `Create Action` option, or choose a previously created Snowflake action from the action dropdown. Here, create a new Sink and add it to the rule.
3. Enter the Sink's name (for example, `snowflake_sink_streaming`) and a brief description.
4. Select the `my-snowflake-streaming` connector created earlier from the connector dropdown. You can also click the create button next to the dropdown to quickly create a new connector in the pop-up box. The required configuration parameters can be found in [Create a Snowflake Streaming Connector](#create-a-snowflake-streaming-connector).
5. Configure the settings for the streaming upload mode.
   - **Database Name**: Enter `testdatabase`. This is the Snowflake database that was created for storing EMQX data.
   - **Schema**: Enter `public`, the schema within the `testdatabase` where the data table is located.
   - **Pipe**: Enter `emqxstreaming`, the name of the Snowflake Streaming pipe created using a SQL statement. The name must match exactly as defined in Snowflake.
   - **HTTP Pipelining**: The maximum number of HTTP requests that can be sent without waiting for responses. Default: `100`.
   - **Connect Timeout**: The time limit for establishing a connection to Snowflake before the attempt is aborted. Default: `15` seconds.
   - **Connection Pool Size**: The maximum number of concurrent connections EMQX can maintain to Snowflake for this Sink. Default: `8`.
   - **Max Inactive**: The maximum amount of time an idle connection can remain open before being closed. Default: `10` seconds.
6. **Fallback Actions (optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](delivery.md#fallback-actions) for more details.
7. Expand **Advanced Settings** and configure the advanced setting options as needed (optional). For more details, refer to [Advanced Settings](#advanced-settings).
8. Before clicking **Create**, you can click **Test Connectivity** to test that the Sink can be connected to the Snowflake server.
9. Click the **Create** button to complete the Sink creation. After successful creation, the page will return to the rule creation, and the new Sink will be added to the rule actions.

## Verify Delivery

On the MQTT client machine, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"snowflake-001","temperature":25.6}'
```

For aggregated uploads, wait for **Time Interval** or **Max Records** to trigger the upload and for the pipe to load the file. Then query Snowflake:

```sql
SELECT clientid, topic, payload, publish_received_at
FROM testdatabase.public.emqx
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

Confirm `snowflake-001` in the payload. A staged file is an intermediate checkpoint; it does not prove the pipe loaded the table. Inspect pipe load errors and column types if upload succeeds but the row is absent. `ON_ERROR = CONTINUE` can skip invalid rows, so check rejected-row details as well as successful rows.

## Advanced Settings

Both Snowflake Sinks use the following Action `resource_opts` defaults. Use the Sink’s **Advanced Settings** to adjust them.

| Setting | Default | Meaning |
| --- | --- | --- |
| `worker_pool_size` | `16` | Number of buffer workers. |
| `request_ttl` | `45s` | Maximum lifetime of a buffered request. |
| `health_check_interval` | `15s` | Interval between health checks. |
| `health_check_interval_jitter` | `0ms` | Upper bound of the random delay added to the health check interval. |
| `health_check_timeout` | `60s` | Health check deadline. |
| `max_buffer_bytes` | `256MB` | Maximum buffered bytes per worker. |
| `query_mode` | `async` | Use `sync` to wait for the action result or `async` to submit work asynchronously. |
| `batch_size` | `100` | Maximum number of records in an action batch. Set to `1` to submit records individually. |
| `batch_time` | `10ms` | Maximum time to wait for an action batch to fill. |
| `inflight_window` | `100` | Maximum concurrent requests awaiting a response per buffer worker in asynchronous mode. |

In aggregated mode, the file aggregation settings separately determine when EMQX finalizes a file for upload. The aggregated Connector also uses its own `resource_opts.health_check_timeout` for its ODBC health check. See [batching](delivery.md#batching) and [buffer and expiry settings](delivery.md#buffers-and-expiry).

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at snowflake. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
