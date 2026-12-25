---
description: "Write selected MQTT messages as JSON entries to rotating files on the EMQX node. Read the resulting file to verify the record."
---

# Store MQTT Messages in a Local Disk Log

Write selected MQTT messages as JSON entries to rotating files on the EMQX node. Read the resulting file to verify the record.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare a directory writable by the EMQX service user on each participating node. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Prepare the Log Directory

Create a dedicated directory on every EMQX node that runs the connector. Grant the EMQX service user read/write access. If EMQX runs in a container, the path is inside that container; mount persistent storage if records must remain after container removal. Do not point this test at an existing production log.

## Create a Connector

1. In the EMQX Dashboard, click **Integration** -> **Connectors** in the left navigation menu.
2. Click the **Create** button in the top right corner.
3. Select **Disk Log** as the connector type and click **Next**.
4. Enter the connector name, a combination of upper and lowercase letters and numbers. Here, enter `my-disk-log`.
5. Enter the connector parameters.
   - **Log Filepath**: Base path of the log files, for example, `/var/log/emqx/mqtt-trace.log`. The directory that contains the file must be writable by the EMQX system user.
   - **Maximum File Size**: Maximum file size for each file before rotation. Note: At least one entry is written to each log, so the final file size may exceed this maximum if a single log entry exceeds this value.
   - **Maximum Number of Files**: Maximum number of files in each file set. When time-based rotation is enabled, the limit applies separately to each hour or day.
   - **Rotation Period**: Select `hour` or `day` to start a file set at each period boundary. Select `None` to use only size-based rotation.
   - **Retention Period**: Specify how long to keep file sets from previous periods. The default value is `infinity`.
   - **Rotation Timezone**: Specify `UTC`, `local`, or a fixed UTC offset such as `+02:00` for determining period boundaries and filename timestamps. For details about these rotation settings, see [Log Rotation](disk-log.md#rotation-and-retention).
6. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can write logs to the configured path.
7. Click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

## Create a Rule with Disk Log Sink

1. Go to the Dashboard **Integration** -> **Rules** page.

2. Click the **Create** button in the top right corner.

3. Enter the rule ID `my_rule`, and input the following rule SQL in the SQL editor:

   ```sql
   SELECT
     *
   FROM
       "t/#"
   ```

   Use [the Dashboard SQL test](rule-get-started.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

4. Add an action, select `Disk Log` from the **Action Type** dropdown list, keep the action dropdown as the default `create action` option, or choose a previously created Disk Log action from the action dropdown. Here, create a new Sink and add it to the rule.

5. Enter the Sink's name and description.

6. Select the `my-disk-log` connector created earlier from the connector dropdown. You can also click the create button next to the dropdown to quickly create a new connector in the pop-up box. The required configuration parameters can be found in [Create a Connector](#create-a-connector).

7. Select the desired **Write Mode** (async or sync).

8. Set **Message Template** to `${.}` for this example, so the selected rule output is written as a JSON object.

9. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](delivery.md#fallback-actions) for more details.

10. Expand **Advanced Settings** and configure the advanced setting options as needed (optional). For more details, refer to [Advanced Settings](#advanced-settings).

11. Use the default values for the remaining settings. Click the **Create** button to complete the Sink creation. After successful creation, the page will return to the rule creation, and the new Sink will be added to the rule actions.

12. Back on the rule creation page, confirm that the Sink appears in **Action Outputs**, then click **Save**.

## Verify Delivery

On the MQTT client machine, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"disk-log-001","temperature":25.6}'
```

On the EMQX node that processed the message, inspect files matching the configured base name (for example, `/var/log/emqx/mqtt-trace.log.*`). Open the newest data file and confirm the JSON entry contains `disk-log-001`. Ignore `.idx` and `.siz` bookkeeping files. In a cluster, the record is written locally on the node that handles it; inspecting only another node is not a delivery check.

## Rotation and Retention

The Disk Log integration writes messages to a set of rotating files on the local file system. The configured **Log Filepath** is the base file path, not a directory. For example, if the base path is `/var/log/emqx/mqtt-trace.log`, the actual log files use a numeric suffix such as `mqtt-trace.log.1`.

Disk Log supports size-based and time-based rotation. Size-based rotation is always active:

- EMQX opens a new file and continues writing when the configured maximum file size is reached.
- When the configured maximum number of files is reached, EMQX discards the contents of the oldest file and reuses the file for new entries.
- Each log file is guaranteed to contain at least one complete entry, even if that entry exceeds the specified file size limit.

Time-based rotation starts a separate file set at each hour or day boundary. Configure the following connector fields:

| Field | Configuration Key | Description | Default |
| --- | --- | --- | --- |
| **Rotation Period** | `rotation.period` | Select `hour` or `day` to start a file set at each period boundary. Select `None` (`none`) to use only size-based rotation. | `None` (`none`) |
| **Retention Period** | `rotation.retention_period` | Specify how long EMQX keeps file sets from previous periods. EMQX removes expired file sets when the connector starts and after each period rotation. This option has no effect when `rotation.period` is `none`. | `infinity` |
| **Rotation Timezone** | `rotation.timezone` | Specify the timezone used to determine period boundaries and filename timestamps. Supported values are `UTC`, `local`, or a fixed UTC offset such as `+02:00`. | `UTC` |

When time-based rotation is enabled, EMQX inserts a hyphen (`-`) followed by a `YYYYMMDDHH` timestamp before the file extension. Hourly files use the hour of the period, for example, `mqtt-trace-2026062413.log.1`. Daily files use `00` as the hour, for example, `mqtt-trace-2026062400.log.1`. The `.N` suffix is always present. Each period's file set also includes `.idx` and `.siz` bookkeeping files.

The **Maximum File Size** and **Maximum Number of Files** settings apply separately to each period. To prevent files from being overwritten within a period, configure enough capacity for the maximum expected data volume during one hour or day. The approximate capacity of each period is **Maximum File Size** multiplied by **Maximum Number of Files**.

EMQX detects period boundaries during connector health checks. Therefore, the new period's file appears within the configured `resource_opts.health_check_interval` after the boundary.

The following example defines daily rotation with a 30-day retention period in `base.hocon`:

```hocon
connectors.disk_log.my_disk_log {
  filepath = "/var/log/emqx/mqtt-trace.log"
  max_file_size = "1GB"
  max_file_number = 24
  rotation {
    period = day
    retention_period = "30d"
    timezone = "UTC"
  }
}
```

**Important Notice**

Do not use an external `logrotate` rule with `copytruncate` on active Disk Log files. External truncation does not reset the size tracked in the `.siz` file and can cause unexpected rotations. Use the built-in time-based rotation for hourly or daily files.

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at disk-log. A Connected status alone does not prove delivery.

Do not use external `logrotate` with `copytruncate` on active Disk Log files. The built-in bookkeeping will not track that truncation. Rotation can overwrite older records; choose capacity and retention for the expected data volume.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.

## Advanced Settings

Use the Sink’s **Advanced Settings** to adjust these options. In a configuration file, they are under `resource_opts`.

| Setting | Configuration key | Default | What it controls |
| --- | --- | --- | --- |
| Buffer Pool Size | `worker_pool_size` | `16` | Number of workers that buffer writes. |
| Request TTL | `request_ttl` | `45s` | Maximum time a request may remain valid after entering the buffer. |
| Health Check Interval | `health_check_interval` | `15s` | Time between checks. |
| Max Buffer Queue Size | `max_buffer_bytes` | `256MB` | Maximum buffered data per worker. |
| Batch Size | `batch_size` | `1000` | Maximum records per batch. Set to `1` to send records individually. |
| Query Mode | `query_mode` | `async` | Synchronous (`sync`) or asynchronous (`async`) requests. |
| Inflight Window | `inflight_window` | `100` | Maximum outstanding requests in asynchronous mode. |

Set `inflight_window` to `1` to limit each buffer worker to one outstanding asynchronous batch. This setting does not establish a global write order across workers or nodes.
