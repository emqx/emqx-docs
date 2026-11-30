# Trace

Real-time filtering logs for the ClientID or Topic or IP for debugging.

## Create module

Open [EMQX Dashboard](http://127.0.0.1:18083/#/modules), click the "Modules" tab on the left, and choose to add:

![image-202112140001](./assets/trace_module.png)

Select the trace module, no need to configure parameters, directly open.

## Trace ClientID

1. Select the type as `ClientID`.
2. Fill in the specific ClientID information that needs to be traced.
3. Select the start and end time, if the start time is less than or equal to the current time, it will start from the current time by default.
![image-202112140002](./assets/trace_create_clientid.png)
![image-202112140003](./assets/trace_clientid.png)

Starting with e4.4.39, enable **Packet Log** (`packet_log`) in the Tracer module settings to include the traced client's MQTT packet contents. This option is off by default and applies only to active ClientID traces at the `debug` level.

You can see the Trace record after successful creation in the list, you can view it, or download the log.
The log contains events captured for the specified ClientID.

## Trace Topic

1. Select the type as `Topic`;
2. Fill in the Topic information that needs to be traced(wildcard characters are supported);
3. Select the start and end time, if the start time is less than or equal to the current time, it will start from the current time by default.

![image-202112140004](./assets/trace_create_topic.png)

You can see the Trace record after successful creation in the list, you can view it, or download the log.
The log contains Publish/Subscribe/UnSubscribe information for the current topic on EMQX.

## Trace IP

1. Select the type as `IP Address`;
2. Fill in the IP Address information that needs to be traced;
3. Select the start and end time, if the start time is less than or equal to the current time, it will start from the current time by default.

![image-202112140005](./assets/trace_create_ip.png)

You can see the Trace record after successful creation in the list, you can view it, or download the log.
The log contains events captured for clients at the specified IP address.

![image-202112140006](./assets/trace_list.png)

### Notes

1. Up to 30 trace logs can be saved. 
2. Each trace log file has a configurable size limit per node. When the file reaches its limit, EMQX stops appending to it. See [Configure Trace Settings](#configure-trace-settings).
3. You can choose to stop logging manually, or wait until the end time to stop automatically.
4. The size of the log file viewed in the list is the sum of the uncompressed file sizes.
5. Before e4.4.39, the EMQX cluster resumes unfinished traces after restart. Starting with e4.4.39, re-create a rate-limited trace if a restart interrupts it.

### Per-Node Rate Limit for Cluster Traces

Starting with e4.4.39, each cluster trace newly created through the Tracer module has a per-node rate limit. Set `max_log_rate` when creating the trace in the Dashboard or through the REST API. The default is 2,000 matching events per second per node. A node stops capturing logs for the trace if it exceeds the limit or encounters a capture error. Some queued events may be lost when capture stops. This rate limit and its statistics do not apply to local traces started with `emqx_ctl trace start`.

Create traces after all cluster nodes have been upgraded and are online. Re-create traces created before the upgrade to apply the limit. If a failure, restart, or Tracer module change interrupts a rate-limited trace, re-create it to resume capture.

For rate-limited cluster traces, check each node's status, stop reason, rates, and event counts in the Dashboard or through `GET /api/v4/trace/:name/statistics`. Traces created before the upgrade do not provide the new counters.

## Configure Trace Settings

To configure the parameters of the log tracing function, you can click the **Configuration** tab in the Trace module and configure the following settings:

![trace_config](./assets/trace_config.png)

- **Line Max Size** (`line_max_size`): Specifies the maximum number of characters per line in the trace log. Starting with e4.4.39, the allowed range is 40 to 8,192 characters. EMQX treats existing values of `0` or greater than `8192` as `8192`. Before e4.4.39, `0` means unlimited and the minimum nonzero value is `40`.
- **File Max Size** (`file_max_size`): Sets the maximum size of each trace log file per node. The default is 1 GiB (configured as `1GB`). Set it to `0` to disable the file size limit.
- **Client Process Max Heap Size**: If the log tracing type is **ClientID**, this setting determines the maximum heap memory size for the client process after log tracing is enabled. If the process heap exceeds this value, EMQX will terminate the process, causing the client connection to be disconnected. If non-zero, the minimum value is `1MB`. A value of `0` means there is no limit.
