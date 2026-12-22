# Command Line Interface

This page introduces all kinds of startup and administrative commands supported by EMQX and gives detailed introductions to ctl administrative commands.

## Startup Commands

EMQX supports some basic startup and administrative commands, which can be executed using the `emqx <command>` command.

Here are some commonly used startup and administrative commands:

| Command    | Description                                                  |
| ---------- | ------------------------------------------------------------ |
| start      | Start EMQX in daemon mode, without requiring an interactive shell during runtime. |
| console    | Start EMQX in Erlang or Elixir interactive shell. Used for debugging EMQX in a development environment, requiring interaction with EMQX. |
| foreground | Start EMQX in foreground mode, without using an interactive shell. Used to start EMQX in a development environment without running it in the background. |
| stop       | Stop the running EMQX node.                                  |
| ctl        | Manage and monitors EMQX. Executing `emqx ctl help` can get more detailed information. |

The following are advanced commands for development and debugging, and ordinary users usually don't need to care about them:

| Command        | Description                                                  |
| -------------- | ------------------------------------------------------------ |
| remote_console | Connect to the interactive shell of a remote EMQX node.      |
| attach         | Attach to a running EMQX node to perform interactive operations. |
| ertspath       | Retrieve the path of the EMQX Erlang library.                |
| root_dir       | Retrieve the path of the EMQX root directory.                |
| pid            | Retrieve the process ID of the running EMQX node.            |
| ping           | Check if the EMQX node is running.                           |
| check_config   | Validate if the EMQX configuration file is correct.          |
| console_clean  | Clear the output of the interactive shell console.           |
| escript        | Execute an Escript script on the EMQX node.                  |

## The ctl Commands

The EMQX `ctl` command provides multiple subcommands for managing and monitoring EMQX. The `ctl` command needs to be run after the EMQX service is started.

> EMQX also provides `emqx_ctl` command, which is an alias of `emqx ctl`.
> The `ctl` command remotely connects to the specified EMQX node by starting a hidden Erlang node, executes an Erlang remote call, and then prints the returned result. Therefore, it is advised to avoid excessive usage of the `ctl` command.

Below is a list of all the subcommands of the `ctl` command along with their brief descriptions. This section aims to introduce the functionality of the commands, while detailed parameter information can be viewed using the `help` command.

## status

This command is a quick inspection to see if the broker is up and running.

```bash
$ emqx ctl status
Node 'emqx@127.0.0.1' 5.8.7 is started
```

## broker

This command is to inspect the local broker running status, statistics and metrics.

```bash
$ emqx ctl broker
sysdescr  : EMQX Enterprise
version   : 5.8.7
datetime  : 2025-08-06T10:01:23.857678490+02:00
uptime    : 52 seconds
```

### broker stats

This command is used to view the statistics of the local broker, including the number of connections, sessions, subscriptions, topics, and other metrics.

```bash
$ emqx ctl broker stats
channels.count                : 0
channels.max                  : 0
cluster_sessions.count        : 0
cluster_sessions.max          : 0
connections.count             : 0
connections.max               : 0
delayed.count                 : 0
delayed.max                   : 0
durable_subscriptions.count   : 0
durable_subscriptions.max     : 0
live_connections.count        : 0
live_connections.max          : 0
retained.count                : 3
retained.max                  : 3
sessions.count                : 0
sessions.max                  : 0
suboptions.count              : 0
suboptions.max                : 0
subscribers.count             : 0
subscribers.max               : 0
subscriptions.count           : 0
subscriptions.max             : 0
subscriptions.shared.count    : 0
subscriptions.shared.max      : 0
topics.count                  : 0
topics.max                    : 0
```

### broker metrics

This command is used to view the metrics of the local broker, including authentication, authorization, message delivery, packet processing, and overload protection metrics.

```bash
$ emqx ctl broker metrics
authentication.failure        : 0
authentication.success        : 0
authentication.success.anonymo: 0
authorization.allow           : 0
authorization.cache_hit       : 0
authorization.cache_miss      : 0
authorization.deny            : 0
authorization.matched.allow   : 0
authorization.matched.deny    : 0
authorization.nomatch         : 0
authorization.superuser       : 0
bytes.received                : 0
bytes.sent                    : 0
client.auth.anonymous         : 0
client.authenticate           : 0
client.authorize              : 0
client.connack                : 0
client.connect                : 0
client.connected              : 0
client.disconnected           : 0
client.subscribe              : 0
client.unsubscribe            : 0
delivery.dropped              : 0
delivery.dropped.expired      : 0
delivery.dropped.no_local     : 0
delivery.dropped.qos0_msg     : 0
delivery.dropped.queue_full   : 0
delivery.dropped.too_large    : 0
messages.acked                : 0
messages.delayed              : 0
messages.delivered            : 0
messages.dropped              : 0
messages.dropped.await_pubrel_: 0
messages.dropped.no_subscriber: 0
messages.forward              : 0
messages.persisted            : 0
messages.publish              : 0
messages.qos0.received        : 0
messages.qos0.sent            : 0
messages.qos1.received        : 0
messages.qos1.sent            : 0
messages.qos2.received        : 0
messages.qos2.sent            : 0
messages.received             : 0
messages.sent                 : 0
messages.transformation_failed: 0
messages.transformation_succee: 0
messages.validation_failed    : 0
messages.validation_succeeded : 0
overload_protection.delay.ok  : 0
overload_protection.delay.time: 0
overload_protection.gc        : 0
overload_protection.hibernatio: 0
overload_protection.new_conn  : 0
packets.auth.received         : 0
packets.auth.sent             : 0
packets.connack.auth_error    : 0
packets.connack.error         : 0
packets.connack.sent          : 0
packets.connect.received      : 0
packets.disconnect.received   : 0
packets.disconnect.sent       : 0
packets.pingreq.received      : 0
packets.pingresp.sent         : 0
packets.puback.inuse          : 0
packets.puback.missed         : 0
packets.puback.received       : 0
packets.puback.sent           : 0
packets.pubcomp.inuse         : 0
packets.pubcomp.missed        : 0
packets.pubcomp.received      : 0
packets.pubcomp.sent          : 0
packets.publish.auth_error    : 0
packets.publish.dropped       : 0
packets.publish.error         : 0
packets.publish.inuse         : 0
packets.publish.received      : 0
packets.publish.sent          : 0
packets.pubrec.inuse          : 0
packets.pubrec.missed         : 0
packets.pubrec.received       : 0
packets.pubrec.sent           : 0
packets.pubrel.missed         : 0
packets.pubrel.received       : 0
packets.pubrel.sent           : 0
packets.received              : 0
packets.sent                  : 0
packets.suback.sent           : 0
packets.subscribe.auth_error  : 0
packets.subscribe.error       : 0
packets.subscribe.received    : 0
packets.unsuback.sent         : 0
packets.unsubscribe.error     : 0
packets.unsubscribe.received  : 0
session.created               : 0
session.discarded             : 0
session.resumed               : 0
session.takenover             : 0
session.terminated            : 0

```

## cluster

This command is used to view and manage the cluster status of nodes.

Note that the `join` command in EMQX for joining a cluster is a "request" sent to the node specified in the parameters, rather than an "invitation". In other words, the command `emqx ctl cluster join <OneOfTheClusteredNodes>` is used to send a request to join the cluster of the node specified by `<OneOfTheClusteredNodes>`, rather than having that node join its own cluster.

### cluster join \<Node\>

Use this command to join a node to the EMQX cluster where the specified node is located.

Ensure that the specified node is active and accessible.

```bash
$ emqx ctl cluster join emqx2@127.0.0.1
Failed to join the cluster: {node_down,'emqx2@127.0.0.1'}
```

### cluster leave

Use this command to remove the node from the current EMQX cluster.

```bash
$ emqx ctl cluster leave
Failed to leave the cluster: node_not_in_cluster
```

### cluster force-leave \<Node\>

Forcefully remove a node from the cluster.

Use this command to remove the specified node from the EMQX cluster forcefully.

::: tip Note

This operation may cause cluster state inconsistency, so use it with caution.

:::

```bash
$ emqx ctl cluster force-leave emqx2@127.0.0.1
Failed to remove the node from cluster: node_not_in_cluster
```

### cluster status [--json]

Use this command to view the status of the EMQX cluster.

The optional `--json` parameter displays the cluster status in JSON format.

```bash
$ emqx ctl cluster status
Cluster status: #{running_nodes => ['emqx@127.0.0.1'],stopped_nodes => []}
```

```bash
$ emqx ctl cluster status --json
{
  "stopped_nodes" : [

  ],
  "running_nodes" : [
    "emqx@127.0.0.1"
  ]
}
```

### cluster discovery enable

Enable and run automatic cluster discovery (if configured).

```bash
$ emqx ctl cluster discovery enable
Automatic cluster discovery enabled.
```

## clients

This command is to view and manage connected clients.

### clients list

View all clients currently connected to EMQX. This command can be used to monitor active clients and the number of connections.

:::tip
If a large number of clients are connected to the system, the `list` command may be time-consuming and resource-intensive.
:::

```bash
$ emqx ctl clients list
Client(emqx_c, username=undefined, peername=127.0.0.1:59441, clean_start=true, keepalive=60, session_expiry_interval=0, subscriptions=1, inflight=0, awaiting_rel=0, delivered_msgs=4530, enqueued_msgs=0, dropped_msgs=0, connected=true, created_at=1684736435155, connected_at=1684736435155)
Client(emqx_a, username=undefined, peername=127.0.0.1:59444, clean_start=true, keepalive=60, session_expiry_interval=0, subscriptions=1, inflight=0, awaiting_rel=0, delivered_msgs=4588, enqueued_msgs=0, dropped_msgs=0, connected=true, created_at=1684736441613, connected_at=1684736441613)
```

### clients show \<ClientId\>

View detailed connection information for a specific client.

```bash
$ emqx ctl clients show emqx_c
Client(emqx_c, username=undefined, peername=127.0.0.1:59441, clean_start=true, keepalive=60, session_expiry_interval=0, subscriptions=1, inflight=0, awaiting_rel=0, delivered_msgs=4680, enqueued_msgs=0, dropped_msgs=0, connected=true, created_at=1684736435155, connected_at=1684736435155)
```

### clients kick \<ClientId\>

Forcefully disconnect a specified client.

```bash
$ emqx ctl clients kick emqx_c
ok
```

### clients stats --file <path/to/file.csv>
Dumps per-client statistics to a CSV file, allowing system administrators to observe client activity and identify top-k busy clients.

```bash
$ emqx ctl clients stats path/to/file.csv
```

**Arguments:**

- Path to the output CSV file.
- `--batch` option controls how many clients to be processed in one batch. A smaller value reduces resource usage but increases the total execution time. (default is `1000`).
- `--sleep` option controls the pause duration (in milliseconds) between processing batches. Increasing this value can further reduce system impact at the cost of longer execution time. (default is `10ms`).

**Output Format:**

The generated CSV file will contain the following columns:

```sql
timestamp, clientid, recv_oct, recv_cnt, send_oct, send_cnt, subscriptions_cnt, awaiting_rel_cnt, mqueue_len, mqueue_dropped
```

Descriptions of each field:

- `timestamp`: UNIX timestamp in milliseconds when the data was collected
- `clientid`: MQTT client ID
- `recv_oct`: Total bytes received from the client
- `recv_cnt`: Starting from EMQX 6.3.3, this field reports the number of MQTT packets received and has the same value as the client's `recv_pkt` statistic. Before EMQX 6.3.3, it reported the number of socket `recv()` calls. The field is retained for backward compatibility.
- `send_oct`: Total bytes sent to the client
- `send_cnt`: Starting from EMQX 6.3.3, this field reports the number of MQTT packets sent and has the same value as the client's `send_pkt` statistic. Before EMQX 6.3.3, it reported the number of socket `send()` calls. The field is retained for backward compatibility.
- `subscriptions_cnt`: Number of subscriptions held by the client
- `awaiting_rel_cnt`: Number of QoS 2 messages awaiting PUBREL
- `mqueue_len`: Length of the client’s in-memory session message queue
- `mqueue_dropped`: Number of messages dropped from the in-memory session message queue

**Notes:**

- The command is designed for observability, not real-time telemetry.
- To avoid performance degradation, it throttles Erlang Term Storage (ETS) scans by sleeping periodically (e.g., 10ms every 1000 records).
- The resulting CSV can be used for offline analysis, visualizations, or further automated processing.

## session-top

Starting from EMQX 6.3.0, use the `session-top` command to identify sessions that retain the most MQTT payload bytes or have the longest message queues. The command reads cached session statistics from running cluster nodes that support `session-top` and writes the top sessions to a CSV file on the node where you run the command.

### Start a Session Scan

Run the following command to start a scan:

```bash
emqx ctl session-top --out <File> [--count <K>] [--sort <SortBy>] [--batch <Size>] [--sleep <Ms>]
```

The following example exports the 20 sessions with the most retained MQTT payload bytes:

```bash
emqx ctl session-top --out /tmp/session-top.csv --count 20 --sort total_payload_bytes
```

| Option | Description | Default |
| --- | --- | --- |
| `--out <File>` | Path of the CSV output file. This option is required, and the file must not already exist. | No default |
| `--count <K>` | Maximum number of sessions to export. The value must be from `1` to `1000`. | `10` |
| `--sort <SortBy>` | Field used to rank sessions. Supported values are `total_payload_bytes` and `mqueue_length`. | `total_payload_bytes` |
| `--batch <Size>` | Number of cached session records processed in each local scan batch. The value must be a positive integer. | `1000` |
| `--sleep <Ms>` | Delay in milliseconds between local scan batches. The value must be a non-negative integer. | `1` |

The scan runs asynchronously. Use `emqx ctl session-top status` to check its progress and completion status.

During a rolling upgrade, nodes running EMQX versions that do not support `session-top` are excluded from the scan.

Only one scan can be initiated from a node at a time. Each participating node also accepts only one local scan at a time. EMQX scans each participating node in batches to reduce the effect on the running cluster.

The CSV file contains the following columns:

```text
clientid,node,mqueue_length,total_payload_bytes,inflight_count
```

- `clientid`: MQTT client ID.
- `node`: EMQX node that owns the session.
- `mqueue_length`: Number of messages in the session message queue.
- `total_payload_bytes`: Total MQTT payload bytes retained by the in-memory session message queue and inflight window. This value excludes topics, headers, MQTT properties, and internal Erlang record overhead. Durable sessions report `0` because their buffered state is not held in these in-memory structures.
- `inflight_count`: Number of messages in the session inflight window.

The command reads these values from cached session statistics. The values can change during the scan.

If a remote node is already scanning, fails to start, or reports a scan error, the status output lists the node under `Bad replies`. The CSV contains results only from nodes that completed the scan.

If a remote node accepts the scan but does not return a result, the task remains in the `running` state, and EMQX does not write the CSV file. Check the task status and cancel the scan if necessary.

To log a throttled warning when an in-memory session's retained payload bytes exceed a threshold, set `sysmon.session.total_payload_bytes_high_watermark` to a value greater than `0`. The default value `0` disables the warning. The warning is for diagnosis only and does not limit buffered payload bytes or change message delivery, message queue eviction, inflight handling, or session takeover behavior. For configuration details, see the [EMQX Enterprise Configuration Manual](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/).

### Check the Scan Status

On the node that initiated the scan, run the following command to show the running scan or the latest finished scan:

```bash
emqx ctl session-top status
```

The latest finished status is retained until the next scan starts.

The status is local to the initiating node. Running the command on another node can return `idle` even when a scan initiated elsewhere is running.

### Cancel a Session Scan

On the node that initiated the scan, run the following command to cancel the running scan:

```bash
emqx ctl session-top cancel
```

Cancellation is best-effort across the cluster. A node might finish its local scan before it receives the cancellation request.

Running `cancel` on another node does not cancel a scan initiated elsewhere and reports that no `session-top` scan is running.

## topics

This command is to view all subscribed topics in current system.

### topics list

List all topics. This command can be used to monitor the number and distribution of topics.

:::tip Note

If there are a large number of topic subscriptions in the cluster, the `list` command may be time-consuming and resource-intensive.
:::

```bash
$ emqx ctl topics list
t/1 -> emqx@127.0.0.1
```

### topics show \<Topic\>

Show detailed information about a specific topic.

```bash
$ emqx ctl topics show t/1
t/1 -> emqx@127.0.0.1
```

## subscriptions

This command is to view, add or delete clients' subscriptions.

### subscriptions list

List all subscriptions.

```bash
$ emqx ctl subscriptions list
emqx_a -> topic:t/1 qos:0 nl:0 rh:0 rap:0
emqx_c -> topic:t/1 qos:0 nl:0 rh:0 rap:0
```

### subscriptions show \<ClientId\>

Show subscriptions for a specific client.

```bash
$ emqx ctl subscriptions show emqx_a
emqx_a -> topic:t/1 qos:0 nl:0 rh:0 rap:0
```

### subscriptions add \<ClientId\> \<Topic\> \<QoS\>

Manually add a subscription.

```bash
$ emqx ctl subscriptions add emqx_a t/1 1
ok
```

### subscriptions del \<ClientId\> \<Topic\>

Manually remove a subscription.

```bash
$ emqx ctl subscriptions del emqx_a t/1
ok
```

:::tip
When there are a large number of subscriptions in the system, the `list` command may be time-consuming and resource-intensive.
:::

## plugins

Use the `plugins` commands to view and manage plugins.

::: tip Node-Pinned Plugins

Starting from EMQX 6.2.4, the `plugins` commands behave differently for plugins configured in `node.pinned_plugins`:

- `plugins start`, `plugins stop`, and `plugins restart` manage only the exact version configured in `node.pinned_plugins` on the current node. Lifecycle commands targeting another version of the same plugin are rejected.
- `plugins allow`, `plugins install`, `plugins uninstall`, `plugins enable`, and `plugins disable` return a `plugin_pinned` error for a node-pinned plugin.
- A node-pinned plugin stopped through the CLI remains stopped until the node starts all plugins again, such as after a node restart or cluster join.

For details, see [Pre-Deploy a Node-Pinned Plugin](./extensions/plugin-management.md#pre-deploy-a-node-pinned-plugin).

:::

### plugins list

List plugins available on the current node, including node-pinned plugins.

```bash
emqx ctl plugins list
[]
```

### plugins describe \<Name-Vsn\>

Display detailed information about a plugin available on the current node.

```bash
emqx ctl plugins describe emqx_auth_mnesia-3.0.1
```

### plugins allow \<Name-Vsn\>

Grant the permission to install a specified plugin via the Dashboard.

```bash
emqx ctl plugins allow emqx_auth_mnesia-3.0.1
{
  "result" : "ok",
  "name_vsn" : "emqx_auth_mnesia-3.0.1",
  "action" : "do_allow_installation"
}
```

### plugins disallow \<Name-Vsn\>

Revoke the permission to install a specified plugin via the Dashboard.

```bash
emqx ctl plugins disallow emqx_auth_mnesia-3.0.1
{
  "result" : "ok",
  "name_vsn" : "emqx_auth_mnesia-3.0.1",
  "action" : "do_disallow_installation"
}
```

### plugins install \<Name-Vsn\> \[--cluster\]

Install a plugin package that is located in the plugin installation directory. Use `--cluster` to distribute and install the package on all running nodes.

```bash
emqx ctl plugins install emqx_auth_mnesia-3.0.1
emqx ctl plugins install emqx_auth_mnesia-3.0.1 --cluster
```

### plugins uninstall \<Name-Vsn\>

Uninstall a specified plugin.

```bash
emqx ctl plugins uninstall emqx_auth_mnesia-3.0.1
```

### plugins start \<Name-Vsn\>

Start a specified plugin.

```bash
emqx ctl plugins start emqx_auth_mnesia-3.0.1
```

### plugins stop \<Name-Vsn\>

Stop a specified plugin.

```bash
emqx ctl plugins stop emqx_auth_mnesia-3.0.1
```

### plugins restart \<Name-Vsn\>

Restart a specified plugin.

```bash
emqx ctl plugins restart emqx_auth_mnesia-3.0.1
```

### plugins disable \<Name-Vsn\>

Disable automatic startup of a plugin.

```bash
emqx ctl plugins disable emqx_auth_mnesia-3.0.1
```

### plugins enable \<Name-Vsn\> [Position]

Enable automatic startup of a plugin and specify the startup position.

```bash
emqx ctl plugins enable emqx_auth_mnesia-3.0.1 front
```

You can use `front`, `rear`, or `before Other-Vsn` to specify a relative position for adjusting the startup order. If no Position is provided, the configured plugins will remain in their original positions, and the new plugin will be appended at the end.

## vm

Inspect statistic data collected from the Erlang virtual machine.

### vm all

This command is used to view all information about Erlang VM, including CPU Load, memory usage, etc.

```bash
$ emqx ctl vm all
cpu/load1               : 13.16
cpu/load5               : 11.95
cpu/load15              : 9.75
memory/total            : 127648904
memory/processes        : 30427456
memory/processes_used   : 30426744
memory/system           : 97221448
memory/atom             : 2277809
memory/atom_used        : 2259843
memory/binary           : 668072
memory/code             : 48748792
memory/ets              : 10725432
process/limit           : 2097152
process/count           : 626
io/max_fds              : 8192
io/active_fds           : 0
ports/count             : 27
ports/limit             : 1048576
```

### vm load

This command is used to view the CPU load averages of Erlang VM over 1, 5, and 15 minutes.

```bash
$ emqx ctl vm load
cpu/load1               : 0.96
cpu/load5               : 1.03
cpu/load15              : 1.05
```

### vm memory

This command is used to view the memory usage of Erlang VM, including total memory, process memory, atom memory, binary memory, and ETS memory.

```bash
$ emqx ctl vm memory
memory/total            : 218672189
memory/processes        : 70762184
memory/processes_used   : 70760616
memory/system           : 147910005
memory/atom             : 3080769
memory/atom_used        : 3061022
memory/binary           : 1652808
memory/code             : 67620307
memory/ets              : 17414480
```

### vm process

This command is used to view the process information of Erlang VM, including the number of processes, and process limit.

```bash
$ emqx ctl vm process
process/limit           : 2097152
process/count           : 870
```

### vm io

This command is used to view the I/O information of Erlang VM, including the maximum number of file descriptors and the number of active file descriptors.

```bash
$ emqx ctl vm io
io/max_fds              : 1048576
io/active_fds           : 0
```

### vm ports

This command is used to view the port information of Erlang VM, including the number of ports and the port limit.

```bash
$ emqx ctl vm ports
ports/count             : 12
ports/limit             : 1048576
```

## mnesia

This command is used to view the running status and metrics of the built-in database (Mnesia).

```bash
$ emqx ctl mnesia
===> System info in version "4.20.4.1", debug level = none <===
opt_disc. Directory "/Users/emqx/Downloads/emqx-503/data/mnesia/emqx@127.0.0.1" is used.
use fallback at restart = false
running db nodes   = ['emqx@127.0.0.1']
stopped db nodes   = []
master node tables = []
backend types      = null_copies    - mria_mnesia_null_storage
                     rocksdb_copies - mnesia_rocksdb
remote             = []
ram_copies         = [bpapi,emqx_channel_registry,
                      emqx_ee_schema_registry_serde_tab,
                      emqx_exclusive_subscription,
                      emqx_gateway_coap_channel_registry,emqx_retainer_index,
                      emqx_retainer_index_meta,emqx_retainer_message,
                      emqx_route,emqx_routing_node,emqx_shared_subscription,
                      emqx_trie,mria_schema]
disc_copies        = [cluster_rpc_commit,cluster_rpc_mfa,emqx_acl,
                      emqx_activated_alarm,emqx_admin,emqx_admin_jwt,emqx_app,
                      emqx_authn_mnesia,emqx_banned,emqx_dashboard_monitor,
                      emqx_deactivated_alarm,emqx_delayed,
                      emqx_enhanced_authn_scram_mnesia,emqx_psk,
                      emqx_telemetry,emqx_trace,schema]
disc_only_copies   = []
[{'emqx@127.0.0.1',disc_copies}] = [schema,emqx_psk,emqx_delayed,emqx_app,
                                    emqx_admin_jwt,emqx_dashboard_monitor,
                                    emqx_admin,cluster_rpc_mfa,
                                    cluster_rpc_commit,emqx_acl,
                                    emqx_enhanced_authn_scram_mnesia,
                                    emqx_authn_mnesia,emqx_banned,
                                    emqx_activated_alarm,
                                    emqx_deactivated_alarm,emqx_telemetry,
                                    emqx_trace]
[{'emqx@127.0.0.1',ram_copies}] = [mria_schema,emqx_trie,
                                   emqx_shared_subscription,emqx_routing_node,
                                   emqx_route,emqx_exclusive_subscription,
                                   bpapi,emqx_channel_registry,
                                   emqx_retainer_index_meta,
                                   emqx_retainer_message,emqx_retainer_index,
                                   emqx_ee_schema_registry_serde_tab,
                                   emqx_gateway_coap_channel_registry]
414 transactions committed, 32 aborted, 6 restarted, 250 logged to disc
0 held locks, 0 in queue; 0 local transactions, 0 remote
0 transactions waits for other nodes: []
```

## log

This command can be used to manage log levels and configured log outputs.

### log set-level \<Level\>

Set the overall log level.

```bash
$ emqx ctl log set-level debug
debug
```

### log primary-level

Show the current primary log level. `primary-level` represents the primary log level of EMQX, which is used to specify the default log level for the entire system. Setting `primary-level` will affect all log outputs unless specific log outputs have their own independent log levels.

```bash
$ emqx ctl log primary-level
debug
```

### log primary-level \<Level\>

Set the primary log level.

```bash
$ emqx ctl log primary-level info
info
```

### log outputs list

Show the configured log outputs. `outputs` include the console output `console`, the default file output `file`, and configured named file outputs. Each log output can have its own log level, destination, and status.

```bash
$ emqx ctl log outputs list
LogOutput(name=console, level=debug, destination=console, status=enabled)
LogOutput(name=file, level=debug, destination=/var/log/emqx/emqx.log, status=enabled)
```

### log outputs enable \<name\>

Enable a specific log output. The `<name>` can be `console`, `file`, or a configured named file output.

```bash
$ emqx ctl log outputs enable console
log output console enabled
```

### log outputs disable \<name\>

Disable a specific log output. The `<name>` can be `console`, `file`, or a configured named file output.

```bash
$ emqx ctl log outputs disable console
log output console disabled
```

### log outputs set-level \<name\> \<Level\>

Set the log level for a specific log output. The `<name>` can be `console`, `file`, or a configured named file output.

```bash
$ emqx ctl log outputs set-level console debug
log output console level set to debug
```

## trace

This command is used to trace (and log) events of a given client or topic etc.

### trace list

List all traces started on the local node.

```bash
$ emqx ctl trace list
Trace(ip_address=127.0.0.1, level=debug, destination="trace.log")
```

### trace start client \<ClientId\> \<File\> [\<Level\>]

Start tracing for a specific client.

```bash
$ emqx ctl trace start client emqx_c trace.log debug
trace emqx_c CLI-emqx_c successfully
```

### trace stop client \<ClientId\>

Stop tracing for a specific client.

```bash
$ emqx ctl trace stop client emqx_c
stop tracing clientid emqx_c successfully
```

### trace start topic \<Topic\> \<File\> [\<Level\>]

Start tracing for a specific topic.

```bash
$ emqx ctl trace start topic t/1 trace.log info
trace t/1 CLI-t/1 successfully
```

### trace stop topic \<Topic\>

Stop tracing for a specific topic.

```bash
$ emqx ctl trace stop topic t/1
stop tracing topic t/1 successfully
```

### trace start ip_address \<IP\> \<File\> [\<Level\>]

Start tracing for a specific client IP address.

```bash
$ emqx ctl trace start ip_address 127.0.0.1 trace.log debug
trace 127.0.0.1 CLI-127.0.0.1 successfully
```

### trace stop ip_address \<IP\>

Stop tracing for a specific client IP address.

```bash
$ emqx ctl trace stop ip_address 127.0.0.1
stop tracing ip_address 127.0.0.1 successfully
```

::: tip
It's recommended to use absolute paths for trace log files when start from command line.
`emqx ctl trace start client foobar /abs/path/to/trace.log debug`
:::

::: tip
You can also manage traces from the dashboard UI. See [Log Trace](./observability/tracer.md).
:::

## traces

This command is similar to the `trace` command, but it starts or stops a tracer across all nodes in the cluster.

### traces list

List all cluster traces started.

```bash
$ emqx ctl traces list
Trace(mytraces_ip: ip_address=127.0.0.1, waiting, LogSize:#{'emqx@127.0.0.1' => 0})
```

### traces start \<Name\> client \<ClientId\> [\<Duration\>]

Traces for a client in cluster.

```bash
$ emqx ctl traces start mytraces client emqx_c 1200
cluster_trace clientid emqx_c mytraces successfully
```

### traces start \<Name\> topic \<Topic\> [\<Duration\>]

Traces for a topic in cluster.

```bash
$ emqx ctl traces start mytraces_ip topic t/1 1200
cluster_trace topic t/1 mytraces_ip successfully
```

### traces start \<Name\> ip_address \<IPAddr\> [\<Duration\>]

Traces for a client IP in cluster.

```bash
$ emqx ctl traces start mytraces_ip ip_address 127.0.0.1 1200
cluster_trace ip_address 127.0.0.1 mytraces_ip successfully
```

### traces stop \<Name\>

Stop trace in cluster.

```bash
$ emqx ctl traces stop mytraces_ip
Stop cluster_trace mytraces_ip successfully
```

### traces delete \<Name\>

Delete trace in cluster.

```bash
$ emqx ctl traces delete mytraces_ip
Del cluster_trace mytraces_ip successfully
```

## listeners

This command is used to manage listeners.

### listeners

List MQTT listener information on the local node. Starting from EMQX 6.3.0, the output includes the resolved address and its source.

```bash
emqx ctl listeners
```

Example output for listeners configured with explicit IP addresses:

```text
ssl:default
  listen_on             : 0.0.0.0:8883
  acceptors             : 16
  proxy_protocol        : false
  enable                : true
  running               : true
  resolved_address      : 0.0.0.0
  resolved_address_from : bind
  current_conn          : 0
  max_conns             : 5000000
tcp:default
  listen_on             : 0.0.0.0:1883
  acceptors             : 16
  proxy_protocol        : false
  enable                : true
  running               : true
  resolved_address      : 0.0.0.0
  resolved_address_from : bind
  current_conn          : 12
  max_conns             : 5000000
  shutdown_count        : [{takenover,2},{discarded,1}]
ws:default
  listen_on             : 0.0.0.0:8083
  acceptors             : 16
  proxy_protocol        : false
  enable                : true
  running               : true
  resolved_address      : 0.0.0.0
  resolved_address_from : bind
  current_conn          : 0
  max_conns             : 5000000
wss:default
  listen_on             : 0.0.0.0:8084
  acceptors             : 16
  proxy_protocol        : false
  enable                : true
  running               : true
  resolved_address      : 0.0.0.0
  resolved_address_from : bind
  current_conn          : 0
  max_conns             : 5000000
```

#### Listener Address Information

The following fields distinguish the configured bind from the address selected on the local node:

| Field | Description |
| --- | --- |
| `listen_on` | The configured bind, including the port. A port-only bind is displayed as `:1883`, for example. |
| `resolved_address` | The resolved IP address, without the port. An empty value means the port-only bind resolves to all network interfaces. |
| `resolved_address_from` | The source of the address, as described below. |
| `running` | Whether the listener is running. A stopped listener can still report a resolved address; the address alone does not indicate that it is accepting connections. |

The `resolved_address_from` field can contain:

| Value | Meaning |
| --- | --- |
| `bind` | The listener's `bind` explicitly specifies an IP address. |
| `0.0.0.0` | `node.default_listener_address` or the security profile selects all network interfaces. |
| `127.0.0.1` | `node.default_listener_address` or the security profile selects loopback. |
| `nodename` | The address comes from the host part of the local Erlang node name. |
| An IP address or hostname | The address comes from that value of `node.default_listener_address`. |

For example, with `bind = 1883` and `node.default_listener_address = "all"`, `listen_on` is `:1883`, `resolved_address` is empty, and `resolved_address_from` is `0.0.0.0`. With an explicit `bind = "0.0.0.0:1883"`, the resolved address is `0.0.0.0` and its source is `bind`.

This command does not aggregate addresses across the cluster. For other ways to view listener address information, see [View Listener Address Information](configuration/listener.md#view-listener-address-information).

#### Common Shutdown Reasons

For TCP listeners, EMQX reports a `shutdown_count` field, which records how many client disconnections occurred, grouped by reason. This can help identify why clients are getting disconnected from the TCP listener.

```bash
shutdown_count  : [{takenover,2},{discarded,1}]
```

In the example above:

- 2 clients were disconnected because a new session took over the same `clientid`.
- 1 client was discarded because a new clean session replaced it.

Below is a list of common shutdown reasons that may appear in this field.

| Reason                        | Description                                                  |
| ----------------------------- | ------------------------------------------------------------ |
| `banned`                      | The client is blacklisted due to ACL violations, rate limiting, or IP restrictions. |
| `closed`                      | The connection was closed either by the server or the client. |
| `discarded`                   | A new client with the same `clientid` and `clean_start = true` connected while the previous session was still active. |
| `takenover`                   | A new client with the same `clientid` and `clean_start = false` connected while the previous session was still active. |
| `einval`                      | An invalid argument or socket error occurred, often caused by attempting to write to a socket that has already been closed (a race condition between socket state change notification and data write). |
| `frame_too_large`             | The MQTT packet exceeds the maximum allowed frame size.      |
| `connect_packet_too_large`    | The CONNECT packet exceeds `mqtt.max_connect_packet_size`.    |
| `idle_timeout`                | No `CONNECT` packet was received within the allowed time after the TCP/SSL connection was established. |
| `invalid_proto_name`          | The protocol name in the `CONNECT` packet is invalid or not `"MQTT"`. |
| `invalid_topic`               | The client used an invalid topic (e.g., containing illegal characters or forbidden by the broker). |
| `keepalive_timeout`           | The client failed to send any packets within the keepalive interval. |
| `malformed_packet`            | The MQTT packet is corrupted or does not conform to the MQTT specification. |
| `not_authorized`              | The client attempted an unauthorized action, rejected by ACL. |
| `ssl_closed`                  | The SSL/TLS connection was closed by the peer.               |
| `ssl_error`                   | An error occurred during the SSL/TLS handshake or data transmission. |
| `ssl_upgrade_timeout`         | The SSL/TLS handshake did not complete within the allowed time. |
| `unexpected_packet`           | The client sent a packet that was unexpected in the current connection state. |
| `zero_remaining_len`          | The packet has a zero remaining length field, which is invalid in most contexts. |
| `bad_username_or_password`    | Authentication failed due to incorrect username or password. |
| `client_identifier_not_valid` | The provided `clientid` is invalid or locked by another client during login. |
| `protocol_error`              | A generic MQTT protocol violation occurred.                  |
| `tcp_closed`                  | The TCP connection was closed by the client or due to a network issue. |
| `timeout`                     | A general timeout occurred (e.g., during authentication, etc.). |

### listeners stop \<Identifier\>

Stop a listener. Identifier is in the format `{type}:{name}`, e.g., `tcp:default`. (Temporarily effective; the original state will be restored after EMQX restarts.)

```bash
$ emqx ctl listeners stop tcp:default
Stop tcp:default listener successfully.
```

::: tip
Stopping a listener causes all the connected clients to disconnect.
:::

### listeners start \<Identifier\>

Start a listener. (Temporarily effective; the original state will be restored after EMQX restarts.)

```bash
$ emqx ctl listeners start tcp:default
Started tcp:default listener successfully.
```

### listeners restart \<Identifier\>

Restart a listener.

```bash
$ emqx ctl listeners restart tcp:default
Restarted tcp:default listener successfully.
```

::: tip
Restarting a listener causes all the connected clients to disconnect.
:::

### listeners enable \<Identifier\> \<true/false\>

Enable or disable a listener. (Persisted to the configuration; permanently effective.)

```bash
$ emqx ctl listeners enable tcp:default true
Enabled tcp:default listener successfully.
```

```bash
$ emqx ctl listeners enable tcp:default false
Disabled tcp:default listener successfully.
```

### listeners monitor

Starting with EMQX 6.3.4, use this command to investigate repeated connection attempts by source IP address. It counts accepted and refused connections by source IP and outcome for a running MQTT TCP or SSL/TLS listener on the local node.

```bash
emqx ctl listeners monitor <Identifier> <Duration> --out <Path> [--top <N>]
```

| Argument or option | Description |
| --- | --- |
| `<Identifier>` | Listener identifier in `<type>:<name>` format, such as `tcp:default` or `ssl:default`. |
| `<Duration>` | Monitoring duration from `1s` to `1h`, inclusive. |
| `--out <Path>` | Required. Path to a new JSON file on the local node. The file must not already exist, and EMQX must be able to create it. |
| `--top <N>` | Maximum number of source groups to include in the ranked results. Must be a positive integer. Defaults to `20`. |

::: warning Monitoring Can Close Held Connections Early
When monitoring starts or ends, EMQX restarts the listener's acceptors and resets any rate-limited connections still being held open.
:::

The following example monitors the default TCP listener for 30 seconds and reports up to 10 ranked results.

```bash
emqx ctl listeners monitor tcp:default 30s --out /tmp/listener-monitor.json --top 10
```

The command prints the output path and returns immediately. Monitoring continues in the background on the node. When the requested duration elapses, EMQX writes the JSON report to that path.

To stop monitoring early and save the counts collected so far, run:

```bash
emqx ctl listeners monitor tcp:default --abort
```

On success, the command prints the path to the report with the results collected before monitoring stopped.

The report includes the `listener`, `node`, requested `duration`, and `aborted`. The `aborted` field is `true` when monitoring stops early and `false` when the requested duration elapses.

Each source IP forms one group. Events with an unknown source IP share a single group with `ip` set to `null`. For connections through a proxy, the report uses the proxy's IP address.

- `totals`: Event counts by outcome across all groups. Outcomes include `accepted`, `closed_rate_limited` (closed immediately due to rate limiting), and `closed_rate_limited_tarpit` (held open due to rate limiting before closing).
- `peer_count`: Number of groups, including those outside the ranked results.
- `top`: Groups ranked by total connection events. Each entry includes `ip`, `total`, and counts by outcome.

## authz cache-clean

This command is useful when you want to force evict cached authz (ACL) data.

### authz cache-clean all

Clears authorization cache on all nodes.

```bash
$ emqx ctl authz cache-clean all
Authorization cache drain started on all nodes OK
```

### authz cache-clean node \<Node\>

Clears authorization cache on the given node.

```bash
$ emqx ctl authz cache-clean node emqx@127.0.0.1
Authorization cache drain started on node emqx@127.0.0.1 OK
```

### authz cache-clean \<ClientId\>

Clears authorization cache for the given client.

```bash
$ emqx ctl authz cache-clean mqttx_9502dc8a
Drain mqttx_9502dc8a authz cache OK
```

## pem_cache

This command is to force EMQX reload updated pem (x509 keys and certificates) files.

### pem_cache clean all

Clears x509 certificate cache on all nodes.

```bash
$ emqx ctl pem_cache clean all
PEM cache clean OK
```

### pem_cache clean node \<Node\>

```bash
$ emqx ctl pem_cache clean emqx@127.0.0.1
emqx@127.0.0.1 PEM cache clean OK
```

## olp

OLP stands for overload protection.
The `olp` command is to check overload status, and also the enable/disabled system overload protection.

For more details, see `overload_protection` configuration doc.

::: tip
`olp` is not enabled by default, enabling from CLI does not persist it to the configs.
:::

### olp status

Return status of overload protection if the system is overloaded.
Reports 'not overloaded' otherwise.

```bash
$ emqx ctl olp status
'emqx@172.17.0.3' is not overloaded
```

### olp enable

Enable overload protection.

```bash
$ emqx ctl olp enable
Enable overload protection 'emqx@127.0.0.1' : {ok,<0.5703.0>}
```

### olp disable

Disable overload protection.

```bash
$ emqx ctl olp disable
Disable overload protetion 'emqx@127.0.0.1' : ok
```

## data

This command is used for exporting/importing node data to/from a tar archive file.

### data export

```bash
data export \
  [--root-keys key1,key2,key3] \
  [--table-sets set1,set2,set3] \
  [--dir out_dir]
```

Export data from the EMQX node to a tar archive file. This command is useful for backing up data or transferring data between nodes.

Included data:
- Cluster configuration
- Additional files from EMQX data directory, like SSL certificates
- Built-in database

Options `--root-keys` and `--table-sets` can be used to specify which data to export. If not specified, all data will be exported.

```bash
emqx ctl data export --root-keys listeners,connectors,actions,rule_engine --dir /tmp
Exporting data to "/tmp/emqx-export-2025-08-06-12-00-19.334.tar.gz"...
Exporting cluster configuration...
Exporting additional files from EMQX data_dir: "data"...
Exporting built-in database...
Exporting emqx_banned_rules database table...
Exporting emqx_banned database table...
Exporting emqx_psk database table...
Exporting emqx_authn_mnesia database table...
Exporting emqx_authn_scram_mnesia database table...
Exporting emqx_acl database table...
Exporting emqx_app database table...
Exporting emqx_mt_config database table...
Exporting emqx_admin database table...
Exporting emqx_retainer_message database table...
Data has been successfully exported to /tmp/emqx-export-2025-08-06-12-00-19.334.tar.gz.
```

### data import \<File\>

Import data from the specified tar archive file. This command is used for restoring data from a backup or transferring data to a new node.

```
emqx ctl data import /tmp/emqx-export-2025-08-06-12-00-19.334.tar.gz
Importing data from "/tmp/emqx-export-2025-08-06-12-00-19.334.tar.gz"...
Importing cluster configuration for namespace global...
Importing built-in database...
Importing emqx_retainer_message database table...
Starting reindexing retained messages
Reindexed 3 messages
Reindexing retained messages finished
Importing emqx_admin database table...
Importing emqx_mt_config database table...
Importing emqx_app database table...
Importing emqx_acl database table...
Importing emqx_authn_scram_mnesia database table...
Importing emqx_authn_mnesia database table...
Importing emqx_psk database table...
Importing emqx_banned database table...
Importing emqx_banned_rules database table...
Data has been imported successfully.
```

## ds

This command is used to operate Durable Storage.

### ds info

Show overview of the embedded durable storage state.

```bash
emqx ctl ds info
THIS SITE:
EFC84E67230295E2

SITES:
.------------------.----------------.--------.
: Site             : Node           : Status :
:------------------:----------------:--------:
: EFC84E67230295E2 : emqx@127.0.0.1 :     up :
 ------------------ ---------------- --------

SHARDS:
.----------.----------.-------------.
: DB/Shard : Replicas : Transitions :
:----------:----------:-------------:
 ---------- ---------- -------------
```

### ds set-replicas \<storage\> \<site1\> \<site2\> ...

Change the replica set of the durable storage.

### ds join \<storage\> \<site\>

Add site to the replica set of the storage.

### ds leave \<storage\> \<site\>

Remove site from the replica set of the storage.

### ds forget \<site\>

Remove a site from the list of known sites.

## exclusive

This command is to view all exclusive topics in the current system or delete an exclusive topic.

### exclusive list

List all exclusive topics.

```bash
$ emqx ctl exclusive list
t/1 -> client1
```

### exclusive delete \<Topic\>

Delete an exclusive topic.

```bash
$ emqx ctl exclusive delete t/1
ok
```

## retainer

The `retainer` command can be used to inspect or manage retained messages. It also comes with a `emqx ctl retainer reindex` command which can be used to create or update indices for retained messages.

### retainer info

Display the number of retained messages.

```bash
$ emqx ctl retainer info
Number of retained messages: 3
```

### retainer topics

Display all topics with retained messages.

```bash
$ emqx ctl retainer topics
$SYS/brokers
$SYS/brokers/emqx@127.0.0.1/sysdescr
$SYS/brokers/emqx@127.0.0.1/version
```

### retainer clean

Clear all retained messages.

```bash
emqx ctl retainer clean
```

### retainer clean \<Topic\>

Clear retained messages according to the specific topic filter.

```bash
emqx ctl retainer clean t/1
```

### retainer reindex status

Display the status of reindexing process.

```bash
$ emqx ctl retainer reindex status
Reindexing is not running
```

### retainer reindex start [force]

Generate a new index for retained message topics based on the configuration settings. Pass `true` as the `<force>` parameter to ignore any previously started reindexing process.

```bash
$ emqx ctl retainer reindex start true
Starting reindexing
Reindexed 0 messages
Reindexing finished
```

## observer

This command provides Erlang virtual machine insights including a realtime view like linux's `top` command. Subcommands are as follows:

### observer status

Launch the observer in the current console, used to monitor and debug the status and activities of the EMQX node.

```bash
$ emqx ctl observer status
```

### observer bin_leak

Force all processes to perform garbage collection and prints the top 100 processes that release the maximum amount of binary data, potentially revealing potential memory leak issues.

```bash
$ emqx ctl observer bin_leak
{<0.2140.0>,-48,
 [{current_function,{logger_std_h,file_ctrl_loop,1}},
  {initial_call,{erlang,apply,2}}]}
{<0.2093.0>,-29,
 [{current_function,{application_master,main_loop,2}},
  {initial_call,{proc_lib,init_p,5}}]}
{<0.2116.0>,-23,
 [user_drv,
  {current_function,{user_drv,server_loop,6}},
  {initial_call,{user_drv,server,2}}]}
...
```

### observer load Mod

Ensure that the specified module is loaded on all nodes in the EMQX cluster. This command can be used to load modules when it is necessary to ensure that they are available throughout the entire cluster.

```bash
$ emqx ctl observer load Mod
Loaded 'Mod' module on []: ok
```

## conf

This command is used for inspecting and altering EMQX Cluster configuration.

### conf reload --replace|--merge

Reload etc/emqx.conf on local node. The new configuration values will be overlaid on the existing values by default. Use the --replace flag to replace existing values with the new ones instead.

### conf show_keys

Print all the currently used configuration keys.

### conf show [\<key\>]

Print in-use configs (including default values) under the given key. Print ALL keys if key is not provided.

### conf load --replace|--merge \<path\>

Load a HOCON format config file. The new configuration values will be overlaid on the existing values by default. Use the `--replace` flag to replace existing values with the new ones instead. The current node will initiate a cluster wide config change transaction to sync the changes to other nodes in the cluster.

NOTE: Do not make runtime config changes during rolling upgrade.

## conf cluster_sync

This command is used for troubleshooting when there is something wrong with cluster-calls used to sync configuration changes between the nodes in the cluster.

::: tip

In EMQX 5.0.x, this command was named `cluster_call`. This old command is still available in EMQX 5.1 but it is not displayed in the help information.

:::

EMQX HTTP API can be used to modify many configurations. When an API is called, for example, through operations in the Dashboard, the node receiving the request first writes the modified content locally to `data/configs/cluster.hocon`. Then, the same operation is recorded in the database and asynchronously forwarded to other nodes in the cluster.

If for some reason, this replication can not apply in a peer node, this command can be used to inspect and even fix the replication so it can move forward.

EMQX generates an ID (`tnx_id`) for each configuration modification within the cluster scope. This ID strictly increases within the cluster scope, and every modification, such as changing a configuration from the Dashboard, is recorded in the database.

::: tip
The `skip` and `fast_forward` commands may result in diverged configs between the nodes in the cluster.
:::

### conf cluster_sync status

Show cluster config sync status summary for all nodes.

```bash
$ emqx ctl conf cluster_sync status
-----------------------------------------------
All configuration synchronized(tnx_id=0) successfully
-----------------------------------------------
```

### conf cluster_sync inspect \<tnx\_id\>

Inspect detailed information of the config change transaction at the given `tnx_id`.

The following example shows viewing the content of the second modification (`tnx_id=2`), which is an operation to enable a TLS listener.

```bash
$ emqx ctl conf cluster_sync inspect 2
{atomic,#{created_at => {{2022,6,21},{21,57,50}},
          initiator => 'emqx@127.0.0.1',
          mfa =>
              {emqx,update_config,
                    [[listeners,ssl,default],
                     {action,stop,#{<<"enabled">> => false}},
                     #{override_to => cluster,rawconf_with_defaults => true}]},
          tnx_id => 2}}
```

### conf cluster_sync skip [node]

Increment the (currently failing) commit on the given node.

::: warning Note

This may lead to inconsistent configs among the clustered nodes.

:::

### conf cluster\_sync fast\_forward [node] \<tnx\_id\>

Fast-forward config change to the given `tnx_id` on the given node.

::: warning Note

This may lead to inconsistent configs among the clustered nodes.

:::

### conf cluster\_sync fix

Sync the node with the most comprehensive configuration to other node, typically the config leader (with the highest `tnx_id`).

## eviction status

This command is used to get current node eviction status.

```bash
$ emqx ctl eviction
Eviction status: disabled
```

## rebalance

The `rebalance` command is used to rebalance load on the cluster by migrating connections and sessions from high-load nodes to low-load nodes to achieve load balancing between nodes.

### rebalance start --evacuation

Start current node evacuation with optional server redirect to the specified servers.

```
rebalance start --evacuation \
  [--wait-health-check Secs] \
  [--redirect-to "Host1:Port1 Host2:Port2 .."] \
  [--conn-evict-rate CountPerSec] \
  [--migrate-to "node1@host1 node2@host2 .."] \
  [--wait-takeover Secs] \
  [--sess-evict-rate CountPerSec]
```

### rebalance start

Start rebalance on the specified nodes using the current node as the coordinator.

```
rebalance start \
  [--nodes "node1@host1 node2@host2 .."] \
  [--wait-health-check Secs] \
  [--conn-evict-rate ConnPerSec] \
  [--abs-conn-threshold Count] \
  [--rel-conn-threshold Fraction] \
  [--wait-takeover Secs] \
  [--sess-evict-rate CountPerSec] \
  [--abs-sess-threshold Count] \
  [--rel-sess-threshold Fraction]
```

### rebalance node-status

Get current node rebalance status.

### rebalance node-status "node1@host1"

Get remote node rebalance status.

### rebalance status

Get status of all current rebalance/evacuation processes across the cluster.

### rebalance stop

Stop current node evacuation.

## gateway

This command can be used to inspect or manage gateway loading/running status.

### gateway list

List information of all gateways.

```bash
$ emqx ctl gateway list
Gateway(name=coap, status=running, clients=0, started_at=2023-05-22T14:23:50.353+08:00)
Gateway(name=lwm2m, status=unloaded)
Gateway(name=mqttsn, status=unloaded)
Gateway(name=stomp, status=unloaded)
```

### gateway lookup \<Name\>

Look up detailed information of a specific gateway.

```bash
$ emqx ctl gateway lookup coap
name: coap
status: running
created_at: 2023-05-22T14:23:50.352+08:00
started_at: 2023-05-22T14:23:50.353+08:00
config: #{connection_required => false,enable => true,enable_stats => true,
          heartbeat => 30000,idle_timeout => 30000,
          listeners =>
              #{udp =>
                    #{default =>
                          #{access_rules => [],bind => 5683,enable => true,
                            enable_authn => true,max_conn_rate => 1000,
                            max_connections => 1024000,
                            udp_options =>
                                #{active_n => 100,reuseaddr => true}}}},
          mountpoint => <<>>,notify_type => qos,publish_qos => coap,
          subscribe_qos => coap}
```

### gateway load \<Name\> \<JsonConf\>

Load a gateway and configure its parameters.

```bash
emqx ctl gateway load coap '{"type":"coap", ...}'
```

### gateway unload \<Name\>

Unload a gateway.

```bash
$ emqx ctl gateway unload coap
ok
```

### gateway stop \<Name\>

Stop a gateway.

```bash
$ emqx ctl gateway stop coap
ok
```

### gateway start \<Name\>

Start a gateway.

```bash
$ emqx ctl gateway start coap
ok
```

## gateway-registry

`emqx ctl gateway-registry`

List the registered gateways in the system.

Currently there are by default 5 registered gateways:

* coap
* lwm2m
* mqttsn
* stomp

EMQX is designed to be pluggable, so that more gateways can be installed as pluginsand register to EMQX at runtime.
Once registered, a gateway can be managed with management APIs and CLIs (see `gateway` command below).

## gateway-clients

This command is used to inspect gateway clients.

### gateway-clients list \<Name\>

List all clients for a gateway.

### gateway-clients lookup \<Name\> \<ClientId\>

Lookup the Client Info for the specified client.

### gateway-clients kick \<Name\> \<ClientId\>

Kick out a specific client from the gateway.

## gateway-metrics \<Name\>

List all metrics for a gateway.

## license

### license info

Display License information.

```bash
$ emqx ctl license info
customer        : Developer
email           : contact@emqx.io
deployment      : Development
max_sessions    : 10000000
start_at        : 2025-03-02
expiry_at       : 2029-03-01
type            : community
customer_type   : 11
expiry          : false
```

### license update License

Update License information.

```bash
emqx ctl license update <YOUR_LICENSE_STRING>
```

You need to replace `YOUR_LICENSE_STRING` with the actual License string.

### license update default

Revert to the default Community License.

```bash
emqx ctl license update default
```

### license history

Display the session high-watermark history. EMQX Enterprise records the daily peak session count and retains at least 24 months of history for billing audit purposes.

```bash
emqx ctl license history [N] [--period daily|monthly] [--json]
```

- `N`: Optional positive integer; caps the number of rows returned (default: 24 for monthly period)
- `--period daily|monthly`: Aggregation granularity; `daily` returns one row per calendar day, `monthly` folds daily peaks into per-month maximums (default: `monthly`)
- `--json`: Output in JSON format instead of plain text

**Example: plain-text output**

```bash
$ emqx ctl license history
period=2026-04 high_watermark=25000 observed_at=2026-04-18T13:53:05.000Z
period=2026-03 high_watermark=23500 observed_at=2026-03-31T22:10:42.000Z
```

**Example: JSON output**

```bash
$ emqx ctl license history --json
```

```json
{
  "period": "monthly",
  "count": 2,
  "data": [
    { "period": "2026-04", "high_watermark": 25000, "observed_at": "2026-04-18T13:53:05.000Z" },
    { "period": "2026-03", "high_watermark": 23500, "observed_at": "2026-03-31T22:10:42.000Z" }
  ]
}
```

When no data has been recorded yet, the plain-text output displays:

```
No session high-watermark history recorded.
```

## mt

The `mt` command provides maintenance operations for multi-tenancy in EMQX Enterprise.

### mt purge_ns \<Namespace\>

Starting from EMQX Enterprise 6.1.4, this command deletes the specified namespace and synchronously runs its cleanup process. The cleanup removes the namespace configuration and namespace-scoped data from the built-in database. This data includes password-based authentication users, SCRAM users, and authorization rules. The command runs even if the namespace no longer exists.

The operation is idempotent if the namespace state has not changed. If a cleanup attempt does not finish, you can rerun the command only if a namespace with the same name has not been recreated.

Use this command as a last resort to remove data left behind by an interrupted namespace deletion. For routine namespace deletion, use the Dashboard or `DELETE /mt/ns/<namespace>` REST API.

::: warning Important Notice

Running this command for an existing namespace permanently deletes the namespace and its data. Do not rerun the command after a namespace with the same name has been recreated.

:::

For example, purge the `tenant-a` namespace:

```bash
emqx ctl mt purge_ns tenant-a
```

If every cleanup step succeeds, the output JSON contains `"result": "ok"`:

```json
{"namespace":"tenant-a","result":"ok"}
```

If any cleanup step fails, the output JSON contains `"error": "cleanup_incomplete"`:

```json
{"error":"cleanup_incomplete","hint":"some cleanup steps failed; check logs and re-run the command to retry","namespace":"tenant-a"}
```

Check the EMQX logs for the failed cleanup step, resolve the cause, and run the command again.

## admins

The `admins` command can be used to manage administrative users.

### admins add \<Username\> \<Password\> \<Description\>

Add a Dashboard user.

```bash
$ emqx ctl admins add emqx_u EMQemq@1172
ok
```

### admins passwd \<Username\> \<Password\>

Reset the password for a specific Dashboard user.

```bash
$ emqx ctl admins passwd emqx_u EMQemq@11721
ok
```

### admins del \<Username\>

Delete a specific Dashboard user.

```bash
$ emqx ctl admins del emqx_u
ok
```

## api_keys

The `api_keys` command can be used to manage REST API keys from the command line. This is useful for bootstrapping API access without needing to log in to the Dashboard first.

### api_keys list

List all API keys.

```bash
$ emqx ctl api_keys list
[
  {
    "role" : "administrator",
    "name" : "my-key",
    "expired_at" : "infinity",
    "expired" : false,
    "enable" : true,
    "desc" : "",
    "api_key" : "admin"
  }
]
```

### api_keys show --name \<Name\>

Show details of a specific API key.

```bash
$ emqx ctl api_keys show --name my-key
```

### api_keys add

Create a new API key. The generated `api_key` and `api_secret` are returned in the output. The `api_secret` is only shown once at creation time.

```bash
$ emqx ctl api_keys add --name my-key --role viewer --valid-days 30 --desc "My API key"
{
  "role" : "viewer",
  "name" : "my-key",
  "expired_at" : 1777201070,
  "expired" : false,
  "enable" : true,
  "desc" : "My API key",
  "api_secret" : "tEWX9APine9B9Bkk...",
  "api_key" : "CPKcoFpIkIlbaqhL"
}
```

Options:

| Option | Description |
| --- | --- |
| `--name <Name>` | Required. A name to identify the API key. |
| `--api-secret <Secret>` | Optional. Specify a secret key. If omitted, one is generated automatically. |
| `--valid-days <infinity\|days>` | Optional. Validity period. Use `infinity` for no expiration (default), or a number of days. |
| `--role <Role>` | Optional. One of `administrator` (default), `viewer`, or `publisher`. See [Roles and Permissions](./api.md#roles-and-permissions). |
| `--desc <Desc>` | Optional. A description for the API key. |

### api_keys enable --name \<Name\>

Enable a previously disabled API key.

```bash
$ emqx ctl api_keys enable --name my-key
```

### api_keys disable --name \<Name\>

Disable an API key without deleting it.

```bash
$ emqx ctl api_keys disable --name my-key
```

### api_keys del --name \<Name\>

Delete an API key.

```bash
$ emqx ctl api_keys del --name my-key
{
  "result" : "ok",
  "name" : "my-key"
}
```

## rules

This command is used to list rules created in the Rule Engine.

### rules list

List all rules, including information such as rule ID, name and etc.

```bash
$ emqx ctl rules list
Rule{id=my-rule, name=, enabled=true, descr=this is my rule}
```

### rules show \<RuleID\>

Display the detailed information of a specific rule.

```bash
$ emqx ctl rules show my-rule
Id:
  my-rule
Name:

Description:
  this is my rule
Enabled:
  true
SQL:
  SELECT
    *
  FROM
    "f/#"
Created at:
  2023-05-22T14:14:27.567+08:00
Updated at:
  2023-05-22T14:14:27.567+08:00
Actions:
  - Name:  republish
    Type:  function
    Args:  #{payload => <<>>,qos => 0,retain => false,topic => <<"t/1">>,
             user_properties => <<"${user_properties}">>}
```

CLI is only for inspection, Rule and action managements are managed from dashboard.
