# Releases

## e4.4.39

*Release Date: 2026-11-30*

### Packaging changes

- Stopped publishing DEB and ZIP packages for Ubuntu 18.04 on amd64 and arm64.

- Switched the signed macOS ZIP build to macOS 15. Moving to this package from an earlier release requires a cold upgrade.

### Enhancements

- Added a per-node rate limit for new Tracer module cluster traces to protect nodes from excessive logging. Set `max_log_rate` when creating the trace in the Dashboard or through the REST API. The default is 2,000 matching events per second per node. When a node exceeds the limit or encounters a capture error, it stops the trace on that node. For rate-limited cluster traces, view each node's status, stop reason, rates, and event counts in the Dashboard or through `GET /api/v4/trace/:name/statistics`. The rate limit and statistics do not apply to local traces started with `emqx_ctl trace start`.

  Create cluster traces after upgrading all cluster nodes and bringing them online. Re-create traces created before the upgrade to apply the limit and get the new counters. Re-create a rate-limited trace if a failure, restart, or Tracer module change interrupts it. Some queued events may be lost when capture stops.

- `GET /api/v4/trace` now shows each trace's rate limit, whether it was created before the upgrade, and whether each node is capturing logs.

- Log tracing now captures matching events at `debug` without raising the global log level.

- Limited `line_max_size` for trace logs to 40–8,192 characters. Existing values of 0 or above 8,192 are treated as 8,192.

- Reduced the volume of MQTT debug logs. By default, they show how many bytes were sent and received and log CONNECT packets processed successfully. To log packet contents for clients in an active ClientID trace, enable `packet_log` in the Tracer module. To enable packet logging for the whole node, set `log.force_packet_log = on` or run `emqx ctl log force-packet-log on`.

- Limited payloads in parsed packet and message delivery logs to 1,024 bytes by default. Printable payloads are shown as text, and truncated logs show the original size. Set `log.payload_limit` or run `emqx ctl log payload-limit <Limit|unlimited>` to adjust the limit. Raw receive logs bypass this payload limit. For those logs, `log.chars_limit` applies to regular text logs and `line_max_size` applies to trace files. Changes made with `force-packet-log` or `payload-limit` last until the node restarts.

- Improved audit records for failed management API operations and added auditing for backup downloads via `GET /api/v4/data/file/:filename`. Auditing now redacts more sensitive fields, limits the size of recorded request parameters, and omits backup request bodies.

- Audit records now distinguish authentication steps and failure reasons, and identify the connection peer separately from unverified forwarded addresses. The audit history API can return these details and the event time in `extra` for records created after the upgrade.

- Separated high-frequency events and authentication samples and summaries from ordinary audit history. Completed standalone logins still use ordinary audit history. Under `data/audit/`, collect `audit.log` and the following files, including their rotated copies. The `ignore_high_frequency_events` setting no longer applies.

  - `audit_hf.log` records HTTP MQTT publish, subscribe, and unsubscribe operations, including batch requests.
  - `audit_hf_critical.log` records client kickouts and has its own capacity and rotation.
  - `audit_auth.log` records samples and summaries of HTTP authentication failures and intermediate MFA steps.

- Bounded audit queues to limit the impact of traffic spikes on the broker. On each node, ordinary high-frequency events use a token bucket that refills at 200 tokens per second and holds up to 200 tokens. Each event consumes one token. Each node samples up to 20 authentication events in a rolling 60-second window, with separate quotas by event type. Overload or output failures can cause records to be lost. Use `emqx ctl audit_status` to check queue usage and output failures. Use `emqx ctl audit_export_stats` to export counts of ordinary and high-frequency operations that reached the statistics stage. These counts exclude authentication activity and do not indicate how many records were persisted.

- Fresh installations no longer create the default management API key (AppID `admin`, Secret `public`). Create keys in the Dashboard, with `emqx ctl mgmt insert`, or through `management.bootstrap_apps_file`. The bootstrap file is reapplied at startup and grants full API access to its entries, including when it overwrites an existing AppID. The Helm chart also drops the default credentials and Basic Auth for Prometheus scraping.

  To remove the old default key after an upgrade, delete it and remove `management.default_application.id` and `management.default_application.secret` from all configuration sources. If the bootstrap file configured by `management.bootstrap_apps_file` contains the same AppID, remove that entry too so startup does not recreate the key.

- The API key lookup endpoint no longer returns secrets. Save the Secret the Dashboard shows at creation, and update clients that rely on the lookup endpoint for it. Local `emqx ctl mgmt` output and backups still contain secrets.

- Added `emqx ctl admins mfa <Username> enable [totp]` to require TOTP setup at the user's next login, and `emqx ctl admins mfa <Username> disable` to clear the secret and remove the requirement. These commands take precedence over the SAML SSO backend's `force_mfa` setting for that user.

- Reduced the work required to handle MQTT subscribe requests and unsubscribes from filters that still have local subscribers.

### Bug Fixes

- Upgraded Erlang/OTP to 24.3.4.17-3 to fix a runtime crash when decoding a malformed reference (CVE-2026-116293). Restart EMQX to apply the runtime fix.

- Fixed a case where a Dashboard MFA token issued for one login step could be used at another step. The API now checks that the token matches the requested step.

- Fixed MQTT TCP/TLS listeners charging `max_conn_rate` for connections that were already closed when accepted or that the peer closed during setup, such as during a TLS handshake. The fix takes effect on hot upgrade.

- Fixed password validation errors that could let a client connect anonymously. The Redis, MySQL, PostgreSQL, and MongoDB authentication backends now reject connections without a password when a matching user record exists.

- Added ACL checks for MQTT-SN Will messages and for automatic publishes and downlink subscriptions from the JT/T 808, GB/T 32960, OCPP, TCP, and LwM2M gateways. These operations use the connected client's ACL even when `zone.external.enable_acl` is disabled. Check gateway topic permissions before upgrading and reconnect affected clients to apply the checks to existing downlink subscriptions.

- Fixed the Enterprise LwM2M module subscribing to the wrong downlink topic. It now uses the configured `command_topic` when devices register. Already registered devices with a downlink subscription need to reconnect after a hot upgrade.

- Fixed delivery failures when the last regular subscriber to a filter unsubscribed while a new client subscribed to that filter, or when an unsubscribe overlapped with rebuilding the wildcard routing index.

- Fixed regular routes remaining after their last subscriber was gone. This could happen if a client disconnected during unsubscribe or if a persistent session moved to another node after switching from a regular to a shared subscription for the same filter.

  After upgrading all nodes, create and remove a regular subscription to the affected filter on the node with the stale route. If the route still exists and the filter has no regular subscribers, restart that node.

- Fixed shared messages being sent to subscribers whose connections had closed without unsubscribing. Stale entries left by older versions are cleaned up when the node holding them restarts or when the former subscriber's node leaves the cluster.

- Fixed QoS 1 and 2 deliveries stalling when a shared subscriber reached its client tag quota and `broker.shared_dispatch_ack_enabled` was enabled. The broker keeps the throttled client connected and tries another eligible subscriber. If none are left, it drops the message. A dispatching node on e4.4.38 may still make an extra attempt during a rolling upgrade.

- Fixed delayed messages missing matching wildcard subscriptions. The fix applies to messages scheduled after the upgrade.

- Fixed delayed-message wait time being included in message expiry and in slow-subscription latency for the `whole` and `internal` modes. These calculations now start when the delayed message is released for publication. The `response` mode still measures from the start of delivery.

- Fixed buffered messages getting stuck when a new connection closed before finishing an MQTT session takeover. The original connection now resumes delivery, and only the connection that requested the takeover can complete it.

- Fixed session state being lost during some MQTT session takeovers. Upgraded nodes preserve the full session state when taking over within a node or between upgraded nodes. Takeovers involving an older node use the protocol supported by that node.

- Fixed a temporary node outage causing its routing, shared subscription, and client registration data to be discarded. Online nodes now keep this data, and shared dispatch skips subscribers on the disconnected node. If the node leaves the cluster, upgraded nodes that saw it go offline clean up their local copies after the grace period, once all running members support cleanup.

- Fixed conflicting cluster operations trying to change membership at the same time. A manual join can now be rejected while an automatic join is in progress. Automatic removal also rechecks membership to avoid removing a node that has already rejoined.

- Fixed stale routes remaining after a node restart. The restarting node withdraws its old routes and rebuilds the wildcard routing index before accepting MQTT connections. This can take longer for large route tables.

  For a rolling restart from e4.4.38, hot-upgrade the other nodes first. If any still run e4.4.38, keep the restarting node stopped until you verify that each old node has processed the removal of its routes.

- Fixed stale client registrations being kept when looking up a Client ID registered by multiple connections. The lookup now removes entries for connections confirmed to be gone.

- Fixed cluster autoheal losing partition reports when the leader was temporarily unavailable or a recovery was already in progress. Nodes retry partition confirmation every three seconds while the leader is unavailable and report to the current leader. Reports received during recovery are kept for a follow-up check. If recovery fails with reports pending, the coordinator logs the affected nodes and the failure.

- Fixed autoheal retrying against outdated partition information after a conflicting cluster operation. It now checks the current partition and skips nodes that have already recovered.

- Fixed startup leaving listeners open when another listener failed to start. EMQX closes listeners opened by the failed startup attempt so that it can start cleanly after the cause is resolved.

- Improved autoheal recovery when an MQTT listener fails to start. Autoheal retries startup once. If the retry fails, the node attempts to stop MQTT service and its local cluster database, and logs the result as `autoheal_listener_start_failed`.

  If both peers in a three-node cluster reported a partition, the coordinator can still recover the other peer once connectivity returns. Before starting the stopped node, fix the listener problem, confirm recovery is complete, and verify MQTT delivery in both directions between the recovered nodes.

- Fixed cluster client and subscription lists failing when a node could not answer the query. `GET /api/v4/clients/` queries, and `GET /api/v4/subscriptions/` queries without an exact `topic` filter, now skip failed nodes. `meta.count` may reflect only responding nodes and is `-1` when a required count fails or the query uses filters. `meta.hasnext` is based on the available results.

- Fixed node lists and node details failing when a peer's details were temporarily unavailable. `GET /api/v4/nodes/` and `GET /api/v4/nodes/:node` can now report that peer's `node_status` as `Unknown`. During a rolling upgrade, client, subscription, and node queries handled by e4.4.38 can still fail with HTTP 500.

- Fixed API key create and update requests with invalid permissions or fallback settings closing the HTTP connection without an error response. They now return HTTP 400 with a JSON `message` field, and the client can reuse the connection.

- Fixed requests to restart HTTP listeners cluster-wide closing the connection without an error response. These unsupported requests now return HTTP 403 with a JSON `message` field, and the client can reuse the connection.

- Fixed some concurrent `POST /api/v4/mqtt/publish_batch` requests losing their HTTP response when audit logging was enabled and a client immediately reused a keep-alive connection.

- Fixed frequent or concurrent queries inflating CPU usage readings. Prometheus metrics `emqx_vm_cpu_use` and `emqx_vm_cpu_idle` use the latest one-second sample and report 0 when sampling is unavailable. CPU alarms use the average across the configured check interval and continue checking after a zero reading.

- Fixed truncated metric names in `emqx ctl broker metrics` and `emqx ctl broker stats`, including `delivery.dropped.quota_exceeded`.

- Fixed counting rejected asynchronous forwards as successful. `messages.forward` now counts messages accepted by the local transport, and the new `messages.forward.failed` counter counts rejected handoffs. Prometheus exposes it as `emqx_messages_forward_failed`. Acceptance is measured on the sending node before remote delivery.

- Fixed enabled rules staying inactive after a restart or network partition left their actions uninitialized. A matching message now triggers initialization and background retries if needed. Rules resume processing new messages when their dependencies recover. Messages dropped during the outage are not replayed.

- Fixed resource restarts leaving dependent rules inactive when they used the resource only in a fallback action.

- Fixed automatic recovery overwriting rule changes, bringing back deleted or disabled rules, or leaving stale actions when rule changes or resource starts ran concurrently. Conflicts return a retryable error with `code` 503 in the v4 API body. Cleanup failures also return an error. For conflicting rule creates or updates, `emqx ctl rules` exits with a non-zero status. Full protection takes effect after all cluster nodes are upgraded.

- Fixed invalid SQL in a rule update stopping the original rule. The update is rejected and the existing rule and its actions continue running.

- If rule deletion times out, the API now returns HTTP 500 and reports that the result is unconfirmed. Check the rule status before retrying, as deletion may still finish in the background.

- Fixed backup imports reporting success when a rule could not be created. The import now stops and identifies the failed rule. You can retry the same backup for rules that the system disabled because their actions failed to initialize.

- Fixed active MQTT publishes being interrupted during a hot upgrade. Existing connections can finish their publishes while routing is updated and old rule retries are stopped.

- Hot upgrades now carry over pending rule and resource recovery. The upgraded node resumes the retries with the new recovery logic.

- Fixed existing rules temporarily failing to match messages during hot upgrades from versions that predate the rule cache. Rules continue matching while the cache initializes.

- Fixed a failed post-upgrade step blocking subsequent steps. For example, if refreshing the rule cache fails, the node can still restore auditing, tracing, connection rate limiting, CPU monitoring, and cluster routing.

## e4.4.38

*Release Date: 2026-09-01*

### Enhancements

- Dashboard users now support fine-grained permission control through categories.

  Previously, Dashboard users had only two roles: `administrator` (full access) and `viewer` (full read-only access).

  This release introduces a category-based permission model with 9 categories:

  - 6 pre-existing business categories: `banned`, `rule_engine`, `resources`, `plugins`, `modules`, `others`. These categories apply to both API keys and Dashboard users.
  - 3 new categories that apply only to Dashboard users: `user_management` (manage other Dashboard accounts), `mfa_management` (manage other users' MFA), and `app_management` (manage API keys).

  To narrow a Dashboard user's permissions, set a `scopes` array in the user's `tags` field. Users without an explicit `scopes` field keep the pre-upgrade behaviour:

  - Administrators may access all endpoints.
  - Viewers may access all read-only endpoints except backup-archive downloads.

  When `scopes` is set, the following rules apply:

  - Administrator users with explicit `scopes` are restricted to those scopes for both read and write operations: an explicit scope list on an administrator is enforced.
  - Viewer users remain read-only. Non-GET requests on other users' resources are denied regardless of scopes.
  - Viewer users cannot hold `user_management` or `app_management`, and the default viewer scope set omits these categories and `mfa_management`. For viewers, `mfa_management` only enables self-exemption from a forced MFA lock, never management of other users' MFA.
  - GET requests are scope-checked, and unmapped API paths are denied for scope-restricted users (fail-closed). An explicit empty scope list denies all access except self-service: own password, own MFA, and logout.
  - Self-service paths are unaffected by `scopes`: viewers may always change their own password, manage their own MFA, and log out.
  - Viewer users can no longer download backup archives (`/api/v4/data/file/*`) because backups contain Dashboard user password hashes, TOTP secrets and API-key credentials. Listing exports (`/data/export`) remains available to viewers.

  The default administrator account configured by `dashboard.default_user.login` is additionally protected: it cannot be demoted, cannot have explicit `scopes`, and cannot be deleted.

- SAML SSO backends now support per-user overrides for `force_mfa`.

  Previously, each SAML backend's `force_mfa` flag applied uniformly to every user, with no way to adjust the MFA requirement for individual accounts.

  This release adds an internal `admin_override` state to each Dashboard user's `tags` field. The state is maintained implicitly when administrators use the existing endpoints to enable or disable MFA for another user.

  The `admin_override` state has the following semantics:

  - `admin_override = mfa_required`: The user must complete MFA on SSO login, regardless of the backend's `force_mfa` setting.
  - `admin_override = mfa_exempted`: The user may skip MFA on SSO login, regardless of the backend's `force_mfa` setting.
  - Absent (default): The backend's `force_mfa` setting applies.

  Self-service MFA changes do not modify `admin_override`, preserving the original semantics.

  **Rolling upgrade note**: While older nodes that have not yet been upgraded to this release remain in the cluster, `admin_override = mfa_required` does not take effect on those nodes. They continue to honour only the backend `force_mfa` setting. `admin_override = mfa_exempted` continues to take effect on older nodes via the existing `disable_mfa` placeholder record path.

- Added runtime controls for log throttling through `emqx_ctl log-throttling`.

  Previously, the global throttle limit, time window, and level could only be configured in the configuration file. The new `log-throttling` command group supports the following operations:

  - Inspect the current configuration on the local node with `log-throttling print`, or on every node with `log-throttling print-cluster`.
  - Update the global throttle limit, time window, or level with `log-throttling limit set <Limit>`, `log-throttling window set <Duration>`, or `log-throttling level set <Level>`. Use the corresponding `set-cluster` variants to apply the change on every node.
  - Set an independent throttle limit for specific log lines with `log-throttling line-limit set '<Mod:Ln,...>' <Limit>`. For example, `'emqx_channel:1551,emqx_username_quota:245' 0` sets the limit of those two lines to `0` (fully silenced), while other lines keep the global limit. Use `log-throttling line-limit set-cluster '<Mod:Ln,...>' <Limit>` to apply the change on every node.
  - Remove per-line overrides with `log-throttling line-limit del '<Mod:Ln,...>'`. Use `log-throttling line-limit del-cluster '<Mod:Ln,...>'` for cluster-wide removal.

  Since line numbers drift across releases, per-line limits are runtime-only and are not persisted to the configuration file. Use them for temporary tuning when a log line prints too often or too rarely.

- Changed the default log throttling setting from `50,60s` to `5,60s`. Each throttler now allows up to 5 duplicate log entries per 60-second window by default, with further occurrences dropped and summarized. This reduces log flooding from high-frequency log sites.

- The username quota module now uses a new cross-node synchronization mechanism to improve cluster performance and stability.

  This release replaces Mnesia replication with a streaming design based on per-node ETS tables and a dedicated RPC channel. The new mechanism reduces memory usage and resource consumption when cluster membership changes, and adds overload protection for the synchronization and processing paths. The deprecated `refresh_username_tab_interval` config option has been removed.

- Reduced the default node `net_ticktime` from 120 seconds to 60 seconds.

  Under heavy load, the RPC channel to a slow or stalled node can become congested and blocked. Messages queued against it can keep increasing memory usage until the node runs out of memory (OOM).

  With `net_ticktime` shortened to 60 seconds (configured via `-kernel net_ticktime` in `vm.args`), the cluster can detect and remove the failed node faster. This shortens the time window during which RPC requests may remain blocked on that node.

- Enhanced the global GC mechanism with memory-pressure-triggered global GC.

  When system memory usage exceeds the high watermark (`os_mon.sysmem_high_watermark`) and periodic GC is disabled, a smooth global GC is triggered to reduce memory usage. The trigger signal is emitted by `emqx_os_mon` when the memory alarm fires. This behaviour is controlled by two configuration options:

  - `node.global_gc_mem_pressure` (default `on`): whether the memory-pressure-triggered global GC is enabled.
  - `node.global_gc_mem_pressure_min_interval` (default `5m`): the minimum interval between two memory-pressure-triggered global GCs, used for throttling.

- Added the inter-node network health probe plugin, `emqx_erpc_probe`, which reports the health of links between cluster nodes through Prometheus metrics.

  Each node runs an independent probe process for every other node in the cluster. The probe periodically sends `erpc:call(Peer, erlang, node, [], Timeout)` at the interval configured by `erpc_probe.probe_interval` (default: `1s`), with the timeout configured by `erpc_probe.probe_timeout` (default: `5s`).

  The plugin exposes the following Prometheus metrics:

  - `emqx_erpc_probe_result_total` (counter): Counts probe results by the `result` label. Possible values are `ok`, `timeout`, `noconnection`, and `system_limit`.
  - `emqx_erpc_probe_duration_seconds` (histogram): Measures the round-trip time of successful probes and helps detect slow inter-node links before they time out, for example by using p99 latency.

  The plugin is enabled by default for new installations through `data/loaded_plugins`. Its configuration file is located at `etc/plugins/emqx_erpc_probe.conf`; restart the plugin after updating the configuration.

  Clusters upgraded from an earlier version keep their existing `data/loaded_plugins` file, so the plugin is not enabled automatically after upgrade. To enable it, run `./bin/emqx ctl plugins load emqx_erpc_probe`, or add `{emqx_erpc_probe, true}.` to `data/loaded_plugins` and restart the node.

### Bug Fixes

- Fixed backup restore dropping explicit Dashboard user scopes and `admin_override`.

  Importing a backup now preserves the extension fields in a Dashboard user's `tags` verbatim. Users with explicit `scopes` (or a per-user `admin_override`) keep them after restore instead of falling back to role defaults.

- Fixed backup endpoints (`/api/v4/data*`) allowing access from API-key credentials.

  Backup export/import is now denied for API-key credentials; Dashboard login sessions are unaffected.

- The API Key update endpoint now validates input strictly and rejects malformed values.

  The endpoint now returns HTTP 400 for unknown permission keys, non-boolean permission values, a JSON array where an object is expected for `permissions`, or a non-boolean `fallback`. A partial update keeps the existing value for omitted fields instead of overwriting them with the literal string `undefined`.

- Upgraded the `esaml` dependency to v1.1.5 for SAML SSO to disable XML entity expansion while parsing SAML responses and metadata, preventing crafted SAML XML from expanding external or custom entities.

- Fixed the SAML SSO callback returning HTTP 500 for malformed DEFLATE-encoded responses. Such requests now return HTTP 400 without terminating the Cowboy request process.

- Fixed a RabbitMQ exchange recreate bug that destroyed all queue bindings when two rule actions declared the same exchange with different `durable` settings.

  Before this fix, if the `durable` setting of the `exchange.declare` request did not match the existing exchange, the bridge would delete the exchange and re-declare it, which also removed all existing queue bindings. After this fix, a durable or type mismatch now results in a clear error message (`PRECONDITION_FAILED`), and the existing exchange and all its bindings are preserved.

- Added validation for peer certificate CN/DN fields in gateway connections.

  Previously, CN/DN fields obtained from a TLS certificate or PROXY protocol v2 in gateway protocol connections were not validated. Control characters in these fields could pose a log-injection risk. Fields containing illegal control characters are now rejected and the connection is closed.

- Hardened backup filename validation to keep backups inside the backup directory.

  Previously, backup filenames were only checked for the file extension, so crafted names containing path separators or illegal characters could escape the backup directory (path traversal). Filenames are now required to be legal basenames whose resolved path stays within the backup directory.

- Fixed an evaluation license possibly being selected as the cluster license when a node joins.

  Previously, when an evaluation license and an official license coexisted, license negotiation on cluster join could pick the evaluation one. Negotiation now always prefers a non-evaluation license.

- Fixed disabled modules' hooks not being cleared after a node joins a cluster, which could leave the modules active on the new node.

  Previously, a module disabled on the cluster, such as Retainer, could remain active on a newly joined node. When the node processed subscription requests, it could report errors like the following:

  ```
  2026-08-04T03:49:03.217491+00:00 [error] c1@10.12.1.10:52079 [Hooks] Failed to execute {fun emqx_retainer:on_session_subscribed/3,[]}: {error,badarg,[{gproc,get_value,[...,{emqx_hooks,safe_execute,2,[{file,"emqx_hooks.erl"},{line,235}]},...,{emqx_session,subscribe,4,[{file,"emqx_session.erl"},{line,281}]},...]}]}
  ```

  Disabled modules are now stopped correctly, and their hooks are cleared when a node joins the cluster.

- Fixed retained messages on `$SYS` topics being delivered to wildcard subscriptions.

  Previously, a client subscribing with a wildcard filter (e.g. `#`) could receive retained messages under `$SYS` topics, violating the MQTT spec (filters starting with `#` or `+` must not match topics beginning with `$`). Retained messages on `$SYS` topics are now delivered only to clients subscribed to their concrete topics (e.g. `$SYS/#`).

- Fixed the republish rule action dropping the original message's MQTT properties.

  Previously, forwarding a message through the republish action lost the original message's MQTT properties such as user properties. Republished messages now preserve them.

- Fixed missing validation of connection-related config options for MQTT bridges.

  Previously, invalid values (such as a non-positive pool size or a malformed reconnect interval) could take effect silently or produce unclear errors when creating an MQTT bridge. Such connection parameters are now validated and invalid configurations produce a clear error.

- Fixed the REST API crashing `emqx_rule_engine_api` and shutting down the rule engine application when creating a resource with an invalid configuration.

  Previously, creating a resource such as `bridge_mqtt` with a missing required field, for example `clientid`, could throw during config validation. The exception propagated to the `emqx_rule_engine_api` process and crashed it. Under concurrent requests, the rule engine application could then shut down after reaching its restart-intensity limit, and subsequent requests returned HTTP 500. Invalid configurations now return a clear HTTP 400 client error without affecting `emqx_rule_engine_api`.

- Fixed HTTP API path bindings not being URL-decoded in audit logs.

  Previously, the bindings of an HTTP API call recorded in audit logs remained URL-encoded, and list-form values might not be persisted correctly. Audit logs now record the decoded and normalized path bindings.

- Fixed hot configuration import accepting invalid configuration.

  Previously, invalid hot configuration imported through the API could be applied directly. Configuration is now validated before import, and invalid values return an error instead of taking effect.

- Fixed the loaded-modules record not being updated after importing a backup.

  Previously, importing a backup that contains module configuration did not update the `data/loaded_modules` file, so the modules loaded after a restart could diverge from the imported state. The loaded-modules record is now refreshed after backup import.

- Fixed inaccurate CPU utilization metrics reported to Prometheus.

  Previously, because `cpu_sup:util` returns unreliable utilization on a process's first call, the `cpu_use` and `cpu_idle` metrics scraped by Prometheus could be inaccurate. CPU metrics are now collected through the long-lived `emqx_os_mon` process, so the reported values are correct.

- Fixed MQTT messages forwarded between cluster nodes being delivered out of order.

  Previously, when a publisher and a subscriber were connected to different nodes in a cluster, messages published sequentially by the same client to the same topic could reach the subscriber out of order (violating MQTT-4.6.0-5/6). Cross-node forwarding used `gen_rpc:cast`, whose receiving side executes each cast on a random worker of a concurrent pool, so per-client order was lost even when the casts arrived on a single connection. Cross-node dispatch now uses `gen_rpc:ordered_cast` (see `emqx_rpc:cast/4,5`), which executes casts on the same connection in arrival order and restores per-client message ordering.

- Fixed `emqx_ctl listeners restart http:dashboard` (and `https:dashboard`) failing with `undef` because the Dashboard listener's `start_listener/1` and `stop_listener/1` functions were not exported.

  Previously, the restart command dispatched to `emqx_dashboard:stop_listener/1` through `emqx_mgmt_cli:restart_http_listener/2`, but the function was not exported, so the command failed with `undef` and the Dashboard listener was never restarted. After stopping the listener, the Dashboard port (e.g. `18083`) remained unavailable. Both functions are now exported, so `listeners restart http:dashboard` stops and starts the Dashboard listener as expected.

- Fixed a regression where `os_mon.memsup_system_only` was not actually enabled, so retrieving system memory usage remained slow under a large number of connections.

  A previous fix (e4.4.34) intended to avoid `memsup` scanning every Erlang process for the highest-memory process by setting `os_mon.memsup_system_only = true`. However, the value was written into the `emqx.os_mon` configuration (populating the `emqx` application environment) instead of the `os_mon` application environment that `memsup` reads at startup. As a result, `memsup` still traversed all processes, and the slow `/nodes` and `/emqx_prometheus` responses persisted.

  This release maps `os_mon.memsup_system_only` directly into the `os_mon` application environment (defaulting to `true`), so `memsup` starts in system-only mode and retrieves only system memory usage.

## e4.4.37

*Release Date: 2026-07-31*

### Bug Fixes

- Fixed an issue where data backup exports did not include Dashboard MFA configuration, API Key permissions, and SCRAM credentials.

## e4.4.36

*Release Date: 2026-05-22*

### Enhancements

- Exposed per-node license information through Prometheus metrics.

  Added three Prometheus metrics: `emqx_license_max_sessions`, `emqx_license_expiry_at`, and `emqx_license_issued_at`. Timestamps are Unix epoch seconds (UTC). When the license is unavailable, all three metrics return `0`.

- RabbitMQ rule actions now support RabbitMQ's default (unnamed) exchange.

  The `exchange` parameter is no longer required and now defaults to an empty string `""`. When left empty, the rule action publishes messages through the default direct exchange, and messages are routed to the queue whose name matches `routing_key`. In this mode, the bridge does not run `exchange.declare`/`exchange.delete` because the default exchange is reserved and managed by the broker. See [RabbitMQ: Default Exchange](https://www.rabbitmq.com/docs/exchanges#default-exchange).

- Disabled Erlang VM scheduler load compaction by default.

  Scheduler load compaction is now disabled with `+scl false` in `vm.args` to improve scheduling stability and reduce message latency during load transitions.

  Note that on some CPU topologies, disabling load compaction may lead to higher EMQX CPU usage under lower load, especially on systems with multiple NUMA nodes or a large number of logical CPU cores. In such cases, you can consider re-enabling load compaction (`+scl true`) to improve low-load behavior, with a potential trade-off of more noticeable performance fluctuation as load increases. Reducing the number of schedulers with `+S Schedulers:SchedulerOnline`, disabling CPU hyper-threading (thus starting fewer scheduler threads), or binding only CPU cores from a single NUMA node can help mitigate this issue.

- Optimized performance when updating MQTT connection heap memory limits.

  After enabling log trace for a ClientID, EMQX adjusts the corresponding MQTT connection process heap memory limit to avoid process termination caused by excessive logging. In this optimization, ETS is used instead of `persistent_term` to store heap-limit configuration, avoiding performance loss caused by triggering GC across a large number of MQTT connection processes during configuration updates.

- Added configuration options related to Erlang distributed communication port buffers, and increased their default values to improve cluster stability.

  The previous default buffer size was `1460B`. In this release it is increased to `1MB` to better handle higher network latency and larger message volumes, significantly reducing RPC latency and improving cluster stability. The new options are:

  ```hocon
  node.dist_connect_options.nodelay = false
  node.dist_connect_options.sndbuf = 1MB
  node.dist_connect_options.recbuf = 1MB
  node.dist_connect_options.buffer = 1MB
  node.dist_listen_options.nodelay = false
  node.dist_listen_options.sndbuf = 1MB
  node.dist_listen_options.recbuf = 1MB
  node.dist_listen_options.buffer = 1MB
  ```

- Increased the default timeout of the hot-upgrade script.

  The default timeout of the hot-upgrade script is increased from 5 minutes to 25 minutes to avoid upgrade timeouts. Note that because hot upgrades use the script from the old version, the new default timeout takes effect only when upgrading from this version to a newer EMQX version.

- Replaced `rpc` with `erpc` for multi-node calls in node evacuation/rebalance features and cluster distributed locks (`ekka_locker`) to improve performance and stability under high concurrency.

- Upgraded Erlang/OTP to 24.3.4.17-2.

  Note that fixes in Erlang/OTP cannot be applied at runtime through hot upgrade and only take effect after restarting EMQX.

### Bug Fixes

- Fixed a self-healing failure in EMQX clusters under unstable network conditions.

- Fixed Redis Sentinel connections so that separate authentication settings can be configured for Redis data nodes and Sentinel nodes.

- Fixed RPC self-invocation issues in some HTTP APIs.

  Before this fix, the Dashboard API `nodes/:node/monitor/metrics` for retrieving message-rate statistics could enter an RPC recursive loop and leak a large number of `gen_rpc` processes. This issue only occurred in cluster mode when the IP part of one node name was incorrectly configured as the loopback address, for example `emqx@127.0.0.1` (the default single-node configuration).

  This change affects most HTTP APIs that perform cross-node RPC under the `emqx_management`, Dashboard, hot-configuration, topic-metrics, and client-tag modules, including:

  - Cluster node information
  - Client/subscription queries
  - Listener and alarm listing
  - ACL cache cleanup
  - Data backup download
  - Dashboard rate statistics
  - Hot-configuration application
  - Topic-metrics management

  During rolling upgrades, because old-version nodes still exist in the cluster, these APIs may return inaccurate results or fail.

- Fixed inaccurate mailbox length logging in long-process mailbox alerts.

- Fixed a risk where `emqx_broker_helper` and `username_quota` processes could not recover from excessively long process mailboxes.

- Fixed an issue where RocketMQ resources could not release old-version code modules.

  Before this fix, even long after hot upgrade completion, RocketMQ resource processes could still block old-version code unloading, causing repeated scans for processes still using old code modules and introducing unnecessary performance overhead.

  Note that RocketMQ resources are restarted during hot upgrade, which may lead to a small number of RocketMQ messages being lost.

- Fixed a memory leak issue in the RocketMQ Producer.

- Fixed AppIDs from `management.default_application` and `management.bootstrap_apps_file` being treated as compatibility-mode (no permission record) AppIDs after the API key permission control was introduced in e4.4.34.

  Before this fix, AppIDs configured via `management.default_application` or loaded from `management.bootstrap_apps_file` had no permission record and were treated as compatibility-mode AppIDs, which caused repeated warning logs such as `AppId 'xxx' accessing '/api/v4/resources' in compatibility mode (no permission record)` on every API request. After this fix, these AppIDs are now treated as full-permission AppIDs. The log level for compatibility-mode AppIDs without a permission record has also been reduced from `warning` to `info`.

- Fixed an issue where SAML SSO login failures could leak EMQX internal error details in the response body.

  Before this fix, when a user successfully authenticated through SAML but the subsequent account provisioning or session setup on the EMQX side failed, internal error details were written directly into the response body returned to the browser. After this fix, the response body now returns a generic error message, and detailed information is written only to the server log for operators to investigate.

- Fixed an issue where a large number of worker processes could be spawned by `gen_rpc` when the MQTT message forwarding rate between nodes is extremely high, leading to the total number of processes exceeding system limits.

## e4.4.35

*Release Date: 2026-04-03*

### Bug Fixes

- Fixed routing table inconsistencies caused by EMQX restarts after network partitions.This issue is resolved by upgrading to `ekka-0.8.1.17`.

## e4.4.34

*Release Date: 2026-03-25*

### Enhancements

- Added API key permission control for management HTTP APIs.

  API keys can now be configured with category-based write permissions (`banned`, `rule_engine`, `resources`, `plugins`, `modules`), while `GET` requests remain readable for compatibility.

- Added Dashboard MFA authentication and session management.

  Dashboard now supports MFA setup/challenge flows, MFA status management APIs, JWT bearer sessions, and user logout.

- Added Dashboard SAML 2.0 SSO module.

  It supports IDP metadata integration, ACS callback handling, SP metadata export, optional SP-signed AuthnRequest, and configurable `force_mfa` for SSO users.

- Added HTTP API observability metrics.

  EMQX now records HTTP API success/failure counters and request duration histogram, exports them to Prometheus, and provides `/api/v4/http_api_metrics` for direct counter lookup.

- Improved Helm Chart startup behavior.

  The default `podManagementPolicy` is changed to `OrderedReady`, and a DNS-wait init container is added for `k8s`/`dns` discovery modes to improve cluster bootstrap stability.
  
- Improved `ehttpc` handling of head-of-line blocking: when blocking is detected, it now automatically disconnects and reconnects, preventing a small number of long-running requests from blocking the entire connection.
  
  This improvement affects all components that rely on ehttpc, including HTTP ACL and authentication, WebHook resources, IoTDB resources, SAP Event Mesh resources, and GCP PubSub resources.

### Bug Fixes

- Fixed trace module table handling during hot upgrade and rolling upgrade to avoid trace table copy inconsistencies and startup issues.

- Fixed Pulsar bridge single-message parsing by upgrading `pulsar-client-erl` to `0.7.3`.

- Fixed an issue where the HTTP API could not update the ACL file to an empty value.

- Optimized `emqx_vm_mon` resource usage to reduce memory overhead in high-connection scenarios.

- Fixed slow HTTP API response caused by system memory usage retrieval.

  Previously, with a large number of connections, retrieving memory usage via `memsup` was slow because `memsup` would traverse all Erlang processes to find the one with the highest memory usage, in addition to getting system memory utilization. The current version disables this behavior by setting `os_mon.memsup_system_only = true`, retrieving only system memory usage.

  Both `/nodes` and `/emqx_prometheus` endpoints were affected by this issue.

- Upgraded `eredis_cluster` to `0.7.8` to improve Redis Cluster reconnect backoff behavior.

- Upgraded `wolff` to `1.5.20` to include Kafka client stability fixes.

- Fixed license loading behavior when a node joins a cluster by prioritizing the cluster license and preventing the use of invalid or expired licenses.

## e4.4.33

*Release Date: 2025-11-26*

### Enhancements

- Added rate limiting based on Tag.

  Users can now use Tags returned by the HTTP authentication service to categorize clients and apply rate limits based on these categories.

- Reduced memory consumption of the ACL cache feature.

  Previously, when MQTT message payloads were large, the ACL cache feature consumed significant memory, with usage proportional to the number of MQTT sessions.

- The username quota module now supports kicking all client connections for a specified username.

- Improved user experience on the "Usage" page of the username quota module.

  Previously, the "Usage" page automatically sorted usernames by session count, displaying those with the most sessions at the top. However, when there were many usernames, sorting caused long page load times and affected user experience. Now, a sort button has been added to the page, and sorting is only performed when the button is clicked.

- Reduced system resource consumption of the username quota module during cluster node changes.

  This optimization reduces unnecessary data synchronization operations when the module detects other nodes going offline, thereby lowering system resource usage.

### Bug Fixes

- Fixed an issue where SQL multi-row insert syntax could not be used in MySQL and PostgreSQL actions. The following error message would appear in the logs:

  ```
  ... Not an INSERT statement or incorrect SQL syntax
  ```

- Fixed an issue where the LwM2M module failed to start during rolling upgrades. The following error message would appear in the logs:

  ```
  [error] init_module_failure, module: emqx_module_proto_lwm2m, reason: {badkey,<<"coap_max_block_size">>}, ...
  ```

- Fixed the default XML path error for the LwM2M module in EMQX environments installed via binary packages.

- Fixed an issue where cached messages in Kafka Producer could not be sent after Kafka service recovery. The following error message would appear in the logs:

  ```
  [warning] your-kafka-topic replayq_overflow_dropped_number_of_requests 2444
  ```

- Fixed an issue where the log tracing feature could become unusable after upgrading EMQX versions due to the loss of the `emqx_trace` remote table.

  In certain upgrade scenarios, users might add a new-version EMQX node to a running cluster that includes older-version nodes, and later remove the old nodes. If an old node is stopped (e.g., using the `emqx stop` command) before being removed via the CLI or API, and if log tracing was previously enabled on that node, the log tracing module on the new node may fail due to missing access to the `emqx_trace` remote table.

  This issue can also cause the `emqx ctl cluster force-leave <node>` command to fail.

  This fix ensures that the log tracing module automatically restores the `emqx_trace` table during startup. Once the module is initialized, the `force-leave` command will also function correctly.

- Fixed inaccurate rate limiting.

  Corrected the implementation of the token bucket algorithm in rate limiting. Before the fix, the actual maximum achievable rate was always slightly higher than the configured value.

## e4.4.32

*Release Date: 2025-07-30*

### Enhancements

- Support for placeholders in HTTP headers in the HTTP AUTH/ACL module.

  The HTTP AUTH/ACL module now supports using placeholders (such as `%u`, `%c`, etc.) in the values of HTTP request headers, allowing dynamic insertion of client information.

- Optimized default Erlang VM parameters.

  - `+sbwt none +sbwtdcpu none +sbwtdio none`: Disables scheduler busy-waiting to reduce CPU consumption.
  - `+sbt db`: Configures scheduler threads to use the default binding strategy to CPU cores.
  - `+zdbbl 32768`: Increases the buffer size for distributed channels.

- Periodic global garbage collection (GC) is disabled by default.

  The default value of the `node.global_gc_interval` configuration is now set to `Disabled`.

### Bug Fixes

- Fixed an issue where Kafka resources failed to authenticate using the "SCRAM_SHA_256" method.

## e4.4.31

*Release Date: 2025-07-15*

### Enhancements

- Improved performance of the Username Quota module.

  When the Username Quota feature is enabled in a multi-node cluster, EMQX nodes need to frequently synchronize username state (i.e., mappings between usernames and client IDs) with other nodes, which can cause performance overhead. This version introduces batch synchronization, reducing CPU usage.

- Added “Refresh Username Interval” configuration option.

  To prevent inconsistencies in the username quota table across nodes under certain extreme conditions, this version adds a scheduled refresh mechanism. EMQX will periodically fetch username status from other nodes to update the local quota table. The default interval is 15 minutes, and the minimum configurable value is 30 seconds.

- Added “Send Undefined Properties” option to the Republish action.

  This option controls whether undefined MQTT properties and user properties are included in republished messages. When enabled, such properties are added with the string `"undefined"` as their value. When disabled, they will be omitted from the message.

- Improved HTTP API stability under high-latency network conditions.

  Parts of the HTTP API implementation that relied on RPC have been refactored to use `gen_rpc`, avoiding contention for Erlang’s distributed RPC channels and reducing the risk of blocking.

- Optimized the query performance of the built-in database authentication (`auth_mnesia`).

  Previously, the query performance of the built-in authentication database would degrade as the number of records increased, leading to high CPU consumption during periods of high-frequency or concurrent client logins. After the optimization, query performance is no longer affected by the number of records, resulting in improved authentication efficiency and overall system stability.

### Bug Fixes

- Fixed inconsistent routing tables or client global registries after cluster healing.

  In cases where a network partition causes the cluster to split into overlapping subgroups, simply restarting the minority partition might not fully restore consistency. This could lead to issues such as messages not being routed to subscribers on other nodes, or failure to kick out clients via the HTTP API.

  This version adjusts the cluster healing logic by ensuring that all nodes in both the minority partition and the overlapping group are restarted, ensuring consistency is restored across the cluster.

- Fixed ETS memory leak caused by exceptions in HTTP API calls.

  Resolved an issue where exceptions during certain HTTP API calls could result in memory leaks in ETS tables.

- Fixed an issue where listeners could not be added to gateway modules via the Dashboard.
  Previously, after creating a protocol gateway module, adding a listener through the module update interface had no effect. Affected protocols included CoAP, GB/T 32960, JT/T 808, LwM2M, MQTT-SN, STOMP, and TCP.

## e4.4.30

*Release Date: 2025-06-20*

### Enhancements

- Smoother global garbage collection.

  EMQX periodically performs garbage collection on all processes, with the interval controlled by the `node.global_gc_interval` setting (default: 15 minutes). This mechanism helps prevent situations where the Erlang VM's default garbage collection fails to reclaim off-heap binary memory in time under extreme conditions. However, this can cause noticeable periodic spikes in CPU usage. 
  
  The new global garbage collection mechanism performs garbage collection on processes in batches during each cycle, reducing fluctuations in CPU usage. This optimization only takes effect when `node.global_gc_interval` is set to more than one minute.

### Bug Fixes

- Fixed an issue where some connections would be disconnected when hot upgrading from older versions to 4.4.28 or 4.4.29. The number of disconnected clients is positively correlated with the message rate on the current node.


## e4.4.29

*Release Date: 2025-03-07*

### Enhancements

- Optimized License check performance.

  This optimization reduces the performance overhead of checking the total number of connections against the License when clients establish connections by minimizing inter-node RPC calls.

- Improved connection management during mass client reconnections to prevent connection rejections due to License limits.

  After this optimization, even if the current connection count exceeds the License limit, EMQX will still allow clients with an already established ClientID to reconnect.

- Enhanced Wolff to support Kafka topics being rebuilt with fewer partitions.

  Previously, Wolff (EMQX’s Kafka driver) only supported increasing the number of partitions in a Kafka topic (scaling up) but did not support reducing partitions (scaling down).

  Since Kafka does not allow direct partition reduction, users typically need to create a new topic and migrate data, or delete the old topic and create a new one with the same name if data loss is acceptable. Before this improvement, Wolff could not handle such cases correctly, potentially causing some producers to fail to reconnect.

- Unified default values for the `acceptors` and `max_connections` settings across all listeners.

  After the improvement, the default value for the `acceptors` setting is unified to 16 across all listener types, and the default value for `max_connections` is 1,024,000.

- Expanded configuration options for the Trace module.

  The Trace module now supports three new options:

  - **Line Max Size:** Controls the maximum number of characters per line in the log file (default: `2048`).
  - **File Max Size:** Sets the maximum size of a log file (default: `1GB`).
  - **Client Process Max Heap Size:** The default value is `512MB`, which helps prevent client connection processes from being terminated due to low default memory limits (64MB on 64-bit systems) when log tracing is enabled.

- Added a Warning log when a client process is terminated.

  Previously, when a client process was terminated due to memory constraints, the only available log was an Erlang/OTP error message, which did not specify which client was affected:

  ```
  [error] Process: <0.3540.0> on node 'emqx@127.0.0.1', Context: maximum heap size reached, Max Heap Size:      167772160, Total Heap Size: 200934817, Kill: true, ...
  ```

  Now, EMQX adds a Warning log alongside this message to help users identify the affected client:

  ```
  [warning] [CM] Clean down, clientid: abcd_bench_pub_1, pid: <0.3540.0>, reason: killed
  ```

### Bug Fixes

- Fixed an issue where EMQX deployed in containers could not update the `acceptors` and `max_connections` settings using the hot configuration feature.

- Fixed an issue where EMQX might fail to reconnect to Redis after a master-slave switch in Redis Cluster mode.

  Previously, if EMQX could not connect to the new Redis master node after a failover due to network issues, `eredis_cluster` (EMQX’s Redis Cluster driver) would enter an abnormal state, preventing it from reconnecting to Redis properly.

- Fixed an occasional unresponsiveness issue when downloading log tracing files from the Dashboard.

- Fixed a packet parsing issue in the Pulsar driver.

## e4.4.28

*Release Date: 2025-01-23*

### Enhancements

- Improved the self-healing capability of the EMQX cluster.

  Previously, EMQX could only self-heal simple split-brain scenarios, but not others:

  - When one node can maintain contact with all other nodes, it is used as the base node, and other nodes are restarted to restore the cluster.
  - When the split-brain forms two sub-clusters, the sub-cluster with fewer nodes is restarted to restore the cluster.

  After the improvement, even if the split-brain becomes multiple complex and asymmetric clusters, EMQX can still self-heal.

- Optimized the performance of handling wildcard subscriptions and un-subscriptions in EMQX.

  This improvement changes the prefix tree table from a `mnesia` table that needs to be replicated between nodes to an `ETS` table, eliminating the time spent synchronizing prefix tree information between nodes. After the improvement, EMQX's subscription handling is **asynchronous**:

  1. First, EMQX updates the prefix tree and routing records locally and replies with SUBACK.
  2. The routing information is asynchronously updated to other nodes, which then update their own prefix trees.

  This optimization will significantly improve the performance of handling subscriptions and un-subscriptions in EMQX, especially when there are many nodes and high network latency between nodes.

  Note that if there are older versions of EMQX nodes in the cluster, wildcard subscriptions added on the older nodes can be correctly established on the new version nodes, but not vice versa. This means that during a rolling upgrade, wildcard subscriptions made on newly upgraded nodes may not receive messages from older nodes. This issue is automatically resolved once all nodes are upgraded. After a node is upgraded, the prefix tree will be rebuilt through the routing table, so routing information will not be lost during the rolling upgrade.

- Optimized the matching performance of the rule engine.

  This optimization improves the matching performance of the rule engine by caching the topic prefix tree and removing excessive topic splitting operations. This optimization is more significant in scenarios with many rules.

- Added a "Buffer Max Linger Time" option to the Kafka action.

  This option controls the maximum wait time for the producer to collect messages for each partition before writing them to the buffer in batches. The default value of `0ms` means no waiting. For non-memory buffering modes, it is recommended to set at least `5ms` to reduce IOPS.

- Changed the handling of alarms to asynchronous mode.

  Previously, alarms were handled synchronously, and a large number of `conn_congestion` alarms could affect the MQTT connection process. Now, alarms are handled asynchronously, and overload protection has been added. When the alarm system is overloaded, alarms will enter a "silent period" of one minute, during which any alarms will be discarded.

- Added monitoring and alarming for process message queue length.

  Two new configuration items `vm_mon.process_long_msgq` and `vm_mon.process_alarm_top_n` have been added to control the monitoring and alarming of process message queue length.

  - `vm_mon.process_long_msgq`: Triggers an alarm when the mailbox of a process in EMQX exceeds this length, with a default value of `80`.
  - `vm_mon.process_alarm_top_n`: When an alarm is triggered, include the information of the top N processes with the longest non-zero message queues in the alarm. The default value is `5`.

- Optimized the logging of CONNECT packet parsing failures.

  After the improvement, if an MQTT connection is disconnected due to a failure in parsing the CONNECT variable header, `esockd` will no longer log such errors, and the disconnection reason will be marked as: `malformed_connect_variable_header`:

  ```
  [error] supervisor: 'esockd_connection_sup - <0.5949.0>', errorContext: connection_shutdown, reason: {badmatch,<<>>}, offender: [{pid,<0.13949.4720>}, ...]
  ```

- Changed the log to "Always Asynchronous" mode.

  Previously, the default value of the `log.sync_mode_qlen` configuration was 100, meaning that when the log queue length exceeded 100, the log would switch to synchronous mode. This has been changed to 3000, consistent with the default value of `log.drop_mode_qlen`, so that the log handler always works in asynchronous mode and starts discarding logs when the queue length exceeds 3000.

- Optimized the performance of slow subscriptions.

  This optimization slightly reduces the performance overhead of the slow subscription feature by avoiding calling `ets:info(emqx_slow_subs_topk, size)`.

- Reduced the time spent updating listeners through hot configuration.

  Previously, when updating listener configurations through hot configuration, EMQX would sequentially update and restart listeners on each node, which could take a long time when there were many connections. Now, by using `erpc:multicall/4`, EMQX will update listeners on each node in parallel, reducing the time spent.

- Avoid blocking `ecpool_sup` by slow-starting `ecpool_worker`.

### Bug Fixes

- Fixed an issue where the username of a persistent session would disappear from the username quota page.

  Before the fix, the username of a persistent session's MQTT client would disappear from the username quota page after reconnecting.

- Fixed a performance degradation issue caused by log throttling.

  Before the fix, due to issues in the log throttling feature, enabling log tracing would significantly increase EMQX's resource consumption.

## e4.4.27

*Release Date: 2024-11-28*

### Enhancements

- Added two parameters `Message Delivery Timeout` and `Max Message Retry Count` to the MQTT Bridge action to prevent MQTT bridge blockage caused by the peer not replying PUBACKs.

  + `Message Delivery Timeout`: defaults to 30 seconds. If the time taken to deliver a QoS1 or QoS2 message exceeds this value, the message will be discarded.
  + `Max Message Retry Count`: defaults to 3. If an ACK is not received within the retransmission interval, the message will be retransmitted, with the maximum number of retransmissions not exceeding this value.

- Optimized the logic for restarting listeners in the Hot configuration module.

  Now, when the user starts/restarts the Hot configuration module, even if EMQX detects that the listener configuration in the `mnesia` table has been updated, the listener will not restart.
  EMQX will print the following log to prompt the user to manually restart the listener:

  ```
  [EMQX_HOT_CONF] There is a difference between the listener conf in the hot conf module and the one currently in use at runtime. Please restart the listener at an appropriate time to ensure the configuration is correctly applied. listener: mqtt:tcp:external, conf_in_use: #{...}, hot_conf: #{...}
  ```

- The `Waiting to join` status will no longer be displayed on the node information page of the Dashboard.

  Now nodes only have two statuses: `Running` or `Stopped`.

- Added support for Amazon Linux 2023 installation packages.

- Now the MySQL and PostgreSQL actions in batch mode also support the `ON DUPLICATE KEY UPDATE` or `ON CONFLICT DO NOTHING` statements.

  If you want to avoid inserting duplicate data when there is a primary key conflict, you can use the following statements:

  MySQL:
  ```sql
  INSERT INTO t_mqtt_msg(msgid, topic, qos, payload, arrived) VALUES (${id}, ${topic}, ${qos}, ${payload}, FROM_UNIXTIME(${timestamp}/1000)) ON DUPLICATE KEY UPDATE id=id
  ```

  PostgreSQL:
  ```sql
  INSERT INTO t_mqtt_msg(msgid, topic, qos, payload, arrived) VALUES (${id}, ${topic}, ${qos}, ${payload}, to_timestamp(${timestamp}::double precision /1000)) ON CONFLICT DO NOTHING
  ```

  However, please note that placeholders cannot be used after the `ON DUPLICATE KEY UPDATE` or `ON CONFLICT` statements.

- Optimized the performance of `ecpool`.

- In the hot configuration page on the Dashboard, `allow_anonymous` can now be set to `false_quick_deny`.

  If set to `false_quick_deny`, EMQX will quickly deny anonymous (no username) clients, thereby skipping the authentication backend check.

### Bug Fixes

- Fixed an issue where Kafka actions failed due to corrupted cache files after a server power outage.

  After the fix, if a corrupted cache file is detected, the Kafka producer will discard the unrecoverable messages.

- Fixed an issue where MQTT messages could not be synchronized between nodes after a hot upgrade.

  Upgrading from an older version to any version between `4.4.12` and `4.4.22` could cause this issue. The logs would show an undefined error in the `gen_rpc_auth` code module:

  ```
  {undef,[{gen_rpc_auth,connect_with_auth,[gen_rpc_driver_tcp,'emqx@10.0.1.1',5370],[]}, ...]}
  ```

- Fixed an issue where a 500 error was returned when the Username Quota module was not enabled and the HTTP API attempted to retrieve user information.

- Fixed an issue where the `emqx_mod_acl_internal` hook was mounted repeatedly after importing backup files from older versions.

- Fixed an issue where a 500 error would briefly occur when using the HTTP API to retrieve the alarm list while a node was joining the cluster.

## 4.4.26

*Release Date: 2024-09-26*

### Bug Fixes

- Fixed an issue that prevented nodes from joining an older version cluster.

  In version 4.4.25, this issue occurred due to the absence of the username quota table.

- Fixed an issue where the username quota interface could not search for usernames containing special characters.

  Before the fix, the API interface for querying username quota details did not perform URL decoding.

- Fixed an issue that resulted in some usernames being absent from the username quota interface.

  This issue arose when sessions existed in EMQX before enabling the username quota module, leading to incomplete username lists.

## 4.4.25

*Release Date: 2024-09-13*

### Enhancements

- Introduced a username quota limitation module to restrict the number of sessions that a single MQTT username can log in with.

  This feature can be configured in the Dashboard under **Modules** -> **Username Quota**. In the **Configuration** tab, you can add a username white list, where usernames in the white list will not be subject to quota restrictions.

  Note that if this feature is enabled, a whitelist must be used to bypass the username quota restrictions for MQTT bridging.

- Improved error log when an illegal Will QoS value is carried in the CONNECT message when using the MQTT 3.1.1 protocol.

- Enhanced performance for sending messages to Redis.

  Previously, due to the limitations of the `gen_tcp:send/2` implementation, as more messages piled up in the Redis Client process’s send queue, the sending performance would gradually decrease. Thus, under high message traffic, the Redis Client process could become a system bottleneck.

  This optimization improves the sending performance of Redis Authentication/ACL, Redis Plugin, and Redis Rule Engine resources. For Redis authentication functionality, it relieves the pressure during mass device reconnections after a service interruption.

- Increased the file size limit for a single log trace from 512MB to 1GB.

- Improved the ACL feature in the "Internal DB AUTH/ACL" module.

  - You can now set a limit on the number of ACL entries for a single client in the built-in ACL module.

    When publishing or subscribing to a topic, ACL validation requires traversing the client’s ACL entries. Therefore, adding too many ACL entries for a single client could degrade the performance of publishing or subscribing. You can now limit the number of ACL entries added for a single client using the `auth.mnesia.max_acls_for_each_login` configuration item or the `Max ACLs"`parameter in the module.

  - Enhanced the matching performance of the built-in ACL module.

    By optimizing the storage structure of the ACL table and the topic matching logic, the performance of searching and matching ACL entries in the built-in ACL module has been improved. The more ACL entries a single client has, the more significant the performance improvement.

  - Added/removed ACL entries in the built-in ACL module will now reset the ACL cache.

- The rule engine's batch sending process now supports overload protection.

  When batch sending is enabled, the rule engine creates a group of processes to buffer and batch send messages for actions. If asynchronous sending mode is used, when the external database response is too slow, messages may pile up in the batch process’s message queue, posing a risk of exceeding system memory limits. Now, the batch sending function of the rule engine will be limited by overload protection. When the message queue size exceeds `"Maximum Batch Size" * 10` (if the value of `"Maximum Batch Size" * 10` is less than 1000, then the minimum message queue size is 1000), the action will be "unloaded" for a period of time (default 60 seconds). During this time, subsequent messages sent to the action will be discarded, and the `action_olp_blocked/<RuleID>/<ActionID>` alarm will be triggered.

  Actions subject to overload protection:

  - Data to Cassandra
  - Data to ClickHouse
  - Data to DolphinDB
  - Data to InfluxDB
  - Data to IoTDB
  - Data to Lindorm
  - Data to MySQL
  - Data to Oracle Database
  - Data to PostgreSQL
  - Data to SQLServer
  - Data to Tablestore
  - Data to TDengine
  - Data to GCP Pubsub

- Added support for inserting undefined values as `NULL` into databases.

  Various database actions in the rule engine support constructing insert statements using `${var}` placeholders. Previously, if a placeholder variable was undefined, the rule engine might insert the string `undefined` into the database. Now, a new option `Insert Undefined Values as NULL` has been added to the database-related actions, allowing `NULL` to be inserted into the database when a variable is undefined.

  Actions supporting this option:

  - Data to Cassandra
  - Data to ClickHouse
  - Data to DolphinDB
  - Data to MySQL
  - Data to Oracle Database
  - Data to PostgreSQL
  - Data to SQLServer
  - Data to TDengine

- Added support for log throttling.

  When certain abnormal situations occur, a large number of repetitive (similar content) logs may be generated, increasing system load and potentially overshadowing other useful log information. Now, you can configure a time window and maximum log rate within that window using the `log.throttling` setting in the `etc/logger.conf` file.

  Note that to improve the efficiency of the throttling function, EMQX will start N throttlers, where N is the number of CPU cores. This means that if `log.throttling = 50,60s` is set, each throttler will restrict the logging of the same message (determined by the log’s module name and line number) to a maximum of 50 times per minute. Assuming 8 CPU cores, the system could log between 50 and 400 messages per minute depending on Erlang VM process scheduling. If logs are dropped by the throttler, EMQX will log a message indicating the number of logs that were dropped:

  ```
  log throttled during last 60s, dropped_msg: #{{emqx_channel,1400} => #{msg => "Client ~s (Username: '~s') login failed for ~0p", count => 33}}
  ```

  This log indicates that in the last 60 seconds, 33 logs from line 1400 of the `emqx_channel` module were dropped by EMQX.

  This feature is enabled by default for warning and higher log levels, with a default setting of `50,60s`.

- Added support for configuring HTTP/HTTPS management interface timeouts.

  Two timeout-related configurations have been added to the `etc/plugins/emqx_management.conf` file:

  - `management.listener.<Proto>.request_timeout`: Specifies the time after establishing a TCP connection within which the server will close the connection if no HTTP request is received. The default is 5 seconds.
  - `management.listener.<Proto>.idle_timeout`: Specifies the idle timeout period. After receiving at least one HTTP request on the connection, if no further requests are received, the server will close the connection after the specified time. The default is 60 seconds.

  Here, `<Proto>` can be `http` or `https`.

- Added validation for the target topic in the "Republish" action.

  After the improvement, when the "Republish" action sends a message, it will validate the legality of the target topic. If the topic is a non-UTF-8 encoded binary, the action will fail.

- Optimized the performance of the Redis-Cluster driver.

  This optimization reduces the memory footprint of EMQX when accessing Redis Cluster. The following features benefit from this optimization:

  - Redis Authentication/ACL
  - Redis Plugin
  - Redis Actions in the Rule Engine

### Bug Fixes

- Fixed an issue where sending messages exceeding Kafka server's maximum message size limit would cause the Kafka Producer to become blocked.

  Previously, when a single message exceeded the `message.max.bytes` configured on the Kafka server, the Kafka Producer's send queue in the rule engine would become blocked, and subsequent messages would be buffered until reaching the maximum cache limit set by `Max Cache Bytes`. Now, if a single message exceeds the `Max Batch Bytes` limit configured in the rule engine's Kafka resource, the Kafka Producer will discard the message to prevent queue blockage.

- Fixed an issue where the "resource down" alarm could not be cleared in certain situations.

- Fixed an issue where the `timestamp` field value was incorrect in rules triggered by Will messages. The field value should represent the time the rule was triggered, not the client's connection time.

- Fixed an issue where the Kafka action failed to send data when `username` was used as the `Message Key`.

  Previously, if the Kafka `Message Key` was set to `username` but the MQTT client did not provide a username at login, the Kafka Producer would fail to send the message. After the fix, for messages without a username, the Kafka Producer will use the string `undefined` as the Message Key.

- Fixed an issue where the rule engine failed to trigger the `$events/client_disconnected` event when a process terminated unexpectedly.

- Fixed an issue where the DynamoDB action failed to send data when `clientid` was set as the `Hash Key`.

- Fixed an issue which may cause shared-subscription sticky strategy degrading into random after node restart.

## 4.4.24

*Release Date: 2024-04-16*

### Enhancements

- Make `/load_rebalance/availability_check` public, i.e. not requiring authentication. This simplifies load balancer setup. Also make this API method maximally lightweight to avoid possible overloading the broker.

- Made rebalance/evacuation more graceful during the wait health check phase. The connections to nodes
  marked for eviction are now not prohibited during this phase.

  During this phase it is unknown whether these nodes are all marked unhealthy by the load balancer, so prohibiting connections to them may cause multiple unsuccessful attempts to reconnect.

- Improved the issue of a too short Idle Timeout for the HTTP API.

  Previously, the `idle_timeout` for the HTTP API was set to 5 seconds. If the HTTP API did not receive any requests within 5 seconds, the TCP connection of HTTP would be closed by EMQX. This change increases the HTTP API's `idle_timeout` to 60 seconds.

- Enhanced the descriptions of certain configuration fields and options.

  * Improved descriptions of the `Base URL` and `Path` parameters in Webhook resources and actions.
  * Enhanced the description of the `idle_timeout` configuration for WS/WSS listeners in hot configurations.
  * Improved the detailed description of the `Max Returned Count` parameter in offline message-related actions.
  * Renamed the English parameter `Key` in ClickHouse resources to `Password`.
  * Renamed the `PartitionKey` parameter in HStreamDB actions to `Partition Key`.
  * Updated the detailed description of the `Maximum Retained Message Size` parameter in the Retainer module from `0B` to `0`.
  * Renamed `Message Interception` to `Intercept Empty Messages` in the Retainer module and improved its description.

- Checked the value ranges and validity of certain configuration options.

  * Checked that the `mqtt.max_topic_levels`, `mqtt.max_packet_size`, `keepalive_backoff` configuration options must be non-negative.
  * When starting SSL listeners, checked the dependencies of the `verify_peer`, `fail_if_no_peer_cert`, and `cacertfile` parameters. Previously, this check only occurred when SSL clients attempted to establish a connection.
  * Checked that the `acceptors`, `max_connections`, `max_conn_rate`, and `active_n` parameters in listener configurations must be non-negative.
  * Checked that the `Heartbeat Interval` and `Automatic Reconnection Interval` parameters in RabbitMQ resources must be correct time length strings.
  * Fixed an issue where duplicate ports were not checked for GB/T 32960 and JT/T808 listeners.
  * Fixed an issue in the GB/T 32960 and JT/T808 gateway configurations where certain parameter values were not validated.

- Optimized log formats and addressed some display issues on the Dashboard.

  * Improved the precision of rule engine rate values occasionally showing very long floating-point numbers on the Dashboard, now accurate to two decimal places.
  * In the alert messages for system resource usage, the CPU usage value is now precise to two decimal places.
  * Removed debug fields like `mfa` from logs.

- Rule engine now supports user-defined SQL functions.

  Assuming a user-customized plugin contains a module named `emqx_rule_funcs1` with a function named `func`, in the rule engine, users can use it like this:

  ```SQL
  SELECT emqx_rule_funcs1.func() FROM "t/#"
  ```

  Note that the module name must be prefixed with either `emqx_rule_funcs` or `EmqxRuleFuncs`.

- The Kafka consumer group module now supports more authentication methods.

  Now, the Kafka consumer group module supports multiple authentication methods, including PLAIN, SCRAM_SHA_256, and KERBEROS, just like Kafka resources.

- Added overload protection for certain HTTP API methods that consume more system resources.

  * The `GET /api/v4/clients/*` related APIs
  * The `GET /api/v4/routes` API
  * The `GET /api/v4/subscriptions` API
  * The `GET /api/v4/rules` API
  * The `GET /api/v4/banned` API
  * The `GET /api/v4/audits` API
  * APIs for searching usernames and client IDs in the built-in authentication module.

### Bug Fixes

- Fixed the `date_to_unix_ts()` SQL function in the rule engine returns an incorrect value when the input date is a leap year.

- During node evacuation, evacuate all disconnected sessions, not only those started with `clean_start` set to `false`.

  Before the fix, if the client sets `clean_start = true` and a non-zero `Session-Expiry-Interval`, the session will not be evacuated, resulting in the loss of the session after the node is closed.

- Fixed the Redis authentication exception when corresponding authentication information is not found in Redis.

- Fixed the exception caused by uninitialized ETS table during the startup process of an EMQX node when accessing the HTTP API.

- Fixed the issue of failing to load extension plugins under certain circumstances.

  The `plugins.expand_plugins_dir` configuration can specify a directory where EMQX will search for and load plugins during startup.
  Under certain circumstances, plugin files may be loaded multiple times, causing EMQX to fail to start.

- Fixed the issue of being unable to clear the ACL cache for a single client using the command line.

  Previously, the command `emqx ctl acl cache-clean 'mqttx_458d5222'` did not work.

- Fixed the problem where fuzzy searches on the rule list, built-in authentication/authorization list pages did not show more pagination, causing incomplete data display.

- Fixed the inaccurate error logs printed by EMQX when attempting to download trace log files in the "waiting to start" state.

- Fixed the issue with the SSL listener configuration during the first use of the hot configuration feature, where the `backlog` configuration item was displayed as empty and required, causing form submission failure.

  After the fix, the `backlog` configuration is made optional with a default value of 1024.

- Fixed the issue where validators related to `zone` in the configured `emqx.schema` file were not effective.

- Fixed the problem in the response of the audit log query API, where the `operation_result` field remained `success` even when the HTTP Status Code for the queried information was 500.

- Fixed the issue of duplicate GB/T 32960 client IDs on the Dashboard.

## 4.4.23

*Release Date: 2023-11-24*

### Enhancements

- Improved the performance of message sending between EMQX nodes.

  `gen_rpc` is the RPC channel used internally by EMQX for sending MQTT messages between nodes. In this improvement, we optimized the `gen_rpc`'s ability to handle backlogged messages in the channel, allowing the system to recover more quickly from traffic peaks.

### Bug Fixes

- Fixed the issue that the rule engine could not connect to [upstash](https://upstash.com/) Redis.

  Before the fix, after establishing a TCP connection with the Redis service, the Redis driver of emqx used [Inline Commands](https://redis.io/docs/reference/protocol-spec/#inline-commands) to send AUTH and SELECT commands. However, the upstash Redis service did not support Inline Commands, which caused the rule engine to fail to connect to the upstash Redis service.
  After the fix, the redis driver of emqx uses RESP (REdis Serialization Protocol) to send AUTH and SELECT commands.

- Added validity check for some parameters of the "Offline Msg to Redis" action and Redis resource.

  - Checked the "Redis Key TTL" parameter of the "Offline Msg to Redis" action.
  - Checked the "Redis Database" parameter of the Redis resource.

## 4.4.22

*Release Date: 2023-11-01*

### Enhancements

- Added the Audit Log feature to track important operation changes.

  - To enable the Audit Log, click **General** -> **Audit Log** -> **Enable** on Dashboard, modify the parameters, and click **Add**.
  - Once enabled, all HTTP requests except `GET` and CLI executions will be recorded.
  - The most recent 5,000 audit log entries are visible by default in the Dashboard, while the complete log file is stored in the `data/audit` directory.

- Added support for Role-Based Access Control (RBAC) roles in the dashboard. With this new functionality, users can be assigned one of two roles: "Administrator" or "Viewer" when logging into the Dashboard, each with distinct permissions.

  - Administrator Role: Administrators enjoy unrestricted access, granting them full control over all aspects of the dashboard's functionality.
  - Viewer Role: Viewers are limited to read-only access. They can view dashboard information but are unable to make any modifications.

  RBAC ensures that the right users have the appropriate level of access, simplifying user management and access control and enhancing security and data integrity.

- LwM2M gateway supported sending downlink data using Block Wise Transfer.

- Added the new SQL functions: map_keys(), map_values(), map_to_entries(), join_to_string(), join_to_string(), join_to_sql_values_string(), is_null_var(), is_not_null_var().

  For more information on the functions and their usage, refer to the documentation.

- Added `Forward QoS` configuration option for the action of "Data bridge to MQTT Broker" to specify the QoS level of messages to be forwarded through the MQTT bridge.

- Added support for specifying the expiration time of MQTT messages via configuration file.

  See the description of the `mqtt.message_expiry_interval` configuration in the `emqx.conf` file for more details.

- Updated Erlang/OTP version to OTP-24.3.4.2-4.

- Added schema validations for better configuring OCSP Stapling and CRL Check consistency.

### Bug Fixes

- Resolved the issue causing the Kafka client (wolff) producer to crash.

  This problem occurred when a Kafka resource was inadvertently deleted during the initialization of certain rules, leading to a failure in the dependent rules. This error then propagated, triggering an error escalation mechanism, leading to the crash of all rules. The resolution prevents this propagation, ensuring the system stability.
  
- Fixed the issue that GBT32960 gateway module could not parse the `retry_interval` parameter.

- Fixed the issue that GBT32960 client was unable to fetch through the HTTP API.

- Fixed the issue that exception logs appeared when the OCPP client failed in authentication.

- Fixed the issue that OCPP gateway did not validate an empty ClientID.

- Upgraded RabbitMQ driver and fixed some security vulnerabilities.

- Fixed the issue with the GCP PubSub action in the rule engine, where the statistics counter did not increase in asynchronous sending mode.

- Fixed the issue that only the resources of the current node would reconnect when manually reconnecting resources.

- Fixed the issue that the statistics counter of actions was not reset after deleting and reimporting rules.

- Fixed the issue in cluster mode where restarting rules would result in an action resource leak.

  Before the fix, when stopping and starting rules, the action resource (some processes associated with the actions) leaked if the action creation failed on certain nodes.

- Fixed the issue of reduced performance in some data integration actions with batch mode in multi-CPU scenarios compared to versions before 4.4.5.

  In version 4.4.5, the number of workers in the batch process pool was modified to `number of CPU cores * 4`. When running on machines with a higher number of CPU cores, this resulted in an excessive number of worker processes, causing each process to accumulate relatively few messages within the specified batch time. This, in turn, led to a decrease in the performance of batch data sending.

  The fix no longer hardcodes the number of workers in the batch process pool. Instead, it introduces a new configuration option called `batch_pool_size`, with a default value of 8.

  The data integration actions affected are: data_to_cassa, data_to_clickhouse, data_to_influxdb, data_to_iotdb, data_to_lindorm, data_to_mysql, data_to_oracle, data_to_pgsql, data_to_sqlserver, data_to_tablestore, data_to_tdengine, data_to_gcp_pubsub.

- Fixed an issue in the MQTT bridge that sending QoS2 messages failed when using the MQTT 5.0 protocol.

- Fixed the issue that hot configuration updates failed when the configuration for a listener in the configuration file was missing.

- Fixed the issue of LwM2M gateway plugin startup failure.

  Before the fix, if the LwM2M module was first shut down and then the LwM2M plugin was started, it would result in a plugin startup failure. The log message was as follows:

  ```
  {emqx_lwm2m,{bad_return,{{emqx_lwm2m_app,start,[normal,[]]},{'EXIT',{{already_started,<0.3895.177>},[...]}}}}}
  ```

- Fixed the issue that the shared subscription topic prefix on the Dashboard was not displayed correctly.

  Before the fix, topics like `$share/g//t` would be displayed as `/t` on the client details page of the Dashboard, causing the shared subscription prefix to be lost. After the fix, it will be displayed correctly as `$share/g//t`.

- Added a `none` option for `peer_cert_as_username` and `peer_cert_as_clientid` in the configuration file. These two options are used to use (client) certificate content as the username/ClientID.

- Fixed the issue of occasional listener restarts when enabling hot configuration feature.

- Fixed the issue that errors occurred when stopping actively running rules.

  Before the fix, manually stopping actively running rules occasionally resulted in error logs like the following, indicating that the action was not properly initialized or had been cleared:

  ```
  foo@x.x.x.x:54663 Rule: <<"rule:ba48182b">>; Action: data_to_kafka; Resource: <<"resource:7bacacdc">>. Continue next action, reason: {error,{badmatch,not_found}, ...
  ```

  After the fix, such error logs are no longer generated, and error logs for uninitiated actions in other cases have been optimized.

- Fixed the issue of DTLS PSK handshake failure in the LwM2M gateway.

- Added checks for illegal fields in the retainer module's configuration.

  Added checks for the `Max Retained Messages` and `Max Retained Payload Size` fields to ensure they are non-negative values.

- Fixed the issue of failing to send messages to TDEngine after hot update.

- Fixed the issue of RabbitMQ resources becoming unavailable after hot update.

- Canceled the HTTP refresh timer of the OCSP when disabling OCSP stapling or the TLS listener.

- Canceled the CRL refresh timer when disabling CRL check or the TLS listener.

## 4.4.21

*Release Date: 2023-10-16*

### Enhancements

- Added support for Confluent data bridge.

- Now the MQTT topic field in the Kafka consumer group supports templates with placeholders.

  For example, if the key of the message consumed by Kafka is "a", and the configured MQTT topic is "topic/${key}", then the MQTT topic will be replaced with "topic/a" when the message is forwarded.

- Now the "Message Republish" action supports two new fields: "MQTT Properties" and "User Properties". Both of the fields are in the format of key-value pairs, and both the key and value support placeholders.

### Bug Fixes

- Fixed the issue that the Kafka action cannot send numeric values as Kafka Headers.

  Prior to this fix, when the "Kafka Headers value encode mode" was set to "NONE", if the "Kafka Headers" field contains a JSON object with numeric types (such as `{"a": 1, "b": "str"}`), the numeric values (`"a":1`) would be ignored and not sent to Kafka. After the fix, the numeric types in JSON will be converted to strings before being sent to Kafka.

## 4.4.20

*Release Date: 2023-08-01*

### Enhancements

- Improved the performance of sending data to Kafka and HStreamDB.

  This enhancement added an Erlang message buffer ahead of the driver process, reducing the frequency of internal message passing within EMQX. This optimization comes at the expense of increased message latency, but it significantly enhances the throughput capacity when sending data to Kafka and HStreamDB.

  Now, messages sent from EMQX to Kafka or HStreamDB drivers will first enter the buffer. When the number of cached messages reaches `message_accumulation_size` or the time interval reaches `message_accumulation_interval`, the buffered messages will be batched and sent to the Kafka or HStreamDB driver. The driver will then handle the forwarding to Kafka or HStreamDB services. Setting `message_accumulation_size = 0` (default value) will disable this message buffering feature.

- Added the `auto_reconnect` option for SQL Server resources.

  Before this improvement, when the connection between EMQX and the SQL Server database was disrupted, EMQX was unable to reconnect automatically. With this new enhancement, EMQX can reconnect automatically. You can still opt to set `auto_reconnect = false` to turn off the automatic reconnection feature.

- Added TLS connection support to RabbitMQ resource.

- Added support for defining attributes and ordering key for GCP PubSub actions.

### Bug Fixes

- Fixed the issue that the `mongo_date()` function of the rule engine cannot be tested on the Dashboard.

  Before the fix, `mongo_date()` can be used normally, but an error will occur when testing on the SQL test page of the Dashboard.

- Fixed the issue where the rule engine failed to send messages through RabbitMQ actions after a hot upgrade to version 4.4.19.

## 4.4.19

*Release Date: 2023-06-27*

### Enhancements

- Added support for TCP keep-alive in MQTT/TCP and MQTT/SSL listeners [#10854](https://github.com/emqx/emqx/pull/10854).

  A new configuration option has been added: `zone.<zone-name>.tcp_keepalive = Idle,Interval,Probes`. Users can enable the TCP layer's Keep Alive feature and specify time parameters using this configuration. This configuration is only effective on Linux and MacOS systems.

- Improved error logs related to Proxy Protocol [emqx/esockd#177](https://github.com/emqx/esockd/pull/177).

  The sample logs before this improvement:

  ```
  2023-04-20T14:56:51.671735+08:00 [error] supervisor: 'esockd_connection_sup - <0.2537.0>', errorContext: connection_shutdown, reason: {invalid_proxy_info,<<"f\n">>}, offender: [{pid,<0.3192.0>},{name,connection},{mfargs,{...}}]

  2023-04-20T14:57:01.348275+08:00 [error] supervisor: 'esockd_connection_sup - <0.2537.0>', errorContext: connection_shutdown, reason: {proxy_proto_timeout,5000}, offender: [{pid,<0.3194.0>},{name,connection},{mfargs,{...}}]
  ```

  After the improvement:

  ```
  2023-04-20T18:07:06.180134+08:00 [error] [esockd_proxy_protocol] The listener 127.0.0.1:8883 is working in proxy protocol mode, but received invalid proxy_protocol header, raw_bytes=<<"f\n">>

  2023-04-20T18:10:17.205436+08:00 [error] [esockd_proxy_protocol] The listener 127.0.0.1:8883 is working in proxy protocol mode, but timed out while waiting for proxy_protocol header
  ```

- Added a new feature to enable partial certificate chain validation for TLS listeners [#10553](https://github.com/emqx/emqx/pull/10553).

  For details, please check out the `listener.ssl.external.partial_chain` in the `listeners.conf` config file.

- Added a new feature to enable client certificate extended key usage validation for TLS listeners [#10669](https://github.com/emqx/emqx/pull/10669).

  For details, please check out the `listener.ssl.external.verify_peer_ext_key_usage` in the `listeners.conf` config file.

- Added the `live_connections` field in the HTTP API `/api/v4/nodes` response [#10859](https://github.com/emqx/emqx/pull/10859).

  Previously, this interface had a `connections` field, which represented the number of active connections on the current node that had not expired. This means that even if the MQTT connection has been disconnected, as long as the client has a persistent session, it would still be counted in the `connections` field. The newly added `live_connections` field specifically counts the number of clients with MQTT connections that have not been disconnected.

- Added 3 random SQL functions to the rule engine [#11113](https://github.com/emqx/emqx/pull/11113).

  - random(): Generates a random number between 0 and 1 (0.0 =< X < 1.0).
  - uuid_v4(): Generates a random UUID (version 4) string.
  - uuid_v4_no_hyphen(): Generates a random UUID (version 4) string without hyphens.

- Added numerical range validation (23-65535) for the `mqtt.max_clientid_len` configuration parameter [#11096](https://github.com/emqx/emqx/pull/11096).

- Added a plugin `emqx_gcp_device`.

  It simplifies migration from Google IoT Core:
  - It allows import of Google IoT Core device configuration and authentication data.
  - Implements Google IoT Core compatible MQTT authentication.
  - Provides API endpoints for managing device configuration and authentication data.

- Added support for creating RabbitMQ actions with dynamic Routing Key.

  The "RabbitMQ Routing Key" parameter of RabbitMQ actions can now use dynamic variables in the `${key}` format.

- Added default ports for DynamoDB resources.

  Previously, the "DynamoDB Server" parameter of DynamoDB resources required a URL with a specified port number, otherwise the resource creation would fail.
  Now, if the URL does not include a port number, the default value will be 80 (HTTP) or 443 (HTTPS).

### Bug Fixes

- Fixed an issue where the rule engine was unable to access variables exported by `FOREACH` in the `DO` clause [#10620](https://github.com/emqx/emqx/pull/10620).

  Given a payload: `{"date": "2023-05-06", "array": ["a"]}`, as well as the following SQL statement:

  ```
  FOREACH payload.date as date, payload.array as elem
  DO date, elem
  FROM "t/#"
  ```

  Prior to the fix, the `date` variable exported by `FOREACH` could not be accessed in the `DO` clause of the above SQL, resulting in the following output for the SQL statement:
  `[{"elem": "a","date": "undefined"}]`.
  After the fix, the output of the SQL statement is: `[{"elem": "a","date": "2023-05-06"}]`

- Fixed the issue where the cache of rules failed to update in certain cases [#11072](https://github.com/emqx/emqx/pull/11072).

  Prior to the fix, after manually updating the rules, there could be instances where the cache update did not synchronize to certain nodes. This would result in inconsistent rule execution states across different nodes.

- Fixed an issue where the WebHook plugin failed to execute the `on_client_connack` hook [#10710](https://github.com/emqx/emqx/pull/10710).

  See <https://github.com/emqx/emqx/issues/10628> for more details.

- Fixed an issue related to reconnection of the authentication module.

  When starting EMQX, if the connection between the authentication module and the database is disconnected, the authentication module will periodically initiate reconnection.
  Prior to the fix, even if the module was manually disabled, EMQX would still periodically reconnect to the database. After the fix, reconnection attempts are made only when the module is enabled.

- Fixed an issue where the PgSQL authentication module lost Prepared Statements after reconnection.

  Prior to the fix, if the connection between the PgSQL authentication module and the database was disconnected and reconnected, authentication would fail due to the loss of Prepared Statements, and the following error log would be printed:

  ```
  2023-03-30T20:50:48.088416+08:00 [error] abc@124.79.220.151:58561 [Postgres] query '"auth_query"' failed: {error,error,<<"26000">>,invalid_sql_statement_name,<<"prepared statement \"auth_query\" does not exist">>,[...]}
  ```

- Fixed an issue where connection to Kafka failed after importing resources from version 4.4.9.

  Prior to the fix, when importing data from version 4.4.9 to 4.4.18, if the Kafka resource was not configured with a username and password (i.e. authentication mode was NONE), EMQX might incorrectly use PLAIN authentication mode to connect to Kafka after importing, resulting in authentication failure.

- Fixed the issue of EMQX docker container unable to integrate with Kafka using Kerberos authentication.

  Prior to the fix, the EMQX docker (alpine) image was missing two software packages, libsasl and cyrus-sasl-gssapiv2, which caused the Kerberos functionality to not work properly. The error log was as follows:

  ```
  2023-06-15T05:30:31.148811+00:00 [warning] ...,{connect_kafka_server_fail,[{<<"kafka-a:9092">>,{{not_loaded,[{module,sasl_auth},{line,212},{on_load_error_info,{error,{load_failed,"Failed to load NIF library: 'Error loading shared library libsasl2.so.3: No such file or directory (needed by /opt/emqx/lib/sasl_auth-2.0.1/priv/sasl_auth.so)'"}
  ```

- Fixed the data distribution logic of the RocketMQ action in the rule engine.

  Prior to the fix, in the scenario where EMQX sends data to a RocketMQ cluster in master-slave mode, if the RocketMQ cluster has multiple master nodes, regardless of whether the `roundrobin` or `key_dispatch` strategy is used, the messages will always be distributed to the first RocketMQ master node.

- Fixed the issue of module order changing after restarting or joining a cluster.

  Prior to the fix, after a node restarting or joining a cluster, the order of modules could change, which would cause the authentication chain order to change if multiple authentication modules were enabled.

- Fixed the issue of failing to import listener configurations from 4.4.7.

  Prior to the fix, if the JSON file contained configurations for "wss" or "wss" listeners, the import could fail due to an incompatible type of the `fail_if_no_subprotocol` configuration item, but without any error messages or logs.

- Fixed the issue of hot configurations not taking effect after a new node joins the cluster.

  Prior to the fix, when a node joined a cluster with hot configurations enabled, it could successfully replicate the hot configurations from the cluster, but the configurations did not take effect at runtime.

- Fix the issue that the WebSocket downlink message type of the OCPP gateway is incorrect.

  Prior to the fix, the WebSocket downlink message type of the OCPP gateway was `binary`, but it should be `text`.

- Fix issue when MQTT clients could not connect over TLS if the listener was configured to use TLS v1.3 only.

  The problem was that TLS connection was trying to use options incompatible with TLS v1.3.

- Fixed the issue of retainer module throwing errors after hot upgrade.

  After upgrading from old versions (e4.4.0 ~ e4.4.16) to e4.4.17 or e4.4.18, the retainer module might throw errors, causing retain messages to be unable to be sent properly. The error log is as follows:

  ```
  2023-05-17T01:48:44.515012+00:00 [error] mqtt_conti@62.93.210.184:54851 [Hooks] Failed to execute {fun emqx_retainer:on_session_subscribed/3,[]}: {error,badarg,[...]}
  ```

- Fixed the issue of error log appearing when testing the connectivity of RabbitMQ.

  Prior to the fix, when clicking the test button for RabbitMQ resources, the following error log would be printed (only the error log appeared, and the functionality was not affected):

  ```
  2023-06-02T05:59:16.025229+00:00 [error] Destroy Resource bridge_rabbit failed, ResId: <<"_probe_:6edc3a76">>, not_found
  ```

- Fixed the issue of creating multiple duplicate hot configuration modules when continuously clicking the **Enable** button on the Dashboard settings page.

## 4.4.18

*Release Date: 2023-04-28*

### Enhancements

- Added plugin `emqx_ocpp` to support the OCPP 1.6-J protocol.

    OCPP (Open Charge Point Protocol) is a protocol used for
    communication between electric vehicle charging stations and central
    management systems. This plugin serves as an OCPP gateway for EMQX,
    enabling seamless integration between OCPP and MQTT protocols. It
    facilitates the smooth connection of charging stations to EMQX
    through OCPP over WebSocket.".

    To start the plugin, you can use the
    `emqx_ctl plugins load emqx_ocpp` command or EMQX Dashboard.
    Additionally, tools such as
    [ocpp-go](https://github.com/lorenzodonini/ocpp-go) can be used to
    simulate charging points for message exchange testing.

- Improved the placeholder syntax of rule engine.

    The parameters of actions support using placeholder syntax to
    dynamically fill in the content of strings. The format of the
    placeholder syntax is `${key}`.\
    Before this improvement, the `key` in `${key}` could only contain
    letters, numbers, and underscores. Now the `key` supports any UTF8
    characters.

### Bug Fixes

- Fixed the issue where required plugins were missing in
    `data/load_plugins`.

    Before this fix, if the `data/load_plugins` file was manually
    deleted and EMQX was restarted, three required plugins
    (`emqx_schema_registry`, `emqx_eviction_agent`,
    `emqx_node_rebalance`) would not be automatically enabled and would
    not be recorded in the newly generated `data/load_plugins` file.

## 4.4.17

*Release Date: 2023-04-13*

### Enhancements

- When the listener enabled with `Proxy Protocol` receives a TCP port probe, no error logs will be printed anymore [emqx/esockd#172](https://github.com/emqx/esockd/pull/172).

  Before the fix, if the listener had enabled the proxy protocol (`listener.tcp.external.proxy_protocol=on`), but the connection was disconnected after the TCP handshake was completed and before the proxy information was received, the following error log would be printed:

  ```
  [error] supervisor: 'esockd_connection_sup - <0.3265.0>', errorContext: connection_shutdown, reason: {recv_proxy_info_error,tcp_closed}, offender:
  ```

  After the fix, no logs will be printed, but you can still view the error reason statistics through the `emqx_ctl listeners` command.

- Improved the error logs of the listener for file descriptor exhaustion [emqx/esockd#173](https://github.com/emqx/esockd/pull/173).

  Before the improvement, the log was:

  ```
  [error] Accept error on 0.0.0.0:1883: emfile
  ```

  After the improvement, the log became:

  ```
  [error] Accept error on 0.0.0.0:1883: EMFILE (Too many open files)
  ```

- Improved the performance of the rule engine when there are many rules [#10283](https://github.com/emqx/emqx/pull/10283)

  Before the improvement, when there were many rules, the rule engine would consume a lot of CPU time on rule queries and matching, becoming a performance bottleneck.
  In this optimization, by simply adding a cache to the rule list, the rule execution efficiency in this scenario was greatly improved.
  In our test, we created 700 rules that did not perform any actions (bound to the "do_nothing" debugging action) on a 32-core 32G virtual machine, and sent MQTT messages to EMQX at a rate of 1000 messages per second (that is, the rule trigger frequency was 700 * 1000 times per second).
  In the above scenario, the CPU usage of the optimized rule engine dropped to 55% ~ 60% of the previous level.

- Improve the alarm logs when importing data from old versions (4.2 or earlier).

  Before this change, if data was imported from versions 4.2 or earlier to version 4.4, the built-in authentication part of the data would be discarded due to the lack of authentication type, and the log description of the failure reason was not clear enough.
  After this change, the importing will fail, and the EMQX log will prompt the user to use the command line tool for data import and specify the authentication type:

  ```
  emqx_ctl data import <filename> --env '{"auth.mnesia.as":"username"}'
  ```

### Bug Fixes

- Fixed the issue where `Erlang distribution` could not use TLS [#9981](https://github.com/emqx/emqx/pull/9981).

  For more information on `Erlang distribution`, see [here](https://www.emqx.io/docs/en/v4.4/advanced/cluster.html).

- Fixed the issue where MQTT bridging could not verify TLS certificates with wildcard domains on the peer side [#10094](https://github.com/emqx/emqx/pull/10094).

- Fixed the issue where EMQX could not timely clear the information of disconnected MQTT connections when there were too many messages backlogged in the retainer. [#10189](https://github.com/emqx/emqx/pull/10189).

  Before the fix, the `emqx_retainer` plugin and the EMQX connection information cleanup task shared a process pool. Therefore, if the process pool was blocked by a large number of retain message distribution tasks, many disconnected MQTT connection information would not be cleared in time. See [#9409](https://github.com/emqx/emqx/issues/9409) for details.
  After the fix, the `emqx_retainer` plugin uses a separate process pool to avoid this problem.

- Fixed the issue where the path of the template file `service-monitor.yaml` in the Helm Chart was incorrect. [#10229](https://github.com/emqx/emqx/pull/10229)

- When upgrading from EMQX 4.3 to 4.4, EMQX will migrate the ACL table in the "built-in authentication" module upon restart.

  Before the fix, if data was migrated from version 4.3 to 4.4 by copying the `data/mnesia/<node-name>` directory, after the migration was completed,
  when viewing the "built-in authentication" module through the Dashboard, a 500 error would occur because the ACL table was not migrated to the new format.
  Note: This issue only occurs when the module is disabled, and users can manually enable the module to resolve it.
  After the fix, EMQX will attempt to migrate the ACL table upon restart after upgrading, thus avoiding this issue.

- Fix the issue of incorrect counting statistics for the IoTDB action.

  Before the fix, if all measurements were null, IoTDB would ignore them, not insert any data but return 200 OK, causing the increment of the successful sending count to be incorrect.
  After the fix, when all measurements are null, the IoTDB action will discard the request and count it as a sending failure.

- Fix the issue of rule creation failure when TDEngine SQL statements contain line breaks.

  Before the fix, TDEngine SQL statements could not contain line breaks. For example, when using the following statement as the `SQL template` parameter for the TDEngine action, rule creation would fail:

  ```
  INSERT INTO ${devid}
  USING
    tsdb.profit
  TAGS
    ('${custid}', '${devid}')
  VALUES (${ts}, ${value})
  ```

- Fix the issue of incorrect encoding of error messages returned by the HTTP API `/load_rebalance/:node/start`.

- Fix the process leak issue of the RocketMQ client in EMQX [rocketmq-client-erl#24](https://github.com/emqx/rocketmq-client-erl/pull/24).

  EMQX's RocketMQ client periodically obtains node information from RocketMQ, checks whether the node information has been updated, and updates or adds producer processes based on the returned results.
  Before the fix, due to problems with the method of comparing node information, process leaks could occur in certain situations.

## 4.4.16

*Release Date: 2023-03-10*

This version update includes 4 enhancements and 7 fixes.

### Enhancements

- Improve the logs for IoTDB resource.
  Before this change, if the user configured a different `iotdb_version` from the installed IoTDB
  version, sending messages to IoTDB will fail but it is hard to know the reason just from the log
  messages.
  After this change, we will print more readable logs to prompt the user that he may have
  configured a wrong `iotdb_version`.

- Don't print error logs when the offline-msg actions receive QoS0 messages.

- Change "EMQX" to "EMQX" from the outputs of CLIs and names of plugins.

### Bug Fixes

- Start the `emqx_schema_registry` plugin automatically when release hot upgrade.
  The `emqx_schema_registry` is a necessary plugin when using rules to decode serialized binary data
  (e.g. Protobuf or Avro), we should ensure this plugin started in the EMQX enterprise.

- Fix the issue that the `message_key` parameter of the RocketMQ action does not work.

- Fix the rule failed when processing the decoded protobuf messages.
  Before this fix, if the protobuf schema contains `oneof` definitions, the rule may failed when trying to parse the decoded message to JSON string.

- Fix the issue that send JSON Object as Kafka Headers failed.

- Delete the temporary directories generated by resources and `emqx-modules`.
  Before this fix, sometimes the sub-directories in `data/rules` and `data/modules` cannot be cleaned even after the resources or `emqx-module` are deleted.

- Fix some problems in the descriptions of HStreamDB resource fields.

- Avoid changing the payload of MQTT messages when printing debug logs [#10091](https://github.com/emqx/emqx/pull/10091).
  Before this fix, if EMQX receives a message with Payload "e\ne\nc\nc\n2\n\n\n", the log message will be as follows:

  ```
  2023-03-08T13:28:04.320622+08:00 [debug] mqttx_e34bd582@127.0.0.1:54020 [MQTT] RECV PUBLISH(Q1, R0, D0, Topic=t/1, PacketId=39467, Payload=e, e, c, c, 2, , , )
  ```

  This is the corresponding log message now:

  ```
  2023-03-08T14:26:50.935575+08:00 [debug] mqttx_e34bd582@127.0.0.1:54020 [MQTT] RECV PUBLISH(Q1, R0, D0, Topic=t/1, PacketId=39467, Payload=<<"e\ne\nc\nc\n2\n\n\n">>)
  ```

- Fixed an issue where the topic rewrite (topic_rewrite) module failed to convert `$SYS` topics:

  ```
  {error,badarg,{re,replace,[<<"topic/a/..."">>, "%c", emqx_mod_presence, [global]]}}
  ```

## 4.4.15

*Release Date: 2023-03-03*

This version update includes 16 enhancements and 20 fixes.
Among the enhancements, there are new exciting new features worth highlighting:

- Upgrade the MongoDB client library of EMQX to support MongoDB 5.1 and above.
- Dashboard supports the proxy protocol of HAProxy.
- Release the Ubuntu 22.04 installation package.
- Support Kafka headers in rule engine.
- Support storing data to IoTDB using rule-engine.

### Enhancements

- Support Kafka headers in rule engine.

- Support storing data to IoTDB using rule-engine.

- The JT/T 808 compatible non-standard location reporting messages. When a user uses a reserved ID to report a location, EMQX will pass it through in Base64 format instead of disconnecting the client.

- Only create EMQX modules locally when the emqx_modules application is started.
  Before this change, we RPC to all the nodes to create/recreate modules when emqx_modules application
  get started, so finally we created modules N^2 times on all the nodes (N times on each node).

- Improve the log message when the DynamoDB action cannot find the `hash_key` or `range_key`.

- HStreamDB driver update to support HStreamDB ~> 0.12.0.

- The plugin `schema_registry` will be enabled by default as an optional feature of `rule_engine`.

- Add TLS connections support for HStreamDB action.

- The MongoDB library has been upgraded to support MongoDB version 5.1 and greater.

- Support proxy protocol of HAProxy for dashboard API [9803](https://github.com/emqx/emqx/pull/9803).

- Added Ubuntu 22.04 package release [#9831](https://github.com/emqx/emqx/pull/9831).

- Improve the integration of the `banned` and the `delayed` feature [#9790](https://github.com/emqx/emqx/pull/9790).
  Now when publishing a delayed message will check first if its source client is banned, if true, this publish will be ignored.

- Security enhancement for retained messages [#9790](https://github.com/emqx/emqx/pull/9790).
  The retained messages will not be published if the publisher client is banned.

- Now the corresponding session will be kicked when client is banned by `clientid` [#9904](https://github.com/emqx/emqx/pull/9904).

- Add more debug logs for authentication and ACL [#9943](https://github.com/emqx/emqx/pull/9943).

- Expose the stats `live_connections.count` and `live_connections.max` to Prometheus [#9929](https://github.com/emqx/emqx/pull/9929).

### Bug Fixes

- Fixed `tlsv1.3` is missing from Module(Stomp Gateway, GB/T 32960 Gateway, JT/T808 Gateway, Extension Protocol, TCP Gateway, MQTT Subscriber) `tls_versions` tab.

- Fix the problem of sending offline messages to clients in reverse order when using Redis offline message feature.

- Fix the emqx-modules are disabled if their initialization failed after EMQX is restarted.

- Fix some issues in descriptions of the actions and resources.

- Fix the issue that Oracle resources cannot get connected automatically after release hot upgrade.

- Fix the issue that produce messages to RocketMQ cluster using rule-engine failed.

- Returning a failure when creating an existing listener in a cluster using the API.

- Delete the files directory when `resources/modules/schema_registry` were deleted to avoid files leaking.

- Fixed an error when forward MQTT messages with User-Property using the `republish` action [#9942](https://github.com/emqx/emqx/pull/9942).

- Fix some issues in descriptions of the actions, resources and emqx-modules [#9931](https://github.com/emqx/emqx/pull/9931).

- Fix there's no error logs when query the JWKS server failed [#9931](https://github.com/emqx/emqx/pull/9931).

- The returned client lists of HTTP query `GET /api/v4/clients?_page=2&_limit=20` to different nodes might be inconsistent [#9926](https://github.com/emqx/emqx/pull/9926).

- Fix the problem that new MQTT TLS connections failed to establish after release hot upgrade [#9810](https://github.com/emqx/emqx/pull/9810).
  For more detailed information please see: [emqx/esockd#170](https://github.com/emqx/esockd/pull/170).

- Fix a problem in the log message format of MQTT packets [#9858](https://github.com/emqx/emqx/pull/9858).
  Before this fix, a comma was missing between the flags (DUP) of the fixed header
  and the fields (ClientId) of the variable header:

  ```
  2023-01-29T13:40:36.567692+08:00 [debug] 127.0.0.1:50393 [MQTT] RECV CONNECT(Q0, R0, D0ClientId=test_client, ... Password=undefined)
  ```

- Avoid crash logs in CoAP gateway when receiving liveness checking packets from Load Balancer [#9869](https://github.com/emqx/emqx/pull/9869).

- Fix the exclusive topics aren't removed when the session has already been cleaned [#9868](https://github.com/emqx/emqx/pull/9868).

- Fix the EMQX reports `{case_clause,{error,closed}}` error log message when WebSocket connections interrupted [emqx/cowboy#8](https://github.com/emqx/cowboy/pull/8).

- Fix sometimes the rules cannot be enabled automatically after EMQX is restarted [#9911](https://github.com/emqx/emqx/pull/9911).

- Fix the `{badarg,[{ets,lookup,[gproc,{shared, ...` error logs during shutdown [#9919](https://github.com/emqx/emqx/pull/9919).

- Fix crash when updating a client's `keepalive` via the HTTP API if it connects with `keepalive` disabled [#9933](https://github.com/emqx/emqx/pull/9933).

## 4.4.14

*Release Date: 2023-01-06*

### Enhancements

- Add a password complexity requirement when adding or modifying Dashboard users via the API. Now passwords must contain at least 2 of alphabetic, numeric and special characters, and must be 8 to 64 characters long.

### Bug Fixes

- Fix the problem that adding or importing Dashboard users via the API fails to add complex passwords due to incorrect checksum of the passwords.

- Fix load bootstrap_app_file's apps is not sync when reboot.

## 4.4.13

*Release Date: 2023-01-03*

### Bug Fixes

- Fix an issue where testing the GCP PubSub could leak memory, and an issue where its JWT token would fail to refresh a second time. [#9640](https://github.com/emqx/emqx/pull/9640)

## 4.4.12

*Release Date: 2022-12-29*

This version comes with an exciting new feature: cluster load rebalance.
The newly introduced CLI command emqx_ctl rebalance provides support of the below two common scenarios:

- Newly joined or restarted nodes may stay under-loaded for along time if the clients are mostly long-lived connections
- For maintenance, shutting down a node will cause all connected connections to reconnect around the same time, increasing the chance to overload the cluster. Also the non-clean sessions in this node will be lost.

Now it’s possible to issue the rebalance command to move some of the connections the under-loaded nodes. With the --evacuation option, we can also move all the connected MQTT clients off the node before stopping the service.

### Enhancements

- Added topic validation for `emqx_mod_rewrite`. The dest topics contains wildcards are not allowed to publish.

- TDEngine resource support HTTP response formats of both TDEngine 2.x and 3.x [emqx/tdengine-client-erl#7](https://github.com/emqx/tdengine-client-erl/pull/7).
  The HTTP response of TDEngine 2.x uses the `status` field to represent the success or failure,
  while TDEngine 3.x uses the `code` field instead.

- Support batch sending messages to [TDEngine SubTables](https://docs.tdengine.com/2.6/concept/#subtable).

- The offline message clickhouse action prints an info level log: `Destroyed .. Successfully` when enabling a rule.

- Now the rules can be created even though the corresponding resources are not ready.
  Before this change, one cannot create rules without getting the resources connected. We made it
  possible in this change, but the newly created rule will be in `disabled` state.

- Avoid delete offline message twice.
  EMQX while delete offline message in external database when subscriber send a PUBACK or PUBREC packet.
  But a message with `retain = true` will be stored twice (in retainer and external database) in case retain message and offline message are used in same time.
  The reduplicated PUBACK and PUBREC will trigger deleted action twice. And the action-metrics will also increase caused by Rule-SQL execution succeed.
  In most cases this does not generate any exceptions or errors, and only a few databases will report that the message to be deleted does not exist on the second delete.
  This change will avoid redundant offline message deletion operations.

- Users can define the `externalTrafficPolicy` of service in EMQX Enterprise Helm Chart.

- When dashboard creates a new user, the password format is `^[A-Za-z0-9]+[A-Za-z0-9-_]*$`.

### Bug Fixes

- After a reconnect, the unacknowledged QoS1/QoS2 messages in non-clean session were not retransmitted periodically as before the reconnect.
  The configuration `zone.<zone-name>.retry_interval` specifies the retransmission interval of
  unacknowledged QoS1/QoS2 messages (defaults to 30s).
  Prior to this fix, unacknowledged messages buffered in the session are re-sent only once after session take-over, but not retried at configured interval.

- The expired 'awaiting_rel' queue is not cleared after persistent session MQTT client disconnected.
  Before this change, if the 'awaiting_rel' queue is full when the MQTT client reconnect
  to the broker and publish a QoS2 message, the client will get disconnected by the broker
  with reason code RC_RECEIVE_MAXIMUM_EXCEEDED(0x93), even if the packet IDs in the 'awaiting_rel'
  queue have already expired.

- Authentication for RocketMQ resource not working.
  In this change we moved the configuration fields `access_key`, `secret_key`
  and `security_token` from the `data_to_rocket` action to the `bridge_rocket`
  resource. And we also added a new field `namespace` for RocketMQ services in
  Aliyun cloud.

- Added validation for Kafka action parameters, Segment Bytes should not be greater than Max Bytes.

- Added validation for Pulsar action parameters, Segment Bytes should not be greater than Max Bytes.

- Fix the "ORA-01000: maximum open cursors exceeded" problem when sending data via the emqx oracle resource.

- Fixed EMQX Enterprise Helm Chart deployment error.
  - Fixed the `Discovery error: no such service` error occurred during helm chart deployment, resulting in an abnormal discovery of cluster nodes.
  - Fixed EMQX Enterprise Helm Chart can not set JSON type value for EMQX Enterprise configuration items.

- Fixed an issue where the configuration would not be reloaded on all nodes in a cluster after importing a backup configuration.

- Fixed an issue where the HTTP API would fail to download a backup configuration file when downloading it from a node where it does not reside in.

- Add the `SNI` field for SSL connection configuration of Kafka resource.

- Fixed the issue that the MongoDB resource connection process was slow when authentication was enabled.

- Fixed the issue that after the release hot upgrade, EMQX occasionally alarms resources down, and the alarms could not be automatically cleared.

- Fix connection statistics in the dashboard: mark evacuated clients as disconnected before they can reconnect.

## 4.4.11

*Release Date: 2022-11-26*

This release included 23 enhancements and 21 bug fixes.
Among the enhancements, there are new exciting new features worth highlighting.

- Google PubSub integration as a Rule-Engine data bridge.
- OCSP (Online Certificate Status Protocol) Stapling.
- CRL (Certificate Revocation List) cache.
- Pulsar data bridge supports data buffering.
- OTP upgrade from 24.1.5-3 to 24.3.4.2-1.
- Customizable client aliases to make it easier to when creating customized authentication and authorization.

It is possible to hot-upgrade from the older version e4.4 to this version.
Please note though, in order to start making use of the new features such as OCSP Stapling, and CRL cache,
a node restart (and configuration change) is required.

### Enhancements

- Upgraded Pulsar client to 0.7.0.
  Now it's possible to buffer messages to be
  produced to Pulsar while EMQX has no connection to the Pulsar
  broker.  Such messages will be retained for a configurable amount of
  time.

  Also, credentials such as basic auth and JWT tokens used for Pulsar
  authentication will be censored out when a crash happens, thus
  avoiding secret leakage to logs.

  **Note**: if an older EMQX version is upgraded to a version
  containing this update, *and then* downgraded back to the previous
  old version, there's a risk that some messages that were sent in a
  sync manner might be sent but regarded as a timeout error, which in
  turn causes such clients to be disconnected.

- Added hot-configuration support for OCSP stapling and CRL checking/caching.

- Added a new rule engine bridge and corresponding rule action for GCP PubSub.

- Support to use placeholders like `${var}` in the `Collection` field of Rule-Engine's MongoDB actions

- Add a format check to the `host` field of the InfluxDB resource in Rule-Engine.
  The host field should be an ip/domain without scheme and port.

- OTP upgrade from 24.1.5-3 to 24.3.4.2-1 [#9265](https://github.com/emqx/emqx/pull/9265).
  Change highlights:
  - Erlang/OTP [SSL library vulnerability fix](https://nvd.nist.gov/vuln/detail/CVE-2022-37026)
  - Added support for OCSP (Online Certificate Status Protocol) Stapling
  - Added CRL (Certificate Revocation List) cache auto refresh

- Added support for OCSP stapling and CRL
  caching [#9297](https://github.com/emqx/emqx/pull/9297).

- Added support for specifying custom modules for adding clientid and common name
  aliases [#9297](https://github.com/emqx/emqx/pull/9297).
  Now you can implement a simple callback to enrich clients with aliases, and then use the aliases
  in the authentication and authorization (ACL) rules' place holders (`%cida` for clientid alias
  and `%cna` for username alias).

- Added support for specifying custom modules for custom authentication [#9297](https://github.com/emqx/emqx/pull/9297).
  To support simple authentication rules, it is no longer necessary to implement a full-blown plugin.

- Added a JWT management for Rule-Engine, for creating and refreshing JWT tokens in rule engine actions [#9241](https://github.com/emqx/emqx/pull/9241).
  This feature is so far only used in EMQX Enterprise Google PubSub integration.
  Can be used as webhook integration's JWT authentication against the webhook service endpoint.

- Make sure listener's `tls_versions` config value is one or more of `tlsv1`, `tlsv1.1`, `tlsv1.2`, `tlsv1.3` [#9260](https://github.com/emqx/emqx/pull/9260).

- Remove useless information from the dashboard listener failure log [#9260](https://github.com/emqx/emqx/pull/9260).

- We now trigger the `'message.acked'` hook after the CoAP gateway sends a message to the device and receives the ACK from the device [#9264](https://github.com/emqx/emqx/pull/9264).
  With this change, the CoAP gateway can be combined with the offline message caching function (in the
  emqx enterprise), so that CoAP devices are able to read the missed messages from the database when
  it is online again.

- Support to use placeholders like `${var}` in the HTTP `Headers` of Rule-Engine's Webhook actions [#9239](https://github.com/emqx/emqx/pull/9239).

- Asynchronously refresh the resources and rules during emqx boot-up [#9199](https://github.com/emqx/emqx/pull/9199).
  This is to avoid slowing down the boot if some resources spend long time establishing the connection.

- Add a warning log if the ACL check failed for subscription [#9124](https://github.com/emqx/emqx/pull/9124).
  This is to make the ACL deny logging for subscription behave the same as for publish.

- JWT ACL claim supports `all` action to imply the rules applie to both `pub` and `sub` [#9044](https://github.com/emqx/emqx/pull/9044).

- Added a log censor to avoid logging sensitive data [#9189](https://github.com/emqx/emqx/pull/9189).
  If the data to be logged is a map or key-value list which contains sensitive key words such as `password`, the value is obfuscated as `******`.

- Enhanced log security in ACL modules, sensitive data will be obscured [#9242](https://github.com/emqx/emqx/pull/9242).

- Add `management.bootstrap_apps_file` configuration to bulk import default app/secret when EMQX initializes the database [#9273](https://github.com/emqx/emqx/pull/9273).

- Added two new configs for deterministic order of authentication and ACL checks [#9283](https://github.com/emqx/emqx/pull/9283).
  The two new global config names are `auth_order` and `acl_order`.
  When multiple ACL or auth plugins (or modules) are enabled, without this config, the order (in which each backend is queried)
  is determined by the start/restart order of the plugin (or module).
  Meaning, if a plugin (or module) is restarted after initial boot, it may get ordered to the end of the list.
  With this config, you may set the order with a comma-speapated ACL or auth plugin names (or aliases).
  For example: `acl_order = jwt,http`, this will make sure `jwt` is always checked before `http`,
  meaning if JWT is not found (or no `acl` cliam) for a client, then the ACL check will fallback to use the HTTP backend.

- Added configurations to enable more `client.disconnected` events (and counter bumps) [#9267](https://github.com/emqx/emqx/pull/9267).
  Prior to this change, the `client.disconnected` event (and counter bump) is triggered when a client
  performs a 'normal' disconnect, or is 'kicked' by system admin, but NOT triggered when a
  stale connection had to be 'discarded' (for clean session) or 'takeovered' (for non-clean session) by new connection.
  Now it is possible to set configs `broker.client_disconnect_discarded` and `broker.client_disconnect_takeovered` to `on` to enable the event in these scenarios.

- For Rule-Engine resource creation failure, delay before the first retry [#9313](https://github.com/emqx/emqx/pull/9313).
  Prior to this change, the retry delay was added *after* the retry failure.

### Bug Fixes

- Fix the default authentication mechanism of Kafka resource changed to `NONE` from `PLAIN`
  when upgrading emqx from e4.4.5 and older versions.

- Fix an upgrade issue for JWT authentication plugin.
  When upgrading from e4.4.3 or earlier, an EMQX internal resource which holds the keys will have to be restarted,
  during the restart, clients may fail to be authenticated.

- Fixed the option to choose the `reset_by_subscriber` offset reset
  policy in Kafka Consumer.

- Added the missing `tlsv1.3` option to `tls_versions` in hot-config.

- Made Rule-Engine able to connect SQL server when its listening port is not the default (`1433`).

- Make sure Schema-Registry API supports Percent-encoding `name` in HTTP request URI.
  Note that the `name` in `POST /api/v4/schemas` request body should not be percent-encoded as it's a JSON field value.

- Fix an upgrade issue for JWT authentication plugin.
  When upgrading from e4.3.9 or earlier, an EMQX internal resource which holds the keys will have to be restarted,
  during the restart, clients may fail to be authenticated.

- Fix get trace list crash when trace not initialize. [#9156](https://github.com/emqx/emqx/pull/9156)

- Fix create trace sometime failed by end_at time has already passed. [#9156](https://github.com/emqx/emqx/pull/9156)

- Fix that after uploading a backup file with an non-ASCII filename, HTTP API `GET /data/export` fails with status code 500 [#9224](https://github.com/emqx/emqx/pull/9224).

- Improve the display of rule's 'Maximum Speed' counter to only reserve 2 decimal places [#9185](https://github.com/emqx/emqx/pull/9185).
  This is to avoid displaying floats like `0.30000000000000004` on the dashboard.

- Fix the issue that emqx prints too many error logs when connecting to mongodb but auth failed [#9184](https://github.com/emqx/emqx/pull/9184).

- Fix that after receiving publish in `idle mode` the emqx-sn gateway may panic [#9024](https://github.com/emqx/emqx/pull/9024).

- "Pause due to rate limit" log level demoted from warning to notice [#9134](https://github.com/emqx/emqx/pull/9134).

- Restore old `emqx_auth_jwt` module API, so the hook callback functions registered in older version will not be invalidated after hot-upgrade [#9144](https://github.com/emqx/emqx/pull/9144).

- Fixed the response status code for the `/status` endpoint [#9210](https://github.com/emqx/emqx/pull/9210).
  Before the fix, it always returned `200` even if the EMQX application was not running.  Now it returns `503` in that case.

- Fix message delivery related event encoding [#9226](https://github.com/emqx/emqx/pull/9226)
  For Rule-Engine's input events like `$events/message_delivered`, and `$events/message_dropped`,
  if the message was delivered to a shared-subscription, the encoding (to JSON) of the event will fail.
  Affected versions: `v4.3.21`, `v4.4.10`, `e4.3.16` and `e4.4.10`.

- Make sure Rule-Engine API supports Percent-encoding `rule_id` and `resource_id` in HTTP request path [#9190](https://github.com/emqx/emqx/pull/9190).
  Note that the `id` in `POST /api/v4/rules` should be literals (not encoded) when creating a `rule` or `resource`.
  See docs [Create Rule](https://docs.emqx.com/en/enterprise/v4.4/advanced/http-api.html#post-api-v4-rules) [Create Resource](https://docs.emqx.com/en/enterprise/v4.4/advanced/http-api.html#post-api-v4-resources).

- Calling 'DELETE /alarms/deactivated' now deletes deactived alarms on all nodes, including remote nodes, not just the local node [#9280](https://github.com/emqx/emqx/pull/9280).

- When republishing messages or bridge messages to other brokers, check the validity of the topic and make sure it does not have topic wildcards [#9291](https://github.com/emqx/emqx/pull/9291).

- Disable authorization for `api/v4/emqx_prometheus` endpoint on management api listener (default 8081) [#9294](https://github.com/emqx/emqx/pull/9294).

## 4.4.10

*Release Date: 2022-10-14*

### Enhancements

- Added more Kafka action parameter checks
  - TCP send buffer size and max batch size parameters are not allowed to be left blank from the configration UI.
  - The combination of "Produce Strategy" set to 'key_dispatch' and the "Key" set to "none" is now not allowed,
    the dashboard will get an error with text like: "with strategy set to 'key_dispatch', key is not allowed to be 'none'"

- TLS listener memory usage optimization [#9005](https://github.com/emqx/emqx/pull/9005).
  New config `listener.ssl.$NAME.hibernate_after` to hibernate TLS connection process after idling.
  Hibernation can reduce RAM usage significantly, but may cost more CPU.
  This configuration is by default disabled.
  Our preliminary test shows a 50% of RAM usage decline when configured to '5s'.

- TLS listener default buffer size to 4KB [#9007](https://github.com/emqx/emqx/pull/9007).
  Eliminate uncertainty that the buffer size is set by OS default.

- Disable authorization for `api/v4/emqx_prometheus` endpoint [#8955](https://github.com/emqx/emqx/pull/8955).

- Added a test to prevent a last will testament message to be
  published when a client is denied connection [#8894](https://github.com/emqx/emqx/pull/8894).

- More rigorous checking of flapping to improve stability of the system [#9045](https://github.com/emqx/emqx/pull/9045).
  Previsouly only normal disconnects are counted, now the connection rejections (e.g. authentication failure) is also included.
  Find more about flapping detection in [EMQX document](https://www.emqx.io/docs/en/v4.3/configuration/configuration.html#flapping-detect-policy)

- QoS1 and QoS2 messages in session's buffer are re-dispatched to other members in the group
  when the session terminates [#9094](https://github.com/emqx/emqx/pull/9094).
  to prevent sessions from buffering messages, however this acknowledgement costs extra resources.

- Fix delayed publish timing inaccuracy caused by OS time change [#8908](https://github.com/emqx/emqx/pull/8908).

### Bug Fixes

- Fix `load_modules` reset after new node joins the cluster.
  Prior to this fix, if `load_modules` for a cluster has been changed, adding a new node to the cluster with default modules
  would cause the other nodes to reset to default too.
  In this fix, the node which is going to join the cluster will copy the `loaded_modules` from the oldest node in the cluster.

- Fix getting subscriptions from backends successfully with QoS values out of range [0, 2].
  Before this change, when we add subscriptions for clients from backends like Redis or MySQL, we won't validate the QoS.
  For example if the QoS is an integer -1, the topic was still subscribed successfully with QoS -1,
  if we send a message to this topic, then an error will occur and the MQTT connection will crash.
  After this change QoS will be clamped into range [0, 2].

- Fix Rule-Engine increased 'success' counter when get subscriptions from Redis failed (due to query Redis timeout).

- Fix Rule-Engine increased 'success' counter when saving offline messages with QoS = 0.
  We don't allow saving offline messages to backends with QoS = 0, so we need to increase the 'failed' counter instead of the 'success' counter in this case.

- Fix the `verify` field is missing from the SSL settings of redis-cluster and redis-sentinel resources.

- Fixed Redis resource liveness problem issue. Prior to this fix, the resource is considered alive when connection can be established.
  The fix is to perform a PING query to make sure the service is alive.

- Fix the redis-cluster resource prints too many error logs when redis servers are not avaliable.

- Fixed an internal Redis resource ID clashing. This clashing may cause resources in use getting deleted when deleting another resource.

- Mask secret/password in the resource/module creation UI.

- Fix HTTP client library to handle SSL socket passive signal [#9145](https://github.com/emqx/emqx/pull/9145).

- Hide redis password in error logs [#9071](https://github.com/emqx/emqx/pull/9071).
  More changes in redis client included in this release:
  - Improve redis connection error logging [eredis#19](https://github.com/emqx/eredis/pull/19).
    Also added support for eredis to accept an anonymous function as password instead of
    passing around plaintext args which may get dumpped to crash logs (hard to predict where).
    This change also added `format_status` callback for `gen_server` states which hold plaintext
    password so the process termination log and `sys:get_status` will print '******' instead of
    the password to console.
  - Avoid pool name clashing [eredis_cluster#22](https://github.com/emqx/eredis_cluster/pull/22).
    Same `format_status` callback is added here too for `gen_server`s which hold password in
    their state.

- Fix shared subscription message re-dispatches [#9094](https://github.com/emqx/emqx/pull/9094).
  - When discarding QoS 2 inflight messages, there were excessive logs
  - For wildcard deliveries, the re-dispatch used the wrong topic (the publishing topic,
    but not the subscribing topic), caused messages to be lost when dispatching.

- Fix shared subscription group member unsubscribe issue when 'sticky' strategy is used.
  Prior to this fix, if a previously picked member unsubscribes from the group (without reconnect)
  the message is still dispatched to it.
  This issue only occurs when unsubscribe with the session kept.
  Fixed in [#9119](https://github.com/emqx/emqx/pull/9119)

- Fix shared subscription 'sticky' strategy when there is no local subscriptions at all.
  Prior to this change, it may take a few rounds to randomly pick group members until a local subscriber
  is hit (and then start sticking to it).
  After this fix, it will start sticking to whichever randomly picked member even when it is a
  subscriber from another node in the cluster.
  Fixed in [#9122](https://github.com/emqx/emqx/pull/9122)

- Fix rule engine fallback actions metrics reset [#9125](https://github.com/emqx/emqx/pull/9125).

## 4.4.9

*Release Date: 2022-09-17*

### Enhancements

- The `exp`, `nbf` and `iat` claims in JWT authentication support non-integer timestamps

### Bug Fixes

- Fix rule engine update behaviour which may initialize actions for disabled rules
- Fix inaccurate delayed publish due to OS time changes
- Fix the issue that the IP address bound to the Dashboard listener did not take effect
- Fix the issue that shared subscriptions might get stuck in an infinite loop when `shared_dispatch_ack_enabled` is set to true
- Fix the issue that the rule engine SQL crashes when subject matching null values

## 4.4.8

*Release Date: 2022-08-29*

### Enhancements

- Add `GET /trace/:name/detail` API to view log trace file information
- Improve the log when LwM2M packet parsing fails
- Improve the rule engine error log, the log will contain the rule ID when the action execution fails
- Improve log when `loaded_modules` and `loaded_plugins` files do not exist
- Add a guide for changing the default password on Dashboard
- Improved import performance for Protobuf Schema files

### Bug Fixes

- Fix `client.disconnected` event not trigger in some cases
- Fix the issue that the JWK authentication module could not be started later when the JWKS service was not ready in time
- Fix the issue that setting the listener port via an environment variable would prevent either listener from being stopped
- Fix the issue that the built-in database authentication did not distinguish the pagination statistics of the authentication data of the client ID and username
- Fix the issue that the module status would be reset after EMQX restarts after hot upgrade
- Fix Redis driver process leak problem
- Fix rule engine MQTT bridge to AWS IOT connection timeout issue
- Fix `GET /listener` request crashing when listener is not ready
- Fix the issue that the comparison between any variable and null value in the rule engine SQL always returns false after e4.4.1
- Fix the issue that when the execution priority of ExHook is higher than that of the rule engine, the topic filtered by the ExHook Message Hook will not trigger the rule engine
- Fix the issue that the write request of TDEngine may fail because the peer end closes the network connection
- Fix the issue that the configuration of the MQTT-SN module other than the listener would not take effect
- Fix the issue that the ExHook management process was forcibly killed due to the supervisor shutdown timeout
- Fix the issue that the Client ID parameter in ExProto `client.connect` hook is not defined
- Fix ExProto not triggering disconnect event when client is kicked

## 4.4.7

*Release Date: 2022-08-11*

### Important Changes

- As of version 4.4.7, we will no longer provide packages for macOS 10

### Enhancements

- Allows the connection process to be configured to be garbage collected after the TLS handshake is complete to reduce memory footprint, which can reduce memory consumption by about 35% per SSL connection, but increases CPU consumption accordingly
- Allows configuring the log level of the TLS handshake log to view the detailed handshake process

### Bug Fixes

- Fix the issue that EMQX could not be started when deployed through Helm Chart after unmounting the `loaded_modules` file in ConfigMap

## 4.4.6

*Release Date: 2022-07-29*

### Enhancement

- Rules engine supports RocketMQ with ACL enabled
- Supports searching and paging of rules in rule engine
- Kafka in Rules Engine now supports SASL/SCRAM authentication and SASL/GSSAPI authentication. Note that the `cyrus-sasl-gssapi` dependency needs to be installed before using SASL/GSSAPI authentication
- Provides CLI `./bin/emqx check_conf` to actively check if the configuration is correct
- Optimize the write performance of TDEngine in the rule engine
- Support for clearing historical alarms on Dashboard
- Optimizing Shared Subscription Performance
- Add `db_name` field to the action of rule engine writing data to TDEngine to improve support for super table

### Bug Fixes

- Fix the issue that the action count is wrong when the rule engine writes to TDEngine
- Fix the issue that the process pool size setting does not take effect when the rule engine writes to HStreamDB
- Fix the issue that an error was reported when querying the subscription list after the GB/T 32960 plugin was enabled
- Fix the issue that incompatible configuration items when restoring a 4.2 backup to 4.4 with hot configuration enabled
- Fix the issue that once the old version of EMQX is uninstalled after hot upgrade, EMQX will not be able to start again
- Fix the issue that the keep-alive check for UDP clients in the Multilingual Protocol Extension was incorrect, causing clients not to expire
- Fix the issue that the client information in the Multilingual Protocol Extension was not updated in time
- Fix the issue that the license update does not take effect when running after hot upgrade to e4.4.4 and later versions
- Fix the issue that when the client specified Clean Session as false to reconnect, the shared subscription message in the flight window would be re-dispatched to the old session process
- Fix the issue that the new node did not use the cluster license after joining the cluster
- Fix the issue that the `emqx_lua_hook` plugin cannot cancel the message publishing

## 4.4.5

*Release Date: 2022-06-30*

### Enhancement

- Rule engine supports persisting data to HStreamDB
- QoS and Retain flag in rule engine's message republish actions can now use placeholders
- Supports exclusive subscriptions, that is, only one subscriber is allowed for a topic
- Support one-click update of cluster license through CLI
- Dashboard and management API's HTTPS listeners can now use password-protected private key files, providing `key_password` configuration item
- Support for placeholders `%u` and `%c` in topic rewrite rules
- Support setting MQTT 5.0 properties in the API request for message publishing, such as message expiry interval, response topic, etc.
- Optimize the UI when creating rule engine resources, such as folding some uncommon options, etc.
- Opened 4 TCP-related configuration items: KeepAlive, TCP_NODELAY, SO_RCVBUF and SO_SNDBUF for the underlying gRPC connection of ExHook

### Bug Fixes

- Fix the issue of inaccurate memory calculation in Linux OS, and calculate the memory usage of the current OS instead of the memory usage of EMQX
- Fix the issue that the old disconnect event of ExHook would be triggered later than the new connect event when the client reconnects
- Improve the JWT authentication module's judgment logic for startup status in a cluster environment
- Extend the timeout of DynamoDB resource status query of rule engine to avoid the problem that some overseas resources may not be available
- Fix the issue that the timestamp is not updated when the PostgreSQL data storage plugin persists messages and updates message consumption
- Fix the issue that the rules engine's Tablestore, Lindorm and InfluxDB resources did not check connection status when creating
- Fix rule engine not checking connection status when creating Tablestore, Lindorm and InfluxDB resources
- Fix rule engine not updating metrics correctly when writing to TDEngine resource fails
- Fix the issue that the Cassandra message store plugin persisted retained messages to multiple tables, causing duplicate messages
- Fix the issue that Kafka resources exported from versions prior to 4.3.0 (only when the Produce policy is set to `first_key_dispatch`) could not be imported into 4.3.0 and later
- Fix the issue that the execution order of topic rewriting and delayed publish is not fixed, now it is fixed to execute topic rewriting first
- Improve the null value handling when rule engine persists data to InfluxDB and Tablestore, now null values will not be written
- Fix the issue that rule engine could not encode MQTT 5.0 user properties
- Fix the issue that the count of `connack.auth_error` is inaccurate when the client uses a protocol version below MQTT v5.0 to access
- Fix the issue that the UDP listeners of LwM2M and CoAP gateways could not bind to the specified network interface
- Fix Dashboard not starting after removing the default Dashboard user in the configuration file
- Fix `client.subscribe` hook not being able to reject subscriptions
- If the placeholder in the ACL rule is not replaced, the client's publish or subscribe operation will be rejected
- Fix the issue that TLS was enabled but no TLS connection was actually established with Pulsar

## 4.4.4

*Release Date: 2022-06-01*

### Enhancement

- Add more time transformation functions to the SQL of rule engine
- Add the `float2str/2` function to the SQL of rule engine to support specifying the output precision of floating point numbers
- Rule engine supports message persistence to Alibaba TableStore
- Rule engine supports connecting to Pulsar using Basic and JWT authentication
- Add `service_name` option to Oracle resource of rule engine to support Oracle Database RAC
- Support for using JWT for authorization, now MQTT clients can authorize using specific claims that include a pub-sub whitelist
- Improved authentication related metrics to make it easier to understand, now `client.authenticate = client.auth.success + client.auth.failure`
- Support binding the listener of the REST API to a specified network interface
- Upload license will be automatically synchronized to the entire cluster, no need for each node to upload separately, provide HTTP API
- Support multi-condition query and fuzzy query for user data in authentication and authorization using built-in database as data source
- Supports querying clients using the length of the message queue and the number of dropped messages as conditions
- Support to configure the log time format to be compatible with the time format in older versions
- When `use_username_as_clientid` is configured to `true` and the client connects without specifying a `username`, the connection is now rejected with a reason code `0x85`
- Full randomisation of app secrets (previously partially randomised)
- When using CLI for backup and recovery, it is no longer required that the backup file must be located in the `backup` folder of the EMQX data directory
- Hot upgrades between incompatible versions will now be rejected
- Allow white spaces in EMQX's installation path
- Boot script fail fast on invalid node name (improve error message readability)

### Bug Fixes

- Fix the issue that the client could not get the message after going online when using the PostgreSQL offline message plugin
- Fix the issue that the rules engine could not successfully establish a TLS connection with Pulsar in some cases
- Fix the issue that rule engine's SQL function `hexstr_to_bin/1` could not handle half-byte
- Fix the issue that the alarm was not cleared when the rule engine resource was deleted
- Fix Dashboard HTTPS listener's `verify` option not taking effect
- Fix the issue that messages were lost when the peer session was terminated during the delivery of QoS 1 messages through shared subscriptions
- Fix the issue that when the log tracer encounters large packets, the heap size grows too fast and triggers the policy of forcibly closeing the connection process
- Fix the issue that the relevant hooks were not properly uninstalled when the module was disabled, resulting in abnormal functions
- Fix the issue that the MQTT-SN client would be disconnected when retransmitting QoS 2 messages
- Fix the issue that modules that were turned off in the backup file would be automatically enabled after restoring the backup
- Fix the issue that the subscriber's connection was disconnected due to the wrong user properties type in the message publishing API `api/v4/mqtt/publish`
- Fix DynamoDB driver not adapting to OTP 24, causing it to be unavailable
- Fix the issue that some authentication algorithms were unavailable due to the PostgreSQL driver not adapting to OTP 24
- Fix the issue that the returned results did not match the query conditions when querying subscriptions with multiple conditions
- Fix rule engine resource connection test not working
- Fix multiple Dashboard display issues

## 4.4.3

*Release Date: 2022-04-18*

### Enhancement

- Schema registry now supports decoding arbitrary binary payloads to JSON data using gRPC services
- Support for connecting to Pulsar using TLS
- Add `mongo_date` function for SQL in rule engine, which supports saving timestamps as MongoDB Date objects
- Rule engine supports resetting metrics of the specified rule
- Add connection confirmation and authorization completion events to the rule engine
- Rule engine supports copying rule for fast reuse
- SQL in rule engine supports zip, gzip and other compression and decompression functions
- Improve the error message when rule engine fails to parse payload
- Improve the connection test for some resources in rule engine
- Support setting execution priority for ExHook
- ExHook callback interface adds a Protobuf field `RequestMeta meta` to return the EMQX cluster name
- Support `local` policy for shared subscriptions, which will preferentially send messages to shared subscribers under the node where messages flow in. In some scenarios, the efficiency of shared message scheduling will be improved, especially when the MQTT bridge is configured as a shared subscription
- `RSA-PSK-AES256-GCM-SHA384`, `RSA-PSK-AES256-CBC-SHA384`, `RSA-PSK-AES128-GCM-SHA256` and `RSA-PSK-AES128-CBC- SHA256` four new TLS PSK cipher suites are supported, removing two insecure cipher suites `PSK-3DES-EDE-CBC-SHA` and `PSK-RC4-SHA` from the default configuration
- Diagnostic logging for `wait_for_table` of mnesia
  - Prints check points of mnesia internal stats
  - Prints check points of per table loading stats, help to locate the problem of long table loading time.
- Subscribing to an empty topic is prohibited in strict mode
- Generate default files when `loaded_modules` and `loaded_plugins` files do not exist

### Bug Fixes

- Fix the issue that the TLS configuration item `server_name_indication` is set to disable and does not take effect
- Fix potential process leak issue in MongoDB driver
- Fix the issue that the password of the default Dashboard user modified via the CLI command would be reset after the node leaves the cluster
- Silence grep and sed warnings in `docker-entrypoint.sh`
- Fix the backup file cannot be deleted and downloaded when the API path contains ISO8859-1 escape characters
- Fix the issue that the Redis driver would crash when DNS resolution failed, etc
- Fix the issue that the MQTT Bridge plugin cannot be started when only the subscription topic is configured but QoS is not configured
- When creating a rule, if a rule with the same ID already exists, the rules engine will now report an error instead of replacing the existing rule
- Fix the issue that the HTTP driver process pool may not be deleted
- Fix the issue that the module parameters could not be updated again after failing to update
- Fix the incorrect type of some fields in the GB/T 32960 access gateway module in Dashboard
- Fix the issue that the configuration of Bridge resources such as Kafka and Pulsar could not be updated
- Fix the issue that JT/T 808 client authentication fails when anonymous authentication is enabled

## 4.4.2

*Release Date: 2022-04-01*

### Important changes

- For Docker images, the configuration directory `/opt/emqx/etc` has been removed from the VOLUME list, making it easier for users to rebuild images with changed configurations.
- CentOS 7 Erlang runtime rebuilt on OpenSSL-1.1.1n (previously 1.0), prior to v4.3.13, EMQX will fail to handshake and trigger `malformed_handshake_data` exception when clients use certain cipher suites.
- CentOS 8 Erlang runtime system rebuilt on RockyLinux 8. `centos8` will remain in the package name for backward compatibility.

### Enhancement

- Add Pulsar proxy support for rule engine bridging data to Pulsar.
- Add OOM protection for Kafka producers.
- Add command line interface `emqx_ctl pem_cache clean` to allow forcibly clear x509 certificate cache to reload immediately after certificate file update.
- Refactored ExProto so that anonymous clients can also be displayed on Dashboard.
- Topic configuration items in bridges can now use `${node}` placeholders.
- Add validation of UTF-8 strings in MQTT packets in strict mode. When set to `true`, invalid UTF-8 strings will cause the client to disconnect.
- MQTT-SN gateway supports initiative to synchronize registered topics after session resumed.
- Improve the writing precision of rule engine floating point data from 10 decimal places to 17 decimal places.
- EMQX will prompt how to modify the initial password of Dashboard at startup.

### Bug Fixes

- Fix `MQTT Subscriber` module not being able to use two-way SSL connection.
- Fix the issue that `PSKFile` module failed to start.
- Fix the issue that `Kafka Consumer Group` module could not process binary data.
- Fix the issue that `Log Trace` could not be stopped.
- Fix the issue that the alternate action could not be triggered when the action of the rule engine persisting data to Oracle and Lindorm (only synchronous operation) failed to execute.
- Fix an issue where rule engine data persistence to Oracle failed but the success count still increased.
- Fix the issue that some zone configurations could not be cleared.
- Fix an issue where changes to some monitoring and alarm configurations were invalid after restarting.
- Fix the issue that `Schema Registry` is not available in the cluster environment.
- Fix the issue that the LwM2M client list query API returned incorrect data in a cluster environment, which resulted in the inability to access the LwM2M gateway module management page.
- Fix the issue that the JT/T 808 location report frame was parsed incorrectly.
- Fix the issue that the el8 installation package cannot be started on Amazon Linux 2022, the error content is `errno=13 Permission denied`.
- Fix an issue where the client could not reconnect if the connection process was blocked in some cases. Now waiting for more than 15 seconds without a response will force the old connection process to be closed.
- Fix the issue of query resource request timeout when rule engine resource is unavailable.
- Fix the issue of `{error, eexist}` error when re-run after hot upgrade failed.
- Fix an issue where publishing to a non-existing topic alias would crash the connection.
- Fix 500 error when querying lwm2m client list on another node via HTTP API.
- Fix HTTP API for subscribing topics crashes when invalid QoS are passed in.
- Fix the issue that the connection count was not updated because the related resources were not released when the connection process accessed through the ExProto exited abnormally.
- Fix an issue where the value of `server_keepalive` configuration item would be incorrectly applied to MQTT v3.1.1 clients.
- Fix Stomp client not firing `$event/client_connection` event messages.
- Fix the issue that the system memory alarm was incorrectly activated when EMQX was started.
- Fixed an issue where messages that failed to be delivered due to unregistered topics were not retransmitted when topics were successfully registered with the MQTT-SN client.
- Fix EMQX startup output error log when duplicate plugins are configured in `loaded_plugins` file.
- Fix MongoDB related features outputting excessive error logs when configured incorrectly.
- Add format check for Dashboard User and AppID, special characters such as `/` are not allowed.
- Corrected the reason code in the DISCONNECT packet returned when kicking the client to `0x98`.
- Auto subscriptions will ignore empty topics.

## 4.4.1

*Release Date: 2022-02-18*

NOTE: 4.4.1 is in sync with: 4.3.7.
The compare base of this change set is 4.4.0.

### Important changes

- A cluster-wide total connections calculation bug was fixed in in Enterprise edition 4.4.1. Previously only the individual node's local number of connections were checked against the max number of connections allowed by the license. After this fix, the total number of connections is aggregated cluster-wide every 5 seconds. An extra 10% overrun is allowed to compensate the delays in aggregation.
- The slow subscription feature is improved. It supports counting the time spent in the process of message transmission, and recording and displaying time-consuming clients and topics.
**Users planning to upgrade should be aware of the possibility that this change may cause clients to reach the license limit and not be able to connect.**
- Rules engine supports Lindorm database
- Support client-level message drop metrics
- Optimize online Trace log display on Dashboard, support syntax highlighting

### Minor changes

- Support alarm about the usage rate of license connections. By default, the number of connections reaches 80% of the allowed number of licenses, and the alarm is raised. When it is less than 75%, the alarm is cleared. User can also customize in `emqx.conf`: `license.connection_high_watermark_alarm` , `license.connection_low_watermark_alarm`
- Support alarm about license expiration, when the validity period is less than 30 days, the alarm will be raised
- Rule engine supports the configuration of rules and actions for the event of abnormal loss of client messages to enhance the user's custom processing capabilities in this scenario
- Improve the relevant metrics during the execution of the rule engine SQL matching
- Fuzzy search on client supports special characters such as `*`, `(`, `)`
- Improve ACL-related metrics to solve the issue that the count does not increase due to hitting the ACL cache
- Added `connected_at` field to webhook event notifications
- Log client state before terminating client due to holding the lock too long

### Bug Fixes

- Fix the issue that data import and export were not available in some cases
- The module update mechanism is improved to solve the issue that the module is unavailable after the update fails
- Fix the issue that the rule engine did not perform type checking when executing the size comparison statement
- Fix the issue that the related counts are cleared after updating the rule engine action
- Fixed the issue that the metrics interface does not return authentication metrics such as `client.acl.deny` by default
- Fixed the issue that the subscription query interface did not return paginated data
- Fix the issue of parsing failure when STOMP handles TCP sticky packets
- Fix the issue where the session creation time option was not available when filtering clients
- Fix the issue where memory alarms might not be triggered after restarting
- Fix the crash of import data when user data exists in `emqx_auth_mnesia` plugin

## 4.4.0

*Release Date: 2021-12-21*

EMQX Enterprise 4.4.0 mainly includes the following changes:

### Important changes

- Starting from 4.4, EMQX releases are named with Erlang/OTP release in the package name. e.g. `emqx-ee-4.4.0-otp24.1.5-3-centos7-arm64.rpm`

- **For Debian/Ubuntu users**, Debian/Ubuntu package (deb) installed EMQX now now run on systemd. This is to use systemd's supervision functionality to ensure that EMQX service restarts after a crash. The package installation service upgrade from init.d to systemd has been verified, but it is still recommended that you verify and confirm again before deploying to the production environment, at least to ensure that systemd is available in your system

- Rule engine InfluxDB integration adds support for InfluxDB v2 API, rule engine supports InfluxDB 2.0 and InfluxDB Cloud now

- Rule engine adds support for SAP Event Mesh

- Rule engine adds support for MatrixDB

- MongoDB integration supports DNS SRV and TXT Records resolution, which can seamlessly connect with MongoDB Altas

- Supports trace online, users can complete the tracking operation of the client and topic on the Dashboard, and view or download the trace log

- Supports slow subscription statistics, which can be used to find abnormal situations such as message blockage in the production environment in time

- Support dynamic modification of MQTT Keep Alive to adapt to different energy consumption strategies

- Support 4.3 to 4.4 rolling upgrade of clustered nodes. See upgrade document for more dtails.

- TLS for cluster backplane (RPC) connections.

### Minor changes

- Dashboard supports viewing the number of active client connections

- Dashboard supports relative paths and custom access paths

- Dashboard remove tab navigation

- Support configuring whether to write integer data to InfluxDB as floating point type

- Supports configuring whether to forward retained messages with empty payload to suit users who are still using MQTT v3.1. The relevant configurable item is `retainer.stop_publish_clear_msg`

- Multi-language hook extension (ExHook) supports dynamic cancellation of subsequent forwarding of client messages

- Rule engine SQL supports the use of single quotes in FROM clause, for example: `SELECT * FROM't/#'`

- Optimize the use and interaction of the built-in access control file module

- Change the default value of the `max_topic_levels` configurable item to 128. Previously, it had no limit (configured to 0), which may be a potential DoS threat

- Improve the error log content when the Proxy Protocol message is received but the `proxy_protocol` configuration is not turned on

- Add additional message attributes to the message reported by the gateway. Messages from gateways such as CoAP, LwM2M, Stomp, ExProto, etc., when converted to EMQX messages, add fields such as protocol name, protocol version, user name, client IP, etc., which can be used for multi-language hook extension (ExHook)

- HTTP client performance improvement

- Add openssl-1.1 to RPM dependency

### Bug Fixes

- Fix the issue that the client process becomes unresponsive due to the blockage of RPC calls between nodes

- Fix the issue that the lock management process `ekka_locker` crashes after killing the suspended lock owner

- Fix the issue of garbled data when writing data to RocketMQ asynchronously

- Fix the issue of inaccurate statistics of RocketMQ

- Fix the display error of the Dashboard monitoring page when the number of cluster nodes exceeds seven

- Fix the issue that the rule engine may have a higher failure rate when saving data to MySQL

- Fix the issue that the Clickhouse-based offline messaging feature of the rule engine is unavailable

- Fix the issue that the Max Returned Count option in the MongoDB-based offline message feature of the rule engine cannot be used

- Fix the issue that the Path parameter of WebHook action in rule engine cannot use the rule engine variable

- Fix MongoDB authentication module cannot use Replica Set mode and other issues

- Fix the issue of out-of-sequence message forwarding between clusters. The relevant configurable item is `rpc.tcp_client_num`

- Fix the issue of incorrect calculation of memory usage

- Fix MQTT bridge malfunction when remote host is unreachable (hangs the connection)

- Fix the issue that HTTP headers may be duplicated

## 4.3.19

*Release Date: 2023-03-03*

### Enhancements

- Add TCP keepalive configuration for Kafka client.

- Improve error messages in the dashboard when adding users to the internal auth database.

- The plugin `schema_registry` will be enabled by default as an optional feature of `rule_engine`.

### Bug fixes

- Fix the problem that new MQTT TLS connections failed to establish after release hot upgrade.
  For more detailed information please see: [emqx/esockd#170](https://github.com/emqx/esockd/pull/170).

- fix the issue that produce messages to RocketMQ cluster using rule-engine failed.

- fix some issues in descriptions of the actions, resources amd emqx-modules.

- fix there's no error logs when query the JWKS server failed.

- Fixed an error when forward MQTT messages with User-Property using the `republish` action.

- Fix the problem of sending offline messages to clients in reverse order when using Redis offline message feature.

- Fix the problem that the same request sent to different EMQX nodes returns inconsistent results when sending the HTTP API to get the client list in paging mode.
  Before this change, different lists of clients will be returned if one sends
  'GET <http://localhost:8081/api/v4/clients?_page=1&_limit=1000>' to different
  EMQX nodes in the cluster.

- When uploading a license, now EMQX will always reload the license, to avoid the case where a user replaces the current license file with new contents.

- Only create EMQX modules locally when the emqx_modules application is started.
  Before this change, we RPC to all the nodes to create/recreate modules when emqx_modules application
  get started, so finally we created modules N^2 times on all the nodes (N times on each node).

- Password format for new dashboard users is no longer limited to ^[A-Za-z0-9]+[A-Za-z0-9-_]*$.

- Returning a failure when creating an existing listener in a cluster using the API.

- Delete the files directory when `resources/modules/schema_registry` were deleted to avoid files leaking.

## 4.3.18

*Release Date: 2022-12-29*

### Enhancements

- Fix the "ORA-01000: maximum open cursors exceeded" problem when sending data via the emqx oracle resource [#1560](https://github.com/emqx/emqx-enterprise/pull/1560).

- Add more PSK ciphers support [#1619](https://github.com/emqx/emqx-enterprise/pull/1619).

- Upgrade Erlang/OTP from 23.3.4.9-3 to 23.3.4.18-1 [#1660](https://github.com/emqx/emqx-enterprise/pull/1660).

### Bug fixes

- Fixed an issue where the configuration would not be reloaded on all nodes in a cluster after importing a backup configuration. [#1486](https://github.com/emqx/emqx-enterprise/pull/1486)

- Fixed an issue where the HTTP API would fail to download a backup configuration file when downloading it from a node where it does not reside in. [#1486](https://github.com/emqx/emqx-enterprise/pull/1486)

- Add validations for the config fields of Kafka resource [#1511](https://github.com/emqx/emqx-enterprise/pull/1511).
  Before this change, when creating Kafka resources, some of the config fields had no validity check, such
  as duration and byte size. Even if arbitrary strings were passed to these fields, the resource
  could be created successfully, then later leads to runtime error (until resource is updated).

- Avoid delete offline message twice [#1522](https://github.com/emqx/emqx-enterprise/pull/1522).
  EMQX while delete offline message in external database when subscriber send a PUBACK or PUBREC packet.
  But a message with `retain = true` will be stored twice (in retainer and external database) in case retain message and offline message are used in same time.
  The reduplicated PUBACK and PUBREC will trigger deleted action twice. And the action-metrics will also increase caused by Rule-SQL execution suceeeed.
  In most cases this does not generate any exceptions or errors, and only a few databases will report that the message to be deleted does not exist on the second delete.
  This change will avoid redundant offline message deletion operations.

- Upgrade http client library `ehttpc` from `0.2.1` to `0.4.2` [#1587](https://github.com/emqx/emqx-enterprise/pull/1587).

- Added topic validation for `emqx_mod_rewrite`. The dest topics contains wildcards are not allowed to publish [#1589](https://github.com/emqx/emqx-enterprise/pull/1589).

- The offline message clickhouse action prints an info level log: `Destroyed .. Successfully` when enabling a rule [#1594](https://github.com/emqx/emqx-enterprise/pull/1594).

- Now the rules can be created even though the corresponding resources are not ready [#1620](https://github.com/emqx/emqx-enterprise/pull/1620).
  Before this change, one cannot create rules without getting the resources connected. We made it
  possible in this change, but the newly created rule will be in `disabled` state.

- Fixed `cluster/invite_node` crash if node name is not provided [#1531](https://github.com/emqx/emqx-enterprise/pull/1531).

- Fixed broken error message for bad rpc in `/load_rebalance/{node}/evacuation/start` [#1572](https://github.com/emqx/emqx-enterprise/pull/1572).

- Fixed load bootstrap file when no bootstrap user in `mqtt_app` [#1600](https://github.com/emqx/emqx-enterprise/pull/1600).

- The expired 'awaiting_rel' queue is not cleared after persistent session MQTT client disconnected [#1574](https://github.com/emqx/emqx-enterprise/pull/1574).
  Before this change, if the 'awaiting_rel' queue is full when the MQTT client reconnect to the broker and publish a QoS2 message, the client will get
  disconnected by the broker with reason code RC_RECEIVE_MAXIMUM_EXCEEDED(0x93),
  even if the packet IDs in the 'awaiting_rel' queue have already expired.

- Trigger `message.dropped` hook when QoS2 message is resend by client with a same packet id, or 'awaiting_rel' queue is full [#1605](https://github.com/emqx/emqx-enterprise/pull/1605).

- After a reconnect, the unacknowledged QoS1/QoS2 messages in non-clean session were not retransmitted periodically as before the reconnect [#1617](https://github.com/emqx/emqx-enterprise/pull/1617).
  The configuration `zone.<zone-name>.retry_interval` specifies the retransmission interval of
  unacknowledged QoS1/QoS2 messages (defaults to 30s).
  Prior to this fix, unacknowledged messages buffered in the session are re-sent only once after session take-over, but not retried at configured interval.

- Fix Rule-Engine action `Data to InfluxDB` exection failed since hot-upgrade from `e4.3.0..e4.3.10` to `e4.3.11..e4.3.17` [#1601](https://github.com/emqx/emqx-enterprise/pull/1601).

- Added validation for Kafka action parameters, Segment Bytes should not be greater than Max Bytes [#1608](https://github.com/emqx/emqx-enterprise/pull/1608).

- Added validation for the duration and bytesize parameters of Pulsar actions [#1631](https://github.com/emqx/emqx-enterprise/pull/1631).

- Authentication for RocketMQ resource not working [#1561](https://github.com/emqx/emqx-enterprise/pull/1561).
  In this change we moved the configuration fields `access_key`, `secret_key`
  and `security_token` from the `data_to_rocket` action to the `bridge_rocket`
  resource. And we also added a new field `namespace` for RocketMQ services in
  Aliyun cloud.

- When dashboard creates a new user, the password length must match 3-32 and the format is `^[A-Za-z0-9]+[A-Za-z0-9-_]*$` [#1599](https://github.com/emqx/emqx-enterprise/pull/1599).

- When resource creation is too slow, there may be some temporary probing connections left [#1641](https://github.com/emqx/emqx-enterprise/pull/1641).

- Add the `SNI` field for SSL connection configuration of Kafka resource [#1647](https://github.com/emqx/emqx-enterprise/pull/1647).

- Fixed the issue that the MongoDB resource connection process was slow when authentication was enabled [#1669](https://github.com/emqx/emqx-enterprise/pull/1669).

- Fixed the issue that after the release hot upgrade, EMQX occasionally alarms resources down, and the alarms could not be automatically cleared [#1668](https://github.com/emqx/emqx-enterprise/pull/1668).

## 4.3.17

*Release Date: 2022-11-26*

### Enhancements

- Support to use placeholders like `${var}` in the `Collection` field of Rule-Engine's MongoDB actions [#1503](https://github.com/emqx/emqx-enterprise/pull/1503).

- Add a format check to the `host` field of the InfluxDB resource in Rule-Engine [#1426](https://github.com/emqx/emqx-enterprise/pull/1426).
  The host field should be an ip/domain without scheme and port.

- Make sure listener's `tls_versions` config value is one or more of `tlsv1`, `tlsv1.1`, `tlsv1.2`, `tlsv1.3` [#9260](https://github.com/emqx/emqx/pull/9260).

- Remove useless information from the dashboard listener failure log [#9260](https://github.com/emqx/emqx/pull/9260).

- We now trigger the `'message.acked'` hook after the CoAP gateway sends a message to the device and receives the ACK from the device [#9264](https://github.com/emqx/emqx/pull/9264).
  With this change, the CoAP gateway can be combined with the offline message caching function (in the
  emqx enterprise), so that CoAP devices are able to read the missed messages from the database when
  it is online again.

- Support to use placeholders like `${var}` in the HTTP `Headers` of Rule-Engine's Webhook actions [#9239](https://github.com/emqx/emqx/pull/9239).

- Asynchronously refresh the resources and rules during emqx boot-up [#9199](https://github.com/emqx/emqx/pull/9199).
  This is to avoid slowing down the boot if some resources spend long time establishing the connection.

- Add a warning log if the ACL check failed for subscription [#9124](https://github.com/emqx/emqx/pull/9124).
  This is to make the ACL deny logging for subscription behave the same as for publish.

- JWT ACL claim supports `all` action to imply the rules applie to both `pub` and `sub` [#9044](https://github.com/emqx/emqx/pull/9044).

- Added a log censor to avoid logging sensitive data [#9189](https://github.com/emqx/emqx/pull/9189).
  If the data to be logged is a map or key-value list which contains sensitive key words such as `password`, the value is obfuscated as `******`.

- Enhanced log security in ACL modules, sensitive data will be obscured [#9242](https://github.com/emqx/emqx/pull/9242).

- Add `management.bootstrap_apps_file` configuration to bulk import default app/secret when EMQX initializes the database [#9273](https://github.com/emqx/emqx/pull/9273).

- Added two new configs for deterministic order of authentication and ACL checks [#9283](https://github.com/emqx/emqx/pull/9283).
  The two new global config names are `auth_order` and `acl_order`.
  When multiple ACL or auth plugins (or modules) are enabled, without this config, the order (in which each backend is queried)
  is determined by the start/restart order of the plugin (or module).
  Meaning, if a plugin (or module) is restarted after initial boot, it may get ordered to the end of the list.
  With this config, you may set the order with a comma-speapated ACL or auth plugin names (or aliases).
  For example: `acl_order = jwt,http`, this will make sure `jwt` is always checked before `http`,
  meaning if JWT is not found (or no `acl` cliam) for a client, then the ACL check will fallback to use the HTTP backend.

- Added configurations to enable more `client.disconnected` events (and counter bumps) [#9267](https://github.com/emqx/emqx/pull/9267).
  Prior to this change, the `client.disconnected` event (and counter bump) is triggered when a client
  performs a 'normal' disconnect, or is 'kicked' by system admin, but NOT triggered when a
  stale connection had to be 'discarded' (for clean session) or 'takeovered' (for non-clean session) by new connection.
  Now it is possible to set configs `broker.client_disconnect_discarded` and `broker.client_disconnect_takeovered` to `on` to enable the event in these scenarios.

- For Rule-Engine resource creation failure, delay before the first retry [#9313](https://github.com/emqx/emqx/pull/9313).
  Prior to this change, the retry delay was added *after* the retry failure.

### Bug fixes

- Fixed the option to choose the `reset_by_subscriber` offset reset
  policy in Kafka Consumer [#1463](https://github.com/emqx/emqx-enterprise/pull/1463).

- Added the missing `tlsv1.3` option to `tls_versions` in hot-config [#1532](https://github.com/emqx/emqx-enterprise/pull/1532).

- Made Rule-Engine able to connect SQL server when its listening port is not the default (`1433`) [#1464](https://github.com/emqx/emqx-enterprise/pull/1464).

- Make sure Schema-Registry API supports Percent-encoding `name` in HTTP request URI [#1497](https://github.com/emqx/emqx-enterprise/issues/1497).
  Note that the `name` in `POST /api/v4/schemas` request body should not be percent-encoded as it's a JSON field value.

- Fix an upgrade issue for JWT authentication plugin [#1554](https://github.com/emqx/emqx-enterprise/pull/1554).
  When upgrading from e4.3.9 or earlier, an EMQX internal resource which holds the keys will have to be restarted,
  during the restart, clients may fail to be authenticated.

- Fix that after uploading a backup file with an non-ASCII filename, HTTP API `GET /data/export` fails with status code 500 [#9224](https://github.com/emqx/emqx/pull/9224).

- Improve the display of rule's 'Maximum Speed' counter to only reserve 2 decimal places [#9185](https://github.com/emqx/emqx/pull/9185).
  This is to avoid displaying floats like `0.30000000000000004` on the dashboard.

- Fix the issue that emqx prints too many error logs when connecting to mongodb but auth failed [#9184](https://github.com/emqx/emqx/pull/9184).

- Fix that after receiving publish in `idle mode` the emqx-sn gateway may panic [#9024](https://github.com/emqx/emqx/pull/9024).

- "Pause due to rate limit" log level demoted from warning to notice [#9134](https://github.com/emqx/emqx/pull/9134).

- Restore old `emqx_auth_jwt` module API, so the hook callback functions registered in older version will not be invalidated after hot-upgrade [#9144](https://github.com/emqx/emqx/pull/9144).

- Fixed the response status code for the `/status` endpoint [#9210](https://github.com/emqx/emqx/pull/9210).
  Before the fix, it always returned `200` even if the EMQX application was not running.  Now it returns `503` in that case.

- Fix message delivery related event encoding [#9226](https://github.com/emqx/emqx/pull/9226)
  For Rule-Engine's input events like `$events/message_delivered`, and `$events/message_dropped`,
  if the message was delivered to a shared-subscription, the encoding (to JSON) of the event will fail.
  Affected versions: `v4.3.21`, `v4.4.10`, `e4.3.16` and `e4.4.10`.

- Make sure Rule-Engine API supports Percent-encoding `rule_id` and `resource_id` in HTTP request path [#9190](https://github.com/emqx/emqx/pull/9190).
  Note that the `id` in `POST /api/v4/rules` should be literals (not encoded) when creating a `rule` or `resource`.
  See docs [Create Rule](https://docs.emqx.com/en/enterprise/v4.4/advanced/http-api.html#post-api-v4-rules) [Create Resource](https://docs.emqx.com/en/enterprise/v4.4/advanced/http-api.html#post-api-v4-resources).

- Calling 'DELETE /alarms/deactivated' now deletes deactived alarms on all nodes, including remote nodes, not just the local node [#9280](https://github.com/emqx/emqx/pull/9280).

- When republishing messages or bridge messages to other brokers, check the validity of the topic and make sure it does not have topic wildcards [#9291](https://github.com/emqx/emqx/pull/9291).

- Disable authorization for `api/v4/emqx_prometheus` endpoint on management api listener (default 8081) [#9294](https://github.com/emqx/emqx/pull/9294).

## 4.3.16

*Release Date: 2022-10-14*

### Enhancements

- Added more Kafka action parameter checks
  - TCP send buffer size and max batch size parameters are not allowed to be left blank from the configration UI.
  - The combination of "Produce Strategy" set to 'key_dispatch' and the "Key" set to "none" is now not allowed,
    the dashboard will get an error with text like: "with strategy set to 'key_dispatch', key is not allowed to be 'none'"

- TLS listener memory usage optimization [#9005](https://github.com/emqx/emqx/pull/9005).
  New config `listener.ssl.$NAME.hibernate_after` to hibernate TLS connection process after idling.
  Hibernation can reduce RAM usage significantly, but may cost more CPU.
  This configuration is by default disabled.
  Our preliminary test shows a 50% of RAM usage decline when configured to '5s'.

- TLS listener default buffer size to 4KB [#9007](https://github.com/emqx/emqx/pull/9007).
  Eliminate uncertainty that the buffer size is set by OS default.

- Disable authorization for `api/v4/emqx_prometheus` endpoint [#8955](https://github.com/emqx/emqx/pull/8955).

- Added a test to prevent a last will testament message to be
  published when a client is denied connection [#8894](https://github.com/emqx/emqx/pull/8894).

- More rigorous checking of flapping to improve stability of the system [#9045](https://github.com/emqx/emqx/pull/9045).

- QoS1 and QoS2 messages in session's buffer are re-dispatched to other members in the group
  when the session terminates [#9094](https://github.com/emqx/emqx/pull/9094).
  Prior to this enhancement, one would have to set `broker.shared_dispatch_ack_enabled` to `true`
  to prevent sessions from buffering messages, however this acknowledgement costs extra resources.

- Fix delayed publish timing inaccuracy caused by OS time change [#8908](https://github.com/emqx/emqx/pull/8908).

### Bug fixes

- Fix `load_modules` reset after new node joins the cluster.
  Prior to this fix, if `load_modules` for a cluster has been changed, adding a new node to the cluster with default modules
  would cause the other nodes to reset to default too.
  In this fix, the node which is going to join the cluster will copy the `loaded_modules` from the oldest node in the cluster.

- Fix getting subscriptions from backends successfully with QoS values out of range [0, 2].
  Before this change, when we add subscriptions for clients from backends like Redis or MySQL, we won't validate the QoS.
  For example if the QoS is an integer -1, the topic was still subscribed successfully with QoS -1,
  if we send a message to this topic, then an error will occur and the MQTT connection will crash.
  After this change QoS will be clamped into range [0, 2].

- Fix Rule-Engine increased 'success' counter when get subscriptions from Redis failed (due to query Redis timeout).

- Fix Rule-Engine increased 'success' counter when saving offline messages with QoS = 0.
  We don't allow saving offline messages to backends with QoS = 0, so we need to increase the 'failed' counter instead of the 'success' counter in this case.

- Fix the `verify` field is missing from the SSL settings of redis-cluster and redis-sentinel resources.

- Fixed Redis resource liveness problem issue. Prior to this fix, the resource is considered alive when connection can be established.
  The fix is to perform a PING query to make sure the service is alive.

- Fix the redis-cluster resource prints too many error logs when Redis servers are not avaliable.

- Fixed an internal Redis resource ID clashing. This clashing may cause resources in use getting deleted when deleting another resource.

- Mask secret/password in the resource/module creation UI.

- Fix HTTP client library to handle SSL socket passive signal [#9145](https://github.com/emqx/emqx/pull/9145).

- Hide Redis password in error logs [#9071](https://github.com/emqx/emqx/pull/9071).
  More changes in Redis client included in this release:
  - Improve Redis connection error logging [eredis#19](https://github.com/emqx/eredis/pull/19).
    Also added support for eredis to accept an anonymous function as password instead of
    passing around plaintext args which may get dumpped to crash logs (hard to predict where).
    This change also added `format_status` callback for `gen_server` states which hold plaintext
    password so the process termination log and `sys:get_status` will print '******' instead of
    the password to console.
  - Avoid pool name clashing [eredis_cluster#22](<https://github.com/emqx/eredis_cluster/pull/22>.
    Same `format_status` callback is added here too for `gen_server`s which hold password in
    their state.

- Fix shared subscription message re-dispatches [#9094](https://github.com/emqx/emqx/pull/9094).
  - When discarding QoS 2 inflight messages, there were excessive logs
  - For wildcard deliveries, the re-dispatch used the wrong topic (the publishing topic,
    but not the subscribing topic), caused messages to be lost when dispatching.

- Fix shared subscription group member unsubscribe issue when 'sticky' strategy is used.
  Prior to this fix, if a previously picked member unsubscribes from the group (without reconnect)
  the message is still dispatched to it.
  This issue only occurs when unsubscribe with the session kept.
  Fixed in [#9119](https://github.com/emqx/emqx/pull/9119)

- Fix shared subscription 'sticky' strategy when there is no local subscriptions at all.
  Prior to this change, it may take a few rounds to randomly pick group members until a local subscriber
  is hit (and then start sticking to it).
  After this fix, it will start sticking to whichever randomly picked member even when it is a
  subscriber from another node in the cluster.
  Fixed in [#9122](https://github.com/emqx/emqx/pull/9122)

- Fix rule engine fallback actions metrics reset [#9125](https://github.com/emqx/emqx/pull/9125).

## 4.3.15

*Release Date: 2022-09-17*

### Enhancements

- The `exp`, `nbf` and `iat` claims in JWT authentication support non-integer timestamps

### Bug fixes

- Fix rule engine update behaviour which may initialize actions for disabled rules
- Fix inaccurate delayed publish due to OS time changes
- Fix the issue that the IP address bound to the Dashboard listener did not take effect
- Fix the issue that shared subscriptions might get stuck in an infinite loop when `shared_dispatch_ack_enabled` is set to true
- Fix the issue that the rule engine SQL crashes when subject matching null values

## 4.3.14

*Release Date: 2022-08-29*

### Enhancements

- Improve the log when LwM2M packet parsing fails
- Improve the rule engine error log, the log will contain the rule ID when the action execution fails
- Improve log when `loaded_modules` and `loaded_plugins` files do not exist
- Add a guide for changing the default password on Dashboard
- Improved import performance for Protobuf Schema files

### Bug fixes

- Fix `client.disconnected` event not trigger in some cases
- Fix the issue that the JWK authentication module could not be started later when the JWKS service was not ready in time
- Fix the issue that setting the listener port via an environment variable would prevent either listener from being stopped
- Fix the issue that the built-in database authentication did not distinguish the pagination statistics of the authentication data of the client ID and username
- Fix the issue that the module status would be reset after EMQX restarts after hot upgrade
- Fix Redis driver process leak problem
- Fix rule engine MQTT bridge to AWS IOT connection timeout issue
- Fix `GET /listener` request crashing when listener is not ready
- Fix the issue that the comparison between any variable and null value in the rule engine SQL always returns false after e4.3.7
- Fix the issue that when the execution priority of ExHook is higher than that of the rule engine, the topic filtered by the ExHook Message Hook will not trigger the rule engine
- Fix the issue that the write request of TDEngine may fail because the peer end closes the network connection
- Fix the issue that the configuration of the MQTT-SN module other than the listener would not take effect
- Fix the issue that the ExHook management process was forcibly killed due to the supervisor shutdown timeout
- Fix the issue that the Client ID parameter in ExProto `client.connect` hook is not defined
- Fix ExProto not triggering disconnect event when client is kicked

## 4.3.13

*Release Date: 2022-08-11*

### Important Changes

- Upgraded the OTP version used to solve the low probability of random process unresponsiveness caused by OTP bugs. Users who are still using 4.3 are recommended to upgrade to this version
- From the next release, we will stop supporting macOS 10 and provide an installation package for macOS 11

### Enhancements

- Allows the connection process to be configured to be garbage collected after the TLS handshake is complete to reduce memory footprint, which can reduce memory consumption by about 35% per SSL connection, but increases CPU consumption accordingly
- Allows configuring the log level of the TLS handshake log to view the detailed handshake process

### Bug fixes

- Fix the issue that EMQX could not be started when deployed through Helm Chart after unmounting the `loaded_modules` file in ConfigMap

## 4.3.12

*Release Date: 2022-07-29*

### Enhancement

- Rules engine supports RocketMQ with ACL enabled
- Supports searching and paging of rules in rule engine
- Provides CLI `./bin/emqx check_conf` to actively check if the configuration is correct
- Optimize the write performance of TDEngine in the rule engine
- Optimizing Shared Subscription Performance
- Add `db_name` field to the action of rule engine writing data to TDEngine to improve support for super table

### Bug fixes

- Fix the issue that the action count is wrong when the rule engine writes to TDEngine
- Fix the issue that the process pool size setting does not take effect when the rule engine writes to HStreamDB
- Fix the issue that an error was reported when querying the subscription list after the GB/T 32960 plugin was enabled
- Fix the issue that incompatible configuration items when restoring a 4.2 backup to 4.3 with hot configuration enabled
- Fix the issue that once the old version of EMQX is uninstalled after hot upgrade, EMQX will not be able to start again
- Fix the issue that the keep-alive check for UDP clients in the Multilingual Protocol Extension was incorrect, causing clients not to expire
- Fix the issue that the client information in the Multilingual Protocol Extension was not updated in time
- Fix the issue that the license update does not take effect when running after hot upgrade to e4.3.10 and later versions
- Fix the issue that when the client specified Clean Session as false to reconnect, the shared subscription message in the flight window would be re-dispatched to the old session process
- Fix the issue that the new node did not use the cluster license after joining the cluster
- Fix the issue that the `emqx_lua_hook` plugin cannot cancel the message publishing

## 4.3.11

*Release Date: 2022-06-30*

### Enhancement

- Rule engine supports persisting data to HStreamDB
- QoS and Retain flag in rule engine's message republish actions can now use placeholders
- Supports exclusive subscriptions, that is, only one subscriber is allowed for a topic
- Dashboard and management API's HTTPS listeners can now use password-protected private key files, providing `key_password` configuration item
- Support for placeholders `%u` and `%c` in topic rewrite rules
- Support setting MQTT 5.0 properties in the API request for message publishing, such as message expiry interval, response topic, etc.
- Optimize the UI when creating rule engine resources, such as folding some uncommon options, etc.
- Opened 4 TCP-related configuration items: KeepAlive, TCP_NODELAY, SO_RCVBUF and SO_SNDBUF for the underlying gRPC connection of ExHook

### Bug fixes

- Fix the issue of inaccurate memory calculation in Linux OS, and calculate the memory usage of the current OS instead of the memory usage of EMQX
- Fix the issue that the old disconnect event of ExHook would be triggered later than the new connect event when the client reconnects
- Improve the JWT authentication module's judgment logic for startup status in a cluster environment
- Extend the timeout of DynamoDB resource status query of rule engine to avoid the problem that some overseas resources may not be available
- Fix the issue that the timestamp is not updated when the PostgreSQL data storage plugin persists messages and updates message consumption
- Fix the issue that the rules engine's Tablestore, Lindorm and InfluxDB resources did not check connection status when creating
- Fix rule engine not checking connection status when creating Tablestore, Lindorm and InfluxDB resources
- Fix rule engine not updating metrics correctly when writing to TDEngine resource fails
- Fix the issue that the Cassandra message store plugin persisted retained messages to multiple tables, causing duplicate messages
- Fix the issue that Kafka resources exported from versions prior to 4.3.0 (only when the Produce policy is set to `first_key_dispatch`) could not be imported into 4.3.0 and later
- Fix the issue that the execution order of topic rewriting and delayed publish is not fixed, now it is fixed to execute topic rewriting first
- Improve the null value handling when rule engine persists data to InfluxDB and Tablestore, now null values will not be written
- Fix the issue that rule engine could not encode MQTT 5.0 user properties
- Fix the issue that the count of `connack.auth_error` is inaccurate when the client uses a protocol version below MQTT v5.0 to access
- Fix the issue that the UDP listeners of LwM2M and CoAP gateways could not bind to the specified network interface
- Fix Dashboard not starting after removing the default Dashboard user in the configuration file
- Fix `client.subscribe` hook not being able to reject subscriptions
- If the placeholder in the ACL rule is not replaced, the client's publish or subscribe operation will be rejected
- Fix the issue that TLS was enabled but no TLS connection was actually established with Pulsar

## 4.3.10

*Release Date: 2022-06-01*

### Enhancement

- Add more time transformation functions to the SQL of rule engine
- Add the `float2str/2` function to the SQL of rule engine to support specifying the output precision of floating point numbers
- Rule engine supports connecting to Pulsar using Basic and JWT authentication
- Add `service_name` option to Oracle resource of rule engine to support Oracle Database RAC
- Support for using JWT for authorization, now MQTT clients can authorize using specific claims that include a pub-sub whitelist
- Improved authentication related metrics to make it easier to understand, now `client.authenticate = client.auth.success + client.auth.failure`
- Support binding the listener of the REST API to a specified network interface
- Upload license will be automatically synchronized to the entire cluster, no need for each node to upload separately, provide HTTP API
- Support multi-condition query and fuzzy query for user data in authentication and authorization using built-in database as data source
- Supports querying clients using the length of the message queue and the number of dropped messages as conditions
- Support to configure the log time format to be compatible with the time format in older versions
- When `use_username_as_clientid` is configured to `true` and the client connects without specifying a `username`, the connection is now rejected with a reason code `0x85`
- Full randomisation of app secrets (previously partially randomised)
- Hot upgrades between incompatible versions will now be rejected
- Allow white spaces in EMQX's installation path
- Boot script fail fast on invalid node name (improve error message readability)

### Bug fixes

- Fix the issue that the client could not get the message after going online when using the PostgreSQL offline message plugin
- Fix the issue that the rules engine could not successfully establish a TLS connection with Pulsar in some cases
- Fix the issue that rule engine's SQL function `hexstr_to_bin/1` could not handle half-byte
- Fix the issue that the alarm was not cleared when the rule engine resource was deleted
- Fix Dashboard HTTPS listener's `verify` option not taking effect
- Fix the issue that messages were lost when the peer session was terminated during the delivery of QoS 1 messages through shared subscriptions
- Fix the issue that when the log tracer encounters large packets, the heap size grows too fast and triggers the policy of forcibly closeing the connection process
- Fix the issue that the relevant hooks were not properly uninstalled when the module was disabled, resulting in abnormal functions
- Fix the issue that the MQTT-SN client would be disconnected when retransmitting QoS 2 messages
- Fix the issue that modules that were turned off in the backup file would be automatically enabled after restoring the backup
- Fix the issue that the returned results did not match the query conditions when querying subscriptions with multiple conditions
- Fix rule engine resource connection test not working
- Fix multiple Dashboard display issues

## 4.3.9

*Release Date: 2022-04-18*

### Enhancement

- Schema registry now supports decoding arbitrary binary payloads to JSON data using gRPC services
- Support for connecting to Pulsar using TLS
- Add `mongo_date` function for SQL in rule engine, which supports saving timestamps as MongoDB Date objects
- Rule engine supports copying rule for fast reuse
- SQL in rule engine supports zip, gzip and other compression and decompression functions
- Improve the error message when rule engine fails to parse payload
- Improve the connection test for some resources in rule engine
- Support setting execution priority for ExHook
- ExHook callback interface adds a Protobuf field `RequestMeta meta` to return the EMQX cluster name
- Support `local` policy for shared subscriptions, which will preferentially send messages to shared subscribers under the node where messages flow in. In some scenarios, the efficiency of shared message scheduling will be improved, especially when the MQTT bridge is configured as a shared subscription
- `RSA-PSK-AES256-GCM-SHA384`, `RSA-PSK-AES256-CBC-SHA384`, `RSA-PSK-AES128-GCM-SHA256` and `RSA-PSK-AES128-CBC- SHA256` four new TLS PSK cipher suites are supported, removing two insecure cipher suites `PSK-3DES-EDE-CBC-SHA` and `PSK-RC4-SHA` from the default configuration
- Diagnostic logging for `wait_for_table` of mnesia
  - Prints check points of mnesia internal stats
  - Prints check points of per table loading stats, help to locate the problem of long table loading time.
- Subscribing to an empty topic is prohibited in strict mode
- Generate default files when `loaded_modules` and `loaded_plugins` files do not exist

### Bug fixes

- Fix the issue that the TLS configuration item `server_name_indication` is set to disable and does not take effect
- Fix potential process leak issue in MongoDB driver
- Fix the issue that the password of the default Dashboard user modified via the CLI command would be reset after the node leaves the cluster
- Silence grep and sed warnings in `docker-entrypoint.sh`
- Fix the backup file cannot be deleted and downloaded when the API path contains ISO8859-1 escape characters
- Fix the issue that the Redis driver would crash when DNS resolution failed, etc
- Fix the issue that the MQTT Bridge plugin cannot be started when only the subscription topic is configured but QoS is not configured
- When creating a rule, if a rule with the same ID already exists, the rules engine will now report an error instead of replacing the existing rule
- Fix the issue that the HTTP driver process pool may not be deleted
- Fix the issue that the module parameters could not be updated again after failing to update
- Fix the incorrect type of some fields in the GB/T 32960 access gateway module in Dashboard
- Fix the issue that the configuration of Bridge resources such as Kafka and Pulsar could not be updated
- Fix the issue that JT/T 808 client authentication fails when anonymous authentication is enabled

## 4.3.8

*Release Date: 2022-04-01*

### Important changes

- For Docker images, the configuration directory `/opt/emqx/etc` has been removed from the VOLUME list, making it easier for users to rebuild images with changed configurations.
- CentOS 7 Erlang runtime rebuilt on OpenSSL-1.1.1n (previously 1.0), prior to v4.3.13, EMQX will fail to handshake and trigger `malformed_handshake_data` exception when clients use certain cipher suites.
- CentOS 8 Erlang runtime system rebuilt on RockyLinux 8. `centos8` will remain in the package name for backward compatibility.

### Enhancement

- Add Pulsar proxy support for rule engine bridging data to Pulsar.
- Add OOM protection for Kafka producers.
- Add command line interface `emqx_ctl pem_cache clean` to allow forcibly clear x509 certificate cache to reload immediately after certificate file update.
- Refactored ExProto so that anonymous clients can also be displayed on Dashboard.
- Topic configuration items in bridges can now use `${node}` placeholders.
- Add validation of UTF-8 strings in MQTT packets in strict mode. When set to `true`, invalid UTF-8 strings will cause the client to disconnect.
- MQTT-SN gateway supports initiative to synchronize registered topics after session resumed.
- Improve the writing precision of rule engine floating point data from 10 decimal places to 17 decimal places.
- EMQX will prompt how to modify the initial password of Dashboard at startup.

### Bug fixes

- Fix `MQTT Subscriber` module not being able to use two-way SSL connection.
- Fix the issue that `PSKFile` module failed to start.
- Fix the issue that `Kafka Consumer Group` module could not process binary data.
- Fix the issue that `Log Trace` could not be stopped.
- Fix the issue that the alternate action could not be triggered when the action of the rule engine persisting data to Oracle and Lindorm (only synchronous operation) failed to execute.
- Fix an issue where rule engine data persistence to Oracle failed but the success count still increased.
- Fix the issue that some zone configurations could not be cleared.
- Fix an issue where changes to some monitoring and alarm configurations were invalid after restarting.
- Fix the issue that `Schema Registry` is not available in the cluster environment.
- Fix the issue that the LwM2M client list query API returned incorrect data in a cluster environment, which resulted in the inability to access the LwM2M gateway module management page.
- Fix the issue that the JT/T 808 location report frame was parsed incorrectly.
- Fix the issue that the el8 installation package cannot be started on Amazon Linux 2022, the error content is `errno=13 Permission denied`.
- Fix an issue where the client could not reconnect if the connection process was blocked in some cases. Now waiting for more than 15 seconds without a response will force the old connection process to be closed.
- Fix the issue of query resource request timeout when rule engine resource is unavailable.
- Fix the issue of `{error, eexist}` error when re-run after hot upgrade failed.
- Fix an issue where publishing to a non-existing topic alias would crash the connection.
- Fix 500 error when querying lwm2m client list on another node via HTTP API.
- Fix HTTP API for subscribing topics crashes when invalid QoS are passed in.
- Fix the issue that the connection count was not updated because the related resources were not released when the connection process accessed through the ExProto exited abnormally.
- Fix an issue where the value of `server_keepalive` configuration item would be incorrectly applied to MQTT v3.1.1 clients.
- Fix Stomp client not firing `$event/client_connection` event messages.
- Fix the issue that the system memory alarm was incorrectly activated when EMQX was started.
- Fixed an issue where messages that failed to be delivered due to unregistered topics were not retransmitted when topics were successfully registered with the MQTT-SN client.
- Fix EMQX startup output error log when duplicate plugins are configured in `loaded_plugins` file.
- Fix MongoDB related features outputting excessive error logs when configured incorrectly.
- Add format check for Dashboard User and AppID, special characters such as `/` are not allowed.
- Corrected the reason code in the DISCONNECT packet returned when kicking the client to `0x98`.
- Auto subscriptions will ignore empty topics.

## 4.3.7

*Release Date: 2022-02-11*

### Important

A cluster-wide total connections calculation bug was fixed in in EMQX Enterprise 4.3.7. Previously only the individual node's local number of connections were checked against the max number of connections allowed by the license. After this fix, the total number of connections is aggregated cluster-wide every 5 seconds. An extra 10% overrun is allowed to compensate the delays in aggregation.

Users planning to upgrade should be aware of the possibility that this change may cause clients to reach the license limit and not be able to connect.

### Enhancement

- Support alarm about the usage rate of license connections. By default, the number of connections reaches 80% of the allowed number of licenses, and the alarm is raised. When it is less than 75%, the alarm is cleared. User can also customize in `emqx.conf`: `license.connection_high_watermark_alarm` , `license.connection_low_watermark_alarm`
- Support alarm about license expiration, when the validity period is less than 30 days, the alarm will be raised
- Rule engine supports the configuration of rules and actions for the event of abnormal loss of client messages to enhance the user's custom processing capabilities in this scenario
- Improve the relevant metrics during the execution of the rule engine SQL matching
- Fuzzy search on client supports special characters such as `*`, `(`, `)`
- Improve ACL-related metrics to solve the issue that the count does not increase due to hitting the ACL cache
- Added `connected_at` field to webhook event notifications
- Log client state before terminating client due to holding the lock too long

### Bug fixes

- Fix the issue that data import and export were not available in some cases
- The module update mechanism is improved to solve the issue that the module is unavailable after the update fails
- Fix the issue that the rule engine did not perform type checking when executing the size comparison statement
- Fix the issue that the related counts are cleared after updating the rule engine action
- Fixed the issue that the metrics interface does not return authentication metrics such as `client.acl.deny` by default
- Fixed the issue that the subscription query interface did not return paginated data
- Fix the issue of parsing failure when STOMP handles TCP sticky packets
- Fix the issue where the session creation time option was not available when filtering clients
- Fix the issue where memory alarms might not be triggered after restarting
- Fix the crash of import data when user data exists in `emqx_auth_mnesia` plugin

## 4.3.6

*Release Date: 2021-12-17*

### Enhancement

- Rule engine supports Ali Lindorm database now
- Support the configuration of whether to continue to deliver empty retained messages to suit users who are still using the MQTT v3.1 protocol
- Optimize the use and interaction of the built-in access control file module

### Bug fixes

- Fix the issue of incorrect calculation of memory usage
- Fix the issue that the Path option of Webhook Action in rule engine doesn't support the use of ${Variable}
- Fix the issue of garbled data when writing data to RocketMQ asynchronously
- Fix the issue of inaccurate statistics of RocketMQ
- Fix the issue that the connection failure log will continue to be printed when updating or deleting MQTT Bridge and MQTT Subscribe resources in some cases
- Fix the issue that the rule engine may have a higher failure rate when saving data to MySQL
- Fix the issue that the Clickhouse-based offline messaging feature of the rule engine is unavailable
- Fix the issue that the Max Returned Count option in the MongoDB-based offline message feature of the rule engine cannot be used
- Fix the issue of partial hot configuration failure

## 4.3.5

*Release Date: 2021-11-05*

### Enhancement

- Improve client kick (forced step-down)
- Add support for new cipher suites for LwM2M gateway
- Introduced interleaving for priority queues (to avoid low priority queue stavation)
- HTTP authentication plugin disable superuser requests by default
- Improve InfluxDB write performance
- InfluxDB Tag Name and Field Name support the use of placeholders

### Important fixes

- Fix the issue that calls between clusters may cause the client process to lose response
- WebHook's HTTP client SSL configuration parse
- MongoDB resources allow host names
- Performance improvement for built-in database ACL (emqx_auth_mnesia)
- Fix the issue that the authentication based on the built-in database incorrectly transcodes the HTTP request parameters
- Fix the issue that the MySQL authentication module may fail to start
- Fix some issues of STOMP gateway

### Minor fixes

- Fix the wrong status of Kafka and MongoDB resources of the rule engine
- Fixed the issue that the Client ID containing "\" characters could not be searched in a fuzzy manner
- Fix the issue that variable byte integers may be larger than 4 bytes
- Fix the issue that duplicate modules may be added
- Fix the issue that the Listener cannot be restarted on the Dashboard

## 4.3.4

*Release Date: 2021-09-18*

### Enhancement

- Rule engine Data bridge to pursar supports data compression
- Extend the timeout interval for creating rules

### Bug fixes

- Fix rule engine data saved to InfluxDB performance issues
- Fixes an issue where WebHook inability to configure sni caused HTTPS to not be available in some cases
- Fix an issue where resources cannot be released after the rule is shut down by the rule engine
- Fixes an issue where the rule engine offline messages cannot be deleted after receiving them in some cases

## 4.3.3

*Release Date: 2021-08-16*

### Enhancement

- Save offline messages to Redis to support clearing residual data
- ExHook to add automatic reconnection mechanism, timeout parameters and alternative actions

### Bug fixes

- Fix the rule engine can't connect to InfluxDB using HTTPS
- Fix the rule engine data saving to InfluxDB action cannot use placeholder
- Fix the rule engine data bridging to WebServer can not use Path
- Repair grpc-client timeout processing logic.
- Fix ExProto bug, add retry logic, reduce some unnecessary printing

## 4.3.2

*Release Date: 2021-07-17*

### Enhancement

- The client adds more fields to the on/offline message

### Bug fixes

- Fix an issue where the LwM2M Gateway Management page could not be opened
- Fix an issue where custom fields cannot be resolved in a resolution location escalation for the JT/T808 gateway
- Fix an acl.conf file format error that invalidated the ACL rule
- Fix an issue where creating a auth_ldap authentication module failed
- Fix an issue that cannot be stopped in the case of a multilingual protocol resolution exception
- Fix an issue where the Rule Engine was unable to create Oracle resources
- Fix an issue where the Rule Engine failed to synchronize bulk writes to SQL Server

## 4.3.1

*Release Date: 2021-06-05*

### Enhancement

- New Rule Engine Description of the TimeRange field in Offline Message Save

### Bug fixes

- Rule engine Problems where data cannot be written in the case of An OpenTSDB exception
- An issue with the wrong display in the hotly upgraded version
- MQTT-SN protocol 'cleansession'false' client loses the topicid when recovering the session
- There is a problem with the preset module modifying the configuration after the restart
- Dashboard rule engine editing shows an error issue
- Dashboard navigation breadcrumbs show problems

## 4.3.0

*Release Date: 2021-05-19*

### Enhancement

- Rule engine supports Kafka to add partitions
- Rule engine supports offline message and auto-subscription using ClickHouse Storage
- The batch and async mode is enabled by default for the actions of the rule engine, if the actions support batch and asnyc
- Refactoring and improving the performance of data-to-InfluxDB
- Using Kafka to send MQTTmessage to support the set payload format

### Bug fixes

- The rule engine will make mistakes when editing actions
- Fix i18n translate of module in Dashboard
- The rule engine supports writing `null` to the database

## 4.2.13

*Release Date: 2022-08-10*

### Enhancement

- Hot upgrades between incompatible versions will now be rejected
- Support binding the listener of the HTTP API to a specified network interface
- Boot script fail fast on invalid node name, improve error message readability

### Bug fixes

- Fix the issue that hot configuration items did not take effect after restoring from backup
- Fix the issue that the rule engine data is not replicated to disk in the cluster, resulting in the problem that the rule engine data will be lost after restarting the cluster after the only node that writes data to disk leaves the cluster
- Fix the issue that the rule engine would get a 500 error when performing a connection test on an unavailable resource
- Fix connection test always passing when creating MongoDB resource in rules engine
- Fix rule engine not updating metrics correctly when writing to TDEngine resource fails
- Extend the timeout of DynamoDB resource status query of rule engine to avoid the problem that some overseas resources may not be available
- If the placeholder in the ACL rule is not replaced, the client's publish or subscribe operation will be rejected
- Fix the issue that the execution order of topic rewriting and delayed publish is not fixed, now it is fixed to execute topic rewriting first
- Fix the issue that modules that were turned off in the backup file would be automatically enabled after restoring the backup
- Fix the issue that the MQTT-SN client would be disconnected when retransmitting QoS 2 messages
- Fix Dashboard HTTPS listener's `verify` option not taking effect
- Fix multiple Dashboard display issues

## 4.2.12

*Release Date: 2022-07-11*

### Bug fixes

- Fix the issue that the hot configuration function cannot continue to be used after hot upgrade

## 4.2.11

*Release Date: 2022-04-26*

### Important changes

- A cluster-wide total connections calculation bug was fixed in in Enterprise edition 4.2.11. Previously only the individual node's local number of connections were checked against the max number of connections allowed by the license. After this fix, the total number of connections is aggregated cluster-wide every 5 seconds. An extra 10% overrun is allowed to compensate the delays in aggregation. **Users planning to upgrade should be aware of the possibility that this change may cause clients to reach the license limit and not be able to connect.**

> Note: The WebSocket listener will be restarted when e4.2.0 and e4.2.1 are hot-upgraded to a higher version, so WebSocket connections will be disconnected for a short time, please pay attention when upgrading.

### Enhancement

- MQTT-SN gateway supports initiative to synchronize registered topics after session resumed.
- Improve the relevant metrics during the execution of the rule engine SQL matching
- Improve the error message when rule engine fails to parse payload

### Bug fixes

#### Rule Engine

- Fix the issue that rule engine data persistence to Oracle failed but the success count still increased
- Fix the issue that the alternate action could not be triggered when the action of the rule engine persisting data to Oracle (only synchronous operation) failed to execute
- Fix the issue that enabling system messages would cause rule engine's Kakfa action to crash
- Fix the issue of query resource request timeout when rule engine resource is unavailable
- If a rule with the same ID already exists when creating a rule, , rule engine will now report an error instead of replacing the existing rule

#### Protocol

- Fix the issue that the configuration item `server_keepalive` would be incorrectly applied to MQTT v3.1.1 clients
- Fix the issue that the JT/T 808 location report frame was parsed incorrectly
- Fix the issue that messages that failed to be delivered due to unregistered topics were not retransmitted when topics were successfully registered with the MQTT-SN client

#### REST API & CLI

- Fix the issue that incorrect query results were returned when querying subscriptions using multiple condition
- Fix the issue that the subscription query interface did not return paginated data
- Add the format check for Dashboard User and AppID to avoid User and AppID containing some special characters cannot be deleted
- Fix the issue that the metrics interface does not return authentication metrics such as client.acl.deny by default
- Fix the issue that the LwM2M client list query API returned incorrect data in a cluster environment, which resulted in the inability to access the LwM2M gateway module management page

#### Dashboard

- Fix the issue that the session creation time option was not available when filtering clients
- Fix multiple UI display issues

#### Other

- Fix various issues of hot config, such as the configuration cannot be cleared, the updated configuration is invalid after restarting, etc
- Fix the issue that the MQTT Bridge plugin cannot be started when only the subscription topic is configured but QoS is not configured
- Fix an issue with plugin default startup list, now duplicate plugin startup items in `loaded_plugins` file will be ignored
- Fix the issue that auto subscriptions might subscribe to an empty topic
- Fix the issue that Message ID displayed garbled characters in some logs

## 4.2.10

*Release date: 2022-01-13*

### Enhancement

- The action's metrics in rule engine will no longer be cleared when updating
- Supports configuring whether to forward retained messages with empty payload to suit users who are still using MQTT v3.1. The relevant configurable item is `retainer.stop_publish_clear_msg`
- Optimize the use and interaction of the built-in access control file module
- Change the default value of the `max_topic_levels` configurable item to 128. Previously, it had no limit (configured to 0), which may be a potential DoS threat
- Improve the error log content when the Proxy Protocol message is received but the `proxy_protocol` configuration is not turned on

### Important fixes

- Fix the issue that the rule engine may have a higher failure rate when saving data to MySQL
- Fix the issue of garbled data when writing data to RocketMQ asynchronously
- Fix the issue of inaccurate metrics of RocketMQ
- Fix the issue that the Max Returned Count option in the MongoDB-based offline message feature of the rule engine cannot be used
- Fixed an issue that health checks on resources could block the creation process

### Minor fixes

- Fixed the issue that the Retain Handling subscription option in the proxy subscription module could not be configured to 2
- Fix the issue that the client list obtained by filtering by session creation time is inaccurate
- Fix Erlang VM memory calculation error in Dashboard node details page
- Removed run-time configurable items that have expired, support more run-time configurable items

## 4.2.9

*Release date: 2021-11-17*

### Enhancement

- Improve client kick (forced step-down)

### Important fixes

- Fix the issue that calls between clusters may cause the client process to lose response
- Fix the issue that modules reporting errors after multiple startups and shutdowns
- Fix the issue that lock release may cause the client process to crash in some cases

### Minor fixes

- MongoDB resources allow host names
- Fix some issues of MongoDB authentication module
- Fixed the issue that the Client ID containing "\\" characters could not be searched in a fuzzy manner
- Fix the issue that variable byte integers may be larger than 4 bytes
- Fix the issue that the same module may be added repeatedly
- Fixed the issue that the new configuration actually took effect after modifying the Action-related configuration in Dashboard, but the Dashboard did not refresh the display

## 4.2.8

*Release date: 2021-09-29*

- Fix an issue that the rule engine failed to synchronize batch write to SQL Server
- Fix an issue that the rule engine cannot create Oracle resources
- Fix an issue that multi-language protocol analysis cannot be stopped under abnormal conditions
- Fix an issue of failure to create LDAP Auth authentication module
- Fix an issue where custom fields could not be parsed in the JT/T808 gateway parsing location report
- Fix an issue that rule engine offline messages cannot be deleted after being received in some cases
- Fix an issue that resources cannot be released after the rule engine is closed
- Enhanced saving of offline messages to Redis to support clearing residual data
- Fix an issue that the error code returned by the backend is not clear when the wrong data format is entered when searching on the client
- Fix an issue that the client's protocol name is incorrectly displayed after the MQTT-SN client is connected
- Fix an issue that the client process may be stuck, causing some clients to fail to connect
- Fix an issue that the client cannot access after proxy-protocol is turned on.
- Fix an issue where the client page displayed incorrect Socket type after proxy-protocol was turned on
- Fix an issue of "Connection process is not alive" when calling exproto's ConnectionAdapter method across nodes in the cluster
- Fix a bug that caused a zombie on the Kafka client due to network fluctuations
- Webhook supports switching http-pipelining , which is disabled by default
- Added support for ipaddrs in acl.conf
- Optimize an issue of printing a large number of useless logs when the exproto client is disconnected

## 4.2.7

*Release date: 2021-06-17*

- Fix an issue where rule engine data is saved to an openTSDB exception that cannot be written  
- Fix A hot configuration issue cannot be performed on dashboard in a special case
- Fix the problem that the client of the MQTT-SN protocol cleansession-false lost topicid when restoring the session  
- Fix MQTT-SN the client is stuck in an abnormal situation
- Fix an issue where rule engine data is forwarded to a WebServer SSL configuration that does not take effect  
- Fix an issue where module Kafka consumer group SSL configurations do not work  
- Fix rule engine The problem with editing a resource that prevents the list of resources from appearing  
- Enhanced exception handling of failed import lice

## 4.2.6

*Release date: 2021-04-29*

- Fix the problem that the module cannot be started after stopping under special circumstances
- Fix the problem of the time format of the alarm list
- Fix the problem that the MQTT-SN client goes offline abnormally and the Will message is not sent
- Fix the problem that PUBLISH and REGACK are out of order when the MQTT-SN client reconnects and cleansession=false
- Fix the problem of partial display errors in Dashboard
- Update Log default output in File

## 4.2.5

*Release date: 2021-03-10*

- Fix an issue with the Pulsar consumer group resolving bulk message errors
- Fix an issue that cannot be resolved in the event of an MQTT protocol exception
- Fix an issue where an error was displayed in the exception of the Dashboard subscription list
- Fix a bulk message performance issue that the rule engine handles for a single process

## 4.2.4

*Release date: 2021-01-30*

- New rule engine update resource logic
- Added new rule engine, data bridge to kafka supports configuration of cache size
- Fix the situation where the AUTH_HTTP long connection is disconnected when the Keepalive timeout period or the maximum number of requests is reached, causing the request to be lost
- Fix the issue of WebHook SSL certificate configuration
- Fix the problem of AuthRedis reconnection failure
- Fix the issue of checking MQTT Topic format when creating Kafka consumer group
- Optimize the theme statistics page moved to the module management page

## 4.2.3

*Release date: 2020-12-05*

- New GT/T32960 protocol access
- New Rule Engine SQL statements support binary data operation functions
- Adjust the rule engine/module interface parameters uniformly
- Optimize the LWM2M access process
- Optimize webHook plug-in performance
- Fix The rule engine redis sentinel mode failed to create a resource

## 4.2.2

*Release date: 2020-12-05*

- Optimize AuthHttp performance issues
- Add new rule engine data save to Oracle
- Added rule engine data save to DolphinDB
- Added rule engine data saving to MS SQL server
- Enhanced rule engine data saving support synchronous and asynchronous
- Fix the problem of inaccurate counting in the asynchronous mode of the rule engine
- Added SSL support to configure the depth of the CA certificate
- Fix the abnormal problem in the hot upgrade

## 4.2.1

*Release date: 2020-11-13*

- Added Dashboard module page to support management mqtt enhanced authentication
- Added Dashboard module page to support management of lwm2m client
- Added redis resources to support configuring SSL parameters
- Added auth_jwt to support JWKs
- Added alert message when subscriber TCP is busy
- New rule engine, data bridge to kafka, support ACK policy configuration
- Optimize Dashboard monitoring page
- Optimize emqx_exporto performance
- Optimize emqx_exhook performance
- Fix the wrong action type when editing actions in dashboard
- Fix rule engine-resource typo
- Fix the failure of import and export recovery in cluster
- Fix the problem that the rule engine MySQL resource cannot use the domain name
- Fix the problem that the message is too large when the data is bridged to Kafka

## 4.2.0

*Release date: 2020-10-12*

- Rule engine Mysql/MongoDB/Cassandra/PGsql resource supports IPV6 and SSL connection
- The rule engine "resources" supports uploading certificates
- Rule engine "action" group
- Fix InfluxDB not supporting underscore characters
- Support dynamic creation and configuration of functional modules
- Support more parameter hot configuration
- Support hot upgrade between minor version numbers
- Remove emqx_auth_username and emqx_auth_clientid plugins
- Refactor emqx_auth_mnesia, compatible with the data import of the old version emqx_auth_username and emqx_auth_clientid
- The emqx main configuration file is split and supports include configuration files

## 4.1.5

*Release Date: 2021-03-12*

EMQX 4.1.5 is released now, it fixes a bug in MQTT message parser.

## 4.1.4

*Release Date: 2020-08-28*

EMQX 4.1.4 is released now, it mainly includes the following changes:

### emqx

**Bug fixes:**

- Fix the issue of abnormal memory growth caused by the topic metrics feature

  Github PR: [emqx#3680](https://github.com/emqx/emqx/pull/3680)

### emqx-bridge-mqtt

**Enhancements:**

- The clientid configuration item supports `${node}` placeholders to optimize the user experience under the cluster

  Github PR: [emqx-bridge-mqtt#99](https://github.com/emqx/emqx-bridge-mqtt/pull/99)

### emqx-management

**Bug fixes:**

- Fix the issue that the data migration function is not available under Windows

  Github PR: [emqx-management#262](https://github.com/emqx/emqx-management/pull/262)

### emqx-lua-hook

**Bug fixes:**

- Fix the issue that the Username field cannot be obtained

  Github PR: [emqx-lua-hook#115](https://github.com/emqx/emqx-lua-hook/pull/115)

## 4.1.3

*Release Date: 2020-08-04*

EMQX 4.1.3 is released now, it mainly includes the following changes:

### emqx-management

**Bug fixes:**

- Add type checking for the payload field in PUBLISH API

  Github PR: [emqx/emqx-management#250](https://github.com/emqx/emqx-management/pull/250)

### emqx-retainer

**Bug fixes:**

- Fix the issue that the retained message will not be sent when the subscription topic contains both '+' and '#'

  Github PR: [emqx/emqx-retainer#146](https://github.com/emqx/emqx-retainer/pull/146)

## 4.1.2

*Release Date: 2020-07-23*

- Fixes some known issues

## 4.1.1

*Release Date: 2020-07-03*

1. rule_engine adds Pulsar consumer group resources
2. rule_engine add Kafka consumer group resources
3. rule_engine Add data and save to TDengine database
4. rule_engine Add offline message save to MySQL action
5. rule_engine Add offline message save to PostgreSQL action
6. rule_engine Add offline message and save to Cassandra action
7. rule_engine Add offline message and save to MongoDB action
8. rule_engine Add to get subscription relationship from MySQL
9. rule_engine Add to get subscription relationship from PostgreSQL
10. rule_engine Add to get subscription relationship from Cassandra
11. rule_engine Add to get subscription relationship from MongoDB
12. rule_engine Save data to MongoDB Action support message template
13. Fix the bug that the HTTP Publish API cannot support the json format of the payload

## 4.1.0

*Release Date: 2020-06-04*

1. Built-in preview version license, you can start emqx directly without registering on the official website to get the license
2. Modify the license expiration policy, the emqx service will not stop, but the new connection cannot log in
3. Rule engine add MQTT subscription resources
4. Rule engine MQTT message bridge support pool
5. Rule engine MQTT message bridge fixes the cluster cannot use the bug
6. Rule engine Add data and save to ClickHouse database
7. InfluxDB supports http/https connection
8. Enterprise edition multi-language development supports northbound message processing
9. Rule engine Add offline message and save to redis action
10. Rule engine add to get subscription relationship from redis

## 4.0.5

*Release date: 2020-03-17*

EMQX 4.0.5 is now released, which mainly fixed some bugs.

### EMQX

**Bugs fixed:**

- Fix GC strategy

  Github PR: [emqx/emqx#3317](https://github.com/emqx/emqx/pull/3317)
  
- Fixed the issue where the value of the `Maximum-QoS` attribute was set incorrectly

  Github issue: [emqx/emqx#3304](https://github.com/emqx/emqx/issues/3304), [emqx/emqx#3315](https://github.com/emqx/emqx/issues/3315)
  Github PR: [emqx/emqx#3321](https://github.com/emqx/emqx/pull/3321)
  
- Fixed the issue where the CPU usage rate increased abnormally every 15 seconds when EMQX was running in a Docker environment

 Github issue: [emqx/emqx#3274](https://github.com/emqx/emqx/pull/3274)
  Github PR: [emqx/emqx-rel#462](https://github.com/emqx/emqx-rel/pull/462)

- Fix the issue that the node.* configuration item in the configuration file does not take effect

  Github issue: [emqx/emqx#3302](https://github.com/emqx/emqx/pull/3302)
  Github PR: [emqx/emqx-rel#463](https://github.com/emqx/emqx-rel/pull/463)

### emqx-rule-engine (plugin)

**Bugs fixed:**

- Fix the issue that the rule engine does not support Payload as UTF-8 string

  Github issue: [emqx/emqx#3287](https://github.com/emqx/emqx/issues/3287)
  Github PR: [emqx/emqx#3299](https://github.com/emqx/emqx/pull/3299)

### emqx-sn (plugin)

**Bugs fixed:**

- Fix the issue of missing MQTT-SN subscription

  Github issue: [emqx/emqx#3275](https://github.com/emqx/emqx/issues/3275)
  Github PR: [emqx/emqx-sn#156](https://github.com/emqx/emqx-sn/pull/156)

## 4.0.4

*Release Date: 2020-03-06*

EMQX 4.0.4 is now released, which mainly fixed some bugs.

### emqx

**Bugs fixed:**

- Fix the issue that the `acl_deny_action` configuration item does not take effect

    Github issue:
    [emqx/emqx\#3266](https://github.com/emqx/emqx/issues/3266)

    Github PR: [emqx/emqx\#3286](https://github.com/emqx/emqx/pull/3286)

- Fix wrong type of `mountpoint` configuration item

    Github issue:
    [emqx/emqx\#3271](https://github.com/emqx/emqx/issues/3271)

    Github PR: [emqx/emqx\#3272](https://github.com/emqx/emqx/pull/3272)

- Fix the issue that the `peer_cert_as_username` configuration item does not take effect

    Github issue:
    [emqx/emqx\#3281](https://github.com/emqx/emqx/issues/3281)

    Github PR: [emqx/emqx\#3291](https://github.com/emqx/emqx/pull/3291)

- Fix the problem that the error log is still printed even if the connection is closed normally

    Github PR: [emqx/emqx\#3290](https://github.com/emqx/emqx/pull/3290)

### emqx-dashboard (plugin)

**Bugs fixed:**

- Fix the problem that the Dashboard node displays a blank in the drop-down list

    Github issue:
    [emqx/emqx\#3278](https://github.com/emqx/emqx/issues/3278)

    Github PR:
    [emqx/emqx-dashboard\#206](https://github.com/emqx/emqx-dashboard/pull/206)

### emqx-retainer (plugin)

**Bug fixes**

- Improved the behavior for handling retained messages upon reaching the maximum storage limit. Previously, no new retained messages could be stored once the limit was reached. Now, the system allows for new retained messages to replace those of existing topics.

  Github PR: [emqx/emqx-retainer#136](https://github.com/emqx/emqx-retainer/pull/136)

## 4.0.3

*Release Date: 2020-02-21*

EMQX 4.0.3 has now been released. This version mainly includes bug fixes.

### emqx

**Enhancements**

- Added an option to allow clients to bypass authentication plugins for login.

  Github PR: [emqx/emqx#3253](https://github.com/emqx/emqx/pull/3253)

**Bug fixes**

- Fixed an issue where unnecessary error logs were printed under certain race conditions.

  Github PR: emqx/emqx#3246

### emqx-management (plugin)

**Bug fixes:**

- Removed fields and functions no longer in use and fixed issues with abnormal field values.

  Github PR: [emqx/emqx-management#176](https://github.com/emqx/emqx-management/pull/176)

- Fixed an issue in cluster environments where the client list could not be obtained.

  Github PR: [emqx/emqx-management#173](https://github.com/emqx/emqx-management/pull/173)

- Fixed HTTPS listening options.

  Github PR: [emqx/emqx-management#172](https://github.com/emqx/emqx-management/pull/172)

- Fixed the return format of the applications list.

  Github PR: [emqx/emqx-management#169](https://github.com/emqx/emqx-management/pull/169)

## 4.0.2

*Release Date: 2020-02-07*

### emqx

#### Enhancements

- Enhance performance of json encode/decode

    Github PR:

  - [emqx/emqx#3213](https://github.com/emqx/emqx/pull/3213)
  - [emqx/emqx#3230](https://github.com/emqx/emqx/pull/3230)
  - [emqx/emqx#3235](https://github.com/emqx/emqx/pull/3235)
- Compress the generated object code

    Github PR:

  - [emqx/emqx#3214](https://github.com/emqx/emqx/pull/3214)

#### Bug fixes

- Fix the issue that DISCONNECT packet will not be sent in some cases

    Github PR:

  - [emqx/emqx#3208](https://github.com/emqx/emqx/pull/3208)
- Fix the issue that the connection will be closed when broker received the same Packet ID

    Github PR:

  - [emqx/emqx#3233](https://github.com/emqx/emqx/pull/3233)

### emqx-stomp (plugin)

#### Bug fixes

- Fix the issue that the maximum number of connections doesn't take effect

    Github PR:

  - [emqx/emqx-stomp#93](https://github.com/emqx/emqx-stomp/pull/93)

### emqx-auth-redis (plugin)

#### Bug fixes

- Fix the issue that internal module start failed

    Github PR:

  - [emqx/emqx-auth-redis#151](https://github.com/emqx/emqx-auth-redis/pull/151)

## 4.0.1

*Release Date: 2020-01-17*

EMQX 4.0.1 has been released. This version mainly includes bug fixes and performance optimizations.

### emqx

**Enhancements**

- force_shutdown_policy is now off by default

  Github PR: [emqx/emqx#3184](https://github.com/emqx/emqx/pull/3184)

- Support for scheduled global GC with configurable options

  Github PR: [emqx/emqx#3190](https://github.com/emqx/emqx/pull/3190)

- Optimized the default configuration of `force_gc_policy`

  Github PR: [emqx/emqx#3192](https://github.com/emqx/emqx/pull/3192), [emqx/emqx#3201](https://github.com/emqx/emqx/pull/3201)

- Optimized Erlang VM parameter configuration

  Github PR: [emqx/emqx#3195](https://github.com/emqx/emqx/pull/3195), [emqx/emqx#3197](https://github.com/emqx/emqx/pull/3197)

**Bugs fixes:**

- Fixed the issue of the blacklist feature malfunctioning due to the use of incorrect units

  Github PR: [emqx/emqx#3188](https://github.com/emqx/emqx/pull/3188)

- Fixed the handling of the `Retain As Publish` flag and maintained the `Retain` flag value in bridge mode

  Github PR: [emqx/emqx#3189](https://github.com/emqx/emqx/pull/3189)

- Fixed the issue with not being able to use multiple Websocket listening ports

  Github PR: [emqx/emqx#3196](https://github.com/emqx/emqx/pull/3196)

- Fixed the issue where EMQX might not send a DISCONNECT message during session takeover

  Github PR: [emqx/emqx#3208](https://github.com/emqx/emqx/pull/3208)

### emqx-rule-engine

**Enhancement:**

- Provided more SQL functions for operating on arrays

  Github PR: [emqx/emqx-rule-engine#136](https://github.com/emqx/emqx-rule-engine/pull/136)

- Reduced performance impact when no rules are configured

  Github PR: [emqx/emqx-rule-engine#138](https://github.com/emqx/emqx-rule-engine/pull/138)

### emqx-web-hook

**Bug fix:**

- Fixed a crash caused by parameter mismatch

  Github PR: [emqx/emqx-web-hook#167](https://github.com/emqx/emqx-web-hook/pull/167)

## 4.0.0

*Release Date: 2020-01-10*

### Introduction

EMQ X 4.0.0 is a major release.

In this version we significantly improved the throughput of the broker by refactoring the session and channel, improved the extensibility and monitorability by adding more hooks and counters, redesigned rule-engine SQL to filtering messages/events mainly by topics. And also lots of improvements in REST APIs, authentication plugins, and the MQTT client.

### The Broker

- Improved the throughput of the broker:

    The session process is removed. Now all the logics about session and connection are put into a single process. This significantly improves the throughput of the broker. **In one of our benchmarks, we've achieved throughput max to 1 million TPS of QoS0 messages on a single node with 16 CPU cores. And another test shows emqx is able to handle 2 million concurrent connections on a single node without any problem using only about 17G memory**. See the benchmark reports of emqx v4.0.0 for more information.

- Optimized handling of MQTT packets:

    The handling of MQTT packets is changed a lot to make a cleaner code base. See the module emqx\_channel for more infomation.

- Improved the metrics:

    We've renamed some counters and also added more counters:

  - client.connect
  - client.connack
  - client.connected
  - client.authenticate
  - client.check\_acl
  - client.subscribe
  - client.unsubscribe
  - client.disconnected
  - session.created
  - session.resumed
  - session.takeovered
  - session.discarded
  - session.terminated
- Improved the hooks:

    We've modified parameters of some hooks and also added more hook-points:

  - client.connect: MQTT CONNECT Packet Received
  - client.connack: MQTT CONNACK Packet Sent
  - client.connected: The MQTT Client is connected
  - client.disconnected: The MQTT Client is disconnected
  - client.authenticate: Authenticate the MQTT Client
  - client.check\_acl: Check Pub/Sub ACL
  - client.subscribe: MQTT SUBSCRIBE Packet Received
  - client.unsubscribe: MQTT UNSUBSCRIBE Packet Received
  - session.created: A new session is created
  - session.subscribed: After session subscribed a topic
  - session.unsubscribed: After session unsubscribed a topic
  - session.resumed: A session is resumed
  - session.takeovered: A session is takeovered
  - session.discarded: A session is discarded
  - session.terminated: A session is terminated
  - message.publish: A message is published
  - message.delivered: A message is delivered
  - message.acked: A messaeg is acked
  - message.dropped: A message is dropped due to no subscribers
- Fixed the issue that failure of SSL handshake would crash the process:

    To defend the process crash and give a readable error log message if SSL handshake failed.

- Fixed the issue that `max_subscriptions` not working:

    Fixed the issue that the `zone.external.max_subscriptions` in emqx.conf not working. See [emqx/emqx#2908](https://github.com/emqx/emqx/issues/2908) for more information.

- Fixed message out-of-order issues when forwarding across clusters:

    The inter-node messages are sent via multiple RPC channels, and the strategy of choosing the channels is `random` by default. This causes the messages of the same topic out-of-order after being sent to the other node. We changed the default strategy to hashed by topic in this fix.

- Fixed the issue that REST API and CLI cannot get multiple routes for a topic:

    See [emqx/emqx-management#150](https://github.com/emqx/emqx-management/pull/150) for more information.

### REST API

- Supported IPv6 in REST APIs:

    IPv6 is now supported in all REST APIs.

- The default listening port for the HTTP API server is changed from 8080 to 8081:

    The old default port of management APIs 8080 is easily conflicted with other services running on the same node. We changed it defaults to 8081.

- Redesgin the APIs for sessions and connections:

    The session in emqx is now a concept part of the clients. `connections` APIs are changed to `clients` APIs, and the new APIs support all the old features was in session APIs.

- Support returning the real topic of shared subscription in the subscriptions API:

    Now the shared subscriptions are shown in the form of '$shared//topic'.

- Support configuring the default AppID and AppSecret:

    Now default AppID and AppSecret can be configured in etc/emqx\_management.conf.

- The HTTP API for publishing message now supports base64 encoded payload:

    Some users may want to publish binary message over HTTP APIs. From this feature they can do that by sending a base64 encoded payload.

- Fix the issue that encoded URI isn't handled correctly:

    The API for deleting banned clients was not handling the percent encoded URL before this fix.

### Authentication Plugins

- Support defining HTTP request headers in config files.

- Support configuring the default clientids and usernames in config files:

    This feature was removed from emqx v3.0, and is added again now.

### MQTT Client ([emqtt](https://github.com/emqx/emqtt))

- emqtt provides command line interfaces for publishing and subscribing.

### Rule Engine ([emqx-rule-engine](https://github.com/emqx/emqx-rule-engine))

- Redesigned the SQL for rule engine:

    SQL for rule-engine is changed a little bit in its `FROM` clause. The old syntax looks like:

    `SELECT * FROM "message.publish"`

    But now it is changed to:

    `SELECT * FROM "t/#"`

    So it is now filtering messages/events mainly by topics.

    This change stops rule engine from processing the `SELECT` clause if the topic is not matched, so improved the performance.
