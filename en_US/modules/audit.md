# Audit Log

The Audit Log feature can record critical operations on the EMQX cluster to meet enterprise compliance and data security requirements. You can refer to the [Audit Log](../advanced/audit-log.md) for usage instructions. You can add the audit log module and configure the feature on the Dashboard modules page. This page introduces how to add the audit log module in Dashboard.

## Add Audit Log Module

1. Click **Modules** from the left navigation menu on the Dashboard.
2. Click the **Add Module** button on the page.
3. On the module select page, click the **Local Modules** tab.
4. Navigate to **Audit Log** and click **Select**.
5. Configure the following options for the audit log module.
   - **Node max log entries**: The upper limit of stored log entries, with a default value of `5000`. Once the number of stored log entries reaches this limit, the earliest recorded log entry on that node is automatically deleted to make room for new log entries. This helps control the number of logs per node to prevent excessive resource consumption that could impact performance.
   - **Ignore high frequency events**: Before e4.4.39, this setting defaults to `true`. Set it to `false` on those versions to record high-frequency events. Starting with e4.4.39, this setting no longer applies. See [Collect and Monitor Audit Logs](../advanced/audit-log.md#collect-and-monitor-audit-logs).
   - **max request body bytes to record** (`request_body_max`): Available starting with e4.4.39. Defaults to `64KB` (64 KiB). See [Enable and Configure Audit Log](../advanced/audit-log.md#enable-and-configure-audit-log) for how this limit affects recorded request bodies.

6. Click **Add** to add the module. You will see the audit log appear on the modules page.

   ![audit_log](./assets/audit_log.png)
