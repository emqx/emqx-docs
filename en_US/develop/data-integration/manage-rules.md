---
description: "Inspect rule execution, test SQL changes, and manage EMQX rules with destination-side verification and dependency checks."
---

# Inspect, Change, and Troubleshoot Rules

Find a rule, inspect its processing and Action metrics, and make a controlled change. To build your first rule, start with [Create a rule](rule-get-started.md).

Use the correct namespace and an account with Data Integration permissions. Changes to an active rule affect live data processing; capture its SQL and Action configuration before editing it.

## Find the Rule

Open **Integration -> Rules**. Search by rule ID, input topic or wildcard, enabled state, note, or associated actions and sources. ID and note support fuzzy search; topic search supports wildcard matching.

The list shows the rule ID, input sources, note, enabled state, and creation time. Open the rule ID for metrics, use **Settings** to edit it, or use **More** to duplicate or delete it. You can also create a rule from a Connector's **Create Rule** action. You can also [view and edit the same rule in Flow Designer](../flow-designer/introduction.md#understand-and-edit-the-graph).

## Inspect Execution

| Observation | Interpretation / next check |
| --- | --- |
| No matching events | Check SQL `FROM`, namespace, event/topic spelling, and whether the input arrives. |
| Matched but not passed | Check `WHERE` conditions and field conversion. |
| Rule failures | Inspect SQL expressions, missing fields, and runtime logs. |
| Action failures or growing queues | Check the Connector, credentials, downstream errors, buffers, and retry policy. See [Metrics and Health](delivery.md#metrics-and-health) for queue, retry, and drop counters. |
| Rule or Action reports success | Verify the actual receiver or downstream record for the expected unique payload. |

Refresh metrics over a known test interval. Rule metrics, Action acknowledgement, and business-system consumption describe different stages; do not infer end-to-end delivery from a rule match count.

Changing an action or redefining its data source resets the rule's statistics.

## Trace a Rule Execution

Use **Rule** mode to trace SQL and action execution for a saved rule. Simulated input in this mode can execute the configured actions, including republishing to MQTT topics or writing to external systems. Use the [SQL test](#edit-and-test-sql) to check SQL output without running actions.

1. Save the rule, turn on **Try It Out**, select **Rule**, and click **Start Test**.
2. Trigger the rule in one of two ways:
   - **Client data**: Keep the page open and use a client to trigger an event that matches the rule's `FROM` clause.
   - **Simulated data**: Click **Input Simulated Data**, select the data source that matches the rule's `FROM` clause, and fill in the event fields. For an MQTT publication, enter a concrete topic that matches the filter. Click **Submit Test**.

Select an execution record on the left to inspect the message or event and the SQL result. Expand an action on the right to see its result and logs. If SQL or an action fails, the record is marked failed. An action result is an intermediate check; confirm receipt at the destination as well.

Click **Stop Test** when you finish inspecting execution records.

### Inspect Console Output

Use **Console Output** only while debugging. It prints the selected result (`Action Data`), the rule ID, and execution context (`Envs`); the context is not a list of operating-system environment variables.

Docker foreground or console mode writes output to the console. For a systemd deployment, inspect the service journal. Remove this action after debugging because logging every message can affect performance.

```text
[rule action] rule_id1
    Action Data: #{key1 => val1}
    Envs: #{key1 => val1, key2 => val2}
```

## Edit and Test SQL

1. Open the rule's **Settings** and record its current SQL and output configuration.
2. Edit the SQL. The MQTT `FROM` value is a topic filter, not a literal topic to publish to. For example:

```sql
SELECT payload, topic, clientid
FROM "operations/example/#"
WHERE payload.kind = 'sample'
```

3. Enable **Try It Out**, choose **SQL** as the test target and the matching data source, enter representative test data, and select **Run Test**. For this example, choose **Message Publish**, set **Topic** to `operations/example/device1`, and set **Payload** to `{"kind":"sample"}`. Repeat with `{"kind":"other"}` to check that the input does not match.
4. Inspect **Output Result**, including missing or malformed fields and the case that should not pass.
5. Review the Action outputs, save the intended change, and run a scoped end-to-end test with a unique payload.

If the test reports **SQL Not Match** (HTTP `412`), check that the selected event source or MQTT publication topic matches `FROM`, then check that the input satisfies `WHERE`, if present. Use the end-to-end test to verify downstream delivery.

### Choose the Correct Event Source

| Event | SQL source |
| --- | --- |
| MQTT publication | A topic filter such as `operations/example/#`. |
| Delivered / acknowledged / dropped message | `$events/message/delivered`, `$events/message/acked`, `$events/message/dropped`. |
| Connected / disconnected / CONNACK | `$events/client/connected`, `$events/client/disconnected`, `$events/client/connack`. |
| Authentication / authorization complete | `$events/auth/check_authn_complete`, `$events/auth/check_authz_complete`. |
| Subscribed / unsubscribed | `$events/session/subscribed`, `$events/session/unsubscribed`. |

Use the matching event schema from [events and fields](rule-sql-events-and-fields.md). SQL can read multiple sources when the statement and data fields support them. See [syntax](rule-sql-syntax.md) and [functions](rule-sql-builtin-functions.md) for expressions.

## Change Outputs

In **Action Outputs**, add the required Action: a built-in Action such as republish/console output or a supported Sink Action for an external destination. A Source supplies incoming data and is not interchangeable with an output Action. For a Sink, find the guide for your destination under [Choose an Integration](data-bridges.md#choose-an-integration) and follow it to configure and test the Connector.

Use console output only with data appropriate for your logs. Verify republish Actions at a subscriber and external Actions at the destination. Check failure behavior and duplicate handling before changing a production route.

## Enable, Disable, Duplicate, or Delete

Disabling a rule stops it from processing new matching events through that rule. It does not recall data already delivered or undo queued downstream work. Duplicating an enabled rule can produce duplicate output if both rules match the same input; choose state and filters deliberately.

Before deletion, preserve the definition and identify any shared Connectors or Actions. After a change, verify intended input, rule metrics, Action status, and downstream results. Restore the saved definition if needed, while accounting for data already emitted during the change window.

## Manage Associated Sinks and Sources

The **Actions (Sink)** and **Sources** tabs list connection and enabled states, associated rules, and creation/modification times. **View Rules** shows dependent rules. Enable, disable, reconnect, or edit an item through its row; **More** provides deletion and rule creation. Filter by name, connection status, or enabled state. Click a column header’s sort control to change the order. Open the item by name to view its statistics and rate metrics. Review dependencies before removing a shared Sink, Source, or Connector.
