---
description: "Create and test an EMQX rule that filters MQTT messages and republishes selected fields to another topic."
---

# Filter and Republish MQTT Messages

Create a rule that selects temperature readings above 30 and republishes the selected fields to `emqx/integration/alerts`. Subscribe before publishing, then compare the message you receive with the input.

## Before You Begin

- Use a running EMQX Enterprise deployment and an EMQX Dashboard account that can manage rules.
- Install [MQTTX CLI](https://mqttx.app/cli). The commands use a local broker at `127.0.0.1:1883`; use your deployment's host, port, TLS, and credentials if different.
- Use a test deployment without other rules on these sample topics. The example assumes a global rule; [namespace behavior](rules.md#namespace-behavior) can change the output topic.

<a id="1-select-and-filter-fields"></a>

## Select and Filter Fields

In EMQX Dashboard, open **Integration** -> **Rules** -> **Create**. Set **Rule ID** to `temperature_alert` and enter the following statement in **SQL Editor**:

```sql
SELECT
  payload.id AS id,
  payload.device_id AS device_id,
  payload.temperature AS temperature
FROM "emqx/integration/temperature"
WHERE payload.temperature > 30
```

The MQTT payload must be JSON. For another format, [decode it first](schema-registry.md).

For other statements, use **SQL Examples** below the editor or see [SQL Syntax](rule-sql-syntax.md).

### Generate SQL From a Description

[Optional] The SQL Generator is available from EMQX 5.10.0 and enabled by default. Toggle it through Dashboard **Settings**. On the rule editor, click **SQL Generator** and provide a **Task Description**; optionally include **Related Topics**, **Input Example (JSON)**, and **Output Example (JSON)**.

Include representative input and expected output examples to help the generator infer the fields and result structure. You can edit the generated SQL in the preview before applying it, and again in the SQL Editor.

For this task, describe: “Select `id`, `device_id`, and `temperature` from the JSON payload on `emqx/integration/temperature`, only when temperature is greater than 30.” Click **Generate**, inspect the result, then **Apply SQL** or return with **Back to Form**. Test generated SQL with both matching and nonmatching input before attaching actions.

### Test the SQL Before Adding an Action

Turn on **Try It Out**, choose **SQL** as the test target, select **Message Publish** as the data source, and set **Topic** to `emqx/integration/temperature`. Use this payload:

```json
{"id":"rule-001","device_id":"sensor-01","temperature":32.5,"unit":"C"}
```

The test panel pre-fills fields for the selected data source, such as **Client ID**, **Username**, **Topic**, **QoS**, and **Payload** for **Message Publish**. If you adapt the SQL, update any pre-filled fields that the rule uses.

Click **Run Test**. The **Output Result** should contain:

```json
{"id":"rule-001","device_id":"sensor-01","temperature":32.5}
```

The SQL result omits `unit` because the query selects only `id`, `device_id`, and `temperature`. Repeat with `temperature` set to `25`. The SQL test should report `SQL Not Match`. Use the subscriber test below to verify delivery of the republished message.

<a id="add-republish-action"></a>

<a id="2-add-a-republish-action"></a>

## Add a Republish Action

::: warning Important Notice
EMQX does not perform an authorization check on messages published by the Republish action. The action can publish to topics outside the original client’s publish permissions. Use a fixed target topic, or use a fixed prefix and restrict the suffix that template variables can produce. The original publisher can control values such as its client ID and message payload. Avoid using these values directly as the target topic.
:::

Click **Add Action**, set **Type of Action** to **Republish**, and enter:

| Field | Value |
| --- | --- |
| Topic | `emqx/integration/alerts` |
| QoS | `0` |
| Retain | `false` |
| Payload | `${.}` |
| Direct Dispatch | `true` |

`${.}` renders the whole SQL result. Use `${temperature}` to reference just the `temperature` field. To republish the original MQTT payload unchanged, include `payload` in the SQL output and set **Payload** to `${payload}`.

Set **Direct Dispatch** to `true` to deliver the republished message without triggering rules that match publications on the output topic. Direct dispatch also skips schema validation and message transformation for the republished message. Rules that match message delivery events can still run. Click **Add**, then **Save** to save the rule.

Republishing leaves the original MQTT publication intact. A subscriber to `emqx/integration/temperature` still receives the original message. To reject an invalid original publication, use [Schema Validation](schema-validation.md).

### Republish Chains and Loop Protection <Badge type="tip" text="6.3.4+" />

A Republish chain forms when a rule republishes a message and, while that action is still running, another rule republishes the resulting message. EMQX skips a nested Republish action if the same rule already has a Republish action in progress in that chain. The maximum depth is five rule Republish actions, including the initial action. EMQX skips a Republish action that would exceed this depth. Once an action finishes, it no longer counts toward the depth limit. A Sink's fallback Republish action does not count toward this limit.

EMQX counts actions skipped by these checks in the rule's `actions.discarded` metric. The rule's other actions still run. If a republished message does not reach a downstream topic, [check the rule's action metrics](manage-rules.md#inspect-execution).

<a id="mqtt-50-properties"></a>

### MQTT 5.0 Properties

[Optional] The Republish action can set these properties when **MQTT 5.0 Message Properties** is enabled:

| Property | Purpose |
| --- | --- |
| Payload Format Indicator | `false` for unspecified bytes; `true` for UTF-8 character data. |
| Message Expiry Interval | Maximum lifetime in seconds for delivery. |
| Content Type | Payload media type, such as `application/json`. |
| Response Topic | Topic a responding application should use. |
| Correlation Data | Value an application can use to match a response to its request. |

### Namespace Behavior

The example uses a global rule. For a rule in a namespace, the namespace can affect both triggering and the Republish output topic. See [Namespace Behavior](rules.md#namespace-behavior) before adapting the example.

## Other Action Settings

This example uses Republish. For another output, choose the action that matches your goal.

### Add Console Output Action

Use **Console Output** only while debugging to inspect selected rule results. Continuous output can affect performance. See [Inspect Console Output](manage-rules.md#inspect-console-output) for the output format and where to find it.

### Add Forwarding with Sinks Action

Choose a Sink action and select or create its Connector. Follow the [integration guide](data-bridges.md) for the target system's mapping, delivery behavior, and receiver-side check.

<a id="test-the-rule"></a>

<a id="verify-the-result"></a>

<a id="3-verify-the-result"></a>

## Verify the Result

In terminal A, subscribe and wait for the subscription confirmation:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-sub -t emqx/integration/alerts
```

In terminal B, publish the matching message:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-001","device_id":"sensor-01","temperature":32.5,"unit":"C"}'
```

Terminal A should receive a JSON payload on `emqx/integration/alerts` containing only `id` (`rule-001`), `device_id` (`sensor-01`), and `temperature` (`32.5`). Check that `unit` is absent. JSON field order may differ.

Now send a below-threshold control:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-002","device_id":"sensor-01","temperature":25}'
```

The subscriber should not receive `rule-002`. Publish a third matching message to confirm the subscriber is still connected:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-003","device_id":"sensor-01","temperature":32.5,"unit":"C"}'
```

Terminal A should receive `rule-003`. Absence of `rule-002` alone is not a reliable filter check.

### Inspect the Whole Rule

[Optional] Use the Dashboard's rule execution trace to inspect SQL and action results. Follow [Trace a Rule Execution](manage-rules.md#trace-a-rule-execution). The trace supplements the subscriber-side verification above; an action result alone does not prove receipt.

## If the Message Does Not Arrive

| Observation | Check |
| --- | --- |
| No matching execution | Confirm the topic, enabled state, namespace, and numeric `temperature` value. |
| SQL failure | Check JSON syntax and the selected field names; run the same payload in the SQL test. |
| Rule succeeds but no received message | Confirm the subscriber was ready first, is connected to the same broker, and is authorized for the output topic. Check namespace prefixes. |
| Additional or repeated messages | Inspect other rules on the same input/output topics and ensure Direct Dispatch is `true` for the sample action. |

## Clean Up

Stop the subscriber with **Ctrl+C**. On **Integration** -> **Rules**, turn off the example rule's **Enable** switch if you want to keep its configuration, or use **More** -> **Delete** to remove `temperature_alert`. Keep rules you still need. None of the sample publications sets the retain flag.

<a id="find-and-maintain-rules"></a>

## Next Steps

- [Manage and troubleshoot rules](manage-rules.md), including statistics and associated Sinks/Sources.
- [Send MQTT messages to an HTTP endpoint](data-bridge-webhook.md).
- [Choose another integration](data-bridges.md).
