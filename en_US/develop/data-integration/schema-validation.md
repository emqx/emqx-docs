---
description: "Create a validator that allows JSON messages only when temp is an integer of at least 101. Verify one valid message at a subscriber and one invalid message in the validator's failure metrics and logs."
---

# Reject Messages That Fail Validation

Create a validator that allows JSON messages only when `temp` is an integer of at least 101. Verify one valid message at a subscriber and one invalid message in the validator's failure metrics and logs.

## Before You Begin

Use a test EMQX Enterprise deployment, Dashboard access to **Smart Data Hub**, and [MQTTX CLI](https://mqttx.app/cli). The commands connect to `127.0.0.1:1883`; adapt the broker address and security settings for your deployment.

The validator acts on original publications. Scope it to the sample topic `emqx/validation/temperature` so it does not interrupt existing traffic. Use [a rule with `schema_check`](schema-registry-example-json.md) if you only want to filter an action's input while leaving normal MQTT delivery intact.

<a id="1-register-the-input-schema"></a>

## Register the Input Schema

Open **Smart Data Hub -> Schema Registry -> Internal -> Create**. Set the name to `temperature_schema`, type to **JSON Schema**, and schema to:

```json
{
  "$schema": "http://json-schema.org/draft-06/schema#",
  "type": "object",
  "properties": {
    "id": {"type": "string"},
    "temp": {"type": "integer", "minimum": 101}
  },
  "required": ["id", "temp"]
}
```

Click **Create**. For other supported drafts and their limitations, see [JSON Schema support](schema-registry-example-json.md#supported-json-schema-drafts).

<a id="2-apply-the-validator-to-the-sample-topic"></a>

## Apply the Validator to the Sample Topic

Open **Smart Data Hub -> Schema Validation -> Create** and set:

| Setting | Value |
| --- | --- |
| Name | `temperature_validator` |
| Message Source Topic | `emqx/validation/temperature` |
| Validation Strategy | **All Pass** |
| Validation List | **JSON Schema**, then `temperature_schema` |
| Action After Failure | **Drop Message** |
| Output Logs | Enabled |
| Logs Level | `warning` |

You can add an optional **Note** to identify the validator in the Dashboard.

Create the validator and confirm it is enabled. A validator can match several topics or topic filters. Within one validator, **All Pass** requires every check to pass; **Any Pass** stops and succeeds when a check passes. Checks may use JSON Schema, Avro, Protobuf, or rule-engine SQL.

<a id="3-verify-accepted-and-rejected-data"></a>

## Verify Accepted and Rejected Data

Start the subscriber in terminal A and wait for the subscription confirmation:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-sub -t emqx/validation/temperature
```

Publish valid data from terminal B:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-pub -t emqx/validation/temperature -m '{"id":"validation-001","temp":102}'
```

The subscriber should receive `validation-001` with `temp` equal to `102`. The validator's **Success** count should increase.

Publish an invalid value:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-pub -t emqx/validation/temperature -m '{"id":"validation-002","temp":100}'
```

The subscriber should not receive `validation-002`. Confirm that **Failed** increases and the log identifies `temperature_validator`, `validation_failed`, and action `drop`. Send another valid message with ID `validation-003` and confirm receipt to rule out a disconnected subscriber.

## Processing and Failure Behavior

Publish authorization runs first, then matching validators check the input. A successfully validated message continues to transformation, rule processing, and subscriber delivery.

| Failure action | Effect |
| --- | --- |
| **Drop Message** | Stops and discards the publication. |
| **Disconnect and Drop Message** | Discards the publication and disconnects the publisher. |
| **Ignore** | Does not reject the publication because of this failure. |

For MQTT 5.0, a rejected QoS 1 publication can report reason code 131 (`Implementation Specific Error`) in PUBACK; QoS 2 uses PUBREC. QoS 0 has no publication acknowledgment. Check subscriber delivery and validation logs instead of treating a successful client send as validation success.

Set the failure log level to `warning` for this example. In configuration files and API requests, specify the validation strategy explicitly. If you omit `log_failure.level`, the configuration schema defaults to `info`. Set it to `none` to disable failure logging. The `$events/schema_validation/failed` rule event can send failure information to another topic or external system. Avoid routing a failure message back into the same validation path unintentionally.

## Diagnose and Monitor

| Observation | Check |
| --- | --- |
| Both test messages reach the subscriber | Check that the validator is enabled, topic matches, and failure action is **Drop Message**, not **Ignore**. |
| Both messages fail | Confirm the selected schema and that `temp` is a JSON integer, not a quoted string. |
| No validator counts change | Confirm the broker, topic, and enabled state before checking schema details. |
| Failure appears only after adding another validator | Review validator order and every matching topic filter. |

Click the validator name for **Total**, **Success**, **Failed**, current rate, five-minute rate, and historical maximum. Counters are resettable. Prometheus exposes these metrics at `/prometheus/schema_validation`.

## Change or Remove the Validator

Use **Settings** to edit it, its enable switch to suspend it, or **More** to reorder or delete it. For cleanup, stop the subscriber, disable/delete `temperature_validator`, then remove `temperature_schema` only after confirming nothing else uses it.

For file-based configuration, use the [`schema_validation` configuration reference](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/). For the `/schema_validations` management operations, use the [REST API reference](https://docs.emqx.com/en/enterprise/v@EE_MINOR_VERSION@/admin/api-docs.html).
