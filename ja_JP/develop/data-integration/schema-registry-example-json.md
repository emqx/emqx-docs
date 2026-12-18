---
description: "Republish only JSON arrays that contain exactly two integers. This rule filters the action's input; it does not reject the original MQTT message. Use Schema Validation to reject an invalid publication before routing."
---

# Filter a Rule with JSON Schema

Republish only JSON arrays that contain exactly two integers. This rule filters the action's input; it does not reject the original MQTT message. Use [Schema Validation](schema-validation.md) to reject an invalid publication before routing.

## Before You Begin

Use EMQX Enterprise 6.0.4 or later for this draft 2020-12 example, a Dashboard account that can manage schemas and rules, and [MQTTX CLI](https://mqttx.app/cli). Commands use a local test broker at `127.0.0.1:1883`; adapt the endpoint and security settings for your deployment.

<a id="1-register-the-schema"></a>

## Register the Schema

Open **Smart Data Hub -> Schema Registry -> Internal -> Create**. Name the schema `json_array`, choose **JSON Schema**, and enter:

```json
{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "type": "array",
  "prefixItems": [
    {"type": "integer"},
    {"$ref": "#/prefixItems/0"}
  ],
  "minItems": 2,
  "maxItems": 2
}
```

Click **Create**. `prefixItems` describes each array position; the local reference applies the same integer check to the second value. `minItems` and `maxItems` require exactly two values.

<a id="2-attach-the-schema-check-to-a-rule"></a>

## Attach the Schema Check to a Rule

Open **Integration -> Rules -> Create**. Name the rule `validate_json_array` and enter:

```sql
SELECT *
FROM "t/json"
WHERE schema_check('json_array', payload)
```

Add **Republish** with topic `validated/json`, payload `${payload}`, QoS `0`, retain `false`, and Direct Dispatch enabled. Save the rule. A `false` schema-check result prevents the action from running for that input.

## Verify Matching and Nonmatching Payloads

First, verify the SQL in Dashboard:

1. Open `validate_json_array`, enable **Try It Out**, and choose **SQL** as the test target.
2. Select **Message Publish** as the data source. Set **Topic** to `t/json` and **Payload** to `[1, 2]`, then click **Run Test**. The **Output Result** should contain the input payload.
3. Repeat with `[1, "two"]`. The SQL test should report `SQL Not Match`.

Next, verify delivery with MQTT clients. In terminal A, subscribe and wait for confirmation:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i json-schema-sub -t validated/json
```

In terminal B, publish valid data:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i json-schema-pub -t t/json -m '[1, 2]'
```

Terminal A should receive `[1, 2]` on `validated/json`. Next, publish a value that fails the second integer check:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i json-schema-pub -t t/json -m '[1, "two"]'
```

The rule skips **Republish** for this input, so the subscriber on `validated/json` should receive no message. Normal MQTT delivery to subscribers on `t/json` can still occur. Publish `[3, 4]` to `t/json` and confirm receipt on `validated/json` to show the subscriber is still working.

## Supported JSON Schema Drafts

From EMQX 6.0.4, Schema Registry supports draft-03, draft-04, draft-06, draft 2019-09, and draft 2020-12. `$schema` selects the draft. When omitted, the default is draft-06.

| Draft | Limitations |
| --- | --- |
| 2019-09 | `$recursiveRef` and remote schema references are unsupported. |
| 2020-12 | `$dynamicRef` and remote schema references are unsupported. |

Unsupported keywords produce validation errors rather than being silently ignored. Use the supported subset for the chosen draft.

## If a Valid Payload Is Filtered

Confirm that the first argument to `schema_check()` matches the registered schema name, the rule's input is `t/json`, and the payload is a JSON array of exactly two integers. A string containing an array, or an array of three values, is a different input. Inspect **Try It Out** for parsing or unsupported-keyword errors.

## Clean Up

Stop the subscriber. In **Integration → Rules**, disable `validate_json_array` to keep its configuration, or delete it when you are done with the example. Before deleting `json_array`, confirm that no rules or validators still reference it, including any sample rule you kept.
