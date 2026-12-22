---
description: "EMQX provides schema validation, message transformation, and payload codecs to check and process MQTT data before delivery or integration with external systems."
---

# Validate and Transform MQTT Data

EMQX provides schema validation, message transformation, and payload codecs to check and process MQTT data before delivery or integration with external systems.

In Dashboard, **Smart Data Hub** contains **Schema Registry**, **Schema Validation**, and **Message Transform**.

| Your goal | Use | Effect |
| --- | --- | --- |
| Reject payloads that do not match a schema or condition | [Schema Validation](schema-validation.md) | Applies to publications on configured topic filters; failure handling can drop a message or disconnect its publisher. |
| Change a payload, topic, QoS, retain flag, or user property before routing | [Message Transformation](message-transformation.md) | Changes the publication before subsequent rule processing and subscriber delivery. |
| Decode or encode a structured payload | [Schema Registry](schema-registry.md) | Stores schemas for validation, encoding, and decoding. Also supports Avro schemas from an [external Confluent registry](schema-registry.md#external-schema-registry). |
| Filter or reshape the data delivered by a rule action | [Rule SQL](rule-get-started.md) | Produces action results; a filter does not reject the original MQTT publication. |

If your deployment explicitly configures `EMQX_FEATURES`, enable the features required by your task: `schema_validation`, `message_transformation`, or `data_integration` for rule processing. Their dependencies are enabled automatically. The default `FULL` preset requires no additional configuration. See [Feature Gates](../../get-started/deploy/feature-gates.md).

## Processing Order

For an authorized publication, EMQX runs matching validators first, then matching transformations, followed by rule processing and subscriber delivery. A validation or transformation failure can stop the message, depending on the configured failure action.

Validation checks the incoming payload before any transformations run. Validation conditions therefore need to match the data format sent by the publisher. Multiple transformations run in their configured order.

## Payload Formats and Processing Examples

- [JSON Schema](schema-registry-example-json.md): filter rule input by checking it against a registered schema.
- [Avro](schema-registry-example-avro.md): convert between binary records and JSON.
- [Protobuf](schema-registry-example-protobuf.md): convert a named message type between binary and JSON.
- [Sparkplug B](sparkplug.md): decode metrics and resolve metric aliases.
- [Custom HTTP codec](schema-registry-example-external-http.md): delegate conversion to a service you operate.
- [jq](rule-sql-jq.md): iterate over, split, or filter JSON data in rule SQL.
