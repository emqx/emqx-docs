---
description: "Change an incoming message's payload, topic, QoS, retain flag, or user properties before rule processing and subscriber delivery. This example copies a JSON payload field into a new field and verifies the modified publication at a subscriber."
---

# Transform Messages Before Routing

Change an incoming message's payload, topic, QoS, retain flag, or user properties before rule processing and subscriber delivery. This example copies a JSON payload field into a new field and verifies the modified publication at a subscriber.

Use [rule SQL](rule-get-started.md) when you only need to transform a rule action's output.

## Before You Begin

Use a test EMQX Enterprise deployment, a Dashboard account that can manage **Smart Data Hub**, and [MQTTX CLI](https://mqttx.app/cli). Commands use `127.0.0.1:1883`; adapt the connection and security settings to your deployment.

Use the test topic `emqx/transform/temperature` and check that existing validators and transformations will not interfere with this example.

<a id="1-configure-a-json-transformation"></a>

## Configure a JSON Transformation

This example adds a `temperature_c` field for downstream applications while keeping the device's original `temp` field. A payload containing `{"temp":23}` becomes `{"temp":23,"temperature_c":23}`.

Open **Smart Data Hub -> Message Transform -> Create** and set:

| Field | Value | Description |
| --- | --- | --- |
| **Name** | `copy_temperature` | Identifies this transformation in the Dashboard list. |
| **Message Source Topic** | `emqx/transform/temperature` | Applies this transformation to messages published on this topic. |
| **Source Format** | **JSON** | Decodes the incoming JSON payload so its fields can be read and modified. |
| **Target Format** | **JSON** | Encodes the modified payload as JSON. |
| **Properties** | `payload.temperature_c` | Specifies the field to write. |
| **Target Value** | `payload.temp` | Reads the value to write from the incoming `temp` field. |
| **Action After Failure** | **Drop Message** | Discards the message if the transformation fails. |
| **Output Logs** | Enabled | Records a log entry when the transformation fails. |
| **Logs Level** | `warning` | Sets the severity of transformation failure logs. |

A transformation can match multiple topics or topic filters. For this example, use only `emqx/transform/temperature`.

<a id="2-preview-with-sample-data"></a>

## Preview with Sample Data

Click **Preview**. In the incoming-message context, set **Topic** to `emqx/transform/temperature`, **QoS** to `0`, and **Retain** to `false`. Enter this payload:

```json
{"id":"transform-001","temp":23}
```

If an expression uses publisher metadata, also set the username or client ID in the preview context.

Click **Execute Transformation**. Check that the output payload contains:

```json
{"id":"transform-001","temp":23,"temperature_c":23}
```

![Message Transformation Preview showing the input JSON and the result with temperature_c set to 23](./assets/message-transform-preview.jpg)

Create the transformation and confirm it is enabled. Preview checks the supplied context; verify a real publication next.

<a id="3-verify-delivery"></a>

## Verify Delivery

In terminal A, subscribe and wait for the subscription confirmation:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-sub -t emqx/transform/temperature
```

In terminal B, publish the input:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m '{"id":"transform-001","temp":23}'
```

Confirm that terminal A receives `transform-001` with `temp` and `temperature_c` both equal to `23`. JSON field order can differ.

To exercise the JSON decoder's failure path, publish invalid JSON:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m 'not-json-transform-002'
```

With **Drop Message**, the subscriber should not receive it. Confirm the transformation's **Failed** count and failure log increase. Then publish another valid message to confirm the subscriber remains connected:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m '{"id":"transform-003","temp":23}'
```

Terminal A should receive `transform-003` with `temp` and `temperature_c` both equal to `23`.

## How Multiple Transformations Work

When several transformations match a message, EMQX runs them in their configured order.

1. Check publish authorization and apply matching [Schema Validation](schema-validation.md).
2. Apply matching transformations.
3. Process the resulting message through rules and route it to subscribers.

Two details matter when configuring a sequence of transformations.

- **Topic matching happens once.** EMQX selects the transformations using the incoming topic. If a message arrives on `t` and a transformation changes its topic to `acme/t`, the remaining transformations selected for `t` still run. They process the updated message, including its new topic. Transformations that match only `acme/t` are not added to this sequence.
- **Decoded data can pass between transformations.** A transformation can decode the payload into fields that later transformations read or modify. Once the payload has been decoded, set **Source Format** to **None** in subsequent transformations to reuse that data. Keep **Target Format** as **None** while passing decoded data to the next transformation. In the last transformation, choose an encoder such as **JSON** to produce the bytes sent to subscribers. If the payload is already bytes, no additional encoding is needed.

## Supported Payload Formats

Select **Source Format** to decode the incoming payload and **Target Format** to encode the result. The available formats have the following requirements.

| Source/target format | Requirement |
| --- | --- |
| None | Leaves payload decoding/encoding to other stages. |
| JSON | Uses JSON decoding/encoding. |
| Avro | Requires a registered Avro schema. |
| Protobuf | Requires a registered Protobuf schema and message type. |
| Custom (External HTTP) | Requires a registered custom HTTP codec and a reachable service. |

See [Schema Registry](schema-registry.md) to create codecs.

## Property Operations

Each operation writes a value to a message property. **Properties** selects the destination, and **Target Value** specifies the value or expression to write.

| Destination | Behavior |
| --- | --- |
| `payload` | Replaces the complete payload. |
| `payload.x.y` | Sets a nested field in a structured payload. |
| `topic` | Changes the MQTT topic used by subsequent processing. |
| `qos` | Sets the message QoS. |
| `retain` | Sets the retain flag. |
| `user_property.key` | Sets one MQTT User Property; specify exactly one key under `user_property`. |

A target value may copy a field such as `payload.temp`, `topic`, `qos`, or `retain`, or evaluate a [Variform expression](../../guides/configuration/configuration.md#variform-expressions). Variform and rule SQL are separate expression contexts; use the syntax documented for the transformation field.

## Failure Handling

If decoding, a property operation, or encoding fails, **Action After Failure** determines whether EMQX continues processing or rejects the message.

| Action After Failure | Effect |
| --- | --- |
| **Drop Message** | Stops and discards the publication. |
| **Disconnect and Drop Message** | Discards the publication and disconnects the publisher. |
| **Ignore** | Keeps the message as it was before the failed transformation and continues to the next matching transformation. Changes from earlier successful transformations are retained. |

For MQTT 5.0, a rejected QoS 1 publication can report reason code 131 (`Implementation Specific Error`) in PUBACK; QoS 2 uses PUBREC. QoS 0 has no publication acknowledgment. Do not use a client's send result as the only success check.

Failure logs are enabled by default at level `warning`. Use the `$events/message_transformation/failed` event for custom failure handling.

## Configure a Transformation in a Configuration File

This example converts an Avro payload to JSON and adds the publishing client's tenant to the topic. Before using it, register an Avro schema named `myschema` and configure the `tenant` client attribute for publishing clients.

Add the following configuration to `etc/base.hocon` before starting EMQX. It applies to messages published on topic `t` and reads the tenant value from `client_attrs.tenant`.

```hocon
message_transformation {
  transformations = [
    {
      name = mytransformation
      topics = ["t"]
      failure_action = drop
      payload_decoder = {type = avro, schema = myschema}
      payload_encoder = {type = json}
      operations = [
        {key = "topic", value = "concat([client_attrs.tenant, '/', topic])"}
      ]
    }
  ]
}
```

For a client with the attribute `tenant = acme`, EMQX changes the topic from `t` to `acme/t`. A subscriber to `acme/t` receives the message with its payload encoded as JSON.

For configuration file locations and precedence, see [Configuration Files](../../guides/configuration/configuration.md). To manage transformations through the `/api/v5/message_transformations` endpoints, open `/api-spec.html` on your EMQX Dashboard listener and inspect the message transformation operations. See [Access API Specification Endpoints](../../guides/api.md#access-api-specification-endpoints) for authentication and access instructions.

## Diagnose and Monitor

If the output is unchanged, check the enabled state, topic match, selected input/output formats, and operation destination. For failures, inspect the recorded expression or codec error. If several transformations match, inspect their order and the payload type each expects.

Click the transformation name for **Total**, **Success**, **Failed**, current rate, five-minute rate, and historical maximum. Counters are resettable and exposed at `/prometheus/message_transformation`.

## Manage and Clean Up

Use **Settings** to edit a transformation. Use its enable switch to suspend it, or **More** to change its position or delete it.

After testing, stop the MQTT subscriber. Open **Smart Data Hub → Message Transform** and find the example transformation named `copy_temperature`. Turn off its enable switch to keep the configuration for later use, or select **More → Delete** to remove it. Keep transformations you still need.
