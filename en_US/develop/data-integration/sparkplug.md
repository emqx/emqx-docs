---
description: "Learn how EMQX rules decode, transform, and route Sparkplug B metrics and use alias mappings to restore metric names."
---

# Decode and Route Sparkplug B Metrics

Sparkplug B defines how industrial devices report metrics and state over MQTT. EMQX rules can decode, transform, and route those metrics to downstream applications. With Sparkplug Awareness enabled, EMQX can also retain Birth messages so that applications can retrieve node and device definitions after connecting or restarting.

## Sparkplug B Data Format

Sparkplug B uses a Protocol Buffers (Protobuf) payload. The built-in `spb_decode` and `spb_encode` functions work without schema registration. To use `schema_decode` or `schema_encode`, first register the [Sparkplug B Protobuf schema](https://github.com/eclipse/tahu/blob/46f25e79f34234e6145d11108660dfd9133ae50d/sparkplug_b/sparkplug_b.proto) in the [Schema Registry](./schema-registry.md).

::: tip Note

The previous `sparkplug_encode` and `sparkplug_decode` functions are deprecated because their handling of `bytes_value` was incompatible with the Sparkplug specification.
Please use the updated `spb_encode` and `spb_decode` functions instead.

:::

## Sparkplug B Functions

EMQX provides two rule engine SQL functions for encoding and decoding Sparkplug B data: `spb_encode` and `spb_decode`. The [practical examples](#sparkplug-examples) show how to use these functions in different scenarios.

The Sparkplug B encoding and decoding functions can be used to perform a wide variety of tasks due to the flexibility of the rule engine and its `jq` function. To learn more about the rule engine and its `jq` function, refer to the following pages:

- [Create Rules](rule-get-started.md)
- [Rule Engine SQL Language](rule-sql-syntax.md)
- [The Rule Engine JQ Function](rule-sql-jq.md)
- [Full Description of the JQ Programming Language](https://jqlang.org/manual/)

### `spb_decode`

The `spb_decode` function is used to decode Sparkplug B messages, for example, if you want forward a message to a specific topic based on the contents of a Sparkplug B encoded message or change the Sparkplug B message in some way. It converts the raw Sparkplug B encoded payload into a more user-friendly format that can be further processed or analyzed.

Example usage:

```sql
select
  spb_decode(payload) as decoded
from "t"
```

In the example above, `payload` refers to the raw Sparkplug B message that you wish to decode.

The [Sparkplug B Protobuf schema](https://github.com/emqx/emqx/blob/039e27a153422028e3d0e7d517a521a84787d4a8/lib-ee/emqx_ee_schema_registry/priv/sparkplug_b.proto) can provide further insights into the structure of messages.

### `spb_encode`

The `spb_encode` function is used to encode data into a Sparkplug B message. This is particularly useful when you need to send Sparkplug B messages to MQTT clients or other components of your system.

Example usage:

```sql
select
  spb_encode(json_decode(payload)) as encoded
from "t"
```

In the example above, `payload` refers to the data that you wish to encode into a Sparkplug B message.

## Sparkplug B Alias Mapping

An `alias` is a numeric identifier for a Sparkplug B metric. When a device comes online, it declares each metric's `name` and `alias` in an NBIRTH or DBIRTH message. In subsequent NDATA or DDATA messages, the device can send only the `alias` instead of the full metric name, reducing message size and network overhead.

Because an alias has meaning only within its Sparkplug B session, a receiver needs an alias-to-name mapping to interpret alias-only data. The mapping associates each alias with the metric name declared in the corresponding NBIRTH or DBIRTH message.

EMQX can decode Sparkplug B data for rule processing and forward the result to non-Sparkplug B clients, such as standard MQTT clients and data platforms. These downstream systems typically do not maintain Sparkplug B session state and therefore cannot resolve alias-only metrics on their own. Starting with EMQX 6.0.2, EMQX supports alias mapping. When the current MQTT client session has a matching mapping, `spb_decode` adds the missing metric name to an alias-only metric during decoding.

::: warning Important Notice

Starting with EMQX 6.3.0, EMQX maintains alias mappings only for messages published directly by MQTT clients. Messages ingested through an MQTT bridge or another internal path do not create or use alias mappings. Therefore, `spb_decode` does not restore metric names for alias-only NDATA or DDATA messages received through those paths.

:::

### How Sparkplug B Alias Mapping Works

Starting in EMQX 6.3.3, alias lookup for NDATA and DDATA also works when the publishing client's listener applies a topic mountpoint. The same direct-publish and session requirements apply.

When alias mapping is enabled, EMQX processes Sparkplug B messages as follows:

1. **Process NBIRTH / DBIRTH messages**

   When an MQTT client directly publishes NBIRTH or DBIRTH messages, EMQX examines the metrics in the payload and records alias-to-name mappings for metrics that define both fields.

2. **Maintain mappings per session**

   Alias mappings are maintained per MQTT client session and follow Sparkplug B semantics:

   - Node-level metrics (NBIRTH / NDATA) and device-level metrics (DBIRTH / DDATA) are tracked separately.
   - Mappings from different clients are fully isolated and do not interfere with each other.

3. **Enhance `spb_decode` output**

   When the Rule Engine invokes `spb_decode` on NDATA or DDATA messages, and a metric contains an `alias` but no `name`, EMQX uses the mapping recorded for the current MQTT client session to restore the corresponding metric name.

   If the current session has no matching mapping, `spb_decode` decodes the message without adding the metric name.

4. **Clean up on session end**

   When a client disconnects, EMQX removes its associated alias mappings. These mappings are not preserved or restored after the session ends.

### Configure Alias Mapping

Alias mapping is enabled by default. If you do not want EMQX to track and restore Sparkplug B metric aliases, you can disable it in the configuration file:

```hocon
schema_registry {
  sparkplugb {
    enable_alias_mapping = false
  }
}
```

::: tip Note

- Alias mappings are created only from NBIRTH / DBIRTH messages published directly by MQTT clients while alias mapping is enabled.
- If a client has already sent its birth messages, it must reconnect and publish NBIRTH / DBIRTH again for alias mapping to apply.

:::

### Alias Mapping Example

This example demonstrates how to use EMQX Dashboard and MQTTX to convert alias-only DDATA messages into JSON data containing full metric names, and forward the result to non-Sparkplug B clients.

#### Objective

- **Sparkplug B device**: declares `name + alias` in DBIRTH and publishes only `alias` in DDATA.
- **EMQX**: uses `spb_decode` to automatically restore metric names.
- **Downstream subscribers**: receive standard JSON messages without needing Sparkplug B knowledge.

#### Prerequisites

- EMQX 6.0.2 or later, with Sparkplug B alias mapping enabled (`enable_alias_mapping = true`)
- [MQTTX](https://mqttx.app/)
- One direct MQTT client connection to EMQX for publishing both DBIRTH and DDATA.

#### Step 1: Create a Rule in EMQX Dashboard

1. Click **Integration** -> **Rules** from the Dashboard left menu.

2. Click **+ Create** to create a new rule.

3. In the **SQL Editor**, enter:

   ```sql
   SELECT
     spb_decode(payload) AS decoded
   FROM "spBv1.0/+/DDATA/+/+"
   ```

   ::: tip Note

   - The rule selects messages using the topic filter `spBv1.0/+/DDATA/+/+`.
   - `spb_decode(payload)` decodes the Sparkplug B payload. With alias mapping enabled, it restores a missing metric name when the current publisher session has a matching alias mapping.

   :::

4. Click **+ Add Action** to append an action to the rule.

5. Select **Republish** as the type of action.

6. Configure the action:

   - **Topic**: `decoded/sparkplug/data`
   - **Payload**: `${decoded}`

7. Click **Add**.

8. Click **Save** to complete rule creation.

   ![sparkplugb_alias_mapping_create_rule](./assets/sparkplugb_alias_mapping_create_rule.png)

#### Step 2: Prepare a Subscriber with MQTTX

1. Open MQTTX and create a new connection to the EMQX broker.
2. Subscribe to the topic: `decoded/sparkplug/data`.

This subscriber represents a **non-Sparkplug B client** that expects plain JSON data.

#### Step 3: Publish Birth and Data on the Same Connection

Keep one MQTTX device connection open for both messages. Choose **Base64** as the payload type, so MQTTX publishes decoded binary bytes rather than Base64 text. The fixtures below isolate alias lookup; a real Sparkplug application must also implement its required node lifecycle.

First publish to `spBv1.0/group1/DBIRTH/eon1/device1`:

```text
Eh0KEkRldmljZS9UZW1wZXJhdHVyZRAAIAllAACRQhIaCg9EZXZpY2UvUHJlc3N1cmUQASAJZQCAykI=
```

The fixture declares these typed metrics:

```json
{"metrics":[{"name":"Device/Temperature","alias":0,"datatype":9,"float_value":72.5},{"name":"Device/Pressure","alias":1,"datatype":9,"float_value":101.25}]}
```

Then, from the **same connection**, publish this DDATA fixture to `spBv1.0/group1/DDATA/eon1/device1`:

```text
EgkQACAJZQAAkkISCRABIAllAADJQg==
```

It contains alias `0` with `float_value` `73.0` and alias `1` with `float_value` `100.5`, without metric names. Data type `9` means Float; `float_value` is the Protobuf field carrying its value.

#### Step 4: Verify the Decoded Result

The subscriber on `decoded/sparkplug/data` should receive JSON with the names restored for both aliases. Compare these fields in the received payload. The full payload can include additional fields, and numeric formatting may differ.

```json
{
  "metrics": [
    {"alias": 0, "name": "Device/Temperature", "float_value": 73.0},
    {"alias": 1, "name": "Device/Pressure", "float_value": 100.5}
  ]
}
```

If names are absent, verify the same publisher connection sent DBIRTH first, alias mapping was enabled then, and the group/node/device topic segments match. After reconnecting, send birth messages again before data updates.

<a id="sparkplug-examples"></a>

## Sparkplug Awareness

NBIRTH and DBIRTH messages describe an Edge Node and a connected device, respectively, including their metric definitions. Because these messages are not retained on their original Sparkplug topics, a Host Application that connects or restarts later must wait for or request another Birth message before it can reconstruct the node and device models.

Starting from EMQX 7.0.0, Sparkplug Awareness stores the most recently received NBIRTH and DBIRTH messages as retained messages on the `$sparkplug/certificates/` topic tree. Later subscribers can retrieve the node, device, and metric definitions immediately. The [Sparkplug 3.0 specification](https://sparkplug.eclipse.org/specification/version/3.0/documents/sparkplug-specification-3.0.0.pdf) calls these topics Birth Certificate topics.

### How Sparkplug Awareness Works

When Sparkplug Awareness is enabled, EMQX processes Birth messages as follows:

1. An Edge Node publishes an NBIRTH message for itself or a DBIRTH message for one of its devices.
2. EMQX delivers the original Birth message on its original topic. EMQX also publishes a copy with the original payload to the corresponding Birth Certificate topic with QoS 2 and the retain flag set. EMQX applies this behavior to Birth messages published directly by MQTT clients and through internal paths, such as MQTT sources and fallback actions.
3. A Host Application or another consumer subscribes to `$sparkplug/certificates/#` and immediately receives the retained Birth messages. A new Birth message for the same Birth Certificate topic replaces the retained message for that topic.

The following examples show how EMQX maps the original Birth topics to Birth Certificate topics:

| Original Birth Topic | Birth Certificate Topic |
| --- | --- |
| `spBv1.0/group1/NBIRTH/eon1` | `$sparkplug/certificates/spBv1.0/group1/NBIRTH/eon1` |
| `spBv1.0/group1/DBIRTH/eon1/device1` | `$sparkplug/certificates/spBv1.0/group1/DBIRTH/eon1/device1` |

When a listener uses a mountpoint, EMQX applies the same mountpoint to the Birth Certificate topic, so subscribers in other mountpoints do not receive the message. The retained message also preserves any client attributes from the original message for namespace-aware rule processing.

The retained Birth payload is the original payload published by the Edge Node or device. Its metric values might not reflect subsequent NDATA or DDATA updates. Sparkplug Awareness does not replace timestamps in NDEATH messages.

### Enable Sparkplug Awareness

Sparkplug Awareness is a Schema Registry capability. Enable [retained messages](../../guides/dashboard/retained.md#retainer-settings) first. Then enable Sparkplug Awareness in `etc/base.hocon` or through the REST API. Dashboard does not provide a switch for this setting.

#### Configuration File

Add the following configuration to `etc/base.hocon`:

```hocon
schema_registry {
  sparkplugb {
    enable_sparkplug_awareness = true
  }
}
```

#### REST API

Send a `PUT` request to `/api/v5/configs?mode=merge` with the configuration in HOCON format. Use a global API key with the [`system` scope](../../guides/api.md#built-in-api-key-scopes), and replace `<your-application-key>` and `<your-security-key>` with your [API key credentials](../../guides/api.md#authentication):

```bash
curl -X 'PUT' \
  'http://127.0.0.1:18083/api/v5/configs?mode=merge' \
  -u '<your-application-key>:<your-security-key>' \
  -H 'Content-Type: text/plain' \
  --data-binary 'schema_registry {
    sparkplugb {
      enable_sparkplug_awareness = true
    }
  }'
```

The `schema_registry.sparkplugb.enable_sparkplug_awareness` setting defaults to `false`. Retained-message storage must be enabled for EMQX to keep the Birth messages on the Birth Certificate topics.

## Examples for Using `spb_decode` and `spb_encode`

Start with [Extract Data](#extract-data) to decode a Sparkplug B payload and republish a single metric as JSON. The remaining examples show how to update, filter, or split Sparkplug B messages.

Consider scenarios where you have a Sparkplug B encoded message with the following structure:

```json
{
  "timestamp": 1678094561521,
  "seq": 88,
  "metrics": [
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_1sec",
      "int_value": 424,
      "datatype": 2
    },
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_5sec",
      "int_value": 84,
      "datatype": 2
    },
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_10sec",
      "int_value": 42,
      "datatype": 2
    },
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_run",
      "int_value": 1,
      "datatype": 5
    },
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_reset",
      "int_value": 0,
      "datatype": 5
    }
  ]
}
```

### Extract Data

Suppose you get messages from a device on the topic `my/sparkplug/topic` and want to forward just the `counter_group1/counter1_run` metric to another topic called `interesting_counters/counter1_run_updates` as a JSON formatted message. The instructions below demonstrate how to achieve this task by creating a rule in EMQX Dashboard and testing the rule using [MQTTX](https://mqttx.app/) client tool.

#### Create Rule in Dashboard

1. Go to EMQX Dashboard. Click **Integration** -> **Rules** from the left navigation menu. Click **+ Create** to enter the **Create Rule** page.

2. Enter the following SQL statement in **SQL Editor**:

   ```sql
   FOREACH
   jq('
         .metrics[] |
         select(.name == "counter_group1/counter1_run")
      ',
      spb_decode(payload)) AS item
   DO item
   FROM "my/sparkplug/topic"
   ```

   The `jq` expression selects only metrics named `counter_group1/counter1_run`.

   ::: tip Note

   The Sparkplug B specification recommends sending data only when it changes, leading to payloads where only a subset of metrics are present. If there is no item in the array with the specified name, this rule will not output anything.

   :::

3. Click **+ Add Action** on the right side of the page. Select **Republish** from the **Action** drop-down list. Enter `interesting_counters/counter1_run_updates` as the republish topic and enter `${item}` in the **Payload** field for the action. Click **Add**.
4. Back on the **Create Rule** page, click **Save**. The rule appears in the rule list.

#### Test the Rule

You can simulate an MQTT client using the MQTTX client tool to publish the Sparkplug B message to the topic `my/sparkplug/topic`. Then, you can verify that the message is transformed and forwarded to the topic `interesting_counters/counter1_run_updates` as a JSON-formatted message:

1. Open the MQTTX client desktop and connect to the EMQX broker. For detailed information on working with the MQTTX, refer to the [MQTTX Client](../clients/test-clients.md#test-with-mqttx-desktop).

2. Create a new subscription and subscribe to the topic `interesting_counters/counter1_run_updates`.

3. In the message-sending area at the lower right corner, enter `my/sparkplug/topic` as the topic. Select `Base64` as the payload type.

4. Copy the following Base64 encoded Sparkplug B message and paste it into the payload field. The message corresponds to the encoded Sparkplug message example given previously. `CPHh67HrMBIqChxjb3VudGVyX2dyb3VwMS9jb3VudGVyMV8xc2VjGPXh67HrMCACUKgDEikKHGNvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxXzVzZWMY9eHrseswIAJQVBIqCh1jb3VudGVyX2dyb3VwMS9jb3VudGVyMV8xMHNlYxj14eux6zAgAlAqEigKG2NvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxX3J1bhj14eux6zAgBVABEioKHWNvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxX3Jlc2V0GPXh67HrMCAFUAAYWA`

5. Click the send button to send the message.

   If everything has worked as expected, you should receive a message in JSON format like the following:

   ```json
   {
       "timestamp":1678094561525,
       "name":"counter_group1/counter1_run",
       "int_value":1,
       "datatype":5
   }
   ```

### Update Data

Consider a scenario where you discover an incorrect metric named `counter_group1/counter1_run` and want to remove it from the Sparkplug B encoded payload before forwarding the message.

Similar to the demonstration in [Extract Data](#extract-data), you can create the following rule with a republish action in EMQX Dashboard.

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Save name of metric to delete
   "counter_group1/counter1_run" as $to_delete |
   # Filter out metric with name $to_delete
   [ .metrics[] | select(.name != $to_delete) ] as $updated_metrics |
   # Update payload with new metrics
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS updated_payload
FROM "my/sparkplug/topic"
```

In this rule, `spb_decode` is used to decode the message and then `jq` is used to filter out the metric with the name `counter_group1/counter1_run`. Then, `spb_encode` in the `DO` clause is used to encode the message again.

In the republish action, use `${updated_payload}` as the payload because it is the name assigned to the updated Sparkplug B encoded message.

Similarly, you can also use `spb_decode` and `spb_encode` to update the value of a metric. Consider a scenario where you want to update the value of the metric with the name `counter_group1/counter1_run` to 0. You can achieve this by using the following rule:

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Save name of metric to update
   "counter_group1/counter1_run" as $to_update |
   # Update value of metric with name $to_update
   [
     .metrics[] |
     if .name == $to_update
        then .int_value = 0
        else .
     end
   ] as $updated_metrics |
   # Update payload with new metrics
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

Or consider a scenario where you want to add a new metric with the name `counter_group1/counter1_new` and value 42. You can achieve this by using the following rule:

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Save old metrics
   $payload | .metrics as $old_metrics |
   # New value
   {
     "name": "counter_group1/counter1_new",
     "int_value": 42,
     "datatype": 5
   } as $new_value |
   # Create new metrics array
   ($old_metrics + [ $new_value ]) as $updated_metrics |
   # Update payload with new metrics
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

### Filter Messages

Consider a scenario where you want to forward only the messages where the value of the metric with the name `counter_group1/counter1_run` is greater than 0. You can achieve this by using the following rule:

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Save name of metric to filter on
   "counter_group1/counter1_run" as $to_filter |
   .metrics[] | select(.name == $to_filter) | .int_value as $value |
   # Filter out messages where value of metric with name $to_filter is 0 or smaller
   if $value > 0 then $payload else empty end
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

In the above rule, the `jq` function outputs an empty array if the value of the metric with the name `counter_group1/counter1_run` is 0 or smaller. This means that the message will not be forwarded to any of the actions connected to the rule if the value is 0 or smaller.

### Split Messages

Consider a scenario where you want to split a Sparkplug B encoded message into multiple messages, with each metric in the metrics array being republished as a separate Sparkplug B encoded message. This can be accomplished with the following rule:

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Output one message for each metric
   .metrics[] |
        . as $metric |
        # Let the current metric be the only one in the metrics array
        $payload | .metrics = [ $metric ]
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS output_payload
FROM "my/sparkplug/topic"
```

In the above rule, the `jq` function outputs an array with multiple items (given that there is more than one item in the metrics array).
All the actions connected to the rule will be triggered for each item in the array.
With the rule above, you need to set the payload in the republish action to `${output_payload}` as `output_payload` is the name we assigned to the Sparkplug B encoded message in the `DO` clause.

### Split Messages and Send to Topics Based on Content

Consider a scenario where you want to split a Sparkplug B encoded message, but you also want to send each message to a different topic based on, for example, the metrics name. Suppose that the output topic name should be constructed by concatenating the strings `"my_metrics/"` with the name of the metric contained in the message. You can accomplish this with the following slightly modified code:

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Output one message for each metric
   .metrics[] |
        . as $metric |
        # Let the current metric be the only one in the metrics array
        $payload | .metrics = [ $metric ]
   ',
   spb_decode(payload)) AS item
DO
spb_encode(item) AS output_payload,
first(jq('"my_metrics/" + .metrics[0].name', item)) AS output_topic
FROM "my/sparkplug/topic"
```

To configure the republish action, set the topic name to `${output_topic}` as it is the name assigned in the `DO` clause to the output topic and set the payload to `${output_payload}`.

The `jq` function call is wrapped in the `DO` clause using the `first` function to obtain the first and only output object.

## Failures and Cleanup

| Symptom | Check |
| --- | --- |
| `spb_decode` fails | Publish binary Sparkplug Protobuf bytes. In MQTTX, choose Base64 payload mode for an encoded fixture; plain JSON is not a Sparkplug wire payload. |
| Alias-only metrics lack names | Check the preceding birth message and publisher connection, then the group/node/device topic segments. |
| A filtered metric produces no output | Verify the metric is present in this update and matches the requested name. Sparkplug updates can contain only changed metrics. |
| The receiver cannot decode an encoded result | Use the SQL binary output alias directly in the Republish payload, such as `${output_payload}`. |

For each Republish example, subscribe to its output before publishing input. Keep output topics outside the rule's input filter or use Direct Dispatch to avoid unintended rule loops. After testing, stop example clients and remove the sample rules; preserve rules used by active devices.
