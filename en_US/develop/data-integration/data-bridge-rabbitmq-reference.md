---
description: "Look up connection failover, AMQP message properties, source fields, and acknowledgment boundaries."
---

# RabbitMQ Integration Reference

Look up connection failover, AMQP message properties, source fields, and acknowledgment boundaries.

## Scope

The RabbitMQ integration supports both a sending Sink and a consuming Source in EMQX Enterprise 6.3. The Source is explicitly present in the 6.3.1 runtime API schema. Use the [send](data-bridge-rabbitmq.md) or [receive](data-bridge-rabbitmq-receive.md) task.

## Connections and Failover

Starting in EMQX 6.3.3, the Connector passes `heartbeat` to the AMQP client in seconds. Review the configured value after upgrading if idle connections previously timed out or reconnected repeatedly.

**Servers** accepts comma-separated `host[:port]` entries. The default port is `5672`; set TLS and the appropriate listener for encrypted connections. Choose the virtual host and credentials deliberately.

Since EMQX 6.0.4, multiple RabbitMQ nodes can be configured. A failed connection attempt proceeds to another configured node, and pool workers start at different list positions. This is connection-establishment failover; an established AMQP connection is not migrated between nodes. Legacy single-node `server` and `port` settings remain compatible.

## Sink Parameters

| Parameter | Meaning | Default in 6.3.1 |
| --- | --- | --- |
| `delivery_mode` | The delivery mode for messages published to RabbitMQ. Delivery mode non_persistent (1) is suitable for messages that don't require persistence across RabbitMQ restarts, whereas delivery mode persistent (2) is designed for messages that must survive RabbitMQ restarts. | `non_persistent` |
| `exchange` | The name of the RabbitMQ exchange where the messages will be sent. Supports templates (e.g.: `e-${payload.e}`). Leave blank and configure `routing_key` to the specified Queue to use RabbitMQ's default Exchange. | `` |
| `headers_template` | Template for message headers. | `[]` |
| `payload_template` | The template for formatting the payload of the message before sending it to RabbitMQ. Template placeholders, such as ${field1.sub_field}, will be substituted with the respective field's value. When left empty, the entire input message will be used as the payload, formatted as a JSON text. This behavior is equivalent to specifying ${.} as the payload template. | `` |
| `properties_template` | Template for message properties. See also: <https://www.rabbitmq.com/docs/publishers#message-properties> | `[]` |
| `publish_confirmation_timeout` | The timeout for waiting on the connection to be established. | `30s` |
| `routing_key` | The routing key used to route messages to the correct queue in the RabbitMQ exchange. Supports templates (e.g.: `k-${payload.r}`). | `—` |
| `wait_for_publish_confirmations` | A boolean value that indicates whether to wait for RabbitMQ to confirm message publication when using publisher confirms. | `true` |

Dynamic exchange and routing-key templates use the rule result. In a batch, the resolved exchange and routing key must be consistent across its messages. Ensure target exchanges and bindings exist. An empty payload template serializes the full rule result; `${payload}` sends only the selected payload.

## Headers and Properties

Starting from EMQX 6.0, you can define custom RabbitMQ Headers and Properties when creating a RabbitMQ Sink action. This enhances message compatibility and routing flexibility within RabbitMQ by allowing metadata to be attached directly to the message.

These fields can be templated using variables from the rule SQL result (e.g., `${payload.device_id}`). Header and property templates are optional. If you leave these fields empty, no additional metadata is added to the message.

### How to Set Headers Template

You can add one or more key-value pairs as RabbitMQ Headers. These headers are user-defined and can carry custom metadata to be interpreted by RabbitMQ consumers.

- **Key**: The header name. Must be a string.
- **Value**: The value associated with the key. You can use static strings or dynamic values via template variables.

For example, to include the device ID from the MQTT payload:

| Key         | Value                  |
| ----------- | ---------------------- |
| `device_id` | `${payload.device_id}` |

### How to Set Properties Template

RabbitMQ supports a standard set of message properties. EMQX lets you define these properties to provide message-level metadata such as content type or correlation ID.

- **Key**: Select from the predefined valid property keys listed below (invalid keys are ignored).
- **Value**: Set a static value or use a template variable.

Valid property keys include:

- `content_type`
- `content_encoding`
- `priority`
- `correlation_id`
- `reply_to`
- `expiration`
- `message_id`
- `timestamp`
- `type`
- `user_id`
- `app_id`
- `cluster_id`

Example: To specify a content type and an application ID:

| Key            | Value              |
| -------------- | ------------------ |
| `content_type` | `application/json` |
| `app_id`       | `my_iot_app`       |

### Example Use Case

Suppose your MQTT message payload is:

```json
{
  "device_id": "sensor-123",
  "status": "ok"
}
```

And you want to set:

- A header `device_id` based on the MQTT payload
- A property `app_id` with a static value

Then your configuration would look like:

**Headers Template**:

| Key         | Value                  |
| ----------- | ---------------------- |
| `device_id` | `${payload.device_id}` |

**Properties Template**:

| Key      | Value    |
| -------- | -------- |
| `app_id` | `my_app` |

This configuration ensures that every message forwarded to RabbitMQ includes:

- Custom metadata (`Headers`) for consumer logic
- Standardized metadata (`Properties`) for message handling or debugging

## Source Parameters and Fields

| Parameter | Meaning | Default in 6.3.1 |
| --- | --- | --- |
| `no_ack` | Whether to use no_ack mode when consuming messages from the RabbitMQ broker. | `true` |
| `queue` | The queue name of the RabbitMQ broker. | `—` |
| `wait_for_publish_confirmations` | A boolean value that indicates whether to wait for RabbitMQ to confirm message publication when using publisher confirms. | `true` |

| Source field | Meaning |
| --- | --- |
| `payload` | AMQP message body |
| `event` | Source event topic, such as `$sources/rabbitmq:<source-name>` |
| `metadata` | Rule metadata |
| `timestamp` | AMQP message timestamp when the publisher sets that property; otherwise EMQX event time in milliseconds. Do not assume one unit for both cases. |
| `node` | EMQX node processing the rule event |
| `queue`, `exchange`, `routing_key` | RabbitMQ delivery route |

Dashboard 6.3.1 generates `FROM "$sources/rabbitmq:<source-name>"` for a RabbitMQ Source. Older examples may use `$bridges/rabbitmq:<source-name>`; use the topic generated by Dashboard when creating a new rule.

For a consistent EMQX processing time, select `now_timestamp('millisecond') AS received_at` in the rule. RabbitMQ [AMQP timestamps use seconds](https://www.rabbitmq.com/docs/4.1/conversions); the integration forwards the supplied value. Other AMQP properties, including `content_type`, `correlation_id`, `message_id`, and `headers`, are available when present in the incoming message.

## Delivery Boundaries

Publisher confirms acknowledge publication at RabbitMQ. They do not acknowledge downstream business processing, and a confirmed publication can still be unroutable to the intended queue. Combine a valid binding, durable queue/exchange, and persistent message mode when those persistence properties are needed.

For a Source, `no_ack = true` means RabbitMQ need not wait for the consumer acknowledgment. `wait_for_publish_confirmations` is exposed in the Source schema, but it is not a substitute for consumer acknowledgment or an acknowledgment from the eventual MQTT subscriber. Keep those checkpoints separate. See [delivery behavior](delivery.md).
