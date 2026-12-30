---
description: "Understand EMQX integration delivery boundaries, buffering, expiry, retries, fallback actions, and diagnostic metrics."
---

# Data Integration: Delivery and Failure Behavior

Use this reference to decide what a successful action proves, how buffered requests can fail, and what to check when the destination has no record. Connector-specific settings and limitations take precedence over a general pattern.

## Objects in a Data Flow

| Object | Responsibility |
| --- | --- |
| Connector | Connection and authentication settings for an external system. A Connector can be shared by associated Sinks or Sources. |
| Rule | Selects messages/events, filters or transforms fields, and invokes configured actions. |
| Action | An output of a rule. It can be a Sink or a built-in operation such as republishing an MQTT message. |
| Sink | Sends rule output to an external system through a Connector. |
| Source | Consumes data from an external system and exposes it to a rule. Add a republish action when that data must reach MQTT clients. |

Earlier EMQX documentation calls these integrations **data bridges**. From 5.4.0, documentation distinguishes Sink and Source by data direction. Historical identifiers can still contain `bridge`; do not rename an API/configuration field solely to match a UI term.

## Delivery Boundaries

For an outgoing flow, distinguish these checkpoints:

1. **EMQX receives an MQTT publication.** MQTT QoS governs the relevant MQTT exchange; it is not a database transaction or a Kafka consumer acknowledgement.
2. **The rule matches and runs.** Rule success does not establish that every external action committed its data.
3. **The Sink sends a request and observes its result.** The meaning of success depends on the connector, its request mode, and the downstream protocol.
4. **The destination application observes or commits the result.** Query the row, consume the target record, inspect the object, or find the endpoint's received event ID.

For an incoming Source, verify both its external consumption and the rule's output. If the output is republished to MQTT, subscribe before producing the external test record and compare the received payload.

Do not infer exactly-once delivery from MQTT QoS, a successful publish command, or a disk buffer. If a request may have reached the destination before the response was lost or expired, an application-level event ID and a destination-specific deduplication strategy may be necessary.

## Synchronous and Asynchronous Requests

| Mode | What to plan for |
| --- | --- |
| Synchronous | The Sink caller waits for the connector request result. This can add downstream latency to the processing path; it does not turn the flow into an atomic MQTT-plus-database transaction. |
| Asynchronous | The request proceeds separately from the originating processing path. An MQTT subscriber may receive a message before the external write completes. |

Supported modes and defaults vary by connector. Check the specific Sink's settings. Concurrent requests, partitions, retries, and destination behavior can affect ordering. For actions using the shared buffer workers, **Inflight Window** is configured as `resource_opts.inflight_window`; MQTT, Kafka, and Pulsar also have their own scoped `max_inflight` settings. A value of `1` constrains the applicable requests; it is not a universal ordering guarantee across a cluster or all clients.

## Batching

A batching Sink collects records until its size or time condition is met. This can improve write efficiency at the cost of latency. Size, time, SQL support, and per-record failure behavior are connector-specific. When testing, allow for the configured batch delay and inspect the destination rather than treating immediate absence as proof of a failed write.

## Buffers and Expiry

Buffering absorbs temporary downstream delays within configured limits. Record these choices before relying on a queue during an outage:

- The connector's supported memory/disk modes and where the buffered data lives.
- Queue capacity, request TTL, overflow behavior, and retryable/non-retryable errors.
- The effect of container replacement, node loss, storage loss, or cluster changes on that buffer.
- How you will detect growth and drain the backlog after recovery.

The documented disk locations are `data/kafka` for Kafka Sink and `data/bufs` for other Sinks that use that buffering layer. Mount persistent storage deliberately where required. A mounted buffer directory alone does not establish recovery guarantees for every connector and failure mode.

When a request expires, the destination may still have processed it. A late response is therefore different from confirmed non-delivery. For overflow policy and retry conditions, use the connector-specific reference; do not assume that all Sinks have identical queue implementations.

## Prepared Statements

For Sinks that support prepared statements, template placeholders are bound as parameters. Use the selected rule fields without SQL string quotes around placeholders:

```sql
INSERT INTO mqtt_messages(event_id, temperature)
VALUES (${event_id}, ${temperature})
```

This is a **Sink SQL template**, not a statement to paste into a database shell. The PostgreSQL Sink also requires omitting the trailing semicolon. Other SQL integrations may perform SQL templating differently; follow their escaping and supported-statement rules rather than applying PostgreSQL conventions universally.

For JSON/string templates, `${var}` selects a rule output field, `${payload.temp}` selects a nested field, `${.}` serializes the output object, and `${.var}` is another field-reference form. Select every field your template needs. Missing-field behavior can vary by template and connector settings; do not rely on the literal string `undefined` as a valid application value.

## Fallback Actions

From EMQX 5.9.0, an action can define fallback actions for failures such as delivery errors, buffer overflow, or request TTL expiry.

| Behavior | Consequence |
| --- | --- |
| All configured fallbacks are triggered concurrently | They are not an ordered failover list that stops after the first success. |
| Fallback execution is asynchronous | Its configured primary request mode does not make fallback processing synchronous. |
| Fallbacks also use buffering and expiry | Retryable failures follow the fallback action's retry behavior, subject to its request TTL and buffer capacity. Verify delivery at the fallback destination. |
| A fallback does not recursively trigger its own fallbacks | Design and monitor the complete recovery path explicitly. |
| Fallback processing does not alter the original rule/primary action's metrics | Monitor the fallback separately. |

For example, an HTTP Sink can reference a second Sink and a republish action. A primary failure triggers both. If that referenced Sink then fails as a fallback, its own fallback list is not followed. If the same Sink is invoked as a primary action by a different rule, its own fallback list can apply.

### Define a Fallback Action

In this configuration excerpt, `kind = reference` invokes an existing MQTT action and `kind = republish` republishes rule output to a topic. Add `fallback_actions` to existing action definitions and make sure all referenced actions exist.

```hcl
actions {
  http {
    my_http {
      fallback_actions = [
        {kind = reference, type = mqtt, name = fallback},
        {
          kind = republish,
          args = {
            topic = "fallback/republish/topic"
            qos = 1
            payload = "${payload}"
          }
        }
      ]
      # other configs omitted
    }
  }
  mqtt {
    fallback {
      fallback_actions = [
        {kind = reference, type = mqtt, name = another_fallback}
      ]
      # other configs omitted
    }
  }
}
```

Configure observability and downstream duplicate handling before enabling a fallback on production traffic.

## Metrics and Health

Read the rule's matched/failed counters, the Sink/Source metrics, and the destination result together.

| State | Meaning and next check |
| --- | --- |
| `connecting` | Connection/probing is in progress. Check the endpoint and authentication. |
| `connected` | Health checks currently succeed. Publish a traceable test record to check delivery. |
| `disconnected` | A health check failed. Inspect its reason, endpoint availability, and credentials. |
| `stopped` | The integration is disabled. Confirm whether this was intentional. |
| `inconsistent` | Cluster nodes report different states. Check each node's network and configuration. |

| Metric | Diagnostic use |
| --- | --- |
| `matched` | Requests routed to the Sink. A rising value locates progress beyond rule selection. |
| `success` | Connector-reported successful sends. Interpret the acknowledgement according to that connector. |
| `failed` | Failed delivery requests; inspect the error and retry policy. |
| `retried.success`, `retried.failed` | Successful/failed outcomes involving a retry, where exposed. |
| `dropped` | Requests discarded by the resource/buffering path. Inspect the reason counters. |
| `dropped.expired` | Request TTL was reached. |
| `dropped.queue_full` | Buffer capacity was reached. |
| `dropped.resource_stopped` | The resource was stopped. |
| `dropped.resource_not_found` | The resource was absent, for example during a removal race. |
| `late_reply` | A response arrived after request TTL. This is an unknown delivery result, not proof that the destination rejected the request. |
| `inflight` | Requests sent and awaiting a result. |
| `queuing` | Requests waiting in the buffer. |

Metric availability and labels vary by integration/version. Use a consistent node and time window when comparing counts; asynchronous updates and concurrent traffic can make independently sampled totals misleading.

## Diagnose a Missing Result

1. **No rule matches:** check the EMQX instance, input topic/event, SQL condition, and enabled state.
2. **Rule matches, no output:** check its action binding and selected fields against the Sink template.
3. **Output queued or failed:** inspect per-node Connector health, destination authentication, network reachability, request TTL, and destination errors.
4. **Reported success, application sees nothing:** check the exact table/topic/path, consumer position or query filter, transaction/processing boundary, and event ID.

Preserve the rule/action IDs, EMQX version, timestamps, relevant error reason, and a non-sensitive test event ID when requesting support. Avoid copying credentials or production payloads into diagnostics.

## Related Tasks

- [Choose an integration](data-bridges.md).
- [Manage shared Connectors](connector.md).
- [Create a rule](rule-get-started.md).
