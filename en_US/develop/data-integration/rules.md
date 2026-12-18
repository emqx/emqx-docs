---
description: "Understand how EMQX rules select inputs, transform fields, and invoke actions, including Republish and namespace behavior."
---

# How EMQX Rules Work

A rule selects data from an MQTT message, a broker event, or an integration Source. It transforms that data with SQL and passes each result to one or more actions.

## Rule SQL Processing

A rule uses SQL to select its input, filter data, and shape the results. EMQX runs the rule's configured actions for each result. The table below shows how each part of the rule contributes to this process.

| Part | Configure | Example |
| --- | --- | --- |
| Input | `FROM` topic filter or event | `"sensors/temperature"` or `"$events/client/disconnected"` |
| Output fields | `SELECT` expressions and aliases | `payload.temperature AS temperature` |
| Input filter | `WHERE` tests whether the input meets the rule condition | `payload.temperature > 30` |
| Array processing | `FOREACH` iterates over an array. `INCASE` filters individual elements, and `DO` defines the output for each retained element. Both clauses are optional. | Produce one result per retained sensor |
| Destination | One or more actions | Republish to MQTT, send through a Sink, or print for debugging |

If the SQL produces no result, EMQX skips the actions for that input. For example, the input might fail the `WHERE` condition, or no array elements might pass the `INCASE` condition.

An action template references selected fields as `${field}`. For example, `SELECT payload.temperature AS temperature` makes `${temperature}` available to the action. It does not automatically include every field from the original payload.

## Choose an Action

| Action | Use it to | Behavior to account for |
| --- | --- | --- |
| [Republish](rule-get-started.md#add-republish-action) | Send a result to another MQTT topic | The original publication still reaches its original subscribers. Direct Dispatch skips rules that match the republished message’s publication event. Rules that match message delivery events can still run. |
| [Forward through a Sink](data-bridges.md#choose-an-integration) | Send a result to an external system | The Sink defines the payload mapping and delivery behavior; its Connector holds connection settings. |
| [Console Output](manage-rules.md#inspect-console-output) | Inspect selected data while debugging | Remove it after debugging; continuous output can affect performance. |

For each result, EMQX invokes actions in the order configured in the rule. An asynchronous action can finish after a later action, so invocation order does not guarantee delivery order. This does not establish a transaction across destinations or prove that downstream consumers have received the data. Verify the payload at each required destination and review the integration's delivery settings.

<a id="example-select-one-field-from-a-clients-messages"></a>

## Example: Select One Field From a Client's Messages

```sql
SELECT
  payload.data AS d
FROM "t/#"
WHERE clientid = 'foo'
```

This rule selects messages published by client `foo` on topics matching `t/#`. It extracts `data` from the payload as `d`; an action can use `${d}`.

Dot notation requires JSON or a decoded map. For a binary payload, decode it with [Schema Registry functions](schema-registry.md) before selecting its fields.

## Namespace Behavior

Starting in EMQX 6.0.3, `rule_engine.limit_selects_in_namespace` is enabled by default. With namespaces enabled, a rule in a namespace is triggered only by messages and client-related events from clients in that namespace. Review [namespace isolation](../../guides/multi-tenancy/namespace-overview.md#isolation-mechanisms) when a rule appears not to match.

Starting in 6.1.5, the same setting also confines a namespaced rule's Republish output to its namespace: EMQX prefixes `<namespace>/` unless the rendered topic already has that prefix. This is independent of `mqtt.namespace_as_mountpoint`. Global rules and deployments with `rule_engine.limit_selects_in_namespace = false` use the rendered topic directly. For the complete isolation rules, see [Rule Namespace Isolation](../../guides/multi-tenancy/namespace-overview.md#rule-namespace-isolation).

## Choose the Next Task

- [Filter and Republish MQTT Messages](rule-get-started.md) to create and verify a rule.
- [Look up SQL syntax](rule-sql-syntax.md), [input fields](rule-sql-events-and-fields.md), or [functions](rule-sql-builtin-functions.md).
- [Transform JSON with jq](rule-sql-jq.md).
- [Validate or transform publications before routing](smart-data-hub.md).
