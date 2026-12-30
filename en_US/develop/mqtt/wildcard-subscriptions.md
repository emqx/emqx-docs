---
description: "Understand MQTT topic filter rules, design wildcard subscriptions, and troubleshoot unexpected matching results."
---

# Wildcard Subscriptions

<a id="subscribe-to-multiple-topics"></a>

Use `+` to match one topic level or `#` to match a topic and its descendants. Publish to concrete topic names; wildcards belong in subscription filters.

Use this guide to check matching rules, design topic filters, and troubleshoot subscriptions. Your client needs subscribe permission for the filter, and the publisher needs permission for each topic.

To try wildcard subscriptions in MQTTX Desktop, see [Try Wildcard Subscription with MQTTX Client](../../get-started/messaging/mqtt-wildcard-subscription.md#try-wildcard-subscription-with-mqttx-client).

## Choose a Filter

| Filter | Matches | Does Not Match |
| --- | --- | --- |
| `factory/+/temperature` | `factory/line1/temperature`, `factory/line2/temperature`, `factory//temperature` | `factory/temperature`, `factory/line1/device1/temperature` |
| `factory/#` | `factory`, `factory/temperature`, `factory/line1/device1/temperature` | `factory2/temperature` |
| `+` | One-level names such as `factory` | `factory/temperature`, names beginning with `$` |
| `#` | Ordinary topic names at any depth | Names beginning with `$`, such as `$SYS/brokers` |
| `$SYS/#` | `$SYS` and its descendants, such as `$SYS/brokers` | `$SYS123`, `factory/temperature` |

`+` must occupy a whole level; `sensor+` is invalid. `#` must be the last, whole level; `sensor/#/temperature` and `sensor/bedroom#` are invalid. Empty levels are significant: `factory//temperature` contains an empty second level. Topic matching is case-sensitive, and a trailing slash changes the topic name. See the [MQTT 5.0 topic rules](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Topic_Names_and).

## Verify Wildcard Matching

Follow the MQTTX CLI examples in [Use Topics and Wildcards](../../get-started/topics-and-wildcards.md) to test both filters with the same three messages.

- [Verify Single-Level Matching](../../get-started/topics-and-wildcards.md#verify-single-level-matching) with `factory/+/temperature`.
- [Verify Multi-Level Matching](../../get-started/topics-and-wildcards.md#verify-multi-level-matching) with `factory/#`.

## Design and Troubleshoot Filters

Choose a filter that matches only the topics the subscriber needs. A broad filter can increase the number of deliveries, network traffic, and the load on client queues. Use the [benchmark guide](../../guides/performance/benchmark-emqtt-bench.md) to assess the workload.

If a message is missing, check filter levels and case, subscribe acknowledgment, topic permissions, and [wildcard enablement](../../guides/configuration/mqtt.md#subscription-settings). `#` does not grant access to `$SYS` or bypass authorization. Overlapping subscriptions can change the number of deliveries depending on broker behavior and subscription options; do not use overlap as an application deduplication strategy. When comparing filters, use separate Client IDs for concurrent test subscribers.
