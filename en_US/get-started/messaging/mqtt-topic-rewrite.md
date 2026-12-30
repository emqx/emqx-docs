# Topic Rewrite

Use topic rewrite when you cannot change the topics that devices publish or subscribe to. EMQX selects a rule by topic filter, extracts values with a regular expression, and builds the destination topic.

Changes to topic rewrite rules affect only subsequent publish, subscribe, and unsubscribe operations that match the rules. Before applying the changes in production, back up the current `rewrite` array in your [configuration](../../guides/configuration/configuration.md) and verify the topic mappings in a test environment.

## Configure Topic Rewrite Rules

This example maps `legacy/device1/temperature` to `factory/device1/temperature` for publications only. Consumers subscribe directly to the new topic.

```hocon
rewrite = [
  {
    action = publish
    source_topic = "legacy/+/temperature"
    re = "^legacy/([^/]+)/temperature$"
    dest_topic = "factory/$1/temperature"
  }
]
```

Updating the array replaces the entire list. Preserve required rules, keep startup files consistent across nodes, and check for runtime overrides.

::: warning Topic Permissions
EMQX checks publish and subscribe permissions on the original topic before rewriting. The rewrite does not trigger a second authorization check on the destination. Verify that each mapping keeps messages within the intended access boundaries.
:::

## Verify the Mapping with MQTTX CLI

In one terminal, use [MQTTX CLI](../../develop/clients/test-clients.md) to subscribe to the new topic and wait for confirmation. These commands use a local broker. Adjust the address, credentials, and TLS settings for your deployment.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i rewrite-reader \
  -t factory/device1/temperature -q 1 -v
```

In another terminal, publish to the original topic.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i legacy-device1 \
  -t legacy/device1/temperature -q 1 -m rewritten-reading-001
```

Verify that the subscriber receives `rewritten-reading-001` on `factory/device1/temperature`. Press Ctrl+C to stop the subscriber. To check that unrelated messages keep their original topics, repeat the test with `legacy/device1/humidity` for both commands. Stop the subscriber after the test.

## Choose Rule Fields and Priority

| Field | Description |
| --- | --- |
| `action` | `publish` applies to PUBLISH, `subscribe` to SUBSCRIBE and UNSUBSCRIBE, and `all` to all three packet types. |
| `source_topic` | MQTT topic filter that selects the rule. |
| `re` | Regular expression applied after the filter matches. Escape backslashes in double-quoted HOCON strings. |
| `dest_topic` | Destination template. `$1`, `$2`, and subsequent variables insert the corresponding capture groups. EMQX substitutes `${clientid}` and `${username}` only when the values are defined and nonempty. |

If the destination template uses `${username}`, make sure clients provide a nonempty username. EMQX does not automatically select a safe fallback topic when the username is missing.

EMQX checks applicable rules **from last to first**. It stops at the first matching topic filter. If the regular expression fails, EMQX keeps the original topic without trying another rule. If it succeeds, EMQX rewrites the topic once.

For [shared subscriptions](../../develop/mqtt/shared-subscriptions.md), EMQX preserves the group prefix. For example, when a client subscribes to or unsubscribes from `$share/group/t/1`, only `t/1` participates in matching and rewriting. [Auto Subscribe](../../develop/mqtt/auto-subscribe.md) runs subscription hooks under `hardened` but bypasses them under `legacy`.

<a id="example"></a>

## Resolve Overlapping Rules

In this example, the last rule takes precedence over the broader `x/#` rule.

```hocon
rewrite = [
  {
    action = all
    source_topic = "y/+/z/#"
    re = "^y/(.+)/z/(.+)$"
    dest_topic = "y/z/$2"
  }
  {
    action = all
    source_topic = "x/#"
    re = "^x/y/(.+)$"
    dest_topic = "z/y/x/$1"
  }
  {
    action = all
    source_topic = "x/y/+"
    re = "^x/y/([0-9]+)$"
    dest_topic = "z/y/$1"
  }
]
```

| Original filter | Actual subscription | Reason |
| --- | --- | --- |
| `y/def` | `y/def` | No filter matches. |
| `y/a/z/b` | `y/z/b` | The first rule captures `a` and `b`. `$2` inserts `b`. |
| `x/1/2` | `x/1/2` | The `x/#` filter matches, but its regular expression fails. |
| `x/y/2` | `z/y/2` | The last rule captures `2`. |
| `x/y/z` | `x/y/z` | The last filter matches, but `z` is not numeric. EMQX stops without trying `x/#`. |

## Troubleshoot and Roll Back Changes

- Check the rule order, filter, regular expression, captures, and destination. Look for `rewrite_rule_re_compile_failed` in the logs. A longer list can increase the number of filter checks per operation. Measure the effect under load.
- Test [retained messages](../../develop/mqtt/retained-messages.md) and [delayed publishing](../../develop/mqtt/delayed-publish.md) end to end. EMQX parses `$delayed/` before rewriting, so include the prefix in the original publication to schedule a message.
- Before changing a subscription mapping, unsubscribe while the old rule still applies. Subscribe again after the change. Restoring the previous array affects future operations only. It does not undo existing subscriptions, retained values, or delivered messages. Restore the original rules after testing.
