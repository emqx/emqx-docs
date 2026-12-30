---
description: "了解 MQTT 主题过滤器的匹配规则，设计通配符订阅并排查匹配问题。"
---

# 通配符订阅

<a id="订阅多个-mqtt-主题"></a>

`+` 匹配一个主题层级，`#` 匹配指定主题及其下的所有主题。订阅时可在主题过滤器中使用通配符，发布时须指定具体的主题名。

本页介绍如何选择过滤器和排查订阅问题。订阅者需要有权订阅所用的过滤器，发布者需要有权向测试涉及的每个主题发布消息。

如需在 MQTTX Desktop 中练习，请参见[使用 MQTTX Desktop 尝试通配符订阅](../../get-started/messaging/mqtt-wildcard-subscription.md#使用-mqttx-desktop-尝试通配符订阅)。

## 选择主题过滤器

| 主题过滤器 | 匹配 | 不匹配 |
| --- | --- | --- |
| `factory/+/temperature` | `factory/line1/temperature`、`factory/line2/temperature`、`factory//temperature` | `factory/temperature`、`factory/line1/device1/temperature` |
| `factory/#` | `factory`、`factory/temperature`、`factory/line1/device1/temperature` | `factory2/temperature` |
| `+` | `factory` 等单层主题 | `factory/temperature`、以 `$` 开头的主题 |
| `#` | 任意层级的普通主题 | `$SYS/brokers` 等以 `$` 开头的主题 |
| `$SYS/#` | `$SYS` 及其子主题，如 `$SYS/brokers` | `$SYS123`、`factory/temperature` |

`+` 必须独占一层，例如 `sensor+` 无效。`#` 必须独占最后一层，例如 `sensor/#/temperature` 和 `sensor/bedroom#` 均无效。空层级也参与匹配，例如 `factory//temperature` 的第二层为空。主题区分大小写，末尾的斜杠也是主题名的一部分。完整规则请参见 [MQTT 5.0 主题规范](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Topic_Names_and)。

## 验证通配符匹配

按照[使用主题和通配符](../../get-started/topics-and-wildcards.md)中的 MQTTX CLI 示例，用相同的三条消息测试以下两个主题过滤器。

- 使用 `factory/+/temperature` [验证单层匹配](../../get-started/topics-and-wildcards.md#验证单层匹配)。
- 使用 `factory/#` [验证多层匹配](../../get-started/topics-and-wildcards.md#验证多层匹配)。

## 设计和排查主题过滤器

将过滤器限定在订阅者实际需要的范围。匹配范围过宽会增加消息投递次数、网络流量和客户端队列压力。可参考[基准测试指南](../../guides/performance/benchmark-emqtt-bench.md)评估实际负载。

如果没有收到消息，请检查过滤器的层级和大小写、订阅确认结果、主题权限，以及[是否启用了通配符订阅](../../guides/configuration/mqtt.md#订阅设置)。`#` 无法匹配以 `$SYS` 开头的主题，也无法绕过授权。多个订阅的过滤器重叠时，投递次数取决于服务端行为和订阅选项，应用仍需自行处理去重。同时测试多个过滤器时，请为各订阅客户端使用不同的客户端 ID。
