---
description: "使用 MQTTX CLI 比较单层和多层通配符的匹配范围，并验证消息投递。"
---

# 使用主题和通配符

使用一条订阅接收多个相关主题的消息，比较单层和多层通配符分别能匹配哪些主题。

## 前提条件

完成[发布和订阅消息](publish-subscribe.md)，按 Ctrl+C 停止之前的订阅者，并保持同一个临时服务端运行。在本机的两个终端中使用 MQTTX CLI。如果更改了 MQTT 主机端口，请替换下列每条命令中的 `1883`。

示例使用 EMQX 企业版 6.3.1 和 MQTTX CLI 1.13.0。如果使用其他 MQTT 服务端，请替换主机和端口，并使用其要求的凭据和 TLS 设置。订阅者需有权订阅所用的主题过滤器，发布者需有权向每个测试主题发布。

## 通配符规则

- `+` 匹配一个层级，且必须独占一层。例如，`factory/+/temperature` 匹配 `factory/line1/temperature`，不匹配 `factory/line1/device1/temperature`。
- `#` 匹配指定主题及其下的所有主题，且必须独占最后一层。例如，`factory/#` 匹配上述两个主题。
- 通配符仅用于订阅的主题过滤器。发布消息时，请指定具体的主题名。

有关空层级和以 `$` 开头的主题，请参见[选择主题过滤器](../develop/mqtt/wildcard-subscriptions.md#选择主题过滤器)。

## 验证单层匹配

1. 在终端 1 订阅并等待确认：

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i wildcard-reader \
     -t 'factory/+/temperature' -q 1 -v
   ```

2. 在终端 2 发布三条不同的消息：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/line1/temperature -q 1 -m reading-001
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/line2/temperature -q 1 -m reading-002
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/line1/device1/temperature -q 1 -m reading-003
   ```

3. 确认订阅者在对应主题上分别收到 `reading-001` 和 `reading-002`。`reading-003` 的主题多了一层，订阅者应收不到这条消息。

## 验证多层匹配

1. 在终端 1 按 Ctrl+C 停止订阅者，再发起新的订阅：

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i wildcard-reader \
     -t 'factory/#' -q 1 -v
   ```

2. 确认订阅成功后，在终端 2 重新发布前一节的三条消息。确认订阅者收到了全部三条消息。

测试完成后，停止订阅者。示例未设置 RETAIN，因此不会产生保留消息。

## 下一步

[了解 MQTT QoS](qos.md)，根据需要选择 MQTT 的投递确认方式。保持服务端运行，完成所有练习后再[清理测试环境](quick-start.md#清理环境)。

如果没有收到消息、匹配范围过宽或多个订阅发生重叠，请参见[设计和排查主题过滤器](../develop/mqtt/wildcard-subscriptions.md#设计和排查主题过滤器)。
