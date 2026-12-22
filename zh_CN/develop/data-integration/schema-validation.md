---
description: "创建验证规则，只放行 temp 为大于或等于 101 的整数的 JSON 消息，并检查订阅结果和失败日志。"
---

# 拒绝未通过 Schema 验证的消息

创建一条验证规则，只放行 `temp` 为大于或等于 101 的整数的 JSON 消息。先在订阅端确认能收到有效消息，再检查无效消息对应的失败指标和日志。

## 前提条件

准备 EMQX 企业版测试部署，确认具有 Dashboard **Smart Data Hub** 的访问权限，并安装 [MQTTX CLI](https://mqttx.app/zh/cli)。示例连接 `127.0.0.1:1883`，请按部署调整服务端地址和安全设置。

验证会作用于原始发布。请将其限定在测试主题 `emqx/validation/temperature`，以免影响现有流量。如果只想筛选规则动作的输入，同时保持正常 MQTT 投递，请[使用带有 `schema_check` 的规则](schema-registry-example-json.md)。

<a id="1-register-the-input-schema"></a>

## 注册输入 Schema

打开 **Smart Data Hub** -> **Schema Registry** -> **内部 Schema** -> **创建**。将名称设为 `temperature_schema`，类型设为 **JSON Schema**，然后填写：

```json
{
  "$schema": "http://json-schema.org/draft-06/schema#",
  "type": "object",
  "properties": {
    "id": {"type": "string"},
    "temp": {"type": "integer", "minimum": 101}
  },
  "required": ["id", "temp"]
}
```

点击**创建**。其他受支持的草案及限制请参见 [支持的 JSON Schema 草案](schema-registry-example-json.md#支持的-json-schema-草案)。

<a id="2-apply-the-validator-to-the-sample-topic"></a>

## 为示例主题配置验证

进入 **Smart Data Hub** -> **Schema 验证** -> **创建**，填写以下字段。

| 设置 | 值 |
| --- | --- |
| **名称** | `temperature_validator` |
| **消息源主题** | `emqx/validation/temperature` |
| **验证策略** | **全部通过** |
| **验证列表** | 选择 **JSON Schema**，再选择 `temperature_schema`。 |
| **失败后的操作** | **丢弃消息** |
| **输出日志** | 启用 |
| **日志级别** | `warning` |

可填写**备注**，方便在 Dashboard 中识别此验证。

创建后确认验证已启用。一个验证可以匹配多个主题或主题过滤器。对于同一个验证，**全部通过**要求每项检查都通过，**任意通过**在有一项通过时即结束并通过。检查可以使用 JSON Schema、Avro、Protobuf 或规则引擎 SQL。

<a id="3-verify-accepted-and-rejected-data"></a>

## 验证通过和拒绝的消息

在终端 A 启动订阅者并等待订阅确认：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-sub -t emqx/validation/temperature
```

在终端 B 发布有效数据：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-pub -t emqx/validation/temperature -m '{"id":"validation-001","temp":102}'
```

订阅者应收到 `validation-001`，其 `temp` 为 `102`。对应验证的**成功**计数应增加。

发布无效数据：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-pub -t emqx/validation/temperature -m '{"id":"validation-002","temp":100}'
```

订阅者应收不到 `validation-002`。确认**失败**计数增加，且日志包含 `temperature_validator`、`validation_failed` 和操作 `drop`。再发送一条 ID 为 `validation-003` 的有效消息，确认能收到，以排除订阅者断开的情况。

## 处理顺序和失败行为

EMQX 先检查发布权限，再使用匹配的验证检查输入。通过验证的消息继续进入转换、规则处理和订阅投递流程。

| 失败后的操作 | 效果 |
| --- | --- |
| **丢弃消息** | 停止处理并丢弃原始发布。 |
| **断开连接并丢弃消息** | 丢弃消息并断开发布者连接。 |
| **忽略** | 此次验证失败不会导致原始发布被拒绝。 |

对于 MQTT 5.0，被拒绝的 QoS 1 发布可能在 PUBACK 中返回原因码 131（`Implementation Specific Error`），QoS 2 使用 PUBREC。QoS 0 没有发布确认。请核对订阅投递结果和验证日志。

本示例将失败日志级别设为 `warning`。通过配置文件或 API 配置验证器时，须显式指定验证策略。省略 `log_failure.level` 时，配置 Schema 默认使用 `info`。设为 `none` 可关闭失败日志。可通过规则事件 `$events/schema_validation/failed` 将失败信息发送到其他主题或外部系统。请避免让失败消息重新进入同一条验证路径。

## 排查和监控

| 现象 | 排查方法 |
| --- | --- |
| 订阅者收到两条测试消息 | 确认验证已启用、主题匹配，且失败操作为**丢弃消息**。 |
| 两条消息均失败 | 检查 Schema 选择是否正确，以及 `temp` 是否为 JSON 整数。带引号的值为字符串。 |
| 验证计数未变化 | 先确认服务端、主题和启用状态，再排查 Schema。 |
| 仅在添加另一项验证后才出现失败 | 检查验证顺序和所有匹配的主题过滤器。 |

点击验证名称可查看**总数**、**成功**、**失败**、当前速率、五分钟速率及历史最大速率。计数可重置。Prometheus 通过 `/prometheus/schema_validation` 提供这些指标。

## 修改或移除验证

使用**设置**进行编辑，使用启用开关暂停验证，或通过**更多**调整顺序或删除。清理时请停止订阅者，停用或删除 `temperature_validator`，并在确认没有其他依赖后移除 `temperature_schema`。

使用配置文件时，请参见 [`schema_validation` 配置参考](https://docs.emqx.com/zh/enterprise/v@EE_VERSION@/hocon/)。通过 `/schema_validations` 管理验证的方法请参见 [REST API 参考](https://docs.emqx.com/en/enterprise/v@EE_MINOR_VERSION@/admin/api-docs.html)。
