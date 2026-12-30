---
description: "在规则处理和订阅投递之前修改 MQTT 消息正文、主题、QoS、Retain 标志或用户属性。"
---

# 在路由前转换消息

消息转换可以在规则处理和订阅投递之前修改传入消息的正文、主题、QoS、Retain 标志和用户属性。本例把 JSON 正文中的一个字段复制到新字段，并在订阅端验证修改后的消息。

如果只需调整规则动作的输出，请使用[规则 SQL](rule-get-started.md)。

## 前提条件

准备 EMQX 企业版测试部署、可管理 **Smart Data Hub** 的 Dashboard 账号，以及 [MQTTX CLI](https://mqttx.app/zh/cli)。示例使用 `127.0.0.1:1883`，请按实际部署调整连接和安全参数。

使用测试主题 `emqx/transform/temperature`，并确认已有的验证和转换不会干扰本例。

<a id="1-configure-a-json-transformation"></a>

## 配置 JSON 转换

本例保留设备上报的 `temp` 字段，并新增供下游应用使用的 `temperature_c` 字段。消息正文 `{"temp":23}` 会变为 `{"temp":23,"temperature_c":23}`。

进入 **Smart Data Hub** -> **消息转换** -> **创建**，填写以下字段。

| 字段 | 值 | 说明 |
| --- | --- | --- |
| **名称** | `copy_temperature` | 在 Dashboard 列表中标识此转换。 |
| **消息源主题** | `emqx/transform/temperature` | 对发布到此主题的消息应用转换。 |
| **源格式** | **JSON** | 解码传入的 JSON 正文，以便读取和修改字段。 |
| **目标格式** | **JSON** | 将修改后的正文编码为 JSON。 |
| **属性** | `payload.temperature_c` | 要写入的字段。 |
| **目标值** | `payload.temp` | 要写入的值，取自原始正文的 `temp`。 |
| **失败后的操作** | **丢弃消息** | 转换失败时丢弃原始消息。 |
| **输出日志** | 启用 | 转换失败时记录日志。 |
| **日志级别** | `warning` | 失败日志的级别。 |

一个转换可以匹配多个主题或主题过滤器。本例只配置 `emqx/transform/temperature`。

<a id="2-preview-with-sample-data"></a>

## 使用示例数据预览

点击**预览**。在输入消息的上下文中，将**主题**设为 `emqx/transform/temperature`，**QoS** 设为 `0`，**Retain** 设为 `false`。填入以下消息正文：

```json
{"id":"transform-001","temp":23}
```

如果表达式引用了发布者信息，还需在预览中填写用户名或客户端 ID。

点击**执行转换**。确认输出正文包含：

```json
{"id":"transform-001","temp":23,"temperature_c":23}
```

![消息转换预览显示输入 JSON 和 temperature_c 为 23 的结果，截图为英文界面](./assets/message-transform-preview.jpg)

创建并启用转换。预览只使用提供的上下文，接下来请通过实际发布验证。

<a id="3-verify-delivery"></a>

## 验证投递

在终端 A 订阅并等待确认：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-sub -t emqx/transform/temperature
```

在终端 B 发布输入消息：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m '{"id":"transform-001","temp":23}'
```

确认终端 A 收到 `transform-001`，其中 `temp` 和 `temperature_c` 均为 `23`。JSON 字段顺序可能不同。

要测试 JSON 解码失败的情况，发布无效的 JSON：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m 'not-json-transform-002'
```

配置**丢弃消息**后，订阅者应收不到此消息。确认转换的**失败**计数增加，且日志中记录了该错误。再发布一条有效消息，确认订阅者仍在线：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m '{"id":"transform-003","temp":23}'
```

终端 A 应收到 `transform-003`，其中 `temp` 和 `temperature_c` 均为 `23`。

## 多个转换如何执行

EMQX 按配置顺序执行匹配到的多个转换。

1. 检查发布权限，执行匹配的 [Schema 验证](schema-validation.md)。
2. 执行匹配的转换。
3. 对转换后的消息执行规则处理并投递给订阅者。

配置多个转换时，请注意以下行为。

- **按原始主题匹配一次。** EMQX 根据传入主题选出要执行的转换。例如，消息发布到 `t`，某个转换将主题改为 `acme/t` 后，为 `t` 选出的其余转换仍会执行，并处理已更新的消息，包括新主题。只匹配 `acme/t` 的转换不会加入此次处理。
- **后续转换可以复用解码后的数据。** 前一个转换解码正文后，后续转换可直接读取或修改字段。后续转换的**源格式**使用 **None**，避免再次解码。如果还需将解码后的数据传给下一个转换，则将**目标格式**也设为 **None**。最后一个转换应使用 **JSON** 等编码器生成可发送给订阅者的字节序列。正文已是字节序列时，可省略最后的编码。

## 支持的消息正文格式

通过**源格式**选择如何解码输入，通过**目标格式**选择如何编码结果。

| 源格式或目标格式 | 要求 |
| --- | --- |
| None | 由其他步骤完成对应的解码或编码。 |
| JSON | 使用 JSON 解码或编码。 |
| Avro | 需要已注册的 Avro Schema。 |
| Protobuf | 需要已注册的 Protobuf Schema 和消息类型。 |
| 自定义（外部 HTTP） | 需要已注册的自定义 HTTP 编解码器和可访问的服务。 |

参见 [Schema Registry](schema-registry.md)了解如何创建编解码器。

## 属性操作

每项操作都会为一项消息属性写入值。通过**属性**指定写入位置，通过**目标值**指定写入的值或表达式。

| 写入位置 | 行为 |
| --- | --- |
| `payload` | 替换整个消息正文。 |
| `payload.x.y` | 设置结构化正文中的嵌套字段。 |
| `topic` | 更改后续处理使用的 MQTT 主题。 |
| `qos` | 设置消息 QoS。 |
| `retain` | 设置 Retain 标志。 |
| `user_property.key` | 设置一项 MQTT 用户属性，`user_property` 后只填写一个键。 |

目标值可以复制 `payload.temp`、`topic`、`qos` 或 `retain` 等字段，也可对 [Variform 表达式](../../guides/configuration/configuration.md#variform-表达式)求值。Variform 和规则 SQL 使用不同的表达式语法，请按转换目标值支持的语法填写。

## 失败处理

解码、属性操作或编码失败时，EMQX 根据**失败后的操作**决定是否继续处理消息。

| 失败后的操作 | 效果 |
| --- | --- |
| **丢弃消息** | 停止处理并丢弃消息。 |
| **断开连接并丢弃消息** | 丢弃消息并断开发布者的连接。 |
| **忽略** | 保留失败转换执行前的消息，再执行下一个匹配的转换。之前成功的转换结果仍有效。 |

对于 MQTT 5.0，被拒绝的 QoS 1 发布可能在 PUBACK 中返回原因码 131（`Implementation Specific Error`），QoS 2 使用 PUBREC。QoS 0 没有发布确认。请结合订阅端和日志验证结果。

失败日志默认开启，级别为 `warning`。如需自定义失败处理，可使用 `$events/message_transformation/failed` 事件。

## 通过配置文件配置转换

本例将 Avro 正文转换为 JSON，并在主题中加入发布客户端的租户信息。使用前先注册名为 `myschema` 的 Avro Schema，并为发布客户端配置 `tenant` 客户端属性。

启动 EMQX 前，将以下配置加入 `etc/base.hocon`。该转换应用于发布到 `t` 的消息，并从 `client_attrs.tenant` 读取租户值。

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

例如，客户端属性为 `tenant = acme` 时，EMQX 将消息主题从 `t` 改为 `acme/t`。订阅 `acme/t` 的客户端将收到编码为 JSON 的正文。

配置文件的位置和优先级请参见[配置文件](../../guides/configuration/configuration.md)。如需通过 `/api/v5/message_transformations` 管理转换，请打开 EMQX Dashboard 监听器上的 `/api-spec.html`，查阅消息转换操作。有关认证和访问方法，请参见 [REST API](../../guides/api.md)。

## 排查和监控

如果输出未变化，请检查启用状态、主题匹配、输入输出格式和写入位置。如果处理失败，查看日志中的表达式或编解码错误。存在多个匹配的转换时，检查执行顺序以及各步骤要求的正文类型。

点击转换名称可查看**总数**、**成功**、**失败**、当前速率、五分钟速率和历史最大速率。计数可重置，也可从 Prometheus 端点 `/prometheus/message_transformation` 获取。

## 管理和清理

通过**设置**编辑转换，可用启用开关暂停转换，也可在**更多**中调整顺序或删除。

验证完成后，停止 MQTT 订阅者。在 **Smart Data Hub** -> **消息转换**中找到示例转换 `copy_temperature`。如果要留作后用，关闭该行的启用开关。如果不再需要，通过**更多** -> **删除**移除。请保留仍在使用的转换。
