---
description: "使用 JSON Schema 筛选规则输入，仅重新发布恰好包含两个整数的 JSON 数组。"
---

# 使用 JSON Schema 筛选规则输入

本例只重新发布恰好包含两个整数的 JSON 数组。未通过检查的消息不会触发重新发布动作，订阅原主题的客户端仍可收到原消息。若要在路由前拒绝无效发布，请使用 [Schema 验证](schema-validation.md)。

## 前提条件

本例使用 JSON Schema 2020-12 草案，需要 EMQX 企业版 6.0.4 或更高版本、可管理 Schema 与规则的 Dashboard 账户，以及 [MQTTX CLI](https://mqttx.app/zh/cli)。示例连接本地测试节点 `127.0.0.1:1883`，请按实际部署调整端点和安全设置。

<a id="1-register-the-schema"></a>

## 注册 Schema

进入 **Smart Data Hub** -> **Schema Registry** -> **内部 Schema** -> **创建**。将名称设为 `json_array`，选择 **JSON Schema** 并输入：

```json
{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "type": "array",
  "prefixItems": [
    {"type": "integer"},
    {"$ref": "#/prefixItems/0"}
  ],
  "minItems": 2,
  "maxItems": 2
}
```

点击**创建**。`prefixItems` 描述数组中的各个位置，示例中的本地引用让第二个值也接受相同的整数检查。`minItems` 和 `maxItems` 共同限定数组只能包含两个值。

<a id="2-attach-the-schema-check-to-a-rule"></a>

## 在规则中添加 Schema 检查

进入**数据集成** -> **规则** -> **创建**。将规则 ID 设为 `validate_json_array`，输入：

```sql
SELECT *
FROM "t/json"
WHERE schema_check('json_array', payload)
```

添加**重新发布**动作，将主题设为 `validated/json`，消息内容设为 `${payload}`，QoS 设为 `0`，Retain 设为 `false`，并启用**直接投递**。保存规则。Schema 检查返回 `false` 时，该输入不会触发动作。

## 验证匹配和不匹配的消息

先在 Dashboard 中测试 SQL。

1. 打开 `validate_json_array`，开启**试一试**，选择 **SQL** 作为测试目标。
2. 选择**消息发布**作为数据源。将**主题**设为 `t/json`，**消息内容**设为 `[1, 2]`，点击**运行测试**。**输出结果**应包含输入的消息正文。
3. 将输入改为 `[1, "two"]` 并再次测试，预期显示 `SQL Not Match`。

然后通过 MQTT 客户端验证实际投递。在终端 A 订阅并等待确认：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i json-schema-sub -t validated/json
```

在终端 B 发布有效数据：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i json-schema-pub -t t/json -m '[1, 2]'
```

终端 A 应在 `validated/json` 上收到 `[1, 2]`。接下来发布一条第二个元素无法通过整数检查的消息：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i json-schema-pub -t t/json -m '[1, "two"]'
```

规则会跳过此消息的**重新发布**动作。因此，订阅 `validated/json` 的客户端应收不到该消息，订阅 `t/json` 的客户端仍可按正常 MQTT 流程接收它。再向 `t/json` 发布 `[3, 4]`，确认 `validated/json` 的订阅者仍能接收匹配的消息。

## 支持的 JSON Schema 草案

自 EMQX 6.0.4 起，Schema Registry 支持 draft-03、draft-04、draft-06、draft 2019-09 和 draft 2020-12。通过 `$schema` 选择草案版本，省略时使用 draft-06。

| 草案 | 限制 |
| --- | --- |
| 2019-09 | 不支持 `$recursiveRef` 和远程 Schema 引用。 |
| 2020-12 | 不支持 `$dynamicRef` 和远程 Schema 引用。 |

使用不受支持的关键字会产生验证错误。请使用所选草案中受支持的关键字。

## 有效消息被筛除时如何排查

确认 `schema_check()` 的第一个参数与已注册的 Schema 名一致，规则输入主题为 `t/json`，且正文是恰好有两个整数的 JSON 数组。包含数组文本的字符串，以及包含三个元素的数组，都不会满足此条件。通过**试一试**排查解析或不支持的关键字错误。

## 清理

停止订阅者。在**数据集成** -> **规则**中停用 `validate_json_array` 以保留配置，或在示例完成后将其删除。删除 `json_array` 前，请确认没有规则或验证仍引用它，包括已停用但保留的示例规则。
