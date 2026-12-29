---
description: "在规则 SQL 中使用 jq 转换、遍历或拆分 JSON 数据。"
---

# 使用 jq 转换 JSON

当规则需要遍历或过滤 JSON 数据，而用 SQL 表达较复杂时，可以在规则 SQL 中使用 `jq`。函数返回一个结果数组。结合 `FOREACH` 可对每个结果分别执行动作。

## 转换温度读数

此示例保留读数 ID 和摄氏温度，并计算对应的华氏温度。

### 在 Dashboard 中测试 SQL

在 Dashboard 中，进入 **集成** → **规则** → **创建**，输入以下 SQL。

```sql
SELECT
  first(jq('{
    id: .id,
    temperature_c: .temperature,
    temperature_f: (.temperature * 1.8 + 32)
  }', payload)) AS reading
FROM "emqx/jq/temperature"
```

1. 开启 **试一试**，将测试目标设为 **SQL**。
2. 将数据来源设为 **消息发布**，**主题**设为 `emqx/jq/temperature`。
3. 在 **消息正文**中输入以下 JSON。

   ```json
   {"id":"jq-001","temperature":10}
   ```

4. 点击 **运行测试**，在**输出结果**中确认 `reading` 包含以下对象。

   ```json
   {"id":"jq-001","temperature_c":10,"temperature_f":50}
   ```

此处的 jq 程序生成一个对象。`jq()` 将其放入数组，`first()` 取出该对象并命名为 `reading`。

### 验证 MQTT 投递

1. 添加[重新发布动作](rule-get-started.md#add-republish-action)。将**主题**设为 `emqx/jq/result`，**消息内容**设为 `${reading}`，然后保存规则。
2. 在 MQTT 客户端订阅 `emqx/jq/result`。
3. 将测试 SQL 时使用的 JSON 发布到 `emqx/jq/temperature`。

订阅端应收到与 SQL 测试结果中 `reading` 相同的 JSON 对象。模板 `${reading}` 将该对象用作重发布消息的消息体。JSON 字段顺序和数字格式可能不同。

## jq 函数

::: warning 重要提示

从 EMQX 6.3.3 起，规则 SQL 中运行的 jq 程序通过 `env` 或 `$ENV` 访问环境变量时，只能得到空对象。查找任何变量都会返回 `null`。如需读取操作系统环境变量，请在 jq 程序之外调用[规则 SQL 的 `getenv` 函数](rule-sql-builtin-functions.md#系统函数)。例如，`getenv('FOO')` 读取 `EMQXVAR_FOO`。

:::

在规则 SQL 中，使用以下格式调用 `jq`。

```
jq('<JQ_program>', '<JSON_input>', <timeout_value>)
```

| 参数 | 说明 |
| --- | --- |
| `<JQ_program>` | 包含有效 jq 程序的字符串。 |
| `<JSON_input>` | 传给 jq 程序的 JSON 编码字符串或对象。 |
| `<timeout_value>` | 可选超时时间，单位为毫秒，默认 10 秒。 |

`jq` 返回程序生成的结果列表。如果程序抛出异常或未在超时前完成，函数会报错。对于耗时较长的表达式，可显式指定超时，也可通过 `rule_engine.jq_function_default_timeout` 调整默认值。

## 示例

### 读取和转换 JSON 数据

下例演示如何用 jq 读取字段、构造对象和计算新值。

```sql
jq('.', '{"temperature": 10}') =
[json_decode('{"temperature": 10}')]

jq('.', json_decode('{"temperature": 10}')) =
[json_decode('{"temperature": 10}')]

jq('.temperature', '{"temperature": 10}') =
[10]

jq('{temperature_C:.temperature,
     temperature_F: (.temperature * 1.8 + 32)}',
   '{"temperature": 10}') =
[json_decode('{"temperature_C": 10, "temperature_F": 50}')]

jq('.temperature,(.temperature * 1.8 + 32)', '{"temperature": 10}') =
[10, 50]
```

### 去掉极值后计算平均值

以下 JSON 包含日期和多个传感器的读数。

```json
{
  "date": "2020-04-24",
  "sensors": [
    {
      "name": "a",
      "data": [3, 1, 2, 4, 5, 5]
    },
    {
      "name": "b",
      "data": [1, -100, 2, 3, 4, 5, 2000]
    },
    {
      "name": "c",
      "data": [3, 7, 9]
    }
  ]
}
```

结合 `FOREACH`，可为每个传感器生成一条结果。每条结果包含日期，以及对读数排序并按示例条件去掉首尾值后计算的平均值。

```sql
FOREACH   jq('def rem_first:
                 if length > 2 then del(.[0]) else . end;
              def rem_last:
                 if length > 1 then del(.[-1]) else . end;
              .date as $date |
              .sensors[] |
                (.data | sort | rem_first | rem_last | add / length) as $average |
                {$average, $date}',
             payload)
FROM    "jq_demo/complex_rule/jq/#"
```

三条结果的消息体如下。

```json
{
  "average": 3.5,
  "date": "2020-04-24"
}
```

```json
{
  "average": 3,
  "date": "2020-04-24"
}
```

```json
{
  "average": 7,
  "date": "2020-04-24"
}
```

### 按传感器类型拆分消息

下例把包含多个传感器读数的消息按类型拆分。jq 生成包含 `sensor_type` 和 `value` 的对象，供 `FOREACH` 逐个处理。`DO` 选择输出字段，`FROM` 将规则限定在匹配 `car/measurements` [主题过滤器](rule-sql-events-and-fields.md)的消息。

```sql
FOREACH
    -- jq returns an array of results
    jq('
       [{
         sensor_type: "temperature",
         value: .temperature
        },
        {
         sensor_type: "humidity",
         value: .humidity
        },
        {
         sensor_type: "pressure",
         value: .pressure
        },
        {
         sensor_type: "light",
         value: .light
        },
        {
         sensor_type: "battery",
         value: .battery
        },
        {
         sensor_type: "speed",
         value: .speed
        }] | .[]',
        payload) as sensor
DO
    payload.client_id,
    payload.timestamp,
    sensor.sensor_type,
    sensor.value
FROM "car/measurements"
```

### 遍历传感器类型拆分消息

也可以先保存输入对象和传感器类型列表，再遍历该列表，为每种类型生成一个对象。

```sql
FOREACH
    jq('
       # Save the input
       . as $payload |

       # All sensor types
       [
         "temperature",
         "humidity",
         "pressure",
         "light",
         "battery",
         "speed"
       ] as $sensor_types |

       # Output an object for each sensor type
       $sensor_types[] |
       {
         client_id: $payload.client_id,
         timestamp: $payload.timestamp,
         sensor_type: .,
         value: $payload[.]
       }
       ',
       payload) as sensor
FROM "car/measurements"
```

## jq 语言参考

- [jq 文档](https://jqlang.org/manual/v1.8/)
- [jq 在线练习环境](https://jqplay.org/)
- [EMQX jq 介绍视频](https://www.youtube.com/watch?v=_GwF8zvhNcQ)

## 检查结果数量和失败情况

在为 `FOREACH` 规则绑定 Sink 之前，先检查 SQL 的结果数量和每条结果的值。若 jq 程序只输出一个数组，`jq()` 返回的结果就只有一个元素，即该数组。若希望数组成员各自成为一条结果，可在 jq 表达式末尾加上 `| .[]`。

如果 jq 程序报错或超时，SQL 执行会失败。查看规则测试的错误信息和规则指标，确认消息体结构并简化表达式。SQL 测试通过后，还应在接收端确认动作的投递结果。
