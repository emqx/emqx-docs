---
description: "查询 EMQX 规则 SQL 的 SELECT、FOREACH 子句、表达式和示例。"
---

# 规则 SQL 语法

每条规则包含一条 SQL 语句。`SELECT` 为每条匹配消息生成一个结果，`FOREACH` 为每个符合条件的数组元素生成一个结果。规则将结果交给动作处理，原始 MQTT 消息仍按其原有流程处理。

操作示例见[创建规则](rule-get-started.md)。选择输入字段时参见[规则数据来源和字段](rule-sql-events-and-fields.md)，转换数据时参见[内置 SQL 函数](rule-sql-builtin-functions.md)。

| 需求 | 参考 |
| --- | --- |
| 选取字段或设置别名 | [SELECT 语句](#select-语句) |
| 选择 MQTT 主题或客户端事件 | [FROM 子句](#from-子句) |
| 根据条件筛选消息 | [WHERE 子句](#where-子句) |
| 遍历和筛选数组元素 | [FOREACH 语句](#foreach-语句) |
| 计算值或根据条件返回结果 | [表达式和运算](#表达式和运算) |

## SELECT 语句

`SELECT` 从消息体和元数据中选取字段。可以为字段设置别名，使用表达式转换字段，并通过 `WHERE` 筛选消息。基本格式如下。

```sql
SELECT <fields_expressions> FROM <topic> [WHERE <conditions>]
```

### FROM 子句

`FROM` 指定消息或事件来源。对于 MQTT 消息，填写主题过滤器。多个来源用逗号分隔。例如，从匹配 `t/#` 或 `my/other/topic` 的主题选择客户端 ID，以及消息体中的 `clientid`。后者通过 `as` 设置别名 `myclientid`。

```sql
SELECT clientid, payload.clientid as myclientid FROM "t/#", "my/other/topic"
```

也可以选择事件主题。例如，查询客户端 `c1` 连接成功时的来源 IP 地址和端口。

```sql
SELECT peername as ip_port FROM "$events/client/connected" WHERE clientid = 'c1'
```

可以在 Dashboard 编辑规则时查看可用事件。字段和主题见[规则数据来源和字段](rule-sql-events-and-fields.md)。

### WHERE 子句

`WHERE` 根据条件筛选输入，可引用元数据、消息体和 `SELECT` 中已定义的别名。引用不存在的字段或变量会导致 SQL 执行失败。

```sql
SELECT * FROM "t/#" WHERE username = 'eric'
```

### 使用表达式

在 `SELECT` 中用表达式转换数据，在 `WHERE` 中用表达式过滤消息。下例将 `clientid` 转为大写并追加后缀，将结果命名为 `cid`。

```sql
SELECT (upper(clientid) + '_UPPERCASE_LETTERS') as cid FROM "t/#"
```

可以用括号控制运算顺序，也可以用点号访问 JSON 消息体中的嵌套字段。

```sql
SELECT (payload.integer_field + 2) * 2 as num FROM "t/#"
```

```sql
SELECT payload.a.b.c.deep as my_field FROM "t/#"
```

在 `WHERE` 中使用 `and` 或 `or` 组合条件。字符串常量使用单引号。

```sql
SELECT * FROM "t/#" WHERE payload.name = 'sensor_1' and payload.temperature > 39
```

## FOREACH 语句

`FOREACH` 遍历数组，对符合条件的每个元素生成一个结果。规则可将结果分别发布到 MQTT 主题或转发给集成动作。

```sql
FOREACH <expression_that_evaluates_to_array> [as <name>]
[DO <fields_expressions>]
[INCASE <condition>]
FROM <topic>
[WHERE <condition>]
```

| 子句 | 是否必选 | 用途 |
| --- | --- | --- |
| `FOREACH` | 是 | 选出要遍历的数组。 |
| `DO` | 否 | 类似于 `SELECT`，选取或转换当前元素的字段。 |
| `INCASE` | 否 | 类似于 `WHERE`，逐个筛选数组元素。 |
| `FROM` | 是 | 选择消息或事件来源。 |
| `WHERE` | 否 | 对整条输入消息应用筛选条件。 |

可用 `as` 为当前元素指定名称。省略时，默认名称为 `item`。先看一个示例，它从同一条消息取出 `field_1` 和 `field_2`，生成两个各含一个 `value` 字段的结果。

```sql
FOREACH jq('.field_1, .field_2', payload)
DO item as value
FROM "t/#"
```

下例遍历 `payload.sensors`，只保留 `idx` 大于或等于 1 的元素。输出包括输入元数据中的时间戳和客户端 ID，以及转换成大写的传感器名称和索引。

```sql
FOREACH
    payload.sensors as sensor
DO
    timestamp,
    clientid,
    upper(sensor.name) as name,
    sensor.idx as idx
INCASE
    sensor.idx >= 1
FROM "t/#"
```

在 Dashboard 中[测试 SQL](rule-get-started.md#添加动作前测试-sql)，并使用以下消息体。应得到 `idx` 为 1 和 2 的两个结果，名称分别为 `T1` 和 `T2`。

```json
{"sensors": [
    {"idx":0, "name":"t0"},
    {"idx":1, "name":"t1"},
    {"idx":2, "name":"t2"}
  ]
}
```

如果要把单个 JSON 对象作为一个元素处理，可以用 `jq('.', payload)` 将 jq 的单个结果放入数组。

```sql
FOREACH jq('.', payload)
DO item.field_1, item.field_2
FROM "t/#"
```

更复杂的转换见 [jq 函数](rule-sql-jq.md)。

## 表达式和运算

`SELECT`、`FOREACH`、`DO`、`INCASE` 和 `WHERE` 均可使用表达式。表达式也可以调用[内置 SQL 函数](rule-sql-builtin-functions.md)。

### 算术运算

| 函数名 |   函数作用            |   返回值   |
| ------ | ------------------- | ---------- |
| `+`    | 加法，或字符串拼接     | 加和，或拼接之后的字符串 |
| `-`    | 减法                | 差值       |
| `*`    | 乘法                | 乘积       |
| `/`    | 除法                | 商值       |
| `div`  | 整数除法             | 整数商值   |
| `mod`  | 取模                 | 模         |

### 比较和逻辑运算

| 函数名 |   函数作用            |   返回值   |
| ------ | ------------------- | ---------- |
| `>` |大于 | true/false |
| `<` | 小于 | true/false |
| `<=` |小于等于 | true/false |
| `>=` | 大于等于 | true/false |
| `<>` | 不等于| true/false |
| `!=` | 不等于 | true/false |
| `=` | 比较两个值是否完全相等 | true/false |
| `=~` | 判断主题是否匹配主题过滤器，仅用于主题匹配 | true/false |
| `and` | 逻辑与 | true/false |
| `or` | 逻辑或 | true/false |

## 更多 SQL 示例

### SELECT 示例

- 从 topic 为 "t/a" 的消息中提取所有字段:

```sql
SELECT * FROM "t/a"
```

- 从 topic 为 "t/a" 或 "t/b" 的消息中提取所有字段:

```sql
SELECT * FROM "t/a","t/b"
```

- 从 topic 能够匹配到 't/#' 的消息中提取所有字段。

```sql
SELECT * FROM "t/#"
```

- 从 topic 能够匹配到 't/#' 的消息中提取 qos、username 和 clientid 字段:

```sql
SELECT qos, username, clientid FROM "t/#"
```

- 从任意主题的消息中提取 `username` 字段，并筛选 `username = 'Steven'`。请尽量避免在实际部署中使用 `#`，因为规则必须检查每条发往 EMQX 的消息。

```sql
SELECT username FROM "#" WHERE username='Steven'
```

- 从任意 topic 的 JSON 消息体(payload) 中提取 x 字段，并创建别名 x 以便在 WHERE 子句中使用。WHERE 子句限定条件为 x = 1。下面这个 SQL 语句可以匹配到消息体 {"x": 1}，但不能匹配到消息体 {"x": 2}:

```sql
SELECT payload.x as x FROM "#" WHERE x = 1
```

- 类似于上面的 SQL 语句，但嵌套地提取消息体中的数据，下面的 SQL 语句可以匹配到 JSON 消息体 {"x": {"y": 1}}:

```sql
SELECT payload FROM "#" WHERE payload.x.y = 1
```

- 在 clientid = 'c1' 连接成功时，提取其来源 IP 地址和端口号:

```sql
SELECT peername as ip_port FROM "$events/client/connected" WHERE clientid = 'c1'
```

- 筛选订阅主题为 `my/topic` 且订阅 QoS 为 1 的客户端 ID:

```sql
SELECT clientid FROM "$events/session/subscribed" WHERE topic = 'my/topic' and qos = 1
```

- 筛选所有订阅主题能匹配到 't/#' 且订阅级别为 QoS 1 的 clientid。注意与上例不同的是，这里用的是主题匹配操作符 **'=~'**，所以会匹配订阅 't' 或 't/+/a' 的订阅事件:

```sql
SELECT clientid FROM "$events/session/subscribed" WHERE topic =~ 't/#' and qos = 1
```

- 对于一个 MQTT 5.0 PUBLISH 消息，筛选出 Key 为 "foo" 的 User Property:

```sql
SELECT pub_props.'User-Property'.foo as foo FROM "t/#"
```

::: tip

- FROM 子句后面的主题需要用双引号 `""`，或者单引号 `''` 引起来。
- WHERE 子句后面接筛选条件，如果使用到字符串需要用单引号 `''` 引起来。
- FROM 子句里如有多个主题，需要用逗号 `","` 分隔。例如 `SELECT * FROM "t/1", "t/2"` 。
- 可以使用 `"."` 符号对 payload 进行嵌套选择。
- 尽量不要给 payload 创建别名，否则会影响运行性能。即尽量不要这么写：`SELECT payload as p`。
- 一些转义字符使用时需要进行反转义，参考 [unescape 函数](./rule-sql-builtin-functions.md#unescapestring-string---string)。
:::

### FOREACH 示例

假设有 ClientID 为 `c_steve`、主题为 `t/1` 的消息，消息体为 JSON 格式，其中 sensors 字段为包含多个 Object 的数组:

```json
{
    "date": "2020-04-24",
    "sensors": [
        {"name": "a", "idx":0},
        {"name": "b", "idx":1},
        {"name": "c", "idx":2}
    ]
}
```

**示例 1：要求将 sensors 里的各个对象，分别作为数据输入重新发布消息到 `sensors/${idx}` 主题，内容为 `${name}`。即最终规则将会发出 3 条消息:**

1) 主题：sensors/0
   内容：a
2) 主题：sensors/1
   内容：b
3) 主题：sensors/2
   内容：c

要完成这个规则，我们需要配置如下动作：

- 动作类型：消息重新发布 (republish)
- 目的主题：sensors/${idx}
- 目的 QoS：0
- 消息内容模板：${name}

以及如下 SQL 语句：

```sql
FOREACH
    payload.sensors as e
DO
    clientid,
    e.name as name,
    e.idx as idx
FROM "t/#"
```

**示例解析:**

这个 SQL 中，FOREACH 子句指定需要进行遍历的数组 sensors，则选取结果为:

```json
[
  {
    "name": "a",
    "idx": 0
  },
  {
    "name": "b",
    "idx": 1
  },
  {
    "name": "c",
    "idx": 2
  }
]
```

FOREACH 语句将会对于结果数组里的每个对象分别执行 "消息重新发布" 动作，所以将会执行重新发布动作 3 次。

**示例 2：要求将 sensors 里的 `idx` 值大于或等于 1 的对象，分别作为数据输入重新发布消息到 `sensors/${idx}` 主题，内容为 `clientid=${clientid},name=${name},date=${date}`。即最终规则将会发出 2 条消息:**

1) 主题：sensors/1
   内容：clientid=c_steve,name=b,date=2020-04-24
2) 主题：sensors/2
   内容：clientid=c_steve,name=c,date=2020-04-24

要完成这个规则，我们需要配置如下动作：

- 动作类型：消息重新发布 (republish)
- 目的主题：sensors/${idx}
- 目的 QoS：0
- 消息内容模板：clientid=${clientid},name=${name},date=${date}

以及如下 SQL 语句：

```sql
FOREACH
    payload.sensors
DO
    clientid,
    item.name as name,
    item.idx as idx,
    payload.date as date
INCASE
    item.idx >= 1
FROM "t/#"
```

**示例解析:**

这个 SQL 中，FOREACH 子句指定需要进行遍历的数组 `sensors`; DO 子句选取每次操作需要的字段，这里我们选了外层的 `clientid` 字段，以及当前 sensor 对象的 `name` 和 `idx` 两个字段，注意 `item` 代表 sensors 数组中本次循环的对象。INCASE 子句是针对 DO 语句中字段的筛选条件，仅仅当 idx >= 1 满足条件。所以 SQL 的选取结果为:

```json
[
  {
    "name": "b",
    "idx": 1,
    "clientid": "c_steve",
    "date": "2020-04-24"
  },
  {
    "name": "c",
    "idx": 2,
    "clientid": "c_steve",
    "date": "2020-04-24"
  }
]
```

FOREACH 语句将会对于结果数组里的每个对象分别执行 "消息重新发布" 动作，所以将会执行重新发布动作 2 次。

在 DO 和 INCASE 语句里，可以使用 `item` 访问当前循环的对象，也可以通过在 FOREACH 使用 `as` 语法自定义一个变量名。所以本例中的 SQL 语句又可以写为：

```sql
FOREACH
    payload.sensors as s
DO
    clientid,
    s.name as name,
    s.idx as idx,
    payload.date as date
INCASE
    s.idx >= 1
FROM "t/#"
```

**示例 3：在示例 2 的基础上，去掉 clientid 字段 `c_steve` 中的 `c_` 前缀**

在 FOREACH 和 DO 语句中可以调用各类 SQL 函数，若要将 `c_steve` 变为 `steve`，则可以把例2 中的 SQL 改为：

```sql
FOREACH
    payload.sensors as s
DO
    nth(2, tokens(clientid,'_')) as clientid,
    s.name as name,
    s.idx as idx,
    payload.date as date
INCASE
    s.idx >= 1
FROM "t/#"
```

另外，FOREACH 子句中也可以放多个表达式，只要最后一个表达式是指定要遍历的数组即可。比如我们将消息体改一下，sensors 外面多套一层 Object：

```json
{
    "date": "2020-04-24",
    "data": {
        "sensors": [
            {"name": "a", "idx":0},
            {"name": "b", "idx":1},
            {"name": "c", "idx":2}
        ]
    }
}
```

则 FOREACH 中可以在决定要遍历的数组之前把 data 选取出来：

```sql
FOREACH
    payload.data as d,
    d.sensors as s
...
```

上述写法等效于直接引用嵌套字段。

```sql
FOREACH
    payload.data.sensors as s
...
```

### CASE 表达式示例

`CASE` 根据条件选择返回值，类似于其他语言中的 if-then-else。

**示例 1：将消息中 x 字段的值范围限定在 0~7 之间。**

```sql
SELECT
  CASE WHEN payload.x < 0 THEN 0
       WHEN payload.x > 7 THEN 7
       ELSE payload.x
  END as x
FROM "t/#"
```

假设消息为:

```json
{"x": 8}
```

则上面的 SQL 输出为:

```json
{"x": 7}
```

### 数组操作示例

**示例 1：创建一个数组，赋值给变量 a:**

```sql
SELECT
  [1,2,3] as a
FROM
  "t/#"
```

下标从 1 开始，上面的 SQL 输出为:

```json
{
  "a": [1, 2, 3]
}
```

**示例 2：从数组中取出第 N 个元素。下标为负数时，表示从数组的右边取:**

```sql
SELECT
  [1,2,3] as a,
  a[2] as b,
  a[-2] as c
FROM
  "t/#"
```

上面的 SQL 输出为:

```json
{
  "b": 2,
  "c": 2,
  "a": [1, 2, 3]
}
```

**示例 3：从 JSON 格式的 payload 中嵌套的获取值:**

```sql
SELECT
  payload.data[1].id as id
FROM
  "t/#"
```

假设消息为:

```json
{"data": [
    {"id": 1, "name": "steve"},
    {"id": 2, "name": "bill"}
]}
```

则上面的 SQL 输出为:

```json
{"id": 1}
```

**示例 4：数组范围(range)操作:**

```sql
SELECT
  [1..5] as a,
  a[2..4] as b
FROM
  "t/#"
```

上面的 SQL 输出为:

```json
{
  "b": [2, 3, 4],
  "a": [1, 2, 3, 4, 5]
}
```

**示例 5：使用下标语法修改数组中的某个元素:**

```sql
SELECT
  payload,
  'STEVE' as payload.data[1].name
FROM
  "t/#"
```

假设消息为:

```json
{"data": [
    {"id": 1, "name": "steve"},
    {"id": 2, "name": "bill"}
]}
```

则上面的 SQL 输出为:

```json
{
  "payload": {
    "data": [
      {"name": "STEVE", "id": 1},
      {"name": "bill", "id": 2}
    ]
  }
}
```
