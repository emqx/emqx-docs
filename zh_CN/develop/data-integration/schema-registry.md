---
description: "了解如何在规则、Schema 验证和消息转换中使用 Schema Registry 对 MQTT 消息正文进行编解码和验证。"
---

# Schema Registry 参考

Schema Registry 管理用于编码、解码和验证 MQTT 消息正文的 Schema。规则、Schema 验证和消息转换可按名称引用内部 Schema。EMQX 还可以从外部 Confluent Schema Registry 获取 Avro Schema。

## 选择 Schema 类型

| 类型 | 用途 | 示例 |
| --- | --- | --- |
| Avro | 在 Avro 二进制记录和解码后的映射之间转换。 | [转换 Avro 记录](schema-registry-example-avro.md) |
| Protobuf | 针对指定的消息类型，在二进制数据和映射之间转换。 | [转换 Protobuf 消息](schema-registry-example-protobuf.md) |
| JSON Schema | 验证 JSON 数据。 | [使用 JSON Schema 筛选规则输入](schema-registry-example-json.md) |
| 外部 HTTP | 调用自定义 HTTP 服务执行编码或解码。 | [使用自定义 HTTP 编解码器](schema-registry-example-external-http.md) |

在规则中调用编解码或检查函数，以及配置 Schema 验证和消息转换时，均通过名称引用对应的 Schema。

在 **Smart Data Hub** -> **Schema Registry** -> **内部 Schema** 中创建上述定义。Protobuf 可直接输入单个 Schema，也可上传包含多个文件的压缩包。入口文件要求参见 [Protobuf 示例](schema-registry-example-protobuf.md)。

外部 HTTP 编解码器由你的 HTTP 服务执行转换逻辑。外部 Confluent Schema Registry 则为 EMQX 的规则处理提供 Avro Schema。

## 本地编解码函数

本地 Avro 和 Protobuf 编解码器使用已注册的 Schema 对映射进行编码，或将二进制消息正文解码为映射。

![Schema Registry 使用各自的 Schema 和编解码器处理 Avro 与 Protobuf 数据](./assets/schema-registry-codecs.svg)

| 函数 | 输入和结果 |
| --- | --- |
| `schema_encode(SchemaName, Map)` | 将映射编码为 Avro 二进制数据。 |
| `schema_decode(SchemaName, Bytes)` | 将 Avro 二进制数据解码为映射。 |
| `schema_encode(SchemaName, Map, MsgType)` | 将映射编码为 `MsgType` 类型的 Protobuf 二进制数据。 |
| `schema_decode(SchemaName, Bytes, MsgType)` | 将 `MsgType` 类型的 Protobuf 二进制数据解码为映射。 |
| `schema_check(SchemaName, MapOrBytes)` | 按已注册的 Schema 检查输入，返回 `true` 或 `false`。 |
| `schema_check(SchemaName, MapOrBytes, MsgType)` | 按指定的 Protobuf 消息类型检查输入，返回 `true` 或 `false`。 |

外部 HTTP Schema 使用带两个参数的编码和解码函数，以及[外部 HTTP 请求和响应约定](schema-registry-example-external-http.md#外部-http-api-规范)。

将 JSON 用作编码器输入时，先解码：

```sql
SELECT schema_encode('avro_user', json_decode(payload)) AS encoded
FROM "avro_in"
```

更改 Schema 可能影响引用它的所有规则和处理流程。替换或移除共享 Schema 前，请核对引用方及设备端 Schema 的兼容性。

<a id="rule-engine-internal-data-format-map"></a>

## 规则 SQL 中的映射和 JSON

规则引擎将解码后的 JSON 对象表示为映射，可通过点号语法读取字段。对 JSON 解码并为结果设置别名后，可以在后续表达式中引用：

```sql
SELECT json_decode(payload) AS p
FROM "t/#"
WHERE p.x = p.y
```

对于 `{"x":1,"y":1}`，查询结果的 `p` 包含这两个字段。`json_encode` 可将映射或数组重新编码为 JSON 字节。

可以在规则中显式调用编解码器，也可以在[消息转换](message-transformation.md)中将其选为源格式。规则的 `WHERE` 子句使用 `schema_check` 时，只有通过检查的输入才会触发动作。[Schema 验证](schema-validation.md)直接检查原始发布，可在路由前拒绝消息。

## JSON Schema 支持

EMQX 6.0.4 在 draft-03、draft-04、draft-06 的基础上新增对 draft 2019-09 和 2020-12 的支持。通过 `$schema` 指定版本，省略时默认使用 draft-06。有关递归引用、动态引用和远程引用的限制，请参见[支持的 JSON Schema 草案](schema-registry-example-json.md#支持的-json-schema-草案)。

## 通过 REST API 管理内部 Schema

使用 `GET /api/v5/schema_registry` 列出内部 Schema，使用 `POST /api/v5/schema_registry` 创建内部 Schema。创建时，在请求体中指定唯一的 Schema 名称。对 `/api/v5/schema_registry/{name}` 发起 `GET`、`PUT` 或 `DELETE` 请求，可按名称查询、更新或删除 Schema。

有关请求结构和认证方式，请参阅[访问 API 规范端点](../../guides/api.md#访问-api-规范端点)。

## 外部 Schema Registry

从 EMQX 5.8.1 起，可以从外部 Confluent Schema Registry 获取 Avro Schema。外部 Registry 与内部 Schema 分开配置。

### 通过 Dashboard 创建外部 Schema Registry

进入 **Smart Data Hub** -> **Schema Registry** -> **外部 Schema Registry** -> **创建**，填写：

| 字段 | 值 |
| --- | --- |
| **名称** | 供规则函数引用的名称，例如 `my_external_registry`。 |
| **类型** | `Confluent` |
| **URL** | Registry 端点。 |
| **认证** | 如果使用 **Basic 认证**，填写 Registry 的用户名和密码。 |

确认各 EMQX 节点能访问此端点，再创建 Registry。

### 通过配置文件配置外部 Schema Registry

启动 EMQX 前，在 `etc/base.hocon` 中加入以下配置。请替换示例地址和凭据，并按部署中的密钥管理流程提供实际密码。

```hocon
schema_registry {
  external {
    my_external_registry {
      type = confluent
      url = "https://confluent.registry.url:8081"
      auth {
        username = "myuser"
        password = "secret"
      }
    }
  }
}
```

### 在规则引擎中使用外部 Schema Registry

| 函数 | 行为 |
| --- | --- |
| `avro_encode(Registry, Map, SchemaID)` | 按整数 ID 从外部 Registry 获取 Avro Schema，并编码映射。EMQX 会缓存获取的 Schema。 |
| `avro_decode(Registry, Bytes, SchemaID)` | 按整数 ID 从外部 Registry 获取 Avro Schema，并解码二进制正文。EMQX 会缓存获取的 Schema。 |
| `schema_encode_and_tag(LocalSchema, Registry, Map, Subject)` | 向外部 Registry 注册本地 Avro Schema，编码数据，并在结果中附上返回的 Schema ID。 |
| `schema_decode_tagged(Registry, Bytes)` | 解码携带外部 Registry Schema ID 的正文。 |

Registry 名称用于选择已配置的外部 Registry。Schema ID 是 Confluent Schema Registry 分配的整数。本地 EMQX Schema 通过其注册名称引用。

请按正文格式选择对应的函数：

- **原始 Avro 字节**：`avro_encode(Registry, Map, SchemaID)` 不会写入 Schema ID 前缀。使用 `avro_decode(Registry, Bytes, SchemaID)` 解码，并提供同一个 Schema ID。
- **带 Confluent Schema ID 前缀的 Avro 数据**：`schema_encode_and_tag` 将 Schema ID 写入编码结果。使用 `schema_decode_tagged` 读取 ID 并获取相应的 Schema 来解码。

#### `avro_encode`

请将 `123` 替换为 Registry 中已有的 Schema ID：

```sql
SELECT
  avro_encode('my_external_registry', json_decode(payload), 123) AS encoded
FROM "t"
```

#### `avro_decode`

```sql
SELECT
  avro_decode('my_external_registry', payload, 123) AS decoded
FROM "t"
```

#### `schema_encode_and_tag`

此示例需要名为 `my_local_avro_schema` 的本地 Avro Schema，以及在 `my_subject` 下注册该 Schema 的权限：

```sql
SELECT
  schema_encode_and_tag(
    'my_local_avro_schema',
    'my_external_registry',
    json_decode(payload),
    'my_subject'
  ) AS encoded
FROM "t"
```

#### `schema_decode_tagged`

```sql
SELECT schema_decode_tagged('my_external_registry', payload) AS decoded
FROM "t"
```

## 验证转换结果

在接收应用处核对结果。

- **编码**：使用兼容的客户端 Schema 解码收到的字节，再逐字段与输入比对。
- **解码**：将收到的 JSON 字段与原始二进制记录中的字段比对。

完整步骤参见 [Avro](schema-registry-example-avro.md)、[Protobuf](schema-registry-example-protobuf.md)和[外部 HTTP 编解码器](schema-registry-example-external-http.md)示例。如果转换失败，请按所用格式检查 Schema 名称、Protobuf 消息类型、外部 Registry 凭据和 Schema ID。
