---
description: "Schema Registry manages schema definitions used to encode, decode, and validate MQTT payloads in rules, Schema Validation, and Message Transformation."
---

# Schema Registry Reference

Schema Registry manages schema definitions used to encode, decode, and validate MQTT payloads. Rules, Schema Validation, and Message Transformation refer to local schemas by name. EMQX can also retrieve Avro schemas from an external Confluent Schema Registry.

## Choose a Schema Type

| Type | Purpose | Task |
| --- | --- | --- |
| Avro | Converts between an Avro binary record and a decoded map. | [Convert Avro records](schema-registry-example-avro.md) |
| Protobuf | Converts between binary data and a decoded map for a named message type. | [Convert Protobuf messages](schema-registry-example-protobuf.md) |
| JSON Schema | Validates JSON data; it is not an encoding format. | [Filter a rule with JSON Schema](schema-registry-example-json.md) |
| External HTTP | Calls a custom service for encoding or decoding. | [Use an HTTP codec](schema-registry-example-external-http.md) |

Use the schema name when calling a codec or check from a rule, selecting a validator schema, or configuring a message transformation.

Create these definitions under **Smart Data Hub -> Schema Registry -> Internal**. Protobuf can be entered as one schema or uploaded as a bundle; the [Protobuf task](schema-registry-example-protobuf.md) explains the entry-file requirement.

**External HTTP** is different from an **external Confluent Schema Registry**. The HTTP codec runs your conversion logic. The external registry supplies Avro schemas to EMQX during rule processing.

## Local Codec Functions

Local Avro and Protobuf codecs use registered schemas to encode maps and decode binary payloads.

![Schema Registry uses separate Avro and Protobuf codecs and schemas](./assets/schema-registry-codecs.svg)

| Function | Input -> output |
| --- | --- |
| `schema_encode(SchemaName, Map)` | Map -> Avro binary |
| `schema_decode(SchemaName, Bytes)` | Avro binary -> map |
| `schema_encode(SchemaName, Map, MsgType)` | Map -> Protobuf binary of `MsgType` |
| `schema_decode(SchemaName, Bytes, MsgType)` | Protobuf binary of `MsgType` -> map |
| `schema_check(SchemaName, MapOrBytes)` | Returns `true` or `false` for a check against the registered schema |
| `schema_check(SchemaName, MapOrBytes, MsgType)` | Returns `true` or `false` for a check against a Protobuf message type |

An external HTTP schema uses the two-argument encode/decode functions and the [HTTP request/response contract](schema-registry-example-external-http.md#external-http-api-specification).

For JSON input to an encoder, decode it first:

```sql
SELECT schema_encode('avro_user', json_decode(payload)) AS encoded
FROM "avro_in"
```

Changing a schema can affect every rule or pipeline that refers to its name. Check those consumers and their device-side schema compatibility before replacing or removing a shared definition.

<a id="rule-engine-internal-data-format-map"></a>

## Maps and JSON in Rule SQL

The rule engine represents decoded JSON objects as maps. Use dot notation to read their fields.

Decode JSON to an alias before reusing it:

```sql
SELECT json_decode(payload) AS p
FROM "t/#"
WHERE p.x = p.y
```

For payload `{"x":1,"y":1}`, the selected result has `p` containing both fields. The alias makes the decoded value available in later expressions. `json_encode` converts a map or array back to JSON bytes.

To decode a publication, a rule calls a codec explicitly, or a [Message Transformation](message-transformation.md) selects one as its source format. Use `schema_check` in a rule's `WHERE` clause to run actions only for inputs that pass the check. [Schema Validation](schema-validation.md) applies checks to the original publication and can reject it before routing.

## JSON Schema Support

EMQX 6.0.4 added draft 2019-09 and 2020-12 alongside draft-03, draft-04, and draft-06. `$schema` selects the version; omitting it uses draft-06. The [JSON Schema task](schema-registry-example-json.md#supported-json-schema-drafts) lists unsupported recursive/dynamic and remote references.

## Manage Local Schemas with the REST API

Use `GET /api/v5/schema_registry` to list local schemas and `POST /api/v5/schema_registry` to create one. Include the unique schema name in the creation request body. Use `GET`, `PUT`, or `DELETE` on `/api/v5/schema_registry/{name}` to retrieve, update, or delete a schema by name.

For request schemas and authentication, see [Access API Specification Endpoints](../../guides/api.md#access-api-specification-endpoints).

## External Schema Registry

Since EMQX 5.8.1, EMQX can retrieve Avro schemas from an external Confluent Schema Registry. Configure it separately from internal schemas.

### Create External Schema Registry in Dashboard

Open **Smart Data Hub -> Schema Registry -> External -> Create** and supply:

| Field | Value |
| --- | --- |
| Name | A name such as `my_external_registry`, used in rule functions. |
| Type | `Confluent`. |
| URL | Your registry endpoint. |
| Authentication | If using **Basic auth**, the registry username and password. |

Create it after confirming the endpoint is reachable from EMQX nodes.

### Configure External Schema Registry via Configuration File

Add this fragment to `etc/base.hocon` before starting EMQX. It shows the configuration shape. Replace the example endpoint and credentials with your deployment's values and use its secret-management process:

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

### Use External Schema Registry in Rule Engine

| Function | Behavior |
| --- | --- |
| `avro_encode(Registry, Map, SchemaID)` | Fetches the Avro schema by integer ID and encodes the map. Retrieved schemas are cached. |
| `avro_decode(Registry, Bytes, SchemaID)` | Fetches the Avro schema by integer ID and decodes the binary payload. Retrieved schemas are cached. |
| `schema_encode_and_tag(LocalSchema, Registry, Map, Subject)` | Registers the local Avro schema with the external registry, encodes the data, and tags it with the returned schema ID. |
| `schema_decode_tagged(Registry, Bytes)` | Decodes a payload that carries an external-registry schema ID. |

The registry name identifies a configured external registry. A schema ID is the integer assigned by Confluent Schema Registry; it is not the local EMQX schema name.

Choose the encoding and decoding functions according to the payload format.

- **Raw Avro data.** `avro_encode(Registry, Map, SchemaID)` produces Avro bytes without a schema ID prefix. Decode these bytes with `avro_decode(Registry, Bytes, SchemaID)`, supplying the same schema ID.
- **Avro data with a Confluent schema ID prefix.** `schema_encode_and_tag` includes the schema ID in the encoded message. Use `schema_decode_tagged` to read that ID and retrieve the schema for decoding.

#### `avro_encode`

Replace `123` with an existing schema ID from your registry:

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

This example requires a local Avro schema named `my_local_avro_schema` and permission to register it under `my_subject`:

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

## Verify the Conversion

Check the result at the receiving application.

- **Encoding.** Decode the received bytes with a compatible client-side schema and compare the fields with the input.
- **Decoding.** Compare the received JSON fields with the original binary record.

For complete setup and verification steps, see the [Avro](schema-registry-example-avro.md), [Protobuf](schema-registry-example-protobuf.md), and [custom HTTP codec](schema-registry-example-external-http.md) examples. If conversion fails, check the schema name, Protobuf message type, external registry credentials, and schema ID as applicable.
