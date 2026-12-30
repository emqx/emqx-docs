---
description: "スキーマレジストリは、ルール、スキーマ検証、メッセージ変換で MQTT ペイロードをエンコード、デコード、検証するためのスキーマ定義を管理します。"
---

# スキーマレジストリリファレンス

スキーマレジストリは、MQTT ペイロードをエンコード、デコード、検証するためのスキーマ定義を管理します。ルール、スキーマ検証、メッセージ変換はローカルスキーマを名前で参照します。EMQX は外部の Confluent Schema Registry から Avro スキーマを取得することもできます。

<a id="choose-a-schema-type"></a>

## スキーマタイプを選択する

| タイプ | 用途 | タスク |
| --- | --- | --- |
| Avro | Avro バイナリレコードとデコードされた Map を相互変換します。 | [Avro レコードを変換する](schema-registry-example-avro.md) |
| Protobuf | 指定したメッセージタイプのバイナリデータとデコードされた Map を相互変換します。 | [Protobuf メッセージを変換する](schema-registry-example-protobuf.md) |
| JSON Schema | JSON データを検証します。エンコード形式ではありません。 | [JSON Schema でルールをフィルタリングする](schema-registry-example-json.md) |
| External HTTP | エンコードまたはデコード用のカスタムサービスを呼び出します。 | [HTTP コーデックを使用する](schema-registry-example-external-http.md) |

ルールからコーデックまたはチェックを呼び出す場合、検証用のスキーマを選択する場合、メッセージ変換を設定する場合に、スキーマ名を使用します。

**Smart Data Hub -> Schema Registry -> Internal** でこれらの定義を作成します。Protobuf は単一のスキーマを入力するか、バンドルとしてアップロードできます。エントリーファイルの要件については [Protobuf のタスク](schema-registry-example-protobuf.md)を参照してください。

**External HTTP** と**外部 Confluent Schema Registry** は別の機能です。HTTP コーデックではユーザーが用意した変換ロジックを実行します。外部レジストリは、ルール処理時に EMQX に Avro スキーマを提供します。

<a id="local-codec-functions"></a>

## ローカルコーデック関数

ローカルの Avro および Protobuf コーデックは、登録されたスキーマを使用して Map をエンコードし、バイナリペイロードをデコードします。

![スキーマレジストリでは Avro と Protobuf それぞれのコーデックとスキーマを使用する](./assets/schema-registry-codecs.svg)

| 関数 | 入力 -> 出力 |
| --- | --- |
| `schema_encode(SchemaName, Map)` | Map -> Avro バイナリ |
| `schema_decode(SchemaName, Bytes)` | Avro バイナリ -> Map |
| `schema_encode(SchemaName, Map, MsgType)` | Map -> `MsgType` の Protobuf バイナリ |
| `schema_decode(SchemaName, Bytes, MsgType)` | `MsgType` の Protobuf バイナリ -> Map |
| `schema_check(SchemaName, MapOrBytes)` | 登録されたスキーマに対するチェック結果として `true` または `false` を返します。 |
| `schema_check(SchemaName, MapOrBytes, MsgType)` | Protobuf のメッセージタイプに対するチェック結果として `true` または `false` を返します。 |

外部 HTTP スキーマでは、2 引数のエンコード・デコード関数と [HTTP リクエスト・レスポンス仕様](schema-registry-example-external-http.md#external-http-api-specification)を使用します。

エンコーダーへの入力が JSON の場合は、先にデコードしてください。

```sql
SELECT schema_encode('avro_user', json_decode(payload)) AS encoded
FROM "avro_in"
```

スキーマの変更により、その名前を参照するすべてのルールやパイプラインに影響する場合があります。共有定義を置き換えるか削除する前に、それらの利用先とデバイス側のスキーマの互換性を確認してください。

<a id="rule-engine-internal-data-format-map"></a>

<a id="maps-and-json-in-rule-sql"></a>

## ルール SQL の Map と JSON

ルールエンジンはデコードされた JSON オブジェクトを Map として表現します。ドット表記を使用してフィールドを読み取ることができます。

JSON を再利用する前にデコードし、エイリアスを割り当てます。

```sql
SELECT json_decode(payload) AS p
FROM "t/#"
WHERE p.x = p.y
```

ペイロード `{"x":1,"y":1}` の場合、選択された結果の `p` に両方のフィールドが含まれます。エイリアスを割り当てることで後続の式でデコードした値を利用できます。`json_encode` は Map または配列を JSON バイトデータに変換します。

パブリッシュをデコードするには、ルールでコーデックを明示的に呼び出すか、[メッセージ変換](message-transformation.md)でソース形式としてコーデックを選択します。ルールの `WHERE` 句で `schema_check` を使用すると、チェックを通過した入力に対してのみアクションを実行できます。[スキーマ検証](schema-validation.md)では元のパブリッシュを検証し、ルーティング前に拒否することができます。

<a id="json-schema-support"></a>

## JSON Schema のサポート

EMQX 6.0.4 では draft-03、draft-04、draft-06 に加え、draft 2019-09 と 2020-12 のサポートが追加されました。`$schema` によってバージョンを選択し、省略時は draft-06 を使用します。[JSON Schema のタスク](schema-registry-example-json.md#supported-json-schema-drafts)にはサポートされていない再帰参照、動的参照、リモート参照が記載されています。

<a id="manage-local-schemas-with-the-rest-api"></a>

## REST API でローカルスキーマを管理する

ローカルスキーマを一覧表示するには `GET /api/v5/schema_registry`、作成するには `POST /api/v5/schema_registry` を使用します。作成リクエストのボディに一意のスキーマ名を含めてください。名前でスキーマを取得、更新、削除するには、`/api/v5/schema_registry/{name}` に対してそれぞれ `GET`、`PUT`、`DELETE` を使用します。

リクエストスキーマと認証については、[API 仕様エンドポイントへのアクセス](../../guides/api.md#access-api-specification-endpoints)を参照してください。

<a id="external-schema-registry"></a>

## 外部スキーマレジストリ

EMQX 5.8.1 以降、外部の Confluent Schema Registry から Avro スキーマを取得できます。内部スキーマとは別に設定します。

<a id="create-external-schema-registry-in-dashboard"></a>

### ダッシュボードで外部スキーマレジストリを作成する

**Smart Data Hub -> Schema Registry -> External -> Create** を開き、次の項目を指定します。

| フィールド | 値 |
| --- | --- |
| Name | `my_external_registry` など、ルール関数で使用する名前。 |
| Type | `Confluent`。 |
| URL | スキーマレジストリのエンドポイント。 |
| Authentication | **Basic auth** を使用する場合は、レジストリのユーザー名とパスワード。 |

EMQX ノードからエンドポイントにアクセス可能であることを確認してから作成します。

<a id="configure-external-schema-registry-via-configuration-file"></a>

### 設定ファイルで外部スキーマレジストリを設定する

EMQX の起動前に以下の設定を `etc/base.hocon` に追加します。この例は設定の構造を示しています。サンプルのエンドポイントと認証情報を使用環境の値に置き換え、使用環境の機密情報管理手順に従ってください。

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

<a id="use-external-schema-registry-in-rule-engine"></a>

### ルールエンジンで外部スキーマレジストリを使用する

| 関数 | 動作 |
| --- | --- |
| `avro_encode(Registry, Map, SchemaID)` | 整数 ID で Avro スキーマを取得して Map をエンコードします。取得したスキーマはキャッシュされます。 |
| `avro_decode(Registry, Bytes, SchemaID)` | 整数 ID で Avro スキーマを取得してバイナリペイロードをデコードします。取得したスキーマはキャッシュされます。 |
| `schema_encode_and_tag(LocalSchema, Registry, Map, Subject)` | ローカル Avro スキーマを外部レジストリに登録してデータをエンコードし、返されたスキーマ ID を付加します。 |
| `schema_decode_tagged(Registry, Bytes)` | 外部レジストリのスキーマ ID を含むペイロードをデコードします。 |

レジストリ名は設定済みの外部レジストリを識別します。スキーマ ID は Confluent Schema Registry が割り当てる整数であり、EMQX のローカルスキーマ名とは異なります。

ペイロード形式に応じて、エンコード・デコード関数を選択してください。

- **生の Avro データ。** `avro_encode(Registry, Map, SchemaID)` はスキーマ ID のプレフィックスを含まない Avro バイトデータを生成します。これらのバイトデータをデコードするには、同じスキーマ ID を指定して `avro_decode(Registry, Bytes, SchemaID)` を使用します。
- **Confluent スキーマ ID のプレフィックスを含む Avro データ。** `schema_encode_and_tag` はエンコードされたメッセージにスキーマ ID を含めます。`schema_decode_tagged` を使用してその ID を読み取り、デコードに必要なスキーマを取得します。

#### `avro_encode`

`123` はレジストリ内の既存のスキーマ ID に置き換えてください。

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

この例では、`my_local_avro_schema` という名前のローカル Avro スキーマと、`my_subject` に登録するための権限が必要です。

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

<a id="verify-the-conversion"></a>

## 変換を検証する

受信アプリケーションで結果を確認します。

- **エンコード。** 互換性のあるクライアント側のスキーマで受信バイトデータをデコードし、フィールドを入力と比較します。
- **デコード。** 受信した JSON のフィールドと元のバイナリレコードを比較します。

設定と検証の詳しい手順は [Avro](schema-registry-example-avro.md)、[Protobuf](schema-registry-example-protobuf.md)、[カスタム HTTP コーデック](schema-registry-example-external-http.md)の例を参照してください。変換に失敗した場合は、状況に応じてスキーマ名、Protobuf メッセージタイプ、外部レジストリの認証情報、スキーマ ID を確認します。
