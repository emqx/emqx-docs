---
description: "スキーマレジストリは、ルール、スキーマ検証、およびメッセージ変換で使用されるMQTTペイロードのエンコード、デコード、検証に用いるスキーマ定義を管理します。"
---

# スキーマレジストリ リファレンス

スキーマレジストリは、MQTTペイロードのエンコード、デコード、および検証に使用されるスキーマ定義を管理します。ルール、スキーマ検証、およびメッセージ変換は、ローカルスキーマを名前で参照します。EMQXは、外部のConfluentスキーマレジストリからAvroスキーマを取得することも可能です。

## スキーマタイプの選択

| タイプ | 用途 | タスク |
| --- | --- | --- |
| Avro | Avroバイナリレコードとデコード済みマップ間の変換。 | [Avroレコードの変換](schema-registry-example-avro.md) |
| Protobuf | バイナリデータと名前付きメッセージタイプのデコード済みマップ間の変換。 | [Protobufメッセージの変換](schema-registry-example-protobuf.md) |
| JSON Schema | JSONデータの検証。エンコード形式ではありません。 | [JSON Schemaでルールをフィルタリング](schema-registry-example-json.md) |
| External HTTP | エンコードまたはデコードのためのカスタムサービスを呼び出します。 | [HTTPコーデックの使用](schema-registry-example-external-http.md) |

コーデックの呼び出しやルールからのチェック、バリデータスキーマの選択、メッセージ変換の設定時にはスキーマ名を使用します。

これらの定義は **Smart Data Hub -> Schema Registry -> Internal** の下で作成します。Protobufは単一スキーマとして入力するか、バンドルとしてアップロードできます。[Protobufタスク](schema-registry-example-protobuf.md)では入力ファイルの要件を説明しています。

**External HTTP** は **外部Confluentスキーマレジストリ**とは異なります。HTTPコーデックは変換ロジックを実行し、外部レジストリはルール処理中にEMQXへAvroスキーマを提供します。

## ローカルコーデック関数

ローカルのAvroおよびProtobufコーデックは、登録されたスキーマを用いてマップのエンコードとバイナリペイロードのデコードを行います。

![スキーマレジストリはAvroとProtobufの別々のコーデックとスキーマを使用します](./assets/schema-registry-codecs.svg)

| 関数 | 入力 -> 出力 |
| --- | --- |
| `schema_encode(SchemaName, Map)` | マップ -> Avroバイナリ |
| `schema_decode(SchemaName, Bytes)` | Avroバイナリ -> マップ |
| `schema_encode(SchemaName, Map, MsgType)` | マップ -> `MsgType`のProtobufバイナリ |
| `schema_decode(SchemaName, Bytes, MsgType)` | `MsgType`のProtobufバイナリ -> マップ |
| `schema_check(SchemaName, MapOrBytes)` | 登録スキーマに対するチェック結果を`true`または`false`で返す |
| `schema_check(SchemaName, MapOrBytes, MsgType)` | Protobufメッセージタイプに対するチェック結果を`true`または`false`で返す |

外部HTTPスキーマは、引数2つのエンコード／デコード関数と[HTTPリクエスト／レスポンス契約](schema-registry-example-external-http.md#external-http-api-specification)を使用します。

エンコーダへのJSON入力は、まずデコードしてください：

```sql
SELECT schema_encode('avro_user', json_decode(payload)) AS encoded
FROM "avro_in"
```

スキーマを変更すると、その名前を参照するすべてのルールやパイプラインに影響します。共有定義を置き換えたり削除する前に、それらの利用者とデバイス側のスキーマ互換性を確認してください。

<a id="rule-engine-internal-data-format-map"></a>

## ルールSQLにおけるマップとJSON

ルールエンジンは、デコード済みJSONオブジェクトをマップとして表現します。ドット表記でフィールドを参照してください。

再利用する前にJSONをエイリアスにデコードします：

```sql
SELECT json_decode(payload) AS p
FROM "t/#"
WHERE p.x = p.y
```

ペイロードが `{"x":1,"y":1}` の場合、選択結果の`p`は両方のフィールドを含みます。エイリアスにより、後続の式でデコード済み値が利用可能になります。`json_encode`はマップまたは配列をJSONバイトに戻します。

パブリッシュをデコードするには、ルールが明示的にコーデックを呼ぶか、[メッセージ変換](message-transformation.md)がソースフォーマットとして選択します。`schema_check`をルールの`WHERE`句で使うと、チェックを通過した入力に対してのみアクションを実行できます。[スキーマ検証](schema-validation.md)は元のパブリッシュに対してチェックを適用し、ルーティング前に拒否することも可能です。

## JSON Schemaのサポート

EMQX 6.0.4では、draft-03、draft-04、draft-06に加え、draft 2019-09および2020-12をサポートしました。`$schema`でバージョンを選択し、省略時はdraft-06が使用されます。[JSON Schemaタスク](schema-registry-example-json.md#supported-json-schema-drafts)には、サポートされない再帰的／動的およびリモート参照が記載されています。

## REST APIによるローカルスキーマ管理

`GET /api/v5/schema_registry`でローカルスキーマ一覧を取得し、`POST /api/v5/schema_registry`で作成します。作成リクエストボディには一意のスキーマ名を含めてください。`GET`、`PUT`、`DELETE`を`/api/v5/schema_registry/{name}`に対して実行し、名前でスキーマの取得、更新、削除が可能です。

リクエストスキーマや認証については[API仕様エンドポイントへのアクセス](../../guides/api.md#access-api-specification-endpoints)を参照してください。

## 外部スキーマレジストリ

EMQX 5.8.1以降、EMQXは外部ConfluentスキーマレジストリからAvroスキーマを取得可能です。内部スキーマとは別に設定します。

### ダッシュボードで外部スキーマレジストリを作成

**Smart Data Hub -> Schema Registry -> External -> Create** を開き、以下を入力します：

| 項目 | 値 |
| --- | --- |
| Name | ルール関数で使用する名前例：`my_external_registry` |
| Type | `Confluent` |
| URL | レジストリエンドポイント |
| Authentication | **Basic認証**を使う場合はレジストリのユーザー名とパスワード |

EMQXノードからエンドポイントへ到達可能であることを確認してから作成してください。

### 設定ファイルで外部スキーマレジストリを設定

EMQX起動前に`etc/base.hocon`に以下の断片を追加します。設定例のエンドポイントや認証情報は環境に合わせて置き換え、秘密管理プロセスを利用してください：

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

### ルールエンジンで外部スキーマレジストリを使用

| 関数 | 動作 |
| --- | --- |
| `avro_encode(Registry, Map, SchemaID)` | 整数IDでAvroスキーマを取得し、マップをエンコード。取得したスキーマはキャッシュされます。 |
| `avro_decode(Registry, Bytes, SchemaID)` | 整数IDでAvroスキーマを取得し、バイナリペイロードをデコード。取得したスキーマはキャッシュされます。 |
| `schema_encode_and_tag(LocalSchema, Registry, Map, Subject)` | ローカルAvroスキーマを外部レジストリに登録し、データをエンコードして返されたスキーマIDでタグ付けします。 |
| `schema_decode_tagged(Registry, Bytes)` | 外部レジストリのスキーマIDを含むペイロードをデコードします。 |

レジストリ名は設定済みの外部レジストリを識別します。スキーマIDはConfluentスキーマレジストリが割り当てる整数であり、ローカルEMQXスキーマ名ではありません。

ペイロード形式に応じてエンコード／デコード関数を選択してください。

- **生のAvroデータ。** `avro_encode(Registry, Map, SchemaID)`はスキーマIDプレフィックスなしのAvroバイトを生成します。これらは同じスキーマIDを指定して`avro_decode(Registry, Bytes, SchemaID)`でデコードします。
- **ConfluentスキーマIDプレフィックス付きAvroデータ。** `schema_encode_and_tag`はエンコードメッセージにスキーマIDを含めます。`schema_decode_tagged`でIDを読み取り、スキーマを取得してデコードします。

#### `avro_encode`

`123`はレジストリに存在するスキーマIDに置き換えてください：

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

この例では、ローカルAvroスキーマ`my_local_avro_schema`と`my_subject`での登録権限が必要です：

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

## 変換の検証

受信アプリケーションで結果を確認してください。

- **エンコード時。** 受信したバイトを互換性のあるクライアント側スキーマでデコードし、入力フィールドと比較します。
- **デコード時。** 受信したJSONフィールドを元のバイナリレコードと比較します。

完全なセットアップと検証手順は[Avro](schema-registry-example-avro.md)、[Protobuf](schema-registry-example-protobuf.md)、および[カスタムHTTPコーデック](schema-registry-example-external-http.md)の例を参照してください。変換が失敗した場合は、スキーマ名、Protobufメッセージタイプ、外部レジストリの認証情報、スキーマIDをそれぞれ確認してください。
