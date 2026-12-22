---
description: "EMQX ルール SQL の SELECT と FOREACH の構文、式、フィルタリング条件、使用例を確認できます。"
---

# ルール SQL 構文

各ルールには SQL ステートメントを 1 つだけ記述します。`SELECT` を使用するとマッチしたメッセージごとに 1 つの結果を生成でき、`FOREACH` を使用すると選択した配列の要素ごとに 1 つの結果を生成できます。アクションは選択した結果を受け取ります。SQL だけでは元の MQTT パブリッシュは変更も拒否もされません。

[ルールの作成](rule-get-started.md)から始めてください。入力フィールドを選択するには[データソースとフィールド](rule-sql-events-and-fields.md)、データを変換するには[組み込み関数](rule-sql-builtin-functions.md)を参照してください。

| 目的 | 参照先 |
| --- | --- |
| フィールドの選択または名前の変更 | [`SELECT`](#the-select-statement) |
| MQTT トピックまたはブローカーイベントの選択 | [`FROM`](#the-from-clause) |
| 入力メッセージのフィルタリング | [`WHERE`](#the-where-clause) |
| 配列の分割と要素のフィルタリング | [`FOREACH`](#the-foreach-statement) |
| 値の計算または条件分岐 | [式と演算](#expressions-and-operations) |

<a id="the-select-statement"></a>

## `SELECT` ステートメント

`SELECT` ステートメントは、入力メッセージから特定のフィールドを選択し、フィールド名の変更、データ変換、条件に基づくメッセージのフィルタリングを行います。

ルールエンジンの SQL における `SELECT` ステートメントの基本形式は以下の通りです。

```sql
SELECT <fields_expressions> FROM <topic> [WHERE <conditions>]
```

`SELECT` 句で出力に含めるフィールド（メッセージのペイロードおよびメタデータの両方から）を指定し、`WHERE` 句で特定の条件に基づいてメッセージをフィルタリングできます。

<a id="the-from-clause"></a>

### `FROM` 句

`FROM` 句はクエリのデータソースを指定します。特定のトピックや条件にマッチするイベントからデータを選択できます。

<a id="select-by-topics"></a>

#### トピックによる選択

例えば、トピックパターン `t/#` と `my/other/topic` にパブリッシュされたすべてのメッセージに適用されるルールを定義したい場合、以下のように記述します。

```sql
SELECT clientid, payload.clientid as myclientid FROM "t/#", "my/other/topic"
```

ここで、

- `SELECT` 句は出力に含めるフィールドを指定します。

  - `clientid`: メタデータ内のクライアントID

  - `payload.clientid`: メッセージペイロード内のクライアントID。ペイロード内のすべてのフィールドは `payload` の下に格納されています。

    - `as` 構文は `payload.clientid` フィールドを `myclientid` に名前変更しています。

<a id="select-by-events"></a>

#### イベントによる選択

ルールをイベントに紐付けることも可能です。例えば、クライアント `c1` が EMQX に接続を開始した際の IP アドレスとポート番号を取得したい場合、以下のように記述します。

```sql
SELECT peername as ip_port FROM "$events/client/connected" WHERE clientid = 'c1'
```

::: tip 注意

利用可能なすべてのイベントは EMQX ダッシュボードのルール編集時の **Events** タブで確認できます。

:::

<a id="the-where-clause"></a>

### `WHERE` 句

`WHERE` 句は、`FROM` 句で指定したトピックやイベントのフィルタに加えて、メッセージが満たすべき追加条件を指定するオプションの方法です。

例えば、トピック `t/#` のメッセージのうち、ユーザー名が `eric` のものだけをフィルタリングする SQL は以下の通りです。

```sql
SELECT * FROM "t/#" WHERE username = 'eric'
```

::: tip 注意

`WHERE` 句で使用するフィールドは、メッセージのメタデータまたはペイロード内に存在するフィールドでなければならず、存在しない場合はエラーになります。

:::

<a id="work-with-expressions"></a>

### 式の利用

[式](#expressions-and-operations)は、`SELECT` および `WHERE` 句でデータ変換に使用できます。例えば、以下の SQL は `clientid` フィールドの値を大文字に変換し、サフィックスを追加して、出力メッセージのフィールド名を `cid` としています。

```sql
SELECT (upper(clientid) + '_UPPERCASE_LETTERS') as cid FROM "t/#"
```

括弧付きの算術式を使ったデータ変換の例は以下の通りです。

```sql
SELECT (payload.integer_field + 2) * 2 as num FROM "t/#"
```

複雑な構造のペイロード内のフィールドにドット表記でアクセスすることも可能です（ペイロードが JSON フォーマットであることが前提です）。

```sql
SELECT payload.a.b.c.deep as my_field FROM "t/#"
```

以下は、`WHERE` 句で等価演算子（=）を使い、特定の値を持つフィールドをテストする例です。`SELECT *` はメタデータとペイロードのすべてを出力メッセージに転送します。

```sql
SELECT * FROM "t/#" WHERE payload.x.y = 1
```

`WHERE` 句では `and` や `or` 演算子を使って複雑なブール式を作成できます。

```sql
SELECT * FROM "t/#" WHERE payload.name = 'sensor_1' and payload.temperature > 39
```

<a id="the-foreach-statement"></a>

## `FOREACH` ステートメント

`FOREACH` ステートメントは `SELECT` ステートメントのより一般的な形態と考えられます。1つの入力メッセージからゼロ個以上の出力メッセージを生成できます。特定の条件に基づいてデータをフィルタリングし、結果を MQTT トピックやデータブリッジに出力する際に使用します。

ルールエンジン SQL における `FOREACH` ステートメントの基本形式は以下の通りです。

```sql
FOREACH <expression_that_evaluates_to_array> [as <name>]
[DO <fields_expressions>]
[INCASE <condition>]
FROM <topic>
[WHERE <condition>]
```

`FOREACH` ステートメントは、`FOREACH` 句で入力メッセージから配列を作成するところから始まります。`FROM` と `WHERE` 句は `SELECT` ステートメントの同名の句と同じ目的で機能します。`FOREACH` ステートメントには、`FOREACH`、`FROM`、`WHERE` 句のほかに、以下の2つのオプション句があります。

| 句       | 必須/任意 | 説明                                                         |
| -------- | --------- | ------------------------------------------------------------ |
| `DO`     | 任意      | `FOREACH` で選択した配列の各要素を変換します。<br /><br />`SELECT` ステートメントの `SELECT` 句に対応し、同じ式を受け入れます。 |
| `INCASE` | 任意      | 指定した条件に合わない配列要素をフィルタリングします。<br /><br />`WHERE` 句と同じ式を受け入れます。 |

::: tip 注意

`FOREACH` 句を除き、`FOREACH` ステートメントの他の句はすべて `SELECT` ステートメントの対応する句に対応しています。つまり、`FOREACH` ステートメントは前述のように `SELECT` ステートメントの一般化と見なせます。以下の2つのステートメントは等価です（`jq('.', payload)` はペイロードを配列でラップしています）。

```sql
FOREACH jq('.', payload) as it
DO it.field_1, it.field_2
FROM "t/#"
```

```sql
SELECT payload.field_1, payload.field_2
FROM "t/#"
```

:::

上記の `FOREACH` 句の `as` 構文は配列要素に名前を付けて、`DO` 句内で「現在の」要素を参照しやすくしています。`as name` 部分を省略した場合、デフォルト名は `item` となります。

以下は、`FOREACH` ステートメントで2つの値を出力する例です。両方の値は `value` という1つのフィールドのみを含みます。`value` フィールドの値は、それぞれメッセージの `field_1` と `field_2` の値です。

```sql
FOREACH jq('.field_1, .field_2', payload)
DO item as value
FROM "t/#"
```

`FOREACH` ステートメントは入力データが配列形式であることを要求します。入力メッセージがすでに配列を含む場合は、直接 `FOREACH` ステートメントを適用できます。

例えば、トピック `t/#` にパブリッシュされたメッセージで、センサーの `idx` が1以上の場合にタイムスタンプ、クライアントID、センサー名、インデックスを出力したい場合、以下のように記述します。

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

ここで、

- `FOREACH` 句は入力メッセージのペイロード内の `sensors` フィールドを配列として指定し、配列要素に `sensor` という名前を付けています。
- `DO` 句は出力に含めるフィールドを指定しています。
  - `timestamp` は入力メッセージのメタデータからのタイムスタンプです。
  - `clientid` は入力メッセージのメタデータからのクライアントIDです。
  - `sensor.name` は組み込みの `upper` 関数で大文字化され、`as` 構文で `name` に名前変更されます。`sensor` は `FOREACH` 句で選択された配列の現在の要素を指します。
  - `sensor.idx` は `as` 句で `idx` に名前変更されます。
- `INCASE` 句は追加のフィルタ条件を指定し、`idx` フィールドの値が1以上のセンサーのみを取得します。
- `FROM` 句はトピックパターン `t/#` にマッチするメッセージを対象としています。

ルールを作成したら、本番環境に投入する前に必ずテストすることを推奨します。ダッシュボードの UI にはサンプルメッセージでルールをテストできる機能があります。SQL ステートメントのテスト方法については、[アクションを追加する前に SQL をテストする](rule-get-started.md#test-the-sql-before-adding-an-action)をご参照ください。上記のルールは以下の JSON 形式のペイロードでテストできます。

```json
{"sensors": [
    {"idx":0, "name":"t0"},
    {"idx":1, "name":"t1"},
    {"idx":2, "name":"t2"}
  ]
}
```

入力メッセージに配列が含まれていない場合は、`jq` 関数を使ってペイロードを配列でラップできます。例えば以下のように記述します。

```sql
FOREACH jq('.', payload)
DO item.field_1, item.field_2
FROM "t/#"
```

EMQX は高度な変換のために `jq` 関数の使用をサポートしています。詳細やコード例は [組み込みの `jq` 関数](rule-sql-jq.md) をご参照ください。

<a id="expressions-and-operations"></a>

## 式と演算

EMQX のルール構文では、データ変換やメッセージのフィルタリングに式を使用できます。これらの式は `SELECT`、`FOREACH`、`DO`、`INCASE`、`WHERE` などの句で利用可能です。このセクションでは式の使用方法を説明します。以下は式を構成する演算子の一覧であり、[組み込み関数](rule-sql-builtin-functions.md)も幅広く利用可能です。

<a id="arithmetic-operations"></a>

### 算術演算

| 演算子 | 用途                                   | 戻り値                     |      |
| ------ | -------------------------------------- | -------------------------- | ---- |
| `+`    | 加算、または文字列の連結               | 合計値、または連結された文字列 |      |
| `-`    | 減算                                   | 差分                       |      |
| `*`    | 乗算                                   | 積                         |      |
| `/`    | 除算                                   | 商                         |      |
| `div`  | 整数除算                               | 整数の商                   |      |
| `mod`  | 剰余                                   | 剰余                       |      |

<a id="logical-operations"></a>

### 論理演算

| 演算子 | 用途               | 戻り値       |
| ------ | ------------------ | ------------ |
| `>`    | より大きい         | true/false   |
| `<`    | より小さい         | true/false   |
| `<=`   | 以下               | true/false   |
| `>=`   | 以上               | true/false   |
| `<>`   | 等しくない         | true/false   |
| `!=`   | 等しくない         | true/false   |
| `=`    | 2つのオペランドが完全に等しいかをチェック。値の比較に使用可能 | true/false   |
| `=~`   | トピックがトピックフィルターにマッチするかをチェック。トピックマッチング専用 | true/false   |
| `and`  | 論理積             | true/false   |
| `or`   | 論理和             | true/false   |

<a id="case-expressions"></a>

### CASE 式

`CASE` 式は条件付き処理を行うために使用します。`CASE` 式は他言語の if-then-else 文に相当します。以下の例で使い方を示します。

```sql
SELECT
  CASE WHEN payload.x < 0 THEN 0
       WHEN payload.x > 7 THEN 7
       ELSE payload.x
  END as x
FROM "t/#"
```

メッセージが以下の場合、

```json
{"x": 8}
```

出力は以下となります。

```json
{"x": 7}
```

<a id="more-examples"></a>

## さらに例

<a id="examples-of-select-statements"></a>

### `SELECT` ステートメントの例

- トピック "t/a" のメッセージからすべてのフィールドを抽出:

    ```sql
    SELECT * FROM "t/a"
    ```

- トピック "t/a" または "t/b" のメッセージからすべてのフィールドを抽出:

    ```sql
    SELECT * FROM "t/a","t/b"
    ```

- トピックが 't/#' にマッチするメッセージからすべてのフィールドを抽出:

    ```sql
    SELECT * FROM "t/#"
    ```

- トピックが 't/#' にマッチする入力メッセージから `qos`、`username`、`clientid` フィールドを抽出（出力メッセージのペイロードにこれらのフィールドが含まれます）:

    ```sql
    SELECT qos, username, clientid FROM "t/#"
    ```

- メタデータに `username` フィールドがあり、その値が 'Steven' のメッセージから `username` フィールドを抽出（`FROM` 句で[トピックフィルター](https://www.emqx.com/en/blog/advanced-features-of-mqtt-topics) '#' を使うのは、ルールが EMQX に送信されるすべてのメッセージに対してチェックされるため推奨されません）:

    ```sql
    SELECT username FROM "#" WHERE username='Steven'
    ```

- 入力メッセージのペイロードから `x` フィールドを抽出し、出力メッセージで `y` に名前変更。新しいエイリアス `y` は `WHERE` 句でも使用可能。この SQL はペイロードが `{"x": 1}` のメッセージにマッチし、`{"x": 2}` のメッセージにはマッチしません。

    ```sql
    SELECT payload.x as y FROM "tests/test_topic_1" WHERE y = 1
    ```

- ペイロードが `{"x": {"y": 1}}`（例: `{"x": {"y": 1}, "other": "field"}`）のメッセージにマッチ:

    ```sql
    SELECT * FROM "#" WHERE payload.x.y = 1
    ```

- クライアントID が 'c1' の MQTT クライアントが接続した場合に、そのソース IP アドレスとポート番号を抽出:

    ```sql
    SELECT peername as ip_port FROM "$events/client/connected" WHERE clientid = 'c1'
    ```

- トピックが 'my/topic' にマッチし、QoS レベルが 1 のサブスクリプションすべてにマッチ。クライアントIDを出力メッセージに抽出:

    ```sql
    SELECT clientid FROM "$events/session/subscribed" WHERE topic = 'my/topic' and qos = 1
    ```

- 上記の例と似ていますが、ここではトピックマッチ演算子 `=~` を使って[トピックフィルター](https://www.emqx.com/en/blog/advanced-features-of-mqtt-topics) 't/#' にマッチさせています:

    ```sql
    SELECT clientid FROM "$events/session/subscribed" WHERE topic =~ 't/#' and qos = 1
    ```

- キー "foo" のユーザープロパティを抽出（ユーザープロパティは MQTT 5.0 プロトコルの新機能で、古い MQTT バージョンには該当しません）:

    ```sql
    SELECT pub_props.'User-Property'.foo as foo FROM "t/#"
    ```

::: tip 注意

- `FROM` 句のトピックはダブルクォート（`""`）またはシングルクォート（`''`）で囲む必要があります。
- `WHERE` 句の条件で文字列を使う場合はシングルクォート（`''`）で囲みます。
- `FROM` 句に複数トピックがある場合はカンマ（`,`）で区切ります。例: `SELECT * FROM "t/1", "t/2"`.
- ペイロードの内部フィールドにはドット記法でアクセスできます。例えば、ペイロードがネストした JSON 構造の場合、`payload.outer_field.inner_field` で `outer_field` の `inner_field` にアクセス可能です。
- ペイロードにエイリアスを付けるのはパフォーマンスに影響するため避けてください。例: `SELECT payload as p` は推奨されません。
- 一部のエスケープシーケンスは使用時にアンエスケープが必要です。詳細は [unescape 関数](rule-sql-builtin-functions.md#unescapestring-string---string) を参照してください。

:::

<a id="examples-of-foreach-statements"></a>

### `FOREACH` ステートメントの例

クライアントID が `c_steve` のメッセージがトピック `t/1` に送られてくるとします。メッセージ本文は JSON フォーマットで、`sensors` フィールドは複数のオブジェクトを含む配列です。以下の例を参照してください。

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

<a id="example-1"></a>

#### 例1

この例では、`sensors` 配列の各オブジェクトをトピック `sensors/${idx}`（`${idx}` はオブジェクトのインデックス）に再パブリッシュし、内容は `${name}`（オブジェクトの名前）とします。つまり、上記の入力例に対してルールエンジンは以下の3つのメッセージを発行します。

1. *トピック*: sensors/0\
   *内容*: a\
2. *トピック*: sensors/1\
   *内容*: b\
3. *トピック*: sensors/2\
   *内容*: c\

このルールのアクション設定は以下の通りです。

- *アクションタイプ*: メッセージ再パブリッシュ
- *ターゲットトピック*: `sensors/${idx}`
- *ターゲット QoS*: 2
- *メッセージ内容テンプレート*: `${name}`

SQL ステートメントは以下のように記述します。

```sql
FOREACH
    payload.sensors
FROM "t/#"
```

上記の SQL では、`FOREACH` 句が配列 `sensors` を指定しています。`FOREACH` ステートメントは結果の配列内の各オブジェクトに対して「メッセージ再パブリッシュ」アクションを実行するため、3回の再パブリッシュが行われます。

<a id="example-2"></a>

#### 例2

この例では、`sensors` 配列のうち `idx` フィールドの値が1以上のオブジェクトだけを、トピック `sensors/${idx}` に再パブリッシュし、内容は `clientid=${clientid},name=${name},date=${date}` とします。つまり、上記の入力例に対してルールは2つのメッセージを発行します（`idx` が0の要素はフィルタされます）。

1. *トピック*: sensors/1\
   *内容*: clientid=c_steve,name=b,date=2020-04-24\
2. *トピック*: sensors/2\
   *内容*: clientid=c_steve,name=c,date=2020-04-24\

このルールのアクション設定は以下の通りです。

- *アクションタイプ*: メッセージ再パブリッシュ
- *ターゲットトピック*: `sensors/${idx}`
- *ターゲット QoS*: 2
- *メッセージ内容テンプレート*: `clientid=${clientid},name=${name},date=${date}`

SQL ステートメントは以下の通りです。

```sql
FOREACH
    payload.sensors
DO
    clientid,
    payload.date as date,
    item.name as name,
    item.idx as idx
INCASE
    item.idx >= 1
FROM "t/#"
```

上記の SQL では、`FOREACH` 句が配列 `sensors` を指定し、`DO` 句で各操作に必要なフィールドを選択しています。`clientid` はメッセージのメタデータから選択し、`name` と `idx` は現在のセンサーオブジェクトから選択します。`item` は `sensors` 配列の現在のオブジェクトを表します。`INCASE` 句は配列オブジェクトのフィルタ条件を指定し、条件に合わないオブジェクトは無視されます。

`DO` および `INCASE` 句内では、`item` を使って現在のオブジェクトにアクセスできますが、`FOREACH` 句の `as` 構文で変数名をカスタマイズすることも可能です。したがって、上記の SQL は以下のようにも書けます。

```sql
FOREACH
    payload.sensors as s
DO
    clientid,
    payload.date as date,
    s.name as name,
    s.idx as idx
INCASE
    s.idx >= 1
FROM "t/#"
```

<a id="example-3"></a>

#### 例3

例2を拡張し、`clientid` フィールドの `c_steve` から `c_` プレフィックスを除去します。

ルールエンジンには `FOREACH`、`DO`、`INCASE` 句で呼び出せる多くの組み込み関数があります。`c_steve` を `steve` に変換したい場合、例2の SQL を以下のように変更します。

```sql
FOREACH
    payload.sensors as s
DO
    nth(2, tokens(clientid,'_')) as clientid,
    payload.date as date,
    s.name as name,
    s.idx as idx
INCASE
    s.idx >= 1
FROM "t/#"
```

複数の式を `FOREACH` 句に記述可能ですが、最後の式が配列を指定している必要があります。

例えば、入力メッセージのペイロードが以下のような形式の場合、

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

`FOREACH` 句でペイロードの `data` に別名を付けてから配列を選択できます。

```sql
FOREACH
    payload.data as d,
    d.sensors as s
...
```

これは以下と同等です。

```sql
FOREACH
    payload.data.sensors as s
...
```

この機能は複雑な構造のペイロードを扱う際に便利です。
