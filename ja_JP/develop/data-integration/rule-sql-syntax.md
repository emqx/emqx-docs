---
description: "EMQXルールSQLのSELECTおよびFOREACH構文、式、フィルタリング条件、実例の参照方法。"
---

# ルールSQL構文

各ルールには正確に1つのSQL文が含まれます。`SELECT`は一致したメッセージごとに1つの結果を生成し、`FOREACH`は選択された配列要素ごとに1つの結果を生成します。アクションは選択された結果を受け取り、SQL単体では元のMQTTパブリケーションを変更または拒否しません。

まずは[ルールの作成](rule-get-started.md)から始めてください。[データソースとフィールド](rule-sql-events-and-fields.md)で入力フィールドを選択し、[組み込み関数](rule-sql-builtin-functions.md)で変換を行います。

| 用途 | 参照先 |
| --- | --- |
| フィールドの選択または名前変更 | [`SELECT`](#the-select-statement) |
| MQTTトピックまたはブローカーイベントの選択 | [`FROM`](#the-from-clause) |
| 受信メッセージのフィルタリング | [`WHERE`](#the-where-clause) |
| 配列の分割および要素のフィルタリング | [`FOREACH`](#the-foreach-statement) |
| 値の計算または分岐の選択 | [式](#expressions-and-operations) |

## `SELECT`文

`SELECT`文は入力メッセージから特定のフィールドを選択し、フィールド名の変更やデータ変換、条件に基づくメッセージのフィルタリングを行います。

ルールエンジンSQLにおける`SELECT`文の基本形式は以下の通りです。

```sql
SELECT <fields_expressions> FROM <topic> [WHERE <conditions>]
```

`SELECT`句で出力に含めるフィールド（メッセージのペイロードおよびメタデータの両方から）を指定し、`WHERE`句で特定の条件に基づいてメッセージをフィルタリングできます。

### `FROM`句

`FROM`句はクエリのデータソースを指定します。特定のトピックや条件に一致するイベントからデータを選択できます。

#### トピックによる選択

例えば、`t/#`および`my/other/topic`にマッチするトピックにパブリッシュされたすべてのメッセージに適用されるルールを定義する場合、以下のように記述します。

```sql
SELECT clientid, payload.clientid as myclientid FROM "t/#", "my/other/topic"
```

ここで、

- `SELECT`句は出力に含めるフィールドを指定します。

  - `clientid`: メタデータ内のクライアントID

  - `payload.clientid`: メッセージペイロード内のクライアントID。ペイロード内のすべてのフィールドは`payload`の下に格納されます。

    - `as`構文で`payload.clientid`を`myclientid`に名前変更しています。

#### イベントによる選択

ルールをイベントに紐付けることも可能です。例えば、クライアント`c1`がEMQXに接続を開始した際のIPアドレスとポート番号を取得したい場合、以下のように記述します。

```sql
SELECT peername as ip_port FROM "$events/client/connected" WHERE clientid = 'c1'
```

::: tip 補足

利用可能なすべてのイベントはEMQXダッシュボードのルール編集時の**Events**タブで確認できます。

:::

### `WHERE`句

`WHERE`句は`FROM`句で指定したトピック／イベントフィルタに加えて、メッセージが満たすべき追加条件を指定し、メッセージのフィルタリングを行うためのオプションです。

例えば、トピック`t/#`のメッセージのうち、ユーザー名が`eric`であるものだけをフィルタリングするSQL文は以下の通りです。

```sql
SELECT * FROM "t/#" WHERE username = 'eric'
```

::: tip 補足

`WHERE`句で使用するフィールドはメッセージのメタデータまたはペイロード内に存在するフィールドでなければエラーになります。

:::

### 式の利用

[式](#expressions-and-operations)は`SELECT`句や`WHERE`句でデータ変換に使用できます。例えば、以下のSQL文は`clientid`フィールドの値を大文字に変換し、接尾辞を付けて`cid`という名前で出力します。

```sql
SELECT (upper(clientid) + '_UPPERCASE_LETTERS') as cid FROM "t/#"
```

括弧付きの算術式を使った例は以下の通りです。

```sql
SELECT (payload.integer_field + 2) * 2 as num FROM "t/#"
```

ドット表記を使って複雑な構造のペイロード内のフィールドにアクセスすることも可能です（ペイロードがJSON形式であることが前提です）。

```sql
SELECT payload.a.b.c.deep as my_field FROM "t/#"
```

以下は`WHERE`句で等価演算子`=`を使い、特定の値を持つフィールドをテストする例です。`SELECT *`はメタデータとペイロードのすべてを出力メッセージに転送します。

```sql
SELECT * FROM "t/#" WHERE payload.x.y = 1
```

`and`や`or`演算子を使って複雑な論理式を作成することも可能です。

```sql
SELECT * FROM "t/#" WHERE payload.name = 'sensor_1' and payload.temperature > 39
```

## `FOREACH`文

`FOREACH`文は`SELECT`文のより一般的な形式と見なせます。入力メッセージごとに0個以上の出力メッセージを生成できます。特定条件に基づくデータのフィルタリングや、結果のMQTTトピックやデータブリッジへの出力に利用します。

ルールエンジンSQLにおける`FOREACH`文の基本形式は以下の通りです。

```sql
FOREACH <expression_that_evaluates_to_array> [as <name>]
[DO <fields_expressions>]
[INCASE <condition>]
FROM <topic>
[WHERE <condition>]
```

`FOREACH`文は`FOREACH`句で入力メッセージから配列を作成します。`FROM`句と`WHERE`句は`SELECT`文の同名句と同じ目的で機能します。`FOREACH`文にはさらに2つのオプション句があります。

| 句       | 必須/任意 | 説明                                                         |
| -------- | --------- | ------------------------------------------------------------ |
| `DO`     | 任意      | `FOREACH`で選択した配列の各要素を変換します。<br /><br />`SELECT`文の`SELECT`句に相当し、同じ式を受け入れます。 |
| `INCASE` | 任意      | 指定した条件に合致しない配列要素を除外します。<br /><br />`WHERE`句と同じ式を受け入れます。 |

::: tip 補足

`FOREACH`句以外はすべて`SELECT`文の対応する句と対応しており、`FOREACH`文は`SELECT`文の一般化と見なせます。以下の2つの文は等価です（`jq('.', payload)`はペイロードを配列でラップしています）。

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

`FOREACH`句の`as`構文は配列要素に名前を付け、`DO`句内で「現在の」要素を参照しやすくします。`as name`を省略するとデフォルトで`item`が使われます。

以下は`FOREACH`文で2つの値を出力する例です。両方とも`value`というフィールドのみを含み、`value`の値はそれぞれメッセージの`field_1`と`field_2`の値です。

```sql
FOREACH jq('.field_1, .field_2', payload)
DO item as value
FROM "t/#"
```

`FOREACH`文は入力データが配列形式である必要があります。入力メッセージにすでに配列が含まれている場合は直接`FOREACH`文を適用できます。

例えば、トピック`t/#`にパブリッシュされたメッセージで、センサーの`idx`が1以上の場合にタイムスタンプ、クライアントID、センサー名、インデックスを出力したい場合、以下のように記述します。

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

- `FOREACH`句は入力メッセージのペイロード内`sensors`フィールドを配列として指定し、配列要素に`sensor`という名前を付けています。
- `DO`句は出力に含めるフィールドを指定します。
  - `timestamp`は入力メッセージのメタデータからのタイムスタンプです。
  - `clientid`は入力メッセージのメタデータからのクライアントIDです。
  - `sensor.name`は組み込み関数`upper`で大文字化し、`as`構文で`name`に名前変更しています。`sensor`は`FOREACH`句で選択された配列の現在の要素を指します。
  - `sensor.idx`は`as`句で`idx`に名前変更しています。
- `INCASE`句は追加のフィルタ条件を指定し、`idx`フィールドの値が1以上のセンサーのみを取得します。
- `FROM`句はトピックパターン`t/#`にマッチするメッセージを指定します。

ルール作成後は、本番環境に投入する前に必ずテストすることを推奨します。ダッシュボードUIにはサンプルメッセージでルールをテストできる機能があります。SQL文のテスト方法は[アクション追加前にSQLをテストする](rule-get-started.md#test-the-sql-before-adding-an-action)を参照してください。上記ルールは以下のJSON形式のペイロードでテスト可能です。

```json
{"sensors": [
    {"idx":0, "name":"t0"},
    {"idx":1, "name":"t1"},
    {"idx":2, "name":"t2"}
  ]
}
```

入力メッセージに配列が含まれていない場合は、`jq`関数でペイロードを配列でラップすることができます。例えば以下のように記述します。

```sql
FOREACH jq('.', payload)
DO item.field_1, item.field_2
FROM "t/#"
```

EMQXは高度な変換のために`jq`関数をサポートしています。詳細やコード例は[組み込みのjq関数](rule-sql-jq.md)を参照してください。

## 式と演算

EMQXルール構文では、データ変換やメッセージフィルタリングのための式を使用でき、`SELECT`、`FOREACH`、`DO`、`INCASE`、`WHERE`などの句で利用可能です。以下は式を構成する演算子の一覧です。なお、[組み込み関数](rule-sql-builtin-functions.md)も多数利用可能です。

### 算術演算

| 演算子 | 用途                                   | 戻り値                      |      |
| ------ | -------------------------------------- | --------------------------- | ---- |
| `+`    | 加算、または文字列連結                 | 合計、または連結された文字列 |      |
| `-`    | 減算                                   | 差分                        |      |
| `*`    | 乗算                                   | 積                          |      |
| `/`    | 除算                                   | 商                          |      |
| `div`  | 整数除算                               | 整数の商                    |      |
| `mod`  | 剰余                                   | 剰余                        |      |

### 論理演算

| 演算子 | 用途               | 戻り値       |
| ------ | ------------------ | ------------ |
| `>`    | より大きい         | true/false   |
| `<`    | より小さい         | true/false   |
| `<=`   | 以下               | true/false   |
| `>=`   | 以上               | true/false   |
| `<>`   | 等しくない         | true/false   |
| `!=`   | 等しくない         | true/false   |
| `=`    | 完全に等しいか判定 | true/false   |
| `=~`   | トピックフィルターにマッチするか判定（トピックマッチ専用） | true/false   |
| `and`  | 論理積             | true/false   |
| `or`   | 論理和             | true/false   |

### CASE式

`CASE`式は条件分岐を実行するために使用します。他言語のif-then-else文に相当します。以下の例で使い方を示します。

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

出力は以下のようになります。

```json
{"x": 7}
```

## さらに例

### `SELECT`文の例

- トピック`t/a`のメッセージからすべてのフィールドを抽出：

    ```sql
    SELECT * FROM "t/a"
    ```

- トピック`t/a`または`t/b`のメッセージからすべてのフィールドを抽出：

    ```sql
    SELECT * FROM "t/a","t/b"
    ```

- トピック`t/#`にマッチするメッセージからすべてのフィールドを抽出：

    ```sql
    SELECT * FROM "t/#"
    ```

- トピック`t/#`にマッチするメッセージから`qos`、`username`、`clientid`フィールドを抽出（出力メッセージのペイロードにこれらのフィールドが含まれます）：

    ```sql
    SELECT qos, username, clientid FROM "t/#"
    ```

- メタデータの`username`フィールドが`Steven`のメッセージから`username`フィールドを抽出（`FROM`句で`#`を使うことは推奨されません。これはEMQXに送信されるすべてのメッセージでルールが評価されるためです）：

    ```sql
    SELECT username FROM "#" WHERE username='Steven'
    ```

- 入力メッセージのペイロード`x`フィールドを抽出し、出力メッセージで`y`に名前変更。`WHERE`句でも新しいエイリアス`y`を使用可能。このSQLはペイロードが`{"x": 1}`のメッセージにマッチし、`{"x": 2}`にはマッチしません。

    ```sql
    SELECT payload.x as y FROM "tests/test_topic_1" WHERE y = 1
    ```

- ペイロードが`{"x": {"y": 1}}`（例えば`{"x": {"y": 1}, "other": "field"}`も含む）メッセージにマッチするSQL：

    ```sql
    SELECT * FROM "#" WHERE payload.x.y = 1
    ```

- クライアントIDが`c1`のMQTTクライアントが接続した場合、そのソースIPアドレスとポート番号を抽出：

    ```sql
    SELECT peername as ip_port FROM "$events/client/connected" WHERE clientid = 'c1'
    ```

- トピック`my/topic`にマッチし、QoSレベルが1のすべてのサブスクリプションにマッチし、`clientid`を出力メッセージに抽出：

    ```sql
    SELECT clientid FROM "$events/session/subscribed" WHERE topic = 'my/topic' and qos = 1
    ```

- 上記の例に類似していますが、トピックマッチ演算子`=~`を使い、トピックフィルター`t/#`にマッチさせる例：

    ```sql
    SELECT clientid FROM "$events/session/subscribed" WHERE topic =~ 't/#' and qos = 1
    ```

- キーが`foo`のユーザープロパティを抽出（ユーザープロパティはMQTT 5.0の新機能であり、古いMQTTバージョンには該当しません）：

    ```sql
    SELECT pub_props.'User-Property'.foo as foo FROM "t/#"
    ```

::: tip 補足

- `FROM`句のトピックはダブルクォーテーション（`""`）またはシングルクォーテーション（`''`）で囲む必要があります。
- `WHERE`句の条件で文字列を使う場合はシングルクォーテーション（`''`）で囲みます。
- `FROM`句に複数トピックがある場合はカンマ（`,`）で区切ります。例：`SELECT * FROM "t/1", "t/2"`。
- ペイロードの内部フィールドにはドット記法（`.`）でアクセス可能です。例：ネストしたJSON構造の場合、`payload.outer_field.inner_field`で`outer_field`内の`inner_field`にアクセスできます。
- ペイロードに対してエイリアスを作成することはパフォーマンスに影響するため避けてください。例えば`SELECT payload as p`は推奨されません。
- 一部のエスケープシーケンスは使用時にアンエスケープが必要です。詳細は[unescape関数](rule-sql-builtin-functions.md#unescapestring-string---string)を参照してください。

:::

### `FOREACH`文の例

クライアントIDが`c_steve`のメッセージがトピック`t/1`に届くとします。メッセージ本文はJSON形式で、`sensors`フィールドは複数のオブジェクトを含む配列です。例：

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

#### 例1

`sensors`配列の各オブジェクトをトピック`sensors/${idx}`（インデックスはオブジェクトから取得）に`${name}`の内容で再パブリッシュする必要があります。上記の入力例に対し、ルールエンジンは以下の3つのメッセージを発行します。

1. *トピック*: sensors/0  
   *内容*: a  
2. *トピック*: sensors/1  
   *内容*: b  
3. *トピック*: sensors/2  
   *内容*: c  

このルールのアクション設定は以下の通りです。

- *アクションタイプ*: メッセージ再パブリッシュ
- *ターゲットトピック*: `sensors/${idx}`
- *ターゲットQoS*: 2
- *メッセージコンテンツテンプレート*: `${name}`

SQL文は以下の通りです。

```sql
FOREACH
    payload.sensors
FROM "t/#"
```

このSQL文の`FOREACH`句は配列`sensors`を指定し、配列内の各オブジェクトに対してメッセージ再パブリッシュアクションを3回実行します。

#### 例2

`sensors`配列のうち、`idx`フィールドの値が1以上のオブジェクトのみをトピック`sensors/${idx}`に再パブリッシュし、内容は`clientid=${clientid},name=${name},date=${date}`とします。上記の入力例に対し、`idx`が0の要素は除外されるため、2つのメッセージが発行されます。

1. *トピック*: sensors/1  
   *内容*: clientid=c_steve,name=b,date=2020-04-24  
2. *トピック*: sensors/2  
   *内容*: clientid=c_steve,name=c,date=2020-04-24  

このルールのアクション設定は以下の通りです。

- *アクションタイプ*: メッセージ再パブリッシュ
- *ターゲットトピック*: `sensors/${idx}`
- *ターゲットQoS*: 2
- *メッセージコンテンツテンプレート*: `clientid=${clientid},name=${name},date=${date}`

SQL文は以下の通りです。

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

このSQL文では、`FOREACH`句で`sensors`配列を指定し、`DO`句で各操作に必要なフィールドを選択しています。`clientid`はメッセージのメタデータから、`name`と`idx`は現在の`sensors`配列要素（`item`）から取得します。`INCASE`句は配列要素のフィルタ条件です（条件に合わない要素は無視されます）。

`DO`句と`INCASE`句内では`item`で現在の要素にアクセスできますが、`FOREACH`句の`as`構文で変数名をカスタマイズ可能です。したがって、上記SQLは以下のようにも書けます。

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

#### 例3

例2を拡張し、`clientid`フィールドの`c_steve`から`c_`プレフィックスを削除します。

ルールエンジンには`FOREACH`、`DO`、`INCASE`句内で呼び出せる組み込み関数が多数あります。`c_steve`を`steve`に変換するには、例2のSQLを以下のように変更します。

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

複数の式を`FOREACH`句に記述できますが、最後の式が配列を指定する必要があります。

例えば、入力メッセージのペイロードが以下のように構造化されている場合：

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

`FOREACH`句でペイロードのデータに別名を付けてから配列を選択できます。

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
