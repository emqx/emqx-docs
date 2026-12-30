---
description: "JSON の変換で繰り返しやフィルタリングが必要な場合、長い SQL 式より明確に記述できる jq をルール SQL で使用します。jq は結果の配列を返します。結果ごとにアクションを実行するには FOREACH を使用します。"
---

# jq を使用して JSON を変換する

JSON の変換で繰り返しやフィルタリングが必要な場合、長い SQL 式より明確に記述できる `jq` をルール SQL で使用します。`jq` は結果の配列を返します。結果ごとにアクションを実行するには `FOREACH` を使用します。

<a id="convert-a-temperature-reading"></a>

## 温度測定値を変換する

この例では測定 ID と摂氏温度を保持し、対応する華氏温度を追加します。

<a id="test-the-sql-in-dashboard"></a>

### ダッシュボードで SQL をテストする

ダッシュボードで **Integration → Rules → Create** を開き、以下の SQL を入力します。

```sql
SELECT
  first(jq('{
    id: .id,
    temperature_c: .temperature,
    temperature_f: (.temperature * 1.8 + 32)
  }', payload)) AS reading
FROM "emqx/jq/temperature"
```

1. **Try It Out** を有効にし、テスト対象として **SQL** を選択します。
2. データソースとして **Message Publish** を選択し、**Topic** を `emqx/jq/temperature` に設定します。
3. **Payload** に以下の JSON を入力します。

   ```json
   {"id":"jq-001","temperature":10}
   ```

4. **Run Test** をクリックします。**Output Result** で `reading` に以下のオブジェクトが含まれていることを確認します。

   ```json
   {"id":"jq-001","temperature_c":10,"temperature_f":50}
   ```

jq プログラムは 1 つのオブジェクトを出力します。`jq()` 関数はそのオブジェクトを配列に格納して返し、`first()` はそのオブジェクトを `reading` として選択します。

<a id="verify-mqtt-delivery"></a>

### MQTT メッセージの配信を確認する

1. [再パブリッシュアクション](rule-get-started.md#add-republish-action)を追加します。**Topic** を `emqx/jq/result`、**Payload** を `${reading}` に設定し、ルールを保存します。
2. MQTT クライアントで `emqx/jq/result` をサブスクライブします。
3. 同じ入力 JSON を `emqx/jq/temperature` にパブリッシュします。

サブスクライバーは SQL テストで示された JSON オブジェクトを受信するはずです。`${reading}` テンプレートは `reading` の値をメッセージペイロードとして使用します。JSON フィールドの順序や数値の書式は異なる場合があります。

<a id="the-jq-function"></a>

## `jq` 関数

::: warning 重要なお知らせ

EMQX 6.3.3 以降、ルール SQL が実行する jq プログラム内の `env` と `$ENV` は、どちらも空のオブジェクトを返します。いずれの式を使用して変数を参照しても `null` が返ります。OS の環境変数を読み取るには、jq プログラムの外部で[ルール SQL の `getenv` 関数](rule-sql-builtin-functions.md#system-function)を呼び出します。例えば、`getenv('FOO')` は `EMQXVAR_FOO` を読み取ります。

:::

ルールエンジン SQL における `jq` 文の基本形式は以下のとおりです。

```
jq('<JQ_program>', '<JSON_input>', <timeout_value>)
```

各引数の意味は以下のとおりです。

1. `<JQ_program>` は有効な jq プログラムを含む文字列です。
2. `<JSON_input>` は jq プログラムへの入力となる JSON エンコード済み文字列またはオブジェクトです。
3. `<timeout_value>` は省略可能な整数のタイムアウト値です。単位はミリ秒で、デフォルトは 10 秒です。

`jq` 関数は、指定された入力に対して jq プログラムが生成したオブジェクトのリストを返します。タイムアウトまでに実行が完了しない場合や jq プログラムで例外が発生した場合、関数はエラーをスローします。

処理負荷の高い式では、タイムアウトを明示的に指定するか、`rule_engine.jq_function_default_timeout` を設定してデフォルト値を変更します。

<a id="worked-examples"></a>

## 使用例

以下は簡単な `jq` 関数の呼び出しとその結果の例です。

<a id="json-data-manipulation"></a>

### JSON データの操作

この例では `jq` を使用した JSON データのさまざまな操作を示します。JSON オブジェクト内の値へのアクセス、変換、計算などが含まれます。

コード例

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

<a id="calculate-averages-by-removing-outliers"></a>

### 外れ値を除外して平均値を計算する

例えば、以下の JSON オブジェクトには、特定の日付のセンサー測定値を表す日付とセンサーの配列が含まれています。各センサーには名前と一連のデータポイントがあります。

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

`jq` 関数を `FOREACH` 文と組み合わせると、jq の出力オブジェクトを複数のメッセージに分割できます。各メッセージには日付のフィールドと、外れ値を除いたセンサーデータの平均値のフィールドが含まれます。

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

このとき、3 つの出力メッセージは以下のペイロードになります。

メッセージ 1

```json
{
  "average": 3.5,
  "date": "2020-04-24"
}
```

メッセージ 2

```json
{
  "average": 3,
  "date": "2020-04-24"
}
```

メッセージ 3

```json
{
  "average": 7,
  "date": "2020-04-24"
}
```

<a id="split-one-message-into-separate-messages"></a>

### 1 つのメッセージを複数のメッセージに分割する

サンプルコードは複数のセンサーの測定値を含む入力メッセージを処理し、センサーの種類ごとに別々のメッセージに分割します。処理の流れは以下のとおりです。

- `FOREACH` は jq 関数を使用して入力メッセージを `sensor_type` フィールドと `value` フィールドを含むオブジェクトの配列に変換します。
- `DO` 句は出力メッセージに必要なフィールドを選択します。
- `FROM` 句は、[トピックフィルター](rule-sql-events-and-fields.md) `car/measurements` に一致するメッセージにルールを適用します。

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

<a id="alternative-way-for-splitting-messages"></a>

### メッセージを分割する別の方法

この例は、複数のセンサー測定値を含む入力メッセージをセンサーの種類ごとに別々のメッセージに分割するもう一つの方法を示します。

`FOREACH` 句内の jq 関数は入力とすべてのセンサーの種類を保存し、種類ごとに関連するフィールドを含むオブジェクトを出力します。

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

<a id="jq-language-reference"></a>

## jq 言語リファレンス

jq 関数を初めて使用する場合は、以下の資料を参照してください。

- [jq ドキュメント](https://jqlang.org/manual/v1.8/)
- [オンライン jq プログラミング環境](https://jqplay.org/)
- [EMQX の jq 紹介動画](https://www.youtube.com/watch?v=_GwF8zvhNcQ)

<a id="verify-array-size-and-failure-behavior"></a>

## 配列のサイズと失敗時の動作を確認する

`FOREACH` の場合は、Sink を追加する前に SQL の結果の数と値の両方を確認します。1 つの配列を出力する jq プログラムは、その配列を要素とする配列を生成します。各要素を個別の結果とするには `| .[]` を追加してください。

jq プログラムで例外が発生したりタイムアウトを超過したりすると、SQL の実行は失敗します。ルールテストのエラーやルールのメトリクスを確認し、式を簡略化してペイロードの構造を確認します。jq の結果が正常でも、設定したアクションについて受信側での確認が必要です。
