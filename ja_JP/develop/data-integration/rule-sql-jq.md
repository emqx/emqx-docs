---
description: "JSON変換で繰り返し処理やフィルタリングが長いSQL式よりも分かりやすい場合に、ルールSQLでjqを使用します。jqは結果の配列を返すため、FOREACHで各結果ごとにアクションを実行します。"
---

# jqでJSONを変換する

JSON変換で繰り返し処理やフィルタリングが長いSQL式よりも分かりやすい場合に、ルールSQLで`jq`を使用します。`jq`は結果の配列を返すため、`FOREACH`を使って各結果ごとにアクションを実行します。

## 温度データの変換

この例では、読み取りIDと摂氏温度を保持し、対応する華氏温度を追加します。

### ダッシュボードでSQLをテストする

ダッシュボードで **Integration → Rules → Create** を開き、以下のSQLを入力します。

```sql
SELECT
  first(jq('{
    id: .id,
    temperature_c: .temperature,
    temperature_f: (.temperature * 1.8 + 32)
  }', payload)) AS reading
FROM "emqx/jq/temperature"
```

1. **Try It Out** をオンにし、テスト対象に **SQL** を選択します。  
2. データソースに **Message Publish** を選び、**Topic** に `emqx/jq/temperature` を設定します。  
3. **Payload** に以下のJSONを入力します。

   ```json
   {"id":"jq-001","temperature":10}
   ```

4. **Run Test** をクリックし、**Output Result** に `reading` が以下のオブジェクトを含むことを確認します。

   ```json
   {"id":"jq-001","temperature_c":10,"temperature_f":50}
   ```

jqプログラムは1つのオブジェクトを出力します。`jq()`関数はそれを配列で返し、`first()`がそのオブジェクトを`reading`として選択します。

### MQTT配信の検証

1. [Republishアクション](rule-get-started.md#add-republish-action)を追加し、**Topic** に `emqx/jq/result`、**Payload** に `${reading}` を設定してルールを保存します。  
2. MQTTクライアントで `emqx/jq/result` をサブスクライブします。  
3. 同じ入力JSONを `emqx/jq/temperature` にパブリッシュします。

サブスクライバーはSQLテストで表示されたJSONオブジェクトを受信します。`${reading}` テンプレートは`reading`の値をメッセージペイロードとして使用します。JSONのフィールド順序や数値の書式は異なる場合があります。

## `jq`関数について

::: warning 重要なお知らせ

EMQX 6.3.3以降、ルールSQLで実行されるjqプログラム内の`env`および`$ENV`はどちらも空のオブジェクトを返します。これらの式で変数を参照すると`null`になります。OS環境変数を読み取るには、jqプログラムの外側で[ルールSQLの`getenv`関数](rule-sql-builtin-functions.md#system-function)を呼び出してください。例えば、`getenv('FOO')`は`EMQXVAR_FOO`を読み取ります。

:::

ルールエンジンSQLにおける`jq`文の基本形式は以下の通りです。

```
jq('<JQ_program>', '<JSON_input>', <timeout_value>)
```

- `<JQ_program>`: 有効なjqプログラムを含む文字列  
- `<JSON_input>`: jqプログラムの入力となるJSONエンコード済みの文字列またはオブジェクト  
- `<timeout_value>`: オプションのタイムアウト値（ミリ秒単位）、デフォルトは10秒  

`jq`関数は指定された入力に対してjqプログラムを実行し、生成されたオブジェクトのリストを返します。タイムアウト前に実行が完了しない場合やjqプログラムが例外を発生させた場合、関数はエラーをスローします。

負荷の高い式の場合は明示的にタイムアウトを指定するか、`rule_engine.jq_function_default_timeout`でデフォルト値を変更してください。

## 実例

以下は簡単な`jq`関数呼び出しとその結果の例です。

### JSONデータ操作

この例では、JSONオブジェクト内の値へのアクセス、変換、計算など様々な方法を示します。

コード例:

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

### 外れ値を除いた平均値の計算

以下のJSONオブジェクトは日付と複数のセンサーを含み、それぞれ名前とデータポイントの配列を持ち、特定の日のセンサー読み取り値を表します。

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

`jq`関数と`FOREACH`文を組み合わせることで、jqの出力オブジェクトを複数のメッセージに分割できます。各メッセージには日付フィールドと、外れ値を除いたセンサーのデータフィールドの平均値が含まれます。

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

すると3つの出力メッセージは以下のペイロードになります。

メッセージ1:

```json
{
  "average": 3.5,
  "date": "2020-04-24"
}
```

メッセージ2:

```json
{
  "average": 3,
  "date": "2020-04-24"
}
```

メッセージ3:

```json
{
  "average": 7,
  "date": "2020-04-24"
}
```

### 1つのメッセージを複数に分割する

この例では、複数のセンサー測定値を含む入力メッセージをセンサー種別ごとに分割して別々のメッセージにします。動作は以下の通りです。

- `FOREACH`はjq関数で入力メッセージを`sensor_type`と`value`フィールドを持つオブジェクトの配列に変換します。  
- `DO`句は出力メッセージに必要なフィールドを選択します。  
- `FROM`句はルールを`car/measurements`の[トピックフィルター](rule-sql-events-and-fields.md)に適用します。

```sql
FOREACH
    -- jqは結果の配列を返す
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

### メッセージ分割の別の方法

この例は、複数のセンサー測定値を含む入力メッセージをセンサー種別ごとに分割する別の方法を示します。

`FOREACH`内のjq関数は入力とすべてのセンサー種別を保存し、各センサー種別ごとに関連フィールドを持つオブジェクトを出力します。

```sql
FOREACH
    jq('
       # 入力を保存
       . as $payload |

       # すべてのセンサー種別
       [
         "temperature",
         "humidity",
         "pressure",
         "light",
         "battery",
         "speed"
       ] as $sensor_types |

       # 各センサー種別ごとにオブジェクトを出力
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

## jq言語リファレンス

jq関数を初めて使う場合、以下の資料をおすすめします。

- [jqドキュメント](https://jqlang.org/manual/v1.8/)  
- [オンラインjqプログラミングプレイグラウンド](https://jqplay.org/)  
- [EMQXのjq紹介動画](https://www.youtube.com/watch?v=_GwF8zvhNcQ)  

## 配列サイズと失敗時の挙動の確認

`FOREACH`では、Sinkを接続する前にSQL結果の数と値の両方を確認してください。jqプログラムが1つの配列を出力すると、その配列を含む配列が返されます。配列の要素を個別の結果にしたい場合は`| .[]`を付けてください。

jqプログラムが例外をスローするかタイムアウトを超えると、SQL実行は失敗します。ルールテストのエラーやルールメトリクスを確認し、式を簡素化し、ペイロードの形状を確認してください。jqの結果が成功しても、受信側で設定したアクションのチェックが必要です。
