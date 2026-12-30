---
description: "EMQX のルールで Sparkplug B メトリクスをデコード、変換、ルーティングし、エイリアスマッピングでメトリクス名を復元する方法を説明します。"
---

# Sparkplug B メトリクスのデコードとルーティング

Sparkplug B は産業用デバイスが MQTT 経由でメトリクスと状態を報告する方法を定義します。EMQX のルールを使用してこれらのメトリクスをデコード、変換し、下流アプリケーションへルーティングできます。

<a id="sparkplug-b-data-format"></a>

## Sparkplug B データ形式

Sparkplug B は Protocol Buffers（Protobuf）形式のペイロードを使用します。組み込みの `spb_decode` と `spb_encode` 関数はスキーマを登録せずに使用できます。`schema_decode` または `schema_encode` を使用するには、[スキーマレジストリ](./schema-registry.md)に [Sparkplug B Protobuf スキーマ](https://github.com/eclipse/tahu/blob/46f25e79f34234e6145d11108660dfd9133ae50d/sparkplug_b/sparkplug_b.proto)を登録してください。

::: tip 注意

以前の `sparkplug_encode` および `sparkplug_decode` 関数は、`bytes_value` の扱いが Sparkplug 仕様と互換性がなかったため非推奨となりました。
代わりに、更新された `spb_encode` および `spb_decode` 関数をご利用ください。

:::

<a id="sparkplug-b-functions"></a>

## Sparkplug B 関数

EMQX は Sparkplug B データのエンコードおよびデコード用に、ルールエンジン SQL 関数 `spb_encode` と `spb_decode` を提供しています。[実用例](#sparkplug-examples)では、これらの関数をさまざまなシナリオで使用する方法を説明します。

Sparkplug B のエンコード・デコード関数は、ルールエンジンとその `jq` 関数の柔軟性により、多様な処理に利用できます。ルールエンジンおよび `jq` 関数の詳細については、以下のページを参照してください。

- [ルール作成](rule-get-started.md)
- [ルールエンジン SQL 言語](rule-sql-syntax.md)
- [ルールエンジン JQ 関数](rule-sql-jq.md)
- [JQ プログラミング言語の完全な説明](https://jqlang.org/manual/)

### `spb_decode`

`spb_decode` 関数は Sparkplug B メッセージのデコードに使用します。たとえば、Sparkplug B エンコードメッセージの内容に基づいて特定のトピックへ転送したり、メッセージを変更したりする場合に利用します。生の Sparkplug B エンコードペイロードを扱いやすい形式に変換し、さらに処理や解析が可能になります。

使用例:

```sql
select
  spb_decode(payload) as decoded
from "t"
```

上記の例では、`payload` はデコードしたい生の Sparkplug B メッセージを指します。

[Sparkplug B Protobuf スキーマ](https://github.com/emqx/emqx/blob/039e27a153422028e3d0e7d517a521a84787d4a8/lib-ee/emqx_ee_schema_registry/priv/sparkplug_b.proto)を参照すると、メッセージ構造の詳細が理解できます。

### `spb_encode`

`spb_encode` 関数は、データを Sparkplug B メッセージにエンコードするために使用します。MQTT クライアントやシステムの他のコンポーネントに Sparkplug B メッセージを送信する必要がある場合に特に役立ちます。

使用例:

```sql
select
  spb_encode(json_decode(payload)) as encoded
from "t"
```

上記の例では、`payload` は Sparkplug B メッセージにエンコードしたいデータを指します。

<a id="sparkplug-b-alias-mapping"></a>

## Sparkplug B エイリアスマッピング

`alias` は Sparkplug B メトリクスの数値識別子です。デバイスがオンラインになると、NBIRTH または DBIRTH メッセージで各メトリクスの `name` と `alias` を宣言します。以降の NDATA または DDATA メッセージでは、完全なメトリクス名の代わりに `alias` のみを送信することで、メッセージサイズとネットワークのオーバーヘッドを削減できます。

エイリアスは該当する Sparkplug B セッション内でのみ意味を持つため、エイリアスのみのデータを解釈するには、受信側でエイリアスから名前へのマッピングが必要です。このマッピングは、各エイリアスを対応する NBIRTH または DBIRTH メッセージで宣言されたメトリクス名に関連付けます。

EMQX はルール処理のために Sparkplug B データをデコードし、その結果を標準 MQTT クライアントやデータプラットフォームなどの Sparkplug B 非対応クライアントに転送できます。これらの下流システムでは通常、Sparkplug B セッション状態を保持しないため、エイリアスのみのメトリクスを独自に解決できません。EMQX 6.0.2 以降、EMQX はエイリアスマッピングに対応しています。現在の MQTT クライアントセッションに一致するマッピングがある場合、`spb_decode` がデコード時にエイリアスのみのメトリクスに欠落した名前を追加します。

::: warning 重要な注意事項

EMQX 6.3.0 以降、EMQX は MQTT クライアントから直接パブリッシュされたメッセージに対してのみエイリアスマッピングを保持します。MQTT ブリッジや他の内部経路を経由して取り込まれたメッセージでは、エイリアスマッピングの作成や使用は行われません。そのため、これらの経路で受信したエイリアスのみの NDATA または DDATA メッセージでは、`spb_decode` はメトリクス名を復元しません。

:::

<a id="how-sparkplug-b-alias-mapping-works"></a>

### Sparkplug B エイリアスマッピングの仕組み

EMQX 6.3.3 以降、パブリッシュ元クライアントのリスナーがトピックのマウントポイントを適用する場合にも、NDATA および DDATA のエイリアス検索が機能します。直接パブリッシュとセッションに関する要件は同じです。

エイリアスマッピングが有効な場合、EMQX は以下のように Sparkplug B メッセージを処理します。

1. **NBIRTH / DBIRTH メッセージを処理する**

   MQTT クライアントから NBIRTH または DBIRTH メッセージが直接パブリッシュされると、EMQX はペイロード内のメトリクスを調べ、両方のフィールドを定義しているメトリクスのエイリアスから名前へのマッピングを記録します。

2. **セッションごとにマッピングを保持する**

   エイリアスマッピングは MQTT クライアントセッションごとに保持され、Sparkplug B のセマンティクスに従います。

   - ノードレベルのメトリクス（NBIRTH / NDATA）とデバイスレベルのメトリクス（DBIRTH / DDATA）は個別に管理されます。
   - 異なるクライアントのマッピングは完全に分離され、相互に影響しません。

3. **`spb_decode` の出力を補完する**

   ルールエンジンが NDATA または DDATA メッセージに対して `spb_decode` を呼び出し、メトリクスに `alias` はあるものの `name` がない場合、EMQX は現在の MQTT クライアントセッションに記録されたマッピングを使用して対応するメトリクス名を復元します。

   現在のセッションに一致するマッピングがない場合、`spb_decode` はメトリクス名を追加せずにメッセージをデコードします。

4. **セッション終了時にクリーンアップする**

   クライアントが切断すると、関連するエイリアスマッピングが削除されます。セッション終了後、EMQX が Sparkplug B の状態を保持または復元することはありません。

<a id="configure-alias-mapping"></a>

### エイリアスマッピングを設定する

エイリアスマッピングはデフォルトで有効です。EMQX による Sparkplug B メトリクスのエイリアスの追跡と復元が不要な場合は、設定ファイルで無効にできます。

```hocon
schema_registry {
  sparkplugb {
    enable_alias_mapping = false
  }
}
```

::: tip 注意

- エイリアスマッピングは、エイリアスマッピングが有効な間に MQTT クライアントが直接パブリッシュした NBIRTH / DBIRTH メッセージからのみ作成されます。
- クライアントがすでに Birth メッセージを送信している場合は、再接続して NBIRTH / DBIRTH を再度パブリッシュすると、エイリアスマッピングが適用されます。

:::

<a id="alias-mapping-example"></a>

### エイリアスマッピングの例

この例では、EMQX ダッシュボードと MQTTX を使用して、エイリアスのみの DDATA メッセージを完全なメトリクス名を含む JSON データに変換し、その結果を Sparkplug B 非対応クライアントに転送する方法を示します。

<a id="objective"></a>

#### 目的

- **Sparkplug B デバイス**: DBIRTH で `name + alias` を宣言し、DDATA では `alias` のみをパブリッシュします。
- **EMQX**: `spb_decode` によってメトリクス名を自動的に復元します。
- **下流サブスクライバー**: Sparkplug B の知識を必要とせず、標準の JSON メッセージを受信します。

<a id="prerequisites"></a>

#### 前提条件

- Sparkplug B エイリアスマッピングが有効な（`enable_alias_mapping = true`）EMQX 6.0.2 以降
- [MQTTX](https://mqttx.app/)
- DBIRTH と DDATA の両方をパブリッシュするための EMQX への単一の直接 MQTT クライアント接続。

<a id="step-1-create-a-rule-in-emqx-dashboard"></a>

#### ステップ 1: EMQX ダッシュボードでルールを作成する

1. ダッシュボードの左メニューで **Integration** -> **Rules** をクリックします。

2. **+ Create** をクリックして新しいルールを作成します。

3. **SQL Editor** に次の文を入力します。

   ```sql
   SELECT
     spb_decode(payload) AS decoded
   FROM "spBv1.0/+/DDATA/+/+"
   ```

   ::: tip 注意

   - ルールはトピックフィルター `spBv1.0/+/DDATA/+/+` を使用してメッセージを選択します。
   - `spb_decode(payload)` は Sparkplug B ペイロードをデコードします。エイリアスマッピングが有効で、現在のパブリッシャーのセッションに一致するエイリアスマッピングがある場合は、欠落したメトリクス名を復元します。

   :::

4. **+ Add Action** をクリックして、ルールにアクションを追加します。

5. アクションタイプとして **Republish** を選択します。

6. アクションを設定します。

   - **Topic**: `decoded/sparkplug/data`
   - **Payload**: `${decoded}`

7. **Add** をクリックします。

8. **Save** をクリックしてルールの作成を完了します。

   ![Sparkplug B エイリアスマッピングのルール作成](./assets/sparkplugb_alias_mapping_create_rule.png)

<a id="step-2-prepare-a-subscriber-with-mqttx"></a>

#### ステップ 2: MQTTX でサブスクライバーを準備する

1. MQTTX を開き、EMQX ブローカーへの新しい接続を作成します。
2. トピック `decoded/sparkplug/data` をサブスクライブします。

このサブスクライバーはプレーンな JSON データを受信する **Sparkplug B 非対応クライアント**を表します。

<a id="step-3-publish-birth-and-data-on-the-same-connection"></a>

#### ステップ 3: 同じ接続で Birth と Data をパブリッシュする

両方のメッセージに対して 1 つの MQTTX デバイス接続を開いたままにします。ペイロードタイプに **Base64** を選択すると、MQTTX は Base64 テキストではなくデコードしたバイナリデータをパブリッシュします。以下のテストデータはエイリアス検索のみを検証するためのものです。実際の Sparkplug アプリケーションでは、必要なノードライフサイクルも実装してください。

最初に `spBv1.0/group1/DBIRTH/eon1/device1` にパブリッシュします。

```text
Eh0KEkRldmljZS9UZW1wZXJhdHVyZRAAIAllAACRQhIaCg9EZXZpY2UvUHJlc3N1cmUQASAJZQCAykI=
```

このテストデータは以下の型付きメトリクスを宣言します。

```json
{"metrics":[{"name":"Device/Temperature","alias":0,"datatype":9,"float_value":72.5},{"name":"Device/Pressure","alias":1,"datatype":9,"float_value":101.25}]}
```

次に、**同じ接続**から以下の DDATA テストデータを `spBv1.0/group1/DDATA/eon1/device1` にパブリッシュします。

```text
EgkQACAJZQAAkkISCRABIAllAADJQg==
```

エイリアス `0` の `float_value` に `73.0`、エイリアス `1` の `float_value` に `100.5` が含まれ、メトリクス名は含まれていません。データ型 `9` は Float を表し、`float_value` はその値を格納する Protobuf フィールドです。

<a id="step-4-verify-the-decoded-result"></a>

#### ステップ 4: デコード結果を検証する

`decoded/sparkplug/data` のサブスクライバーは、両方のエイリアスの名前が復元された JSON を受信するはずです。受信ペイロード内の以下のフィールドを比較してください。完全なペイロードには追加のフィールドが含まれる場合があり、数値の表記も異なることがあります。

```json
{
  "metrics": [
    {"alias": 0, "name": "Device/Temperature", "float_value": 73.0},
    {"alias": 1, "name": "Device/Pressure", "float_value": 100.5}
  ]
}
```

名前がない場合は、同じパブリッシャー接続が先に DBIRTH を送信したこと、その時点でエイリアスマッピングが有効だったこと、トピックのグループ・ノード・デバイスの各セグメントが一致することを確認します。再接続後は、データ更新前に Birth メッセージを再送信してください。

<a id="sparkplug-examples"></a>

<a id="examples-for-using-spb-decode-and-spb-encode"></a>

## `spb_decode` と `spb_encode` の使用例

[データ抽出](#extract-data)から始め、Sparkplug B ペイロードをデコードして 1 つのメトリクスを JSON として再パブリッシュします。以降の例では Sparkplug B メッセージの更新、フィルタリング、分割の方法を示します。

以下の構造を持つ Sparkplug B エンコードメッセージがある場合を考えます。

```json
{
  "timestamp": 1678094561521,
  "seq": 88,
  "metrics": [
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_1sec",
      "int_value": 424,
      "datatype": 2
    },
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_5sec",
      "int_value": 84,
      "datatype": 2
    },
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_10sec",
      "int_value": 42,
      "datatype": 2
    },
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_run",
      "int_value": 1,
      "datatype": 5
    },
    {
      "timestamp": 1678094561525,
      "name": "counter_group1/counter1_reset",
      "int_value": 0,
      "datatype": 5
    }
  ]
}
```

<a id="extract-data"></a>

### データ抽出

デバイスから `my/sparkplug/topic` トピックでメッセージを受け取り、その中の `counter_group1/counter1_run` メトリクスだけを抽出して、JSON 形式で `interesting_counters/counter1_run_updates` トピックに転送したい場合の例です。以下は EMQX ダッシュボードでルールを作成し、[MQTTX](https://mqttx.app/) でテストする手順です。

<a id="create-rule-in-dashboard"></a>

#### ダッシュボードでルールを作成する

1. EMQX ダッシュボードを開き、左メニューの **Integration** -> **Rules** をクリックします。**+ Create** をクリックして **Create Rule** ページを開きます。

2. **SQL Editor** に以下の SQL 文を入力します。

   ```sql
   FOREACH
   jq('
         .metrics[] |
         select(.name == "counter_group1/counter1_run")
      ',
      spb_decode(payload)) AS item
   DO item
   FROM "my/sparkplug/topic"
   ```

   `jq` 式は名前が `counter_group1/counter1_run` のメトリクスだけを抽出します。

   ::: tip 注意

   Sparkplug B 仕様では、値が変化したときのみデータを送信することが推奨されているため、ペイロードに一部のメトリクスのみが含まれる場合があります。指定した名前の要素が配列に存在しない場合、このルールは何も出力しません。

   :::

3. ページ右側の **+ Add Action** をクリックし、**Action** ドロップダウンリストから **Republish** を選択します。再パブリッシュ先トピックに `interesting_counters/counter1_run_updates` を入力し、アクションの **Payload** に `${item}` を入力します。**Add** をクリックします。
4. **Create Rule** ページに戻り、**Save** をクリックします。ルール一覧に作成したルールが表示されます。

<a id="test-the-rule"></a>

#### ルールのテスト

MQTTX クライアントツールを使用して MQTT クライアントをシミュレートし、Sparkplug B メッセージを `my/sparkplug/topic` にパブリッシュできます。メッセージが JSON 形式に変換され、`interesting_counters/counter1_run_updates` トピックに転送されることを確認します。

1. MQTTX デスクトップクライアントを開き、EMQX ブローカーに接続します。MQTTX の詳細は [MQTTX クライアント](../clients/test-clients.md#test-with-mqttx-desktop)を参照してください。

2. 新規サブスクリプションを作成し、トピック `interesting_counters/counter1_run_updates` をサブスクライブします。

3. 右下のメッセージ送信エリアで、トピックに `my/sparkplug/topic` を入力し、ペイロードタイプに `Base64` を選択します。

4. 以下の Base64 エンコードされた Sparkplug B メッセージをコピーしてペイロード欄に貼り付けます。これは前述の Sparkplug メッセージ例をエンコードしたものです。`CPHh67HrMBIqChxjb3VudGVyX2dyb3VwMS9jb3VudGVyMV8xc2VjGPXh67HrMCACUKgDEikKHGNvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxXzVzZWMY9eHrseswIAJQVBIqCh1jb3VudGVyX2dyb3VwMS9jb3VudGVyMV8xMHNlYxj14eux6zAgAlAqEigKG2NvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxX3J1bhj14eux6zAgBVABEioKHWNvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxX3Jlc2V0GPXh67HrMCAFUAAYWA`

5. 送信ボタンをクリックしてメッセージを送信します。

   正常に動作すれば、以下のような JSON 形式のメッセージを受信します。

   ```json
   {
       "timestamp":1678094561525,
       "name":"counter_group1/counter1_run",
       "int_value":1,
       "datatype":5
   }
   ```

<a id="update-data"></a>

### データ更新

`counter_group1/counter1_run` という誤ったメトリクスを Sparkplug B エンコードペイロードから削除してからメッセージを転送したい場合を考えます。

[データ抽出](#extract-data)の例と同様に、EMQX ダッシュボードで以下のようなルールを作成し、再パブリッシュアクションを設定できます。

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Save name of metric to delete
   "counter_group1/counter1_run" as $to_delete |
   # Filter out metric with name $to_delete
   [ .metrics[] | select(.name != $to_delete) ] as $updated_metrics |
   # Update payload with new metrics
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS updated_payload
FROM "my/sparkplug/topic"
```

このルールでは、`spb_decode` でメッセージをデコードし、`jq` で名前が `counter_group1/counter1_run` のメトリクスを除外します。`DO` 句で `spb_encode` を使用して再度メッセージをエンコードします。

再パブリッシュアクションのペイロードには `${updated_payload}` を指定してください。これは更新済みの Sparkplug B エンコードメッセージの名前です。

同様に、`spb_decode` と `spb_encode` でメトリクスの値も更新できます。名前が `counter_group1/counter1_run` のメトリクスの値を 0 に更新する場合は、以下のルールを使用できます。

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Save name of metric to update
   "counter_group1/counter1_run" as $to_update |
   # Update value of metric with name $to_update
   [
     .metrics[] |
     if .name == $to_update
        then .int_value = 0
        else .
     end
   ] as $updated_metrics |
   # Update payload with new metrics
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

また、新しいメトリクス `counter_group1/counter1_new` を値 42 で追加したい場合は、以下のルールを使用できます。

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Save old metrics
   $payload | .metrics as $old_metrics |
   # New value
   {
     "name": "counter_group1/counter1_new",
     "int_value": 42,
     "datatype": 5
   } as $new_value |
   # Create new metrics array
   ($old_metrics + [ $new_value ]) as $updated_metrics |
   # Update payload with new metrics
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

<a id="filter-messages"></a>

### メッセージのフィルタリング

名前が `counter_group1/counter1_run` のメトリクスの値が 0 より大きいメッセージだけを転送したい場合は、以下のルールを使用できます。

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Save name of metric to filter on
   "counter_group1/counter1_run" as $to_filter |
   .metrics[] | select(.name == $to_filter) | .int_value as $value |
   # Filter out messages where value of metric with name $to_filter is 0 or smaller
   if $value > 0 then $payload else empty end
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

上記のルールでは、`jq` 関数は名前が `counter_group1/counter1_run` のメトリクスの値が 0 以下の場合、空配列を出力します。つまり、値が 0 以下の場合、メッセージはルールに接続されたどのアクションにも転送されません。

<a id="split-messages"></a>

### メッセージの分割

Sparkplug B エンコードメッセージを複数のメッセージに分割し、メトリクス配列の各メトリクスを個別の Sparkplug B エンコードメッセージとして再パブリッシュしたい場合は、以下のルールで実現できます。

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Output one message for each metric
   .metrics[] |
        . as $metric |
        # Let the current metric be the only one in the metrics array
        $payload | .metrics = [ $metric ]
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS output_payload
FROM "my/sparkplug/topic"
```

上記のルールでは、`jq` 関数が複数の要素を含む配列を出力します（メトリクス配列に複数の要素がある場合）。
ルールに接続されたすべてのアクションは配列の各要素に対してトリガーされます。
再パブリッシュアクションのペイロードには `${output_payload}` を設定してください。`output_payload` は `DO` 句で Sparkplug B エンコードメッセージに割り当てた名前です。

<a id="split-messages-and-send-to-topics-based-on-content"></a>

### メッセージを分割し、内容に応じてトピックへ送信する

Sparkplug B エンコードメッセージを分割しつつ、たとえばメトリクス名に基づいて各メッセージを異なるトピックに送信する場合を考えます。ここでは出力トピック名を文字列 `"my_metrics/"` とメッセージに含まれるメトリクス名の連結で構成します。以下のようにコードを少し変更すれば実現できます。

```sql
FOREACH
jq('
   # Save payload
   . as $payload |
   # Output one message for each metric
   .metrics[] |
        . as $metric |
        # Let the current metric be the only one in the metrics array
        $payload | .metrics = [ $metric ]
   ',
   spb_decode(payload)) AS item
DO
spb_encode(item) AS output_payload,
first(jq('"my_metrics/" + .metrics[0].name', item)) AS output_topic
FROM "my/sparkplug/topic"
```

再パブリッシュアクションのトピック名には `${output_topic}` を設定してください。これは `DO` 句で出力トピック名として割り当てたものです。ペイロードは `${output_payload}` に設定します。

`jq` 関数の呼び出しは `DO` 句内で `first` 関数によってラップされ、最初の（かつ唯一の）出力オブジェクトを取得します。

<a id="failures-and-cleanup"></a>

## 障害時の確認事項とクリーンアップ

| 症状 | 確認事項 |
| --- | --- |
| `spb_decode` が失敗する | バイナリの Sparkplug Protobuf データをパブリッシュします。MQTTX ではエンコード済みテストデータに Base64 ペイロードモードを選択してください。プレーン JSON は Sparkplug の通信形式のペイロードではありません。 |
| エイリアスのみのメトリクスに名前がない | 先行する Birth メッセージとパブリッシャー接続を確認し、続いてトピックのグループ・ノード・デバイスの各セグメントを確認します。 |
| フィルタリングしたメトリクスが出力されない | この更新にメトリクスが存在すること、指定した名前と一致することを確認します。Sparkplug 更新には値が変化したメトリクスのみが含まれる場合があります。 |
| 受信側でエンコード結果をデコードできない | `${output_payload}` などの SQL バイナリ出力のエイリアスを Republish のペイロードに直接使用してください。 |

各 Republish の例では、入力をパブリッシュする前に出力をサブスクライブします。意図しないルールのループを防ぐため、出力トピックをルールの入力フィルターの対象外にするか、Direct Dispatch を使用してください。テスト後はサンプルクライアントを停止し、サンプルルールを削除します。稼働中のデバイスが使用しているルールは保持してください。
