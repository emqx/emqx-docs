---
description: "EMQXルールによるSparkplug Bメトリクスのデコード、変換、ルーティング方法と、エイリアスマッピングを使ったメトリクス名の復元方法を学びます。"
---

# Sparkplug Bメトリクスのデコードとルーティング

Sparkplug Bは産業用デバイスがMQTT経由でメトリクスや状態を報告する方法を定義しています。EMQXルールはこれらのメトリクスをデコード、変換、ルーティングして下流のアプリケーションに送信できます。

## Sparkplug Bデータフォーマット

Sparkplug BはProtocol Buffers（Protobuf）ペイロードを使用します。組み込みの`spb_decode`および`spb_encode`関数はスキーマ登録なしで動作します。`schema_decode`や`schema_encode`を使用する場合は、まず[スキーマレジストリ](./schema-registry.md)に[Sparkplug B Protobufスキーマ](https://github.com/eclipse/tahu/blob/46f25e79f34234e6145d11108660dfd9133ae50d/sparkplug_b/sparkplug_b.proto)を登録してください。

::: tip 注意

以前の`sparkplug_encode`および`sparkplug_decode`関数は、`bytes_value`の扱いがSparkplug仕様と互換性がなかったため非推奨となりました。代わりに更新された`spb_encode`および`spb_decode`関数を使用してください。

:::

## Sparkplug B関数

EMQXはSparkplug Bデータのエンコード・デコード用に2つのルールエンジンSQL関数`spb_encode`と`spb_decode`を提供しています。[実用例](#sparkplug-examples)ではこれらの関数を様々なシナリオで使う方法を示します。

Sparkplug Bのエンコード・デコード関数は、ルールエンジンとその`jq`関数の柔軟性により多様な処理が可能です。ルールエンジンと`jq`関数の詳細は以下を参照してください。

- [ルールの作成](rule-get-started.md)
- [ルールエンジンSQL言語](rule-sql-syntax.md)
- [ルールエンジンのJQ関数](rule-sql-jq.md)
- [JQプログラミング言語の完全な説明](https://jqlang.org/manual/)

### `spb_decode`

`spb_decode`関数はSparkplug Bメッセージをデコードするために使います。例えば、Sparkplug Bエンコード済みメッセージの内容に基づいて特定のトピックに転送したり、メッセージを何らかの形で変更したい場合に利用します。生のSparkplug Bエンコードペイロードをより扱いやすい形式に変換し、さらに処理や解析が可能になります。

使用例：

```sql
select
  spb_decode(payload) as decoded
from "t"
```

上記例では、`payload`はデコードしたい生のSparkplug Bメッセージを指します。

[Sparkplug B Protobufスキーマ](https://github.com/emqx/emqx/blob/039e27a153422028e3d0e7d517a521a84787d4a8/lib-ee/emqx_ee_schema_registry/priv/sparkplug_b.proto)はメッセージ構造の理解に役立ちます。

### `spb_encode`

`spb_encode`関数はデータをSparkplug Bメッセージにエンコードするために使います。これはSparkplug BメッセージをMQTTクライアントやシステムの他コンポーネントに送信する際に特に有用です。

使用例：

```sql
select
  spb_encode(json_decode(payload)) as encoded
from "t"
```

上記例では、`payload`はSparkplug Bメッセージにエンコードしたいデータを指します。

## Sparkplug Bエイリアスマッピング

`alias`はSparkplug Bメトリクスの数値識別子です。デバイスがオンラインになると、NBIRTHまたはDBIRTHメッセージで各メトリクスの`name`と`alias`を宣言します。その後のNDATAまたはDDATAメッセージでは、デバイスは完全なメトリクス名の代わりに`alias`のみを送信でき、メッセージサイズとネットワークオーバーヘッドを削減します。

エイリアスはSparkplug Bセッション内でのみ意味を持つため、受信側はエイリアスのみのデータを解釈するためにエイリアスから名前へのマッピングを必要とします。このマッピングは、対応するNBIRTHまたはDBIRTHメッセージで宣言されたメトリクス名に各エイリアスを関連付けます。

EMQXはSparkplug Bデータをデコードしてルール処理を行い、その結果を標準MQTTクライアントやデータプラットフォームなどの非Sparkplug Bクライアントに転送できます。これらの下流システムは通常Sparkplug Bセッション状態を保持しないため、エイリアスのみのメトリクスを自力で解決できません。EMQX 6.0.2以降、EMQXはエイリアスマッピングをサポートしています。現在のMQTTクライアントセッションに対応するマッピングがある場合、`spb_decode`はデコード時にエイリアスのみのメトリクスに不足しているメトリクス名を追加します。

::: warning 重要なお知らせ

EMQX 6.3.0以降、EMQXはMQTTクライアントが直接パブリッシュしたメッセージのみエイリアスマッピングを保持します。MQTTブリッジや他の内部経路を通じて取り込まれたメッセージはマッピングを作成・使用しません。そのため、これらの経路経由で受信したエイリアスのみのNDATAまたはDDATAメッセージに対して`spb_decode`はメトリクス名を復元しません。

:::

### Sparkplug Bエイリアスマッピングの動作

EMQX 6.3.3以降、発行クライアントのリスナーがトピックマウントポイントを適用している場合でもNDATAおよびDDATAのエイリアス検索が機能します。同様に直接パブリッシュかつセッション要件が適用されます。

エイリアスマッピングが有効な場合、EMQXは以下のようにSparkplug Bメッセージを処理します。

1. **NBIRTH / DBIRTHメッセージの処理**

   MQTTクライアントがNBIRTHまたはDBIRTHメッセージを直接パブリッシュすると、EMQXはペイロード内のメトリクスを調査し、`name`と`alias`の両方が定義されたメトリクスについてエイリアスから名前へのマッピングを記録します。

2. **セッションごとのマッピング維持**

   エイリアスマッピングはMQTTクライアントセッションごとに管理され、Sparkplug Bのセマンティクスに従います。

   - ノードレベルメトリクス（NBIRTH / NDATA）とデバイスレベルメトリクス（DBIRTH / DDATA）は別々に追跡されます。
   - 異なるクライアントのマッピングは完全に分離され、相互に干渉しません。

3. **`spb_decode`出力の強化**

   ルールエンジンがNDATAまたはDDATAメッセージに対して`spb_decode`を呼び出し、メトリクスに`alias`はあるが`name`がない場合、EMQXは現在のMQTTクライアントセッションで記録されたマッピングを使って対応するメトリクス名を復元します。

   現在のセッションに該当マッピングがない場合、`spb_decode`はメトリクス名を追加せずにメッセージをデコードします。

4. **セッション終了時のクリーンアップ**

   クライアントが切断されると、そのセッションに関連付けられたエイリアスマッピングは削除されます。EMQXはセッション終了後にSparkplug B状態を保持または復元しません。

### エイリアスマッピングの設定

エイリアスマッピングはデフォルトで有効です。EMQXでSparkplug Bメトリクスのエイリアス追跡と復元を無効にしたい場合は、設定ファイルで以下のように設定してください。

```hocon
schema_registry {
  sparkplugb {
    enable_alias_mapping = false
  }
}
```

::: tip 注意

- エイリアスマッピングはエイリアスマッピング有効時にMQTTクライアントが直接パブリッシュしたNBIRTH / DBIRTHメッセージからのみ作成されます。
- クライアントがすでにバースメッセージを送信済みの場合、マッピングを適用するには再接続してNBIRTH / DBIRTHを再度パブリッシュする必要があります。

:::

### エイリアスマッピングの例

この例では、EMQXダッシュボードとMQTTXを使ってエイリアスのみのDDATAメッセージをフルメトリクス名を含むJSONデータに変換し、その結果を非Sparkplug Bクライアントに転送する方法を示します。

#### 目的

- **Sparkplug Bデバイス**：DBIRTHで`name + alias`を宣言し、DDATAでは`alias`のみをパブリッシュ。
- **EMQX**：`spb_decode`でメトリクス名を自動復元。
- **下流サブスクライバー**：Sparkplug Bの知識不要で標準JSONメッセージを受信。

#### 前提条件

- EMQX 6.0.2以降、Sparkplug Bエイリアスマッピング有効（`enable_alias_mapping = true`）
- [MQTTX](https://mqttx.app/)
- DBIRTHおよびDDATAの両方をパブリッシュするためのEMQXへの直接MQTTクライアント接続1つ

#### ステップ1: EMQXダッシュボードでルール作成

1. ダッシュボード左メニューの**Integration** -> **Rules**をクリック。

2. **+ Create**をクリックして新規ルール作成画面へ。

3. **SQL Editor**に以下を入力。

   ```sql
   SELECT
     spb_decode(payload) AS decoded
   FROM "spBv1.0/+/DDATA/+/+"
   ```

   ::: tip 注意

   - ルールはトピックフィルター`spBv1.0/+/DDATA/+/+`でメッセージを選択します。
   - `spb_decode(payload)`はSparkplug Bペイロードをデコードし、エイリアスマッピング有効時は現在のパブリッシャーセッションに対応するマッピングがあれば不足するメトリクス名を復元します。

   :::

4. **+ Add Action**をクリックしてアクションを追加。

5. アクションタイプに**Republish**を選択。

6. アクション設定：

   - **Topic**：`decoded/sparkplug/data`
   - **Payload**：`${decoded}`

7. **Add**をクリック。

8. **Save**をクリックしてルール作成完了。

   ![sparkplugb_alias_mapping_create_rule](./assets/sparkplugb_alias_mapping_create_rule.png)

#### ステップ2: MQTTXでサブスクライバー準備

1. MQTTXを開き、EMQXブローカーへの新規接続を作成。

2. トピック`decoded/sparkplug/data`をサブスクライブ。

このサブスクライバーは**非Sparkplug Bクライアント**で、プレーンなJSONデータを期待します。

#### ステップ3: 同一接続でバースとデータをパブリッシュ

DBIRTHとDDATAの両方を送信するためにMQTTXの接続を1つ開いたままにします。ペイロードタイプは**Base64**を選択し、MQTTXがBase64テキストではなくデコード済みのバイナリバイトをパブリッシュするようにします。以下のフィクスチャはエイリアス検索を分離しています。実際のSparkplugアプリケーションはノードライフサイクルも実装する必要があります。

まず`spBv1.0/group1/DBIRTH/eon1/device1`に以下をパブリッシュ：

```text
Eh0KEkRldmljZS9UZW1wZXJhdHVyZRAAIAllAACRQhIaCg9EZXZpY2UvUHJlc3N1cmUQASAJZQCAykI=
```

このフィクスチャは以下の型付きメトリクスを宣言します：

```json
{"metrics":[{"name":"Device/Temperature","alias":0,"datatype":9,"float_value":72.5},{"name":"Device/Pressure","alias":1,"datatype":9,"float_value":101.25}]}
```

次に、**同じ接続**から以下のDDATAフィクスチャを`spBv1.0/group1/DDATA/eon1/device1`にパブリッシュ：

```text
EgkQACAJZQAAkkISCRABIAllAADJQg==
```

これはメトリクス名なしでエイリアス`0`に`float_value` `73.0`、エイリアス`1`に`float_value` `100.5`を含みます。データタイプ`9`はFloatを意味し、`float_value`はその値を持つProtobufフィールドです。

#### ステップ4: デコード結果の検証

`decoded/sparkplug/data`のサブスクライバーは両エイリアスに対して名前が復元されたJSONを受信するはずです。受信ペイロードの該当フィールドを比較してください。ペイロード全体には追加フィールドが含まれる場合があり、数値のフォーマットは異なることがあります。

```json
{
  "metrics": [
    {"alias": 0, "name": "Device/Temperature", "float_value": 73.0},
    {"alias": 1, "name": "Device/Pressure", "float_value": 100.5}
  ]
}
```

名前がない場合は、同じパブリッシャー接続が先にDBIRTHを送信しているか、エイリアスマッピングが有効か、グループ／ノード／デバイストピックセグメントが一致しているかを確認してください。再接続後はデータ更新前にバースメッセージを再送信してください。

<a id="sparkplug-examples"></a>

## `spb_decode`と`spb_encode`の使用例

まず[データ抽出](#extract-data)から始めて、Sparkplug Bペイロードをデコードし単一メトリクスをJSONとして再パブリッシュする方法を示します。残りの例ではSparkplug Bメッセージの更新、フィルタリング、分割方法を説明します。

以下のような構造のSparkplug Bエンコード済みメッセージがあるとします。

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

### データ抽出

デバイスからトピック`my/sparkplug/topic`でメッセージを受け取り、`counter_group1/counter1_run`メトリクスのみをJSON形式で`interesting_counters/counter1_run_updates`トピックに転送したいとします。以下の手順でEMQXダッシュボードにルールを作成し、[MQTTX](https://mqttx.app/)クライアントツールでテストします。

#### ダッシュボードでルール作成

1. EMQXダッシュボードを開き、左ナビゲーションメニューの**Integration** -> **Rules**をクリック。**+ Create**をクリックして**Create Rule**画面へ。

2. **SQL Editor**に以下SQL文を入力。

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

   `jq`式は`counter_group1/counter1_run`という名前のメトリクスのみを選択します。

   ::: tip 注意

   Sparkplug B仕様ではデータは変化時のみ送信することが推奨されているため、ペイロードに指定名のメトリクスが存在しない場合はこのルールは何も出力しません。

   :::

3. ページ右側の**+ Add Action**をクリック。アクションの種類から**Republish**を選択。再パブリッシュ先トピックに`interesting_counters/counter1_run_updates`を入力し、ペイロードに`${item}`を設定。**Add**をクリック。

4. **Create Rule**ページに戻り、**Save**をクリック。ルールがリストに表示されます。

#### ルールのテスト

MQTTXクライアントツールを使い、Sparkplug Bメッセージを`my/sparkplug/topic`にパブリッシュして、メッセージが変換され`interesting_counters/counter1_run_updates`トピックにJSON形式で転送されることを確認します。

1. MQTTXクライアントデスクトップを開き、EMQXブローカーに接続します。MQTTXの詳細は[MQTTXクライアント](../clients/test-clients.md#test-with-mqttx-desktop)を参照してください。

2. 新規サブスクリプションを作成し、トピック`interesting_counters/counter1_run_updates`をサブスクライブ。

3. 画面右下のメッセージ送信エリアにトピック`my/sparkplug/topic`を入力。ペイロードタイプは`Base64`を選択。

4. 以下のBase64エンコード済みSparkplug Bメッセージをコピーしペイロード欄に貼り付け。これは前述のSparkplugメッセージ例のエンコード版です。

   ```
   CPHh67HrMBIqChxjb3VudGVyX2dyb3VwMS9jb3VudGVyMV8xc2VjGPXh67HrMCACUKgDEikKHGNvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxXzVzZWMY9eHrseswIAJQVBIqCh1jb3VudGVyX2dyb3VwMS9jb3VudGVyMV8xMHNlYxj14eux6zAgAlAqEigKG2NvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxX3J1bhj14eux6zAgBVABEioKHWNvdW50ZXJfZ3JvdXAxL2NvdW50ZXIxX3Jlc2V0GPXh67HrMCAFUAAYWA
   ```

5. 送信ボタンをクリック。

   正常に動作すれば、以下のようなJSON形式のメッセージを受信します。

   ```json
   {
       "timestamp":1678094561525,
       "name":"counter_group1/counter1_run",
       "int_value":1,
       "datatype":5
   }
   ```

### データ更新

誤ったメトリクス`counter_group1/counter1_run`をSparkplug Bエンコード済みペイロードから削除してからメッセージを転送したい場合を考えます。

[データ抽出](#extract-data)の例と同様に、EMQXダッシュボードで以下のルールを作成し、再パブリッシュアクションを設定します。

```sql
FOREACH
jq('
   # ペイロードを保存
   . as $payload |
   # 削除対象のメトリクス名を保存
   "counter_group1/counter1_run" as $to_delete |
   # $to_deleteと異なるメトリクスのみをフィルタリング
   [ .metrics[] | select(.name != $to_delete) ] as $updated_metrics |
   # 新しいメトリクス配列でペイロードを更新
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS updated_payload
FROM "my/sparkplug/topic"
```

このルールでは、`spb_decode`でメッセージをデコードし、`jq`で`counter_group1/counter1_run`メトリクスを除外します。`DO`句で`spb_encode`を使いメッセージを再エンコードします。

再パブリッシュアクションのペイロードには`${updated_payload}`を指定してください。これは更新済みSparkplug Bエンコードメッセージの名前です。

同様に、メトリクス`counter_group1/counter1_run`の値を0に更新したい場合は以下のルールを使えます。

```sql
FOREACH
jq('
   # ペイロードを保存
   . as $payload |
   # 更新対象のメトリクス名を保存
   "counter_group1/counter1_run" as $to_update |
   # $to_updateに該当するメトリクスの値を更新
   [
     .metrics[] |
     if .name == $to_update
        then .int_value = 0
        else .
     end
   ] as $updated_metrics |
   # 新しいメトリクス配列でペイロードを更新
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

また、新しいメトリクス`counter_group1/counter1_new`を値42で追加したい場合は以下のルールを使用できます。

```sql
FOREACH
jq('
   # ペイロードを保存
   . as $payload |
   # 既存メトリクスを保存
   $payload | .metrics as $old_metrics |
   # 新しいメトリクス値
   {
     "name": "counter_group1/counter1_new",
     "int_value": 42,
     "datatype": 5
   } as $new_value |
   # 新しいメトリクス配列を作成
   ($old_metrics + [ $new_value ]) as $updated_metrics |
   # 新しいメトリクス配列でペイロードを更新
   $payload | .metrics = $updated_metrics
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

### メッセージのフィルタリング

メトリクス`counter_group1/counter1_run`の値が0より大きいメッセージのみを転送したい場合、以下のルールを使えます。

```sql
FOREACH
jq('
   # ペイロードを保存
   . as $payload |
   # フィルタ対象のメトリクス名を保存
   "counter_group1/counter1_run" as $to_filter |
   .metrics[] | select(.name == $to_filter) | .int_value as $value |
   # $to_filterの値が0以下ならメッセージを除外
   if $value > 0 then $payload else empty end
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS item
FROM "my/sparkplug/topic"
```

上記ルールでは、`jq`関数が値が0以下の場合に空配列を出力します。これにより、値が0以下のメッセージはルールに接続されたアクションに転送されません。

### メッセージの分割

Sparkplug Bエンコード済みメッセージを複数のメッセージに分割し、メトリクス配列の各メトリクスを別々のSparkplug Bエンコード済みメッセージとして再パブリッシュしたい場合、以下のルールで実現できます。

```sql
FOREACH
jq('
   # ペイロードを保存
   . as $payload |
   # 各メトリクスごとに1つのメッセージを出力
   .metrics[] |
        . as $metric |
        # 現在のメトリクスのみをメトリクス配列に設定
        $payload | .metrics = [ $metric ]
   ',
   spb_decode(payload)) AS item
DO spb_encode(item) AS output_payload
FROM "my/sparkplug/topic"
```

このルールでは、`jq`関数が複数のアイテムを含む配列を出力します（メトリクス配列に複数アイテムがある場合）。ルールに接続されたすべてのアクションは配列の各アイテムごとにトリガーされます。再パブリッシュアクションのペイロードは`${output_payload}`に設定してください。これは`DO`句でSparkplug Bエンコード済みメッセージに割り当てた名前です。

### メッセージの分割とコンテンツに基づくトピック送信

Sparkplug Bエンコード済みメッセージを分割しつつ、例えばメトリクス名に基づいて各メッセージを異なるトピックに送信したい場合を考えます。出力トピック名は文字列`"my_metrics/"`とメッセージ内のメトリクス名を連結して構築するとします。以下のように少し修正したコードで実現可能です。

```sql
FOREACH
jq('
   # ペイロードを保存
   . as $payload |
   # 各メトリクスごとに1つのメッセージを出力
   .metrics[] |
        . as $metric |
        # 現在のメトリクスのみをメトリクス配列に設定
        $payload | .metrics = [ $metric ]
   ',
   spb_decode(payload)) AS item
DO
spb_encode(item) AS output_payload,
first(jq('"my_metrics/" + .metrics[0].name', item)) AS output_topic
FROM "my/sparkplug/topic"
```

再パブリッシュアクションのトピック名は`${output_topic}`に設定してください。これは`DO`句で出力トピックに割り当てた名前です。ペイロードは`${output_payload}`に設定します。

`jq`関数呼び出しは`DO`句内で`first`関数でラップされ、最初の（かつ唯一の）出力オブジェクトを取得しています。

## 障害と対処

| 症状 | チェックポイント |
| --- | --- |
| `spb_decode`が失敗する | バイナリのSparkplug Protobufバイトをパブリッシュしているか。MQTTXではエンコード済みフィクスチャにBase64ペイロードモードを選択してください。プレーンJSONはSparkplugワイヤペイロードではありません。 |
| エイリアスのみのメトリクスに名前がない | 直前のバースメッセージとパブリッシャー接続、グループ／ノード／デバイストピックセグメントを確認してください。 |
| フィルタリングされたメトリクスが出力されない | この更新にメトリクスが存在し、指定名と一致しているか確認してください。Sparkplugの更新は変更されたメトリクスのみを含む場合があります。 |
| 受信側がエンコード済み結果をデコードできない | 再パブリッシュペイロードにSQLバイナリ出力エイリアス（例：`${output_payload}`）を直接使用してください。 |

各再パブリッシュ例では、入力をパブリッシュする前に出力トピックをサブスクライブしてください。出力トピックはルールの入力フィルター外に置くか、Direct Dispatchを使って意図しないルールループを避けてください。テスト後は例示クライアントを停止し、サンプルルールを削除してください。アクティブなデバイスで使用中のルールは保持してください。
