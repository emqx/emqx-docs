---
description: "EMQXルールがどのように入力を選択し、フィールドを変換し、Republishやネームスペースの動作を含むアクションを呼び出すかを理解します。"
---

# EMQXルールの動作

ルールはMQTTメッセージ、ブローカーイベント、または統合ソースからデータを選択します。そのデータをSQLで変換し、各結果を1つ以上のアクションに渡します。

## ルールのSQL処理

ルールはSQLを使って入力を選択し、データをフィルタリングし、結果を整形します。EMQXはルールに設定されたアクションを各結果に対して実行します。以下の表は、ルールの各部分がこの処理にどのように寄与するかを示しています。

| 部分 | 設定内容 | 例 |
| --- | --- | --- |
| 入力 | `FROM` トピックフィルターまたはイベント | `"sensors/temperature"` または `"$events/client/disconnected"` |
| 出力フィールド | `SELECT` 式とエイリアス | `payload.temperature AS temperature` |
| 入力フィルター | `WHERE` で入力がルール条件を満たすか判定 | `payload.temperature > 30` |
| 配列処理 | `FOREACH` で配列を反復。`INCASE` は個々の要素をフィルタリングし、`DO` は保持された各要素の出力を定義。両方の句は任意。 | 保持された各センサーごとに1つの結果を生成 |
| 宛先 | 1つ以上のアクション | MQTTへのRepublish、Sink経由の送信、またはデバッグ用の出力 |

SQLが結果を生成しない場合、EMQXはその入力に対するアクションをスキップします。例えば、入力が`WHERE`条件を満たさなかったり、配列要素が`INCASE`条件を通過しなかった場合です。

アクションテンプレートは選択されたフィールドを`${field}`として参照します。例えば、`SELECT payload.temperature AS temperature`はアクションで`${temperature}`を利用可能にします。元のペイロードのすべてのフィールドが自動的に含まれるわけではありません。

## アクションの選択

| アクション | 用途 | 挙動に注意すべき点 |
| --- | --- | --- |
| [Republish](rule-get-started.md#add-republish-action) | 結果を別のMQTTトピックに送信 | 元のパブリッシュは元のサブスクライバーに届きます。Direct DispatchはRepublishされたメッセージのパブリッシュイベントにマッチするルールをスキップします。メッセージ配信イベントにマッチするルールは実行されます。 |
| [Sink経由で転送](data-bridges.md#choose-an-integration) | 結果を外部システムに送信 | Sinkがペイロードマッピングと配信動作を定義し、Connectorが接続設定を保持します。 |
| [コンソール出力](manage-rules.md#inspect-console-output) | デバッグ時に選択データを確認 | デバッグ後は削除してください。継続的な出力はパフォーマンスに影響を与える可能性があります。 |

EMQXは各結果に対してルールで設定された順序でアクションを呼び出します。非同期アクションは後のアクションより後に完了することがあるため、呼び出し順序が配信順序を保証するわけではありません。これは宛先間のトランザクションを確立するものでも、下流の消費者がデータを受信したことを証明するものでもありません。必要な各宛先でペイロードを検証し、統合の配信設定を確認してください。

<a id="example-select-one-field-from-a-clients-messages"></a>

## 例：クライアントのメッセージから1つのフィールドを選択

```sql
SELECT
  payload.data AS d
FROM "t/#"
WHERE clientid = 'foo'
```

このルールは、クライアント`foo`が`"t/#"`にマッチするトピックにパブリッシュしたメッセージを選択します。ペイロードの`data`を`d`として抽出し、アクションは`${d}`を利用できます。

ドット表記はJSONまたはデコード済みマップが必要です。バイナリペイロードの場合は、[スキーマレジストリ関数](schema-registry.md)でデコードしてからフィールドを選択してください。

## ネームスペースの動作

EMQX 6.0.3以降、`rule_engine.limit_selects_in_namespace`はデフォルトで有効です。ネームスペースが有効な場合、ネームスペース内のルールはそのネームスペースのクライアントからのメッセージおよびクライアント関連イベントによってのみトリガーされます。ルールがマッチしない場合は、[ネームスペースの分離](../../guides/multi-tenancy/namespace-overview.md#isolation-mechanisms)を確認してください。

6.1.5以降、この設定はネームスペース内のルールのRepublish出力もそのネームスペースに制限します。EMQXはレンダリングされたトピックにすでにそのプレフィックスがない限り、`<namespace>/`をプレフィックスとして付加します。これは`mqtt.namespace_as_mountpoint`とは独立しています。グローバルルールおよび`rule_engine.limit_selects_in_namespace = false`のデプロイメントはレンダリングされたトピックを直接使用します。完全な分離ルールは[ルールのネームスペース分離](../../guides/multi-tenancy/namespace-overview.md#rule-namespace-isolation)を参照してください。

## 次のタスクを選択

- [MQTTメッセージのフィルターとRepublish](rule-get-started.md)でルールを作成し検証する。
- [SQL構文](rule-sql-syntax.md)、[入力フィールド](rule-sql-events-and-fields.md)、または[関数](rule-sql-builtin-functions.md)を参照する。
- [jqでJSONを変換](rule-sql-jq.md)する。
- [ルーティング前にパブリッシュを検証または変換](smart-data-hub.md)する。
