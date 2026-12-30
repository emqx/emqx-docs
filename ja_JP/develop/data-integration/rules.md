---
description: "再パブリッシュやネームスペースの動作も含め、EMQXのルールが入力を選択し、フィールドを変換してアクションを呼び出す仕組みを解説します。"
---

# EMQXルールの仕組み

ルールはMQTTメッセージ、ブローカーイベント、またはデータ統合のSourceからデータを取得します。SQLでデータを変換し、それぞれの結果を1つ以上のアクションに渡します。

<a id="rule-sql-processing"></a>

## ルールSQLの処理

ルールはSQLを使って入力を選択し、データをフィルタリングして、出力の形式を整えます。EMQXは各結果に対して、ルールに設定されたアクションを実行します。次の表は、ルールの各部分がこの処理で果たす役割を示しています。

| 要素 | 設定内容 | 例 |
| --- | --- | --- |
| 入力 | `FROM` のトピックフィルターまたはイベント | `"sensors/temperature"` または `"$events/client/disconnected"` |
| 出力フィールド | `SELECT` の式とエイリアス | `payload.temperature AS temperature` |
| 入力フィルター | `WHERE` で入力がルールの条件を満たすかどうかを判定 | `payload.temperature > 30` |
| 配列処理 | `FOREACH` で配列の要素を順に処理します。`INCASE` で個々の要素をフィルタリングし、`DO` で条件を満たした各要素の出力を定義します。これら2つの句はオプションです。 | 条件を満たしたセンサーごとに1つの結果を生成 |
| 送信先 | 1つ以上のアクション | MQTTへの再パブリッシュ、Sink経由の送信、またはデバッグ用の出力 |

SQLが結果を生成しない場合、EMQXはその入力に対するアクションを実行しません。例えば、入力が `WHERE` の条件を満たさない場合や、`INCASE` の条件を満たす配列要素がない場合が該当します。

アクションテンプレートでは、選択したフィールドを `${field}` として参照します。例えば、`SELECT payload.temperature AS temperature` を指定すると、アクションで `${temperature}` を使用できます。元のペイロードの全フィールドが自動的に含まれるわけではありません。

<a id="choose-an-action"></a>

## アクションの選択

| アクション | 用途 | 考慮すべき動作 |
| --- | --- | --- |
| [再パブリッシュ](rule-get-started.md#add-republish-action) | 別のMQTTトピックに結果を送信する | 元のパブリッシュメッセージは、元のサブスクライバーにも配信されます。Direct Dispatch を使用すると、再パブリッシュされたメッセージのパブリッシュイベントにマッチするルールはスキップされます。メッセージ配信イベントにマッチするルールは引き続き実行される場合があります。 |
| [Sink経由の転送](data-bridges.md#choose-an-integration) | 外部システムに結果を送信する | Sinkでペイロードのマッピングと配信動作を定義し、コネクターで接続設定を管理します。 |
| [コンソール出力](manage-rules.md#inspect-console-output) | デバッグ時に選択したデータを確認する | デバッグ終了後は削除してください。出力を継続するとパフォーマンスに影響する可能性があります。 |

EMQXはそれぞれの結果に対し、ルールで設定された順序でアクションを呼び出します。非同期アクションは後続のアクションより遅く完了する場合があるため、呼び出し順序によって配信順序が保証されるわけではありません。また、複数の送信先にまたがるトランザクションが成立することや、下流のコンシューマーがデータを受信したことが保証されるわけでもありません。必要な各送信先でペイロードを確認し、データ統合の配信設定を確認してください。

<a id="example-select-one-field-from-a-clients-messages"></a>

<a id="example-select-one-field-from-a-client-s-messages"></a>

## 例：クライアントのメッセージから1つのフィールドを選択する

```sql
SELECT
  payload.data AS d
FROM "t/#"
WHERE clientid = 'foo'
```

このルールは、クライアント `foo` が `t/#` に一致するトピックにパブリッシュしたメッセージを選択します。ペイロードから `data` を `d` として抽出するため、アクションで `${d}` を使用できます。

ドット表記を使用するには、JSONまたはデコード済みのマップが必要です。バイナリペイロードの場合は、[スキーマレジストリ関数](schema-registry.md)でデコードしてからフィールドを選択してください。

<a id="namespace-behavior"></a>

## ネームスペースの動作

EMQX 6.0.3以降、`rule_engine.limit_selects_in_namespace` はデフォルトで有効になっています。ネームスペースが有効な場合、ネームスペースに属するルールは、同じネームスペース内のクライアントからのメッセージおよびクライアント関連イベントによってのみトリガーされます。ルールがマッチしない場合は、[ネームスペースの分離](../../guides/multi-tenancy/namespace-overview.md#isolation-mechanisms)を確認してください。

6.1.5以降、この設定はネームスペースに属するルールの再パブリッシュ出力もそのネームスペース内に制限します。レンダリングされたトピックにまだ同じプレフィックスがない場合、EMQXは `<namespace>/` をプレフィックスとして付加します。この動作は `mqtt.namespace_as_mountpoint` とは独立しています。グローバルルールや `rule_engine.limit_selects_in_namespace = false` の環境では、レンダリングされたトピックがそのまま使用されます。分離のルールの詳細は、[ルールのネームスペース分離](../../guides/multi-tenancy/namespace-overview.md#rule-namespace-isolation)を参照してください。

<a id="choose-the-next-task"></a>

## 次のタスクの選択

- [MQTTメッセージのフィルタリングと再パブリッシュ](rule-get-started.md)でルールを作成し、検証する。
- [SQL構文](rule-sql-syntax.md)、[入力フィールド](rule-sql-events-and-fields.md)、[関数](rule-sql-builtin-functions.md)を確認する。
- [jqでJSONを変換する](rule-sql-jq.md)。
- [ルーティング前にパブリッシュメッセージを検証または変換する](smart-data-hub.md)。
