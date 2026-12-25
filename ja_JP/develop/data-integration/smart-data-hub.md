---
description: "EMQXは、メッセージの配信や外部システムとの統合に先立ってMQTTデータを検証・処理するためのスキーマ検証、メッセージ変換、およびペイロードのコーデックを提供します。"
---

# MQTTデータの検証と変換

EMQXは、メッセージの配信や外部システムとの統合に先立ってMQTTデータを検証・処理するためのスキーマ検証、メッセージ変換、およびペイロードのコーデックを提供します。

ダッシュボードの **Smart Data Hub** には、**Schema Registry**、**Schema Validation**、**Message Transform** が含まれています。

| 目的 | 使用する機能 | 効果 |
| --- | --- | --- |
| スキーマや条件に適合しないペイロードを拒否する | [スキーマ検証](schema-validation.md) | 設定されたトピックフィルターに一致するパブリッシュメッセージに適用されます。検証に失敗した場合は、メッセージを破棄したり、パブリッシャーを切断したりできます。 |
| ルーティング前にペイロード、トピック、QoS、Retainフラグ、ユーザープロパティを変更する | [メッセージ変換](message-transformation.md) | 後続のルール処理やサブスクライバーへの配信の前に、パブリッシュメッセージを変更します。 |
| 構造化されたペイロードをデコードまたはエンコードする | [スキーマレジストリ](schema-registry.md) | 検証、エンコード、デコード用のスキーマを保存します。[外部Confluentレジストリ](schema-registry.md#external-schema-registry)のAvroスキーマもサポートします。 |
| ルールアクションが配信するデータをフィルタリングしたり整形したりする | [ルールSQL](rule-get-started.md) | アクションの実行結果を生成します。フィルターは元のMQTTパブリッシュメッセージを拒否しません。 |

デプロイ時に `EMQX_FEATURES` を明示的に設定している場合は、タスクに必要な機能である `schema_validation`、`message_transformation`、またはルール処理用の `data_integration` を有効にしてください。これらの依存機能は自動的に有効になります。デフォルトの `FULL` プリセットでは追加設定は不要です。詳細は[機能ゲート](../../get-started/deploy/feature-gates.md)を参照してください。

<a id="processing-order"></a>

## 処理順序

認可されたパブリッシュメッセージに対し、EMQX はまず該当するスキーマ検証を実行し、続いて該当するメッセージ変換を実行した後、ルール処理とサブスクライバーへの配信を行います。検証または変換に失敗した場合は、設定された失敗時のアクションに応じてメッセージ処理を停止できます。

検証では、変換が実行される前に受信ペイロードをチェックします。そのため、検証条件はパブリッシャーが送信したデータ形式に適合している必要があります。複数の変換は、設定された順序で実行されます。

<a id="payload-formats-and-processing-examples"></a>

## ペイロード形式と処理例

- [JSON Schema](schema-registry-example-json.md)：登録済みのスキーマに照らして検証し、ルールの入力をフィルタリングします。
- [Avro](schema-registry-example-avro.md)：バイナリレコードとJSONを相互変換します。
- [Protobuf](schema-registry-example-protobuf.md)：名前付きメッセージ型のデータをバイナリとJSONの間で変換します。
- [Sparkplug B](sparkplug.md)：メトリクスをデコードし、メトリクスのエイリアスを解決します。
- [カスタムHTTPコーデック](schema-registry-example-external-http.md)：運用しているサービスに変換を委任します。
- [jq](rule-sql-jq.md)：ルールSQLでJSONデータを反復処理、分割、またはフィルタリングします。
