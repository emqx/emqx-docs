---
description: "整数を2つだけ含むJSON配列を再パブリッシュします。このルールはアクションへの入力をフィルタリングしますが、元のMQTTメッセージは拒否しません。ルーティング前に無効なパブリッシュを拒否するには、スキーマ検証を使用します。"
---

# JSON Schema を使用してルールをフィルタリングする

整数を2つだけ含むJSON配列を再パブリッシュします。このルールはアクションへの入力をフィルタリングしますが、元のMQTTメッセージは拒否しません。ルーティング前に無効なパブリッシュを拒否するには、[スキーマ検証](schema-validation.md) を使用してください。

<a id="before-you-begin"></a>

## 前提条件

この draft 2020-12 の例では、EMQX Enterprise 6.0.4以降、スキーマとルールを管理できるダッシュボードアカウント、および [MQTTX CLI](https://mqttx.app/cli) を使用します。コマンドではローカルテストブローカーの `127.0.0.1:1883` を使用します。環境に合わせてエンドポイントとセキュリティ設定を変更してください。

<a id="1-register-the-schema"></a>

<a id="register-the-schema"></a>

## スキーマを登録する

**Smart Data Hub -> Schema Registry -> Internal -> Create** を開きます。スキーマ名を `json_array` に設定し、**JSON Schema** を選択して、次の内容を入力します。

```json
{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "type": "array",
  "prefixItems": [
    {"type": "integer"},
    {"$ref": "#/prefixItems/0"}
  ],
  "minItems": 2,
  "maxItems": 2
}
```

**Create** をクリックします。`prefixItems` は配列内の各位置を記述します。ローカル参照により2番目の値にも同じ整数チェックが適用されます。`minItems` と `maxItems` は値がちょうど2つであることを要求します。

<a id="2-attach-the-schema-check-to-a-rule"></a>

<a id="attach-the-schema-check-to-a-rule"></a>

## ルールにスキーマチェックを追加する

**Integration -> Rules -> Create** を開きます。ルール名を `validate_json_array` に設定し、次の内容を入力します。

```sql
SELECT *
FROM "t/json"
WHERE schema_check('json_array', payload)
```

**Republish** を追加し、トピックを `validated/json`、ペイロードを `${payload}`、QoS を `0`、Retain を `false` に設定し、Direct Dispatch を有効にします。ルールを保存します。スキーマチェックの結果が `false` の場合、その入力に対するアクションは実行されません。

<a id="verify-matching-and-nonmatching-payloads"></a>

## 一致するペイロードと一致しないペイロードを検証する

まず、ダッシュボードで SQL を検証します。

1. `validate_json_array` を開き、**Try It Out** を有効にし、テスト対象として **SQL** を選択します。
2. データソースとして **Message Publish** を選択します。**Topic** を `t/json`、**Payload** を `[1, 2]` に設定し、**Run Test** をクリックします。**Output Result** に入力ペイロードが含まれることを確認します。
3. `[1, "two"]` で同じ操作を繰り返します。SQL テストでは `SQL Not Match` が表示されます。

次に、MQTT クライアントを使用して配信を検証します。ターミナル A でサブスクライブし、確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i json-schema-sub -t validated/json
```

ターミナル B で有効なデータをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i json-schema-pub -t t/json -m '[1, 2]'
```

ターミナル A では `validated/json` で `[1, 2]` を受信します。次に、2番目の整数チェックに失敗する値をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i json-schema-pub -t t/json -m '[1, "two"]'
```

ルールはこの入力に対して **Republish** をスキップするため、`validated/json` のサブスクライバーはメッセージを受信しません。`t/json` のサブスクライバーへの通常の MQTT 配信は引き続き行われる可能性があります。`t/json` に `[3, 4]` をパブリッシュし、`validated/json` で受信できることを確認して、サブスクライバーが引き続き動作していることを検証します。

<a id="supported-json-schema-drafts"></a>

## サポートされる JSON Schema のドラフト

EMQX 6.0.4以降、スキーマレジストリは draft-03、draft-04、draft-06、draft 2019-09、および draft 2020-12 をサポートします。`$schema` でドラフトを選択します。省略した場合のデフォルトは draft-06 です。

| ドラフト | 制限事項 |
| --- | --- |
| 2019-09 | `$recursiveRef` とリモートスキーマ参照はサポートされていません。 |
| 2020-12 | `$dynamicRef` とリモートスキーマ参照はサポートされていません。 |

サポートされていないキーワードは、無視されるのではなく検証エラーになります。選択したドラフトでサポートされているサブセットを使用してください。

<a id="if-a-valid-payload-is-filtered"></a>

## 有効なペイロードが除外される場合

`schema_check()` の最初の引数が登録済みのスキーマ名と一致すること、ルールの入力が `t/json` であること、ペイロードが整数を2つだけ含む JSON 配列であることを確認してください。配列を含む文字列や値が3つある配列は異なる入力です。**Try It Out** でパースエラーやサポートされていないキーワードのエラーを確認してください。

<a id="clean-up"></a>

## クリーンアップ

サブスクライバーを停止します。**Integration → Rules** で `validate_json_array` を無効化して設定を保持するか、例の使用が終了した場合は削除します。`json_array` を削除する前に、保持したサンプルルールを含め、ルールやバリデーターから参照されていないことを確認してください。
