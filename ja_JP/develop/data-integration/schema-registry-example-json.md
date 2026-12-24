---
description: "整数がちょうど2つ含まれるJSON配列のみを再パブリッシュします。このルールはアクションの入力をフィルタリングし、元のMQTTメッセージを拒否するものではありません。ルーティング前に無効なパブリッシュを拒否するにはスキーマ検証を使用してください。"
---

# JSONスキーマでルールをフィルタリングする

整数がちょうど2つ含まれるJSON配列のみを再パブリッシュします。このルールはアクションの入力をフィルタリングし、元のMQTTメッセージを拒否するものではありません。ルーティング前に無効なパブリッシュを拒否するには[スキーマ検証](schema-validation.md)を使用してください。

## はじめに

このdraft 2020-12の例では、EMQX Enterprise 6.0.4以降、スキーマとルールを管理できるダッシュボードアカウント、および[MQTTX CLI](https://mqttx.app/cli)を使用します。コマンドはローカルのテストブローカー `127.0.0.1:1883` を使用しています。デプロイ環境に合わせてエンドポイントやセキュリティ設定を調整してください。

<a id="1-register-the-schema"></a>

## スキーマの登録

**Smart Data Hub -> Schema Registry -> Internal -> Create** を開きます。スキーマ名を `json_array` とし、**JSON Schema** を選択して以下を入力します。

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

**Create** をクリックします。`prefixItems` は配列の各位置を記述し、ローカル参照は2番目の値にも同じ整数チェックを適用します。`minItems` と `maxItems` はちょうど2つの値を要求します。

<a id="2-attach-the-schema-check-to-a-rule"></a>

## スキーマチェックをルールに紐付ける

**Integration -> Rules -> Create** を開きます。ルール名を `validate_json_array` とし、以下を入力します。

```sql
SELECT *
FROM "t/json"
WHERE schema_check('json_array', payload)
```

**Republish** を追加し、トピックを `validated/json`、ペイロードを `${payload}`、QoS を `0`、retain を `false`、Direct Dispatch を有効にします。ルールを保存します。スキーマチェックが `false` の場合、その入力に対してアクションは実行されません。

## マッチするペイロードとマッチしないペイロードの検証

まず、ダッシュボードでSQLを検証します。

1. `validate_json_array` を開き、**Try It Out** を有効にし、テストターゲットに **SQL** を選択します。
2. データソースに **Message Publish** を選択し、**Topic** に `t/json`、**Payload** に `[1, 2]` を設定して **Run Test** をクリックします。**Output Result** に入力ペイロードが含まれているはずです。
3. `[1, "two"]` で繰り返します。SQLテストは `SQL Not Match` を報告するはずです。

次に、MQTTクライアントで配信を検証します。ターミナルAでサブスクライブし、確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i json-schema-sub -t validated/json
```

ターミナルBで有効なデータをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i json-schema-pub -t t/json -m '[1, 2]'
```

ターミナルAは `validated/json` で `[1, 2]` を受信するはずです。次に、2番目の整数チェックに失敗する値をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i json-schema-pub -t t/json -m '[1, "two"]'
```

この入力に対してルールは **Republish** をスキップするため、`validated/json` のサブスクライバーはメッセージを受信しません。`t/json` の通常のMQTT配信は引き続き行われます。`[3, 4]` を `t/json` にパブリッシュし、`validated/json` で受信できることを確認して、サブスクライバーが正常に動作していることを示してください。

## 対応しているJSONスキーマドラフト

EMQX 6.0.4以降、スキーマレジストリは draft-03、draft-04、draft-06、draft 2019-09、draft 2020-12 をサポートしています。`$schema` でドラフトを選択します。省略した場合のデフォルトは draft-06 です。

| ドラフト | 制限事項 |
| --- | --- |
| 2019-09 | `$recursiveRef` とリモートスキーマ参照はサポートされていません。 |
| 2020-12 | `$dynamicRef` とリモートスキーマ参照はサポートされていません。 |

サポートされていないキーワードは無視されず、検証エラーとなります。選択したドラフトのサポートされているサブセットを使用してください。

## 有効なペイロードがフィルタされる場合

`schema_check()` の最初の引数が登録済みスキーマ名と一致していること、ルールの入力が `t/json` であること、ペイロードがちょうど2つの整数からなるJSON配列であることを確認してください。配列を含む文字列や3つの値を持つ配列は異なる入力です。解析エラーやサポートされていないキーワードのエラーは **Try It Out** で確認してください。

## クリーンアップ

サブスクライバーを停止します。**Integration → Rules** で `validate_json_array` を無効化して設定を保持するか、例の使用が終わったら削除してください。`json_array` を削除する前に、参照しているルールやバリデーターがないことを確認してください。保持したサンプルルールも含みます。
