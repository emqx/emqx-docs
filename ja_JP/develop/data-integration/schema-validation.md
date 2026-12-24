---
description: "tempが101以上の整数である場合のみJSONメッセージを許可するバリデーターを作成します。サブスクライバーで有効なメッセージを1件検証し、バリデーターの失敗メトリクスとログで無効なメッセージを1件確認します。"
---

# バリデーションに失敗したメッセージを拒否する

tempが101以上の整数である場合のみJSONメッセージを許可するバリデーターを作成します。サブスクライバーで有効なメッセージを1件検証し、バリデーターの失敗メトリクスとログで無効なメッセージを1件確認します。

## はじめに

テスト用のEMQX Enterpriseデプロイメント、**Smart Data Hub**のダッシュボードアクセス、および[MQTTX CLI](https://mqttx.app/cli)を使用します。コマンドは`127.0.0.1:1883`に接続しますので、ブローカーのアドレスやセキュリティ設定はご自身の環境に合わせて調整してください。

バリデーターは元のパブリケーションに対して動作します。既存のトラフィックを妨げないように、サンプルトピック`emqx/validation/temperature`にスコープしてください。通常のMQTT配信はそのままにしてアクションの入力だけをフィルタリングしたい場合は、[ルールでの`schema_check`](schema-registry-example-json.md)を使用してください。

<a id="1-register-the-input-schema"></a>

## 入力スキーマの登録

**Smart Data Hub -> Schema Registry -> Internal -> Create**を開きます。名前を`temperature_schema`、タイプを**JSON Schema**に設定し、スキーマを以下のようにします。

```json
{
  "$schema": "http://json-schema.org/draft-06/schema#",
  "type": "object",
  "properties": {
    "id": {"type": "string"},
    "temp": {"type": "integer", "minimum": 101}
  },
  "required": ["id", "temp"]
}
```

**Create**をクリックします。対応している他のドラフトや制限については[JSON Schemaサポート](schema-registry-example-json.md#supported-json-schema-drafts)を参照してください。

<a id="2-apply-the-validator-to-the-sample-topic"></a>

## サンプルトピックへのバリデーター適用

**Smart Data Hub -> Schema Validation -> Create**を開き、以下を設定します。

| 設定項目 | 値 |
| --- | --- |
| Name | `temperature_validator` |
| Message Source Topic | `emqx/validation/temperature` |
| Validation Strategy | **All Pass** |
| Validation List | **JSON Schema**、次に`temperature_schema` |
| Action After Failure | **Drop Message** |
| Output Logs | 有効 |
| Logs Level | `warning` |

任意でダッシュボード上でバリデーターを識別しやすくするための**Note**を追加できます。

バリデーターを作成し、有効化されていることを確認してください。1つのバリデーターは複数のトピックやトピックフィルターにマッチさせることができます。1つのバリデーター内で**All Pass**はすべてのチェックが通過する必要があり、**Any Pass**はいずれかのチェックが通過した時点で成功となります。チェックはJSON Schema、Avro、Protobuf、またはルールエンジンSQLを使用できます。

<a id="3-verify-accepted-and-rejected-data"></a>

## 受理および拒否されたデータの検証

端末Aでサブスクライバーを起動し、サブスクリプションの確定を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-sub -t emqx/validation/temperature
```

端末Bから有効なデータをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-pub -t emqx/validation/temperature -m '{"id":"validation-001","temp":102}'
```

サブスクライバーは`validation-001`と`temp`が`102`のメッセージを受信します。バリデーターの**Success**カウントが増加していることを確認してください。

無効な値をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-pub -t emqx/validation/temperature -m '{"id":"validation-002","temp":100}'
```

サブスクライバーは`validation-002`を受信しません。**Failed**が増加し、ログに`temperature_validator`、`validation_failed`、およびアクション`drop`が記録されていることを確認してください。IDが`validation-003`の有効なメッセージをもう一度送信し、サブスクライバーの切断を除外してください。

## 処理と失敗時の動作

パブリッシュの認可が最初に実行され、その後にマッチするバリデーターが入力をチェックします。バリデーションに成功したメッセージは変換、ルール処理、サブスクライバーへの配信へと進みます。

| 失敗時のアクション | 効果 |
| --- | --- |
| **Drop Message** | パブリケーションを停止し破棄します。 |
| **Disconnect and Drop Message** | パブリケーションを破棄し、パブリッシャーを切断します。 |
| **Ignore** | この失敗によってパブリケーションを拒否しません。 |

MQTT 5.0では、拒否されたQoS 1のパブリケーションはPUBACKで理由コード131（`Implementation Specific Error`）を返すことができ、QoS 2はPUBRECを使用します。QoS 0にはパブリケーションの確認応答がありません。クライアントの送信成功をバリデーション成功とみなすのではなく、サブスクライバーの配信とバリデーションログを確認してください。

この例では失敗ログレベルを`warning`に設定しています。設定ファイルやAPIリクエストではバリデーション戦略を明示的に指定してください。`log_failure.level`を省略すると設定スキーマは`info`がデフォルトです。`none`に設定すると失敗ログを無効化できます。`$events/schema_validation/failed`ルールイベントは失敗情報を別のトピックや外部システムに送信できます。失敗メッセージを誤って同じバリデーション経路に戻さないよう注意してください。

## 診断と監視

| 状況 | 確認事項 |
| --- | --- |
| 両方のテストメッセージがサブスクライバーに届く | バリデーターが有効であること、トピックが一致していること、失敗時アクションが**Drop Message**であり**Ignore**でないことを確認してください。 |
| 両方のメッセージが失敗する | 選択したスキーマと`temp`がJSONの整数であり、文字列としてクオートされていないことを確認してください。 |
| バリデーターのカウントが変わらない | ブローカー、トピック、有効状態を確認し、その後スキーマの詳細をチェックしてください。 |
| もう一つバリデーターを追加してから失敗が発生 | バリデーターの順序とすべてのマッチするトピックフィルターを見直してください。 |

バリデーター名をクリックすると**Total**、**Success**、**Failed**、現在のレート、5分間のレート、過去の最大値を確認できます。カウンターはリセット可能です。Prometheusは`/prometheus/schema_validation`でこれらのメトリクスを公開します。

## バリデーターの変更または削除

**Settings**で編集し、有効スイッチで一時停止、または**More**で順序変更や削除ができます。クリーンアップする場合はサブスクライバーを停止し、`temperature_validator`を無効化または削除し、他に使用しているものがないことを確認してから`temperature_schema`を削除してください。

ファイルベースの設定は[`schema_validation`設定リファレンス](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)を参照してください。`/schema_validations`管理操作は[REST APIリファレンス](https://docs.emqx.com/en/enterprise/v@EE_MINOR_VERSION@/admin/api-docs.html)を利用してください。
