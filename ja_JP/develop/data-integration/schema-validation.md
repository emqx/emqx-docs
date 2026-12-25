---
description: "temp が 101 以上の整数である JSON メッセージのみを許可するバリデーターを作成します。有効なメッセージをサブスクライバーで、無効なメッセージをバリデーターの失敗メトリクスとログで確認します。"
---

# スキーマ検証に失敗したメッセージを拒否する

`temp` が 101 以上の整数である JSON メッセージのみを許可するバリデーターを作成します。有効なメッセージをサブスクライバーで、無効なメッセージをバリデーターの失敗メトリクスとログで確認します。

<a id="before-you-begin"></a>

## 前提条件

テスト用の EMQX Enterprise 環境、Dashboard の **Smart Data Hub** へのアクセス、および [MQTTX CLI](https://mqttx.app/cli) を用意します。コマンドは `127.0.0.1:1883` に接続します。環境に合わせてブローカーのアドレスとセキュリティ設定を調整してください。

バリデーターは元のパブリッシュメッセージに適用されます。既存のトラフィックを妨げないように、サンプルトピック `emqx/validation/temperature` を対象にしてください。通常の MQTT 配信を維持しながらアクションの入力のみをフィルタリングする場合は、[`schema_check` を使用したルール](schema-registry-example-json.md)を使用します。

<a id="1-register-the-input-schema"></a>

<a id="register-the-input-schema"></a>

## 入力スキーマを登録する

**Smart Data Hub -> Schema Registry -> Internal -> Create** を開きます。名前を `temperature_schema`、タイプを **JSON Schema** に設定し、次のスキーマを入力します。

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

**Create** をクリックします。その他の対応ドラフトと制限については、[JSON Schema のサポート](schema-registry-example-json.md#supported-json-schema-drafts)を参照してください。

<a id="2-apply-the-validator-to-the-sample-topic"></a>

<a id="apply-the-validator-to-the-sample-topic"></a>

## バリデーターをサンプルトピックに適用する

**Smart Data Hub -> Schema Validation -> Create** を開き、次のように設定します。

| 設定 | 値 |
| --- | --- |
| Name | `temperature_validator` |
| Message Source Topic | `emqx/validation/temperature` |
| Validation Strategy | **All Pass** |
| Validation List | **JSON Schema**、続いて `temperature_schema` |
| Action After Failure | **Drop Message** |
| Output Logs | 有効 |
| Logs Level | `warning` |

Dashboard でバリデーターを識別するため、任意で **Note** を追加できます。

バリデーターを作成し、有効になっていることを確認します。1 つのバリデーターで複数のトピックやトピックフィルターにマッチできます。バリデーター内で **All Pass** を選択するとすべての検証に合格する必要があり、**Any Pass** を選択するといずれかの検証に合格した時点で処理を終了して成功となります。検証には JSON Schema、Avro、Protobuf、またはルールエンジンの SQL を使用できます。

<a id="3-verify-accepted-and-rejected-data"></a>

<a id="verify-accepted-and-rejected-data"></a>

## 許可されたデータと拒否されたデータを確認する

ターミナル A でサブスクライバーを起動し、サブスクリプションの確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-sub -t emqx/validation/temperature
```

ターミナル B から有効なデータをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-pub -t emqx/validation/temperature -m '{"id":"validation-001","temp":102}'
```

サブスクライバーは `temp` が `102` の `validation-001` を受信するはずです。バリデーターの **Success** のカウントが増加することも確認します。

無効な値をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i validation-pub -t emqx/validation/temperature -m '{"id":"validation-002","temp":100}'
```

サブスクライバーには `validation-002` が届かないことを確認します。**Failed** が増加し、ログに `temperature_validator`、`validation_failed`、アクション `drop` が記録されていることを確認してください。サブスクライバーの切断が原因でないことを確認するために、ID が `validation-003` の別の有効なメッセージを送信し、受信を確認します。

<a id="processing-and-failure-behavior"></a>

## 処理と失敗時の動作

最初にパブリッシュ認可が行われ、その後マッチしたバリデーターが入力を検証します。検証に合格したメッセージはメッセージ変換、ルール処理、サブスクライバーへの配信へと進みます。

| 失敗時のアクション | 動作 |
| --- | --- |
| **Drop Message** | パブリッシュ処理を停止してメッセージを破棄します。 |
| **Disconnect and Drop Message** | メッセージを破棄し、パブリッシャーを切断します。 |
| **Ignore** | この検証失敗を理由にパブリッシュを拒否しません。 |

MQTT 5.0 では拒否された QoS 1 のパブリッシュに対し PUBACK で理由コード 131（`Implementation Specific Error`）が返される場合があります。QoS 2 では PUBREC を使用します。QoS 0 にはパブリッシュの確認応答がありません。クライアントからの送信成功だけで検証成功と判断せず、サブスクライバーへの配信と検証ログを確認してください。

この例では失敗ログのレベルを `warning` に設定します。設定ファイルまたは API リクエストでは検証ストラテジーを明示的に指定します。`log_failure.level` を省略すると、設定スキーマのデフォルト値である `info` が使用されます。失敗ログを無効にするには `none` に設定します。ルールのイベント `$events/schema_validation/failed` を使用して失敗情報を別のトピックや外部システムに送信できます。失敗メッセージが意図せず同じ検証経路に戻ることを避けてください。

<a id="diagnose-and-monitor"></a>

## 診断と監視

| 状況 | 確認事項 |
| --- | --- |
| 両方のテストメッセージがサブスクライバーに届く | バリデーターが有効でトピックがマッチし、失敗時のアクションが **Ignore** ではなく **Drop Message** であることを確認します。 |
| 両方のメッセージが失敗する | 選択したスキーマと、`temp` が引用符付き文字列ではなく JSON の整数であることを確認します。 |
| バリデーターのカウントが変化しない | スキーマの詳細を調べる前に、ブローカー、トピック、有効状態を確認します。 |
| 別のバリデーターを追加した後にのみ失敗する | バリデーターの順序とマッチするすべてのトピックフィルターを確認します。 |

バリデーター名をクリックし、**Total**、**Success**、**Failed**、現在のレート、5 分間のレート、過去の最大値を確認できます。カウンターはリセット可能です。Prometheus では `/prometheus/schema_validation` でこれらのメトリクスが公開されます。

<a id="change-or-remove-the-validator"></a>

## バリデーターを変更または削除する

**Settings** で編集し、有効化スイッチで一時停止できます。**More** で順序変更や削除を行えます。クリーンアップする場合は、サブスクライバーを停止し、`temperature_validator` を無効化または削除します。`temperature_schema` は他で使用されていないことを確認してから削除します。

ファイルベースの設定については [`schema_validation` 設定リファレンス](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)を、`/schema_validations` の管理操作については [REST API リファレンス](https://docs.emqx.com/en/enterprise/v@EE_MINOR_VERSION@/admin/api-docs.html)を参照してください。
