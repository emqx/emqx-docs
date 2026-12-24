---
description: "ルール処理およびサブスクライバーへの配信前に、受信したメッセージのペイロード、トピック、QoS、リテインフラグ、またはユーザープロパティを変更します。この例では、JSONペイロードのフィールドを新しいフィールドにコピーし、変更後のパブリッシュをサブスクライバーで検証します。"
---

# ルーティング前のメッセージ変換

ルール処理およびサブスクライバーへの配信前に、受信したメッセージのペイロード、トピック、QoS、リテインフラグ、またはユーザープロパティを変更します。この例では、JSONペイロードのフィールドを新しいフィールドにコピーし、変更後のパブリッシュをサブスクライバーで検証します。

ルールアクションの出力のみを変換したい場合は、[ルールSQL](rule-get-started.md)を使用してください。

## はじめに

テスト用のEMQX Enterpriseデプロイメント、**Smart Data Hub**を管理できるダッシュボードアカウント、および[MQTTX CLI](https://mqttx.app/cli)を使用します。コマンドは`127.0.0.1:1883`を使用していますので、接続先やセキュリティ設定は環境に合わせて調整してください。

テスト用トピック`emqx/transform/temperature`を使用し、既存のバリデーターや変換がこの例に干渉しないことを確認してください。

<a id="1-configure-a-json-transformation"></a>

## JSON変換の設定

この例では、デバイスの元の`temp`フィールドを保持しつつ、下流のアプリケーション向けに`temperature_c`フィールドを追加します。ペイロード`{"temp":23}`は`{"temp":23,"temperature_c":23}`に変換されます。

**Smart Data Hub -> Message Transform -> Create**を開き、以下を設定します。

| フィールド | 値 | 説明 |
| --- | --- | --- |
| **Name** | `copy_temperature` | ダッシュボードのリストでこの変換を識別する名前です。 |
| **Message Source Topic** | `emqx/transform/temperature` | このトピックでパブリッシュされたメッセージに変換を適用します。 |
| **Source Format** | **JSON** | 受信したJSONペイロードをデコードし、フィールドの読み取りと変更を可能にします。 |
| **Target Format** | **JSON** | 変更後のペイロードをJSONとしてエンコードします。 |
| **Properties** | `payload.temperature_c` | 書き込むフィールドを指定します。 |
| **Target Value** | `payload.temp` | 受信した`temp`フィールドの値を読み取って書き込みます。 |
| **Action After Failure** | **Drop Message** | 変換に失敗した場合、メッセージを破棄します。 |
| **Output Logs** | 有効 | 変換失敗時にログを記録します。 |
| **Logs Level** | `warning` | 変換失敗ログの重要度を設定します。 |

変換は複数のトピックやトピックフィルターにマッチさせることも可能ですが、この例では`emqx/transform/temperature`のみを使用します。

<a id="2-preview-with-sample-data"></a>

## サンプルデータでプレビュー

**Preview**をクリックします。incoming-messageコンテキストで、**Topic**を`emqx/transform/temperature`、**QoS**を`0`、**Retain**を`false`に設定します。以下のペイロードを入力してください。

```json
{"id":"transform-001","temp":23}
```

パブリッシャーメタデータを使う式がある場合は、プレビューコンテキストでユーザー名やクライアントIDも設定してください。

**Execute Transformation**をクリックし、出力ペイロードに以下が含まれていることを確認します。

```json
{"id":"transform-001","temp":23,"temperature_c":23}
```

![Message Transformation Preview showing the input JSON and the result with temperature_c set to 23](./assets/message-transform-preview.jpg)

変換を作成し、有効になっていることを確認します。プレビューは指定したコンテキストをチェックするので、次に実際のパブリッシュで検証します。

<a id="3-verify-delivery"></a>

## 配信の検証

ターミナルAでサブスクライブし、サブスクリプションの確定を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-sub -t emqx/transform/temperature
```

ターミナルBで入力をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m '{"id":"transform-001","temp":23}'
```

ターミナルAが`transform-001`を受信し、`temp`と`temperature_c`の両方が`23`であることを確認してください。JSONのフィールド順序は異なっても問題ありません。

JSONデコーダの失敗パスを試すには、不正なJSONをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m 'not-json-transform-002'
```

**Drop Message**が設定されていれば、サブスクライバーは受信しません。変換の**Failed**カウントと失敗ログが増加していることを確認してください。その後、別の有効なメッセージをパブリッシュし、サブスクライバーが接続されたままであることを確認します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m '{"id":"transform-003","temp":23}'
```

ターミナルAは`transform-003`を受信し、`temp`と`temperature_c`が両方`23`であることを確認してください。

## 複数の変換が動作する仕組み

複数の変換がメッセージにマッチする場合、EMQXは設定された順序でそれらを実行します。

1. パブリッシュの認可を確認し、マッチする[スキーマ検証](schema-validation.md)を適用します。
2. マッチする変換を適用します。
3. 変換後のメッセージをルールに処理し、サブスクライバーにルーティングします。

変換のシーケンスを設定する際に重要な2点があります。

- **トピックマッチングは一度だけ行われます。** EMQXは受信トピックを使って変換を選択します。メッセージが`t`で到着し、変換でトピックが`acme/t`に変更されても、`t`にマッチした残りの変換は引き続き実行されます。変更後のトピックを対象とする変換はこのシーケンスに追加されません。
- **デコード済みデータは変換間で受け渡せます。** ある変換でペイロードをデコードし、そのフィールドを後続の変換が読み取ったり変更したりできます。ペイロードがデコード済みの場合、後続の変換では**Source Format**を**None**に設定してデータを再利用してください。デコード済みデータを次の変換に渡す間は**Target Format**も**None**のままにします。最後の変換で**JSON**などのエンコーダを選択し、サブスクライバーに送信するバイト列を生成します。ペイロードがすでにバイト列の場合は追加のエンコードは不要です。

## 対応ペイロードフォーマット

**Source Format**で受信ペイロードのデコード方法を、**Target Format**で変換後のエンコード方法を選択します。利用可能なフォーマットと要件は以下の通りです。

| ソース/ターゲットフォーマット | 要件 |
| --- | --- |
| None | ペイロードのデコード/エンコードは他のステージに任せます。 |
| JSON | JSONのデコード/エンコードを使用します。 |
| Avro | 登録済みのAvroスキーマが必要です。 |
| Protobuf | 登録済みのProtobufスキーマとメッセージタイプが必要です。 |
| Custom (External HTTP) | 登録済みのカスタムHTTPコーデックと到達可能なサービスが必要です。 |

コーデックの作成は[スキーマレジストリ](schema-registry.md)を参照してください。

## プロパティ操作

各操作はメッセージのプロパティに値を書き込みます。**Properties**で書き込み先を選択し、**Target Value**で書き込む値や式を指定します。

| 書き込み先 | 動作 |
| --- | --- |
| `payload` | ペイロード全体を置き換えます。 |
| `payload.x.y` | 構造化ペイロードのネストされたフィールドを設定します。 |
| `topic` | 後続処理で使用されるMQTTトピックを変更します。 |
| `qos` | メッセージのQoSを設定します。 |
| `retain` | リテインフラグを設定します。 |
| `user_property.key` | MQTTのユーザープロパティを1つ設定します。`user_property`の下に正確に1つのキーを指定してください。 |

ターゲット値は`payload.temp`、`topic`、`qos`、`retain`などのフィールドをコピーしたり、[Variform式](../../guides/configuration/configuration.md#variform-expressions)を評価したりできます。VariformとルールSQLは別の式コンテキストなので、変換フィールドでドキュメント化された構文を使用してください。

## 失敗時の処理

デコード、プロパティ操作、エンコードのいずれかが失敗した場合、**Action After Failure**でEMQXが処理を継続するかメッセージを拒否するかを決定します。

| 失敗時のアクション | 効果 |
| --- | --- |
| **Drop Message** | パブリッシュを停止し破棄します。 |
| **Disconnect and Drop Message** | パブリッシュを破棄し、パブリッシャーを切断します。 |
| **Ignore** | 失敗した変換前のメッセージ状態を維持し、次のマッチする変換に進みます。以前の成功した変換の変更は保持されます。 |

MQTT 5.0では、拒否されたQoS 1のパブリッシュはPUBACKで理由コード131（`Implementation Specific Error`）を返せます。QoS 2はPUBRECを使用します。QoS 0はパブリッシュの確認応答がありません。クライアントの送信結果だけを成功判定に使わないでください。

失敗ログはデフォルトで`warning`レベルで有効です。カスタム失敗処理には`$events/message_transformation/failed`イベントを利用してください。

## 設定ファイルで変換を設定する

この例ではAvroペイロードをJSONに変換し、パブリッシュクライアントのテナントをトピックに追加します。使用前に`myschema`というAvroスキーマを登録し、パブリッシュクライアントに`tenant`クライアント属性を設定してください。

EMQX起動前に`etc/base.hocon`に以下を追加します。トピック`t`でパブリッシュされたメッセージに適用し、`client_attrs.tenant`からテナント値を読み取ります。

```hocon
message_transformation {
  transformations = [
    {
      name = mytransformation
      topics = ["t"]
      failure_action = drop
      payload_decoder = {type = avro, schema = myschema}
      payload_encoder = {type = json}
      operations = [
        {key = "topic", value = "concat([client_attrs.tenant, '/', topic])"}
      ]
    }
  ]
}
```

`tenant = acme`の属性を持つクライアントの場合、EMQXはトピック`t`を`acme/t`に変更します。`acme/t`にサブスクライブしたクライアントはペイロードがJSONエンコードされたメッセージを受信します。

設定ファイルの場所や優先順位は[設定ファイル](../../guides/configuration/configuration.md)を参照してください。`/api/v5/message_transformations`エンドポイントで変換を管理するには、EMQXダッシュボードのリスナーで`/api-spec.html`を開き、メッセージ変換操作を確認してください。認証やアクセス方法は[API仕様エンドポイントへのアクセス](../../guides/api.md#access-api-specification-endpoints)を参照してください。

## 診断と監視

出力が変わらない場合は、有効状態、トピックマッチ、選択された入出力フォーマット、操作の書き込み先を確認してください。失敗時は記録された式やコーデックエラーを調査します。複数の変換がマッチする場合は順序や期待されるペイロードタイプを確認してください。

変換名をクリックすると、**Total**、**Success**、**Failed**、現在のレート、5分間レート、過去最大値が表示されます。カウンターはリセット可能で、`/prometheus/message_transformation`で公開されています。

## 管理とクリーンアップ

**Settings**で変換を編集できます。有効スイッチで一時停止し、**More**から位置変更や削除が可能です。

テスト後はMQTTサブスクライバーを停止してください。**Smart Data Hub → Message Transform**を開き、例の変換`copy_temperature`を探します。有効スイッチをオフにして設定を保持するか、**More → Delete**で削除してください。必要な変換はそのまま残してください。
