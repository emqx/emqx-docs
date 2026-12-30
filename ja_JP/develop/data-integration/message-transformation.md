---
description: "ルール処理とサブスクライバーへの配信前に、受信メッセージのペイロード、トピック、QoS、retain フラグ、ユーザープロパティを変更します。この例では JSON ペイロードのフィールドを新しいフィールドにコピーし、変更後のメッセージをサブスクライバーで確認します。"
---

# ルーティング前にメッセージを変換する

ルール処理とサブスクライバーへの配信前に、受信メッセージのペイロード、トピック、QoS、retain フラグ、ユーザープロパティを変更します。この例では JSON ペイロードのフィールドを新しいフィールドにコピーし、変更後のメッセージをサブスクライバーで確認します。

ルールアクションの出力のみを変換する場合は[ルール SQL](rule-get-started.md)を使用します。

<a id="before-you-begin"></a>

## 前提条件

テスト用の EMQX Enterprise デプロイメント、**Smart Data Hub** の管理権限を持つダッシュボードアカウント、[MQTTX CLI](https://mqttx.app/cli) を用意します。コマンドでは `127.0.0.1:1883` を使用します。デプロイメントに合わせて接続設定とセキュリティ設定を調整してください。

テストトピック `emqx/transform/temperature` を使用し、既存のスキーマ検証やメッセージ変換がこの例に影響しないことを確認します。

<a id="1-configure-a-json-transformation"></a>

<a id="configure-a-json-transformation"></a>

## JSON の変換を設定する

この例では、デバイスの元の `temp` フィールドを保持しながら、下流のアプリケーション用に `temperature_c` フィールドを追加します。`{"temp":23}` を含むペイロードは `{"temp":23,"temperature_c":23}` になります。

**Smart Data Hub -> Message Transform -> Create** を開き、以下を設定します。

| フィールド | 値 | 説明 |
| --- | --- | --- |
| **Name** | `copy_temperature` | ダッシュボードのリストでこの変換を識別します。 |
| **Message Source Topic** | `emqx/transform/temperature` | このトピックにパブリッシュされたメッセージに変換を適用します。 |
| **Source Format** | **JSON** | 受信した JSON ペイロードをデコードし、フィールドを読み取ったり変更したりできるようにします。 |
| **Target Format** | **JSON** | 変更したペイロードを JSON にエンコードします。 |
| **Properties** | `payload.temperature_c` | 書き込み先のフィールドを指定します。 |
| **Target Value** | `payload.temp` | 受信した `temp` フィールドから書き込む値を読み取ります。 |
| **Action After Failure** | **Drop Message** | 変換に失敗した場合にメッセージを破棄します。 |
| **Output Logs** | 有効 | 変換に失敗した場合にログを記録します。 |
| **Logs Level** | `warning` | 変換失敗時のログレベルを設定します。 |

1 つの変換は複数のトピックまたはトピックフィルターとマッチできます。この例では `emqx/transform/temperature` のみを使用します。

<a id="2-preview-with-sample-data"></a>

<a id="preview-with-sample-data"></a>

## サンプルデータでプレビューする

**Preview** をクリックします。受信メッセージのコンテキストで **Topic** を `emqx/transform/temperature`、**QoS** を `0`、**Retain** を `false` に設定します。以下のペイロードを入力します。

```json
{"id":"transform-001","temp":23}
```

式でパブリッシャーのメタデータを使用する場合は、プレビューコンテキストにユーザー名またはクライアント ID も設定します。

**Execute Transformation** をクリックし、出力ペイロードに以下が含まれていることを確認します。

```json
{"id":"transform-001","temp":23,"temperature_c":23}
```

![入力 JSON と temperature_c が 23 に設定された結果を示すメッセージ変換のプレビュー](./assets/message-transform-preview.jpg)

変換を作成し、有効になっていることを確認します。プレビューでは入力したコンテキストを確認できるため、次に実際のパブリッシュで検証します。

<a id="3-verify-delivery"></a>

<a id="verify-delivery"></a>

## 配信を確認する

ターミナル A でサブスクライブし、サブスクリプションの確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-sub -t emqx/transform/temperature
```

ターミナル B で入力をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m '{"id":"transform-001","temp":23}'
```

ターミナル A で `transform-001` を受信し、`temp` と `temperature_c` がともに `23` であることを確認します。JSON フィールドの順序は異なる場合があります。

JSON デコーダーの失敗時の動作を確認するには、無効な JSON をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m 'not-json-transform-002'
```

**Drop Message** の場合、サブスクライバーは受信しません。変換の **Failed** カウントが増加し、失敗ログが記録されることを確認します。その後、別の有効なメッセージをパブリッシュし、サブスクライバーが接続されたままであることを確認します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i transform-pub -t emqx/transform/temperature -m '{"id":"transform-003","temp":23}'
```

ターミナル A では `transform-003` を受信し、`temp` と `temperature_c` はともに `23` になるはずです。

<a id="how-multiple-transformations-work"></a>

## 複数の変換の動作

複数の変換がメッセージにマッチする場合、EMQX は設定された順序で実行します。

1. パブリッシュの認可を確認し、マッチする[スキーマ検証](schema-validation.md)を適用します。
2. マッチする変換を適用します。
3. 変換後のメッセージをルールで処理し、サブスクライバーにルーティングします。

複数の変換を順に設定するときは、次の 2 点に注意してください。

- **トピックのマッチングは 1 回のみ行われます。** EMQX は受信時のトピックを使用して変換を選択します。`t` でメッセージを受信し、変換によってトピックが `acme/t` に変更された場合でも、`t` に対して選択された残りの変換は実行されます。後続の変換は新しいトピックを含む更新済みのメッセージを処理します。`acme/t` のみにマッチする変換はこのシーケンスに追加されません。
- **デコード済みのデータを変換間で受け渡すことができます。** 変換でペイロードをフィールドにデコードし、後続の変換でそのフィールドを読み取ったり変更したりできます。ペイロードをデコードした後、そのデータを再利用するには後続の変換の **Source Format** を **None** に設定します。デコード済みデータを次の変換に渡す間、**Target Format** は **None** のままにします。最後の変換では **JSON** などのエンコーダーを選択し、サブスクライバーに送信するバイト列を生成します。ペイロードがすでにバイト列であれば追加のエンコードは不要です。

<a id="supported-payload-formats"></a>

## サポートされるペイロード形式

**Source Format** で受信ペイロードのデコード形式を、**Target Format** で結果のエンコード形式を選択します。利用可能な形式には以下の要件があります。

| ソース/ターゲット形式 | 要件 |
| --- | --- |
| None | ペイロードのデコードやエンコードを他の処理段階に委ねます。 |
| JSON | JSON のデコードやエンコードを使用します。 |
| Avro | 登録済みの Avro スキーマが必要です。 |
| Protobuf | 登録済みの Protobuf スキーマとメッセージ型が必要です。 |
| Custom (External HTTP) | 登録済みのカスタム HTTP コーデックとアクセス可能なサービスが必要です。 |

コーデックの作成については[スキーマレジストリ](schema-registry.md)を参照してください。

<a id="property-operations"></a>

## プロパティの操作

各操作でメッセージのプロパティに値を書き込みます。**Properties** で書き込み先を選択し、**Target Value** で書き込む値や式を指定します。

| 書き込み先 | 動作 |
| --- | --- |
| `payload` | ペイロード全体を置き換えます。 |
| `payload.x.y` | 構造化されたペイロードのネストされたフィールドを設定します。 |
| `topic` | 後続の処理で使用される MQTT トピックを変更します。 |
| `qos` | メッセージの QoS を設定します。 |
| `retain` | retain フラグを設定します。 |
| `user_property.key` | 1 つの MQTT ユーザープロパティを設定します。`user_property` の下にキーを 1 つだけ指定してください。 |

ターゲット値では `payload.temp`、`topic`、`qos`、`retain` などのフィールドをコピーしたり、[Variform 式](../../guides/configuration/configuration.md#variform-expressions)を評価したりできます。Variform とルール SQL は別々の式のコンテキストです。変換フィールドに対応する構文を使用してください。

<a id="failure-handling"></a>

## 失敗時の処理

デコード、プロパティ操作、エンコードのいずれかに失敗した場合、**Action After Failure** によって EMQX が処理を続行するかメッセージを拒否するかが決まります。

| Action After Failure | 動作 |
| --- | --- |
| **Drop Message** | パブリッシュ処理を停止し、メッセージを破棄します。 |
| **Disconnect and Drop Message** | メッセージを破棄し、パブリッシャーを切断します。 |
| **Ignore** | 失敗した変換の実行前の状態を保持して、次にマッチする変換に進みます。それ以前に成功した変換による変更は保持されます。 |

MQTT 5.0 の場合、QoS 1 のパブリッシュが拒否されると、PUBACK で理由コード 131 (`Implementation Specific Error`) が返る場合があります。QoS 2 では PUBREC が使用されます。QoS 0 にはパブリッシュの確認応答がありません。クライアントの送信結果だけで成功を判断しないでください。

失敗ログはデフォルトで `warning` レベルで有効になっています。独自の失敗処理には `$events/message_transformation/failed` イベントを使用してください。

<a id="configure-a-transformation-in-a-configuration-file"></a>

## 設定ファイルで変換を設定する

この例では Avro ペイロードを JSON に変換し、パブリッシュ元クライアントのテナントをトピックに追加します。使用する前に `myschema` という名前の Avro スキーマを登録し、パブリッシュ元クライアントの `tenant` クライアント属性を設定してください。

EMQX を起動する前に `etc/base.hocon` に以下の設定を追加します。これはトピック `t` にパブリッシュされたメッセージに適用され、`client_attrs.tenant` からテナント値を読み取ります。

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

属性 `tenant = acme` を持つクライアントの場合、EMQX はトピックを `t` から `acme/t` に変更します。`acme/t` のサブスクライバーはペイロードが JSON にエンコードされたメッセージを受信します。

設定ファイルの場所と優先順位については[設定ファイル](../../guides/configuration/configuration.md)を参照してください。`/api/v5/message_transformations` エンドポイントを使用して変換を管理するには、EMQX ダッシュボードリスナーの `/api-spec.html` を開いてメッセージ変換の操作を確認します。認証とアクセス方法については [API 仕様エンドポイントへのアクセス](../../guides/api.md#access-api-specification-endpoints)を参照してください。

<a id="diagnose-and-monitor"></a>

## トラブルシューティングと監視

出力が変更されていない場合は、有効化の状態、トピックのマッチング、選択した入力と出力の形式、操作の書き込み先を確認します。失敗した場合は、記録された式またはコーデックのエラーを確認します。複数の変換がマッチする場合は、順序と各変換が期待するペイロードの型を確認します。

変換名をクリックすると **Total**、**Success**、**Failed**、現在のレート、5 分間のレート、過去最大値を確認できます。カウンターはリセット可能で、`/prometheus/message_transformation` で公開されています。

<a id="manage-and-clean-up"></a>

## 管理とクリーンアップ

変換の編集には **Settings** を使用します。有効化スイッチで変換を一時停止し、**More** で実行順序の変更や削除を行います。

テスト後に MQTT サブスクライバーを停止します。**Smart Data Hub → Message Transform** を開き、例で作成した `copy_temperature` という名前の変換を探します。後で使用するために設定を保持する場合は有効化スイッチをオフにし、削除する場合は **More → Delete** を選択します。まだ必要な変換は保持してください。
