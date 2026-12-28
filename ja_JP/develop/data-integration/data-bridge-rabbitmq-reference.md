---
description: "接続のフェイルオーバー、AMQP メッセージプロパティ、Source のフィールド、確認応答の範囲を確認します。"
---

# RabbitMQ データ統合リファレンス

接続のフェイルオーバー、AMQP メッセージプロパティ、Source のフィールド、確認応答の範囲を確認します。

<a id="scope"></a>

## 対象範囲

RabbitMQ データ統合は EMQX Enterprise 6.3 で送信用の Sink と受信用の Source の両方に対応しています。Source は 6.3.1 のランタイム API スキーマに明示的に含まれています。[送信](data-bridge-rabbitmq.md)または[受信](data-bridge-rabbitmq-receive.md)の手順を参照してください。

<a id="connections-and-failover"></a>

## 接続とフェイルオーバー

EMQX 6.3.3 以降、コネクターは `heartbeat` を秒単位で AMQP クライアントに渡します。以前、アイドル状態の接続がタイムアウトしていたり、再接続を繰り返していたりした場合は、アップグレード後に設定値を確認してください。

**Servers** にはカンマ区切りの `host[:port]` エントリーを指定できます。デフォルトポートは `5672` です。暗号化された接続を使用する場合は TLS を設定し、適切なリスナーを指定します。仮想ホストと認証情報を適切に選択してください。

EMQX 6.0.4 以降、複数の RabbitMQ ノードを設定できます。接続試行が失敗した場合は別の設定済みノードへの接続を試みます。また、接続プールのワーカーはリスト内の異なる位置から接続を開始します。これは接続確立時のフェイルオーバーです。確立済みの AMQP 接続はノード間で移行されません。従来の単一ノード用の `server` と `port` 設定も引き続き使用できます。

<a id="sink-parameters"></a>

## Sink のパラメーター

| パラメーター | 説明 | 6.3.1 のデフォルト値 |
| --- | --- | --- |
| `delivery_mode` | RabbitMQ にパブリッシュするメッセージの配信モードです。配信モード non_persistent (1) は RabbitMQ の再起動後に保持する必要のないメッセージに適しています。配信モード persistent (2) は RabbitMQ の再起動後も保持する必要のあるメッセージ用です。 | `non_persistent` |
| `exchange` | メッセージの送信先となる RabbitMQ エクスチェンジの名前です。テンプレート（例：`e-${payload.e}`）に対応しています。RabbitMQ のデフォルトエクスチェンジを使用する場合は空欄にし、`routing_key` に対象キューを設定します。 | `` |
| `headers_template` | メッセージヘッダーのテンプレート。 | `[]` |
| `payload_template` | RabbitMQ に送信する前にメッセージのペイロードを整形するテンプレートです。${field1.sub_field} などのプレースホルダーは対応するフィールド値に置き換えられます。空欄の場合、入力メッセージ全体が JSON テキストとして整形され、ペイロードに使用されます。この動作はペイロードテンプレートに ${.} を指定した場合と同じです。 | `` |
| `properties_template` | メッセージプロパティのテンプレート。参照先：<https://www.rabbitmq.com/docs/publishers#message-properties> | `[]` |
| `publish_confirmation_timeout` | 接続が確立されるまでの待機タイムアウト。 | `30s` |
| `routing_key` | RabbitMQ エクスチェンジでメッセージを適切なキューにルーティングするためのルーティングキーです。テンプレート（例：`k-${payload.r}`）に対応しています。 | `—` |
| `wait_for_publish_confirmations` | パブリッシャー確認を使用して RabbitMQ によるメッセージのパブリッシュ確認を待機するかどうかを指定するブール値。 | `true` |

動的なエクスチェンジとルーティングキーのテンプレートではルールの結果を使用します。バッチ内では展開後のエクスチェンジとルーティングキーがすべてのメッセージで一致する必要があります。対象のエクスチェンジとバインディングが存在することを確認してください。空のペイロードテンプレートではルール結果全体がシリアライズされます。`${payload}` を指定すると選択されたペイロードのみが送信されます。

<a id="headers-and-properties"></a>

## ヘッダーとプロパティ

EMQX 6.0 以降、RabbitMQ Sink アクションの作成時にカスタムの RabbitMQ ヘッダー（Headers）とプロパティ（Properties）を定義できます。メッセージにメタデータを直接付与できるため、RabbitMQ 内でのメッセージ互換性とルーティングの柔軟性が向上します。

これらのフィールドではルール SQL の結果に含まれる変数（例：`${payload.device_id}`）を使用したテンプレートを設定できます。ヘッダーとプロパティのテンプレートは任意です。これらのフィールドが空欄の場合、メッセージに追加のメタデータは付与されません。

<a id="how-to-set-headers-template"></a>

### ヘッダーテンプレートを設定する

RabbitMQ のヘッダーとして 1 つ以上のキーと値のペアを追加できます。これらのヘッダーはユーザー定義であり、RabbitMQ コンシューマーが解釈できるカスタムメタデータを格納できます。

- **Key**: ヘッダー名。文字列である必要があります。
- **Value**: キーに対応する値。固定文字列またはテンプレート変数による動的な値を使用できます。

例えば、MQTT ペイロードのデバイス ID を含めるには以下のように設定します。

| キー | 値 |
| ----------- | ---------------------- |
| `device_id` | `${payload.device_id}` |

<a id="how-to-set-properties-template"></a>

### プロパティテンプレートを設定する

RabbitMQ は標準のメッセージプロパティをサポートしています。EMQX ではこれらのプロパティを定義し、コンテンツタイプや相関 ID などのメッセージ単位のメタデータを付与できます。

- **Key**: 以下に示す定義済みの有効なプロパティキーから選択します（無効なキーは無視されます）。
- **Value**: 固定値を設定するか、テンプレート変数を使用します。

有効なプロパティキーは以下のとおりです。

- `content_type`
- `content_encoding`
- `priority`
- `correlation_id`
- `reply_to`
- `expiration`
- `message_id`
- `timestamp`
- `type`
- `user_id`
- `app_id`
- `cluster_id`

例：コンテンツタイプとアプリケーション ID を指定する場合は以下のように設定します。

| キー | 値 |
| -------------- | ------------------ |
| `content_type` | `application/json` |
| `app_id`       | `my_iot_app`       |

<a id="example-use-case"></a>

### 使用例

MQTT メッセージのペイロードが以下のようになっているとします。

```json
{
  "device_id": "sensor-123",
  "status": "ok"
}
```

次の項目を設定するとします。

- MQTT ペイロードに基づくヘッダー `device_id`
- 固定値を持つプロパティ `app_id`

その場合、以下のように設定します。

**Headers Template**:

| キー | 値 |
| ----------- | ---------------------- |
| `device_id` | `${payload.device_id}` |

**Properties Template**:

| キー | 値 |
| -------- | -------- |
| `app_id` | `my_app` |

この設定により、RabbitMQ に転送される各メッセージに以下が含まれます。

- コンシューマーの処理ロジックで使用するカスタムメタデータ（`Headers`）
- メッセージ処理やデバッグで使用する標準化されたメタデータ（`Properties`）

<a id="source-parameters-and-fields"></a>

## Source のパラメーターとフィールド

| パラメーター | 説明 | 6.3.1 のデフォルト値 |
| --- | --- | --- |
| `no_ack` | RabbitMQ ブローカーからメッセージを受信する際に no_ack モードを使用するかどうか。 | `true` |
| `queue` | RabbitMQ ブローカーのキュー名。 | `—` |
| `wait_for_publish_confirmations` | パブリッシャー確認を使用して RabbitMQ によるメッセージのパブリッシュ確認を待機するかどうかを指定するブール値。 | `true` |

| Source フィールド | 説明 |
| --- | --- |
| `payload` | AMQP メッセージ本文 |
| `event` | `$sources/rabbitmq:<source-name>` などの Source イベントトピック |
| `metadata` | ルールのメタデータ |
| `timestamp` | パブリッシャーがプロパティを設定した場合は AMQP メッセージのタイムスタンプ。それ以外はミリ秒単位の EMQX イベント時刻。両方が同じ単位であると想定しないでください。 |
| `node` | ルールイベントを処理する EMQX ノード |
| `queue`、`exchange`、`routing_key` | RabbitMQ の配信経路 |

Dashboard 6.3.1 では RabbitMQ Source に対して `FROM "$sources/rabbitmq:<source-name>"` が生成されます。以前の例では `$bridges/rabbitmq:<source-name>` が使用されている場合があります。新しいルールを作成する場合は Dashboard で生成されたトピックを使用してください。

一貫した EMQX 処理時刻を取得するには、ルールで `now_timestamp('millisecond') AS received_at` を選択します。RabbitMQ の [AMQP タイムスタンプは秒単位](https://www.rabbitmq.com/docs/4.1/conversions)であり、データ統合では指定された値をそのまま転送します。`content_type`、`correlation_id`、`message_id`、`headers` などのほかの AMQP プロパティも受信メッセージに含まれている場合に使用できます。

<a id="delivery-boundaries"></a>

## 配信における確認応答の範囲

パブリッシャー確認は RabbitMQ でのパブリッシュを確認するものです。後続の業務処理に対する確認応答は行われず、パブリッシュが確認されても対象のキューにルーティングできない場合があります。メッセージの永続化が必要な場合は、有効なバインディング、耐久性のあるキューとエクスチェンジ、永続化メッセージモードを組み合わせて使用してください。

Source で `no_ack = true` の場合、RabbitMQ はコンシューマーの確認応答を待機する必要がありません。`wait_for_publish_confirmations` は Source のスキーマにも公開されていますが、コンシューマーの確認応答や最終的な MQTT サブスクライバーの確認応答の代わりにはなりません。これらの確認ポイントは個別に扱ってください。[配信動作](delivery.md)を参照してください。
