---
description: "MQTTメッセージをフィルタリングし、選択したフィールドを別のトピックに再パブリッシュするEMQXルールの作成とテスト方法。"
---

# MQTTメッセージのフィルタリングと再パブリッシュ

温度が30度を超える読み取り値を選択し、選択したフィールドを`emqx/integration/alerts`に再パブリッシュするルールを作成します。パブリッシュ前にサブスクライブし、受信したメッセージと入力を比較してください。

## はじめに

- 実行中のEMQX Enterpriseデプロイメントと、ルールを管理できるEMQXダッシュボードアカウントを使用してください。
- [MQTTX CLI](https://mqttx.app/cli)をインストールしてください。コマンドはローカルブローカー`127.0.0.1:1883`を使用しています。異なる場合はデプロイメントのホスト、ポート、TLS、認証情報を使用してください。
- 他のルールがないテスト用デプロイメントで、これらのサンプルトピックを使用してください。この例はグローバルルールを前提としています。[ネームスペースの動作](rules.md#namespace-behavior)によって出力トピックが変わる場合があります。

<a id="1-select-and-filter-fields"></a>

## フィールドの選択とフィルタリング

EMQXダッシュボードで、**Integration** -> **Rules** -> **Create**を開きます。**Rule ID**に`temperature_alert`を設定し、**SQL Editor**に以下のステートメントを入力します。

```sql
SELECT
  payload.id AS id,
  payload.device_id AS device_id,
  payload.temperature AS temperature
FROM "emqx/integration/temperature"
WHERE payload.temperature > 30
```

MQTTのペイロードはJSON形式である必要があります。別の形式の場合は、[先にデコードしてください](schema-registry.md)。

他のステートメントは、エディター下の**SQL Examples**を使うか、[SQL構文](rule-sql-syntax.md)を参照してください。

### 説明からSQLを生成する

[オプション] SQLジェネレーターはEMQX 5.10.0以降で利用可能で、デフォルトで有効です。ダッシュボードの**Settings**から切り替えられます。ルールエディターで**SQL Generator**をクリックし、**Task Description**を入力します。必要に応じて**Related Topics**、**Input Example (JSON)**、**Output Example (JSON)**も含めてください。

代表的な入力例と期待される出力例を含めることで、ジェネレーターがフィールドと結果構造を推測しやすくなります。生成されたSQLはプレビューで編集でき、適用後もSQLエディターで再編集可能です。

今回のタスクは、「`emqx/integration/temperature`のJSONペイロードから`id`、`device_id`、`temperature`を選択し、温度が30を超える場合のみ抽出する」と説明してください。**Generate**をクリックし、結果を確認後、**Apply SQL**または**Back to Form**で戻ります。アクションを追加する前に、マッチする入力とマッチしない入力の両方で生成SQLをテストしてください。

### アクション追加前にSQLをテストする

**Try It Out**をオンにし、テスト対象を**SQL**に設定、データソースに**Message Publish**を選択し、**Topic**に`emqx/integration/temperature`を設定します。以下のペイロードを使用してください。

```json
{"id":"rule-001","device_id":"sensor-01","temperature":32.5,"unit":"C"}
```

テストパネルは、選択したデータソースに応じて**Client ID**、**Username**、**Topic**、**QoS**、**Payload**などのフィールドを自動入力します。SQLを変更した場合は、ルールで使用する自動入力フィールドも更新してください。

**Run Test**をクリックします。**Output Result**には以下が含まれるはずです。

```json
{"id":"rule-001","device_id":"sensor-01","temperature":32.5}
```

クエリは`id`、`device_id`、`temperature`のみを選択しているため、`unit`は含まれません。`temperature`を`25`にして再度テストすると、SQLテストは`SQL Not Match`を報告します。再パブリッシュされたメッセージの配信を確認するには、以下のサブスクライバーテストを使用してください。

<a id="add-republish-action"></a>

<a id="2-add-a-republish-action"></a>

## 再パブリッシュアクションを追加する

::: warning 重要なお知らせ
EMQXは再パブリッシュアクションによるメッセージのパブリッシュ時に認可チェックを行いません。このアクションは、元のクライアントのパブリッシュ権限外のトピックにもパブリッシュ可能です。固定のターゲットトピックを使用するか、固定のプレフィックスを使い、テンプレート変数が生成できるサフィックスを制限してください。元のパブリッシャーはクライアントIDやメッセージペイロードなどの値を制御できるため、これらを直接ターゲットトピックに使用するのは避けてください。
:::

**Add Action**をクリックし、**Type of Action**を**Republish**に設定して以下を入力します。

| フィールド | 値 |
| --- | --- |
| Topic | `emqx/integration/alerts` |
| QoS | `0` |
| Retain | `false` |
| Payload | `${.}` |
| Direct Dispatch | `true` |

`${.}`はSQL結果全体をレンダリングします。`temperature`フィールドのみ参照する場合は`${temperature}`を使用してください。元のMQTTペイロードを変更せずに再パブリッシュするには、SQL出力に`payload`を含め、**Payload**を`${payload}`に設定します。

**Direct Dispatch**を`true`に設定すると、再パブリッシュされたメッセージは出力トピックのパブリッシュにマッチするルールをトリガーしません。Direct Dispatchは再パブリッシュメッセージのスキーマ検証やメッセージ変換もスキップします。メッセージ配信イベントにマッチするルールは引き続き実行されます。**Add**をクリックし、続けて**Save**でルールを保存してください。

再パブリッシュは元のMQTTパブリッシュを変更しません。`emqx/integration/temperature`のサブスクライバーは引き続き元のメッセージを受信します。無効な元のパブリッシュを拒否するには、[スキーマ検証](schema-validation.md)を使用してください。

### 再パブリッシュチェーンとループ保護 <Badge type="tip" text="6.3.4+" />

再パブリッシュチェーンは、あるルールがメッセージを再パブリッシュし、そのアクションが実行中に別のルールが結果のメッセージを再パブリッシュする場合に形成されます。EMQXは同じルールで既に再パブリッシュアクションが進行中のチェーン内のネストされた再パブリッシュアクションをスキップします。最大深度は初期アクションを含めて5つのルール再パブリッシュアクションです。深度を超える再パブリッシュアクションはスキップされます。アクションが終了すると深度制限のカウントから外れます。Sinkのフォールバック再パブリッシュアクションはこの制限にカウントされません。

EMQXはこれらのチェックでスキップされたアクションをルールの`actions.discarded`メトリクスにカウントします。ルールの他のアクションは引き続き実行されます。再パブリッシュされたメッセージが下流トピックに届かない場合は、[ルールのアクションメトリクスを確認してください](manage-rules.md#inspect-execution)。

<a id="mqtt-50-properties"></a>

### MQTT 5.0プロパティ

[オプション] **MQTT 5.0 Message Properties**が有効な場合、再パブリッシュアクションは以下のプロパティを設定できます。

| プロパティ | 用途 |
| --- | --- |
| Payload Format Indicator | 未指定バイトは`false`、UTF-8文字データは`true`。 |
| Message Expiry Interval | 配信の最大有効期間（秒）。 |
| Content Type | ペイロードのメディアタイプ（例：`application/json`）。 |
| Response Topic | 応答アプリケーションが使用すべきトピック。 |
| Correlation Data | 応答と要求を対応付けるための値。 |

### ネームスペースの動作

この例はグローバルルールを使用しています。ネームスペース内のルールでは、トリガーや再パブリッシュの出力トピックにネームスペースが影響する場合があります。例を適用する前に[ネームスペースの動作](rules.md#namespace-behavior)を参照してください。

## その他のアクション設定

この例は再パブリッシュを使用しています。別の出力を希望する場合は、目的に合ったアクションを選択してください。

### コンソール出力アクションを追加する

**Console Output**は選択したルール結果をデバッグ時に確認するためにのみ使用してください。継続的な出力はパフォーマンスに影響を与える可能性があります。[コンソール出力の確認](manage-rules.md#inspect-console-output)で出力形式と場所を確認できます。

### Sinkによる転送アクションを追加する

Sinkアクションを選択し、そのコネクターを選択または作成してください。対象システムのマッピング、配信動作、受信側チェックについては[統合ガイド](data-bridges.md)を参照してください。

<a id="test-the-rule"></a>

<a id="verify-the-result"></a>

<a id="3-verify-the-result"></a>

## 結果を検証する

ターミナルAでサブスクライブし、サブスクリプション確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-sub -t emqx/integration/alerts
```

ターミナルBでマッチするメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-001","device_id":"sensor-01","temperature":32.5,"unit":"C"}'
```

ターミナルAは`emqx/integration/alerts`で、`id`（`rule-001`）、`device_id`（`sensor-01`）、`temperature`（`32.5`）のみを含むJSONペイロードを受信するはずです。`unit`が含まれていないことを確認してください。JSONフィールドの順序は異なる場合があります。

次に、閾値以下のコントロールメッセージを送信します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-002","device_id":"sensor-01","temperature":25}'
```

サブスクライバーは`rule-002`を受信しないはずです。サブスクライバーがまだ接続されていることを確認するため、3つ目のマッチするメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-003","device_id":"sensor-01","temperature":32.5,"unit":"C"}'
```

ターミナルAは`rule-003`を受信するはずです。`rule-002`の不在だけではフィルターの信頼できる検証にはなりません。

### ルール全体を確認する

[オプション] ダッシュボードのルール実行トレースを使い、SQLとアクション結果を確認できます。[ルール実行のトレース](manage-rules.md#trace-a-rule-execution)を参照してください。トレースはサブスクライバー側の検証を補完します。アクション結果だけでは受信を証明できません。

## メッセージが届かない場合

| 状況 | 確認事項 |
| --- | --- |
| マッチする実行がない | トピック、ルールの有効状態、ネームスペース、数値の`temperature`値を確認してください。 |
| SQLエラー | JSON構文と選択フィールド名を確認し、同じペイロードでSQLテストを実行してください。 |
| ルールは成功するがメッセージが届かない | サブスクライバーが先に準備されているか、同じブローカーに接続されているか、出力トピックの認可があるか確認してください。ネームスペースのプレフィックスも確認してください。 |
| 追加または繰り返しメッセージが届く | 同じ入出力トピックに対する他のルールを確認し、サンプルアクションのDirect Dispatchが`true`に設定されているか確認してください。 |

## クリーンアップ

サブスクライバーは**Ctrl+C**で停止します。**Integration** -> **Rules**で例のルールの**Enable**スイッチをオフにして設定を保持するか、**More** -> **Delete**で`temperature_alert`を削除してください。必要なルールはそのまま残してください。サンプルのパブリッシュはいずれもリテインフラグを設定していません。

<a id="find-and-maintain-rules"></a>

## 次のステップ

- [ルールの管理とトラブルシューティング](manage-rules.md)、統計や関連するSink/Sourceを含む。
- [MQTTメッセージをHTTPエンドポイントに送信する](data-bridge-webhook.md)。
- [他の統合を選択する](data-bridges.md)。
