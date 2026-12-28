---
description: "MQTT メッセージをフィルタリングして選択したフィールドを別のトピックに再パブリッシュする EMQX ルールを作成し、テストします。"
---

# MQTT メッセージをフィルタリングして再パブリッシュする

30 を超える温度の測定値を選択し、選択したフィールドを `emqx/integration/alerts` に再パブリッシュするルールを作成します。パブリッシュの前にサブスクライブし、受信したメッセージを入力と比較します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中の EMQX Enterprise 環境と、ルールを管理できる EMQX ダッシュボードアカウントを使用してください。
- [MQTTX CLI](https://mqttx.app/cli) をインストールします。コマンドでは `127.0.0.1:1883` のローカルブローカーを使用します。異なる場合は使用する環境のホスト、ポート、TLS、認証情報を指定してください。
- サンプルトピックに対する他のルールが存在しないテスト環境を使用してください。この例はグローバルルールを想定しています。[ネームスペースの動作](rules.md#namespace-behavior)によって出力トピックが変わる場合があります。

<a id="1-select-and-filter-fields"></a>

<a id="select-and-filter-fields"></a>

## フィールドを選択してフィルタリングする

EMQX ダッシュボードで **Integration** -> **Rules** -> **Create** を開きます。**Rule ID** に `temperature_alert` を設定し、**SQL Editor** に以下の文を入力します。

```sql
SELECT
  payload.id AS id,
  payload.device_id AS device_id,
  payload.temperature AS temperature
FROM "emqx/integration/temperature"
WHERE payload.temperature > 30
```

MQTT ペイロードは JSON である必要があります。他の形式の場合は、[先にデコード](schema-registry.md)してください。

その他の SQL 文については、エディターの下の **SQL Examples** を使用するか、[SQL 構文](rule-sql-syntax.md)を参照してください。

<a id="generate-sql-from-a-description"></a>

### 説明から SQL を生成する

[オプション] SQL Generator は EMQX 5.10.0 以降で利用でき、デフォルトで有効です。ダッシュボードの **Settings** から切り替えます。ルールエディターで **SQL Generator** をクリックし、**Task Description** を入力します。必要に応じて **Related Topics**、**Input Example (JSON)**、**Output Example (JSON)** を指定できます。

代表的な入力例と想定する出力例を含めると、ジェネレーターがフィールドと結果の構造を特定しやすくなります。生成された SQL は適用前のプレビューで編集でき、適用後も SQL Editor で編集できます。

このタスクでは、「`emqx/integration/temperature` の JSON ペイロードから、温度が 30 を超える場合にのみ `id`、`device_id`、`temperature` を選択する」と説明します。**Generate** をクリックし、結果を確認して **Apply SQL** を選択するか、**Back to Form** で戻ります。アクションを追加する前に、条件に一致する入力と一致しない入力の両方を使用して、生成された SQL をテストします。

<a id="test-the-sql-before-adding-an-action"></a>

### アクションを追加する前に SQL をテストする

**Try It Out** を有効にして、テスト対象として **SQL** を選択し、データソースとして **Message Publish** を選択して、**Topic** に `emqx/integration/temperature` を設定します。以下のペイロードを使用します。

```json
{"id":"rule-001","device_id":"sensor-01","temperature":32.5,"unit":"C"}
```

テストパネルには、選択したデータソースのフィールドがあらかじめ入力されます。たとえば **Message Publish** では **Client ID**、**Username**、**Topic**、**QoS**、**Payload** などです。SQL を変更した場合は、ルールで使用する入力済みのフィールドも更新してください。

**Run Test** をクリックします。**Output Result** には以下の内容が含まれます。

```json
{"id":"rule-001","device_id":"sensor-01","temperature":32.5}
```

クエリは `id`、`device_id`、`temperature` のみを選択するため、SQL の結果に `unit` は含まれません。`temperature` を `25` に設定してテストを繰り返します。SQL テストは `SQL Not Match` と報告するはずです。以下のサブスクライバーのテストで再パブリッシュされたメッセージの配信を検証してください。

<a id="add-republish-action"></a>

<a id="2-add-a-republish-action"></a>

<a id="add-a-republish-action"></a>

## 再パブリッシュアクションを追加する

::: warning 重要な注意事項
EMQX は Republish アクションでパブリッシュされるメッセージに対して認可チェックを実施しません。このアクションは、元のクライアントにパブリッシュ権限がないトピックにもパブリッシュできます。固定の出力先トピックを使用するか、固定のプレフィックスを使用してテンプレート変数が生成するサフィックスを制限してください。元のパブリッシャーはクライアント ID やメッセージペイロードなどの値を制御できます。これらの値を出力先トピックとして直接使用することは避けてください。
:::

**Add Action** をクリックし、**Type of Action** に **Republish** を設定して、以下の値を入力します。

| フィールド | 値 |
| --- | --- |
| Topic | `emqx/integration/alerts` |
| QoS | `0` |
| Retain | `false` |
| Payload | `${.}` |
| Direct Dispatch | `true` |

`${.}` は SQL 結果全体を展開します。`temperature` フィールドだけを参照するには `${temperature}` を使用してください。元の MQTT ペイロードを変更せずに再パブリッシュするには、SQL 出力に `payload` を含め、**Payload** を `${payload}` に設定します。

**Direct Dispatch** を `true` に設定すると、出力トピックへのパブリッシュにマッチするルールをトリガーせずに、再パブリッシュされたメッセージを配信できます。再パブリッシュされたメッセージのスキーマ検証とメッセージ変換もスキップされます。メッセージ配信イベントにマッチするルールは引き続き実行される場合があります。**Add** をクリックし、続いて **Save** をクリックしてルールを保存します。

再パブリッシュによって元の MQTT パブリッシュが変更されることはありません。`emqx/integration/temperature` のサブスクライバーは引き続き元のメッセージを受信します。無効な元のパブリッシュを拒否するには、[スキーマ検証](schema-validation.md)を使用します。

<a id="republish-chains-and-loop-protection"></a>

### 再パブリッシュチェーンとループ防止 <Badge type="tip" text="6.3.4+" />

ルールがメッセージを再パブリッシュし、そのアクションの実行中に別のルールが生成されたメッセージを再パブリッシュすると、再パブリッシュチェーンが形成されます。同じチェーン内で同じルールの Republish アクションが実行中の場合、EMQX はそのルールのネストされた Republish アクションをスキップします。最大ネスト深度は、最初のアクションを含めて 5 です。EMQX はこの深度を超える Republish アクションをスキップします。アクションの実行が完了すると、深度にはカウントされなくなります。Sink のフォールバック Republish アクションはこの上限にカウントされません。

EMQX はこれらのチェックによってスキップされたアクションを、ルールの `actions.discarded` メトリクスでカウントします。ルールの他のアクションは引き続き実行されます。再パブリッシュしたメッセージが下流のトピックに届かない場合は、[ルールのアクションメトリクスを確認](manage-rules.md#inspect-execution)してください。

<a id="mqtt-50-properties"></a>

<a id="mqtt-5-0-properties"></a>

### MQTT 5.0 プロパティ

[オプション] **MQTT 5.0 Message Properties** を有効にすると、Republish アクションで以下のプロパティを設定できます。

| プロパティ | 用途 |
| --- | --- |
| Payload Format Indicator | 形式未指定のバイトデータの場合は `false`、UTF-8 文字データの場合は `true`。 |
| Message Expiry Interval | 配信の最大有効期間（秒）。 |
| Content Type | `application/json` などのペイロードのメディアタイプ。 |
| Response Topic | 応答するアプリケーションが使用するトピック。 |
| Correlation Data | アプリケーションが応答とリクエストを関連付けるために使用できる値。 |

<a id="namespace-behavior"></a>

### ネームスペースの動作

この例ではグローバルルールを使用します。ネームスペース内のルールでは、ネームスペースがトリガーと Republish の出力トピックの両方に影響する場合があります。この例を変更する前に[ネームスペースの動作](rules.md#namespace-behavior)を参照してください。

<a id="other-action-settings"></a>

## その他のアクション設定

この例では Republish を使用します。他の出力には、目的に合ったアクションを選択してください。

<a id="add-console-output-action"></a>

### コンソール出力アクションを追加する

**Console Output** は選択したルール結果を確認するため、デバッグ時にのみ使用します。継続的な出力はパフォーマンスに影響する場合があります。出力形式と出力場所については、[コンソール出力を確認する](manage-rules.md#inspect-console-output)を参照してください。

<a id="add-forwarding-with-sinks-action"></a>

### Sink による転送アクションを追加する

Sink アクションを選択し、そのコネクターを選択または作成します。対象システムのマッピング、配信動作、受信側での確認については、[統合ガイド](data-bridges.md)に従ってください。

<a id="test-the-rule"></a>

<a id="verify-the-result"></a>

<a id="3-verify-the-result"></a>

## 結果を検証する

ターミナル A でサブスクライブし、サブスクリプションの確認応答を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-sub -t emqx/integration/alerts
```

ターミナル B で条件に一致するメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-001","device_id":"sensor-01","temperature":32.5,"unit":"C"}'
```

ターミナル A でトピック `emqx/integration/alerts` に、`id`（`rule-001`）、`device_id`（`sensor-01`）、`temperature`（`32.5`）のみを含む JSON ペイロードが受信されるはずです。`unit` がないことを確認します。JSON のフィールド順序は異なる場合があります。

次に、比較用にしきい値未満のメッセージを送信します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-002","device_id":"sensor-01","temperature":25}'
```

サブスクライバーは `rule-002` を受信しないはずです。サブスクライバーがまだ接続されていることを確認するため、条件に一致する 3 件目のメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i rule-example-pub -t emqx/integration/temperature -m '{"id":"rule-003","device_id":"sensor-01","temperature":32.5,"unit":"C"}'
```

ターミナル A で `rule-003` を受信するはずです。`rule-002` が届かなかったことだけでは、フィルタリングの信頼できる確認にはなりません。

<a id="inspect-the-whole-rule"></a>

### ルール全体を確認する

[オプション] ダッシュボードのルール実行トレースを使用して SQL とアクション結果を確認します。[ルールの実行をトレースする](manage-rules.md#trace-a-rule-execution)の手順に従ってください。トレースは上記のサブスクライバー側での検証を補完します。アクションの結果だけでは受信を確認できません。

<a id="if-the-message-does-not-arrive"></a>

## メッセージが届かない場合

| 確認結果 | 確認事項 |
| --- | --- |
| マッチする実行がない | トピック、有効状態、ネームスペース、数値型の `temperature` 値を確認します。 |
| SQL が失敗する | JSON 構文と選択したフィールド名を確認し、SQL テストで同じペイロードを実行します。 |
| ルールは成功しているがメッセージが受信されない | サブスクライバーが事前に準備され、同じブローカーに接続し、出力トピックへの権限があることを確認します。ネームスペースのプレフィックスも確認してください。 |
| 追加または重複するメッセージ | 同じ入力・出力トピックの他のルールを調べ、サンプルのアクションの Direct Dispatch が `true` であることを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

**Ctrl+C** でサブスクライバーを停止します。**Integration** -> **Rules** でサンプルルールの設定を保持する場合は **Enable** スイッチをオフにします。`temperature_alert` を削除する場合は **More** -> **Delete** を使用します。まだ必要なルールは保持してください。サンプルのパブリッシュはいずれも retain フラグを設定していません。

<a id="find-and-maintain-rules"></a>

<a id="next-steps"></a>

## 次のステップ

- [ルールの管理とトラブルシューティング](manage-rules.md)。統計と関連する Sink・Source の確認も含まれます。
- [MQTT メッセージを HTTP エンドポイントに送信する](data-bridge-webhook.md)。
- [別の統合先を選択する](data-bridges.md)。
