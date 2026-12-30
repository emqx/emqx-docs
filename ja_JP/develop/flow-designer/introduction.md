---
description: "EMQX Flow Designer で MQTT の温度アラートを作成してテストします。"
---

# データフローを視覚的に作成する

センサーから報告された温度が **40°C 以上**の場合にアラートを再パブリッシュするフローを構築します。実際のトラフィックでフローを使用する前に、条件にマッチするメッセージとマッチしないメッセージの両方をテストします。

Flow Designer と Rules ページは同じルールを 2 つのビューで表示します。フローを保存したら、**Integration** → **Rules** で対応するルールを開き、生成された SQL とアクションを確認できます。[SQL エディターでルールを作成](../data-integration/rule-get-started.md)した後は、**Integration** → **Flow Designer** を開いてグラフを確認できます。

<a id="before-you-begin"></a>

## 前提条件

データ統合を管理する権限を持つ EMQX ダッシュボードアカウントを使用します。`sensor/temperature` にパブリッシュし、`alert` をサブスクライブできる MQTT クライアントを設定します。他のルールやクライアントがこれらのサンプルトピックにパブリッシュしないテスト環境を使用してください。

<a id="build-the-alert-flow"></a>

## アラートフローを構築する

1. EMQX ダッシュボードで **Integration** → **Flow Designer** → **Create Flow** を開きます。
2. **Source** から **Messages** ノードをキャンバスにドラッグします。トピックを `sensor/temperature` に設定し、ノードを保存します。
3. **Processing** から **Data Processing** ノードをドラッグします。`payload.device_id` と `payload.temperature` を選択し、別名をそれぞれ `device_id` と `temperature` に設定します。行を追加し、**Field** に `timestamp` を入力、**Transform** で `format_date` を選択、**Alias** に `date` を入力します。関数のパラメーターを以下のように設定します。

   | フィールド | 値 |
   | --- | --- |
   | Time Unit | `millisecond` |
   | Time Offset | `+00:00` |
   | Date Format | `%Y-%m-%d %H:%M:%S.%6N%z` |
   | Timestamp | `timestamp` |

   ノードを保存します。EMQX はメッセージイベントのタイムスタンプとして `timestamp` を提供します。他のタイムゾーンや形式については[ルール SQL 関数](../data-integration/rule-sql-builtin-functions.md)を参照してください。

4. **Processing** から **Filter** ノードをドラッグします。フィールドを `payload.temperature`、演算子を `>=`、数値を `40` とする条件を追加し、ノードを保存します。
5. **Sink** から **Republish** ノードをドラッグします。トピックを `alert` に設定し、**Retain** は無効のままにして、ペイロードに以下のテンプレートを設定します。

   ```text
   ${device_id} device reported a high temperature of ${temperature}°C at ${date}.
   ```

   ノードを保存します。

6. **Messages → Data Processing → Filter → Republish** の順に接続します。各接続は上流ノードの右側の接続ポイントから下流ノードの左側の接続ポイントにドラッグします。右上の **Save** をクリックしてフロー全体を保存します。

   ![Messages、Data Processing、Filter、Republish の各ノードを順番に接続した Flow Designer のキャンバス](./assets/flow_created.png)

<a id="test-the-flow"></a>

## フローをテストする

[MQTTX](https://mqttx.app/) またはダッシュボードの **Diagnostic Tools → WebSocket Client** を使用します。リスナーに設定されているトランスポート、ホスト、ポート、認証情報を使用して接続します。WebSocket クライアントの場合は MQTT over WebSocket リスナーを使用します。

1. MQTT クライアントで `alert` をサブスクライブし、サブスクリプションが成功するまで待ちます。
2. フローを保存した直後でまだエディターにいる場合は、**Save** の隣の **Start Test** をクリックします。**Flows** ページから開始する場合は保存したフロー内のノードを選択し、ノードパネルの下部にある **Edit** をクリックします。その後、エディターで **Start Test** をクリックします。メッセージのパブリッシュ中はテストパネルを開いたままにします。

   ![Input Simulated Data と Stop Test のコントロールを含む Flow Designer のテストパネル](./assets/start_test.png)

3. 以下の JSON ペイロードを `sensor/temperature` にパブリッシュします。

   ```json
   {"device_id":"docs-temperature-001","temperature":39,"humidity":60}
   ```

   テストパネルに入力の **Message Publish** イベントが記録されます。温度はしきい値未満であるため、サブスクライバーは `docs-temperature-001` のアラートを受信しません。

4. 同じトピックに 2 つ目のペイロードをパブリッシュします。

   ```json
   {"device_id":"docs-temperature-002","temperature":40,"humidity":60}
   ```

   フィルターは `>=` を使用しているため、ちょうど `40°C` のメッセージも通過します。テストパネルに成功した **Message Publish** エントリーが表示されるはずです。これを選択し、**Rule Execution and Output** と **Republish** を展開して実行の詳細を確認します。サブスクライバーは `alert` で `docs-temperature-002`、`40°C`、フォーマットされたタイムスタンプを含むアラートを受信します。

シミュレートした入力でテストするには、テストパネルで **Input Simulated Data** を選択し、トピックとペイロードを同じ値に設定します。アクションを実行するテストでは実際の送信先にパブリッシュされる場合があります。テスト用トピックと下流システムを使用してください。

<a id="understand-and-edit-the-graph"></a>

## グラフの確認と編集

| コンポーネント | 用途 |
|---|---|
| Messages ソース | トピックまたはワイルドカードフィルターで選択された MQTT パブリッシュ |
| Event ソース | ブローカーやクライアントのイベント。[ルール SQL のイベントとフィールド](../data-integration/rule-sql-events-and-fields.md)を参照 |
| 外部ソース | サポートされる MQTT、Kafka、GCP Pub/Sub、RabbitMQ との連携による受信データ。[データ統合の選択](../data-integration/data-bridges.md#choose-an-integration)を参照 |
| Data Processing | フィールドの選択と[ルール SQL 関数](../data-integration/rule-sql-builtin-functions.md)。SQL 式を使用する場合は式モードに切り替えます |
| Filter | `>`、`<`、`<=`、`>=`、`<>`、`!=`、`=`、`=~` などの条件。処理ノードの後に配置します |
| AI 処理 | 外部モデル呼び出し。[LLM ノードの選択](llm-based-data-processing.md)を参照 |
| Republish | 選択された出力を EMQX 上の MQTT トピックにパブリッシュします |
| Console Output | 開発時にログで出力を確認します。機密性の高いペイロードのログ出力は避けてください |
| 外部 Sink | 選択された出力を設定済みのデータ統合に送信します |

フローには少なくとも 1 つの入力ノードと 1 つの出力ノードが必要です。データの選択、変換、フィルタリングが必要な場合は処理ノードを追加します。複数の入力をフローに接続できます。ビジュアルエディターでは通常の処理経路に Data Processing ノードと Filter ノードをそれぞれ 1 つ使用できます。AI ノードによってその経路にモデル処理を追加できます。エディターの接続検証に従ってください。

Flows ページには Webhook で作成したワークフローも表示されます。別のページでルールを編集した後はページを更新してください。

ノードをクリックして設定を変更します。ノードを削除するには、ノードにカーソルを合わせて削除アイコンをクリックします。生成されたフロー ID の隣にある編集アイコンで名前と説明を設定できます。編集後はフロー全体を保存します。ノードの **Overview** タブで利用可能な統計を確認し、テストパネルで選択した入力の実行詳細を確認します。

<a id="troubleshoot-and-clean-up"></a>

## トラブルシューティングとクリーンアップ

| 症状 | 確認事項 |
|---|---|
| ルールがマッチしない | 正確なトピック、ルールの有効化、有効な JSON、大文字と小文字を区別するフィールド名 |
| 40°C の入力が通過しない | 演算子が `>=` で、比較値が数値であることを確認します |
| 出力のフィールドが欠落する | 選択したフィールドの別名と `${...}` の参照を確認します |
| ルールは通過するがサブスクライバーがアラートを受信しない | 出力トピック、サブスクライバーの認可、有効なサブスクリプション、アクションエラー |
| 予期しない出力の繰り返し | 重複するルールを確認し、出力トピックが入力フィルターに再びマッチしないことを確認します |

テスト後に **Stop Test** をクリックして MQTT クライアントを切断します。不要になったサンプルフローを削除します。共有コネクターを削除する前に、他のルールやアクションが使用していないことを確認してください。
