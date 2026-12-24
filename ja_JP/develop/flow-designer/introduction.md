---
description: "EMQX FlowデザイナーでMQTT温度アラートを作成しテストする方法。"
---

# データフローを視覚的に作成する

センサーが**40°C以上**の温度を報告したときにアラートを再パブリッシュするフローを構築します。ライブトラフィックで使用する前に、条件に合致するメッセージと合致しないメッセージの両方をテストしてください。

Flowデザイナーとルールページは同じルールの2つのビューを提供します。フローを保存した後、**Integration** → **Rules** で対応するルールを開き、生成されたSQLとアクションを確認できます。SQLエディターで[ルールを作成した後](../data-integration/rule-get-started.md)、**Integration** → **Flow Designer** を開くとそのグラフが表示されます。

## はじめに

データ統合の管理権限を持つEMQXダッシュボードアカウントを使用してください。`sensor/temperature` にパブリッシュでき、`alert` をサブスクライブできるMQTTクライアントを設定します。他のルールやクライアントがこれらのサンプルトピックにパブリッシュしないテスト用デプロイメントを利用してください。

## アラートフローの構築

1. EMQXダッシュボードで **Integration** → **Flow Designer** → **Create Flow** を開きます。
2. **Source** から **Messages** ノードをキャンバスにドラッグします。トピックを `sensor/temperature` に設定し、ノードを保存します。
3. **Processing** から **Data Processing** ノードをドラッグします。`payload.device_id` と `payload.temperature` を選択し、それぞれエイリアスを `device_id` と `temperature` に設定します。行を追加し、**Field** に `timestamp`、**Transform** に `format_date`、**Alias** に `date` を入力します。関数パラメータを以下のように設定します。

   | フィールド | 値 |
   | --- | --- |
   | Time Unit | `millisecond` |
   | Time Offset | `+00:00` |
   | Date Format | `%Y-%m-%d %H:%M:%S.%6N%z` |
   | Timestamp | `timestamp` |

   ノードを保存します。EMQXはメッセージイベントのタイムスタンプとして `timestamp` を提供します。その他のタイムゾーンやフォーマットについては[ルールSQL関数](../data-integration/rule-sql-builtin-functions.md)を参照してください。

4. **Processing** から **Filter** ノードをドラッグします。条件を追加し、フィールドに `payload.temperature`、演算子に `>=`、数値に `40` を設定します。ノードを保存します。
5. **Sink** から **Republish** ノードをドラッグします。トピックを `alert` に設定し、**Retain** は無効のままにします。ペイロードには以下のテンプレートを設定します。

   ```text
   ${device_id} device reported a high temperature of ${temperature}°C at ${date}.
   ```

   ノードを保存します。

6. **Messages → Data Processing → Filter → Republish** の順に接続します。各接続は上流ノードの右側コネクタから下流ノードの左側コネクタへドラッグします。右上の **Save** をクリックしてフロー全体を保存します。

   ![Flow DesignerキャンバスにMessages、Data Processing、Filter、Republishノードが順に接続されている様子](./assets/flow_created.png)

## フローのテスト

[MQTTX](https://mqttx.app/) またはダッシュボードの **Diagnostic Tools → WebSocket Client** を使用します。リスナーに設定したトランスポート、ホスト、ポート、認証情報で接続してください。WebSocketクライアントの場合はMQTT over WebSocketリスナーを使用します。

1. MQTTクライアントで `alert` をサブスクライブし、サブスクリプションが成功するまで待ちます。
2. フローを保存した直後でまだエディターにいる場合は、**Save** の隣の **Start Test** をクリックします。**Flows** ページから開始する場合は、保存済みフローのノードを選択し、ノードパネル下部の **Edit** をクリックしてエディターを開きます。エディターで **Start Test** をクリックします。メッセージをパブリッシュする間、テストパネルは開いたままにしてください。

   ![Flow DesignerのテストパネルにInput Simulated DataとStop Testコントロールが表示されている](./assets/start_test.png)

3. 以下のJSONペイロードを `sensor/temperature` にパブリッシュします。

   ```json
   {"device_id":"docs-temperature-001","temperature":39,"humidity":60}
   ```

   テストパネルに入力の**Message Publish**イベントが記録されます。温度は閾値未満なので、サブスクライバーは `docs-temperature-001` のアラートを受信しません。

4. 同じトピックに2つ目のペイロードをパブリッシュします。

   ```json
   {"device_id":"docs-temperature-002","temperature":40,"humidity":60}
   ```

   フィルターが `>=` を使っているため、ちょうど `40°C` のメッセージは通過します。テストパネルに成功した**Message Publish**エントリーが表示されるはずです。選択して **Rule Execution and Output** と **Republish** を展開し、実行詳細を確認してください。サブスクライバーは `alert` トピックで `docs-temperature-002`、`40°C`、およびフォーマット済みタイムスタンプを含むアラートを受信します。

シミュレートされた入力でテストするには、テストパネルで **Input Simulated Data** を選択し、トピックとペイロードを同じ値に設定します。アクションを実行するテストは実際の宛先にパブリッシュできます。テスト用トピックや下流システムを使用してください。

## グラフの理解と編集

| コンポーネント | 用途 |
|---|---|
| Messages source | トピックまたはワイルドカードフィルターで選択されたMQTTパブリケーション |
| Event source | ブローカー／クライアントイベント；[ルールSQLイベントとフィールド](../data-integration/rule-sql-events-and-fields.md)参照 |
| External source | 対応するMQTT、Kafka、GCP Pub/Sub、RabbitMQ統合からの受信データ；[統合の選択](../data-integration/data-bridges.md#choose-an-integration)参照 |
| Data Processing | フィールド選択と[ルールSQL関数](../data-integration/rule-sql-builtin-functions.md)；SQL式モードに切り替え可能 |
| Filter | `>`, `<`, `<=`, `>=`, `<>`, `!=`, `=`, `=~` などの条件；処理後に配置 |
| AI processing | 外部モデル呼び出し；[LLMノードの選択](llm-based-data-processing.md)から開始 |
| Republish | 選択した出力をEMQXのMQTTトピックにパブリッシュ |
| Console Output | 開発中のログ出力確認；機密ペイロードのログは避ける |
| External sink | 設定済み統合に選択した出力を送信 |

フローには少なくとも1つの入力ノードと1つの出力ノードが必要です。データの選択、変換、フィルターが必要な場合は処理ノードを追加します。複数の入力がフローに供給可能です。ビジュアルエディターは通常の処理パスに1つのData Processingノードと1つのFilterノードをサポートします。AIノードはそのパスにモデル処理を追加します。エディターの接続検証に従ってください。

FlowsページはWebhookで作成されたワークフローも表示します。別の場所でルールを編集した後はページを更新してください。

ノードをクリックすると設定を変更できます。ノードを削除するにはホバーして削除アイコンをクリックします。生成されたフローID横の編集アイコンで名前と説明を設定できます。編集後はフロー全体を保存してください。ノードの**Overview**タブで利用可能な統計情報を確認し、テストパネルで選択した入力の実行詳細を確認できます。

## トラブルシューティングとクリーンアップ

| 症状 | 確認事項 |
|---|---|
| ルールがマッチしない | トピックが正確か、有効なルールか、有効なJSONか、フィールド名の大文字小文字が正しいか |
| 40°Cの入力が通過しない | 演算子が `>=` で数値比較になっているか |
| 出力にフィールドが欠落している | 選択したフィールドのエイリアスと `${...}` の参照を確認 |
| ルールは通るがサブスクライバーがアラートを受信しない | 出力トピック、サブスクライバーの認可、アクティブなサブスクリプション、アクションエラーを確認 |
| 予期しない繰り返し出力 | ルールの重複や出力トピックが入力フィルターに再度入らないか確認 |

テスト後は **Stop Test** をクリックし、MQTTクライアントを切断してください。不要になったサンプルフローは削除します。共有コネクターを削除する前に、他のルールやアクションで使用されていないことを確認してください。
