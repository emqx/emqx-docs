---
description: "MQTTメッセージをMongoDBコレクションに書き込むルールを作成します。2つのメッセージをパブリッシュし、それらのイベントIDをクエリして、期待されるフィールドタイプで両方が到着したことを確認します。"
---

# MQTTデータをMongoDBに送信する

MQTTメッセージをMongoDBコレクションに書き込むルールを作成します。2つのメッセージをパブリッシュし、それらのイベントIDをクエリして、期待されるフィールドタイプで両方が到着したことを確認します。

**テスト環境:** EMQX Enterprise 6.3.1およびmacOS ARM64 Dockerホスト上のMongoDB 7.0.17。コネクター、シンク、ルールはダッシュボードで作成し、書き込みモードは `safe` に設定しました。両方のメッセージはアプリケーションアカウントでクエリされ、期待されるネストされたペイロード、クライアントID、トピック、数値のQoS、およびBSON 64ビット整数のタイムスタンプが確認されました。

## はじめに

Linuxコンテナを実行するDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは、EMQX Enterprise 6.3.1とMongoDB 7.0.17を使い、公開されたサンプル資格情報で使い捨てのローカルラボを構築します。既存のデプロイメントの場合は、**すべてのEMQXノードから到達可能な**アドレス、必要なコレクション権限を持つアカウント、および適切なTLSを使用してください。

もし別の統合チュートリアルで `docs-di-lab` と `docs-di-emqx` が既に起動している場合は、それらを再利用し、以下の **宛先の準備** に進んでください。

新しいラボの場合は、[HTTPチュートリアルのはじめに](data-bridge-webhook.md#before-you-begin)だけを完了し、ここに戻ってきてください。そのセクションでは共有のEMQXブローカーを起動し、既存のQuick Startコンテナをデータを削除せずに扱います。HTTPレシーバーの起動やHTTP統合の作成は不要です。

このラボでは[ダッシュボード](http://127.0.0.1:18083)を使用します。別のEMQXノードは認証情報なしでMQTTクライアントを受け入れ、Quick Startから認証や認可設定を継承しません。ローカルに留め、他のコンピューターに公開する前に[セキュリティチェックリスト](../../guides/security-guide.md)を参照してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ご自身のコンピューターで実行してください。MongoDBは `docs-di-lab` 内で到達可能ですが、そのポートはホストに公開されていません。以下の環境変数は、初回起動時にブートストラップ管理者を作成し認証を有効にします。

```bash
docker run -d --name docs-di-mongodb --network docs-di-lab --network-alias mongodb -e MONGO_INITDB_ROOT_USERNAME=root -e MONGO_INITDB_ROOT_PASSWORD=emqx-root-local-demo mongo:7.0.17
```

準備完了を確認します。

```bash
docker exec docs-di-mongodb mongosh --quiet -u root -p emqx-root-local-demo --authenticationDatabase admin --eval 'db.adminCommand({ping: 1})'
```

初期化には1分ほどかかる場合があります。接続に失敗したら待ってから再度確認してください。`ok: 1` が返れば続行します。

ブートストラップ管理者としてシェルを開きます。

```bash
docker exec -it docs-di-mongodb mongosh -u root -p emqx-root-local-demo --authenticationDatabase admin emqx_data
```

コレクションと、挿入および読み取りのみ可能なアプリケーションアカウントを作成します。

```javascript
db.createCollection('emqx_messages')
db.createRole({
  role: 'docs_message_writer',
  privileges: [{
    resource: {db: 'emqx_data', collection: 'emqx_messages'},
    actions: ['insert', 'find']
  }],
  roles: []
})
db.createUser({
  user: 'emqx',
  pwd: 'emqx-local-demo',
  roles: [{role: 'docs_message_writer', db: 'emqx_data'}]
})
```

`exit` と入力してシェルを終了します。アプリケーションアカウントで空のコレクションをクエリできることを確認します。

```bash
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.countDocuments({})'
```

メッセージをパブリッシュする前は `0` が返るはずです。このアカウントは `emqx_data` に作成されているため、**認証ソース**は `emqx_data` です。ブートストラップ管理者は `admin` を認証データベースとして使用し、コネクターは使用しません。ここに示したパスワードはローカルデモ用の公開値です。実際のデプロイメントでは通常の秘密管理方法を使用してください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. ダッシュボードで **Integration -> Connectors** を開きます。空のリストの場合は **MongoDB** カードを選択します。既にコネクターがある場合は **Create -> MongoDB -> Next** を選択します。以下を入力してください。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_mongodb` |
   | MongoDB Mode | **Single** |
   | Server Host | `mongodb:27017` |
   | Database Name | `emqx_data` |
   | Write Mode | `safe` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Auth Source | `emqx_data` |
   | Use Legacy Protocol | **Auto** |
   | Srv Record | オフ |
   | Enable TLS | このローカルラボではオフ |

2. **Test Connectivity** を選択し成功を確認後、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_mongodb` が接続済みであることを確認して続行します。

EMQXコンテナ内の `127.0.0.1` はそのコンテナ自身を指し、MongoDBではありません。このラボではネットワークエイリアス `mongodb` を使用します。本チュートリアルでは書き込みモードに `safe`（確認応答あり）を明示的に選択し、デフォルトの `unsafe` は使用しません。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** を開きます。**ID** に `docs_mongodb_send` を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT clientid, topic, qos, timestamp, payload
   FROM "docs/mongodb"
   ```

2. **Add Action** を選択します。**Type of Action** を **MongoDB** にし、**Action** は **Create Action** のままにします。**Name** に `docs_mongodb_sink` を設定し、**Connectors** で `docs_mongodb` を選択します。**Collection** に `emqx_messages` を設定し、**Payload template** を以下に置き換えます。

   ```text
   {
     "clientid": "${clientid}",
     "topic": "${topic}",
     "qos": ${qos},
     "timestamp": ${timestamp},
     "payload": ${payload}
   }
   ```

   クォートは正確にこの通りにしてください。クライアントIDとトピックは文字列、QoSとタイムスタンプは数値、JSONペイロードはネストされたドキュメントになります。テンプレートはJSON解析前にレンダリングされるため、単独のJSONではありません。この例はJSONオブジェクトのペイロードを想定しています。

3. アクションフォームで **Create** を選択し、`docs_mongodb_sink` が **Action Outputs** に表示されていることを確認後、メインのルールページで **Save** を選択します。シンクを作成しただけではルールは保存されません。最初のテストでは他の設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

ご自身のコンピューターで実行します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-001","temperature":21.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": "mongodb-001"}, {_id: 0}).pretty()'
```

ドキュメントにはクライアントID `docs-mongodb-pub`、トピック `docs/mongodb`、QoS `0`、最近の数値タイムスタンプ（ミリ秒単位）、および以下のネストされたペイロードが含まれている必要があります。

```json
{"event_id":"mongodb-001","temperature":21.5}
```

`mongosh` はタイムスタンプを `Long('...')` と表示することがあります。これはBSONの64ビット整数を示し、文字列やBSON日付ではありません。

ドキュメントがすぐに見えない場合は数秒待ってから再度クエリしてください。別のイベントをパブリッシュし、両方のIDをクエリします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-002","temperature":22.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": {$in: ["mongodb-001", "mongodb-002"]}}, {_id: 0}).sort({"payload.event_id": 1}).pretty()'
```

両方のイベントIDとそれぞれの温度が表示されることを確認してください。ペイロードは数値の `temperature` を持つオブジェクトであり、引用符付きのJSON文字列ではありません。テストを繰り返す際は新しいイベントIDを使用し、以前のドキュメントが新規書き込みと誤認されないようにしてください。この例では重複排除は実装していません。

ダッシュボードで書き込みに失敗した場合は `docs_mongodb_send` とそのシンクの統計を確認してください。コネクターが接続済みでマッチ数が増えていれば中間確認です。MongoDBにマッチするドキュメントがあれば結果が確定します。

## データが見つからない場合

| 症状 | 確認すべき事項 |
| --- | --- |
| コネクターが切断されている | MongoDBの準備状況、`mongodb:27017`、共有Dockerネットワーク、資格情報、認証ソース `emqx_data`、TLS設定。 |
| ルールがマッチしない | 正確なトピック `docs/mongodb`、ルールの有効状態、パブリッシュを受信しているEMQXインスタンス。 |
| ルールはマッチするが書き込みに失敗する | コレクション名、アプリケーションアカウントの挿入権限、選択したルールフィールド、ペイロードテンプレートレンダリング後の有効なJSON。 |
| ドキュメントクエリが空 | 同じMongoDBインスタンスの `emqx_data.emqx_messages` をクエリ。現在のイベントIDと非同期配信を考慮。 |
| ペイロードやフィールドタイプが異なる | テンプレートのクォートやルール変換を確認。この例ではJSONオブジェクトのため `${payload}` はクォートなし。 |
| 重複ドキュメント | リトライやアプリケーションの再送を確認。安定したビジネスイベントIDと意図的な一意性戦略を使用。 |

## クリーンアップ

このチュートリアルのルール、次にシンク `docs_mongodb_sink`、最後にコネクター `docs_mongodb` をダッシュボードで削除してください。別の統合で使用されているコネクターの場合はリンクされたリソースを確認してください。

以下のコマンドはこのラボ用に作成したコンテナのデータベース、ユーザー、データを削除します。上記のコンテナに対してのみ実行してください。

```bash
docker stop docs-di-mongodb
docker rm -v docs-di-mongodb
```

[InfluxDB](data-bridge-influxdb.md)や他の統合を続ける場合は `docs-di-emqx` と `docs-di-lab` を残してください。すべての統合チュートリアルが終了したら、[HTTPチュートリアルの共有ラボクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## オプションと動作

上記テンプレートはMQTTタイムスタンプを数値として、JSONペイロードをネストされたドキュメントとして保存します。代わりにBSON日付とJSON文字列として保存する場合は、ルールSQLで `mongo_date(timestamp) AS timestamp` と `json_encode(payload) AS payload` を使用してください。シンクテンプレートの対応するプレースホルダー `${timestamp}` と `${payload}` はクォートせずに、ルールが生成した型を保持してください。

デプロイメントに応じて **MongoDB Mode** を選択します。スタンドアロンサーバーは `single`、レプリカセットは `rs`、シャーディングクラスタは `sharded` を使用します。DNS SRVを使ったサーバー検出には **SRV Record** を有効にします。**Use Legacy Protocol** はデフォルトで `auto` となり、サーバーバージョンに基づいてワイヤプロトコルを選択します。**Auth Source** はユーザー資格情報が定義されているデータベースを設定してください。

**Advanced Settings** では接続確立のためのConnect Timeout、ソケット操作のSocket Timeout、プール接続取得のWait Queue Timeoutを設定できます。**Max Overflow Workers** はプールが混雑時に作成可能な追加ワーカー数を制御します。Heartbeat PeriodとMinimum Heartbeat Periodはトポロジチェックの間隔を制御します。

**Write Mode** の `safe` はデータベースの確認応答を待ち、`unsafe` は待たずに戻ります。配信を確認するにはMongoDBでドキュメントを検証してください。本チュートリアルはスタンドアロンサーバーを使用しています。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功したサンプル書き込みは障害や再起動に対する配信保証を確立しません。

## 次のステップ

- [時系列データをInfluxDBに書き込む](data-bridge-influxdb.md)（統合ラボを再利用）
- [分析データをClickHouseに保存する](data-bridge-clickhouse.md)
- [ルール出力の変換やフィルタリング](rule-get-started.md)
- [他の統合を選択する](data-bridges.md)
