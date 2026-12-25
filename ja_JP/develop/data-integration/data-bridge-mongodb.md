---
description: "MQTTメッセージをMongoDBコレクションに書き込むルールを作成します。2つのメッセージをパブリッシュし、それらのイベントIDをクエリして、期待されるフィールドタイプで両方が到着していることを確認します。"
---

# MQTTデータをMongoDBに送信する

MQTTメッセージをMongoDBコレクションに書き込むルールを作成します。2つのメッセージをパブリッシュし、それらのイベントIDをクエリして、期待されるフィールドタイプで両方が到着していることを確認します。

**テスト環境:** macOS ARM64のDockerホスト上でEMQX Enterprise 6.3.1とMongoDB 7.0.17を使用しています。コネクター、シンク、およびルールはダッシュボードで作成し、書き込みモードは `safe` に設定しました。両方のメッセージはアプリケーションアカウントを使ってクエリし、期待されるネストされたペイロード、クライアントID、トピック、数値のQoS、およびBSONの64ビット整数タイムスタンプを確認しています。

## はじめに

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは、使い捨てのローカルテスト環境でEMQX Enterprise 6.3.1とMongoDB 7.0.17を使用し、公開されたサンプル認証情報を利用しています。既存のデプロイメントでは、**すべてのEMQXノードから到達可能な**アドレス、必要なコレクション権限を持つアカウント、および適切なTLS設定を使用してください。

共有Dockerネットワーク `emqx-integration-network` が既に存在し、EMQXコンテナ `emqx-integration` がその上で稼働している場合は、この共有テスト環境を再利用し、以下の[宛先の準備](#1-prepare-the-destination)に進んでください。そうでない場合は、HTTPチュートリアルの[共有テスト環境セットアップ](data-bridge-webhook.md#before-you-begin)に従い、その後ここに戻ってください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。このセットアップは共有のEMQXブローカーを起動し、既存のQuick Startコンテナ内のデータを保持します。

このテスト環境では[ダッシュボード](http://127.0.0.1:18083)を使用します。別のEMQXノードは認証情報なしでMQTTクライアントを受け入れ、Quick Startから認証や認可の設定を継承しません。ローカルに留め、他のコンピューターに公開する前に[セキュリティチェックリスト](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ご自身のコンピューターで実行してください。MongoDBは `emqx-integration-network` 内で到達可能ですが、そのポートはホストには公開されていません。以下の環境変数はブートストラップ管理者を作成し、新規コンテナの初回起動時に認証を有効にします。

```bash
docker run -d --name docs-di-mongodb --network emqx-integration-network --network-alias mongodb -e MONGO_INITDB_ROOT_USERNAME=root -e MONGO_INITDB_ROOT_PASSWORD=emqx-root-local-demo mongo:7.0.17
```

準備完了を確認します。

```bash
docker exec docs-di-mongodb mongosh --quiet -u root -p emqx-root-local-demo --authenticationDatabase admin --eval 'db.adminCommand({ping: 1})'
```

初期化には1分ほどかかることがあります。接続に失敗した場合は待ってから再度チェックしてください。`ok: 1` が返れば続行可能です。

ブートストラップ管理者としてシェルを開きます。

```bash
docker exec -it docs-di-mongodb mongosh -u root -p emqx-root-local-demo --authenticationDatabase admin emqx_data
```

コレクションと、該当コレクションに対して挿入と読み取りのみ可能なアプリケーションアカウントを作成します。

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

メッセージをパブリッシュする前は `0` が返るはずです。このアカウントは `emqx_data` に作成されているため、**Auth Source** は `emqx_data` です。ブートストラップ管理者は認証データベースとして `admin` を使用し、コネクターは使用しません。ここに示したパスワードは公開されているローカルデモ用の値です。実際のデプロイメントでは通常の秘密情報管理方法を使用してください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. ダッシュボードで **Integration -> Connectors** を開きます。空のリストの場合は **MongoDB** カードを選択します。既にコネクターがある場合は **Create -> MongoDB -> Next** を選択し、以下を入力します。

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
   | Srv Record | Off |
   | Enable TLS | このローカルテスト環境ではオフ |

2. **Test Connectivity** を選択して成功を確認し、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_mongodb` が接続済みであることを確認して続行します。

EMQXコンテナ内の `127.0.0.1` はそのコンテナ自身を指し、MongoDBではありません。このテスト環境ではネットワークエイリアス `mongodb` を使用してください。このチュートリアルでは明示的に確認応答付きの書き込みモード `safe` を選択し、デフォルトの `unsafe` は使用していません。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** を開きます。**ID** に `docs_mongodb_send` を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT clientid, topic, qos, timestamp, payload
   FROM "docs/mongodb"
   ```

2. **Add Action** を選択します。**Type of Action** を **MongoDB** に設定し、**Action** は **Create Action** のままにします。**Name** に `docs_mongodb_sink` を設定し、**Connectors** で `docs_mongodb` を選択します。**Collection** に `emqx_messages` を設定し、**Payload template** を以下に置き換えます。

   ```text
   {
     "clientid": "${clientid}",
     "topic": "${topic}",
     "qos": ${qos},
     "timestamp": ${timestamp},
     "payload": ${payload}
   }
   ```

   クォートは正確に保持してください。クライアントIDとトピックは文字列、QoSとタイムスタンプは数値、JSONペイロードはネストされたドキュメントになります。テンプレートはJSON解析の前にレンダリングされるため、単独のJSONではありません。この例はJSONオブジェクトのペイロードを想定しています。

3. アクションフォームで **Create** を選択します。`docs_mongodb_sink` が **Action Outputs** に表示されていることを確認し、メインのルールページで **Save** を選択します。シンクだけ作成してもルールは保存されません。最初のテストでは他の設定は変更しないでください。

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

`mongosh` はタイムスタンプを `Long('...')` と表示することがあります。これは文字列やBSON日付ではなく、BSONの64ビット整数を示します。

ドキュメントがすぐに見えない場合は数秒待ってからクエリを繰り返してください。別のイベントをパブリッシュし、両方のIDをクエリします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-002","temperature":22.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": {$in: ["mongodb-001", "mongodb-002"]}}, {_id: 0}).sort({"payload.event_id": 1}).pretty()'
```

両方のイベントIDとそれぞれの温度が表示されることを確認してください。ペイロードは数値の `temperature` を持つオブジェクトであり、引用符付きのJSON文字列ではありません。テストを繰り返す際は新しいイベントIDを使用し、以前のドキュメントが新しい書き込みと誤認されないようにしてください。この例では重複排除は実装していません。

ダッシュボードで `docs_mongodb_send` とそのシンクの統計を確認し、書き込みに失敗した場合は調査してください。コネクターが接続されているか、マッチしたカウントが増えているかは中間的なチェックです。MongoDB内のマッチしたドキュメントが結果を確定します。

## データが見つからない場合

| 症状 | チェック項目 |
| --- | --- |
| コネクターが切断されている | MongoDBの準備状況、`mongodb:27017`、共有Dockerネットワーク、認証情報、Auth Source `emqx_data`、TLS設定。 |
| ルールがマッチしない | 正確なトピック `docs/mongodb`、ルールの有効状態、パブリッシュを受け取るEMQXインスタンス。 |
| ルールはマッチするが書き込みに失敗する | コレクション名、アプリケーションアカウントの挿入権限、選択したルールフィールド、ペイロードテンプレートレンダリング後の有効なJSON。 |
| ドキュメントクエリが空 | 同じMongoDBインスタンスの `emqx_data.emqx_messages` をクエリ。現在のイベントIDにマッチし、非同期配信を考慮。 |
| ペイロードやフィールドタイプが異なる | テンプレートのクォート、ルールの変換を確認。この例ではJSONオブジェクトのため `${payload}` はクォートしない。 |
| 重複ドキュメント | リトライやアプリケーションの再送を確認。安定したビジネスイベントIDと意図的な一意性戦略を使用。 |

## クリーンアップ

このチュートリアルのルール、次にシンク `docs_mongodb_sink`、最後にコネクター `docs_mongodb` をダッシュボードで削除してください。別のインテグレーションで使用されているコネクターはリンクされたリソースを確認してから削除してください。

以下のコマンドはテスト用データベース、そのユーザー、およびデータを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-mongodb
docker rm -v docs-di-mongodb
```

[InfluxDB](data-bridge-influxdb.md)や他のインテグレーションを続ける場合は、`emqx-integration` と `emqx-integration-network` は保持してください。すべてのインテグレーションチュートリアルが終了したら、HTTPチュートリアルの[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## オプションと動作

上記テンプレートはMQTTのタイムスタンプを数値として、JSONペイロードをネストされたドキュメントとして保存します。代わりにBSON日付とJSON文字列として保存したい場合は、ルールSQLで `mongo_date(timestamp) AS timestamp` と `json_encode(payload) AS payload` を使用してください。シンクテンプレートの対応するプレースホルダー `${timestamp}` と `${payload}` はクォートせず、ルールで生成された型を保持してください。

デプロイメントに応じて **MongoDB Mode** を選択します。スタンドアロンサーバーには `single`、レプリカセットには `rs`、シャーディングクラスターには `sharded` を使用します。サーバー検出にDNS SRVを使用する場合は **SRV Record** を有効にします。**Use Legacy Protocol** はデフォルトで `auto` で、サーバーバージョンに基づいてワイヤプロトコルを選択します。ユーザー認証情報が定義されているデータベースを **Auth Source** に設定してください。

**Advanced Settings** では接続確立のためのConnect Timeout、ソケット操作のためのSocket Timeout、プールされた接続取得のためのWait Queue Timeoutを設定できます。**Max Overflow Workers** はプールが忙しいときに作成可能な追加ワーカー数を制御します。Heartbeat PeriodとMinimum Heartbeat Periodはトポロジーチェックの周期を制御します。

**Write Mode** の `safe` はデータベースの応答を待ち、`unsafe` は応答を待たずに戻ります。配信を確認するにはMongoDB内のドキュメントを検証してください。このチュートリアルはスタンドアロンサーバーを使用しています。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功したサンプル書き込みは障害や再起動時の配信保証を確立するものではありません。

## 次のステップ

- [時系列データをInfluxDBに書き込む](data-bridge-influxdb.md)、共有テスト環境を再利用します。
- [分析データをClickHouseに保存する](data-bridge-clickhouse.md)。
- [ルール出力を変換またはフィルタリングする](rule-get-started.md)。
- [他のインテグレーションを選択する](data-bridges.md)。
