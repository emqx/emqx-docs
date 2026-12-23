---
description: "MQTT メッセージを MongoDB コレクションに書き込むルールを作成します。2 件のメッセージをパブリッシュしてイベント ID をクエリし、想定したフィールド型で両方が到達したことを確認します。"
---

# MQTT データを MongoDB に送信する

MQTT メッセージを MongoDB コレクションに書き込むルールを作成します。2 件のメッセージをパブリッシュしてイベント ID をクエリし、想定したフィールド型で両方が到達したことを確認します。

**テスト環境:** macOS ARM64 の Docker ホスト上の EMQX Enterprise 6.3.1 と MongoDB 7.0.17。コネクター、Sink、ルールはダッシュボードで Write Mode を `safe` に設定して作成しました。アプリケーションアカウントで両方のメッセージをクエリし、想定したネストされたペイロード、クライアント ID、トピック、数値の QoS、および BSON の 64 ビット整数タイムスタンプを確認しました。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、EMQX ダッシュボードへのアクセスが必要です。このチュートリアルでは、公開サンプルの認証情報を用いて一時的なローカルテスト環境で EMQX Enterprise 6.3.1 と MongoDB 7.0.17 を使用します。既存の環境では、**すべての EMQX ノードから**アクセス可能なアドレスと必要なコレクション権限を持つアカウントを使用し、必要に応じて TLS を設定してください。

共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用し、[対象システムを準備する](#1-prepare-the-destination)に進んでください。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。共有テスト環境では別の EMQX ブローカーを起動するため、既存のクイックスタート用コンテナのデータと認証設定は保持されます。

このテスト環境では[ダッシュボード](http://127.0.0.1:18083)を使用します。独立した EMQX ノードは認証情報なしの MQTT クライアントを受け入れ、クイックスタートの認証・認可設定を継承しません。ローカルでのみ使用し、別のマシンからアクセス可能にする前に[セキュリティチェックリスト](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 対象システムを準備する

コンピューターで次を実行します。MongoDB は `emqx-integration-network` 内からアクセス可能で、ホストへのポート公開は行いません。これらの環境変数により、新しいコンテナの初回起動時に初期設定用の管理者が作成され、認証が有効になります。

```bash
docker run -d --name docs-di-mongodb --network emqx-integration-network --network-alias mongodb -e MONGO_INITDB_ROOT_USERNAME=root -e MONGO_INITDB_ROOT_PASSWORD=emqx-root-local-demo mongo:7.0.17
```

起動状態を確認します。

```bash
docker exec docs-di-mongodb mongosh --quiet -u root -p emqx-root-local-demo --authenticationDatabase admin --eval 'db.adminCommand({ping: 1})'
```

初期化には 1 分ほどかかる場合があります。接続に失敗する場合は、待ってから確認を繰り返してください。`ok: 1` が返されたら続行します。

初期設定用の管理者としてシェルを開きます。

```bash
docker exec -it docs-di-mongodb mongosh -u root -p emqx-root-local-demo --authenticationDatabase admin emqx_data
```

コレクションと、そのコレクション内のドキュメントの挿入と読み取りのみが許可されたアプリケーションアカウントを作成します。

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

`exit` を入力してシェルを終了します。アプリケーションアカウントで空のコレクションをクエリできることを確認します。

```bash
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.countDocuments({})'
```

メッセージをパブリッシュする前の結果は `0` です。このアカウントは `emqx_data` で作成されるため、その **Auth Source** は `emqx_data` です。初期設定用の管理者は認証データベースに `admin` を使用し、コネクターでは使用しません。ここに示すパスワードはローカルデモ用の公開値です。実際の環境では通常の機密情報管理の方法を使用してください。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. ダッシュボードで **Integration -> Connectors** を開きます。一覧が空の場合は **MongoDB** カードを選択します。既存のコネクターがある場合は **Create -> MongoDB -> Next** を選択します。次の値を入力します。

   | 設定 | 値 |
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
   | Srv Record | 無効 |
   | Enable TLS | この隔離されたローカルテスト環境では無効 |

2. **Test Connectivity** を選択して成功を確認し、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択します。続行する前に `docs_mongodb` が接続されていることを確認してください。

EMQX コンテナ内の `127.0.0.1` はそのコンテナ自身を指します。このテスト環境ではネットワークエイリアス `mongodb` を使用してください。このチュートリアルでは、デフォルトの `unsafe` 書き込みモードではなく、確認応答を受け取る書き込みモード `safe` を明示的に選択します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開きます。**ID** に `docs_mongodb_send` を設定し、SQL を以下に置き換えます。

   ```sql
   SELECT clientid, topic, qos, timestamp, payload
   FROM "docs/mongodb"
   ```

2. **Add Action** を選択します。**Type of Action** に **MongoDB** を設定し、**Action** は **Create Action** のままにします。**Name** を `docs_mongodb_sink` に設定し、**Connectors** で `docs_mongodb` を選択します。**Collection** を `emqx_messages` に設定し、**Payload template** を以下に置き換えます。

   ```text
   {
     "clientid": "${clientid}",
     "topic": "${topic}",
     "qos": ${qos},
     "timestamp": ${timestamp},
     "payload": ${payload}
   }
   ```

   引用符は例のとおりに維持してください。クライアント ID とトピックは文字列、QoS とタイムスタンプは数値、JSON ペイロードはネストされたドキュメントになります。テンプレートは JSON として解析される前に展開されるため、そのままでは独立した JSON ではありません。この例では JSON オブジェクトのペイロードを想定しています。

3. アクションフォームで **Create** を選択します。**Action Outputs** に `docs_mongodb_sink` が表示されることを確認して、メインのルールページで **Save** を選択します。Sink の作成だけではルールは保存されません。最初のテストではその他の設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

コンピューターで次を実行します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-001","temperature":21.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": "mongodb-001"}, {_id: 0}).pretty()'
```

ドキュメントにクライアント ID `docs-mongodb-pub`、トピック `docs/mongodb`、QoS `0`、最近のミリ秒単位の数値タイムスタンプ、および以下のネストされたペイロードが含まれることを確認します。

```json
{"event_id":"mongodb-001","temperature":21.5}
```

`mongosh` はタイムスタンプを `Long('...')` と表示する場合があります。これは BSON の 64 ビット整数を表し、文字列や BSON の日付ではありません。

ドキュメントがすぐに表示されない場合は、数秒待ってからクエリを繰り返します。別のイベントをパブリッシュして、両方の ID をクエリします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-002","temperature":22.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": {$in: ["mongodb-001", "mongodb-002"]}}, {_id: 0}).sort({"payload.event_id": 1}).pretty()'
```

両方のイベント ID とそれぞれの温度が表示されることを確認します。ペイロードは引用符で囲んだ JSON 文字列ではなく、数値型の `temperature` を持つオブジェクトである必要があります。テストを繰り返す場合は、新しいイベント ID を使用し、以前のドキュメントを新しい書き込みと誤認しないようにします。この例では重複排除を実装していません。

書き込みが失敗した場合は、ダッシュボードで `docs_mongodb_send` とその Sink の統計を確認します。コネクターの接続やマッチ件数の増加は中間段階の確認となり、MongoDB 内の一致するドキュメントによって結果を確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | MongoDB の起動状態、`mongodb:27017`、共有 Docker ネットワーク、認証情報、Auth Source `emqx_data`、TLS 設定。 |
| ルールがマッチしない | 正確なトピック `docs/mongodb`、ルールの有効状態、パブリッシュを受信する EMQX インスタンス。 |
| ルールがマッチするが書き込みが失敗する | コレクション名、アプリケーションアカウントの挿入権限、ルールで選択したフィールド、およびペイロードテンプレート展開後の JSON の有効性。 |
| ドキュメントのクエリ結果が空である | 同じ MongoDB インスタンスの `emqx_data.emqx_messages` をクエリします。現在のイベント ID と一致させ、非同期配信の遅延を考慮します。 |
| ペイロードまたはフィールド型が異なる | テンプレートの引用符とルールでの変換を確認します。この例の JSON オブジェクトには、引用符なしの `${payload}` を使用します。 |
| ドキュメントが重複する | 再試行とアプリケーションによる再送を確認します。必要に応じて固定のビジネスイベント ID と適切な一意性の方針を使用してください。 |

<a id="clean-up"></a>

## クリーンアップ

ダッシュボードでこのチュートリアルのルール、Sink `docs_mongodb_sink`、コネクター `docs_mongodb` の順に削除します。別の統合で使用されているコネクターを削除する前に、関連するリソースを確認します。

以下のコマンドはテスト用データベース、そのユーザーとデータを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-mongodb
docker rm -v docs-di-mongodb
```

[InfluxDB](data-bridge-influxdb.md) や別の統合を続ける場合は、`emqx-integration` と `emqx-integration-network` を維持します。すべての統合チュートリアルが完了したら、[HTTP チュートリアルの共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していない HTTP 固有のリソースの手順はスキップします。

<a id="options-and-behavior"></a>

## 設定オプションと動作

上記のテンプレートでは MQTT のタイムスタンプを数値として、JSON ペイロードをネストされたドキュメントとして保存します。代わりに BSON の日付と JSON 文字列を保存するには、ルール SQL で `mongo_date(timestamp) AS timestamp` と `json_encode(payload) AS payload` を使用します。ルールで生成された型を保持できるように、Sink テンプレートの対応するプレースホルダー `${timestamp}` と `${payload}` を引用符で囲まないでください。

使用する環境に合わせて **MongoDB Mode** を選択します。スタンドアロンサーバーには `single`、レプリカセットには `rs`、シャードクラスターには `sharded` を使用します。サーバー検出に DNS SRV を使用する場合は **SRV Record** を有効にします。**Use Legacy Protocol** のデフォルトは `auto` であり、サーバーバージョンに基づいて通信プロトコルを選択します。**Auth Source** にはユーザーの認証情報を定義したデータベースを設定します。

**Advanced Settings** では、接続確立用の Connect Timeout、ソケット操作用の Socket Timeout、プールされた接続の取得用の Wait Queue Timeout を設定します。**Max Overflow Workers** はプールがビジーな場合に作成できる追加ワーカー数を制御します。Heartbeat Period と Minimum Heartbeat Period はトポロジーチェックの頻度を制御します。

**Write Mode** では `safe` はデータベースの確認応答を待機しますが、`unsafe` は確認応答を待機せずに戻ります。MongoDB でドキュメントを確認して配信を検証します。このチュートリアルではスタンドアロンサーバーを使用します。

確認応答の境界、再試行、重複、バッファ、フォールバック動作については、[配信と障害処理](delivery.md)を参照してください。サンプルの書き込みに成功しても、障害や再起動時の配信が保証されるわけではありません。

<a id="next-steps"></a>

## 次のステップ

- 統合テスト環境を再利用して、[時系列データを InfluxDB に書き込む](data-bridge-influxdb.md)。
- [分析データを ClickHouse に保存する](data-bridge-clickhouse.md)。
- [ルール出力を変換またはフィルタリングする](rule-get-started.md)。
- [別の統合先を選択する](data-bridges.md)。
