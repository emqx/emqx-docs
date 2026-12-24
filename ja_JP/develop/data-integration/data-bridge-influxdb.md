---
description: "MQTTの読み取り値をInfluxDB v2バケットに書き込みます。識別可能な2つの読み取り値をパブリッシュし、その値とタイムスタンプをクエリして配信を確認します。"
---

# MQTTデータをInfluxDBに送信する

MQTTの読み取り値をInfluxDB v2バケットに書き込みます。識別可能な2つの読み取り値をパブリッシュし、その値とタイムスタンプをクエリして配信を確認します。

**テスト環境:** EMQX Enterprise 6.3.1、InfluxDB OSS 2.7.12、MQTTX CLI 1.13.0をmacOS ARM64のDockerホスト上で使用。コネクター、シンク、ルールはダッシュボードで作成しました。2つの読み取り値がバケットに到達し、イベントID、フィールド値、型、ミリ秒単位のタイムスタンプが一致しました。

## はじめる前に

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは、使い捨てのローカルラボとしてInfluxDB OSS 2.7.12とEMQX Enterprise 6.3.1を使用します。

[HTTPラボセットアップ](data-bridge-webhook.md#before-you-begin)から`docs-di-lab`と`docs-di-emqx`を再利用してください。存在しない場合は、そのセットアップセクションのみ完了してからここに戻ってください。HTTPレシーバーは不要です。同じラボブローカーを使い、[MongoDB](data-bridge-mongodb.md)から続行することも可能です。

以下のデータベースはホストポートを公開していません。EMQXは共有Dockerネットワーク経由でアクセスします。既存のデプロイメントでは、すべてのEMQXノードから到達可能なエンドポイント、バケットスコープのトークン、および必要なTLS設定を使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ローカルのInfluxDB v2インスタンスを作成するには、以下を実行してください。

```bash
docker run -d --name docs-di-influxdb --network docs-di-lab --network-alias influxdb -e DOCKER_INFLUXDB_INIT_MODE=setup -e DOCKER_INFLUXDB_INIT_USERNAME=emqx -e DOCKER_INFLUXDB_INIT_PASSWORD=emqx-local-demo -e DOCKER_INFLUXDB_INIT_ADMIN_TOKEN=emqx-influx-local-demo-admin-token -e DOCKER_INFLUXDB_INIT_ORG=emqx -e DOCKER_INFLUXDB_INIT_BUCKET=emqx_data influxdb:2.7.12
docker exec docs-di-influxdb influx bucket list --org emqx --name emqx_data --token emqx-influx-local-demo-admin-token
```

初期化には数秒かかることがあります。2つ目のコマンドを繰り返し実行し、`emqx_data`バケットがリストされるまで待ち、その**ID**をコピーしてください。上記のパスワードと管理者トークンは、この隔離されたラボ用の公開例です。

このバケットの読み書きに限定した別のトークンを作成します。`BUCKET_ID`をコピーしたIDに置き換えてください。

```bash
docker exec docs-di-influxdb influx auth create --org emqx --read-bucket BUCKET_ID --write-bucket BUCKET_ID --description docs-emqx-influxdb --token emqx-influx-local-demo-admin-token
```

返された**Token**をコネクターと検証クエリで使用します。コネクターには管理者トークンを使用しないでください。クエリコマンド用に、コンピューター上で変数を設定します。

```bash
INFLUX_DEMO_TOKEN='paste-the-bucket-token-here'
```

本番環境では、コネクターには書き込み専用トークンを与え、クエリ用に別の読み取りトークンを使用してください。[InfluxDBトークン権限](https://docs.influxdata.com/influxdb/v2/reference/cli/influx/auth/create/)を参照してください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. **Integration -> Connectors**を開きます。空のリストの場合は**InfluxDB**カードを選択します。既にコネクターがある場合は**Create -> InfluxDB -> Next**を選択し、以下を設定します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_influxdb` |
   | Server Host | `influxdb:8086` |
   | Version of InfluxDB | `v2` |
   | Token | 上記で作成したバケットスコープトークン |
   | Organization | `emqx` |
   | Bucket | `emqx_data` |
   | Enable TLS | このラボではオフ |

2. **Test Connectivity**を選択し、**Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**を選択し、`docs_influxdb`が接続済みであることを確認します。後述の宛先クエリで、このトークンが対象バケットに書き込み可能であることが確認できます。

ここで`127.0.0.1:8086`を使用しないでください。EMQXコンテナ内では自身のネットワーク名前空間を指します。ホスト名`influxdb`は`docs-di-lab`上の宛先コンテナに解決されます。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**を開きます。**ID**に`docs_influxdb_send`を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/influxdb"
   ```

2. **Add Action**を選択します。**Type of Action**を**InfluxDB**にし、**Action**は**Create Action**のままにして、以下を設定します。

   | 設定項目 | 値 |
   | --- | --- |
   | Name | `docs_influxdb_sink` |
   | Connectors | `docs_influxdb` |
   | Data Format | **Line Protocol** |
   | Time Precision | **millisecond** |

   **Write Syntax**を以下のラインプロトコルテンプレートに置き換えます。

   ```text
   mqtt_readings,clientid=${clientid} event_id="${payload.event_id}",temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   `event_id`は文字列フィールド、`temp`と`hum`は浮動小数点フィールドです。`i`サフィックスは`precip`を符号付き整数にします。`${timestamp}`はMQTTメッセージのミリ秒単位タイムスタンプです。以降の読み取り値も同じフィールド型を維持してください。

   **Advanced Settings**で**Batch Size**を`1`に設定し、他は変更せずにこの最初のテストを行います。アクションフォームで**Create**を選択し、`docs_influxdb_sink`が**Action Outputs**に表示されたことを確認してから、メインルールページで**Save**を選択します。シンクを作成しただけではルールは保存されません。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. コンピューターで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-001","temp":27.5,"hum":41.8,"precip":2}'
   docker exec docs-di-influxdb influx query --org emqx --token "$INFLUX_DEMO_TOKEN" 'from(bucket: "emqx_data") |> range(start: -1h) |> filter(fn: (r) => r._measurement == "mqtt_readings" and r.clientid == "docs-influxdb-pub") |> pivot(rowKey: ["_time"], columnKey: ["_field"], valueColumn: "_value") |> filter(fn: (r) => r.event_id == "influx-001" or r.event_id == "influx-002") |> keep(columns: ["_time", "clientid", "event_id", "temp", "hum", "precip"])'
   ```

   結果に`influx-001`、`temp=27.5`、`hum=41.8`、`precip=2`、および最近の`_time`が含まれている必要があります。書き込みはデフォルトで非同期です。結果が空の場合は数秒待ってからクエリを繰り返してください。

2. 2つ目の読み取り値をパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-002","temp":28.5,"hum":42.8,"precip":3}'
   ```

   クエリを繰り返し、両方のイベントIDとそれぞれの値およびタイムスタンプを確認してください。返されたフィールド型を調べるには、クエリコマンドに`--raw`を追加します。注釈付きCSVで`temp`と`hum`は`double`、`precip`は`long`として識別されます。

   テストを繰り返す際は新しいイベントIDを使用してください。InfluxDBはポイントを計測名、タグセット、タイムスタンプで識別します。ここでの`event_id`はフィールドであり、同一のポイントを一意にしません。[重複ポイントの動作](https://docs.influxdata.com/influxdb/v2/reference/syntax/line-protocol/#duplicate-points)を参照してください。

   配信に失敗した場合はダッシュボードで`docs_influxdb_send`とそのシンク統計を確認してください。接続済みのコネクターや増加したマッチカウントは中間チェックです。バケットの一致結果がこのフローを確認します。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | 宛先の準備状況、`influxdb:8086`、共有Dockerネットワーク、バージョン選択、TLS設定。 |
| ルールがマッチしない | 正確なトピック`docs/influxdb`、ルールの有効状態、パブリッシュを受信するEMQXインスタンス。 |
| ルールはマッチするが書き込みに失敗する | `emqx_data`のトークン書き込み権限、組織名／バケット名、JSONペイロードフィールド、ラインプロトコルの型、シンクのエラー詳細。 |
| クエリ結果が空 | 同じ組織とバケットでクエリしているか、現在のイベントIDとテスト範囲の時間を指定しているか、非同期配信を考慮しているか。 |
| タイムスタンプが間違っている、またはフィールド型が不整合 | **millisecond**精度と`${timestamp}`をセットで使用。数値のJSON値を使い、`precip`の`i`サフィックスを維持。 |

## クリーンアップ

このチュートリアルのルールを削除し、次にシンク`docs_influxdb_sink`、最後にコネクター`docs_influxdb`をダッシュボードで削除してください。別の統合で使用されているコネクターは削除前に関連リソースを確認してください。

以下のコマンドは、このラボ用に作成したコンテナのデータベース、トークン、データを削除します。上記のコンテナに対してのみ実行してください。

```bash
docker stop docs-di-influxdb
docker rm -v docs-di-influxdb
unset INFLUX_DEMO_TOKEN
```

[ClickHouse](data-bridge-clickhouse.md)を続ける場合は`docs-di-emqx`と`docs-di-lab`を保持してください。すべての統合チュートリアルが終了したら、[HTTPチュートリアルの共有ラボクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## オプションと動作

### InfluxDBバージョン別コネクター設定

例はv2を使用しています。デプロイメントに合ったバージョンを選択し、対応するフィールドを設定してください。

| バージョン | 宛先 | 認証 |
| --- | --- | --- |
| v1 | **Database Name** | オプションの**Username**と**Password** |
| v2 | **Organization**と**Bucket** | バケットへの書き込み権限を持つ**Token** |
| v3 | **Database Name** | データベースへの書き込み権限を持つ**Token** |

InfluxDB CloudのHTTPSポート443を使用するエンドポイントでは、**Server Host**にポートを指定し、TLSを有効にしてください。

### CSVからのシンクフィールドインポート

JSONエディターの**Fields**テーブルで**Batch Setting**を使い、フィールドマッピングをインポートできます。

1. **Import Batch Setting**からCSVテンプレートをダウンロードします。
2. `Field`と`Value`列に記入します。両方とも定数または`${payload.temp}`のようなプレースホルダーを受け入れます。符号付き整数を書き込むには`${payload.precip}i`のようにします。符号なし整数は`u`を使います。CSVファイルは最大2048行のデータを含められます。任意の`Remarks`列はメモ用で、インポート時にスキップされます。
3. 完成したファイルをアップロードし、**Import**をクリックします。インポートされたマッピングを**Fields**テーブルで確認・調整してください。

### 配信の動作

シンクの**Advanced Settings**で**Batch Size**と**Batch Time**を使い、EMQXがバッファリングしたレコードを送信するタイミングを制御します。6.3.3のデフォルトは`100`レコードと`100ms`です。**Batch Size**を`1`に設定するとレコードを個別に送信します。デフォルトの**Request TTL**は`45s`です。非同期モードでは**Inflight Window**が応答待ちのリクエスト数を制限し、デフォルトは`100`です。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功したサンプル書き込みは、障害や再起動時の配信保証を確立するものではありません。

## 次のステップ

- [MQTTペイロードをClickHouseに保存](data-bridge-clickhouse.md)、統合ラボを再利用。
- [MQTTドキュメントをMongoDBに保存](data-bridge-mongodb.md)。
- [ルール出力の変換またはフィルター](rule-get-started.md)。
- [別の統合を選択](data-bridges.md)。
