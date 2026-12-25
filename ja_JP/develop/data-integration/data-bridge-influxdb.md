---
description: "MQTTの読み取り値をInfluxDB v2バケットに書き込みます。識別可能な2つの読み取り値をパブリッシュし、その値とタイムスタンプをクエリして配信を確認します。"
---

# MQTTデータをInfluxDBに送信する

MQTTの読み取り値をInfluxDB v2バケットに書き込みます。識別可能な2つの読み取り値をパブリッシュし、その値とタイムスタンプをクエリして配信を確認します。

**動作確認環境:** EMQX Enterprise 6.3.1、InfluxDB OSS 2.7.12、MQTTX CLI 1.13.0（macOS ARM64 Dockerホスト）。コネクター、シンク、ルールはダッシュボードで作成しました。2つの読み取り値がイベントID、フィールド値、型、ミリ秒単位のタイムスタンプが一致した状態でバケットに到達しました。

## はじめに

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは、InfluxDB OSS 2.7.12とEMQX Enterprise 6.3.1を使った使い捨てのローカルテスト環境を使用します。

共有Dockerネットワーク `emqx-integration-network` が既に存在し、EMQXコンテナ `emqx-integration` がその上で稼働している場合は、この共有テスト環境を再利用してください。そうでない場合は、HTTPチュートリアルの[共有テスト環境のセットアップ](data-bridge-webhook.md#before-you-begin)に従い、ここに戻ってきてください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。また、同じ環境を使って[MongoDB](data-bridge-mongodb.md)から続行することも可能です。

以下のデータベースは公開ホストポートを持ちません。EMQXは共有Dockerネットワーク経由でアクセスします。既存のデプロイメントでは、すべてのEMQXノードから到達可能なエンドポイント、バケットスコープのトークン、および必要なTLS設定を使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ローカルのInfluxDB v2インスタンスを作成するために、以下を実行してください：

```bash
docker run -d --name docs-di-influxdb --network emqx-integration-network --network-alias influxdb -e DOCKER_INFLUXDB_INIT_MODE=setup -e DOCKER_INFLUXDB_INIT_USERNAME=emqx -e DOCKER_INFLUXDB_INIT_PASSWORD=emqx-local-demo -e DOCKER_INFLUXDB_INIT_ADMIN_TOKEN=emqx-influx-local-demo-admin-token -e DOCKER_INFLUXDB_INIT_ORG=emqx -e DOCKER_INFLUXDB_INIT_BUCKET=emqx_data influxdb:2.7.12
docker exec docs-di-influxdb influx bucket list --org emqx --name emqx_data --token emqx-influx-local-demo-admin-token
```

初期化には数秒かかる場合があります。2つ目のコマンドを繰り返し実行し、`emqx_data`バケットがリストされるまで待ち、表示された**ID**をコピーしてください。上記のパスワードと管理者トークンは、この分離されたテスト環境用の公開例です。

このバケットの読み書きに限定した別のトークンを作成します。`BUCKET_ID`の両方をコピーしたIDに置き換えてください：

```bash
docker exec docs-di-influxdb influx auth create --org emqx --read-bucket BUCKET_ID --write-bucket BUCKET_ID --description docs-emqx-influxdb --token emqx-influx-local-demo-admin-token
```

返された**Token**をコネクターと検証クエリ用にコピーしてください。コネクターには管理者トークンを使わないでください。クエリコマンド用にコンピューター上で変数を設定します：

```bash
INFLUX_DEMO_TOKEN='paste-the-bucket-token-here'
```

本番環境では、コネクターには書き込み専用トークンを与え、クエリ用には別の読み取りトークンを使用してください。[InfluxDBのトークン権限](https://docs.influxdata.com/influxdb/v2/reference/cli/influx/auth/create/)を参照してください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. ダッシュボードの **Integration -> Connectors** を開きます。リストが空の場合は **InfluxDB** カードを選択します。既にコネクターがある場合は **Create -> InfluxDB -> Next** を選択し、以下を設定します：

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_influxdb` |
   | Server Host | `influxdb:8086` |
   | InfluxDBのバージョン | `v2` |
   | Token | 先ほど作成したバケットスコープのトークン |
   | Organization | `emqx` |
   | Bucket | `emqx_data` |
   | TLSを有効化 | 本テスト環境ではオフ |

2. **Test Connectivity** を選択し、続いて **Create** を押します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_influxdb` が接続済みであることを確認してください。後述の宛先クエリで、このトークンが指定バケットに書き込み可能であることが確認できます。

ここで `127.0.0.1:8086` を使わないでください。EMQXコンテナ内では自身のネットワーク名前空間を指すためです。ホスト名 `influxdb` は `emqx-integration-network` 上の宛先コンテナに解決されます。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. ダッシュボードの **Integration -> Rules -> Create** を開きます。**ID** に `docs_influxdb_send` を設定し、SQLを以下に置き換えます：

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/influxdb"
   ```

2. **Add Action** を選択します。**Type of Action** を **InfluxDB** に設定し、**Action** は **Create Action** のままにして以下を設定します：

   | 設定項目 | 値 |
   | --- | --- |
   | Name | `docs_influxdb_sink` |
   | Connectors | `docs_influxdb` |
   | Data Format | **Line Protocol** |
   | Time Precision | **millisecond** |

   **Write Syntax** を以下のラインプロトコルテンプレートに置き換えます：

   ```text
   mqtt_readings,clientid=${clientid} event_id="${payload.event_id}",temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   `event_id` は文字列フィールド、`temp` と `hum` は浮動小数点フィールドです。`i` サフィックスは `precip` を符号付き整数にします。`${timestamp}` はMQTTメッセージのミリ秒単位タイムスタンプです。以降の読み取り値でも同じフィールド型を維持してください。

   **Advanced Settings** で **Batch Size** を `1` に設定し、他の設定は変更せずにします。アクションフォームで **Create** を選択し、`docs_influxdb_sink` が **Action Outputs** に表示されていることを確認し、メインのルールページで **Save** を押します。シンクを作成しただけではルールは保存されません。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. コンピューター上で以下を実行します：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-001","temp":27.5,"hum":41.8,"precip":2}'
   docker exec docs-di-influxdb influx query --org emqx --token "$INFLUX_DEMO_TOKEN" 'from(bucket: "emqx_data") |> range(start: -1h) |> filter(fn: (r) => r._measurement == "mqtt_readings" and r.clientid == "docs-influxdb-pub") |> pivot(rowKey: ["_time"], columnKey: ["_field"], valueColumn: "_value") |> filter(fn: (r) => r.event_id == "influx-001" or r.event_id == "influx-002") |> keep(columns: ["_time", "clientid", "event_id", "temp", "hum", "precip"])'
   ```

   結果に `influx-001`、`temp=27.5`、`hum=41.8`、`precip=2`、および最近の `_time` が含まれている必要があります。書き込みはデフォルトで非同期です。結果が空の場合は数秒待ってクエリを繰り返してください。

2. 2つ目の読み取り値をパブリッシュします：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-002","temp":28.5,"hum":42.8,"precip":3}'
   ```

   クエリを繰り返し、両方のイベントIDとそれぞれの値およびタイムスタンプを確認してください。返されたフィールド型を調べるには、クエリコマンドに `--raw` を追加します。注釈付きCSVで `temp` と `hum` は `double`、`precip` は `long` と識別されます。

   テストを繰り返す際は新しいイベントIDを使用してください。InfluxDBはポイントを計測名、タグセット、タイムスタンプで識別します。ここでの `event_id` はフィールドであり、同一のポイントを一意にするものではありません。[重複ポイントの動作](https://docs.influxdata.com/influxdb/v2/reference/syntax/line-protocol/#duplicate-points)を参照してください。

   配信に失敗した場合はダッシュボードで `docs_influxdb_send` とそのシンク統計を確認してください。接続済みのコネクターや増加したマッチカウントは中間チェックであり、バケットの結果がこのフローを確定します。

## データが見つからない場合

| 症状 | 確認すべき事項 |
| --- | --- |
| コネクターが切断されている | 宛先の準備状況、`influxdb:8086`、共有Dockerネットワーク、バージョン選択、TLS設定。 |
| ルールがマッチしない | 正確なトピック `docs/influxdb`、ルールの有効状態、パブリッシュを受信しているEMQXインスタンス。 |
| ルールはマッチするが書き込みに失敗する | `emqx_data` のトークン書き込み権限、組織名／バケット名、JSONペイロードフィールド、ラインプロトコルの型、シンクのエラー詳細。 |
| クエリが空 | 同じ組織とバケットをクエリしているか、現在のイベントIDとテストをカバーする時間範囲を指定しているか、非同期配信を許容しているか。 |
| タイムスタンプが間違っている、またはフィールド型が不整合 | **millisecond** 精度と `${timestamp}` をセットで使用。数値JSON値を使い、`precip` の `i` サフィックスを維持。 |

## クリーンアップ

このチュートリアルのルールを削除し、次にシンク `docs_influxdb_sink`、最後にコネクター `docs_influxdb` をダッシュボードで削除してください。別のインテグレーションで使用されているコネクターを削除する前に関連リソースを確認してください。

以下のコマンドはテスト用データベース、そのトークン、およびデータを削除します。上記で作成したコンテナに対してのみ実行してください：

```bash
docker stop docs-di-influxdb
docker rm -v docs-di-influxdb
unset INFLUX_DEMO_TOKEN
```

[ClickHouse](data-bridge-clickhouse.md)を続ける場合は、`emqx-integration` と `emqx-integration-network` を保持してください。すべてのインテグレーションチュートリアルが完了したら、HTTPチュートリアルの[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## オプションと動作

### InfluxDBバージョン別コネクター設定

例はv2を使用しています。デプロイメントに合わせたバージョンを選択し、対応するフィールドを設定してください。

| バージョン | 宛先 | 認証 |
| --- | --- | --- |
| v1 | **Database Name** | 任意の **Username** と **Password** |
| v2 | **Organization** と **Bucket** | バケットへの書き込み権限を持つ **Token** |
| v3 | **Database Name** | データベースへの書き込み権限を持つ **Token** |

InfluxDB CloudのHTTPSポート443を使うエンドポイントでは、**Server Host** にポートを指定し、TLSを有効にしてください。

### CSVからシンクフィールドをインポート

JSONエディターの**Fields**テーブルで**Batch Setting**を使い、フィールドマッピングをインポートできます。

1. **Import Batch Setting** からCSVテンプレートをダウンロードします。
2. `Field` と `Value` 列を記入します。どちらも定数または `${payload.temp}` のようなプレースホルダーを受け入れます。符号付き整数を書き込むには `${payload.precip}i` のようにします。符号なし整数は `u` を使用します。CSVファイルは最大2048行のデータを含められます。任意の `Remarks` 列はメモ用で、インポート時に無視されます。
3. 完成したファイルをアップロードし、**Import** をクリックします。インポートされたマッピングを **Fields** テーブルで確認・調整してください。

### 配信動作

シンクの**Advanced Settings**で**Batch Size**と**Batch Time**を使い、EMQXがバッファリングしたレコードを送信するタイミングを制御します。6.3.3のデフォルトは100レコードと100msです。**Batch Size**を1に設定するとレコードを個別に送信します。デフォルトの**Request TTL**は45秒です。非同期モードでは**Inflight Window**が応答待ちリクエスト数を制限し、デフォルトは100です。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功した書き込みサンプルは、障害や再起動時の配信保証を確立するものではありません。

## 次のステップ

- [MQTTペイロードをClickHouseに保存する](data-bridge-clickhouse.md)、共有テスト環境を再利用します。
- [MQTTドキュメントをMongoDBに保存する](data-bridge-mongodb.md)。
- [ルール出力の変換やフィルタリング](rule-get-started.md)。
- [他のインテグレーションを選択する](data-bridges.md)。
