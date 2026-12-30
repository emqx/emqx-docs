---
description: "MQTT の測定データを InfluxDB v2 バケットに書き込みます。識別可能な 2 件の測定データをパブリッシュし、値とタイムスタンプをクエリして配信を確認します。"
---

# MQTT データを InfluxDB に送信する

MQTT の測定データを InfluxDB v2 バケットに書き込みます。識別可能な 2 件の測定データをパブリッシュし、値とタイムスタンプをクエリして配信を確認します。

**検証済みの環境:** macOS ARM64 の Docker ホスト上の EMQX Enterprise 6.3.1、InfluxDB OSS 2.7.12、MQTTX CLI 1.13.0。コネクター、Sink、ルールは Dashboard で作成しました。2 件の測定データがバケットに到達し、イベント ID、フィールド値、型、ミリ秒単位のタイムスタンプが一致しました。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、EMQX Dashboard へのアクセスが必要です。このチュートリアルでは、一時的なローカルテスト環境で InfluxDB OSS 2.7.12 と EMQX Enterprise 6.3.1 を使用します。

共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用します。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。[MongoDB](data-bridge-mongodb.md) のチュートリアルで使用した環境も再利用できます。

以下のデータベースはホストポートを公開しません。EMQX は共有 Docker ネットワーク経由でアクセスします。既存の環境を使用する場合は、すべての EMQX ノードからアクセス可能なエンドポイント、対象バケットにスコープを限定したトークン、必要な TLS 設定を使用してください。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 転送先を準備する

手元のコンピューターで以下を実行し、ローカルの InfluxDB v2 インスタンスを作成します。

```bash
docker run -d --name docs-di-influxdb --network emqx-integration-network --network-alias influxdb -e DOCKER_INFLUXDB_INIT_MODE=setup -e DOCKER_INFLUXDB_INIT_USERNAME=emqx -e DOCKER_INFLUXDB_INIT_PASSWORD=emqx-local-demo -e DOCKER_INFLUXDB_INIT_ADMIN_TOKEN=emqx-influx-local-demo-admin-token -e DOCKER_INFLUXDB_INIT_ORG=emqx -e DOCKER_INFLUXDB_INIT_BUCKET=emqx_data influxdb:2.7.12
docker exec docs-di-influxdb influx bucket list --org emqx --name emqx_data --token emqx-influx-local-demo-admin-token
```

初期化に数秒かかる場合があります。`emqx_data` バケットが表示されるまで 2 つ目のコマンドを繰り返し、表示された **ID** をコピーします。上記のパスワードと管理者トークンは、この独立したテスト環境用に公開されたサンプルです。

対象バケットへの読み取りおよび書き込みに限定した別のトークンを作成します。2 か所の `BUCKET_ID` をコピーした ID に置き換えてください。

```bash
docker exec docs-di-influxdb influx auth create --org emqx --read-bucket BUCKET_ID --write-bucket BUCKET_ID --description docs-emqx-influxdb --token emqx-influx-local-demo-admin-token
```

返された **Token** をコネクターと確認用クエリで使用するためにコピーします。コネクターに管理者トークンを使用しないでください。手元のコンピューターで以下のクエリコマンド用の変数を設定します。

```bash
INFLUX_DEMO_TOKEN='paste-the-bucket-token-here'
```

本番環境ではコネクターに書き込み専用トークンを割り当て、クエリには別の読み取り用トークンを使用します。[InfluxDB トークンの権限](https://docs.influxdata.com/influxdb/v2/reference/cli/influx/auth/create/)を参照してください。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. **Integration -> Connectors** を開きます。一覧が空の場合は **InfluxDB** カードを選択します。既存のコネクターがある場合は **Create -> InfluxDB -> Next** を選択し、以下のように設定します。

   | 設定 | 値 |
   | --- | --- |
   | Connector Name | `docs_influxdb` |
   | Server Host | `influxdb:8086` |
   | Version of InfluxDB | `v2` |
   | Token | 上記で作成した対象バケット専用のトークン |
   | Organization | `emqx` |
   | Bucket | `emqx_data` |
   | Enable TLS | このテスト環境では無効 |

2. **Test Connectivity** を選択し、続いて **Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_influxdb` が接続済みであることを確認します。対象のバケットにトークンで書き込めることは後で転送先へのクエリで確認します。

ここでは `127.0.0.1:8086` を使用しないでください。EMQX コンテナ内では EMQX 自体のネットワーク名前空間を指します。ホスト名 `influxdb` は `emqx-integration-network` 上の転送先コンテナに解決されます。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開きます。**ID** を `docs_influxdb_send` に設定し、SQL を以下に置き換えます。

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/influxdb"
   ```

2. **Add Action** を選択します。**Type of Action** を **InfluxDB**、**Action** は **Create Action** のままにし、次のように設定します。

   | 設定 | 値 |
   | --- | --- |
   | Name | `docs_influxdb_sink` |
   | Connectors | `docs_influxdb` |
   | Data Format | **Line Protocol** |
   | Time Precision | **millisecond** |

   **Write Syntax** を次の Line Protocol テンプレートに置き換えます。

   ```text
   mqtt_readings,clientid=${clientid} event_id="${payload.event_id}",temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   `event_id` は文字列フィールド、`temp` と `hum` は浮動小数点フィールドです。`i` サフィックスによって `precip` が符号付き整数になります。`${timestamp}` は MQTT メッセージのミリ秒単位のタイムスタンプです。後続の測定データでも同じフィールド型を使用してください。

   この初回テストでは、**Advanced Settings** で **Batch Size** を `1` に設定し、その他の設定は変更しません。アクションフォームで **Create** を選択し、**Action Outputs** に `docs_influxdb_sink` が表示されていることを確認してから、ルールのメインページで **Save** を選択します。Sink の作成だけではルールは保存されません。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと確認

1. 手元のコンピューターで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-001","temp":27.5,"hum":41.8,"precip":2}'
   docker exec docs-di-influxdb influx query --org emqx --token "$INFLUX_DEMO_TOKEN" 'from(bucket: "emqx_data") |> range(start: -1h) |> filter(fn: (r) => r._measurement == "mqtt_readings" and r.clientid == "docs-influxdb-pub") |> pivot(rowKey: ["_time"], columnKey: ["_field"], valueColumn: "_value") |> filter(fn: (r) => r.event_id == "influx-001" or r.event_id == "influx-002") |> keep(columns: ["_time", "clientid", "event_id", "temp", "hum", "precip"])'
   ```

   結果には `influx-001`、`temp=27.5`、`hum=41.8`、`precip=2` および直近の `_time` が含まれる必要があります。書き込みはデフォルトで非同期のため、結果が空の場合は数秒待ってからクエリを再実行します。

2. 2 件目の測定データをパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-influxdb-pub -t docs/influxdb -m '{"event_id":"influx-002","temp":28.5,"hum":42.8,"precip":3}'
   ```

   クエリを再実行します。両方のイベント ID と対応する値、タイムスタンプを確認してください。返されたフィールド型を調べるにはクエリコマンドに `--raw` を追加します。アノテーション付き CSV では `temp` と `hum` が `double`、`precip` が `long` と表示されます。

   このテストを繰り返す場合は新しいイベント ID を使用します。InfluxDB はメジャーメント、タグセット、タイムスタンプによってポイントを識別します。ここでは `event_id` はフィールドであるため、それ以外が同一のポイントを一意に識別するものではありません。[重複ポイントの動作](https://docs.influxdata.com/influxdb/v2/reference/syntax/line-protocol/#duplicate-points)を参照してください。

   配信に失敗する場合は、Dashboard で `docs_influxdb_send` とその Sink の統計を確認します。コネクターの接続済み状態やマッチ数の増加は中間段階の確認であり、バケットの結果が一致することでこのフローの完了を確認できます。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | 転送先の準備状態、`influxdb:8086`、共有 Docker ネットワーク、バージョンの選択、TLS 設定。 |
| ルールがマッチしない | トピックが正確に `docs/influxdb` であること、ルールが有効になっていること、パブリッシュを受信する EMQX インスタンス。 |
| ルールはマッチするが書き込みに失敗する | `emqx_data` に対するトークンの書き込み権限、組織とバケット名、JSON ペイロードのフィールド、Line Protocol の型、Sink のエラーの詳細。 |
| クエリの結果が空 | 同じ組織とバケットをクエリし、現在のイベント ID とテストを含む時間範囲を使用してください。非同期配信の待ち時間も考慮します。 |
| タイムスタンプが正しくない、またはフィールド型が競合する | **millisecond** の精度と `${timestamp}` を組み合わせて使用してください。JSON では数値を使用し、`precip` の `i` サフィックスを保持します。 |

<a id="clean-up"></a>

## クリーンアップ

Dashboard でこのチュートリアルのルール、Sink `docs_influxdb_sink`、コネクター `docs_influxdb` の順に削除します。他のデータ統合で使用されるコネクターを削除する前に関連リソースを確認してください。

以下のコマンドはテスト用データベース、そのトークン、データを削除します。上記で作成したコンテナのみを対象として実行してください。

```bash
docker stop docs-di-influxdb
docker rm -v docs-di-influxdb
unset INFLUX_DEMO_TOKEN
```

[ClickHouse](data-bridge-clickhouse.md) に進む場合は、`emqx-integration` と `emqx-integration-network` を保持します。すべてのデータ統合チュートリアルが終了したら、[HTTP チュートリアルの共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していない HTTP 固有のリソースはスキップします。

<a id="options-and-behavior"></a>

## 設定オプションと動作

<a id="connector-settings-by-influxdb-version"></a>

### InfluxDB バージョン別のコネクター設定

この例では v2 を使用しています。環境に対応するバージョンを選択し、該当するフィールドを設定します。

| バージョン | 転送先 | 認証 |
| --- | --- | --- |
| v1 | **Database Name** | 任意の **Username** と **Password** |
| v2 | **Organization** と **Bucket** | バケットへの書き込み権限を持つ **Token** |
| v3 | **Database Name** | データベースへの書き込み権限を持つ **Token** |

ポート 443 で HTTPS を使用する InfluxDB Cloud エンドポイントの場合は、**Server Host** にポートを指定し、TLS を有効にします。

<a id="import-sink-fields-from-csv"></a>

### CSV から Sink のフィールドをインポートする

JSON エディターで **Fields** テーブルの **Batch Setting** を使用してフィールドマッピングをインポートします。

1. **Import Batch Setting** から CSV テンプレートをダウンロードします。
2. `Field` 列と `Value` 列を入力します。どちらも定数や `${payload.temp}` などのプレースホルダーを使用できます。符号付き整数を書き込むには `${payload.precip}i` などの値を使用します。符号なし整数には `u` を使用します。各 CSV ファイルには最大 2048 行のデータを含めることができます。任意の `Remarks` 列は注記用で、インポート時にはスキップされます。
3. 入力済みファイルをアップロードし、**Import** をクリックします。**Fields** テーブルでインポートしたマッピングを確認し、調整します。

<a id="delivery-behavior"></a>

### 配信動作

Sink の **Advanced Settings** で **Batch Size** と **Batch Time** を使用して、EMQX がバッファリングされたレコードを送信するタイミングを制御します。6.3.3 のデフォルト値は `100` レコードと `100ms` です。レコードを個別に送信するには **Batch Size** を `1` に設定します。**Request TTL** のデフォルト値は `45s` です。非同期モードでは **Inflight Window** がレスポンス待ちのリクエスト数を制限します。デフォルト値は `100` です。

確認応答の範囲、リトライ、重複、バッファー、フォールバックの動作については[配信と障害処理](delivery.md)を参照してください。サンプルの書き込みが成功しても、障害や再起動時の配信が保証されるわけではありません。

<a id="next-steps"></a>

## 次のステップ

- テスト環境を再利用して [MQTT ペイロードを ClickHouse に保存する](data-bridge-clickhouse.md)。
- [MQTT ドキュメントを MongoDB に保存する](data-bridge-mongodb.md)。
- [ルール出力を変換またはフィルタリングする](rule-get-started.md)。
- [別のデータ統合を選択する](data-bridges.md)。
