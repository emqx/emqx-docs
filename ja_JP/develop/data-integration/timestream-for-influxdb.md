---
description: "MQTTの温度および湿度の読み取り値をTimestream for InfluxDBバケットに書き込みます。"
---

# MQTTデータをAmazon Timestream for InfluxDBに送信する

MQTTの温度および湿度の読み取り値をTimestream for InfluxDBバケットに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。EMQXはバージョン6.1以降でこの統合をサポートしています。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限。CLIの例ではポート`1883`のプレーンテキストローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存の宛先にテストデータを追加する権限。データベースオブジェクトは管理者権限で作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

プロビジョニング済みのAmazon Timestream for InfluxDB **v2**インスタンスを使用します。エンドポイント、ポート、組織、バケット、およびそのバケットに書き込み可能なトークンを取得してください。EMQXがインスタンスのセキュリティグループを通過できるようにします。プライベートインスタンスはVPC経由で到達可能にしてください。HTTPSエンドポイントのTLSを設定します。

### Amazon Timestream for InfluxDBの準備

EMQXがTimestream for InfluxDBインスタンスにデータを送信できるように、AWS上で以下の準備を行います。

::: tip 前提条件

Timestream for InfluxDBリソースの作成および管理権限を持つAWSアカウントを用意してください。

:::

#### Timestream for InfluxDB DBインスタンスの作成

1. AWSマネジメントコンソールにサインインし、[Amazon Timestream for InfluxDBコンソール](https://console.aws.amazon.com/timestream/)を開きます。

2. 右上のリージョン選択からDBインスタンスを作成したいAWSリージョンを選択します。

3. ナビゲーションペインで**InfluxDB Databases**を選択します。

4. **Create InfluxDB database**をクリックします。

5. **Engine settings**で、デプロイに使用するInfluxDBエンジンのバージョンを選択します。

   ::: tip 注意

   エンジンバージョンは後でEMQXコネクターに必要な認証情報の取得方法に影響します。ワークロードと統合要件に合ったバージョンを必ず選択してください。

   :::

6. 残りの設定（デプロイ設定、ストレージオプション、ネットワーキング、ログなど）を要件に従って完了します。各オプションの詳細は以下を参照してください：[Create an InfluxDB DB Instance](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html#timestream-for-influx-getting-started-creating-db-instance-step2)。

7. データベース作成後、インスタンス詳細ページを開き、AWS生成のエンドポイント（例：`c5vasdqn0b-3ksj4dla5nfjhi.timestream-influxdb.us-east-1.on.aws`）を取得します。EMQXコネクターの設定時に必要です。

#### ネットワークとセキュリティグループの設定

EMQXがTimestream for InfluxDBインスタンスに接続できるように、インスタンスのVPCセキュリティグループでEMQXがデプロイされているネットワークからポート8086へのTCP接続を許可してください。設定例は以下の通りです。

- **プロトコル**: TCP
- **ポート**: 8086（Timestream for InfluxDBが使用するInfluxDB APIポート）
- **送信元**: EMQXデプロイ環境のIPアドレス範囲またはセキュリティグループ

EMQXがTimestream for InfluxDBインスタンスと同じVPC内にある場合は、VPC内のプライベートネットワーク経路を通じて接続可能です。EMQXがAWS外で稼働している場合は、セキュリティグループがEMQXの外部ネットワークからの接続を許可していることを確認してください。また、EMQXからTimestreamエンドポイントへのHTTPS/TCP 8086トラフィックをブロックするアウトバウンドファイアウォールルールがないことも確認してください。

接続要件やセキュリティに関する詳細はAWSドキュメントを参照してください：[Connecting to an Amazon Timestream for InfluxDB DB instance](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-db-connecting.html)。

#### InfluxDBトークン、組織、バケットの取得

トークンおよび認証情報の取得方法は、Timestream for InfluxDBインスタンス作成時に選択した**InfluxDBエンジンバージョン**によって異なります。

##### InfluxDB v2 DBインスタンスのInflux UIへのアクセス

1. DBインスタンスのエンドポイントを使って**Influx UI**を開きます。

   ```
   https://<endpoint>:8086
   ```

   > DBインスタンスがパブリックアクセス不可の場合は、同じVPC内のホスト（バスチオンホストやSSMポートフォワーディング経由など）からInfluxUIにアクセスする必要があります。詳細は[AWSドキュメント](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html)を参照してください。

2. DBインスタンス作成時に設定したマスターユーザーの認証情報でログインします。

3. 対象バケットへの書き込み権限を持つパーソナルアクセストークンを生成または取得します。

   これがEMQXがTimestream for InfluxDBに認証するために使用するトークンです。

   ::: tip 注意

   新規作成したトークンは一度しか表示されません。必ずコピーして保存してください。

   :::

4. インスタンスで設定されている**Organization**と**Bucket**の値を確認します。EMQX設定時にこれらは正確に一致させる必要があります。

詳細はAWS公式ドキュメントを参照してください：[Access the InfluxDB UI](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html#timestream-for-influx-getting-started-creating-db-instance-step-3)。

##### **InfluxDB v3** DBインスタンスの認証トークン取得

InfluxDB v3ではInfluxDB UIからAPIトークンを発行しません。代わりに、DBインスタンス作成時にAWSが認証パラメータ（APIトークン含む）を**AWS Secrets Manager**に保存します。

1. TimestreamコンソールのDBクラスター詳細ページを開き、**Authentication properties Secret manager ARN**フィールドを確認します。

   このARNがEMQXが使用する認証情報を含むSecrets Managerのエントリを指します。

2. **AWS Secrets Manager**の**Secrets**で該当のシークレット名（例：`READONLY-InfluxDB-auth-parameters-<cluster-id>`）を検索します。

3. シークレットを開き、**Plaintext**ビューに切り替えて内容を取得します。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Amazon Timestream**を選択し、コネクター名を `docs_timestream_influxdb` とします。
3. 接続設定を構成します。

   | フィールド | このタスクでの値 |
   | --- | --- |
   | Server Host | Timestream for InfluxDBのエンドポイントとポート（例：`<endpoint>:8086`） |
   | Version of InfluxDB | この例では`v2`を選択。`v3`の場合はv3トークンとインスタンス作成時に指定したデータベース名を入力。 |
   | Token | v2は対象バケットへの書き込み権限を持つトークン。v3はAWS Secrets Managerから取得した`token`値。 |
   | Organization / Bucket | v2のみ。インスタンスの正確な値を使用。 |
   | Database Name | v3のみ。インスタンス作成時に指定したデータベース名を使用。 |
   | TLS | HTTPSエンドポイントの場合は有効化 |

4. **Test Connectivity**をクリックします。テストに失敗した場合は[接続テスト失敗時のトラブルシュート](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら**Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**状態であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDに `docs_timestream_influxdb_send` を入力します。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action**をクリックし、**Amazon Timestream**を選択して新しいアクション（シンク）を作成します。名前を `docs_timestream_influxdb_sink` とし、上記で作成したコネクターを選択します。
4. データフォーマットに**Line Protocol**を選択し、**Time Precision**を`millisecond`に設定、以下のテンプレートを入力します。`i`サフィックスは`precip`を整数として保存します。書き込みテンプレートの他の定義方法は[データフォーマットの設定](#configure-data-format)を参照してください。

   ```text
   sensor_data,device=${clientid},region=us-east temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまではオプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントマシンから以下を実行します。`MQTT_HOST`はブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timestream-influxdb-001 -t t/1 -m '{"temp":"36.5","hum":"70","precip":"12"}'
```

### InfluxDB v2への書き込み確認

InfluxDB v2 UIの**Data Explorer**を開きます。コネクターで設定したバケット、`sensor_data`メジャーメント、`device=docs-timestream-influxdb-001`を選択します。このテストを含む時間範囲を指定し、フィールド`temp=36.5`、`hum=70`、`precip=12`を確認してください。

テストを繰り返す場合は、古い結果と混同しないよう異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとシンクの統計情報は障害箇所の特定に役立ちますが、宛先での結果確認が完了の目安です。

### InfluxDB v3への書き込み確認

InfluxDB v3はデータ閲覧用UIを提供しません。InfluxDB v3 SQLクエリアPIを使って取り込んだデータを検証します。

インスタンスのv3クエリエンドポイントのホストとポートを使用してください。プライベートCAを使用している場合は`--cacert`で証明書を指定します。

```bash
curl -G "https://<v3-query-host>:<port>/api/v3/query_sql" \
  --header "Authorization: Bearer <your-token>" \
  --data-urlencode "db=<your-database-name>" \
  --data-urlencode "q=SELECT * FROM sensor_data" \
  --data-urlencode "format=jsonl"
```

期待される出力例：

```json
{"temp":36.5,"hum":70,"precip":12,"device":"docs-timestream-influxdb-001","region":"us-east"}
```

正常なレスポンスは挿入されたデータを**JSONL**形式で返します。

詳細なクエリ例はInfluxDBの[APIドキュメント](https://docs.influxdata.com/influxdb3/core/api/v3/#tag/Quick-start)を参照してください。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有のチェック | v2の場合は組織とバケットが正確か、トークンの権限、Data Explorerの時間範囲を確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使用されていなければコネクターも削除します。テスト用に作成した宛先のレコードやオブジェクトは不要になったら削除してください。ルールを削除しても既存の宛先データは削除されません。

## データフォーマットの設定

EMQXがTimestream for InfluxDBインスタンスに書き込む前にデータをシリアライズする方法として、**JSON**または**Line Protocol**のいずれかを選択します。

### JSONフォーマット

構造化された設定フィールドを好む場合は**JSON**フォーマットを使用します。EMQXが自動的にInfluxDBのLine Protocolに変換する構造化フィールドを定義する必要があります。

- **Measurement**: メジャーメント名を指定します。例：`sensor_data`

  プレースホルダーもサポートします。例：

  - `${topic}`
  - `${payload.measurement}`

- **Timestamp**: （任意）数値またはプレースホルダーのタイムスタンプ。省略するとEMQXのサーバー時刻が使用されます。

  例：

  - `${timestamp}`
  - `${payload.ts}`

- **Fields**: 各フィールドはキーと値のペアです。すべての値は変数またはプレースホルダーにできます。また[InfluxDB line protocol](https://docs.influxdata.com/influxdb/v2.5/reference/syntax/line-protocol/)に従って設定可能です。

  例：

  | キー   | 値                 |
  | ------ | ------------------ |
  | temp   | `${payload.temp}`   |
  | hum    | `${payload.hum}`    |
  | count  | `${payload.count}i` |

  > **バッチ設定:**
  > 数百フィールドの大規模なリストはCSVでインポート可能です。[バッチ設定](#batch-setting)を参照してください。

- **Tags**: タグは常に文字列で、インデックスや高速クエリに使用されます。

  例：

  | キー    | 値             |
  | ------- | -------------- |
  | device  | `${clientid}`  |
  | region  | `us-east`      |

### Line Protocol

最終的な書き込み構文を完全に制御したい場合はLine Protocolを使用します。**Write Syntax**欄に[InfluxDB line protocol](https://docs.influxdata.com/influxdb/v2.3/reference/syntax/line-protocol/)の構文でテンプレートを入力してください。

```
<measurement>[,<tag-key>=<tag-value>...] <field-key>=<field-value>[,<field-key>=<field-value>...] <timestamp>
```

例：

```bash
sensor_data,device=${clientid},region=us-east temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
```

**この例の説明:**

- `sensor_data`はメジャーメント名です。
- `device`と`region`はタグです。
- `temp`、`hum`、`precip`はフィールドです。
- `${timestamp}`はタイムスタンプで、実行時に置換されます。

::: tip

- InfluxDB 1.xまたは2.xに符号付き整数型の値を書き込む場合は、プレースホルダーの後に`i`を付けます。例：`${payload.int}i`。詳細は[InfluxDB 1.8で整数値を書き込む](https://docs.influxdata.com/influxdb/v1.8/write_protocols/line_protocol_reference/#write-the-field-value-1-as-an-integer-to-influxdb)を参照してください。
- 符号なし整数型の場合は`u`を付けます。例：`${payload.int}u`。詳細は同上を参照してください。

:::

### バッチ設定

InfluxDBのデータエントリは通常数百のフィールドを含むため、データフォーマットの設定は困難です。これを解決するために、EMQXはフィールドのバッチ設定機能を提供しています。

JSONでデータフォーマットを設定する際、CSVファイルからフィールドのキー・バリューをインポートできます。

1. **Fields**テーブルの**Batch Setting**ボタンをクリックし、**Import Batch Setting**ポップアップを開きます。

2. 指示に従い、まずバッチ設定テンプレートファイルをダウンロードし、テンプレートにフィールドのキー・バリューを記入します。テンプレートのデフォルト内容は以下の通りです。

   | Field  | Value              | 備考（任意）                                               |
   | ------ | ------------------ | ---------------------------------------------------------- |
   | temp   | ${payload.temp}    |                                                            |
   | hum    | ${payload.hum}     |                                                            |
   | precip | ${payload.precip}i | フィールド値に`i`を付けてInfluxDBに整数として保存することを示す。 |

   - **Field**: フィールドキー。定数または`${var}`形式のプレースホルダーをサポート。
   - **Value**: フィールド値。定数またはプレースホルダーをサポートし、line protocolに従い型識別子を付けられます。
   - **備考**: CSV内の注釈用で、EMQXへのインポートには影響しません。

   CSVファイルのバッチ設定データは2048行を超えないようにしてください。

3. 記入したテンプレートファイルを保存し、**Import Batch Setting**ポップアップにアップロードして**Import**をクリックし、バッチ設定を完了します。

4. インポート後、**Fields**設定テーブルでキー・バリューをさらに調整可能です。

## 高度な設定

シンクの**Advanced Settings**で以下のオプションを調整できます。設定ファイルでは`resource_opts`の下にあります。

| 設定項目 | 設定キー | デフォルト | 説明 |
| --- | --- | --- | --- |
| バッファプールサイズ | `worker_pool_size` | `16` | 書き込みをバッファリングするワーカー数 |
| リクエストTTL | `request_ttl` | `45s` | バッファに入ってからリクエストが有効な最大時間 |
| ヘルスチェック間隔 | `health_check_interval` | `15s` | チェック間の時間 |
| 最大バッファキューサイズ | `max_buffer_bytes` | `256MB` | ワーカーごとの最大バッファデータ量 |
| バッチサイズ | `batch_size` | `1` | バッチあたりの最大レコード数。`1`に設定すると個別送信 |
| クエリモード | `query_mode` | `async` | 同期（`sync`）または非同期（`async`）リクエスト |
| インフライトウィンドウ | `inflight_window` | `100` | 非同期モードでの最大未完了リクエスト数 |

同期・非同期リクエスト、バッファリング、リトライ、フォールバックアクションについては[配信と障害処理](delivery.md)を参照してください。
