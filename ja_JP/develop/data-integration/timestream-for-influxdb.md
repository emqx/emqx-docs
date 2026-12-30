---
description: "MQTT の温度と湿度の測定値を Timestream for InfluxDB のバケットに書き込みます。"
---

# MQTT データを Amazon Timestream for InfluxDB に送信する

MQTT の温度と湿度の測定値を Timestream for InfluxDB のバケットに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして送信先で確認します。

<a id="before-you-begin"></a>

## 前提条件

- 既存の EMQX Enterprise デプロイメントと、コネクター、ルール、アクション (Sink) を作成できるダッシュボードアカウント。このデータ統合は EMQX 6.1 以降でサポートされています。
- **すべてのEMQXノード**から送信先へのネットワークアクセスが可能で、ポート、認証、TLSの要件を満たしていること。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有する場合に限られます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックにパブリッシュする権限。CLIの例ではポート `1883` の平文ローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

プロビジョニング済みの Amazon Timestream for InfluxDB **v2** インスタンスを使用します。エンドポイント、ポート、組織、バケット、そのバケットに書き込めるトークンを取得します。インスタンスのセキュリティグループで EMQX からのアクセスを許可します。プライベートインスタンスには VPC 経由でアクセスする必要があります。HTTPS エンドポイントに対して TLS を設定します。

<a id="prepare-amazon-timestream-for-influxdb"></a>

### Amazon Timestream for InfluxDB の準備

EMQX が Timestream for InfluxDB インスタンスにデータを送信できるように、AWS で以下の準備手順を実行します。

::: tip 前提条件

Timestream for InfluxDB のリソースを作成および管理する権限を持つ AWS アカウントを用意してください。

:::

<a id="create-a-timestream-for-influxdb-db-instance"></a>

#### Timestream for InfluxDB の DB インスタンスを作成する

1. AWS Management Console にサインインし、[Amazon Timestream for InfluxDB コンソール](https://console.aws.amazon.com/timestream/)を開きます。

2. 右上で DB インスタンスを作成する AWS リージョンを選択します。

3. ナビゲーションペインで **InfluxDB Databases** を選択します。

4. **Create InfluxDB database** をクリックします。

5. **Engine settings** でデプロイメントに使用する InfluxDB エンジンのバージョンを選択します。

   ::: tip 注

   エンジンのバージョンによって、後で EMQX コネクターに必要な認証情報を取得する方法が異なります。ワークロードとデータ統合の要件に適合するバージョンを選択してください。

   :::



6. 要件に応じて残りの設定 (デプロイメント設定、ストレージオプション、ネットワーク、ログなど) を完了します。各オプションの詳細については [InfluxDB DB インスタンスの作成](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html#timestream-for-influx-getting-started-creating-db-instance-step2)を参照してください。

7. データベースの作成後、インスタンスの詳細ページを開いて、AWS が生成したエンドポイント (例: `c5vasdqn0b-3ksj4dla5nfjhi.timestream-influxdb.us-east-1.on.aws`) を取得します。このエンドポイントは EMQX コネクターの設定に必要です。

<a id="configure-network-and-security-groups"></a>

#### ネットワークとセキュリティグループを設定する

EMQX が Timestream for InfluxDB インスタンスに接続できるように、インスタンスの VPC セキュリティグループを設定し、EMQX がデプロイされているネットワークからポート 8086 への TCP のインバウンド接続を許可します。以下の設定を使用します。

- **Protocol**: TCP
- **Port**: 8086 (Timestream for InfluxDB が使用する InfluxDB API ポート)
- **Source**: EMQX のデプロイメント環境に対応する IP アドレス範囲またはセキュリティグループ。

EMQX が Timestream for InfluxDB インスタンスと同じ VPC にデプロイされている場合は、VPC 内で定義されたプライベートネットワーク経路を使用して接続できます。EMQX が AWS の外部で動作する場合は、セキュリティグループが EMQX の外部ネットワークからの接続を許可していることを確認します。また、EMQX から Timestream エンドポイントへの HTTPS/TCP 8086 トラフィックを環境のアウトバウンドファイアウォールルールがブロックしていないことを確認してください。

接続要件とセキュリティ上の考慮事項の詳細は、AWS ドキュメントの [Amazon Timestream for InfluxDB DB インスタンスへの接続](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-db-connecting.html)を参照してください。

<a id="obtain-influxdb-token-organization-and-bucket"></a>

#### InfluxDB のトークン、組織、バケットを取得する

トークンと認証情報の取得方法は、Timestream for InfluxDB インスタンスの作成時に選択した **InfluxDB エンジンのバージョン**によって異なります。

<a id="access-influx-ui-for-influxdb-v2-db-instance"></a>

##### InfluxDB v2 DB インスタンスの Influx UI にアクセスする

1. DB インスタンスのエンドポイントを使用して **Influx UI** を開きます。

   ```
   https://<endpoint>:8086
   ```

   > DB インスタンスがパブリックアクセス可能でない場合は、同じ VPC 内のホストから InfluxUI にアクセスする必要があります (踏み台ホストや SSM ポートフォワーディングなど)。詳細は [AWS ドキュメント](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html)を参照してください。

2. DB インスタンスとともに作成されたマスターユーザーの認証情報を使用してログインします。

3. 対象バケットへの書き込み権限を持つパーソナルアクセストークンを生成または取得します。

   このトークンを EMQX が Timestream for InfluxDB との認証に使用します。

   ::: tip 注

   新しく作成したトークンは 1 回のみ表示されます。必ずコピーして保存してください。

   :::

4. インスタンスに設定された **Organization** と **Bucket** の値を確認します。EMQX の設定時にはこれらの値が完全に一致する必要があります。

詳細な手順は AWS 公式ドキュメントの [InfluxDB UI へのアクセス](https://docs.aws.amazon.com/timestream/latest/developerguide/timestream-for-influx-getting-started-creating-db-instance.html#timestream-for-influx-getting-started-creating-db-instance-step-3)を参照してください。

<a id="retrieve-authentication-token-for-influxdb-v3-db-instances"></a>

##### **InfluxDB v3** DB インスタンスの認証トークンを取得する

InfluxDB v3 は InfluxDB UI から API トークンを発行しません。代わりに、DB インスタンスが作成されると、AWS は API トークンを含む認証パラメーターを **AWS Secrets Manager** に保存します。

1. Timestream コンソールで DB クラスターの詳細ページを開き、**Authentication properties Secret manager ARN** というフィールドを探します。

   この ARN は EMQX が使用する認証情報を含む Secrets Manager エントリーを指します。

2. **AWS Secrets Manager** -> **Secrets** に移動し、表示されているシークレット名 (例: `READONLY-InfluxDB-auth-parameters-<cluster-id>`) を検索します。

3. シークレットを開き、**Plaintext** ビューに切り替えて内容を取得します。


<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Amazon Timestream** を選択し、コネクター名を `docs_timestream_influxdb` に設定します。
3. 接続設定を入力します。

   | フィールド | この手順での値 |
   | --- | --- |
   | Server Host | Timestream for InfluxDB のエンドポイントとポート。例: `<endpoint>:8086` |
   | Version of InfluxDB | この例では `v2` を選択します。`v3` の場合は v3 のトークンとインスタンス作成時に指定したデータベース名を入力します。 |
   | Token | v2 の場合は対象バケットへの書き込み権限を持つトークンを使用します。v3 の場合は AWS Secrets Manager の `token` 値を使用します。 |
   | Organization / Bucket | v2 のみ。インスタンスの値と完全に一致する値を使用します。 |
   | Database Name | v3 のみ。インスタンス作成時に指定したデータベース名を使用します。 |
   | TLS | HTTPS エンドポイントの場合は有効にします |

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テストが失敗した場合のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルール ID を `docs_timestream_influxdb_send` に設定します。
2. 次のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Amazon Timestream** を選択して新しいアクション (Sink) を作成します。名前を `docs_timestream_influxdb_sink` に設定し、先ほど作成したコネクターを選択します。
4. データ形式に **Line Protocol** を選択し、**Time Precision** を `millisecond` に設定して以下のテンプレートを入力します。サフィックス `i` は `precip` を整数として保存します。書き込みテンプレートの他の定義方法については[データ形式の設定](#configure-data-format)を参照してください。

   ```text
   sensor_data,device=${clientid},region=us-east temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

5. Sinkを作成し、ルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認してください。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントが稼働するマシンから次のコマンドを実行します。`MQTT_HOST` にアクセス可能なブローカーアドレスを設定し、必要に応じてリスナーの認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timestream-influxdb-001 -t t/1 -m '{"temp":"36.5","hum":"70","precip":"12"}'
```

<a id="verify-writes-to-influxdb-v2"></a>

### InfluxDB v2 への書き込みを確認する

InfluxDB v2 の UI で **Data Explorer** を開きます。コネクターに設定したバケット、メジャーメント `sensor_data`、`device=docs-timestream-influxdb-001` を選択します。今回のテストを含む時間範囲を使用します。フィールド `temp=36.5`、`hum=70`、`precip=12` を確認してください。

テストを繰り返す場合は、新しい書き込みを以前の結果と取り違えないように異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとSinkの統計は障害箇所の特定に役立ちますが、完了の確認は送信先の結果に基づいて行います。

<a id="verify-writes-to-influxdb-v3"></a>

### InfluxDB v3 への書き込みを確認する

InfluxDB v3 ではデータの閲覧に UI を使用しません。InfluxDB v3 の SQL Query API を使用して取り込まれたデータを確認します。

インスタンスの v3 クエリエンドポイントのホストとポートを使用します。プライベート CA を使用している場合は、`--cacert` で証明書を指定します。

```bash
curl -G "https://<v3-query-host>:<port>/api/v3/query_sql" \
  --header "Authorization: Bearer <your-token>" \
  --data-urlencode "db=<your-database-name>" \
  --data-urlencode "q=SELECT * FROM sensor_data" \
  --data-urlencode "format=jsonl"
```

期待される出力には以下が含まれます。

```json
{"temp":36.5,"hum":70,"precip":12,"device":"docs-timestream-influxdb-001","region":"us-east"}
```

正常なレスポンスでは挿入されたデータが **JSONL** 形式で返されます。

その他のクエリ例は InfluxDB の [API ドキュメント](https://docs.influxdata.com/influxdb3/core/api/v3/#tag/Quick-start)を参照してください。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを含むことを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラーを確認し、SQLで選択したフィールドをテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限と照合します。 |
| 送信先固有の確認事項 | v2 であること、組織名とバケット名が完全に一致すること、トークンの権限、Data Explorer の時間範囲を確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。不要になったテストルールを無効化します。Sinkを削除する前に処理待ちリクエストと配信結果を確認し、他のアクションまたはSourceが使用していない場合に限りコネクターを削除してください。送信先のレコードやオブジェクトは、このテストで作成したもので、不要になった場合にのみ削除します。ルールを削除しても、送信先に既に書き込まれたデータは削除されません。


<a id="configure-data-format"></a>

## データ形式を設定する

Timestream for InfluxDB インスタンスへ書き込む前の EMQX のデータシリアライズ方法として、**Data Format** に `JSON` または `Line Protocol` を選択します。

<a id="json-format"></a>

### JSON 形式

構造化された設定フィールドを使用したい場合は **JSON** 形式を使用します。EMQX が InfluxDB のラインプロトコルに自動変換する構造化フィールドを定義する必要があります。

- **Measurement**: メジャーメント名を指定します。例: `sensor_data`。

  以下のようなプレースホルダーもサポートされます。

  - `${topic}`
  - `${payload.measurement}`

- **Timestamp**: (任意) 数値またはプレースホルダーのタイムスタンプ。省略すると EMQX はサーバー時刻を使用します。

  例:

  - `${timestamp}`
  - `${payload.ts}`

- **Fields**: 各フィールドはキーと値のペアです。すべてのキーと値に変数やプレースホルダーを使用できます。また、[InfluxDB ラインプロトコル](https://docs.influxdata.com/influxdb/v2.5/reference/syntax/line-protocol/)に従って設定することもできます。

  例:

  | キー | 値 |
  | ----- | ------------------- |
  | temp  | `${payload.temp}`   |
  | hum   | `${payload.hum}`    |
  | count | `${payload.count}i` |

  > **一括設定:**
  > フィールドが数百個あるような場合は CSV からインポートできます。[一括設定](#batch-setting)を参照してください。

- **Tags**: タグは常に文字列であり、インデックス作成や高速クエリに使用されます。

  例:

  | キー | 値 |
  | ------ | ------------- |
  | device | `${clientid}` |
  | region | `us-east`     |

<a id="line-protocol"></a>

### ラインプロトコル

最終的な書き込み構文を完全に制御したい場合はラインプロトコルを使用します。[InfluxDB ラインプロトコル](https://docs.influxdata.com/influxdb/v2.3/reference/syntax/line-protocol/)の構文に従い、**Write Syntax** ボックスにテンプレートを入力します。

```
<measurement>[,<tag-key>=<tag-value>...] <field-key>=<field-value>[,<field-key>=<field-value>...] <timestamp>
```

例:

```bash
sensor_data,device=${clientid},region=us-east temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
```

**この例では以下のようになります。**

- `sensor_data` はメジャーメントを表します。
- `device` と `region` はタグを表します。
- `temp`、`hum`、`precip` はフィールドを表します。
- `${timestamp}` はタイムスタンプを表し、実行時に置き換えられます。

::: tip

- InfluxDB 1.x または 2.x に符号付き整数型の値を書き込むには、`${payload.int}i` のように、プレースホルダーの後に型識別子 `i` を追加します。[InfluxDB 1.8 への整数値の書き込み](https://docs.influxdata.com/influxdb/v1.8/write_protocols/line_protocol_reference/#write-the-field-value-1-as-an-integer-to-influxdb)も参照してください。
- InfluxDB 1.x または 2.x に符号なし整数型の値を書き込むには、`${payload.int}u` のように、プレースホルダーの後に型識別子 `u` を追加します。[InfluxDB 1.8 への整数値の書き込み](https://docs.influxdata.com/influxdb/v1.8/write_protocols/line_protocol_reference/#write-the-field-value-1-as-an-integer-to-influxdb)も参照してください。

:::

<a id="batch-setting"></a>

### 一括設定

InfluxDB のデータエントリーには一般的に数百のフィールドが含まれるため、データ形式の設定は困難になることがあります。このため、EMQX はフィールドの一括設定機能を提供しています。

JSON を使用してデータ形式を設定する場合、一括設定機能により CSV ファイルからフィールドのキーと値のペアをインポートできます。

1. **Fields** テーブルの **Batch Setting** ボタンをクリックして **Import Batch Setting** ポップアップを開きます。

2. 指示に従って、まず一括設定テンプレートファイルをダウンロードし、テンプレートファイルに Fields のキーと値のペアを入力します。デフォルトのテンプレートファイルの内容は以下のとおりです。

   | Field | Value | Remarks (任意) |
   | ------ | ------------------ | ------------------------------------------------------------ |
   | temp   | ${payload.temp}    |                                                              |
   | hum    | ${payload.hum}     |                                                              |
   | precip | ${payload.precip}i | フィールド値に i を付けて InfluxDB に数値を整数として保存するよう指定します。 |

   - **Field**: フィールドキー。定数または ${var} 形式のプレースホルダーをサポートします。
   - **Value**: フィールド値。定数またはプレースホルダーをサポートし、ラインプロトコルに従って型識別子を追加できます。
   - **Remarks**: CSV ファイル内の注記専用であり、EMQX にインポートすることはできません。

   一括設定用 CSV ファイルのデータは 2048 行を超えないようにしてください。

3. 入力済みのテンプレートファイルを保存して **Import Batch Setting** ポップアップにアップロードし、**Import** をクリックして一括設定を完了します。

4. インポート後は **Fields** 設定テーブルでフィールドのキーと値のペアをさらに調整できます。

<a id="advanced-configurations"></a>

## 詳細設定

Sink の **Advanced Settings** で以下のオプションを調整します。設定ファイルでは `resource_opts` の下にあります。

| 設定 | 設定キー | デフォルト | 制御対象 |
| --- | --- | --- | --- |
| Buffer Pool Size | `worker_pool_size` | `16` | 書き込みをバッファリングするワーカー数。 |
| Request TTL | `request_ttl` | `45s` | リクエストがバッファに入ってからの最大有効期間。 |
| Health Check Interval | `health_check_interval` | `15s` | チェック間隔。 |
| Max Buffer Queue Size | `max_buffer_bytes` | `256MB` | ワーカーごとの最大バッファ容量。 |
| Batch Size | `batch_size` | `1` | バッチあたりの最大レコード数。レコードを個別に送信するには `1` に設定します。 |
| Query Mode | `query_mode` | `async` | 同期 (`sync`) または非同期 (`async`) リクエスト。 |
| Inflight Window | `inflight_window` | `100` | 非同期モードでの未完了リクエストの最大数。 |

同期および非同期リクエスト、バッファリング、再試行、フォールバックアクションについては [配信と障害処理](delivery.md)を参照してください。
