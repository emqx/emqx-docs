---
description: "InfluxDB Line Protocolを使用してMQTTの読み取り値をDatalayersに書き込みます。"
---

# MQTTデータをDatalayersに送信する

InfluxDB Line Protocolを使用してMQTTの読み取り値をDatalayersに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限。CLIの例はポート`1883`のプレーンテキストローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存の宛先にテストデータを追加する権限。データベースオブジェクトは管理者アカウントで作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

テストインスタンスが必要な場合は、[Datalayers Dockerインストールガイド](https://docs.datalayers.cn/datalayers/latest/getting-started/docker.html)に従ってください。サービスが起動したら、コンテナ内のシェルを開き、Datalayers CLIにサインインします。必要に応じてコンテナ名を変更し、テストアカウントのパスワードを使用してください。

```bash
docker exec -it datalayers bash
dlsql -u admin -p '<password>'
```

EMQXからHTTPエンドポイントが利用可能なDatalayersデプロイメントを使用し、Datalayers CLIでデータベース`mqtt`を作成します。

```sql
CREATE DATABASE mqtt;
```

この方法はHTTPポート（例では`8361`）の**InfluxDB Line Protocol**を使用し、計測テーブルを事前に作成する必要はありません。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Datalayers**を選択し、コネクター名を`docs_datalayers`にします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Driver Type | `InfluxDB Line Protocol` |
   | Server Host | HTTPエンドポイント（例：`127.0.0.1:8361`） |
   | Database Name | `mqtt` |
   | Username / Password | Datalayersの認証情報 |
   | TLS | エンドポイントの要件に合わせる |

   **Arrow Flight SQL**は実験的機能です。テスト環境で評価してください。このドライバーを選択すると、**Enable Prepared Statements**（`enable_prepared`）はデフォルトで有効になります。

4. **Test Connectivity**をクリックします。テストが失敗した場合は、[接続テスト失敗時のトラブルシュート](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら、**Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_datalayers_send`にします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action**をクリックし、**Datalayers**を選択して新しいアクション（シンク）を作成します。名前を`docs_datalayers_sink`にし、上で作成したコネクターを選択します。
4. **InfluxDB Line Protocol**ドライバーのシンクを選択します。**Line Protocol**を選び、**Time Precision**を`millisecond`に設定します。以下のテンプレートを入力します。

   ```text
   devices,clientid=${clientid} temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   このテンプレートでは、`devices`が計測（宛先テーブル）、`clientid`がタグキー、`temp`、`hum`、`precip`がフィールドキー、最後の`${timestamp}`がミリ秒単位のタイムスタンプです。キーと値は定数またはルール出力を参照するプレースホルダーを使用できます。`${payload.precip}`の後の`i`は符号付き整数として保存することを示します。DatalayersはInfluxDB v1のラインプロトコル構文を受け入れます。[InfluxDB v1ラインプロトコルリファレンス](https://docs.influxdata.com/influxdb/v1/write_protocols/line_protocol_reference/)を参照してください。

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

### CSVを使ったフィールドの一括設定

CSVインポートは、**InfluxDB Line Protocol**シンクで**Data Format**を**JSON**に設定した場合に利用可能です。JSONエディターでMeasurement、Fields、Timestamp、Tagsを設定します。フィールドキーと値は定数またはプレースホルダーを使用できます。フィールド値には`${payload.precip}i`のようなラインプロトコルの型サフィックスも含められます。

これらのJSONエディター設定は上記のラインプロトコルテンプレートと同じデータを生成します。**Time Precision**は`millisecond`のままにしてください。

| セクション | 設定内容 |
| --- | --- |
| **Measurement** | `devices` |
| **Fields** | `temp` = `${payload.temp}`、`hum` = `${payload.hum}`、`precip` = `${payload.precip}i`。`i`サフィックスは降水量を整数として保存します。 |
| **Timestamp** | `${timestamp}` |
| **Tags** | `clientid` = `${clientid}` |

1. **Fields**テーブルで**Batch Settings**をクリックし、CSVテンプレートをダウンロードします。
2. **Field**と**Value**を入力します。**Remarks**はメモ用でインポート時に無視されます。CSVファイルは最大2048行のデータを含められます。
3. ファイルをアップロードし、**Import**をクリックします。必要に応じてインポートされたキー・バリューのペアを**Fields**テーブルで確認・編集してください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST`をブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-001 -t t/1 -m '{"temp":"23.5","hum":"62","precip":2}'
```

Datalayers CLIで以下を実行します。

```sql
USE mqtt;
SELECT * FROM devices WHERE clientid = 'docs-datalayers-001';
```

テストクライアントの`temp=23.5`、`hum=62`、`precip=2`を確認してください。

テストを繰り返す場合は、古い結果と混同しないように異なるサンプルマーカーまたはテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## Arrow Flight SQLでのデータ書き込み

Arrow Flight SQLドライバーを使用して、事前に作成したテーブルにフィールドを挿入します。この機能は実験的ですのでテスト環境で評価してください。

### Arrow Flight TLS要件

EMQX 6.3.3以降、Arrow FlightでTLSを有効にする場合：

- **TLS Verify**は有効のままにしてください。デフォルトは`verify_peer`です。`verify_none`はArrow Flightで拒否されます。
- デフォルトのCA設定`cacertfile = "system_default"`は`node.trusted_certs`で選択されたCAトラストストアを使用します。発行元PEM CA証明書がトラストストアにない場合は、**CA Cert**に提供してください。
- **Certificate Source**は**Enter Manually**を選択し、**TLS Cert**と**TLS Key**は空のままにします。Arrow Flightはクライアント証明書、クライアントキー、管理された証明書バンドルをサポートしません。
- サーバー名表示（SNI）は有効のままにしてください。証明書はコネクターのホスト名または明示的に設定されたSNI名と一致する必要があります。

これらの設定はArrow Flightに適用され、InfluxDB Line ProtocolドライバーのTLS動作は変更ありません。

### Arrow Flight SQLシンクの追加

`mqtt`データベースを再利用し、Arrow Flight SQL用に別のルールとシンクを作成します。

1. Datalayers CLIで以下のSQLを実行します。例では保持期間を14日に設定しています。

   ```sql
   CREATE TABLE IF NOT EXISTS `t_mqtt_msg` (
       time TIMESTAMP(3) NOT NULL,
       msgid STRING NOT NULL,
       sender STRING NOT NULL,
       topic STRING NOT NULL,
       qos INT8 NOT NULL,
       payload STRING,
       arrived TIMESTAMP(3) NOT NULL,
       timestamp key(time)
   ) PARTITION BY HASH (msgid, sender) PARTITIONS 1
   ENGINE = TimeSeries WITH (ttl = '14d');
   ```

2. **Arrow Flight**ドライバーのDatalayersコネクターを作成し、gRPCエンドポイント（例：ポート`8360`）とデータベース`mqtt`を設定します。**Enable Prepared Statements**は有効のままにし、TLSは[Arrow Flight TLS要件](#arrow-flight-tls-requirements)に従ってください。
3. ルールを別に作成し、`SELECT * FROM "docs/datalayers/arrow"`を使用します。このトピックはLine Protocolルールの`t/#`フィルター外です。
4. Datalayersアクションを追加し、Arrow Flightコネクターを選択します。SQLテンプレートを以下のように設定します。プレースホルダーは引用符で囲まず、末尾のセミコロンは省略してください。各プレースホルダーはルールで選択されたフィールドを参照する必要があります。

   ```sql
   insert into t_mqtt_msg(time, msgid, sender, topic, qos, payload, arrived) values (${timestamp}, ${id}, ${clientid}, ${topic}, ${qos}, ${payload}, ${timestamp})
   ```

5. ルールを保存します。新しいターミナルを使用している場合は、[パブリッシュと検証](#publish-and-verify)のように`MQTT_HOST`を設定し、リスナーの認証やTLSオプションを追加してください。テストメッセージをパブリッシュします。

   ```bash
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-arrow-001 \
     -t docs/datalayers/arrow -m 'docs-datalayers-arrow-001'
   ```

6. Datalayers CLIで行をクエリします。

   ```sql
   USE mqtt;
   SELECT sender, topic, payload FROM t_mqtt_msg
   WHERE sender = 'docs-datalayers-arrow-001'
     AND payload = 'docs-datalayers-arrow-001';
   ```

   `sender`と`payload`に`docs-datalayers-arrow-001`、`topic`に`docs/datalayers/arrow`が含まれる新しい行を確認してください。クエリが行を返さない場合は少し待って再試行してください。テストを繰り返す場合は新しいクライアントIDとペイロードを使用し、両方のクエリフィルターを更新してください。

異なるデータベースに書き込む場合は、SQLテンプレートでテーブル名を修飾してください。コネクターは設定されたデータベースの存在を引き続き確認します。

## データが見つからない場合

| 症状 | チェックポイント |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含むか確認してください。 |
| ルールはマッチするが書き込みが失敗する | シンクのエラーを調査し、選択されたSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有のチェック | Line ProtocolドライバーとHTTPポートが一致しているか。Arrow Flight SQLは異なるエンドポイントとテンプレートを使用します。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストと配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成され、不要になった場合のみ削除してください。ルールを削除しても既存の宛先データは削除されません。

## 高度な設定と配信動作

以下はEMQX 6.3における一般的なDatalayersシンク設定です。設定ファイルでは`resource_opts`の下にあります。

| 設定項目 | 設定キー | 6.3デフォルト | 制御内容 |
| --- | --- | --- | --- |
| バッファプールサイズ | `worker_pool_size` | `16` | 書き込みリクエストを処理するバッファワーカー数 |
| リクエストTTL | `request_ttl` | `45s` | バッファに入ってから応答を受け取るまでの最大時間 |
| ヘルスチェック間隔 | `health_check_interval` | `15s` | ヘルスチェックの間隔時間 |
| 最大バッファキューサイズ | `max_buffer_bytes` | `256MB` | ワーカーごとの最大バッファデータ量 |
| バッチサイズ | `batch_size` | `100` | 1回の書き込みで送信する最大レコード数。`1`に設定するとレコードを個別送信します。 |
| クエリモード | `query_mode` | `async` | 同期または非同期リクエストを選択。非同期モードではMQTTのアックがデータベース書き込みに先行する場合があります。 |
| インフライトウィンドウ | `inflight_window` | `100` | 非同期モードで応答待ち可能な最大リクエスト数 |

チューニングについては[バッチ処理](delivery.md#batching)、[バッファと有効期限](delivery.md#buffers-and-expiry)、[同期・非同期リクエスト](delivery.md#synchronous-and-asynchronous-requests)を参照してください。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照し、成功例を配信保証とせず、実測要件に基づく本番設定を選択してください。
