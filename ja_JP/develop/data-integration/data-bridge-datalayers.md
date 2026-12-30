---
description: "InfluxDB Line Protocol を使用して MQTT の測定データを Datalayers に書き込みます。"
---

# MQTT データを Datalayers に送信する

InfluxDB Line Protocol を使用して MQTT の測定データを Datalayers に書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして転送先で確認します。

<a id="before-you-begin"></a>

## 前提条件

- 既存の EMQX Enterprise 環境と、コネクター、ルール、アクション（Sink）を作成できる Dashboard アカウント。
- **すべての EMQX ノード**から転送先へのネットワークアクセス。ポート、認証、TLS の要件も満たす必要があります。`127.0.0.1` は現在のプロセスまたはコンテナを指します。異なるコンテナにアクセスできるのは同じネットワーク名前空間を共有している場合のみです。
- MQTTX CLI などの MQTT クライアントと、以下のトピックにパブリッシュする権限。CLI の例ではポート `1883` の暗号化されていないローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLS のオプションを調整してください。
- テスト専用の転送先、または既存の転送先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 転送先を準備する

テストインスタンスが必要な場合は、[Datalayers の Docker インストールガイド](https://docs.datalayers.cn/datalayers/latest/getting-started/docker.html)に従ってください。サービスの準備ができたらコンテナ内でシェルを開き、Datalayers CLI にログインします。必要に応じてコンテナ名を変更し、テストアカウントのパスワードを使用してください。

```bash
docker exec -it datalayers bash
dlsql -u admin -p '<password>'
```

EMQX から HTTP エンドポイントにアクセスできる Datalayers 環境を使用します。Datalayers CLI を開き、データベース `mqtt` を作成します。

```sql
CREATE DATABASE mqtt;
```

この方法では HTTP ポート（この例では `8361`）で **InfluxDB Line Protocol** を使用します。メジャーメント用のテーブルを事前に作成する必要はありません。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. EMQX Dashboard で **Integration -> Connectors -> Create** を開きます。
2. **Datalayers** を選択し、コネクター名を `docs_datalayers` に設定します。
3. 接続設定を行います。

   | フィールド | この手順で使用する値 |
   | --- | --- |
   | Driver Type | `InfluxDB Line Protocol` |
   | Server Host | HTTP エンドポイント。例: `127.0.0.1:8361` |
   | Database Name | `mqtt` |
   | Username / Password | Datalayers の認証情報 |
   | TLS | エンドポイントの要件に合わせて設定 |

   **Arrow Flight SQL** は実験的な機能です。テスト環境で評価してください。このドライバーを選択した場合、**Enable Prepared Statements**（`enable_prepared`）はデフォルトで有効です。

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って対処してから再試行します。
5. テストが成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開き、ルール ID に `docs_datalayers_send` を使用します。
2. 次のルール SQL を入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Datalayers** を選択して新しいアクション（Sink）を作成します。名前を `docs_datalayers_sink` に設定し、上で作成したコネクターを選択します。
4. **InfluxDB Line Protocol** ドライバー用の Sink を選択します。**Line Protocol** を選択し、**Time Precision** を `millisecond` に設定します。以下のテンプレートを入力します。

   ```text
   devices,clientid=${clientid} temp=${payload.temp},hum=${payload.hum},precip=${payload.precip}i ${timestamp}
   ```

   このテンプレートでは、`devices` がメジャーメント（転送先のテーブル）、`clientid` がタグキー、`temp`、`hum`、`precip` がフィールドキーであり、最後の `${timestamp}` はミリ秒単位のタイムスタンプです。キーと値には定数またはルール出力を参照するプレースホルダーを使用できます。`${payload.precip}` の後の `i` によって値が符号付き整数として保存されます。Datalayers は InfluxDB v1 の Line Protocol 構文をサポートしています。[InfluxDB v1 Line Protocol のリファレンス](https://docs.influxdata.com/influxdb/v1/write_protocols/line_protocol_reference/)を参照してください。

5. Sink を作成し、ルールを保存します。ルールの Action Outputs に Sink が表示される必要があります。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="use-csv-to-batch-configure-fields"></a>

### CSV を使用してフィールドを一括設定する

**InfluxDB Line Protocol** Sink の **Data Format** が **JSON** の場合は CSV インポートを使用できます。JSON エディターで Measurement、Fields、Timestamp、Tags を設定します。フィールドのキーと値には定数またはプレースホルダーを使用できます。フィールド値には `${payload.precip}i` など Line Protocol の型を示すサフィックスを含めることもできます。

次の JSON エディターの設定により、上記の Line Protocol テンプレートと同じデータが生成されます。**Time Precision** は **millisecond** のままにします。

| セクション | 設定 |
| --- | --- |
| **Measurement** | `devices` |
| **Fields** | `temp` = `${payload.temp}`、`hum` = `${payload.hum}`、`precip` = `${payload.precip}i`。`i` サフィックスによって降水量は整数として保存されます。 |
| **Timestamp** | `${timestamp}` |
| **Tags** | `clientid` = `${clientid}` |

1. **Fields** テーブルで **Batch Settings** をクリックし、CSV テンプレートをダウンロードします。
2. **Field** と **Value** を入力します。**Remarks** には注記を入力できますが、インポート時にはスキップされます。CSV ファイルには最大 2048 行のデータを含めることができます。
3. ファイルをアップロードし、**Import** をクリックします。必要に応じて **Fields** テーブルにインポートされたキーと値のペアを確認し、編集します。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと確認

MQTT クライアントマシンから以下を実行します。`MQTT_HOST` はブローカーのアクセス可能なアドレスに設定し、必要に応じてリスナーの認証オプションや TLS オプションを追加します。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-001 -t t/1 -m '{"temp":"23.5","hum":"62","precip":2}'
```

Datalayers CLI で以下を実行します。

```sql
USE mqtt;
SELECT * FROM devices WHERE clientid = 'docs-datalayers-001';
```

テストクライアントのデータが `temp=23.5`、`hum=62`、`precip=2` であることを確認します。

テストを繰り返す場合は別のサンプル識別子やテスト値を使用し、以前の書き込み結果を新しい結果と取り違えないようにします。EMQX のルールと Sink の統計は失敗箇所の特定に役立ちます。完了したことは転送先の結果によって確認してください。

<a id="write-data-with-arrow-flight-sql"></a>

## Arrow Flight SQL を使用してデータを書き込む

Arrow Flight SQL ドライバーを使用して、事前に作成したテーブルにフィールドを書き込みます。この実験的な機能はテスト環境で評価してください。

<a id="arrow-flight-tls-requirements"></a>

### Arrow Flight の TLS 要件

EMQX 6.3.3 以降、Arrow Flight で TLS を有効にする場合は以下の要件を満たす必要があります。

- **TLS Verify** は有効のままにします。デフォルトは `verify_peer` です。Arrow Flight は `verify_none` を拒否します。
- デフォルトの CA 設定 `cacertfile = "system_default"` は `node.trusted_certs` で選択された CA 信頼ストアを使用します。その信頼ストアに発行元の CA 証明書が存在しない場合は、PEM 形式の CA 証明書を **CA Cert** に指定します。
- **Certificate Source** で **Enter Manually** を選択します。**TLS Cert** と **TLS Key** は空欄にします。Arrow Flight はクライアント証明書、クライアント鍵、管理対象の証明書バンドルに対応していません。
- サーバー名表示（SNI）は有効のままにします。証明書はコネクターのホスト名または明示的に設定した SNI 名と一致する必要があります。

これらの設定は Arrow Flight に適用されます。InfluxDB Line Protocol ドライバーの TLS の動作は従来どおりです。

<a id="add-an-arrow-flight-sql-sink"></a>

### Arrow Flight SQL Sink を追加する

データベース `mqtt` を再利用し、Arrow Flight SQL 用のルールと Sink を別途作成します。

1. Datalayers CLI で次の SQL を実行します。この例では保持期間を 14 日に設定します。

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

2. **Arrow Flight** ドライバーと対応する gRPC エンドポイント（この例ではポート `8360`）、データベース `mqtt` を指定して別の Datalayers コネクターを作成します。**Enable Prepared Statements** は有効のままにします。TLS については [Arrow Flight の TLS 要件](#arrow-flight-tls-requirements)に従ってください。
3. `SELECT * FROM "docs/datalayers/arrow"` を使用して別のルールを作成します。このトピックは Line Protocol のルールの `t/#` フィルターの対象外です。
4. Datalayers アクションを追加し、Arrow Flight コネクターを選択します。以下のように SQL テンプレートを設定します。プレースホルダーに引用符を付けず、末尾のセミコロンも省略します。各プレースホルダーはルールで選択されたフィールドを参照する必要があります。

   ```sql
   insert into t_mqtt_msg(time, msgid, sender, topic, qos, payload, arrived) values (${timestamp}, ${id}, ${clientid}, ${topic}, ${qos}, ${payload}, ${timestamp})
   ```

5. ルールを保存します。新しいターミナルを使用している場合は、[パブリッシュと確認](#publish-and-verify)と同様に `MQTT_HOST` を設定し、リスナーに必要な認証オプションや TLS オプションを追加します。テストメッセージをパブリッシュします。

   ```bash
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-datalayers-arrow-001 \
     -t docs/datalayers/arrow -m 'docs-datalayers-arrow-001'
   ```

6. Datalayers CLI で行をクエリします。

   ```sql
   USE mqtt;
   SELECT sender, topic, payload FROM t_mqtt_msg
   WHERE sender = 'docs-datalayers-arrow-001'
     AND payload = 'docs-datalayers-arrow-001';
   ```

   新しい行の `sender` と `payload` の両方に `docs-datalayers-arrow-001` が、`topic` に `docs/datalayers/arrow` が含まれていることを確認します。クエリが行を返さない場合は、少し待ってから再試行してください。テストを繰り返す場合は新しいクライアント ID とペイロードを使用し、クエリの両方のフィルターを更新してください。

別のデータベースに書き込むには、SQL テンプレートのテーブル名にデータベース名を指定します。コネクターは引き続き設定されたデータベースが存在することを確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストし、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュが対象のブローカーに届いたこと、ルールが有効であること、トピックフィルターと名前空間がこのクライアントを対象としていることを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sink のエラーを確認します。SQL で選択したフィールドとテンプレート変数、転送先のオブジェクト名、フィールド型、アカウント権限を比較します。 |
| 転送先固有の確認事項 | Line Protocol ドライバーと HTTP ポートの組み合わせを確認します。Arrow Flight SQL は異なるエンドポイントとテンプレートを使用します。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効にします。Sink を削除する前に未処理のリクエストと配信結果を確認します。コネクターは他のアクションや Source が使用していない場合にのみ削除します。転送先のレコードやオブジェクトは、このテスト専用に作成され、不要になった場合にのみ削除してください。ルールを削除しても、書き込み済みのデータは転送先から削除されません。

<a id="advanced-settings-and-delivery-behavior"></a>

## 詳細設定と配信動作

以下は EMQX 6.3 の Datalayers Sink の一般的な設定です。設定ファイルでは `resource_opts` に含まれます。

| 設定 | 設定キー | 6.3 のデフォルト | 説明 |
| --- | --- | --- | --- |
| Buffer Pool Size | `worker_pool_size` | `16` | 書き込みリクエストを処理するバッファーワーカー数。 |
| Request TTL | `request_ttl` | `45s` | バッファーへの登録からレスポンスの受信までの最大時間。 |
| Health Check Interval | `health_check_interval` | `15s` | ヘルスチェックの間隔。 |
| Max Buffer Queue Size | `max_buffer_bytes` | `256MB` | ワーカーごとにバッファリングできるデータの最大量。 |
| Batch Size | `batch_size` | `100` | 1 回の書き込みで送信する最大レコード数。`1` に設定すると個別に送信します。 |
| Query Mode | `query_mode` | `async` | 同期または非同期のリクエストを選択します。非同期モードではデータベースへの書き込みより先に MQTT 確認応答が行われる場合があります。 |
| Inflight Window | `inflight_window` | `100` | 非同期モードでレスポンス待ちとなるリクエストの最大数。 |

チューニングについては[バッチ処理](delivery.md#batching)、[バッファーと有効期限](delivery.md#buffers-and-expiry)、[同期リクエストと非同期リクエスト](delivery.md#synchronous-and-asynchronous-requests)を参照してください。

確認応答の範囲、リトライ、重複、バッファー、フォールバックの動作については[配信と障害処理](delivery.md)を参照してください。本番環境の設定はサンプルの成功だけで配信が保証されると判断せず、測定した要件に基づいて選択してください。
