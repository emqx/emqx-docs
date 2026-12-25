---
description: "IoTDB の Tree Model に温度測定値を 1 件書き込み、その時系列データをクエリします。"
---

# MQTT データを Apache IoTDB に送信する

IoTDB の Tree Model に温度測定値を 1 件書き込み、その時系列データをクエリします。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして送信先で確認します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から送信先へのネットワークアクセスが可能で、ポート、認証、TLSの要件を満たしていること。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有する場合に限られます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックにパブリッシュする権限。CLIの例ではポート `1883` の平文ローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

REST を有効にしたローカルの IoTDB 2.0.5 テストサーバーを起動するには、以下のコマンドを実行します。

```bash
docker run -d --name docs-iotdb --hostname docs-iotdb \
  -p 127.0.0.1:18080:18080 -p 127.0.0.1:6667:6667 \
  -e enable_rest_service=true \
  -e cn_internal_address=docs-iotdb \
  -e cn_internal_port=10710 \
  -e cn_consensus_port=10720 \
  -e cn_seed_config_node=docs-iotdb:10710 \
  -e dn_rpc_address=docs-iotdb \
  -e dn_internal_address=docs-iotdb \
  -e dn_rpc_port=6667 \
  -e dn_mpp_data_exchange_port=10740 \
  -e dn_schema_region_consensus_port=10750 \
  -e dn_data_region_consensus_port=10760 \
  -e dn_seed_config_node=docs-iotdb:10710 \
  apache/iotdb:2.0.5-standalone
```

ポート `18080` は REST ポートです。`curl -fsS http://127.0.0.1:18080/ping` を実行し、`"code": 200` を含むレスポンスを待ちます。ポート `6667` は IoTDB の RPC ポートで、CLI ではこのポートを使用してテスト用データベースを作成できます。EMQX が別のコンテナで実行されている場合は、両方のコンテナを同じ Docker ネットワークに配置し、REST エンドポイントとして `http://docs-iotdb:18080` を使用します。

REST サービスが有効な IoTDB サーバー (`enable_rest_service=true`) を使用します。この手順では **REST API** と **Tree Model** を使用します。[IoTDB Tree Model のデータベース作成手順](https://iotdb.apache.org/UserGuide/latest/Basic-Concept/Operate-Metadata_apache.html#_1-1-create-database)に従って `root.sg27` データベースを作成します。コネクターと Sink の SQL 方言は **Tree Model** に設定したままにします。両方のプロセスがホストネットワークを共有する場合の REST エンドポイントの例は `http://127.0.0.1:18080` です。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Apache IoTDB** を選択し、コネクター名を `docs_iotdb` に設定します。
3. 接続設定を入力します。

   | フィールド | この手順での値 |
   | --- | --- |
   | Driver | `REST API` |
   | IoTDB REST Service Base URL | REST エンドポイント。ローカルの例は `http://127.0.0.1:18080` |
   | SQL Dialect | `Tree Model` |
   | IoTDB Version | インストールした IoTDB のバージョン |
   | Username / Password | IoTDB の認証情報 |
   | TLS | エンドポイントの TLS 設定に合わせます |

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テストが失敗した場合のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルール ID を `docs_iotdb_send` に設定します。
2. 次のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "root/#"
   ```

3. **Add Action** をクリックして **Apache IoTDB** を選択し、新しいアクション (Sink) を作成します。名前を `docs_iotdb_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Dialect** を **Tree Model**、**Device ID** を `root.sg27` に設定します。**Write Data** に 1 行追加し、**Timestamp** を `now`、**Measurement** を `temp`、**Data Type** を `float`、**Value** を `${payload.value}` に設定します。この例では **Align Timeseries** を無効のままにします。

5. Sinkを作成し、ルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認してください。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントが稼働するマシンから次のコマンドを実行します。`MQTT_HOST` にアクセス可能なブローカーアドレスを設定し、必要に応じてリスナーの認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-iotdb-001 -t root/sg27 -m '{"value":"37.61","device_id":"root.sg27"}'
```

サーバーに接続した IoTDB CLI で以下を実行します。

```sql
SELECT * FROM root.sg27;
```

値が `37.61` の新しい `root.sg27.temp` の測定値を探します。タイムスタンプを今回のパブリッシュと照合します。繰り返しテストする場合は毎回異なる値を使用してください。

テストを繰り返す場合は、新しい書き込みを以前の結果と取り違えないように異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとSinkの統計は障害箇所の特定に役立ちますが、完了の確認は送信先の結果に基づいて行います。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを含むことを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラーを確認し、SQLで選択したフィールドをテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限と照合します。 |
| 送信先固有の確認事項 | 両方の設定で Tree Model が使用され、Device ID が `root.sg27` になっていることを確認します。REST サービスと payload.value のマッピングを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。不要になったテストルールを無効化します。Sinkを削除する前に処理待ちリクエストと配信結果を確認し、他のアクションまたはSourceが使用していない場合に限りコネクターを削除してください。送信先のレコードやオブジェクトは、このテストで作成したもので、不要になった場合にのみ削除します。ルールを削除しても、送信先に既に書き込まれたデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

この例では **REST API** を使用し、REST サービスのベース URL を指定します。デプロイメントで **Thrift Protocol** を使用している場合は、**Server Host** に Thrift サービスのアドレスを入力します。インストールした IoTDB のバージョンを選択します。

**Table Model** の場合は、先にデータベースとテーブルを作成し、コネクターと Sink で同じ SQL 方言を選択して、**Database Name** と **Table** を指定します。**Tree Model** の場合、固定の **Device ID** はメッセージやルールから提供される値を上書きします。**Align Timeseries** はデフォルトで無効です。有効にすると、整列された時系列データのグループで 1 つのタイムスタンプ列を共有できます。

<a id="import-write-data-from-csv"></a>

### CSV から書き込みデータをインポートする

**Write Data** で **Batch Setting** を開き、選択したモデルのテンプレートをダウンロードします。**Measurement**、**Data Type**、**Value** を入力します。サポートされる型は `boolean`、`int32`、`int64`、`float`、`double`、`text` です。Table Model では **Column Category** を `tag`、`field`、`attribute` のいずれかに設定します。タグは文字列である必要があります。**Timestamp** はプレースホルダーと、ミリ秒の `now` または `now_ms`、マイクロ秒の `now_us`、ナノ秒の `now_ns` をサポートします。タイムスタンプが空の場合は現在時刻をミリ秒単位で使用します。CSV は 1 MB 未満とし、データ行は最大 2000 行にしてください。インポート時に **Remarks** はスキップされます。ファイルをアップロードして **Import** をクリックし、**Write Data** 内の行を確認します。

アックの境界、再試行、重複、バッファー、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。サンプル手順が成功したからといって配信が保証されるわけではありません。本番環境の設定は測定した要件に基づいて選択してください。
