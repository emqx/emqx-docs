---
description: "IoTDBツリーモデルに温度の読み取り値を1件書き込み、その時系列をクエリします。"
---

# Apache IoTDBへのMQTTデータ送信

IoTDBツリーモデルに温度の読み取り値を1件書き込み、その時系列をクエリします。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、送信先で確認します。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントがあること。
- **すべてのEMQXノード**から送信先へのネットワークアクセス（ポート、認証、TLS要件を含む）が可能であること。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別コンテナに到達します。
- MQTTクライアント（例：MQTTX CLI）と、以下で使用するトピックへのパブリッシュ権限があること。CLI例はポート`1883`の平文ローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト送信先、または既存送信先にテストデータを追加できる権限があること。データベースオブジェクトは管理者アカウントで作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 送信先の準備

RESTが有効なローカルIoTDB 2.0.5テストサーバーを起動するには、以下のコマンドを実行します。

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

ポート`18080`はRESTポートです。`curl -fsS http://127.0.0.1:18080/ping`を実行し、`"code": 200`のレスポンスが返るまで待ちます。ポート`6667`はIoTDBのRPCポートで、CLIからテスト用データベース作成に使用します。EMQXが別コンテナで動作する場合は、両コンテナを同じDockerネットワークに配置し、RESTエンドポイントに`http://docs-iotdb:18080`を使用してください。

RESTサービスが有効なIoTDBサーバー（`enable_rest_service=true`）を使用してください。この手順は**REST API**と**ツリーモデル**を利用します。[IoTDBツリーモデルのデータベース作成手順](https://iotdb.apache.org/UserGuide/latest/Basic-Concept/Operate-Metadata_apache.html#_1-1-create-database)に従い、`root.sg27`データベースを作成します。コネクターとシンクのSQL方言は**ツリーモデル**のままにしてください。例のRESTエンドポイントは、両プロセスがホストネットワークを共有している場合は`http://127.0.0.1:18080`です。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで、**Integration -> Connectors -> Create** に移動します。
2. **Apache IoTDB**を選択し、コネクター名を`docs_iotdb`とします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Driver | `REST API` |
   | IoTDB REST Service Base URL | RESTエンドポイント（ローカル例：`http://127.0.0.1:18080`） |
   | SQL Dialect | `Tree Model` |
   | IoTDB Version | インストール済みのIoTDBバージョンに合わせる |
   | Username / Password | IoTDBの認証情報 |
   | TLS | エンドポイントのTLS設定に合わせる |

4. **Test Connectivity**をクリックします。テストに失敗した場合は、[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら、**Create**をクリックします。**作成成功**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**状態であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_iotdb_send`とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "root/#"
   ```

3. **Add Action**をクリックし、**Apache IoTDB**を選択して新しいアクション（シンク）を作成します。名前を`docs_iotdb_sink`とし、上記で作成したコネクターを選択します。
4. **SQL Dialect**を**Tree Model**に設定し、**Device ID**を`root.sg27`にします。**Write Data**では、1行追加し、**Timestamp**に`now`、**Measurement**に`temp`、**Data Type**に`float`、**Value**に`${payload.value}`を設定します。この例では**Align Timeseries**は無効のままにします。

5. シンクを作成し、ルールを保存します。シンクがルールのアクション出力に表示されていることを確認してください。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST`をブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-iotdb-001 -t root/sg27 -m '{"value":"37.61","device_id":"root.sg27"}'
```

IoTDB CLIでサーバーに接続し、以下を実行します。

```sql
SELECT * FROM root.sg27;
```

新しい`root.sg27.temp`の読み取り値`37.61`が見つかるはずです。タイムスタンプはこのパブリッシュ時刻と一致します。繰り返す場合は異なる値を使用してください。

テストを繰り返す際は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、送信先の結果が完了確認となります。

## データが見つからない場合

| 症状 | チェック項目 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを確認し、選択されたSQLフィールドとテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 送信先固有のチェック | 両オブジェクトがツリーモデルを使用し、設定されたDevice IDが`root.sg27`であることを確認してください。RESTサービスと`payload.value`のマッピングもチェックしてください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストと配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。テスト用に作成した送信先のレコードやオブジェクトは不要になったら削除してください。ルールを削除しても、既に書き込まれた送信先データは削除されません。

## オプションと動作

この例は**REST API**を使用し、RESTサービスのベースURLを指定します。デプロイメントが**Thrift Protocol**を使用する場合は、**Server Host**にThriftサービスアドレスを入力してください。インストール済みのIoTDBバージョンを選択します。

**テーブルモデル**の場合は、先にデータベースとテーブルを作成し、コネクターとシンクで同じSQL方言を選択し、**Database Name**と**Table**を指定します。**ツリーモデル**では、固定の**Device ID**がメッセージやルールで指定された値を上書きします。**Align Timeseries**はデフォルトで無効です。有効にすると、整列された時系列グループで1つのタイムスタンプ列を共有します。

### CSVからのWrite Dataインポート

**Write Data**で**Batch Setting**を開き、選択したモデルのテンプレートをダウンロードします。**Measurement**、**Data Type**、**Value**を入力してください。サポートされる型は`boolean`、`int32`、`int64`、`float`、`double`、`text`です。テーブルモデルでは**Column Category**を`tag`、`field`、`attribute`に設定します。タグは文字列でなければなりません。**Timestamp**はプレースホルダー、`now`（ミリ秒）、`now_ms`（ミリ秒）、`now_us`（マイクロ秒）、`now_ns`（ナノ秒）をサポートします。空欄のタイムスタンプは現在時刻のミリ秒を使用します。CSVは1MB未満、最大2000行までにしてください。**Remarks**はインポート時に無視されます。ファイルをアップロードし、**Import**をクリックして**Write Data**の行を確認します。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、測定した要件に基づく本番構成を選択してください。
