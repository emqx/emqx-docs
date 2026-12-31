---
description: "MQTTの測定データをAlibaba Cloud Tablestoreの時系列テーブルに書き込みます。"
---

# MQTTデータをTablestoreに送信する

MQTTの測定データをAlibaba Cloud Tablestoreの時系列テーブルに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュしてから、送信先で確認します。

<a id="before-you-begin"></a>

## はじめる前に

- 既存のEMQX Enterprise環境と、コネクター、ルール、およびアクション（Sink）を作成できるDashboardアカウント。
- **すべてのEMQXノード** から送信先にアクセスできるネットワーク環境（ポート、認証、TLSの要件を含む）。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナには同じネットワークネームスペースを共有している場合にのみアクセスできます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限。CLIの例ではポート `1883` の暗号化されていないローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、およびTLSオプションを変更してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。データベースオブジェクトは管理者アカウントで作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

TablestoreのコンソールでTimeSeriesモデルのインスタンスを作成します。**Instance Management** で該当インスタンスの **Instance Details** を開き、**Time Series Tables** の **Create Time Series Table** をクリックし、`timeseries_demo_with_data` を作成します。インスタンスのエンドポイントと名前を取得し、書き込みとクエリの権限を持つ認証情報を使用します。**Query Data** で時系列を手動で追加することも、最初の書き込み時にTablestoreで自動作成することもできます。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQX Dashboardで **Integration -> Connectors -> Create** に移動します。
2. **Tablestore** を選択し、コネクターの名前を `docs_tablestore` とします。
3. 接続設定を行います。

   | フィールド | このタスクで使用する値 |
   | --- | --- |
   | Endpoint | TablestoreのアクセスURL |
   | Instance Name | Tablestoreのインスタンス識別子 |
   | Access Key ID / Access Key Secret | 対象テーブルへのアクセス権限を持つ認証情報 |
   | Storage Model Type | `TimeSeries` |
   | Probe Table Name | 任意。EMQXがアクセスできる既存の時系列テーブルの名前を指定します。ヘルスチェック時に、EMQXは指定したテーブルのメタデータを取得します。`probe_table_name` を省略すると、すべての時系列テーブルの一覧を取得します。テーブル数の多いインスタンスでは、テーブルを指定するとヘルスチェックの負荷を軽減できます。 |

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を実施してから再試行してください。
5. テストが成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

TablestoreのエンドポイントはデフォルトでHTTPSを使用します。EMQX 6.3.3以降は、必要に応じて **Enable TLS** でTLS設定をカスタマイズできます。サーバー証明書の検証はデフォルトで有効です。エンドポイントがプライベートCAを使用する場合は、発行元CAを指定してください。[外部リソースへのアクセスのためのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDを `docs_tablestore_send` とします。
2. 次のルールSQLを入力します。

   ```sql
   SELECT
     payload.table AS table,
     payload.measurement AS measurement,
     payload.column_name AS column_name,
     payload.value AS value
   FROM "t/#"
   ```

3. **Add Action** をクリックして **Tablestore** を選択し、新しいアクション（Sink）を作成します。名前を `docs_tablestore_sink` とし、上記で作成したコネクターを選択します。
4. **Data Source** にこのフローの固定識別子を、**Table Name** に `${table}` を、**Measurement** に `${measurement}` を、**Timestamp** に `NOW` を設定します。タグ `location=office1` と `device=sensor1` を追加します。**Fields** で **Column** に `${column_name}`、**Message value** に `${value}` を指定し、**Is Int** を有効、**Is Binary** を無効にします。ストレージモデルにはTimeSeriesを使用します。

5. Sinkを作成してからルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認します。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントのマシンから次のコマンドを実行します。`MQTT_HOST` に到達可能なブローカーのアドレスを設定し、必要に応じてリスナーの認証/TLSオプションを追加します。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-tablestore-001 -t t/1 -m '{"table":"timeseries_demo_with_data","measurement":"docs-tablestore-001","column_name":"cc","value":1}'
```

Tablestoreのコンソールで時系列テーブルを開き、タグ `location=office1`、`device=sensor1` を指定して **Metric Name** が `docs-tablestore-001` のデータを検索します。クエリの時間範囲に現在時刻を含めます。カラム `cc` の値が `1` であることを確認します。

繰り返しテストを行う際は、過去の結果を新しい書き込みと誤認しないように、異なるサンプルマーカーまたはテスト値を使用してください。EMQXではルールとSinkの統計情報が障害箇所の特定に役立ちますが、完了の判定には送信先の結果を使用します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュされたメッセージが当該ブローカーに届いていること、ルールが有効であること、トピックフィルターとネームスペースが当該クライアントに対応していることを確認します。 |
| ルールがマッチするが書き込みに失敗する | Sinkのエラーを確認します。SQLで選択したフィールドとテンプレート変数、送信先のオブジェクト名、フィールド型、およびアカウントの権限を照合します。 |
| 送信先固有の確認 | 選択されたトップレベルのエイリアス、TimeSeriesテーブル、整数フラグ、および現在時刻を含むクエリの時間範囲を確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。テストルールが不要になったら無効にします。Sinkを削除する前に保留中のリクエストと配信結果を確認し、他のアクションやSourceが使用していない場合にのみコネクターを削除します。送信先のレコードやオブジェクトは、このテストのために作成されたもので、かつ不要になった場合にのみ削除してください。ルールを削除しても、送信先に書き込み済みのデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

**Table Name**、**Measurement**、およびフィールドの **Column** ではプレースホルダーを使用できます。アクションが参照する値をすべてルールで選択してください。フィールドの値には変数、真偽値、数値、またはバイナリ値を使用できます。数値フィールドはデフォルトで浮動小数点数です。整数として書き込むには **Is Int** を、文字列の代わりにバイナリデータとして保存するには **Is Binary** を有効にします。設定ファイルではこれらのフラグにもプレースホルダーを使用できます。

**Timestamp** にはマイクロ秒単位の整数、そのような整数に評価されるプレースホルダー、または現在時刻を使用するための `NOW` を指定できます。**Meta Update Model** では、`MUM_IGNORE` はメタデータの更新をスキップします。`MUM_NORMAL` は存在しないメタデータを作成し、競合するメタデータを上書きする場合があります。

ACKの境界、再試行、重複、バッファー、およびフォールバックの動作については、[配信と障害処理](delivery.md)を参照してください。本番環境ではサンプルの成功を配信保証とみなすことなく、実測に基づく要件に合わせて設定を選択してください。
