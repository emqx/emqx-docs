---
description: "MQTTの測定値をAlibaba Cloud Tablestoreの時系列テーブルに書き込みます。"
---

# MQTTデータをTablestoreに送信する

MQTTの測定値をAlibaba Cloud Tablestoreの時系列テーブルに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限。CLIの例はポート`1883`のプレーンテキストローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存の宛先にテストデータを追加する権限。データベースオブジェクトは管理者アカウントで作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

Tablestoreコンソールで、TimeSeriesモデルのインスタンスを作成します。**インスタンス管理**で対象の**インスタンス詳細**を開き、**時系列テーブル**を開いて**時系列テーブルの作成**をクリックし、`timeseries_demo_with_data`を作成します。インスタンスのエンドポイントと名前を取得し、書き込みとクエリの権限がある認証情報を使用してください。**データのクエリ**でシリーズを手動追加するか、最初の書き込み時にTablestoreにシリーズを自動作成させることも可能です。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで、**Integration -> Connectors -> Create** に移動します。
2. **Tablestore**を選択し、コネクター名を`docs_tablestore`とします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Endpoint | TablestoreのアクセスURL |
   | Instance Name | Tablestoreインスタンス識別子 |
   | Access Key ID / Access Key Secret | 対象テーブルへのアクセス権限を持つ認証情報 |
   | Storage Model Type | `TimeSeries` |

4. **Test Connectivity**をクリックします。テストが失敗した場合は、[接続テスト失敗時のトラブルシュート](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら、**Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

TablestoreのエンドポイントはデフォルトでHTTPSを使用します。EMQX 6.3.3以降では、必要に応じて**Enable TLS**でTLS設定をカスタマイズできます。サーバー証明書の検証はデフォルトで有効です。プライベートCAを使用する場合は発行元CAを指定してください。詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_tablestore_send`とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     payload.table AS table,
     payload.measurement AS measurement,
     payload.column_name AS column_name,
     payload.value AS value
   FROM "t/#"
   ```

3. **Add Action**をクリックし、**Tablestore**を選択して新しいアクション（シンク）を作成します。名前を`docs_tablestore_sink`とし、上で作成したコネクターを選択します。
4. **Data Source**にこのフローの固定識別子を設定し、**Table Name**に`${table}`、**Measurement**に`${measurement}`、**Timestamp**に`NOW`を設定します。タグに`location=office1`と`device=sensor1`を追加します。**Fields**では、**Column**に`${column_name}`、**Message value**に`${value}`、**Is Int**を有効、**Is Binary**を無効に設定します。ストレージモデルはTimeSeriesを使用します。

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまで、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST`をブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-tablestore-001 -t t/1 -m '{"table":"timeseries_demo_with_data","measurement":"docs-tablestore-001","column_name":"cc","value":1}'
```

Tablestoreコンソールで時系列テーブルを開き、**Metric Name**に`docs-tablestore-001`、タグに`location=office1`と`device=sensor1`を指定して検索します。クエリ範囲に現在時刻を含めてください。カラム`cc`に値`1`があることを確認します。

テストを繰り返す場合は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるか確認してください。 |
| ルールはマッチするが書き込みが失敗する | シンクのエラーを調査し、選択されたSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールドタイプ、アカウント権限を比較してください。 |
| 宛先固有の確認 | 選択されたトップレベルのエイリアス、TimeSeriesテーブル、整数フラグ、現在時刻のクエリウィンドウを確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成し不要になったもののみ削除してください。ルールを削除しても既存の宛先データは削除されません。

## オプションと動作

**Table Name**、**Measurement**、およびフィールドの**Column**はプレースホルダーを使用できます。ルールがアクションで参照されるすべての値を選択していることを確認してください。フィールド値は変数、ブール値、数値、またはバイナリ値が可能です。数値フィールドはデフォルトで浮動小数点です。整数を書き込むには**Is Int**を有効にし、文字列ではなくバイナリコンテンツを保存するには**Is Binary**を有効にします。設定ファイルではこれらのフラグもプレースホルダーを使用できます。

**Timestamp**はマイクロ秒単位の整数、またはそのような整数に解決されるプレースホルダー、もしくは現在時刻を使う`NOW`を受け入れます。**Meta Update Model**では、`MUM_IGNORE`がメタデータ更新をスキップし、`MUM_NORMAL`が不足しているメタデータを作成し、競合するメタデータを上書きできます。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、計測された要件に基づいて本番構成を選択してください。
