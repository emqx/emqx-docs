---
description: "セルフマネージドのEMQX Enterpriseから温度と湿度の測定値をEMQX Tablesに書き込みます。"
---

# MQTTデータをEMQX Tablesに送信する

セルフマネージドのEMQX Enterpriseから温度と湿度の測定値をEMQX Tablesに書き込みます。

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

**EMQX Enterprise 6.1以降** と稼働中の[EMQX Tablesデプロイメント](https://docs.emqx.com/en/cloud/latest/emqx_tables/emqx_tables_create_deployment.html)を使用します。Deployment Overviewからホスト、ポート、データベース、ユーザー名、パスワードをコピーしてください。EMQXからエンドポイントにアクセスできることを確認します。これはEMQX Enterpriseのデータ統合であり、送信先はEMQX Cloudで管理されます。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **EMQX Tables** を選択し、コネクター名を `docs_emqx_tables` に設定します。
3. 接続設定を入力します。

   | フィールド | この手順での値 |
   | --- | --- |
   | Server Host | TablesのDeployment Overviewのホストとポート |
   | Database | デプロイメントのデータベース（例：`public`） |
   | Username / Password | デプロイメントの認証情報 |
   | Enable TLS | デプロイメントの要件に合わせます。 |

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テストが失敗した場合のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDに `docs_emqx_tables_send` を使用します。
2. 次のルールSQLを入力します。

   ```sql
   SELECT
     timestamp,
     payload.location AS location,
     payload.temp AS temp,
     payload.hum AS hum
   FROM "temp_hum/emqx"
   ```

3. **Add Action** をクリックし、**EMQX Tables** を選択して新しいアクション（Sink）を作成します。名前を `docs_emqx_tables_sink` に設定し、先ほど作成したコネクターを選択します。
4. **Write Syntax** を以下のLine Protocolテンプレートに設定し、**Time Precision** を `millisecond` に設定します。

   ```text
   temp_hum,location=${location} temp=${temp},hum=${hum} ${timestamp}
   ```

5. Sinkを作成し、ルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認してください。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントが稼働するマシンから次のコマンドを実行します。`MQTT_HOST` にアクセス可能なブローカーアドレスを設定し、必要に応じてリスナーの認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-emqx-tables-001 -t temp_hum/emqx -m '{"temp":27.5,"hum":41.8,"location":"docs-emqx-tables-001"}'
```

EMQX CloudコンソールでTablesのデプロイメントを開き、**Data Explorer** に移動します。次を実行してください。

```sql
SELECT * FROM "temp_hum" WHERE location = 'docs-emqx-tables-001';
```

`temp=27.5` と `hum=41.8` を含む新しい行を確認します。

テストを繰り返す場合は、新しい書き込みを以前の結果と取り違えないように異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとSinkの統計は障害箇所の特定に役立ちますが、完了の確認は送信先の結果に基づいて行います。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを含むことを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラーを確認し、SQLで選択したフィールドをテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限と照合します。 |
| 送信先固有の確認事項 | 同じTablesデータベースと現在の時間範囲を選択し、`location` とミリ秒精度を確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。不要になったテストルールを無効化します。Sinkを削除する前に処理待ちリクエストと配信結果を確認し、他のアクションまたはSourceが使用していない場合に限りコネクターを削除してください。送信先のレコードやオブジェクトは、このテストで作成したもので、不要になった場合にのみ削除します。ルールを削除しても、送信先に既に書き込まれたデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

**Write Syntax** のプレースホルダーはルールで選択されたフィールドと一致している必要があります。Line Protocolのmeasurementによって、送信先のテーブル名が決まります。EMQX Tablesはテーブルが存在しない場合、最初の書き込み成功時にテーブルを作成できます。

**Time Precision** のデフォルトはミリ秒（`ms`）で、この例で使用するEMQXの `timestamp` と一致します。整数型のサフィックスが付いていない数値フィールドは、入力が整数の場合でも浮動小数点値として書き込まれます。符号付き整数には `i`、符号なし整数には `u` を付加してください。

アックの境界、再試行、重複、バッファー、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。サンプル手順が成功したからといって配信が保証されるわけではありません。本番環境の設定は測定した要件に基づいて選択してください。
