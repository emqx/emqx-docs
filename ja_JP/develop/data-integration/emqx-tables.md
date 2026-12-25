---
description: "セルフマネージドEMQX EnterpriseからEMQX Tablesに温度と湿度の読み取り値を書き込む方法。"
---

# MQTTデータをEMQX Tablesに送信する

セルフマネージドのEMQX EnterpriseからEMQX Tablesに温度と湿度の読み取り値を書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限。CLI例はローカルの平文リスナー（ポート`1883`）を使用しています。ブローカーに応じてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限。データベースオブジェクトは管理者で作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

**EMQX Enterprise 6.1以降**と既存の[EMQX Tablesデプロイメント](https://docs.emqx.com/en/cloud/latest/emqx_tables/emqx_tables_create_deployment.html)を使用します。デプロイメントの概要画面でホスト、ポート、データベース、ユーザー名、パスワードをコピーしてください。EMQXからエンドポイントに到達できることを確認します。これはEMQX Enterpriseの統合であり、宛先はEMQX Cloudで管理されます。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **EMQX Tables**を選択し、コネクター名を`docs_emqx_tables`とします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Server Host | Tablesデプロイメント概要からのホストとポート |
   | Database | デプロイメントのデータベース（例：`public`） |
   | Username / Password | デプロイメントの認証情報 |
   | Enable TLS | デプロイメントの要件に合わせる |

4. **Test Connectivity**をクリックします。テストが失敗した場合は[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら**Create**をクリックします。**作成成功**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**になっていることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_emqx_tables_send`とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     timestamp,
     payload.location AS location,
     payload.temp AS temp,
     payload.hum AS hum
   FROM "temp_hum/emqx"
   ```

3. **Add Action**をクリックし、**EMQX Tables**を選択して新しいアクション（シンク）を作成します。名前を`docs_emqx_tables_sink`とし、上記で作成したコネクターを選択します。
4. **Write Syntax**を以下のLine Protocolテンプレートに設定し、**Time Precision**を`millisecond`にします。

   ```text
   temp_hum,location=${location} temp=${temp},hum=${hum} ${timestamp}
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示されるはずです。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST`はブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-emqx-tables-001 -t temp_hum/emqx -m '{"temp":27.5,"hum":41.8,"location":"docs-emqx-tables-001"}'
```

EMQX CloudコンソールでTablesデプロイメントの**Data Explorer**を開き、以下を実行します。

```sql
SELECT * FROM "temp_hum" WHERE location = 'docs-emqx-tables-001';
```

`temp=27.5`、`hum=41.8`の新しい行があることを確認してください。

テストを繰り返す場合は、異なるサンプルマーカーやテスト値を使用し、古い結果と新しい書き込みを区別できるようにしてください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | チェックポイント |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるかを確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、宛先のオブジェクト名、フィールドタイプ、アカウント権限を比較してください。 |
| 宛先固有のチェック | 同じTablesデータベースと現在の時間範囲を選択し、`location`とミリ秒精度を確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成され、不要になった場合のみ削除してください。ルールを削除しても、既に書き込まれた宛先データは削除されません。

## オプションと動作

**Write Syntax**のプレースホルダーはルールで選択したフィールドと一致する必要があります。Line Protocolのmeasurementが宛先テーブル名を決定します。EMQX Tablesは最初の成功した書き込み時に欠落しているテーブルを作成できます。

**Time Precision**はデフォルトでミリ秒（`ms`）であり、ここで使用しているEMQXの`timestamp`に対応します。整数型のサフィックスなしの数値フィールドは、入力が整数でも浮動小数点値として書き込まれます。符号付き整数は`suffix i`、符号なし整数は`suffix u`を付けてください。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、測定された要件に基づいて本番構成を選択してください。
