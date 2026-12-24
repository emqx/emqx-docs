---
description: "MQTTメッセージをmqtt.emqx_messagesテーブルに書き込みます。"
---

# MQTTデータをApache Dorisに送信する

MQTTメッセージを`mqtt.emqx_messages`テーブルに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントがあること。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）があること。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別コンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限があること。CLI例はポート`1883`のプレーンテキストローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限があること。データベースオブジェクトは管理者権限で作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ローカルテスト環境の場合は、[Apache Doris Docker Composeクイックスタート](https://doris.apache.org/docs/dev/getting-started/quick-start/#quick-deployment-with-docker)を参照してください。[MySQL クライアント](https://doris.apache.org/docs/dev/getting-started/quick-start/#run-your-first-query)でフロントエンドに接続し、以下のSQLを実行します。

MySQL互換のエンドポイントにアクセス可能なApache Dorisデプロイメントを用意してください。フロントエンドにMySQLクライアントで接続し、テスト用データベースとテーブルを作成できる権限のある認証情報を使用します。本番環境では、コネクターに必要なテーブル権限を持つ別アカウントを使用してください。

```sql
CREATE DATABASE mqtt;
USE mqtt;
CREATE TABLE emqx_messages (
  clientid VARCHAR(255),
  topic STRING,
  payload STRING,
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
```

上記のレプリケーション設定は単一レプリカのテスト用テーブル向けです。本番クラスターに適したレプリケーションポリシーを選択してください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで、**Integration -> Connectors -> Create** に移動します。
2. **Doris** を選択し、コネクター名を `docs_apache_doris` とします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Server Host | DorisフロントエンドのMySQLエンドポイント例：`127.0.0.1:9030` |
   | Database Name | `mqtt` |
   | Username / Password | このテーブル用にプロビジョニングされたDorisアカウント |

4. **Test Connectivity** をクリックします。テストが失敗した場合は、[接続テスト失敗のトラブルシュート](connector.md#接続テスト失敗時のトラブルシューティング)を参照し、再試行してください。
5. テストが成功したら、**Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDに `docs_apache_doris_send` を入力します。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Apache Doris** を選択して新しいアクション（シンク）を作成します。名前を `docs_apache_doris_sink` とし、上記で作成したコネクターを選択します。
4. **SQL Template** に以下のINSERT文を設定します。初回テストのために **Batch Size** は `1` に設定してください。**Undefined Vars as Null** は意図的に設定し、欠損値の保存方法を変更します。

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES(
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

### SQLテンプレートの互換性

EMQX 6.3.1以降、バッチモードが有効な場合、EMQXはシンク作成時にSQLテンプレートを解析し、Doris互換の構文でテキストおよびバイナリのプレースホルダー値をエスケープし、サポートされていないテンプレートは拒否します。テンプレートは単一のApache Dorisの`INSERT INTO ... VALUES`文で、1行のみ設定可能です。プレースホルダーは完全な値として、または通常・生文字列リテラル内でサポートされます。SQLコメント、動的識別子、複数行設定、`INSERT SELECT`、行エイリアス、`ON DUPLICATE KEY UPDATE`はサポートされません。

この検証により、以前のバージョンで受け入れられていたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。

<a id="4-publish-and-verify"></a>

## パブリッシュと確認

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST` はブローカーの到達可能なアドレスに設定し、認証やTLSオプションが必要な場合は追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-apache-doris-001 -t t/1 -m '{"sample_id":"docs-apache-doris-001","msg":"hello Apache Doris"}'
```

Dorisに接続したMySQLクライアントで以下を実行します。

```sql
SELECT clientid, topic, payload FROM mqtt.emqx_messages WHERE clientid = 'docs-apache-doris-001';
```

テストを繰り返す場合は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるかを確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有の確認 | Dorisコネクター、データベース`mqtt`、およびEMQXバージョンでサポートされるINSERTテンプレートを選択していることを確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストと配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。宛先のレコードやオブジェクトは、このテスト用に作成され不要になった場合のみ削除してください。ルールを削除しても既存の宛先データは削除されません。

## オプションと動作

アック境界、再試行、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、測定した要件に基づいて本番構成を選択してください。

### クライアントイベントの記録

このオプションは別のルールとシンクを使用します。同じデータベースにイベントテーブルを作成し、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
```

以下のルールSQLを使用します。

```sql
SELECT
  *
FROM
  "$events/client/connected", "$events/client/disconnected"
```

以下のシンクSQLテンプレートを使用します。

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  FROM_UNIXTIME(${timestamp}/1000)
)
```

イベントルールを保存後、テスト用MQTTクライアントを接続・切断します。イベントテーブルをクエリし、クライアントIDと新しいイベントタイムスタンプが一致することを確認してください。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-apache-doris-001';
```

対応する`client.connected`と`client.disconnected`イベントが見つかるはずです。古いクライアントIDを再利用すると過去のイベントも返される可能性があります。現在のイベントトピック名はスラッシュ区切りで、旧来のアンダースコア別名も互換性のためサポートされています。

### コネクターとシンクのチューニング

コネクターの**Advanced Settings**で接続プールサイズ、起動タイムアウト、ヘルスチェック間隔を調整できます。接続プールサイズはEMQXノードごとに設定します。[接続プールのサイズ設定](connector.md#コネクションプールのサイズ設定)を参照してください。

シンクではバッファプールサイズ、ワーカーごとのキュー容量、リクエストTTL、バッチサイズ、クエリモード、インフライトウィンドウを調整できます。バッチサイズ`1`はレコードを個別送信します。バッチングを有効にする前にこのページのSQLテンプレート互換性を確認してください。非同期モードではパブリッシュ後に宛先テーブルを確認し、配信を検証してください。
