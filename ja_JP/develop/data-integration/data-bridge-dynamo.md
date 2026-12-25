---
description: "明示的なパーティションキーとソートキーを指定して、MQTTメッセージをDynamoDBアイテムに書き込みます。"
---

# MQTTデータをDynamoDBに送信する

明示的なパーティションキーとソートキーを指定して、MQTTメッセージをDynamoDBアイテムに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

EMQX Enterprise 6.3.1に適用されます。メッセージパスはDynamoDB Local 3.1.0で検証済みです。AWS IAMロール、リージョナルエンドポイント、およびサービスクォータはAWS環境での検証が必要です。DynamoDB Localはこれらの制御を再現しません。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有する場合のみ別コンテナに到達します。
- MQTTクライアント（例：MQTTX CLI）と、以下で使用するトピックへのパブリッシュ権限。CLI例はポート`1883`の平文ローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限。データベースオブジェクトは管理者で作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

パーティションキーが**device_id**（型は**String**）、ソートキーが**timestamp**（型は**Number**）の既存DynamoDBテーブル`mqtt_msg`を使用します。書き込みと読み取り権限のあるAWSリージョンと認証情報を使用してください。

### DynamoDB Localのセットアップ

ローカルサービスを起動し、AWS CLIで例のテーブルを作成します。コネクターでは同じリージョンとダミーキーを使用し、EMQXからアクセス可能なローカルエンドポイントを指定します。ダミーキーはDynamoDB Local専用です。`-inMemory`オプションを付けるとサービス停止時にテストデータは破棄されます。`-sharedDb`なしで実行する場合は、テーブル作成、コネクター設定、テストクエリで同じアクセスキーIDとリージョンを使用してください。

```bash
docker run --rm -d --name dynamodb-local -p 8000:8000 amazon/dynamodb-local:3.1.0 -jar DynamoDBLocal.jar -inMemory -sharedDb

export AWS_ACCESS_KEY_ID=local
export AWS_SECRET_ACCESS_KEY=local
export AWS_DEFAULT_REGION=us-west-2

aws dynamodb create-table \
  --endpoint-url http://127.0.0.1:8000 --table-name mqtt_msg \
  --attribute-definitions AttributeName=device_id,AttributeType=S AttributeName=timestamp,AttributeType=N \
  --key-schema AttributeName=device_id,KeyType=HASH AttributeName=timestamp,KeyType=RANGE \
  --billing-mode PAY_PER_REQUEST
```

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **DynamoDB** を選択し、コネクター名を `docs_dynamodb` とします。
3. 接続設定を構成します。

   | 項目 | このタスクの値 |
   | --- | --- |
   | DynamoDB Region | テーブルのAWSリージョン |
   | DynamoDB Endpoint | DynamoDBサービスのエンドポイント、またはDynamoDB Localのローカルエンドポイント |
   | AWS Access Key ID / AWS Secret Access Key | 両方設定するか、ECS/EC2のロールベースデプロイメントの場合は両方空欄にします |

4. **Test Connectivity** をクリックします。テストが失敗した場合は、[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターが **Connected** になっていることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDを `docs_dynamodb_send` とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     clientid AS device_id,
     timestamp,
     topic,
     payload
   FROM "t/#"
   ```

3. **Add Action** をクリックし、**DynamoDB** を選択して新しいアクション（シンク）を作成します。名前を `docs_dynamodb_sink` とし、先ほど作成したコネクターを選択します。
4. **Table** に `mqtt_msg`、**Hash Key** に `device_id`、**Range Key** に `timestamp` を設定し、**Message Template** は空欄のままにします。キー属性を含むルール結果全体が書き込まれます。後でオプションのテンプレートフィールドを追加する場合は、**Undefined Vars as Null** を確認してください。

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. MQTTクライアントのマシンから以下を実行します。`MQTT_HOST` はブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-dynamodb-001 -t t/1 -m '{"sample_id":"docs-dynamodb-001","msg":"hello DynamoDB"}'
   ```

2. DynamoDBコンソールで `mqtt_msg` を開き、パーティションキー `device_id=docs-dynamodb-001` でクエリします。最新のアイテムを確認し、`payload` に `docs-dynamodb-001` が含まれ、`timestamp` が数値であることを確認してください。DynamoDB Localの場合は、ローカルエンドポイントとテーブル作成時と同じリージョン／認証情報を使って以下を実行します。

   ```bash
   aws dynamodb scan --table-name mqtt_msg --endpoint-url http://127.0.0.1:8000
   ```

   テストを繰り返す場合は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが存在しない場合

| 症状 | チェックポイント |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバ／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含むか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを確認し、選択したSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有のチェック | `device_id`がString型、`timestamp`がNumber型であり、両方が選択出力に含まれているか確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。宛先のレコードやオブジェクトは、このテスト用に作成され不要になった場合のみ削除してください。ルールを削除しても、既に書き込まれた宛先データは削除されません。

## オプションと動作

EMQX 6.0.4以降、コネクターはECSタスクロールまたはEC2インスタンスロールの認証情報を使用できます。両方のアクセスキー欄に値を設定するか、ロールベースのデプロイメントの場合は両方空欄にしてください。片方だけ設定するのは無効です。ロールは使用するDynamoDB操作を許可している必要があります。EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

**Hash Key** と **Range Key** は出力属性を識別します。ここでは `device_id` と `timestamp` で、SQLで明示的に選択しています。テーブルキー名に `${clientid}` のような式を入力しないでください。空のMessage Templateはキー2つを含むルール結果全体を保存します。同じパーティションキー／ソートキーの組み合わせを再利用すると、同じアイテムが対象となります。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、要件に応じた本番構成を選択してください。

## クライアントライフサイクルイベントの記録

`mqtt_msg` と同じキー構成の別テーブル（例：`mqtt_client_events`）を作成します。別のシンクで同じコネクターを再利用し、**Table** にイベントテーブル名を設定、**Hash Key** は `device_id`、**Range Key** は `timestamp` とします。**Message Template** は空欄のままにします。ルールはイベント属性と両テーブルキーを選択します。

```sql
SELECT clientid AS device_id, timestamp, event
FROM "$events/client/connected", "$events/client/disconnected"
```

テスト用MQTTクライアントを接続・切断します。イベントテーブルをクライアントIDでクエリし、`client.connected` と `client.disconnected` および対応するタイムスタンプを確認してください。2つのイベントが両キーを共有する場合は同じアイテムを対象とします。過去のイベントトピックエイリアスは[eventリファレンス](rule-sql-events-and-fields.md#mqtt-events)を参照してください。
