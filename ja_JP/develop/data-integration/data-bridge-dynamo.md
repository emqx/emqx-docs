---
description: "パーティションキーとソートキーを明示的に指定して MQTT メッセージを DynamoDB の項目に書き込みます。"
---

# MQTT データを DynamoDB に送信する

パーティションキーとソートキーを明示的に指定して MQTT メッセージを DynamoDB の項目に書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして転送先で確認します。

EMQX Enterprise 6.3.1 を対象としています。メッセージの転送経路は DynamoDB Local 3.1.0 で検証済みです。AWS IAM ロール、リージョン別エンドポイント、サービスクォータは実際の AWS 環境で検証する必要があります。DynamoDB Local ではこれらの制御が再現されません。

<a id="before-you-begin"></a>

## 前提条件

- 既存の EMQX Enterprise 環境と、コネクター、ルール、アクション（Sink）を作成できる Dashboard アカウント。
- **すべての EMQX ノード**から転送先へのネットワークアクセス。ポート、認証、TLS の要件も満たす必要があります。`127.0.0.1` は現在のプロセスまたはコンテナを指します。別のコンテナにアクセスできるのは同じネットワーク名前空間を共有している場合のみです。
- MQTTX CLI などの MQTT クライアントと、以下のトピックにパブリッシュする権限。CLI の例ではポート `1883` の暗号化されていないローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLS のオプションを調整してください。
- テスト専用の転送先、または既存の転送先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 転送先を準備する

パーティションキーが **String** 型の **device_id**、ソートキーが **Number** 型の **timestamp** である既存の DynamoDB テーブル `mqtt_msg` を使用します。対象の AWS リージョンと、このテーブルへの書き込みおよび読み取り権限を持つ認証情報を使用します。

<a id="set-up-dynamodb-local"></a>

### DynamoDB Local をセットアップする

ローカルサービスを起動して AWS CLI でサンプルテーブルを作成します。コネクターにも同じリージョンとダミーキーを設定し、EMQX からアクセス可能なローカルエンドポイントを使用します。ダミーキーは DynamoDB Local にのみ使用してください。`-inMemory` を指定している場合、サービスの停止時にテストデータが破棄されます。DynamoDB Local を `-sharedDb` なしで実行する場合は、テーブルの作成、コネクターの設定、テスト結果のクエリのすべてで同じアクセスキー ID とリージョンを使用してください。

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

<a id="create-the-connector"></a>

## コネクターを作成する

1. EMQX Dashboard で **Integration -> Connectors -> Create** を開きます。
2. **DynamoDB** を選択し、コネクター名を `docs_dynamodb` に設定します。
3. 接続設定を行います。

   | フィールド | この手順で使用する値 |
   | --- | --- |
   | DynamoDB Region | テーブルの AWS リージョン |
   | DynamoDB Endpoint | DynamoDB サービスのエンドポイント、または DynamoDB Local のローカルエンドポイント |
   | AWS Access Key ID / AWS Secret Access Key | 両方を設定するか、ECS/EC2 のロールベースの認証に対応する環境では両方を空欄にする |

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って対処し、再試行します。
5. テストが成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開き、ルール ID に `docs_dynamodb_send` を使用します。
2. 次のルール SQL を入力します。

   ```sql
   SELECT
     clientid AS device_id,
     timestamp,
     topic,
     payload
   FROM "t/#"
   ```

3. **Add Action** をクリックし、**DynamoDB** を選択して新しいアクション（Sink）を作成します。名前を `docs_dynamodb_sink` に設定し、上で作成したコネクターを選択します。
4. **Table** を `mqtt_msg`、**Hash Key** を `device_id`、**Range Key** を `timestamp` に設定し、**Message Template** は空欄のままにします。キー属性を含む、ルールで選択された結果全体が書き込まれます。後で任意のテンプレートフィールドを追加する場合は **Undefined Vars as Null** を確認してください。

5. Sink を作成し、ルールを保存します。ルールの Action Outputs に Sink が表示される必要があります。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと確認

1. MQTT クライアントマシンから以下を実行します。`MQTT_HOST` をブローカーのアクセス可能なアドレスに設定し、必要に応じてリスナーの認証オプションや TLS オプションを追加します。

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-dynamodb-001 -t t/1 -m '{"sample_id":"docs-dynamodb-001","msg":"hello DynamoDB"}'
   ```

2. DynamoDB コンソールで `mqtt_msg` を開き、パーティションキー `device_id=docs-dynamodb-001` でクエリします。最新の項目を確認し、`payload` に `docs-dynamodb-001` が含まれ、`timestamp` が数値であることを確認します。DynamoDB Local の場合は、テーブル作成時と同じリージョンおよび認証情報とローカルエンドポイントを指定し、`aws dynamodb scan --table-name mqtt_msg` を使用します。

   テストを繰り返す場合は別のサンプル識別子やテスト値を使用し、以前の書き込み結果を新しい結果と取り違えないようにします。EMQX のルールと Sink の統計は失敗箇所の特定に役立ちます。完了したことは転送先の結果によって確認してください。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストし、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュが対象のブローカーに届いたこと、ルールが有効であること、トピックフィルターと名前空間がこのクライアントを対象としていることを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sink のエラーを確認します。SQL で選択したフィールドとテンプレート変数、転送先のオブジェクト名、フィールド型、アカウント権限を比較します。 |
| 転送先固有の確認事項 | `device_id` が String 型、`timestamp` が Number 型であることと、選択された出力に両方が含まれることを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効にします。Sink を削除する前に未処理のリクエストと配信結果を確認します。コネクターは他のアクションや Source が使用していない場合にのみ削除します。転送先のレコードやオブジェクトは、このテスト専用に作成され、不要になった場合にのみ削除してください。ルールを削除しても、書き込み済みのデータは転送先から削除されません。

<a id="options-and-behavior"></a>

## 設定オプションと動作

EMQX 6.0.4 以降、コネクターは ECS タスクロールまたは EC2 インスタンスロールの認証情報を使用できます。アクセスキーの両フィールドを設定するか、対応するロールベースの環境では両方を空欄にしてください。片方だけ設定することはできません。使用する DynamoDB 操作をロールが許可している必要があります。EMQX は ECS タスクロールまたは EC2 インスタンスメタデータ経由で一時的な認証情報を取得し、有効期限が切れる前に更新します。

**Hash Key** と **Range Key** は出力属性を識別します。ここでは `device_id` と `timestamp` であり、SQL で両方を明示的に選択しています。テーブルキー名として `${clientid}` を入力しないでください。Message Template が空欄の場合、ルールの結果は 2 つのキーフィールドを含めて保存されます。同じパーティションキーとソートキーの組み合わせを再使用すると、同じ項目が対象になります。

確認応答の範囲、リトライ、重複、バッファー、フォールバックの動作については[配信と障害処理](delivery.md)を参照してください。本番環境の設定はサンプルの成功だけで配信が保証されると判断せず、測定した要件に基づいて選択してください。

<a id="record-client-lifecycle-events"></a>

## クライアントのライフサイクルイベントを記録する

`mqtt_msg` と同じキースキーマを持つ別のテーブル（例：`mqtt_client_events`）を作成します。別の Sink でコネクターを再利用し、**Table** をイベント用テーブルに設定します。**Hash Key** は `device_id`、**Range Key** は `timestamp` のままにします。**Message Template** は空欄のままにします。ルールはイベント属性と両方のテーブルキーを選択します。

```sql
SELECT clientid AS device_id, timestamp, event
FROM "$events/client/connected", "$events/client/disconnected"
```

テスト MQTT クライアントを接続し、切断します。そのクライアント ID でイベントテーブルをクエリし、`client.connected` と `client.disconnected` およびそれぞれのタイムスタンプを確認します。2 つのイベントで両方のキーが同じ場合、同じ項目が対象になります。旧形式のイベントトピックのエイリアスについては[イベントリファレンス](rule-sql-events-and-fields.md#mqtt-events)を参照してください。
