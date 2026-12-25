---
description: "MQTTメッセージをmy_stream Kinesisデータストリームに書き込み、レコードを読み返します。既存のAWSストリームか分離されたLocalStackの例を選択してください。"
---

# MQTTメッセージをAmazon Kinesisに送信する

MQTTメッセージを`my_stream` Kinesisデータストリームに書き込み、レコードを読み返します。既存のAWSストリームか分離されたLocalStackの例を選択してください。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントが必要です。
- 必要なAWSリージョンにKinesisストリーム、またはLocalStackのテストインスタンスを用意してください。別のテスト先とアクセス権限のある認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`はEMQXノードまたはコンテナ自身を指し、あなたのPCではありません。別コンテナの場合は共通のユーザ定義Dockerネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQX MQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## Amazon Kinesisの準備

AWSでストリームを作成するか、ローカルエミュレーターを起動し、デプロイメントの認証情報方法を選択してください。

### Amazon Kinesis Data Streamsでストリームを作成する

AWSマネジメントコンソールでストリームを作成する手順は以下の通りです（詳細は[こちらのチュートリアル](https://docs.aws.amazon.com/streams/latest/dev/how-do-i-create-a-stream.html)を参照してください）。

1. AWSマネジメントコンソールにサインインし、[Kinesisコンソール](https://console.aws.amazon.com/kinesis)を開きます。

2. ナビゲーションバーのリージョンセレクターを展開し、リージョンを選択します。

3. **Create data stream** を選択します。

4. **Create Kinesis stream** ページでデータストリーム名を入力し、**On-demand** キャパシティモードを選択します。

### Amazon Kinesis Data Streamsをローカルでエミュレートする

開発やテストを容易にするため、[LocalStack](https://localstack.cloud/)を使ってAmazon Kinesis Data Streamsサービスをローカルでエミュレートできます。LocalStackを使うと、リモートクラウドプロバイダーに接続せずにローカルマシン上でAWSアプリケーションを実行可能です。

1. Dockerイメージを使ってインストール・起動します。

   ```bash
   # LocalStackのDockerイメージをローカルで起動
   docker run --name localstack -p '127.0.0.1:4566:4566' -e 'KINESIS_LATENCY=0' -d localstack/localstack:2.1

   # コンテナにアクセス
   docker exec -it localstack bash
   ```

2. シャード数1で`my_stream`という名前のストリームを作成します。

   ```bash
   awslocal kinesis create-stream --stream-name "my_stream" --shard-count 1
   ```

### 認証情報の選択

EMQX 6.3.3以降、コネクターはIMDSv2を通じてECSタスクロールまたはEC2インスタンスロールから一時的なAWS認証情報を取得・更新できます。対象のKinesisストリームへのアクセス権をそのロールに付与し、アクセスキー欄は空欄にしてください。

静的認証情報を使う場合は、**AWS Access Key ID** と **AWS Secret Access Key** の両方を入力してください。LocalStackの場合は両方の欄に空でない値を入力してください。両方とも入力するか、両方空欄にする必要があります。

### 別AWSアカウントのストリームに書き込む <Badge type="tip" text="6.3.4+" />

別AWSアカウントのKinesisストリームに書き込むには、ターゲットストリームのAmazonリソースネーム（ARN）、例：`arn:aws:kinesis:us-east-1:123456789012:stream/my_stream` を指定してください。ストリーム名だけでは別アカウントのストリームを識別できません。

1. ターゲットストリームを所有するAWSアカウントで、そのストリームに対してEMQXコネクターが使用するIAMユーザーまたはロールにアクセスを許可するリソースポリシーを設定します。単一レコード書き込みには`kinesis:PutRecord`、バッチ書き込みには`kinesis:PutRecords`、シンクのヘルスチェックには`kinesis:DescribeStreamSummary`を許可してください。
2. コネクターが使用するIAMユーザーまたはロールのAWSアカウントで、ターゲットストリームARNに対して同様の権限をアイデンティティベースポリシーで付与します。また、コネクターのヘルスチェック用に自身のアカウントで`kinesis:ListStreams`を付与してください。ストリームのリソースベースポリシーではこの権限を付与できません。
3. **Amazon Kinesis Endpoint** にターゲットストリームのリージョンのエンドポイントを設定します。シンクの **Amazon Kinesis Stream** (`stream_name`) にストリームARNを入力してください。

両ポリシーの設定詳細は[AWSドキュメントのクロスアカウントアクセス](https://docs.aws.amazon.com/streams/latest/dev/controlling-access.html#sharing-data-streams)を参照してください。

## コネクターの作成

1. EMQXダッシュボードに入り、**Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで **Amazon Kinesis** を選択し、**Next** をクリックします。
4. **Configuration** ステップで以下を設定します：
   - コネクター名を入力します。英数字の大文字・小文字の組み合わせで、例：`my_kinesis`。
   - **Amazon Kinesis Endpoint**：Kinesisサービスの[エンドポイント](https://docs.aws.amazon.com/general/latest/gr/ak.html)を入力します。LocalStackを使う場合は、EMQXが同ホストで公開ポートにアクセスするなら`http://127.0.0.1:4566`、別コンテナなら両コンテナを同じユーザ定義Dockerネットワークに接続し、LocalStackコンテナ名`localstack`を使って`http://localstack:4566`を指定します。
   - **AWS Access Key ID** と **AWS Secret Access Key**： [認証情報の選択](#認証情報の選択)に従って入力してください。
5. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターがAmazon Kinesis Data Streamsサービスに接続できるか確認できます。
6. **Create** をクリックします。作成成功ダイアログで **Back to Connector List** をクリックし、コネクターが **Connected** 状態であることを確認します。詳細は[Amazon Kinesisシンク付きルールの作成](#create-a-rule-with-amazon-kinesis-sink)を参照してください。

## Amazon Kinesisシンク付きルールの作成

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDに `my_rule` と入力します。

4. **SQL Editor** でルールを設定します。トピック`t/#`のMQTTメッセージをAmazon Kinesis Data Streamsに保存したい場合、以下のSQL構文を使用できます。

   注意：独自のSQL構文を指定する場合、`SELECT`部にシンクのペイロードテンプレートで必要なすべてのフィールドを含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使ってルールを検証できます。

5. + **Add Action** ボタンをクリックし、ルールによってトリガーされるアクションを定義します。このアクションでEMQXはルールで処理したデータをKinesisに送信します。

6. **Type of Action** ドロップダウンから `Amazon Kinesis` を選択します。**Action** ドロップダウンはデフォルトの `Create Action` のままにします。既存のシンクがあれば選択も可能です。この例では新規シンクを作成します。

7. シンクの名前と説明を入力します。名前は英数字の大文字・小文字の組み合わせにしてください。

8. **Connector** ドロップダウンから先ほど作成した `my_kinesis` を選択します。隣のボタンから新規コネクター作成も可能です。設定パラメーターは[コネクターの作成](#コネクターの作成)を参照してください。

9. 以下の情報を入力します：

   - **Amazon Kinesis Stream**：用意したストリーム名（例：`my_stream`）を入力します。EMQX 6.3.4以降、この欄はストリームARNも受け付けます。別アカウントのストリームの場合は[別AWSアカウントのストリームに書き込む](#別awsアカウントのストリームに書き込む)を参照してください。
   - **Partition Key**：パブリッシュするクライアントIDを使う場合は`${clientid}`と入力します。`${variable_name}`形式のプレースホルダーが使用可能です（次のステップで例を示します）。

10. **Payload Template** にこの例では`${payload}`を入力します。

    - 空欄の場合、MQTTメッセージのクライアントID、トピック、ペイロードなどの可視入力をJSON形式でエンコードします。
    - 定義済みテンプレートを使う場合、`${variable_name}`形式のプレースホルダーはMQTTコンテキストの対応値に置換されます。例：`${topic}`はMQTTメッセージのトピック`my/topic`に置き換わります。

11. **Fallback Actions（オプション）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。これらはプライマリシンクがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

12. バッチ処理やバッファリングの調整は[高度な設定](#advanced-settings)を参照してください。

13. **Create** をクリックする前に、**Test Connectivity** をクリックしてシンクがAmazon Kinesis Data Streamsサービスに接続できるか確認できます。

14. **Create** ボタンをクリックしてシンク設定を完了します。新しいシンクが**Action Outputs**に追加されます。

15. **Create Rule** ページに戻り、設定内容を確認します。**Create** ボタンをクリックしてルールを生成します。

## 配信の検証

1. LocalStackを使う場合は、パブリッシュ前にLocalStackシェルで**新しい**イテレーターを取得してください。AWSの場合は次のステップへ進みます。

   ```bash
   awslocal kinesis get-shard-iterator --stream-name my_stream --shard-id shardId-000000000000 --shard-iterator-type LATEST
   ```

2. MQTTクライアントマシンでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/my_topic' -m '{"test_id":"kinesis-001","temperature":25.6}'
   ```

3. AWSではKinesis Data Viewerを使ってシンクで設定したストリームからメッセージを読み取ります。LocalStackではステップ1で取得したイテレーターを使い、以下のコマンドを実行します。

   ```bash
   awslocal kinesis get-records --shard-iterator '<returned-ShardIterator>'
   ```

   返されたレコードの`Data`フィールドをBase64からデコードし、`kinesis-001`を確認してください。まだレコードがない場合はレスポンスの`NextShardIterator`を使って次回読み取りを行ってください。例のトランスクリプトからコピーしたイテレーターは再利用しないでください。

## 高度な設定

EMQX 6.3.3では、シンクは`1`から`500`レコードの**Batch Size**を受け付け、デフォルトは`100`です。デフォルトの**Batch Time**は`100ms`です。[バッチ処理](delivery.md#batching)と[バッファ・有効期限設定](delivery.md#buffers-and-expiry)を参照してください。

`resource_opts`にこれらの設定が含まれます。ヘルスチェックの間隔とタイムアウトはコネクターとシンクで別々に適用されます。

| 適用先 | 設定項目 | デフォルト | 説明 |
| --- | --- | --- | --- |
| コネクターとシンク | `health_check_interval` | `15s` | ヘルスチェックの基本間隔。 |
| コネクターとシンク | `health_check_timeout` | `60s` | 1回のヘルスチェックの最大待機時間。 |
| シンク | `health_check_interval_jitter` | `15s` | ヘルスチェックのランダム遅延を追加し分散させる。 |
| シンク | `worker_pool_size` | `16` | バッファワーカーの数。 |
| シンク | `request_ttl` | `45s` | バッファされたリクエストの最大寿命。 |
| シンク | `max_buffer_bytes` | `256MB` | ワーカーごとのバッファ容量。 |
| シンク | `query_mode` | `async` | `sync`または`async`リクエストを使用。 |
| シンク | `inflight_window` | `100` | 非同期モードで結果待ちの最大同時リクエスト数。 |

## レコードが届かない場合

ルールの一致数と失敗数、アクションの状態とエラー詳細を確認してください。ルールが一致しない場合はMQTTトピックがSQLフィルターと異なる可能性があります。一致はしているが配信されない場合は、ストリーム名やARN、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、**新しい**テストIDをパブリッシュし、kinesisで確認してください。Connected状態だけでは配信を保証しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとテスト専用のコネクターを削除してください。作成したテストレコードやリソースのみ削除し、他のアプリケーションで共有している宛先や認証情報は残してください。検証後はローカルテストコンテナを停止してください。クラウドリソースは削除しない限り課金が継続されます。

## 配信と失敗時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTのパブリッシュ成功は、宛先での受理やアプリケーションでの消費とは異なるチェックポイントです。リトライ、重複、容量制限、回復をこれらの境界で考慮してください。
