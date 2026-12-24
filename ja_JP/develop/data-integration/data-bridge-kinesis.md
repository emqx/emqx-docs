---
description: "MQTTメッセージをmy_stream Kinesisデータストリームに書き込み、レコードを読み返します。既存のAWSストリームまたは独立したLocalStackの例を選択してください。"
---

# MQTTメッセージをAmazon Kinesisに送信する

MQTTメッセージを`my_stream` Kinesisデータストリームに書き込み、レコードを読み返します。既存のAWSストリームまたは独立したLocalStackの例を選択してください。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントが必要です。
- 必要なAWSリージョンにKinesisストリーム、またはLocalStackテストインスタンスを準備してください。アクセス権のある別のテスト先と認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのラップトップではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## Amazon Kinesisの準備

AWSでストリームを作成するか、ローカルエミュレーターを起動し、デプロイメントに応じた認証方法を選択してください。

### Amazon Kinesis Data Streamsでのストリーム作成

以下の手順でAWSマネジメントコンソールからストリームを作成します（詳細は[チュートリアル](https://docs.aws.amazon.com/streams/latest/dev/how-do-i-create-a-stream.html)を参照）。

1. AWSマネジメントコンソールにサインインし、[Kinesisコンソール](https://console.aws.amazon.com/kinesis)を開きます。

2. ナビゲーションバーのリージョンセレクターを展開し、リージョンを選択します。

3. **Create data stream** を選択します。

4. **Create Kinesis stream** ページでデータストリーム名を入力し、**On-demand** キャパシティモードを選択します。

### Amazon Kinesis Data Streamsのローカルエミュレーション

開発やテストを容易にするため、[LocalStack](https://localstack.cloud/)を使ってAmazon Kinesis Data Streamsサービスをローカルでエミュレートできます。LocalStackを使うと、リモートクラウドプロバイダーに接続せずにAWSアプリケーションをローカルマシン上で実行可能です。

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

EMQX 6.3.3以降、コネクターはIMDSv2経由でECSタスクロールやEC2インスタンスロールから一時的なAWS認証情報を取得・更新可能です。対象のKinesisストリームへのアクセス権をそのロールに付与し、アクセスキー欄は空欄にしてください。

静的認証情報を使う場合は、**AWS Access Key ID** と **AWS Secret Access Key** の両方を入力してください。LocalStackの場合は両方に空でない値を入力してください。両方とも入力するか両方空欄にする必要があります。

### 別AWSアカウントのストリームに書き込む <Badge type="tip" text="6.3.4+" />

別のAWSアカウントのKinesisストリームに書き込む場合、ストリーム名ではなく対象ストリームのAmazonリソースネーム（ARN）、例：`arn:aws:kinesis:us-east-1:123456789012:stream/my_stream`を指定してください。

1. 対象ストリームを所有するAWSアカウントで、そのストリームに対しEMQXコネクターが使うIAMユーザーまたはロールにアクセスを許可するリソースポリシーを設定します。単一レコード書き込みには`kinesis:PutRecord`、バッチ書き込みには`kinesis:PutRecords`、シンクのヘルスチェックには`kinesis:DescribeStreamSummary`を許可してください。

2. コネクターが使うIAMユーザーまたはロールのAWSアカウントで、対象ストリームARNに対して同じ権限をアイデンティティベースポリシーで付与します。またコネクターのヘルスチェック用に自アカウントの`kinesis:ListStreams`も付与してください。ストリームのリソースベースポリシーではこの権限は付与できません。

3. シンクの**Amazon Kinesis Endpoint**に対象ストリームのリージョンのエンドポイントを設定し、**Amazon Kinesis Stream**（`stream_name`）にストリームARNを入力します。

両ポリシーの設定詳細は[AWSドキュメントのクロスアカウントアクセス](https://docs.aws.amazon.com/streams/latest/dev/controlling-access.html#sharing-data-streams)を参照してください。

## コネクターの作成

1. EMQXダッシュボードに入り、**Integration** -> **Connectors** をクリックします。

2. 画面右上の**Create**をクリックします。

3. **Create Connector**ページで**Amazon Kinesis**を選択し、**Next**をクリックします。

4. **Configuration**ステップで以下を設定します。

   - コネクター名を入力します。大文字・小文字の英数字の組み合わせが望ましく、例：`my_kinesis`。

   - **Amazon Kinesis Endpoint**：Kinesisサービスの[エンドポイント](https://docs.aws.amazon.com/general/latest/gr/ak.html)を入力します。LocalStackを使う場合は、EMQXが同じホストで公開ポートにアクセスするなら`http://127.0.0.1:4566`、別コンテナの場合は両コンテナを同じユーザー定義Dockerネットワークに接続し、LocalStackコンテナ名`localstack`を使って`http://localstack:4566`を指定します。

   - **AWS Access Key ID** と **AWS Secret Access Key**：[認証情報の選択](#認証情報の選択)に従って入力してください。

5. **Create**をクリックする前に、**Test Connectivity**をクリックしてコネクターがAmazon Kinesis Data Streamsサービスに接続できるかテストできます。

6. 画面下部の**Create**ボタンをクリックしてコネクター作成を完了します。ポップアップで**Back to Connector List**をクリックするか、**Create Rule**をクリックしてルールとAmazon Kinesisに転送するシンクを作成できます。詳細は[Amazon Kinesisシンク付きルールの作成](#create-a-rule-with-amazon-kinesis-sink)を参照してください。

## Amazon Kinesisシンク付きルールの作成

1. EMQXダッシュボードで**Integration** -> **Rules**をクリックします。

2. 画面右上の**Create**をクリックします。

3. ルールIDに`my_rule`を入力します。

4. **SQL Editor**でルールを設定します。トピック`t/#`のMQTTメッセージをAmazon Kinesis Data Streamsに保存したい場合、以下のSQL文を使えます。

   注意：独自のSQL文を指定する場合、シンクのペイロードテンプレートで必要なすべてのフィールドを`SELECT`に含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使ってルールを検証できます。

5. + **Add Action** ボタンをクリックし、ルールでトリガーされるアクションを定義します。このアクションでEMQXはルールで処理したデータをKinesisに送信します。

6. **Type of Action**ドロップダウンから`Amazon Kinesis`を選択します。**Action**ドロップダウンはデフォルトの`Create Action`のままにします。既存のシンクがあれば選択も可能です。この例では新しいシンクを作成します。

7. シンクの名前と説明を入力します。名前は大文字・小文字の英数字の組み合わせにしてください。

8. **Connector**ドロップダウンから先ほど作成した`my_kinesis`を選択します。新しいコネクターを作成する場合はドロップダウン横のボタンをクリックしてください。設定パラメーターは[コネクターの作成](#create-a-connector)を参照してください。

9. 以下の情報を入力します。

   - **Amazon Kinesis Stream**：準備したストリーム名（例：`my_stream`）を入力します。EMQX 6.3.4以降、このフィールドはストリームARNも受け付けます。別AWSアカウントのストリームの場合は[別AWSアカウントのストリームに書き込む](#write-to-a-stream-in-another-aws-account)を参照してください。

   - **Partition Key**：パブリッシュするクライアントIDを使う場合は`${clientid}`を入力します。`${variable_name}`形式のプレースホルダーが使用可能です（次のステップの例を参照）。

10. **Payload Template**にはこの例では`${payload}`を入力します。

    - 空欄の場合、MQTTメッセージのクライアントID、トピック、ペイロードなどの可視入力をJSON形式でエンコードします。

    - 定義したテンプレートを使う場合、`${variable_name}`形式のプレースホルダーはMQTTコンテキストの対応する値に置き換えられます。例えば`${topic}`はMQTTメッセージのトピック`my/topic`に置き換わります。

11. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。これらはプライマリシンクがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

12. バッチ処理やバッファリングの調整は[高度な設定](#advanced-settings)を参照してください。

13. **Create**をクリックする前に、**Test Connectivity**をクリックしてシンクがAmazon Kinesis Data Streamsサービスに接続できるかテスト可能です。

14. **Create**ボタンをクリックしてシンク設定を完了します。新しいシンクが**Action Outputs**に追加されます。

15. **Create Rule**ページに戻り、設定内容を確認します。**Create**ボタンをクリックしてルールを生成します。

## 配信の検証

1. LocalStackを使う場合は、パブリッシュ前にLocalStackシェルで**新しい**イテレータを取得してください。AWSの場合は次のステップへ進みます。

   ```bash
   awslocal kinesis get-shard-iterator --stream-name my_stream --shard-id shardId-000000000000 --shard-iterator-type LATEST
   ```

2. MQTTクライアントのマシンでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/my_topic' -m '{"test_id":"kinesis-001","temperature":25.6}'
   ```

3. AWSではKinesis Data Viewerを使ってシンクで設定したストリームからメッセージを読み取ります。LocalStackではステップ1で取得したイテレータを使って以下のコマンドを実行します。

   ```bash
   awslocal kinesis get-records --shard-iterator '<returned-ShardIterator>'
   ```

   返されたレコードの`Data`フィールドをBase64からデコードし、`kinesis-001`を確認してください。まだレコードがない場合はレスポンスの`NextShardIterator`を次回の読み取りに使います。例示のトランスクリプトからコピーしたイテレータは再利用しないでください。

## 高度な設定

EMQX 6.3.3では、シンクは`1`から`500`レコードの**Batch Size**を受け付け、デフォルトは`100`です。デフォルトの**Batch Time**は`100ms`です。[バッチ処理](delivery.md#batching)および[バッファと有効期限設定](delivery.md#buffers-and-expiry)を参照してください。

`resource_opts`に以下の設定があります。ヘルスチェックの間隔とタイムアウトはコネクターとシンクで個別に適用されます。

| 適用対象 | 設定項目 | デフォルト | 説明 |
| --- | --- | --- | --- |
| コネクターとシンク | `health_check_interval` | `15s` | ヘルスチェックの基本間隔。 |
| コネクターとシンク | `health_check_timeout` | `60s` | 1回のヘルスチェックの最大待機時間。 |
| シンク | `health_check_interval_jitter` | `15s` | ヘルスチェックの分散を目的としたランダム遅延。 |
| シンク | `worker_pool_size` | `16` | バッファワーカーの数。 |
| シンク | `request_ttl` | `45s` | バッファされたリクエストの最大存続時間。 |
| シンク | `max_buffer_bytes` | `256MB` | ワーカーごとのバッファ容量。 |
| シンク | `query_mode` | `async` | `sync`または`async`リクエストの使用。 |
| シンク | `inflight_window` | `100` | 非同期モードで結果待ちの最大同時リクエスト数。 |

## レコードが届かない場合

ルールのマッチ数と失敗数、アクションのステータスとエラー詳細を確認してください。ルールがマッチしない場合はMQTTトピックがSQLフィルターと異なることが多いです。マッチはしているが配信されない場合は、ストリーム名やARN、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDをパブリッシュし、kinesisで確認してください。接続済みステータスだけでは配信成功を保証しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとこのテストでのみ使ったコネクターを削除してください。共有の宛先や認証情報は他のアプリケーションで使われている場合は残してください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除しない限り課金が続きます。

## 配信と障害時の動作

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTのパブリッシュ成功は、宛先での受け入れやアプリケーションでの消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をそれぞれの境界で考慮してください。
