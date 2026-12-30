---
description: "MQTTメッセージをmy_stream Kinesisデータストリームに書き込み、レコードを読み返します。既存のAWSストリームまたは独立したLocalStackの例のいずれかを選択してください。"
---

# MQTTメッセージをAmazon Kinesisに送信する

MQTTメッセージを`my_stream` Kinesisデータストリームに書き込み、レコードを読み返します。既存のAWSストリームまたは独立したLocalStackの例のいずれかを選択してください。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントが必要です。
- 必要なAWSリージョンにKinesisストリーム、またはLocalStackテストインスタンスを準備してください。別のテスト先とそれにアクセスできる認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのラップトップではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## Amazon Kinesisの準備

AWSでストリームを作成するか、ローカルエミュレーターを実行し、デプロイメントに応じた認証方法を選択してください。

### Amazon Kinesis Data Streamsでのストリーム作成

以下の手順に従い、AWSマネジメントコンソールからストリームを作成してください（詳細は[こちらのチュートリアル](https://docs.aws.amazon.com/streams/latest/dev/how-do-i-create-a-stream.html)を参照）。

1. AWSマネジメントコンソールにサインインし、[Kinesisコンソール](https://console.aws.amazon.com/kinesis)を開きます。

2. ナビゲーションバーでリージョンセレクターを展開し、リージョンを選択します。

3. **Create data stream** を選択します。

4. **Create Kinesis stream** ページでデータストリーム名を入力し、**On-demand** キャパシティモードを選択します。

### Amazon Kinesis Data Streamsのローカルエミュレーション

開発とテストを容易にするために、[LocalStack](https://localstack.cloud/)を使ってAmazon Kinesis Data Streamsサービスをローカルでエミュレートできます。LocalStackを使うと、AWSアプリケーションをリモートクラウドプロバイダーに接続せずにローカルマシン上で完全に実行可能です。

1. Dockerイメージを使ってインストールおよび起動します。

   ```bash
   # LocalStackのDockerイメージをローカルで起動
   docker run --name localstack -p '127.0.0.1:4566:4566' -e 'KINESIS_LATENCY=0' -d localstack/localstack:2.1

   # コンテナにアクセス
   docker exec -it localstack bash
   ```

2. シャード数1の`my_stream`ストリームを作成します。

   ```bash
   awslocal kinesis create-stream --stream-name "my_stream" --shard-count 1
   ```

### 認証情報の選択

EMQX 6.3.3以降、コネクターはIMDSv2経由でECSタスクロールまたはEC2インスタンスロールから一時的なAWS認証情報を取得・更新できます。そのロールに対象のKinesisストリームへのアクセス権を付与し、両方のアクセスキー欄を空欄にしてください。

静的認証情報を使う場合は、**AWS Access Key ID** と **AWS Secret Access Key** の両方を入力してください。LocalStackの場合は両欄に空でない値を入力してください。両方の欄はどちらも入力するか、両方空欄にする必要があります。

### 別のAWSアカウントのストリームに書き込む

別のAWSアカウントのKinesisストリームに書き込む場合、ストリーム名だけでは識別できないため、対象ストリームのARN（例：`arn:aws:kinesis:us-east-1:123456789012:stream/my_stream`）を指定してください。

1. 対象ストリームを所有するAWSアカウントで、EMQXコネクターが使用するIAMユーザーまたはロールに対し、ストリームのリソースポリシーでアクセス権を設定します。単一レコード書き込みには`kinesis:PutRecord`、バッチ書き込みには`kinesis:PutRecords`、シンクのヘルスチェックには`kinesis:DescribeStreamSummary`を許可してください。

2. コネクターが使用するIAMユーザーまたはロールのAWSアカウントで、対象ストリームARNに対して同じ権限をアイデンティティベースポリシーで付与します。また、コネクターのヘルスチェック用に自身のアカウントで`kinesis:ListStreams`を付与してください。ストリームのリソースベースポリシーではこの権限を付与できません。

3. **Amazon Kinesis Endpoint** に対象ストリームのリージョンのエンドポイントを設定します。シンクの **Amazon Kinesis Stream** (`stream_name`) にストリームARNを入力してください。

両方のポリシー設定の詳細は[AWSドキュメントのクロスアカウントアクセス](https://docs.aws.amazon.com/streams/latest/dev/controlling-access.html#sharing-data-streams)を参照してください。

## コネクターの作成

1. EMQXダッシュボードに入り、**Integration** -> **Connectors** をクリックします。

2. ページ右上の **Create** をクリックします。

3. **Create Connector** ページで **Amazon Kinesis** を選択し、**Next** をクリックします。

4. **Configuration** ステップで以下を設定します：
   - コネクター名を入力します。英数字の大文字・小文字の組み合わせとしてください（例：`my_kinesis`）。
   - **Amazon Kinesis Endpoint**：Kinesisサービスの[エンドポイント](https://docs.aws.amazon.com/general/latest/gr/ak.html)を入力します。[LocalStack](#amazon-kinesis-datastreamsのローカルエミュレーション)を使う場合、EMQXが同じホストで動作しているなら`http://127.0.0.1:4566`を使用します。別コンテナの場合は両コンテナを同じユーザー定義Dockerネットワークに接続し、LocalStackコンテナ名を使って`http://localstack:4566`を指定してください。
   - **AWS Access Key ID** と **AWS Secret Access Key**：[認証情報の選択](#認証情報の選択)に従って入力してください。

5. **Create**をクリックする前に、**Test Connectivity**をクリックしてコネクターがAmazon Kinesis Data Streamsサービスに接続できるかテストできます。

6. **Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**になっていることを確認してください。詳細は[Amazon Kinesisシンクを使ったルール作成](#create-a-rule-with-amazon-kinesis-sink)を参照してください。

## Amazon Kinesisシンクを使ったルールの作成

1. EMQXダッシュボードで**Integration** -> **Rules**をクリックします。

2. ページ右上の**Create**をクリックします。

3. ルールIDに`my_rule`と入力します。

4. **SQL Editor**でルールを設定します。トピック`t/#`のMQTTメッセージをAmazon Kinesis Data Streamsに保存したい場合、以下のSQL文を使用できます。

   注意：独自のSQL文を指定する場合、`SELECT`部分にシンクのペイロードテンプレートで必要なすべてのフィールドを含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使ってルールを検証できます。

5. + **Add Action** ボタンをクリックし、ルールでトリガーされるアクションを定義します。このアクションでEMQXはルールで処理したデータをKinesisに送信します。

6. **Type of Action**ドロップダウンから`Amazon Kinesis`を選択します。**Action**ドロップダウンはデフォルトの`Create Action`のままにします。既存のシンクを選択することもできますが、この例では新しいシンクを作成します。

7. シンクの名前と説明を入力します。名前は英数字の大文字・小文字の組み合わせにしてください。

8. **Connector**ドロップダウンから先ほど作成した`my_kinesis`を選択します。ドロップダウン横のボタンで新規コネクターを作成することも可能です。設定パラメーターは[コネクターの作成](#コネクターの作成)を参照してください。

9. 以下の情報を入力します：

   - **Amazon Kinesis Stream**：準備したストリーム名（例：`my_stream`）を入力します。ARNも指定可能です。別アカウントのストリームの場合は[別アカウントのストリームに書き込む](#別のawsアカウントのストリームに書き込む)を参照してください。
   - **Partition Key**：`${clientid}`を入力してパブリッシュしたクライアントIDを使用します。`${variable_name}`形式のプレースホルダーが使用可能です（次のステップで例を示します）。

10. **Payload Template**にはこの例では`${payload}`を入力します。

    - 空欄の場合、MQTTメッセージのclientid、topic、payloadなどの可視入力をJSON形式でエンコードします。
    - 定義済みテンプレートを使用する場合、`${variable_name}`形式のプレースホルダーはMQTTコンテキストの対応する値に置き換えられます。例：`${topic}`はMQTTメッセージのトピックが`my/topic`なら`my/topic`に置換されます。

11. **Fallback Actions（オプション）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。これらはプライマリシンクがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

12. バッチ処理やバッファリングの調整は[詳細設定](#advanced-settings)を参照してください。

13. **Create**をクリックする前に、**Test Connectivity**をクリックしてシンクがAmazon Kinesis Data Streamsサービスに接続できるかテストできます。

14. **Create**ボタンをクリックしてシンクの設定を完了します。新しいシンクが**Action Outputs**に追加されます。

15. **Create Rule**ページに戻り、設定内容を確認します。**Create**ボタンをクリックしてルールを生成します。

## 配信の検証

1. LocalStackを使用する場合は、パブリッシュ前にLocalStackシェルで**新しい**イテレータを取得してください。AWSの場合はステップ2に進みます。

   ```bash
   awslocal kinesis get-shard-iterator --stream-name my_stream --shard-id shardId-000000000000 --shard-iterator-type LATEST
   ```

2. MQTTクライアントのマシンでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/my_topic' -m '{"test_id":"kinesis-001","temperature":25.6}'
   ```

3. AWSではKinesis Data Viewerを使ってシンクで設定したストリームからメッセージを読み取ります。LocalStackではステップ1で取得したイテレータを使い、以下のコマンドを実行します。

   ```bash
   awslocal kinesis get-records --shard-iterator '<returned-ShardIterator>'
   ```

   返されたレコードの`Data`フィールドをBase64からデコードし、`kinesis-001`が含まれていることを確認してください。レコードがまだない場合は、レスポンスの`NextShardIterator`を次回の読み取りに使用してください。例のトランスクリプトからコピーしたイテレータを再利用しないでください。

## 詳細設定

EMQX 6.3.3では、シンクは`1`から`500`までの**Batch Size**を受け付け、デフォルトは`100`です。デフォルトの**Batch Time**は`100ms`です。[バッチ処理](delivery.md#batching)および[バッファと有効期限設定](delivery.md#buffers-and-expiry)を参照してください。

`resource_opts`にこれらの設定が含まれます。ヘルスチェックの間隔とタイムアウトはコネクターとシンクで別々に適用されます。

| 適用先 | 設定項目 | デフォルト | 説明 |
| --- | --- | --- | --- |
| コネクターとシンク | `health_check_interval` | `15s` | ヘルスチェックの基本間隔。 |
| コネクターとシンク | `health_check_timeout` | `60s` | 1回のヘルスチェックの最大待機時間。 |
| シンク | `health_check_interval_jitter` | `15s` | ヘルスチェックの分散のためのランダム遅延。 |
| シンク | `worker_pool_size` | `16` | バッファワーカーの数。 |
| シンク | `request_ttl` | `45s` | バッファされたリクエストの最大寿命。 |
| シンク | `max_buffer_bytes` | `256MB` | ワーカーごとのバッファ容量。 |
| シンク | `query_mode` | `async` | `sync`または`async`リクエストの使用。 |
| シンク | `inflight_window` | `100` | 非同期モードで結果待ちの最大同時リクエスト数。 |

## レコードが届かない場合

ルールのマッチ数と失敗数、アクションのステータスおよびエラー詳細を確認してください。ルールがマッチしない場合はMQTTトピックがSQLフィルターと異なる可能性があります。マッチはしているが配信されない場合は、ストリーム名やARN、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、**新しい**テストIDをパブリッシュし、kinesisで確認してください。Connectedステータスだけでは配信を保証しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとこのテストでのみ使用したコネクターを削除してください。作成したテストレコードやリソースのみを削除し、他のアプリケーションで共有している宛先や認証情報は保持してください。検証後はローカルテスト用コンテナを停止してください。クラウドリソースは削除しない限り課金が続く可能性があります。

## 配信および障害時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTのパブリッシュ成功は、宛先での受け入れやアプリケーションでの消費とは異なるチェックポイントです。リトライ、重複、容量制限、回復をこれらの境界で考慮してください。
