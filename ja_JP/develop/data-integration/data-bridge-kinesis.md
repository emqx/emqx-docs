---
description: "MQTT メッセージを Kinesis データストリーム my_stream に書き込み、レコードを読み取ります。既存の AWS ストリームまたは隔離された LocalStack の例を使用します。"
---

# MQTT メッセージを Amazon Kinesis に送信する

MQTT メッセージを Kinesis データストリーム `my_stream` に書き込み、レコードを読み取ります。既存の AWS ストリームまたは隔離された LocalStack の例を使用します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- 必要な AWS リージョンに Kinesis ストリーム、または LocalStack のテストインスタンスを用意します。専用のテスト送信先と、そのアクセス権を持つ認証情報を使用します。
- このデータ統合を実行するすべての EMQX ノードから接続できるようにします。コネクター内の `127.0.0.1` は、その EMQX ノードまたはコンテナを指します。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホスト上のサービスの場合はコンテナからアクセスできるアドレスを使用します。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドは、そのマシンから EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。異なる場合は、使用するリスナーのアドレス、TLS 設定、認証情報を指定してください。

<a id="prepare-amazon-kinesis"></a>

## Amazon Kinesis を準備する

AWS でストリームを作成するか、ローカルエミュレーターを実行し、デプロイメントの認証情報の取得方法を選択します。

<a id="create-stream-in-amazon-kinesis-data-streams"></a>

### Amazon Kinesis Data Streams でストリームを作成する

以下の手順に従って AWS Management Console でストリームを作成します (詳細は[このチュートリアル](https://docs.aws.amazon.com/streams/latest/dev/how-do-i-create-a-stream.html)を参照してください)。

1. AWS Management Console にサインインし、[Kinesis コンソール](https://console.aws.amazon.com/kinesis)を開きます。

2. ナビゲーションバーでリージョンセレクターを展開し、リージョンを選択します。

3. **Create data stream** を選択します。

4. **Create Kinesis stream** ページでデータストリームの名前を入力し、容量モードとして **On-demand** を選択します。

<a id="emulate-amazon-kinesis-data-streams-locally"></a>

### Amazon Kinesis Data Streams をローカルでエミュレートする

開発とテストを容易にするため、[LocalStack](https://localstack.cloud/) を利用して Amazon Kinesis Data Streams サービスをローカルでエミュレートできます。LocalStack を使用すると、リモートのクラウドプロバイダーに接続せず、AWS アプリケーションをローカルマシンだけで実行できます。

1. Docker イメージを使用してインストールし、実行します。

   ```bash
   # To start the LocalStack docker image locally
   docker run --name localstack -p '127.0.0.1:4566:4566' -e 'KINESIS_LATENCY=0' -d localstack/localstack:2.1

   # Access the container
   docker exec -it localstack bash
   ```

2. シャードが 1 つだけの `my_stream` というストリームを作成します。

   ```bash
   awslocal kinesis create-stream --stream-name "my_stream" --shard-count 1
   ```

<a id="choose-a-credential-method"></a>

### 認証情報の取得方法を選択する

EMQX 6.3.3 以降、コネクターは ECS タスクロールまたは EC2 インスタンスロール (IMDSv2 経由) から一時的な AWS 認証情報を取得して更新できます。そのロールに対象 Kinesis ストリームへのアクセス権を付与し、アクセスキーの両方のフィールドを空のままにします。

静的な認証情報を使用するには **AWS Access Key ID** と **AWS Secret Access Key** の両方を入力します。LocalStack の場合は両フィールドに空でない値を入力します。2 つのフィールドは両方入力するか両方空にしてください。

<a id="write-to-a-stream-in-another-aws-account"></a>

### 別の AWS アカウントのストリームに書き込む <Badge type="tip" text="6.3.4+" />

別の AWS アカウントの Kinesis ストリームに書き込むには、`arn:aws:kinesis:us-east-1:123456789012:stream/my_stream` など、対象ストリームの Amazon Resource Name (ARN) を指定します。ストリーム名だけでは別のアカウントのストリームを識別できません。

1. 対象ストリームを所有する AWS アカウントで、ストリームにリソースポリシーを設定し、EMQX コネクターが使用する IAM ユーザーまたはロールにアクセス権を付与します。単一レコードの書き込みには `kinesis:PutRecord`、バッチ書き込みには `kinesis:PutRecords`、Sink のヘルスチェックには `kinesis:DescribeStreamSummary` を許可します。
2. コネクターが使用する IAM ユーザーまたはロールの AWS アカウントで、アイデンティティベースのポリシーを使用して対象ストリーム ARN に対する同じ権限を付与します。さらに、コネクターのヘルスチェック用として、IAM ユーザーまたはロール自身のアカウントで `kinesis:ListStreams` を付与します。この権限はストリームのリソースベースのポリシーでは付与できません。
3. **Amazon Kinesis Endpoint** に対象ストリームのリージョンのエンドポイントを設定します。Sink の **Amazon Kinesis Stream** (`stream_name`) にストリーム ARN を入力します。

両方のポリシーの設定については [Kinesis データストリームへのクロスアカウントアクセスに関する AWS ドキュメント](https://docs.aws.amazon.com/streams/latest/dev/controlling-access.html#sharing-data-streams)を参照してください。

<a id="create-a-connector"></a>

## コネクターの作成

1. EMQX ダッシュボードに入り、**Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで **Amazon Kinesis** を選択して **Next** をクリックします。
4. **Configuration** ステップで以下の情報を設定します。
   - 大文字、小文字、数字を組み合わせたコネクター名を入力します。例: `my_kinesis`。
   - **Amazon Kinesis Endpoint**: Kinesis サービスの[エンドポイント](https://docs.aws.amazon.com/general/latest/gr/ak.html)を入力します。[LocalStack](#emulate-amazon-kinesis-data-streams-locally) を使用する場合、EMQX が公開ポートと同じホストで動作するなら `http://127.0.0.1:4566` を使用します。EMQX が別のコンテナで実行される場合は、両コンテナを同じユーザー定義 Docker ネットワークに接続し、`http://localstack:4566` を使用します。`localstack` は LocalStack コンテナの名前です。
   - **AWS Access Key ID** と **AWS Secret Access Key**: [認証情報の取得方法を選択する](#choose-a-credential-method)に従ってください。
5. **Create** をクリックする前に **Test Connectivity** をクリックし、コネクターが Amazon Kinesis Data Streams サービスに接続できるか確認できます。
6. 下部の **Create** ボタンをクリックしてコネクターの作成を完了します。ポップアップダイアログで **Back to Connector List** をクリックするか、**Create Rule** をクリックしてルールと Sink の作成を続け、Amazon Kinesis に転送するデータを指定します。詳細は[Amazon Kinesis Sink を使用したルールの作成](#create-a-rule-with-amazon-kinesis-sink)を参照してください。

<a id="create-a-rule-with-amazon-kinesis-sink"></a>

## Amazon Kinesis Sink を使用したルールの作成

1. EMQX ダッシュボードに移動し、**Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID として `my_rule` を入力します。

4. **SQL Editor** でルールを設定します。トピック `t/#` の MQTT メッセージを Amazon Kinesis Data Streams に保存する場合は、以下の SQL 構文を使用できます。

   注: 独自の SQL 構文を指定する場合、`SELECT` 部分に Sink のペイロードテンプレートで必要なフィールドがすべて含まれていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   [ダッシュボードの SQL テスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使用してルールを確認します。

5. + **Add Action** ボタンをクリックして、ルールでトリガーされるアクションを定義します。このアクションにより EMQX はルールで処理されたデータを Kinesis に送信します。

6. **Type of Action** ドロップダウンリストから `Amazon Kinesis` を選択します。**Action** ドロップダウンはデフォルトの `Create Action` のままにします。既存の Sink がある場合は選択することもできます。この例では新しい Sink を作成します。

7. Sink の名前と説明を入力します。名前は大文字、小文字、数字を組み合わせます。

8. **Connector** ドロップダウンから先ほど作成した `my_kinesis` を選択します。ドロップダウンの隣のボタンをクリックして、新しいコネクターを作成することもできます。設定パラメーターは[コネクターの作成](#create-a-connector)を参照してください。

9. 以下の情報を入力します。

   - **Amazon Kinesis Stream**: 用意したストリーム名 (例: `my_stream`) を入力します。EMQX 6.3.4 以降、このフィールドにはストリーム ARN も指定できます。別の AWS アカウントのストリームの場合は[別の AWS アカウントのストリームに書き込む](#write-to-a-stream-in-another-aws-account)を参照してください。
   - **Partition Key**: パブリッシュ元のクライアント ID を使用するには `${clientid}` を入力します。`${variable_name}` 形式のプレースホルダーを指定できます (プレースホルダーの例は次の手順を参照してください)。

10. この例では **Payload Template** に `${payload}` を入力します。

    - 空の場合は、clientid、topic、payload など、MQTT メッセージのすべての参照可能な入力を JSON 形式にエンコードします。
    - 定義したテンプレートを使用する場合、`${variable_name}` 形式のプレースホルダーに MQTT コンテキストの対応する値が設定されます。例えば、MQTT メッセージのトピックが `my/topic` の場合、`${topic}` はその値に置き換えられます。

11. **Fallback Actions (任意)**: メッセージ配信の失敗時の信頼性を向上させるため、1 つ以上のフォールバックアクションを定義できます。メイン Sink がメッセージの処理に失敗すると、これらのアクションがトリガーされます。詳細は [フォールバックアクション](delivery.md#fallback-actions)を参照してください。

12. バッチ処理やバッファリングを調整するには[詳細設定](#advanced-settings)を参照してください。

13. **Create** をクリックする前に **Test Connectivity** をクリックし、Sink が Amazon Kinesis Data Streams サービスに接続できるか確認できます。

14. **Create** ボタンをクリックして Sink の設定を完了します。新しい Sink が **Action Outputs** に追加されます。

15. **Create Rule** ページに戻り、設定情報を確認します。**Create** ボタンをクリックしてルールを作成します。

<a id="verify-delivery"></a>

## 配信を確認する

1. LocalStack を使用する場合は、パブリッシュ前に LocalStack シェルで**新しい**イテレーターを取得します。AWS の場合は手順 2 に進みます。

   ```bash
   awslocal kinesis get-shard-iterator --stream-name my_stream --shard-id shardId-000000000000 --shard-iterator-type LATEST
   ```

2. MQTT クライアントマシンでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/my_topic' -m '{"test_id":"kinesis-001","temperature":25.6}'
   ```

3. AWS の場合は Kinesis Data Viewer を使用して Sink に設定したストリームからメッセージを読み取ります。LocalStack の場合は手順 1 のイテレーターを使用して以下のコマンドを実行します。

   ```bash
   awslocal kinesis get-records --shard-iterator '<returned-ShardIterator>'
   ```

   返されたレコードの `Data` フィールドを Base64 からデコードし、`kinesis-001` を確認します。レコードがまだ利用できない場合は、レスポンスの `NextShardIterator` を次の読み取りに使用します。サンプルの出力からコピーしたイテレーターを再利用しないでください。

<a id="advanced-settings"></a>

## 詳細設定

EMQX 6.3.3 では、Sink の **Batch Size** に `1` から `500` レコードを指定でき、デフォルトは `100` です。**Batch Time** のデフォルトは `100ms` です。[バッチ処理](delivery.md#batching)と[バッファと有効期限の設定](delivery.md#buffers-and-expiry)を参照してください。

以下は `resource_opts` の設定です。ヘルスチェックの間隔とタイムアウトはコネクターと Sink に個別に適用されます。

| 適用対象 | 設定 | デフォルト | 説明 |
| --- | --- | --- | --- |
| コネクターと Sink | `health_check_interval` | `15s` | ヘルスチェック間の基本間隔。 |
| コネクターと Sink | `health_check_timeout` | `60s` | 1 回のヘルスチェックの最大待機時間。 |
| Sink | `health_check_interval_jitter` | `15s` | ランダムな遅延を追加してヘルスチェックを分散します。 |
| Sink | `worker_pool_size` | `16` | バッファワーカーの数。 |
| Sink | `request_ttl` | `45s` | バッファリングされたリクエストの最大有効期間。 |
| Sink | `max_buffer_bytes` | `256MB` | ワーカーごとのバッファ容量。 |
| Sink | `query_mode` | `async` | `sync` または `async` リクエストを使用します。 |
| Sink | `inflight_window` | `100` | 非同期モードで結果を待機する同時リクエストの最大数。 |

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ数と失敗数のカウンターを確認し、次にアクションの状態とエラー詳細を確認します。マッチしない場合は通常、MQTT トピックと SQL フィルターが一致していません。マッチしても配信されない場合は、ストリーム名や ARN、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認します。原因を修正した後、**新しい**テスト ID をパブリッシュして Kinesis で確認してください。Connected 状態だけでは配信を確認できません。

<a id="clean-up"></a>

## クリーンアップ

まずテストルールを無効にし、次にアクションと、このテスト専用のコネクターを削除します。作成したテストレコードやリソースのみを削除し、他のアプリケーションで使用する共有の送信先と認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除されるまで課金が続く場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と失敗時の動作

[配信、バッファリング、再試行、フォールバックアクション](delivery.md)を参照してください。MQTT のパブリッシュ成功、送信先による受け入れ、アプリケーションによる消費はそれぞれ別の確認ポイントです。これらの境界における再試行、重複、容量制限、復旧を考慮してください。
