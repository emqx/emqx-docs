---
description: "MQTTペイロードをConfluent CloudのKafkaトピックに書き込み、そのトピックからレコードを消費します。"
---

# MQTTメッセージをConfluentに送信する

MQTTペイロードをConfluent CloudのKafkaトピックに書き込み、そのトピックからレコードを消費します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントが必要です。
- Confluent Cloudのクラスター、トピック、ブートストラップアドレス、および認可されたAPIキーまたはOAuth IDを準備してください。アクセス権のある別のテスト用宛先と認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`はそのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## Confluent Cloudの準備

既存のクラスターを使用し、`testtopic-in`を作成してください。**クラスター設定**でブートストラップエンドポイントをコピーします。トピックへの書き込み権限を持つサービスアカウントのAPIキーを作成し、検証用にトピックを消費できる別の認証情報を作成または使用してください。Cloud管理API用のAPIキーはKafkaクラスターAPIキーとは互換性がありません。

[Confluent CLI](https://docs.confluent.io/confluent-cli/current/install.html)をインストールし、ログインして環境とKafkaクラスターを選択します。クラスターAPIキーを対話的に保存します。

```bash
confluent login
confluent environment list
confluent environment use '<environment-id>'
confluent kafka cluster list
confluent kafka cluster use '<cluster-id>'
confluent api-key store --resource '<cluster-id>'
confluent api-key use '<api-key>' --resource '<cluster-id>'
confluent kafka topic create testtopic-in
```

角括弧内の値はクラスターの詳細に置き換えてください。`api-key store`コマンドはキーとシークレットの入力を求めます。`testtopic-in`が既に存在する場合はトピック作成をスキップしてください。

## コネクターの作成

1. EMQXダッシュボードに入り、**Integration** -> **Connectors**をクリックします。

2. ページ右上の**Create**をクリックし、コネクター選択ページで**Confluent Producer**を選択して**Next**をクリックします。

3. 名前と説明を入力します（例：`my-confluent`）。名前はコネクターに関連付けられるConfluent Sinkで使用され、クラスター内で一意である必要があります。

4. Confluent Cloudに接続するためのパラメーターを設定します：
   - **Bootstrap Hosts**：Confluent Cloudクラスター設定ページの**Endpoints**セクションからエンドポイント情報を入力します。EMQX 6.3.3以降、コネクターはIPv6専用のブローカーホスト名やIPv6アドレスを広告するブローカーをサポートします。IPv6リテラルを`bootstrap_hosts`に指定する場合は角括弧で囲みます（例：`[2001:db8::5]:9092`）。
   - **IP Family** (`socket_opts.ip_family`)：EMQX 6.3.3以降で利用可能です。
     - **Auto** (`auto`, デフォルト)：IPアドレスの場合はそのアドレスファミリーを使用。ホスト名の場合はIPv4を優先し、失敗した場合にIPv6にフォールバックします。
     - **IPv4** (`ipv4`)：IPv4のみで接続します。
     - **IPv6** (`ipv6`)：IPv6のみで接続します。

   - **Authentication**：Confluent Cloudクラスターで必要な認証方式を選択します。
     - **Basic auth**：Confluent Cloudで作成したAPIキーとAPIシークレットに対応する**Username**と**Password**を入力します。
     - **OAuth**：Confluent CloudのOAuth/OIDC設定に従い、トークンエンドポイント、クライアントID、クライアントシークレットなどのOAuthパラメーターを設定します。

       OAuth設定はKafkaコネクターと同様です。詳細は[Authentication Method](data-bridge-kafka-reference.md#authentication-method)を参照してください。

   - **Request Timeout**：EMQXがConfluentからの応答を待つ時間を秒単位で指定します。デフォルトは`30`秒です。タイムアウトを超えるとEMQXは接続が古いと判断し再接続します。値が小さすぎるとConfluentはパブリッシュ要求を受け入れても応答を遅延させる可能性があり、EMQXは再接続後に同じバッチを再送信して重複メッセージや過剰な下流データ量が発生する恐れがあります。
   - Confluent CloudにはTLSを有効にし、サーバー証明書を検証してください。

5. **Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**であることを確認します。

作成後、コネクターは自動的にConfluent Cloudに接続します。次に、このコネクターを基にしたルールを作成し、コネクターで設定したConfluentクラスターにデータを転送します。

## Confluent Sinkを使ったルールの作成

1. EMQXダッシュボードに入り、**Integration** -> **Rules**をクリックします。

2. ページ右上の**Create**をクリックします。

3. ルールIDを入力します（例：`my_rule`）。

4. トピック`t/#`からのMQTTメッセージをConfluentに転送したい場合、**SQL Editor**に以下のステートメントを入力します。

   注意：独自のSQL構文を指定する場合は、Sinkが必要とするすべてのフィールドが`SELECT`に含まれていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. + **Add Action**ボタンをクリックして、ルールでトリガーされるアクションを定義します。**Type of Action**のドロップダウンリストから`Confluent Producer`を選択し、**Action**ドロップダウンはデフォルトの`Create Action`のままにするか、既存のConfluent Producerアクションを選択します。この例では新しいルールを作成し、そこにアクションを追加します。

6. Sinkの名前と説明を対応するテキストボックスに入力します。

7. **Connector**ドロップダウンから先ほど作成した`my-confluent`コネクターを選択します。ドロップダウン横のボタンをクリックすると、ポップアップで新しいコネクターを素早く作成できます。必要な設定パラメーターは[Create a Connector](#create-a-connector)を参照してください。

8. Sinkのデータ送信方法を設定します：
   - **Kafka Topic**：`testtopic-in`を入力します。EMQX v5.7.2以降、このフィールドは動的トピック設定もサポートしています。詳細は[Configure Kafka Dynamic Topics](data-bridge-kafka-reference.md#configure-kafka-dynamic-topics)を参照してください。
   - **Kafka Headers**：Kafkaメッセージに関連するメタデータやコンテキスト情報を入力します（任意）。プレースホルダーの値はオブジェクトである必要があります。ヘッダー値のエンコードタイプは**Kafka Header Value Encod Type**のドロップダウンから選択可能です。**Add**をクリックしてキー・バリューのペアを追加できます。
   - **Message Key**：Kafkaメッセージのキーです。純粋な文字列か、プレースホルダー（`${var}`）を含む文字列を入力します。
   - **Message Value**：この例では`${payload}`を入力します。
   - **Partition Strategy**：パブリッシャーがKafkaのパーティションにメッセージを分配する方法を選択します。
   - **Compression**：Kafkaメッセージのレコードを圧縮／解凍するための圧縮アルゴリズムを指定します。

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。これらはプライマリSinkがメッセージ処理に失敗した場合にトリガーされます。詳細は[Fallback Actions](delivery.md#fallback-actions)を参照してください。

10. **高度な設定（任意）**：[Advanced Configuration](confluent-sink.md#advanced-settings)を参照してください。

11. **Create**ボタンをクリックしてSinkの作成を完了します。作成後、ページは**Create Rule**に戻り、新しいSinkがルールのアクションに追加されます。

12. ルール作成ページに戻り、Sinkが**Action Outputs**に表示されていることを確認し、**Save**をクリックします。

## 配信の検証

1. CLIマシンでConfluentコンシューマーを起動します：

   ```bash
   confluent kafka topic consume -b testtopic-in
   ```

2. MQTTクライアントマシンでパブリッシュします：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"confluent-001","temperature":25.6}'
   ```

   消費されたレコードに`confluent-001`が含まれていることを確認してください。`-b`オプションは開始位置から読み込むため過去のレコードも表示される場合があります。

## 高度な設定

ConfluentはKafkaパブリッシャーのパーティション選択、アック、リトライ、バッチ処理、バッファリングを制御します。共通パラメーターの詳細は[Kafkaリファレンス](data-bridge-kafka-reference.md#producer-parameters)の[producer buffer](data-bridge-kafka-reference.md#producer-buffer)を参照してください。

Confluentコネクターはさらに**Allow Auto Topic Creation**、**Connect Timeout**、**Start Timeout**、**Health Check Interval**、**Min Metadata Refresh Interval**、**Metadata Request Timeout**、ソケットの送受信バッファサイズ、**No Delay**、**TCP Keepalive**を公開しています。クラスターやネットワークに合わせて設定してください。本チュートリアルではトピックを事前作成しています。

**Request Timeout**はリトライ制限とは独立しています。Confluentがバッチを受け入れた後、EMQXが応答を受け取る前にタイムアウトすると、バッチが再送される可能性があります。より多くのインフライトリクエストを許可してスループットを上げると、順序性に影響を与えることがあります。共有バッファは有限で、満杯になると古いレコードを破棄します。

## レコードが届かない場合

ルールのマッチ数と失敗数を確認し、アクションの状態とエラー詳細を確認してください。ルールがマッチしない場合はMQTTトピックがSQLフィルターと異なる可能性があります。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーをチェックしてください。原因を修正したら、新しいテストIDをパブリッシュし、Confluentで確認してください。Connected状態だけでは配信を保証しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとこのテストでのみ使用したコネクターを削除してください。共有の宛先や認証情報は他のアプリケーションで使用されている場合は削除しないでください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除するまで料金が発生し続けます。

## 配信および障害時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTパブリッシュの成功は、宛先による受理やアプリケーションによる消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧を各境界で考慮してください。
