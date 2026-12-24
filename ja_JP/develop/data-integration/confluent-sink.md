---
description: "MQTTペイロードをConfluent Cloud Kafkaトピックに書き込み、そのトピックからレコードを消費します。"
---

# MQTTメッセージをConfluentに送信する

MQTTペイロードをConfluent Cloud Kafkaトピックに書き込み、そのトピックからレコードを消費します。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、およびアクション（シンク）を作成できるダッシュボードアカウントが必要です。
- Confluent Cloudクラスター、トピック、ブートストラップアドレス、および認可されたAPIキーまたはOAuth IDを準備してください。アクセス権のある別のテスト先と認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーアドレス、TLS設定、認証情報を指定してください。

## Confluent Cloudの準備

既存のクラスターを使用し、`testtopic-in`を作成します。**クラスター設定**でブートストラップエンドポイントをコピーしてください。トピックへの書き込み権限を持つサービスアカウントのAPIキーを作成し、検証用に消費を許可された別のIDを作成または使用してください。Cloud管理API用のAPIキーはKafkaクラスターAPIキーと互換性がありません。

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

角括弧内の値はクラスターの詳細に置き換えてください。キー保存コマンドはキーとシークレットの入力を求めます。`testtopic-in`が既に存在する場合はトピック作成をスキップしてください。

## コネクターの作成

1. EMQXダッシュボードにアクセスし、**Integration** -> **Connectors**をクリックします。

2. ページ右上の**Create**をクリックし、コネクター選択ページで**Confluent Producer**を選択して**Next**をクリックします。

3. 名前と説明を入力します（例：`my-confluent`）。名前はコネクターとConfluentシンクの紐付けに使われ、クラスター内で一意である必要があります。

4. Confluent Cloudへの接続に必要なパラメーターを設定します：
   - **Bootstrap Hosts**：Confluent Cloudクラスター設定ページの**Endpoints**セクションからエンドポイント情報を入力します。EMQX 6.3.3以降、IPv6のみのブローカーやIPv6アドレスを広告するブローカーに対応しています。IPv6リテラルを指定する場合は角括弧で囲みます（例：`[2001:db8::5]:9092`）。
   - **IP Family** (`socket_opts.ip_family`)：EMQX 6.3.3以降で利用可能です。
     - **Auto** (`auto`, デフォルト)：IPアドレスの場合はそのアドレスファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6にフォールバックします。
     - **IPv4** (`ipv4`)：IPv4のみで接続します。
     - **IPv6** (`ipv6`)：IPv6のみで接続します。

   - **Authentication**：Confluent Cloudクラスターが要求する認証方式を選択します。
     - **Basic auth**：Confluent Cloudで作成したAPIキーとAPIシークレットに対応する**Username**と**Password**を入力します。
     - **OAuth**：Confluent CloudのOAuth/OIDC設定に従い、トークンエンドポイント、クライアントID、クライアントシークレットなどのOAuthパラメーターを設定します。

       OAuth設定はKafkaコネクターと同じです。詳細は[Authentication Method](data-bridge-kafka-reference.md#authentication-method)を参照してください。

   - **Request Timeout**：EMQXがConfluentからの応答を待つ時間を秒単位で指定します。デフォルトは`30`秒です。タイムアウトを超えるとEMQXは接続を古いとみなし再確立します。値が小さすぎるとConfluentはパブリッシュ要求を受け入れても応答を遅延させることがあり、EMQXは再接続後に再送信して重複メッセージや過剰な下流データ量を引き起こす可能性があります。
   - Confluent CloudにはTLSを有効にし、サーバー証明書を検証してください。

5. **Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

作成後、コネクターは自動的にConfluent Cloudに接続します。次に、このコネクターを基にルールを作成し、Confluentクラスターにデータを転送します。

## Confluentシンクを使ったルールの作成

1. EMQXダッシュボードに入り、**Integration** -> **Rules**をクリックします。

2. 右上の**Create**をクリックします。

3. ルールIDを入力します（例：`my_rule`）。

4. トピック`t/#`からのMQTTメッセージをConfluentに転送したい場合、**SQL Editor**に以下の文を入力します。

   注：独自のSQL構文を指定する場合、`SELECT`部分にシンクが必要とするすべてのフィールドを含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. + **Add Action**ボタンをクリックして、ルールによってトリガーされるアクションを定義します。**Type of Action**のドロップダウンリストから`Confluent Producer`を選択し、**Action**のドロップダウンはデフォルトの`Create Action`のままにするか、既存のConfluent Producerアクションを選択します。この例では新しいルールを作成し、アクションを追加します。

6. シンクの名前と説明を対応するテキストボックスに入力します。

7. **Connector**のドロップダウンから先ほど作成した`my-confluent`コネクターを選択します。ドロップダウン横のボタンをクリックすると、ポップアップで新しいコネクターを素早く作成できます。設定パラメーターは[コネクターの作成](#create-a-connector)を参照してください。

8. シンクのデータ送信方法を設定します：
   - **Kafka Topic**：`testtopic-in`を入力します。EMQX v5.7.2以降、このフィールドは動的トピック設定にも対応しています。詳細は[Kafkaの動的トピック設定](data-bridge-kafka-reference.md#configure-kafka-dynamic-topics)を参照してください。
   - **Kafka Headers**：Kafkaメッセージに関連するメタデータやコンテキスト情報を入力します（任意）。プレースホルダーの値はオブジェクトである必要があります。ヘッダー値のエンコードタイプは**Kafka Header Value Encod Type**のドロップダウンから選択可能です。**Add**をクリックしてキー・バリューのペアを追加できます。
   - **Message Key**：Kafkaメッセージのキーです。純粋な文字列か、プレースホルダー（${var}）を含む文字列を入力できます。
   - **Message Value**：この例では`${payload}`を入力します。
   - **Partition Strategy**：パブリッシャーがKafkaパーティションにメッセージを分配する方法を選択します。
   - **Compression**：Kafkaメッセージ内のレコードを圧縮／解凍するための圧縮アルゴリズムを指定します。

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

10. **詳細設定（任意）**：詳細は[詳細設定](confluent-sink.md#advanced-settings)を参照してください。

11. **Create**ボタンをクリックしてシンクの作成を完了します。作成後は**Create Rule**画面に戻り、新しいシンクがルールアクションに追加されます。

12. ルール作成画面でシンクが**Action Outputs**に表示されていることを確認し、**Save**をクリックします。

## 配信の検証

1. CLIマシンでConfluentコンシューマーを起動します：

   ```bash
   confluent kafka topic consume -b testtopic-in
   ```

2. MQTTクライアントマシンでパブリッシュします：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"confluent-001","temperature":25.6}'
   ```

   消費されたレコードに`confluent-001`が含まれていることを確認してください。`-b`オプションは先頭から読み込むため、過去のレコードも表示される場合があります。

## 詳細設定

ConfluentはKafkaパブリッシャーのパーティション選択、アック、リトライ、バッチ処理、バッファリングを制御します。共通パラメーターの詳細は[Kafkaリファレンス](data-bridge-kafka-reference.md#producer-parameters)および[パブリッシャーバッファ](data-bridge-kafka-reference.md#producer-buffer)を参照してください。

Confluentコネクターはさらに、**Allow Auto Topic Creation**、**Connect Timeout**、**Start Timeout**、**Health Check Interval**、**Min Metadata Refresh Interval**、**Metadata Request Timeout**、ソケット送受信バッファサイズ、**No Delay**、**TCP Keepalive**を公開しています。クラスターやネットワークに合わせて設定してください。本チュートリアルではトピックを事前作成しています。

**Request Timeout**はリトライ制限とは独立しています。Confluentがバッチを受け入れた後、EMQXが応答を受信する前にタイムアウトすると、バッチが再送される可能性があります。インフライトリクエストを増やしてスループットを上げると順序性に影響することがあります。共有バッファは有限で、満杯になると古いレコードを破棄します。

## レコードが届かない場合

ルールのマッチ数と失敗数を確認し、アクションの状態とエラー詳細を調べてください。ルールがマッチしない場合は、MQTTトピックがSQLフィルターと異なることが多いです。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDでパブリッシュし、Confluentで確認してください。接続済みの状態だけでは配信保証にはなりません。

## クリーンアップ

まずテストルールを無効化し、次にそのアクションとテスト専用のコネクターを削除してください。作成したテストレコードやリソースのみを削除し、他のアプリケーションで共有している宛先や認証情報は残してください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除するまで料金が発生し続けます。

## 配信および失敗時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTのパブリッシュ成功は、宛先の受け入れやアプリケーションによる消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をこれらの境界で計画してください。
