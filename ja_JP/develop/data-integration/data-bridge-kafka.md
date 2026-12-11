# Stream MQTT Data into Apache Kafka

[Apache Kafka](https://kafka.apache.org/) は、高スループットかつリアルタイムのデータ処理を目的とした広く利用されているオープンソースの分散イベントストリーミングプラットフォームです。しかし、Kafkaクライアントは安定したネットワーク接続と高いシステムリソースを必要とするため、エッジIoT通信には適していません。IoTシナリオでは、デバイスは一般的に軽量なMQTTプロトコルを使用して、不安定なネットワーク上でも効率的にデータを送信します。

EMQXはMQTTとKafka/[Confluent](https://www.confluent.io/)を統合し、IoTデバイスとバックエンドシステム間のシームレスなデータストリーミングを実現します。MQTTメッセージはKafkaトピックに取り込まれ、リアルタイム処理、保存、分析に利用できるほか、Kafkaトピックからのデータを消費してMQTTクライアントに配信し、タイムリーなアクションをトリガーすることも可能です。

<img src="./assets/kafka_bridge.jpg" alt="kafka_bridge" style="zoom:67%;" />

本ページではEMQXとKafkaのデータ統合について紹介し、統合の作成と検証手順を段階的に解説します。

## 仕組み

Apache Kafkaデータ統合はEMQXに組み込まれた機能で、MQTTベースのIoTデータをKafkaにストリームし、下流処理や分析に活用します。組み込みの[ルールエンジン](./rules.md)を活用することで、カスタムコードなしにデータのフィルタリング、変換、ルーティングが可能です。

以下の図は、自動車IoTシナリオにおける典型的なEMQX–Kafka統合アーキテクチャを示しています。

<img src="./assets/kafka_architecture.png" alt="kafka_architecture" style="zoom:67%;" />

<!-- 将数据流入或流出 Apache Kafka 需要分别创建 Kafka Sink（向 Kafka 发送消息）和 Kafka Source（从 Kafka 接收消息）。以 Sink 为例，其工作流程如下： -->

Apache Kafkaにデータを流入または流出させるには、Kafka Sink（Kafkaへメッセージを送信）またはKafka Source（Kafkaからメッセージを受信）を作成します。以下はKafka Sinkのワークフローです：

1. **メッセージ取り込み**：車両に接続されたIoTデバイスはEMQXにMQTT接続を確立し、定期的に状態データを含むメッセージをパブリッシュします。EMQXがメッセージを受信すると、ルールエンジンでルールマッチングを開始します。
2. **ルールベース処理**：マッチしたルールは、定義された通りにペイロードのフィルタリング、変換、または強化を行います。
3. **Kafkaへのデータ転送**：ルールエンジンで定義されたルールは、メッセージをKafkaに転送するアクションをトリガーします。Kafka Sinkを使い、MQTTトピックを事前定義されたKafkaトピックにマッピングし、処理済みのメッセージとデータをKafkaトピックに書き込みます。

Kafkaにデータが取り込まれた後は、以下のように複数の方法で消費・処理できます：

- バックエンドサービスがKafkaトピックからリアルタイムデータストリームを直接消費。
- Kafka Streamsを使ったリアルタイム集約、相関分析、解析。
- Kafka ConnectによるMySQLやElasticsearchなど外部システムへの転送と保存・追加処理。

## 特長とメリット

Apache Kafkaとのデータ統合は以下の特長とメリットを提供します：

- **信頼性の高い双方向IoTデータメッセージング**：EMQXは不安定なネットワーク環境でもMQTTメッセージをKafkaへ確実に転送し、バックエンドからのKafkaメッセージを接続中のIoTクライアントに配信します。
- **ペイロード変換**：メッセージはKafkaに転送される前にSQLルールでフィルタリング、強化、変換が可能です。
- **効果的なトピックマッピング**：MQTTトピックやユーザープロパティをKafkaトピックやヘッダーに柔軟にマッピングでき、一対一、一対多、ワイルドカードベースのマッピングをサポートします。
- **柔軟なパーティション選択戦略**：MQTTトピックやクライアントに基づいて同じKafkaパーティションにメッセージを転送します。
- **高スループット処理**：同期・非同期のKafka書き込みをサポートし、異なるワークロードシナリオでレイテンシとスループットのバランスを調整可能です。
- **ランタイムメトリクス**：各SinkおよびSourceの総メッセージ数、成功/失敗数、現在のレートなどのランタイムメトリクスを閲覧可能です。
- **動的設定**：ダッシュボードまたは設定ファイルでSinkおよびSourceを動的に設定できます。

これらの機能により、効率的なデータ取り込みと管理を備えたスケーラブルでレジリエントなIoTデータプラットフォームを構築できます。

## はじめる前に

このセクションでは、EMQXダッシュボードでKafka SinkおよびSourceを作成する前に必要な準備を説明します。

### 前提条件

- EMQXデータ統合の[ルール](./rules.md)に関する知識
- [データ統合](./data-bridges.md)に関する知識

### Kafkaサーバーのセットアップ

ここではmacOSを例にインストールと起動手順を示します。以下のコマンドでKafkaをインストールし起動できます：

```bash
wget https://archive.apache.org/dist/kafka/3.3.1/kafka_2.13-3.3.1.tgz

tar -xzf  kafka_2.13-3.3.1.tgz

cd kafka_2.13-3.3.1

# KRaftモードでKafkaを起動
KAFKA_CLUSTER_ID="$(bin/kafka-storage.sh random-uuid)"

bin/kafka-storage.sh format -t $KAFKA_CLUSTER_ID -c config/kraft/server.properties

bin/kafka-server-start.sh config/kraft/server.properties
```

詳細な操作手順は[Kafkaドキュメントのクイックスタート](https://kafka.apache.org/41/getting-started/quickstart/)を参照してください。

### Kafkaトピックの作成

EMQXでデータ統合を作成する前に、関連するKafkaトピックを作成しておく必要があります。以下のコマンドでKafkaに2つのトピック `testtopic-in`（Sink用）と `testtopic-out`（Source用）を作成します。

```bash
bin/kafka-topics.sh --create --topic testtopic-in --bootstrap-server localhost:9092

bin/kafka-topics.sh --create --topic testtopic-out --bootstrap-server localhost:9092
```

## Kafkaプロデューサーコネクターの作成

Kafka Sinkアクションを追加する前に、EMQXとKafkaの接続を確立するためにKafkaプロデューサーコネクターを作成します。

1. EMQXダッシュボードで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックし、コネクター選択画面で **Kafka Producer** を選択して **Next** をクリックします。

3. 名前と説明を入力します。例：`my-kafka`。名前はKafka Sinkとコネクターを紐づけるために使用し、クラスター内で一意である必要があります。

4. Kafka接続に必要なパラメータを設定します：
   - **Bootstrap Hosts**：`127.0.0.1:9092` を入力します。この例ではEMQXとKafkaが同一マシン上で動作している想定です。異なるマシンの場合は実際のKafkaブローカーアドレスを入力してください。EMQX 6.1.5以降はIPv6アドレスを角括弧で囲んで指定可能です（例：`[::1]:9092`）。

   - **IP Family**：EMQX 6.1.5以降、Kafkaブローカーへの接続に使用するIPアドレスファミリーを選択できます：

     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。

   - **Authentication**：Kafkaクラスターの認証方式を選択します。以下の方式をサポートしています：

     - `None`：認証なし。
     - `AWS IAM for MSK`：EMQXがAmazon EC2上にデプロイされている場合のAmazon MSKクラスター接続用。
     - `OAuth`：OAuth 2.0ベースの認証で、OAuthまたはOIDC対応Kafkaクラスターに接続。
     - `Basic Auth`：ユーザー名とパスワードによる認証。メカニズム（`plain`、`scram_sha_256`、`scram_sha_512`）の選択が必要。
     - `Kerberos`：Kerberos（GSSAPI）認証。Kerberosプリンシパルとキータブファイルの指定が必要。

     詳細は[認証方式](#authentication-method)を参照してください。

   - 暗号化接続を確立する場合は、**Enable TLS** トグルをオンにします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。
   - **Request Timeout**：Kafkaへのリクエスト応答待機時間（秒）。デフォルトは30秒。タイムアウト超過で接続が古くなったと判断され再接続されます。短すぎるとKafkaがリクエストを受理しても応答を遅延させ、EMQXが再接続後に再送することで重複メッセージや過剰な下流データ量が発生する可能性があります。

   - **Advanced Settings**（任意）：[高度な設定](#advanced-configurations)を参照してください。

5. **Create** をクリックする前に、**Test Connection** をクリックしてKafkaサーバーへの接続をテストできます。

6. **Create** ボタンをクリックしてコネクター作成を完了します。

作成後、コネクターは自動的にKafkaに接続します。次に、このコネクターを基にルールを作成し、Kafkaクラスターへデータを転送します。

### 認証方式

EMQXでKafkaコネクターを作成する際、Kafkaクラスターのセキュリティ設定に応じて以下の認証方式を選択できます：

- **None**：認証不要。

- **MSK IAM**：EMQXがAmazon EC2上にデプロイされている場合のAmazon MSKクラスター接続用。

  この方式はEC2インスタンスのメタデータサービスを利用し、IAMポリシーに基づく認証トークンを生成します。

  ::: tip 重要

  MSK IAM認証は、EMQXがEC2インスタンス上で動作しMSKクラスターに接続する場合のみサポートされます。これはEC2インスタンスメタデータサービスに依存しているためです。

  `iptables`や`nftables`でホストレベルのアウトバウンドフィルタリングを行う場合、`169.254.169.254`へのアクセスをブロックしないでください。EMQXはMSK IAM認証のためにインスタンスメタデータサービスにアクセスする必要があります。同様の例外は、S3、S3 Tables、DynamoDB、KinesisなどEC2メタデータから認証情報を取得するAWSベースの他のコネクターにも適用されます。詳細は[ルールエンジンポリシーとファイアウォールルールによるSSRF緩和](../../guides/cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)を参照してください。

  :::

- **OAuth**：OAuth 2.0ベースの認証で、OAuthまたはOIDC対応のKafkaクラスター（Confluent CloudやOAuth有効な自己管理Kafkaなど）に接続します。

  EMQXはOAuth 2.0クライアントとして動作し、OAuth認可サーバーから定期的にアクセストークンを取得します。これらのトークンをSASL/OAUTHBEARERメカニズムでKafkaブローカー認証に使用します。

  必須項目：

  - **OAuth Grant Type**：アクセストークン取得に使用するOAuth 2.0のグラントタイプ（現状は`client_credentials`のみ対応）。
  - **OAuth Token Endpoint URI**：OAuth/OIDCプロバイダーのトークンエンドポイントURI。EMQXはここにトークンリクエストを送信します。
  - **OAuth Client ID**：OAuth認可サーバーに登録されたクライアントID。
  - **OAuth Client Secret**：クライアントIDに紐づくクライアントシークレット。トークン取得時の認証に使用。
  - **OAuth Request Scope**：（任意）トークンリクエストに含めるスコープ。
  - **SASL Extensions**：（高度な設定、任意）

    認証時にSASL拡張として送信する追加のキー・バリュー。Confluent Cloudなど一部Kafkaプロバイダーでメタデータ（例：`logicalCluster`、`identityPoolId`）を渡すために必要です。

    拡張の種類と値はKafkaクラスターやOAuthプロバイダーの設定に依存します。Confluent CloudのOAuth/OIDC認証の詳細は[公式ドキュメント](https://docs.confluent.io/cloud/current/security/authenticate/workload-identities/identity-providers/oauth/overview.html)を参照してください。

- **Basic Auth**：ユーザー名とパスワードによる認証。

  選択時は以下を指定します：
  - **Mechanism**：`plain`、`scram_sha_256`、`scram_sha_512`から選択。
  - **Username** と **Password**：Kafkaクラスター認証用の資格情報。

- **Kerberos**：Kerberos GSSAPI認証。

  必須項目：
  - **Kerberos Principal**：認証に使用するKerberosプリンシパル。
  - **Kerberos Keytab File**：非対話認証用のキータブファイルパス。

  ::: tip 重要

  Kerberosキータブファイルは全EMQXノードで同一パスに配置し、EMQXサービスユーザーに読み取り権限が必要です。

  :::

## Kafka Sinkを使ったルールの作成

このセクションでは、MQTTトピック `t/#` からのメッセージを処理し、Kafka Sinkを使ってKafkaの `testtopic-in` トピックに送信するルールの作成方法を示します。

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. **SQL Editor** に以下のステートメントを入力します。これはトピック `t/#` のMQTTメッセージをKafkaに転送する例です。

   注意：独自のSQLを指定する場合は、Sinkが必要とするすべてのフィールドを`SELECT`句に含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   ::: tip

   初心者の方は **SQL Examples** や **Try It Out** をクリックしてSQLルールを学習・テストできます。

   :::

   ::: tip

   EMQX v5.7.2からルールSQLで環境変数を読み取る機能が追加されました。詳細は[ルールSQLで環境変数を使う](#use-environment-variables)を参照してください。

   :::

5. **Create Rule** ページで + **Add Action** をクリックしてルールの出力アクションを定義します。

6. **Type of Action** ドロップダウンから `Kafka Producer` を選択します。

   **Action** ドロップダウンはデフォルトの `Create Action` のままにします。

   > 既存のSinkを選択することも可能ですが、この例では新規作成します。

7. **Name** と任意で **Description** を入力します。

8. **Connector** ドロップダウンから先ほど作成した `my-kafka` コネクターを選択します。必要に応じて新規作成も可能です。[Kafkaプロデューサーコネクターの作成](#create-a-kafka-producer-connector)を参照してください。

9. Sinkのデータ送信方法を設定します：

      - **Kafka Topic**：メッセージをパブリッシュするKafkaトピック。`testtopic-in` を入力します。EMQX v5.7.2以降は動的トピック設定もサポートしています。[変数テンプレートの使用](#use-variable-templates)を参照してください。
      - **Kafka Headers**：Kafkaメッセージに付加する任意のキー・バリュー形式のメタデータ。ヘッダー値はオブジェクトに解決される必要があります。**Kafka Header Value Encode Type** でエンコード方式を選択し、**Add** ボタンで複数追加可能です。
      - **Message Key**：Kafkaメッセージのキー。パーティション分散やメッセージ順序付けに使用されます。静的文字列またはプレースホルダー（例：`${.clientid}`）を含めることができます。
      - **Message Value**：テンプレートからレンダリングされるKafkaメッセージのペイロード。静的文字列またはプレースホルダー（例：`${.}`）を使い、ルールコンテキストから動的に生成可能です。テンプレートが`NULL`（例：参照フィールドが存在しない場合）に解決されると、空文字列ではなくKafkaの`NULL`値が生成されます。
      - **Message Timestamp**：Kafkaメッセージのタイムスタンプ。固定値またはプレースホルダー（例：`${timestamp}`）を使ってルール出力から動的に設定可能です。
      - **Partition Strategy**：プロデューサーがKafkaパーティションにメッセージを分散する方法を選択します。
      - **Partitions Limit**：プロデューサーがメッセージを送信できる最大パーティション数を制限します。有効にすると、全パーティションではなく指定数のパーティションにのみ分散します。
      - **Compression**：Kafkaメッセージのレコード圧縮・解凍に使用する圧縮アルゴリズムを指定します。

10. **Fallback Actions**（任意）：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

11. **Advanced Settings**（任意）：[高度な設定](#advanced-configuration)を参照してください。

12. **Create** ボタンをクリックしてSinkの作成を完了します。作成後、ページは **Create Rule** に戻り、新規Sinkがルールアクションに追加されます。

13. **Create** ボタンをクリックしてルール作成を完了します。

![kafka_producer_bridge](./assets/kafka_producer_bridge.png)

これでルールが正常に作成され、**Integration** -> **Rules** ページで新規ルールを確認でき、**Actions(Sink)** タブで新規KafkaプロデューサーSinkも確認できます。

また、**Integration** -> **Flow Designer** をクリックしてトポロジーを表示できます。トポロジーでは、トピック `t/#` のメッセージがルール `my_rule` によって解析されKafkaに送信・保存される様子を直感的に確認できます。

### Kafka動的トピックの設定

EMQX v5.7.2以降、Kafka Producer Sink設定で環境変数や変数テンプレートを使いKafkaトピックを動的に設定できます。本節ではこれら2つのユースケースを紹介します。

#### 環境変数の利用

EMQX v5.7.2では、ルールSQL処理段階で[環境変数](../../guides/configuration/configuration.md#environment-variables)から取得した値をメッセージ内のフィールドに動的に割り当てる機能が追加されました。この機能はルールエンジンの組み込みSQL関数[getenv](./rule-sql-builtin-functions.md#system-function)を使い、EMQXの環境変数を取得します。取得した値はSQL処理結果にセットされます。この機能を応用し、Kafka SinkルールアクションのKafkaトピック設定でルール出力結果のフィールドを参照してトピックを設定できます。以下はその例です：

::: tip 注意

ルールエンジンで使用する環境変数名は、他のシステム環境変数の漏洩防止のため、必ず接頭辞 `EMQXVAR_` を付ける必要があります。例えば、`getenv`関数で読み取る変数名が `KAFKA_TOPIC` の場合、環境変数名は `EMQXVAR_KAFKA_TOPIC` としてください。

:::

1. Kafkaを起動し、トピック `testtopic-in` を事前作成します。[はじめる前に](#before-you-start)の手順を参照してください。

2. EMQXを起動し環境変数を設定します。zipインストールの場合は起動時に直接環境変数を指定可能です。例としてKafkaトピック `testtopic-in` を環境変数 `EMQXVAR_KAFKA_TOPIC` に設定します：

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. コネクターを作成します。[Kafkaプロデューサーコネクターの作成](#create-a-kafka-producer-connector)を参照してください。

4. Kafka Sinkルールを設定し、**SQL Editor** に以下を入力します：

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

   ![kafka_dynamic_topic_sql](./assets/kafka_dynamic_topic_sql.png)

5. SQLテストを有効にし、環境変数値 `testtopic-in` が正常に取得できることを確認します。

   ![kafka_dynamic_topic_sql_test](./assets/kafka_dynamic_topic_sql_test.png)

6. Kafka Producer Sinkへのアクションを追加します。ルールの右側の **Action Outputs** で **Add Action** をクリックします。

   - **Connector**：先ほど作成したコネクター `test-kafka` を選択。
   - **Kafka Topic**：SQLルール出力に基づき変数テンプレート形式 `${kafka_topic}` で設定。

   ![kafka_dynamic_topic](./assets/kafka_dynamic_topic.png)

7. [Kafka Sinkを使ったルールの作成](#create-a-rule-with-kafka-sink)を参照して追加設定を完了し、最後に **Create** をクリックしてルール作成を完了します。

8. [Kafkaプロデューサールールのテスト](#test-kafka-producer-rule)の手順に従い、Kafkaにメッセージを送信します：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -i pub -t t/Connection -q 1 -m 'payload string'
   ```

   メッセージはKafkaトピック `testtopic-in` で受信されるはずです：

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server 127.0.0.1:9092 \
     --topic testtopic-in

   {"payload":"payload string","kafka_topic":"testtopic-in"}
   {"payload":"payload string","kafka_topic":"testtopic-in"}
   ```

#### 変数テンプレートの利用

**Kafka Topic** フィールドに静的なトピック名を設定する代わりに、変数テンプレートを使って動的にトピックを生成できます。これにより、メッセージ内容に基づいてKafkaトピックを構築でき、柔軟なメッセージ処理・分配が可能です。例えば、`device-${payload.device}` のように指定すると、特定デバイスからのメッセージをデバイスIDをサフィックスに持つトピック（例：`device-1`）に簡単に送信できます。

この例では、Kafkaに送信するメッセージペイロードに `device` キーが含まれている必要があります。例：

```json
{
    "topic": "t/devices/data",
    "payload": {
        "device": "1",
        "temperature": 25.6,
        "humidity": 60.2
    }
}
```

このキーがないとトピックのレンダリングに失敗し、メッセージは回復不能な形でドロップされます。

また、Kafka側で解決されるすべてのトピック（例：`device-1`、`device-2`など）を事前に作成しておく必要があります。テンプレートがKafkaに存在しないトピック名に解決された場合も、回復不能なエラーでメッセージはドロップされます。

## Kafkaプロデューサールールのテスト

Kafka Producerルールが期待通り動作するかをテストするには、[MQTTX](https://mqttx.app/en)を使ってEMQXにMQTTメッセージをパブリッシュするクライアントをシミュレートできます。

1. MQTTXでトピック `t/1` にメッセージを送信します：

```bash
mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Kafka" }'
```

2. **Actions(Sink)** ページでSink名をクリックし統計情報を確認します。Sinkの稼働状況をチェックし、新規の受信メッセージ数と送信メッセージ数がそれぞれ1件ずつ増えていることを確認します。

3. 以下のコマンドでメッセージがKafkaトピック `testtopic-in` に書き込まれているか確認します：

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server 127.0.0.1:9092  --topic testtopic-in
   ```

<!--TODO 5.4 refactor-->

## Kafkaコンシューマーコネクターの作成

Kafka Sourceアクションを追加する前に、EMQXとKafkaの接続を確立するKafkaコンシューマーコネクターを作成します。

1. EMQXダッシュボードで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックします。

3. **Create Connector** ページで **Kafka Consumer** を選択し、**Next** をクリックします。

4. ソースの名前を入力します。英数字の組み合わせで、例：`my-kafka-source`。

5. ソースの接続情報を入力します。
   - **Bootstrap Hosts**：`127.0.0.1:9092` を入力します。この例ではEMQXとKafkaが同一マシン上で動作している想定です。異なるマシンの場合は実際のKafkaブローカーアドレスを入力してください。EMQX 6.1.5以降はIPv6アドレスを角括弧で囲んで指定可能です（例：`[::1]:9092`）。

   - **IP Family**：EMQX 6.1.5以降、Kafkaブローカーへの接続に使用するIPアドレスファミリーを選択できます：

     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。

   - **Authentication**：Kafkaクラスターの認証方式を選択します。以下の方式をサポートしています：

     - `None`：認証なし。
     - `authentication_msk_iam`：EMQXがEC2上にデプロイされている場合のAWS MSKクラスター用。
     - `OAuth`：[OAuth 2.0](https://oauth.net/2/)を使った認証。
     - `Basic Auth`：**Mechanism**（`plain`、`scram_sha_256`、`scram_sha_512`）の選択と**Username**、**Password**の指定が必要。
     - `Kerberos`：**Kerberos Principal** と **Kerberos Keytab File** の指定が必要。

     詳細は[認証方式](#authentication-method)を参照してください。

   - 暗号化接続を確立する場合は、**Enable TLS** トグルをオンにします。TLS接続の詳細は**TLS for External Resource Access**を参照してください。

   - **Advanced Settings**（任意）：[高度な設定](#advanced-configuration)を参照してください。

6. **Create** をクリックする前に、**Test Connection** をクリックしてKafkaサーバーへの接続をテストできます。

11. **Create** をクリックします。関連ルールの作成オプションが表示されます。[Kafkaコンシューマーソースを使ったルールの作成](#create-a-rule-with-kafka-consumer-source)を参照してください。

## Kafkaコンシューマーソースを使ったルールの作成

このセクションでは、設定済みKafkaコンシューマーソースから転送されたメッセージをEMQXでさらに処理し、MQTTトピックに再パブリッシュするルールの作成方法を示します。

### ルールSQLの作成

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. **SQL Editor** に以下のステートメントを入力します。Kafkaソース `$bridges/kafka_consumer:<sourceName>` から変換されたメッセージをEMQXに転送する例です。

   注意：独自のSQLを指定する場合は、後続の再パブリッシュアクションで必要となるすべてのフィールドを`SELECT`句に含めてください。Kafka Sourceの`SELECT`文では、`ts_type`、`topic`、`ts`、`event`、`headers`、`key`、`metadata`、`value`、`timestamp`、`offset`、`node`などのフィールドが利用可能です。

   ```sql
   SELECT
     *
   FROM
     "$bridges/kafka_consumer:<sourceName>"
   ```

   注意：初心者の方は **SQL Examples** と **Enable Test** をクリックしてSQLルールを学習・テストできます。

### Kafkaコンシューマーソースをデータ入力として追加

1. ルール作成ページの右側にある **Data Inputs** タブを選択し、**Add Input** をクリックします。
2. **Input Type** ドロップダウンから **Kafka Consumer** を選択します。**Source** ドロップダウンはデフォルトの `Create Source` のままにするか、既存のKafkaコンシューマーソースを選択します。この例では新規ソースを作成してルールに追加します。
3. ソースの名前と説明を入力します。
4. **Connector** ドロップダウンから先ほど作成した `my-kafka-consumer` コネクターを選択します。必要に応じて隣のボタンをクリックして新規コネクターをポップアップで作成可能です。[Kafkaコンシューマーコネクターの作成](#create-a-kafka-consumer-connector)を参照してください。
5. 以下のフィールドを設定します：

   - **Kafka Topic**：コンシューマーソースがサブスクライブするKafkaトピックを指定します。
   - **Group ID**：このソースのコンシューマーグループIDを指定します。未指定の場合はソース名に基づいて自動生成されます。
   - **Key Encoding Mode** と **Value Encoding Mode**：Kafkaメッセージのキーと値のエンコード方式を選択します。

7. **Offset Reset Policy**：コンシューマーがKafkaトピックパーティションのどのオフセットから読み始めるかのポリシーを選択します。

   - `latest`：コンシューマー開始時点の最新オフセットから読み始め、開始前のメッセージはスキップ。
   - `earliest`：パーティションの先頭から読み始め、開始前に生成されたメッセージも含めてすべての履歴データを読み取る。

8. **Advanced Settings**（任意）：[高度な設定](#advanced-configuration)を参照してください。

9. **Test Connectivity** をクリックしてKafkaサーバーへの接続をテストできます。

10. **Create** をクリックしてソース作成を完了します。ルール作成ページの **Data Inputs** タブに新規ソースが表示されます。

### 再パブリッシュアクションの追加

1. **Action Outputs** タブを選択し、+ **Add Action** ボタンをクリックしてルールトリガーアクションを定義します。
2. **Type of Action** ドロップダウンから **Republish** を選択します。
3. **Topic** と **Payload** フィールドに再パブリッシュしたいメッセージのトピックとペイロードを入力します。例として、`t/1` と `${.}` を入力します。
   - **Topic** フィールドには `${}` を使って動的にMQTTトピックを指定することも可能です。例：`t/${key}`（`${}`内のパラメータはSQLの`SELECT`文に含める必要があります）。
4. **Add** をクリックしてアクションをルールに追加します。
5. ルール作成ページに戻り、**Save** をクリックします。

![Kafka_consumer_rule](./assets/Kafka_consumer_rule.png)

## Kafkaソースルールのテスト

Kafkaソースとルールが期待通り動作するかをテストするには、[MQTTX](https://mqttx.app/)を使ってEMQXにサブスクライブするクライアントをシミュレートし、KafkaプロデューサーでKafkaトピックにデータを生成します。その後、KafkaからのデータがEMQXを介してクライアントがサブスクライブするトピックに再パブリッシュされるかを確認します。

1. MQTTXでトピック `t/1` をサブスクライブします：

   ```bash
   mqttx sub -t t/1 -v
   ```

2. 新しいコマンドラインウィンドウを開き、以下のコマンドでKafkaプロデューサーを起動します：

   ```bash
   bin/kafka-console-producer --bootstrap-server 127.0.0.1:9092 --topic testtopic-out
   ```

   メッセージ入力待ちになります。

3. `{"msg": "Hello EMQX"}` を入力して `testtopic-out` トピックにメッセージを生成し、Enterキーを押します。

4. MQTTXのサブスクリプションで、Kafkaからの以下のメッセージがトピック `t/1` で受信されることを確認します：

   ```json
   {
       "value": "{\"msg\": \"Hello EMQX\"}",
       "ts_type": "create",
       "ts": 1679665968238,
       "topic": "testtopic-out",
       "offset": 2,
       "key": "key",
       "headers": {
           "header_key": "header_value"
       }
   }
   ```

## 高度な設定

このセクションでは、データ統合のパフォーマンス最適化やシナリオに応じたカスタマイズに役立つ高度な設定オプションを説明します。コネクター、Sink、Source作成時に **Advanced Settings** を展開し、ビジネス要件に応じて以下の設定を行えます。

| フィールド名                                | 説明                                                         | 推奨値             |
| ----------------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation                 | （プロデューサーコネクターのみ）有効にすると、クライアントがメタデータ取得リクエストを送信した際に存在しないKafkaトピックを自動作成します。 | `disabled`         |
| Min Metadata Refresh Interval             | クライアントがKafkaブローカーやトピックのメタデータを更新する最短間隔。短すぎるとKafkaサーバーの負荷が増加します。 | `3` 秒             |
| Metadata Request Timeout                  | Kafkaにメタデータ要求を送信した際の最大待機時間。                   | `5` 秒             |
| Connect Timeout                           | TCP接続確立の最大待機時間。認証時間も含みます。                     | `5` 秒             |
| Max Wait Time (Source)                    | Kafkaブローカーからのフェッチ応答を待つ最大時間。                   | `1` 秒             |
| Fetch Bytes (Source)                      | 1回のフェッチリクエストでKafkaから取得するバイト数。設定値がメッセージサイズより小さいとフェッチ性能が低下する可能性があります。 | `896` KB           |
| Max Batch Bytes (Sink)                    | Kafkaバッチ内で収集するメッセージの最大サイズ（バイト）。Kafkaブローカーのデフォルトは1MBですが、EMQXはメッセージエンコードのオーバーヘッドを考慮し1MB未満に設定しています。単一メッセージが上限を超える場合は別バッチとして送信されます。 | `896` KB           |
| Offset Commit Interval (Source)           | コンシューマーグループごとにオフセットコミット要求を送信する間隔。     | `5` 秒             |
| Required Acks (Sink)                      | Kafkaパーティションリーダーがフォロワーから待つ必要のあるアック数：<br />`all_isr`：全てのインシンクレプリカからのアックを要求。<br />`leader_only`：リーダーのみのアックを要求。<br />`none`：Kafkaからのアック不要。 | `all_isr`          |
| Partition Count Refresh Interval (Source) | Kafkaプロデューサーがパーティション数の増加を検知する間隔。増加検知後、指定の`partition_strategy`に基づき新パーティションにメッセージを分配します。 | `60` 秒            |
| Max Inflight (Sink)                       | Kafkaプロデューサーがアック受信前に送信可能な最大バッチ数（パーティションごと）。値が大きいほどスループットは向上しますが、1より大きい場合はメッセージの順序が入れ替わるリスクがあります。未アックメッセージ数を制御しシステム負荷を調整します。 | `10`               |
| Query Mode (Source)                       | 非同期または同期クエリモードを選択し、メッセージ送信を最適化。非同期モードではKafka書き込みがMQTTパブリッシュ処理をブロックしませんが、クライアントがKafka到達前にメッセージを受信する可能性があります。 | `Async`            |
| Synchronous Query Timeout (Sink)          | 同期クエリモード時の最大待機時間。メッセージ送信完了をタイムリーに保証します。同期モード時のみ有効。 | `5` 秒             |
| Buffer Mode (Sink)                        | メッセージ送信前のバッファリング方式。メモリバッファリングは送信速度を向上させます。<br />`memory`：メモリにバッファ。EMQXノード再起動で消失。<br />`disk`：ディスクにバッファ。ノード再起動後も保持。<br />`hybrid`：メモリにバッファし一定量超過でディスクにオフロード。メモリモード同様、ノード再起動で消失。 | `memory`           |
| Per-partition Buffer Limit (Sink)         | Kafkaパーティションごとの最大バッファサイズ（バイト）。上限到達時は古いメッセージを破棄しバッファ空間を確保。メモリ使用量と性能のバランス調整に有効。 | `2` GB             |
| Segment File Bytes (Sink)                 | バッファモードが`disk`または`hybrid`時に適用。メッセージ保存用のセグメントファイルサイズを制御し、ディスクストレージの最適化に影響。 | `100` MB           |
| Memory Overload Protection (Sink)         | バッファモードが`memory`時に適用。メモリ圧迫時に古いバッファメッセージを自動破棄し、システム安定性を確保。Linuxシステムのみ有効。 | `Enabled`          |
| Socket Send / Receive Buffer Size         | ソケットバッファサイズを管理しネットワーク送信性能を最適化。            | `1024` KB          |
| TCP Keepalive                             | Kafkaブリッジ接続のTCPキープアライブ設定。長時間のアイドル状態による接続切断を防止。`Idle, Interval, Probes`の3つの数値をカンマ区切りで指定。Linuxのデフォルトは`7200,75,9`秒。例：`240,30,5`は240秒アイドル後にキープアライブ開始、30秒間隔で最大5回プローブ送信。 | `none`             |
| Max Batch Age (Sink)                      | プロデューサーバッファ内のメッセージが送信されずに保持できる最大期間。期間超過したバッチは破棄され、破棄メッセージは `dropped.expired` メトリクスにカウント。デフォルトは`infinity`でメッセージの期限切れを防止。バッファオーバーフロー時は破棄されることもある。 | `infinity`         |
| Max Retries (Sink)                        | Kafkaがリトライ可能なエラーを返した場合の最大リトライ回数。初回試行と全リトライ失敗時はバッチ破棄し、各メッセージは `failed` メトリクスにカウント。明示的なKafkaエラー応答のみリトライ回数にカウントされ、接続喪失による再送はカウントされず、`max_batch_age`で制限。デフォルトは無制限。 | `infinity`         |
| Reconnect Delay (Sink)                    | 接続喪失後にプロデューサーがKafkaに再接続を試みるまでの遅延時間。切断中もメッセージはバッファに蓄積されるが、バッファ制限や`max_batch_age`の影響を受ける。デフォルトは2秒。 | `2` 秒             |
| Max Linger Time                           | パーティションごとのプロデューサーがバッチを大きくするために待機する最大時間。すべてのバッファモードに適用。デフォルトは0でレイテンシ最適化。多少の遅延を許容できる場合は設定するとリクエスト数削減に有効。ディスクバッファ時はバッファ書き込み前の待機時間。最低5ms推奨。 | `0` ミリ秒         |
| Max Linger Bytes                          | パーティションごとのプロデューサーがバッチ送信前に蓄積する最大バイト数。 | `10` MB            |
| Health Check Interval                     | コネクターの稼働状況をチェックする間隔。                          | `15` 秒            |

## さらに詳しく

EMQXはApache Kafkaとのデータ統合に関する豊富な学習リソースを提供しています。以下のリンクから詳細を学べます：

**ブログ：**

- [MQTTとKafkaによるコネクテッドビークルのストリーミングデータパイプライン構築：3分ガイド](https://www.emqx.com/en/blog/building-connected-vehicle-streaming-data-pipelines-with-mqtt-and-kafka)
- [MQTTとKafka：IoTデータ統合のスーパーチャージ](https://www.emqx.com/en/blog/mqtt-and-kafka)
- [MQTTパフォーマンスベンチマークテスト：EMQX-Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**ベンチマークレポート**：

- [EMQX Enterprise パフォーマンスベンチマークテスト：Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**動画：**

- [EMQX Cloudルールエンジンを使用してデバイスデータをKafkaにブリッジ](https://www.emqx.com/en/resources/bridge-device-data-to-kafka-using-the-emqx-cloud-rule-engine)（この動画はCloudルールエンジンに関するもので、将来的により適切な動画に差し替え予定です）
