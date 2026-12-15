# Apache KafkaへMQTTデータをストリームする

[Apache Kafka](https://kafka.apache.org/)は、高スループットかつリアルタイムなデータ処理を目的とした広く利用されているオープンソースの分散イベントストリーミングプラットフォームです。しかし、KafkaはエッジIoT通信向けに設計されておらず、Kafkaクライアントは安定したネットワーク接続と高いシステムリソースを必要とします。IoTシナリオでは、デバイスが軽量なMQTTプロトコルを用いて、不安定なネットワーク上でも効率的にデータを送信することが一般的です。

EMQXはMQTTとKafka/[Confluent](https://www.confluent.io/)を統合し、IoTデバイスとバックエンドシステム間のシームレスなデータストリーミングを実現します。MQTTメッセージはKafkaトピックに取り込まれ、リアルタイム処理、保存、分析に利用される一方、Kafkaトピックのデータは消費されてMQTTクライアントに配信され、タイムリーなアクションをトリガーします。

<img src="./assets/kafka_bridge.jpg" alt="kafka_bridge" style="zoom:67%;" />

本ページでは、EMQXとKafkaのデータ統合について紹介し、統合の作成と検証手順をステップバイステップで解説します。

## 動作概要

Apache Kafkaデータ統合はEMQXの組み込み機能であり、MQTTベースのIoTデータをKafkaにストリームして下流処理や分析を可能にします。組み込みの[ルールエンジン](./rules.md)を活用することで、カスタムコードなしにデータのフィルタリング、変換、ルーティングを実現します。

以下の図は、自動車IoTシナリオにおける典型的なEMQX–Kafka統合アーキテクチャを示しています。

<img src="./assets/kafka_architecture.png" alt="kafka_architecture" style="zoom:67%;" />

<!-- 将数据流入或流出 Apache Kafka 需要分别创建 Kafka Sink（向 Kafka 发送消息）和 Kafka Source（从 Kafka 接收消息）。以 Sink 为例，其工作流程如下： -->

Apache Kafkaへデータを流入または流出させるには、Kafka Sink（Kafkaへメッセージを送信）またはKafka Source（Kafkaからメッセージを受信）を作成します。以下はKafka Sinkのワークフローです。

1. **メッセージ取り込み**：車両に接続されたIoTデバイスがEMQXにMQTT接続を確立し、定期的に状態データを含むメッセージをパブリッシュします。EMQXがメッセージを受信すると、ルールエンジンでルールマッチングが開始されます。
2. **ルールベース処理**：マッチしたルールが、ペイロードのフィルタリング、変換、付加処理を行います。
3. **Kafkaへのデータ転送**：ルールエンジンで定義されたルールがKafkaへの転送アクションをトリガーします。Kafka Sinkを用いてMQTTトピックを事前定義されたKafkaトピックにマッピングし、処理済みメッセージとデータをKafkaトピックに書き込みます。

Kafkaにデータが取り込まれた後は、以下のように複数の方法で消費・処理が可能です。

- バックエンドサービスがKafkaトピックからリアルタイムデータストリームを直接消費。
- Kafka Streamsを用いたリアルタイム集約、相関分析、解析。
- Kafka Connectを使い、MySQLやElasticsearchなど外部システムへデータを転送し保存・追加処理。

## 特長とメリット

Apache Kafkaとのデータ統合は以下の特長とメリットを提供します。

- **信頼性の高い双方向IoTデータメッセージング**：EMQXは不安定なネットワーク環境でもMQTTメッセージをKafkaへ確実に転送し、バックエンドシステムからKafkaメッセージをMQTTクライアントへ配信します。
- **ペイロード変換**：メッセージはKafkaへ転送前にSQLルールでフィルタリング、付加、変換が可能です。
- **効果的なトピックマッピング**：MQTTトピックやユーザープロパティをKafkaトピックやヘッダーに柔軟にマッピングでき、一対一、一対多、ワイルドカードベースのマッピングをサポートします。
- **柔軟なパーティション選択戦略**：MQTTトピックやクライアントに基づいて同じKafkaパーティションへメッセージを転送可能です。
- **高スループット処理**：同期・非同期のKafka書き込みをサポートし、レイテンシとスループットのバランスをワークロードに応じて調整できます。
- **ランタイムメトリクス**：各SinkやSourceの総メッセージ数、成功/失敗数、現在のレートなどのランタイムメトリクスを閲覧可能です。
- **動的設定**：ダッシュボードまたは設定ファイルからSinkやSourceの動的設定が可能です。

これらにより、効率的なデータ取り込みと管理を備えたスケーラブルでレジリエントなIoTデータプラットフォーム構築を支援します。

## はじめる前に

このセクションでは、EMQXダッシュボードでKafka SinkとSourceを作成する前に必要な準備について説明します。

### 前提条件

- EMQXのデータ統合[ルール](./rules.md)の知識
- [データ統合](./data-bridges.md)の知識

### Kafkaサーバーのセットアップ

ここではmacOSを例にインストールと起動手順を示します。以下のコマンドでKafkaをインストールし起動できます。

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

EMQXでのデータ統合作成前に、関連するKafkaトピックを作成しておきます。以下のコマンドでSink用の`testtopic-in`とSource用の`testtopic-out`の2つのトピックを作成します。

```bash
bin/kafka-topics.sh --create --topic testtopic-in --bootstrap-server localhost:9092

bin/kafka-topics.sh --create --topic testtopic-out --bootstrap-server localhost:9092
```

## Kafkaプロデューサーコネクターの作成

Kafka Sinkアクションを追加する前に、EMQXとKafka間の接続を確立するKafkaプロデューサーコネクターを作成します。

1. EMQXダッシュボードで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックし、コネクター選択画面で **Kafka Producer** を選択して **Next** をクリックします。

3. 名前と説明を入力します。例：`my-kafka`。名前はKafka Sinkとコネクターを紐付けるために使用され、クラスター内で一意である必要があります。

4. Kafka接続に必要なパラメータを設定します：
   - **Bootstrap Hosts**：`127.0.0.1:9092`を入力します。この例ではEMQXとKafkaが同一マシン上で動作しています。異なるマシンの場合は実際のKafkaブローカーアドレスを入力してください。EMQX 6.3.3以降は、IPv6アドレスを角括弧で囲んで指定可能です（例：`[::1]:9092`）。

   - **IP Family**：EMQX 6.3.3以降、Kafkaブローカーへの接続に使用するIPアドレスファミリーを選択します。

     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのアドレスファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。

   - **Authentication**：Kafkaクラスターの認証方式を選択します。以下の方式をサポートしています。

     - `None`：認証なし。
     - `AWS IAM for MSK`：EMQXがAmazon EC2上で稼働し、Amazon MSKクラスターに接続する場合に使用。
     - `MSK IAM Roles Anywhere`：EC2外の環境（オンプレミスなど）からAWS IAM Roles Anywhereクレデンシャルヘルパーを使ってAmazon MSKに接続する場合に使用。
     - `OAuth`：OAuth 2.0ベースの認証を使用し、OAuthまたはOIDC対応のKafkaクラスターに接続。
     - `Basic Auth`：ユーザー名とパスワードによる認証。メカニズム（`plain`、`scram_sha_256`、`scram_sha_512`）を選択する必要があります。
     - `Kerberos`：Kerberos（GSSAPI）認証。Kerberosプリンシパルとキータブファイルの指定が必要です。

     詳細は[認証方式](#authentication-method)を参照してください。

   - 暗号化接続を確立する場合は、**Enable TLS**のトグルをオンにします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。
   - **Request Timeout**：Kafkaからの応答待ち時間（秒）を指定します。デフォルトは`30`秒です。タイムアウト超過時は接続を再確立します。値が小さすぎると、Kafkaがリクエストを受理しても応答が遅延し、再接続後にメッセージが重複送信される可能性があります。

   - **Advanced Settings**（任意）：[詳細設定](#advanced-configurations)を参照してください。

5. **Create**をクリックする前に、**Test Connection**でKafkaサーバーへの接続テストが可能です。

6. **Create**をクリックしてコネクターの作成を完了します。

作成後、コネクターは自動的にKafkaに接続します。次に、このコネクターを基にしたルールを作成し、Kafkaクラスターへデータを転送します。

### 認証方式

EMQXでKafkaコネクターを作成する際、Kafkaクラスターのセキュリティ設定に応じて以下の認証方式を選択できます。

- **None**：認証なし。

- **MSK IAM**：EMQXがAmazon EC2上で稼働し、Amazon MSKクラスターに接続する場合に使用します。

  AWS EC2インスタンスのメタデータサービスを利用し、インスタンスに付与されたIAMポリシーに基づく認証トークンを生成します。

  ::: tip 重要

  MSK IAM認証は、EMQXがEC2インスタンス上で稼働しMSKクラスターに接続する場合のみサポートされます。これはEC2インスタンスメタデータサービスに依存しているためです。

  `iptables`や`nftables`でホストレベルのイグレスフィルタリングを行う場合は、`169.254.169.254`への通信をブロックしないでください。EMQXはMSK IAM認証のためにインスタンスメタデータサービスにアクセスする必要があります。同様の例外は、S3、S3 Tables、DynamoDB、KinesisなどEC2メタデータからクレデンシャルを取得するAWSベースの他のコネクターにも適用されます。詳細は[ルールエンジンポリシーとファイアウォールルールによるSSRF緩和](../../guides/cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)を参照してください。

  :::

- **MSK IAM Roles Anywhere**：オンプレミスなどEC2外の環境からAWS IAM Roles Anywhereクレデンシャルヘルパーを使いAmazon MSKクラスターに接続する場合に使用します。

  この方式では、クレデンシャルヘルパーが`serve`モードで起動しHTTP APIをEMQXに公開します。EMQXはこのAPIから一時的なAWSクレデンシャルを取得し、SASL/OAUTHBEARERトークンを生成してMSK IAM認証を行います。

  必要な設定項目：

  - **Roles Anywhere Endpoint**：クレデンシャルヘルパーのAPIエンドポイント。スキームとポートを含む完全なHTTPエンドポイントを指定（例：`http://127.0.0.1:9911`）。
  - **AWS Region**：MSKクラスターが稼働するAWSリージョン。

- **OAuth**：OAuth 2.0ベースの認証を使用し、Confluent CloudやOAuth対応のセルフマネージドKafkaクラスターに接続します。

  EMQXはOAuth 2.0クライアントとして動作し、OAuth認可サーバーから定期的にアクセストークンを取得します。取得したトークンを用いてSASL/OAUTHBEARERメカニズムでKafkaブローカーに認証します。

  必要な設定項目：

  - **OAuth Grant Type**：アクセストークン取得に使用するOAuth 2.0のグラントタイプ（現在は`client_credentials`のみ対応）。
  - **OAuth Token Endpoint URI**：アクセストークンを取得するOAuth/OIDCプロバイダーのトークンエンドポイント。
  - **OAuth Client ID**：OAuth認可サーバーに登録されたクライアントID。
  - **OAuth Client Secret**：トークン取得時にEMQXを認証するためのクライアントシークレット。
  - **OAuth Request Scope**：（任意）トークンリクエストに含めるスコープ。
  - **SASL Extensions**：（高度な設定、任意）認証時にSASL拡張として送信する追加のキー・バリュー。Confluent Cloudなど一部のKafkaプロバイダーで必要となるメタデータ（例：`logicalCluster`、`identityPoolId`）を渡せます。

  Confluent CloudにおけるOAuth/OIDC認証の詳細は[公式ドキュメント](https://docs.confluent.io/cloud/current/security/authenticate/workload-identities/identity-providers/oauth/overview.html)を参照してください。

- **Basic Auth**：ユーザー名とパスワードによる認証。

  選択時は以下を指定します：

  - **Mechanism**：`plain`、`scram_sha_256`、`scram_sha_512`から選択。
  - **Username**、**Password**：Kafkaクラスター認証に使用する資格情報。

- **Kerberos**：Kerberos GSSAPI認証。

  必要な設定：

  - **Kerberos Principal**：認証に使用するKerberosプリンシパル。
  - **Kerberos Keytab File**：非対話認証に使用するキータブファイルのパス。

  ::: tip 重要

  Kerberosキータブファイルは全EMQXノードで同一パスに配置し、EMQXサービスユーザーが読み取り権限を持つ必要があります。

  :::

## Kafka Sinkを用いたルールの作成

このセクションでは、MQTTトピック`t/#`のメッセージを処理し、Kafka Sinkを使ってKafkaの`testtopic-in`トピックに送信するルールの作成方法を示します。

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. **SQL Editor**に以下のステートメントを入力します。これはトピック`t/#`のMQTTメッセージをKafkaに転送する例です。

   注意：独自のSQLを指定する場合、Sinkで必要なすべてのフィールドを`SELECT`句に含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   ::: tip

   初心者の方は、**SQL Examples**や**Try It Out**をクリックしてSQLルールを学習・テストできます。

   :::

   ::: tip

   EMQX v5.7.2からルールSQLで環境変数を読み取る機能が追加されました。詳細は[ルールSQLで環境変数を使う](#use-environment-variables)を参照してください。

   :::

5. **Create Rule**ページで+ **Add Action**をクリックし、ルールの出力を定義します。

6. **Type of Action**のドロップダウンから`Kafka Producer`を選択します。

   **Action**はデフォルトの`Create Action`のままにします。

   > 既存のSinkを選択することも可能ですが、本例では新規作成します。

7. **Name**と任意で**Description**を入力します。

8. **Connector**ドロップダウンから先ほど作成した`my-kafka`コネクターを選択します。必要に応じて新規作成も可能です。[Kafkaプロデューサーコネクターの作成](#create-a-kafka-producer-connector)を参照してください。

9. Sinkのデータ送信方法を設定します。

      - **Kafka Topic**：メッセージを送信するKafkaトピック。`testtopic-in`を入力します。EMQX v5.7.2以降は動的トピック設定も可能です。[変数テンプレートの使用](#use-variable-templates)を参照してください。
      - **Kafka Headers**：Kafkaメッセージに付加する任意のキー・バリュー形式のメタデータ。ヘッダー値はオブジェクトに解決される必要があります。**Kafka Header Value Encode Type**でエンコード方式を選択し、**Add**で複数追加可能です。
      - **Message Key**：Kafkaメッセージのキー。パーティション割り当てやメッセージ順序付けに使用されます。静的文字列または`${.clientid}`のようなプレースホルダーを含められます。
      - **Message Value**：Kafkaメッセージのペイロード。テンプレートからレンダリングされます。静的文字列または`${.}`のようなプレースホルダーでルールコンテキストから動的生成可能です。テンプレートが`NULL`（例：参照フィールドが存在しない場合）になると、空文字列ではなくKafkaの`NULL`値が生成されます。
      - **Message Timestamp**：Kafkaメッセージのタイムスタンプ。固定値または`${timestamp}`のようなプレースホルダーでルール出力から動的設定可能です。
      - **Partition Strategy**：Kafkaパーティションへのメッセージ振り分け方法を選択します。
      - **Partitions Limit**：プロデューサーがメッセージ送信に使用するパーティション数の上限。有効化すると、全パーティションではなく指定数のパーティション間でのみメッセージを分配します。
      - **Compression**：Kafkaメッセージのレコード圧縮/解凍に使用する圧縮アルゴリズムを指定します。

10. **Fallback Actions**（任意）：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

11. **Advanced Settings**（任意）：[詳細設定](#advanced-configuration)を参照してください。

12. **Create**をクリックしてSinkの作成を完了します。作成後、**Create Rule**ページに戻り、新しいSinkがルールアクションに追加されます。

13. **Create**をクリックしてルール作成を完了します。

![kafka_producer_bridge](./assets/kafka_producer_bridge.png)

これでルールが正常に作成され、**Integration** -> **Rules**ページで新規ルールを確認でき、**Actions(Sink)**タブで新規KafkaプロデューサーSinkも確認できます。

また、**Integration** -> **Flow Designer**でトポロジーを表示可能です。トポロジー上で、トピック`t/#`のメッセージがルール`my_rule`で解析されKafkaに送信・保存されている様子を直感的に確認できます。

### Kafka動的トピックの設定

EMQX v5.7.2以降、KafkaプロデューサーSink設定で環境変数や変数テンプレートを利用してKafkaトピックを動的に設定できます。本節ではこれら2つのユースケースを紹介します。

#### 環境変数の利用

EMQX v5.7.2は、ルールSQL処理中に[環境変数](../../guides/configuration/configuration.md#environment-variables)から値を動的に取得し、メッセージフィールドに割り当てる機能を追加しました。これはルールエンジンの組み込みSQL関数[getenv](./rule-sql-builtin-functions.md#system-function)を使い、EMQXの環境変数を取得します。取得した値はSQL処理結果に設定されます。

この機能の応用例として、Kafka SinkルールアクションのKafkaトピック設定でルール出力のフィールドを参照し、Kafkaトピックを設定できます。以下はその例です。

::: tip 注意

ルールエンジンが他のシステム環境変数の漏洩を防ぐため、使用可能な環境変数名は`EMQXVAR_`の固定プレフィックスを持つ必要があります。例えば、`getenv`で`KAFKA_TOPIC`を読み取る場合、環境変数名は`EMQXVAR_KAFKA_TOPIC`に設定してください。

:::

1. Kafkaを起動し、`testtopic-in`トピックを事前作成します。[はじめる前に](#before-you-start)の手順を参照してください。

2. EMQXを起動し環境変数を設定します。zipインストールの場合、起動時に直接環境変数を指定可能です。例として、Kafkaトピック`testtopic-in`を環境変数`EMQXVAR_KAFKA_TOPIC`に設定します。

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. コネクターを作成します。[Kafkaプロデューサーコネクターの作成](#create-a-kafka-producer-connector)を参照してください。

4. Kafka Sinkルールを設定します。**SQL Editor**に以下を入力します。

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

   ![kafka_dynamic_topic_sql](./assets/kafka_dynamic_topic_sql.png)

5. SQLテストを有効化し、環境変数値`testtopic-in`が正しく取得できることを確認します。

   ![kafka_dynamic_topic_sql_test](./assets/kafka_dynamic_topic_sql_test.png)

6. KafkaプロデューサーSinkにアクションを追加します。ルール右側の**Action Outputs**で**Add Action**をクリックします。

   - **Connector**：先ほど作成した`test-kafka`コネクターを選択。
   - **Kafka Topic**：SQLルール出力の変数テンプレート`${kafka_topic}`形式で設定。

   ![kafka_dynamic_topic](./assets/kafka_dynamic_topic.png)

7. [Kafka Sinkを用いたルールの作成](#create-a-rule-with-kafka-sink)を参照し追加設定を完了し、最後に**Create**をクリックしてルール作成を完了します。

8. [Kafkaプロデューサールールのテスト](#test-kafka-producer-rule)の手順に従い、Kafkaへメッセージを送信します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -i pub -t t/Connection -q 1 -m 'payload string'
   ```

   Kafkaトピック`testtopic-in`でメッセージが受信されるはずです。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server 127.0.0.1:9092 \
     --topic testtopic-in

   {"payload":"payload string","kafka_topic":"testtopic-in"}
   {"payload":"payload string","kafka_topic":"testtopic-in"}
   ```

#### 変数テンプレートの利用

**Kafka Topic**フィールドに静的なトピック名を設定する代わりに、変数テンプレートを使って動的にトピックを生成できます。これによりメッセージ内容に基づきKafkaトピックを構築でき、柔軟なメッセージ処理・振り分けが可能です。例えば、`device-${payload.device}`のように指定すると、特定デバイスのメッセージを`device-1`などデバイスIDをサフィックスに持つトピックへ簡単に送信できます。

この例では、Kafkaに送信するメッセージペイロードに`device`キーが含まれている必要があります。例：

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

このキーがないとトピックのレンダリングに失敗し、メッセージが復旧不能な形でドロップされます。

また、Kafka側に`device-1`、`device-2`など解決されるすべてのトピックを事前作成しておく必要があります。存在しないトピック名に解決されると、メッセージは復旧不能なエラーでドロップされます。

## Kafkaプロデューサールールのテスト

Kafkaプロデューサールールが期待通り動作するかをテストするため、[MQTTX](https://mqttx.app/en)を使ってEMQXにMQTTメッセージをパブリッシュするクライアントをシミュレートできます。

1. MQTTXでトピック`t/1`にメッセージを送信します。

```bash
mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Kafka" }'
```

2. **Actions(Sink)**ページでSink名をクリックし統計情報を確認します。新規受信メッセージ数と送信メッセージ数が1件ずつ増えているはずです。

3. 以下のコマンドで`testtopic-in`トピックにメッセージが書き込まれているか確認します。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server 127.0.0.1:9092  --topic testtopic-in
   ```

<!--TODO 5.4 refactor-->

## Kafkaコンシューマーコネクターの作成

Kafka Sourceアクションを追加する前に、EMQXとKafka間の接続を確立するKafkaコンシューマーコネクターを作成します。

1. EMQXダッシュボードで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックします。

3. **Create Connector**ページで **Kafka Consumer** を選択し、**Next**をクリックします。

4. ソースの名前を入力します。大文字・小文字の英数字の組み合わせで、例：`my-kafka-source`。

5. ソースの接続情報を入力します。
   - **Bootstrap Hosts**：`127.0.0.1:9092`を入力します。この例ではEMQXとKafkaが同一マシン上で動作しています。異なるマシンの場合は実際のKafkaブローカーアドレスを入力してください。EMQX 6.3.3以降はIPv6アドレスを角括弧で囲んで指定可能です（例：`[::1]:9092`）。

   - **IP Family**：EMQX 6.3.3以降、Kafkaブローカーへの接続に使用するIPアドレスファミリーを選択します。

     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのアドレスファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。

   - **Authentication**：Kafkaクラスターの認証方式を選択します。以下の方式をサポートしています。

     - `None`：認証なし。
     - `AWS IAM for MSK`：EMQXがEC2上で稼働しAmazon MSKクラスターに接続する場合に使用。
     - `MSK IAM Roles Anywhere`：EC2外の環境からAWS IAM Roles Anywhereクレデンシャルヘルパーを使いAmazon MSKに接続する場合に使用。
     - `OAuth`：[OAuth 2.0](https://oauth.net/2/)を使った認証パラメータを指定。
     - `Basic Auth`：**Mechanism**（`plain`、`scram_sha_256`、`scram_sha_512`）を選択し、**Username**と**Password**を指定。
     - `Kerberos`：**Kerberos Principal**と**Kerberos Keytab File**を指定。

     詳細は[認証方式](#authentication-method)を参照してください。

   - 暗号化接続を確立する場合は、**Enable TLS**のトグルをオンにします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

   - **Advanced Settings**（任意）：[詳細設定](#advanced-configuration)を参照してください。

6. **Create**をクリックする前に、**Test Connection**でKafkaサーバーへの接続テストが可能です。

11. **Create**をクリックします。関連するルール作成オプションが表示されます。[KafkaコンシューマーSourceを用いたルールの作成](#create-a-rule-with-kafka-consumer-source)を参照してください。

## KafkaコンシューマーSourceを用いたルールの作成

このセクションでは、KafkaコンシューマーSourceで転送されたメッセージをEMQXでさらに処理し、MQTTトピックに再パブリッシュするルールの作成方法を示します。

### ルールSQLの作成

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. Kafkaソース`$bridges/kafka_consumer:<sourceName>`から変換されたメッセージをEMQXに転送する場合、**SQL Editor**に以下のステートメントを入力します。

   注意：独自のSQLを指定する場合、後続の再パブリッシュアクションで必要なすべてのフィールドを`SELECT`句に含めてください。Kafka Sourceの`SELECT`文では`ts_type`、`topic`、`ts`、`event`、`headers`、`key`、`metadata`、`value`、`timestamp`、`offset`、`node`などのフィールドが使用可能です。

   ```sql
   SELECT
     *
   FROM
     "$bridges/kafka_consumer:<sourceName>"
   ```

   初心者の方は、**SQL Examples**や**Enable Test**をクリックしてSQLルールを学習・テストできます。

### KafkaコンシューマーSourceをデータ入力に追加

1. ルール作成ページ右側の**Data Inputs**タブを選択し、**Add Input**をクリックします。

2. **Input Type**ドロップダウンから**Kafka Consumer**を選択します。**Source**ドロップダウンはデフォルトの`Create Source`のままにするか、既存のKafkaコンシューマーSourceを選択します。本例では新規作成しルールに追加します。

3. ソースの名前と説明を入力します。

4. **Connector**ドロップダウンから先ほど作成した`my-kafka-consumer`コネクターを選択します。必要に応じて隣のボタンから新規コネクター作成も可能です。[Kafkaコンシューマーコネクターの作成](#create-a-kafka-consumer-connector)を参照してください。

5. 以下の項目を設定します。

   - **Kafka Topic**：コンシューマーソースが購読するKafkaトピックを指定。
   - **Group ID**：このソースのコンシューマーグループ識別子。未指定の場合はソース名に基づき自動生成。
   - **Key Encoding Mode**と**Value Encoding Mode**：Kafkaメッセージのキーと値のエンコード方式を選択。

7. **Offset Reset Policy**：コンシューマーがKafkaトピックパーティションのどのオフセットから読み始めるかのポリシーを選択。

   - `latest`：最新のオフセットから読み始め、開始前のメッセージはスキップ。
   - `earliest`：パーティションの先頭から読み始め、開始前のメッセージも含めてすべての履歴データを読み取る。

8. **Advanced Settings**（任意）：[詳細設定](#advanced-configuration)を参照してください。

9. **Test Connectivity**でKafkaサーバーへの接続テストが可能です。

10. **Create**をクリックしてソース作成を完了します。ルール作成ページの**Data Inputs**タブに新規ソースが表示されます。

### 再パブリッシュアクションの追加

1. **Action Outputs**タブを選択し、+ **Add Action**をクリックしてルールトリガーアクションを定義します。

2. **Type of Action**ドロップダウンから**Republish**を選択します。

3. **Topic**と**Payload**フィールドに再パブリッシュするメッセージのトピックとペイロードを入力します。例として`topic`に`t/1`、`payload`に`${.}`を入力します。

   - **Topic**フィールドには`${}`を使い動的にMQTTトピックを指定可能です。例：`t/${key}`（`${}`内のパラメータはSQLの`SELECT`文に含める必要があります）。

4. **Add**をクリックしてアクションをルールに追加します。

5. ルール作成ページに戻り、**Save**をクリックします。

![Kafka_consumer_rule](./assets/Kafka_consumer_rule.png)

## Kafka Sourceルールのテスト

Kafka Sourceとルールが期待通り動作するかをテストするため、[MQTTX](https://mqttx.app/)を使ってEMQXのトピックをサブスクライブするクライアントをシミュレートし、KafkaプロデューサーでKafkaトピックにデータを生成します。EMQXがKafkaからのデータをクライアントがサブスクライブするトピックに再パブリッシュするか確認します。

1. MQTTXでトピック`t/1`をサブスクライブします。

   ```bash
   mqttx sub -t t/1 -v
   ```

2. 新しいコマンドラインウィンドウを開き、以下のコマンドでKafkaプロデューサーを起動します。

   ```bash
   bin/kafka-console-producer --bootstrap-server 127.0.0.1:9092 --topic testtopic-out
   ```

   メッセージ入力待ちになります。

3. `{"msg": "Hello EMQX"}`と入力し、`testtopic-out`トピックにメッセージを生成します。

4. MQTTXのサブスクリプションで、Kafkaからの以下のメッセージがトピック`t/1`で受信できるはずです。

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

## 詳細設定

このセクションでは、データ統合のパフォーマンス最適化やシナリオに応じたカスタマイズに役立つ詳細設定オプションを説明します。コネクター、Sink、Source作成時に**Advanced Settings**を展開し、ビジネスニーズに応じて以下の設定を行えます。

| 項目名                                  | 説明                                                         | 推奨値             |
| --------------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation               | （プロデューサーコネクターのみ）有効にすると、クライアントがメタデータ取得リクエスト時に存在しないKafkaトピックを自動作成可能。 | `disabled`         |
| Min Metadata Refresh Interval           | Kafkaブローカーおよびトピックメタデータの更新間隔の最小時間。短すぎるとKafkaサーバーの負荷が増大する可能性あり。 | `3`秒              |
| Metadata Request Timeout                | Kafkaからメタデータ取得要求の最大待機時間。                     | `5`秒              |
| Connect Timeout                         | TCP接続確立の最大待機時間。認証時間も含む。                     | `5`秒              |
| Max Wait Time (Source)                  | Kafkaブローカーからのフェッチ応答の最大待機時間。                 | `1`秒              |
| Fetch Bytes (Source)                    | Kafkaから1回のフェッチで取得するバイト数。設定値がメッセージサイズ未満だとフェッチ性能に悪影響。 | `896` KB           |
| Max Batch Bytes (Sink)                  | Kafkaバッチ内で収集するメッセージの最大バイト数。Kafkaブローカーのデフォルトは1MBだが、EMQXはメッセージエンコードオーバーヘッドを考慮し少し小さめに設定。単一メッセージが上限超過の場合は別バッチで送信。 | `896` KB           |
| Offset Commit Interval (Source)         | コンシューマーグループごとにオフセットコミット要求を送る間隔。     | `5`秒              |
| Required Acks (Sink)                    | Kafkaパーティションリーダーがフォロワーから待つアックの種類：<br />`all_isr`：全てのインシンクレプリカからのアックを待つ。<br />`leader_only`：リーダーのみ。<br />`none`：Kafkaからのアック不要。 | `all_isr`          |
| Partition Count Refresh Interval (Source) | Kafkaプロデューサーがパーティション数増加を検知する間隔。増加検知後、指定の`partition_strategy`に基づき新パーティションへメッセージを分配。 | `60`秒             |
| Max Inflight (Sink)                     | Kafkaプロデューサーがアック受信前に送信可能な最大バッチ数（パーティション毎）。値が大きいほどスループット向上。ただし1超過時はメッセージ順序入れ替わりのリスクあり。 | `10`               |
| Query Mode (Source)                     | 非同期または同期クエリモードを選択し、メッセージ送信を最適化。非同期はKafka書き込みがMQTTパブリッシュをブロックしないが、クライアントがKafka到着前にメッセージを受信する可能性あり。 | `Async`            |
| Synchronous Query Timeout (Sink)        | 同期モード時の最大待機時間。メッセージ送信完了をタイムリーに保証。同期モード時のみ適用。 | `5`秒              |
| Buffer Mode (Sink)                      | メッセージ送信前のバッファリング方法。<br />`memory`：メモリ内バッファ。EMQX再起動時にメッセージ消失。<br />`disk`：ディスクバッファ。再起動後もメッセージ保持。<br />`hybrid`：メモリバッファが一定量超過後にディスクへオフロード。再起動時はメモリバッファ分が消失。 | `memory`           |
| Per-partition Buffer Limit (Sink)       | パーティション毎の最大バッファサイズ（バイト）。上限超過時は古いメッセージを破棄しバッファ空間を確保。メモリ使用量と性能のバランス調整に有効。 | `2` GB             |
| Segment File Bytes (Sink)               | バッファモードが`disk`または`hybrid`の場合に適用。メッセージ保存用セグメントファイルのサイズ。ディスクストレージ最適化に影響。 | `100` MB           |
| Memory Overload Protection (Sink)       | バッファモードが`memory`の場合に適用。メモリ圧迫時に古いバッファメッセージを自動破棄し、システム安定性を確保。Linuxのみ有効。 | `Enabled`          |
| Socket Send / Receive Buffer Size       | ソケットバッファサイズを管理しネットワーク性能を最適化。             | `1024` KB          |
| TCP Keepalive                         | Kafkaブリッジ接続のTCPキープアライブ設定。接続維持のためのアイドル時間、間隔、プローブ回数をカンマ区切りで指定。Linuxのデフォルトは`7200,75,9`秒。例：`240,30,5`は240秒アイドル後に30秒間隔で5回プローブ送信し応答なしなら接続切断。 | `none`             |
| Max Batch Age (Sink)                    | プロデューサーバッファ内のメッセージが送信されずに保持可能な最大期間。期間超過時はバッチ単位でメッセージを破棄。キューイング中や切断時のバッファメッセージに適用。破棄数は`dropped.expired`メトリクスにカウント。デフォルトは`infinity`で期限切れなし。バッファオーバーフロー時は別途破棄あり。 | `infinity`         |
| Max Retries (Sink)                    | Kafkaがリトライ可能なエラー応答を返した際の最大リトライ回数。初回とリトライがすべて失敗するとバッチ破棄し`failed`メトリクスにカウント。接続喪失による再送はカウントせず`max_batch_age`で制限。デフォルトは無制限。 | `infinity`         |
| Reconnect Delay (Sink)                  | 接続喪失後、プロデューサーがKafkaに再接続を試みるまでの待機時間。切断中もメッセージはバッファに蓄積される。デフォルトは`2`秒。 | `2`秒              |
| Max Linger Time                       | パーティション毎のプロデューサーがバッチを大きくするために待機する最大時間。すべてのバッファモードに適用。デフォルト`0`は待機なしでレイテンシ最適化。多少の遅延許容でリクエスト数削減可能。ディスクバッファ時はバッチ書き込み前の待機時間。 | `0`ミリ秒          |
| Max Linger Bytes                      | パーティション毎のプロデューサーがバッチ送信前に蓄積する最大バイト数。 | `10` MB            |
| Health Check Interval                 | コネクターの稼働状態チェック間隔。                             | `15`秒             |

## 参考情報

EMQXはApache Kafkaとのデータ統合に関する多数の学習リソースを提供しています。以下のリンクから詳細を学べます。

**ブログ：**

- [MQTTとKafkaでつなぐコネクテッドビークルのストリーミングデータパイプライン：3分ガイド](https://www.emqx.com/en/blog/building-connected-vehicle-streaming-data-pipelines-with-mqtt-and-kafka)
- [MQTTとKafka：IoTデータ統合の強化](https://www.emqx.com/en/blog/mqtt-and-kafka)
- [MQTTパフォーマンスベンチマークテスト：EMQX-Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**ベンチマークレポート：**

- [EMQX Enterpriseパフォーマンスベンチマークテスト：Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**動画：**

- [EMQX Cloudルールエンジンを使ったデバイスデータのKafkaへのブリッジ](https://www.emqx.com/en/resources/bridge-device-data-to-kafka-using-the-emqx-cloud-rule-engine)（Cloudルールエンジンに関する動画で、将来的により適切な動画に差し替え予定）
