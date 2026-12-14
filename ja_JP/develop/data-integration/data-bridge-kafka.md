# Apache KafkaへMQTTデータをストリーム

[Apache Kafka](https://kafka.apache.org/)は、高スループットかつリアルタイムなデータ処理を目的とした広く使われているオープンソースの分散イベントストリーミングプラットフォームです。しかし、Kafkaクライアントは安定したネットワーク接続と高いシステムリソースを必要とするため、エッジIoT通信には適していません。IoTシナリオでは、デバイスは一般的に軽量なMQTTプロトコルを使用し、不安定なネットワーク上でも効率的にデータを送信します。

EMQXはMQTTとKafka/[Confluent](https://www.confluent.io/)を統合し、IoTデバイスとバックエンドシステム間のシームレスなデータストリーミングを実現します。MQTTメッセージはKafkaトピックに取り込まれ、リアルタイム処理、保存、分析に利用される一方で、KafkaトピックからのデータはMQTTクライアントに配信され、タイムリーなアクションをトリガーできます。

<img src="./assets/kafka_bridge.jpg" alt="kafka_bridge" style="zoom:67%;" />

本ページでは、EMQXとKafkaのデータ統合について紹介し、統合の作成と検証の手順を説明します。

## 動作原理

Apache Kafkaとのデータ統合はEMQXの組み込み機能であり、MQTTベースのIoTデータをKafkaにストリームし、下流の処理や分析を可能にします。組み込みの[ルールエンジン](./rules.md)を活用することで、カスタムコードなしにデータのフィルタリング、変換、ルーティングが可能です。

以下の図は、自動車IoTシナリオにおける典型的なEMQX–Kafka統合アーキテクチャを示しています。

<img src="./assets/kafka_architecture.png" alt="kafka_architecture" style="zoom:67%;" />

<!-- 将数据流入或流出 Apache Kafka 需要分别创建 Kafka Sink（向 Kafka 发送消息）和 Kafka Source（从 Kafka 接收消息）。以 Sink 为例，其工作流程如下： -->

Apache Kafkaへデータを流入または流出させるには、Kafka Sink（Kafkaへメッセージを送信）またはKafka Source（Kafkaからメッセージを受信）を作成します。以下はKafka Sinkのワークフローの説明です。

1. **メッセージ取り込み**：車両に接続されたIoTデバイスはEMQXにMQTT接続を確立し、定期的に状態データを含むメッセージをパブリッシュします。EMQXがメッセージを受信すると、ルールエンジンでルールマッチングを開始します。
2. **ルールベース処理**：マッチしたルールがメッセージをフィルタリング、変換、またはペイロードの強化など定義された処理を行います。
3. **Kafkaへのデータ転送**：ルールエンジンで定義されたルールがKafkaへの転送アクションをトリガーします。Kafka Sinkを使用し、MQTTトピックを事前定義されたKafkaトピックにマッピングし、処理済みのメッセージとデータをKafkaトピックに書き込みます。

Kafkaにデータが取り込まれた後は、以下のような方法で消費・処理が可能です。

- バックエンドサービスがKafkaトピックからリアルタイムデータストリームを直接消費。
- Kafka Streamsを使ったリアルタイム集約、相関分析、アナリティクス。
- Kafka Connectを利用し、MySQLやElasticsearchなど外部システムへデータ転送、保存やさらなる処理。

## 特長とメリット

Apache Kafkaとのデータ統合は以下の特長とメリットを提供します。

- **信頼性の高い双方向IoTデータメッセージング**：EMQXは不安定なネットワーク環境でもMQTTメッセージをKafkaへ確実に転送し、バックエンドのKafkaメッセージを接続されたIoTクライアントに配信します。
- **ペイロード変換**：メッセージはKafkaへ転送する前にSQLルールでフィルタリング、強化、変換が可能です。
- **効果的なトピックマッピング**：MQTTトピックやユーザープロパティをKafkaトピックやヘッダーに柔軟にマッピングでき、一対一、一対多、ワイルドカードベースのマッピングをサポートします。
- **柔軟なパーティション選択戦略**：MQTTトピックやクライアントに基づいて同一Kafkaパーティションへメッセージを転送可能です。
- **高スループット処理**：同期・非同期のKafka書き込みをサポートし、レイテンシとスループットのバランスを異なるワークロードに合わせて調整可能です。
- **ランタイムメトリクス**：各SinkおよびSourceの総メッセージ数、成功/失敗数、現在のレートなどの実行時メトリクスを閲覧可能です。
- **動的設定**：ダッシュボードまたは設定ファイルからSinkおよびSourceの動的設定が可能です。

これらの機能により、効率的なデータ取り込みと管理が可能なスケーラブルでレジリエントなIoTデータプラットフォームを構築できます。

## はじめる前に

このセクションでは、EMQXダッシュボードでKafka SinkおよびSourceを作成する前に必要な準備について説明します。

### 前提条件

- EMQXデータ統合の[ルール](./rules.md)に関する知識
- [データ統合](./data-bridges.md)に関する知識

### Kafkaサーバーのセットアップ

ここではmacOSを例にインストール手順を示します。以下のコマンドでKafkaをインストールし起動できます。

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

EMQXでデータ統合を作成する前に、関連するKafkaトピックを作成してください。以下のコマンドで、Sink用の`testtopic-in`とSource用の`testtopic-out`の2つのトピックを作成します。

```bash
bin/kafka-topics.sh --create --topic testtopic-in --bootstrap-server localhost:9092

bin/kafka-topics.sh --create --topic testtopic-out --bootstrap-server localhost:9092
```

## Kafkaプロデューサーコネクターの作成

Kafka Sinkアクションを追加する前に、EMQXとKafka間の接続を確立するためKafkaプロデューサーコネクターを作成する必要があります。

1. EMQXダッシュボードで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックし、コネクター選択画面で **Kafka Producer** を選択して **Next** をクリックします。

3. 名前と説明を入力します。例：`my-kafka`。名前はKafka Sinkとコネクターを関連付けるために使用され、クラスター内で一意である必要があります。

4. Kafka接続に必要なパラメーターを設定します：
   - **Bootstrap Hosts**：`127.0.0.1:9092`を入力します。この例ではEMQXとKafkaが同一マシン上で動作していることを想定しています。異なるマシンの場合は実際のKafkaブローカーアドレスを入力してください。EMQX 6.2.4以降はIPv6アドレスを角括弧で囲んで指定可能です（例：`[::1]:9092`）。
   - **IP Family**：EMQX 6.2.4以降、Kafkaブローカーへの接続に使用するIPアドレスファミリーを選択します。
     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。
   - **Authentication**：Kafkaクラスターの認証方式を選択します。以下の方式をサポートしています。
     - `None`：認証不要。
     - `AWS IAM for MSK`：Amazon EC2上のEMQXからAmazon MSKクラスターへ接続する場合に使用。
     - `OAuth`：OAuth 2.0ベースの認証で、OAuthまたはOIDCをサポートするKafkaクラスターに接続。
     - `Basic Auth`：ユーザー名とパスワードによる認証。メカニズム（`plain`、`scram_sha_256`、`scram_sha_512`）を選択する必要あり。
     - `Kerberos`：Kerberos（GSSAPI）認証。Kerberosプリンシパルとキータブファイルの指定が必要。
   
     詳細は[認証方式](#authentication-method)を参照してください。
   
   - 暗号化接続を確立する場合は、**Enable TLS**のトグルをオンにします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。
   - **Request Timeout**：Kafkaからの応答待ち時間（秒）を指定します。デフォルトは`30`秒です。タイムアウト超過時は接続が古くなったとみなし再接続します。値が小さすぎるとKafkaがリクエストを受理しても応答が遅延し、EMQXが再送することで重複メッセージや過剰な下流データ量が発生する可能性があります。

   - **Advanced Settings**（任意）：[詳細設定](#advanced-configurations)を参照してください。

5. **Create**をクリックする前に、**Test Connection**でKafkaサーバーへの接続確認が可能です。

6. **Create**をクリックしてコネクターの作成を完了します。

作成後、コネクターは自動的にKafkaへ接続します。次に、このコネクターを利用してKafkaクラスターへデータを転送するルールを作成します。

### 認証方式

EMQXでKafkaコネクターを作成する際、Kafkaクラスターのセキュリティ設定に応じて複数の認証方式から選択可能です。

- **None**：認証不要。

- **MSK IAM**：Amazon EC2上のEMQXからAmazon MSKクラスターへ接続する場合に使用。

  この方式はEC2インスタンスのメタデータサービスを利用し、IAMポリシーに基づく認証トークンを生成します。

  ::: tip 重要なお知らせ

  MSK IAM認証は、EMQXがEC2インスタンス上で動作しMSKクラスターに接続する場合のみサポートされます。これはEC2インスタンスメタデータサービスに依存するためです。

  `iptables`や`nftables`でホストレベルのイグレスフィルタリングを行う場合、`169.254.169.254`へのアクセスをブロックしないでください。EMQXはMSK IAM認証のためにメタデータサービスへアクセスする必要があります。同様の例外は、S3、S3 Tables、DynamoDB、KinesisなどEC2メタデータから認証情報を取得するAWSベースの他のコネクターにも適用されます。詳細は[ルールエンジンポリシーとファイアウォールルールによるSSRF緩和](../../guides/cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)を参照してください。

  :::

- **OAuth**：OAuth 2.0ベースの認証で、OAuthまたはOIDCをサポートするKafkaクラスター（Confluent CloudやOAuth有効化済みの自己管理Kafkaなど）に接続します。

  EMQXはOAuth 2.0クライアントとして動作し、OAuth認可サーバーから定期的にアクセストークンを取得します。これらのトークンを用いてKafkaブローカーへSASL/OAUTHBEARERメカニズムで認証します。

  必要なパラメーターは以下の通りです。

  - **OAuth Grant Type**：アクセストークン取得に使用するOAuth 2.0のグラントタイプ（現状は`client_credentials`のみサポート）。
  - **OAuth Token Endpoint URI**：OAuth/OIDCプロバイダーのトークンエンドポイントURI。EMQXはここにトークンリクエストを送信します。
  - **OAuth Client ID**：OAuth認可サーバーに登録されたクライアントID。
  - **OAuth Client Secret**：クライアントIDに対応するシークレット。トークン取得時の認証に使用。
  - **OAuth Request Scope**：（任意）トークンリクエストに含めるスコープ。
  - **SASL Extensions**：（高度な設定、任意）認証時にSASL拡張として送信する追加のキー・バリュー。Confluent Cloudなど一部のKafkaプロバイダーでメタデータ（`logicalCluster`、`identityPoolId`など）を渡すために必要です。

  Confluent CloudのOAuth/OIDC認証の詳細は[公式ドキュメント](https://docs.confluent.io/cloud/current/security/authenticate/workload-identities/identity-providers/oauth/overview.html)を参照してください。

- **Basic Auth**：ユーザー名とパスワードによる認証。

  選択時は以下を指定します。

  - **Mechanism**：`plain`、`scram_sha_256`、`scram_sha_512`から選択。
  - **Username**、**Password**：Kafkaクラスター認証用の資格情報。

- **Kerberos**：Kerberos GSSAPI認証。

  指定が必要な項目：

  - **Kerberos Principal**：認証に使用するKerberosプリンシパル。
  - **Kerberos Keytab File**：非対話認証用のキータブファイルのパス。

  ::: tip 重要なお知らせ

  KerberosキータブファイルはすべてのEMQXノードで同一パスに配置し、EMQXサービスユーザーが読み取り権限を持つ必要があります。

  :::

## Kafka Sinkを用いたルールの作成

このセクションでは、MQTTトピック`t/#`からのメッセージを処理し、Kafka Sinkを使ってKafkaの`testtopic-in`トピックに送信するルールの作成方法を説明します。

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. **SQL Editor**に以下のステートメントを入力します。これはトピック`t/#`のMQTTメッセージをKafkaに転送する例です。

   注意：独自のSQL文を指定する場合は、Sinkで必要なすべてのフィールドを`SELECT`句に含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   ::: tip

   初心者の方は**SQL Examples**や**Try It Out**をクリックしてSQLルールを学習・テストできます。

   :::

   ::: tip

   EMQX v5.7.2からルールSQLで環境変数を読み取る機能が追加されました。詳細は[ルールSQLで環境変数を使う](#use-environment-variables)を参照してください。

   :::

5. **Create Rule**ページで + **Add Action** をクリックし、ルールの出力を定義します。

6. **Type of Action**ドロップダウンから`Kafka Producer`を選択します。

   **Action**ドロップダウンはデフォルトの`Create Action`のままにします。

   > 既存のSinkを選択することも可能ですが、この例では新規作成します。

7. **Name**と任意で**Description**を入力します。

8. **Connector**ドロップダウンから先ほど作成した`my-kafka`コネクターを選択します。必要に応じて新規作成も可能です。[Kafkaプロデューサーコネクターの作成](#create-a-kafka-producer-connector)を参照してください。

9. Sinkのデータ送信方法を設定します。

      - **Kafka Topic**：メッセージをパブリッシュするKafkaトピック。`testtopic-in`を入力します。EMQX v5.7.2以降は動的トピック設定もサポートしています。[変数テンプレートの使用](#use-variable-templates)を参照してください。
      - **Kafka Headers**：Kafkaメッセージに付加する任意のキー・バリュー形式のメタデータ。ヘッダー値はオブジェクトとして解決される必要があります。**Kafka Header Value Encode Type**でエンコード方式を選択し、**Add**で複数追加可能です。
      - **Message Key**：Kafkaメッセージのキー。パーティション割り当てやメッセージ順序に使用されます。静的文字列または`${.clientid}`などのプレースホルダーを含めることが可能です。
      - **Message Value**：テンプレートからレンダリングされるKafkaメッセージのペイロード。静的文字列または`${.}`などのプレースホルダーを使い、ルールコンテキストから動的に値を生成可能です。テンプレートが`NULL`に解決された場合（例：参照フィールドが存在しない場合）、空文字列ではなくKafkaの`NULL`値が生成されます。
      - **Message Timestamp**：Kafkaメッセージのタイムスタンプ。固定値または`${timestamp}`などのプレースホルダーでルール出力から動的に設定可能です。
      - **Partition Strategy**：プロデューサーがKafkaパーティションにメッセージを分配する方法を選択します。
      - **Partitions Limit**：プロデューサーがメッセージを送信する最大パーティション数を制限します。有効にすると、利用可能なすべてのパーティションではなく指定数のパーティション間でのみメッセージを分配します。
      - **Compression**：Kafkaメッセージのレコード圧縮/解凍に使用する圧縮アルゴリズムを指定します。

10. **フォールバックアクション**（任意）：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義可能です。プライマリSinkがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

11. **詳細設定**（任意）：[詳細設定](#advanced-configuration)を参照してください。

12. **Create**をクリックしてSinkの作成を完了します。作成後は**Create Rule**ページに戻り、新規Sinkがルールアクションに追加されます。

13. **Create**をクリックしてルール作成を完了します。

![kafka_producer_bridge](./assets/kafka_producer_bridge.png)

これでルールが正常に作成され、**Integration** -> **Rules**ページで新しいルールを確認でき、**Actions(Sink)**タブでKafkaプロデューサーSinkを確認できます。

また、**Integration** -> **Flow Designer**でトポロジーを表示可能です。トポロジーでは、トピック`t/#`のメッセージがルール`my_rule`で解析されKafkaに送信・保存される様子を直感的に把握できます。

### Kafka動的トピックの設定

EMQX v5.7.2以降、KafkaプロデューサーSink設定で環境変数や変数テンプレートを使いKafkaトピックを動的に設定可能です。本節ではこれら2つのユースケースを紹介します。

#### 環境変数の利用

EMQX v5.7.2では、ルールSQL処理段階で[環境変数](../../guides/configuration/configuration.md#environment-variables)の値を動的にメッセージフィールドに割り当てる機能が追加されました。これはルールエンジンの組み込みSQL関数[getenv](./rule-sql-builtin-functions.md#system-function)を使い、EMQXの環境変数を取得してSQL処理結果に設定します。この機能を応用し、Kafka SinkルールアクションのKafkaトピック設定でルール出力のフィールドを参照しトピックを設定できます。以下はその例です。

::: tip 注意

他のシステム環境変数の漏洩を防ぐため、ルールエンジンで使用する環境変数名は必ず`EMQXVAR_`という固定プレフィックスを付ける必要があります。例えば`getenv`関数で`KAFKA_TOPIC`を読み取る場合、環境変数名は`EMQXVAR_KAFKA_TOPIC`としてください。

:::

1. Kafkaを起動し、`testtopic-in`というKafkaトピックを事前作成します。[はじめる前に](#before-you-start)を参照してください。

2. EMQXを起動し環境変数を設定します。zipインストールの場合、起動時に環境変数を直接指定可能です。例としてKafkaトピック`testtopic-in`を環境変数`EMQXVAR_KAFKA_TOPIC`に設定します。

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. コネクターを作成します。[Kafkaプロデューサーコネクターの作成](#create-a-kafka-producer-connector)を参照してください。

4. Kafka Sinkルールを設定し、**SQL Editor**に以下のステートメントを入力します。

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

   ![kafka_dynamic_topic_sql](./assets/kafka_dynamic_topic_sql.png)

5. SQLテストを有効にし、環境変数値`testtopic-in`が正しく取得できることを確認します。

   ![kafka_dynamic_topic_sql_test](./assets/kafka_dynamic_topic_sql_test.png)

6. KafkaプロデューサーSinkにアクションを追加します。ルールの右側の**Action Outputs**で**Add Action**をクリックします。

   - **Connector**：先に作成したコネクター`test-kafka`を選択。
   - **Kafka Topic**：SQLルール出力の変数テンプレート`${kafka_topic}`形式で設定。

   ![kafka_dynamic_topic](./assets/kafka_dynamic_topic.png)

7. その他の設定は[Kafka Sinkを用いたルールの作成](#create-a-rule-with-kafka-sink)を参照し、最後に**Create**をクリックしてルール作成を完了します。

8. [Kafkaプロデューサールールのテスト](#test-kafka-producer-rule)の手順に従い、Kafkaへメッセージを送信します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -i pub -t t/Connection -q 1 -m 'payload string'
   ```

   メッセージはKafkaトピック`testtopic-in`で受信されるはずです。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server 127.0.0.1:9092 \
     --topic testtopic-in

   {"payload":"payload string","kafka_topic":"testtopic-in"}
   {"payload":"payload string","kafka_topic":"testtopic-in"}
   ```

#### 変数テンプレートの利用

**Kafka Topic**フィールドに静的トピック名を設定する以外に、変数テンプレートを使って動的にトピックを生成可能です。これによりメッセージ内容に基づきKafkaトピックを構築でき、柔軟なメッセージ処理・分配が可能になります。例えば`device-${payload.device}`のように設定すれば、特定デバイスからのメッセージを`device-1`のようなデバイスID付きトピックに簡単に送信できます。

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

このキーがない場合、トピックのレンダリングに失敗し、メッセージは回復不能な形で破棄されます。

また、Kafka側で`device-1`、`device-2`など解決されるすべてのトピックを事前作成しておく必要があります。存在しないトピック名に解決された場合もメッセージは破棄されます。

## Kafkaプロデューサールールのテスト

Kafkaプロデューサールールが期待通り動作するかをテストするために、[MQTTX](https://mqttx.app/en)を使ってMQTTメッセージをEMQXにパブリッシュするクライアントをシミュレートできます。

1. MQTTXでトピック`t/1`にメッセージを送信します。

```bash
mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Kafka" }'
```

2. **Actions(Sink)**ページでSink名をクリックし統計情報を確認します。Sinkの稼働状況に新規受信メッセージ数と新規送信メッセージ数が1件ずつ増えているはずです。

3. 以下のコマンドで`testtopic-in`トピックにメッセージが書き込まれているか確認します。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server 127.0.0.1:9092  --topic testtopic-in
   ```

<!--TODO 5.4 refactor-->

## Kafkaコンシューマーコネクターの作成

Kafka Sourceアクションを追加する前に、EMQXとKafka間の接続を確立するためKafkaコンシューマーコネクターを作成します。

1. EMQXダッシュボードで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックします。

3. **Create Connector**ページで **Kafka Consumer** を選択し、**Next**をクリックします。

4. ソースの名前を入力します。英数字の組み合わせで、例：`my-kafka-source`。

5. ソースの接続情報を入力します。
   - **Bootstrap Hosts**：`127.0.0.1:9092`を入力します。EMQXとKafkaが同一マシン上で動作していることを想定しています。異なるマシンの場合は実際のKafkaブローカーアドレスを入力してください。EMQX 6.2.4以降はIPv6アドレスを角括弧で囲んで指定可能です（例：`[::1]:9092`）。
   - **IP Family**：EMQX 6.2.4以降、Kafkaブローカーへの接続に使用するIPアドレスファミリーを選択します。
     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。
   - **Authentication**：Kafkaクラスターの認証方式を選択します。以下の方式をサポートしています。
     - `None`：認証不要。
     - `authentication_msk_iam`：Amazon EC2上のEMQXからAWS MSKクラスターへ接続する場合に使用。
     - `OAuth`：OAuth 2.0による認証設定。
     - `Basic Auth`：**Mechanism**（`plain`、`scram_sha_256`、`scram_sha_512`）を選択し、**Username**と**Password**を指定。
     - `Kerberos`：**Kerberos Principal**と**Kerberos Keytab File**を指定。

     詳細は[認証方式](#authentication-method)を参照してください。
   
   - 暗号化接続を確立する場合は、**Enable TLS**のトグルをオンにします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

   - **Advanced Settings**（任意）：[詳細設定](#advanced-configuration)を参照してください。

6. **Create**をクリックする前に、**Test Connection**でKafkaサーバーへの接続確認が可能です。

11. **Create**をクリックします。関連ルールの作成オプションが表示されます。[KafkaコンシューマーSourceを用いたルールの作成](#create-a-rule-with-kafka-consumer-source)を参照してください。

## KafkaコンシューマーSourceを用いたルールの作成

このセクションでは、KafkaコンシューマーSourceで転送されたメッセージをさらに処理し、MQTTトピックに再パブリッシュするルールの作成方法を説明します。

### ルールSQLの作成

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. Kafkaソース`$bridges/kafka_consumer:<sourceName>`から変換されたメッセージをEMQXに転送する場合、**SQL Editor**に以下のステートメントを入力します。

   注意：独自のSQL文を指定する場合、後続の再パブリッシュアクションで必要なすべてのフィールドを`SELECT`句に含めてください。Kafka Sourceの`SELECT`句では`ts_type`、`topic`、`ts`、`event`、`headers`、`key`、`metadata`、`value`、`timestamp`、`offset`、`node`などのフィールドが使用可能です。

   ```sql
   SELECT
     *
   FROM
     "$bridges/kafka_consumer:<sourceName>"
   ```

   注意：初心者の方は**SQL Examples**や**Enable Test**をクリックしてSQLルールを学習・テストできます。

### KafkaコンシューマーSourceをデータ入力に追加

1. **Create Rule**ページの右側の**Data Inputs**タブを選択し、**Add Input**をクリックします。

2. **Input Type**ドロップダウンから**Kafka Consumer**を選択します。**Source**ドロップダウンはデフォルトの`Create Source`のままか、既存のKafkaコンシューマーSourceを選択します。この例では新規作成してルールに追加します。

3. ソースの名前と説明を入力します。

4. **Connector**ドロップダウンから先ほど作成した`my-kafka-consumer`コネクターを選択します。必要に応じて隣のボタンで新規作成も可能です。[Kafkaコンシューマーコネクターの作成](#create-a-kafka-consumer-connector)を参照してください。

5. 以下の項目を設定します。

   - **Kafka Topic**：コンシューマーソースが購読するKafkaトピックを指定します。
   - **Group ID**：このソースのコンシューマーグループIDを指定します。未指定の場合はソース名に基づき自動生成されます。
   - **Key Encoding Mode**、**Value Encoding Mode**：Kafkaメッセージのキーと値のエンコードモードを選択します。

7. **Offset Reset Policy**：Kafkaコンシューマーがオフセットを持たない、または無効な場合に読み取り開始位置を指定します。

   - `latest`：最新のオフセットから読み取り開始し、開始前のメッセージはスキップ。
   - `earliest`：パーティションの先頭から読み取り開始し、過去のすべてのメッセージを読み取る。

8. **詳細設定**（任意）：[詳細設定](#advanced-configuration)を参照してください。

9. **Test Connectivity**でKafkaサーバーへの接続確認が可能です。

10. **Create**をクリックしてソース作成を完了します。**Create Rule**ページの**Data Inputs**タブに新規ソースが表示されます。

### 再パブリッシュアクションを追加

1. **Action Outputs**タブを選択し、+ **Add Action**をクリックしてルールトリガーアクションを定義します。

2. **Type of Action**ドロップダウンから**Republish**を選択します。

3. **Topic**と**Payload**フィールドに再パブリッシュしたいトピックとペイロードを入力します。例として` t/1`と`${.}`を入力します。
   - **Topic**フィールドには`${}`を使い動的にMQTTトピックを指定可能です。例：`t/${key}`（`${}`内のパラメーターはSQLの`SELECT`句に含める必要があります）。
4. **Add**をクリックしてアクションをルールに追加します。

5. **Create Rule**ページで**Save**をクリックします。

![Kafka_consumer_rule](./assets/Kafka_consumer_rule.png)

## Kafka Sourceルールのテスト

Kafka Sourceとルールが期待通り動作するかをテストするために、[MQTTX](https://mqttx.app/)でEMQXのトピックをサブスクライブするクライアントをシミュレートし、KafkaプロデューサーでKafkaトピックにデータを生成します。KafkaからのデータがEMQXでクライアントがサブスクライブするトピックに再パブリッシュされるか確認します。

1. MQTTXでトピック`t/1`をサブスクライブします。

   ```bash
   mqttx sub -t t/1 -v
   ```

2. 新しいコマンドラインを開き、以下のコマンドでKafkaプロデューサーを起動します。

   ```bash
   bin/kafka-console-producer --bootstrap-server 127.0.0.1:9092 --topic testtopic-out
   ```

   メッセージ入力待ちになります。

3. `{"msg": "Hello EMQX"}`を入力し、`testtopic-out`トピックにメッセージを生成します。

4. MQTTXのサブスクリプションで、Kafkaからの以下のメッセージがトピック`t/1`で受信されることを確認します。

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

このセクションでは、データ統合のパフォーマンス最適化や特定シナリオに応じたカスタマイズのための詳細設定オプションを説明します。コネクター、Sink、Source作成時に**Advanced Settings**を展開し、ビジネス要件に応じて以下の設定を行えます。

| 項目                                    | 説明                                                         | 推奨値             |
| --------------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation               | （プロデューサーコネクターのみ）有効にすると、クライアントがメタデータ取得リクエストを送信した際にKafkaトピックが存在しなければ自動作成を許可します。 | `disabled`         |
| Min Metadata Refresh Interval           | クライアントがKafkaブローカーやトピックのメタデータを更新する最小間隔。値が小さすぎるとKafkaサーバーの負荷が増加します。 | `3`秒              |
| Metadata Request Timeout                | Kafkaからメタデータ取得リクエストの最大待機時間。                 | `5`秒              |
| Connect Timeout                         | TCP接続確立の最大待機時間。認証時間も含みます。                 | `5`秒              |
| Max Wait Time (Source)                  | Kafkaブローカーからのフェッチ応答の最大待機時間。                 | `1`秒              |
| Fetch Bytes (Source)                    | Kafkaから1回のフェッチリクエストで取得するバイト数。設定値がメッセージサイズより小さいとフェッチ性能に悪影響があります。 | `896` KB           |
| Max Batch Bytes (Sink)                  | Kafkaバッチ内で収集するメッセージの最大サイズ（バイト）。Kafkaブローカーのデフォルトは1MBですが、EMQXはKafkaメッセージのエンコードオーバーヘッドを考慮しやや小さめに設定しています。単一メッセージがこのサイズを超える場合は別バッチで送信されます。 | `896` KB           |
| Offset Commit Interval (Source)         | コンシューマーグループごとのオフセットコミットリクエスト間隔。     | `5`秒              |
| Required Acks (Sink)                    | Kafkaパーティションリーダーがフォロワーから待つ確認応答の種類：<br />`all_isr`：全てのインシンクレプリカからの応答を要求。<br />`leader_only`：リーダーのみ応答を要求。<br />`none`：Kafkaからの応答不要。 | `all_isr`          |
| Partition Count Refresh Interval (Source) | Kafkaプロデューサーがパーティション数増加を検知する間隔。増加検知後、`partition_strategy`に基づき新パーティションへメッセージを分配します。 | `60`秒             |
| Max Inflight (Sink)                     | Kafkaプロデューサーが応答待ちのまま送信可能なバッチ数（パーティションごと）。値が大きいほどスループット向上が期待できますが、1より大きいとメッセージ順序が入れ替わるリスクがあります。 | `10`               |
| Query Mode (Source)                     | 非同期または同期クエリモードを選択し、メッセージ送信を最適化します。非同期モードではKafka書き込みがMQTTパブリッシュをブロックしませんが、クライアントがKafka到着前にメッセージを受信する可能性があります。 | `Async`            |
| Synchronous Query Timeout (Sink)        | 同期クエリモード時の最大待機時間。メッセージ送信完了をタイムリーに保証し、長時間待機を防ぎます。同期モード時のみ有効。 | `5`秒              |
| Buffer Mode (Sink)                      | メッセージ送信前にバッファリングするかどうかを定義。メモリバッファリングは送信速度を向上させます。<br />`memory`：メモリにバッファ。EMQXノード再起動でメッセージは失われます。<br />`disk`：ディスクにバッファ。再起動後もメッセージ保持。<br />`hybrid`：初めはメモリにバッファし、一定サイズ超過時にディスクへオフロード。メモリモード同様、再起動でメッセージは失われます。 | `memory`           |
| Per-partition Buffer Limit (Sink)       | Kafkaパーティションごとの最大バッファサイズ（バイト）。制限到達時は古いメッセージを破棄してバッファ空間を確保します。メモリ使用量とパフォーマンスのバランス調整に役立ちます。 | `2` GB             |
| Segment File Bytes (Sink)               | バッファモードが`disk`または`hybrid`の場合に適用。メッセージ保存用の分割ファイルサイズを制御し、ディスクストレージの最適化に影響します。 | `100` MB           |
| Memory Overload Protection (Sink)       | バッファモードが`memory`の場合に適用。高メモリ圧迫時に古いバッファメッセージを自動破棄し、システムの安定性を確保します。Linuxシステムのみ有効。 | `Enabled`          |
| Socket Send / Receive Buffer Size       | ソケットバッファサイズを管理し、ネットワーク送信性能を最適化します。 | `1024` KB          |
| TCP Keepalive                           | Kafkaブリッジ接続でTCPキープアライブを有効化し、長時間の非アクティブ状態による接続切断を防ぎます。値は`Idle, Interval, Probes`の3つの数値のカンマ区切りで指定します。<br />Idle：サーバーがキープアライブプローブを送信開始するまでのアイドル秒数（Linuxデフォルト7200秒）。<br />Interval：プローブ間隔秒数（Linuxデフォルト75秒）。<br />Probes：応答なしで接続切断とみなすプローブ最大回数（Linuxデフォルト9回）。<br />例：`240,30,5`は240秒アイドル後にプローブ開始、30秒間隔で最大5回送信し応答なしで切断。 | `none`             |
| Max Batch Age (Sink)                    | プロデューサーバッファ内でメッセージが保持される最大期間。期間超過時は送信せず破棄します。バッチ内のすべてのメッセージが期限切れの場合にバッチを破棄。切断中や応答待ちのメッセージも対象。破棄されたメッセージは`dropped.expired`メトリクスにカウント。デフォルトは`infinity`で期限切れなし。バッファオーバーフロー時は期限切れに関係なく破棄される場合あり。 | `infinity`         |
| Max Retries (Sink)                      | Kafkaがリトライ可能なエラー（例：パーティションリーダー変更）を返した場合の最大再試行回数。初回試行と全リトライが失敗した場合、バッチは破棄され、各メッセージは`failed`メトリクスにカウント。明示的なKafkaエラー応答のみリトライカウントを増加。接続切断による再送はカウントせず、`max_batch_age`で制限。デフォルトは`infinity`で無制限リトライ。 | `infinity`         |
| Reconnect Delay (Sink)                  | 接続切断後、プロデューサーがKafkaへ再接続を試みるまでの遅延時間。切断中もメッセージはバッファに蓄積され、バッファ制限や`max_batch_age`の影響を受ける。デフォルトは`2`秒。 | `2`秒              |
| Max Linger Time                         | パーティションごとのプロデューサーがより大きなバッチを作成するために待機する最大時間。すべてのバッファモードに適用。デフォルト`0`は待機なしでレイテンシ最適化。小さな遅延を許容できる場合は設定するとKafkaへのリクエスト数削減に効果的。ディスクバッファ時はバッファ書き込み前に待機。ディスクIOPS削減には最低`5ms`推奨。 | `0`ミリ秒          |
| Max Linger Bytes                        | パーティションごとのプロデューサーがバッチ送信を開始するまでに蓄積する最大バイト数。 | `10` MB            |
| Health Check Interval                   | コネクターの稼働状況をチェックする間隔。                           | `15`秒             |

## さらに詳しく

EMQXはApache Kafkaとのデータ統合に関する豊富な学習リソースを提供しています。以下のリンクから詳細を学べます。

**ブログ：**

- [MQTTとKafkaでつなぐコネクテッドビークルのストリーミングデータパイプライン：3分でわかるガイド](https://www.emqx.com/en/blog/building-connected-vehicle-streaming-data-pipelines-with-mqtt-and-kafka)
- [MQTTとKafka：IoTデータ統合を強化する](https://www.emqx.com/en/blog/mqtt-and-kafka)
- [MQTTパフォーマンスベンチマークテスト：EMQX-Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**ベンチマークレポート：**

- [EMQX Enterpriseパフォーマンスベンチマークテスト：Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**動画：**

- [EMQX Cloudルールエンジンを使ったデバイスデータのKafkaブリッジ](https://www.emqx.com/en/resources/bridge-device-data-to-kafka-using-the-emqx-cloud-rule-engine)（Cloudルールエンジンに関する動画で、将来的により適切な動画に置き換え予定）
