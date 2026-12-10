# Apache KafkaへのMQTTデータストリーミング

[Apache Kafka](https://kafka.apache.org/)は、アプリケーションやシステム間でのデータストリームのリアルタイム転送を処理できる、広く使われているオープンソースの分散イベントストリーミングプラットフォームです。しかし、KafkaはエッジIoT通信向けに設計されておらず、Kafkaクライアントは安定したネットワーク接続とより多くのハードウェアリソースを必要とします。IoTの領域では、デバイスやアプリケーションから生成されるデータは軽量なMQTTプロトコルを使って送信されます。EMQXのKafkaとの統合により、ユーザーはMQTTデータをKafkaにシームレスにストリーミングできます。MQTTのデータストリームはKafkaのトピックに取り込まれ、リアルタイムの処理、保存、分析が可能です。逆に、KafkaのトピックデータはMQTTデバイスによって消費され、タイムリーなアクションを実現します。

<img src="./assets/kafka_bridge.jpg" alt="kafka_bridge" style="zoom:67%;" />

本ページでは、EMQXとKafka間のデータ統合について包括的に紹介し、データ統合の作成と検証方法を実践的に説明します。

## 動作概要

Apache Kafkaとのデータ統合は、MQTTベースのIoTデータとKafkaの強力なデータ処理能力のギャップを埋めるためにEMQXに標準搭載された機能です。組み込みの[ルールエンジン](./rules.md)コンポーネントにより、両プラットフォーム間のデータストリーミングと処理を簡素化し、複雑なコーディングを不要にします。

以下の図は、自動車IoTで使われるEMQXとKafka間の典型的なデータ統合アーキテクチャを示しています。

<img src="./assets/kafka_architecture.png" alt="kafka_architecture" style="zoom:67%;" />

<!-- 将数据流入或流出 Apache Kafka 需要分别创建 Kafka Sink（向 Kafka 发送消息）和 Kafka Source（从 Kafka 接收消息）。以 Sink 为例，其工作流程如下： -->
Apache Kafkaへのデータの流入および流出には、それぞれKafka Sink（Kafkaへメッセージを送信）とKafka Source（Kafkaからメッセージを受信）を作成する必要があります。ここではSinkを例に、そのフローを説明します。

1. **メッセージのパブリッシュと受信**：接続された車載IoTデバイスはMQTTプロトコルを通じてEMQXに正常に接続し、定期的に状態データを含むメッセージをMQTTでパブリッシュします。EMQXがこれらのメッセージを受信すると、ルールエンジン内でマッチング処理を開始します。
2. **メッセージデータの処理**：ブローカーと一体化した組み込みルールエンジンにより、MQTTメッセージはトピックマッチングルールに基づいて処理されます。メッセージが到着するとルールエンジンを通過し、定義されたルールが評価されます。ペイロード変換が指定されている場合は、データ形式の変換、特定情報のフィルタリング、追加コンテキストによるペイロードの強化などの変換が適用されます。
3. **Kafkaへのブリッジ**：ルールエンジンで定義されたルールがメッセージのKafkaへの転送アクションをトリガーします。Kafkaブリッジ機能を使い、MQTTトピックは事前定義されたKafkaトピックにマッピングされ、処理済みのメッセージとデータはKafkaトピックに書き込まれます。

車両データがKafkaに取り込まれた後、以下のように柔軟にデータを活用できます。

- サービスはKafkaクライアントと直接統合し、特定トピックのリアルタイムデータストリームを消費してカスタマイズされたビジネス処理を実現可能です。
- Kafka Streamsを利用してストリーム処理を行い、車両状態のメモリ内集約や相関付けによるリアルタイム監視が可能です。
- Kafka Connectコンポーネントを使い、MySQLやElasticSearchなど外部システムへのデータ出力を行い、保存に活用できます。

## 特長と利点

Apache Kafkaとのデータ統合は、以下の特長と利点をビジネスにもたらします。

- **信頼性の高い双方向IoTデータメッセージング**：Kafkaと予測困難なモバイルネットワーク上で動作するリソース制限のあるIoTデバイス間のデータ通信は、ネットワーク不安定時のメッセージングに優れたMQTTプロトコルで処理されます。EMQXはMQTTメッセージをバッチでKafkaに転送するだけでなく、バックエンドシステムからのKafkaメッセージをサブスクライブし、接続されたIoTクライアントに配信します。
- **ペイロード変換**：メッセージペイロードは送信時に定義されたSQLルールで処理可能です。例えば、総メッセージ数、成功／失敗配信数、メッセージレートなどのリアルタイムメトリクスを含むペイロードは、データ抽出、フィルタリング、強化、変換を経てKafkaに取り込まれます。
- **効果的なトピックマッピング**：多数のIoTビジネストピックをKafkaトピックにマッピング可能です。EMQXはMQTTユーザープロパティをKafkaヘッダーにマッピングし、1対1、1対多、多対多の柔軟なトピックマッピング方法をサポートし、MQTTトピックフィルター（ワイルドカード）も対応します。
- **柔軟なパーティション選択戦略**：MQTTトピックやクライアントに基づき、同じKafkaパーティションへのメッセージ転送をサポートします。
- **高スループット状況での処理能力**：EMQX Kafkaプロデューサーは同期・非同期両方の書き込みモードをサポートし、リアルタイム優先やパフォーマンス優先のデータ書き込み戦略を区別可能で、シナリオに応じてレイテンシとスループットのバランスを柔軟に調整できます。
- **ランタイムメトリクス**：各SinkおよびSourceの総メッセージ数、成功／失敗数、現在のレートなどのランタイムメトリクスを閲覧可能です。
- **動的設定**：Dashboardや設定ファイルでSinkおよびSourceを動的に設定できます。

これらの特長により、効果的で堅牢なIoTプラットフォームアーキテクチャの構築を支援し、増加するIoTデータを安定したネットワーク接続下で送信し、効率的に保存・管理できます。

## はじめる前に

このセクションでは、EMQX DashboardでKafka SinkおよびSourceを作成する前に必要な準備について説明します。

### 前提条件

- EMQXデータ統合の[ルール](./rules.md)に関する知識
- [データ統合](./data-bridges.md)に関する知識

### Kafkaサーバーのセットアップ

ここではmacOSを例にインストールと起動手順を示します。以下のコマンドでKafkaをインストール・起動できます。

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

EMQXでデータ統合を作成する前に、関連するKafkaトピックを作成してください。以下のコマンドでKafkaに2つのトピック `testtopic-in`（Sink用）と `testtopic-out`（Source用）を作成します。

```bash
bin/kafka-topics.sh --create --topic testtopic-in --bootstrap-server localhost:9092

bin/kafka-topics.sh --create --topic testtopic-out --bootstrap-server localhost:9092
```

## Kafkaプロデューサーコネクターの作成

Kafka Sinkアクションを追加する前に、EMQXとKafka間の接続を確立するためにKafkaプロデューサーコネクターを作成する必要があります。

1. EMQX Dashboardで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックし、コネクター選択画面で **Kafka Producer** を選択して **Next** をクリックします。

3. 名前と説明を入力します。例：`my-kafka`。名前はKafka Sinkとコネクターを関連付けるために使用され、クラスター内で一意である必要があります。

4. Kafka接続に必要なパラメータを設定します：
   - **Bootstrap Hosts**：`127.0.0.1:9092`を入力します。この例ではEMQXとKafkaが同一マシン上で動作している想定です。異なるマシンの場合は実際のKafkaブローカーアドレスを入力してください。EMQX 6.0.4以降はIPv6アドレスを角括弧で指定可能です（例：`[::1]:9092`）。

   - **IP Family**：EMQX 6.0.4以降、Kafkaブローカーへの接続に使用するIPアドレスファミリーを選択できます：

     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。

   - **Authentication**：Kafkaクラスターが要求する認証方式を選択します。以下の方式をサポートしています：

     - `None`：認証なし。
     - `AWS IAM for MSK`：EMQXがEC2上にデプロイされている場合のAWS MSK用。
     - `Basic Auth`：**mechanism**（`plain`、`scram_sha_256`、`scram_sha_512`）と**username**、**password**を指定。
     - `Kerberos`：**Kerberos Principal**と**Kerberos Keytabファイル**を指定。

     詳細は[認証方式](#authentication-method)を参照してください。

   - 暗号化接続を確立する場合は、**Enable TLS**をオンにします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

   - **Request Timeout**：Kafkaへのリクエスト応答待機時間（秒）を指定します。デフォルトは30秒です。タイムアウト超過時は接続を再確立します。値が小さすぎると、Kafkaはリクエストを受理しても応答を遅延させる場合があり、EMQXは再接続後に再送するため重複メッセージが発生する恐れがあります。

   - **Advanced Settings**（任意）：[詳細設定](#advanced-configuration)を参照してください。

5. **Create**をクリックする前に、**Test Connection**でKafkaサーバーへの接続確認が可能です。

6. **Create**をクリックしてコネクター作成を完了します。

作成後、コネクターは自動的にKafkaに接続します。次に、このコネクターを基にしたルールを作成し、Kafkaクラスターへのデータ転送を設定します。

### 認証方式

EMQXでKafkaコネクターを作成する際、Kafkaクラスターのセキュリティ設定に応じて以下の認証方式を選択できます。

- **None**：認証不要。

- **MSK IAM**：EMQXがAmazon EC2上で動作し、Amazon MSKクラスターに接続する場合に使用します。

  この方式はEC2インスタンスのメタデータサービスを利用し、IAMポリシーに基づく認証トークンを生成します。

  ::: tip 重要

  MSK IAM認証は、EMQXがEC2インスタンス上で動作しMSKクラスターに接続する場合のみサポートされます。`iptables`や`nftables`によるホストレベルの送信フィルタリングを適用する場合、`169.254.169.254`へのアクセスをブロックしないでください。EMQXはMSK IAM認証のためにインスタンスメタデータサービスにアクセスする必要があります。同様の例外は、S3、S3 Tables、DynamoDB、KinesisなどEC2メタデータから認証情報を取得するAWSベースの他のコネクターにも適用されます。詳細は[ルールエンジンポリシーとファイアウォールルールによるSSRF緩和](../../guides/cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)を参照してください。

  :::

- **Basic Auth**：ユーザー名とパスワードによる認証。

  この方式を選択した場合、以下を指定する必要があります：
  - **Mechanism**：`plain`、`scram_sha_256`、`scram_sha_512`のいずれか。
  - **Username**と**Password**：Kafkaクラスター認証用の資格情報。

- **Kerberos**：Kerberos GSSAPIによる認証。

  以下を指定する必要があります：
  - **Kerberos Principal**：認証に使用するKerberosのプリンシパル。
  - **Kerberos Keytabファイル**：非対話認証に使用するkeytabファイルのパス。

  ::: tip 重要

  KerberosのkeytabファイルはすべてのEMQXノードで同一パスに配置し、EMQXサービスユーザーが読み取り権限を持つ必要があります。

  :::

## Kafka Sinkを用いたルールの作成

このセクションでは、MQTTトピック `t/#` のメッセージを処理し、Kafkaの `testtopic-in` トピックに送信するKafka Sinkを使ったルールの作成方法を説明します。

1. EMQX Dashboardで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. **SQL Editor**に以下のステートメントを入力します。これはトピック `t/#` のMQTTメッセージをKafkaに転送する例です。

   注意：独自のSQL構文を指定する場合は、Sinkで必要なすべてのフィールドが`SELECT`句に含まれていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   ::: tip

   初心者の方は **SQL Examples** と **Enable Test** をクリックしてSQLルールを学習・テストできます。

   :::

   ::: tip

   EMQX v5.7.2からルールSQLで環境変数を読み込む機能が追加されました。詳細は[ルールSQLで環境変数を使う](#use-environment-variables)を参照してください。

   :::

5. + **Add Action** ボタンをクリックし、トリガーされるアクションを定義します。**Type of Action**ドロップダウンから `Kafka Producer` を選択し、**Action**はデフォルトの `Create Action` のままにするか、既存のKafka Producerアクションを選択します。この例では新規プロデューサーアクションを作成してルールに追加します。

6. Sinkの名前と説明を対応するテキストボックスに入力します。

7. **Connector**ドロップダウンから先ほど作成した `my-kafka` コネクターを選択します。隣のボタンをクリックするとポップアップで新規コネクターを素早く作成可能です。設定パラメータは[Kafkaプロデューサーコネクターの作成](#create-a-kafka-producer-connector)を参照してください。

8. Sinkのデータ送信方法を設定します：

   - **Kafka Topic**：`testtopic-in` を入力します。EMQX v5.7.2以降、このフィールドは動的トピック設定もサポートします。詳細は[変数テンプレートの使用](#use-variable-templates)を参照してください。

   - **Kafka Headers**：Kafkaメッセージに関連するメタデータやコンテキスト情報を入力します（任意）。プレースホルダーの値はオブジェクトである必要があります。ヘッダー値のエンコードタイプは **Kafka Header Value Encod Type** ドロップダウンから選択可能です。**Add**をクリックしてキー・バリューのペアを追加できます。

   - **Message Key**：Kafkaメッセージのキー。純粋な文字列か`${var}`を含む文字列を入力可能です。

   - **Message Value**：Kafkaメッセージの値。純粋な文字列か`${var}`を含む文字列を入力可能です。

   - **Partition Strategy**：プロデューサーがKafkaパーティションにメッセージを分配する方法を選択します。

   - **Compression**：Kafkaメッセージのレコード圧縮／解凍に使用する圧縮アルゴリズムを指定します。

9. **フォールバックアクション**（任意）：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

10. **詳細設定**（任意）：[詳細設定](#advanced-configuration)を参照してください。

11. **Create**をクリックしてSinkの作成を完了します。作成後、ページは **Create Rule** に戻り、新規Sinkがルールアクションに追加されます。

12. **Create**をクリックしてルール作成全体を完了します。

これでルールが正常に作成され、**Integration** -> **Rules** ページで新規ルールを確認でき、**Actions(Sink)** タブで新規Kafka Producer Sinkも確認できます。

また、**Integration** -> **Flow Designer** でトポロジーを表示できます。トポロジーにより、トピック `t/#` のメッセージがルール `my_rule` によって解析され、Kafkaに送信・保存されていることを直感的に把握可能です。

![Kafka_producer_bridge](./assets/Kafka_producer_bridge.png)

### Kafkaの動的トピック設定

EMQX v5.7.2以降、Kafka Producer Sink設定で環境変数や変数テンプレートを使いKafkaトピックを動的に設定できます。本節ではこれら2つの動的トピック設定のユースケースを紹介します。

#### 環境変数の使用

EMQX v5.7.2は、ルールSQL処理段階で[環境変数](../../guides/configuration/configuration.md#environment-variables)から取得した値をメッセージ内のフィールドに動的に割り当てる機能を導入しました。この機能はルールエンジンの組み込みSQL関数[getenv](./rule-sql-builtin-functions.md#system-function)を使い、EMQXの環境変数を取得し、その値をSQL処理結果に設定します。この機能の応用例として、Kafka SinkルールアクションのKafkaトピック設定でルール出力結果のフィールドを参照し、Kafkaトピックを設定できます。以下はその例です。

::: tip 注意

ルールエンジンが他のシステム環境変数の漏洩を防ぐため、使用する環境変数名は固定プレフィックス `EMQXVAR_` を付ける必要があります。例えば、`getenv`関数で読み込む変数名が `KAFKA_TOPIC` の場合、環境変数名は `EMQXVAR_KAFKA_TOPIC` と設定してください。

:::

1. Kafkaを起動し、`testtopic-in` トピックを事前作成します。[はじめる前に](#はじめる前に)の手順を参照してください。

2. EMQXを起動し、環境変数を設定します。zipインストールの場合、起動時に直接環境変数を指定可能です。例としてKafkaトピック `testtopic-in` を環境変数 `EMQXVAR_KAFKA_TOPIC` に設定します。

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. コネクターを作成します。[Kafkaプロデューサーコネクターの作成](#create-a-kafka-producer-connector)を参照してください。

4. Kafka Sinkルールを設定し、**SQL Editor**に以下を入力します。

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

   ![kafka_dynamic_topic_sql](./assets/kafka_dynamic_topic_sql.png)

5. SQLテストを有効にし、環境変数値 `testtopic-in` が正しく取得されていることを確認します。

   ![kafka_dynamic_topic_sql_test](./assets/kafka_dynamic_topic_sql_test.png)

6. Kafka Producer Sinkにアクションを追加します。ルール右側の **Action Outputs** で **Add Action** をクリックします。

   - **Connector**：先ほど作成したコネクター `test-kafka` を選択。
   - **Kafka Topic**：SQLルール出力に基づき変数テンプレート形式 `${kafka_topic}` で設定。

   ![kafka_dynamic_topic](./assets/kafka_dynamic_topic.png)

7. [Kafka Sinkを用いたルールの作成](#create-a-rule-with-kafka-sink)を参照し追加設定を行い、最後に **Create** をクリックしてルール作成を完了します。

8. [Kafkaプロデューサールールのテスト](#test-kafka-producer-rule)の手順に従い、Kafkaにメッセージを送信します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -i pub -t t/Connection -q 1 -m 'payload string'
   ```

   メッセージはKafkaトピック `testtopic-in` で受信されるはずです。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server 127.0.0.1:9092 \
     --topic testtopic-in

   {"payload":"payload string","kafka_topic":"testtopic-in"}
   {"payload":"payload string","kafka_topic":"testtopic-in"}
   ```

#### 変数テンプレートの使用

**Kafka Topic** フィールドに静的なトピック名を設定する以外に、変数テンプレートを使って動的にトピックを生成できます。これによりメッセージ内容に基づいてKafkaトピックを構築でき、柔軟なメッセージ処理と振り分けが可能です。例えば、`device-${payload.device}` のように指定すると、特定デバイスからのメッセージをデバイスIDをサフィックスに持つトピック（例：`device-1`）に簡単に送信できます。

この例では、Kafkaに送信されるメッセージペイロードに `device` キーが含まれている必要があります。以下は例のペイロードです。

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

このキーが含まれないとトピックのレンダリングに失敗し、メッセージは復旧不能なドロップとなります。

また、Kafkaには解決されたすべてのトピック（例：`device-1`、`device-2`など）を事前作成しておく必要があります。テンプレートが存在しないKafkaトピック名に解決された場合も、メッセージは復旧不能なエラーでドロップされます。

## Kafkaプロデューサールールのテスト

Kafka Producerルールが期待通りに動作するかテストするため、[MQTTX](https://mqttx.app/en)を使ってEMQXにMQTTメッセージをパブリッシュするクライアントをシミュレートできます。

1. MQTTXでトピック `t/1` にメッセージを送信します。

```bash
mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Kafka" }'
```

2. **Actions(Sink)** ページでSink名をクリックし統計情報を確認します。Sinkの稼働状況に新規受信メッセージ1件、新規送信メッセージ1件があるはずです。

3. 以下のコマンドでメッセージがKafkaの `testtopic-in` トピックに書き込まれているか確認します。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server 127.0.0.1:9092  --topic testtopic-in
   ```

<!--TODO 5.4 refactor-->

## Kafkaコンシューマーコネクターの作成

Kafka Sourceアクションを追加する前に、EMQXとKafka間の接続を確立するためにKafkaコンシューマーコネクターを作成する必要があります。

1. EMQX Dashboardで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックします。

3. **Create Connector** ページで **Kafka Consumer** を選択し、**Next** をクリックします。

4. ソースの名前を入力します。英数字の組み合わせで、例：`my-kafka-source`。

5. ソースの接続情報を入力します。
   - **Bootstrap Hosts**：`127.0.0.1:9092`を入力します。この例ではEMQXとKafkaが同一マシン上で動作している想定です。異なるマシンの場合は実際のKafkaブローカーアドレスを入力してください。EMQX 6.0.4以降はIPv6アドレスを角括弧で指定可能です（例：`[::1]:9092`）。

   - **IP Family**：EMQX 6.0.4以降、Kafkaブローカーへの接続に使用するIPアドレスファミリーを選択できます：

     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのファミリーを使用。ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。

   - **Authentication**：Kafkaクラスターが要求する認証方式を選択します。以下の方式をサポートしています：

     - `None`：認証なし。
     - `authentication_msk_iam`：EMQXがEC2上にデプロイされている場合のAWS MSK用。
     - `Basic Auth`：**Mechanism**（`plain`、`scram_sha_256`、`scram_sha_512`）と**Username**、**Password**を指定。
     - `Kerberos`：**Kerberos Principal**と**Kerberos Keytabファイル**を指定。

     詳細は[認証方式](#authentication-method)を参照してください。

   - 暗号化接続を確立する場合は、**Enable TLS**をオンにします。TLS接続の詳細は**TLS for External Resource Access**を参照してください。

   - **Advanced Settings**（任意）：[詳細設定](#advanced-configuration)を参照してください。

6. **Create**をクリックする前に、**Test Connection**でKafkaサーバーへの接続確認が可能です。

11. **Create**をクリックします。関連するルール作成オプションが表示されます。[Kafka Consumer Sourceを用いたルールの作成](#create-a-rule-with-kafka-consumer-source)を参照してください。

## Kafka Consumer Sourceを用いたルールの作成

このセクションでは、設定済みKafka Consumerソースから転送されたメッセージをさらに処理し、MQTTトピックに再パブリッシュするルールの作成方法を説明します。

### ルールSQLの作成

1. EMQX Dashboardで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. Kafkaソース `$bridges/kafka_consumer:<sourceName>` から変換されたメッセージをEMQXに転送する場合、**SQL Editor**に以下のステートメントを入力します。

   注意：独自のSQL構文を指定する場合は、後続の再パブリッシュアクションで必要なすべてのフィールドが`SELECT`句に含まれていることを確認してください。Kafka Sourceの`SELECT`文では、`ts_type`、`topic`、`ts`、`event`、`headers`、`key`、`metadata`、`value`、`timestamp`、`offset`、`node`などのフィールドが使用可能です。

   ```sql
   SELECT
     *
   FROM
     "$bridges/kafka_consumer:<sourceName>"
   ```

   注意：初心者の方は **SQL Examples** と **Enable Test** をクリックしてSQLルールを学習・テストできます。

### Kafka Consumer Sourceをデータ入力として追加

1. ルール作成ページ右側の **Data Inputs** タブを選択し、**Add Input** をクリックします。

2. **Input Type** ドロップダウンから **Kafka Consumer** を選択します。**Source** ドロップダウンはデフォルトの `Create Source` のままにするか、既存のKafka Consumerソースを選択します。この例では新規ソースを作成しルールに追加します。

3. ソースの名前と説明を対応するテキストボックスに入力します。

4. **Connector** ドロップダウンから先ほど作成した `my-kafka-consumer` コネクターを選択します。隣のボタンをクリックするとポップアップで新規コネクターを素早く作成可能です。設定パラメータは[Kafkaコンシューマーコネクターの作成](#create-a-kafka-consumer-connector)を参照してください。

5. 以下のフィールドを設定します：

   - **Kafka Topic**：コンシューマーソースがメッセージを受信するKafkaトピックを指定します。
   - **Group ID**：このソースのコンシューマーグループIDを指定します。未指定の場合、ソース名に基づき自動生成されます。
   - **Key Encoding Mode** と **Value Encoding Mode**：Kafkaメッセージのキーおよび値のエンコードモードを選択します。

7. **Offset Reset Policy**：Kafkaコンシューマーがオフセットを持たないか無効な場合に、どの位置から読み取りを開始するかのポリシーを選択します。

   - `latest` を選択すると、コンシューマーは最新のオフセットから読み取りを開始し、開始前に生成されたメッセージはスキップします。
   - `earliest` を選択すると、コンシューマーはパーティションの先頭から読み取りを開始し、開始前に生成されたメッセージも含めてすべての履歴データを読み取ります。

8. **詳細設定**（任意）：[詳細設定](#advanced-configuration)を参照してください。

9. **Create**をクリックする前に、**Test Connectivity**でKafkaサーバーへの接続確認が可能です。

10. **Create**をクリックしてソース作成を完了します。ルール作成ページに戻ると、**Data Inputs** タブに新規ソースが表示されます。

### 再パブリッシュアクションの追加

1. **Action Outputs** タブを選択し、+ **Add Action** ボタンをクリックしてルールでトリガーされるアクションを定義します。

2. **Type of Action** ドロップダウンから **Republish** を選択します。

3. **Topic** と **Payload** フィールドに、再パブリッシュしたいメッセージのトピックとペイロードを入力します。例として、`t/1` と `${.}` を入力します。
   - **Topic** フィールドには `${}` を使って動的にMQTTトピックを指定可能です。例：`t/${key}`（注：`${}`内のパラメーターはSQLの`SELECT`文に含まれている必要があります）。

4. **Add** をクリックしてアクションをルールに追加します。

5. ルール作成ページに戻り、**Save** をクリックします。

![Kafka_consumer_rule](./assets/Kafka_consumer_rule.png)

## Kafka Sourceルールのテスト

Kafka Sourceとルールが期待通りに動作するかテストするため、[MQTTX](https://mqttx.app/)を使ってEMQXのトピックをサブスクライブするクライアントをシミュレートし、KafkaプロデューサーでKafkaトピックにデータを生成します。その後、KafkaからのデータがEMQXによってクライアントがサブスクライブするトピックに再パブリッシュされているか確認します。

1. MQTTXでトピック `t/1` をサブスクライブします。

   ```bash
   mqttx sub -t t/1 -v
   ```

2. 新しいコマンドラインウィンドウを開き、以下のコマンドでKafkaプロデューサーを起動します。

   ```bash
   bin/kafka-console-producer --bootstrap-server 127.0.0.1:9092 --topic testtopic-out
   ```

   メッセージ入力待ちになります。

3. `{"msg": "Hello EMQX"}` と入力し、`testtopic-out` トピックにメッセージを生成します。

4. MQTTXのサブスクリプションを確認します。Kafkaからの以下のメッセージがトピック `t/1` で受信されるはずです。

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

本セクションでは、データ統合のパフォーマンス最適化やシナリオに応じたカスタマイズのための詳細設定オプションを説明します。コネクター、Sink、Sourceの作成時に **Advanced Settings** を展開し、ビジネスニーズに応じて以下の設定を行えます。

| フィールド名                                  | 説明                                                         | 推奨値             |
| --------------------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation                     | （プロデューサーコネクターのみ）有効にすると、クライアントがメタデータ取得リクエストを送信した際に存在しないKafkaトピックを自動作成可能。 | `disabled`         |
| Min Metadata Refresh Interval                 | クライアントがKafkaブローカーやトピックのメタデータを更新する最小間隔。小さすぎるとKafkaサーバーの負荷が増大する可能性あり。 | `3` 秒             |
| Metadata Request Timeout                      | Kafkaからメタデータを要求する際の最大待機時間。                   | `5` 秒             |
| Connect Timeout                               | TCP接続確立の最大待機時間。認証時間も含む。                      | `5` 秒             |
| Max Wait Time (Source)                        | Kafkaブローカーからのフェッチ応答を待つ最大時間。                 | `1` 秒             |
| Fetch Bytes (Source)                          | Kafkaから1回のフェッチで取得するバイト数。設定値がメッセージサイズ未満の場合、フェッチ性能に悪影響。 | `896` KB           |
| Max Batch Bytes (Sink)                        | Kafkaバッチ内で収集するメッセージの最大バイト数。Kafkaブローカーのデフォルトは1MBだが、EMQXはオーバーヘッドを考慮しやや小さめに設定。単一メッセージが上限超過の場合は別バッチで送信。 | `896` KB           |
| Offset Commit Interval (Source)               | コンシューマーグループごとにオフセットコミット要求を送る間隔。     | `5` 秒             |
| Required Acks (Sink)                          | Kafkaパーティションリーダーがフォロワーから待つアックの種類：<br />`all_isr`：全てのインシンクレプリカからのアックを要求。<br />`leader_only`：リーダーのみからアックを要求。<br />`none`：Kafkaからのアック不要。 | `all_isr`          |
| Partition Count Refresh Interval (Source)     | Kafkaプロデューサーがパーティション数増加を検知する間隔。増加検知後、指定の`partition_strategy`に基づき新パーティションをメッセージ送信に利用。 | `60` 秒            |
| Max Inflight (Sink)                           | Kafkaプロデューサーがアックを受信する前に送信可能なバッチ最大数。値が大きいほどスループット向上。ただし1超過時はメッセージ順序乱れのリスクあり。未アックメッセージ数を制御し負荷バランスを取る。 | `10`               |
| Query Mode (Source)                           | 非同期または同期クエリモードを選択可能。非同期モードではKafka書き込みがMQTTパブリッシュをブロックしないが、クライアントがKafka到着前にメッセージを受信する可能性あり。 | `Async`            |
| Synchronous Query Timeout (Sink)              | 同期クエリモード時の最大待機時間。メッセージ送信完了をタイムリーに保証し、長時間待機を防止。`Sync`モード時のみ適用。 | `5` 秒             |
| Buffer Mode (Sink)                            | メッセージ送信前にバッファリングする方法。メモリバッファは送信速度向上。<br />`memory`：メモリにバッファ。EMQXノード再起動でメッセージ消失。<br />`disk`：ディスクにバッファ。再起動後もメッセージ保持。<br />`hybrid`：初期はメモリバッファで、一定量超過時にディスクへオフロード。メモリモード同様、再起動で消失。 | `memory`           |
| Per-partition Buffer Limit (Sink)             | Kafkaパーティションごとの最大バッファサイズ（バイト）。上限到達時は古いメッセージを破棄し新規メッセージ用にバッファ空間を確保。メモリ使用量と性能のバランス調整に有効。 | `2` GB             |
| Segment File Bytes (Sink)                     | バッファモードが`disk`または`hybrid`の場合に適用。メッセージ保存用の分割ファイルサイズを制御し、ディスクストレージの最適化に影響。 | `100` MB           |
| Memory Overload Protection (Sink)             | バッファモードが`memory`の場合に適用。メモリ使用率が高い際に古いバッファメッセージを自動破棄し、システムの安定性を維持。Linux環境でのみ有効。 | `Enabled`          |
| Socket Send / Receive Buffer Size             | ソケットバッファサイズを管理し、ネットワーク送信性能を最適化。     | `1024` KB          |
| TCP Keepalive                                 | Kafkaブリッジ接続でTCPキープアライブを有効化し、長時間のアイドルによる接続切断を防止。値はカンマ区切りの3つの数値（Idle, Interval, Probes）で指定：<br />Idle：アイドル状態が続く秒数（Linuxデフォルト7200秒）<br />Interval：キープアライブプローブ間隔（Linuxデフォルト75秒）<br />Probes：応答なしで接続切断と判定するプローブ回数（Linuxデフォルト9回）<br />例：`240,30,5`は240秒アイドル後にプローブ開始、30秒間隔で最大5回送信し応答なしなら切断。 | `none`             |
| Max Batch Age (Sink)                          | プロデューサーバッファ内のメッセージが送信されずに保持可能な最大時間。バッチ内のすべてのメッセージがこの時間を超えるとバッチは破棄される。切断時のバッファメッセージやアック待ちメッセージも含む。破棄されたメッセージは`dropped.expired`メトリクスにカウント。デフォルトは`infinity`でメッセージの期限切れを防止。バッファオーバーフロー時は別途メッセージ破棄あり。 | `infinity`         |
| Max Retries (Sink)                            | Kafkaがリトライ可能エラー（例：パーティションリーダー変更）を返した場合の最大リトライ回数。初回試行と全リトライ失敗時はバッチ破棄し、各メッセージは`failed`メトリクスにカウント。接続喪失による再送はリトライ回数に含まれず、`max_batch_age`で制限。デフォルトは無制限（`infinity`）。 | `infinity`         |
| Reconnect Delay (Sink)                        | 接続喪失後、プロデューサーがKafkaに再接続を試みるまでの遅延時間。切断中もバッファにメッセージは蓄積され、バッファ制限と`max_batch_age`の制約を受ける。デフォルトは2秒。 | `2` 秒             |
| Max Linger Time                               | パーティションごとのプロデューサーがバッチを大きくするために待機可能な最大時間。すべてのバッファモードに適用。デフォルト0は待機なしでレイテンシ最適化。小さな遅延を許容する場合は設定するとKafkaへのリクエスト数削減可能。ディスクバッファの場合はバッファ書き込み前の待機時間で、5ms以上推奨。 | `0` ミリ秒         |
| Max Linger Bytes                              | パーティションごとのプロデューサーがバッチ送信前に蓄積する最大バイト数。 | `10` MB            |
| Health Check Interval                         | コネクターの稼働状況をチェックする間隔。                         | `15` 秒            |

## さらに詳しく

EMQXはApache Kafkaとのデータ統合に関する豊富な学習リソースを提供しています。以下のリンクから詳細を学べます。

**ブログ:**

- [MQTTとKafkaでつくるコネクテッドビークルのストリーミングデータパイプライン：3分ガイド](https://www.emqx.com/en/blog/building-connected-vehicle-streaming-data-pipelines-with-mqtt-and-kafka)
- [MQTTとKafka：IoTデータ統合のパワーアップ](https://www.emqx.com/en/blog/mqtt-and-kafka)
- [MQTTパフォーマンスベンチマークテスト：EMQX-Kafka統合](https://www.emqx.com/en/blog/mqtt-performance-benchmark-testing-emqx-kafka-integration)

**ベンチマークレポート:**

- [EMQX Enterpriseパフォーマンスベンチマークテスト：Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**動画:**

- [EMQX Cloudルールエンジンを使ったデバイスデータのKafkaブリッジ](https://www.emqx.com/en/resources/bridge-device-data-to-kafka-using-the-emqx-cloud-rule-engine)（Cloudルールエンジンに関する動画で、将来的により適切な動画に差し替え予定）
