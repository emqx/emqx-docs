# ConfluentへのMQTTデータストリーミング

[Confluent Cloud](https://www.confluent.io/)はApache Kafkaをベースにした、レジリエントでスケーラブル、かつフルマネージドのストリーミングデータサービスです。EMQXはルールエンジンとSinkを通じてConfluentとのデータ統合をサポートし、MQTTデータをConfluentに簡単にストリーミングしてリアルタイム処理、保存、分析を可能にします。

![EMQX Confluent Integration](./assets/confluent-integration.png)

本ページでは主にConfluent統合の機能と利点を紹介し、Confluent Cloudの設定方法およびEMQXでのConfluent Producer Sinkの作成手順を案内します。

## 動作概要

Confluentデータ統合はEMQXのすぐに使える機能であり、MQTTベースのIoTデータとConfluentの強力なデータ処理機能を橋渡しします。組み込みの[ルールエンジン](./rules.md)コンポーネントを利用することで、両プラットフォーム間のデータフローと処理を簡素化し、複雑なコーディングを不要にします。

以下の図は自動車IoTにおけるEMQXとConfluentデータ統合の典型的なアーキテクチャを示しています。

![Confluent Architecture](./assets/confluent-architecture.png)

Confluentへのデータの入出力は、Confluent Sink（Confluentへのメッセージ送信）とConfluent Source（Confluentからのメッセージ受信）を介して行われます。Confluent Sinkを作成した場合、そのワークフローは以下の通りです。

1. **メッセージのパブリッシュと受信**：車両に接続されたIoTデバイスはMQTTプロトコルを通じてEMQXに正常に接続し、定期的に状態データを含むメッセージをパブリッシュします。EMQXがこれらのメッセージを受信すると、ルールエンジン内でマッチング処理を開始します。
2. **メッセージデータの処理**：これらのMQTTメッセージは、組み込みのルールエンジンとメッセージサーバーの協調動作により、トピックマッチングルールに従って処理されます。メッセージが到着しルールエンジンを通過すると、事前定義された処理ルールが評価されます。ペイロード変換を指定するルールがあれば、データフォーマット変換、特定情報のフィルタリング、追加コンテキストによるペイロードの強化などが適用されます。
3. **Confluentへのブリッジ**：ルールエンジンで定義されたルールは、メッセージをConfluentに転送するアクションをトリガーします。Confluent Sink機能を使い、MQTTトピックはConfluentの事前定義されたKafkaトピックにマッピングされ、処理済みのメッセージとデータはこれらのトピックに書き込まれます。

車両データがConfluentに入力された後は、以下のように柔軟にデータにアクセスし活用できます。

- サービスが直接Confluentと連携し、特定トピックのリアルタイムデータストリームを消費してカスタマイズされたビジネス処理を行う。
- Kafka Streamsを利用してストリーム処理を実施し、車両状態をメモリ上で集約・相関させてリアルタイム監視を行う。
- Confluent Stream Designerコンポーネントを使い、MySQLやElasticSearchなど外部システムへの出力用コネクターを選択してデータを保存する。

## 機能と利点

Confluentとのデータ統合は、以下の機能と利点をビジネスにもたらします。

- **大規模メッセージ伝送の信頼性**：EMQXとConfluent Cloudは共に高信頼のクラスター機構を用い、安定かつ信頼性の高いメッセージ伝送チャネルを構築し、大規模IoTデバイスからのメッセージのロスゼロを保証します。両者ともノード追加による水平スケールが可能で、リソースを動的に調整して突発的な大規模メッセージにも対応し、メッセージ伝送の可用性を確保します。
- **強力なデータ処理能力**：EMQXのローカルルールエンジンとConfluent Cloudは、デバイスからアプリケーションまでの異なる段階で信頼性の高いストリーミングデータ処理機能を提供します。リアルタイムのデータフィルタリング、フォーマット変換、集計分析などシナリオに応じた処理が可能で、より複雑なIoTメッセージ処理ワークフローを実現し、データ分析アプリケーションのニーズに応えます。
- **強力な統合機能**：Confluent Cloudが提供する多様なコネクターを通じて、EMQXは他のデータベース、データウェアハウス、データストリーム処理システムなどと容易に統合でき、迅速なデータ分析アプリケーションのための完全なIoTデータワークフローを構築します。
- **高スループット処理能力**：同期・非同期の両書き込みモードをサポートし、リアルタイム優先とパフォーマンス優先のデータ書き込み戦略を区別可能で、シナリオに応じてレイテンシとスループットのバランスを柔軟に調整できます。
- **効果的なトピックマッピング**：ブリッジ設定を通じて多数のIoTビジネストピックをKafkaトピックにマッピング可能です。EMQXはMQTTユーザープロパティをKafkaヘッダーにマッピングでき、1対1、1対多、多対多の柔軟なトピックマッピング方法を採用し、MQTTトピックフィルター（ワイルドカード）もサポートします。

これらの機能は統合能力と柔軟性を高め、効果的かつ堅牢なIoTプラットフォームアーキテクチャの構築を支援します。増大するIoTデータは安定したネットワーク接続を介して伝送され、さらに効果的に保存・管理されます。

## はじめる前に

このセクションでは、EMQXダッシュボードでConfluentデータ統合を設定するための準備作業について説明します。

### 前提条件

- [ルールエンジン](./rules.md)の理解
- [Sink](./data-bridges.md)の理解

### Confluent Cloudの設定

Confluentデータ統合を作成する前に、Confluent CloudコンソールでConfluentクラスターを作成し、Confluent Cloud CLIを使ってトピックとAPIキーを作成する必要があります。

#### クラスターの作成

1. Confluent Cloudコンソールにログインし、クラスターを作成します。例としてStandardクラスターを選択し、**Begin configuration**をクリックします。

![EMQX Confluent Create Cluster](./assets/confluent_create_cluster_1.2d537cc0.png)

2. リージョン/ゾーンを選択します。デプロイメントリージョンがConfluent Cloudのリージョンと一致していることを確認し、**Continue**をクリックします。

![EMQX Confluent Select Cluster Region](./assets/confluent_create_cluster_2.a8f517c4.png)

3. クラスター名を入力し、**Launch cluster**をクリックします。

![image-20231013105736218](./assets/confluent_create_cluster_3.d38c10a0.png)

#### Confluent Cloud CLIを使ったトピックとAPIキーの作成

現在、Confluent Cloudでクラスターが稼働中であれば、**Cluster Overview** -> **Cluster Settings**ページから**Bootstrap server**のURLを取得できます。

![image-20231013111959327](./assets/confluent_cluster_info.773da650.png)

Confluent Cloud CLIを使ってクラスターを管理できます。以下は基本的なCLIコマンドです。

##### Confluent Cloud CLIのインストール

```bash
curl -sL --http1.1 https://cnfl.io/cli | sh -s -- -b /usr/local/bin
```

すでにインストール済みの場合は、以下のコマンドでアップデート可能です。

```bash
confluent update
```

##### アカウントにログイン

```bash
confluent login --save
```

##### 環境を選択

```bash
# 環境一覧表示
confluent environment list
# 環境選択
confluent environment use <environment_id>
```

##### クラスターを選択

```bash
# Kafkaクラスター一覧表示
confluent kafka cluster list
# Kafkaクラスター選択
confluent kafka cluster use <kafka_cluster_id>
```

##### APIキーとシークレットの使用

既存のAPIキーを使う場合は、以下のコマンドでCLIに登録します。

```bash
confluent api-key store --resource <kafka_cluster_id>
Key: <API_KEY>
Secret: <API_SECRET>
```

APIキーとシークレットを持っていない場合は、以下のコマンドで作成できます。

```bash
$ confluent api-key create --resource <kafka_cluster_id>

It may take a couple of minutes for the API key to be ready.
Save the API key and secret. The secret is not retrievable later.
+------------+------------------------------------------------------------------+
| API Key    | YZ6R7YO6Q2WK35X7                                                 |
| API Secret | ****************************************                         |
+------------+------------------------------------------------------------------+
```

CLIに登録後、以下のコマンドでAPIキーとシークレットを使用できます。

```bash
confluent api-key use <API_Key> --resource <kafka_cluster_id>
```

##### トピックの作成

`testtopic-in`という名前のトピックを以下のコマンドで作成できます。

```bash
confluent kafka topic create testtopic-in
```

トピック一覧は以下のコマンドで確認できます。

```bash
confluent kafka topic list
```

##### トピックへのメッセージパブリッシュ

以下のコマンドでプロデューサーを作成できます。起動後、メッセージを入力してEnterを押すと、そのメッセージが該当トピックにパブリッシュされます。

```bash
confluent kafka topic produce testtopic-in
```

##### トピックからのメッセージコンシューム

以下のコマンドでコンシューマーを作成できます。該当トピック内のすべてのメッセージが出力されます。

```bash
confluent kafka topic consume -b testtopic-in
```

## コネクターの作成

Confluent Sinkアクションを追加する前に、EMQXとConfluent Cloud間の接続を確立するためにConfluent Producerコネクターを作成する必要があります。

1. EMQXダッシュボードで**Integration** -> **Connectors**をクリックします。

2. ページ右上の**Create**をクリックし、コネクター選択画面で**Confluent Producer**を選択して**Next**をクリックします。

3. 名前と説明を入力します。例として`my-confluent`とします。名前はConfluent Sinkとコネクターを関連付けるために使用され、クラスター内で一意である必要があります。

4. Confluent Cloudへの接続に必要なパラメータを設定します。
   - **Bootstrap Hosts**：Confluent Cloudクラスター設定ページの**Endpoints**セクションからエンドポイント情報を入力します。EMQX 6.1.5以降は、IPv6アドレスを角括弧で囲んで指定可能です（例：`[::1]:9092`）。
   - **IP Family**：EMQX 6.1.5以降、EMQXがConfluentブローカーに接続する際のIPアドレスファミリーを選択します。
     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのアドレスファミリーを使用。ホスト名の場合はIPv4を優先し、失敗した場合にIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。
   
   - **Authentication**：Confluent Cloudクラスターで必要な認証方法を選択します。
     - **Basic auth**：Confluent Cloudで作成したAPI KeyとAPI Secretに対応する**Username**と**Password**を入力します。
     - **OAuth**：Confluent CloudのOAuth/OIDC設定に従い、トークンエンドポイント、クライアントID、クライアントシークレットなどのOAuthパラメータを設定します。Kafkaコネクターの認証方法と同様です。詳細は[Authentication Method](./data-bridge-kafka.md#authentication-method)を参照してください。

   - **Request Timeout**：EMQXがConfluentからの応答を待つ最大時間（秒）を指定します。デフォルトは`30`秒です。タイムアウトを超えると接続が古くなったとみなし再接続します。値が小さすぎると、Confluentがリクエストを受け入れても応答を遅延させることがあり、EMQXが再接続後にバッチを再送して重複メッセージや下流の過剰データを引き起こす可能性があります。
   - その他のオプションはデフォルトのままか、ビジネス要件に応じて設定してください。
   
5. **Create**ボタンをクリックしてコネクターの作成を完了します。

作成後、コネクターは自動的にConfluent Cloudに接続します。次に、このコネクターを基にルールを作成し、コネクターで設定したConfluentクラスターにデータを転送します。

## Confluent Sink付きルールの作成

このセクションでは、MQTTトピック`t/#`からのメッセージを処理し、処理結果をConfluentの`testtopic-in`トピックに送信するルールをEMQXで作成する方法を示します。

1. EMQXダッシュボードに入り、**Integration** -> **Rules**をクリックします。

2. 右上の**Create**をクリックします。

3. ルールIDを入力します。例として`my_rule`とします。

4. MQTTメッセージをトピック`t/#`からConfluentに転送したい場合、**SQL Editor**に以下のステートメントを入力します。

   注意：独自のSQL構文を指定する場合、`SELECT`部分にSinkが必要とするすべてのフィールドを含める必要があります。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   注意：初心者の方は**SQL Example**と**Enable Test**をクリックしてSQLルールを学習・テストできます。

5. + **Add Action**ボタンをクリックし、ルールでトリガーされるアクションを定義します。**Type of Action**のドロップダウンリストから`Confluent Producer`を選択し、**Action**ドロップダウンはデフォルトの`Create Action`のままか、既存のConfluent Producerアクションを選択します。この例では新規ルールを作成しアクションを追加します。

6. Sinkの名前と説明を対応するテキストボックスに入力します。

7. **Connector**ドロップダウンから先ほど作成した`my-confluent`コネクターを選択します。ドロップダウン横のボタンをクリックするとポップアップで新規コネクターを素早く作成可能です。必要な設定パラメータは[コネクターの作成](#コネクターの作成)を参照してください。

8. Sinkのデータ送信方法を設定します。

   - **Kafka Topic**：`testtopic-in`を入力します。EMQX v5.7.2以降、このフィールドは動的トピック設定もサポートします。詳細は[Configure Kafka Dynamic Topics](./data-bridge-kafka.md#configure-kafka-dynamic-topics)を参照してください。
   - **Kafka Headers**：Kafkaメッセージに関連するメタデータやコンテキスト情報を入力します（任意）。プレースホルダーの値はオブジェクトである必要があります。ヘッダー値のエンコードタイプは**Kafka Header Value Encod Type**ドロップダウンから選択可能です。**Add**をクリックして複数のキー・バリューを追加できます。
   - **Message Key**：Kafkaメッセージのキーを入力します。純粋な文字列か、プレースホルダー（`${var}`）を含む文字列が指定可能です。
   - **Message Value**：Kafkaメッセージの値を入力します。純粋な文字列か、プレースホルダー（`${var}`）を含む文字列が指定可能です。
   - **Partition Strategy**：プロデューサーがKafkaのパーティションにメッセージを分配する方法を選択します。
   - **Compression**：Kafkaメッセージのレコードを圧縮／解凍するための圧縮アルゴリズムを指定します。

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。これらはプライマリSinkがメッセージ処理に失敗した場合にトリガーされます。詳細は[Fallback Actions](./data-bridges.md#fallback-actions)を参照してください。

10. **詳細設定（任意）**：[Advanced Configuration](#advanced-configuration)を参照してください。

11. **Create**ボタンをクリックしてSinkの作成を完了します。作成後、ページは**Create Rule**に戻り、新しいSinkがルールアクションに追加されます。

12. **Create**ボタンをクリックしてルール全体の作成を完了します。

これでルールが正常に作成され、**Integration** -> **Rules**ページで新規ルールが確認でき、**Actions(Sink)**タブで新規Confluent Producer Sinkも確認できます。

また、**Integration** -> **Flow Designer**をクリックするとトポロジーを表示できます。トポロジーを通じて、トピック`t/#`のメッセージがルール`my_rule`で解析されConfluentに送信・保存されている様子を直感的に確認できます。

## Confluent Producerルールのテスト

Confluent Producerルールが期待通り動作するかテストするため、[MQTTX](https://mqttx.app/en)を使ってクライアントがEMQXにMQTTメッセージをパブリッシュする動作をシミュレートできます。

1. MQTTXを使い、トピック`t/1`にメッセージを送信します。

   ```bash
   mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Confluent" }'
   ```

2. **Actions(Sink)**ページでSink名をクリックし統計情報を表示します。Sinkの稼働状況を確認し、新規受信メッセージ数と送信メッセージ数がそれぞれ1件増えていることを確認します。

3. 以下のConfluentコマンドでメッセージが`testtopic-in`トピックに書き込まれているか確認します。

   ```bash
   confluent kafka topic consume -b testtopic-in
   ```

## 詳細設定

このセクションでは、コネクターやSink/Sourceのパフォーマンスを最適化し、特定シナリオに応じたカスタマイズ操作を可能にする高度な設定オプションについて説明します。対応するオブジェクト作成時に**Advanced Settings**を展開し、ビジネス要件に応じて以下の設定を行えます。

### コネクター設定

| フィールド                         | 説明                                                         | 推奨値             |
| --------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation         | （Producerのみ）有効にすると、クライアントがメタデータ取得リクエストを送信した際にKafkaトピックが存在しなければ自動作成を許可します。 | `Disabled`         |
| Connect Timeout                   | TCP接続確立の最大待機時間（秒）。認証が有効な場合は認証時間も含みます。 | `5` 秒             |
| Start Timeout                     | 自動起動したリソースが正常状態になるまで待つ最大時間（秒）。Sinkが接続先リソース（例：Confluentクラスター）の準備完了を検証してから処理を開始するための設定です。 | `5` 秒             |
| Health Check Interval             | コネクターの稼働状態をチェックする間隔（秒）。               | `15` 秒            |
| Min Metadata Refresh Interval     | Kafkaブローカーやトピックのメタデータを更新する際の最小待機時間（秒）。小さすぎるとKafkaサーバーへの負荷が増大します。 | `3` 秒             |
| Metadata Request Timeout          | Kafkaからメタデータを要求する際の最大待機時間（秒）。          | `5` 秒             |
| Socket Send / Receive Buffer Size | ネットワーク伝送性能を最適化するためのソケットバッファサイズ。 | `1` MB             |
| No Delay                          | TCPソケットを即時送信するか遅延送信するかを指定。トグルをオンにすると即時送信されます。オフの場合、送信内容が少ないと40ミリ秒程度の遅延が発生します。 | `Enabled`          |
| TCP Keepalive                     | Kafkaブリッジ接続のTCPキープアライブ機能を有効化し、長時間のアイドルによる接続切断を防止します。値は`Idle, Interval, Probes`の3つの数値のカンマ区切りで指定します。<br />Idle：接続がアイドル状態でキープアライブプローブ送信までの秒数。Linuxのデフォルトは7200秒。<br />Interval：プローブ間隔の秒数。Linuxのデフォルトは75秒。<br />Probes：応答なしで接続切断とみなすプローブ最大回数。Linuxのデフォルトは9回。<br />例：`240,30,5`は240秒アイドル後にプローブ開始、30秒間隔で最大5回送信し応答なければ切断。 | `none`             |

### Confluent Producer Sink設定

| フィールド                         | 説明                                                         | 推奨値             |
| --------------------------------- | ------------------------------------------------------------ | ------------------ |
| Health Check Interval            | Sinkの稼働状態をチェックする間隔（秒）。                      | `15` 秒            |
| Max Batch Bytes                  | Kafkaバッチ内で収集するメッセージの最大サイズ（バイト）。Kafkaブローカーのデフォルトは1MBですが、EMQXはKafkaメッセージのエンコードオーバーヘッドを考慮し、特に小さいメッセージが多い場合に備えて1MBより少し小さく設定しています。単一メッセージがこのサイズを超える場合は別バッチで送信されます。 | `896` KB           |
| Required Acks                    | Kafkaパーティションリーダーがフォロワーから待つ必要のあるアックの種類：<br />`all_isr`：全てのインシンクレプリカからのアックを要求。<br />`leader_only`：リーダーからのみアックを要求。<br />`none`：Kafkaからのアック不要。 | `all_isr`          |
| Partition Count Refresh Interval | Kafkaプロデューサーがパーティション数の増加を検知する間隔（秒）。増加を検知すると、EMQXは`partition_strategy`に基づき新パーティションにメッセージを送信します。 | `60` 秒            |
| Max Inflight                     | Kafkaプロデューサーがアックを受け取る前に送信可能なバッチの最大数（パーティション毎）。値が大きいほどスループットは向上しますが、1より大きい場合はメッセージの順序が入れ替わるリスクがあります。未アックメッセージ数を制御し、システム負荷を調整します。 | `10` 秒            |
| Query Mode (Producer)            | 非同期または同期のクエリモードを選択し、メッセージ送信を最適化します。非同期モードではKafka書き込みがMQTTメッセージパブリッシュをブロックしませんが、クライアントがKafka到着前にメッセージを受け取る可能性があります。 | `Async`            |
| Synchronous Query Timeout        | 同期クエリモード時の最大待機時間（秒）。メッセージ送信完了を待つ時間の上限です。`Sync`モード時のみ適用されます。 | `5` 秒             |
| Buffer Mode                      | メッセージを送信前にバッファに保存するかどうかを定義します。メモリバッファリングは送信速度を向上させます。<br />`memory`：メモリにバッファ。EMQXノード再起動時にメッセージは失われます。<br />`disk`：ディスクにバッファ。ノード再起動後もメッセージは保持されます。<br />`hybrid`：最初はメモリにバッファし、一定サイズ（`segment_bytes`設定参照）に達すると徐々にディスクにオフロードします。メモリモード同様、ノード再起動時にメッセージは失われます。 | `memory`           |
| Per-partition Buffer Limit       | Kafkaパーティション毎の最大バッファサイズ（バイト）。上限に達すると古いメッセージを破棄してバッファスペースを確保します。メモリ使用量とパフォーマンスのバランス調整に役立ちます。 | `2` GB             |
| Segment File Bytes               | バッファモードが`disk`または`hybrid`の場合に適用される設定で、メッセージ保存用のセグメントファイルサイズを制御し、ディスクストレージの最適化に影響します。 | `100` MB           |
| Memory Overload Protection       | バッファモードが`memory`の場合に適用される設定で、高メモリ圧迫時に古いバッファメッセージを自動破棄します。過剰なメモリ使用によるシステム不安定化を防ぎ、信頼性を確保します。<br />**注意**：Linuxシステムのみ有効です。 | Disabled           |
| Max Batch Age                    | プロデューサーバッファ内でメッセージが送信されずに保持できる最大期間。期限切れのバッチは破棄され、破棄されたメッセージは`dropped.expired`メトリクスにカウントされます。デフォルトの`infinity`はメッセージの期限切れを防ぎますが、バッファオーバーフロー時は破棄される場合があります。 | `infinity`         |
| Max Retries                      | Confluentからリトライ可能なエラー（例：パーティションリーダー変更）応答を受けた際の最大再試行回数。初回試行と全リトライが失敗するとバッチは破棄され、メッセージは`failed`メトリクスにカウントされます。明示的なエラー応答のみリトライ回数にカウントされ、接続喪失による再送はカウントされません。デフォルトの`infinity`は無制限リトライを許可します。 | `infinity`         |
| Reconnect Delay                  | 接続喪失後にプロデューサーがConfluentに再接続を試みるまでの遅延時間（秒）。切断中もメッセージはバッファに蓄積されますが、バッファ制限と`max_batch_age`の影響を受けます。デフォルトは`2`秒です。 | `2` 秒             |
| Max Linger Time                  | パーティション毎のプロデューサーがより大きなバッチを作るためにメッセージ蓄積を待つ最大時間。すべてのバッファモードに適用されます。デフォルトの`0`は待機なしでレイテンシを最適化します。少しの遅延を許容するとリクエスト数を減らせます。ディスクバッファ時はバッチ書き込み前の待機時間で、IOPS削減のため最低`5ms`の設定推奨です。 | `0` ミリ秒        |
| Max Linger Bytes                 | パーティション毎のプロデューサーが待機を終了しバッチを送信するために蓄積する最大バイト数。 | `10` MB            |

### <!-- Confluent Consumer Source Configuration -->

## 追加情報

EMQXはConfluent/Kafkaとのデータ統合に関する豊富な学習リソースを提供しています。以下のリンクもご参照ください。

**ブログ：**

- [MQTTとKafkaを用いたコネクテッドビークルのストリーミングデータパイプライン構築](https://www.emqx.com/en/blog/building-connected-vehicle-streaming-data-pipelines-with-mqtt-and-kafka)
- [MQTTとKafka｜IoTメッセージングとストリームデータ統合の実践](https://www.emqx.com/en/blog/mqtt-and-kafka)
- [MQTTパフォーマンスベンチマークテスト：EMQX-Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**ベンチマークレポート：**

- [EMQX Enterpriseパフォーマンスベンチマークテスト：Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)
