# ConfluentへのMQTTデータストリーミング

[Confluent Cloud](https://www.confluent.io/)は、Apache Kafkaをベースにしたレジリエントでスケーラブル、かつフルマネージドのストリーミングデータサービスです。EMQXはルールエンジンとSinkを通じてConfluentとのデータ統合をサポートしており、MQTTデータをConfluentに簡単にストリーミングしてリアルタイム処理、保存、分析を可能にします。

![EMQX Confluent Integration](./assets/confluent-integration.png)

本ページでは主にConfluent統合の機能と利点を紹介し、Confluent Cloudの設定およびEMQXでのConfluent Producer Sinkの作成方法を案内します。

## 動作の仕組み

Confluentデータ統合はEMQXのすぐに使える機能であり、MQTTベースのIoTデータとConfluentの強力なデータ処理機能を橋渡しします。組み込みの[ルールエンジン](./rules.md)コンポーネントを利用することで、両プラットフォーム間のデータフローと処理を簡素化し、複雑なコーディングを不要にします。

以下の図は、自動車IoTにおけるEMQXとConfluentのデータ統合の典型的なアーキテクチャを示しています。

![Confluent Architecture](./assets/confluent-architecture.png)

Confluentへのデータの入出力は、Confluent Sink（Confluentへのメッセージ送信）とConfluent Source（Confluentからのメッセージ受信）を介して行われます。Confluent Sinkを作成した場合、そのワークフローは以下の通りです。

1. **メッセージのパブリッシュと受信**：車両に接続されたIoTデバイスはMQTTプロトコルを介してEMQXに正常に接続し、定期的に状態データを含むメッセージをパブリッシュします。EMQXがこれらのメッセージを受信すると、ルールエンジン内でマッチング処理を開始します。
2. **メッセージデータの処理**：これらのMQTTメッセージは、組み込みのルールエンジンとメッセージサーバーの協調動作により、トピックマッチングルールに従って処理されます。メッセージが到着してルールエンジンを通過すると、事前に定義された処理ルールが評価されます。ペイロード変換を指定するルールがあれば、データフォーマット変換、特定情報のフィルタリング、追加コンテキストによるペイロードの拡充などの変換が適用されます。
3. **Confluentへの橋渡し**：ルールエンジンで定義されたルールがトリガーとなり、メッセージをConfluentに転送するアクションが実行されます。Confluent Sink機能を使い、MQTTトピックはConfluentの事前定義されたKafkaトピックにマッピングされ、すべての処理済みメッセージとデータがこれらのトピックに書き込まれます。

車両データがConfluentに入力されると、以下のように柔軟にアクセス・活用できます。

- サービスはConfluentと直接連携し、特定トピックのリアルタイムデータストリームを消費してカスタマイズされたビジネス処理を行えます。
- Kafka Streamsを利用してストリーム処理を行い、車両状態をメモリ内で集約・相関付けてリアルタイム監視が可能です。
- ConfluentのStream Designerコンポーネントを使い、MySQLやElasticSearchなど外部システムへのデータ出力用コネクターを選択して保存できます。

## 機能と利点

Confluentとのデータ統合は、以下の機能と利点をビジネスにもたらします。

- **大規模メッセージ伝送の信頼性**：EMQXとConfluent Cloudはどちらも高信頼なクラスター機構を用い、安定かつ信頼性の高いメッセージ伝送チャネルを構築し、大規模IoTデバイスからのメッセージのロスゼロを保証します。どちらもノード追加による水平スケールが可能で、突発的な大規模メッセージにも動的にリソースを調整し、メッセージ伝送の可用性を確保します。
- **強力なデータ処理能力**：EMQXのローカルルールエンジンとConfluent Cloudは、IoTデバイスからアプリケーションまでの異なる段階で信頼性の高いストリーミングデータ処理を提供します。リアルタイムのデータフィルタリング、フォーマット変換、集約分析などシナリオに応じた処理が可能で、より複雑なIoTメッセージ処理ワークフローを実現し、データ分析アプリケーションのニーズに応えます。
- **強力な統合機能**：Confluent Cloudが提供する多様なコネクターを通じて、EMQXは他のデータベース、データウェアハウス、データストリーム処理システムなどと簡単に統合でき、アジャイルなデータ分析アプリケーションのための完全なIoTデータワークフローを構築します。
- **高スループット処理能力**：同期・非同期の両書き込みモードをサポートし、リアルタイム優先とパフォーマンス優先のデータ書き込み戦略を使い分け、シナリオに応じてレイテンシとスループットのバランスを柔軟に調整可能です。
- **効果的なトピックマッピング**：ブリッジ設定を通じて多数のIoTビジネストピックをKafkaトピックにマッピングできます。EMQXはMQTTユーザープロパティをKafkaヘッダーにマッピング可能で、1対1、1対多、多対多など多様なトピックマッピング方式を採用し、MQTTトピックフィルター（ワイルドカード）もサポートします。

これらの機能は統合能力と柔軟性を高め、効果的かつ堅牢なIoTプラットフォームアーキテクチャの構築を支援します。増大するIoTデータは安定したネットワーク接続で伝送され、さらに効果的に保存・管理されます。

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

2. リージョン/ゾーンを選択します。デプロイリージョンがConfluent Cloudのリージョンと一致していることを確認し、**Continue**をクリックします。

![EMQX Confluent Select Cluster Region](./assets/confluent_create_cluster_2.a8f517c4.png)

3. クラスター名を入力し、**Launch cluster**をクリックします。

![image-20231013105736218](./assets/confluent_create_cluster_3.d38c10a0.png)

#### Confluent Cloud CLIを使ったトピックとAPIキーの作成

クラスターがConfluent Cloudで稼働したら、**Cluster Overview** -> **Cluster Settings**ページから**Bootstrap server**のURLを取得できます。

![image-20231013111959327](./assets/confluent_cluster_info.773da650.png)

Confluent Cloud CLIを使ってクラスターを管理できます。以下は基本的なCLIコマンドです。

##### Confluent Cloud CLIのインストール

```bash
curl -sL --http1.1 https://cnfl.io/cli | sh -s -- -b /usr/local/bin
```

すでにインストール済みの場合は、以下のコマンドで更新できます。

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

既存のAPIキーを使用する場合は、以下のコマンドでCLIに追加します。

```bash
confluent api-key store --resource <kafka_cluster_id>
Key: <API_KEY>
Secret: <API_SECRET>
```

APIキーとシークレットがない場合は、以下のコマンドで作成できます。

```bash
$ confluent api-key create --resource <kafka_cluster_id>

APIキーの準備に数分かかる場合があります。
APIキーとシークレットは保存してください。シークレットは後で取得できません。
+------------+------------------------------------------------------------------+
| API Key    | YZ6R7YO6Q2WK35X7                                                 |
| API Secret | ****************************************                         |
+------------+------------------------------------------------------------------+
```

追加後、以下のコマンドでAPIキーとシークレットを使用します。

```bash
confluent api-key use <API_Key> --resource <kafka_cluster_id>
```

##### トピックの作成

`testtopic-in`という名前のトピックを作成するには、以下のコマンドを実行します。

```bash
confluent kafka topic create testtopic-in
```

トピック一覧は以下のコマンドで確認できます。

```bash
confluent kafka topic list
```

##### トピックへのメッセージ送信（プロデュース）

以下のコマンドでプロデューサーを起動できます。起動後、メッセージを入力してEnterを押すと、該当トピックにメッセージが送信されます。

```bash
confluent kafka topic produce testtopic-in
```

##### トピックからのメッセージ受信（コンシューム）

以下のコマンドでコンシューマーを起動できます。該当トピックのすべてのメッセージが出力されます。

```bash
confluent kafka topic consume -b testtopic-in
```

## コネクターの作成

Confluent Sinkアクションを追加する前に、EMQXとConfluent Cloud間の接続を確立するためにConfluentプロデューサーコネクターを作成する必要があります。

1. EMQXダッシュボードで **Integration** -> **Connectors** をクリックします。

2. ページ右上の **Create** をクリックし、コネクター選択ページで **Confluent Producer** を選択して **Next** をクリックします。

3. 名前と説明を入力します。例：`my-confluent`。この名前はConfluent Sinkとコネクターを関連付けるために使われ、クラスター内で一意である必要があります。

4. Confluent Cloudへの接続に必要なパラメータを設定します：
   - **Bootstrap Hosts**：Confluent Cloudクラスター設定ページの**Endpoints**セクションからエンドポイント情報を入力します。EMQX 6.2.4以降は、IPv6アドレスを括弧で囲んで指定可能です（例：`[::1]:9092`）。
   - **IP Family**：EMQXがConfluentブローカーに接続する際のIPアドレスファミリーを選択します（EMQX 6.2.4以降）。
     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのファミリーを使用し、ホスト名の場合はIPv4を優先し、失敗時にIPv6を試行します。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。
   - **Authentication**：Confluent Cloudクラスターで必要な認証方式を選択します。
     - **Basic auth**：Confluent Cloudで作成したAPI KeyとAPI Secretに対応する**Username**と**Password**を入力します。
     - **OAuth**：Confluent CloudのOAuth/OIDC設定に従い、トークンエンドポイント、クライアントID、クライアントシークレットなどを設定します。Kafkaコネクターと同様の設定で、詳細は[認証方式](./data-bridge-kafka.md#authentication-method)を参照してください。
   - **Request Timeout**：EMQXがConfluentからの応答を待つ最大時間（秒）。デフォルトは`30`秒。タイムアウトを超えると接続が古くなったと判断し再接続します。値が小さすぎると、Confluentがリクエストを受理しても応答を遅延させることがあり、EMQXが再接続後に同じバッチを再送し、重複メッセージや下流の過剰データを招く可能性があります。
   - その他のオプションはデフォルトのままか、ビジネスニーズに応じて設定してください。

5. **Create** ボタンをクリックしてコネクターの作成を完了します。

作成後、コネクターは自動的にConfluent Cloudに接続します。次に、このコネクターを基にルールを作成し、コネクターで設定したConfluentクラスターへデータを転送します。

## Confluent Sinkを使ったルールの作成

このセクションでは、MQTTトピック`t/#`のメッセージを処理し、処理結果を設定済みのConfluent Sinkを使ってConfluentの`testtopic-in`トピックに送信するルールの作成方法を示します。

1. EMQXダッシュボードに入り、**Integration** -> **Rules** をクリックします。

2. 右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`。

4. MQTTメッセージをトピック`t/#`からConfluentに転送する場合、**SQL Editor**に以下の文を入力します。

   注意：独自のSQL構文を指定する場合は、`SELECT`部分にSinkが必要とするすべてのフィールドを含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   注意：初心者の場合は、**SQL Example**と**Enable Test**をクリックしてSQLルールの学習とテストが可能です。

5. + **Add Action** ボタンをクリックしてルールでトリガーされるアクションを定義します。**Type of Action**のドロップダウンリストから`Confluent Producer`を選択し、**Action**のドロップダウンはデフォルトの`Create Action`のままか、既存のConfluent Producerアクションを選択します。この例では新規ルールを作成し、アクションを追加します。

6. Sinkの名前と説明を対応するテキストボックスに入力します。

7. **Connector**のドロップダウンから先ほど作成した`my-confluent`コネクターを選択します。隣のボタンをクリックするとポップアップで新規コネクターを素早く作成でき、必要な設定パラメータは[コネクターの作成](#コネクターの作成)を参照してください。

8. Sinkのデータ送信方法を設定します：

   - **Kafka Topic**：`testtopic-in`を入力します。EMQX v5.7.2以降、このフィールドは動的トピック設定もサポートします。詳細は[Kafka動的トピックの設定](./data-bridge-kafka.md#configure-kafka-dynamic-topics)を参照してください。
   - **Kafka Headers**：Kafkaメッセージに関連するメタデータやコンテキスト情報を入力します（任意）。プレースホルダーの値はオブジェクトである必要があります。ヘッダー値のエンコードタイプは**Kafka Header Value Encod Type**のドロップダウンから選択可能です。**Add**をクリックしてキー・バリューのペアを追加できます。
   - **Message Key**：Kafkaメッセージのキー。純粋な文字列か、プレースホルダー（${var}）を含む文字列を入力します。
   - **Message Value**：Kafkaメッセージの値。純粋な文字列か、プレースホルダーを含む文字列を入力します。
   - **Partition Strategy**：プロデューサーがKafkaパーティションにメッセージを分配する方法を選択します。
   - **Compression**：Kafkaメッセージ内のレコードを圧縮／解凍する圧縮アルゴリズムを指定します。

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にこれらがトリガーされます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

10. **詳細設定（任意）**：[詳細設定](#advanced-configuration)を参照してください。

11. **Create** ボタンをクリックしてSinkの作成を完了します。作成後、ページは**Create Rule**に戻り、新しいSinkがルールアクションに追加されます。

12. **Create** ボタンをクリックしてルール作成を完了します。

これでルールが正常に作成され、**Integration** -> **Rules**ページで新規ルールを確認でき、**Actions(Sink)**タブで新規Confluent Producer Sinkも確認できます。

また、**Integration** -> **Flow Designer**をクリックするとトポロジーを表示できます。トポロジーを通じて、トピック`t/#`のメッセージがルール`my_rule`で解析され、Confluentに送信・保存される様子を直感的に確認できます。

## Confluent Producerルールのテスト

Confluent Producerルールが期待通り動作するかテストするには、[MQTTX](https://mqttx.app/en)を使ってクライアントがEMQXにMQTTメッセージをパブリッシュするシミュレーションが可能です。

1. MQTTXを使い、トピック`t/1`にメッセージを送信します。

   ```bash
   mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Confluent" }'
   ```

2. **Actions(Sink)**ページでSink名をクリックし統計情報を表示します。Sinkの稼働状況を確認し、新規受信メッセージ数と送信メッセージ数がそれぞれ1件あることを確認してください。

3. 以下のConfluentコマンドで、メッセージが`testtopic-in`トピックに書き込まれているか確認します。

   ```bash
   confluent kafka topic consume -b testtopic-in
   ```

## 詳細設定

このセクションでは、コネクターやSink/Sourceのパフォーマンスを最適化し、特定シナリオに応じたカスタマイズ操作を可能にする高度な設定オプションを説明します。対応するオブジェクト作成時に**Advanced Settings**を展開し、ビジネスニーズに応じて以下の設定を行えます。

### コネクター設定

| フィールド                       | 説明                                                         | 推奨値             |
| -------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation         | （Producerのみ）有効にすると、クライアントがメタデータ取得リクエストを送信した際にKafkaトピックが存在しなければ自動作成を許可します。 | `Disabled`         |
| Connect Timeout                   | TCP接続確立の最大待機時間。認証有効時は認証時間も含みます。   | `5`秒              |
| Start Timeout                     | 自動起動リソースが正常状態になるまで待機する最大秒数。Sinkが接続先リソース（例：Confluentクラスター）の準備完了を検証してから処理を進めるための設定です。 | `5`秒              |
| Health Check Interval             | コネクターの稼働状態をチェックする間隔時間。                 | `15`秒             |
| Min Metadata Refresh Interval     | Kafkaブローカーとトピックのメタデータを更新する際の最小間隔。値が小さすぎるとKafkaサーバーの負荷が増加します。 | `3`秒              |
| Metadata Request Timeout          | Kafkaからメタデータを要求する際の最大待機時間。               | `5`秒              |
| Socket Send / Receive Buffer Size | ネットワーク伝送性能を最適化するためのソケットバッファサイズ管理。 | `1` MB             |
| No Delay                          | TCPソケットを即時送信するか遅延送信するかを選択。トグルをオンにすると即時送信されます。オフの場合、送信内容が少ないと40ミリ秒程度の遅延が発生します。 | `Enabled`          |
| TCP Keepalive                     | Kafkaブリッジ接続のTCPキープアライブ設定。接続の長時間非アクティブによる切断を防ぎます。値は`Idle, Interval, Probes`の3つの数値をカンマ区切りで指定します。<br />Idle：接続がアイドル状態になる秒数（Linuxデフォルト7200秒）<br />Interval：キープアライブプローブ間隔秒数（Linuxデフォルト75秒）<br />Probes：応答なしと判断するまでの最大プローブ回数（Linuxデフォルト9回）<br />例：`240,30,5`は240秒アイドル後にプローブ開始、30秒ごとにプローブ送信、5回応答なしで切断判定。 | `none`             |

### Confluent Producer Sink設定

| フィールド                       | 説明                                                         | 推奨値             |
| -------------------------------- | ------------------------------------------------------------ | ------------------ |
| Health Check Interval            | Sinkの稼働状態をチェックする間隔時間。                       | `15`秒             |
| Max Batch Bytes                  | Kafkaバッチ内で収集するメッセージの最大サイズ（バイト）。Kafkaブローカーのデフォルトは1MBですが、EMQXはKafkaメッセージのエンコードオーバーヘッドを考慮し、特に小さいメッセージが多い場合に備えて1MBよりやや小さく設定しています。単一メッセージがこの制限を超える場合は別バッチとして送信されます。 | `896` KB           |
| Required Acks                    | Kafkaパーティションリーダーがフォロワーから待つ必要があるアックの種類：<br />`all_isr`：全てのインシンクレプリカからのアックを要求<br />`leader_only`：リーダーのみからのアックを要求<br />`none`：Kafkaからのアック不要 | `all_isr`          |
| Partition Count Refresh Interval | Kafkaプロデューサーがパーティション数の増加を検知する間隔時間。Kafkaのパーティション数が増加すると、EMQXは`partition_strategy`に従い新規パーティションをメッセージ送信に組み込みます。 | `60`秒             |
| Max Inflight                     | Kafkaプロデューサー（パーティションごと）で、Kafkaからのアックを受け取る前に送信可能な最大バッチ数。値が大きいほどスループットは向上しますが、1より大きいとメッセージの順序入れ替わりリスクがあります。未アックメッセージ数を制御し、システム負荷のバランスを取ります。 | `10`秒             |
| Query Mode (Producer)            | メッセージ送信の非同期／同期モードを選択し、要件に応じて最適化可能。非同期モードではKafkaへの書き込みがMQTTメッセージパブリッシュをブロックしませんが、クライアントがKafka到着前にメッセージを受信する可能性があります。 | `Async`            |
| Synchronous Query Timeout        | 同期モード時に確認応答を待つ最大時間。メッセージ送信完了を適時保証し、長時間待機を防止します。ブリッジのクエリモードが`Sync`の場合のみ適用。 | `5`秒              |
| Buffer Mode                      | メッセージ送信前にバッファリングするかどうかを定義。メモリバッファリングは送信速度を向上させます。<br />`memory`：メモリにバッファ。EMQXノード再起動でメッセージは失われる。<br />`disk`：ディスクにバッファ。EMQXノード再起動後もメッセージは保持される。<br />`hybrid`：初めはメモリにバッファし、一定サイズ（`segment_bytes`設定参照）に達すると徐々にディスクにオフロード。メモリモード同様、EMQXノード再起動時はメッセージが失われる。 | `memory`           |
| Per-partition Buffer Limit       | Kafkaパーティションごとの最大バッファサイズ（バイト）。上限に達すると古いメッセージを破棄してバッファ領域を確保します。メモリ使用量と性能のバランス調整に役立ちます。 | `2` GB             |
| Segment File Bytes               | バッファモードが`disk`または`hybrid`の場合に適用。メッセージ保存用の分割ファイルサイズを制御し、ディスクストレージの最適化に影響します。 | `100` MB           |
| Memory Overload Protection       | バッファモードが`memory`の場合に適用。メモリ圧迫時に古いバッファメッセージを自動破棄し、システムの安定性を確保します。<br />**注意**：Linuxシステムのみ有効。 | Disabled           |
| Max Batch Age                    | プロデューサーバッファ内でメッセージが送信されずに保持できる最大期間。バッチ内のすべてのメッセージがこの期間を超えた場合にバッチは破棄されます。切断中にバッファされたメッセージや接続喪失時にアック待ちのメッセージも含みます。破棄されたメッセージは`dropped.expired`メトリクスにカウントされます。デフォルトの`infinity`はメッセージの期限切れを防ぎますが、バッファオーバーフロー時は破棄される場合があります。 | `infinity`         |
| Max Retries                      | Confluentからリトライ可能なエラー（例：パーティションリーダー変更）が返された場合の最大リトライ回数。初回試行とすべてのリトライが失敗するとバッチは破棄され、各メッセージは`failed`メトリクスにカウントされます。明示的なConfluentエラー応答のみリトライ回数にカウントされ、接続喪失による再送はカウントされず、`max_batch_age`で制限されます。デフォルトの`infinity`は無制限リトライを許可します。 | `infinity`         |
| Reconnect Delay                  | 接続喪失後にプロデューサーがConfluentに再接続を試みるまでの遅延時間。切断中もメッセージはバッファに蓄積され、バッファ制限と`max_batch_age`の対象となります。デフォルトは`2`秒。 | `2`秒              |
| Max Linger Time                  | パーティションごとのプロデューサーがより大きなバッチを作るためにメッセージを蓄積して待機する最大時間。すべてのバッファモードに適用。デフォルトの`0`は待機なしでメッセージングレイテンシを最適化します。小さな遅延を許容できる場合は設定するとConfluentへのリクエスト数を減らせます。ディスクバッファの場合はバッファ書き込み前に待機するため、IOPS削減のために最低`5ms`以上の設定が推奨されます。 | `0`ミリ秒         |
| Max Linger Bytes                 | パーティションごとのプロデューサーが待機を終了してバッチを送信するために蓄積する最大バイト数。 | `10` MB            |

### <!-- Confluent Consumer Source Configuration -->

## 追加情報

EMQXはConfluent/Kafkaとのデータ統合に関する豊富な学習リソースを提供しています。以下のリンクもご参照ください。

**ブログ：**

- [MQTTとKafkaによるコネクテッドビークルのストリーミングデータパイプライン構築](https://www.emqx.com/en/blog/building-connected-vehicle-streaming-data-pipelines-with-mqtt-and-kafka)
- [MQTTとKafka｜IoTメッセージングとストリームデータ統合の実践](https://www.emqx.com/en/blog/mqtt-and-kafka)
- [MQTTパフォーマンスベンチマークテスト：EMQX-Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)

**ベンチマークレポート：**

- [EMQX Enterpriseパフォーマンスベンチマークテスト：Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)
