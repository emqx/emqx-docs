# ConfluentへのMQTTデータストリーミング

[Confluent Cloud](https://www.confluent.io/)はApache Kafkaをベースにした、レジリエントでスケーラブル、かつフルマネージドのストリーミングデータサービスです。EMQXはルールエンジンとSinkを通じてConfluentとのデータ統合をサポートし、MQTTデータをConfluentに簡単にストリーミングしてリアルタイム処理、保存、分析を可能にします。

![EMQX Confluent Integration](./assets/confluent-integration.png)

本ページでは主にConfluent統合の機能と利点を紹介し、Confluent Cloudの設定およびEMQXでのConfluent Producer Sinkの作成方法を案内します。

## 動作概要

Confluentデータ統合はEMQXのすぐに使える機能であり、MQTTベースのIoTデータとConfluentの強力なデータ処理機能を橋渡しします。組み込みの[ルールエンジン](./rules.md)コンポーネントを利用することで、両プラットフォーム間のデータフローと処理を簡素化し、複雑なコーディングを不要にします。

下図は自動車IoTにおけるEMQXとConfluentのデータ統合の典型的なアーキテクチャを示しています。

![Confluent Architecture](./assets/confluent-architecture.png)

Confluentへのデータの入出力は、Confluent Sink（Confluentへメッセージ送信）とConfluent Source（Confluentからメッセージ受信）を介して行われます。Confluent Sinkを作成した場合、そのワークフローは以下の通りです。

1. **メッセージのパブリッシュと受信**：車両に接続されたIoTデバイスはMQTTプロトコルでEMQXに正常に接続し、定期的に状態データを含むメッセージをパブリッシュします。EMQXがこれらのメッセージを受信すると、ルールエンジン内でマッチング処理が開始されます。
2. **メッセージデータの処理**：これらのMQTTメッセージは、組み込みルールエンジンとメッセージサーバーの協働により、トピックマッチングルールに従って処理されます。メッセージが到着しルールエンジンを通過すると、事前定義された処理ルールが評価されます。ペイロード変換を指定するルールがあれば、データ形式変換、特定情報のフィルタリング、追加コンテキストによるペイロードの拡充などの変換が適用されます。
3. **Confluentへの橋渡し**：ルールエンジンで定義されたルールがトリガーとなり、メッセージをConfluentへ転送するアクションが実行されます。Confluent Sink機能を利用して、MQTTトピックはConfluentの事前定義されたKafkaトピックにマッピングされ、処理済みのすべてのメッセージとデータがこれらのトピックに書き込まれます。

車両データがConfluentに入力されると、以下のように柔軟にデータへアクセスし活用できます。

- サービスはConfluentと直接連携し、特定トピックからリアルタイムのデータストリームを消費してカスタマイズされたビジネス処理を行えます。
- Kafka Streamsを利用したストリーム処理や、車両状態の集約・相関をメモリ内で行うリアルタイム監視が可能です。
- ConfluentのStream Designerコンポーネントを使い、MySQLやElasticSearchなど外部システムへのデータ出力用コネクターを選択して保存できます。

## 機能と利点

Confluentとのデータ統合は以下の機能と利点をビジネスにもたらします。

- **大規模メッセージ伝送の信頼性**：EMQXとConfluent Cloudはどちらも高信頼のクラスター機構を採用し、安定かつ信頼性の高いメッセージ伝送チャネルを構築しています。大規模IoTデバイスからのメッセージのロスゼロを保証し、ノード追加による水平スケールやリソースの動的調整で急増する大量メッセージにも対応し、メッセージ伝送の可用性を確保します。
- **強力なデータ処理能力**：EMQXのローカルルールエンジンとConfluent Cloudは、デバイスからアプリケーションまで異なる段階で信頼性の高いストリーミングデータ処理機能を提供します。リアルタイムのデータフィルタリング、形式変換、集計分析などシナリオに応じた処理が可能で、より複雑なIoTメッセージ処理ワークフローを実現し、データ分析アプリケーションのニーズに応えます。
- **強力な統合機能**：Confluent Cloudが提供する多様なコネクターを通じて、EMQXは他のデータベース、データウェアハウス、データストリーム処理システムと容易に統合でき、俊敏なデータ分析アプリケーションのための完全なIoTデータワークフローを構築します。
- **高スループット処理能力**：同期・非同期両方の書き込みモードをサポートし、リアルタイム優先と性能優先のデータ書き込み戦略を使い分け、シナリオに応じてレイテンシとスループットを柔軟にバランスさせられます。
- **効果的なトピックマッピング**：ブリッジ設定を通じて多数のIoT業務トピックをKafkaトピックにマッピング可能です。EMQXはMQTTユーザープロパティをKafkaヘッダーにマッピングでき、1対1、1対多、多対多の柔軟なトピックマッピング方式を採用し、MQTTトピックフィルター（ワイルドカード）もサポートします。

これらの機能は統合能力と柔軟性を高め、効果的で堅牢なIoTプラットフォームアーキテクチャの構築を支援します。増大するIoTデータは安定したネットワーク接続を介して伝送され、さらに効果的に保存・管理されます。

## はじめる前に

本節ではEMQXダッシュボードでConfluentデータ統合を設定するための準備作業を説明します。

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

#### Confluent Cloud CLIでトピックとAPIキーを作成

Confluent Cloudでクラスターが稼働したら、**Cluster Overview** -> **Cluster Settings**ページから**Bootstrap server**のURLを取得できます。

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

既存のAPIキーを使いたい場合、以下のコマンドでCLIに追加します。

```bash
confluent api-key store --resource <kafka_cluster_id>
Key: <API_KEY>
Secret: <API_SECRET>
```

APIキーとシークレットがない場合は、以下のコマンドで作成できます。

```bash
$ confluent api-key create --resource <kafka_cluster_id>

APIキーが準備されるまで数分かかることがあります。
APIキーとシークレットを保存してください。シークレットは後で取得できません。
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

`testtopic-in`という名前のトピックを作成するには以下のコマンドを実行します。

```bash
confluent kafka topic create testtopic-in
```

トピック一覧は以下で確認できます。

```bash
confluent kafka topic list
```

##### トピックへのメッセージ送信（Producer）

以下のコマンドでプロデューサーを作成できます。起動後、メッセージを入力しEnterを押すと、該当トピックにメッセージが送信されます。

```bash
confluent kafka topic produce testtopic-in
```

##### トピックからのメッセージ受信（Consumer）

以下のコマンドでコンシューマーを作成し、該当トピックのすべてのメッセージを出力します。

```bash
confluent kafka topic consume -b testtopic-in
```

## コネクターの作成

Confluent Sinkアクションを追加する前に、EMQXとConfluent Cloudを接続するためのConfluent Producerコネクターを作成する必要があります。

1. EMQXダッシュボードで **Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックし、コネクター選択ページで **Confluent Producer** を選択して **Next** をクリックします。
3. 名前と説明を入力します。例：`my-confluent`。この名前はConfluent Sinkとコネクターを関連付けるために使われ、クラスター内で一意である必要があります。
4. Confluent Cloud接続に必要なパラメーターを設定します。
   - **Bootstrap Hosts**：Confluentクラスター設定ページのエンドポイントを入力します。EMQX 6.0.4以降はIPv6アドレスを括弧で囲んで指定可能です（例：`[::1]:9092`）。
   - **IP Family**：EMQXがConfluentブローカーに接続する際のIPアドレスファミリーを選択します（EMQX 6.0.4以降）。
     - **Auto** (`auto`)：デフォルト。IPアドレスの場合はそのファミリーを使用。ホスト名の場合はIPv4を優先し、失敗したらIPv6を試行。
     - **IPv4** (`ipv4`)：IPv4のみで接続。
     - **IPv6** (`ipv6`)：IPv6のみで接続。
   - **Username** と **Password**：前述のConfluent Cloud CLIで作成したAPIキーとシークレットを入力します。
   - **Request Timeout**：EMQXがConfluentからの応答を待つ最大時間（秒）。デフォルトは30秒。タイムアウト超過時は接続を再確立します。小さすぎる値は、Confluentがリクエストを受理しても応答が遅延し、再接続後にバッチが重複送信される可能性があります。
   - その他のオプションはデフォルトのままか、ビジネスニーズに応じて設定してください。
5. **Create** ボタンをクリックしてコネクターの作成を完了します。

作成後、コネクターは自動的にConfluent Cloudに接続します。次に、このコネクターを基にルールを作成し、Confluentクラスターへデータを転送します。

## Confluent Sinkを使ったルールの作成

本節では、MQTTトピック `t/#` のメッセージを処理し、処理結果をConfluentの `testtopic-in` トピックに送信するルールの作成方法を示します。

1. EMQXダッシュボードに入り、 **Integration** -> **Rules** をクリックします。

2. 右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`

4. MQTTメッセージをトピック `t/#` からConfluentへ転送したい場合、**SQL Editor**に以下の文を入力します。

   注意：独自のSQL構文を指定する場合は、`SELECT` 部分にSinkが必要とするすべてのフィールドを含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   注意：初心者の方は **SQL Example** と **Enable Test** をクリックしてSQLルールを学習・テストできます。

5. + **Add Action** ボタンをクリックしてルールでトリガーされるアクションを定義します。**Type of Action** ドロップダウンリストから `Confluent Producer` を選択し、**Action** ドロップダウンはデフォルトの `Create Action` のままか、既存のConfluent Producerアクションを選択します。この例では新規ルールを作成し、アクションを追加します。

6. Sinkの名前と説明を対応するテキストボックスに入力します。

7. **Connector** ドロップダウンから先ほど作成した `my-confluent` コネクターを選択します。隣のボタンをクリックすると、ポップアップで新規コネクターを素早く作成できます。必要な設定パラメーターは[コネクターの作成](#コネクターの作成)を参照してください。

8. Sinkのデータ送信方法を設定します。

   - **Kafka Topic**：`testtopic-in` を入力します。EMQX v5.7.2以降、このフィールドは動的トピック設定もサポートします。詳細は[Kafka動的トピックの設定](./data-bridge-kafka.md#configure-kafka-dynamic-topics)を参照してください。
   - **Kafka Headers**：Kafkaメッセージに関連するメタデータやコンテキスト情報を入力します（任意）。プレースホルダーの値はオブジェクトである必要があります。ヘッダー値のエンコードタイプは **Kafka Header Value Encod Type** ドロップダウンから選択可能です。**Add** をクリックしてキー・バリューのペアを追加できます。
   - **Message Key**：Kafkaメッセージのキーです。純粋な文字列か、プレースホルダー（`${var}`）を含む文字列を入力できます。
   - **Message Value**：Kafkaメッセージの値です。純粋な文字列か、プレースホルダーを含む文字列を入力できます。
   - **Partition Strategy**：プロデューサーがKafkaのパーティションにメッセージを分配する方法を選択します。
   - **Compression**：Kafkaメッセージのレコードを圧縮・解凍するための圧縮アルゴリズムを指定します。

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にこれらがトリガーされます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

10. **詳細設定（任意）**：[詳細設定](#advanced-configuration)を参照してください。

11. **Create** ボタンをクリックしてSinkの作成を完了します。作成後、ページは **Create Rule** に戻り、新規Sinkがルールアクションに追加されます。

12. **Create** ボタンをクリックしてルールの作成を完了します。

これでルールが正常に作成され、**Integration** -> **Rules** ページで新規ルールを確認でき、**Actions(Sink)** タブで新規Confluent Producer Sinkも確認できます。

また、**Integration** -> **Flow Designer** をクリックするとトポロジーを確認できます。トポロジーを通じて、トピック `t/#` のメッセージがルール `my_rule` によって解析され、Confluentに送信・保存されていることが直感的に把握できます。

## Confluent Producerルールのテスト

Confluent Producerルールが期待通りに動作するかテストするため、[MQTTX](https://mqttx.app/en)を使ってクライアントがEMQXにMQTTメッセージをパブリッシュする動作をシミュレートできます。

1. MQTTXでトピック `t/1` にメッセージを送信します。

   ```bash
   mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Confluent" }'
   ```

2. **Actions(Sink)** ページでSink名をクリックし統計情報を確認します。Sinkの稼働状況をチェックし、新規の受信メッセージと送信メッセージがそれぞれ1件あることを確認します。

3. 以下のConfluentコマンドでメッセージが `testtopic-in` トピックに書き込まれているか確認します。

   ```bash
   confluent kafka topic consume -b testtopic-in
   ```

## 詳細設定

本節ではコネクターやSink/Sourceのパフォーマンスを最適化し、特定シナリオに応じたカスタマイズ操作を行うための詳細設定オプションを説明します。該当オブジェクト作成時に **Advanced Settings** を展開し、ビジネスニーズに応じて以下の設定を行えます。

### コネクター設定

| 項目                             | 説明                                                         | 推奨値             |
| -------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation         | （Producerのみ）有効にすると、クライアントがメタデータフェッチ要求を送信した際にKafkaトピックが存在しなければ自動作成を許可します。 | `Disabled`         |
| Connect Timeout                   | TCP接続確立の最大待機時間。認証が有効な場合は認証時間も含みます。 | `5` 秒             |
| Start Timeout                     | コネクターが自動起動したリソースの正常状態到達を待つ最大秒数。Sinkがリソース（例：Confluentクラスター）の完全稼働を確認するまで操作を進めないための設定です。 | `5` 秒             |
| Health Check Interval             | コネクターの稼働状態チェック間隔。                           | `15` 秒            |
| Min Metadata Refresh Interval     | Kafkaブローカーおよびトピックのメタデータを更新する最小間隔。小さすぎるとKafkaサーバーに過負荷をかける可能性があります。 | `3` 秒             |
| Metadata Request Timeout          | Kafkaからメタデータを要求する際の最大待機時間。               | `5` 秒             |
| Socket Send / Receive Buffer Size | ネットワーク伝送性能最適化のためのソケットバッファサイズ管理。 | `1` MB             |
| No Delay                          | システムカーネルがTCPソケットを即時送信するか遅延送信するかの設定。トグルオンで即時送信。オフの場合、送信内容が少ないと40ミリ秒程度の遅延が発生する可能性あり。 | `Enabled`          |
| TCP Keepalive                     | Kafkaブリッジ接続のTCPキープアライブ機能を有効化し、長時間の非アクティブによる接続切断を防止。値はカンマ区切りの3つの数字（Idle, Interval, Probes）で指定。<br />Idle：接続がアイドル状態でキープアライブ開始までの秒数（Linuxデフォルト7200秒）。<br />Interval：キープアライブプローブ間隔秒数（Linuxデフォルト75秒）。<br />Probes：応答なしで接続切断と判断する最大プローブ数（Linuxデフォルト9）。<br />例：`240,30,5`は240秒アイドル後にプローブ開始、30秒間隔で5回応答なしで切断。 | `none`             |

### Confluent Producer Sink設定

| 項目                             | 説明                                                         | 推奨値             |
| -------------------------------- | ------------------------------------------------------------ | ------------------ |
| Health Check Interval            | Sinkの稼働状態チェック間隔。                                 | `15` 秒            |
| Max Batch Bytes                  | Kafkaバッチ内で収集するメッセージの最大サイズ（バイト）。Kafkaブローカーのデフォルトは1MB。EMQXはKafkaのメッセージエンコードオーバーヘッドを考慮し、1MBよりやや小さめに設定。単一メッセージがこのサイズを超える場合は別バッチで送信。 | `896` KB           |
| Required Acks                    | Kafkaパーティションリーダーがフォロワーから待つ確認応答の種類：<br />`all_isr`：全てのインシンクレプリカからの応答を要求。<br />`leader_only`：リーダーのみ応答を要求。<br />`none`：Kafkaからの応答不要。 | `all_isr`          |
| Partition Count Refresh Interval | Kafkaプロデューサーがパーティション数増加を検知する間隔。増加検知後、EMQXは指定の`partition_strategy`に基づき新パーティションをメッセージ送信に組み込みます。 | `60` 秒            |
| Max Inflight                     | Kafkaプロデューサーが応答待ちのまま送信可能な最大バッチ数（パーティション毎）。大きいほどスループット向上。ただし1より大きい場合はメッセージ順序が入れ替わるリスクあり。未応答メッセージ数を制御し負荷を調整。 | `10`               |
| Query Mode (Producer)            | 非同期または同期クエリモードを選択し、要件に応じてメッセージ送信を最適化。非同期モードはKafka書き込みがMQTTパブリッシュをブロックしませんが、クライアントがKafka到着前にメッセージを受け取る可能性あり。 | `Async`            |
| Synchronous Query Timeout        | 同期モード時の最大待機時間。メッセージ送信完了をタイムリーに保証し長時間待機を防止。`Sync`モード時のみ適用。 | `5` 秒             |
| Buffer Mode                      | メッセージ送信前のバッファリング方式。メモリバッファリングは送信速度向上に寄与。<br />`memory`：メモリにバッファ。EMQXノード再起動でメッセージ消失。<br />`disk`：ディスクにバッファ。再起動後もメッセージ保持。<br />`hybrid`：最初はメモリにバッファし、一定サイズ超過時に徐々にディスクへオフロード。メモリモード同様再起動で消失。 | `memory`           |
| Per-partition Buffer Limit       | Kafkaパーティション毎の最大バッファサイズ（バイト）。上限到達時は古いメッセージを破棄しバッファ空間を確保。メモリ使用量と性能のバランス調整に有効。 | `2` GB             |
| Segment File Bytes               | バッファモードが`disk`または`hybrid`時に適用。メッセージ保存用セグメントファイルのサイズを制御し、ディスクストレージの最適化に影響。 | `100` MB           |
| Memory Overload Protection       | バッファモードが`memory`時に適用。メモリ圧迫時に古いメッセージを自動破棄し、過剰なメモリ使用によるシステム不安定化を防止。Linuxシステムのみ有効。 | Disabled           |
| Max Batch Age                    | プロデューサーバッファ内でメッセージが保持可能な最大期間。期限切れのバッチは送信されず破棄され、破棄されたメッセージは`dropped.expired`メトリクスにカウント。接続断時のバッファリングメッセージや応答待ちメッセージに適用。デフォルトは`infinity`で期限切れなし。バッファオーバーフロー時は破棄される可能性あり。 | `infinity`         |
| Max Retries                      | Confluentがリトライ可能なエラー（例：パーティションリーダー変更）で応答した場合の最大リトライ回数。初回試行とリトライ全て失敗時はバッチ破棄し`failed`メトリクスにカウント。明示的なConfluentエラー応答のみリトライ回数加算。接続断による再送は加算されず、`max_batch_age`で制限。デフォルトは`infinity`で無制限リトライ。 | `infinity`         |
| Reconnect Delay                  | 接続断後にプロデューサーがConfluentへ再接続を試みるまでの遅延時間。切断中もメッセージはバッファに蓄積され、バッファ制限と`max_batch_age`の対象。デフォルトは2秒。 | `2` 秒             |
| Max Linger Time                  | パーティション毎のプロデューサーがより大きなバッチを形成するためにメッセージ蓄積を待つ最大時間。すべてのバッファモードに適用。デフォルト0は待機なしで低レイテンシ最適化。少し待機を許容するとConfluentへのリクエスト数削減可能。ディスクバッファ時は書き込み前の待機時間であり、IOPS削減のため最低5ms推奨。 | `0` ミリ秒         |
| Max Linger Bytes                 | パーティション毎のプロデューサーが待機を終了しバッチ送信するための最大バイト数。 | `10` MB            |

### <!-- Confluent Consumer Source Configuration -->

## 追加情報

EMQXはConfluent/Kafkaとのデータ統合に関する豊富な学習リソースを提供しています。以下のリンクもご参照ください。

**ブログ：**

- [MQTTとKafkaを使ったコネクテッドビークルのストリーミングデータパイプライン構築](https://www.emqx.com/en/blog/building-connected-vehicle-streaming-data-pipelines-with-mqtt-and-kafka)
- [MQTTとKafka | IoTメッセージングとストリームデータ統合の実践](https://www.emqx.com/en/blog/mqtt-and-kafka)
- [MQTTパフォーマンスベンチマークテスト：EMQX-Kafka統合](https://www.emqx.com/en/blog/mqtt-performance-benchmark-testing-emqx-kafka-integration)

**ベンチマークレポート：**

- [EMQX Enterpriseパフォーマンスベンチマークテスト：Kafka統合](https://www.emqx.com/en/resources/emqx-enterprise-performance-benchmark-testing-kafka-integration)
