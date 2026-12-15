# Azure Event Hubs への MQTT データストリーム

[Azure Event Hubs](https://azure.microsoft.com/en-us/products/event-hubs) は、リアルタイムのマネージドイベントストリーミングプラットフォームであり、データの取り込みに利用されます。EMQX と Azure Event Hubs の統合により、高スループット環境において信頼性の高いデータ転送および処理が可能になります。Azure Event Hubs は、EMQX と Azure の豊富なクラウドサービスアプリケーション間のデータチャネルとして機能し、IoT データを Azure Blob Storage、Azure Stream Analytics、そして Azure 仮想マシン上に展開された各種アプリケーションやサービスに統合できます。現在、EMQX は SASL/PLAIN 認証および Apache Kafka プロトコル互換のエンドポイントを通じて Azure Event Hubs との統合をサポートしています。

本ページでは、EMQX と Azure Event Hubs 間のデータ統合について包括的に解説し、ルールおよび Sink の作成と検証に関する実践的な手順を提供します。

## 動作の仕組み

Azure Event Hubs とのデータ統合は、EMQX の標準機能として提供されており、ユーザーが MQTT データストリームを Azure Event Hubs とシームレスに連携させ、IoT アプリケーション開発における豊富なサービスと機能を活用できるよう支援します。

![emqx-integration-azure](./assets/emqx-integration-azure.jpg)

EMQX はルールエンジンと Sink を介して MQTT データを Azure Event Hubs に転送します。全体の流れは以下の通りです。

1. **IoT デバイスがメッセージをパブリッシュ**：デバイスは特定のトピックを通じてテレメトリやステータスデータをパブリッシュし、ルールエンジンをトリガーします。
2. **ルールエンジンがメッセージを処理**：組み込みのルールエンジンは、特定のトピックにマッチする MQTT メッセージを処理します。ルールエンジンは対応するルールをマッチングし、データ形式の変換、特定情報のフィルタリング、メッセージへのコンテキスト情報の付加などを行います。
3. **Azure Event Hubs へのブリッジング**：ルールはメッセージを Azure Event Hubs に転送するアクションをトリガーします。データプロパティやオーダーキーの設定、MQTT トピックから Azure Event Hubs ヘッダーへのマッピングを簡単に設定でき、データ統合における豊富なコンテキスト情報と順序保証を提供し、柔軟な IoT データ処理を可能にします。

MQTT メッセージデータが Azure Event Hubs に書き込まれた後、以下のような柔軟なアプリケーション開発が可能です。

- リアルタイムデータ処理と分析：強力な Azure Event Hubs のデータ処理・分析ツールとストリーミング機能を活用し、メッセージデータのリアルタイム処理と分析を行い、有益なインサイトや意思決定支援を得ることができます。
- イベント駆動型機能：Azure のイベント処理をトリガーし、動的かつ柔軟な機能の起動と処理を実現します。
- データの保存と共有：メッセージデータを Azure Event Hubs のストレージサービスに送信し、大量データの安全な保存と管理を行います。これにより他の Azure サービスとデータを共有・分析し、多様なビジネスニーズに対応できます。

## 特長とメリット

EMQX と Azure Event Hubs のデータ統合は、以下の機能と利点をビジネスにもたらします。

- **高性能な大規模メッセージスループット**：EMQX は膨大な数の MQTT クライアント接続をサポートし、毎秒数百万件のメッセージを継続的に Azure Event Hubs に取り込みます。これにより非常に低いメッセージ伝送および保存レイテンシを実現し、Azure Event Hubs の保持期間設定によりメッセージ量の制御も可能です。
- **柔軟なデータマッピング**：Azure Event Hubs の設定を通じて、MQTT トピックと Azure Event Hubs のイベントセンター間の柔軟なマッピングが可能です。また、MQTT ユーザープロパティを Azure Event Hubs ヘッダーにマッピングすることもでき、データ統合における豊富なコンテキスト情報と順序保証を提供します。
- **弾力的なスケーリング対応**：EMQX と Azure Event Hubs はどちらも弾力的なスケーリングをサポートし、アプリケーションの仕様に応じて数 MB から数 TB までの IoT データサイズを容易に拡張できます。
- **豊富なエコシステム**：標準 MQTT プロトコルを採用し、多様な主流 IoT 伝送プロトコルをサポートすることで、EMQX はさまざまな IoT デバイスとの接続を実現します。さらに、Azure Event Hubs は Azure Functions、各種プログラミング言語 SDK、Kafka エコシステムをサポートし、デバイスからクラウドまでの IoT データアクセスと処理をシームレスに促進します。

これらの機能は統合能力と柔軟性を高め、ユーザーが大量の IoT デバイスデータを迅速に Azure と接続できるよう支援します。クラウドコンピューティングがもたらすデータ分析とインテリジェンス機能をより便利に活用し、強力なデータ駆動型アプリケーションの構築を可能にします。

## はじめる前に

このセクションでは、EMQX ダッシュボードで Azure Event Hub データ統合を作成する前に必要な準備について説明します。

### 前提条件

- EMQX データ統合の[ルール](./rules.md)に関する知識
- [データ統合](./data-bridges.md)に関する知識

### Azure Event Hub のセットアップ

Azure Event Hub データ統合を利用するには、Azure アカウントでネームスペースと Event Hub をセットアップする必要があります。以下の公式ドキュメントリンクに詳細な手順が記載されています。

- [クイックスタート：Azure ポータルを使って Event Hub を作成する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-create)
- [クイックスタート：Azure Event Hubs と Apache Kafka を使ったデータストリーム](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-quickstart-kafka-enabled-event-hubs?tabs=connection-string)
  - EMQX は「接続文字列」の手順に従って接続します。
- [Event Hubs の接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)
- [Apache Kafka 用 Azure Event Hubs とは](https://learn.microsoft.com/en-us/azure/event-hubs/azure-event-hubs-kafka-overview)

## コネクターの作成

Azure Event Hubs データ統合を作成するには、Azure Event Hubs Sink を Azure Event Hubs に接続するためのコネクターを作成する必要があります。

1. EMQX ダッシュボードにアクセスし、**Integrations** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで、コネクタータイプとして **Azure Event Hubs** を選択し、**Next** をクリックします。
4. コネクターの名前と説明を入力します。名前は大文字・小文字の英数字の組み合わせとし、例として `my-azure-event-hubs` などを指定します。
5. 接続情報を設定します。
   - **Bootstrap Host**：ネームスペースのホスト名を入力します。デフォルトポートは `9093` です。EMQX 6.3.3 以降では、IPv6 アドレスを角括弧で囲んで指定可能です（例：`[::1]:9093`）。
   - **IP Family**：EMQX 6.3.3 以降で、Azure Event Hubs への接続に使用する IP アドレスファミリーを選択します。
     - **Auto** (`auto`)：デフォルト。IP アドレスの場合はそのファミリーを使用し、ホスト名の場合は IPv4 を優先し、失敗時に IPv6 を試みます。
     - **IPv4** (`ipv4`)：IPv4 のみで接続します。
     - **IPv6** (`ipv6`)：IPv6 のみで接続します。
   - **Connection String**：ネームスペースの共有アクセスポリシーの「Connection string - primary key」から取得した接続文字列を入力します。詳細は[Event Hubs の接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)を参照してください。
   - **Enable TLS**：Azure Event Hub への接続時は TLS がデフォルトで有効です。TLS 接続オプションの詳細は[外部リソースアクセスの TLS 有効化](../../guides/network/overview.md#enable-tls-encryption-for-accessing-external-resources)を参照してください。
   - **Request Timeout**：Azure Event Hubs からの応答を待つ最大時間（秒）を指定します。デフォルトは `30` 秒です。タイムアウトを超えると接続が古くなったと判断し再接続します。値が小さすぎると、Azure Event Hubs がリクエストを受け入れてもアック応答が遅延し、EMQX が再接続後に再送を行い、重複メッセージや下流の過剰データ量を引き起こす可能性があります。
6. ページ下部の **Create** ボタンをクリックしてコネクターの作成を完了します。

これで Azure Event Hubs がコネクター一覧（**Integration** -> **Connector**）に表示され、**Connection Status** が **Connected** となっているはずです。次に、Azure Event Hubs にストリームするデータを指定するためのルールと Sink を作成します。

## Azure Event Hubs Sink を追加したルールの作成

このセクションでは、Azure Event Hubs Sink を追加したルールの作成方法を説明します。

1. EMQX ダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID として例示的に `my_rule` を入力します。

4. MQTT メッセージをトピック `t/#` 以下で Azure Event Hubs に保存したい場合、**SQL Editor** に以下のステートメントを入力します。

   注意：独自の SQL 構文を指定する場合は、Sink が必要とするすべてのフィールドを `SELECT` 部分に含めていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. **+ Add Action** ボタンをクリックし、ルールでトリガーされるアクションを定義します。**Type of Action** ドロップダウンリストから `Azure Event Hubs` を選択し、EMQX がルールで処理したデータを Azure Event Hubs に送信するようにします。

   **Action** ドロップダウンは `Create Action` のままにするか、既存の Azure Event Hubs アクションを選択できます。この例では新しい Sink を作成してルールに追加します。

6. Sink の名前と説明を **Name** と **Description** テキストボックスに入力します。

7. **Connector** ドロップダウンから先ほど作成した `my-azure-event-hubs` を選択します。新しいコネクターを作成する場合は、ドロップダウン横のボタンをクリックしてください。設定パラメータの詳細は[コネクターの作成](#コネクターの作成)を参照してください。

8. Sink の情報を設定します。
   - **Event Hub Name**：使用する Event Hub の名前を入力します。EMQX v5.7.2 以降、このフィールドは動的トピック設定もサポートしています。詳細は[Kafka 動的トピックの設定](./data-bridge-kafka.md#configure-kafka-dynamic-topics)を参照してください。
   - **Azure Event Hub Headers**：Azure Event Hub にパブリッシュされるメッセージに追加されるヘッダーとして使用するプレースホルダーを入力します。
   - **Azure Event Hub Header value encode mode**：ヘッダーの値のエンコードモードを選択します。選択肢は `none` または `json` です。
   - **Extra Azure Event Hub headers**：**Add** をクリックして、Azure Event Hubs ヘッダーのキーと値のペアを追加できます。
   - **Message Key**：Event Hub のメッセージキーを指定します。プレーン文字列またはプレースホルダー（${var}）を含む文字列を入力します。
   - **Message Value**：Event Hub のメッセージ値を指定します。プレーン文字列またはプレースホルダー（${var}）を含む文字列を入力します。
   - **Partition Strategy**：プロデューサーがメッセージを Azure Event Hubs のパーティションに割り当てる方法を指定します。
     - `random`：各メッセージに対してランダムにパーティションを選択します。
     - `key_dispatch`：Azure Event Hubs メッセージキーをハッシュしてパーティション番号を決定します。
   - **Partitions Limit**：プロデューサーがメッセージを送信できる最大パーティション数を制限します。デフォルトは無効で、すべてのパーティションに送信可能です。

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリ Sink がメッセージ処理に失敗した場合にこれらのアクションがトリガーされます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

10. **詳細設定（任意）**：必要に応じて **sync** または **async** クエリモードを選択します。詳細は[Sink の機能](./data-bridges.md#features-of-sink)を参照してください。

11. **Create** ボタンをクリックして Sink の設定を完了します。**Create Rule** ページの **Action Outputs** タブに新しい Sink が表示されます。

12. **Create Rule** ページで設定内容を確認し、**Create** ボタンをクリックしてルールを生成します。作成したルールはルール一覧に表示されます。

これでルールの作成が完了し、**Rule** ページに新しいルールが表示されます。**Actions(Sink)** タブをクリックすると、新しい Azure Event Hubs Sink が確認できます。

また、**Integration** -> **Flow Designer** をクリックするとトポロジーを確認でき、トピック `t/#` のメッセージがルール `my_rule` によって解析され、Azure Event Hubs に送信・保存されていることがわかります。

## ルールのテスト

Azure Event Hubs データ統合が期待通りに動作するかテストするために、[MQTTX](https://mqttx.app/) を使ってクライアントをシミュレートし、EMQX に MQTT メッセージをパブリッシュできます。

1. MQTTX を使ってトピック `t/1` にメッセージを送信します。

```bash
   mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Azure Event Hub" }'
```

2. **Rule** ページでルール名をクリックし、統計情報を確認します。Sink の稼働状況をチェックし、新しい送信メッセージが 1 件あることを確認してください。
3. Kafka 互換のコンシューマーを使って、設定した Event Hub にメッセージが書き込まれているか確認します。Kafka CLI の使用方法については、[Azure Event Hubs for Apache Kafka エコシステムでの Kafka CLI を使った送受信](https://github.com/Azure/azure-event-hubs-for-kafka/tree/master/quickstart/kafka-cli)を参照してください。

## 高度な設定

このセクションでは、コネクターおよび Sink のパフォーマンス最適化のための高度なオプションについて説明します。該当オブジェクト作成時に **Advanced Settings** を展開して設定してください。

### コネクター設定

| フィールド                         | 説明                                                         | 推奨値             |
| --------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation          | （プロデューサーのみ）有効にすると、クライアントがメタデータフェッチ要求を送信した際に Kafka トピックが存在しなければ自動作成を許可します。 | `Disabled`         |
| Connect Timeout                    | TCP 接続確立の最大待機時間（認証時間も含む）                   | `5` 秒             |
| Start Timeout                     | コネクターが自動起動したリソースの正常状態到達を待つ最大秒数。リソース（例：Confluent クラスター）が完全に稼働し、データ処理準備が整うまで Sink が処理を進めないようにします。 | `5` 秒             |
| Health Check Interval             | コネクターの稼働状態をチェックする間隔                         | `15` 秒            |
| Health Check Timeout              | Azure Event Hubs との接続に対する自動ヘルスチェックのタイムアウト時間 | `60` 秒            |
| Min Metadata Refresh Interval     | クライアントが Azure Event Hubs Kafka ブローカーおよびトピックのメタデータを更新する最小間隔。小さすぎると Kafka サーバーに不要な負荷をかけます。 | `3` 秒             |
| Metadata Request Timeout          | Kafka からメタデータを要求する際の最大待機時間                 | `5` 秒             |
| Socket Send / Receive Buffer Size | ネットワーク送受信性能最適化のためのソケットバッファサイズ管理 | `1` MB             |
| No Delay                         | システムカーネルが TCP ソケットを即時送信するか遅延送信するかの設定。オンにすると即時送信。オフの場合、送信データが少ないときに約 40 ミリ秒の遅延が発生する可能性あり。 | `Enabled`          |
| TCP Keepalive                    | Kafka ブリッジ接続の TCP キープアライブ機能を有効化し、長時間の非通信による接続切断を防止します。値は `Idle, Interval, Probes` の形式でカンマ区切りの3つの数値を指定します。<br />Idle：接続がアイドル状態となってからキープアライブプローブを開始するまでの秒数（Linux デフォルト 7200 秒）<br />Interval：各キープアライブプローブ間の秒数（Linux デフォルト 75 秒）<br />Probes：応答なしと判断するまでの最大プローブ回数（Linux デフォルト 9 回）<br />例：`240,30,5` はアイドル 240 秒後にプローブ開始、30 秒間隔でプローブ送信、5 回応答なしで接続切断と判断。 | `none`             |

### Azure Event Hubs プロデューサー Sink 設定

| フィールド           | 説明                                                         | 推奨値             |
| -------------------- | ------------------------------------------------------------ | ------------------ |
| Max Batch Age        | メッセージがプロデューサーバッファ内に保持される最大時間。超過するとバッチ全体が破棄されます。切断中にバッファリングされたメッセージや、接続喪失時にアック待ちのメッセージも含みます。破棄されたメッセージは `dropped.expired` メトリクスにカウントされます。デフォルトの `infinity` は期限切れなしを意味します。バッファオーバーフロー時は破棄される可能性があります。 | `infinity`         |
| Max Retries          | Azure Event Hubs からリトライ可能なエラー（例：パーティションリーダー変更）が返された場合の最大リトライ回数。初回試行とリトライがすべて失敗するとバッチは破棄され、各メッセージは `failed` メトリクスにカウントされます。明示的なエラー応答のみリトライ回数にカウントされ、接続喪失による再送はカウントされません。デフォルトは無制限の `infinity`。 | `infinity`         |
| Reconnect Delay      | 接続喪失後にプロデューサーが Azure Event Hubs へ再接続を試みるまでの遅延時間。切断中もメッセージはバッファに蓄積されます。デフォルトは `2` 秒。 | `2` 秒             |
| Max Linger Time      | パーティションごとのプロデューサーがより大きなバッチを作るためにメッセージを蓄積する最大待機時間。すべてのバッファモードに適用されます。デフォルトの `0` は待機なしでメッセージ遅延を最小化します。小さな遅延を許容すると送信リクエスト数を削減可能です。バッチが満杯になると早期に送信されます。ディスクバッファリング時は書き込み前の待機時間となり、IOPS 削減のためには最低 `5ms` の設定が推奨されます。 | `0` ミリ秒         |
| Max Linger Bytes     | パーティションごとのプロデューサーが蓄積する最大バイト数。これを超えると待機を終了しバッチを送信します。 | `10` MB            |
