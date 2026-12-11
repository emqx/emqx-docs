# Azure Event Hubs への MQTT データストリーム

[Azure Event Hubs](https://azure.microsoft.com/en-us/products/event-hubs) は、リアルタイムのマネージドイベントストリーミングプラットフォームであり、データ取り込みに利用されます。EMQX の Azure Event Hub との統合により、高スループット環境下で信頼性の高いデータ転送と処理が可能になります。Azure Event Hubs は、EMQX と Azure の豊富なクラウドサービスアプリケーションの間のデータチャネルとして機能し、IoT データを Azure Blob Storage、Azure Stream Analytics、さらに Azure 仮想マシン上に展開されたさまざまなアプリケーションやサービスに統合できます。現在、EMQX は SASL/PLAIN 認証および Apache Kafka プロトコル互換のエンドポイントを介した Azure Event Hub 統合をサポートしています。

本ページでは、EMQX と Azure Event Hubs 間のデータ統合について包括的に紹介し、ルールと Sink の作成および検証手順を実践的に解説します。

## 動作概要

Azure Event Hubs とのデータ統合は、EMQX の標準機能として提供されており、ユーザーが MQTT データストリームを Azure Event Hubs とシームレスに連携し、IoT アプリケーション開発における豊富なサービスと機能を活用できるよう支援します。

![emqx-integration-azure](./assets/emqx-integration-azure.jpg)

EMQX はルールエンジンと Sink を介して MQTT データを Azure Event Hubs に転送します。処理の流れは以下の通りです。

1. **IoT デバイスがメッセージをパブリッシュ**：デバイスは特定のトピックを通じてテレメトリやステータスデータをパブリッシュし、ルールエンジンをトリガーします。  
2. **ルールエンジンがメッセージを処理**：組み込みのルールエンジンは、特定のソースからの MQTT メッセージをトピックマッチングに基づいて処理します。ルールエンジンは対応するルールにマッチしたメッセージを処理し、データフォーマットの変換、特定情報のフィルタリング、コンテキスト情報の付加などを行います。  
3. **Azure Event Hubs へのブリッジング**：ルールはメッセージを Azure Event Hubs に転送するアクションをトリガーし、データプロパティの設定、オーダーキーの指定、MQTT トピックと Azure Event Hubs ヘッダーのマッピングを容易に構成できます。これにより、データ統合におけるより豊かなコンテキスト情報と順序保証が提供され、柔軟な IoT データ処理が可能になります。

MQTT メッセージデータが Azure Event Hubs に書き込まれた後は、以下のような柔軟なアプリケーション開発が可能です。

- リアルタイムデータ処理と分析：強力な Azure Event Hubs のデータ処理・分析ツールとストリーミング機能を活用し、メッセージデータのリアルタイム処理・分析を行い、貴重な洞察や意思決定支援を得られます。  
- イベント駆動型機能：Azure のイベント処理をトリガーし、動的かつ柔軟な機能の起動と処理を実現します。  
- データの保存と共有：メッセージデータを Azure Event Hubs のストレージサービスに送信し、大量データの安全な保存・管理を行います。これにより、他の Azure サービスと連携してデータの共有や分析が可能となり、多様なビジネスニーズに対応できます。

## 特長とメリット

EMQX と Azure Event Hubs のデータ統合は、以下の機能と利点をビジネスにもたらします。

- **高性能な大量メッセージスループット**：EMQX は膨大な数の MQTT クライアント接続をサポートし、毎秒数百万件のメッセージを継続的に Azure Event Hubs に取り込みます。これにより、非常に低いメッセージ伝送および保存のレイテンシが実現され、Azure Event Hubs 上の保持時間設定によってメッセージ量の制御も可能です。  
- **柔軟なデータマッピング**：Azure Event Hubs の設定を通じて、MQTT トピックと Azure Event Hubs のイベントセンター間の柔軟なマッピングが可能です。また、MQTT ユーザープロパティを Azure Event Hubs ヘッダーにマッピングすることもサポートし、データ統合におけるより豊かなコンテキスト情報と順序保証を提供します。  
- **弾力的なスケーラビリティ対応**：EMQX と Azure Event Hubs の両方が弾力的なスケーラビリティをサポートし、アプリケーションの仕様に応じて拡張可能です。数 MB から数 TB に及ぶ IoT データサイズのスケールアップが容易に行えます。  
- **豊富なエコシステム**：標準 MQTT プロトコルを採用し、さまざまな主流 IoT 通信プロトコルをサポートする EMQX は、多種多様な IoT デバイスとの接続を実現します。さらに、Azure Event Hubs は Azure Functions、各種プログラミング言語 SDK、Kafka エコシステムのサポートを備え、デバイスからクラウドまでの IoT データアクセスと処理をシームレスに促進します。

これらの機能は統合能力と柔軟性を高め、ユーザーが大量の IoT デバイスデータを Azure と迅速に連携できるよう支援します。クラウドコンピューティングによるデータ分析とインテリジェンス機能をより便利に活用し、強力なデータ駆動型アプリケーションの構築を可能にします。

## はじめる前に

このセクションでは、EMQX ダッシュボードで Azure Event Hub データ統合を作成する前に必要な準備について説明します。

### 前提条件

- EMQX データ統合の[ルール](./rules.md)に関する知識  
- [データ統合](./data-bridges.md)に関する知識  

### Azure Event Hub のセットアップ

Azure Event Hub データ統合を利用するには、Azure アカウント上で Namespace と Event Hub をセットアップする必要があります。以下の公式ドキュメントへのリンクに詳細なセットアップ手順が記載されています。

- [クイックスタート: Azure ポータルを使ってイベントハブを作成する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-create)  
- [クイックスタート: Azure Event Hubs と Apache Kafka を使ってデータをストリームする](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-quickstart-kafka-enabled-event-hubs?tabs=connection-string)  
  - EMQX は「接続文字列」の手順に従って接続します。  
- [イベントハブの接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)  
- [Apache Kafka 用 Azure Event Hubs とは](https://learn.microsoft.com/en-us/azure/event-hubs/azure-event-hubs-kafka-overview)  

## コネクターの作成

Azure Event Hubs データ統合を作成するには、Azure Event Hubs Sink と Azure Event Hubs を接続するコネクターを作成する必要があります。

1. EMQX ダッシュボードにアクセスし、**Integrations** -> **Connectors** をクリックします。  
2. ページ右上の **Create** をクリックします。  
3. **Create Connector** ページで、コネクタータイプとして **Azure Event Hubs** を選択し、**Next** をクリックします。  
4. コネクターの名前と説明を入力します。名前は大文字・小文字の英数字の組み合わせにしてください。例：`my-azure-event-hubs`。  
5. 接続情報を設定します。  
   - **Bootstrap Host**：Namespace のホスト名を入力します。デフォルトポートは `9093` です。EMQX 6.1.5 以降は、IPv6 アドレスを角括弧で囲んで指定可能です（例：`[::1]:9093`）。  
   - **IP Family**：EMQX 6.1.5 以降で、Azure Event Hubs への接続に使用する IP アドレスファミリーを選択します。  
     - **Auto** (`auto`)：デフォルト。IP アドレスの場合はそのファミリーを使用し、ホスト名の場合は IPv4 を優先し、失敗時に IPv6 を試行します。  
     - **IPv4** (`ipv4`)：IPv4 のみで接続します。  
     - **IPv6** (`ipv6`)：IPv6 のみで接続します。  
   - **Connection String**：Namespace の共有アクセスポリシーの「Connection string - primary key」から取得した接続文字列を入力します。詳細は[イベントハブの接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)を参照してください。  
   - **Enable TLS**：Azure Event Hub への接続時は TLS がデフォルトで有効です。TLS 接続オプションの詳細は[外部リソースアクセスの TLS 有効化](../../guides/network/overview.md#enable-tls-encryption-for-accessing-external-resources)を参照してください。  
   - **Request Timeout**：Azure Event Hubs からの応答を待つ最大時間（秒）を指定します。デフォルトは `30` 秒です。タイムアウトを超えると EMQX は接続を古いものとみなし再接続します。この値が小さすぎると、Azure Event Hubs はリクエストを受け入れてもアック応答を遅延させる可能性があり、EMQX は再接続後にバッチを再送するため、重複メッセージや下流の過剰データ量が発生します。  
6. ページ下部の **Create** ボタンをクリックしてコネクター作成を完了します。

これで Azure Event Hubs がコネクター一覧（**Integration** -> **Connector**）に表示され、**Connection Status** が **Connected** となっているはずです。次に、ルールと Sink を作成して Azure Event Hubs にストリームするデータを指定します。

## Azure Event Hubs Sink を持つルールの作成

このセクションでは、Azure Event Hubs Sink を追加したルールの作成方法を説明します。

1. EMQX ダッシュボードで **Integration** -> **Rules** をクリックします。  
2. ページ右上の **Create** をクリックします。  
3. ルール ID に例として `my_rule` を入力します。  
4. **SQL Editor** に以下のステートメントを入力します。トピック `t/#` の MQTT メッセージを Azure Event Hubs に保存する例です。

   注意：独自の SQL 構文を指定する場合は、Sink が必要とするすべてのフィールドを `SELECT` 部分に含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. **+ Add Action** ボタンをクリックして、ルールでトリガーされるアクションを定義します。**Type of Action** ドロップダウンリストから `Azure Event Hubs` を選択し、EMQX がルールで処理したデータを Azure Event Hubs に送信するようにします。

   **Action** ドロップダウンは `Create Action` のままにしてください。既存の Azure Event Hubs アクションを選択することも可能です。本デモでは新しい Sink を作成し、ルールに追加します。

6. Sink の名前と説明を **Name** と **Description** テキストボックスに入力します。  
7. **Connector** ドロップダウンから先ほど作成した `my-azure-event-hubs` を選択します。隣のボタンから新しいコネクターを作成することも可能です。設定パラメータの詳細は[コネクターの作成](#コネクターの作成)を参照してください。  
8. Sink の情報を設定します。  
   - **Event Hub Name**：使用する Event Hub の名前を入力します。EMQX v5.7.2 以降、このフィールドは動的トピック設定もサポートします。詳細は[Kafka 動的トピックの設定](./data-bridge-kafka.md#configure-kafka-dynamic-topics)を参照してください。  
   - **Azure Event Hub Headers**：Azure Event Hub にパブリッシュされるメッセージに追加されるヘッダーのプレースホルダーを入力します。  
   - **Azure Event Hub Header value encode mode**：ヘッダーの値のエンコードモードを選択します。選択肢は `none` または `json` です。  
   - **Extra Azure Event Hub headers**：**Add** ボタンをクリックして、Azure Event Hubs ヘッダーの追加のキー・バリューを指定できます。  
   - **Message Key**：Event Hub のメッセージキーを入力します。プレーン文字列またはプレースホルダー（${var}）を含む文字列が使用可能です。  
   - **Message Value**：Event Hub のメッセージ値を入力します。プレーン文字列またはプレースホルダー（${var}）を含む文字列が使用可能です。  
   - **Partition Strategy**：プロデューサーがメッセージを Azure Event Hubs のパーティションに振り分ける方法を指定します。  
     - `random`：各メッセージに対してランダムにパーティションを選択します。  
     - `key_dispatch`：Azure Event Hubs メッセージキーをハッシュしてパーティション番号を決定します。  
   - **Partitions Limit**：プロデューサーがメッセージを送信可能な最大パーティション数を制限します。デフォルトは無効で、すべてのパーティションに送信可能です。  
9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリ Sink がメッセージ処理に失敗した場合にこれらのアクションがトリガーされます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。  
10. **詳細設定（任意）**：必要に応じて **sync** または **async** クエリモードを選択します。詳細は[Sink の機能](./data-bridges.md#features-of-sink)を参照してください。  
11. **Create** ボタンをクリックして Sink の設定を完了します。**Create Rule** ページの **Action Outputs** タブに新しい Sink が表示されます。  
12. **Create Rule** ページで設定内容を確認し、**Create** ボタンをクリックしてルールを生成します。作成したルールはルール一覧に表示されます。

これでルールの作成が完了し、**Rule** ページに新しいルールが表示されます。**Actions(Sink)** タブをクリックすると、新しい Azure Event Hubs Sink が確認できます。

また、**Integration** -> **Flow Designer** をクリックするとトポロジーを確認でき、トピック `t/#` のメッセージがルール `my_rule` によって解析され、Azure Event Hubs に送信・保存されている様子が見られます。

## ルールのテスト

Azure Event Hubs データ統合が期待通りに動作するかテストするために、[MQTTX](https://mqttx.app/) を使ってクライアントをシミュレートし、EMQX に MQTT メッセージをパブリッシュできます。

1. MQTTX を使ってトピック `t/1` にメッセージを送信します。

```bash
   mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Azure Event Hub" }'
```

2. **Rule** ページでルール名をクリックし、統計情報を確認します。Sink の稼働状況をチェックし、新しい送信メッセージが 1 件あることを確認してください。  
3. Kafka 互換のコンシューマーを使って、設定した Event Hub にメッセージが書き込まれているか確認します。Kafka CLI の使用方法は[Apache Kafka エコシステム向け Azure Event Hubs でのメッセージ送受信に Kafka CLI を使う](https://github.com/Azure/azure-event-hubs-for-kafka/tree/master/quickstart/kafka-cli)を参照してください。

## 高度な設定

このセクションでは、コネクターおよび Sink のパフォーマンス最適化のための高度なオプションについて説明します。該当オブジェクト作成時に **Advanced Settings** を展開して設定してください。

### コネクター設定

| 項目                             | 説明                                                         | 推奨値             |
| -------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation         | （プロデューサーのみ）有効にすると、クライアントがメタデータ取得リクエストを送信した際に Kafka トピックが存在しなければ自動作成を許可します。 | `Disabled`         |
| Connect Timeout                   | TCP 接続確立の最大待機時間（認証時間含む）                     | `5` 秒             |
| Start Timeout                     | 自動起動したリソースが正常状態になるまでの最大待機時間（秒）。これにより、Sink が接続先リソース（例：Confluent クラスター）が完全に稼働しデータ処理可能になるまで処理を進めません。 | `5` 秒             |
| Health Check Interval             | コネクターの稼働状態をチェックする間隔                         | `15` 秒            |
| Health Check Timeout              | Azure Event Hubs との接続に対する自動ヘルスチェックのタイムアウト時間 | `60` 秒            |
| Min Metadata Refresh Interval     | クライアントが Azure Event Hubs Kafka ブローカーおよびトピックのメタデータを更新する際の最短間隔。短すぎると Kafka サーバーの負荷が増加します。 | `3` 秒             |
| Metadata Request Timeout          | Kafka からメタデータを要求する際の最大待機時間                 | `5` 秒             |
| Socket Send / Receive Buffer Size | ネットワーク伝送性能を最適化するためのソケットバッファサイズ   | `1` MB             |
| No Delay                          | システムカーネルが TCP ソケットを即時送信するか遅延送信するかの設定。オンにすると即時送信され、オフの場合は最小送信データが少ないときに約 40 ミリ秒の遅延が発生します。 | `Enabled`          |
| TCP Keepalive                     | Kafka ブリッジ接続に対する TCP キープアライブ機能の有効化。<br>値はカンマ区切りの3つの数値で `Idle, Interval, Probes` の形式です。<br>Idle：接続がアイドル状態となってからキープアライブプローブを開始する秒数（Linux デフォルト 7200 秒）。<br>Interval：各キープアライブプローブ間の秒数（Linux デフォルト 75 秒）。<br>Probes：応答がない場合に接続切断と判断するまでの最大プローブ回数（Linux デフォルト 9 回）。<br>例：`240,30,5,` は 240 秒のアイドル後にプローブ開始、30 秒間隔で最大 5 回プローブを送信し応答なしなら接続切断と判断。 | `none`             |

### Azure Event Hubs プロデューサー Sink 設定

| 項目              | 説明                                                         | 推奨値             |
| ----------------- | ------------------------------------------------------------ | ------------------ |
| Max Batch Age     | プロデューサーバッファ内のメッセージが送信されずに保持される最大時間。すべてのメッセージがこの時間を超えるとバッチは破棄されます。切断中のバッファリングメッセージや接続喪失時のアック待ちメッセージも含みます。破棄されたメッセージは `dropped.expired` メトリクスにカウントされます。デフォルトの `infinity` はメッセージの期限切れを防ぎますが、バッファオーバーフローによる破棄は発生します。 | `infinity`         |
| Max Retries       | Azure Event Hubs がリトライ可能なエラー（例：パーティションリーダー変更）を返した際の最大リトライ回数。初回試行とリトライがすべて失敗するとバッチは破棄され、各メッセージは `failed` メトリクスにカウントされます。明示的なエラー応答のみリトライ回数に加算され、接続喪失による再送は加算されません。再送は `max_batch_age` によって制限されます。デフォルトの `infinity` は無制限リトライを許可します。 | `infinity`         |
| Reconnect Delay   | 接続喪失後にプロデューサーが Azure Event Hubs へ再接続を試みるまでの待機時間。切断中もメッセージはバッファに蓄積され、バッファ制限と `max_batch_age` の影響を受けます。デフォルトは `2` 秒です。 | `2` 秒             |
| Max Linger Time   | パーティションごとのプロデューサーがより大きなバッチを形成するためにメッセージを蓄積して待機する最大時間。すべてのバッファモードに適用されます。デフォルトの `0` は待機なしでメッセージレイテンシを最適化します。小さな遅延を許容できる場合は設定することで Azure Event Hubs へのリクエスト数を削減可能です。バッチが満杯になると待機は早期終了します。ディスクバッファリング時は、バッチ書き込み前に待機が発生するため、ディスク IOPS 削減のために最低 `5ms` の設定を推奨します。 | `0` ミリ秒        |
| Max Linger Bytes  | パーティションごとのプロデューサーがバッチ送信前に蓄積する最大バイト数 | `10` MB            |
