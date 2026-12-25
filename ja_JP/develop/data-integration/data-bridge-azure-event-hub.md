---
description: "Kafkaエンドポイントを介してMQTTペイロードをEvent Hubに送信し、そのレコードをKafkaクライアントで消費します。"
---

# MQTTメッセージをAzure Event Hubsに送信する

Kafkaエンドポイントを介してMQTTペイロードをEvent Hubに送信し、そのレコードをKafkaクライアントで消費します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントが必要です。
- Kafka対応のEvent Hubsネームスペース、Event Hub、および送信権限のある接続文字列を用意してください。テスト用の別の宛先とアクセス権限のある認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを想定しています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## Azure Event Hubのセットアップ

Azure Event Hubのデータ統合を使用するには、AzureアカウントでネームスペースとEvent Hubをセットアップする必要があります。以下の公式ドキュメントリンクにセットアップ方法の詳細があります。

- [クイックスタート：Azureポータルを使用してEvent Hubを作成する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-create)
- [クイックスタート：Azure Event HubsとApache Kafkaでデータをストリームする](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-quickstart-kafka-enabled-event-hubs?tabs=connection-string)
  - EMQXが接続に使用するため、「接続文字列」の手順に従ってください。
- [Event Hubsの接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)
- [Azure Event Hubs for Apache Kafkaとは](https://learn.microsoft.com/en-us/azure/event-hubs/azure-event-hubs-kafka-overview)

## コネクターの作成

Azure Event Hubsデータ統合を作成するには、Azure Event HubsシンクをAzure Event Hubsに接続するコネクターを作成する必要があります。

1. EMQXダッシュボードで **Integrations** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで、コネクタータイプとして **Azure Event Hubs** を選択し、**Next** をクリックします。
4. コネクターの名前と説明を入力します。名前は大文字・小文字の英数字の組み合わせにしてください。例：`my-azure-event-hubs`
5. 接続情報を設定します。
   - **Bootstrap Host**: ネームスペースのホスト名を入力します。デフォルトポートは`9093`です。EMQX 6.3.3以降、コネクターはIPv6専用のブローカーのホスト名やIPv6アドレスを広告するブローカーをサポートします。IPv6リテラルを`bootstrap_hosts`に指定する場合は、角括弧で囲みます（例：`[2001:db8::5]:9093`）。
   - **IP Family** (`socket_opts.ip_family`): EMQX 6.3.3以降で利用可能です。
     - **Auto** (`auto`, デフォルト): IPアドレスの場合はそのアドレスファミリーを使用。ホスト名の場合はIPv4を試み、失敗したらIPv6にフォールバックします。
     - **IPv4** (`ipv4`): IPv4のみで接続します。
     - **IPv6** (`ipv6`): IPv6のみで接続します。
   - **Connection String**: ネームスペースの共有アクセスポリシーの「接続文字列 - プライマリキー」を入力します。詳細は[Event Hubsの接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)を参照してください。
   - **Enable TLS**: Azure Event Hubへの接続時はTLSがデフォルトで有効です。TLS接続オプションの詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。
   - **Request Timeout**: Azure Event Hubsからの応答を待つ最大時間（秒）を指定します。デフォルトは`30`秒です。タイムアウトを超えるとEMQXは接続を古いものとみなし再接続します。この値が小さすぎると、Azure Event Hubsがプロデュース要求を受け入れても応答を遅延させる場合があり、再接続後に同じバッチを再送して重複メッセージや過剰な下流データ量が発生する可能性があります。
6. **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックします。

これでAzure Event Hubsがコネクターリスト（**Integration** -> **Connector**）に表示され、**Connection Status** が **Connected** になっているはずです。次に、Azure Event Hubsにストリームするデータを指定するルールとシンクを作成します。

## Azure Event Hubsシンク付きルールの作成

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. 例として、ルールIDに `my_rule` を入力します。

4. MQTTメッセージをトピック `t/#` でAzure Event Hubsに保存したい場合、**SQL Editor** に以下のステートメントを入力します。

   注意：独自のSQL構文を指定する場合は、シンクが必要とするすべてのフィールドを`SELECT`句に含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. **+ Add Action** ボタンをクリックしてルールでトリガーされるアクションを定義します。**Type of Action** のドロップダウンリストから `Azure Event Hubs` を選択すると、EMQXはルールで処理したデータをAzure Event Hubsに送信します。

   **Action** のドロップダウンは `Create Action` のままにしてください。既存のAzure Event Hubsアクションを選択することも可能です。この例では新しいシンクを作成してルールに追加します。

6. シンクの名前と説明を **Name** と **Description** に入力します。

7. **Connector** のドロップダウンから先ほど作成した `my-azure-event-hubs` を選択します。隣のボタンをクリックして新しいコネクターを作成することも可能です。設定パラメーターの詳細は[コネクターの作成](#コネクターの作成)を参照してください。

8. シンク情報を設定します。
   - **Event Hub Name**: 使用するEvent Hubの名前を入力します。EMQX v5.7.2以降、このフィールドは動的トピック設定もサポートしています。詳細は[Kafka動的トピックの設定](data-bridge-kafka-reference.md#configure-kafka-dynamic-topics)を参照してください。
   - **Azure Event Hub Headers**: Azure Event Hubにパブリッシュする際にメッセージに追加されるヘッダーのプレースホルダーを入力します。
   - **Azure Event Hub Header value encode mode**: ヘッダーの値のエンコードモードを選択します。`none` または `json` が選択可能です。
   - **Extra Azure Event Hub headers**: **Add** をクリックしてAzure Event Hubsのヘッダーに追加のキー・バリューを設定できます。
   - **Message Key**: Event Hubのメッセージキー。プレーン文字列またはプレースホルダー（${var}）を含む文字列を入力します。
   - **Message Value**: この例では `${payload}` を入力します。
   - **Partition Strategy**: プロデューサーがメッセージをAzure Event Hubsのパーティションに振り分ける方法を指定します。
     - `random`: 各メッセージをランダムにパーティションに割り当てます。
     - `key_dispatch`: Event Hubsメッセージキーのハッシュ値でパーティション番号を決定します。
   - **Partitions Limit**: プロデューサーがメッセージを送信できる最大パーティション数を制限します。デフォルトは無効で、すべてのパーティションに送信可能です。

9. **フォールバックアクション（任意）**: メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリシンクがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

10. **高度な設定（任意）**: 必要に応じて同期（sync）または非同期（async）クエリモードを選択します。詳細は[同期および非同期リクエスト](delivery.md#synchronous-and-asynchronous-requests)を参照してください。

11. **Create** ボタンをクリックしてシンクの設定を完了します。**Create Rule** ページに戻ると、新しいシンクが **Action Outputs** タブに表示されます。

12. **Create Rule** ページで設定内容を確認し、**Create** をクリックしてルールを生成します。作成したルールはルール一覧に表示されます。

## 配信の検証

1. パブリッシュ前にEvent Hub用のKafkaコンシューマーを起動します。ブートストラップアドレスを `<namespace>.servicebus.windows.net:9093`、TLS、SASL/PLAIN、ユーザー名を `$ConnectionString`、リッスン権限のある接続文字列で設定してください。送信用の認証情報だけではコンシューマーは動作しません。[Microsoft Kafka CLIの例](https://github.com/Azure/azure-event-hubs-for-kafka/tree/master/quickstart/kafka-cli)を参考にクライアントプロパティファイルを作成してください。

2. Kafkaインストール環境で以下を実行します（ブートストラップアドレスとEvent Hub名は置き換えてください）：

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server '<namespace>.servicebus.windows.net:9093' --consumer.config client.properties --topic '<event-hub-name>'
   ```

3. MQTTクライアントのマシンで別のターミナルを開き、以下をパブリッシュします：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-hubs-001","temperature":25.6}'
   ```

   Kafkaコンシューマーで `event-hubs-001` を受信できることを確認してください。

## 高度な設定

### コネクター設定

| フィールド                        | 説明                                                         | 推奨値             |
| -------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation         | （プロデューサーのみ）有効にすると、クライアントがメタデータ取得要求を送信した際にKafkaトピックが存在しなければ自動作成を許可します。 | `Disabled`         |
| Connect Timeout                   | TCP接続確立の最大待機時間（認証時間含む）                     | `5` 秒             |
| Start Timeout                     | コネクターが自動起動したリソースの正常状態到達を待つ最大秒数。Sinkが接続先リソース（例：Confluentクラスター）が完全に稼働しデータ処理可能になるまで操作を開始しないようにします。 | `5` 秒             |
| Min Metadata Refresh Interval     | クライアントがAzure Event Hubs Kafkaブローカーとトピックのメタデータを更新する最小間隔。短すぎるとKafkaサーバーの負荷が増加します。 | `3` 秒             |
| Metadata Request Timeout          | Kafkaからメタデータを要求する際の最大待機時間                 | `5` 秒             |
| Socket Send / Receive Buffer Size | ネットワーク送受信のパフォーマンス最適化のためのソケットバッファサイズ | `1` MB             |
| No Delay                          | TCPソケットの送信を即時に行うか遅延させるかを選択。オンにすると即時送信。オフの場合、送信内容が少ないと最大40ミリ秒の遅延が発生することがあります。 | `Enabled`          |
| TCP Keepalive                     | Kafkaブリッジ接続のTCPキープアライブを有効にし、長時間の非通信による接続切断を防止します。値は`Idle, Interval, Probes`の3つの数値のカンマ区切りで指定します。<br />Idle: 接続がアイドル状態となってからキープアライブプローブを送信するまでの秒数（Linuxデフォルト7200秒）<br />Interval: キープアライブプローブの送信間隔（Linuxデフォルト75秒）<br />Probes: 応答なしと判断するまでの最大プローブ数（Linuxデフォルト9回）<br />例：`240,30,5,`は240秒アイドル後にプローブ開始、30秒間隔で最大5回送信し応答なしなら切断と判断します。 | `none`             |

### Azure Event Hubsプロデューサーシンク設定

| フィールド              | 説明                                                         | 推奨値             |
| ----------------------- | ------------------------------------------------------------ | ------------------ |
| Max Batch Age           | メッセージがプロデューサーバッファ内に保持される最大時間。超過したバッチは破棄されます。切断中のバッファリングや接続喪失時の未アックメッセージも対象。破棄されたメッセージは`dropped.expired`メトリクスにカウントされます。デフォルトの`infinity`は期限切れなし。バッファオーバーフローによる破棄は別途発生します。 | `infinity`         |
| Max Retries             | Azure Event Hubsがリトライ可能なエラーを返した場合の最大リトライ回数。初回と全リトライが失敗するとバッチは破棄され、各メッセージは`failed`メトリクスにカウント。明示的なAzure Event Hubsのエラー応答のみリトライ回数に加算。接続喪失による再送は加算されず、`max_batch_age`で制限されます。デフォルトは無制限（`infinity`）。 | `infinity`         |
| Reconnect Delay         | 接続喪失後にプロデューサーが再接続を試みるまでの待機時間。切断中もメッセージはバッファに蓄積され、バッファ制限と`max_batch_age`の影響を受けます。デフォルトは`2`秒。 | `2` 秒             |
| Max Linger Time         | パーティションごとのプロデューサーがより大きなバッチを作るためにメッセージを待機する最大時間。すべてのバッファモードに適用。デフォルト`0`は待機なしでレイテンシ最適化。少しの遅延を許容するとAzure Event Hubsへのリクエスト数を減らせます。バッチが満杯になると早期に送信されます。ディスクバッファリング時はバッチ書き込み前に待機するため、ディスクIOPS削減には最低`5ms`の設定が推奨されます。 | `0` ミリ秒        |
| Max Linger Bytes        | パーティションごとのプロデューサーがバッチ送信前に蓄積する最大バイト数。 | `10` MB            |

プロデューサーバッファ、アック、パーティション制御の詳細は[Kafka統合設定](data-bridge-kafka-reference.md)を参照してください。

## レコードが届かない場合

ルールのマッチ数と失敗数を確認し、次にアクションの状態とエラー詳細を確認してください。ルールがマッチしない場合はMQTTトピックがSQLフィルターと異なっている可能性があります。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーをチェックしてください。原因を修正後、新しいテストIDでパブリッシュし、azure-event-hubsで確認してください。Connectedステータスだけでは配信成功を保証しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとこのテストでのみ使用したコネクターを削除してください。共有の宛先や認証情報は他のアプリケーションで使用されている可能性があるため削除しないでください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除しない限り課金が継続されます。

## 配信および障害時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を参照してください。MQTTパブリッシュ成功は宛先の受理やアプリケーションによる消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をそれぞれの境界で考慮してください。
