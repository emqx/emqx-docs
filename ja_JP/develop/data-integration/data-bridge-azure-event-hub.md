---
description: "Kafkaエンドポイントを介してMQTTペイロードをEvent Hubに送信し、Kafkaクライアントでレコードを消費します。"
---

# MQTTメッセージをAzure Event Hubsに送信する

Kafkaエンドポイントを介してMQTTペイロードをEvent Hubに送信し、Kafkaクライアントでレコードを消費します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントが必要です。
- Kafka対応のEvent Hubsネームスペース、Event Hub、および送信権限のある接続文字列を準備してください。テスト用に別の宛先とアクセス権限のある認証情報を用意してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーアドレス、TLS設定、認証情報を指定してください。

## Azure Event Hubのセットアップ

Azure Event Hubのデータ統合を使用するには、AzureアカウントでネームスペースとEvent Hubを設定する必要があります。以下の公式ドキュメントでセットアップ方法の詳細を確認できます。

- [クイックスタート：Azureポータルを使用してEvent Hubを作成する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-create)
- [クイックスタート：Azure Event HubsとApache Kafkaでデータをストリームする](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-quickstart-kafka-enabled-event-hubs?tabs=connection-string)
  - EMQXは接続に「接続文字列」を使用するため、「Connection String」の手順に従ってください。
- [Event Hubsの接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)
- [Apache Kafka向けAzure Event Hubsとは](https://learn.microsoft.com/en-us/azure/event-hubs/azure-event-hubs-kafka-overview)

## コネクターの作成

Azure Event Hubsデータ統合を作成するには、Azure Event HubsシンクとAzure Event Hubsを接続するコネクターを作成します。

1. EMQXダッシュボードで **Integrations** -> **Connectors** を開きます。
2. 画面右上の **Create** をクリックします。
3. **Create Connector** ページで、コネクタータイプとして **Azure Event Hubs** を選択し、**Next** をクリックします。
4. コネクターの名前と説明を入力します。名前は英数字の組み合わせで、例として `my-azure-event-hubs` を推奨します。
5. 接続情報を設定します。
   - **Bootstrap Host**：ネームスペースのホスト名を入力します。デフォルトポートは`9093`です。EMQX 6.3.3以降、IPv6のみのブローカーやIPv6アドレスを広告するブローカーをサポートしています。`bootstrap_hosts` に IPv6 リテラルを指定する場合は角括弧で囲みます（例：`[2001:db8::5]:9093`）。
   - **IP Family** (`socket_opts.ip_family`)：EMQX 6.3.3以降で利用可能です。
     - **Auto** (`auto`, デフォルト)：IPアドレスの場合はそのアドレスファミリーを使用。ホスト名の場合はIPv4を優先し、失敗したらIPv6にフォールバックします。
     - **IPv4** (`ipv4`)：IPv4のみで接続します。
     - **IPv6** (`ipv6`)：IPv6のみで接続します。
   - **Connection String**：ネームスペースの共有アクセスポリシーの「Connection string - primary key」にある接続文字列を入力します。詳細は[Event Hubsの接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)を参照してください。
   - **Enable TLS**：Azure Event Hubへの接続時はTLSがデフォルトで有効です。詳細は[TLS for External Resource Access](../../guides/network/overview.md#外部リソースアクセス向けtls)を参照してください。
   - **Request Timeout**：Azure Event Hubsからの応答を待つ最大時間（秒）を指定します。デフォルトは`30`秒です。タイムアウトを超えると接続が古くなったと判断し再接続します。値が小さすぎると、Azure Event Hubsはリクエストを受け入れてもアックを遅延させる場合があり、EMQXは再接続後にバッチを再送するため重複メッセージや過剰な下流データ量が発生します。
6. **Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックします。

これでAzure Event Hubsがコネクター一覧（**Integration** -> **Connector**）に表示され、**Connection Status** が **Connected** となっているはずです。次に、ルールとシンクを作成してAzure Event Hubsにストリームするデータを指定します。

## Azure Event Hubsシンクを使ったルールの作成

1. EMQXダッシュボードで **Integration** -> **Rules** を開きます。

2. 画面右上の **Create** をクリックします。

3. ルールIDに例として `my_rule` を入力します。

4. MQTTメッセージのトピック`t/#`をAzure Event Hubsに保存したい場合、**SQL Editor**に以下のステートメントを入力します。

   注意：独自のSQL構文を指定する場合は、シンクが必要とするすべてのフィールドが`SELECT`句に含まれていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. **+ Add Action** ボタンをクリックし、ルールでトリガーされるアクションを定義します。**Type of Action**のドロップダウンリストから `Azure Event Hubs` を選択し、EMQXがルールで処理したデータをAzure Event Hubsに送信するようにします。

   **Action**のドロップダウンは `Create Action` のままにします。既存のAzure Event Hubsアクションを選択することも可能です。この例では新しいシンクを作成してルールに追加します。

6. シンクの名前と説明を**Name**および**Description**に入力します。

7. **Connector**のドロップダウンから先ほど作成した `my-azure-event-hubs` を選択します。隣のボタンから新規コネクター作成も可能です。設定パラメーターは[コネクターの作成](#コネクターの作成)を参照してください。

8. シンク情報を設定します。
   - **Event Hub Name**：使用するEvent Hubの名前を入力します。EMQX v5.7.2以降、このフィールドは動的トピック設定にも対応しています。詳細は[Kafkaの動的トピック設定](data-bridge-kafka-reference.md#kafka動的トピックの設定)を参照してください。
   - **Azure Event Hub Headers**：Azure Event Hubにパブリッシュされるメッセージに追加されるヘッダーのプレースホルダーを入力します。
   - **Azure Event Hub Header value encode mode**：ヘッダーの値のエンコードモードを選択します。`none`または`json`が選択可能です。
   - **Extra Azure Event Hub headers**：**Add**をクリックして追加のキー・バリュー形式のヘッダーを指定できます。
   - **Message Key**：Event Hubのメッセージキー。プレーン文字列またはプレースホルダー（${var}）を含む文字列を入力します。
   - **Message Value**：この例では`${payload}`を入力します。
   - **Partition Strategy**：プロデューサーがAzure Event Hubsのパーティションにメッセージを割り振る方法を指定します。
     - `random`：メッセージごとにランダムにパーティションを選択します。
     - `key_dispatch`：メッセージキーのハッシュ値でパーティション番号を決定します。
   - **Partitions Limit**：プロデューサーが送信可能な最大パーティション数を制限します。デフォルトは無効で、すべてのパーティションに送信可能です。

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。詳細は[フォールバックアクション](delivery.md#フォールバックアクション)を参照してください。

10. **詳細設定（任意）**：必要に応じて同期（sync）または非同期（async）クエリモードを選択します。詳細は[同期および非同期リクエスト](delivery.md#同期および非同期リクエスト)を参照してください。

11. **Create** ボタンをクリックしてシンク設定を完了します。**Create Rule**ページの**Action Outputs**タブに新しいシンクが表示されます。

12. **Create Rule**ページで設定内容を確認し、**Create**をクリックしてルールを作成します。作成したルールはルール一覧に表示されます。

## 配信の検証

1. パブリッシュ前にEvent Hub用のKafkaコンシューマーを起動します。ブートストラップアドレスを`<namespace>.servicebus.windows.net:9093`、TLS、SASL/PLAIN、ユーザー名を`$ConnectionString`、リッスン権限のある接続文字列で設定してください。プロデューサーの送信用認証情報はコンシューマーには不十分です。MicrosoftのKafka CLI例(https://github.com/Azure/azure-event-hubs-for-kafka/tree/master/quickstart/kafka-cli)を参考にクライアントプロパティファイルを作成してください。

2. Kafkaインストール環境で以下を実行します（ブートストラップアドレスとEvent Hub名は置き換えてください）。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server '<namespace>.servicebus.windows.net:9093' --consumer.config client.properties --topic '<event-hub-name>'
   ```

3. MQTTクライアントマシンの別ターミナルで以下をパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-hubs-001","temperature":25.6}'
   ```

   Kafkaコンシューマーが`event-hubs-001`を受信することを確認してください。

## 詳細設定

### コネクター設定

| フィールド                       | 説明                                                         | 推奨値             |
| -------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation         | （プロデューサーのみ）クライアントがメタデータフェッチ要求時に存在しないKafkaトピックを自動作成できるようにするかどうか。 | `Disabled`         |
| Connect Timeout                   | TCP接続確立の最大待機時間（認証時間含む）。                   | `5` 秒             |
| Start Timeout                     | 自動起動したリソースが正常状態になるまで待つ最大秒数。Sinkが接続先リソース（例：Confluentクラスター）の準備完了を確認してから処理を進めるための設定。 | `5` 秒             |
| Min Metadata Refresh Interval     | Azure Event Hubs Kafkaブローカーおよびトピックのメタデータ更新の最小間隔。短すぎるとKafkaサーバーへの負荷が増加する可能性あり。 | `3` 秒             |
| Metadata Request Timeout          | Kafkaからメタデータを要求する際の最大待機時間。               | `5` 秒             |
| Socket Send / Receive Buffer Size | ネットワーク送受信のパフォーマンス最適化のためのソケットバッファサイズ。 | `1` MB             |
| No Delay                          | TCPソケットを即時送信するか遅延送信するかの設定。オンで即時送信。デフォルトは40ミリ秒の遅延あり。 | `Enabled`          |
| TCP Keepalive | Kafka ブリッジの接続が長時間のアイドル状態で切断されるのを防ぐため、TCP キープアライブを有効にします。`Idle, Interval, Probes` の順に 3 つの数値をカンマで区切って指定します。<br />**Idle**：最初のプローブを送信するまでのアイドル時間（秒）。Linux のデフォルトは 7200 秒です。<br />**Interval**：プローブの送信間隔（秒）。Linux のデフォルトは 75 秒です。<br />**Probes**：応答がない場合に接続が切れたと判断するまでの最大送信回数。Linux のデフォルトは 9 回です。<br />たとえば、`240,30,5` と指定すると、アイドル状態が 240 秒続いた時点で最初のプローブを送信し、その後は 30 秒間隔で送信します。5 回連続で応答がなければ、接続が切れたと判断します。 | `none` |

### Azure Event Hubsプロデューサーシンク設定

| フィールド           | 説明                                                         | 推奨値             |
| -------------------- | ------------------------------------------------------------ | ------------------ |
| Max Batch Age        | プロデューサーバッファ内のメッセージが送信されずに保持される最大時間。すべてのメッセージが超過した場合にバッチを破棄。切断中のバッファリングやアック待ちメッセージも含む。破棄されたメッセージは`dropped.expired`メトリクスにカウント。デフォルトの`infinity`は期限切れなし。バッファオーバーフロー時は破棄される可能性あり。 | `infinity`         |
| Max Retries          | Azure Event Hubsがリトライ可能なエラー（例：パーティションリーダー変更）を返した場合の最大リトライ回数。全リトライ失敗時はバッチ破棄し`failed`メトリクスにカウント。明示的なエラー応答のみリトライ回数に加算。接続喪失による再送は加算されず`max_batch_age`で制限。デフォルトは無制限。 | `infinity`         |
| Reconnect Delay      | 接続喪失後にプロデューサーが再接続を試みるまでの遅延時間。切断中もメッセージはバッファに蓄積される（バッファ制限と`max_batch_age`の範囲内）。デフォルトは`2`秒。 | `2` 秒             |
| Max Linger Time      | パーティションごとのプロデューサーがバッチを大きくするために待機する最大時間。すべてのバッファモードに適用。デフォルト`0`は待機なしでレイテンシ最適化。多少の遅延許容でリクエスト数削減可能。バッチが満杯になると早期終了。ディスクバッファリング時は書き込み前の待機時間。ディスクIO削減には最低`5ms`推奨。 | `0` ミリ秒         |
| Max Linger Bytes     | パーティションごとのプロデューサーがバッチ送信前に蓄積する最大バイト数。 | `10` MB            |

プロデューサーバッファ、アック、パーティション制御の詳細は[Kafka統合設定](data-bridge-kafka-reference.md)を参照してください。

## レコードが届かない場合

ルールのマッチ数と失敗数を確認し、アクションのステータスとエラー詳細を確認してください。マッチしない場合はMQTTトピックとSQLフィルターの不一致が多いです。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDをパブリッシュし、azure-event-hubsで確認してください。Connectedステータスだけでは配信保証にはなりません。

## クリーンアップ

まずテストルールを無効化し、次にそのアクションとテスト専用のコネクターを削除してください。共有の宛先や認証情報は他のアプリケーションで使われている場合があるため削除しないでください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除するまで課金が継続します。

## 配信および障害時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTパブリッシュ成功は宛先の受理やアプリケーションによる消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をそれぞれの境界で考慮してください。
