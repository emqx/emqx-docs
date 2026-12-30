---
description: "Kafka エンドポイント経由で MQTT ペイロードを Event Hub に送信し、Kafka クライアントでレコードをコンシュームします。"
---

# MQTT メッセージを Azure Event Hubs に送信する

Kafka エンドポイント経由で MQTT ペイロードを Event Hub に送信し、Kafka クライアントでレコードをコンシュームします。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中の EMQX Enterprise と、コネクター、ルール、およびアクション（Sink）を作成できるダッシュボードアカウント。
- Kafka をサポートする Event Hubs ネームスペース、Event Hub、送信権限を持つ接続文字列を準備します。専用のテスト用システムとそのアクセス権限を持つ認証情報を使用してください。
- この統合が稼働するすべての EMQX ノードからの接続を許可します。コネクターの `127.0.0.1` はその EMQX ノードまたはコンテナ自身を指します。別々のコンテナでは共有ネットワークとサービス名を使用し、ホスト上のサービスにはコンテナからアクセス可能なアドレスを使用してください。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドは、そのマシンから EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。異なる場合はリスナーのアドレス、TLS 設定、認証情報を指定します。

<a id="set-up-azure-event-hub"></a>

## Azure Event Hub を設定する

Azure Event Hub データ統合を使用するには、Azure アカウントにネームスペースと Event Hub を設定する必要があります。設定方法の詳細は以下の公式ドキュメントを参照してください。

- [クイックスタート: Azure ポータルを使用してイベントハブを作成する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-create)
- [クイックスタート: Azure Event Hubs と Apache Kafka でデータをストリーミングする](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-quickstart-kafka-enabled-event-hubs?tabs=connection-string)
  - EMQX は接続時に接続文字列を使用するため、「Connection String」の手順に従ってください。
- [Event Hubs 接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)
- [Apache Kafka 用 Azure Event Hubs とは](https://learn.microsoft.com/en-us/azure/event-hubs/azure-event-hubs-kafka-overview)

<a id="create-a-connector"></a>

## コネクターを作成する

Azure Event Hubs データ統合を作成するには、Azure Event Hubs Sink と Azure Event Hubs を接続するコネクターを作成します。

1. EMQX ダッシュボードで **Integrations** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページでコネクタータイプに **Azure Event Hubs** を選択し、**Next** をクリックします。
4. コネクターの名前と説明を入力します。名前は英大文字・小文字と数字の組み合わせにします。例：`my-azure-event-hubs`。
5. 接続情報を設定します。
   - **Bootstrap Host**: ネームスペースのホスト名を入力します。デフォルトのポートは `9093` です。EMQX 6.3.3 以降、コネクターは IPv6 のみに解決されるブローカーのホスト名と IPv6 アドレスをアドバタイズするブローカーをサポートします。`bootstrap_hosts` に IPv6 アドレスを直接入力する場合は、`[2001:db8::5]:9093` のように角括弧で囲んでください。
   - **IP Family**（`socket_opts.ip_family`）: EMQX 6.3.3 以降で利用できます。
     - **Auto**（`auto`、デフォルト）: IP アドレスを入力した場合はそのアドレスファミリーを使用します。ホスト名の場合は IPv4 を先に試し、接続に失敗したら IPv6 にフォールバックします。
     - **IPv4**（`ipv4`）: IPv4 のみで接続します。
     - **IPv6**（`ipv6`）: IPv6 のみで接続します。
   - **Connection String**: ネームスペースの共有アクセスポリシーにある「Connection string - primary key」で確認できる接続文字列を入力します。詳細は [Event Hubs 接続文字列を取得する](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)を参照してください。
   - **Enable TLS**: Azure Event Hub への接続時、TLS はデフォルトで有効です。TLS の接続オプションについては[外部リソースへのアクセス用 TLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。
   - **Request Timeout**: 保留中のリクエストに対する Azure Event Hubs からの応答を EMQX が待機する時間を指定します。デフォルトは `30` 秒です。タイムアウトすると、EMQX は接続が無効になったと判断して接続を再確立します。この値が小さすぎると、Azure Event Hubs がプロデュースリクエストを受け付けても、確認応答が遅れる場合があります。再接続後に EMQX が受け付け済みのバッチを再送し、メッセージの重複や下流のデータ量の増加につながる可能性があります。
6. **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックします。

Azure Event Hubs がコネクター一覧（**Integration** -> **Connector**）に表示され、**Connection Status** が **Connected** になります。次に、Azure Event Hubs にストリーミングするデータを指定するためのルールと Sink を作成します。

<a id="create-a-rule-with-azure-event-hubs-sink"></a>

## Azure Event Hubs Sink を使用するルールを作成する

1. EMQX ダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID に `my_rule` などを入力します。

4. トピック `t/#` の MQTT メッセージを Azure Event Hubs に保存したい場合は、**SQL Editor** に以下の文を入力します。

   注: 独自の SQL 構文を指定する場合は、Sink に必要なすべてのフィールドが `SELECT` 句に含まれていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. **+ Add Action** ボタンをクリックして、ルールによってトリガーされるアクションを定義します。EMQX がルールで処理したデータを Azure Event Hubs に送信するように、**Type of Action** ドロップダウンリストから `Azure Event Hubs` を選択します。

   **Action** ドロップダウンリストの値は `Create Action` のままにするか、作成済みの Azure Event Hubs アクションを選択できます。この例では新しい Sink を作成してルールに追加します。

6. **Name** と **Description** のテキストボックスに Sink の名前と説明を入力します。

7. **Connector** ドロップダウンリストから先ほど作成した `my-azure-event-hubs` を選択します。ドロップダウンリストの横にあるボタンをクリックして新しいコネクターを作成することもできます。設定パラメーターについては[コネクターを作成する](#create-a-connector)を参照してください。

8. Sink の情報を設定します。
   - **Event Hub Name**: 使用する Event Hub の名前を入力します。EMQX v5.7.2 以降、このフィールドは動的トピックの設定にも対応しています。詳細は [Kafka の動的トピックを設定する](data-bridge-kafka-reference.md#configure-kafka-dynamic-topics)を参照してください。
   - **Azure Event Hub Headers**: Azure Event Hub にパブリッシュする際にメッセージに追加するヘッダーとして使用するプレースホルダーを入力します。
   - **Azure Event Hub Header value encode mode**: ヘッダー値のエンコードモードを選択します。`none` または `json` を指定できます。
   - **Extra Azure Event Hub headers**: **Add** をクリックして Azure Event Hubs のヘッダーのキー・値ペアを追加できます。
   - **Message Key**: Event Hub メッセージのキー。固定文字列またはプレースホルダー（${var}）を含む文字列を入力します。
   - **Message Value**: この例では `${payload}` を入力します。
   - **Partition Strategy**: プロデューサーが Azure Event Hubs のパーティションにメッセージを振り分ける方法を指定します。
     - `random`: メッセージごとにパーティションをランダムに選択します。
     - `key_dispatch`: Azure Event Hubs のメッセージキーをハッシュ化してパーティション番号を決定します。
   - **Partitions Limit**: プロデューサーがメッセージを送信できる最大パーティション数を制限します。デフォルトでは無効で、すべてのパーティションに送信できます。

9. **Fallback Actions（オプション）**: メッセージ配信に失敗した場合の信頼性を向上させるため、1 つ以上のフォールバックアクションを定義できます。プライマリ Sink がメッセージの処理に失敗した場合に、これらのアクションがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

10. **Advanced settings（オプション）**: 必要に応じて **sync** または **async** のクエリモードを選択します。詳細は[同期および非同期リクエスト](delivery.md#synchronous-and-asynchronous-requests)を参照してください。

11. **Create** ボタンをクリックして Sink の設定を完了します。**Create Rule** ページに戻ると、**Action Outputs** タブに新しい Sink が表示されます。

12. **Create Rule** ページで設定情報を確認し、**Create** ボタンをクリックしてルールを作成します。作成されたルールがルール一覧に表示されます。

<a id="verify-delivery"></a>

## 配信を検証する

1. パブリッシュする前に Event Hub 用の Kafka コンシューマーを起動します。ブートストラップアドレスを `<namespace>.servicebus.windows.net:9093` に設定し、TLS、SASL/PLAIN、ユーザー名 `$ConnectionString`、Listen 権限を持つ接続文字列を設定します。プロデューサーの送信専用認証情報ではコンシューマーに必要な権限が不足します。[Microsoft の Kafka CLI の例](https://github.com/Azure/azure-event-hubs-for-kafka/tree/master/quickstart/kafka-cli)を使用してクライアントプロパティファイルを作成します。

2. ブートストラップアドレスと Event Hub 名を置き換え、Kafka のインストール先で次を実行します。

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server '<namespace>.servicebus.windows.net:9093' --consumer.config client.properties --topic '<event-hub-name>'
   ```

3. MQTT クライアントマシンの別のターミナルでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-hubs-001","temperature":25.6}'
   ```

   Kafka コンシューマーが `event-hubs-001` を受信することを確認します。

<a id="advanced-configuration"></a>

## 詳細設定

<a id="connector-configuration"></a>

### コネクターの設定

| フィールド | 説明 | 推奨値 |
| --------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation | （Producer のみ）有効にすると、クライアントがメタデータ取得リクエストを送信したときに Kafka トピックが存在しない場合、EMQX はトピックの自動作成を許可します。 | `Disabled` |
| Connect Timeout | TCP 接続確立までの最大待機時間。認証が有効な場合はその時間も含みます。 | `5` 秒 |
| Start Timeout | リソースの作成リクエストに応答する前に、自動起動されたリソースが正常な状態に達するまでコネクターが待機する最大時間（秒）。Confluent クラスターなどの接続済みリソースが正常に稼働し、データ処理の準備ができていることを確認してから Sink が処理を続行できるようにします。 | `5` 秒 |
| Min Metadata Refresh Interval | Azure Event Hubs の Kafka ブローカーとトピックのメタデータを更新する前に、クライアントが待機する最小時間間隔。この値が小さすぎると Kafka サーバーの負荷が不要に増加する場合があります。 | `3` 秒 |
| Metadata Request Timeout | ブリッジが Kafka にメタデータを要求する際の最大待機時間。 | `5` 秒 |
| Socket Send / Receive Buffer Size | ネットワーク送信パフォーマンスを最適化するためのソケットバッファのサイズ。 | `1` MB |
| No Delay | システムカーネルの TCP ソケット送信を直ちに行うか、遅延させるかを選択します。トグルスイッチをオンにすると「No Delay」が有効になり、即時送信が可能になります。無効の場合は、送信内容が少量のときに遅延が発生する場合があります（デフォルトでは 40 ミリ秒）。 | `Enabled` |
| TCP Keepalive | Kafka ブリッジ接続の TCP Keepalive 機構を有効にして接続の有効性を維持し、長時間の無通信による接続の中断を防ぎます。値は `Idle, Interval, Probes` の形式で 3 つの数値をカンマ区切りで指定します。<br />Idle: サーバーが Keepalive プローブを開始するまでの接続のアイドル時間（秒）。Linux でのデフォルトは 7200 秒です。<br />Interval: TCP Keepalive プローブの送信間隔（秒）。Linux でのデフォルトは 75 秒です。<br />Probes: 相手側から応答がない場合に接続を閉じたとみなすまでの TCP Keepalive プローブの最大送信回数。Linux でのデフォルトは 9 回です。<br />たとえば '240,30,5,' に設定すると、240 秒のアイドル時間の後に TCP Keepalive プローブが送信され、以降 30 秒ごとに送信されます。5 回連続して応答がない場合、接続が閉じたとみなされます。 | `none` |

<a id="azure-event-hubs-producer-sink-configuration"></a>

### Azure Event Hubs Producer Sink の設定

| フィールド | 説明 | 推奨値 |
| ------------------- | ------------------------------------------------------------ | ------------------ |
| Max Batch Age | メッセージを Azure Event Hubs に送信せず破棄するまで、プロデューサーバッファに保持できる最大時間。バッチ内のすべてのメッセージがこの時間を超えた場合にのみ、バッチが破棄されます。切断中にバッファリングされたメッセージを含むキュー内のメッセージや、接続喪失時に確認応答を待機しているメッセージにも適用されます。破棄された各メッセージは `dropped.expired` メトリクスでカウントされます。デフォルトの `infinity` ではメッセージが期限切れになりません。ただしバッファオーバーフローによりメッセージが破棄される場合があります。 | `infinity` |
| Max Retries | パーティションリーダーの変更など、Azure Event Hubs が再試行可能なエラーを返した後の最大再試行回数。最初の試行とすべての再試行に失敗した場合、バッチが破棄され、各メッセージは `failed` メトリクスでカウントされます。Azure Event Hubs からの明示的なエラー応答のみが再試行回数を増加させます。接続喪失による再送はこの回数を増加させず、`max_batch_age` によって制限されます。デフォルトの `infinity` では無制限に再試行できます。 | `infinity` |
| Reconnect Delay | 接続喪失後にプロデューサーが Azure Event Hubs へ再接続を試行するまでの遅延時間。切断中も、バッファの制限と `max_batch_age` の範囲でメッセージがバッファに蓄積され続けます。デフォルトは `2` 秒です。 | `2` 秒 |
| Max Linger Time | パーティションごとのプロデューサーがより多くのメッセージを大きなバッチに蓄積するために待機する最大時間。すべてのバッファモードに適用されます。デフォルトの `0` では待機せず、メッセージの遅延を最適化します。わずかな遅延が許容される場合は、この値を設定することで Azure Event Hubs に送信するリクエスト数を削減できます。バッチが満杯になると待機が早期に終了します。メッセージをディスクにバッファリングする場合、バッチをバッファに書き込む前に待機します。ディスク IOPS を削減するには少なくとも `5ms` を設定してください。 | `0` ミリ秒 |
| Max Linger Bytes | パーティションごとのプロデューサーが待機を終了してバッチを送信するまでに蓄積する最大バイト数。 | `10` MB |

プロデューサーバッファ、確認応答、パーティションの制御については [Kafka 統合の設定](data-bridge-kafka-reference.md)を参照してください。

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ件数と失敗件数のカウンターを確認し、続いてアクションのステータスとエラーの詳細を確認します。ルールがマッチしない場合は、多くの場合、MQTT トピックと SQL フィルターが一致していません。マッチするにもかかわらず配信されない場合は、対象名、認証情報、ネットワークアクセス、ペイロードまたはスキーマのエラーを確認してください。原因を修正したら、**新しい**テスト ID でパブリッシュして Azure Event Hubs 側で確認します。Connected ステータスだけでは配信を確認できません。

<a id="clean-up"></a>

## クリーンアップ

最初にテストルールを無効化し、そのアクションと、このテストだけで使用したコネクターを削除します。作成したテストレコードやリソースのみを削除してください。他のアプリケーションが使用する共有の対象システムや認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除するまで料金が発生し続ける場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と障害時の動作

[配信、バッファリング、再試行、フォールバックアクション](delivery.md)を確認してください。MQTT パブリッシュの成功、対象システムでの受け付け、アプリケーションによるコンシュームは、それぞれ異なる確認ポイントです。各境界での再試行、重複、容量制限、復旧を計画してください。
