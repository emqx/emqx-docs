---
description: "MQTT メッセージを TopicTest に転送します。任意の 2 つ目のルールでクライアントの接続および切断イベントを記録します。"
---

# MQTT メッセージを RocketMQ に送信する

MQTT メッセージを `TopicTest` に転送します。任意の 2 つ目のルールでクライアントの接続および切断イベントを記録します。

<a id="before-you-begin"></a>

## 前提条件

- 既存の EMQX Enterprise 環境と、コネクター、ルール、アクション（Sink）を作成できる Dashboard アカウント。
- EMQX からアクセス可能な RocketMQ NameServer とブローカー、および対象トピックにパブリッシュする権限を用意します。独立したテスト用の転送先と、それにアクセスできる認証情報を使用してください。
- このデータ統合を実行するすべての EMQX ノードからの接続を許可します。コネクターの `127.0.0.1` は EMQX ノードまたはコンテナ自体を指します。別のコンテナには共有ネットワークとサービス名を使用し、ホスト上のサービスにはコンテナからアクセス可能なアドレスを使用します。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドでは EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。環境が異なる場合はリスナーのアドレス、TLS 設定、認証情報を指定してください。

以下の Docker セットアップは独立したテストホスト上でのみ使用してください。NameServer とブローカーのポートがホストネットワークに公開されます。テストネットワークやファイアウォールでアクセスを制限してください。`brokerIP1` は **EMQX と検証用コンシューマーの両方**からアクセス可能なアドレスに設定します。NameServer はクライアントにブローカーの公開アドレスを返します。両方のクライアントがそのアドレスのブローカーポートにもアクセスできることを確認してください。

<a id="install-rocketmq"></a>

## RocketMQ をインストールする

1. RocketMQ をセットアップするため、Docker Compose ファイル `rocketmq.yaml` を用意します。

   ```yaml
   version: '3.9'

   services:
     mqnamesrv:
       image: apache/rocketmq:4.9.4
       container_name: rocketmq_namesrv
       ports:
         - 9876:9876
       volumes:
         - ./rocketmq/logs:/opt/logs
         - ./rocketmq/store:/opt/store
       command: ./mqnamesrv

     mqbroker:
       image: apache/rocketmq:4.9.4
       container_name: rocketmq_broker
       ports:
         - 10909:10909
         - 10911:10911
       volumes:
         - ./rocketmq/logs:/opt/logs
         - ./rocketmq/store:/opt/store
         - ./rocketmq/conf/broker.conf:/etc/rocketmq/broker.conf
       environment:
           NAMESRV_ADDR: "rocketmq_namesrv:9876"
           JAVA_OPTS: " -Duser.home=/opt"
           JAVA_OPT_EXT: "-server -Xms1024m -Xmx1024m -Xmn1024m"
       command: ./mqbroker -c /etc/rocketmq/broker.conf
       depends_on:
         - mqnamesrv
   ```

2. RocketMQ の実行に必要なフォルダーと設定を用意します。

   ```bash
   mkdir rocketmq
   mkdir rocketmq/logs
   mkdir rocketmq/store
   mkdir rocketmq/conf
   ```

3. 以下の内容を `rocketmq/conf/broker.conf` に保存します。

   ```bash
   brokerClusterName=DefaultCluster
   brokerName=broker-a
   brokerId=0

   brokerIP1=change me to your real IP address

   defaultTopicQueueNums=4
   autoCreateTopicEnable=true
   autoCreateSubscriptionGroup=true

   listenPort=10911
   deleteWhen=04

   fileReservedTime=120
   mapedFileSizeCommitLog=1073741824
   mapedFileSizeConsumeQueue=300000
   diskMaxUsedSpaceRatio=100
   maxMessageSize=65536

   brokerRole=ASYNC_MASTER

   flushDiskType=ASYNC_FLUSH
   ```

4. サーバーを起動します。

   ```bash
   docker compose -f rocketmq.yaml up
   ```

5. コンシューマーを起動します。

```
docker run --rm -e NAMESRV_ADDR=host.docker.internal:9876 apache/rocketmq:4.9.4 ./tools.sh org.apache.rocketmq.example.quickstart.Consumer
```

**Linux では `host.docker.internal` を実際の IP アドレスに変更してください。**

<a id="create-a-connector"></a>

## コネクターを作成する

以下の手順では、EMQX と RocketMQ の両方をローカルマシンで実行していることを前提としています。リモートで実行している場合は、設定を適宜調整してください。

1. EMQX Dashboard を開き、**Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで **RocketMQ** を選択し、**Next** をクリックします。
4. **Configuration** ステップで次の情報を設定します。
   - **Connector name**: コネクター名を入力します。例えば `my_rocketmq` のように、英大文字、小文字、数字を組み合わせた名前を指定します。
   - **Servers**: EMQX からアクセス可能な NameServer アドレスを入力します。EMQX が同じホストのループバック経由で NameServer にアクセスできる場合にのみ `127.0.0.1:9876` を使用します。別のコンテナの場合は共有ネットワーク上のサービス名、または EMQX からアクセス可能なホストアドレスを使用します。
   - **Namespace**: RocketMQ サービスに名前空間が設定されている場合を除き、空欄のままにします。
   - **AccessKey**、**SecretKey,**、**Secret Token**: 空欄のままにするか、RocketMQ サービスの設定に従って入力します。
   - その他の項目はデフォルトのままにします。
5. 詳細設定（任意）については[配信と障害処理](delivery.md)を参照してください。
6. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターが RocketMQ サーバーに接続できるかテストできます。
7. 下部の **Create** ボタンをクリックしてコネクターの作成を完了します。ポップアップダイアログで **Back to Connector List** をクリックするか、**Create Rule** をクリックして RocketMQ に転送するデータの指定とクライアントイベントの記録を行う Sink 付きルールの作成に進みます。詳細な手順については[メッセージ保存用の RocketMQ Sink を使用したルールの作成](#create-a-rule-with-rocketmq-sink-for-message-storage)、[イベント記録用の RocketMQ Sink を使用したルールの作成](#create-a-rule-with-rocketmq-sink-for-events-recording)を参照してください。

<a id="create-a-rule-with-rocketmq-sink-for-message-storage"></a>

## メッセージ保存用の RocketMQ Sink を使用したルールを作成する

1. EMQX Dashboard で **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID に `my_rule` を入力します。メッセージ保存用のルールを作成するには、**SQL Editor** に以下のステートメントを入力します。これはトピック `t/#` 配下の MQTT メッセージが RocketMQ に保存されることを意味します。

   注：独自の SQL 構文を使用する場合は、Sink が必要とするすべてのフィールドを `SELECT` 部分に含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   [Dashboard の SQL テスト](rule-get-started.md#test-the-sql-before-adding-an-action)を使用してサンプルデータでルールを確認します。

4. + **Add Action** ボタンをクリックしてルールによってトリガーされるアクションを定義します。このアクションによって EMQX はルールで処理されたデータを RocketMQ に送信します。

5. **Type of Action** ドロップダウンリストから `RocketMQ` を選択します。**Action** ドロップダウンはデフォルトの `Create Action` のままにします。既存の Sink を選択することもできます。この例では新しい Sink を作成します。

6. Sink 名を入力します。名前は英大文字、小文字、数字を組み合わせたものにしてください。

7. **Connector** ドロップダウンから先ほど作成した `my_rocketmq` を選択します。ドロップダウンの横のボタンをクリックすると新しいコネクターを作成することもできます。設定パラメーターについては[コネクターの作成](#create-a-connector)を参照してください。

8. RocketMQ 固有の次のフィールドを入力します。

   - **RocketMQ Topic**: メッセージの転送先トピックを入力します。例：`TopicTest`。
   - **Tag**（任意）：RocketMQ タグを動的に割り当てるテンプレートフィールドです。値には `${msg_type}` や `${clientid}` など、ルール SQL の結果で実行時に置き換えられるプレースホルダーを含めることができます。
     このフィールドを空にした場合、メッセージにタグは含まれません。
   - **Key**（任意）：各メッセージにキーを割り当てるためのテンプレートフィールドです。キーを使用すると、例えば `${device_id}` や `${username}` で RocketMQ 内のメッセージを検索できます。
     このフィールドもルール SQL の結果で置き換えられるプレースホルダーに対応しています。

9. **Message Template** フィールドで RocketMQ に送信するメッセージペイロードの構造をカスタマイズできます。

   > MQTT メッセージ用のルールでは `${payload}` を入力します。任意の接続イベント用ルールでは、イベントレコード全体を転送するためテンプレートを空欄のままにします。
   >

   テンプレートにはプレースホルダーを含む任意の有効な文字列を使用できます。例：

   - `${id}`、`${username}`、`${clientid}`、`${timestamp}`
   - MQTT メッセージ用のルールでは `${payload}`、接続イベントではルール出力全体を使用します。

   実際の値には JSON 形式のテンプレートを含む任意の文字列を使用できます。プレースホルダーはルール SQL で選択されたフィールドで実行時に置き換えられます。空のテンプレートではルール出力全体が転送されます。

10. **Fallback Actions (Optional)**: メッセージ配信に失敗した場合の信頼性を高めるため、1 つ以上のフォールバックアクションを定義できます。これらのアクションはプライマリ Sink がメッセージの処理に失敗したときにトリガーされます。詳細については[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

11. **詳細設定（任意）**: 詳細については[配信と障害処理](delivery.md)を参照してください。

12. **Create** をクリックする前に、**Test Connectivity** をクリックして Sink が RocketMQ サーバーに接続できるかテストできます。

13. **Create** ボタンをクリックして Sink の設定を完了します。新しい Sink が **Action Outputs.** に追加されます。

14. **Create Rule** ページで設定した情報を確認します。**Save** ボタンをクリックしてルールを作成します。

<a id="create-a-rule-with-rocketmq-sink-for-events-recording"></a>

## イベント記録用の RocketMQ Sink を使用したルールを作成する

ルール作成の手順は、ルール SQL の構文を除き、[メッセージ保存用の RocketMQ Sink を使用したルールの作成](#create-a-rule-with-rocketmq-sink-for-message-storage)と同様です。

オンライン／オフライン状態を記録するためのルール SQL の構文は次のとおりです。

```sql
SELECT
  *
FROM
  "$events/client_connected", "$events/client_disconnected"
```

この例では引き続きサポートされている旧形式のイベントトピックのエイリアスを使用します。新規ルールでは `$events/client/connected` と `$events/client/disconnected` を使用できます。これらのイベントでも `TopicTest` を再利用します。

<a id="verify-delivery"></a>

## 配信を確認する

パブリッシュする前に RocketMQ コンシューマーを起動したままにします。**メッセージ本文**を表示するコンシューマーまたは RocketMQ メッセージクエリツールを使用してください。サンプルの Java コンシューマーの `MessageExt` の概要だけではペイロードが表示されません。

MQTT クライアントマシンからパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"rocketmq-001","temperature":25.6}'
```

`TopicTest` 内の新しいレコードを取得またはクエリし、本文に `rocketmq-001` が含まれることを確認します。任意のイベントルールも有効にしている場合は、クライアント ID が `emqx-integration-test` の接続および切断イベントのレコードを別途確認します。これらの件数は単一の MQTT メッセージレコードとは異なります。

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ数と失敗数のカウンターを確認し、続いてアクションのステータスとエラーの詳細を確認します。マッチ数が 0 の場合は通常 MQTT トピックが SQL フィルターと異なっています。マッチするのに配信されない場合は、転送先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認します。原因を修正した後、**新しい**テスト ID をパブリッシュし、RocketMQ で確認します。接続済みというステータスだけでは配信が成功したことを確認できません。

<a id="clean-up"></a>

## クリーンアップ

最初にテストルールを無効にしてから、そのアクションとこのテスト専用のコネクターを削除します。作成したテストレコードやリソースのみを削除し、他のアプリケーションが使用する共有の転送先や認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除するまで料金が発生し続ける場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と障害時の動作

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTT パブリッシュの成功、転送先での受け入れ、アプリケーションでの消費はそれぞれ異なる確認ポイントです。各段階でのリトライ、重複、容量制限、復旧を考慮してください。
