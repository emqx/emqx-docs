---
description: "MQTTメッセージをTopicTestに転送します。オプションの2つ目のルールはクライアントの接続および切断イベントを記録します。"
---

# MQTTメッセージをRocketMQに送信する

MQTTメッセージを`TopicTest`に転送します。オプションの2つ目のルールはクライアントの接続および切断イベントを記録します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、およびアクション（シンク）を作成できるダッシュボードアカウントが必要です。
- EMQXから到達可能なRocketMQのNameServerおよびブローカーを準備し、対象トピックへのパブリッシュ権限を持つこと。テスト用の別の宛先とアクセス権限のある認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`はEMQXノードまたはコンテナ自身を指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

このDockerセットアップは分離されたテストホストでのみ使用してください。NameServerおよびブローカーのポートをホストネットワークに公開します。テストネットワークやファイアウォールでアクセスを制限してください。`brokerIP1`は**EMQXと検証用コンシューマーの両方から到達可能なアドレス**に設定してください。NameServerはクライアントに広告されたブローカーアドレスを返します。両クライアントがそのアドレスのブローカーポートにも到達できることを確認してください。

## RocketMQのインストール

1. RocketMQをセットアップするためのdocker-composeファイル`rocketmq.yaml`を準備します。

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

2. RocketMQの実行に必要なフォルダと設定を準備します。

   ```bash
   mkdir rocketmq
   mkdir rocketmq/logs
   mkdir rocketmq/store
   mkdir rocketmq/conf
   ```

3. 以下の内容を`rocketmq/conf/broker.conf`に保存します。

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

**Linuxの場合は`host.docker.internal`を実際のIPアドレスに変更してください。**

## コネクターの作成

以下の手順はEMQXとRocketMQを同一マシンで実行していることを前提としています。リモートで実行している場合は設定を適宜調整してください。

1. EMQXダッシュボードに入り、**Integration** -> **Connectors**をクリックします。
2. 画面右上の**Create**をクリックします。
3. **Create Connector**ページで**RocketMQ**を選択し、**Next**をクリックします。
4. **Configuration**ステップで以下を設定します：
   - **Connector name**：コネクター名を入力します。大文字・小文字の英数字の組み合わせで、例：`my_rocketmq`。
   - **Servers**：EMQXから到達可能なNameServerアドレスを入力します。EMQXが同じホストのループバックでNameServerに到達できる場合のみ`127.0.0.1:9876`を使用してください。別コンテナの場合は共有ネットワークのサービス名か、EMQXから到達可能なホストアドレスを使用します。
   - **Namespace**：RocketMQサービスにネームスペースが設定されていなければ空欄のままにします。
   - **AccessKey**、**SecretKey**、**Secret Token**：RocketMQサービスの設定に応じて空欄のままか入力してください。
   - その他はデフォルトのままにします。
5. 詳細設定（任意）：詳細は[Delivery and Failures](delivery.md)を参照してください。
6. **Create**をクリックする前に、**Test Connectivity**をクリックしてコネクターがRocketMQサーバーに接続できるかテストできます。
7. 画面下部の**Create**ボタンをクリックしてコネクター作成を完了します。ポップアップダイアログで**Back to Connector List**をクリックするか、**Create Rule**をクリックしてRocketMQへの転送やクライアントイベント記録のためのルール作成を続行できます。詳細は[Create a Rule with RocketMQ Sink for Message Storage](#create-a-rule-with-rocketmq-sink-for-message-storage)および[Create a Rule with RocketMQ Sink for Events Recording](#create-a-rule-with-rocketmq-sink-for-events-recording)を参照してください。

## RocketMQシンクを使ったメッセージ保存用ルールの作成

1. EMQXダッシュボードで**Integration** -> **Rules**をクリックします。

2. 画面右上の**Create**をクリックします。

3. ルールIDに`my_rule`を入力します。メッセージ保存用ルールを作成するには、**SQL Editor**に以下の文を入力します。これはトピック`t/#`配下のMQTTメッセージをRocketMQに保存することを意味します。

   注意：独自のSQL構文を指定する場合は、シンクが必要とするすべてのフィールドを`SELECT`句に含めてください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使ってルールを確認できます。

4. + **Add Action**ボタンをクリックして、ルールでトリガーされるアクションを定義します。このアクションによりEMQXはルールで処理されたデータをRocketMQに送信します。

5. **Type of Action**ドロップダウンリストから`RocketMQ`を選択します。**Action**ドロップダウンはデフォルトの`Create Action`のままにします。既存のシンクを選択することもできますが、この例では新しいシンクを作成します。

6. シンク名を入力します。名前は大文字・小文字の英数字の組み合わせにしてください。

7. **Connector**ドロップダウンから先ほど作成した`my_rocketmq`を選択します。ドロップダウン横のボタンで新しいコネクターを作成することも可能です。設定パラメーターは[Create a Connector](#create-a-connector)を参照してください。

8. 以下のRocketMQ固有フィールドを入力します：

   - **RocketMQ Topic**：メッセージを転送するトピックを入力します。例：`TopicTest`。
   - **Tag**（任意）：RocketMQタグを動的に割り当てるテンプレートフィールドです。値にはルールSQLの結果で実行時に置換されるプレースホルダーを含めることができます。例：`${msg_type}`や`${clientid}`。空欄の場合はタグは付きません。
   - **Key**（任意）：各メッセージにキーを割り当てるテンプレートフィールドです。キーはRocketMQでメッセージを検索する際に使います。例：`${device_id}`や`${username}`。こちらもルールSQLの結果からのプレースホルダーをサポートします。

9. **Message Template**フィールドでRocketMQに送信するメッセージペイロードの構造をカスタマイズできます：

   > MQTTメッセージ用ルールでは`${payload}`を入力してください。オプションの接続イベント用ルールではテンプレートを空欄にしてイベントレコード全体を転送します。
   >

   テンプレートは任意の文字列で、プレースホルダーを含められます。例：

   - `${id}`, `${username}`, `${clientid}`, `${timestamp}`
   - MQTTメッセージ用は`${payload}`；接続イベント用はルール出力全体を使用

   実際の値はJSON形式のテンプレートなど任意の文字列が可能です。プレースホルダーはルールSQLで選択したフィールドで実行時に置換されます。空欄の場合はルール出力全体が転送されます。

10. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリシンクがメッセージ処理に失敗した場合にこれらがトリガーされます。詳細は[Fallback Actions](delivery.md#fallback-actions)を参照してください。

11. **詳細設定（任意）**：詳細は[Delivery and Failures](delivery.md)を参照してください。

12. **Create**をクリックする前に、**Test Connectivity**をクリックしてシンクがRocketMQサーバーに接続できるかテストできます。

13. **Create**ボタンをクリックしてシンク設定を完了します。新しいシンクが**Action Outputs**に追加されます。

14. **Create Rule**ページで設定内容を確認し、**Save**ボタンをクリックしてルールを生成します。

## RocketMQシンクを使ったイベント記録用ルールの作成

ルール作成手順は[RocketMQシンクを使ったメッセージ保存用ルールの作成](#rocketmqシンクを使ったメッセージ保存用ルールの作成)とほぼ同じですが、SQLルール構文が異なります。

オンライン／オフライン状態記録用のSQLルール構文は以下の通りです：

```sql
SELECT
  *
FROM
  "$events/client_connected", "$events/client_disconnected"
```

この例はサポートされている過去のイベントトピックエイリアスを使用しています。新規ルールでは`$events/client/connected`および`$events/client/disconnected`を使用できます。これらのイベントには`TopicTest`を再利用してください。

## 配信の検証

パブリッシュ前にRocketMQコンシューマーを起動したままにしてください。メッセージ本文を表示できるコンシューマーやRocketMQのメッセージクエリツールを使用してください。サンプルJavaコンシューマーの`MessageExt`の概要だけではペイロードは表示されません。

MQTTクライアントのマシンで以下をパブリッシュします：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"rocketmq-001","temperature":25.6}'
```

`TopicTest`の新しいレコードをコンシュームまたはクエリし、本文に`rocketmq-001`が含まれていることを確認してください。オプションのイベントルールが有効な場合は、クライアントID`emqx-integration-test`の接続および切断イベントレコードも別途確認してください。これらの件数は単一のMQTTメッセージレコードとは異なります。

## レコードが届かない場合

ルールのマッチ数と失敗数を確認し、次にアクションの状態とエラー詳細を確認してください。ルールにマッチしない場合は、MQTTトピックがSQLフィルターと異なる可能性があります。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーをチェックしてください。原因を修正したら**新しい**テストIDで再度パブリッシュし、RocketMQで確認してください。Connectedステータスだけでは配信を証明しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションおよびこのテストでのみ使用したコネクターを削除してください。共有の宛先や認証情報は他のアプリケーションで使われている可能性があるため削除しないでください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除しない限り課金が継続される可能性があります。

## 配信と障害時の動作

[配信、バッファリング、リトライ、およびフォールバックアクション](delivery.md)を確認してください。MQTTのパブリッシュ成功は、宛先での受理やアプリケーションでの消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をこれらの境界で考慮してください。
