# MQTT Retained Message

EMQXはMQTTのリテインドメッセージ機能を実装しています。特定のトピックでパブリッシュされたメッセージのうち、1つを`Retained`としてフラグを立て、EMQX上に永続的なメッセージとして保存できます。クライアントがリテインドメッセージのトピックにマッチするトピックフィルターでサブスクライブすると、そのメッセージがパブリッシュされる前にサブスクライブしていても、そのメッセージを受信できます。

クライアントツールを使ってEMQXに接続し、このメッセージングサービスを試すことができます。本節では、[MQTTX Desktop](https://mqttx.app/)および[MQTTX CLI](https://mqttx.app/cli)を使ってクライアントをシミュレートし、リテインドメッセージのパブリッシュと受信の仕組みを紹介します。

:::tip 前提条件

- MQTTの[リテインドメッセージ](./mqtt-concepts.md)に関する知識
- [MQTTX](../../develop/clients/test-clients.md)を使った基本的なパブリッシュおよびサブスクライブ操作

:::

## MQTTX Desktopでリテインドメッセージをパブリッシュする

1. EMQXとMQTTX Desktopを起動します。**New Connection**をクリックして、パブリッシャーとしてクライアント接続を作成します。

   - **Name**欄に`Demo`と入力します。
   - 本デモの例として、**Host**にローカルホストの`127.0.0.1`を入力します。
   - 他の設定はデフォルトのままにして、**Connect**をクリックします。

   ::: tip

   MQTT接続の作成に関する詳細な手順は[MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop)を参照してください。

   :::

   <img src="./assets/Configure-new-connection-general.png" alt="新しい接続の設定" style="zoom:35%;" />

3. 接続が成功したら、テキストボックスにトピック名`sensor/t1`を入力し、スクリーンショットのようにメッセージペイロードを作成します。送信ボタンをクリックしてください。トピック`sensor/t1`へのメッセージがメッセージダイアログに表示されます。

   <img src="./assets/Publish-message-1.png" alt="メッセージのパブリッシュ1" style="zoom:35%;" />

4. トピック`sensor/t2`で2つのリテインドメッセージをパブリッシュします。

   - 最初のメッセージに`1`を入力し、**Retain**を選択して送信ボタンをクリックします。
   - 2つ目のメッセージに`2`を入力し、送信ボタンをクリックします。

   <img src="./assets/Publish-message-2.png" alt="メッセージのパブリッシュ2" style="zoom:35%;" />

5. **Connections**ペインで**+** -> **New Connection**をクリックし、メッセージを受信するクライアントとしてサブスクライバー`Subscriber`を作成します。

5. **+ New Subscription**をクリックし、トピック`sensor/+`をサブスクライブします。**Confirm**ボタンをクリックしてください。

   :::tip

   トピックを`sensor/+`に設定すると、`sensor/t1`と`sensor/t2`の両方がサブスクライブされます。トピックとワイルドカードの詳細は[Understanding MQTT Topics & Wildcards by Case](https://www.emqx.com/en/blog/advanced-features-of-mqtt-topics)を参照してください。

   :::

   クライアント`Subscriber`は、トピック`sensor/t1`の最初のメッセージや、トピック`sensor/t2`の最初のリテインドメッセージは受信せず、最新のリテインドメッセージのみを受信します。これはEMQXが各トピックの最新のリテインドメッセージのみを保存しているためです。

   <img src="./assets/Receive-retained-message.png" alt="リテインドメッセージの受信" style="zoom:35%;" />

これでMQTTXクライアントを使ってリテインドメッセージを送信する方法を試しました。EMQXのダッシュボードから保存されている最新のリテインドメッセージを確認することもできます。詳細は[ダッシュボードでリテインドメッセージを確認する](#view-retained-message-in-dashboard)を参照してください。

## MQTTX CLIでリテインドメッセージをパブリッシュする

1. 1つのクライアントで接続要求を開始します。

1. 以下のコマンドを使ってリテインドメッセージをパブリッシュします。トピックを`t/1`、ペイロードを`A retained message from MQTTX CLI`、`retain = true`に設定します：

   ```bash
   mqttx pub -t 't/1' -m 'A retained message from MQTTX CLI' --retain true -h 'localhost' -p 1883
   ```

3. 同じブローカーに対して別の新しいクライアント接続要求を開始し、新しいクライアントでトピック`t/1`をサブスクライブします。リテインドメッセージを受信します。

   新しいクライアントを継続的に作成し、トピック`t/1`をサブスクライブさせると、作成したすべての新しいクライアントがリテインドメッセージを受信します。

   ```bash
   $ mqttx sub -t 't/1' -h 'localhost' -p 1883 -v
   topic:  t/1
   payload:  A retained message from MQTTX CLI
   retain: true
   ```

3. 空のメッセージをパブリッシュしてリテインドメッセージをクリアします：

   ```bash
   mqttx pub -t 't/1' -m '' --retain true -h 'localhost' -p 1883
   ```

4. 新しいクライアント接続を開始し、トピック`t/1`をサブスクライブします。リテインドメッセージが受信されず、リテインドメッセージがクリアされたことを示します。

## ダッシュボードでリテインドメッセージを確認する

リテインドメッセージをパブリッシュすると、EMQXはそれを保存し、リテインドメッセージ一覧ページで確認できます。マッチするトピックフィルターでサブスクライブしたクライアントは、そのリテインドメッセージを受信できます。

リテインドメッセージのデフォルトの有効期限は無期限で、手動で削除しない限り失効しません。

### リテインドメッセージ一覧

**Monitoring** -> **Retained Messages**ページでは、システム内のすべてのリテインドメッセージをトピック、QoS、パブリッシュ時間、クライアントIDとともに確認できます。検索ボックスで検索によるフィルタリングが可能で、トピックのワイルドカードもサポートしています。

このページでは、リテインドメッセージのペイロードを表示する**Show Payload**ボタンや、削除する**Delete**ボタンが利用できます。**Refresh**ボタンで一覧を更新できます。**Settings**をクリックすると[リテイナー設定](../../guides/dashboard/retained.md#retainer-settings)が開きます。

デフォルトでは、以下の3種類の[システムトピック](./mqtt-concepts.md)のリテインドメッセージが表示されます：

- $SYS/brokers/+/sysdescr：現在のEMQXノードのシステム説明
- $SYS/brokers/+/version：現在のEMQXノードのバージョン番号
- $SYS/brokers：現在のEMQXのすべてのノードの数と名前

<img src="./assets/retained-messages.png" alt="リテインドメッセージ一覧" style="zoom:67%;" />

### リテインドメッセージの削除

EMQXでリテインドメッセージを削除するには、クライアントでリテインドメッセージのトピックに空のメッセージをパブリッシュするか、EMQXダッシュボードを使用します。ダッシュボードでは、特定のリテインドメッセージに対して**Delete**ボタンをクリックして削除できます。クラスター内のすべてのリテインドメッセージを削除するには、**Clear All**ボタンを使用します。また、リテインドメッセージの有効期限をリテインドメッセージ設定ページで設定することで、有効期限切れ時にEMQXが自動的に削除するようにすることも可能です。
