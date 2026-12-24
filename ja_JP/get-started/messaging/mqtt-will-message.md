# MQTT Will Message

EMQXはMQTTのWill Message機能を実装しています。クライアントにWill Messageが設定されている場合、クライアントが予期せず切断されると、EMQXは関連するサブスクライバーにメッセージを送信し、サブスクライバーがクライアントの状態を把握・更新できるようにします。

このメッセージングサービスを試すために、クライアントツールを使用できます。本節では、[MQTTX Desktop](https://mqttx.app/)および[MQTTX CLI](https://mqttx.app/cli)を使ってクライアントをシミュレートし、Will Messageがどのようにパブリッシュされ受信されるかを紹介します。

## Will Delay IntervalとWill Messageのパブリッシュ

MQTT 5.0では、Will Delay Intervalが経過する前にクライアントが再接続し、同じセッションを再開した場合、保留中のWill Messageはパブリッシュされません。そのセッションを再開するには、同じClient IDを使用し、Clean Startをfalseに設定します。クライアントが再接続する時点でセッションが存在している必要があります。

もしセッションがWill Delay Intervalの期限前に終了した場合、サーバーはセッション終了時に保留中のWill Messageをパブリッシュします。例えば、Will Delay Intervalが10秒、Session Expiry Intervalが5秒の場合、クライアントがセッションを再開しなければ、5秒後のセッション終了時にWill Messageがパブリッシュされます。

:::tip 前提条件

- MQTTの[Will Message](./mqtt-concepts.md#will-message)に関する知識
- [MQTTX](../../develop/clients/test-clients.md)を使った基本的なパブリッシュおよびサブスクライブ操作

:::

## MQTTX DesktopでWill Messageをパブリッシュする

1. EMQXとMQTTX Desktopを起動します。**New Connection**をクリックして、パブリッシャーとしてクライアント接続を作成します。

   - **Name**欄に`Demo`と入力します。
   - **Host**にlocalhostの`127.0.0.1`を入力します（本デモの例として）。
   - 他の設定はデフォルトのままにして、**Connect**をクリックします。

   ::: tip

   MQTT接続の詳細な作成手順は[MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop)を参照してください。

   :::

   <img src="./assets/Configure-new-connection-general.png" alt="新規接続の一般設定" style="zoom:35%;" />

   ページをスクロールダウンし、**Last Will and Testament**セクションでWill Messageの設定を行います。

   - **Last-Will Topic**：`offline`と入力。
   - **Last-Will QoS**：デフォルト値の`0`に設定。
   - **Last-Will Retain**：デフォルトで無効。有効にするとWill Messageもリテインメッセージになります。
   - **Last-Will Payload**：`I'm offline`と入力。
   - **Will Delay Intervals (s)**：`5`秒に設定。

   他の設定はデフォルトのままにして、**Connect**ボタンをクリックします。

   <img src="./assets/Configure-new-connection-will.png" alt="Willメッセージの設定" style="zoom:35%;" />

2. **Connections**ペインで、**+** -> **New Connection**をクリックして新しいクライアント接続を作成します。接続の**Name**を`Subscriber`、**Host**を`127.0.0.1`に設定し、他はデフォルトのまま**Connect**をクリックします。

3. **Subscriber**ペインで**New Subscription**をクリックし、**Topic**テキストボックスに`offline`と入力します。その他の設定はデフォルトのままにして、**Confirm**をクリックします。

   <img src="./assets/Subscribe-will-message.png" alt="Willメッセージのサブスクライブ" style="zoom:35%;" />

4. **Connections**ペインで`Demo`という名前のクライアント接続を選択し、右クリックして**New Window**を選択します。新しいウィンドウで**Connect**ボタンをクリックします。

   <img src="./assets/Open-new-window.png" alt="新しいウィンドウを開く" style="zoom:35%;" />

5. 新しいウィンドウを閉じて5秒待ちます。クライアント`Subscriber`がWill Messageの`I'm offline`を受信します。

   <img src="./assets/Receive-will-message.png" alt="Willメッセージの受信" style="zoom:35%;" />

## MQTTX CLIでWill Messageをパブリッシュする

1. 1つのクライアントで接続要求を開始します。トピックを`t/1`、ペイロードを`A will message from MQTTX CLI`に設定します。

   ```bash
   $ mqttx conn -h 'localhost' -p 1883 --will-topic 't/1' --will-message 'A will message from MQTTX CLI'
   Connected
   ```

2. 別のクライアントでトピック`t/1`をサブスクライブし、Will Messageを受信します。

   ```bash
   mqttx sub -t 't/1' -h 'localhost' -p 1883 -v
   ```

3. ステップ1で指定したクライアントを切断すると、ステップ2のクライアントがWill Messageを受信します。

   ```bash
   topic:  t/1
   payload:  A will message from MQTTX CLI
   ```
