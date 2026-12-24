# Exclusive Subscription

Exclusive Subscriptionは、EMQXがサポートする拡張されたMQTT機能です。これはトピックに対して相互排他的なサブスクライブを可能にします。1つのトピックに対して同時にサブスクライブできるのは1つのサブスクライバーのみであり、現在のサブスクライバーがサブスクライブを解除するまで、他のサブスクライバーは該当トピックにサブスクライブできません。

サブスクライブをExclusiveにするには、トピックの先頭にプレフィックスを追加する必要があります。以下の表は例を示しています。

| 例 | プレフィックス | 実際のトピック名 |
| --------------- | ----------- | ------------ |
| $exclusive/t/1 | $exclusive/ | t/1 |

クライアント**A**が`$exclusive/t/1`にサブスクライブすると、他のクライアントは**A**が`$exclusive/t/1`のサブスクライブを解除するまで、`$exclusive/t/1`へのサブスクライブに失敗します。

::: tip

Exclusive Subscriptionは必ず`$exclusive/`でプレフィックスされている必要があります。上記の例では、他のクライアントは`$exclusive/`を付けずに` t/1`にサブスクライブすれば正常にサブスクライブできます。

:::

## 設定ファイルでExclusive Subscriptionを有効化する

Exclusive Subscriptionはデフォルトで無効になっています。設定ファイルで以下のように有効化できます。

```bash
mqtt.exclusive_subscription.enable = true
```

## MQTTX DesktopでExclusive Subscriptionを試す

::: tip 前提条件

- [MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop)を使った基本的なパブリッシュおよびサブスクライブ操作ができること
- Exclusive Subscriptionが有効になっていること

:::

1. EMQXとMQTTX Desktopを起動します。パブリッシャーとしてクライアント接続を作成するために、**New Connection**をクリックします。

   - **Name**欄に`Demo`と入力します。
   - **Host**にローカルホスト`127.0.0.1`を入力します（このデモの例として使用）。
   - その他の設定はデフォルトのままにして、**Connect**をクリックします。

   ::: tip

   MQTT接続の作成方法の詳細は[MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop)をご参照ください。

   :::

   <img src="./assets/Configure-new-connection-general.png" alt="新規接続の一般設定" style="zoom:35%;" />

2. さらに2つのMQTT接続を作成し、それぞれ`Subscriber1`と`Subscriber2`と設定します。

3. **Connections**ペインで`Subscriber1`を選択し、**New Subscription**ボタンをクリックしてサブスクライブを作成します。**Topic**テキストボックスに`$exclusive/t/1`と入力し、このトピックにサブスクライブします。**Confirm**をクリックします。

   <img src="./assets/subscribe-exclusive-topic.png" alt="Exclusiveトピックへのサブスクライブ" style="zoom:35%;" />

4. 同様に**Connections**ペインで`Subscriber2`を選択し、**New Subscription**ボタンをクリックします。**Topic**に`$exclusive/t/1`と入力しサブスクライブを試みます。**Confirm**をクリックします。

   - エラーメッセージが表示されます。

   <img src="./assets/fail-to-exclusive-subscription.png" alt="Exclusiveサブスクライブ失敗" style="zoom:35%;" />

## MQTTX CLIでExclusive Subscriptionを試す

::: tip 前提条件

- [MQTTX CLI](../../develop/clients/test-clients.md#test-with-mqttx-cli)を使った基本的なパブリッシュおよびサブスクライブ操作ができること
- Exclusive Subscriptionが有効になっていること

:::

1. 以下のコマンドでExclusive Subscriptionを行います。

   ```bash
   mqttx sub -t "$exclusive/t/1"
   ```

2. もう一度ステップ1のコマンドを使って、同じトピック`$exclusive/t/1`にサブスクライブを試みると、以下のように返されます。

   ```bash
   subscription negated to t/2 with code 135
   ```

Exclusive Subscriptionのエラーコード一覧：

| コード | 理由                                                    |
| ---- | --------------------------------------------------------- |
| 0x8F | Exclusive Subscriptionが有効でない状態で`$exclusive/`を使用した場合。 |
| 0x97 | すでに他のクライアントがこのトピックにサブスクライブしている場合。 |
