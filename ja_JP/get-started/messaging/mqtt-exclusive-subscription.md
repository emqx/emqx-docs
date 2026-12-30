# 排他サブスクライブ

排他サブスクライブは、EMQXがサポートする拡張されたMQTT機能です。これはトピックに対して排他的なサブスクライブを可能にします。つまり、同じトピックに対して同時にサブスクライブできるクライアントは1つだけです。現在のサブスクライバーがサブスクライブを解除するまで、他のサブスクライバーは該当トピックにサブスクライブできません。

サブスクライブを排他的にするには、トピック名の先頭にプレフィックスを追加する必要があります。以下の表は例を示しています。

| 例 | プレフィックス | 実際のトピック名 |
| --------------- | ----------- | ------------ |
| $exclusive/t/1 | $exclusive/ | t/1 |

クライアント**A**が`$exclusive/t/1`にサブスクライブすると、他のクライアントは**A**が`$exclusive/t/1`のサブスクライブを解除するまで、`$exclusive/t/1`にサブスクライブできません。

::: tip

排他サブスクライブは必ず`$exclusive/`をプレフィックスとして付ける必要があります。上記の例では、他のクライアントは`t/1`に対しては通常通りサブスクライブ可能です。

:::

## 設定ファイルで排他サブスクライブを有効化する

排他サブスクライブはデフォルトで無効化されています。設定ファイルで以下のように有効化できます。

```bash
mqtt.exclusive_subscription.enable = true
```

## MQTTX Desktopで排他サブスクライブを試す

::: tip 前提条件

- [MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop)を使った基本的なパブリッシュおよびサブスクライブ操作ができること
- 排他サブスクライブが有効化されていること

:::

1. EMQXとMQTTX Desktopを起動します。**New Connection**をクリックして、パブリッシャー用のクライアント接続を作成します。

   - **Name**欄に`Demo`と入力します。
   - **Host**欄にローカルホストの`127.0.0.1`を入力します（このデモの例として）。
   - 他の設定はデフォルトのままにして、**Connect**をクリックします。

   ::: tip

   MQTT接続の作成方法については、[MQTTX Desktop](../../develop/clients/test-clients.md#test-with-mqttx-desktop)で詳しく説明しています。

   :::

   <img src="./assets/Configure-new-connection-general.png" alt="新規接続の一般設定" style="zoom:35%;" />

2. さらに2つのMQTT接続を作成し、それぞれ`Subscriber1`と`Subscriber2`と名付けます。

3. **Connections**ペインで`Subscriber1`の接続を選択し、**New Subscription**ボタンをクリックしてサブスクライブを作成します。**Topic**テキストボックスに`$exclusive/t/1`と入力し、このトピックにサブスクライブします。**Confirm**をクリックします。

   <img src="./assets/subscribe-exclusive-topic.png" alt="排他トピックへのサブスクライブ" style="zoom:35%;" />

4. **Connections**ペインで`Subscriber2`の接続を選択し、**New Subscription**ボタンをクリックしてサブスクライブを作成します。**Topic**テキストボックスに`$exclusive/t/1`と入力し、このトピックにサブスクライブします。**Confirm**をクリックします。

   - エラーメッセージが表示されます。

   <img src="./assets/fail-to-exclusive-subscription.png" alt="排他サブスクライブ失敗" style="zoom:35%;" />

## MQTTX CLIで排他サブスクライブを試す

::: tip 前提条件

- [MQTTX CLI](../../develop/clients/test-clients.md#test-with-mqttx-cli)を使った基本的なパブリッシュおよびサブスクライブ操作ができること
- 排他サブスクライブが有効化されていること

:::

1. 以下のコマンドで排他サブスクライブを行います。

   ```bash
   mqttx sub -t "$exclusive/t/1"
   ```

2. ステップ1のコマンドを再度実行して、トピック`$exclusive/t/1`に別のサブスクライブを試みます。以下のように返されます。

   ```bash
   subscription negated to t/2 with code 135
   ```

   排他サブスクライブのエラーコード一覧：

   | コード | 理由                                                    |
   | ---- | --------------------------------------------------------- |
   | 0x8F | 排他サブスクライブが有効でない状態で`$exclusive/`を使用した。 |
   | 0x97 | 既に別のクライアントがこのトピックにサブスクライブしている。 |
