---
description: "MQTTX CLI を使用して単一レベルおよび複数レベルのワイルドカードサブスクリプションを比較し、どのメッセージが届くか確認します。"
---

# トピックとワイルドカードを使用する

関連する複数のトピックをサブスクライブし、単一レベルと複数レベルのワイルドカードでどのメッセージが届くかを比較します。

<a id="prerequisites"></a>

## 前提条件

[パブリッシュとサブスクライブ](publish-subscribe.md)を完了し、Ctrl+C でサブスクライバーを停止して同じ一時的なブローカーを起動したままにします。手元のコンピューターの 2 つのターミナルで MQTTX CLI を使用します。MQTT ホストポートを変更した場合は、以下のすべてのコマンドの `1883` を置き換えてください。

これらの例では EMQX Enterprise 6.3.1 と MQTTX CLI 1.13.0 を使用します。他のブローカーを使用する場合は、ホストとポートを置き換え、その認証情報と TLS 設定を使用します。サブスクライバーにはトピックフィルターの権限、パブリッシャーには各トピックの権限が必要です。

<a id="wildcard-basics"></a>

## ワイルドカードの基本

- `+` はトピックの 1 レベルにマッチし、そのレベル全体を占める必要があります。例えば、`factory/+/temperature` は `factory/line1/temperature` にはマッチしますが、`factory/line1/device1/temperature` にはマッチしません。
- `#` はトピックとその配下のすべての階層にマッチし、末尾のレベル全体を占める必要があります。例えば、`factory/#` は上記の両方のトピックにマッチします。
- ワイルドカードはサブスクリプションフィルターにのみ使用します。パブリッシュには具体的なトピック名を使用します。

空のレベルや `$` プレフィックスを含む詳細なマッチングルールについては、[フィルターを選択する](../develop/mqtt/wildcard-subscriptions.md#choose-a-filter)を参照してください。

<a id="verify-single-level-matching"></a>

## 単一レベルのマッチングを確認する

1. 手元のコンピューターのターミナル 1 でサブスクライブし、サブスクリプションの確認を待ちます。

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i wildcard-reader \
     -t 'factory/+/temperature' -q 1 -v
   ```

2. ターミナル 2 で 3 件の異なるメッセージをパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/line1/temperature -q 1 -m reading-001
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/line2/temperature -q 1 -m reading-002
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/line1/device1/temperature -q 1 -m reading-003
   ```

3. 結果を確認します。サブスクライバーは `reading-001` と `reading-002` をそれぞれの元のトピックで受信するはずです。トピックの階層が 1 つ多い `reading-003` は受信しないことを確認してください。

<a id="verify-multi-level-matching"></a>

## 複数レベルのマッチングを確認する

1. ターミナル 1 で Ctrl+C を押してサブスクライバーを停止します。新しいサブスクリプションを開始します。

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i wildcard-reader \
     -t 'factory/#' -q 1 -v
   ```

2. サブスクリプションの確認後、ターミナル 2 で 3 件のパブリッシュを繰り返します。3 件すべてのメッセージが届くことを確認してください。

終了したらテストサブスクライバーを停止します。これらのパブリッシュでは RETAIN を設定していないため、保持メッセージは作成されません。

<a id="continue-learning"></a>

## 学習を続ける

次に、[QoS を理解する](qos.md)で MQTT の配信に対する確認応答の方式を選択します。ブローカーは起動したままにします。学習を終えたら[クイックスタート：クリーンアップ](quick-start.md#clean-up)に従ってください。

メッセージが届かない場合や、広範なフィルター、重複するサブスクリプションについては[フィルターの設計とトラブルシューティング](../develop/mqtt/wildcard-subscriptions.md#design-and-troubleshoot-filters)を参照してください。
