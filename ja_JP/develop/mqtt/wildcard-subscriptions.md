---
description: "MQTT のトピックフィルターのルールを理解し、ワイルドカードサブスクリプションを設計して予期しないマッチング結果に対処します。"
---

# 複数の MQTT トピックをサブスクライブする

`+` はトピックの 1 レベルにマッチし、`#` はトピックとそれに続くすべての階層にマッチします。パブリッシュでは具体的なトピック名を使用し、ワイルドカードはサブスクリプションフィルターに使用します。

このガイドでは、マッチングルールの確認、トピックフィルターの設計、サブスクリプションのトラブルシューティングを説明します。CLI を使用して手順ごとに実行し、想定される結果を確認するには、[トピックとワイルドカードを使用する](../../get-started/topics-and-wildcards.md)の[単一レベルのマッチング](../../get-started/topics-and-wildcards.md#verify-single-level-matching)と[複数レベルのマッチング](../../get-started/topics-and-wildcards.md#verify-multi-level-matching)を参照してください。クライアントにはフィルターに対するサブスクライブ権限が必要で、パブリッシャーには各トピックへのパブリッシュ権限が必要です。

MQTTX Desktop でワイルドカードサブスクリプションを試すには、[ワイルドカードサブスクリプション](../../get-started/messaging/mqtt-wildcard-subscription.md)を参照してください。

<a id="choose-a-filter"></a>

## フィルターを選択する

| フィルター | マッチするもの | マッチしないもの |
| --- | --- | --- |
| `factory/+/temperature` | `factory/line1/temperature`、`factory/line2/temperature`、`factory//temperature` | `factory/temperature`、`factory/line1/device1/temperature` |
| `factory/#` | `factory`、`factory/temperature`、`factory/line1/device1/temperature` | `factory2/temperature` |
| `+` | `factory` などの 1 レベルの名前 | `factory/temperature`、`$` で始まる名前 |
| `#` | 任意の階層の通常のトピック名 | `$SYS/brokers` など、`$` で始まる名前 |
| `$SYS/#` | 明示的な `$SYS` プレフィックス配下のトピック | 通常のアプリケーショントピック |

`+` はレベル全体を占める必要があり、`sensor+` は無効です。`#` は末尾のレベル全体を占める必要があり、`sensor/#/temperature` と `sensor/bedroom#` は無効です。空のレベルもマッチングに影響します。`factory//temperature` の 2 番目のレベルは空です。トピックのマッチングでは大文字と小文字が区別され、末尾のスラッシュによってもトピック名が変わります。[MQTT 5 のトピックルール](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Topic_Names_and)を参照してください。

<a id="design-and-troubleshoot-filters"></a>

## フィルターの設計とトラブルシューティング

コンシューマーの用途を満たす範囲で最も限定的なフィルターを使用します。対象範囲の広いフィルターではファンアウト、ネットワークトラフィック、クライアントキューへの負荷が増加する場合があります。ワイルドカードが本番環境に適さないと一律に判断せず、[ベンチマークガイド](../../guides/performance/benchmark-emqtt-bench.md)を使用してワークロードの規模を見積もってください。

メッセージが届かない場合は、フィルターの階層や大文字小文字、サブスクライブの確認応答、トピックへのアクセス権限、[ワイルドカードの有効化設定](../../guides/configuration/mqtt.md#subscription-settings)を確認します。`#` によって `$SYS` へのアクセス権が付与されたり、認可が回避されたりすることはありません。重複するサブスクリプションはブローカーの動作やサブスクリプションオプションに応じて配信数に影響する可能性があります。アプリケーションでの重複排除にサブスクリプションの重複を使用しないでください。フィルターを比較する場合は、同時に実行するテストサブスクライバーに別々のクライアント ID を使用してください。
