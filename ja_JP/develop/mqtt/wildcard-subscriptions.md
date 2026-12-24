---
description: "MQTTのトピックフィルタルールを理解し、ワイルドカードサブスクライブを設計し、予期しないマッチング結果のトラブルシューティングを行います。"
---

# 複数トピックへのサブスクライブ

`+` はトピックレベル1つにマッチし、`#` はトピックとその子孫にマッチします。パブリッシュは具体的なトピック名に対して行い、ワイルドカードはサブスクライブフィルターに使用します。

このガイドではマッチングルールの確認、トピックフィルターの設計、サブスクライブのトラブルシューティング方法を説明します。CLIでのステップバイステップ演習と期待される結果は、[単一レベルマッチングの検証](../../get-started/topics-and-wildcards.md#verify-single-level-matching)および[多段階マッチングの検証](../../get-started/topics-and-wildcards.md#verify-multi-level-matching)を[トピックとワイルドカードの使い方](../../get-started/topics-and-wildcards.md)でご覧ください。クライアントはフィルターに対するサブスクライブ権限が必要であり、パブリッシャーは各トピックに対する権限が必要です。

MQTTX Desktopでワイルドカードサブスクライブを試すには、[ワイルドカードサブスクライブ](../../get-started/messaging/mqtt-wildcard-subscription.md)をご参照ください。

## フィルターの選択

| フィルター | マッチするもの | マッチしないもの |
| --- | --- | --- |
| `factory/+/temperature` | `factory/line1/temperature`、`factory/line2/temperature`、`factory//temperature` | `factory/temperature`、`factory/line1/device1/temperature` |
| `factory/#` | `factory`、`factory/temperature`、`factory/line1/device1/temperature` | `factory2/temperature` |
| `+` | `factory`のような1レベルの名前 | `factory/temperature`、`$`で始まる名前 |
| `#` | 任意の深さの通常のトピック名 | `$SYS/brokers`のように`$`で始まる名前 |
| `$SYS/#` | 明示的な`$SYS`プレフィックス以下のトピック | 通常のアプリケーショントピック |

`+` は必ず1レベル全体を占めなければならず、`sensor+` は無効です。`#` は最後のレベル全体でなければならず、`sensor/#/temperature` や `sensor/bedroom#` は無効です。空のレベルも重要で、`factory//temperature` は2番目のレベルが空であることを示します。トピックマッチングは大文字・小文字を区別し、末尾のスラッシュもトピック名を変えます。詳細は[MQTT 5のトピックルール](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Topic_Names_and)をご覧ください。

## フィルターの設計とトラブルシューティング

利用者の用途に合った最も狭いフィルターを使用してください。広範囲のフィルターはファンアウト、ネットワークトラフィック、クライアントのキュー圧力を増加させる可能性があります。ワイルドカードを本質的に本番環境に不適とせず、[ベンチマークガイド](../../guides/performance/benchmark-emqtt-bench.md)を用いてワークロードの規模を評価してください。

メッセージが届かない場合は、フィルターレベルや大文字・小文字、サブスクライブのアック、トピック権限、[ワイルドカードの有効化設定](../../guides/configuration/mqtt.md#subscription-settings)を確認してください。`#` は `$SYS` へのアクセス権を与えず、認可をバイパスしません。重複するサブスクライブはブローカーの動作やサブスクライブオプションによって配信回数を変えることがあるため、重複をアプリケーションの重複排除戦略として使用しないでください。フィルターを比較する際は、同時にテストするサブスクライバーごとに異なるクライアントIDを使用してください。
