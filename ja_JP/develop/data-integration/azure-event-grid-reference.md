---
description: "証明書認証、セッションID、トピック権限、およびEMQX接続設定を構成します。"
---

# Azure Event Grid MQTT 統合リファレンス

証明書認証、セッションID、トピック権限、およびEMQX接続設定を構成します。

## 範囲

この統合はEvent Gridの**MQTTネームスペースブローカー**を使用します。Azure Event HubsやHTTP Event Gridのイベントパブリッシュとは別です。SinkとSourceの両方が利用可能です。詳細は[送信](azure-event-grid.md)または[受信](azure-event-grid-receive.md)を参照してください。

## 認証とセッション

ドキュメント化されたX.509パスの場合、クライアント証明書／秘密鍵を証明書システムで生成またはプロビジョニングし、対応するクライアントIDまたはCAチェーンをEvent Gridに登録します。ネームスペースはクライアントの秘密鍵をエクスポートしません。

クライアント認証名はMQTTの**Username**に指定します。ただし、ネームスペースが別の証明書フィールドから派生するように設定されている場合は例外です。**Client ID**はセッションを識別し、同時セッション間で一意でなければなりません。認証名とClient IDは互換性がありません。セッション保持が必要な場合は安定したClient IDを使用し、認証名ごとの許可セッション数が構成済みのEMQXノードおよびプールをカバーしていることを確認してください。

Event GridはMQTT TCPリスナーにTLSを要求します。EMQXのコネクターはEvent Gridが他のクライアントトランスポートも提供しているにもかかわらずTCP/TLSをサポートします。現在の認証の選択肢と制約については、[MicrosoftのMQTT認証](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-client-authentication)および[MQTTサポート](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-support)を参照してください。

## トピック権限とQoS

トピックスペースとその権限バインディングは、パブリッシュとサブスクライブを独立して認可します。例で使用されている正確なトピックに対して両方のIDをテストしてください。Event GridはMQTT 3.1.1およびMQTT 5.0をQoS 0および1でサポートします。QoS 2を表示する一般的なMQTTコントロールは、このサービスでの有効性を示すものではありません。

複数のSource接続には、トピックスペース設定が許可する場合、`$share/emqx-docs/devices/event-grid-test/messages`のような共有サブスクリプショングループを使用してください。共有サブスクリプションは配信を分散しますが、複数接続の通常のサブスクリプションはそれぞれコピーを受信します。受信したメッセージを同じフィルターのアウトゴーイングにルーティングすることは避けてください。

## Client IDとメッセージマッピング

コネクターは[MQTTコネクターの生成および静的Client IDルール](data-bridge-mqtt-reference.md#configure-static-client-ids)に従います。静的IDが明示的に割り当てられたノードのみがその接続を開始します。Sinkの場合、`${payload}`はペイロードを保持し、`${topic}`はローカルMQTTトピックです。Sourceの場合は、`azure/${topic}`でRepublishし、`${payload}`はリモートトピックをローカルプレフィックスの下に保持します。

## 詳細設定

### コネクター詳細設定

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| Message Retry Interval | メッセージ配信失敗時の再試行間隔。 | `15`秒 |
| Bridge Mode | 有効にすると、コネクターはMQTTブリッジモードを使用し、リモートブローカーに接続がブリッジであることを通知します。 | 無効 |
| Max Inflight | 1接続あたり同時に未アックのメッセージ最大数。 | `32` |
| Connection Pool Size | Azure Event Gridへの同時MQTT接続数。スループット向上のために増やせます。 | `8` |
| Connect Timeout | Azure Event GridへのTCP接続確立時の最大待機時間。 | `10`秒 |
| Start Timeout | 自動起動リソースが正常になるまでの最大待機時間。 | `5`秒 |
| Health Check Interval | コネクターが接続の自動ヘルスチェックを実行する頻度。 | `15`秒 |
| Health Check Timeout | 各ヘルスチェックの最大完了許容時間。 | `60`秒 |

### Sink詳細設定

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| Buffer Pool Size | EMQXとAzure Event Grid間のデータフローを処理するバッファワーカープロセス数。高負荷時のスループット向上に増やせます。 | `16` |
| Request TTL | バッファ内でリクエストが有効な最大時間。キュー内または未アックで送信済みのリクエストがこの期間を超えると破棄されます。 | `45`秒 |
| Health Check Interval | Sinkが接続の自動ヘルスチェックを実行する頻度。 | `15`秒 |
| Health Check Interval Jitter | 複数ノードが同時にチェックするのを防ぐため、ヘルスチェック間隔に加えるランダム遅延。複数のActionやSourceが同じコネクターを共有する場合に有用。 | `0`ミリ秒 |
| Health Check Timeout | 各Sinkヘルスチェックの最大完了許容時間。 | `60`秒 |
| Max Buffer Queue Size | 各バッファワーカーが保持できる最大バイト数。ワークロードがバーストを発生させる場合は増やしてください。 | `256`MB |
| Query Mode | `async`はAzure Event Gridの書き込み確認を待たずにEMQXがパブリッシュを続行。`sync`は確認を待ってから進行。Asyncはスループットが高いが順序が乱れる可能性あり。 | `Async` |
| Inflight Window | 同時に許可される未アックリクエストの最大数。**Query Mode**が`async`の場合、これを`1`に設定するとこの層での同時リクエストを制限できるが、複数接続やルート間の順序保証はしません。 | `100` |

### Source詳細設定

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| Health Check Interval | Sourceが接続の自動ヘルスチェックを実行する頻度。 | `15`秒 |
| Health Check Interval Jitter | 複数ノードが同時にチェックするのを防ぐため、ヘルスチェック間隔に加えるランダム遅延。複数のActionやSourceが同じコネクターを共有する場合に有用。 | `0`ミリ秒 |
| Health Check Timeout | 各Sourceヘルスチェックの最大完了許容時間。 | `60`秒 |

## 配信境界

QoSは各MQTTホップを表します。Event Gridによるアック、EMQXでのSource処理、最終MQTTサブスクライバーへの配信は異なるチェックポイントです。複数接続、再試行、セッションにより重複や順序に影響があります。[共有配信動作](delivery.md)を参照してください。
