---
description: "証明書認証、セッション ID、トピック権限、EMQX 接続設定を構成します。"
---

# Azure Event Grid MQTT データ統合リファレンス

証明書認証、セッション ID、トピック権限、EMQX 接続設定を構成します。

<a id="scope"></a>

## 適用範囲

この統合では Event Grid の **MQTT 名前空間ブローカー**を使用します。Azure Event Hubs や HTTP による Event Grid イベントの発行とは別の機能です。Sink と Source の両方が利用できます。[送信](azure-event-grid.md)または[受信](azure-event-grid-receive.md)の手順に従ってください。

<a id="authentication-and-sessions"></a>

## 認証とセッション

ここで説明する X.509 認証方式では、証明書管理システムでクライアント証明書と秘密鍵を生成またはプロビジョニングし、対応するクライアント ID または CA チェーンを Event Grid に登録します。名前空間からクライアントの秘密鍵をエクスポートすることはできません。

名前空間が別の証明書フィールドから認証名を取得するよう設定されている場合を除き、MQTT の **Username** にクライアント認証名を指定します。**Client ID** はセッションを識別し、同時に存在するセッション間で一意である必要があります。認証名とは異なります。セッション保持に必要な場合は固定のクライアント ID を使用し、認証名ごとの許容セッション数が設定した EMQX ノードとプールをカバーすることを確認してください。

Event Grid の MQTT TCP リスナーには TLS が必須です。Event Grid は他のクライアントトランスポートも提供していますが、EMQX のコネクターは TCP/TLS に対応しています。最新の認証方式と制約については、Microsoft の [MQTT 認証](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-client-authentication)と [MQTT サポート](https://learn.microsoft.com/en-us/azure/event-grid/mqtt-support)をご覧ください。

<a id="topic-permissions-and-qos"></a>

## トピック権限と QoS

トピックスペースとその権限バインディングにより、パブリッシュとサブスクライブが個別に認可されます。例で使用する正確なトピックに対して両方の ID をテストしてください。Event Grid は MQTT 3.1.1 と MQTT 5.0 の QoS 0 および 1 に対応しています。汎用 MQTT コントロールに QoS 2 が表示されても、このサービスでは使用できません。

複数の Source 接続を使用する場合、トピックスペースの設定で許可されていれば、`$share/emqx-docs/devices/event-grid-test/messages` のような共有サブスクリプショングループを使用します。共有サブスクリプションは配信を分散しますが、複数の接続で通常のサブスクリプションを使用すると、それぞれがメッセージのコピーを受信します。受信メッセージを一致する送信フィルターに再ルーティングしないようにしてください。

<a id="client-ids-and-message-mapping"></a>

## クライアント ID とメッセージマッピング

コネクターは [MQTT コネクターの自動生成および静的クライアント ID のルール](data-bridge-mqtt-reference.md#configure-static-client-ids)に従います。静的 ID を明示的に割り当てたノードのみが該当する接続を開始します。Sink では `${payload}` によりペイロードが保持され、`${topic}` はローカル MQTT トピックを表します。Source では `azure/${topic}` と `${payload}` を使用して再パブリッシュすることで、ローカルのプレフィックス付きでリモートトピックを保持します。

<a id="advanced-settings"></a>

## 詳細設定

<a id="connector-advanced-settings"></a>

### コネクターの詳細設定

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| Message Retry Interval | メッセージ配信が失敗した場合の再試行間隔。 | `15` 秒 |
| Bridge Mode | 有効にするとコネクターが MQTT ブリッジモードを使用し、リモートブローカーにブリッジ接続であることを通知します。 | 無効 |
| Max Inflight | 接続ごとに同時に処理できる未確認メッセージの最大数。 | `32` |
| Connection Pool Size | Azure Event Grid への同時 MQTT 接続数。スループットを向上させるにはこの値を増やします。 | `8` |
| Connect Timeout | Azure Event Grid との TCP 接続確立時の最大待機時間。 | `10` 秒 |
| Start Timeout | コネクターがリクエストを受け付ける前に、自動起動したリソースが正常になるまで待機する最大時間。 | `5` 秒 |
| Health Check Interval | コネクターが接続の自動ヘルスチェックを実行する間隔。 | `15` 秒 |
| Health Check Timeout | 各ヘルスチェックの最大許容時間。 | `60` 秒 |

<a id="sink-advanced-settings"></a>

### Sink の詳細設定

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| Buffer Pool Size | EMQX と Azure Event Grid 間のデータフローを処理するバッファワーカープロセス数。高負荷時のスループットを向上させるにはこの値を増やします。 | `16` |
| Request TTL | リクエストがバッファ内で有効な最大時間。この時間を超えると、キュー内で待機中または送信済みで未確認のいずれの場合も破棄されます。 | `45` 秒 |
| Health Check Interval | Sink が接続の自動ヘルスチェックを実行する間隔。 | `15` 秒 |
| Health Check Interval Jitter | 複数ノードが同時にチェックするのを防ぐため、ヘルスチェック間隔に追加されるランダムな遅延。複数のアクションまたは Source が同じコネクターを共有する場合に役立ちます。 | `0` ミリ秒 |
| Health Check Timeout | 各 Sink ヘルスチェックの最大許容時間。 | `60` 秒 |
| Max Buffer Queue Size | 各バッファワーカーが保持できる最大バイト数。デフォルト容量を超える突発的な負荷が発生する場合は、この値を増やします。 | `256` MB |
| Query Mode | `async` では Azure Event Grid が各書き込みを確認するのを待たずに EMQX がパブリッシュを続け、`sync` では確認を待ってから続けます。非同期モードはスループットが高くなりますが、配信順序が入れ替わる場合があります。 | `Async` |
| Inflight Window | 同時に処理できる未確認リクエストの最大数。**Query Mode** が `async` の場合、`1` に設定するとこのレイヤーでの同時リクエスト数が制限されます。複数の接続やルートにまたがる順序は保証されません。 | `100` |

<a id="source-advanced-settings"></a>

### Source の詳細設定

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| Health Check Interval | Source が接続の自動ヘルスチェックを実行する間隔。 | `15` 秒 |
| Health Check Interval Jitter | 複数ノードが同時にチェックするのを防ぐため、ヘルスチェック間隔に追加されるランダムな遅延。複数のアクションまたは Source が同じコネクターを共有する場合に役立ちます。 | `0` ミリ秒 |
| Health Check Timeout | 各 Source ヘルスチェックの最大許容時間。 | `60` 秒 |

<a id="delivery-boundaries"></a>

## 配信の保証範囲

QoS は各 MQTT ホップに適用されます。Event Grid による確認、EMQX での Source 処理、最終的な MQTT サブスクライバーへの配信はそれぞれ別の確認ポイントです。複数の接続、再試行、セッションは重複や順序に影響する場合があります。[共通の配信動作](delivery.md)をご覧ください。
