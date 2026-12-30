# 統計とメトリクス

EMQXはメトリクス監視機能を提供しており、運用・保守担当者はこれを基に現在のサービス状況を監視し、システムの不具合の可能性をトラブルシュートできます。

EMQXは監視状態を統計（Statistics）とメトリクス（Metrics）に分類しています。

- 統計は整数型のゲージで、メトリクス要求時点の単一の値を返します。
- メトリクスは整数型のカウンターで、送受信されたバイト数やメッセージ数などの単純な増減を計測します。

EMQXはユーザーに統計とメトリクスを閲覧する複数の方法を提供しています。最も直接的にはEMQXダッシュボードでこれらのデータを確認できます。ダッシュボードへのアクセスが困難な場合は、[REST API](#request-monitoring-status-via-rest-api)や[システムトピック](#get-monitoring-status-via-system-topics)のメッセージを通じてデータを取得可能です。さらに、監視機能を独自の監視システムと簡単に統合することもできます。詳細は[Prometheusとの統合](./prometheus.md)をご覧ください。

## ダッシュボードで統計を確認する

EMQXダッシュボードの左ナビゲーションメニューから **Monitoring** -> **Cluster Overview** をクリックします。**Cluster Overview** ページで **Nodes** タブを選択し、ノード名をクリックすると右側に統計の詳細が表示されます。

<img src="./assets/node-statistics-ee.png" alt="ノード統計情報" style="zoom:45%;" />

統計は現在値と過去の最大値の2つの値を含みます。例えば、現在のサブスクリプション数と過去の最大サブスクリプション数です。以下はEMQXの統計一覧です。

| 統計名                     | 説明                                                         |
| -------------------------- | ------------------------------------------------------------ |
| connections.count          | 現在の接続数                                                 |
| connections.max            | 過去の最大接続数                                             |
| live_connections.count     | 現在ライブ状態の接続数                                       |
| live_connections.max       | 過去の最大ライブ接続数                                       |
| channels.count             | `sessions.count` と同じ                                     |
| channels.max               | `sessions.max` と同じ                                       |
| sessions.count             | 現在のセッション数                                           |
| sessions.max               | 過去の最大セッション数                                       |
| topics.count               | 現在のトピック数                                             |
| topics.max                 | 過去の最大トピック数                                         |
| suboptions.count           | `subscriptions.count` と同じ                                 |
| suboptions.max             | `subscriptions.max` と同じ                                   |
| subscribers.count          | 現在のサブスクライバー数                                     |
| subscribers.max            | 過去の最大サブスクライバー数                                 |
| subscriptions.count        | 現在のサブスクリプション数（共有サブスクリプション含む）   |
| subscriptions.max          | 過去の最大サブスクリプション数                               |
| subscriptions.shared.count | 現在の共有サブスクリプション数                               |
| subscriptions.shared.max   | 過去の最大共有サブスクリプション数                           |
| retained.count             | 現在保持されているメッセージ数                               |
| retained.max               | 過去の最大保持メッセージ数                                   |
| delayed.count              | 現在遅延中のメッセージ数                                     |
| delayed.max                | 過去の最大遅延メッセージ数                                   |

## ダッシュボードでメトリクスを確認する

EMQXダッシュボードの左ナビゲーションメニューから **Monitoring** -> **Cluster Overview** をクリックします。**Cluster Overview** ページで **Metrics** タブを選択すると、クラスターまたは特定のノードのランタイムメトリクスを閲覧できます。

EMQXのメトリクスはカウンターとして実装されており、ノード起動以降の特定イベントの累積発生回数を記録します。これらのメトリクスは、システム挙動の観察、負荷パターンの評価、問題のトラブルシュートに役立ちます。

ダッシュボードのメトリクスは以下のカテゴリに分類されています。

- **接続およびセッションメトリクス**：クライアント接続、セッション、アクセス制御イベント
- **ルールおよびアクション（シンク）メトリクス**：ルールマッチングとデータ統合のアクション実行
- **メッセージングメトリクス**：バイト数、パケット数、メッセージ数、配信統計

### 接続およびセッションメトリクス

このセクションでは、クラスターまたはノードのイベント関連メトリクスを表示します。対象は[クライアント接続](#connections)、[接続セッション](#sessions)、[クライアントアクセス](#access)です。

<img src="./assets/dashboard-event-metrics-ee.png" alt="ダッシュボードイベントメトリクス" style="zoom:50%;" />

#### 接続（Connections）

| メトリクス             | 説明                                                         |
| ---------------------- | ------------------------------------------------------------ |
| client.connack         | クライアントが受信した接続確認（`CONNACK`）メッセージ数     |
| client.connect         | クライアントからの接続要求数（成功・失敗を含む）             |
| client.connected       | 成功したクライアント接続数                                   |
| client.disconnected    | クライアント切断数（正常・異常切断を含む）                   |
| client.subscribe       | 成功したサブスクリプション数                                 |
| client.unsubscribe     | 成功したサブスクリプション解除数                             |

#### セッション（Sessions）

| メトリクス            | 説明                                                         |
| --------------------- | ------------------------------------------------------------ |
| session.created       | 作成されたセッション数                                       |
| session.discarded     | 廃棄されたセッション数                                       |
| session.resumed       | 再開されたセッション数                                       |
| session.takenover     | 乗っ取られたセッション数                                     |
| session.terminated    | 終了されたセッション数                                       |

#### アクセス（Access）

| メトリクス                     | 説明                                                         |
| ------------------------------ | ------------------------------------------------------------ |
| authorization.allow            | クライアント認可成功の総数（キャッシュヒットとポリシールールにマッチした認可リクエストの合計） |
| authorization.deny             | クライアント認可失敗の総数（キャッシュヒットとポリシールールにマッチしなかった認可リクエストの合計） |
| authorization.matched.allow    | ルールに基づくクライアント認可成功数                         |
| authorization.matched.deny     | ルールにより拒否されたクライアント認可失敗数                 |
| authorization.nomatch          | いずれのルールにもマッチしなかったクライアント認可リクエスト数 |
| authorization.cache_hit        | キャッシュにより認可結果（許可または拒否）を取得したクライアント数 |
| authorization.superuser        | スーパーユーザーとして認可されたクライアント数               |
| client.auth.anonymous          | 匿名ログインしたクライアント数                               |
| client.authenticate            | 認証がトリガーされた回数                                     |
| client.authorize               | 認可がトリガーされた回数                                     |

#### バン（禁止）およびフラッピング検出

これらのメトリクスは、アクティブなバンエントリによって拒否された接続試行や、フラッピング検出によって作成された一時的なバンを追跡します。

| メトリクス                     | 説明                                                         |
| ------------------------------ | ------------------------------------------------------------ |
| client.banned                  | クライアントがアクティブなバンエントリにマッチしたため拒否された接続試行数 |
| flapping.detected.clientid     | クライアントIDに対してフラッピングが検出され、一時的なバンが発生した回数 |
| flapping.detected.username     | ユーザー名に対してフラッピングが検出され、一時的なバンが発生した回数   |
| flapping.detected.peerhost     | 発信元IPアドレスに対してフラッピングが検出され、一時的なバンが発生した回数 |

`client.banned` にカウントされた接続試行は、EMQXが非成功の `CONNACK` 理由コードで接続を拒否するため、`packets.connack.error` も増加します。

### ルールおよびアクション（シンク）

このセクションはデータ統合に関連するメトリクスを提供し、ルールのマッチ回数やアクション（シンク）の実行回数を把握できます。

これらのメトリクスはルールの有効性評価、下流のデータフロー監視、全体的なデータ統合利用状況の評価に役立ちます。

![ダッシュボード統合メトリクス](./assets/rule-action-metrics.png)

#### ルール（Rules）

| メトリクス       | 説明                                                         |
| ---------------- | ------------------------------------------------------------ |
| rules.matched    | ルールエンジンを通過するメッセージやイベントがルールに成功裏にマッチした回数 |

#### アクション（シンク）

| メトリクス          | 説明                                                         |
| ------------------- | ------------------------------------------------------------ |
| actions.executed    | ルールマッチにより実行されたアクション（シンク）の回数       |
| actions.messages    | アクション実行で処理されたメッセージ数。単一のアクション実行が複数メッセージのバッチを処理するため、この値は `actions.executed` 以上となる。 |

### メッセージング

**Metrics** ページをスクロールすると、[バイト数](#bytes)、[パケット数](#packets)、[メッセージ](#message-publish-packet)、[配信](#delivery)に関するメトリクスが表示されます。

<img src="./assets/dashboard-messaging-metrics-ee.png" alt="ダッシュボードメッセージングメトリクス" style="zoom:50%;" />

#### バイト数（Bytes）

| メトリクス          | 説明                           |
| ------------------- | ------------------------------ |
| bytes.received      | 受信したバイト数               |
| bytes.sent          | 送信したバイト数               |

#### パケット数（Packets）

| メトリクス                      | 説明                                                         |
| ------------------------------- | ------------------------------------------------------------ |
| packets.received                | 受信したパケット数                                           |
| packets.sent                    | 送信したパケット数                                           |
| packets.connect.received        | 受信したCONNECTパケット数                                    |
| packets.connack.auth_error      | 理由コード0x86および0x87のCONNACKメッセージ送信数          |
| packets.connack.error           | 理由コードが0x00以外のCONNACKパケット送信数。この値は `packets.connack.auth_error` 以上。 |
| packets.connack.sent            | 送信したCONNACKパケット数                                   |
| packets.publish.received        | 受信したPUBLISHパケット数                                   |
| packets.publish.sent            | 送信したPUBLISHパケット数                                   |
| packets.publish.inuse           | パケット識別子が占有された受信PUBLISHパケット数             |
| packets.publish.auth_error      | ACLチェックに失敗した受信PUBLISHパケット数                   |
| packets.publish.error           | パブリッシュできなかった受信PUBLISHパケット数               |
| packets.puback.received         | 受信したPUBACKパケット数                                    |
| packets.puback.sent             | 送信したPUBACKパケット数                                    |
| packets.puback.inuse            | 識別子が占有された受信PUBACKメッセージ数                     |
| packets.puback.missed           | 不明な識別子の受信PUBACKパケット数                           |
| packets.pubrec.received         | 受信したPUBRECパケット数                                    |
| packets.pubrec.sent             | 送信したPUBRECパケット数                                    |
| packets.pubrec.inuse            | 識別子が占有された受信PUBRECメッセージ数                     |
| packets.pubrec.missed           | 不明な識別子の受信PUBRECパケット数                           |
| packets.pubrel.received         | 受信したPUBRELパケット数                                    |
| packets.pubrel.sent             | 送信したPUBRELパケット数                                    |
| packets.pubrel.missed           | 不明な識別子の受信PUBRELパケット数                           |
| packets.pubcomp.received        | 受信したPUBCOMPパケット数                                   |
| packets.pubcomp.sent            | 送信したPUBCOMPパケット数                                   |
| packets.pubcomp.inuse           | 識別子が占有された受信PUBCOMPメッセージ数                    |
| packets.pubcomp.missed          | 失われたPUBCOMPパケット数                                   |
| packets.subscribe.received      | 受信したSUBSCRIBEパケット数                                 |
| packets.subscribe.error         | 失敗したサブスクリプションを含む受信SUBSCRIBEパケット数     |
| packets.subscribe.auth_error    | ACLチェックに失敗した受信SUBACKパケット数                    |
| packets.suback.sent             | 送信したSUBACKパケット数                                    |
| packets.unsubscribe.received    | 受信したUNSUBSCRIBEパケット数                               |
| packets.unsubscribe.error       | 失敗したサブスクリプション解除を含む受信UNSUBSCRIBEパケット数 |
| packets.unsuback.sent           | 送信したUNSUBACKパケット数                                  |
| packets.pingreq.received        | 受信したPINGREQパケット数                                   |
| packets.pingresp.sent           | 送信したPINGRESPパケット数                                  |
| packets.disconnect.received     | 受信したDISCONNECTパケット数                                |
| packets.disconnect.sent         | 送信したDISCONNECTパケット数                                |
| packets.auth.received           | 受信したAUTHパケット数                                      |
| packets.auth.sent               | 送信したAUTHパケット数                                      |

#### メッセージ（PUBLISHパケット）

| メトリクス                     | 説明                                                         |
| ------------------------------ | ------------------------------------------------------------ |
| messages.acked                | アック（ACK）されたメッセージ数                             |
| messages.delayed              | EMQXにより遅延パブリッシュとして保存されたメッセージ数       |
| messages.delivered            | EMQXが内部的にサブスクリプション処理に転送したメッセージ数 |
| messages.dropped              | EMQXがサブスクリプション処理に転送する前に破棄したメッセージ総数 |
| messages.dropped.no_subscribers | サブスクライバー不在により破棄されたメッセージ数           |
| messages.dropped.await_pubrel_timeout | PUBREL待機タイムアウトにより破棄されたメッセージ数       |
| messages.dropped.quota_exceeded | クォータ超過（通常は接続数）により破棄されたメッセージ数   |
| messages.dropped.receive_maximum | Receive Maximum到達により破棄されたメッセージ数            |
| messages.forward              | 他ノードに転送されたメッセージ数                             |
| messages.publish              | システムメッセージを除くパブリッシュされたメッセージ数       |
| messages.qos0.received        | 受信したQoS 0メッセージ数                                   |
| messages.qos1.received        | 受信したQoS 1メッセージ数                                   |
| messages.qos2.received        | 受信したQoS 2メッセージ数                                   |
| messages.qos0.sent            | クライアントに送信したQoS 0メッセージ数                     |
| messages.qos1.sent            | クライアントに送信したQoS 1メッセージ数                     |
| messages.qos2.sent            | クライアントに送信したQoS 2メッセージ数                     |
| messages.received             | 受信したメッセージ総数。`messages.qos0.received`、`messages.qos1.received`、`messages.qos2.received` の合計 |
| messages.sent                 | クライアントに送信したメッセージ数。`messages.qos0.sent`、`messages.qos1.sent`、`messages.qos2.sent` の合計 |

[遅延パブリッシュ](../../get-started/messaging/mqtt-delayed-publish.md)を用いたRepublishアクションは、EMQXがメッセージをキューに入れた時点で成功とカウントされ、配信前に以下のようにカウントされます。

- **キューイング時**：EMQXは `messages.received` と対応するQoS受信カウンターをインクリメントします。
- **拒否時**：遅延キューが満杯、またはパブリッシュ処理中にメッセージがブロックされた場合、アクションは失敗とカウントされ、いずれのカウンターも増加しません。

RepublishアクションでキューイングされたメッセージはダッシュボードおよびライセンスのTPSメトリクスに寄与し、TPSアラームに影響を与える可能性があります。

#### 配信（Delivery）

| メトリクス                     | 説明                                                         |
| ------------------------------ | ------------------------------------------------------------ |
| delivery.dropped              | 配信中に破棄されたメッセージ総数                             |
| delivery.dropped.expired      | メッセージの有効期限切れにより配信中に破棄されたメッセージ数 |
| delivery.dropped.no_local     | `No Local` サブスクリプションオプションにより配信中に破棄されたメッセージ数 |
| delivery.dropped.qos0_msg     | `mqueue_store_qos0` が `false` に設定されているため配信中に破棄されたQoS 0メッセージ数 |
| delivery.dropped.queue_full   | 配信キューが満杯のため配信中に破棄されたメッセージ数         |
| delivery.dropped.too_large    | 長さ制限超過により配信中に破棄されたメッセージ数             |

## REST APIによる監視状態の取得

メトリクスと統計はAPIを通じても取得可能です。UIの左ナビゲーションメニューで **Metrics** をクリックすると、このAPIリクエストを実行します。EMQX APIの利用方法は[REST API](../api.md)をご参照ください。

<img src="./assets/metrics-api-doc.png" alt="メトリクスAPIドキュメント" style="zoom:35%;" />

## システムトピックによる監視状態の取得

EMQXは稼働状況、メッセージ統計、クライアントのオンライン・オフラインイベントに関するメッセージをシステムトピックを通じて定期的にパブリッシュします。クライアントはトピック名の前に `$SYS/` プレフィックスを付けてシステムトピックをサブスクライブできます。システムトピックの種類については[システムトピック](./mqtt-system-topics.md)をご覧ください。

システムトピックの設定はダッシュボードで行えます。左ナビゲーションメニューから **Management** -> **MQTT Settings** をクリックし、**System Topic** タブを選択してください。

<img src="./assets/system-topic-setting.png" alt="システムトピック設定" style="zoom:40%;" />

- **Messages publish interval**：`$SYS` トピックの送信間隔を設定します。
- **Heartbeat interval**：ハートビートメッセージの送信間隔を設定します。
- **Client connected notification**：デフォルトで有効。クライアント接続時のイベントメッセージがパブリッシュされます。
- **Client disconnected notification**：デフォルトで有効。クライアント切断時のイベントメッセージがパブリッシュされます。
- **Client subscribed notification**：デフォルトで無効。有効にするとクライアントのトピックサブスクライブ時のイベントメッセージがパブリッシュされます。
- **Client unsubscribed notification**：デフォルトで無効。有効にするとクライアントのトピックサブスクリプション解除時のイベントメッセージがパブリッシュされます。
