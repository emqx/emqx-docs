# 統計とメトリクス

EMQXはメトリクス監視機能を提供しており、これにより運用・保守担当者は現在のサービス状況を監視し、システムの不具合の可能性をトラブルシューティングできます。

EMQXは監視状態を統計（Statistics）とメトリクス（Metrics）に分類しています。

- 統計は整数型のゲージで、メトリクスが要求された時点の単一の値を返します。
- メトリクスは整数型のカウンターで、送受信されたバイト数やメッセージ数などの単純な増減を測定します。

EMQXはユーザーに複数の方法で統計とメトリクスを閲覧する手段を提供しています。最も直接的にはEMQXダッシュボード上でこれらのデータを確認できます。ダッシュボードへのアクセスが不便な場合は、[REST API](#request-monitoring-status-via-rest-api)や[システムトピック](#get-monitoring-status-via-system-topics)のメッセージを通じてデータを取得することも可能です。さらに、監視機能を独自の監視システムと簡単に連携させることもできます。詳細は[Prometheusとの統合](./prometheus.md)をご覧ください。

## ダッシュボードで統計を確認する

EMQXダッシュボードの左側ナビゲーションメニューから **Monitoring** -> **Cluster Overview** をクリックします。**Cluster Overview** ページで **Nodes** タブをクリックし、ノード名をクリックすると右側に統計の詳細が表示されます。

<img src="./assets/node-statistics-ee.png" alt="ノード統計情報" style="zoom:45%;" />

統計には現在値と過去の最大値の2つの値が含まれます。例えば、現在のサブスクリプション数と過去の最大サブスクリプション数です。以下はEMQXの統計一覧です：

| 統計名                     | 説明                                                         |
| -------------------------- | ------------------------------------------------------------ |
| connections.count          | 現在の接続数                                                 |
| connections.max            | 過去の最大接続数                                             |
| live_connections.count     | 現在のライブ接続数                                           |
| live_connections.max       | 過去の最大ライブ接続数                                       |
| channels.count             | `sessions.count` と同じ                                     |
| channels.max               | `sessions.max` と同じ                                       |
| sessions.count             | 現在のセッション数                                           |
| sessions.max               | 過去の最大セッション数                                       |
| topics.count               | 現在のトピック数                                           |
| topics.max                 | 過去の最大トピック数                                       |
| suboptions.count           | `subscriptions.count` と同じ                                |
| suboptions.max             | `subscriptions.max` と同じ                                  |
| subscribers.count          | 現在のサブスクライバー数                                     |
| subscribers.max            | 過去の最大サブスクライバー数                                 |
| subscriptions.count        | 現在のサブスクリプション数（共有サブスクリプションを含む） |
| subscriptions.max          | 過去の最大サブスクリプション数                               |
| subscriptions.shared.count | 現在の共有サブスクリプション数                               |
| subscriptions.shared.max   | 過去の最大共有サブスクリプション数                           |
| retained.count             | 現在保持されているメッセージ数                               |
| retained.max               | 過去の最大保持メッセージ数                                   |
| delayed.count              | 現在遅延メッセージ数                                         |
| delayed.max                | 過去の最大遅延メッセージ数                                   |

## ダッシュボードでメトリクスを確認する

EMQXダッシュボードの左側ナビゲーションメニューから **Monitoring** -> **Cluster Overview** をクリックします。**Cluster Overview** ページで **Metrics** タブをクリックすると、クラスターまたは特定のノードのランタイムメトリクスを閲覧できます。

EMQXのメトリクスはカウンターとして実装されており、ノード起動以降の特定イベントの累積発生回数を記録します。これらのメトリクスは、運用者がシステムの挙動を観察し、負荷パターンを評価し、問題をトラブルシューティングするのに役立ちます。

ダッシュボードのメトリクスは以下のカテゴリに分類されています：

- **接続とセッションのメトリクス**：クライアント接続、セッション、アクセス制御イベント
- **ルールとアクション（シンク）のメトリクス**：データ統合のルールマッチングとアクション実行
- **メッセージングのメトリクス**：バイト数、パケット数、メッセージ数、配信統計

### 接続とセッションのメトリクス

このセクションではクラスターまたはノードのイベント関連メトリクスを表示します。対象は[クライアント接続](#connections)、[接続セッション](#sessions)、[クライアントアクセス](#access)です。

<img src="./assets/dashboard-event-metrics-ee.png" alt="ダッシュボードイベントメトリクス" style="zoom:50%;" />

<a id="connections"></a>

#### Connections（接続）

| メトリクス             | 説明                                                         |
| ---------------------- | ------------------------------------------------------------ |
| client.connack         | クライアントが受信した接続確認（`CONNACK`）メッセージの数    |
| client.connect         | クライアントからの接続要求数（成功・失敗を含む）              |
| client.connected       | 成功したクライアント接続数                                   |
| client.disconnected    | クライアントの切断数（正常・異常切断を含む）                  |
| client.subscribe       | 成功したサブスクライブ数                                     |
| client.unsubscribe     | 成功したサブスクリプション解除数                             |

<a id="sessions"></a>

#### Sessions（セッション）

| メトリクス            | 説明                                                         |
| --------------------- | ------------------------------------------------------------ |
| session.created       | 作成されたセッション数                                       |
| session.discarded     | 廃棄されたセッション数                                       |
| session.resumed       | 再開されたセッション数                                       |
| session.takenover     | 引き継がれたセッション数                                     |
| session.terminated    | 終了したセッション数                                         |

<a id="Metrics+-+Authentication+&amp;+Authorization"></a>
<a id="access"></a>

#### Access（アクセス）

| メトリクス                     | 説明                                                         |
| ------------------------------ | ------------------------------------------------------------ |
| authorization.allow            | クライアント認可成功の合計数。キャッシュヒット（認可結果取得）とポリシールールにマッチした認可要求の合計。 |
| authorization.deny             | クライアント認可失敗の合計数。キャッシュヒットとポリシールールにマッチしなかった認可要求の合計。 |
| authorization.matched.allow    | ルールにより許可されたクライアント認可数                       |
| authorization.matched.deny     | ルールにより拒否されたクライアント認可失敗数                   |
| authorization.nomatch          | いずれのルールにもマッチしなかったクライアント認可要求数       |
| authorization.cache_hit        | キャッシュにより認可結果（許可または拒否）を取得したクライアント数 |
| authorization.superuser        | スーパーユーザーとして認可されたクライアント数                 |
| client.auth.anonymous          | 匿名ログインしたクライアント数                                 |
| client.authenticate            | トリガーされた認証回数                                         |
| client.authorize               | トリガーされた認可回数                                         |

#### バン（禁止）とフラッピング検出

これらのメトリクスは、アクティブなバンエントリによって拒否された接続試行や、フラッピング検出によって作成された一時的なバンを追跡します。

| メトリクス                      | 説明                                                         |
| ------------------------------- | ------------------------------------------------------------ |
| client.banned                  | クライアントがアクティブなバンエントリにマッチし接続試行が拒否された回数 |
| flapping.detected.clientid     | クライアントIDに対してフラッピングが検出され一時的バンが発生した回数 |
| flapping.detected.username     | ユーザー名に対してフラッピングが検出され一時的バンが発生した回数   |
| flapping.detected.peerhost     | 送信元IPアドレスに対してフラッピングが検出され一時的バンが発生した回数 |

`client.banned` にカウントされた接続試行は、EMQXが非成功の `CONNACK` 理由コードで接続を拒否するため、`packets.connack.error` も増加します。

### ルールとアクション（シンク）

このセクションはデータ統合に関連するメトリクスを提供し、ルールのマッチ回数やアクション（シンク）の実行回数を把握できます。

これらのメトリクスはルールの有効性評価、下流データフローの監視、全体的なデータ統合利用状況の評価に役立ちます。

![dashboard-integration-metrics](./assets/rule-action-metrics.png)

#### ルール

| メトリクス       | 説明                                                         |
| ---------------- | ------------------------------------------------------------ |
| rules.matched    | メッセージやイベントがルールエンジンを通過した際にルールが正常にマッチした回数 |

#### アクション（シンク）

| メトリクス          | 説明                                                         |
| ------------------- | ------------------------------------------------------------ |
| actions.executed    | ルールマッチにより実行されたアクション（シンク）の回数       |
| actions.messages    | アクション実行で処理されたメッセージ数。単一のアクション実行が複数メッセージのバッチ処理を行うため、この値は `actions.executed` 以上となる。 |

### メッセージング

**Metrics** ページをスクロールすると、[バイト数](#bytes)、[パケット数](#packets)、[メッセージ](#message-publish-packet)、[配信](#delivery)に関するメトリクスを確認できます。

<img src="./assets/dashboard-messaging-metrics-ee.png" alt="ダッシュボードメッセージングメトリクス" style="zoom:50%;" />

<a id="bytes"></a>

#### バイト数

| メトリクス          | 説明                           |
| ------------------- | ------------------------------ |
| bytes.received      | 受信したバイト数               |
| bytes.sent          | 送信したバイト数               |

<a id="packets"></a>

#### パケット数

| メトリクス                      | 説明                                                         |
| ------------------------------- | ------------------------------------------------------------ |
| packets.received               | 受信したパケット数                                           |
| packets.sent                   | 送信したパケット数                                           |
| packets.connect.received       | 受信したCONNECTパケット数                                    |
| packets.connack.auth_error     | 理由コード0x86および0x87のCONNACKメッセージ送信数          |
| packets.connack.error          | 理由コード0x00以外のCONNACKパケット送信数。この値は `packets.connack.auth_error` 以上となる。 |
| packets.connack.sent           | 送信したCONNACKパケット数                                   |
| packets.publish.received       | 受信したPUBLISHパケット数                                   |
| packets.publish.sent           | 送信したPUBLISHパケット数                                   |
| packets.publish.inuse          | パケット識別子が使用中の受信PUBLISHパケット数               |
| packets.publish.auth_error     | ACLチェックに失敗した受信PUBLISHパケット数                   |
| packets.publish.error          | パブリッシュできなかった受信PUBLISHパケット数               |
| packets.puback.received        | 受信したPUBACKパケット数                                    |
| packets.puback.sent            | 送信したPUBACKパケット数                                    |
| packets.puback.inuse           | 識別子が使用中の受信PUBACKメッセージ数                       |
| packets.puback.missed          | 不明な識別子の受信PUBACKパケット数                           |
| packets.pubrec.received        | 受信したPUBRECパケット数                                    |
| packets.pubrec.sent            | 送信したPUBRECパケット数                                    |
| packets.pubrec.inuse           | 識別子が使用中の受信PUBRECメッセージ数                       |
| packets.pubrec.missed          | 不明な識別子の受信PUBRECパケット数                           |
| packets.pubrel.received        | 受信したPUBRELパケット数                                    |
| packets.pubrel.sent            | 送信したPUBRELパケット数                                    |
| packets.pubrel.missed          | 不明な識別子の受信PUBRELパケット数                           |
| packets.pubcomp.received       | 受信したPUBCOMPパケット数                                   |
| packets.pubcomp.sent           | 送信したPUBCOMPパケット数                                   |
| packets.pubcomp.inuse          | 識別子が使用中の受信PUBCOMPメッセージ数                      |
| packets.pubcomp.missed         | 失われたPUBCOMPパケット数                                   |
| packets.subscribe.received     | 受信したSUBSCRIBEパケット数                                 |
| packets.subscribe.error        | 失敗したサブスクリプションを含む受信SUBSCRIBEパケット数     |
| packets.subscribe.auth_error   | ACLチェックに失敗した受信SUBACKパケット数                    |
| packets.suback.sent            | 送信したSUBACKパケット数                                    |
| packets.unsubscribe.received   | 受信したUNSUBSCRIBEパケット数                               |
| packets.unsubscribe.error      | 失敗したサブスクリプション解除を含む受信UNSUBSCRIBEパケット数 |
| packets.unsuback.sent          | 送信したUNSUBACKパケット数                                  |
| packets.pingreq.received       | 受信したPINGREQパケット数                                   |
| packets.pingresp.sent          | 送信したPINGRESPパケット数                                  |
| packets.disconnect.received    | 受信したDISCONNECTパケット数                                |
| packets.disconnect.sent        | 送信したDISCONNECTパケット数                                |
| packets.auth.received          | 受信したAUTHパケット数                                      |
| packets.auth.sent              | 送信したAUTHパケット数                                      |

<a id="message-publish-packet"></a>

#### メッセージ（PUBLISHパケット）

| メトリクス                      | 説明                                                         |
| ------------------------------- | ------------------------------------------------------------ |
| messages.acked                 | アック（ACK）されたメッセージ数                              |
| messages.delayed               | EMQXにより遅延パブリッシュのため保存されたメッセージ数       |
| messages.delivered             | EMQX内部でサブスクリプション処理に転送されたメッセージ数     |
| messages.dropped               | サブスクリプション処理に転送される前にEMQXで破棄されたメッセージ数の合計 |
| messages.dropped.no_subscribers | サブスクライバーが存在しないため破棄されたメッセージ数       |
| messages.dropped.await_pubrel_timeout | PUBREL待機タイムアウトにより破棄されたメッセージ数         |
| messages.dropped.quota_exceeded | クォータ超過（通常は接続数）により破棄されたメッセージ数     |
| messages.dropped.receive_maximum | Receive Maximumに達したため破棄されたメッセージ数           |
| messages.forward              | 他ノードに転送されたメッセージ数                             |
| messages.publish              | システムメッセージを除くパブリッシュされたメッセージ数       |
| messages.qos0.received        | 受信したQoS 0メッセージ数                                   |
| messages.qos1.received        | 受信したQoS 1メッセージ数                                   |
| messages.qos2.received        | 受信したQoS 2メッセージ数                                   |
| messages.qos0.sent            | クライアントに送信したQoS 0メッセージ数                      |
| messages.qos1.sent            | クライアントに送信したQoS 1メッセージ数                      |
| messages.qos2.sent            | クライアントに送信したQoS 2メッセージ数                      |
| messages.received             | 受信したメッセージの合計数。`messages.qos0.received`、`messages.qos1.received`、`messages.qos2.received` の合計に等しい |
| messages.sent                 | クライアントに送信したメッセージ数。`messages.qos0.sent`、`messages.qos1.sent`、`messages.qos2.sent` の合計に等しい |

EMQX 6.3.4以降、[遅延パブリッシュ](../../get-started/messaging/mqtt-delayed-publish.md)を使用するRepublishアクションは、EMQXがメッセージをキューに入れた時点で成功とカウントされ、配信前にカウントされます。

- **キューイング時**：キューに入れた時点でEMQXは `messages.received` と対応するQoS受信カウンターをインクリメントします。
- **拒否時**：遅延キューが満杯、またはパブリッシュ処理中にメッセージがブロックされた場合、EMQXはアクションを失敗とカウントし、いずれのカウンターもインクリメントしません。

RepublishアクションでキューイングされたメッセージはダッシュボードおよびライセンスのTPSメトリクスに寄与し、TPSアラームに影響を与える可能性があります。

<a id="delivery"></a>

#### 配信

| メトリクス                      | 説明                                                         |
| ------------------------------- | ------------------------------------------------------------ |
| delivery.dropped               | 配信中に破棄されたメッセージの合計数                         |
| delivery.dropped.expired       | メッセージの有効期限切れにより配信中に破棄されたメッセージ数 |
| delivery.dropped.no_local      | `No Local` サブスクリプションオプションにより配信中に破棄されたメッセージ数 |
| delivery.dropped.qos0_msg      | `mqueue_store_qos0` が `false` に設定されているため配信中に破棄されたQoS 0メッセージ数 |
| delivery.dropped.queue_full    | 配信キューが満杯のため配信中に破棄されたメッセージ数         |
| delivery.dropped.too_large     | 長さ制限超過により配信中に破棄されたメッセージ数             |

<a id="request-monitoring-status-via-rest-api"></a>

## REST APIによる監視状態の取得

APIを通じてメトリクスや統計情報を取得することも可能です。UIの左側ナビゲーションメニューから **Metrics** をクリックすると、このAPIリクエストを実行できます。EMQX APIの利用方法については[REST API](../api.md)をご参照ください。

<img src="./assets/metrics-api-doc.png" alt="メトリクスAPIドキュメント" style="zoom:35%;" />

<a id="get-monitoring-status-via-system-topics"></a>

## システムトピック経由で監視状態を取得

EMQXは稼働状況、メッセージ統計、クライアントのオンライン・オフラインイベントに関するメッセージをシステムトピックを通じて定期的にパブリッシュします。クライアントはトピック名の前に `$SYS/` プレフィックスを付けてシステムトピックをサブスクライブできます。各種システムトピックの詳細は[システムトピック](./mqtt-system-topics.md)をご覧ください。

システムトピックの設定はダッシュボードで行えます。左側ナビゲーションメニューから **Management** -> **MQTT Settings** をクリックし、**System Topic** タブを選択してください。

<img src="./assets/system-topic-setting.png" alt="システムトピック設定" style="zoom:40%;" />

- **Messages publish interval**：`$SYS` トピック送信の時間間隔を設定します。
- **Heartbeat interval**：ハートビートメッセージ送信の時間間隔を設定します。
- **Client connected notification**：デフォルトで有効。クライアント接続時のイベントメッセージをパブリッシュします。
- **Client disconnected notification**：デフォルトで有効。クライアント切断時のイベントメッセージをパブリッシュします。
- **Client subscribed notification**：デフォルトで無効。有効にするとクライアントのトピックサブスクライブ時のイベントメッセージをパブリッシュします。
- **Client unsubscribed notification**：デフォルトで無効。有効にするとクライアントのトピックサブスクリプション解除時のイベントメッセージをパブリッシュします。
