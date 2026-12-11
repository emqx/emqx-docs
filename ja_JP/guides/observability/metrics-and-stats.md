# 統計情報とメトリクス

EMQXはメトリクス監視機能を提供しており、運用・保守担当者はこれに基づいて現在のサービス状況を監視し、システムの不具合の可能性をトラブルシューティングできます。

EMQXは監視状態を統計情報とメトリクスに分類しています。

- 統計情報は整数型のゲージで、メトリクスが要求された時点の単一の値を返します。
- メトリクスは整数型のカウンターで、送受信されたバイト数やメッセージ数などの単純な増減を測定します。

EMQXはユーザーに複数の統計情報およびメトリクスの閲覧方法を提供しています。最も直接的にはEMQXダッシュボードでこれらのデータを確認できます。ダッシュボードへのアクセスが不便な場合は、[REST API](#request-monitoring-status-via-rest-api)や[システムトピック](#get-monitoring-status-via-system-topics)のメッセージを通じてデータを取得することも可能です。さらに、監視機能を独自の監視システムと簡単に統合することもできます。詳細は[Prometheusとの統合](./prometheus.md)をご覧ください。

## ダッシュボードで統計情報を確認する

EMQXダッシュボードの左ナビゲーションメニューから **Monitoring** -> **Cluster Overview** をクリックします。**Cluster Overview** ページで **Nodes** タブをクリックし、ノード名をクリックすると右側に統計情報の詳細が表示されます。

<img src="./assets/node-statistics-ee.png" alt="ノード統計情報" style="zoom:45%;" />

統計情報には現在値と過去の最大値の2つの値が含まれます。例えば、現在のサブスクリプション数と過去の最大サブスクリプション数などです。以下はEMQXの統計情報一覧です。


| 統計情報                   | 説明                                                         |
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

EMQXダッシュボードの左ナビゲーションメニューから **Monitoring** -> **Cluster Overview** をクリックします。**Cluster Overview** ページで **Metrics** タブをクリックすると、クラスターまたは特定のノードのランタイムメトリクスを確認できます。

EMQXのメトリクスはカウンターとして実装されており、ノード起動以降の特定イベントの累積発生回数を記録します。これらのメトリクスは、運用者がシステムの挙動を観察し、負荷パターンを評価し、問題のトラブルシューティングに役立ちます。

ダッシュボード上のメトリクスは以下のカテゴリに分類されています：

- **接続およびセッションメトリクス**：クライアント接続、セッション、アクセス制御イベント
- **ルールおよびアクション（シンク）メトリクス**：ルールマッチングおよびデータ統合のためのアクション実行
- **メッセージングメトリクス**：バイト数、パケット数、メッセージ数、配信統計

### 接続およびセッションメトリクス

このセクションでは、クラスターまたはノードのイベント関連メトリクスを表示します。内容は[クライアント接続](#connections)、[接続セッション](#sessions)、および[クライアントアクセス](#access)を含みます。

<img src="./assets/dashboard-event-metrics-ee.png" alt="ダッシュボードイベントメトリクス" style="zoom:50%;" />

#### Connections（接続）

| メトリクス           | 説明                                                       |
| -------------------- | ---------------------------------------------------------- |
| client.connack       | クライアントが受信した接続確認（`CONNACK`）メッセージ数   |
| client.connect       | クライアントからの接続要求数（成功・失敗を含む）           |
| client.connected     | 成功したクライアント接続数                                 |
| client.disconnected  | クライアントの切断数（正常・異常切断を含む）               |
| client.subscribe     | 成功したサブスクライブ数                                   |
| client.unsubscribe   | 成功したサブスクライブ解除数                               |

#### Sessions（セッション）

| メトリクス           | 説明                                                       |
| -------------------- | ---------------------------------------------------------- |
| session.created      | 作成されたセッション数                                     |
| session.discarded    | 廃棄されたセッション数                                     |
| session.resumed      | 再開されたセッション数                                     |
| session.takenover    | 引き継がれたセッション数                                   |
| session.terminated   | 終了されたセッション数                                     |

#### Access（アクセス）

| メトリクス                     | 説明                                                                                         |
| ------------------------------ | -------------------------------------------------------------------------------------------- |
| authorization.allow            | クライアント認可成功の合計回数。キャッシュヒット（取得した認可結果）とポリシールールに対応した認可リクエストの合計。 |
| authorization.deny             | クライアント認可失敗の合計回数。キャッシュヒット（取得した認可結果）とポリシールールに対応しない認可リクエストの合計。 |
| authorization.matched.allow   | ルールに基づくクライアント認可成功回数                                                     |
| authorization.matched.deny    | ルールにより拒否されたクライアント認可失敗回数                                           |
| authorization.nomatch          | いずれのルールにもマッチしなかったクライアント認可リクエスト数                           |
| authorization.cache_hit        | キャッシュによって認可結果（許可または拒否）を取得したクライアント数                     |
| authorization.superuser        | スーパーユーザーとして認可されたクライアント数                                           |
| client.auth.anonymous          | 匿名でログインしたクライアント数                                                         |
| client.authenticate            | トリガーされた認証回数                                                                     |
| client.authorize               | トリガーされた認可回数                                                                     |

### ルールおよびアクション（シンク）

このセクションはデータ統合に関連するメトリクスを提供し、ルールのマッチ回数やアクション（シンク）の実行回数を把握できます。

これらのメトリクスはルールの有効性評価、下流データフローの監視、および全体的なデータ統合の利用状況評価に役立ちます。

![dashboard-integration-metrics](./assets/rule-action-metrics.png)

#### Rules（ルール）

| メトリクス       | 説明                                                       |
| ---------------- | ---------------------------------------------------------- |
| rules.matched    | ルールエンジンを通過するメッセージやイベントに対して、ルールが正常にマッチした回数 |

#### Actions（シンク）

| メトリクス          | 説明                                                       |
| ------------------- | ---------------------------------------------------------- |
| actions.executed    | ルールマッチにより実行されたアクション（シンク）の回数     |
| actions.messages   | アクション実行で処理されたメッセージ数。単一のアクション実行が複数メッセージのバッチ処理を行うため、この値は `actions.executed` 以上となる。 |

### メッセージング

**Metrics** ページをスクロールすると、[バイト数](#bytes)、[パケット数](#packets)、[メッセージ](#message-publish-packet)、および[配信](#delivery)に関するメトリクスを確認できます。

<img src="./assets/dashboard-messaging-metrics-ee.png" alt="ダッシュボードメッセージングメトリクス" style="zoom:50%;" />

#### Bytes（バイト数）

| メトリクス          | 説明                   |
| ------------------- | ---------------------- |
| bytes.received      | 受信したバイト数       |
| bytes.sent          | 送信したバイト数       |

#### Packets（パケット数）

| メトリクス                      | 説明                                                         |
| ------------------------------ | ------------------------------------------------------------ |
| packets.received               | 受信したパケット数                                           |
| packets.sent                   | 送信したパケット数                                           |
| packets.connect.received       | 受信したCONNECTパケット数                                   |
| packets.connack.auth_error     | 理由コード0x86および0x87のCONNACKメッセージ送信数          |
| packets.connack.error          | 0x00以外の理由コードのCONNACKパケット送信数。`packets.connack.auth_error`以上の値。 |
| packets.connack.sent           | 送信したCONNACKパケット数                                   |
| packets.publish.received       | 受信したPUBLISHパケット数                                   |
| packets.publish.sent           | 送信したPUBLISHパケット数                                   |
| packets.publish.inuse          | パケット識別子が占有された受信PUBLISHパケット数             |
| packets.publish.auth_error     | ACLチェックに失敗した受信PUBLISHパケット数                   |
| packets.publish.error          | パブリッシュできなかった受信PUBLISHパケット数               |
| packets.puback.received        | 受信したPUBACKパケット数                                    |
| packets.puback.sent            | 送信したPUBACKパケット数                                    |
| packets.puback.inuse           | 識別子が占有された受信PUBACKメッセージ数                     |
| packets.puback.missed          | 不明な識別子の受信PUBACKパケット数                           |
| packets.pubrec.received        | 受信したPUBRECパケット数                                    |
| packets.pubrec.sent            | 送信したPUBRECパケット数                                    |
| packets.pubrec.inuse           | 識別子が占有された受信PUBRECメッセージ数                     |
| packets.pubrec.missed          | 不明な識別子の受信PUBRECパケット数                           |
| packets.pubrel.received        | 受信したPUBRELパケット数                                    |
| packets.pubrel.sent            | 送信したPUBRELパケット数                                    |
| packets.pubrel.missed          | 不明な識別子の受信PUBRELパケット数                           |
| packets.pubcomp.received       | 受信したPUBCOMPパケット数                                   |
| packets.pubcomp.sent           | 送信したPUBCOMPパケット数                                   |
| packets.pubcomp.inuse          | 識別子が占有された受信PUBCOMPメッセージ数                    |
| packets.pubcomp.missed         | 失われたPUBCOMPパケット数                                   |
| packets.subscribe.received     | 受信したSUBSCRIBEパケット数                                 |
| packets.subscribe.error        | 失敗したサブスクリプションを含む受信SUBSCRIBEパケット数     |
| packets.subscribe.auth_error   | ACLチェックに失敗した受信SUBACKパケット数                    |
| packets.suback.sent            | 送信したSUBACKパケット数                                   |
| packets.unsubscribe.received   | 受信したUNSUBSCRIBEパケット数                               |
| packets.unsubscribe.error      | 失敗したサブスクリプション解除を含む受信UNSUBSCRIBEパケット数 |
| packets.unsuback.sent          | 送信したUNSUBACKパケット数                                 |
| packets.pingreq.received       | 受信したPINGREQパケット数                                  |
| packets.pingresp.sent          | 送信したPINGRESPパケット数                                 |
| packets.disconnect.received    | 受信したDISCONNECTパケット数                               |
| packets.disconnect.sent        | 送信したDISCONNECTパケット数                               |
| packets.auth.received          | 受信したAUTHパケット数                                     |
| packets.auth.sent              | 送信したAUTHパケット数                                     |

#### Message (PUBLISHパケット)

| メトリクス                          | 説明                                                         |
| --------------------------------- | ------------------------------------------------------------ |
| messages.acked                    | アック（ACK）されたメッセージ数                              |
| messages.delayed                  | EMQXにより遅延パブリッシュのために保存されたメッセージ数     |
| messages.delivered                | EMQX内部でサブスクリプション処理に転送されたメッセージ数     |
| messages.dropped                  | EMQXがサブスクリプション処理に転送する前に破棄したメッセージ数 |
| messages.dropped.no_subscribers   | サブスクライバーがいないため破棄されたメッセージ数           |
| messages.dropped.await_pubrel_timeout | PUBREL待機タイムアウトにより破棄されたメッセージ数           |
| messages.dropped.quota_exceeded   | クォータ超過（通常は接続数）により破棄されたメッセージ数     |
| messages.dropped.receive_maximum  | Receive Maximumに達したため破棄されたメッセージ数            |
| messages.forward                  | 他のノードに転送されたメッセージ数                           |
| messages.publish                  | システムメッセージを除くパブリッシュされたメッセージ数       |
| messages.qos0.received            | 受信したQoS 0メッセージ数                                   |
| messages.qos1.received            | 受信したQoS 1メッセージ数                                   |
| messages.qos2.received            | 受信したQoS 2メッセージ数                                   |
| messages.qos0.sent                | クライアントに送信したQoS 0メッセージ数                      |
| messages.qos1.sent                | クライアントに送信したQoS 1メッセージ数                      |
| messages.qos2.sent                | クライアントに送信したQoS 2メッセージ数                      |
| messages.received                 | 受信したメッセージの合計数。`messages.qos0.received`、`messages.qos1.received`、`messages.qos2.received`の合計と等しい |
| messages.sent                     | クライアントに送信したメッセージ数。`messages.qos0.sent`、`messages.qos1.sent`、`messages.qos2.sent`の合計と等しい |

EMQX 6.1.6以降、[遅延パブリッシュ](../../get-started/messaging/mqtt-delayed-publish.md)を使用するRepublishアクションは、EMQXがメッセージをキューに入れた時点で成功とカウントされ、配信前にカウントされます。

- **Queued（キューイング）**：キューイング時にEMQXは `messages.received` と対応するQoS受信カウンターをインクリメントします。
- **Rejected（拒否）**：遅延キューが満杯、またはパブリッシュ処理中にメッセージがブロックされた場合、EMQXはアクションを失敗とカウントし、いずれのカウンターもインクリメントしません。

Republishアクションによってキューイングされたメッセージは、ダッシュボードおよびライセンスのTPSメトリクスに寄与し、TPSアラームに影響を与える可能性があります。

#### Delivery（配信）

| メトリクス                      | 説明                                                         |
| ------------------------------ | ------------------------------------------------------------ |
| delivery.dropped               | 配信中に破棄されたメッセージの合計数                         |
| delivery.dropped.expired       | メッセージの有効期限切れにより配信中に破棄されたメッセージ数 |
| delivery.dropped.no_local      | `No Local`サブスクリプションオプションにより配信中に破棄されたメッセージ数 |
| delivery.dropped.qos0_msg      | メッセージキューが満杯のため配信中に破棄されたQoS 0メッセージ数 |
| delivery.dropped.queue_full    | メッセージキューが満杯のため配信中に破棄された非ゼロQoSレベルのメッセージ数 |
| delivery.dropped.too_large     | 長さ制限超過により配信中に破棄されたメッセージ数             |

## REST APIによる監視状態の取得

APIを通じてメトリクスおよび統計情報を取得することも可能です。UIの左ナビゲーションメニューで **Metrics** をクリックすると、このAPIリクエストを実行できます。EMQX APIの利用方法については[REST API](../api.md)をご参照ください。

<img src="./assets/metrics-api-doc.png" alt="メトリクスAPIドキュメント" style="zoom:35%;" />

## システムトピックによる監視状態の取得

EMQXは稼働状況、メッセージ統計、クライアントのオンライン・オフラインイベントに関するメッセージをシステムトピックを通じて定期的にパブリッシュします。クライアントはトピック名の前に `$SYS/` プレフィックスを付けることでシステムトピックをサブスクライブできます。システムトピックの種類の詳細は[システムトピック](./mqtt-system-topics.md)をご覧ください。

システムトピックの設定はダッシュボードで行えます。左ナビゲーションメニューから **Management** -> **MQTT Settings** をクリックし、**System Topic** タブを選択してください。

<img src="./assets/system-topic-setting.png" alt="システムトピック設定" style="zoom:40%;" />

- **Messages publish interval**：`$SYS` トピックの送信間隔を設定します。
- **Heartbeat interval**：ハートビートメッセージの送信間隔を設定します。
- **Client connected notification**：デフォルトで有効。クライアント接続時のイベントメッセージがパブリッシュされます。
- **Client disconnected notification**：デフォルトで有効。クライアント切断時のイベントメッセージがパブリッシュされます。
- **Client subscribed notification**：デフォルトで無効。有効にすると、クライアントのトピックサブスクライブ時のイベントメッセージがパブリッシュされます。
- **Client unsubscribed notification**：デフォルトで無効。有効にすると、クライアントのトピックサブスクライブ解除時のイベントメッセージがパブリッシュされます。
