# MQTT 設定

[MQTT](https://mqtt.org/) は、モノのインターネット（IoT）デバイスを接続するための軽量なパブリッシュ／サブスクライブメッセージングプロトコルです。EMQX は MQTT 3.1、3.1.1、および 5.0 をサポートしています。

このページでは、EMQX における MQTT プロトコルの動作設定について、パケット検証と制限、サブスクリプション、遅延パブリッシュ、キープアライブ処理、セッション設定などを説明します。

## 基本的な MQTT 設定

このセクションでは、パケットサイズ、クライアントIDの長さ、トピックレベル、QoS（サービス品質）、トピックエイリアス、リテンションに関する MQTT プロトコルの動作を決定する設定項目を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定した場合、設定ファイルの同項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定した場合、ダッシュボードからの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

:::

**設定例:**

```hocon
mqtt {
  max_packet_size = 1MB
  max_connect_packet_size = 1MB
  max_connect_user_properties = 100
  max_clientid_len = 65535
  max_topic_levels = 128
  max_qos_allowed = 2
  max_topic_alias = 65535
  retain_available = true
  strict_mode = true
}  
```

各項目の説明は以下の通りです。

| **設定項目**               | ダッシュボード表示名          | **説明**                                                    | **デフォルト値** | **設定可能値**          |
| -------------------------- | ----------------------------- | ------------------------------------------------------------ | ---------------- | ----------------------- |
| `max_packet_size`          | Max Packet Size               | MQTT クライアントと EMQX 間でメッセージ送信に使用される MQTT パケットの最大サイズを設定します。 | `1MB`            |                         |
| `max_connect_packet_size`  | Max CONNECT Packet Size       | CONNECT パケットの最大サイズを設定します。CONNECT パケットは `max_connect_packet_size` と `max_packet_size` の両方の制限内である必要があります。制限を超えると EMQX は接続を切断します。EMQX 6.3.3 以降で利用可能。 | `1MB`            |                         |
| `max_connect_user_properties` <Badge type="tip" text="6.3.3+" /> | Max CONNECT User Properties | MQTT 5.0 の CONNECT パケット内の CONNECT および Will プロパティセクションに含まれるユーザープロパティの最大ペア数を設定します。いずれかのセクションが制限を超えると、EMQX は CONNECT パケットを拒否し接続を切断します。カウント制限は CONNECT パケットにのみ適用されます。パケットサイズは `max_connect_packet_size` と `max_packet_size` の両方の制限を受けます。<br /><br />`infinity` に設定するとカウント制限を無効化します。ランタイム変更は変更後に確立された接続にのみ適用される場合があります。 | `100`            | 非負整数、`infinity`     |
| `max_clientid_len`         | Max Client ID Length          | MQTT クライアントIDの最大長を設定します。長すぎるクライアントIDによる問題を防止できます。 | `65535`          | `23` - `65535`           |
| `max_topic_levels`         | Max Topic Levels              | MQTT トピックの階層レベルの最大数を設定します。 | `128`            | `1` - `35`               |
| `max_qos_allowed`          | Max QoS                      | MQTT メッセージに許可される最大の QoS（サービス品質）レベルを設定します。 |                  |                         |
| `max_topic_alias`          | Max Topic Alias               | MQTT セッションで使用可能なトピックエイリアスの最大数を設定します。トピック名の代わりに短いエイリアスを使うことでパケットサイズを削減します。 | `65535`          | `1` - `65535`            |
| `retain_available`         | Retain Available             | MQTT のリテインメッセージ機能を有効にするかどうかを設定します。リテインメッセージはトピックに最後にパブリッシュされたメッセージを保持し、新規サブスクライバーが最新メッセージを受信できるようにします。 | `true`           | `true`, `false`          |
| `strict_mode`              | Strict Mode                  | 受信した MQTT パケットに対して追加のプロトコル準拠チェックを適用するかどうかを設定します。チェックに失敗したパケットはクライアント接続を切断します。 | `true`           | `true`, `false`          |

### 厳格な MQTT パケット検証

EMQX 6.3.0 以降、`strict_mode = true` がデフォルトで有効になっており、以下のような不正な MQTT パケットを EMQX は拒否します。

- 無効な MQTT 固定ヘッダーフラグの組み合わせ
- MQTT 3.1.1 の CONNECT パケットで、Username Flag なしに Password Flag が立っている場合
- クライアントID、トピック名、ユーザー名、パスワード、Will トピック、MQTT 5.0 の文字列プロパティなどのフィールドに無効な UTF-8 文字列（ヌル文字や禁止された制御文字を含む）
- MQTT プロトコルで非ゼロが要求される Packet Identifier がゼロの場合

不正なパケットを検出すると、EMQX はクライアント接続を切断し、`info` レベルで `frame_parse_error` ログを理由付きで記録します。MQTT 5.0 クライアントには可能な場合、理由コード `0x81`（Malformed Packet）付きの CONNACK または DISCONNECT パケットを送信します。MQTT 3.1 および 3.1.1 クライアントは理由コードなしで切断されます。

::: warning 厳格モードでは UTF-8 エンコードされたパスワードが必要です

MQTT 仕様では CONNECT パケットのパスワードフィールドはバイナリデータとして定義されており、任意のバイト列を含めることができます。しかし、厳格モードが有効な場合、EMQX はこのフィールドを UTF-8 文字列として検証します。無効な UTF-8 や制御文字を含むパスワードは CONNECT パケット拒否および接続切断の原因となります。

バイナリパスワード（生のハッシュバイトやバイナリトークンなど）を送信する必要があるクライアントには、以下のように専用ゾーンとリスナー設定を用いて厳格モードを無効化することを推奨します。厳格モードを無効化すると、厳格モードでのみ適用される他のチェックも無効になります。

:::

既存クライアントがこれらの MQTT プロトコル要件を満たさない場合、一時的に厳格モードのプロトコル準拠チェックを無効化できます。

```bash
mqtt.strict_mode = false
```

特定のレガシークライアントのみ厳格モードチェックを無効にするには、ゾーンを設定し専用リスナーに割り当てます。

```bash
zones.legacy_clients {
  mqtt.strict_mode = false
}

listeners.tcp.legacy {
  bind = "0.0.0.0:1884"
  zone = legacy_clients
}
```

他のリスナー経由で接続するクライアントは引き続き厳格検証が適用されます。ゾーンの詳細は [Zone Override](./configuration.md#zone-override) を参照してください。

### クライアント統計情報更新間隔 <Badge type="tip" text="6.3.4+" />

`mqtt.stats_emit_interval` は、EMQX がアクティブな MQTT 接続の統計情報を更新する頻度を制御します。デフォルトは `15s` です。以前は `mqtt.idle_timeout` がこの間隔に使われていましたが、EMQX 6.3.4 以降は `mqtt.idle_timeout` は新規接続の `CONNECT` パケット受信待ち時間の制限にのみ使われます。

EMQX はこの間隔で、ダッシュボードや REST API が報告するセッションメトリクス（メッセージキュー長 `mqueue_len`、インフライトメッセージ数 `inflight_cnt` など）を更新します。

TCP/TLS 接続では、バイトカウンター（`recv_oct`、`send_oct`）もこの間隔で更新されます。WebSocket 接続では送受信時にバイトカウンターが更新されます。パケット・メッセージカウンターは送受信時に更新されます。

`mqtt.idle_timeout` を更新間隔として使っていた場合は、各ノードの `etc/base.hocon` に `mqtt.stats_emit_interval` を設定してください。以下の例は更新間隔を 10 秒に短縮します。更新間隔が短いほど、TCP/TLS 接続のソケット統計取得頻度が増加します。

```hocon
mqtt.stats_emit_interval = 10s
```

### MQTT 接続プロセスの最小ヒープサイズ <Badge type="tip" text="6.3.4+" />

`mqtt.min_heap_size` は TCP/TLS リスナーの新規 MQTT 接続プロセスの最小ヒープサイズを設定します。グローバルまたはゾーン単位で設定可能です。デフォルトは 233 ワードです。Erlang ランタイムがサポートされるヒープサイズに切り上げます。変更は新規接続にのみ適用されます。

## サブスクリプション設定

EMQX におけるサブスクリプションとは、クライアントが EMQX のトピックにサブスクライブすることを指します。クライアントがトピックにサブスクライブすると、そのトピックにパブリッシュされたメッセージを受信できます。

このセクションでは、共有サブスクリプション、ワイルドカードサブスクリプション、排他サブスクリプションの設定方法を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定した場合、設定ファイルの同項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定した場合、ダッシュボードからの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

:::

**設定例:**

```bash
mqtt {
	wildcard_subscription = true
  exclusive_subscription = false
  shared_subscription = true
  shared_subscription_strategy  =  round_robin
}
```

各項目の説明は以下の通りです。

| **設定項目**                 | ダッシュボード表示名              | **説明**                                                    | **デフォルト値** | **設定可能値**                                              |
| ---------------------------- | --------------------------------- | ------------------------------------------------------------ | ---------------- | ------------------------------------------------------------ |
| `wildcard_subscription`      | Wildcard Subscription Available   | ワイルドカード（`+`、`#`）を使い、複数トピックを単一のサブスクリプションでサブスクライブ可能にするかを設定します。 | `true`           | `true`, `false`                                              |
| `exclusive_subscription`     | Exclusive Subscription            | 排他サブスクリプションを有効にするかを設定します。排他サブスクリプションは、1つのトピックに対して同時に1クライアントのみがサブスクライブ可能です。 | `true`           | `true`, `false`                                              |
| `shared_subscription`        | Shared Subscription Available     | 共有サブスクリプションを有効にするかを設定します。共有サブスクリプションは複数クライアントでトピックのサブスクリプションを共有します。 | `true`           | `true`, `false`                                              |
| `shared_subscription_strategy` |                                 | 共有サブスクリプションでメッセージを複数クライアントに配信する際の振り分け戦略を設定します。`shared_subscription` が `true` の場合のみ必要です。 | `round_robin`    | - `random`（ランダムにサブスクライバーへ配信）<br /><br />- `round_robin`（ラウンドロビン方式でサブスクライバーを選択）<br /><br />- `sticky`（最後に選択したサブスクライバーに配信し続ける。切断時まで）<br /><br />- `hash`（`clientIds` のハッシュでサブスクライバーを選択） |

## 遅延パブリッシュ設定

遅延パブリッシュ機能は、クライアントがメッセージのパブリッシュを指定時間遅延させることを可能にします。この機能は、特定の時間にメッセージをパブリッシュしたい場合や特定条件を満たしたときにパブリッシュしたい場合に有用です。

このセクションでは、遅延パブリッシュの有効化方法と遅延メッセージの最大数設定を紹介します。

**設定例:**

```bash
delay {
  delayed_publish_enabled = true
  max_delayed_messages = 0
}
```

各項目の説明は以下の通りです。

- `delayed_publish_enabled` は遅延パブリッシュ機能を有効にするかを設定します。デフォルト値は `true`、設定可能値は `true`、`false` です。
- `max_delayed_messages` は許可する遅延メッセージの最大数を設定します。デフォルト値は `0` です。

## キープアライブ設定

キープアライブは 2 バイトの整数で、秒単位の時間間隔を表します。これは、MQTT クライアントと EMQX 間の接続をデータ送信がなくても維持するための仕組みです。クライアントが EMQX に接続する際、CONNECT パケットの可変ヘッダのキープアライブ値を 0 以外に設定すると、双方でキープアライブ機能が有効になります。詳細は [MQTT キープアライブパラメータとは？](https://www.emqx.com/en/blog/mqtt-keep-alive) を参照してください。

MQTT 5.0 プロトコルによると、キープアライブを有効にしたクライアントに対し、サーバーはキープアライブ時間の 1.5 倍の間クライアントから MQTT 制御パケットを受信しなければ、ネットワーク接続を切断しなければなりません。そこで EMQX はクライアントのキープアライブタイムアウトを定期的にチェックするための設定 `keepalive_multiplier` を導入しています。デフォルト値は `1.5` です。

```bash
keepalive_multiplier = 1.5
```

タイムアウト計算式は以下の通りです。

$$
\text{Keep Alive} \times \text{keepalive\_multiplier}
$$

### 動的キープアライブ調整

車載ネットワーク（T-Box）やモバイル IoT のようなシナリオでは、MQTT クライアントは「アクティブ状態」（頻繁な通信）と「スリープ状態」（低消費電力の待機）を切り替えます。固定のキープアライブ値では両方のニーズを同時に満たせません。

- 短いキープアライブはアクティブ時の切断検知を迅速にしますが、デバイスが駐車中やアイドル時に過剰なハートビート通信とバッテリー消費を引き起こします。
- 長いキープアライブはスリープ時の通信量を減らしますが、アクティブ時の切断検知が遅れます。

EMQX は `$SETOPTS/` システムトピックを使ったクライアント単位の動的キープアライブ調整をサポートします。クライアントはこれらのトピックにパブリッシュして自身のブローカー側キープアライブ許容値を更新できます。あるいは権限のあるバックエンドサービスが複数クライアントを一括更新できます。MQTT 接続の切断や再交渉なしに適用され、メモリ上のアクティブセッションにのみ反映され永続化されません。

::: warning リスナーのマウントポイントとの非互換性

動的キープアライブ調整は、[マウントポイント](./listener.md#mountpoint) が設定されたリスナー経由のクライアントには機能しません。EMQX はマウントポイント適用後に `$SETOPTS/` プレフィックスを判定するため、更新はマウントされたリテラルトピックへの通常メッセージとしてルーティングされ、クライアントにはエラーが通知されません。

:::

#### 単一クライアント更新：`$SETOPTS/mqtt/keepalive`

クライアントはこのトピックにパブリッシュして自身のブローカー側キープアライブタイムアウトを更新します。EMQX はパブリッシュ元セッションからクライアントIDを自動取得します。

**ペイロード:** 非負整数（秒）の文字列

```text
300
```

**有効範囲:** `0`～`65535` 秒。`0` はそのセッションのキープアライブチェックを無効化します。`65535` を超える値は `65535` にクランプされます。クライアントのゾーンに `mqtt.server_keepalive` が設定されている場合は、両者の最小値が有効値となります。

**利用例:** 車両が駐車状態に入る際、T-Box クライアントが `$SETOPTS/mqtt/keepalive` に `300` をパブリッシュします。EMQX はブローカー側キープアライブ許容値を 300 秒（デフォルトの `1.5×` 倍数をかけた実効アイドルタイムアウトは 450 秒）に延長し、リモートコマンド配信のために MQTT 接続を維持します。なおこれはブローカー側のタイムアウトのみ調整し、クライアントの実際の PINGREQ 間隔は変わりません。ハートビート通信量を減らすにはクライアント側もキープアライブ間隔を延長する必要があります。

#### 一括更新：`$SETOPTS/mqtt/keepalive-bulk`

バックエンドサービスがこのトピックにパブリッシュして複数クライアントのキープアライブを一括更新します。

**ペイロード:** JSON 配列。各要素は以下を含みます。

| フィールド名 | 型     | 必須 | 説明                         |
| ------------ | ------ | ---- | ---------------------------- |
| `clientid`   | 文字列 | はい | 対象 MQTT クライアントID      |
| `keepalive`  | 整数   | はい | 新しいキープアライブ間隔（秒、0～65535） |

```json
[
  { "clientid": "tbox-001", "keepalive": 300 },
  { "clientid": "tbox-002", "keepalive": 60 }
]
```

一括更新は非同期処理され、クラスター対応です。EMQX は各対象クライアントが存在するノードを特定し、ノード間 RPC で更新を適用します。内部キューに 10 件以上の一括リクエストが溜まると追加リクエストは破棄され、警告ログが記録されます。

#### アクセス制御

2 つのトピックは細かい ACL をサポートするために分けられています。

- 認証済みクライアントに `$SETOPTS/mqtt/keepalive` へのパブリッシュを許可し、各デバイスが自身のキープアライブを調整可能にする。
- `$SETOPTS/mqtt/keepalive-bulk` は信頼できるバックエンドサービスのみに制限する。

:::tip
信頼できないクライアントに `$SETOPTS/mqtt/keepalive` へのパブリッシュ権限を与えないでください。キープアライブを `0` に設定すると、そのセッションのキープアライブチェックが完全に無効化されます。また極端に大きな値は切断検知を遅らせ、ブローカーリソースを消費し続ける原因となります。
:::

両トピックにパブリッシュされたメッセージは EMQX によってインターセプトされ消費され、ルーティングされずサブスクライバーには配信されません。

## セッション設定

MQTT におけるセッションとは、クライアントとブローカー間の接続状態を指します。EMQX では、クライアントが接続するとサブスクライブやメッセージ受信、パブリッシュが可能なセッションが確立されます。

このセクションではセッションの設定方法を紹介します。

**設定例:**

```hocon
mqtt {
    max_subscriptions = infinity
    upgrade_qos = false
    max_inflight = 32
    retry_interval = infinity
    max_awaiting_rel = 100
    await_rel_timeout = 300s
    session_expiry_interval = 2h
    max_session_expiry_interval = infinity
    max_mqueue_len = 1000
    mqueue_priorities = disabled
    mqueue_default_priority = lowest
    mqueue_store_qos0 = true
    force_shutdown {
      max_mailbox_size = 1000
      max_heap_size = 32MB
    }
    force_gc {
      count  =  16000
      bytes  =  16MB
    }
  }
```

各項目の説明は以下の通りです。

| **設定項目**                     | ダッシュボード表示名           | **説明**                                                    | **デフォルト値**                                            | **設定可能値**                 |
| -------------------------------- | ------------------------------ | ------------------------------------------------------------ | ------------------------------------------------------------ | ----------------------------- |
| `max_subscriptions`              | Max Subscriptions              | クライアントが持てる最大サブスクリプション数を設定します。 | `infinity`                                                   | `1` - `infinity`              |
| `upgrade_qos`                    | Upgrade QoS                   | パブリッシュ後にメッセージの QoS（サービス品質）レベルをアップグレード可能にするか設定します。 | `false`（無効）                                              | `true`, `false`               |
| `max_inflight`                   | Max Inflight                  | EMQX が同時に配信可能な未アックの QoS 1 および QoS 2 メッセージ数を制限します。MQTT 5.0 クライアントはこの値とクライアントの `Receive Maximum` の小さい方が適用されます。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `32`                                                         | `1` - `65535`                 |
| `retry_interval`                 | Retry Interval               | クライアント接続中に未アックの QoS 1 および QoS 2 メッセージを再送信する間隔を設定します。詳細は [Message Retransmission](../../develop/design/retransmission.md#basic-configuration) を参照。 | `infinity`                                                   | duration または `infinity`     |
| `max_awaiting_rel`               | Max Awaiting PUBREL          | セッション内で `PUBREL` 受信またはタイムアウトまで保留可能な QoS 2 メッセージ数を設定します。制限超過時は新規 QoS 2 `PUBLISH` リクエストをエラーコード `147(0x93)` で拒否します。MQTT の `PUBREL` は QoS 2 メッセージ配信の制御パケットです。 | `100`                                                        | `1` - `infinity`              |
| `await_rel_timeout`              | Max Awaiting PUBREL TIMEOUT  | QoS 2 メッセージの `PUBREL` 受信待機時間を設定します。制限超過時はパケットIDを解放し警告ログを出力します。<br />注意：`PUBREL` 受信有無にかかわらず QoS 2 メッセージは転送されます。 | `300s`（単位：秒）                                          | --                            |
| `session_expiry_interval`        | Session Expiry Interval      | クライアント切断後に EMQX がセッションを保持する期間を設定します。`Clean Session = false` で接続した MQTT 3.1 および 3.1.1 クライアントに適用されます。MQTT 5.0 クライアントは CONNECT プロパティ `Session-Expiry-Interval` で設定し、`max_session_expiry_interval` の制限を受けます。<br />デフォルトのインメモリセッションストアでは、切断セッションは期間中メモリに保持されます。以下の警告も参照してください。 | `2h`                                                         | --                            |
| `max_session_expiry_interval`    | Max Session Expiry Interval  | MQTT 5.0 クライアントが CONNECT/DISCONNECT パケットの `Session-Expiry-Interval` プロパティで要求できる最大セッション有効期限を制限します。接続時に長い値を要求した場合はこの値にクランプされ、CONNACK の同プロパティに返されます。DISCONNECT で長い値を送信した場合も同様にクランプされます。MQTT 3.1 および 3.1.1 クライアントには影響しません。EMQX 6.3.0 以降で利用可能。 | `infinity`（無制限）                                        | duration または `infinity`     |
| `max_mqueue_len`                | Max Message Queue Length     | インメモリセッションのメッセージキューの最大メッセージ数を設定します。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `1000`                                                       | `0` - `infinity`              |
| `mqueue_priorities`             | Topic Priorities             | トピック優先度を設定します。ここで設定すると `mqueue_default_priority` の設定を上書きします。 | `disabled` <br />セッションは `mqueue_default_priority` の優先度を使用 | `disabled` または `1` - `255`  |
| `mqueue_default_priority`       | Default Topic Priorities     | デフォルトのトピック優先度を設定します。                        | `lowest`                                                     | `highest`、`lowest`           |
| `mqueue_store_qos0`             | Store QoS 0 Message          | クライアント切断中や接続が輻輳している間に、QoS 0 メッセージをインメモリセッションのメッセージキューに保存するか制御します。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `true`                                                       | `true`, `false`               |
| `force_shutdown`                | Enable Force Shutdown        | フォースシャットダウン機能を有効にするか設定します。メールボックスキュー長（`max_mailbox_size`）またはヒープサイズ（`max_heap_size`）が指定値に達するとクライアント接続プロセスを強制終了します。 | `true`                                                       | `true`, `false`               |
| `force_shutdown.max_mailbox_size` | Max Mailbox Size             | フォースシャットダウンをトリガーする最大メールボックスキュー長を設定します。 | `1000`                                                       | `1` - `infinity`              |
| `force_shutdown.max_heap_size`  | Max Heap Size                | フォースシャットダウンをトリガーする最大ヒープサイズを設定します。 | `32MB`                                                       | --                            |
| `force_gc`                     | --                           | 指定されたメッセージ数（`count`）または受信バイト数（`bytes`）に達した場合に強制ガベージコレクションを有効にするか設定します。 | `true`                                                       | `true`, `false`               |
| `force_gc.count`               | --                           | 強制ガベージコレクションをトリガーする受信メッセージ数を設定します。 | `16000`                                                      | `0` - `infinity`              |
| `force_gc.bytes`               | --                           | 強制ガベージコレクションをトリガーする受信バイト数を設定します。 | `16MB`<br />単位：MB                                         | --                            |

::: warning 切断セッションのメモリコスト

デフォルトのインメモリセッションストアでは、セッション有効期限がゼロより大きい場合、クライアント切断時にセッションは削除されません。EMQX はクライアント再接続または有効期限切れまで、セッション、サブスクリプション、メッセージキューをメモリに保持します。クライアントが有効期限内に再接続しない場合、ノード上の切断セッション数はおおよそクライアント切断率×有効期限となります。

切断後のセッション保持は永続セッションの意図された挙動です。ワークロードに応じて十分なメモリを割り当てるか、セッション状態をディスクに保存する [durable sessions](../durability/durability_introduction.md) の利用を推奨します。

:::

:::tip

MQTT 設定をダッシュボードで行う場合は、ダッシュボード左メニューの **Management** -> **MQTT Settings** をクリックしてください。ダッシュボードで設定した場合、設定ファイルの同項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定した場合、ダッシュボードからの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

:::

::: tip

EMQX はカスタマイズニーズに対応するため、さらに多くの設定項目を提供しています。詳細は [EMQX Enterprise Configuration Manual for Enterprise](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/) を参照してください。

:::
