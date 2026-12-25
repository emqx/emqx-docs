# MQTT 設定

[MQTT](https://mqtt.org/) は、IoT（Internet of Things）デバイスを接続するための軽量なパブリッシュ／サブスクライブメッセージングプロトコルです。EMQX は MQTT 3.1、3.1.1、および 5.0 をサポートしています。

本ページでは、EMQX における MQTT プロトコルの動作設定について、パケット検証や制限、サブスクリプション、遅延パブリッシュ、キープアライブ処理、セッションなどの設定方法を説明します。

## 基本的な MQTT 設定

このセクションでは、パケットサイズ、クライアントIDの長さ、トピックレベル数、QoS（サービス品質）、トピックエイリアス、保持機能に関する MQTT プロトコルの動作を決定する設定項目を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定を行うと、設定ファイル内の同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定がある場合、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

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

項目の説明は以下の通りです。

| **設定項目**                  | ダッシュボード UI           | **説明**                                                                                       | **デフォルト値** | **設定可能値**                   |
| ----------------------------- | -------------------------- | ---------------------------------------------------------------------------------------------- | ---------------- | ------------------------------- |
| `max_packet_size`             | Max Packet Size            | MQTT パケットは MQTT クライアントと EMQX 間でメッセージを送信するために使用されます。<br /><br />許可される最大 MQTT パケットサイズを設定します。 | `1MB`            |                                 |
| `max_connect_packet_size`     | Max CONNECT Packet Size    | CONNECT パケットの最大サイズを設定します。CONNECT パケットは `max_connect_packet_size` と `max_packet_size` の両方の制限内である必要があります。どちらかを超えると EMQX は接続を切断します。EMQX 6.3.3 以降で利用可能。 | `1MB`            |                                 |
| `max_connect_user_properties` <Badge type="tip" text="6.3.3+" /> | Max CONNECT User Properties | MQTT 5.0 の CONNECT パケット内の CONNECT および Will プロパティセクションに含まれる User Property ペアの最大数を設定します。いずれかのセクションが制限を超えると、EMQX は CONNECT パケットを拒否し接続を切断します。カウント制限は CONNECT パケットのみに適用されます。CONNECT パケットのサイズは `max_connect_packet_size` と `max_packet_size` の両方の制限を受けます。<br /><br />`infinity` に設定するとカウント制限を無効化します。ランタイム変更は変更後に確立された接続にのみ適用される場合があります。 | `100`            | 非負整数、`infinity`            |
| `max_clientid_len`            | Max Client ID Length       | MQTT クライアントIDの最大長を設定します。<br /><br />過度に長いクライアントIDの使用を防止できます。 | `65535`          | `23` - `65535`                  |
| `max_topic_levels`            | Max Topic Levels           | MQTT トピックはメッセージの整理と分類に使用されます。<br /><br />トピックの最大レベル数を設定します。 | `128`            | `1` - `35`                     |
| `max_qos_allowed`             | Max QoS                   | メッセージの信頼性と配信保証のレベルを決定する QoS（サービス品質）レベルの最大値を設定します。 |                  |                                 |
| `max_topic_alias`             | Max Topic Alias            | トピックエイリアスは、完全なトピック名の代わりに短いエイリアスを使うことで MQTT パケットのサイズを削減する方法です。<br /><br />MQTT セッションで使用可能なトピックエイリアスの最大数を設定します。 | `65535`          | `1` - `65535`                  |
| `retain_available`            | Retain Available           | 保持メッセージは、トピックに最後にパブリッシュされたメッセージを保存し、新規サブスクライバーが最新メッセージを受信できるようにします。<br /><br />MQTT の保持メッセージ機能を有効にするか設定します。 | `true`           | `true`, `false`                |
| `strict_mode`                 | Strict Mode                | 受信 MQTT パケットに対して追加のプロトコル準拠チェックを適用するか設定します。チェックに失敗したパケットはクライアント接続を切断します。 | `true`           | `true`, `false`                |

### 厳格な MQTT パケット検証

EMQX 6.3.0 以降、`strict_mode = true` がデフォルトで有効になっています。これにより、以下のような不正な MQTT パケットは EMQX により拒否されます。

- 無効な MQTT 固定ヘッダーフラグの組み合わせ
- MQTT 3.1.1 の CONNECT パケットにおいて、Username Flag なしで Password Flag が立っている場合
- クライアントID、トピック名、ユーザー名、パスワード、Will トピック、MQTT 5.0 の文字列プロパティなどのフィールドに無効な UTF-8 文字列（ヌル文字や禁止された制御文字を含む）
- MQTT プロトコルで非ゼロが要求される Packet Identifier がゼロの場合

不正なパケットを検出すると、EMQX はクライアント接続を切断し、`info` レベルで `frame_parse_error` ログを記録します。MQTT 5.0 クライアントには可能な場合、理由コード `0x81`（Malformed Packet）を含む CONNACK または DISCONNECT パケットを送信します。MQTT 3.1 および 3.1.1 クライアントは理由コードなしで切断されます。

::: warning 厳格モードでは UTF-8 エンコードされたパスワードが必要です

MQTT 仕様では CONNECT パケットのパスワードフィールドはバイナリデータとして定義されており、任意のバイトを含むことができます。  
しかし厳格モード有効時、EMQX はこのフィールドを UTF-8 文字列として検証します。無効な UTF-8 や制御文字を含む場合、EMQX は CONNECT パケットを拒否し接続を切断します。

バイナリパスワード（生のハッシュバイトやバイナリトークンなど）を送信する必要があるクライアントは、以下のように専用ゾーンとリスナー設定を用いて、そのクライアントのみ厳格モードを無効化してください。厳格モード無効化は他の厳格モード専用のチェックも無効にします。

:::

既存のクライアントがこれらの MQTT プロトコル要件に準拠していない場合、一時的に厳格モードのプロトコル準拠チェックを無効化できます。

```bash
mqtt.strict_mode = false
```

特定のレガシークライアントのみ厳格モードを無効化するには、ゾーンを設定し専用リスナーに割り当てます。

```bash
zones.legacy_clients {
  mqtt.strict_mode = false
}

listeners.tcp.legacy {
  bind = "0.0.0.0:1884"
  zone = legacy_clients
}
```

他のリスナー経由のクライアントは厳格検証を継続します。ゾーンの詳細は [Zone Override](./configuration.md#zone-override) を参照してください。

### クライアント統計更新間隔 <Badge type="tip" text="6.3.4+" />

`mqtt.stats_emit_interval` はアクティブな MQTT 接続の統計情報を更新する間隔を制御します。デフォルトは `15s` です。以前は `mqtt.idle_timeout` がこの間隔に使われていましたが、EMQX 6.3.4 以降は `mqtt.idle_timeout` は新規接続での CONNECT パケット受信待ち時間の制限にのみ使われます。

この間隔はダッシュボードや REST API が報告するセッションメトリクス（メッセージキュー長 `mqueue_len` やインフライトメッセージ数 `inflight_cnt`）の更新に使用されます。

TCP/TLS 接続ではバイトカウンター（`recv_oct` と `send_oct`）の更新にも使われます。WebSocket 接続ではデータ送受信時にバイトカウンターが更新されます。パケット・メッセージカウンターは送受信時に更新されます。

以前 `mqtt.idle_timeout` を更新間隔に使っていた場合は、各ノードの `etc/base.hocon` に `mqtt.stats_emit_interval` を設定してください。例えば以下は更新間隔を 10 秒に短縮する例です。短い間隔はアクティブな TCP/TLS 接続のソケット統計問い合わせ頻度を増やします。

```hocon
mqtt.stats_emit_interval = 10s
```

### MQTT 接続プロセスの最小ヒープサイズ <Badge type="tip" text="6.3.4+" />

`mqtt.min_heap_size` は TCP/TLS リスナーの新規 MQTT 接続プロセスの最小ヒープサイズを設定します。グローバルまたはゾーン単位で設定可能です。デフォルトは 233 ワードです。Erlang ランタイムがサポートされるヒープサイズに繰り上げます。変更は新規接続にのみ適用されます。

### MQTT 接続プロセスのマイナーガベージコレクション

マイナーGCはグローバルまたはゾーン単位で設定可能です。変更は新規接続にのみ適用され、WebSocket 接続には影響しません。

| 設定項目                        | デフォルト | 説明                                                                                          |
| ------------------------------- | ---------- | --------------------------------------------------------------------------------------------- |
| `mqtt.minor_gc_every` <Badge type="tip" text="6.3.4+" /> | `4`        | 接続プロセスが指定数の内部メッセージを処理し、保留メッセージがない場合にマイナーGCをトリガーします。TCP、TLS、QUIC 接続に適用。 |
| `mqtt.minor_gc_after` <Badge type="tip" text="6.3.2+" /> | `infinity` | 指定時間内部メッセージを受信しなければマイナーGCをトリガーします。`socket` バックエンドの TCP 接続のみ対象。EMQX 6.3.4 でデフォルトが `10ms` から `infinity` に変更されました。 |

いずれかを `infinity` に設定すると該当トリガーを無効化します。

1 つの MQTT パケットは複数の内部メッセージを含む場合があります。`mqtt.minor_gc_every` を下げるとメモリ使用量は減りますが CPU 使用率は上がります。

## サブスクリプション設定

EMQX におけるサブスクリプションとは、クライアントがトピックにサブスクライブするプロセスを指します。クライアントがトピックにサブスクライブすると、そのトピックにパブリッシュされたメッセージを受信します。

このセクションでは、共有サブスクリプション、ワイルドカードサブスクリプション、排他サブスクリプションの設定方法を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定を行うと、設定ファイル内の同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定がある場合、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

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

項目の説明は以下の通りです。

| **設定項目**                  | ダッシュボード UI               | **説明**                                                                                       | **デフォルト値** | **設定可能値**                                                                                   |
| ----------------------------- | ------------------------------ | ---------------------------------------------------------------------------------------------- | ---------------- | ------------------------------------------------------------------------------------------------ |
| `wildcard_subscription`       | Wildcard Subscription Available | ワイルドカードサブスクリプションは、`+` や `#` などのワイルドカードを使い、複数トピックに対して単一のサブスクリプションを許可します。<br /><br />ワイルドカードサブスクリプションを有効にするか設定します。 | `true`           | `true`, `false`                                                                                  |
| `exclusive_subscription`      | Exclusive Subscription          | 排他サブスクリプションは、1つのトピックに同時に1つの MQTT クライアントのみがサブスクライブできるようにします。<br /><br />排他サブスクリプションを有効にするか設定します。 | `true`           | `true`, `false`                                                                                  |
| `shared_subscription`         | Shared Subscription Available   | 共有サブスクリプションは複数の MQTT クライアントがトピックのサブスクリプションを共有できます。<br /><br />共有サブスクリプションを有効にするか設定します。 | `true`           | `true`, `false`                                                                                  |
| `shared_subscription_strategy`|                                | 共有サブスクリプションを有効にした場合に、メッセージを複数のサブスクライバーに配信する戦略を設定します。 | `round_robin`    | - `random` （ランダムにサブスクライバーへ配信）<br /><br />- `round_robin` （ラウンドロビン方式で順番に配信）<br /><br />- `sticky` （最後に選択されたサブスクライバーに配信し続け、切断時まで維持）<br /><br />- `hash` （`clientIds` のハッシュでサブスクライバーを選択） |

## 遅延パブリッシュ設定

遅延パブリッシュ機能は、クライアントがメッセージのパブリッシュを指定時間遅延させることを可能にします。この機能は、特定の時間にメッセージをパブリッシュしたい場合や、特定条件を満たしたときにパブリッシュしたい場合に有用です。

このセクションでは、遅延パブリッシュの有効化方法と、許可される遅延メッセージの最大数設定を紹介します。

**設定例:**

```bash
delay {
  delayed_publish_enabled = true
  max_delayed_messages = 0
}
```

項目の説明は以下の通りです。

- `delayed_publish_enabled` は遅延パブリッシュ機能の有効化設定です。デフォルト値は `true`、設定可能値は `true` または `false` です。
- `max_delayed_messages` は許可される遅延メッセージの最大数を設定します。デフォルト値は `0` です。

## キープアライブ設定

キープアライブは 2 バイトの整数で、秒単位の時間間隔を表します。これは MQTT クライアントと EMQX 間の接続がデータ送信がなくてもアクティブであることを保証する仕組みです。クライアントが EMQX に接続する際、CONNECT パケットのヘッダーフィールドで非ゼロのキープアライブ値を設定すると、双方でキープアライブ機能が有効になります。詳細は [MQTT のキープアライブとは？](https://www.emqx.com/en/blog/mqtt-keep-alive) を参照してください。

MQTT 5.0 プロトコルによると、キープアライブが有効なクライアントに対し、サーバーはキープアライブ時間の1.5倍の間クライアントから MQTT コントロールパケットを受信しなければ、クライアントとのネットワーク接続を切断しなければなりません。  
これを踏まえ、EMQX はクライアントのキープアライブタイムアウト状態を定期的にチェックするための設定 `keepalive_multiplier` を導入しています。デフォルト値は `1.5` です。

```bash
keepalive_multiplier = 1.5
```

タイムアウト計算式は以下の通りです。

$$
\text{Keep Alive} \times \text{keepalive\_multiplier}
$$

### 動的キープアライブ調整

車載ネットワーク（T-Box）やモバイル IoT のようなシナリオでは、MQTT クライアントが **アクティブ状態**（頻繁な通信）と **スリープ状態**（低消費電力の待機）を切り替える必要があります。単一の固定キープアライブ値では両方の要件を同時に満たせません。

- 短いキープアライブはアクティブ時の切断検知を高速化しますが、駐車中やアイドル時に過剰なハートビート通信とバッテリー消費を招きます。
- 長いキープアライブはスリープ時の通信量を減らしますが、アクティブ時の切断検知が遅れます。

EMQX は `$SETOPTS/` システムトピック群を通じてクライアントごとに動的なキープアライブ調整をサポートします。クライアントはこれらのトピックにパブリッシュして自身のブローカー側キープアライブ許容値を更新でき、また特権を持つバックエンドサービスは複数クライアントを一括更新できます。接続の切断や MQTT 接続の再交渉なしに適用され、メモリ上のアクティブセッションにのみ反映され永続化されません。

::: warning リスナーのマウントポイントとの非互換性

動的キープアライブ調整は、[マウントポイント](./listener.md#mountpoint) が設定されたリスナー経由のクライアントでは動作しません。EMQX はマウントポイントを `$SETOPTS/` プレフィックスの前に適用するため、更新はマウントされたリテラルトピックへの通常メッセージとしてルーティングされ、クライアントにはエラーが通知されません。

:::

#### 単一クライアント更新：`$SETOPTS/mqtt/keepalive`

クライアントはこのトピックにパブリッシュして自身のブローカー側キープアライブタイムアウトを更新します。EMQX はパブリッシュ元のセッションからクライアントIDを自動的に取得します。

**ペイロード:** 非負整数の文字列（秒単位）

```text
300
```

**有効範囲:** `0`～`65535` 秒。`0` はそのセッションのキープアライブチェックを無効化します。`65535` を超える値は `65535` にクランプされます。クライアントのゾーンに `mqtt.server_keepalive` が設定されている場合、実効値は両者の最小値となります。

**利用例:** 車両が駐車状態に入る際、T-Box クライアントが `$SETOPTS/mqtt/keepalive` に `300` をパブリッシュします。EMQX はブローカー側のキープアライブ許容値を 300 秒（デフォルトの 1.5× 倍数で 450 秒の実効アイドルタイムアウト）に延長し、リモートコマンド配信のため接続を維持します。なおこれはブローカー側のタイムアウトのみ調整し、クライアントの実際の PINGREQ 間隔は変わりません。ハートビート通信を減らすにはクライアント側もキープアライブ間隔を長くする必要があります。

#### バッチ更新：`$SETOPTS/mqtt/keepalive-bulk`

バックエンドサービスはこのトピックにパブリッシュして複数クライアントのキープアライブを一括更新できます。

**ペイロード:** JSON 配列。各要素は以下を含みます。

| フィールド   | 型     | 必須 | 説明                     |
| ------------ | ------ | ---- | ------------------------ |
| `clientid`   | 文字列 | はい | 対象 MQTT クライアントID |
| `keepalive`  | 整数   | はい | 新しいキープアライブ間隔（秒、0～65535） |

```json
[
  { "clientid": "tbox-001", "keepalive": 300 },
  { "clientid": "tbox-002", "keepalive": 60 }
]
```

バッチ更新は非同期で処理され、クラスター対応です。EMQX は対象クライアントが存在するノードを特定し、ノード間 RPC で更新を適用します。内部キューに 10 件を超えるバッチ要求が溜まると追加要求は破棄され、警告ログが記録されます。

#### アクセス制御

2 つのトピックは細かい ACL をサポートするために分離されています。

- 認証済みクライアントに `$SETOPTS/mqtt/keepalive` へのパブリッシュを許可し、各デバイスが自身のキープアライブを調整可能にします。
- `$SETOPTS/mqtt/keepalive-bulk` は信頼できるバックエンドサービスのみに制限します。

:::tip
信頼できないクライアントに `$SETOPTS/mqtt/keepalive` のパブリッシュ権限を与えないでください。キープアライブを `0` に設定するとセッションのキープアライブチェックが完全に無効化され、過度に大きな値は切断されない接続を長時間残しブローカーリソースを消費する可能性があります。
:::

これらのトピックにパブリッシュされたメッセージは EMQX によってインターセプトされ消費され、ルーティングされずサブスクライバーに配信されません。

## セッション設定

MQTT におけるセッションとは、クライアントとブローカー間の接続状態を指します。EMQX ではクライアントが接続するとセッションが確立され、トピックのサブスクライブやメッセージの受信、EMQX へのメッセージパブリッシュが可能になります。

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

項目の説明は以下の通りです。

| **設定項目**                    | ダッシュボード UI           | **説明**                                                                                       | **デフォルト値**                                            | **設定可能値**                      |
| ------------------------------- | -------------------------- | ---------------------------------------------------------------------------------------------- | ------------------------------------------------------------ | ---------------------------------- |
| `max_subscriptions`             | Max Subscriptions          | クライアントが許可される最大サブスクリプション数を設定します。                                | `infinity`                                                   | `1` - `infinity`                   |
| `upgrade_qos`                   | Upgrade QoS                | メッセージパブリッシュ後にクライアントが QoS（サービス品質）レベルをアップグレードできるか設定します。 | `false`（無効）                                             | `true`, `false`                   |
| `max_inflight`                  | Max Inflight               | EMQX が同時に配信可能な未アック済み QoS 1 および QoS 2 メッセージの最大数を制限します。MQTT 5.0 クライアントの場合、この値とクライアントの `Receive Maximum` の小さい方が適用されます。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `32`                                                         | `1` - `65535`                     |
| `retry_interval`                | Retry Interval             | クライアント接続中に未アックメッセージを再送信する間隔を設定します。詳細は [Message Retransmission](../../develop/design/retransmission.md#basic-configuration) を参照。 | `infinity`                                                   | duration<br />または<br />`infinity` |
| `max_awaiting_rel`              | Max Awaiting PUBREL        | セッション内で `PUBREL` 受信またはタイムアウトまで保留できる QoS 2 メッセージの最大数を設定します。この制限に達すると、新規 QoS 2 `PUBLISH` リクエストはエラーコード `147(0x93)` で拒否されます。<br />MQTT の `PUBREL` は QoS 2 メッセージ配信フローの制御パケットです。 | `100`                                                        | `1` - `infinity`                 |
| `await_rel_timeout`             | Max Awaiting PUBREL TIMEOUT | QoS 2 メッセージの `PUBREL` 受信待ち時間を設定します。この時間を超えると EMQX はパケットIDを解放し、警告ログを出力します。<br />注：EMQX は `PUBREL` 受信の有無にかかわらず QoS 2 メッセージの転送を継続します。 | `300s`<br />単位: 秒                                          | --                               |
| `session_expiry_interval`       | Session Expiry Interval    | クライアント切断後に EMQX がセッションを保持する期間を設定します。`Clean Session = false` で接続する MQTT 3.1 および 3.1.1 クライアントに適用されます。MQTT 5.0 クライアントは CONNECT プロパティの `Session-Expiry-Interval` で独自に設定し、`max_session_expiry_interval` の制限を受けます。<br />デフォルトのインメモリセッションストアでは、切断されたセッションはこの期間メモリ上に保持されます。以下の警告も参照してください。 | `2h`                                                         | --                               |
| `max_session_expiry_interval`   | Max Session Expiry Interval | MQTT 5.0 クライアントが CONNECT および DISCONNECT パケットの `Session-Expiry-Interval` プロパティで要求できる最大セッション有効期限を制限します。クライアントがより長い値を要求した場合、EMQX はこの制限にクランプし、CONNACK の `Session-Expiry-Interval` プロパティでクランプ値を返します。DISCONNECT パケットの長い値も同様にクランプされます。MQTT 3.1 および 3.1.1 クライアントには影響せず、これらは `session_expiry_interval` によって制御されます。EMQX 6.3.0 以降で利用可能。 | `infinity`（無制限）                                        | duration<br />または<br />`infinity` |
| `max_mqueue_len`                | Max Message Queue Length   | インメモリセッションのメッセージキュー内の最大メッセージ数を設定します。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `1000`                                                       | `0` - `infinity`                |
| `mqueue_priorities`             | Topic Priorities           | トピック優先度を設定します。ここで設定した値は `mqueue_default_priority` の設定を上書きします。 | `disabled` <br />セッションは `mqueue_default_priority` の優先度を使用します。 | `disabled`<br />または<br />`1` - `255` |
| `mqueue_default_priority`       | Default Topic Priorities   | デフォルトのトピック優先度を設定します。                                                         | `lowest`                                                     | `highest`， `lowest`            |
| `mqueue_store_qos0`             | Store QoS 0 Message        | クライアント切断時や接続が輻輳している場合に、QoS 0 メッセージをインメモリセッションのメッセージキューに保存するか制御します。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `true`                                                       | `true`, `false`                 |
| `force_shutdown`                | Enable Force Shutdown      | フォースシャットダウン機能の有効化設定です。メールボックスキュー長（`max_mailbox_size`）またはヒープサイズ（`max_heap_size`）が指定値に達するとクライアント接続プロセスを強制終了します。 | `true`                                                       | `true`, `false`                 |
| `force_shutdown.max_mailbox_size` | Max Mailbox Size           | フォースシャットダウンをトリガーする最大メールボックスキュー長を設定します。                     | `1000`                                                       | `1` - `infinity`                |
| `force_shutdown.max_heap_size`  | Max Heap Size              | フォースシャットダウンをトリガーする最大ヒープサイズを設定します。                               | `32MB`                                                       | --                             |
| `force_gc`                     | --                         | 指定したメッセージ数（`count`）または受信バイト数（`bytes`）に達した場合に強制ガベージコレクションを有効化するか設定します。 | `true`                                                       | `true`, `false`                 |
| `force_gc.count`               | --                         | 強制ガベージコレクションをトリガーする受信メッセージ数を設定します。                             | `16000`                                                      | `0` - `infinity`                |
| `force_gc.bytes`               | --                         | 強制ガベージコレクションをトリガーする受信バイト数を設定します。                               | `16MB`<br />単位: `MB`                                       | --                             |

::: warning 切断されたセッションのメモリコスト

デフォルトのインメモリセッションストアでは、有効期限がゼロより大きいセッションはクライアント切断時に削除されません。EMQX はクライアントが再接続するか有効期限が切れるまで、セッション、サブスクリプション、メッセージキューをメモリ上に保持します。クライアントが有効期限内に再接続しない場合、ノード上の切断済みセッション数はおおよそクライアント切断率×有効期限となります。

切断後のセッション保持は永続セッションの意図された挙動です。ワークロードに応じた十分なメモリを割り当てるか、セッション状態をディスクに保存する [durable sessions](../durability/durability_introduction.md) の利用を検討してください。

:::

:::tip

ダッシュボードで MQTT 設定を行うには、ダッシュボード左メニューの **Management** -> **MQTT Settings** をクリックしてください。ダッシュボードで設定した内容は設定ファイルの同項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定がある場合、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

:::

::: tip

EMQX ではより詳細なカスタマイズに対応する多くの設定項目を提供しています。詳細は [EMQX Enterprise Configuration Manual for Enterprise](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/) を参照してください。

:::
