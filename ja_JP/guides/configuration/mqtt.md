# MQTT 設定

[MQTT](https://mqtt.org/) は、モノのインターネット（IoT）デバイスを接続するための軽量なパブリッシュ／サブスクライブ型メッセージングプロトコルです。EMQX は MQTT 3.1、3.1.1、および 5.0 をサポートしています。

本ページでは、EMQX における MQTT プロトコルの動作設定について、パケット検証や制限、サブスクリプション、遅延パブリッシュ、キープアライブ処理、セッションなどの設定方法を説明します。

## 基本的な MQTT 設定

このセクションでは、パケットサイズ、クライアントID長、トピックレベル数、QoS（サービス品質）、トピックエイリアス、保持設定など、MQTT プロトコルの動作を決定する設定項目を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定した内容は、設定ファイルの同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定があると、ダッシュボードからの変更が一時的なものとなり、EMQX 再起動時に失われるためです。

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

| **設定項目**               | ダッシュボードUI          | **説明**                                                    | **デフォルト値** | **選択可能な値**          |
| ------------------------- | ------------------------- | ----------------------------------------------------------- | ---------------- | ------------------------- |
| `max_packet_size`         | Max Packet Size           | MQTT クライアントと EMQX 間でメッセージを送受信する MQTT パケットの最大サイズを設定します。 | `1MB`            |                           |
| `max_connect_packet_size` | Max CONNECT Packet Size   | CONNECT パケットの最大サイズを設定します。CONNECT パケットは `max_connect_packet_size` と `max_packet_size` の両方の制限内である必要があります。制限を超えると EMQX は接続を切断します。EMQX 6.3.3 以降で利用可能。 | `1MB`            |                           |
| `max_connect_user_properties` <Badge type="tip" text="6.3.3+" /> | Max CONNECT User Properties | MQTT 5.0 の CONNECT パケットの CONNECT および Will プロパティセクションに含まれるユーザープロパティの最大ペア数を設定します。いずれかのセクションが制限を超えると、EMQX は CONNECT パケットを拒否し接続を切断します。カウント制限は CONNECT パケットのみに適用されます。パケットサイズは `max_connect_packet_size` と `max_packet_size` の両方の制限を受けます。<br /><br />`infinity` に設定するとカウント制限を無効化します。ランタイム変更は変更後に確立された接続にのみ適用される場合があります。 | `100`            | 0以上の整数、`infinity`  |
| `max_clientid_len`        | Max Client ID Length      | MQTT クライアントIDの最大長を設定します。過度に長いクライアントIDの使用を防止できます。 | `65535`          | `23` - `65535`            |
| `max_topic_levels`        | Max Topic Levels          | MQTT トピックの階層レベルの最大数を設定します。トピックは階層構造でメッセージを分類します。 | `128`            | `1` - `35`                |
| `max_qos_allowed`         | Max QoS                   | MQTT メッセージに許可される最大の QoS（サービス品質）レベルを設定します。 |                  |                           |
| `max_topic_alias`         | Max Topic Alias           | トピックエイリアスは、フルトピック名の代わりに短いエイリアスを使うことで MQTT パケットサイズを削減します。セッションで使用可能な最大トピックエイリアス数を設定します。 | `65535`          | `1` - `65535`             |
| `retain_available`        | Retain Available          | Retained メッセージは、トピックに最後にパブリッシュされたメッセージを保存し、新規サブスクライバーが最新メッセージを受け取れるようにします。MQTT の Retained メッセージ機能を有効にするか設定します。 | `true`           | `true`, `false`           |
| `strict_mode`             | Strict Mode               | 受信する MQTT パケットに対して追加のプロトコル準拠チェックを適用するか設定します。チェックに失敗したパケットはクライアント接続を切断します。 | `true`           | `true`, `false`           |

### 厳格な MQTT パケット検証

EMQX 6.3.0 以降、`strict_mode = true` がデフォルトで有効になっており、以下のような不正な MQTT パケットを EMQX は拒否します。

- 無効な MQTT 固定ヘッダーフラグの組み合わせ
- MQTT 3.1.1 の CONNECT パケットで、Username Flag なしに Password Flag が立っている場合
- クライアントID、トピック名、ユーザー名、パスワード、Will トピック、MQTT 5.0 の文字列プロパティなどに無効な UTF-8 文字列（ヌル文字や禁止制御文字を含む）
- MQTT プロトコルで非ゼロが要求される Packet Identifier がゼロの場合

不正パケット検出時、EMQX はクライアント接続を切断し、`info` レベルのログに `frame_parse_error` と具体的な理由を記録します。MQTT 5.0 クライアントには可能な場合、理由コード `0x81`（Malformed Packet）付きの CONNACK または DISCONNECT パケットを送信します。MQTT 3.1 および 3.1.1 クライアントは理由コードなしで切断されます。

::: warning 厳格モードは UTF-8 エンコードされたパスワードを要求

MQTT 仕様では CONNECT パケットのパスワードフィールドはバイナリデータとして定義されており任意のバイト列を含められます。  
しかし厳格モード有効時は EMQX がこのフィールドを UTF-8 文字列として検証します。無効な UTF-8 や制御文字を含む場合、CONNECT パケットは拒否され接続が切断されます。

バイナリパスワード（生のハッシュバイトやバイナリトークンなど）を送信する必要があるクライアントには、以下のように専用ゾーンとリスナー設定を用いて厳格モードを無効化してください。厳格モード無効化は他の厳格モード特有のチェックも無効にします。

:::

既存のクライアントがこれらの MQTT プロトコル要件に準拠していない場合、一時的に厳格モードのプロトコル準拠チェックを無効化できます。

```bash
mqtt.strict_mode = false
```

特定のレガシークライアントのみ厳格モードチェックを無効化したい場合は、ゾーンを設定し専用リスナーに割り当てます。

```bash
zones.legacy_clients {
  mqtt.strict_mode = false
}

listeners.tcp.legacy {
  bind = "0.0.0.0:1884"
  zone = legacy_clients
}
```

他のリスナー経由のクライアントは引き続き厳格検証が適用されます。ゾーンの詳細は [Zone Override](./configuration.md#zone-override) を参照してください。

<a id="subscription-settings"></a>

## サブスクリプション設定

EMQX におけるサブスクリプションとは、クライアントが EMQX のトピックにサブスクライブするプロセスを指します。クライアントがトピックをサブスクライブすると、そのトピックにパブリッシュされたメッセージを受信できます。

このセクションでは、共有サブスクリプション、ワイルドカードサブスクリプション、排他サブスクリプションの設定方法を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定した内容は、設定ファイルの同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定があると、ダッシュボードからの変更が一時的なものとなり、EMQX 再起動時に失われるためです。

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

| **設定項目**                  | ダッシュボードUI               | **説明**                                                    | **デフォルト値** | **選択可能な値**                                              |
| ---------------------------- | ------------------------------ | ----------------------------------------------------------- | ---------------- | ------------------------------------------------------------- |
| `wildcard_subscription`      | Wildcard Subscription Available | ワイルドカードサブスクリプションは、`+` や `#` といったワイルドカードを使い、複数トピックを単一のサブスクリプションで購読可能にします。これを有効にするか設定します。 | `true`           | `true`, `false`                                               |
| `exclusive_subscription`     | Exclusive Subscription         | 排他サブスクリプションは、同時に1つのクライアントのみがトピックをサブスクライブ可能にします。これを有効にするか設定します。 | `true`           | `true`, `false`                                               |
| `shared_subscription`        | Shared Subscription Available  | 共有サブスクリプションは複数のクライアントでトピックのサブスクリプションを共有可能にします。これを有効にするか設定します。 | `true`           | `true`, `false`                                               |
| `shared_subscription_strategy` |                              | 共有サブスクリプションを有効にした場合、メッセージを複数クライアントに配信する戦略を設定します。 | `round_robin`    | - `random`（ランダムにサブスクライバーへ配信）<br /><br />- `round_robin`（ラウンドロビン方式で順番に配信）<br /><br />- `sticky`（最後に選択されたサブスクライバーに常に配信、切断時まで維持）<br /><br />- `hash`（`clientIds` のハッシュでサブスクライバーを選択） |

## 遅延パブリッシュ設定

遅延パブリッシュ機能は、クライアントがメッセージのパブリッシュを指定した時間だけ遅延させることを可能にします。特定の時間にメッセージを送信したい場合や条件が満たされた時に送信したい場合に便利です。

このセクションでは、遅延パブリッシュの有効化方法と遅延メッセージの最大数設定を紹介します。

**設定例:**

```bash
delay {
  delayed_publish_enabled = true
  max_delayed_messages = 0
}
```

各項目の説明は以下の通りです。

- `delayed_publish_enabled` は遅延パブリッシュ機能の有効／無効を設定します。デフォルト値は `true`、選択可能な値は `true`、`false` です。
- `max_delayed_messages` は許可される遅延メッセージの最大数を設定します。デフォルト値は `0` です。

## キープアライブ設定

キープアライブは 2 バイトの整数で、秒単位の時間間隔を表します。これは MQTT クライアントと EMQX 間の接続を、データ送信がなくても維持するための仕組みです。クライアントが EMQX に接続する際、CONNECT パケットのヘッダーフィールドで非ゼロのキープアライブ値を設定すると、双方でキープアライブ機能が有効になります。キープアライブの動作詳細は [MQTT キープアライブパラメータとは？](https://www.emqx.com/en/blog/mqtt-keep-alive) を参照してください。

MQTT 5.0 プロトコルによると、キープアライブ有効なクライアントに対して、サーバーはクライアントからキープアライブ時間の1.5倍以内に MQTT コントロールパケットを受信しなければ、ネットワーク接続を切断しなければなりません。  
このため EMQX では `keepalive_multiplier` という設定項目を導入し、クライアントのキープアライブタイムアウト状態を定期的に監視します。デフォルト値は `1.5` です。

```bash
keepalive_multiplier = 1.5
```

タイムアウト計算式は以下の通りです。

$$
\text{Keep Alive} \times \text{keepalive\_multiplier}
$$

### 動的キープアライブ調整

車載ネットワーク（T-Box）やモバイル IoT のような環境では、MQTT クライアントは通信が頻繁な **アクティブ状態** と低消費電力の **スリープ状態** を切り替えます。固定のキープアライブ値では両方のニーズを同時に満たせません。

- 短いキープアライブはアクティブ時の切断検知を高速化しますが、駐車中やアイドル時にハートビート通信が多くなりバッテリーを消費します。
- 長いキープアライブはスリープ時の通信量を減らしますが、アクティブ時の切断検知が遅れます。

EMQX は `$SETOPTS/` システムトピック群を通じて、クライアントごとに動的にキープアライブを調整可能です。クライアント自身がこれらのトピックにパブリッシュしてブローカー側のキープアライブ許容値を更新したり、権限のあるバックエンドサービスが複数クライアントを一括更新したりできます。接続の切断や MQTT 再ネゴシエーションなしで適用され、メモリ上のアクティブセッションにのみ反映され永続化されません。

::: warning リスナーのマウントポイントとの非互換性

動的キープアライブ調整は、[マウントポイント](./listener.md#mountpoint)を設定したリスナー経由のクライアントでは機能しません。EMQX はマウントポイントを `$SETOPTS/` プレフィックスの前に適用するため、更新メッセージはマウントされたリテラルトピックとして通常のメッセージとしてルーティングされ、クライアントにエラーは通知されません。

:::

#### 単一クライアント更新：`$SETOPTS/mqtt/keepalive`

クライアントはこのトピックにパブリッシュして自身のブローカー側キープアライブタイムアウトを更新します。EMQX はパブリッシュ元のセッションからクライアントIDを自動取得します。

**ペイロード:** 秒単位の非負整数を文字列で表現。

```text
300
```

**有効範囲:** `0`～`65535` 秒。`0` はそのセッションのキープアライブチェックを無効化します。`65535` を超える値は `65535` にクランプされます。クライアントのゾーンに `mqtt.server_keepalive` が設定されている場合、実効値は両者の最小値となります。

**利用例:** 車両が駐車状態に入る際、T-Box クライアントが `$SETOPTS/mqtt/keepalive` に `300` をパブリッシュします。EMQX はブローカー側のキープアライブ許容値を 300 秒（デフォルトの `1.5×` 倍で実効アイドルタイムアウトは 450 秒）に延長し、リモートコマンド配送のため接続を維持します。なおこれはブローカー側のタイムアウトのみ調整し、クライアントの実際の PINGREQ 間隔は変わりません。ハートビート通信を減らすにはクライアント側もキープアライブ間隔を延長する必要があります。

#### 一括更新：`$SETOPTS/mqtt/keepalive-bulk`

バックエンドサービスがこのトピックにパブリッシュし、複数クライアントのキープアライブを一括更新します。

**ペイロード:** JSON 配列。各要素は以下を含みます。

| フィールド | 型     | 必須 | 説明                           |
| ---------- | ------ | ---- | ------------------------------ |
| `clientid` | 文字列 | はい | 対象 MQTT クライアント識別子   |
| `keepalive`| 整数   | はい | 新しいキープアライブ間隔（秒） |

```json
[
  { "clientid": "tbox-001", "keepalive": 300 },
  { "clientid": "tbox-002", "keepalive": 60 }
]
```

一括更新は非同期で処理され、クラスター対応です。EMQX は各クライアントが存在するノードを特定し、ノード間 RPC で更新を適用します。内部キューに 10 件以上のバッチ要求が溜まると追加要求は破棄され、警告ログが記録されます。

#### アクセス制御

2つのトピックは細かい ACL を実現するために分けられています。

- 認証済みクライアントに `$SETOPTS/mqtt/keepalive` へのパブリッシュを許可し、各デバイスが自身のキープアライブを調整可能にします。
- `$SETOPTS/mqtt/keepalive-bulk` は信頼できるバックエンドサービスのみに制限します。

:::tip
信頼できないクライアントに `$SETOPTS/mqtt/keepalive` のパブリッシュ権限を与えないでください。キープアライブを `0` に設定されるとセッションのキープアライブチェックが完全に無効化され、過大な値は切断検知が遅れ、ブローカーリソースを浪費する恐れがあります。
:::

これらのトピックにパブリッシュされたメッセージは EMQX によってインターセプトされ消費され、サブスクライバーには配信されません。

## セッション設定

MQTT におけるセッションとは、クライアントとブローカー間の接続状態を指します。EMQX ではクライアントが接続するとセッションが確立され、トピックのサブスクライブやメッセージの受信、パブリッシュが可能になります。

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

| **設定項目**                   | ダッシュボードUI           | **説明**                                                    | **デフォルト値**                                            | **選択可能な値**                 |
| ----------------------------- | -------------------------- | ----------------------------------------------------------- | ----------------------------------------------------------- | ------------------------------- |
| `max_subscriptions`           | Max Subscriptions          | クライアントが許可される最大サブスクリプション数を設定します。 | `infinity`                                                  | `1` - `infinity`                |
| `upgrade_qos`                 | Upgrade QoS                | メッセージパブリッシュ後に QoS（サービス品質）レベルのアップグレードを許可するか設定します。 | `false`（無効）                                             | `true`, `false`                 |
| `max_inflight`                | Max Inflight               | EMQX が同時に配信できる未アックの QoS 1・QoS 2 メッセージ数を制限します。MQTT 5.0 クライアントの場合、この値とクライアントの `Receive Maximum` の小さい方が適用されます。詳細は [メッセージキュー配信動作](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `32`                                                        | `1` - `65535`                  |
| `retry_interval`              | Retry Interval             | クライアント接続中に未アックの QoS 1・QoS 2 メッセージを再送信する間隔を設定します。詳細は [メッセージ再送信](../../develop/design/retransmission.md#basic-configuration) を参照。 | `infinity`                                                  | duration<br />または<br />`infinity` |
| `max_awaiting_rel`            | Max Awaiting PUBREL        | 各セッションで `PUBREL` 受信またはタイムアウトまで保留可能な QoS 2 メッセージ数を設定します。上限到達後は新規 QoS 2 `PUBLISH` リクエストをエラーコード `147(0x93)` で拒否します。<br />MQTT の `PUBREL` は QoS 2 メッセージ配信フローの制御パケットです。 | `100`                                                       | `1` - `infinity`              |
| `await_rel_timeout`           | Max Awaiting PUBREL TIMEOUT| QoS 2 メッセージの `PUBREL` 受信待機時間を設定します。上限到達後、EMQX はパケットIDを解放し警告ログを生成します。<br />注：`PUBREL` 受信の有無にかかわらず QoS 2 メッセージは転送されます。 | `300s`<br />単位: 秒                                          | --                            |
| `session_expiry_interval`     | Session Expiry Interval    | クライアント切断後に EMQX がセッションを保持する期間を設定します。MQTT 3.1 および 3.1.1 クライアントの `Clean Session = false` 接続に適用されます。MQTT 5.0 クライアントは CONNECT プロパティ `Session-Expiry-Interval` で独自に設定します。デフォルトのインメモリセッションストアでは、切断されたセッションはこの期間メモリに保持されます。詳細は以下の警告を参照。 | `2h`                                                        | --                            |
| `max_session_expiry_interval` | Max Session Expiry Interval| MQTT 5.0 クライアントが CONNECT/DISCONNECT パケットの `Session-Expiry-Interval` プロパティで要求できる最大セッション有効期限を制限します。クライアントがより長い値を要求した場合、EMQX はこの値にクランプし、CONNACK の同プロパティにクランプ値を返します。DISCONNECT パケットの長い値も同様にクランプされます。MQTT 3.1 および 3.1.1 クライアントには影響しません。EMQX 6.3.0 以降で利用可能。 | `infinity`（無制限）                                        | duration<br />または<br />`infinity` |
| `max_mqueue_len`              | Max Message Queue Length   | インメモリセッションのメッセージキューの最大メッセージ数を設定します。詳細は [メッセージキュー配信動作](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `1000`                                                      | `0` - `infinity`              |
| `mqueue_priorities`           | Topic Priorities           | トピック優先度を設定します。ここでの設定は `mqueue_default_priority` の設定を上書きします。 | `disabled` <br />セッションは `mqueue_default_priority` の優先度を使用 | `disabled`<br />または<br />`1` - `255` |
| `mqueue_default_priority`     | Default Topic Priorities   | デフォルトのトピック優先度を設定します。                        | `lowest`                                                    | `highest`， `lowest`          |
| `mqueue_store_qos0`           | Store QoS 0 Message        | クライアント切断中や接続が混雑している間に、QoS 0 メッセージをインメモリセッションのメッセージキューに保存するか制御します。詳細は [メッセージキュー配信動作](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照。 | `true`                                                      | `true`, `false`               |
| `force_shutdown`              | Enable Force Shutdown      | フォースシャットダウン機能を有効にするか設定します。メールボックスキュー長（`max_mailbox_size`）またはヒープサイズ（`max_heap_size`）が指定値を超えると、クライアント接続処理を強制終了します。 | `true`                                                      | `true`, `false`               |
| `force_shutdown.max_mailbox_size` | Max Mailbox Size           | フォースシャットダウンをトリガーする最大メールボックスキュー長を設定します。 | `1000`                                                      | `1` - `infinity`              |
| `force_shutdown.max_heap_size` | Max Heap Size              | フォースシャットダウンをトリガーする最大ヒープサイズを設定します。 | `32MB`                                                      | --                            |
| `force_gc`                   | --                         | 指定されたメッセージ数（`count`）または受信バイト数（`bytes`）に達した場合に強制ガベージコレクションを有効にするか設定します。 | `true`                                                      | `true`, `false`               |
| `force_gc.count`             | --                         | 強制ガベージコレクションをトリガーする受信メッセージ数を設定します。 | `16000`                                                     | `0` - `infinity`              |
| `force_gc.bytes`             | --                         | 強制ガベージコレクションをトリガーする受信バイト数を設定します。 | `16MB`<br />単位: `MB`                                      | --                            |

::: warning 切断されたセッションのメモリコスト

デフォルトのインメモリセッションストアでは、セッション有効期限がゼロより大きい場合、クライアント切断時にセッションは削除されません。EMQX はセッション、サブスクリプション、メッセージキューをクライアント再接続または有効期限切れまでメモリに保持します。クライアントが期限切れ前に再接続しない場合、ノード上の切断セッション数はクライアント切断率と有効期限の積に概ね比例します。

クライアント切断後のセッション保持は永続セッションの意図した動作です。ワークロードに応じて十分なメモリを割り当てるか、セッション状態をディスクに保存する [durable sessions](../durability/durability_introduction.md) を利用してください。

:::

:::tip

ダッシュボードから MQTT 設定を行うには、ダッシュボード左ナビゲーションメニューの **Management** -> **MQTT Settings** をクリックしてください。ダッシュボードで設定した内容は設定ファイルの同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定があると、ダッシュボードからの変更が一時的なものとなり、EMQX 再起動時に失われるためです。

:::

::: tip

EMQX はカスタマイズニーズに対応するため、さらに多くの設定項目を提供しています。詳細は [EMQX Enterprise Configuration Manual for Enterprise](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/) を参照してください。

:::
