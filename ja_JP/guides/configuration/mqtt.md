# MQTT 設定

[MQTT](https://mqtt.org/) は、モノのインターネット（IoT）向けの標準メッセージングプロトコルです。非常に軽量なパブリッシュ／サブスクライブ型のメッセージ輸送として設計されており、リモートデバイスを小さなコードフットプリントと最小限のネットワーク帯域幅で接続するのに最適です。

EMQX は 100% MQTT 5.0 および 3.x に準拠しています。本セクションでは、基本的な MQTT 設定項目について紹介し、基本的な MQTT 設定、サブスクリプション設定、セッション設定、強制シャットダウン設定、強制ガベージコレクション設定などを扱います。

## 基本的な MQTT 設定

このセクションでは、パケットサイズ、クライアントID長、トピックレベル数、QoS（サービス品質）、トピックエイリアス、保持設定など、MQTT プロトコルの動作を決定する設定項目を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定した内容は、設定ファイルの同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定した場合、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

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
}  
```

| **設定項目**                     | ダッシュボードUI名          | **説明**                                                    | **デフォルト値**   | **設定可能値**               |
| ------------------------------- | --------------------------- | ----------------------------------------------------------- | ------------------ | ---------------------------- |
| `max_packet_size`                | Max Packet Size             | MQTT パケットは MQTT クライアントと EMQX 間でメッセージを送受信するために使われます。<br /><br />許可される最大 MQTT パケットサイズを設定します。 | `1MB`              |                              |
| `max_connect_packet_size`        | Max CONNECT Packet Size     | CONNECT パケットの最大サイズを設定します。CONNECT パケットは `max_connect_packet_size` と `max_packet_size` の両方の制限内である必要があります。どちらかの制限を超えた場合、EMQX は接続を切断します。 | `1MB`              |                              |
| `max_connect_user_properties` <Badge type="tip" text="6.2.4+" /> | Max CONNECT User Properties | MQTT 5.0 の CONNECT パケット内の CONNECT および Will プロパティセクションに含まれるユーザープロパティの最大ペア数を設定します。どちらかのセクションが制限を超えた場合、EMQX は CONNECT パケットを拒否し接続を切断します。カウント制限は CONNECT パケットにのみ適用されます。CONNECT パケットサイズは `max_connect_packet_size` と `max_packet_size` の両方の制限を受けます。<br /><br />このオプションを `infinity` に設定するとカウント制限を無効化できます。ランタイム変更は変更後に確立された接続にのみ適用される場合があります。 | `100`              | 非負整数、`infinity`          |
| `max_clientid_len`               | Max Client ID Length        | MQTT クライアントIDの最大長を設定します。<br /><br />過度に長いクライアントIDの使用を防止するのに役立ちます。 | `65535`            | `23` - `65535`               |
| `max_topic_levels`               | Max Topic Levels            | MQTT トピックはメッセージの整理・分類に使われます。<br /><br />MQTT トピックに許可される最大レベル数を設定します。 | `128`              | `1` - `35`                   |
| `max_qos_allowed`                | Max QoS                    | メッセージの信頼性と配信保証レベルを決定する QoS（サービス品質）レベルの最大値を設定します。 |                    |                              |
| `max_topic_alias`                | Max Topic Alias             | トピックエイリアスは、完全なトピック名の代わりに短いエイリアスを使うことで MQTT パケットのサイズを削減する方法です。<br /><br />MQTT セッションで使用可能なトピックエイリアスの最大数を設定します。 | `65535`            | `1` - `65535`                |
| `retain_available`               | Retain Available            | 保持メッセージは、トピックに最後にパブリッシュされたメッセージを保存し、新規サブスクライバーが最新メッセージを受け取れるようにします。<br /><br />MQTT の保持メッセージ機能を有効にするかどうかを設定します。 | `true`             | `true`, `false`              |

## サブスクリプション設定

EMQX におけるサブスクリプションとは、クライアントが EMQX のトピックにサブスクライブするプロセスを指します。クライアントがトピックにサブスクライブすると、そのトピックにパブリッシュされたメッセージを受信したいことを示します。

このセクションでは、共有サブスクリプション、ワイルドカードサブスクリプション、排他サブスクリプションの設定方法を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定した内容は、設定ファイルの同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定した場合、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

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

| **設定項目**                  | ダッシュボードUI名              | **説明**                                                    | **デフォルト値** | **指定可能値**                                              |
| ---------------------------- | ------------------------------- | ----------------------------------------------------------- | ---------------- | ------------------------------------------------------------ |
| `wildcard_subscription`      | Wildcard Subscription Available | ワイルドカードサブスクリプションは、`+` や `#` などのワイルドカードを使い、複数トピックを単一のサブスクリプションでサブスクライブ可能にします。 | `true`           | `true`, `false`                                              |
| `exclusive_subscription`     | Exclusive Subscription          | 排他サブスクリプションは、1つのトピックに対して同時に1つのクライアントのみがサブスクライブ可能とします。 | `true`           | `true`, `false`                                              |
| `shared_subscription`        | Shared Subscription Available   | 共有サブスクリプションは、複数のクライアントが同じトピックのサブスクリプションを共有できます。 | `true`           | `true`, `false`                                              |
| `shared_subscription_strategy` | —                             | 共有サブスクリプションでメッセージを複数クライアントに分配する戦略を設定します。<br />`shared_subscription` が `true` の場合にのみ必要です。 | `round_robin`    | - `random`（ランダムにサブスクライバーへ配信）<br />- `round_robin`（ラウンドロビン方式で順番に配信）<br />- `sticky`（最後に選択したサブスクライバーに固定、切断まで継続）<br />- `hash`（`clientIds` のハッシュで選択） |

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

各項目の説明は以下の通りです。

- `delayed_publish_enabled` は遅延パブリッシュ機能の有効化を設定します。デフォルト値は `true`、指定可能値は `true` または `false` です。
- `max_delayed_messages` は許可される遅延メッセージの最大数を設定します。デフォルト値は `0` です。

## キープアライブ設定

キープアライブは 2 バイトの整数で、秒単位の時間間隔を表します。これは、MQTT クライアントと EMQX の接続を、データ送信がなくてもアクティブに保つための仕組みです。MQTT クライアントが EMQX に接続する際、CONNECT パケットの変数ヘッダーのキープアライブに 0 以外の値を設定すると、双方でキープアライブ機能が有効になります。キープアライブの動作詳細は [MQTT のキープアライブパラメータとは？](https://www.emqx.com/en/blog/mqtt-keep-alive) を参照してください。

MQTT 5.0 プロトコルに従い、キープアライブが有効なクライアントに対し、サーバーはキープアライブ時間の 1.5 倍の間クライアントから MQTT コントロールパケットを受信しなければ、接続を切断しなければなりません。そこで EMQX では、クライアントのキープアライブタイムアウト状態を定期的にチェックするための設定 `keepalive_multiplier` を導入しています。デフォルト値は `1.5` です。

```bash
keepalive_multiplier = 1.5
```

タイムアウト計算式は以下の通りです。

$$
\text{Keep Alive} \times \text{keepalive\_multiplier}
$$

### 動的キープアライブ調整

車載ネットワーク（T-Box）やモバイル IoT のようなシナリオでは、MQTT クライアントは **アクティブ状態**（頻繁な通信）と **スリープ状態**（低消費電力の待機）を切り替える必要があります。固定のキープアライブ値では両方のニーズを同時に満たせません。

- 短いキープアライブはアクティブ時の切断検知を高速化しますが、デバイスが駐車中や待機中は過剰なハートビートトラフィックとバッテリー消費を招きます。
- 長いキープアライブはスリープ時のトラフィックを減らしますが、アクティブ時の切断検知が遅れます。

EMQX は `$SETOPTS/` システムトピック群を通じて、クライアント単位での動的キープアライブ調整をサポートしています。クライアントはこれらのトピックにパブリッシュすることで、自身のブローカー側キープアライブ許容値を更新できます。また、権限を持つバックエンドサービスが複数クライアントを一括更新することも可能です。MQTT 接続の切断や再交渉なしに適用され、メモリ上のアクティブセッションにのみ反映され、永続化はされません。

::: warning リスナーマウントポイントとの非互換性  
動的キープアライブ調整は、[マウントポイント](./listener.md#mountpoint)が設定されたリスナー経由で接続しているクライアントには機能しません。EMQX はマウントポイントを `$SETOPTS/` プレフィックスの前に適用するため、更新はマウントされたリテラルトピックへの通常メッセージとしてルーティングされ、クライアントにはエラーが通知されません。  
:::

#### 単一クライアント更新: `$SETOPTS/mqtt/keepalive`

クライアントはこのトピックにパブリッシュすることで、自身のブローカー側キープアライブタイムアウトを更新できます。EMQX はパブリッシュ元のセッションからクライアントIDを自動的に取得します。

**ペイロード:** 秒単位の非負整数の文字列。

```text
300
```

**有効範囲:** `0`～`65535` 秒。`0` はそのセッションのキープアライブチェックを無効化します。`65535` を超える値は `65535` にクランプされます。クライアントのゾーンに `mqtt.server_keepalive` が設定されている場合は、実効値は両者の最小値となります。

**利用例:** 車両が駐車状態に入る際、T-Box クライアントが `$SETOPTS/mqtt/keepalive` に `300` をパブリッシュします。EMQX はブローカー側のキープアライブ許容値を 300 秒（デフォルトの `1.5×` 乗数で実効アイドルタイムアウトは 450 秒）に延長し、リモートコマンド配信のために MQTT 接続を維持します。なお、これはブローカー側のタイムアウトのみの調整であり、クライアントの実際の PINGREQ 間隔は変わりません。ハートビートトラフィックを減らすには、クライアント側でもキープアライブ間隔を延長する必要があります。

#### 一括更新: `$SETOPTS/mqtt/keepalive-bulk`

バックエンドサービスはこのトピックにパブリッシュすることで、複数クライアントのキープアライブを一括更新できます。

**ペイロード:** JSON 配列。各要素は以下を含みます。

| フィールド | 型     | 必須 | 説明                         |
| ---------- | ------ | ---- | ---------------------------- |
| `clientid` | 文字列 | 必須 | 対象 MQTT クライアントID     |
| `keepalive`| 整数   | 必須 | 新しいキープアライブ間隔（秒、0～65535） |

```json
[
  { "clientid": "tbox-001", "keepalive": 300 },
  { "clientid": "tbox-002", "keepalive": 60 }
]
```

一括更新は非同期で処理され、クラスター対応です。EMQX は対象クライアントが存在するノードを特定し、ノード間 RPC で更新を適用します。内部で 10 件以上の一括リクエストがキューに溜まると、追加リクエストは破棄され、警告ログが出力されます。

#### アクセス制御

2 つのトピックは細かい ACL をサポートするために分けられています。

- 認証済みクライアントが `$SETOPTS/mqtt/keepalive` にパブリッシュできるようにし、各デバイスが自身のキープアライブを調整可能にします。
- `$SETOPTS/mqtt/keepalive-bulk` は信頼できるバックエンドサービスのみに制限します。

:::tip
信頼できないクライアントに `$SETOPTS/mqtt/keepalive` へのパブリッシュ権限を与えないでください。キープアライブを `0` に設定すると、そのセッションのキープアライブチェックが完全に無効化され、過剰に大きな値は古い接続を長時間保持し、ブローカーリソースを消費する恐れがあります。
:::

これらのトピックにパブリッシュされたメッセージは、EMQX によってインターセプトされ消費されるため、サブスクライバーには配信されません。

## セッション設定

MQTT におけるセッションとは、クライアントとブローカー間の接続を指します。EMQX では、クライアントが接続するとセッションが確立され、トピックのサブスクライブやメッセージ受信、EMQX へのメッセージパブリッシュが可能になります。

このセクションでは、セッションの設定方法を紹介します。

**設定例:**

```bash
mqtt {
    max_subscriptions = infinity
    upgrade_qos = false
    max_inflight = 32
    retry_interval = 30s
    max_awaiting_rel = 100
    await_rel_timeout = 300s
    session_expiry_interval = 2h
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

| **設定項目**                      | ダッシュボードUI名           | **説明**                                                    | **デフォルト値**                 | **指定可能値**                   |
| -------------------------------- | ---------------------------- | ----------------------------------------------------------- | ------------------------------- | ------------------------------- |
| `max_subscriptions`              | Max Subscriptions            | クライアントが保持可能な最大サブスクリプション数を設定します。 | `infinity`                      | `1` - `infinity`                |
| `upgrade_qos`                    | Upgrade QoS                  | メッセージパブリッシュ後に QoS（サービス品質）レベルのアップグレードを許可するか設定します。 | `false`（無効）                 | `true`, `false`                 |
| `max_inflight`                   | Max Inflight                 | QoS 1 および QoS 2 メッセージの未アック（送信済みだが未確認）最大数を設定します。 | `32`                           | `1` - `65535`                   |
| `retry_interval`                 | Retry Interval               | QoS 1 または QoS 2 メッセージの再送間隔を設定します。         | `30s`（秒単位）                 | —                              |
| `max_awaiting_rel`               | Max Awaiting PUBREL          | セッション内で `PUBREL` 受信待ちの QoS 2 メッセージ最大数を設定します。制限に達すると新規 QoS 2 `PUBLISH` はエラーコード `147(0x93)` で拒否されます。 | `100`                          | `1` - `infinity`                |
| `await_rel_timeout`              | Max Awaiting PUBREL TIMEOUT  | QoS 2 メッセージの `PUBREL` 受信待ちタイムアウト時間を設定します。タイムアウト時はパケットIDを解放し、警告ログを出力します。<br />注：`PUBREL` の有無にかかわらずメッセージは転送されます。 | `300s`（秒単位）                | —                              |
| `session_expiry_interval`        | Session Expiry Interval      | セッションがアイドル状態で自動的に閉じられるまでの時間を設定します。非 MQTT 5.0 クライアント向けです。 | `2h`                           |                                 |
| `max_mqueue_len`                 | Max Message Queue Length     | 永続化クライアントが切断された場合やインフライトウィンドウが満杯の際の最大キュー長を設定します。 | `1000`                         | `0` - `infinity`                |
| `mqueue_priorities`              | Topic Priorities             | トピック優先度を設定します。ここでの設定は `mqueue_default_priority` の設定を上書きします。 | `disabled`（無効）<br />セッションは `mqueue_default_priority` の優先度を使用します。 | `disabled` または `1` - `255`   |
| `mqueue_default_priority`        | Default Topic Priorities     | デフォルトのトピック優先度を設定します。                      | `lowest`                       | `highest`，`lowest`             |
| `mqueue_store_qos0`              | Store QoS 0 Message          | 接続が切断されセッションが維持されている場合に QoS 0 メッセージをメッセージキューに保存するか設定します。 | `true`                        | `true`, `false`                 |
| `force_shutdown`                 | Enable Force Shutdown        | 強制シャットダウン機能を有効にするか設定します。メールボックスキュー長（`max_mailbox_size`）またはヒープサイズ（`max_heap_size`）が指定値に達するとクライアント接続を強制終了します。 | `true`                        | `true`, `false`                 |
| `force_shutdown.max_mailbox_size` | Max Mailbox Size             | 強制シャットダウンをトリガーする最大メールボックスキュー長を設定します。 | `1000`                        | `1` - `infinity`                |
| `force_shutdown.max_heap_size`   | Max Heap Size                | 強制シャットダウンをトリガーする最大ヒープサイズを設定します。 | `32MB`                        | —                              |
| `force_gc`                      | —                            | 指定されたメッセージ数（`count`）または受信バイト数（`bytes`）に達した場合に強制ガベージコレクションを有効にするか設定します。 | `true`                        | `true`, `false`                 |
| `force_gc.count`                | —                            | 強制ガベージコレクションをトリガーする受信メッセージ数を設定します。 | `16000`                       | `0` - `infinity`                |
| `force_gc.bytes`                | —                            | 強制ガベージコレクションをトリガーする受信バイト数を設定します。 | `16MB`（MB 単位）             | —                              |

:::tip

ダッシュボードで MQTT 設定を行うには、左側ナビゲーションメニューの **Management** -> **MQTT Settings** をクリックしてください。ダッシュボードで設定した内容は設定ファイルの同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
これは、`emqx.conf` に設定した場合、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

:::

::: tip

EMQX はカスタマイズニーズに応じたより多くの設定項目を提供しています。詳細は [EMQX Enterprise Configuration Manual for Enterprise](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/) を参照してください。

:::
