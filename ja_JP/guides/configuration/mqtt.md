# MQTT 設定

[MQTT](https://mqtt.org/) は、モノのインターネット（IoT）デバイスを接続するための軽量なパブリッシュ／サブスクライブメッセージングプロトコルです。EMQX は MQTT 3.1、3.1.1、および 5.0 をサポートしています。

本ページでは、EMQX における MQTT プロトコルの動作設定（パケット検証と制限、サブスクリプション、遅延パブリッシュ、キープアライブ処理、セッションなど）について説明します。

## 基本的な MQTT 設定

このセクションでは、パケットサイズ、クライアントID長、トピックレベル数、QoS（サービス品質）、トピックエイリアス、リテインの設定項目について紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定した内容は、設定ファイルの同じ項目より優先されます。\
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定があると、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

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

| **設定項目**                | ダッシュボード表示名       | **説明**                                                                                     | **デフォルト値** | **設定可能値**           |
| --------------------------- | -------------------------- | -------------------------------------------------------------------------------------------- | ---------------- | ------------------------ |
| `max_packet_size`           | Max Packet Size            | MQTT クライアントと EMQX 間でメッセージ送信に使われる MQTT パケットの最大許容サイズを設定します。 | `1MB`            |                          |
| `max_connect_packet_size`   | Max CONNECT Packet Size    | CONNECT パケットの最大サイズを設定します。CONNECT パケットは `max_connect_packet_size` と `max_packet_size` の両方の制限内である必要があります。どちらかを超えると EMQX は接続を切断します。EMQX 6.3.3 以降で利用可能。 | `1MB`            |                          |
| `max_connect_user_properties` <Badge type="tip" text="6.3.3+" /> | Max CONNECT User Properties | MQTT 5.0 の CONNECT パケットの CONNECT と Will プロパティセクションに含まれるユーザープロパティの最大ペア数を設定します。制限を超えると EMQX は CONNECT パケットを拒否し接続を切断します。カウント制限は CONNECT パケットにのみ適用されます。パケットサイズは `max_connect_packet_size` と `max_packet_size` の両方の制限を受けます。<br /><br />`infinity` に設定するとカウント制限を無効化します。ランタイム変更は変更後に接続したクライアントにのみ適用される場合があります。 | `100`            | 0以上の整数、`infinity`  |
| `max_clientid_len`          | Max Client ID Length       | MQTT クライアントIDの最大長を設定します。過度に長いクライアントIDの使用を防止できます。           | `65535`          | `23` - `65535`           |
| `max_topic_levels`          | Max Topic Levels           | MQTT トピックの階層レベルの最大数を設定します。                                             | `128`            | `1` - `35`               |
| `max_qos_allowed`           | Max QoS                   | MQTT メッセージで許可される最大の QoS（サービス品質）レベルを設定します。                      |                  |                          |
| `max_topic_alias`           | Max Topic Alias            | トピックエイリアスは、完全なトピック名の代わりに短いエイリアスを使うことで MQTT パケットのサイズを削減します。<br /><br />MQTT セッションで使用可能なトピックエイリアスの最大数を設定します。 | `65535`          | `1` - `65535`            |
| `retain_available`          | Retain Available           | リテインメッセージは、トピックに最後にパブリッシュされたメッセージを保持し、新規サブスクライバーが最新メッセージを受信できるようにします。<br /><br />リテイン機能を有効にするかどうかを設定します。 | `true`           | `true`, `false`          |
| `strict_mode`               | Strict Mode                | 受信した MQTT パケットに対して追加のプロトコル準拠チェックを適用するかどうかを設定します。チェックに失敗したパケットはクライアント接続を切断します。 | `true`           | `true`, `false`          |

<a id="strict-mqtt-packet-validation"></a>

### 厳格な MQTT パケット検証

EMQX 6.3.0 以降、`strict_mode = true` がデフォルトで有効となっており、以下のような不正な MQTT パケットを EMQX は拒否します。

- 不正な MQTT 固定ヘッダーフラグの組み合わせ。
- MQTT 3.1.1 の CONNECT パケットにおいて、Username Flag なしに Password Flag が立っている場合。
- クライアントID、トピック名、ユーザー名、パスワード、Will トピック、MQTT 5.0 の文字列プロパティに不正な UTF-8 文字列が含まれている場合（ヌル文字や禁止されている制御文字を含む）。
- MQTT プロトコルで非ゼロが要求されるパケット識別子がゼロの場合。

不正なパケットを検出すると、EMQX はクライアント接続を切断し、`info` レベルで `frame_parse_error` ログを理由付きで記録します。MQTT 5.0 クライアントには可能な場合、理由コード `0x81`（Malformed Packet）を含む CONNACK または DISCONNECT パケットを送信します。MQTT 3.1 および 3.1.1 クライアントは理由コードなしで切断されます。

::: warning Strict Mode は UTF-8 エンコードされたパスワードを要求します

MQTT 仕様では CONNECT パケットのパスワードフィールドはバイナリデータで任意のバイト列を含む可能性がありますが、strict mode 有効時は EMQX が UTF-8 文字列として検証します。無効な UTF-8 や制御文字を含む場合、EMQX は CONNECT パケットを拒否し接続を切断します。

バイナリパスワード（生のハッシュバイトやバイナリトークンなど）を送信する必要があるクライアントは、以下のように専用ゾーンとリスナーを設定して strict mode を無効化してください。strict mode 無効化は他の厳格チェックも無効化します。

:::

既存クライアントがこれらの MQTT プロトコル要件に準拠していない場合、一時的に strict mode のプロトコル準拠チェックを無効にできます。

```bash
mqtt.strict_mode = false
```

特定のレガシークライアントのみ strict mode チェックを無効にするには、ゾーンを設定し専用リスナーに割り当てます。

```bash
zones.legacy_clients {
  mqtt.strict_mode = false
}

listeners.tcp.legacy {
  bind = "0.0.0.0:1884"
  zone = legacy_clients
}
```

他のリスナー経由のクライアントは引き続き厳格な検証を使用します。ゾーンの詳細は [Zone Override](./configuration.md#zone-override) を参照してください。

<a id="client-statistics-refresh-interval"></a>

### クライアント統計更新間隔 <Badge type="tip" text="6.3.4+" />

`mqtt.stats_emit_interval` は、EMQX がアクティブな MQTT 接続の一部の統計情報を更新する間隔を制御します。デフォルトは `15s` です。以前は `mqtt.idle_timeout`（デフォルト `15s`）がこの間隔に使われていましたが、EMQX 6.3.4 以降は `mqtt.idle_timeout` は新規接続の `CONNECT` パケット受信待ち時間制限にのみ使われます。

この間隔は、ダッシュボードや REST API が報告するセッションメトリクス（メッセージキュー長 `mqueue_len`、インフライトメッセージ数 `inflight_cnt` など）の更新に使われます。

TCP/TLS 接続では、バイトカウンター（`recv_oct`、`send_oct`）の更新にもこの間隔が使われます。WebSocket 接続ではデータ送受信時にバイトカウンターを更新します。パケット・メッセージカウンターは送受信時に随時更新されます。

以前 `mqtt.idle_timeout` で更新間隔を変更していた場合は、各ノードの `etc/base.hocon` で `mqtt.stats_emit_interval` を希望する間隔に設定してください。例えば、以下の設定では更新間隔を 10 秒に短縮します。間隔を短くすると、アクティブな TCP/TLS 接続のソケット統計情報をより頻繁に取得します。

```hocon
mqtt.stats_emit_interval = 10s
```

<a id="minimum-heap-size-for-mqtt-connection-processes"></a>

### MQTT 接続プロセスの最小ヒープサイズ <Badge type="tip" text="6.3.4+" />

`mqtt.min_heap_size` は、TCP および TLS リスナーで新たに作成される MQTT 接続プロセスごとの最小ヒープサイズを設定します。グローバルまたは[ゾーン](./configuration.md#zone-override)単位で設定できます。デフォルト値は `233` ワードです。Erlang ランタイムは、この値をサポートされるヒープサイズまで切り上げます。変更は新しい接続にのみ適用されます。

<a id="minor-garbage-collection-for-mqtt-connection-processes"></a>

### MQTT 接続プロセスのマイナー GC

マイナーガベージコレクション（マイナー GC）の実行条件は、グローバルまたは[ゾーン](./configuration.md#zone-override)単位で設定できます。設定の変更は新しい接続にのみ適用されます。どちらの設定も WebSocket 接続には影響しません。

| 設定項目 | デフォルト値 | 説明 |
| --- | --- | --- |
| `mqtt.minor_gc_every` <Badge type="tip" text="6.3.4+" /> | `4` | 接続プロセスが処理した内部メッセージの数が指定値に達し、処理待ちのメッセージがなくなると、マイナー GC を実行します。TCP、TLS、QUIC 接続に適用されます。 |
| `mqtt.minor_gc_after` <Badge type="tip" text="6.3.2+" /> | `infinity` | 接続プロセスが指定した時間内に内部メッセージを受信しなかった場合に、マイナー GC を実行します。`socket` バックエンドを使用する TCP 接続にのみ適用されます。EMQX 6.3.4 でデフォルト値が `10ms` から `infinity` に変更されました。 |

各項目を `infinity` に設定すると、その条件によるマイナー GC を無効にできます。

1 つの MQTT パケットの処理に複数の内部メッセージが必要になる場合があります。`mqtt.minor_gc_every` の値を小さくすると、通常はメモリ使用量が減少しますが、CPU 使用率は上昇します。

<a id="subscription-settings"></a>

## サブスクリプション設定

EMQX におけるサブスクリプションとは、クライアントが EMQX のトピックをサブスクライブする処理を指します。クライアントがトピックをサブスクライブすると、そのトピックにパブリッシュされたメッセージを受信できます。

本セクションでは、共有サブスクリプション、ワイルドカードサブスクリプション、排他サブスクリプションの設定方法を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボードの **Management** -> **MQTT Settings** -> **General** でも確認できます。ダッシュボードで設定した内容は、設定ファイルの同じ項目より優先されます。\
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定があると、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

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

| **設定項目**                  | ダッシュボード表示名           | **説明**                                                                                     | **デフォルト値** | **設定可能値**                                                                                     |
| ----------------------------- | ------------------------------ | -------------------------------------------------------------------------------------------- | ---------------- | ------------------------------------------------------------------------------------------------ |
| `wildcard_subscription`       | Wildcard Subscription Available | ワイルドカードサブスクリプションは、`+` や `#` といったワイルドカードを使い、複数トピックを単一のサブスクリプションでサブスクライブ可能にします。<br /><br />ワイルドカードサブスクリプションを有効にするかどうかを設定します。 | `true`           | `true`, `false`                                                                                   |
| `exclusive_subscription`      | Exclusive Subscription          | 排他サブスクリプションは、1つのトピックに対して同時に1つの MQTT クライアントのみがサブスクライブ可能にします。<br /><br />排他サブスクリプションを有効にするかどうかを設定します。 | `true`           | `true`, `false`                                                                                   |
| `shared_subscription`         | Shared Subscription Available   | 共有サブスクリプションは、複数の MQTT クライアントが同じトピックのサブスクリプションを共有可能にします。<br /><br />共有サブスクリプションを有効にするかどうかを設定します。 | `true`           | `true`, `false`                                                                                   |
| `shared_subscription_strategy` |                                | 共有サブスクリプションを共有するクライアント間でメッセージを配信する戦略を設定します。<br /><br />`shared_subscription` が `true` の場合にのみ必要です。 | `round_robin`    | - `random`（ランダムにサブスクライバーへ配信）<br /><br />- `round_robin`（ラウンドロビン方式で順番に選択）<br /><br />- `sticky`（最後に選択されたサブスクライバーに常に配信、切断まで維持）<br /><br />- `hash`（`clientIds` のハッシュでサブスクライバーを選択） |

## 遅延パブリッシュ設定

遅延パブリッシュ機能は、クライアントがメッセージのパブリッシュを指定した時間だけ遅延させることを可能にします。この機能は、特定の時間にメッセージをパブリッシュしたい場合や、特定条件が満たされたときにメッセージを送信したい場合に有用です。

本セクションでは、遅延パブリッシュの有効化方法と遅延メッセージの最大数設定方法を紹介します。

**設定例:**

```bash
delay {
  delayed_publish_enabled = true
  max_delayed_messages = 0
}
```

各項目の説明は以下の通りです。

- `delayed_publish_enabled` は EMQX の遅延パブリッシュ機能を有効にするかどうかを設定します。デフォルト値は `true`、設定可能値は `true` または `false` です。
- `max_delayed_messages` は許容される遅延メッセージの最大数を設定します。デフォルト値は `0` です。

## キープアライブ設定

キープアライブは 2 バイトの整数で、秒単位の時間間隔を表します。これは、MQTT クライアントと EMQX 間の接続がデータ送信がなくてもアクティブな状態を維持するための仕組みです。MQTT クライアントが EMQX に接続する際、CONNECT パケットの可変ヘッダーフィールドのキープアライブに非ゼロ値を設定すると、両者間でキープアライブ機構が有効になります。キープアライブの動作詳細は [MQTT キープアライブパラメータとは？](https://www.emqx.com/en/blog/mqtt-keep-alive) を参照してください。

MQTT 5.0 プロトコルによると、キープアライブが有効なクライアントに対し、サーバーがクライアントからキープアライブ時間の1.5倍以内に MQTT コントロールパケットを受信しない場合、ネットワーク接続を切断しなければなりません。\
このため、EMQX では `keepalive_multiplier` 設定を導入し、クライアントのキープアライブタイムアウト状態を定期的にチェックします。デフォルト値は `1.5` です。

```bash
keepalive_multiplier = 1.5
```

タイムアウト計算式は以下の通りです。

$$
\text{Keep Alive} \times \text{keepalive\_multiplier}
$$

<a id="dynamic-keep-alive-adjustment"></a>

### 動的キープアライブ調整

車載ネットワーク（T-Box）やモバイル IoT のようなシナリオでは、MQTT クライアントは「アクティブ状態」（頻繁な通信）と「スリープ状態」（低消費電力のアイドル）を切り替えます。単一の固定キープアライブ値では両方のニーズを満たせません。

- 短いキープアライブはアクティブ時の切断検知を高速化しますが、アイドル時にはハートビートトラフィックが過剰になりバッテリーを消耗します。
- 長いキープアライブはスリープ時のトラフィックを減らしますが、アクティブ時の切断検知が遅れます。

EMQX は `$SETOPTS/` システムトピックを使ったクライアント単位の動的キープアライブ調整をサポートしています。クライアント自身がこれらのトピックにパブリッシュしてブローカー側のキープアライブ許容値を更新したり、権限を持つバックエンドサービスが複数クライアントを一括更新したりできます。MQTT 接続の切断や再交渉は不要です。調整はアクティブセッションのメモリ上にのみ適用され、永続化されません。

::: warning リスナーのマウントポイントとの非互換性

動的キープアライブ調整は、[マウントポイント](./listener.md#mountpoint)が設定されたリスナー経由のクライアントでは動作しません。EMQX はマウントポイント適用後に `$SETOPTS/` プレフィックスを判定するため、更新メッセージはマウントされたリテラルトピックに通常のメッセージとしてルーティングされ、クライアントにはエラーは通知されません。

:::

#### 単一クライアント更新：`$SETOPTS/mqtt/keepalive`

クライアントはこのトピックにパブリッシュして自身のブローカー側キープアライブタイムアウトを更新します。EMQX はパブリッシュ元のセッションからクライアントIDを自動取得します。

**ペイロード:** 非負整数を表す文字列（秒単位）

```text
300
```

**有効範囲:** `0`～`65535` 秒。`0` はキープアライブチェックを無効化します。`65535` を超える値は `65535` に丸められます。クライアントのゾーンで `mqtt.server_keepalive` が設定されている場合、実効値は両者の最小値です。

**利用例:** 車両が駐車状態に入ると、T-Box クライアントは `$SETOPTS/mqtt/keepalive` に `300` をパブリッシュします。EMQX はブローカー側のキープアライブ許容値を 300 秒（デフォルトの `1.5×` 倍数で実効 450 秒）に延長し、リモートコマンド受信のため MQTT 接続を維持します。なお、これはブローカー側のタイムアウト調整のみで、クライアントの実際の PINGREQ 間隔は変わりません。ハートビートトラフィックを減らすにはクライアント側もキープアライブ間隔を延長する必要があります。

#### 一括更新：`$SETOPTS/mqtt/keepalive-bulk`

バックエンドサービスはこのトピックに複数クライアントのキープアライブを一括更新するメッセージをパブリッシュします。

**ペイロード:** JSON 配列。各要素は以下を含みます。

| フィールド     | 型     | 必須 | 説明                           |
| -------------- | ------ | ---- | ------------------------------ |
| `clientid`     | 文字列 | 必須 | 対象 MQTT クライアント識別子    |
| `keepalive`    | 整数   | 必須 | 新しいキープアライブ間隔（秒単位、0～65535） |

```json
[
  { "clientid": "tbox-001", "keepalive": 300 },
  { "clientid": "tbox-002", "keepalive": 60 }
]
```

一括更新は非同期処理され、クラスター対応です。EMQX は対象クライアントをホストするノードを特定し、ノード間 RPC で更新を適用します。内部キューに 10 件を超えるリクエストが溜まると追加リクエストは破棄され、警告ログが記録されます。

#### アクセス制御

2つのトピックは細かい ACL 制御のために分けられています。

- 認証済みクライアントに `$SETOPTS/mqtt/keepalive` へのパブリッシュを許可し、各デバイスが自身のキープアライブを調整可能にします。
- `$SETOPTS/mqtt/keepalive-bulk` は信頼できるバックエンドサービスのみに制限します。

:::tip
信頼できないクライアントに `$SETOPTS/mqtt/keepalive` へのパブリッシュ権限を与えないでください。キープアライブを `0` に設定するとセッションのキープアライブチェックが完全に無効化され、過度に大きな値は切断されないセッションを長時間残しブローカーリソースを消費する恐れがあります。
:::

これらのトピックにパブリッシュされたメッセージは EMQX によってインターセプトされ消費され、サブスクライバーには配信されません。

## セッション設定

MQTT におけるセッションとは、クライアントとブローカー間の接続状態を指します。EMQX では、クライアントが接続するとセッションが確立され、トピックのサブスクライブやメッセージの受信、パブリッシュが可能になります。

本セクションではセッションの設定方法を紹介します。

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

| **設定項目**                    | ダッシュボード表示名           | **説明**                                                                                     | **デフォルト値**              | **設定可能値**                         |
| ------------------------------- | ------------------------------ | -------------------------------------------------------------------------------------------- | ----------------------------- | ------------------------------------ |
| `max_subscriptions`             | Max Subscriptions              | クライアントが持てる最大サブスクリプション数を設定します。                                  | `infinity`                    | `1` - `infinity`                     |
| `upgrade_qos`                   | Upgrade QoS                   | メッセージパブリッシュ後にクライアントが QoS（サービス品質）レベルをアップグレード可能か設定します。 | `false`（無効）               | `true`, `false`                      |
| `max_inflight`                  | Max Inflight                  | EMQX が同時に配信できる未アックの QoS 1 および QoS 2 メッセージの最大数を制限します。MQTT 5.0 クライアントはこの値とクライアントの `Receive Maximum` の小さい方が適用されます。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照してください。 | `32`                         | `1` - `65535`                       |
| `retry_interval`                | Retry Interval                | クライアント接続中の未アック QoS 1 および QoS 2 メッセージ再送間隔を設定します。詳細は [Message Retransmission](../../develop/design/retransmission.md#basic-configuration) を参照してください。 | `infinity`                    | duration または `infinity`            |
| `max_awaiting_rel`              | Max Awaiting PUBREL           | 各セッションで `PUBREL` 受信またはタイムアウトまで保留できる QoS 2 メッセージの最大数を設定します。上限に達すると新規 QoS 2 `PUBLISH` はエラーコード `147(0x93)` で拒否されます。<br />MQTT の `PUBREL` は QoS 2 メッセージフローの制御パケットです。 | `100`                        | `1` - `infinity`                    |
| `await_rel_timeout`             | Max Awaiting PUBREL TIMEOUT   | QoS 2 メッセージの `PUBREL` 受信待機時間を設定します。タイムアウト後、EMQX はパケットIDを解放し警告ログを出力します。<br />注：EMQX は `PUBREL` 受信の有無にかかわらず QoS 2 メッセージの転送を継続します。 | `300s`（単位：秒）           | --                                 |
| `session_expiry_interval`       | Session Expiry Interval       | クライアント切断後に EMQX がセッションを保持する期間を設定します。`Clean Session = false` で接続した MQTT 3.1 および 3.1.1 クライアントに適用されます。MQTT 5.0 クライアントは CONNECT プロパティの `Session-Expiry-Interval` で独自に設定します。<br />デフォルトのメモリ内セッションストアでは、切断されたセッションはこの期間メモリに保持されます。以下の警告も参照してください。 | `2h`                         | --                                 |
| `max_session_expiry_interval`   | Max Session Expiry Interval   | MQTT 5.0 クライアントが CONNECT および DISCONNECT パケットの `Session-Expiry-Interval` プロパティで要求可能な最大セッション有効期限を制限します。要求値が長い場合はこの値に丸められ、CONNACK の同プロパティに返されます。MQTT 3.1 および 3.1.1 クライアントには影響しません。EMQX 6.3.0 以降で利用可能。 | `infinity`（無制限）          | duration または `infinity`            |
| `max_mqueue_len`                | Max Message Queue Length      | メモリ内セッションのメッセージキューに保持可能な最大メッセージ数を設定します。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照してください。 | `1000`                       | `0` - `infinity`                    |
| `mqueue_priorities`             | Topic Priorities              | トピック優先度を設定します。ここで設定した値は `mqueue_default_priority` の設定を上書きします。 | `disabled`（`mqueue_default_priority` の値を使用） | `disabled` または `1` - `255`          |
| `mqueue_default_priority`       | Default Topic Priorities      | デフォルトのトピック優先度を設定します。                                                        | `lowest`                     | `highest`, `lowest`                 |
| `mqueue_store_qos0`             | Store QoS 0 Message           | クライアント切断中や接続が混雑している場合に、QoS 0 メッセージをメモリ内セッションのメッセージキューに保持するか制御します。詳細は [Message Queue Delivery Behavior](../../develop/design/inflight-window-and-message-queue.md#message-queue-delivery-behavior) を参照してください。 | `true`                       | `true`, `false`                    |
| `force_shutdown`                | Enable Force Shutdown         | 強制シャットダウン機能を有効にするか設定します。メールボックスキュー長（`max_mailbox_size`）またはヒープサイズ（`max_heap_size`）が指定値に達するとクライアント接続処理を強制終了します。 | `true`                       | `true`, `false`                    |
| `force_shutdown.max_mailbox_size` | Max Mailbox Size              | 強制シャットダウンをトリガーする最大メールボックスキュー長を設定します。                        | `1000`                       | `1` - `infinity`                   |
| `force_shutdown.max_heap_size`  | Max Heap Size                 | 強制シャットダウンをトリガーする最大ヒープサイズを設定します。                                  | `32MB`                       | --                                 |
| `force_gc`                      | --                            | 指定されたメッセージ数（`count`）または受信バイト数（`bytes`）に達した場合に強制ガベージコレクションを有効にするか設定します。 | `true`                       | `true`, `false`                    |
| `force_gc.count`                | --                            | 強制ガベージコレクションをトリガーする受信メッセージ数を設定します。                            | `16000`                      | `0` - `infinity`                   |
| `force_gc.bytes`                | --                            | 強制ガベージコレクションをトリガーする受信バイト数を設定します。単位は MB です。               | `16MB`                       | --                                 |

::: warning 切断されたセッションのメモリコスト

デフォルトのメモリ内セッションストアでは、有効期限がゼロより大きいセッションはクライアント切断時に削除されません。EMQX はクライアントが再接続するか有効期限が切れるまで、セッション、サブスクリプション、メッセージキューをメモリに保持します。クライアントが有効期限切れ前に再接続しない場合、ノード上の切断セッション数はクライアント切断率に有効期限を掛けた値に近似されます。

切断後のセッション保持は永続セッションの意図された動作です。ワークロードに十分なメモリを割り当てるか、セッション状態をディスクに保存する [durable sessions](../durability/durability_introduction.md) の利用を検討してください。

:::

:::tip

MQTT 設定をダッシュボードで行う場合は、ダッシュボード左メニューの **Management** -> **MQTT Settings** をクリックしてください。ダッシュボードで設定した内容は設定ファイルの同じ項目より優先されます。\
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定があると、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

:::

::: tip

EMQX はカスタマイズニーズに対応するため、さらに多くの設定項目を提供しています。詳細は [EMQX Enterprise Configuration Manual for Enterprise](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/) を参照してください。

:::
