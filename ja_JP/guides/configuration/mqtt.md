# MQTT 設定

[MQTT](https://mqtt.org/) は、モノのインターネット（IoT）向けの標準メッセージングプロトコルです。非常に軽量なパブリッシュ／サブスクライブ型のメッセージングトランスポートとして設計されており、小さなコードフットプリントと最小限のネットワーク帯域幅でリモートデバイスを接続するのに最適です。

EMQX は 100% MQTT 5.0 および 3.x に準拠しています。本セクションでは、基本的な MQTT 設定項目について紹介します。基本的な MQTT 設定、サブスクリプション設定、セッション設定、強制シャットダウン設定、強制ガベージコレクション設定などのトピックを扱います。

## 基本的な MQTT 設定

このセクションでは、パケットサイズ、クライアントIDの長さ、トピックレベル、QoS（サービス品質）、トピックエイリアス、保持設定など、MQTT プロトコルの動作を決定する設定項目を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボード（**管理** -> **MQTT 設定** -> **一般**）でも確認できます。ダッシュボードでこれらの項目を設定すると、設定ファイルの同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定がある場合、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

:::

**設定例:**

```bash
mqtt {
  max_packet_size = 1MB
  # EMQX 5.10.6 以降
  # max_connect_user_properties = 100
  max_clientid_len = 65535
  max_topic_levels = 128
  max_qos_allowed = 2
  max_topic_alias = 65535
  retain_available = true
}
```

各設定項目の説明は以下の通りです。

| **設定項目**                      | ダッシュボード UI           | **説明**                                                                                         | **デフォルト値** | **設定可能値**               |
| -------------------------------- | --------------------------- | ------------------------------------------------------------------------------------------------ | ---------------- | ---------------------------- |
| `max_packet_size`                 | Max Packet Size             | MQTT パケットは MQTT クライアントと EMQX 間でメッセージを送信するために使用されます。<br /><br />許可される最大 MQTT パケットサイズを設定します。 | `1MB`            |                              |
| `max_connect_user_properties` <Badge type="tip" text="5.10.6+" /> | Max CONNECT User Properties | CONNECT パケットの2つのプロパティコレクション（CONNECT プロパティと Will プロパティ）に含まれる MQTT 5.0 のユーザープロパティペアの最大数を設定します。いずれかのプロパティに設定値を超えるユーザープロパティペアがある場合、EMQX は CONNECT パケットを拒否し接続を切断します。他の MQTT パケットタイプのユーザープロパティペア数は制限されません。パケットサイズは `max_packet_size` の制限を受けます。<br /><br />無制限にするには `infinity` を設定します。ランタイムでの変更は変更後に確立された接続にのみ適用される場合があります。 | `100`            | 0以上の整数、`infinity`      |
| `max_clientid_len`                | Max Client ID Length        | MQTT クライアントIDの最大長を設定します。<br /><br />過度に長いクライアントIDの使用を防止できます。 | `65535`          | `23` - `65535`               |
| `max_topic_levels`                | Max Topic Levels            | MQTT トピックはメッセージを整理・分類するために使用されます。<br /><br />トピックの最大レベル数を設定します。 | `128`            | `1` - `35`                   |
| `max_qos_allowed`                 | Max QoS                    | メッセージの信頼性と配信保証のレベルを決定する QoS（サービス品質）の最大レベルを設定します。 |                  |                              |
| `max_topic_alias`                 | Max Topic Alias             | トピックエイリアスは、完全なトピック名の代わりに短いエイリアスを使用して MQTT パケットのサイズを削減する方法です。<br /><br />MQTT セッションで使用可能な最大トピックエイリアス数を設定します。 | `65535`          | `1` - `65535`                |
| `retain_available`                | Retain Available            | 保持メッセージは、トピックに最後にパブリッシュされたメッセージを保存し、新規サブスクライバーが最新メッセージを受信できるようにします。<br /><br />MQTT の保持メッセージ機能を有効にするかどうかを設定します。 | `true`           | `true`, `false`              |

## サブスクリプション設定

EMQX におけるサブスクリプションとは、クライアントが EMQX のトピックにサブスクライブするプロセスを指します。クライアントがトピックにサブスクライブすると、そのトピックにパブリッシュされたメッセージを受信したいことを示します。

このセクションでは、共有サブスクリプション、ワイルドカードサブスクリプション、および排他サブスクリプションの設定方法を紹介します。

:::tip

対応する設定項目は EMQX ダッシュボード（**管理** -> **MQTT 設定** -> **一般**）でも確認できます。ダッシュボードでこれらの項目を設定すると、設定ファイルの同じ項目より優先されます。  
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

各設定項目の説明は以下の通りです。

| **設定項目**                    | ダッシュボード UI              | **説明**                                                                                         | **デフォルト値** | **設定可能値**                                                                                     |
| ------------------------------ | ----------------------------- | ------------------------------------------------------------------------------------------------ | ---------------- | -------------------------------------------------------------------------------------------------- |
| `wildcard_subscription`        | Wildcard Subscription Available | ワイルドカードサブスクリプションは、`+` や `#` などのワイルドカードを使って複数のトピックに一括でサブスクライブできます。<br /><br />ワイルドカードサブスクリプションを有効にするかどうかを設定します。 | `true`           | `true`, `false`                                                                                     |
| `exclusive_subscription`       | Exclusive Subscription        | 排他サブスクリプションは、1つのトピックに対して同時に1つの MQTT クライアントのみがサブスクライブできます。<br /><br />排他サブスクリプションを有効にするかどうかを設定します。 | `true`           | `true`, `false`                                                                                     |
| `shared_subscription`          | Shared Subscription Available | 共有サブスクリプションは、複数の MQTT クライアントがトピックのサブスクリプションを共有できます。<br /><br />共有サブスクリプションを有効にするかどうかを設定します。 | `true`           | `true`, `false`                                                                                     |
| `shared_subscription_strategy` |                               | 共有サブスクリプションを持つ MQTT クライアント間でメッセージを配信する戦略を定義します。<br /><br />`shared_subscription` が `true` の場合にのみ必要です。 | `round_robin`    | - `random`（ランダムにサブスクライバーへ配信）<br /><br />- `round_robin`（ラウンドロビン方式でサブスクライバーを選択）<br /><br />- `sticky`（最後に選択されたサブスクライバーに常に配信、切断時まで維持）<br /><br />- `hash`（`clientIds` のハッシュでサブスクライバーを選択） |

## 遅延パブリッシュ設定

遅延パブリッシュ機能は、クライアントがメッセージのパブリッシュを指定した時間だけ遅延させることを可能にします。この機能は、特定の時間にメッセージをパブリッシュしたい場合や、特定条件が満たされたときにメッセージを送信したい場合に有用です。

このセクションでは、遅延パブリッシュの有効化方法と許可される最大遅延メッセージ数の設定方法を紹介します。

**設定例:**

```bash
delay {
  delayed_publish_enabled = true
  max_delayed_messages = 0
}
```

各設定項目の説明は以下の通りです。

- `delayed_publish_enabled` は EMQX の遅延パブリッシュ機能を有効にするかどうかを設定します。デフォルト値は `true`、設定可能値は `true`、`false` です。  
- `max_delayed_messages` は許可される最大遅延メッセージ数を設定します。デフォルト値は `0` です。

## キープアライブ設定

キープアライブは2バイトの整数で、秒単位の時間間隔を示します。これは、MQTT クライアントと EMQX 間の接続がデータ送信がなくてもアクティブな状態を維持するための仕組みです。MQTT クライアントが EMQX に接続を確立するとき、CONNECT パケットのヘッダーのキープアライブ変数にゼロ以外の値を設定することで、双方の間でキープアライブ機構を有効にできます。キープアライブの動作詳細については、[MQTT キープアライブパラメータとは？](https://www.emqx.com/en/blog/mqtt-keep-alive) をご参照ください。

MQTT 5.0 プロトコルによると、キープアライブが有効なクライアントに対して、サーバーはクライアントからキープアライブ時間の1.5倍以内に MQTT コントロールパケットを受信しない場合、クライアントとのネットワーク接続を切断しなければなりません。  
そのため、EMQX ではクライアントのキープアライブタイムアウト状態を定期的にチェックするための設定オプション `keepalive_multiplier` を導入しています。デフォルト値は `1.5` です。

```bash
keepalive_multiplier = 1.5
```

タイムアウトの計算式は以下の通りです。  
$$
\text{Keep Alive} \times \text{keepalive\_multiplier}
$$

## セッション設定

MQTT におけるセッションとは、クライアントとブローカー間の接続を指します。EMQX では、クライアントが EMQX に接続するとセッションが確立され、トピックのサブスクライブやメッセージの受信、EMQX へのメッセージパブリッシュが可能になります。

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

各設定項目の説明は以下の通りです。

| **設定項目**                      | ダッシュボード UI           | **説明**                                                                                         | **デフォルト値**                                            | **設定可能値**                     |
| -------------------------------- | --------------------------- | ------------------------------------------------------------------------------------------------ | ------------------------------------------------------------ | --------------------------------- |
| `max_subscriptions`               | Max Subscriptions           | クライアントが持てる最大サブスクリプション数を設定します。                                     | `infinity`                                                   | `1` - `infinity`                  |
| `upgrade_qos`                     | Upgrade QoS                 | メッセージがパブリッシュされた後にクライアントが QoS（サービス品質）レベルをアップグレードできるかどうかを設定します。 | `false`（無効）                                             | `true`, `false`                   |
| `max_inflight`                    | Max Inflight                | QoS 1 および QoS 2 メッセージのうち、送信済みでまだアック（ACK）が返ってきていないメッセージの最大数を設定します。 | `32`                                                         | `1` - `65535`                     |
| `retry_interval`                  | Retry Interval              | QoS 1 または QoS 2 メッセージの再送間隔を設定します。                                         | `30s`<br />単位: 秒                                         | --                                |
| `max_awaiting_rel`                | Max Awaiting PUBREL         | 各セッションで `PUBREL` を受信するまで保留される QoS 2 メッセージの最大数を設定します。<br />この数を超えると、新規 QoS 2 `PUBLISH` リクエストはエラーコード `147(0x93)` で拒否されます。<br />MQTT で `PUBREL` は QoS 2 メッセージフローにおける制御パケットで、メッセージ配信保証に用いられます。 | `100`                                                        | `1` - `infinity`                  |
| `await_rel_timeout`               | Max Awaiting PUBREL TIMEOUT | `PUBREL` を受信するまでの待機時間を設定します。制限時間を超えると、EMQX はパケットIDを解放し、警告レベルのログを生成します。<br />注意：EMQX は `PUBREL` の有無にかかわらず受信した QoS 2 メッセージの転送を行います。 | `300s`<br />単位: 秒                                         | --                                |
| `session_expiry_interval`         | Session Expiry Interval     | セッションがアイドル状態のまま自動的に閉じられるまでの時間を設定します。<br />非 MQTT 5.0 クライアントのみ対象です。 | `2h`                                                         |                                   |
| `max_mqueue_len`                  | Max Message Queue Length    | 永続化クライアントが切断された場合やインフライトウィンドウが満杯の場合の最大キュー長を設定します。 | `1000`                                                       | `0` - `infinity`                  |
| `mqueue_priorities`               | Topic Priorities            | トピック優先度を設定します。ここでの設定は `mqueue_default_priority` の設定を上書きします。 | `disabled` <br />セッションは `mqueue_default_priority` の優先度を使用します。 | `disabled`<br />または<br />`1` - `255` |
| `mqueue_default_priority`         | Default Topic Priorities    | デフォルトのトピック優先度を設定します。                                                     | `lowest`                                                     | `highest`， `lowest`              |
| `mqueue_store_qos0`               | Store QoS 0 Message         | 接続が切断されセッションが維持されている場合に、QoS 0 メッセージをメッセージキューに保存するかどうかを設定します。 | `true`                                                       | `true`, `false`                   |
| `force_shutdown`                  | Enable Force Shutdown       | 強制シャットダウン機能を有効にするかどうかを設定します。メールボックスキュー長（`max_mailbox_size`）またはヒープサイズ（`max_heap_size`）が指定値に達した場合、クライアント接続処理が強制終了されます。 | `true`                                                       | `true`, `false`                   |
| `force_shutdown.max_mailbox_size` | Max Mailbox Size            | 強制シャットダウンをトリガーする最大メールボックスキュー長を設定します。                     | `1000`                                                       | `1` - `infinity`                  |
| `force_shutdown.max_heap_size`    | Max Heap Size               | 強制シャットダウンをトリガーする最大ヒープサイズを設定します。                               | `32MB`                                                       | --                                |
| `force_gc`                        | --                          | 指定されたメッセージ数（`count`）または受信バイト数（`bytes`）に達した場合に強制ガベージコレクションを有効にするかどうかを設定します。 | `true`                                                       | `true`, `false`                   |
| `force_gc.count`                  | --                          | 強制ガベージコレクションをトリガーする受信メッセージ数を設定します。                         | `16000`                                                      | `0` - `infinity`                  |
| `force_gc.bytes`                  | --                          | 強制ガベージコレクションをトリガーする受信バイト数を設定します。                             | `16MB`<br />単位: `MB`                                      | --                                |

:::tip

MQTT 設定をダッシュボードから行う場合は、ダッシュボード左のナビゲーションメニューから **管理** -> **MQTT 設定** をクリックしてください。ダッシュボードで設定した内容は設定ファイルの同じ項目より優先されます。  
設定ファイルから MQTT を設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定がある場合、ダッシュボードでの変更は一時的なものとなり、EMQX 再起動時に失われるためです。

:::

:::tip

EMQX はより詳細なカスタマイズに対応する多くの設定項目を提供しています。詳細は [EMQX Enterprise Configuration Manual for Enterprise](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/) をご参照ください。

:::
