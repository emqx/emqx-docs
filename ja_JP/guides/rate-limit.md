# Rate Limit

EMQX は、接続速度およびメッセージ速度に対して制限を指定できるバックプレッシャースキームを使用しており、入口でのシステム過負荷を回避し、予測可能なスループットでシステムの安定性を保証します。

## Listener-Level Limiters

リミッターはリスナー単位で動作可能です。EMQX は以下の種類のリミッターを使用してレート制限を指定します。

| 種類                         | ダッシュボードUI                                         | 説明                                                        | 過負荷時の動作                   |
| :--------------------------- | ------------------------------------------------------ | :----------------------------------------------------------- | :------------------------------ |
| bytes_rate                   | Max Message Publishing Traffic (Per Client)            | 単一クライアントが1秒あたりにパブリッシュするメッセージのバイト数。 | クライアントからのメッセージ受信を一時停止 |
| bytes_burst                  | Max Message Publishing Traffic Burst (Per Client)      | 通常の `Data Publishing Rate` に基づく、単一クライアントがバーストで送信可能なバイト数。 | クライアントからのメッセージ受信を一時停止 |
| messages_rate                | Max Message Publishing Rate (Per Client)               | 単一クライアントが1秒あたりにパブリッシュするメッセージ数。 | クライアントからのメッセージ受信を一時停止 |
| messages_burst               | Max Message Publishing Burst (Per Client)              | 通常の `Messages Publish Rate` に加えて、単一クライアントがバーストで送信可能なメッセージ数。 | クライアントからのメッセージ受信を一時停止 |
| subscribes_rate              | Subscribes Rate                                        | クライアント接続が設定された間隔内に送信可能な `SUBSCRIBE` パケットの最大数。 | パケットを処理せず、サブスクリプションを作成しません。各トピックフィルターに対して `SUBACK` に失敗コードを返します。 |
| subscribes_burst             | Subscribes Burst                                       | クライアント接続がバーストで送信可能な追加の `SUBSCRIBE` パケット数。 | 上記と同様                      |
| max_conn_rate                | Max Connection Rate (Listener)                         | リスナーが新規接続を受け入れる通常のレート。                   | 接続クォータが尽きると新規接続を拒否します。 |
| max_conn_burst               | Max Connection Burst (Listener)                        | リスナーが通常レートを超えてバーストで受け入れ可能な接続数。     | 接続クォータが尽きると新規接続を拒否します。 |

MQTT TCP および SSL/TLS リスナーは、接続レート制限で拒否された接続をデフォルトで即座に切断します。リスナーまたはゾーンレベルで制限が設定されている場合でも、これらの接続の切断を遅延させることが可能です。詳細は [Delay Closing Rate-Limited Connections](./configuration/listener.md#delay-closing-rate-limited-connections) を参照してください。

配信レートリミッターはリスナー単位で動作しますが、過負荷時の動作が異なります。詳細は [Delivery Rate Limiters](#delivery-rate-limiters) をご覧ください。

### Listener-Level Limiters の設定

ダッシュボードの **Management** -> **Listeners** ページで各リスナーのレート制限を設定できます。

または、設定ファイルを通じて設定可能です。例えば、デフォルトの TCP リスナーにリミッターを設定するには、`emqx.conf` ファイルで以下のように設定します。

```bash
listeners.tcp.default {
  bind = "0.0.0.0:1883"
  max_conn_rate = "1000/s"
  max_conn_burst = "10000/60m"
  messages_rate = "1000/s"
  messages_burst = "10000/60m"
  subscribes_rate = "120/1m"
  subscribes_burst = "10/10s"
  bytes_rate = "1MB/s"
  bytes_burst = "100MB/60m"
}
```

この設定は以下を意味します：

- リスナーの新規接続受け入れ通常レートは1秒あたり1,000接続。
- リスナーは通常レートに加え、60分ごとにリフィルされる10,000接続のバーストクォータを持つ。
- クライアントごとのメッセージ最大パブリッシュレートは1秒あたり1,000メッセージ。
- リスナーは60分ごとに短時間で最大10,000メッセージのバーストを許容。
- 各クライアントは1分あたり最大120の `SUBSCRIBE` パケットを送信可能で、10秒ごとに最大10パケットの追加バーストが許容される。
- クライアントごとのデータ最大パブリッシュレートは1秒あたり1MB。
- リスナーは60分ごとに短時間で最大100MBのバーストを許容。

### Subscribe Packet Rate Limiters

サブスクライブパケットのレート制限は各クライアント接続に独立して適用されます。

リミッターはパケット内のトピックフィルター数ではなく、`SUBSCRIBE` パケット数をカウントします。複数のトピックフィルターを含む `SUBSCRIBE` パケットも1単位としてカウントされます。制限に達すると、EMQX はパケットを処理せずサブスクリプションを作成しませんが、クライアント接続は維持されます。MQTT 5.0 では、EMQX はすべてのトピックフィルターに対して `Quota Exceeded` 理由コード（0x97）を含む `SUBACK` を返します。MQTT 3.x では、すべてのトピックフィルターに対して `SUBACK` 失敗コード（0x80）を返します。

`subscribes_rate` のデフォルト値は `infinity` で、制限は無効です。管理対象ネームスペースに設定した場合、ネームスペースレベルのサブスクライブパケットレート制限がリスナーレベルの制限を上書きします。詳細は [Configure and Manage Namespaces](multi-tenancy/configure-manage-namespace.md#namespace-rate-limits) を参照してください。

## Node-Level Limiters

リミッターはノード単位でも動作可能で、各 EMQX ノードへの個別クライアント接続の速度や、ノードへのメッセージ・データのパブリッシュ速度を制限します。EMQX ノードは以下の種類のリミッターを使用してレート制限を指定します。

| 種類           | ダッシュボードUI           | 説明                                                        | 過負荷時の動作                                               |
| -------------- | ------------------------ | ------------------------------------------------------------ | ------------------------------------------------------------ |
| bytes_rate     | Data Publish Rate        | 単一クライアントが各 EMQX ノードにパブリッシュするデータ量（バイト単位）。 | 制限に達すると、QoS 0 メッセージは破棄され、QoS 1 および QoS 2 メッセージは「Quota Exceeded」エラー（0x97）で拒否されます。 |
| bytes_burst    | Data Publish Burst       | 通常の `data publish rate` に基づくクライアントごとのバースト許容量。 | 制限に達すると、QoS 0 メッセージは破棄され、QoS 1 および QoS 2 メッセージは「Quota Exceeded」エラー（0x97）で拒否されます。 |
| messages_rate  | Message Publish Rate     | 単一クライアントが各 EMQX ノードにメッセージをパブリッシュするレート。 | 制限に達すると、QoS 0 メッセージは破棄され、QoS 1 および QoS 2 メッセージは「Quota Exceeded」エラー（0x97）で拒否されます。 |
| messages_burst | Message Publish Burst    | 通常の `message publishing rate` に基づくノード単位のバースト許容量。 | 制限に達すると、QoS 0 メッセージは破棄され、QoS 1 および QoS 2 メッセージは「Quota Exceeded」エラー（0x97）で拒否されます。 |
| max_conn_rate  | Maximum Connection Rate  | ノード単位で新規接続を受け入れるレート。                     | 制限に達すると、Accept キューの接続処理を一時停止し、新規接続の遅延または拒否が発生します。 |
| max_conn_burst | Maximum Connection Burst | ノードがバーストで受け入れ可能な最大接続数。                 | 新規接続の受信を一時停止します。                             |

### Node-Level Limiters の設定

ダッシュボードの **Management** -> **MQTT Configuration** ページで各ノードのレート制限を設定できます。

または、設定ファイルを通じて設定可能です。例えば、`emqx.conf` に以下のように設定します。

```bash
mqtt.limiter {
  max_conn_rate = "1000/s"
  max_conn_burst = "10000/60m"
  messages_rate = "500/10s"
  messages_burst = "10000/60m"
  bytes_rate = "500KB/s"
  bytes_burst = "100MB/60m"
}
```

ゾーンレベルのリミッターは `zone` セクション内に以下のように埋め込めます。

```bash
zones.my_zone.mqtt {
  limiter {...}
}
```

- ノードは10秒あたり最大500メッセージを受信可能で、それを超えるメッセージは破棄または拒否されます。
- ノードは60分ごとに短時間で最大10,000メッセージのバーストを許容します。
- ノードは10秒あたり最大500MBのデータを受信可能で、それを超えるデータは破棄または拒否されます。
- ノードは60分ごとに短時間で最大100MBのバーストを許容します。

## Delivery Rate Limiters

上記のパブリッシュ側リミッターに加え、EMQX はサブスクライバー側の配信レート制限もサポートしています。これらのリミッターは、どのクライアントがパブリッシュしたかに関わらず、EMQX がサブスクライブクライアントにメッセージを配信する速度を制御します。

| 種類                    | ダッシュボードUI                              | 説明                                                        | 過負荷時の動作                                               |
| ----------------------- | ----------------------------------------- | ------------------------------------------------------------ | ------------------------------------------------------------ |
| delivery_messages_rate  | Max Message Delivery Rate (Per Client)          | ノード単位で単一サブスクライバーに配信されるメッセージの最大レート。 | QoS 0 メッセージは破棄されます。QoS 1 および QoS 2 メッセージは内部キューに入り、リミッター設定に基づく遅延後に再試行されます。 |
| delivery_messages_burst | Max Message Delivery Burst (Per Client)         | `delivery_messages_rate` に対するバースト許容量。           | 上記と同様。                                               |
| delivery_bytes_rate     | Max Message Delivery Traffic (Per Client)       | ノード単位で単一サブスクライバーに配信されるデータの最大レート（バイト単位）。 | QoS 0 メッセージは破棄されます。QoS 1 および QoS 2 メッセージは内部キューに入り、リミッター設定に基づく遅延後に再試行されます。 |
| delivery_bytes_burst    | Max Message Delivery Traffic Burst (Per Client) | `delivery_bytes_rate` に対するバースト許容量。              | 上記と同様。                                               |

配信レート制限が QoS 1 または QoS 2 メッセージをブロックすると、EMQX はそのメッセージと後続の QoS 1 および QoS 2 メッセージをまとめてキューイングします。これにより、配信レートリミッター自体が後続のメッセージが先行することを防ぎます。

パブリッシュ側リミッターとは異なり、配信リミッターはチャネル単位のみで動作し、クライアント接続ごとに適用され、ゾーンやリスナーグループ間で共有されません。

::: tip
配信レートリミッターはメモリーセッション（`durable_sessions.enable = false`）でのみサポートされます。永続化セッションが有効な場合は効果がありません。
:::

### Delivery Rate Limiters の設定

ダッシュボードの **Management** -> **Listeners** ページで各リスナーの配信レート制限を設定できます。

または、設定ファイルを通じて設定可能です。例えば、デフォルトの TCP リスナーに配信レート制限を設定するには、`emqx.conf` ファイルで以下のように設定します。

```bash
listeners.tcp.default {
  bind = "0.0.0.0:1883"
  delivery_messages_rate = "100/s"
  delivery_messages_burst = "500/10s"
  delivery_bytes_rate = "1MB/s"
  delivery_bytes_burst = "10MB/10s"
}
```

この設定は以下を意味します：

- 各サブスクライバーは EMQX から最大100メッセージ／秒を受信し、それを超える QoS 0 メッセージは破棄され、QoS 1/2 メッセージはキューイングされて再試行されます。
- 各サブスクライバーは最大1MB／秒のメッセージデータを受信し、オーバーフロー時の動作は上記と同様です。

未指定の場合、デフォルト値は `infinity` であり、配信側のレート制限を必要としない既存のデプロイメントとの後方互換性を維持します。

## Rate Unit

### 時間単位

レート値でサポートされる時間単位は以下の通りです。

- **s** : 秒
- **m** : 分
- **h** : 時間
- **d** : 日

時間単位は間隔値としても指定可能で、例えば `1000/10s` は「10秒ごとに1000の制限を設定する」という意味です。

### サイズ単位

レート値でサポートされるサイズ単位は以下の通りです。

- **KB** : キロバイト
- **MB** : メガバイト
- **GB** : ギガバイト
