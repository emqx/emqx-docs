# デバイスメッセージブロードキャスト（Bcast）

`emqx_bcast` プラグインは、バックエンドアプリケーションがHTTP経由でIoTデバイスにコマンド、通知、その他のメッセージを配信できるようにします。製品全体へのブロードキャスト、ターゲットを絞ったバッチ配信、QoS 1のオフライン再生をサポートしているため、アプリケーションはMQTT接続を維持したり、独自の一時的なオフライン配信キューやMQTT PUBACK追跡システムを構築したりする必要がありません。アプリケーションはペイロードを一度登録し、そのメッセージIDを後のバッチリクエストで再利用することも可能です。

このプラグインはEMQX Enterprise 6.2.4以降で利用可能です。

典型的なユースケースとしては、製品内のデバイスにサービス通知や設定更新信号をブロードキャストしたり、選択したデバイスにコマンドや設定更新を送信したり、一時的にオフラインだったデバイスが再接続した際にQoS 1のコマンドを配信したりすることが挙げられます。

## クイックスタート

この例では、製品 `P1` のオンラインデバイスに `Hello` をブロードキャストします。EMQX Enterprise 6.2.4以降が稼働しており、デバイス接続に [MQTTX CLI](https://mqttx.app/cli) が利用可能であることを前提としています。

### プラグインのインストールと起動

このクイックスタートではクラスター管理プラグインモードを使用します。[Download](#download) に記載のパッケージをダウンロードし、EMQXのプラグインディレクトリにコピーして、`<version>` をダウンロードしたプラグインのバージョンに置き換えてください。

```bash
cp emqx_bcast-<version>.tar.gz "$EMQX_HOME/plugins/"
emqx ctl plugins install emqx_bcast-<version> --cluster
emqx ctl plugins start emqx_bcast-<version>
```

シングルノード展開の場合は `--cluster` を省略してください。Dashboardからのインストールおよび起動も可能です。Dashboardインストールに必要な認可を含む両方法の詳細は [Install and Manage Plugins](../../plugin-management.md#install-and-manage-plugins) を参照してください。

### デバイス識別マッピングの設定

プラグインは各MQTTクライアントを以下の識別子にマッピングします。

- `ProductKey`：クライアントの `client_attrs.tns` ネームスペース属性
- `DeviceName`：MQTTクライアントID

Dashboardで **Management** -> **MQTT Settings** -> **Client Attributes** に移動し、属性 `tns` を追加して、その式を `nth(1, tokens(username, '-'))` に設定します。これは `ProductKey-DeviceName` 形式のユーザー名の最初のセグメントからネームスペースを導出する設定に相当します。

```hocon
mqtt.client_attrs_init = [
  { expression = "nth(1, tokens(username, '-'))", set_as_attr = tns }
]
```

この設定により、ユーザー名 `P1-device001`、クライアントID `device001` で接続するクライアントは、`ProductKey` が `P1`、`DeviceName` が `device001` となります。

クライアント属性の設定方法の詳細は [Set Client Attributes](../../../../develop/client-attributes/client-attributes.md#set-client-attributes) を参照してください。

設定適用後はクライアントを再接続し、EMQXが接続時に属性を初期化するようにしてください。

### APIキーの作成

Dashboardで **System** -> **API Keys** に移動し、**Administrator** ロールでAPIキーを作成します。**Namespace** は無効のままにしてグローバルキーを作成してください。**Custom Restricted Permissions** を選択し、`plugin_api` スコープを選択します。APIキーとシークレットはすぐに保存してください。詳細な手順は [Create API Keys](../../../api.md#create-api-keys) を参照してください。

`plugin_api` スコープは `/api/v5/plugin_api/emqx_bcast/*` 以下のBcastランタイムエンドポイントへの認可を付与します。プラグイン管理エンドポイント `/api/v5/plugins*` には認可されず、こちらは `system` スコープが必要です。

### デバイスの接続とサブスクライブ

以下のコマンドを実行し、`device001` をユーザー名 `P1-device001` で接続し、製品 `P1` のデフォルトブロードキャストトピックにサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 \
  -i device001 \
  -u P1-device001 \
  -t '/sys/broadcast/P1' \
  -q 1 -v
```

MQTTリスナーが認証を必要とする場合は、対応するパスワードやTLSオプションを追加してください。デフォルトトピックで `BatchPub` メッセージを受信するには、代わりに `/P1/device001/user/get` にサブスクライブします。

対象クライアントは配信トピックにサブスクライブしている必要があります。プラグインはクライアントが接続しているだけではメッセージを配信しません。

### ブロードキャストの送信と確認

MQTTXクライアントを起動したまま、別のターミナルで `<api_key>` と `<api_secret>` を先ほど作成した認証情報に置き換えて以下を実行します。

```bash
curl -u '<api_key>:<api_secret>' \
  -X POST 'http://127.0.0.1:18083/api/v5/plugin_api/emqx_bcast/pub' \
  -H 'Content-Type: application/json' \
  -d '{"Action":"PubBroadcast","ProductKey":"P1","MessageContent":"SGVsbG8="}'
```

`MessageContent` はbase64エンコードされた文字列でなければなりません。この例の `SGVsbG8=` は `Hello` にデコードされます。

EMQXは以下のようなHTTP `200` レスポンスを返します。

```json
{
  "Success": true,
  "RequestId": "550e8400-e29b-41d4-a716-446655440000",
  "MessageId": "550e8400-e29b-41d4-a716-446655440000"
}
```

MQTTXクライアントはトピック `/sys/broadcast/P1` でペイロード `Hello` を受信します。

HTTP `200` はEMQXがリクエストを受理したことを意味し、配信の成功を保証するものではありません。各QoSレベルの配信保証については [Delivery Semantics](#delivery-semantics) を参照してください。

::: warning 重要なお知らせ

Bcastはメッセージをクライアントチャネルに直接送信します。これらのメッセージはパブリッシュ認可チェックや通常のMQTTパブリッシュパイプライン（ルールエンジン、スキーマ検証、メッセージ変換、保持メッセージ、遅延パブリッシュを含む）をバイパスします。

Bcast APIへのアクセスは信頼できる呼び出し元のみに限定し、呼び出しアプリケーション側でペイロードとターゲット識別子の検証を行ってください。

:::

## メッセージアクション

すべてのメッセージアクションは以下のエンドポイントを使用します。

```http
POST /api/v5/plugin_api/emqx_bcast/pub
```

JSONリクエストボディの `Action` フィールドで操作を指定します。`MessageContent` はbase64エンコード済みである必要があります。

### オンラインデバイスへのブロードキャスト

`PubBroadcast` は製品内の配信トピックにサブスクライブしているすべてのオンラインサブスクライバーにメッセージを送信します。メッセージは保存されないため、オフラインデバイスは受信しません。

```json
{
  "Action": "PubBroadcast",
  "ProductKey": "P1",
  "MessageContent": "SGVsbG8="
}
```

プラグインはデフォルトで `/sys/broadcast/${productKey}` に展開される `broadcast_topic` テンプレートを展開します。`TopicFullName` に具体的なカスタムトピックを設定することも可能です。`TopicFullName` にはワイルドカードやテンプレートプレースホルダーは使用できません。

デフォルトの最大デコード済みペイロードサイズは64KiBです。

### デバイスリストへの送信

`BatchPub` は明示的なデバイスリストにメッセージを送信します。1リクエストで最大 `max_device_count` 個のユニークなデバイス名を指定できます。デフォルトは `10,000` です。

```json
{
  "Action": "BatchPub",
  "ProductKey": "P1",
  "DeviceName": ["device001", "device002"],
  "MessageContent": "SGVsbG8=",
  "Qos": 1
}
```

以下のペイロードフィールドのうち、いずれか一つを指定してください。

- `MessageContent`：インラインのbase64エンコード済みペイロード。デフォルトの最大デコード済みペイロードサイズは10KiBです。
- `MessageId`：`RegisterMessage` または以前のQoS 1バッチリクエストで作成されたペイロードのID。

`BatchPub` の配信トピックは以下の順で選択されます。

1. `${productKey}` と `${deviceName}` が展開される `TopicTemplateName`
2. `/${productKey}/${deviceName}/user/${TopicShortName}` に展開される `TopicShortName`
3. デフォルトの `batch_topic`（`/${productKey}/${deviceName}/user/get`）

### メッセージの登録と再利用

`RegisterMessage` は後続の `BatchPub` リクエストで再利用可能なペイロードを保存します。

```json
{
  "Action": "RegisterMessage",
  "MessageContent": "SGVsbG8="
}
```

レスポンスには `MessageId` が含まれます。同一内容の登録は同じIDを返し、TTLを更新します。保存されたペイロードは不変です。

既存メッセージのTTLを更新するには、内容ではなくIDを送信してください。

```json
{
  "Action": "RegisterMessage",
  "MessageId": "550e8400-e29b-41d4-a716-446655440000"
}
```

`MessageContent` と `MessageId` は排他です。

## 配信セマンティクス

`BatchPub` の `Qos` フィールドは `0` または `1` を受け付け、デフォルトは `0` です。

| 要求されたQoS | オンラインデバイス | オフラインデバイス | 保存と確認 |
| --- | --- | --- | --- |
| `0` | 対象がオンラインかつサブスクライブしている場合に配信 | スキップ | 保存やアック追跡なし |
| `1` | サブスクリプションQoSが1の場合に配信およびPUBACKまで追跡 | デバイス再接続・サブスクライブ後に保存・再生 | 保留配信は `msg_ttl`（デフォルト15日）後に期限切れ |

実際の配信QoSは要求QoSと対象サブスクリプションQoSの低い方になります。QoS 1リクエストがQoS 0サブスクリプションに届いた場合、プラグインはクライアントチャネルにメッセージを渡した時点で配信完了とみなします。

PUBACKはMQTTプロトコルレベルでの受信確認であり、デバイスアプリケーションがメッセージを処理したりコマンドを実行したことを保証しません。

QoS 1のバッチ配信は非同期かつ少なくとも一回配信です。クライアントは特に再接続やセッション乗っ取り時に重複メッセージを許容する必要があります。HTTP `200` の成功応答はEMQXが非同期処理のためにリクエストを受理したことを示し、メッセージが保存または配信されたことを意味しません。受理ノードが保存完了前に障害が発生した場合、リクエストは失われる可能性があります。

保留中のQoS 1状態はコアノード間でメモリ内レプリケーションされます。1つのコアノード障害には耐えられますが、クラスター全体の再起動には耐えられません。プロデューサーはクラスター完全再起動後にメッセージを再送できる必要があります。

QoS 0メッセージもセッション乗っ取りウィンドウ中に重複する可能性があります。

## プラグインの設定

以下の表は有効な設定とそのデフォルト値を示します。

| 設定項目 | デフォルト | 説明 |
| --- | --- | --- |
| `broadcast_topic` | `/sys/broadcast/${productKey}` | `PubBroadcast` のトピックテンプレート |
| `batch_topic` | `/${productKey}/${deviceName}/user/get` | `BatchPub` のデフォルトトピックテンプレート |
| `msg_ttl` | `15d` | 登録メッセージおよび保留中QoS 1配信のTTL。変更は更新後に作成されたレコードにのみ適用 |
| `cleanup_interval` | `60s` | 期限切れレコード削除の間隔 |
| `max_device_count` | `10000` | 1回の `BatchPub` リクエストで指定可能な最大デバイス数 |
| `max_message_size_broadcast` | `65536` | ブロードキャストの最大デコード済みペイロードサイズ（バイト） |
| `max_message_size_batch` | `10240` | バッチ配信の最大デコード済みペイロードサイズ（バイト） |
| `max_pending_deliveries` | `10000000` | クラスター全体の保留中QoS 1配信の上限 |
| `max_pending_deliveries_per_device` | `100` | デバイスごとの保留中QoS 1配信の上限。値は10〜200に制限。起動時やフェイルオーバー時にベストエフォートで適用 |
| `delivery_pool_size` | `0` | 配信プールごとのワーカー数。`0` はErlangスケジューラー数に自動設定。変更時はプールが再起動 |

設定例：

```hocon
broadcast_topic = "/sys/broadcast/${productKey}"
batch_topic = "/${productKey}/${deviceName}/user/get"
msg_ttl = 15d
cleanup_interval = 60s
max_device_count = 10000
max_message_size_broadcast = 65536
max_message_size_batch = 10240
max_pending_deliveries = 10000000
max_pending_deliveries_per_device = 100
delivery_pool_size = 0
```

これらの設定は標準プラグイン設定APIを使用して更新します。

```http
PUT /api/v5/plugins/<name-vsn>/config
```

インストール、起動、設定手順の詳細は [Install and Manage Plugins](../../plugin-management.md#install-and-manage-plugins) を参照してください。`/api/v5/plugins*` 以下のREST API操作には `system` スコープが必要です。ノードピン留めプラグインの場合、設定更新は可能ですがREST APIでのライフサイクル管理はできません。

## APIの呼び出し

EMQXのAPIキーとシークレットを使ったHTTP Basic認証を使用します。

```bash
curl -u '<api_key>:<api_secret>' \
  -X POST 'http://127.0.0.1:18083/api/v5/plugin_api/emqx_bcast/pub' \
  -H 'Content-Type: application/json' \
  -d '{"Action":"PubBroadcast","ProductKey":"P1","MessageContent":"SGVsbG8="}'
```

DashboardユーザーまたはAPIキーは `plugin_api` または `system` スコープを持ち、かつロールとネームスペース権限が要求されたHTTPメソッドを許可している必要があります。プラグインAPIゲートウェイは `system` スコープを受け入れますが、Bcastランタイム呼び出しには制限された `plugin_api` スコープを推奨します。`plugin_api` スコープは `/api/v5/plugins*` 以下のプラグインライフサイクルエンドポイントを認可しません。

`plugin_api` スコープはプラグインAPIゲートウェイを通じて公開されるすべてのエンドポイントへのアクセス権を付与します。Bcastではメッセージおよび配信削除、メトリクスリセットエンドポイントも含まれるため、付与前にすべての公開操作を確認してください。

成功したリクエストはHTTP `200` を返します。

```json
{
  "Success": true,
  "RequestId": "550e8400-e29b-41d4-a716-446655440000",
  "MessageId": "550e8400-e29b-41d4-a716-446655440000"
}
```

エラー応答は以下の形式です。

```json
{
  "Success": false,
  "RequestId": "550e8400-e29b-41d4-a716-446655440000",
  "Code": "InvalidBase64",
  "ErrorMessage": "Invalid Base64 encoding"
}
```

よくあるエラー：

| HTTPステータス | コード | 原因 |
| --- | --- | --- |
| `400` | `InvalidProductKey`, `InvalidDeviceName`, `DuplicateDeviceName` | 製品またはデバイス識別子が欠落または無効、またはデバイスリストに重複がある |
| `400` | `DeviceCountExceeded`, `MessageTooLarge`, `InvalidBase64` | リクエストが設定上限を超過、またはbase64が無効 |
| `400` | `InvalidTopicTemplate`, `InvalidQos` | トピックフィールドが無効、または `Qos` が `0` または `1` でない |
| `400` | `MessageNotFound`, `MessageIdContentConflict`, `InvalidMessageId` | 参照されたメッセージが存在しない、ペイロードフィールドが競合、またはIDが無効 |
| `429` | `QuotaExceeded` | グローバルまたはデバイスごとの保留配信上限に達した |
| `429` | `Busy` | ローカルQoS 1取り込みキューが満杯。後で再試行 |

## メッセージと配信の管理

管理エンドポイントはメタデータを公開し、メッセージペイロードの内容は返しません。

| メソッド | エンドポイント | 説明 |
| --- | --- | --- |
| `GET` | `/api/v5/plugin_api/emqx_bcast/messages?limit=100&cursor=<cursor>` | 登録済みメッセージの一覧。`limit` は1〜1000の範囲で指定 |
| `GET` | `/api/v5/plugin_api/emqx_bcast/messages/:messageId` | メッセージのメタデータと未完了配信数の取得 |
| `DELETE` | `/api/v5/plugin_api/emqx_bcast/messages/:messageId` | メッセージと関連する保留配信の削除 |
| `GET` | `/api/v5/plugin_api/emqx_bcast/deliveries?product_key=<key>&device_name=<name>` | 1デバイスの保留配信一覧。両クエリパラメータ必須 |
| `GET` | `/api/v5/plugin_api/emqx_bcast/deliveries/:deliveryId` | 1つの保留配信の取得 |
| `DELETE` | `/api/v5/plugin_api/emqx_bcast/deliveries/:deliveryId` | 1つの保留配信の削除 |

削除はすでに配信中の配信を取り消すことはできません。メッセージ削除はすべての稼働中コアノードの参加が必要です。コアノードが利用不可または互換性がない場合、`500 InternalError` を返し、いかなるレコードも削除しません。

## Bcastのモニタリング

プラグインはPrometheus形式のテキストメトリクスを以下で公開します。

```http
GET /api/v5/plugin_api/emqx_bcast/metrics
```

メトリクスはノードローカルです。すべてのEMQXノードをスクレイプし、クラスター全体で集計してください。QoS 1カウンターは以下の関係を最終的に満たします。

```text
wanted = acked + auto_acked + ttl_expired + canceled + queued + inflight
```

対応するメトリクス名は `bcast_batch_pub_qos1_` プレフィックスを使用します。ライブのバックログは `queued` と `inflight` ゲージを監視し、重複配信試行は `redelivered` カウンターを監視してください。

以下のエンドポイントはすべての稼働ノードでメトリクスをリセットします。

```http
POST /api/v5/plugin_api/emqx_bcast/metrics/reset
```

メンテナンスやテストウィンドウ中のみ使用してください。いずれかのノードに保留中または配信中の配信がある場合、`409 PendingDeliveries` を返します。リセットが一部のノードでのみ成功した場合、`500 PartialReset` を返し影響を受けたノードを特定します。

## 制限事項

- Bcastはリスナーのマウントポイントや `namespace_as_mountpoint` をサポートしていません。これらの機能は保存されたサブスクリプションフィルターにプレフィックスを付与し、Bcastのマウントされていない配信トピックと一致しなくなるためです。
- ローリングアップグレード中、プラグインが稼働していないノードに接続されたクライアントは保留中のBcast配信を受信できません。プラグインを起動し、`GET /api/v5/plugin_api/emqx_bcast/metrics` が `200` を返すことを確認してから、そのノードにMQTTまたはBcast APIトラフィックを向けてください。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各EMQXリリースのtarball：

| EMQXバージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.2.4 | 0.4.5 | [emqx_bcast-0.4.5.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.2.4/emqx_bcast-0.4.5.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.2.4/emqx_bcast-0.4.5.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
