# リスナー設定

EMQXでは、リスナーはMQTTクライアントからのリクエストを受信するために設定されます。EMQXは以下のメッセージ転送プロトコルをサポートしています。

- TCP: ポート `1883`
- SSL: ポート `8883`
- WebSocketリスナー: `8083`
- セキュアWebSocketリスナー: `8084`

::: tip

リスナーはダッシュボードの左側ナビゲーションメニューの **Management** -> **Listeners** からも設定できます。  
設定ファイルからリスナーを設定する場合は、`emqx.conf` ではなく `base.hocon` の使用を推奨します。  
`emqx.conf` に設定を記述すると、ダッシュボードからの変更は一時的なものとなり、EMQX再起動時に失われるためです。

:::

::: tip

EMQXはカスタマイズニーズに対応するため、より多くの設定項目を提供しています。詳細は[EMQX Enterprise Configuration Manual](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)をご参照ください。

:::

## リスナー名の要件

EMQX 6.0.4以降、新規作成されるMQTTリスナーの名前は以下の要件を満たす必要があります。

- 名前は1～64バイトの長さであること。
- 名前はASCIIの英字または数字で始まること。
- 名前はASCIIの英字、数字、ハイフン（`-`）、アンダースコア（`_`）のみを含むこと。

これらの要件を満たさない場合、EMQXはリスナー作成要求を拒否します。アップグレード前に存在した64バイトを超える名前のMQTTリスナーについては、設定の更新や削除は可能ですが、名前の変更はできません。

## TCPリスナーの設定

TCPリスナーは特定のネットワークポートで着信TCP接続を待ち受けるネットワークサービスです。TCP/IPネットワーク上でクライアントとEMQX間の接続確立および管理に重要な役割を果たします。

EMQXでTCPリスナーを設定するには、EMQXインストールディレクトリの `etc` フォルダ内の `base.hocon` ファイルに `listeners.tcp` の設定項目を追加します。

例えば、ポート `1883` でTCPリスナーを有効化し、最大1,024,000の同時接続を許可する設定は以下の通りです。

```bash
listeners.tcp.default {
  bind = "0.0.0.0:1883"
  max_connections = 1024000
}
```

ここで、

- `listeners.tcp.default` はリスナーを有効化する設定で、`default` はリスナー名です。任意のリスナー名に変更可能です。
- `bind` はリスナーのIPアドレスとポートを設定し、ここでは任意のIPアドレスからのポート `1883` への全ての着信を待ち受けます。
- `max_connections` はリスナーが許可する最大同時接続数を設定します。デフォルト値は `infinity`（無制限）です。

## SSLリスナーの設定

SSLリスナーはSSL（Secure Sockets Layer）接続の着信を待ち受けるネットワークサービスです。EMQXでは、クライアントとEMQX間の通信を暗号化し、ネットワークトラフィックを保護するために使用されます。

EMQXでSSLリスナーを設定するには、`etc` フォルダ内の `base.hocon` ファイルに `listeners.ssl` の設定項目を追加します。

例えば、ポート `8883` でSSLリスナーを有効化し、最大1,024,000の同時接続を許可する設定は以下の通りです。

```bash
listeners.ssl.default {
  bind = "0.0.0.0:8883"
  max_connections = 1024000
  ssl_options {
    cacertfile = "etc/certs/cacert.pem"
    certfile = "etc/certs/cert.pem"
    keyfile = "etc/certs/key.pem"
    verify = verify_none
    fail_if_no_peer_cert = false
  }
}
```

ここで、

- `listeners.ssl.default` はリスナーを有効化します。
- `bind` はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート `8883` への全ての着信を待ち受けます。
- `max_connections` はリスナーが許可する最大同時接続数で、デフォルトは `infinity` です。
- `ssl_options` はリスナーのSSL/TLS設定オプションで、以下のプロパティを持ちます。
  - `cacertfile`: クライアント証明書の真正性を検証するために使用する信頼済みCA（認証局）証明書を含むPEMファイル。
  - `certfile`: リスナー用のSSL/TLS証明書チェーンを含むPEMファイル。証明書がルートCAから直接発行されていない場合は、中間CA証明書をリスナー証明書の後に連結してチェーンを形成します。
  - `keyfile`: SSL/TLS証明書に対応する秘密鍵を含むPEMファイル。
  - `verify`: クライアント証明書の真正性を検証する場合は `verify_peer`、検証しない場合は `verify_none` を設定します。
  - `fail_if_no_peer_cert`: `true` に設定すると、クライアントが証明書を送信しない（空の証明書を送る）場合に接続を拒否します。`false` の場合は、無効な証明書を送信した場合のみ拒否し、空の証明書は有効とみなします。

## WebSocketリスナーの設定

WebSocketリスナーはWebSocket経由でメッセージを受信・処理するネットワークサービスです。EMQXのWebSocketサポートにより、クライアントはWebSocketプロトコルを使ってEMQXに接続し、リアルタイムでデータ交換が可能になります。

MQTT over WebSocketの仕組みや典型的な利用シナリオの概要は、[MQTT over WebSocket](../../develop/connect-emqx/mqtt-over-websocket.md)をご覧ください。

EMQXでWebSocketリスナーを設定するには、`etc` フォルダ内の `base.hocon` ファイルに `listeners.ws` の設定項目を追加します。

例えば、ポート `8083` でWebSocketリスナーを有効化し、最大1,024,000の同時接続を許可する設定は以下の通りです。

```bash
listeners.ws.default {
  bind = "0.0.0.0:8083"
  max_connections = 1024000
  websocket.mqtt_path = "/mqtt"
}
```

ここで、

- `listeners.ws.default` はリスナーを有効化します。
- `bind` はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート `8083` への全ての着信を待ち受けます。
- `max_connections` はリスナーが許可する最大同時接続数で、デフォルトは `infinity` です。
- `websocket.mqtt_path` はWebSocketのMQTTプロトコルのパスを設定し、デフォルトは `/mqtt` です。

## セキュアWebSocketリスナーの設定

セキュアWebSocketリスナーは、SSLまたはTLSプロトコルを使用してWebSocketクライアントとブローカー間のデータを暗号化するWebSocketリスナーです。EMQXでは、WebSocketクライアントとEMQX間で交換される機密データを保護する重要なセキュリティ対策となっています。

EMQXでセキュアWebSocketリスナーを設定するには、`etc` フォルダ内の `base.hocon` ファイルに `listeners.wss` の設定項目を追加します。

例えば、ポート `8084` でセキュアWebSocketリスナーを有効化し、最大1,024,000の同時接続を許可する設定は以下の通りです。

```bash
listeners.wss.default {
  bind = "0.0.0.0:8084"
  max_connections = 1024000
  websocket.mqtt_path = "/mqtt"
  ssl_options {
    cacertfile = "etc/certs/cacert.pem"
    certfile = "etc/certs/cert.pem"
    keyfile = "etc/certs/key.pem"
  }
}
```

ここで、

- `listeners.wss.default` はリスナーを有効化します。
- `bind` はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート `8084` への全ての着信を待ち受けます。
- `max_connections` はリスナーが許可する最大同時接続数で、デフォルトは `infinity` です。
- `websocket.mqtt_path` はWebSocketのMQTTプロトコルのパスを設定し、デフォルトは `/mqtt` です。
- `ssl_options` はリスナーのSSL/TLS設定オプションで、以下のプロパティを持ちます。
  - `cacertfile`: クライアント証明書の真正性を検証するために使用する信頼済みCA（認証局）証明書を含むPEMファイル。
  - `certfile`: リスナー用のSSL/TLS証明書チェーンを含むPEMファイル。証明書がルートCAから直接発行されていない場合は、中間CA証明書をリスナー証明書の後に連結してチェーンを形成します。
  - `keyfile`: SSL/TLS証明書に対応する秘密鍵を含むPEMファイル。

## 転送されたクライアントアドレス（WebSocketリスナー）

WebSocketおよびセキュアWebSocketリスナーには、リスナーがプロキシやロードバランサーの背後にある場合にEMQXがクライアントの送信元アドレスをどのように判定するかを制御する2つのオプションがあります。

- `websocket.proxy_address_header`（デフォルト: `x-forwarded-for`）
- `websocket.proxy_port_header`（デフォルト: `x-forwarded-port`）

WebSocketアップグレード要求に設定されたヘッダーが存在する場合、EMQXはヘッダー値の最初（左端）のエントリをクライアントの送信元IPアドレス（またはポート）として使用します。これにより、IPベースの認可ルール、禁止クライアント、フラッピング検出、監査およびトレースログはクライアントの送信元IPとしてこの派生アドレスを参照します。

::: warning 信頼できるプロキシの背後でのみ転送されたアドレスヘッダーを信用してください

ヘッダー値はクライアントの見かけ上の送信元IPを決定するため、信頼できるプロキシが設定した場合にのみ信用すべきです。

- リスナーがクライアントから直接アクセス可能（プロキシなし）の場合、任意のクライアントがヘッダーを送信して任意の送信元IPを偽装できます。常に実際のTCPピアアドレスを使用するには、`proxy_address_header = ""` と `proxy_port_header = ""` に設定してください。
- プロキシが存在し、`X-Forwarded-For` ヘッダーを上書きや削除ではなく追記する場合（多くのプロキシのデフォルト挙動、例: NGINXの `$proxy_add_x_forwarded_for`）、EMQXが読み取る左端のエントリは依然としてクライアントが提供したものとなり、送信元IPの偽装が可能です。プロキシを設定して観測したアドレスでヘッダーを上書きするか、[PROXYプロトコル](../cluster/lb.md)を使用するか、オプションを空文字列に設定してください。
- 未使用のヘッダー名を指定してこの機能を無効化しようとしないでください。クライアントは任意の名前のヘッダーを送信可能であり、空文字列のみがクライアントが送信できない値です。

`proxy_protocol = true` がリスナーに設定されている場合、クライアントアドレスはPROXYプロトコルのハンドシェイクから取得され、これらのヘッダーは参照されません。
:::

<!--To add QUIC-->

<!--To add code sample for adding multiple listeners.-->

## リスナーを設定ゾーンに紐付ける

EMQXの各リスナーはゾーンに紐付けられており、デフォルトでは `default` という論理ゾーンに設定されています。

リスナーが特定のゾーンに紐付けられると、そのリスナーに接続するMQTTクライアントはそのゾーンの設定を継承します。

詳細は設定ドキュメントの[Zone Override](./configuration.md#zone-override)セクションをご参照ください。

## マウントポイント

各リスナーは `mountpoint` を設定可能で、これはEMQXがそのリスナー経由で接続するクライアントのトピックに付加するトピックプレフィックスです。プレフィックスはクライアントから送信される `PUBLISH` パケット、`SUBSCRIBE` および `UNSUBSCRIBE` リクエスト、Willメッセージのトピックに追加され、クライアントに配信されるメッセージのトピックからは削除されます。マウントポイントはクライアントには透過的であり、マルチテナント環境などでクライアントグループ間のトピックスペースを分離するために一般的に使用されます。

```bash
listeners.tcp.demo {
    bind = "0.0.0.0:1883"
    mountpoint = "department-a/"
}
```

マウントポイントは `${clientid}`、`${username}`、`${zone}`、`${client_attrs.NAME}` のプレースホルダーをサポートしています。例えば、`mountpoint = "${username}/"` と設定した場合、ユーザー名 `u1` のクライアントが `sensors/#` をサブスクライブすると、内部的には `u1/sensors/#` としてサブスクライブが作成されます。

::: warning マウントポイント追加前に認可がチェックされます
EMQXは認可ルールをリスナーのマウントポイントを付加する前のトピックに対して評価します。マウントポイントは認可チェック後に追加されます。これはパブリッシュ、サブスクライブ操作およびWillメッセージに適用されます。

マウントポイント付きリスナーでは、マウントされていないトピックに対して認可ルールを書いてください。例えば、`department-a/secret/#` に対する拒否ルールは、そのリスナー経由で `secret/#` にパブリッシュまたはサブスクライブするクライアントには適用されません。
:::

### マウントポイントの検証

EMQX 6.1.6以降、クライアント接続時にプレースホルダーを置換した後のマウントポイントが検証されます。結果のマウントポイントが空でなく、かつ `+` や `#` を含むなど有効なMQTTトピック名でない場合、EMQXは接続を拒否し `connection_refused_due_to_invalid_mountpoint` をログに記録します。マウントポイントを省略または空にすることは可能です。

`/` レベル区切り文字は許容されます。プレースホルダー値に `/` が含まれる場合はプレフィックスにトピックレベルが追加されます。

6.1以前のリリースではこのチェックは行われず、マウントポイント内のワイルドカードが意図しないトピックマッチを引き起こす可能性がありました。

プレースホルダーは、クライアントが値を自由に選べない場合や認証で厳格な形式が強制される場合にのみ使用してください。

::: warning アップグレード前にマウントポイントを確認してください
EMQX 6.1.6以降にアップグレードする前に、設定済みのマウントポイントとプレースホルダー置換後の値を確認し、無効な結果があれば修正してください。修正しないとアップグレード後に接続拒否が発生します。
:::

### トピックプレフィックス拡張機能との非互換性

EMQXには、特別な `$` プレフィックスで始まるトピックへのパブリッシュやサブスクライブでトリガーされる機能がいくつかあります。EMQXはマウントポイントプレフィックスをこれらのプレフィックスのマッチング前に追加します。例えば、マウントポイントが `mp/` のリスナー経由でクライアントが `$delayed/10/t` にパブリッシュすると、ブローカーは `mp/$delayed/10/t` と受け取り、もはや `$delayed/` で始まらないため機能は無効化されます。EMQXはこのメッセージを通常のリテラルトピックとしてルーティングし、クライアントにエラーは報告しません。

::: warning 互換性の制限
以下の機能を使用するクライアントが接続するリスナーにはマウントポイントを設定しないでください。

| 機能 | トピックプレフィックス |
| --- | --- |
| [遅延パブリッシュ](../../get-started/messaging/mqtt-delayed-publish.md) | `$delayed/` |
| [ファイル転送](../../develop/file-transfer/introduction.md) | `$file/`, `$file-async/`, `$file-response/` |
| [メッセージキュー](../../develop/message-queue/message-queue-concept.md) | `$queue/` |
| [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) | `$stream/` |
| [クラスターリンク](../../develop/cluster-linking/introduction.md) | `$LINK/` |

クラスターリンクの場合、リンク先クラスターからの接続を受け入れるリスナーにはマウントポイントを設定してはいけません。
:::

[共有サブスクリプション](../../get-started/messaging/mqtt-shared-subscription.md)（`$share/{group}/`）および[排他サブスクリプション](../../get-started/messaging/mqtt-exclusive-subscription.md)（`$exclusive/`）は例外で、マウントポイントと併用可能です。EMQXはこれらのサブスクリプションプレフィックスをマウントポイント適用前に解析するため、マウントポイントは内側のトピックフィルターにのみ追加されます。例えば、マウントポイント `mp/` のリスナー経由で `$share/g/t` にサブスクライブすると、共有サブスクリプショングループ `g` はトピック `mp/t` に参加します。
