# リスナー設定

EMQXでは、リスナーはMQTTクライアントからのリクエストを受信するために設定されます。EMQXは以下のメッセージ転送プロトコルをサポートしています。

- TCP: ポート `1883`
- SSL: ポート `8883`
- WebSocketリスナー: `8083`
- セキュアWebSocketリスナー: `8084`

::: tip

リスナーはダッシュボードの左側ナビゲーションメニューで **Management** -> **Listeners** をクリックして設定することも可能です。  
設定ファイルからリスナーを設定する場合は、`emqx.conf`ではなく`base.hocon`の使用を推奨します。  
これは、`emqx.conf`で設定した場合、ダッシュボードからの変更は一時的なものとなり、EMQXの再起動時に失われるためです。

:::

::: tip

EMQXはカスタマイズニーズに応じたより多くの設定項目を提供しています。詳細は[EMQX Enterprise Configuration Manual](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)をご参照ください。

:::

<a id="listener-name-requirements"></a>

## リスナー名の要件

EMQX 6.3.1以降、新規作成されるMQTTリスナーの名前は以下の要件を満たす必要があります。

- 名前の長さは1〜64バイトであること
- 名前はASCIIの英字または数字で始まること
- 名前はASCIIの英字、数字、ハイフン（`-`）、アンダースコア（`_`）のみを含むこと

これらの要件を満たさない場合、EMQXはリスナー作成要求を拒否します。アップグレード前に存在していた64バイトを超える名前のMQTTリスナーは、設定の更新や削除は可能ですが、名前の変更はできません。

<a id="how-emqx-determines-the-listener-address"></a>

## EMQXがリスナーアドレスを決定する方法

リスナーアドレスは、EMQXがクライアント接続を受け入れるローカルネットワークインターフェースとポートを決定します。

リスナーの`bind`設定は、`"0.0.0.0:1883"`のような明示的なIPアドレスとポート、または`1883`のようなポートのみを受け入れます。EMQX 6.3.0以降、ノードレベルの`node.default_listener_address`設定は、ポートのみが指定されたリスナーのアドレスを制御します。

EMQXは以下の順序でアドレスを選択します。

1. `bind`にIPアドレスが含まれている場合、EMQXはそのアドレスを使用します。`node.default_listener_address`やセキュリティプロファイルはこれを上書きしません。
2. `bind`がポートのみを指定し、`node.default_listener_address`が設定されている場合、EMQXはその設定によって選択されたローカルノードのアドレスを使用します。
3. それ以外の場合、MQTTリスナーはセキュリティプロファイルのデフォルトを使用します。`legacy`ではすべてのネットワークインターフェース、`hardened`ではループバックアドレスです。ループバックアドレスはローカルホストからのみアクセス可能です。

設定された`bind`値は変更されません。例えば、`bind = 1883`は、リスナーが実行時に特定のIPアドレスを使用していてもポートのみの値のままです。

以下のTCP、SSL、WebSocketの設定例は明示的なIPアドレスを使用しているため、デフォルトリスナーアドレス設定の影響を受けません。

対応可能な値や起動時の挙動については[Default Listener Address](../access-control/security-profile.md#default-listener-address)を参照してください。公式Dockerイメージは独自のデフォルトを設定しているため、[Listener Addresses in Docker](../../get-started/deploy/install-docker.md#listener-addresses-in-docker)もご確認ください。

## TCPリスナーの設定

TCPリスナーは特定のネットワークポートで着信TCP接続を待ち受けるネットワークサービスです。TCP/IPネットワーク上でクライアントとEMQX間の接続確立および管理に重要な役割を果たします。

EMQXでTCPリスナーを設定するには、EMQXインストールディレクトリの`etc`フォルダー内の`base.hocon`ファイルに`listeners.tcp`の設定項目を追加します。

例えば、ポート`1883`でTCPリスナーを有効化し、最大1,024,000の同時接続を許可するには、以下のように設定します。

```bash
listeners.tcp.default {
  bind = "0.0.0.0:1883"
  max_connections = 1024000
}
```

ここで、

- `listeners.tcp.default`はリスナーを有効化する設定で、`default`はリスナー名です。任意のリスナー名に変更可能です。
- `bind`はリスナーのIPアドレスとポートを設定します。ここでは任意のIPアドレスからのポート`1883`へのすべての着信トラフィックを待ち受けます。
- `max_connections`はリスナーが許可する最大同時接続数を設定します。デフォルト値は`infinity`です。

## SSLリスナーの設定

SSLリスナーはSSL（Secure Sockets Layer）接続の着信を待ち受けるネットワークサービスです。EMQXではクライアントとEMQX間のネットワークトラフィックを暗号化して保護するために使用されます。

EMQXでSSLリスナーを設定するには、`etc`フォルダー内の`base.hocon`ファイルに`listeners.ssl`の設定項目を追加します。

例えば、ポート`8883`でSSLリスナーを有効化し、最大1,024,000の同時接続を許可するには以下のように設定します。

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

- `listeners.ssl.default`はリスナーを有効化する設定です。
- `bind`はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート`8883`へのすべての着信トラフィックを待ち受けます。
- `max_connections`はリスナーが許可する最大同時接続数で、デフォルトは`infinity`です。
- `ssl_options`はリスナーのSSL/TLS設定オプションで、以下のプロパティがあります。
  - `cacertfile`: クライアント証明書の真正性を検証するためにリスナーが使用する信頼されたCA（認証局）証明書を含むPEMファイル。
  - `certfile`: リスナーのSSL/TLS証明書チェーンを含むPEMファイル。証明書がルートCAから直接発行されていない場合、中間CA証明書をリスナー証明書の後に連結してチェーンを形成します。
  - `keyfile`: SSL/TLS証明書に対応する秘密鍵を含むPEMファイル。
  - `verify`: クライアント証明書の真正性を検証する場合は`verify_peer`、そうでなければ`verify_none`を設定します。
  - `fail_if_no_peer_cert`: `true`の場合、クライアントが証明書を送信しない（空の証明書を送る）と接続を失敗させます。`false`の場合は、クライアントが無効な証明書を送信した場合のみ失敗とみなします（空の証明書は有効とみなされます）。

<a id="delay-closing-rate-limited-connections"></a>

## レート制限された接続の遅延切断

EMQX 6.3.4以降、MQTT TCPおよびSSL/TLSリスナーは接続レート制限により拒否された接続の切断を遅延させることが可能です。これにより、再接続の嵐による負荷を軽減できます。デフォルトではEMQXはこれらの接続を即座に切断します。

遅延を有効にするには、`base.hocon`で正の値の`tarpit.delay`を設定し、かつ有効な`tarpit.size`が`0`より大きいことを確認してください。以下の例は、デフォルトのTCPリスナーで5秒の遅延と1秒あたり100接続の制限を設定しています。SSL/TLSリスナーの場合は`listeners.ssl.<name>`を使用します。

```hocon
listeners.tcp.default {
  max_conn_rate = "100/s"
  tarpit {
    delay = "5s"
    size = auto
  }
}
```

| 設定項目 | 説明 | デフォルト値 |
| --- | --- | --- |
| `tarpit.delay` | EMQXが拒否された接続を保持する時間 | `0s`（無効） |
| `tarpit.size` | ノードごとにリスナーが同時に保持できる接続の最大数。`0`は遅延無効。 | `auto` |

`size = auto`の場合、EMQXはリスナーの`max_conn_rate`を用いて遅延中に受け入れ可能な接続数を推定します。自動サイズはノードのファイルディスクリプタ制限の10%を上限とします。ゾーンレベルの接続レート制限のみ設定されている場合、`auto`は`0`となるため、その場合は正の整数を設定してください。

保持される接続は1つのファイルディスクリプタを消費します。リスナーが保持可能な接続数の上限に達すると、それ以降の拒否された接続は即座に切断されます。

EMQXはTCP接続を読み取りやMQTTの`CONNACK`送信を行わずに保持し、遅延終了時にリセットします。SSL/TLSリスナーではTLSハンドシェイク前にこれが行われます。遅延時間はクライアントの接続タイムアウトより短く設定し、EMQXが接続を切断する前の再試行を減らしてください。

制限に達しているソースIPアドレスを特定するには、[`emqx ctl listeners monitor`](../cli.md#listeners-monitor)を使用してください。

<a id="configure-websocket-listener"></a>

## WebSocketリスナーの設定

WebSocketリスナーはWebSocket経由でメッセージを受信・処理するネットワークサービスです。EMQXのWebSocketサポートにより、クライアントはWebSocketプロトコルを使ってEMQXに接続し、リアルタイムでデータを交換できます。

MQTT over WebSocketの概要や典型的な利用シーンについては[MQTT over WebSocket](../../develop/connect-emqx/mqtt-over-websocket.md)をご覧ください。

EMQXでWebSocketリスナーを設定するには、`etc`フォルダー内の`base.hocon`ファイルに`listeners.ws`の設定項目を追加します。

例えば、ポート`8083`でWebSocketリスナーを有効化し、最大1,024,000の同時接続を許可するには以下のように設定します。

```bash
listeners.ws.default {
  bind = "0.0.0.0:8083"
  max_connections = 1024000
  websocket.mqtt_path = "/mqtt"
}
```

ここで、

- `listeners.ws.default`はリスナーを有効化する設定です。
- `bind`はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート`8083`へのすべての着信トラフィックを待ち受けます。
- `max_connections`はリスナーが許可する最大同時接続数で、デフォルトは`infinity`です。
- `websocket.mqtt_path`はWebSocketのMQTTプロトコルパスを設定し、デフォルトは`/mqtt`です。

<a id="configure-secure-websocket-listener"></a>

## セキュアWebSocketリスナーの設定

セキュアWebSocketリスナーは、SSLまたはTLSプロトコルを使用してWebSocketクライアントとブローカー間のデータを暗号化するWebSocketリスナーです。EMQXでは、WebSocketクライアントとEMQX間で交換される機密データを保護する重要なセキュリティ対策となっています。

EMQXでセキュアWebSocketリスナーを設定するには、`etc`フォルダー内の`base.hocon`ファイルに`listeners.wss`の設定項目を追加します。

例えば、ポート`8084`でセキュアWebSocketリスナーを有効化し、最大1,024,000の同時接続を許可するには以下のように設定します。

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

- `listeners.wss.default`はリスナーを有効化する設定です。
- `bind`はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート`8084`へのすべての着信トラフィックを待ち受けます。
- `max_connections`はリスナーが許可する最大同時接続数で、デフォルトは`infinity`です。
- `websocket.mqtt_path`はWebSocketのMQTTプロトコルパスを設定し、デフォルトは`/mqtt`です。
- `ssl_options`はリスナーのSSL/TLS設定オプションで、以下のプロパティがあります。
  - `cacertfile`: クライアント証明書の真正性を検証するためにリスナーが使用する信頼されたCA（認証局）証明書を含むPEMファイル。
  - `certfile`: リスナーのSSL/TLS証明書チェーンを含むPEMファイル。証明書がルートCAから直接発行されていない場合、中間CA証明書をリスナー証明書の後に連結してチェーンを形成します。
  - `keyfile`: SSL/TLS証明書に対応する秘密鍵を含むPEMファイル。

## 各ノードで異なるアドレスを使用する

ダッシュボード、REST API、CLIを通じて行われたリスナー設定の変更はクラスター全体にレプリケートされます。`bind`に特定ノードのIPアドレスを指定すると、そのIPアドレスが他ノードのローカルネットワークインターフェースに設定されていない限り、他ノードでバインドできません。各ノードで異なるアドレスを使用するには、リスナーの`bind`をポートのみの設定にし、ノードごとにデフォルトアドレスを別途設定してください。

リスナー設定は`base.hocon`で行い、ノードレベルのデフォルトリスナーアドレスは`emqx.conf`または環境変数で設定します。例えば各ノードのErlangノード名のホスト部分を使う場合は次の通りです。

1. ダッシュボードでTCPリスナーの`bind`を`1883`に設定するか、各ノードの`etc/base.hocon`に以下を設定します。

   ```hocon
   listeners.tcp.default.bind = 1883
   ```

   もしより優先度の高い設定ソースで明示的な`bind`アドレスが設定されている場合は、そのソースを更新してください。[Config Override Rules](./configuration.md#config-override-rules)を参照。

2. 各ノードの`emqx.conf`に以下を追加します。

   ```hocon
   node.default_listener_address = "nodename"
   ```

   Docker環境では、`docker run`に`-e EMQX_NODE__DEFAULT_LISTENER_ADDRESS=nodename`を渡すか、Docker Composeの`environment`セクションに`EMQX_NODE__DEFAULT_LISTENER_ADDRESS: nodename`を設定してください。これは公式イメージの`all`デフォルトを上書きします。

   EMQXはノード名の`@`以降のホスト部分を使用し、起動時にホスト名なら解決します。ノードで利用可能なアドレスに解決されることを確認してください。解決できないホスト名はノードの起動を妨げます。

3. 各ノードを再起動して`node.default_listener_address`を適用します。この設定はポートのみのバインドに対してMQTTリスナー、ゲートウェイリスナー、ダッシュボードHTTPリスナーに影響します。明示的なIPアドレス指定は変更されません。

ノードの環境変数に`EMQX_NODE__DEFAULT_LISTENER_ADDRESS`を設定することも可能で、環境変数は`emqx.conf`より優先されます。

<a id="view-listener-address-information"></a>

## リスナーアドレス情報の確認

EMQX 6.3.0以降、リスナーの設定された`bind`を変更せずに解決済みアドレスとその情報源を確認できます。CLIまたはREST APIでノードをクエリしてください。

### CLIでノードをクエリする

確認したいノードで以下のコマンドを実行します。

```bash
emqx ctl listeners
```

`listen_on`は設定された`bind`、`resolved_address`は解決されたIP、`resolved_address_from`はアドレスの情報源を示します。`running`でリスナーの稼働状況も確認可能です。停止中のリスナーでも解決済みアドレスを報告する場合があります。[Listener Address Information](../cli.md#listener-address-information)で各フィールドの意味や空の`resolved_address`の意味を確認してください。

### REST APIでリスナーをクエリする

REST APIでリスナーを確認するには、`GET /api/v5/listeners/:id`を使用します。例: `GET /api/v5/listeners/tcp:default`。レスポンスはリクエストを処理したノードのアドレスを報告します。必要に応じて[API認証](../api.md#authentication)を利用してください。

`bind`フィールドは設定値（ポート含む）を保持し、`resolved_address`と`resolved_address_from`は読み取り専用情報です。アドレスを変更するには`bind`や`node.default_listener_address`を変更し、これらのレスポンスフィールドを編集しないでください。

これらのクエリはMQTTリスナーに対応します。ゲートウェイリスナーは[ゲートウェイリスナーのクエリ](../../develop/gateway/gateway.md#gateway-listeners)を参照してください。

<a id="forwarded-client-address-websocket-listeners"></a>

## 転送元クライアントアドレス（WebSocketリスナー）

WebSocketおよびセキュアWebSocketリスナーは、リスナーがプロキシやロードバランサーの背後にある場合にEMQXがクライアントの送信元アドレスを決定する方法を制御する2つのオプションを持ちます。

- `websocket.proxy_address_header`: クライアントIPアドレスを含むHTTPヘッダーを指定します。
- `websocket.proxy_port_header`: クライアントポートを含むHTTPヘッダーを指定します。

EMQX 6.3.0以降、両オプションのデフォルトは`""`です。空の場合、EMQXは対応するTCPピアアドレスまたはポートを使用します。信頼できるプロキシから値を取得するには、`x-forwarded-for`や`x-forwarded-port`などのヘッダー名を明示的に設定してください。

設定されたヘッダーがWebSocketアップグレード要求に存在する場合、EMQXはヘッダー値の最初（左端）のエントリをクライアントの送信元IPアドレス（またはポート）として使用します。これにより、IPベースの認可ルール、禁止クライアント、フラッピング検出、監査およびトレースログでクライアントの送信元IPとして扱われます。設定ヘッダー名は大文字小文字を区別しません。

::: warning 信頼できるプロキシの背後でのみ転送元アドレスヘッダーを信頼してください

ヘッダー値はEMQXが使用するクライアント送信元IPを決定するため、信頼できるプロキシが設定した場合のみ尊重すべきです。

- リスナーがクライアントから直接アクセス可能（プロキシなし）の場合、`proxy_address_header`と`proxy_port_header`は空のままにし、EMQXが常に実際のTCPピアアドレスを使用するようにしてください。
- プロキシが存在し、`X-Forwarded-For`ヘッダーを上書きや削除ではなく**追記**している場合（多くのプロキシのデフォルト動作、例：NGINXの`$proxy_add_x_forwarded_for`）、EMQXが読み取る左端のエントリは依然としてクライアントが提供したものとなり、送信元IPの偽装が可能です。プロキシを設定して観測したアドレスでヘッダーを上書きするか、[PROXYプロトコル](../cluster/lb.md)を使用するか、オプションを空文字に設定してください。
- 未使用のヘッダー名に設定してこの仕組みを無効化しようとしないでください。クライアントは任意の名前のヘッダーを送信可能であり、空文字のみがクライアントが絶対に送信できない値です。

`proxy_protocol = true`がリスナーに設定されている場合、クライアントアドレスはPROXYプロトコルのハンドシェイクから取得され、これらのヘッダーは参照されません。
:::

<!--To add QUIC-->

<!--To add code sample for adding multiple listeners.-->

## リスナーを設定ゾーンにリンクする

EMQXの各リスナーはゾーンに関連付けられており、デフォルトでは`default`という論理ゾーンに設定されています。

リスナーが特定のゾーンにリンクされている場合、そのリスナーに接続するMQTTクライアントはそのゾーンの設定を継承します。

詳細は設定ドキュメントの[Zone Override](./configuration.md#zone-override)を参照してください。

<a id="mountpoint"></a>

## マウントポイント

各リスナーは`mountpoint`を設定可能で、これはEMQXがそのリスナー経由で接続するクライアントのトピックに付加するトピックプレフィックスです。プレフィックスは`PUBLISH`パケット、`SUBSCRIBE`および`UNSUBSCRIBE`リクエスト、Willメッセージのトピックに付加され、クライアントに配信されるメッセージのトピックからは除去されます。マウントポイントはクライアントには透過的であり、マルチテナント環境などでクライアントグループ間のトピックスペースを分離するために一般的に使用されます。

```bash
listeners.tcp.demo {
    bind = "0.0.0.0:1883"
    mountpoint = "department-a/"
}
```

マウントポイントは`${clientid}`, `${username}`, `${zone}`, `${client_attrs.NAME}`のプレースホルダーをサポートします。例えば`mountpoint = "${username}/"`の場合、ユーザー名`u1`のクライアントが`sensors/#`をサブスクライブすると、内部的には`u1/sensors/#`としてサブスクライブされます。

::: warning マウントポイント追加前に認可がチェックされます
EMQXは認可ルールをリスナーのマウントポイントを付加しないトピックに対して評価します。マウントポイントは認可チェック後に付加されます。これはパブリッシュ、サブスクライブ操作およびWillメッセージに適用されます。

マウントポイントが設定されたリスナーに対しては、マウントポイントを付加しないトピックに対して認可ルールを記述してください。例えば`department-a/secret/#`に対する拒否ルールは、`secret/#`をパブリッシュまたはサブスクライブするクライアントにはマッチしません。
:::

### マウントポイントの検証

EMQX 6.3.4以降、クライアント接続時にプレースホルダーを置換した後のマウントポイントを検証します。結果のマウントポイントが空でなく、かつ`+`や`#`を含むなど有効なMQTTトピック名でない場合、EMQXは接続を拒否し、`connection_refused_due_to_invalid_mountpoint`をログに記録します。マウントポイントを省略または空にすることは可能です。

`/`レベルセパレータは許容されます。プレースホルダー値に`/`が含まれるとプレフィックスにトピックレベルが追加されます。

6.3以前のリリースではこの検証が行われず、ワイルドカードを含むマウントポイントが意図しないトピックにマッチする可能性がありました。

プレースホルダーはクライアントが自由に値を選べない場合や認証で厳密な形式が保証される場合のみ使用してください。

::: warning アップグレード前にマウントポイントを確認してください
EMQX 6.3.4以降にアップグレードする前に、設定済みのマウントポイントとプレースホルダー置換後の値を確認し、無効な結果を修正してください。修正しないとアップグレード後に接続拒否が発生します。
:::

### トピックプレフィックス拡張機能との非互換性

EMQXのいくつかの機能は、特殊な`$`プレフィックスで始まるトピックのパブリッシュやサブスクライブによってトリガーされます。EMQXはマウントポイントプレフィックスをこれらのプレフィックスの前に付加します。例えば、マウントポイント`mp/`のリスナー経由でクライアントが`$delayed/10/t`にパブリッシュすると、ブローカーは`mp/$delayed/10/t`として受信し、もはや`$delayed/`で始まらないため機能は無効化されます。EMQXはエラーを報告せず、通常のメッセージとしてマウントされたリテラルトピックにルーティングします。

::: warning 互換性の制限
以下の機能を使用するクライアントが接続するリスナーにはマウントポイントを設定しないでください。

| 機能 | トピックプレフィックス |
| --- | --- |
| [遅延パブリッシュ](../../get-started/messaging/mqtt-delayed-publish.md) | `$delayed/` |
| [ファイル転送](../../develop/file-transfer/introduction.md) | `$file/`, `$file-async/`, `$file-response/` |
| [メッセージキュー](../../develop/message-queue/message-queue-concept.md) | `$queue/` |
| [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) | `$stream/` |
| [クラスターリンク](../../develop/cluster-linking/introduction.md) | `$LINK/` |
| [動的キープアライブ調整](./mqtt.md#dynamic-keep-alive-adjustment) | `$SETOPTS/` |
| [A2A over MQTT](../../develop/emqx-ai/a2a-over-mqtt/overview.md) | `$a2a/` |

クラスターリンクでは、リンクされたクラスターからの接続を受け入れるリスナーにマウントポイントを設定してはいけません。A2A over MQTTでは、ちょうど1トピックレベルのマウントポイント（例: `acme/`）は動作します。EMQXは`$a2a`トピックに対して名前空間プレフィックスとして解析します。
:::

[共有サブスクリプション](../../get-started/messaging/mqtt-shared-subscription.md)（`$share/{group}/`）および[排他サブスクリプション](../../get-started/messaging/mqtt-exclusive-subscription.md)（`$exclusive/`）は例外で、マウントポイントと共に動作します。EMQXはこれらのサブスクリプションプレフィックスをマウントポイント適用前に解析するため、マウントポイントは内部のトピックフィルターにのみ付加されます。例えば、マウントポイント`mp/`のリスナー経由で`$share/g/t`をサブスクライブすると、共有サブスクリプショングループ`g`はトピック`mp/t`に参加します。
