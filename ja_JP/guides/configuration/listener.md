# リスナー設定

EMQXでは、リスナーはMQTTクライアントからのリクエストを受信するために設定されます。EMQXは以下のメッセージ転送プロトコルをサポートしています。

- TCP: ポート `1883`
- SSL: ポート `8883`
- WebSocketリスナー: `8083`
- セキュアWebSocketリスナー: `8084`

::: tip

リスナーはダッシュボードの左側ナビゲーションメニューの **Management** -> **Listeners** からも設定可能です。  
設定ファイルからリスナーを設定する場合は、`emqx.conf`ではなく`base.hocon`の使用を推奨します。  
これは、`emqx.conf`で設定した場合、ダッシュボードでの変更は一時的なものとなり、EMQX再起動時に失われるためです。

:::

::: tip

EMQXはカスタマイズニーズに応じたより多くの設定項目を提供しています。詳細は[EMQX Enterprise Configuration Manual](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)をご参照ください。

:::

## リスナー名の要件

新規作成するMQTTリスナーの名前は以下の要件を満たす必要があります。

- 名前は1〜64バイトの長さであること
- 名前はASCIIの英字または数字で始まること
- 名前はASCIIの英字、数字、ハイフン（`-`）、アンダースコア（`_`）のみを含むこと

これらの要件を満たさない場合、EMQXはリスナー作成要求を拒否します。アップグレード前に存在していた64バイトを超える名前のMQTTリスナーは、設定の更新や削除は可能ですが、名前の変更はできません。

## EMQXがリスナーアドレスを決定する方法

リスナーアドレスは、EMQXがクライアント接続を受け付けるローカルのネットワークインターフェースとポートを決定します。

リスナーの`bind`設定は、`"0.0.0.0:1883"`のような明示的なIPアドレスとポート、または`1883`のようなポート番号のみを受け付けます。EMQX 6.3.0以降、ノードレベルの`node.default_listener_address`設定が、ポート番号のみを指定したリスナーのアドレス選択を制御します。

EMQXは以下の順序でアドレスを選択します。

1. `bind`にIPアドレスが含まれている場合、そのアドレスを使用します。`node.default_listener_address`やセキュリティプロファイルはこれを上書きしません。
2. `bind`がポート番号のみで、かつ`node.default_listener_address`が設定されている場合、その設定により選択されたアドレスを使用します。
3. それ以外の場合、MQTTリスナーはセキュリティプロファイルのデフォルトを使用します。`legacy`では全ネットワークインターフェース、`hardened`ではループバックアドレス（ローカルホストからのみアクセス可能）です。

設定された`bind`値は変更されません。例えば、`bind = 1883`は、リスナーが実行時に特定のIPアドレスを使用していてもポート番号のみの値のままです。

以下のTCP、SSL、WebSocketの設定例は明示的なIPアドレスを使用しているため、デフォルトリスナーアドレス設定の影響を受けません。

対応する値や起動時の動作については[Default Listener Address](../access-control/security-profile.md#default-listener-address)を参照してください。公式Dockerイメージは独自のデフォルトを設定しているため、[Listener Addresses in Docker](../../get-started/deploy/install-docker.md#listener-addresses-in-docker)もご覧ください。

## TCPリスナーの設定

TCPリスナーは特定のネットワークポートで着信TCP接続を待ち受けるネットワークサービスです。クライアントとEMQX間のTCP/IPネットワーク上の接続確立と管理に重要な役割を果たします。

EMQXでTCPリスナーを設定するには、インストールディレクトリの`etc`フォルダ内の`base.hocon`ファイルに`listeners.tcp`の設定項目を追加します。

例えば、ポート`1883`でTCPリスナーを有効化し、最大1,024,000の同時接続を許可する設定は以下のようになります。

```bash
listeners.tcp.default {
  bind = "0.0.0.0:1883"
  max_connections = 1024000
}
```

ここで、

- `listeners.tcp.default`はリスナーを有効化する設定で、`default`はリスナー名です。任意の名前に変更可能です。
- `bind`はリスナーのIPアドレスとポートを設定し、ここでは任意のIPアドレスからのポート`1883`への着信を待ち受けます。
- `max_connections`はリスナーが許可する最大同時接続数を設定します。デフォルトは`infinity`です。

## SSLリスナーの設定

SSLリスナーはSSL（Secure Sockets Layer）接続の着信を待ち受けるネットワークサービスです。EMQXではクライアントとEMQX間のネットワークトラフィックを暗号化し、通信の安全性を確保します。

EMQXでSSLリスナーを設定するには、`etc`フォルダ内の`base.hocon`ファイルに`listeners.ssl`の設定項目を追加します。

例えば、ポート`8883`でSSLリスナーを有効化し、最大1,024,000の同時接続を許可する設定は以下のようになります。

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
- `bind`はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート`8883`への着信を待ち受けます。
- `max_connections`はリスナーが許可する最大同時接続数で、デフォルトは`infinity`です。
- `ssl_options`はリスナーのSSL/TLS設定で、以下のプロパティがあります。
  - `cacertfile`: クライアント証明書の真正性を検証するために使用する信頼されたCA（認証局）証明書を含むPEMファイル。
  - `certfile`: リスナーのSSL/TLS証明書チェーンを含むPEMファイル。証明書がルートCAから直接発行されていない場合、中間CA証明書をリスナー証明書の後に連結してチェーンを形成する必要があります。
  - `keyfile`: SSL/TLS証明書に対応する秘密鍵を含むPEMファイル。
  - `verify`: クライアント証明書の真正性を検証する場合は`verify_peer`、しない場合は`verify_none`を設定します。
  - `fail_if_no_peer_cert`: `true`に設定するとクライアントが証明書を送信しない場合（空の証明書）に接続を拒否します。`false`の場合は無効な証明書を送信した場合のみ拒否します（空の証明書は有効とみなされます）。

## レート制限された接続の遅延切断

MQTTのTCPおよびSSL/TLSリスナーは、接続レート制限により拒否された接続の切断を遅延させることが可能です。これにより、再接続の嵐（リコネクトストーム）時の繰り返し接続試行による負荷を軽減できます。デフォルトではEMQXはこれらの接続を即座に切断します。

遅延を有効にするには、`base.hocon`で正の値の`tarpit.delay`を設定し、かつ有効な`tarpit.size`が`0`より大きいことを確認してください。以下の例は、デフォルトTCPリスナーに対して5秒の遅延と1秒あたり100接続の制限を設定しています。SSL/TLSリスナーの場合は`listeners.ssl.<name>`を使用してください。

```hocon
listeners.tcp.default {
  max_conn_rate = "100/s"
  tarpit {
    delay = "5s"
    size = auto
  }
}
```

| 設定項目 | 説明 | デフォルト |
| --- | --- | --- |
| `tarpit.delay` | EMQXが拒否した接続を保持する時間 | `0s`（無効） |
| `tarpit.size` | 各ノードでリスナーが同時に保持可能な接続数の最大値。`0`は遅延無効。 | `auto` |

`size = auto`の場合、EMQXはリスナーの`max_conn_rate`を用いて遅延中に受け入れ可能な接続数を推定します。自動サイズはノードのファイルディスクリプタ制限の10％までに制限されます。ゾーンレベルの接続レート制限のみ設定されている場合、`auto`は`0`となるため、その場合は正の整数を明示的に設定してください。

保持された接続は1つのファイルディスクリプタを消費します。リスナーが保持可能な接続数の上限に達すると、それ以降の拒否接続は即座に切断されます。

EMQXはTCP接続を読み取りやMQTTの`CONNACK`送信なしに保持し、遅延終了時にリセットします。SSL/TLSリスナーの場合はTLSハンドシェイク前にこれが行われます。クライアントの接続タイムアウトより短い遅延時間に設定し、EMQXが接続を切断する前の再試行を減らしてください。

接続元IPアドレスの制限対象を特定するには、[`emqx ctl listeners monitor`](../cli.md#listeners-monitor)を使用します。

## WebSocketリスナーの設定

WebSocketリスナーはWebSocket経由でメッセージを受信・処理するネットワークサービスです。EMQXのWebSocketサポートにより、クライアントはWebSocketプロトコルを使ってEMQXに接続し、リアルタイムでデータを交換できます。

MQTT over WebSocketの概要や典型的な利用シーンについては[MQTT over WebSocket](../../develop/connect-emqx/mqtt-over-websocket.md)をご覧ください。

EMQXでWebSocketリスナーを設定するには、`etc`フォルダ内の`base.hocon`ファイルに`listeners.ws`の設定項目を追加します。

例えば、ポート`8083`でWebSocketリスナーを有効化し、最大1,024,000の同時接続を許可する設定は以下のようになります。

```bash
listeners.ws.default {
  bind = "0.0.0.0:8083"
  max_connections = 1024000
  websocket.mqtt_path = "/mqtt"
}
```

ここで、

- `listeners.ws.default`はリスナーを有効化する設定です。
- `bind`はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート`8083`への着信を待ち受けます。
- `max_connections`はリスナーが許可する最大同時接続数で、デフォルトは`infinity`です。
- `websocket.mqtt_path`はWebSocketのMQTTプロトコルのパスを設定し、デフォルトは`/mqtt`です。

## セキュアWebSocketリスナーの設定

セキュアWebSocketリスナーは、SSLまたはTLSプロトコルを使用してWebSocketクライアントとブローカー間のデータを暗号化するWebSocketリスナーです。EMQXでは、WebSocketクライアントとEMQX間で交換される機密データを保護する重要なセキュリティ対策となっています。

EMQXでセキュアWebSocketリスナーを設定するには、`etc`フォルダ内の`base.hocon`ファイルに`listeners.wss`の設定項目を追加します。

例えば、ポート`8084`でセキュアWebSocketリスナーを有効化し、最大1,024,000の同時接続を許可する設定は以下のようになります。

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
- `bind`はリスナーのIPアドレスとポートで、任意のIPアドレスからのポート`8084`への着信を待ち受けます。
- `max_connections`はリスナーが許可する最大同時接続数で、デフォルトは`infinity`です。
- `websocket.mqtt_path`はWebSocketのMQTTプロトコルのパスを設定し、デフォルトは`/mqtt`です。
- `ssl_options`はリスナーのSSL/TLS設定で、以下のプロパティがあります。
  - `cacertfile`: クライアント証明書の真正性を検証するために使用する信頼されたCA証明書を含むPEMファイル。
  - `certfile`: リスナーのSSL/TLS証明書チェーンを含むPEMファイル。証明書がルートCAから直接発行されていない場合、中間CA証明書をリスナー証明書の後に連結してチェーンを形成する必要があります。
  - `keyfile`: SSL/TLS証明書に対応する秘密鍵を含むPEMファイル。

## 各ノードで異なるアドレスを使用する

ダッシュボード、REST API、CLIを通じて行われたリスナー設定変更はクラスター全体に複製されます。`bind`に特定ノードのIPアドレスを設定すると、そのIPアドレスが他のノードのローカルネットワークインターフェースに設定されていない限り、他ノードでバインドできません。各ノードで異なるアドレスを使用するには、リスナーの`bind`をポート番号のみとし、ノードごとにデフォルトアドレスを別途設定してください。

リスナー設定は`base.hocon`で行い、ノードレベルのデフォルトリスナーアドレスは`emqx.conf`または環境変数で設定します。例えば、各ノードのErlangノード名のホスト部分を使用する場合は以下の通りです。

1. ダッシュボードでTCPリスナーの`bind`を`1883`に設定するか、各ノードの`etc/base.hocon`に以下を設定します。

   ```hocon
   listeners.tcp.default.bind = 1883
   ```

   既に優先度の高い設定ソースで明示的なバインドアドレスが設定されている場合は、そちらを更新してください。[Config Override Rules](./configuration.md#config-override-rules)を参照。

2. 各ノードの`emqx.conf`に以下を追加します。

   ```hocon
   node.default_listener_address = "nodename"
   ```

   Docker環境では、`docker run`に`-e EMQX_NODE__DEFAULT_LISTENER_ADDRESS=nodename`を渡すか、Docker Composeの`environment`セクションに`EMQX_NODE__DEFAULT_LISTENER_ADDRESS: nodename`を設定してください。これは公式イメージの`all`デフォルトを上書きし、`emqx.conf`の値より優先されます。

   EMQXはノード名の`@`以降のホスト部分を使用し、起動時にホスト名を解決します。ノードで利用可能なアドレスに解決されることを確認してください。解決できないホスト名はノード起動失敗の原因となります。

3. 各ノードを再起動して`node.default_listener_address`を反映させます。この設定はポート番号のみのバインドに対してMQTTリスナー、ゲートウェイリスナー、ダッシュボードHTTPリスナーに影響します。明示的なIPアドレス指定のバインドは変更されません。

ノードの環境変数に`EMQX_NODE__DEFAULT_LISTENER_ADDRESS`を設定することも可能で、環境変数は`emqx.conf`より優先されます。

## リスナーアドレス情報の表示

EMQX 6.3.0以降、リスナーの設定された`bind`を変更せずに解決済みアドレスとその情報源を確認できます。CLIまたはREST APIでノードに問い合わせます。

### CLIでノードを問い合わせる

対象ノードで以下のコマンドを実行します。

```bash
emqx ctl listeners
```

`listen_on`に設定された`bind`、`resolved_address`に解決されたIP、`resolved_address_from`にアドレスの情報源が表示されます。`running`でリスナーの稼働状況も確認可能です。停止中のリスナーでも解決済みアドレスを報告することがあります。[Listener Address Information](../cli.md#listener-address-information)で各フィールドの意味や空の`resolved_address`の意味を確認してください。

### REST APIでリスナーを問い合わせる

REST APIでリスナーを確認するには`GET /api/v5/listeners/:id`を使用します。例：`GET /api/v5/listeners/tcp:default`。レスポンスはリクエストを処理したノードのアドレスを報告します。必要に応じて[API認証](../api.md#authentication)を使用してください。

`bind`フィールドは設定値（ポート含む）を保持し、`resolved_address`と`resolved_address_from`は読み取り専用情報です。アドレスを変更する場合は`bind`または`node.default_listener_address`を変更し、これらのレスポンスフィールドを編集しないでください。

これらの問い合わせはMQTTリスナー対象です。ゲートウェイリスナーは[ゲートウェイリスナーの問い合わせ](../../develop/gateway/gateway.md#gateway-listeners)を使用してください。

## クライアントの転送元アドレス（WebSocketリスナー）

WebSocketおよびセキュアWebSocketリスナーは、リスナーがプロキシやロードバランサーの背後にある場合にクライアントの送信元アドレスを決定するための2つのオプションを持ちます。

- `websocket.proxy_address_header`: クライアントIPアドレスを含むHTTPヘッダー名を指定します。
- `websocket.proxy_port_header`: クライアントポートを含むHTTPヘッダー名を指定します。

EMQX 6.3.0以降、両オプションのデフォルトは空文字列`""`です。空の場合、EMQXは対応するTCPピアのアドレスまたはポートを使用します。信頼できるプロキシから値を取得するには、`x-forwarded-for`や`x-forwarded-port`などのヘッダー名を明示的に設定してください。

設定されたヘッダーがWebSocketアップグレードリクエストに存在する場合、EMQXはヘッダー値の最初（左端）のエントリをクライアントの送信元IPアドレス（またはポート）として使用します。これにより、IPベースの認可ルール、禁止クライアント、フラッピング検出、監査およびトレースログで使用されるクライアント送信元IPが決まります。設定されたヘッダー名は大文字小文字を区別しません。

::: warning 信頼できるプロキシの背後でのみ転送元アドレスヘッダーを信頼してください

ヘッダー値はEMQXが使用するクライアント送信元IPを決定するため、信頼できるプロキシが設定した場合のみ尊重してください。

- リスナーがクライアントから直接アクセス可能（プロキシなし）の場合、`proxy_address_header`と`proxy_port_header`は空のままにして、EMQXが常に実際のTCPピアアドレスを使用するようにしてください。
- プロキシが存在しても、受信した`X-Forwarded-For`ヘッダーを上書きや削除せずに追記する場合（多くのプロキシのデフォルト動作、例：NGINXの`$proxy_add_x_forwarded_for`）、EMQXが読み取る左端のエントリは依然としてクライアントが提供したものとなり、送信元IPが偽装される可能性があります。プロキシを設定してヘッダーを観測したアドレスで上書きするか、[PROXYプロトコル](../cluster/lb.md)を使用するか、オプションを空文字列に設定してください。
- 未使用のヘッダー名を指定してこの仕組みを無効化しようとしないでください。クライアントは任意の名前のヘッダーを送信可能であり、空文字列のみがクライアントが絶対に送信できない値です。

リスナーで`proxy_protocol = true`が設定されている場合、クライアントアドレスはPROXYプロトコルのハンドシェイクから取得され、これらのヘッダーは参照されません。
:::

<!--To add QUIC-->

<!--To add code sample for adding multiple listeners.-->

## リスナーを設定ゾーンにリンクする

EMQXの各リスナーはゾーンに関連付けられており、デフォルトでは`default`という論理ゾーンに設定されています。

リスナーが特定のゾーンにリンクされている場合、そのリスナーに接続するMQTTクライアントはそのゾーンの設定を継承します。

詳細は設定ドキュメントの[Zone Override](./configuration.md#zone-override)セクションを参照してください。

## マウントポイント

各リスナーは`mountpoint`を設定可能で、これはリスナー経由で接続するクライアントが使用するトピックにEMQXが付加するトピックプレフィックスです。プレフィックスは`PUBLISH`パケット、`SUBSCRIBE`および`UNSUBSCRIBE`リクエスト、Willメッセージのトピックに付加され、クライアントに配信されるメッセージのトピックからは除去されます。マウントポイントはクライアントに透明であり、マルチテナント環境などでクライアントグループ間のトピックスペースを分離するために一般的に使用されます。

```bash
listeners.tcp.demo {
    bind = "0.0.0.0:1883"
    mountpoint = "department-a/"
}
```

マウントポイントは`${clientid}`、`${username}`、`${zone}`、`${client_attrs.NAME}`のプレースホルダーをサポートします。例えば、`mountpoint = "${username}/"`の場合、ユーザー名`u1`のクライアントが`sensors/#`をサブスクライブすると、内部的には`u1/sensors/#`としてサブスクリプションが作成されます。

::: warning マウントポイント追加前に認可がチェックされます
EMQXは認可ルールをリスナーのマウントポイントを付加する前のトピックに対して評価します。マウントポイントは認可チェック後に追加されます。これはパブリッシュやサブスクライブ操作、Willメッセージに適用されます。

マウントポイント付きリスナーの認可ルールは、マウントポイントを付加しないトピックに対して記述してください。例えば、`department-a/secret/#`に対する拒否ルールは、そのリスナー経由で`secret/#`にパブリッシュやサブスクライブするクライアントには適用されません。
:::

### マウントポイントの検証

EMQXはクライアント接続時にプレースホルダーを置換した後のマウントポイントを検証します。結果のマウントポイントが空でなく、かつ`+`や`#`を含むなど有効なMQTTトピック名でない場合、EMQXは接続を拒否し`connection_refused_due_to_invalid_mountpoint`をログに記録します。マウントポイントを省略または空にすることは可能です。

`/`レベル区切り文字は許容されます。プレースホルダーの値に`/`が含まれる場合、プレフィックスにトピックレベルが追加されます。

6.3以前のリリースではこのチェックが行われず、マウントポイントのワイルドカードが意図しないトピックにマッチする可能性がありました。

プレースホルダーはクライアントが自由に値を選択できない場合や、認証で厳格な形式が強制される場合にのみ使用してください。

::: warning アップグレード前にマウントポイントを確認してください
EMQX 6.3.4以降にアップグレードする前に、設定済みのマウントポイントとプレースホルダー置換後の値を確認し、無効な結果があれば修正してください。修正しないとアップグレード後に接続拒否が発生します。
:::

### トピックプレフィックス拡張機能との非互換性

EMQXのいくつかの機能は、特別な`$`プレフィックスで始まるトピックのパブリッシュやサブスクライブでトリガーされます。EMQXはマウントポイントプレフィックスをこれらのプレフィックスの前に付加します。例えば、マウントポイント`mp/`のリスナー経由でクライアントが`$delayed/10/t`にパブリッシュすると、ブローカーは`mp/$delayed/10/t`を受け取り、もはや`$delayed/`で始まらないため機能はスルーされます。EMQXはメッセージを通常のリテラルトピックとしてルーティングし、クライアントにエラーは報告されません。

::: warning 互換性制限
以下の機能を使用するクライアントが接続するリスナーにマウントポイントを設定しないでください。

| 機能 | トピックプレフィックス |
| --- | --- |
| [Delayed Publish](../../get-started/messaging/mqtt-delayed-publish.md) | `$delayed/` |
| [File Transfer](../../develop/file-transfer/introduction.md) | `$file/`, `$file-async/`, `$file-response/` |
| [Message Queue](../../develop/message-queue/message-queue-concept.md) | `$queue/` |
| [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) | `$stream/` |
| [Cluster Linking](../../develop/cluster-linking/introduction.md) | `$LINK/` |
| [Dynamic Keep Alive Adjustment](./mqtt.md#dynamic-keep-alive-adjustment) | `$SETOPTS/` |
| [A2A over MQTT](../../develop/emqx-ai/a2a-over-mqtt/overview.md) | `$a2a/` |

Cluster Linkingでは、リンクされたクラスターからの接続を受け入れるリスナーにマウントポイントを設定してはいけません。A2A over MQTTでは、ちょうど1トピックレベル（例：`acme/`）のマウントポイントは動作します。EMQXは`$a2a`トピックで名前空間プレフィックスとして解析します。
:::

[Shared subscriptions](../../get-started/messaging/mqtt-shared-subscription.md)（`$share/{group}/`）および[exclusive subscriptions](../../get-started/messaging/mqtt-exclusive-subscription.md)（`$exclusive/`）は例外で、マウントポイントと共に動作します。EMQXはこれらのサブスクリプションプレフィックスをマウントポイント適用前に解析し、マウントポイントは内部のトピックフィルターにのみ追加されます。例えば、マウントポイント`mp/`のリスナー経由で`$share/g/t`をサブスクライブすると、共有サブスクリプショングループ`g`はトピック`mp/t`に参加します。
