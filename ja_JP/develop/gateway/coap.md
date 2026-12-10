# CoAP ゲートウェイ

EMQX の CoAP ゲートウェイは、[Publish-Subscribe Broker for the CoAP](https://datatracker.ietf.org/doc/html/draft-ietf-core-coap-pubsub-09) プロトコルに準拠し、標準的なパブリッシュ、サブスクライブ、およびメッセージ受信を実装できます。

以下は、接続モードとコネクションレスモードでサポートされる機能一覧です。

| 機能               | コネクションレスモード | 接続モード       |
| ------------------ | ---------------------- | --------------- |
| メッセージパブリッシュ | √                      | √               |
| トピックサブスクライブ | √                      | √               |
| トピック購読解除       | ×                      | √               |
| 接続の作成           | ×                      | √               |
| 接続の切断           | ×                      | √               |
| ハートビート         | ×                      | √               |
| 認証                 | ×                      | √               |

<!--アーキテクチャの簡単な紹介-->

## CoAP ゲートウェイの有効化

EMQX 5 では、CoAP ゲートウェイはダッシュボード、REST API、設定ファイル `base.hocon` を通じて設定および有効化できます。本節ではダッシュボードを用いた設定手順を例に説明します。

EMQX ダッシュボードの左ナビゲーションメニューで **Extensions** -> **Gateways** をクリックします。**Gateway** ページにはサポートされているすべてのゲートウェイが一覧表示されます。**CoAP** を見つけ、**Actions** 列の **Setup** をクリックすると、**Initialize CoAP** ページに遷移します。

::: tip

EMQX をクラスターで運用している場合、ダッシュボードや REST API で行った設定はクラスター全体に影響します。特定のノードのみ設定を変更したい場合は、[`base.hocon`](../../guides/configuration/configuration.md) で設定してください。

:::

EMQX CoAP ゲートウェイはコネクションレスモードと接続モードの両方をサポートします。コネクションレスモードではメッセージは一回限りの送信として扱われ、センサーの読み取りや単純なコマンド送信など短時間のやり取りに適しています。接続モードでは、クライアントがデータ転送前にブローカーと接続を確立します。

**Connection Requested** の設定で接続モード（`true`）またはコネクションレスモード（`false`）を選択できます。デフォルトは `false`（コネクションレス）です。

接続モードを確認したら設定を続けます。特にカスタマイズが不要な場合、CoAP ゲートウェイは以下の3クリックで有効化できます。

1. **Basic Configuration** タブで **Next** をクリックし、すべてのデフォルト設定を受け入れます。
2. **Listeners** タブに遷移し、EMQX はポート `5683` で UDP リスナーを事前設定しています。再度 **Next** をクリックして設定を確定します。
3. **Enable** ボタンをクリックして CoAP ゲートウェイを有効化します。

ゲートウェイの有効化が完了すると、**Gateways** ページに戻り、CoAP ゲートウェイのステータスが **Enabled** と表示されます。

<img src="./assets/coap-enabled.png" alt="CoAP ゲートウェイ有効化" style="zoom:50%;" />

上記の設定は REST API でも可能です。

**例:**

```bash
curl -X 'PUT' 'http://127.0.0.1:18083/api/v5/gateways/coap' \
  -u <your-application-key>:<your-security-key> \
  -H 'Content-Type: application/json' \
  -d '{
  "name": "coap",
  "enable": true,
  "mountpoint": "coap/",
  "connection_required": false,
  "listeners": [
    {
      "type": "udp",
      "name": "default",
      "bind": "5683",
      "max_conn_rate": 1000,
      "max_connections": 1024000
    }
  ]
}'
```

詳細な REST API の説明は [REST API - Gateway](../../guides/api.md) を参照してください。

カスタマイズが必要な場合やリスナーの追加、認証ルールの設定を行いたい場合は、[CoAP ゲートウェイのカスタマイズ](#customize-your-coap-gateway) セクションを参照してください。

CoAP ゲートウェイは UDP と DTLS タイプのリスナーのみをサポートしています。設定可能なパラメータの完全な一覧は [Gateway Configuration - Listeners](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/) を参照してください。

## 接続モードにおけるアドレス変更とセッション再開 <Badge type="tip" text="6.1.6+" />

[Create Connection](#create-connection) はセッショントークンを返します。以降のリクエストでは、`token` と `clientid` クエリパラメータにそれぞれセッショントークンとクライアント ID を送信してください。

- **UDP アドレス変更**: クライアントの送信元アドレスが変わった場合、ゲートウェイは旧アドレスにメッセージを送り続けます。新しいアドレスからのリクエストがクライアント IDとセッショントークンの両方の検証を通過して初めて、新しいアドレスに送信を切り替えます。ゲートウェイは現在のダウンリンクアドレスからの ACK、Reset メッセージ、応答のみを受け入れます。
- **クライアント ID のバインド**: 接続がクライアント ID にバインドされると、ゲートウェイは別のクライアント ID を使ったリクエストを拒否します。その別の ID に対する有効なセッショントークンが含まれていても同様です。クライアント ID を変更するには、接続を切断し、新しい ID で再接続してください。
- **DTLS 上の CoAP セッション再開**: クライアントはクライアント IDとセッショントークンを使って新しい DTLS セッションで CoAP セッションを再開できます。元の DTLS セッションでクライアント証明書を使用していた場合、新しいセッションでも同じ証明書を提示する必要があります。再開時、ゲートウェイは元の認証結果（ACL ルールやクライアント属性を含む）を保持し、接続情報（ピアアドレスなど）は新しい DTLS セッションから取得します。セッション再開後も、クライアントは既存の Observe サブスクリプションの通知を引き続き受信します。通知には各サブスクリプションの元の Observe トークンが使用されるため、Observe リクエストを再送する必要はありません。

## CoAP クライアントとの連携

### クライアントライブラリ

CoAP ゲートウェイを構築した後、CoAP クライアントツールを使って接続をテストし、正常に動作することを確認できます。以下は推奨される CoAP クライアントツールの例です。

- [libcoap](https://github.com/obgm/libcoap)
- [californium](https://github.com/eclipse/californium)

## パブリッシュ／サブスクライブ

CoAP ゲートウェイは [Publish-Subscribe Broker for the CoAP](https://datatracker.ietf.org/doc/html/draft-ietf-core-coap-pubsub-09) 標準で定義された URI パスとメソッドを使用します。

詳細なパラメータは [メッセージパブリッシュ](#message-publish)、[トピックサブスクライブ](#topic-subscribe)、[トピック購読解除](#topic-unsubscribe) を参照してください。

## ブロックワイズ転送

CoAP は [RFC 7959](https://datatracker.ietf.org/doc/html/rfc7959) で定義されたブロックワイズ転送機構を持ち、単一のデータグラムに収まらない大きなペイロードを複数の小さなブロックに分割し、受信側で再構築します。

ブロックワイズ転送は REST API または設定ファイルで設定可能です。

:::: tabs type:card

::: tab REST API

```bash
curl -X 'PUT' 'http://127.0.0.1:18083/api/v5/gateways/coap' \
  -u <your-application-key>:<your-security-key> \
  -H 'Content-Type: application/json' \
  -d '{
  "name": "coap",
  "blockwise": {
    "enable": true,
    "max_block_size": 1024,
    "max_body_size": "4MB",
    "exchange_lifetime": "247s"
  }
}'
```

:::

::: tab Configuration

```hocon
gateway.coap {
  blockwise {
    enable = true
    max_block_size = 1024
    max_body_size = "4MB"
    exchange_lifetime = "247s"
  }
}
```

:::

::::

ブロックワイズ関連の設定項目は以下の通りです。

| 設定項目                     | 型         | デフォルト | 説明                                                                                     |
| ---------------------------- | ---------- | ---------- | ---------------------------------------------------------------------------------------- |
| `blockwise.enable`            | Boolean    | `true`     | ブロックワイズ転送を有効にするかどうか。                                               |
| `blockwise.max_block_size`    | ブロックサイズ | `1024`     | ブロックワイズ転送で使用する最大ブロックサイズ。利用可能な値：`16`, `32`, `64`, `128`, `256`, `512`, `1024`。 |
| `blockwise.max_body_size`     | バイトサイズ | `"4MB"`    | 再構築後の最大ペイロードサイズ。値は `0` より大きくなければなりません。これを超えるペイロードは拒否されます。 |
| `blockwise.exchange_lifetime` | 期間       | `"247s"`   | 一時的なブロックワイズ交換状態を保持する期間。値は `0` より大きくなければなりません。期限切れ後はリソースが解放されます。 |

EMQX 6.1.6 以降、`blockwise.max_body_size` と `blockwise.exchange_lifetime` は `0` より大きい値でなければなりません。REST API は非正の値を拒否し、保存済みのゲートウェイ設定は変更しません。EMQX 6.1.6 へのアップグレード前に、ゼロまたは負の値を正の値に置き換えてください。

## CoAP ゲートウェイのカスタマイズ

デフォルト設定に加え、EMQX はさまざまな設定オプションを提供し、特定のビジネス要件に柔軟に対応できます。本節では **Gateways** ページで利用可能な各フィールドについて詳しく解説します。以下のスクリーンショットと説明を参照してください。

<img src="./assets/coap-basic-conf.png" alt="image-20230420152920254" style="zoom:50%;" />

- **Connection Required**: コネクションレスモードか接続モードかを設定します。デフォルトは `false`（コネクションレス）。選択肢は `false`（コネクションレス）、`true`（接続）です。

- **Notification Message Type**: 配信される CoAP メッセージの種類を設定します。デフォルトは `qos`。選択肢は以下の通りです。

  - **qos**: 受信したメッセージの QoS レベルに応じて CoAP 通知のアック（ACK）要否を決定します。
    - QoS 0 の場合、クライアントからのアックは不要。
    - QoS 1/2 の場合、クライアントからのアックが必要。
  - **con**: CoAP 通知はクライアントからのアックが必要です。
  - **non**: CoAP 通知はクライアントからのアックは不要です。

- **Heartbeat**: **Connection Required** が `true` の場合のみ必要です。接続を維持するための最小ハートビート間隔を設定します。デフォルトは 30 秒。

- **Enable Statistics**: ゲートウェイの統計収集とレポートを許可するか設定します。デフォルトは `true`。選択肢は `true`、`false`。

- **Subscriber QoS**: サブスクライブ要求のデフォルト QoS レベルを設定します。デフォルトは `coap`。選択肢は以下の通りです。

  - **coap**: **Notification Message Type** の設定に従い QoS レベルを決定します。
    - アック不要の場合は QoS 0 を使用。
    - アック必要の場合は QoS 1 を使用。
  - **qos0**, **qos1**, **qos2**

- **Publish QoS**: パブリッシュ要求のデフォルト QoS レベルを設定します。デフォルトは `coap`。選択肢は `coap`, `qos0`, `qos1`, `qos2`。

- **MountPoint**: パブリッシュやサブスクライブ時にすべてのトピックにプレフィックスとして付加される文字列を設定します。これにより異なるプロトコル間でのメッセージルーティングの分離を実現できます。例: *CoAP*

  **注意**: このトピックプレフィックスはゲートウェイが管理します。CoAP クライアントはパブリッシュやサブスクライブ時に明示的にこのプレフィックスを付加する必要はありません。

### リスナーの追加

デフォルトで、名前が **default** の UDP リスナーがポート `5683` に設定されており、最大 1,024,000 の同時接続をサポートします。**Settings** をクリックすると詳細設定が可能で、**Delete** でリスナーを削除、**Add Listener** で新規リスナーを追加できます。

![coap-advanced-conf](./assets/coap-advanced-conf.png)

**Add Listener** をクリックするとリスナー追加ページが開き、以下の設定が可能です。

**基本設定**

- **Name**: リスナーの一意識別子を設定します。
- **Type**: プロトコルタイプを選択します。CoAP では `udp` または `dtls` が選択可能です。
- **Bind**: リスナーが接続を受け付けるポート番号を設定します。
- **MountPoint**（任意）: パブリッシュやサブスクライブ時にすべてのトピックに付加されるプレフィックス文字列を設定し、異なるプロトコル間のメッセージルーティング分離を実現します。

**リスナー設定**

- **Max Connections**: リスナーが処理可能な最大同時接続数を設定します。デフォルトは 1024000。
- **Max Connection Rate**: リスナーが1秒あたり受け入れる新規接続の最大レートを設定します。デフォルトは 1000。

**UDP 設定**

- **ActiveN**: ソケットの `{active, N}` オプションを設定します。これはソケットが積極的に処理可能な受信パケット数を示します。詳細は [Erlang Documentation - setopts/2](https://www.erlang.org/doc/apps/kernel/inet.html#setopts/2) を参照してください。
- **Buffer**: 送受信パケットを格納するバッファのサイズを KB 単位で設定します。
- **Receive Buffer**: 受信バッファのサイズを KB 単位で設定します。
- **Send Buffer**: 送信バッファのサイズを KB 単位で設定します。
- **SO_REUSEADDR**: ポート番号のローカル再利用を許可するか設定します。

**DTLS 設定**（DTLS リスナーのみ）

TLS Verify の有効化はトグルスイッチで設定可能です。ただし事前に関連する **TLS Cert**、**TLS Key**、**CA Cert** 情報をファイル内容の入力または **Select File** ボタンでアップロードして設定する必要があります。詳細は [Enable SSL/TLS Connections](https://docs.emqx.com/en/enterprise/v5.0/network/emqx-mqtt-tls.html) を参照してください。

### 認証の設定

クライアント ID、ユーザー名、パスワードはクライアントの [Create Connection](#create-connection) リクエストで提供されます。CoAP ゲートウェイは以下の認証方式をサポートします。

- [組み込みデータベース認証](../../guides/access-control/authn/mnesia.md)
- [MySQL 認証](../../guides/access-control/authn/mysql.md)
- [MongoDB 認証](../../guides/access-control/authn/mongodb.md)
- [PostgreSQL 認証](../../guides/access-control/authn/postgresql.md)
- [Redis 認証](../../guides/access-control/authn/redis.md)
- [HTTP サーバ認証](../../guides/access-control/authn/http.md)
- [JWT 認証](../../guides/access-control/authn/jwt.md)
- [LDAP 認証](../../guides/access-control/authn/ldap.md)

ここではダッシュボードを例に認証設定方法を説明します。

**Gateways** ページで **CoAP** を見つけ、**Actions** 列の **Setup** をクリックし、**Authentication** タブに入ります。

**Create Authentication** をクリックし、**Mechanism** に **Password-Based** または **JWT** を選択し、必要に応じて **Backend** を選択します。

認証方式の詳細な設定方法は、本節冒頭の各ページを参照してください。

ダッシュボード以外に REST API でも認証設定が可能です。例えば、CoAP ゲートウェイ用に組み込みデータベース認証を作成する場合、以下のコードを使用します。

```bash
curl -X 'POST' \
  'http://127.0.0.1:18083/api/v5/gateway/coap/authentication' \
  -u <your-application-key>:<your-security-key> \
  -H 'accept: application/json' \
  -H 'Content-Type: application/json' \
  -d '{
  "backend": "built_in_database",
  "mechanism": "password_based",
  "password_hash_algorithm": {
    "name": "sha256",
    "salt_position": "suffix"
  },
  "user_id_type": "username"
}'
```

::: tip

MQTT プロトコルとは異なり、**ゲートウェイは認証器の作成のみをサポートし、認証器のリスト（または認証チェーン）はサポートしません**。認証器が有効化されていない場合、すべての CoAP クライアントはログインが許可されます。

:::

## リファレンス: CoAP クライアントガイド

### Create Connection

`Connection Mode` のみ利用可能です。

このインターフェースは CoAP ゲートウェイへのクライアント接続を作成します。CoAP ゲートウェイの認証が有効な場合、このリクエストで提供された `clientid`、`username`、`password` を検証し、不正なユーザーを防止します。

**リクエストパラメータ:**

- メソッド: `POST`
- URI: `mqtt/connection{?QueryString*}`、`QueryString` は以下を含みます:
  - `clientid`: 必須パラメータ、UTF-8 文字列。ゲートウェイはこの文字列を接続の一意識別子として使用します。
  - `username`: 任意パラメータ、UTF-8 文字列。接続認証に使用。
  - `password`: 任意パラメータ、UTF-8 文字列。接続認証に使用。
- ペイロード: 空

**レスポンス:**

- 戻りコード:
  - `2.01`: 接続作成成功。この接続用のトークン文字列がメッセージ本文で返されます。
  - `4.00`: 不正なリクエスト。詳細なエラー情報がメッセージ本文で返されます。
  - `4.01`: 認可失敗。リクエスト形式は正しいが認可に失敗しました。
- ペイロード: 戻りコードが `2.01` の場合は `Token`、それ以外は `ErrorMessage`。
  - `Token`: 後続リクエストで使用するトークン文字列。
  - `ErrorMessage`: エラー説明メッセージ。

`libcoap` を例に取ると：

```bash
# clientid 123、username と password に admin/public を指定して接続要求を送信。
# 返却されたトークンは 3404490787
coap-client -m post -e "" "coap://127.0.0.1/mqtt/connection?clientid=123&username=admin&password=public"

3404490787
```

:::tip
接続が正常に作成された後、ダッシュボード、REST API、CLI を使って CoAP ゲートウェイのクライアント一覧を確認できます。
:::

### Close Connection

`Connection Mode` のみ利用可能です。

このインターフェースは CoAP 接続を切断します。

**リクエストパラメータ:**

- メソッド: `DELETE`
- URI: `mqtt/connection{?QueryString*}`、`QueryString` は以下を含みます:
  - `clientid`: 必須パラメータ、UTF-8 文字列。ゲートウェイはこの文字列を接続の一意識別子として使用します。
  - `token`: 必須パラメータ、"Create Connection" リクエストで返されたトークン文字列を使用。
- ペイロード: 空

**レスポンス:**

- 戻りコード:
  - `2.01`: 接続切断成功。
  - `4.00`: 不正なリクエスト。詳細なエラー情報がメッセージ本文で返されます。
  - `4.01`: 認可失敗。リクエスト形式は正しいが認可に失敗しました。
- ペイロード: 戻りコードが `2.01` の場合は `Token`、それ以外は `ErrorMessage`。

例：

```bash
coap-client -m delete -e "" "coap://127.0.0.1/mqtt/connection?clientid=123&token=3404490787"
```

### Heartbeat

`Connection Mode` のみ利用可能です。

このインターフェースは CoAP クライアントとゲートウェイ間の接続を維持します。ハートビートが期限切れになると、ゲートウェイはセッションとサブスクリプションを削除し、クライアントのすべてのリソースを解放します。

**リクエストパラメータ:**

- メソッド: `PUT`
- URI: `mqtt/connection{?QueryString*}`、`QueryString` は以下を含みます:
  - `clientid`: 必須パラメータ、UTF-8 文字列。ゲートウェイはこの文字列を接続の一意識別子として使用します。
  - `token`: 必須パラメータ、"Create Connection" リクエストで返されたトークン文字列を使用。
- ペイロード: 空

**レスポンス:**

- 戻りコード:
  - `2.01`: 接続維持成功。
  - `4.00`: 不正なリクエスト。詳細なエラー情報がメッセージ本文で返されます。
  - `4.01`: 認可失敗。リクエスト形式は正しいが認可に失敗しました。
- ペイロード: 戻りコードが `2.01` の場合は `Token`、それ以外は `ErrorMessage`。

例：

```bash
coap-client -m put -e "" "coap://127.0.0.1/mqtt/connection?clientid=123&token=3404490787"
```

:::tip
ハートビート間隔は CoAP ゲートウェイの `heartbeat` オプションで決定され、デフォルトは 30 秒です。
:::

### メッセージパブリッシュ

このインターフェースは CoAP クライアントが指定したトピックにメッセージを送信するために使用します。`Connection Mode` が有効な場合は追加の識別情報を含める必要があります。

**リクエストパラメータ:**

- メソッド: `POST`
- URI: `ps/{+topic}{?QueryString*}`
  - `{+topic}` はパブリッシュするメッセージのトピック。例: `coap/test` にパブリッシュする場合、URI は `ps/coap/test`。
  - `{?QueryString}` はリクエストパラメータ:
    - `clientid`: `Connection Mode` では必須、`Connectionless Mode` では任意。
    - `token`: `Connection Mode` のみ必須。
    - `retain`（任意）: リテインメッセージとしてパブリッシュするかどうか。ブール値で、デフォルトは `false`。
    - `qos`: メッセージの QoS。MQTT クライアントがメッセージを受信する際の QoS レベルを識別します。値は `0`, `1`, `2` のいずれか。
    - `expiry`: メッセージの有効期限（秒単位）。デフォルトは 0（期限なし）。

- ペイロード: メッセージペイロード

**レスポンス:**

- 戻りコード:
  - `2.04`: パブリッシュ成功
  - `4.00`: 不正なリクエスト。詳細なエラー情報がメッセージ本文で返されます。
  - `4.01`: 認可失敗。リクエスト形式は正しいが認可に失敗しました。
- ペイロード: 戻りコードが `2.04` の場合は空、そうでなければ `ErrorMessage`。

例：`Connectionless Mode` でメッセージをパブリッシュする場合：

```bash
coap-client -m post -e "Hi, this is libcoap" "coap://127.0.0.1/ps/coap/test"
```

または `Connection Mode` で `clientid` と `token` を含める場合：

```bash
coap-client -m post -e "Hi, this is libcoap" "coap://127.0.0.1/ps/coap/test?clientid=123&token=3404490787"
```

### トピックサブスクライブ

このインターフェースは CoAP クライアントがトピックをサブスクライブするために使用します。`Connection Mode` が有効な場合は追加の識別情報を含める必要があります。

**リクエストパラメータ:**

- メソッド: `GET`
- オプション: `Observe` を `0` に設定。
- CoAP トークン: Observe 関係を識別するための空でないトークンを使用。
- URI: `ps/{+topic}{?QueryString*}`
  - `{+topic}` はサブスクライブするトピック。例: `coap/test` にサブスクライブする場合、URI は `ps/coap/test`。
  - `{?QueryString}` はリクエストパラメータ:
    - `clientid`: `Connection Mode` では必須、`Connectionless Mode` では任意。
    - `token`: `Connection Mode` のみ必須。
    - `qos`: サブスクライブ QoS。ゲートウェイが CoAP クライアントにメッセージを配信する際に使用する MessageType（`CON` または `NON`）を示します。値は以下の通り。
      - `0`: `NON` メッセージを使用して配信
      - `1` または `2`: `CON` メッセージを使用して配信

- ペイロード: 空

**レスポンス:**

- 戻りコード:
  - `2.05`: サブスクライブ成功
  - `4.00`: 不正なリクエスト。詳細なエラー情報がメッセージ本文で返されます。
  - `4.01`: 認可失敗。リクエスト形式は正しいが認可に失敗しました。
- ペイロード: 戻りコードが `2.05` の場合は空、そうでなければ `ErrorMessage`。

例：`Connectionless Mode` で `coap/test` をサブスクライブする場合：

```bash
coap-client -m get -s 60 -O 6,0x00 -o - -T "obstoken" "coap://127.0.0.1/ps/coap/test"
```

または `Connection Mode` で `clientid` と `token` を含めてサブスクライブする場合：

```bash
coap-client -m get -s 60 -O 6,0x00 -o - -T "obstoken" "coap://127.0.0.1/ps/coap/test?clientid=123&token=3404490787"
```

`-T "obstoken"` で設定する CoAP トークンは Observe 関係を識別します。これは URI クエリパラメータの `token`（`Connection Mode` でリクエスト認証に使用）とは別物です。

### トピック購読解除

このインターフェースは CoAP クライアントがトピックの購読を解除するために使用します。

Observe 関係を明示的に解除するには、同じリソースに対して `Observe: 1` と元の Observe トークンを付けて GET リクエストを送信します。

現状の実装では、購読解除操作は `Connection Mode` のみ利用可能です。

**リクエストパラメータ:**

- メソッド: `GET`
- オプション: `Observe` を `1` に設定。
- CoAP トークン: 元の Observe リクエストで使用したトークン。
- URI: `ps/{+topic}{?QueryString*}`
  - `{+topic}` は購読解除するトピック。例: `coap/test` の購読解除の場合、URI は `ps/coap/test`。
  - `{?QueryString}` はリクエストパラメータ:
    - `clientid`: `Connection Mode` では必須、`Connectionless Mode` では任意。
    - `token`: `Connection Mode` のみ必須。

- ペイロード: 空

**レスポンス:**

- 戻りコード:
  - `2.07`: 購読解除成功
  - `4.00`: 不正なリクエスト。詳細なエラー情報がメッセージ本文で返されます。
  - `4.01`: 認可失敗。リクエスト形式は正しいが認可に失敗しました。
- ペイロード: 戻りコードが `2.07` の場合は空、そうでなければ `ErrorMessage`。

例：`Connection Mode` で `coap/test` の購読解除を行う場合：

```bash
coap-client -m get -O 6,0x01 -T "obstoken" "coap://127.0.0.1/ps/coap/test?clientid=123&token=3404490787"
```

### プロトコル仕様との違い

EMQX 6.1.2 以降の 6.1 リリースでは、クライアントが Reset メッセージで拒否したか、すべての再送試行がアックを受信せずに失敗した確認可能（`CON`）Observe 通知に対し、EMQX は以下の処理を行います。

- 失敗した通知を破棄。
- その通知に関連するトランスポートおよび Block2 状態をクリーンアップ。
- Observe 関係およびブローカーのサブスクリプションは保持。

したがって、後続のリソース変更は保持された関係を通じて引き続き配信される可能性があります。関係を保持することは失敗した通知の再配信を保証するものではありません。これらの失敗は関係をキャンセルしません。通常のクライアントセッションのクリーンアップが適用されます。

この動作は互換性のために維持されており、[RFC 7641 セクション 4.5](https://www.rfc-editor.org/rfc/rfc7641.html#section-4.5) の仕様とは異なります。RFC では Reset メッセージ受信後または最終再送タイムアウト後にサーバーがオブザーバーを削除することを要求しています。

### 短縮パラメータ名

メッセージサイズ削減のため、CoAP ゲートウェイは短縮パラメータ名をサポートします。

例えば、`clientid=barx` は `c=bar` と書けます。サポートされる短縮パラメータ名は以下の通りです。

| パラメータ名   | 短縮名  |
| -------------- | ------- |
| `clientid`     | `c`     |
| `username`     | `u`     |
| `password`     | `p`     |
| `token`        | `t`     |
| `qos`          | `q`     |
| `retain`       | `r`     |
