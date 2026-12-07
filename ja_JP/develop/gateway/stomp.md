# STOMPゲートウェイ

EMQX STOMPゲートウェイは、[STOMP](https://stomp.github.io/stomp-specification-1.2.html)とMQTTプロトコル間の橋渡しを行うメッセージングプロトコルトランスレーターであり、これらのプロトコルを使用するクライアント同士の通信を可能にします。

このSTOMPゲートウェイは、クライアントとサーバーに対して軽量かつシンプルなメッセージングソリューションを提供し、多様なメッセージング環境でのメッセージ交換を実現します。TCPおよびSSLタイプのリスナーをサポートしており、柔軟かつ多用途なメッセージングシステム構築ツールです。

::: tip

STOMPゲートウェイは[Stomp v1.2](https://stomp.github.io/stomp-specification-1.2.html)をベースとしており、STOMP v1.0およびv1.1仕様と互換性があります。

:::

## STOMPゲートウェイの有効化

EMQX 5では、STOMPゲートウェイはダッシュボード、REST API、および設定ファイル`base.hocon`を通じて設定および有効化が可能です。本節ではダッシュボードを用いた設定例を示し、操作手順を説明します。

EMQXダッシュボードの左ナビゲーションメニューで **Management** -> **Gateways** をクリックします。**Gateways**ページにはサポートされているすべてのゲートウェイが一覧表示されます。**STOMP**を見つけ、**Actions**列の**Setup**をクリックすると、**Initialize STOMP**ページに遷移します。

::: tip

EMQXをクラスターで稼働している場合、ダッシュボードやREST APIで行った設定はクラスター全体に影響します。特定のノードだけ設定を変更したい場合は、[`base.hocon`](../../guides/configuration/configuration.md)で設定してください。

:::

設定を簡略化するため、EMQXは**Gateways**ページのすべての必須項目にデフォルト値を用意しています。大幅なカスタマイズが不要な場合、STOMPゲートウェイは以下の3クリックで有効化できます。

1. **Basic Configuration**タブで**Next**をクリックし、すべてのデフォルト設定を受け入れます。
2. 次に表示される**Listeners**タブでは、EMQXがポート`61613`でUDPリスナーを事前設定しています。再度**Next**をクリックして設定を確定します。
3. 最後に**Enable**ボタンをクリックしてSTOMPゲートウェイを有効化します。

ゲートウェイの有効化が完了すると、**Gateways**ページに戻り、STOMPゲートウェイの状態が**Enabled**と表示されていることを確認できます。

<img src="./assets/STOMP-enabled.png" alt="STOMPゲートウェイ有効化" style="zoom:50%;" />

EMQX 5.0では、ダッシュボードを通じてStompゲートウェイの設定および有効化が可能です。

上記の設定はREST APIでも行えます。

**例:**

```bash
curl -X 'PUT' 'http://127.0.0.1:18083/api/v5/gateways/stomp' \
  -u <your-application-key>:<your-security-key> \
  -H 'Content-Type: application/json' \
  -d '{
  "name": "stomp",
  "enable": true,
  "mountpoint": "stomp/",
  "listeners": [
    {
      "type": "tcp",
      "name": "default",
      "bind": "61613",
      "max_conn_rate": 1000,
      "max_connections": 1024000
    }
  ]
}'
```

## STOMPクライアントとの連携

### クライアントライブラリ

STOMPゲートウェイを構築した後は、[stomp.py](https://github.com/jasonrbriggs/stomp.py)などのSTOMPクライアントツールを使って接続テストを行い、正常に動作することを確認できます。

### パブリッシュ／サブスクライブ

STOMPプロトコルはPUB/SUBメッセージングモデルと完全に互換性があり、STOMPゲートウェイは以下のように動作します。

- STOMPプロトコルの`SEND`メッセージを用いてメッセージをパブリッシュします。`SEND`メッセージの`destination`フィールドがトピックを指定し、メッセージ内容は`SEND`メッセージのボディに含まれます。QoS（サービス品質）は固定で0です。
- STOMPプロトコルの`SUBSCRIBE`メッセージを用いてサブスクライブ要求を行います。`SUBSCRIBE`メッセージの`destination`フィールドがトピックを指定します。QoSは固定で0であり、MQTTプロトコルで定義されたワイルドカードもサポートします。
- STOMPプロトコルの`UNSUBSCRIBE`メッセージを用いてサブスクライブ解除要求を行います。`UNSUBSCRIBE`メッセージの`destination`フィールドがトピックを指定します。

## STOMPゲートウェイのカスタマイズ

デフォルト設定に加え、EMQXは多様な設定オプションを提供しており、特定のビジネス要件に合わせた調整が可能です。本節では**Gateways**ページで設定可能な各フィールドについて詳細に解説します。

### 基本設定

**Basic Configuration**タブでは、許容される最大ヘッダー数、ヘッダー長、統計情報の有効化、ゲートウェイのMountPoint文字列設定などを行えます。以下に各項目の詳細を説明します。

<!--スクリーンショットは後日追加予定-->

1. **Max Header**：許容されるSTOMPヘッダーの最大数を設定します。デフォルトは`10`です。

2. **Max Each Header Length**：STOMPヘッダー名と値の合計長の最大値をバイト単位で設定します。デフォルトは`1024`バイトです。

3. **Max Body Length**：STOMPフレームのボディ部分の最大サイズをバイト単位で設定します。デフォルトは`65536`バイトです。

4. **Idle Timeout**：非アクティブ状態が続いた場合に接続を切断するまでの最大待機時間（秒）を設定します。

5. **Enable Statistics**：ゲートウェイが統計情報を収集・報告するかどうかを設定します。デフォルトは`true`で、選択肢は`true`または`false`です。

6. **MountPoint**：パブリッシュやサブスクライブ時にすべてのトピックにプレフィックスとして付加される文字列を設定します。これにより異なるプロトコル間でメッセージルーティングの分離を実現できます。例：`stomp/`

   **注意**：このトピックプレフィックスはゲートウェイ側で管理されるため、クライアントはパブリッシュやサブスクライブ時に明示的にこのプレフィックスを付加する必要はありません。

### STOMPトランザクションの制限 <Badge type="tip" text="6.1.6+" />

`gateway.stomp.transaction`を用いて、各STOMP接続が保持するトランザクション状態の制限が可能です。トランザクション設定を省略した場合、EMQXは以下のデフォルト値を適用します。

| オプション | デフォルト | 説明 |
| --- | --- | --- |
| `max_transactions` | `100` | 1接続あたり同時に開ける最大トランザクション数 |
| `max_actions_per_transaction` | `1000` | 1トランザクション内でバッファ可能な`SEND`、`ACK`、`NACK`フレームの最大数 |
| `max_retained_bytes` | `16777216`バイト | 1接続あたり開いているすべてのトランザクションが保持可能な合計バイト数の最大値 |
| `timeout` | `60s` | 開いているトランザクションが期限切れとなりEMQXが破棄するまでの時間（0より大きい値である必要があります） |

接続が設定されたトランザクション数、バッファフレーム数、または保持バイト数の制限を超えた場合、EMQXはSTOMPの`ERROR`フレームを送信し、接続を切断します。

### リスナーの追加

ポート`61613`で**default**という名前のtcpリスナーがすでに設定されており、プール内で最大16のアクセプターを許容し、最大1,024,000の同時接続をサポートしています。より詳細な設定を行う場合は**Settings**をクリックし、リスナーを削除したい場合は**Delete**をクリックします。新たにリスナーを追加する場合は**+ Add Listener**をクリックしてください。

::: tip

STOMPゲートウェイはTCPおよびSSLタイプのリスナーのみをサポートしています。

:::

**Add Listener**をクリックすると**Add Listener**ページが開き、以下の設定項目を続けて設定できます。

**基本設定**

- **Name**：リスナーの一意識別子を設定します。
- **Type**：プロトコルタイプを選択します。STOMPの場合は**tcp**または**ssl**を選択可能です。
- **Bind**：リスナーが接続を受け付けるポート番号を設定します。
- **MountPoint**（任意）：パブリッシュやサブスクライブ時にすべてのトピックにプレフィックスとして付加される文字列を設定し、異なるプロトコル間でのメッセージルーティング分離を実現します。

**リスナー設定**

- **Acceptor**：アクセプタープールのサイズを設定します。デフォルトは**16**です。
- **Max Connections**：リスナーが処理可能な最大同時接続数を設定します。デフォルトは**1024000**です。
- **Max Connection Rate**：リスナーが1秒あたりに受け入れ可能な新規接続の最大レートを設定します。デフォルトは**1000**です。
- **Proxy Protocol**：EMQXが[ロードバランサー](../../guides/cluster/lb.md)の背後にある場合に、プロトコルV1/V2を有効化します。
- **Proxy Protocol Timeout**：非アクティブ状態でプロキシプロトコルパッケージを待機する最大時間（秒）を設定し、超過すると接続を切断します。デフォルトは**3秒**です。

**TCP設定**

- **ActiveN**：ソケットの`{active, N}`オプションを設定します。これはソケットが能動的に処理可能な受信パケット数を示します。詳細は[Erlang Documentation - setopts/2](https://www.erlang.org/doc/apps/kernel/inet.html#setopts/2)を参照してください。
- **Buffer**：受信および送信パケットを格納するバッファのサイズをKB単位で設定します。
- **TCP_NODELAY**：接続に対して`TCP_NODELAY`フラグを有効にするかどうかを設定します。これはクライアントが前のデータのアックを待たずに追加データを送信できるかを制御します。デフォルトは**false**、選択肢は**true**または**false**です。
- **SO_REUSEADDR**：ローカルポート番号の再利用を許可するかどうかを設定します。
- **Send Timeout**：非アクティブ状態で送信タイムアウトになるまでの最大待機時間（秒）を設定します。デフォルトは**15秒**です。
- **Send Timeout**：送信タイムアウト時に接続を切断するかどうかを設定します。

**SSL設定**（SSLリスナーのみ）

TLS検証を有効にするかどうかをトグルスイッチで設定できます。ただし、その前に関連する**TLS Cert**、**TLS Key**、および**CA Cert**情報をファイルの内容を入力するか、**Select File**ボタンでアップロードして設定する必要があります。詳細は[SSL/TLS接続の有効化](../../guides/network/emqx-mqtt-tls.md)を参照してください。

続いて以下の設定を行えます。

- **SSL Versions**：サポートするSSLバージョンを設定します。デフォルトは**tlsv1.3**、**tlsv1.2**、**tlsv1.1**、**tlsv1**です。
- **Fail If No Peer Cert**：クライアントが空の証明書を送信した場合にEMQXが接続を拒否するかどうかを設定します。デフォルトは**false**、選択肢は**true**または**false**です。
- **Intermediate Certificate Depth**：ピア証明書に続く有効な認証パスに含まれる自己発行でない中間証明書の最大数を設定します。デフォルトは**10**です。
- **Key Password**：プライベートキーがパスワード保護されている場合に使用するユーザーパスワードを設定します。

## 認証の設定

STOMPプロトコルの接続メッセージにはユーザー名とパスワードの概念がすでに定義されているため、STOMPゲートウェイは以下のような多様な認証方式をサポートしています。

- [組み込みデータベース認証](../../guides/access-control/authn/mnesia.md)
- [MySQL認証](../../guides/access-control/authn/mysql.md)
- [MongoDB認証](../../guides/access-control/authn/mongodb.md)
- [PostgreSQL認証](../../guides/access-control/authn/postgresql.md)
- [Redis認証](../../guides/access-control/authn/redis.md)
- [HTTPサーバー認証](../../guides/access-control/authn/http.md)
- [JWT認証](../../guides/access-control/authn/jwt.md)
- [LDAP認証](../../guides/access-control/authn/ldap.md)

STOMPゲートウェイはSTOMPプロトコルの`CONNECT`または`STOMP`メッセージ内の情報を用いてクライアントの認証情報を生成します。

- クライアントID：ランダムに生成される文字列
- ユーザー名：`CONNECT`または`STOMP`メッセージヘッダーの`login`フィールドの値
- パスワード：`CONNECT`または`STOMP`メッセージヘッダーの`passcode`フィールドの値

REST APIを用いてStompゲートウェイ用の組み込みデータベース認証を作成することも可能です。

**例:**

```bash
curl -X 'POST' \
  'http://127.0.0.1:18083/api/v5/gateway/stomp/authentication' \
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

MQTTプロトコルとは異なり、**ゲートウェイは認証器の作成のみをサポートし、認証器のリスト（または認証チェーン）はサポートしません**。

認証器が有効化されていない場合、すべてのSTOMPクライアントのログインが許可されます。

:::
