# MQTT 5.0 強化認証 - Kerberos

Kerberosは、ノード同士が非安全なネットワーク上で安全に自身の身元を証明できるように「チケット」を用いるネットワーク認証プロトコルです。秘密鍵暗号を通じてクライアント／サーバーアプリケーションに強力な認証を提供することを目的としています。

EMQXはRFC 4422のSASL/GSSAPIメカニズムに従い、Kerberos認証を統合しています。Generic Security Services Application Program Interface（GSSAPI）はKerberosプロトコルの詳細を抽象化した標準化されたAPIであり、MQTTクライアントとサーバー間の安全な通信を可能にし、アプリケーション側でKerberos認証の詳細を管理する必要をなくします。

本ページでは、EMQXでのKerberos認証器の設定方法を紹介します。

::: tip
MQTTの強化認証はプロトコルバージョン5以降でのみサポートされています。

メカニズムのネゴシエーションがないため、クライアントは認証メカニズムとして明示的に `GSSAPI-KERBEROS` を指定する必要があります。

:::

::: warning CONNECTのUsername要件
EMQX 6.2.4以降、クライアントはMQTTの`CONNECT`パケットで空でない`Username`を送信し、かつそれがCyrus SASLが返す正準SASLユーザー名と完全に一致している必要があります。アップグレード前にクライアントの設定をこの要件に合わせてください。再認証時も認証されたIDは元の`CONNECT`パケットの`Username`と一致していなければなりません。

以下の例はCyrus SASL 2.1.28とMIT Kerberosを使用しています。環境でCyrus SASLが返す正確なユーザー名を使用してください。

| リーム | クライアントプリンシパル | MQTT `CONNECT` の `Username` |
| --- | --- | --- |
| サーバーのデフォルトリーム (`EXAMPLE.COM`) | `client1@EXAMPLE.COM` | `client1` |
| 信頼された外部リーム (`PARTNER.EXAMPLE.NET`) | `client1@PARTNER.EXAMPLE.NET` | `client1@PARTNER.EXAMPLE.NET` |

:::

## 設定の前提条件

EMQXでKerberos認証を設定する前に、必要なライブラリのインストールやKerberosシステムの適切なセットアップなど、環境が要件を満たしていることを確認してください。

### Kerberosライブラリのインストール

Kerberos認証器を設定する前に、EMQXノードにMIT Kerberosライブラリをインストールする必要があります。

- Debian/Ubuntuの場合、必要なパッケージは`libsasl2-2`と`libsasl2-modules-gssapi-mit`です。

- Redhatの場合、必要なパッケージは`krb5-libs`と`cyrus-sasl-gssapi`です。

### Kerberosライブラリの設定

Kerberosライブラリの設定ファイルは`/etc/krb5.conf`です。このファイルにはKerberosライブラリの設定情報（リームやKey Distribution Center（KDC））が含まれています。Kerberosライブラリはこのファイルを参照してKDCやリームを特定します。

以下は`krb5.conf`ファイルの例です。

```ini
[libdefaults]
    default_realm = EXAMPLE.COM
    default_keytab_name = /var/lib/emqx/emqx.keytab

[realms]
   EXAMPLE.COM = {
      kdc = kdc.example.com
      admin_server = kdc.example.com
   }
```

### Keytabファイル

Kerberos認証器を設定するには、稼働中のKDC（Key Distribution Center）サーバーと、サーバーおよびクライアントの有効なkeytabファイルが必要です。keytabファイルはサーバープリンシパルに関連付けられた暗号鍵を格納し、サーバーがパスワードを手動で入力することなくKerberos KDCに認証できるようにします。

EMQXはデフォルトの場所にあるkeytabファイルのみサポートしています。環境変数`KRB5_KTNAME`を使うか、`/etc/krb5.conf`の`default_keytab_name`を設定することでシステムのデフォルト値を指定できます。

::: tip 注意

keytabファイルはEMQXノード上に配置し、EMQXサービスを実行するユーザーが読み取り権限を持っている必要があります。

:::

## ダッシュボードからの設定

1. EMQXダッシュボードの左メニューから **アクセス制御** -> **認証** に移動し、**認証**ページを開きます。

2. 右上の **作成** をクリックし、**メカニズム**に **GSSAPI** を、**バックエンド**に **Kerberos** を選択します。

3. **次へ** をクリックして **設定** ステップに進みます。

4. 以下の項目を設定します。

   - **プリンシパル**：Kerberos認証システム内でのサーバーのIDを定義するサーバープリンシパルを設定します。例：`mqtt/cluster1.example.com@EXAMPLE.COM`

     注：使用するリームはEMQXノードの`/etc/krb5.conf`に設定されている必要があります。
   
   - **前提条件**：[Variform式](../../configuration/configuration.md#variform-expressions)で、Kerberos認証器をクライアント接続に適用するかどうかを制御します。この式はクライアントの属性（`username`、`clientid`、`listener`など）に対して評価され、結果が文字列の`"true"`の場合のみ認証器が呼び出されます。そうでなければスキップされます。前提条件の詳細は[認証の前提条件](./authn.md#authentication-preconditions)を参照してください。

5. **作成** をクリックして設定を完了します。

## 設定項目による設定

設定例：

```hcl
  {
    mechanism = gssapi
    backend = kerberos
    principal = "mqtt/cluster1.example.com@EXAMPLE.COM"
  }
```

`principal`はサーバープリンシパルであり、システムのデフォルトkeytabファイルに存在している必要があります。

## 認証フロー

以下の図はKerberos認証が成功した際のMQTTパケット交換の流れを示しています。

```mermaid
sequenceDiagram
    participant Client
    participant Server

    Client->>Server: CONNECT (Username=Canonical SASL username, Authentication Method="GSSAPI-KERBEROS", Authentication Data=ClientInitialToken)
    Server-->>Client: AUTH (rc=0x18, Authentication Method="GSSAPI-KERBEROS", Authentication Data=ServerInitialToken)
    loop SASL Challenge-Response
        Client->>Server: AUTH (rc=0x18, Authentication Method="GSSAPI-KERBEROS", Authentication Data=ClientToken)
        Server-->>Client: AUTH (rc=0x18, Authentication Method="GSSAPI-KERBEROS", Authentication Data=ServerToken)
    end
    Client->>Server: AUTH (rc=0x18, Authentication Method="GSSAPI-KERBEROS", Authentication Data=ClientFinalToken)
    Server-->>Client: CONNACK (rc=0, Authentication Method="GSSAPI-KERBEROS")
```

## よくある問題とトラブルシューティング

EMQXでKerberos認証を設定する際に遭遇しやすい問題とその解決方法を以下に示します。

### `enhanced_auth_username_mismatch`

EMQXは初回接続時の`CONNACK`パケットや再認証時の`DISCONNECT`パケットで`Not authorized`（`0x87`）を返します。`authentication_failure`ログには`enhanced_auth_username_mismatch`と認証メソッドが記録されます。

**原因:** MQTTの`CONNECT`パケットの`Username`が欠落、空、または認証されたIDと異なっています。

**対処法:** クライアントを設定し、Cyrus SASLが返す正準ユーザー名を`CONNECT`パケットで送信し、再認証時も同じIDを使用してください。

### `Keytab contains no suitable keys for mqtt/cluster1.example.com@EXAMPLE.COM`

**原因:** keytabファイルに該当プリンシパルの必要な鍵が含まれていません。

**対処法:**

- デフォルトのkeytabファイルが正しく設定されていることを確認してください。

- `klist -k`コマンドでkeytabファイルを確認します。例：`klist -kte /etc/krb5.keytab`

  EMQXは現在、デフォルトの場所にあるkeytabファイルのみサポートしています。このエラーが発生した場合、エラーメッセージに現在のデフォルトkeytabファイルのパスが表示されます。

- 環境変数`KRB5_KTNAME`を使うか、`/etc/krb5.conf`の`default_keytab_name`を設定してシステムのデフォルトkeytabファイルパスを指定してください。

### `invalid_server_principal_string`

**原因:** Kerberosプリンシパル文字列の形式が誤っています。

**対処法:** Kerberosプリンシパル文字列が正しい形式であることを確認してください。形式は`service/SERVER-FQDN@REALM.NAME`です。

### `Cannot find KDC for realm "EXAMPLE.COM"`

**原因:** 指定されたKerberosリーム（`EXAMPLE.COM`）が`/etc/krb5.conf`の`realms`セクションに記載されていません。

**対処法:** `/etc/krb5.conf`の`realms`セクションに該当リームの情報を追加してください。

### `Cannot contact any KDC for realm "EXAMPLE.COM"`

**原因:** 指定されたリームのKDCサービスが起動していないか、到達できません。

**対処法:** KDCサービスが稼働中でアクセス可能であることを確認してください。ネットワーク接続をチェックし、KDCサーバーの設定が正しいことを確認してください。

### `Resource temporarily unavailable`

**原因:** `/etc/krb5.conf`で設定されたKDCサービスが起動していないか到達不能です。

**対処法:** KDCサービスが稼働しており、EMQXノードから通信可能であることを確認してください。

### `Preauthentication failed`

**原因:** サーバーチケットが無効である可能性があり、keytabファイルが古い場合があります。

**対処法:** keytabファイルが最新で正しい資格情報を含んでいることを確認してください。
