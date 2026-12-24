# MQTT 5.0 強化認証 - Kerberos

Kerberos は、ノード同士が非安全なネットワーク上で安全に自身の身元を証明するために「チケット」を使用するネットワーク認証プロトコルです。秘密鍵暗号方式を用いてクライアント／サーバーアプリケーションに強力な認証を提供することを目的としています。

EMQX は RFC 4422 の SASL/GSSAPI メカニズムに従って Kerberos 認証を統合しています。Generic Security Services Application Program Interface（GSSAPI）は、Kerberos プロトコルの詳細を抽象化した標準化された API を提供し、MQTT クライアントとサーバー間の安全な通信を可能にします。これにより、アプリケーション側で Kerberos 認証の詳細を管理する必要がありません。

本ページでは、EMQX における Kerberos 認証器の設定方法を紹介します。

::: tip
MQTT における強化認証はプロトコルバージョン 5 以降でのみサポートされています。

メカニズムのネゴシエーションがないため、クライアントは認証メカニズムとして明示的に `GSSAPI-KERBEROS` を指定する必要があります。

:::

::: warning CONNECT Username の要件
EMQX 6.3.4 以降、Cyrus SASL が返す認証済みの正規化された SASL ユーザー名は、再認証時も含めて空でない MQTT セッションユーザー名と一致している必要があります。通常は `CONNECT` パケットで一致するユーザー名を送信してください。`peer_cert_as_username` がセッションユーザー名を提供する場合は、証明書由来のユーザー名を認証に使用します。その場合、`CONNECT` のユーザー名は任意で異なっていても構いません。

以下の例は Cyrus SASL 2.1.28 と MIT Kerberos を使用しています。環境で Cyrus SASL が返す正確なユーザー名を使用してください。

| Realm | クライアントプリンシパル | MQTT `CONNECT` の `Username` |
| --- | --- | --- |
| サーバーのデフォルト Realm (`EXAMPLE.COM`) | `client1@EXAMPLE.COM` | `client1` |
| 信頼された外部 Realm (`PARTNER.EXAMPLE.NET`) | `client1@PARTNER.EXAMPLE.NET` | `client1@PARTNER.EXAMPLE.NET` |

:::

## 設定前提条件

EMQX で Kerberos 認証を設定する前に、必須ライブラリのインストールや Kerberos システムの適切なセットアップなど、環境が要件を満たしていることを確認してください。

### Kerberos ライブラリのインストール

Kerberos 認証器を設定する前に、EMQX ノードに MIT Kerberos ライブラリをインストールする必要があります。

- Debian/Ubuntu 系では、必要なパッケージは `libsasl2-2` と `libsasl2-modules-gssapi-mit` です。

- Redhat 系では、必要なパッケージは `krb5-libs` と `cyrus-sasl-gssapi` です。

### Kerberos ライブラリの設定

Kerberos ライブラリの設定ファイルは `/etc/krb5.conf` です。このファイルには Kerberos ライブラリの設定情報、特に Realm と Key Distribution Center（KDC）が記載されています。Kerberos ライブラリはこのファイルを参照して KDC と Realm を特定します。

以下は `krb5.conf` ファイルの例です。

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

### Keytab ファイル

Kerberos 認証器を設定するには、稼働中の KDC（Key Distribution Center）サーバーと、サーバーおよびクライアント用の有効な keytab ファイルが必要です。keytab ファイルはサーバープリンシパルに関連付けられた暗号鍵を保存し、サーバーが手動でパスワードを入力せずに Kerberos KDC に認証できるようにします。

EMQX はデフォルトの場所にある keytab ファイルのみサポートしています。環境変数 `KRB5_KTNAME` を使用するか、`/etc/krb5.conf` の `default_keytab_name` を設定することでシステムのデフォルト値を変更できます。

::: tip 注意

keytab ファイルは EMQX ノード上に配置し、EMQX サービスを実行するユーザーがファイルを読み取れる権限を持っている必要があります。

:::

## ダッシュボードからの設定

1. EMQX ダッシュボードの左メニューから **アクセス制御** -> **認証** に移動し、**認証** ページを開きます。

2. 右上の **作成** をクリックし、**メカニズム** に **GSSAPI**、**バックエンド** に **Kerberos** を選択します。

3. **次へ** をクリックして **設定** ステップに進みます。

4. 以下の項目を設定します。

   - **Principal**: サーバーの Kerberos プリンシパルを設定します。これは Kerberos 認証システム内でサーバーの識別に使われます。例：`mqtt/cluster1.example.com@EXAMPLE.COM`。

     注：使用する Realm は EMQX ノードの `/etc/krb5.conf` に設定されている必要があります。
   
   - **Precondition**: [Variform 式](../../configuration/configuration.md#variform-expressions)で、Kerberos 認証器をクライアント接続に適用するかどうかを制御します。クライアントの属性（`username`、`clientid`、`listener` など）に対して評価され、結果が文字列 `"true"` の場合のみ認証器が呼び出されます。そうでなければスキップされます。詳細は [認証の前提条件](./authn.md#authenticator-preconditions) を参照してください。

5. **作成** をクリックして設定を完了します。

## 設定ファイルによる設定

設定例：

```hcl
  {
    mechanism = gssapi
    backend = kerberos
    principal = "mqtt/cluster1.example.com@EXAMPLE.COM"
  }
```

`principal` はサーバープリンシパルであり、システムのデフォルト keytab ファイルに存在している必要があります。

## 認証フロー

以下の図は、Kerberos 認証が成功した際の MQTT パケット交換の流れを示しています。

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

EMQX で Kerberos 認証を設定する際に遭遇しやすい問題とその解決策を以下に示します。

### `enhanced_auth_username_mismatch`

EMQX は初回接続時の `CONNACK` パケットや再認証時の `DISCONNECT` パケットで `Not authorized`（`0x87`）を返します。`authentication_failure` ログには `enhanced_auth_username_mismatch` と認証メソッドが含まれます。

**原因:** MQTT セッションのユーザー名が空、または認証済みの ID と異なっています。

**対処:** Cyrus SASL が返す正規化されたユーザー名を MQTT セッションユーザー名として使用し、再認証時も同じ ID を使用してください。

### `Keytab contains no suitable keys for mqtt/cluster1.example.com@EXAMPLE.COM`

**原因:** keytab ファイルに指定されたプリンシパルの必要な鍵が含まれていません。

**対処:**

- デフォルトの keytab ファイルが正しく設定されていることを確認してください。

- `klist -k` コマンドで keytab ファイルを確認します。例：`klist -kte /etc/krb5.keytab`。

  現状 EMQX はデフォルトの場所にある keytab ファイルのみサポートしています。このエラーが発生した場合、エラーメッセージに現在のデフォルト keytab ファイルのパスが表示されます。

- 環境変数 `KRB5_KTNAME` を使用するか、`/etc/krb5.conf` の `default_keytab_name` を設定してシステムのデフォルト keytab ファイルパスを指定してください。

### `invalid_server_principal_string`

**原因:** Kerberos プリンシパル文字列の形式が誤っています。

**対処:** Kerberos プリンシパル文字列が正しい形式（`service/SERVER-FQDN@REALM.NAME`）になっていることを確認してください。

### `Cannot find KDC for realm "EXAMPLE.COM"`

**原因:** 指定された Kerberos Realm（`EXAMPLE.COM`）が `/etc/krb5.conf` の `realms` セクションに記載されていません。

**対処:** `/etc/krb5.conf` の `realms` セクションに該当 Realm の情報を追加してください。

### `Cannot contact any KDC for realm "EXAMPLE.COM"`

**原因:** 指定された Realm の KDC サービスが稼働していないか、到達できません。

**対処:** KDC サービスが稼働中でアクセス可能か確認し、ネットワーク接続や KDC サーバーの設定を見直してください。

### `Resource temporarily unavailable`

**原因:** `/etc/krb5.conf` に設定された KDC サービスが稼働していないか、到達できません。

**対処:** KDC サービスが正常に動作しており、EMQX ノードから通信可能であることを確認してください。

### `Preauthentication failed`

**原因:** サーバーチケットが無効である可能性があり、keytab ファイルが古い場合があります。

**対処:** keytab ファイルが最新で正しい資格情報を含んでいることを確認してください。
