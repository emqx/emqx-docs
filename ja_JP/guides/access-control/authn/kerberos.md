# MQTT 5.0 強化認証 - Kerberos

Kerberos は、「チケット」を使用してノード同士が安全でないネットワーク上で互いの身元を安全に証明できるネットワーク認証プロトコルです。秘密鍵暗号を用いてクライアント／サーバーアプリケーションに対して強力な認証を提供するよう設計されています。

EMQX は RFC 4422 の SASL/GSSAPI メカニズムに従って Kerberos 認証を統合しています。Generic Security Services Application Program Interface（GSSAPI）は Kerberos プロトコルの詳細を抽象化した標準化された API を提供し、MQTT クライアントとサーバー間で Kerberos 認証の詳細をアプリケーション側で管理することなく安全な通信を可能にします。

本ページでは EMQX における Kerberos 認証の設定方法を紹介します。

::: tip
MQTT の強化認証はプロトコルバージョン 5 以降でのみサポートされています。

メカニズムのネゴシエーションがないため、クライアントは認証メカニズムとして明示的に `GSSAPI-KERBEROS` を指定する必要があります。

:::

::: warning CONNECT の Username 要件
EMQX 6.1.6 以降では、クライアントは MQTT の `CONNECT` パケットで Cyrus SASL が返す正規の SASL ユーザー名と完全に一致する空でない `Username` を送信する必要があります。アップグレード前にクライアントの設定をこの要件に合わせてください。再認証時も認証された ID は元の `CONNECT` パケットの `Username` と一致している必要があります。

以下の例は Cyrus SASL 2.1.28 と MIT Kerberos を使用しています。環境で Cyrus SASL が返す正確なユーザー名を使用してください。

| Realm | クライアントプリンシパル | MQTT `CONNECT` の `Username` |
| --- | --- | --- |
| サーバーのデフォルト Realm (`EXAMPLE.COM`) | `client1@EXAMPLE.COM` | `client1` |
| 信頼された外部 Realm (`PARTNER.EXAMPLE.NET`) | `client1@PARTNER.EXAMPLE.NET` | `client1@PARTNER.EXAMPLE.NET` |

:::

## 設定の前提条件

EMQX で Kerberos 認証を設定する前に、必要なライブラリのインストールや Kerberos システムの適切なセットアップなど、環境が要件を満たしていることを確認してください。

### Kerberos ライブラリのインストール

Kerberos 認証機能を設定する前に、EMQX ノードに MIT Kerberos ライブラリをインストールする必要があります。

- Debian/Ubuntu 系では、必要なパッケージは `libsasl2-2` と `libsasl2-modules-gssapi-mit` です。

- Redhat 系では、必要なパッケージは `krb5-libs` と `cyrus-sasl-gssapi` です。

### Kerberos ライブラリの設定

Kerberos ライブラリの設定ファイルは `/etc/krb5.conf` です。このファイルには Kerberos ライブラリの設定情報が含まれており、Realm や Key Distribution Center（KDC）の情報が記載されています。Kerberos ライブラリはこのファイルを参照して KDC や Realm を特定します。

`krb5.conf` の例は以下の通りです。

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

Kerberos 認証を設定するには、稼働中の KDC（Key Distribution Center）サーバーと、サーバーおよびクライアント用の有効な keytab ファイルが必要です。keytab ファイルはサーバーのプリンシパルに関連付けられた暗号鍵を格納し、サーバーが手動でパスワードを入力せずに Kerberos KDC に認証できるようにします。

EMQX はデフォルトの場所にある keytab ファイルのみサポートしています。環境変数 `KRB5_KTNAME` を使用するか、`/etc/krb5.conf` の `default_keytab_name` を設定することでシステムのデフォルト値を変更できます。

::: tip 注意

keytab ファイルは EMQX ノード上に配置し、EMQX サービスを実行するユーザーが読み取り権限を持っている必要があります。

:::

## ダッシュボードからの設定

1. EMQX ダッシュボードの左メニューから **アクセス制御** -> **認証** に移動し、**認証** ページを開きます。

2. 右上の **作成** をクリックし、**メカニズム** に **GSSAPI**、**バックエンド** に **Kerberos** を選択します。

3. **次へ** をクリックして **設定** ステップに進みます。

4. 以下の項目を設定します。

   - **Principal**：サーバーの Kerberos プリンシパルを設定します。Kerberos 認証システム内でサーバーの身元を定義します。例：`mqtt/cluster1.example.com@EXAMPLE.COM`。

     注：使用する Realm は EMQX ノードの `/etc/krb5.conf` に設定されている必要があります。
   
   - **Precondition**：[Variform 式](../../configuration/configuration.md#variform-expressions)で、Kerberos 認証機能をクライアント接続に適用するかどうかを制御します。この式はクライアントの属性（`username`、`clientid`、`listener` など）に対して評価され、結果が文字列 `"true"` の場合のみ認証機能が呼び出されます。そうでなければスキップされます。詳細は [認証の前提条件](./authn.md#authentication-preconditions) を参照してください。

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

`principal` はサーバープリンシパルであり、システムのデフォルト keytab ファイルに存在している必要があります。

## 認証フロー

以下の図は Kerberos 認証が成功した際の MQTT パケット交換を示しています。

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

EMQX で Kerberos 認証を設定する際に遭遇しやすい問題とその解決方法を以下に示します。

### `enhanced_auth_username_mismatch`

EMQX は初回接続時の `CONNACK` パケットや再認証時の `DISCONNECT` パケットで `Not authorized` (`0x87`) を返します。`authentication_failure` ログには `enhanced_auth_username_mismatch` と認証メソッドが記録されます。

**原因:** MQTT の `CONNECT` パケットの `Username` が存在しない、空、または認証された ID と異なっている。

**対処:** クライアントを設定して Cyrus SASL が返す正規のユーザー名を `CONNECT` パケットで送信し、再認証時も同じ ID を使用してください。

### `Keytab contains no suitable keys for mqtt/cluster1.example.com@EXAMPLE.COM`

**原因:** keytab ファイルにプリンシパルに対応する必要な鍵が含まれていない。

**対処:**

- デフォルトの keytab ファイルが正しく設定されていることを確認してください。

- `klist -k` コマンドで keytab ファイルを確認します。例：`klist -kte /etc/krb5.keytab`。

  現状 EMQX はデフォルトの場所にある keytab ファイルのみサポートしています。このエラーが発生した場合、エラーメッセージに現在のデフォルト keytab ファイルのパスが表示されます。

- 環境変数 `KRB5_KTNAME` を使うか、`/etc/krb5.conf` の `default_keytab_name` を設定してシステムのデフォルト keytab ファイルパスを指定してください。

### `invalid_server_principal_string`

**原因:** Kerberos プリンシパル文字列の形式が誤っている。

**対処:** Kerberos プリンシパル文字列が正しい形式 `service/SERVER-FQDN@REALM.NAME` になっていることを確認してください。

### `Cannot find KDC for realm "EXAMPLE.COM"`

**原因:** 指定された Kerberos Realm (`EXAMPLE.COM`) が `/etc/krb5.conf` の `realms` セクションに記載されていない。

**対処:** `/etc/krb5.conf` の `realms` セクションに該当の Realm 情報を追加してください。

### `Cannot contact any KDC for realm "EXAMPLE.COM"`

**原因:** 指定された Realm の KDC サービスが稼働していないか、到達不能である。

**対処:** KDC サービスが稼働していること、ネットワーク接続が正常であること、KDC サーバーが正しく設定されていることを確認してください。

### `Resource temporarily unavailable`

**原因:** `/etc/krb5.conf` に設定された KDC サービスが稼働していないか、到達不能である。

**対処:** KDC サービスが稼働しており、EMQX ノードから通信可能であることを確認してください。

### `Preauthentication failed`

**原因:** サーバーチケットが無効である可能性があり、keytab ファイルが古くなっている可能性があります。

**対処:** keytab ファイルが最新で正しい資格情報を含んでいることを確認してください。
