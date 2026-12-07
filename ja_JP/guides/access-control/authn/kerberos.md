# MQTT 5.0 強化認証 - Kerberos

Kerberosは、「チケット」を使用してノード同士が非安全なネットワーク上で安全に自身の身元を証明できるネットワーク認証プロトコルです。秘密鍵暗号方式を用いてクライアント/サーバーアプリケーションに対して強力な認証を提供するよう設計されています。

EMQXはRFC 4422のSASL/GSSAPIメカニズムに従い、Kerberos認証を統合しています。Generic Security Services Application Program Interface（GSSAPI）はKerberosプロトコルの詳細を抽象化した標準化されたAPIを提供し、MQTTクライアントとサーバー間でKerberos認証の具体的な処理をアプリケーションが管理することなく安全な通信を可能にします。

本ページでは、EMQXでのKerberos認証器の設定方法を紹介します。

::: tip
MQTTの強化認証はプロトコルバージョン5以降でのみサポートされています。

メカニズムのネゴシエーションがないため、クライアントは認証メカニズムとして明示的に `GSSAPI-KERBEROS` を指定する必要があります。

:::

## 設定の前提条件

EMQXでKerberos認証を設定する前に、必要なライブラリのインストールやKerberosシステムの適切なセットアップなど、環境が要件を満たしていることを確認してください。

### Kerberosライブラリのインストール

Kerberos認証器を設定する前に、EMQXノードにMIT Kerberosライブラリをインストールする必要があります。

- Debian/Ubuntuでは、必要なパッケージは `libsasl2-2` と `libsasl2-modules-gssapi-mit` です。

- Redhatでは、必要なパッケージは `krb5-libs` と `cyrus-sasl-gssapi` です。

### Kerberosライブラリの設定

Kerberosライブラリはデフォルトで通常 `/etc` にある `krb5.conf` から設定を読み込みます。デフォルトの場所を上書きするには、EMQXサービスの環境変数に `KRB5_CONFIG` を設定してください。Kerberos設定ではレルムを定義し、それぞれのKey Distribution Center（KDC）の場所を指定します。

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

### キータブファイル

Kerberos認証器を設定するには、稼働中のKDC（Key Distribution Center）サーバーと、サーバーおよびクライアントの両方に有効なキータブファイルが必要です。キータブファイルはサーバーのプリンシパルに関連付けられた暗号鍵を格納し、サーバーが手動でパスワードを入力することなくKerberos KDCに認証できるようにします。

EMQXはシステムのデフォルトキータブファイルのみをサポートしています。デフォルトのキータブパスは環境変数 `KRB5_KTNAME` またはKerberos設定の `default_keytab_name` オプションで指定してください。

::: tip 注意

EMQXサービスを実行するユーザーは、各EMQXノード上でKerberos設定ファイルおよびデフォルトキータブファイルの読み取り権限を持っている必要があります。

:::

## ダッシュボードによる設定

1. EMQXダッシュボードの左メニューから **アクセス制御** -> **認証** に移動し、**認証** ページを開きます。

2. 右上の **作成** をクリックし、**メカニズム** に **GSSAPI**、**バックエンド** に **Kerberos** を選択します。

3. **次へ** をクリックして **設定** ステップに進みます。

4. 以下の項目を設定します。

   - **プリンシパル**：Kerberos認証システム内でサーバーの身元を定義するサーバープリンシパルを設定します。例：`mqtt/cluster1.example.com@EXAMPLE.COM`

     注：使用するレルムはEMQXノード上のKerberos設定にて構成されている必要があります。

   - **前提条件**：[Variform式](../../configuration/configuration.md#variform-expressions)で、クライアント接続に対してこのKerberos認証器を適用するかどうかを制御します。式はクライアントの属性（`username`、`clientid`、`listener`など）に対して評価され、結果が文字列 `"true"` の場合のみ認証器が呼び出されます。それ以外の場合はスキップされます。前提条件の詳細は[認証の前提条件](./authn.md#authentication-preconditions)を参照してください。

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

`principal` はサーバープリンシパルであり、システムのデフォルトキータブファイルに存在している必要があります。

## 認証フロー

以下の図は認証プロセスの流れを示しています。

```mermaid
sequenceDiagram
    participant Client
    participant Server

    Client->>Server: CONNECT (Authentication Method="GSSAPI-KERBEROS", Authentication Data=ClientInitialToken)
    Server-->>Client: AUTH (rc=0x18, Authentication Method="GSSAPI-KERBEROS", Authentication Data=ServerInitialToken)
    loop SASL Challenge-Response
        Client->>Server: AUTH (Authentication Method="GSSAPI-KERBEROS")
        Server-->>Client: AUTH (Authentication Method="GSSAPI-KERBEROS")
    end
    Server-->>Client: CONNACK (rc=0, Authentication Method="GSSAPI-KERBEROS")
```

## よくある問題とトラブルシューティング

EMQXでKerberos認証を設定する際に遭遇しやすい問題とその解決策を以下に示します。

### `Keytab contains no suitable keys for mqtt/cluster1.example.com@EXAMPLE.COM`

**原因:** キータブファイルに該当プリンシパルの必要な鍵が含まれていません。

**対処法:**

- デフォルトのキータブファイルが正しく設定されていることを確認してください。

- `klist -k` コマンドでキータブファイルを確認します。例：`klist -kte /etc/krb5.keytab`

  現状EMQXはデフォルトの場所にあるキータブファイルのみをサポートしています。このエラーが発生した場合、エラーメッセージに現在のデフォルトキータブファイルのパスが表示されます。

- 環境変数 `KRB5_KTNAME` またはKerberos設定の `default_keytab_name` オプションでシステムのデフォルトキータブパスを設定してください。

### `invalid_server_principal_string`

**原因:** Kerberosプリンシパル文字列の形式が誤っています。

**対処法:** Kerberosプリンシパル文字列が正しい形式 `service/SERVER-FQDN@REALM.NAME` になっていることを確認してください。

### `Cannot find KDC for realm "EXAMPLE.COM"`

**原因:** 指定されたKerberosレルム（`EXAMPLE.COM`）がKerberos設定の `realms` セクションに記載されていません。

**対処法:** Kerberos設定の `realms` セクションに該当レルム情報を追加してください。

### `Cannot contact any KDC for realm "EXAMPLE.COM"`

**原因:** 指定されたレルムのKDCサービスが起動していないか、到達できません。

**対処法:** KDCサービスが稼働中でアクセス可能であることを確認してください。ネットワーク接続をチェックし、KDCサーバーの設定が正しいことを確認してください。

### `Resource temporarily unavailable`

**原因:** Kerberos設定で指定されたKDCサービスが起動していないか、接続できません。

**対処法:** KDCサービスが正常に稼働しており、EMQXノードが通信可能であることを確認してください。

### `Preauthentication failed`

**原因:** サーバーチケットが無効である可能性があり、キータブファイルが古くなっている場合があります。

**対処法:** キータブファイルが最新で正しい認証情報を含んでいることを確認してください。
