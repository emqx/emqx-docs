# HTTPサービスの利用

EMQXは、外部HTTPサービスを使用したパスワード認証をサポートしています。有効化すると、クライアントが接続リクエストを開始した際に、EMQXは受け取った情報をもとにHTTPリクエストを構築し、クエリ結果に基づいてリクエストの受け入れ可否を判断し、複雑な認証ロジックを実現します。

::: tip 前提条件

[EMQX認証の基本概念](./authn.md)の知識が必要です。

:::

## HTTPリクエストとレスポンス

認証プロセスはHTTP API呼び出しに似ており、EMQXはリクエストクライアントとして「API」が要求する形式でHTTPサービスへリクエストを構築・送信し、HTTPサービスは「クライアント」が要求する形式で結果を返します。

- レスポンスのエンコーディング形式 `content-type` は `application/json` でなければなりません。
- 認証結果はボディの `result` で示し、値は `allow`、`deny`、`ignore` のいずれかです。
- スーパーユーザーはボディの `is_superuser` で示し、値は `true` または `false` です。
- EMQX v5.7.0以降、オプションの `client_attrs` フィールドで[クライアント属性](../../../develop/client-attributes/client-attributes.md)を設定可能です。キーと値は両方とも文字列である必要があります。
- EMQX v5.8.0以降、レスポンスボディにオプションの `acl` フィールドを設定してクライアントの権限を指定できます。詳細は[アクセスコントロールリスト（ACL）](./acl.md)を参照してください。
- EMQX v5.8.0以降、レスポンスボディにオプションの `expire_at` フィールドを設定してクライアント認証の有効期限を指定できます。これにより、クライアントは切断され、再接続時に再認証が強制されます。値は秒単位のUnixタイムスタンプです。
- HTTPレスポンスのステータスコードは `200` または `204` であるべきです。`4xx/5xx` のステータスコードが返された場合はボディを無視し、結果を `ignore` と判定して認証チェーンを継続します。

レスポンス例:

```js
HTTP/1.1 200 OK
Headers: Content-Type: application/json
...
Body:
{
    "result": "allow", // "allow" | "deny" | "ignore"
    "is_superuser": false, // オプション値: true | false、デフォルトは false
    "client_attrs": { // オプション（v5.7.0以降）
        "role": "admin",
        "sn": "10c61f1a1f47"
    }
    "expire_at": 1654254601, // オプション（v5.8.0以降）
    "acl": // オプション（v5.8.0以降）
    [
        {
            "permission": "allow",
            "action": "subscribe",
            "topic": "eq t/1/#",
            "qos": [1]
        },
        {
            "permission": "deny",
            "action": "all",
            "topic": "t/3"
        }
    ]
}
```

::: tip EMQX 4.x 互換性について

EMQX 4.xではHTTPステータスコードのみが使用され、ボディは破棄されます。例えば `200` は `allow`、`403` は `deny` を意味します。
表現力不足のため、HTTPボディを利用する形に再設計されており、EMQX 5.0とは互換性がありません。

:::

## 動的ホスト名解決の設定

デフォルトでは、HTTP認証機は作成時に `url` のホスト名を解決し、永続的なコネクションプールを使用します。認証リクエストごとにホスト名を解決するには、`hostname_resolution` を `dynamic` に設定します。

動的ホスト名解決では、`url` のホスト部分にプレースホルダーを使用できます。例えば、以下の設定はクライアントの `tenant` 属性に応じて認証リクエストを異なるエンドポイントにルーティングします。

```hocon
{
    mechanism = password_based
    backend = http
    method = post
    url = "https://${client_attrs.tenant}.auth.example.com/authn"
    hostname_resolution = dynamic
    allowed_hosts = ["*.auth.example.com"]
    pool_size = 8
    headers {
        "Content-Type" = "application/json"
    }
    body {
        username = "${username}"
        password = "${password}"
    }
    ssl {
        enable = true
    }
}
```

動的ホスト名解決の設定時には以下に注意してください。

- `hostname_resolution` は `static` または `dynamic` を受け付けます。デフォルトは `static` です。リテラルホスト名に対しても `dynamic` を使い、リクエストごとにホスト名を解決可能です。
- URLホストにプレースホルダーが含まれる場合、`hostname_resolution` は必ず `dynamic` で、`allowed_hosts` に少なくとも1つのエントリが必要です。
- `allowed_hosts` の各エントリは、`auth.example.com` のような正確なホスト名か、`*.auth.example.com` のようなワイルドカードパターンでなければなりません。ワイルドカードは指定されたサフィックス配下のホスト名にマッチしますが、サフィックス自体にはマッチしません。URLがリテラルホスト名の場合、`allowed_hosts` は無効です。
- URLの権限部分では、ホストのみがプレースホルダーを含められます。スキームは `http` または `https` でなければならず、ポートが指定されている場合はリテラルの整数でなければなりません。URLのユーザー情報やフラグメントはサポートされません。URLのパスやクエリ内のプレースホルダーは引き続きサポートされます。
- EMQXが有効なホスト名をレンダリングできないか、レンダリングされたホスト名が `allowed_hosts` にマッチしない場合、HTTPリクエストは送信されず認証は失敗します。
- `dynamic` モードでは、レンダリングされたすべてのホストへのリクエストが1つのコネクションプールを共有します。`pool_size` はプールが保持できるアイドル接続数の上限を指定します。`0` に設定すると接続の再利用を無効化します。`enable_pipelining` と `max_inactive` はこのモードでは無効です。
- `dynamic` モードのHTTPSリクエストでは、EMQXは設定されたTLSオプションをレンダリングされたホストに適用します。SNI（サーバーネームインジケーション）が明示的に設定されていない場合、EMQXはレンダリングされたホスト名からSNIを導出します。
- `hostname_resolution` が `dynamic` の場合、OAuth2はサポートされません。

<a id="url-path-validation"></a>
<a id="urlパスの検証"></a>

## URLパスの検証

EMQX 6.3.4以降、HTTPリクエスト構築時にプレースホルダー置換後のURLパス全体を検証します。パスに `.` または `..` のセグメント（パーセントエンコードされた形も含む）が含まれている場合、EMQXはエラーをログに出力しリクエストを送信しません。

EMQXは `/`、`\` およびそれらのパーセントエンコード形式（`%2F`、`%5C`、大文字小文字不問）をセグメント区切りとして扱います。

検証に失敗した場合、EMQXは認証チェーンの次の認証機へ進みます。次の認証機がなければ認証は失敗します。

アップグレード後も、URLパスにドットセグメントを含む既存設定は読み込めます。設定URLからこれらのセグメントを削除してください。`POST`を使用する場合は、可能な限りクライアント提供値をリクエストボディに送信してください。

## ダッシュボードでの設定

EMQXダッシュボードを使って関連設定を完了できます。

1. EMQXダッシュボードの左ナビゲーションメニューから **アクセス制御** -> **認証** をクリックします。

2. **認証** ページの右上にある **作成** をクリックします。

3. **メカニズム** に **パスワードベース** を選択し、**バックエンド** に **HTTPサーバー** を選択して **設定** ステップへ進みます。

   <img src="./assets/authn-http.png" alt="HTTP" style="zoom:67%;" />

4. 以下の手順に従い認証バックエンドを設定します。

   - **Method**: HTTPリクエストメソッドを選択します。選択肢は `get`、`post` です。

     :::tip

     `POST` メソッドの使用を推奨します。`GET` メソッド使用時は、平文パスワードなどの機微情報がHTTPサーバーログに露出する可能性があります。また、信頼できない環境ではHTTPSを使用してください。

     :::

   - **URL**: HTTPサービスのURLアドレスを入力します。ホスト部分は **Hostname Resolution** が `Dynamic` の場合、[認証プレースホルダー](./authn.md#authentication-placeholders)を含めることが可能です。[URLパス検証](#urlパスの検証)の制限事項も参照してください。
   - **Hostname Resolution**: 認証機作成時に固定ホスト名を解決する `Static`、またはリクエストごとにホスト名を解決する `Dynamic` を選択します。デフォルトは `Static` です。詳細は[動的ホスト名解決の設定](#動的ホスト名解決の設定)を参照してください。
   - **Allowed Hosts**: URLホストにプレースホルダーが含まれる場合、レンダリングされたホスト名がマッチ可能な正確なホスト名またはワイルドカードパターンを入力します。
   - **Precondition**: このHTTPサーバー認証機をクライアント接続に適用するか制御するための[Variform式](../../configuration/configuration.md#variform-expressions)です。式はクライアントの属性（`username`、`clientid`、`listener`など）に対して評価され、結果が文字列 `"true"` の場合のみ認証機が呼び出されます。そうでなければスキップされます。詳細は[認証機の前提条件](./authn.md#authenticator-preconditions)を参照してください。
   - **Headers**（オプション）: HTTPリクエストヘッダー。複数追加可能です。キーと値は[プレースホルダー](./authn.md#authentication-placeholders)を使用できます。
   - **OAuth2 Client Credentials**: トグルをオンにすると、EMQXはアクセストークンを取得し、外部HTTP認証サービスへのリクエストに追加します。詳細は[OAuth2クライアント認証情報の設定](#configure-oauth2-client-credentials)を参照してください。
   - **Enable TLS**: トグルをオンにすると、外部HTTP認証サービスへの接続にTLSを有効化します。この設定はOAuth2トークンエンドポイントのTLS設定とは独立しています。TLS有効化の詳細は[ネットワークとTLS](../../network/overview.md)を参照してください。
   - **Body**: リクエストテンプレート。`POST`リクエストの場合はJSON形式でリクエストボディに送信され、`GET`リクエストの場合はURLのクエリ文字列としてエンコードされます。マッピングのキーと値は[プレースホルダー](./authn.md#authentication-placeholders)を使用可能です。
   - **詳細設定**:
     - **Pool size**（オプション）: `Static`モードでは永続的コネクションプールのサイズを指定します。値は最低 `1` 以上でなければなりません。`Dynamic`モードではリクエスト間で再利用可能な接続数を指定し、`0` に設定すると接続再利用を無効化します。デフォルトは `8` です。
     - **Connect Timeout**（オプション）: EMQXが接続タイムアウトと判断するまでの待機時間を指定します。ミリ秒、秒、分、時間単位が利用可能です。
     - **HTTP Pipelining**（オプション）: 応答を待たずに送信可能な最大HTTPリクエスト数を正の整数で指定します。デフォルトは `100` です。**Hostname Resolution** が `Dynamic` の場合は無効です。
     - **Request Timeout**（オプション）: EMQXがリクエストタイムアウトと判断するまでの待機時間を指定します。ミリ秒、秒、分、時間単位が利用可能です。

5. 設定が完了したら **作成** をクリックします。

<a id="configure-oauth2-client-credentials"></a>

### OAuth2クライアント認証情報の設定

EMQX 6.0.4以降、HTTP認証機はOAuth 2.0クライアントクレデンシャルズグラントをサポートします。OAuth2を有効にすると、EMQXは設定されたトークンエンドポイントからアクセストークンを取得・キャッシュ・自動更新します。外部HTTP認証サービス呼び出し時に、`Authorization: Bearer <access_token>` ヘッダーでトークンを送信し、外部サービスがEMQXを認証できます。

**OAuth2 Client Credentials** をオンにし、以下の設定を行います。

| ダッシュボード設定 | 説明 |
| --- | --- |
| **Token Endpoint** | 必須。アクセストークン取得に使用するOAuth2認可サーバーのエンドポイント。URLはHTTPまたはHTTPSで、ユーザー情報を含んではいけません。 |
| **Client ID** | 必須。アクセストークン取得に使用するOAuth2クライアントID。 |
| **Client Secret** | 必須。アクセストークン取得に使用するOAuth2クライアントシークレット。 |
| **Scope** | オプション。アクセストークンに要求するOAuth2スコープ。 |
| **Token Request Timeout** | トークンエンドポイントへのHTTPリクエストのタイムアウト。デフォルトは `5` 秒です。 |
| **Enable TLS** | トグルをオンにするとトークンエンドポイントへのTLSを有効化します。この設定は外部HTTP認証サービスのTLS設定とは独立しています。 |

EMQXは `application/x-www-form-urlencoded` コンテンツタイプの `POST` リクエストをトークンエンドポイントに送信します。リクエストボディには `grant_type`、`client_id`、`client_secret`、およびオプションの `scope` が含まれます。トークンエンドポイントは `200` レスポンスと共に、`access_token` を含むJSONボディを返す必要があります。`token_type` と `expires_in` も返せます。存在する場合、`token_type` は `Bearer`、`expires_in` は正の整数でなければなりません。例:

```json
{
  "access_token": "eyJhbGciOi...",
  "token_type": "Bearer",
  "expires_in": 3600
}
```

::: warning 重要なお知らせ

- OAuth2有効時にHTTP認証機に `Authorization` ヘッダーを設定しないでください。EMQXは自動生成されるBearer認証ヘッダーと競合するため設定を拒否します。
- トークンエンドポイントは、クライアントIDとクライアントシークレットをリクエストボディのフォームフィールドとして受け入れる必要があります。HTTP Basic認証ヘッダーによるトークンエンドポイント認証はサポートされていません。

:::

## 設定項目による設定

EMQXのHTTP認証機は設定項目でも構成可能です。<!--詳細は[authn-http:post](../../configuration/configuration-manual.html#authn-http:post)および[authn-http:get](../../configuration/configuration-manual.html#authn-http:get)を参照してください。-->

以下はHTTPの `POST` と `GET` リクエストの例です。

:::: tabs type:card

::: tab POSTリクエスト

```hcl
{
    mechanism = password_based
    backend = http

    method = post
    url = "http://127.0.0.1:8080/auth?clientid=${clientid}"
    body {
        username = "${username}"
        password = "${password}"
    }
    headers {
        "Content-Type" = "application/json"
        "X-Request-Source" = "EMQX"
    }
}
```

:::

::: tab GETリクエスト

注: "body" はクエリ文字列に変換されます。

```hcl
{
    mechanism = password_based
    backend = http

    method = get
    url = "http://127.0.0.1:32333/auth"
    body {
        username = "${username}"
        password = "${password}"
    }
    headers {
        "X-Request-Source" = "EMQX"
    }
}
```

:::

::::

### OAuth2クライアント認証情報の設定

EMQX 6.0.4以降、HTTP認証機設定に `oauth2` ブロックを追加してOAuth2クライアント認証情報を有効化できます。`method`、`url`、`body`、`headers` と同じ階層に配置してください。

```hocon
oauth2 {
    enable = true
    grant_type = client_credentials
    token_endpoint = "https://auth.example.com/oauth/token"
    client_id = "emqx-client"
    client_secret = "emqx-client-secret"
    scope = "device.read device.write"
    timeout = 5s
    ssl {
        enable = true
    }
}
```

認可サーバーがスコープを要求しない場合は `scope` を省略してください。リクエスト形式や制限事項は[OAuth2クライアント認証情報の設定](#configure-oauth2-client-credentials)を参照してください。
