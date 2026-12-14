# HTTPサービスの利用

EMQXは、パスワード認証に外部HTTPサービスを利用することをサポートしています。有効化すると、クライアントが接続リクエストを開始した際に、EMQXは受け取った情報をもとにHTTPリクエストを構築し、クエリ結果に基づいてリクエストの受け入れ可否を判断し、複雑な認証ロジックを実現します。

::: tip 前提条件

[EMQX認証の基本概念](./authn.md)の知識が必要です。

:::

## HTTPリクエストとレスポンス

認証プロセスはHTTP API呼び出しに似ており、EMQXはリクエストクライアントとして「API」が要求する形式でHTTPサービスへリクエストを構築・送信し、HTTPサービスは「クライアント」が要求する形式で結果を返します。

- レスポンスのエンコード形式 `content-type` は `application/json` でなければなりません。
- 認証結果はボディ内の `result` で示し、値は `allow`、`deny`、`ignore` のいずれかです。
- スーパーユーザーはボディ内の `is_superuser` で示し、値は `true` または `false` です。
- EMQX v5.7.0以降、オプションの `client_attrs` フィールドで[クライアント属性](../../../develop/client-attributes/client-attributes.md)を設定可能です。キーと値は文字列でなければなりません。
- EMQX v5.8.0以降、レスポンスボディにオプションの `acl` フィールドを設定し、クライアントの権限を指定可能です。詳細は[アクセスコントロールリスト（ACL）](./acl.md)を参照してください。
- EMQX v5.8.0以降、レスポンスボディにオプションの `expire_at` フィールドを設定し、クライアントの認証有効期限を指定可能です。これにより、クライアントは切断され再接続時に再認証が強制されます。値は秒単位のUnixタイムスタンプです。
- HTTPレスポンスのステータスコードは `200` または `204` であるべきです。`4xx/5xx` のステータスコードが返された場合、ボディは無視され、結果は `ignore` と判断され認証チェーンは継続されます。

レスポンス例：

```js
HTTP/1.1 200 OK
Headers: Content-Type: application/json
...
Body:
{
    "result": "allow", // "allow" | "deny" | "ignore"
    "is_superuser": false, // オプション値: true | false, デフォルト: false
    "client_attrs": { // オプション (v5.7.0以降)
        "role": "admin",
        "sn": "10c61f1a1f47"
    }
    "expire_at": 1654254601, // オプション (v5.8.0以降)
    "acl": // オプション (v5.8.0以降)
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

::: tip EMQX 4.xとの互換性について

EMQX 4.xではHTTPステータスコードのみが利用され、ボディは破棄されます。例えば、`200` が `allow`、`403` が `deny` を意味します。
表現力不足のため、HTTPボディを利用する形に再設計されており、EMQX 5.0とは互換性がありません。

:::

### URLパスの検証

EMQX 6.2.4以降、HTTPリクエストを構築する際にプレースホルダーを置換した後のURLパス全体を検証します。パスに `.` または `..` のセグメント（パーセントエンコードされた形式も含む）が含まれる場合、EMQXはエラーをログに記録し、リクエストを送信しません。

EMQXは `/`、`\` およびそれらのパーセントエンコード形式（`%2F` と `%5C`、大文字小文字区別なし）をセグメント区切り文字として扱います。

検証に失敗した場合、EMQXは認証チェーンの次の認証器に処理を移します。次の認証器がなければ認証は失敗します。

アップグレード後も、URLパスにドットセグメントを含む既存の設定は読み込めますが、設定済みURLからこれらのセグメントを削除してください。`POST`を使用する場合は、可能な限りクライアントからの値をリクエストボディで送信してください。

## ダッシュボードでの設定

EMQXダッシュボードを使って関連設定を完了できます。

1. EMQXダッシュボードの左ナビゲーションメニューで **アクセスコントロール** -> **認証** をクリックします。

2. **認証** ページで右上の **作成** をクリックします。

3. **メカニズム** に **パスワードベース** を選択し、**バックエンド** に **HTTPサーバー** を選んで **設定** ステップに進みます。

   <img src="./assets/authn-http.png" alt="HTTP" style="zoom:67%;" />

4. 以下の指示に従い認証バックエンドを設定します：

   - **メソッド**：HTTPリクエストメソッドを選択します。選択肢は `get`、`post` です。

     :::tip

     `POST` メソッドの使用を推奨します。`GET` メソッドを使用すると、平文パスワードなどの機密情報がHTTPサーバーログに露出する可能性があります。また、信頼できない環境ではHTTPSを利用してください。

     :::

   - **URL**：HTTPサービスのURLを入力します。URLパスの制限は[URLパスの検証](#urlパスの検証)を参照してください。
   - **前提条件**：[Variform式](../../configuration/configuration.md#variform-expressions)で、このHTTPサーバー認証器をクライアント接続に適用するか制御します。式はクライアントの属性（`username`、`clientid`、`listener`など）に対して評価され、文字列 `"true"` を返した場合のみ認証器が呼び出されます。詳細は[認証器の前提条件](./authn.md#authenticator-preconditions)を参照してください。
   - **ヘッダー**（任意）：HTTPリクエストヘッダー。複数追加可能です。キーと値は[プレースホルダー](./authn.md#authentication-placeholders)を利用できます。
   - **OAuth2クライアント認証情報**：トグルをオンにすると、EMQXはアクセストークンを取得し、外部HTTP認証サービスへのリクエストに追加します。詳細は[OAuth2クライアント認証情報の設定](#configure-oauth2-client-credentials)を参照してください。
   - **TLSを有効化**：トグルをオンにすると、外部HTTP認証サービスへの接続でTLSを有効にします。この設定はOAuth2トークンエンドポイントのTLS設定とは独立しています。TLS有効化の詳細は[ネットワークとTLS](../../network/overview.md)を参照してください。
   - **ボディ**：リクエストテンプレート。`POST` リクエストの場合はJSON形式でリクエストボディに送信され、`GET` リクエストの場合はURLのクエリ文字列にエンコードされます。マッピングのキーと値は[プレースホルダー](./authn.md#authentication-placeholders)を利用可能です。
   - **詳細設定**：
     - **プールサイズ**（任意）：EMQXノードからHTTPサーバーへの同時接続数を整数値で指定します。デフォルトは `8` です。
     - **接続タイムアウト**（任意）：EMQXが接続タイムアウトと判断するまでの待機時間を指定します。単位はミリ秒、秒、分、時間が利用可能です。
     - **HTTPパイプライニング**（任意）：レスポンスを待たずに送信可能なHTTPリクエストの最大数を正の整数で指定します。デフォルトは `100` です。
     - **リクエストタイムアウト**（任意）：EMQXがリクエストタイムアウトと判断するまでの待機時間を指定します。単位はミリ秒、秒、分、時間が利用可能です。

5. 設定が完了したら **作成** をクリックします。

### OAuth2クライアント認証情報の設定

EMQX 6.0.4以降、HTTP認証器はOAuth 2.0クライアントクレデンシャルズグラントをサポートします。OAuth2を有効にすると、EMQXは設定されたトークンエンドポイントからアクセストークンを取得・キャッシュ・自動更新します。外部HTTP認証サービス呼び出し時に、`Authorization: Bearer <access_token>` ヘッダーでトークンを送信し、外部サービス側でEMQXの認証が可能です。

**OAuth2クライアント認証情報**をオンにし、以下の設定を行います：

| ダッシュボード設定 | 説明 |
| --- | --- |
| **トークンエンドポイント** | 必須。アクセストークン取得に使用するOAuth2認可サーバーのエンドポイント。URLはHTTPまたはHTTPSで、ユーザー情報を含んではいけません。 |
| **クライアントID** | 必須。アクセストークン取得に使用するOAuth2クライアントID。 |
| **クライアントシークレット** | 必須。アクセストークン取得に使用するOAuth2クライアントシークレット。 |
| **スコープ** | 任意。アクセストークンに要求するOAuth2スコープ。 |
| **トークンリクエストタイムアウト** | トークンエンドポイントへのHTTPリクエストのタイムアウト。デフォルトは `5` 秒です。 |
| **TLSを有効化** | トグルをオンにするとトークンエンドポイントへのTLSを有効にします。この設定は外部HTTP認証サービスのTLS設定とは独立しています。 |

EMQXは `application/x-www-form-urlencoded` コンテンツタイプで `POST` リクエストをトークンエンドポイントに送信します。リクエストボディには `grant_type`、`client_id`、`client_secret`、および任意の `scope` が含まれます。トークンエンドポイントは `200` レスポンスでJSONボディに `access_token` を返す必要があります。`token_type` と `expires_in` も返すことができます。存在する場合、`token_type` は `Bearer`、`expires_in` は正の整数でなければなりません。例：

```json
{
  "access_token": "eyJhbGciOi...",
  "token_type": "Bearer",
  "expires_in": 3600
}
```

::: warning 重要な注意点

- OAuth2を有効にした場合、HTTP認証器の設定で `Authorization` ヘッダーを設定しないでください。EMQXは自動生成されるBearer認証ヘッダーと競合するため設定を拒否します。
- トークンエンドポイントは、クライアントIDとクライアントシークレットをリクエストボディのフォームフィールドとして受け入れる必要があります。HTTP Basic認証ヘッダーによる認証はサポートされていません。

:::

## 設定項目による設定

EMQXのHTTP認証器は設定項目でも構成可能です。<!--詳細は[authn-http:post](../../configuration/configuration-manual.html#authn-http:post)および[authn-http:get](../../configuration/configuration-manual.html#authn-http:get)を参照してください。-->

以下はHTTPの `POST` と `GET` リクエストの例です：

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

注：「body」はクエリ文字列に変換されます。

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

EMQX 6.0.4以降、HTTP認証器設定に `oauth2` ブロックを追加することでOAuth2クライアント認証情報を有効化できます。`method`、`url`、`body`、`headers` と同じ階層に配置してください：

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

認可サーバーがスコープを要求しない場合、`scope` は省略可能です。リクエスト形式や制限については[OAuth2クライアント認証情報の設定](#configure-oauth2-client-credentials)を参照してください。
