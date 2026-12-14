# HTTPサービスの利用

EMQXは、外部HTTPサービスを用いたパスワード認証をサポートしています。有効化すると、クライアントが接続リクエストを開始した際に、EMQXは受け取った情報をもとにHTTPリクエストを構築し、そのクエリ結果に基づいてリクエストの受け入れ可否を判断し、複雑な認証ロジックを実現します。

::: tip 前提条件

[EMQX認証の基本概念](./authn.md)の知識が必要です。

:::

## HTTPリクエストとレスポンス

認証プロセスはHTTP API呼び出しに似ており、EMQXはリクエストクライアントとして「API」が要求する形式でHTTPサービスへリクエストを構築・送信し、HTTPサービスは「クライアント」が要求する形式で結果を返します。

- レスポンスのエンコーディング形式 `content-type` は `application/json` でなければなりません。
- 認証結果はボディ内の `result` で示し、値は `allow`、`deny`、`ignore` のいずれかです。
- スーパーユーザーはボディ内の `is_superuser` で示し、値は `true` または `false` です。
- EMQX v5.7.0以降、オプションの `client_attrs` フィールドで[クライアント属性](../../../develop/client-attributes/client-attributes.md)を設定可能です。キーと値は両方とも文字列である必要があります。
- EMQX v5.8.0以降、レスポンスボディにオプションの `acl` フィールドを設定してクライアントの権限を指定できます。詳細は[アクセス制御リスト（ACL）](./acl.md)を参照してください。
- EMQX v5.8.0以降、レスポンスボディにオプションの `expire_at` フィールドを設定してクライアントの認証有効期限を指定できます。これによりクライアントは切断され、再接続時に再認証が強制されます。値は秒単位のUnixタイムスタンプです。
- HTTPレスポンスのステータスコードは `200` または `204` が望ましく、`4xx/5xx` のステータスコードが返された場合はボディを無視し、結果を `ignore` として認証チェーンを継続します。

レスポンス例：

```js
HTTP/1.1 200 OK
Headers: Content-Type: application/json
...
Body:
{
    "result": "allow", // "allow" | "deny" | "ignore"
    "is_superuser": false, // オプション値: true | false、デフォルトは false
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

::: tip EMQX 4.xの互換性について

EMQX 4.xではHTTPステータスコードのみを使用し、ボディは破棄されます。例えば、`200` は `allow`、`403` は `deny` を意味します。
表現力不足のため、HTTPボディを利用する形に再設計されており、EMQX 5.0とは互換性がありません。

:::

### URLパスの検証

EMQX 6.2.4以降、HTTPリクエストを構築する際にプレースホルダーを置換した後のURLパス全体を検証します。パスに `.` または `..` のセグメント（パーセントエンコードされた形式も含む）が含まれる場合、EMQXはエラーをログに記録し、リクエストを送信しません。

EMQXは `/`、`\` およびそれらのパーセントエンコード形式（`%2F` と `%5C`、大文字小文字区別なし）をセグメント区切りとして扱います。

検証に失敗した場合、EMQXは認証チェーンの次の認証方式に進みます。次の認証方式がなければ認証は失敗します。

アップグレード後も、既存の設定でURLパスにドットセグメントが含まれている場合は読み込み可能です。設定済みのURLからこれらのセグメントを削除してください。`POST`を使用する場合は、可能な限りクライアントから提供された値をリクエストボディに送信してください。

## ダッシュボードでの設定

EMQXダッシュボードを使って関連設定を完了できます。

1. EMQXダッシュボードの左ナビゲーションメニューから **アクセス制御** -> **認証** をクリックします。

2. **認証** ページの右上にある **作成** をクリックします。

3. **メカニズム** に **パスワードベース** を選択し、**バックエンド** に **HTTPサーバー** を選択して **設定** ステップに進みます。

   <img src="./assets/authn-http.png" alt="HTTP" style="zoom:67%;" />

4. 以下の指示に従って認証バックエンドを設定します：

   - **メソッド**：HTTPリクエストメソッドを選択します。選択肢は `get`、`post` です。

     :::tip

     `POST` メソッドの使用を推奨します。`GET` メソッドを使用すると、平文パスワードなどの機密情報がHTTPサーバーログに露出する可能性があります。また、信頼できない環境ではHTTPSの利用を推奨します。

      :::

   - **URL**：HTTPサービスのURLを入力します。URLパスの制限については[URLパスの検証](#urlパスの検証)を参照してください。
   - **前提条件**：[Variform式](../../configuration/configuration.md#variform-expressions)で、HTTPサーバー認証方式をクライアント接続に適用するか制御します。式はクライアントの属性（`username`、`clientid`、`listener`など）に対して評価され、結果が文字列 `"true"` の場合のみ認証方式が呼び出されます。それ以外はスキップされます。詳細は[認証方式の前提条件](./authn.md#authenticator-preconditions)を参照してください。
   - **ヘッダー**（オプション）：HTTPリクエストヘッダーを複数追加できます。キーと値は[プレースホルダー](./authn.md#authentication-placeholders)を利用可能です。
   - **OAuth2クライアント認証情報**：トグルスイッチをオンにすると、EMQXがアクセストークンを取得し、外部HTTP認証サービスへのリクエストに追加します。詳細は[OAuth2クライアント認証情報の設定](#configure-oauth2-client-credentials)を参照してください。
   - **TLSを有効化**：トグルスイッチをオンにすると、外部HTTP認証サービスへの接続にTLSを有効化します。この設定はOAuth2トークンエンドポイントのTLS設定とは独立しています。TLS有効化の詳細は[ネットワークとTLS](../../network/overview.md)を参照してください。
   - **ボディ**：リクエストテンプレート。`POST`リクエストの場合はJSON形式でリクエストボディに送信され、`GET`リクエストの場合はURLのクエリ文字列としてエンコードされます。マッピングのキーと値は[プレースホルダー](./authn.md#authentication-placeholders)を利用可能です。
   - **詳細設定**：
     - **プールサイズ**（オプション）：EMQXノードからHTTPサーバーへの同時接続数を整数で指定します。デフォルトは `8` です。

     - **接続タイムアウト**（オプション）：EMQXが接続タイムアウトと判断するまでの待機時間を指定します。単位はミリ秒、秒、分、時間が利用可能です。

     - **HTTPパイプライニング**（オプション）：レスポンスを待たずに送信可能な最大HTTPリクエスト数を正の整数で指定します。デフォルトは `100` です。

     - **リクエストタイムアウト**（オプション）：EMQXがリクエストタイムアウトと判断するまでの待機時間を指定します。単位はミリ秒、秒、分、時間が利用可能です。

5. 設定が完了したら **作成** をクリックします。

### OAuth2クライアント認証情報の設定

EMQX 6.0.4以降、HTTP認証器はOAuth 2.0クライアントクレデンシャルズグラントをサポートします。OAuth2を有効にすると、EMQXは設定されたトークンエンドポイントからアクセストークンを取得・キャッシュし、自動で更新します。EMQXが外部HTTP認証サービスを呼び出す際、`Authorization: Bearer <access_token>` ヘッダーにトークンを付与し、外部サービスはこれによりEMQXを認証できます。

**OAuth2クライアント認証情報**をオンにし、以下の設定を行います：

| ダッシュボード設定 | 説明 |
| --- | --- |
| **トークンエンドポイント** | 必須。アクセストークンを要求するOAuth2認可サーバーのエンドポイント。URLはHTTPまたはHTTPSで、ユーザー情報を含んではいけません。 |
| **クライアントID** | 必須。アクセストークンを要求するOAuth2クライアントID。 |
| **クライアントシークレット** | 必須。アクセストークンを要求するOAuth2クライアントシークレット。 |
| **スコープ** | オプション。アクセストークンに要求するOAuth2スコープ。 |
| **トークンリクエストタイムアウト** | トークンエンドポイントへのHTTPリクエストのタイムアウト。デフォルトは `5` 秒です。 |
| **TLSを有効化** | トークンエンドポイントへのTLSを有効にするスイッチ。外部HTTP認証サービスのTLS設定とは独立しています。 |

EMQXは `application/x-www-form-urlencoded` コンテンツタイプの `POST` リクエストをトークンエンドポイントに送信します。リクエストボディには `grant_type`、`client_id`、`client_secret`、およびオプションの `scope` が含まれます。トークンエンドポイントは `200` レスポンスでJSONボディ内に `access_token` を返す必要があります。`token_type` と `expires_in` も返すことができます。存在する場合、`token_type` は `Bearer`、`expires_in` は正の整数でなければなりません。例：

```json
{
  "access_token": "eyJhbGciOi...",
  "token_type": "Bearer",
  "expires_in": 3600
}
```

::: warning 重要な注意点

- OAuth2を有効にしている場合、HTTP認証器に `Authorization` ヘッダーを設定しないでください。EMQXは自動生成されるBearer認証ヘッダーと競合するため、設定を拒否します。
- トークンエンドポイントはクライアントIDとクライアントシークレットをリクエストボディのフォームフィールドとして受け入れる必要があります。HTTP Basic認証の `Authorization` ヘッダーによる認証はサポートされていません。

:::

## 設定項目による設定

EMQXの設定項目を用いてHTTP認証器を設定できます。<!--詳細は[authn-http:post](../../configuration/configuration-manual.html#authn-http:post)および[authn-http:get](../../configuration/configuration-manual.html#authn-http:get)を参照してください。-->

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

EMQX 6.0.4以降、HTTP認証方式の設定に `oauth2` ブロックを追加することでOAuth2クライアント認証情報を有効化できます。`method`、`url`、`body`、`headers` と同じ階層に配置してください：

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

認可サーバーがスコープを要求しない場合は `scope` を省略してください。リクエスト形式や制約については[OAuth2クライアント認証情報の設定](#configure-oauth2-client-credentials)を参照してください。
