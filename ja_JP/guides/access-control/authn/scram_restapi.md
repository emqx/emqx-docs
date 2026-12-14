# REST APIベースのMQTT 5.0 SCRAM認証

EMQXはREST APIを利用したMQTT 5.0の拡張認証をサポートしており、[Salted Challenge Response Authentication Mechanism (SCRAM)](https://en.wikipedia.org/wiki/Salted_Challenge_Response_Authentication_Mechanism)を実装しています。この認証機構は外部のHTTPサービスからクライアント認証データを取得します。

SCRAM自体は軽量かつシンプルな認証方式ですが、本実装では外部REST APIとの連携により機能を拡張しています。これにより、EMQXは様々な外部システムから安全かつ効率的に認証データを取得でき、より複雑な認証シナリオに対応可能です。

::: tip 前提条件

- [EMQXの基本的な認証概念](./authn.md)に習熟していること。
- SCRAM認証はMQTT 5.0接続のみサポートされています。
- 本認証機構はRFC 7804の実装ではありません：[Salted Challenge Response HTTP Authentication Mechanism](https://datatracker.ietf.org/doc/html/rfc7804)。

:::

::: warning CONNECTのUsername要件
EMQX 6.2.4以降、クライアントはMQTTの`CONNECT`パケットにおいて、SCRAM交換でデコードされたユーザー名と完全に一致する空でない`Username`を送信する必要があります。アップグレード前にクライアント設定を調整してください。再認証時も認証済みのIDは元の`CONNECT`パケットの`Username`と一致している必要があります。

`Username`が欠落、空、または認証済みIDと異なる場合、EMQXは初回接続時に`CONNACK`パケットで`Not authorized`（`0x87`）を返し、再認証時には`DISCONNECT`パケットで返します。失敗の診断には`authentication_failure`ログの`enhanced_auth_username_mismatch`および認証方式を確認してください。
:::

## HTTPリクエストとレスポンス

EMQXは外部サービスにHTTPリクエストを送信します。リクエストテンプレートに`${username}`が含まれる場合、EMQXはSCRAMでデコードされたユーザー名に置換します。サービスはそのユーザーの認証データを返します。

EMQX 6.2.4以降、HTTP SCRAMはHTTPパスワード認証と同様の[URLパス検証ルール](./http.md#url-path-validation)を適用します。検証に失敗すると、EMQXはHTTPリクエストを送信せず、認証チェーンの次の認証機構に進みます。次の認証機構がなければ認証は失敗します。

### レスポンス形式の要件

認証成功のため、HTTPレスポンスは以下の条件を満たす必要があります。

- **Content-Type**: レスポンスは`application/json`でエンコードされていること。
- **認証データ**: `stored_key`、`server_key`、`salt`を含み、すべて16進数でエンコードされていること。
- **スーパーユーザー指標**: `is_superuser`フィールドを使用し、値は`true`または`false`。
- **クライアント属性**: 任意で`client_attrs`フィールドに[クライアント属性](../../../develop/client-attributes/client-attributes.md)を指定可能。キーと値は文字列であること。
- **アクセス制御リスト（ACL）**: 任意で`acl`フィールドにクライアントの権限を定義可能。詳細は[アクセス制御リスト](./jwt.md#access-control-list-optional)を参照してください。
- **有効期限**: 任意で`expire_at`フィールドを設定可能。クライアントの認証有効期限をUnixタイムスタンプ（秒）で指定し、期限切れ後は切断して再認証が必要です。
- **HTTPステータスコード**: HTTPレスポンスは`200 OK`で返す必要があります。`4xx`または`5xx`のステータスは`ignore`と解釈され、この認証機構をスキップして認証チェーンを継続します。

### HTTPレスポンス例

以下は期待されるHTTPレスポンスの構造と内容の例です。

```json
HTTP/1.1 200 OK
Headers: Content-Type: application/json
...
Body:
{
    "stored_key": "008F5E0CC6316BB172F511E93E4756EEA876B5B5125F1CD2FD69A2C30F9A0D73",
    "server_key": "81466E185EC642AFAE1EFA75953735D6C0934D099149AAAB601D59F8F8162580",
    "salt": "6633653634383437393466356532333165656435346432393464366165393137",
    "is_superuser": true, // 値の選択肢: true | false、デフォルト: false
    "client_attrs": { // 任意
        "role": "admin",
        "sn": "10c61f1a1f47"
    },
    "expire_at": 1654254601, // 任意
    "acl": // 任意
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

## ダッシュボードでの認証機構設定

EMQXダッシュボードからSCRAM認証機構を設定できます。

1. EMQXダッシュボードにログインします。

2. 左側ナビゲーションメニューで **アクセス制御** -> **認証** をクリックし、**認証**ページを開きます。

3. 右上の **作成** をクリックします。

4. **Mechanism** で **SCRAM** を選択し、**Backend** で **HTTP Server** を選択します。**次へ**をクリックすると、以下のような**設定**ステップのページに進みます。

   ![authn-scram-http](./assets/authn-scram-restapi.png)

5. バックエンドの設定を以下のように行います。

   - **Method**: HTTPリクエストメソッドを選択（`GET`または`POST`）。

     ::: tip

     `POST`メソッドはパスワードなどの機密情報がサーバーログに露出しにくいため推奨されます。信頼できない環境ではHTTPSを利用してください。

     :::

   - **URL**: HTTPサービスのURLを入力します。

   - **Precondition**: [Variform式](../../configuration/configuration.md#variform-expressions)で、このHTTP Server認証機構をクライアント接続に適用するか制御します。式は`username`、`clientid`、`listener`などクライアント属性に対して評価され、結果が文字列の`"true"`の場合のみ認証機構が呼び出されます。詳細は[認証の前提条件](./authn.md#authentication-preconditions)を参照してください。

   - **Headers**（任意）: 追加のHTTPリクエストヘッダーを指定します。

   - **認証設定**:

     - **Password Hash**: パスワードハッシュアルゴリズムを選択（`sha256`または`sha512`）。
     - **Enable TLS**: スイッチを切り替えてTLSを有効化します。TLS有効化の詳細は[外部リソースアクセスのTLS](../../network/overview.md#tls-for-external-resource-access)を参照してください。
     - **Body**: リクエストテンプレートを定義します。`POST`リクエストの場合はJSONボディとして送信され、`GET`リクエストの場合はURLのクエリ文字列としてエンコードされます。[プレースホルダー](./authn.md#authentication-placeholders)を使ってキーと値をマッピングしてください。

   - **詳細設定**:

     - **Connection Pool size**（任意）: EMQXノードからHTTPサーバーへの同時接続数（整数値）を設定します。デフォルトは`8`です。
     - **Connect Timeout**（任意）: EMQXが接続タイムアウトとみなすまでの待機時間を指定します。単位は`milliseconds`、`second`、`minute`、`hour`が利用可能です。
     - **HTTP Pipelining**（任意）: 応答を待たずに送信可能な最大HTTPリクエスト数を正の整数で指定します。デフォルトは`100`です。
     - **Request Timeout**（任意）: EMQXがリクエストタイムアウトとみなすまでの待機時間を指定します。単位は`milliseconds`、`second`、`minute`、`hour`が利用可能です。
     - **Iteration Count**（任意）: SCRAMのイテレーション回数を設定します。デフォルトは`4096`です。

6. 設定が完了したら、**作成**をクリックして設定を確定します。
