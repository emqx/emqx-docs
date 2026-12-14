# REST APIベースの MQTT 5.0 SCRAM 認証

EMQXはREST APIを用いたMQTT 5.0の拡張認証をサポートしており、[Salted Challenge Response Authentication Mechanism (SCRAM)](https://en.wikipedia.org/wiki/Salted_Challenge_Response_Authentication_Mechanism)を実装しています。この認証機構は外部のHTTPサービスからクライアント認証データを取得します。

SCRAMはもともと軽量でシンプルな認証方式ですが、本実装では外部REST APIとの連携により機能を強化しています。これにより、EMQXは様々な外部システムから安全かつ効率的に認証データを取得でき、より複雑な認証シナリオに対応可能です。

::: tip 前提条件

- [EMQXの基本的な認証概念](./authn.md)に関する理解があること。
- SCRAM認証はMQTT 5.0接続でのみサポートされています。
- 本認証機構はRFC 7804の[Salted Challenge Response HTTP Authentication Mechanism](https://datatracker.ietf.org/doc/html/rfc7804)の実装ではありません。

:::

::: warning CONNECTのUsername要件
EMQX 6.2.4以降、クライアントはMQTTの`CONNECT`パケットにおいて、SCRAM交換でデコードされたユーザー名と完全に一致する空でない`Username`を送信する必要があります。アップグレード前にクライアントをこの要件に合わせて設定してください。再認証時も認証されたIDは元の`CONNECT`パケットの`Username`と一致している必要があります。

`Username`が存在しない、空、または認証IDと異なる場合、EMQXは初回接続時に`CONNACK`パケットで`Not authorized`（`0x87`）を返し、再認証時には`DISCONNECT`パケットを返します。失敗の診断には`authentication_failure`ログの`enhanced_auth_username_mismatch`および認証方式を確認してください。
:::

## HTTPリクエストとレスポンス

EMQXは外部サービスにHTTPリクエストを送信します。リクエストテンプレートに`${username}`が含まれる場合、EMQXはSCRAMでデコードされたユーザー名に置き換えます。サービスは該当ユーザーの認証データを返します。

EMQX 6.2.4以降、HTTP SCRAMはHTTPパスワード認証と同様の[URLパス検証ルール](./http.md#urlパスの検証)を適用します。検証に失敗した場合、EMQXはHTTPリクエストを送信せず、認証チェーンの次の認証機構へ進みます。次の認証機構がない場合は認証失敗となります。

### レスポンスフォーマット要件

認証成功のため、HTTPレスポンスは以下の条件を満たす必要があります。

- **Content-Type**: レスポンスは`application/json`でエンコードされていること。
- **認証データ**: `stored_key`、`server_key`、`salt`をすべて16進数で含むこと。
- **スーパーユーザー指標**: `is_superuser`フィールドを使用し、値は`true`または`false`とすること。
- **クライアント属性**: 任意で`client_attrs`フィールドに[クライアント属性](../../../develop/client-attributes/client-attributes.md)を指定可能。キーと値は文字列である必要があります。
- **アクセス制御リスト（ACL）**: 任意で`acl`フィールドにクライアントの権限を定義可能です。詳細は[アクセス制御リスト](./jwt.md#access-control-list-optional)を参照してください。
- **有効期限**: 任意で`expire_at`フィールドにクライアント認証の有効期限（Unixタイムスタンプ秒単位）を設定可能。期限切れ後はクライアントは切断され再認証が必要です。
- **HTTPステータスコード**: HTTPレスポンスは`200 OK`を返す必要があります。`4xx`または`5xx`のステータスコードは`ignore`として扱われ、この認証機構をスキップして認証チェーンが続行されます。

### HTTP レスポンスの例

以下は期待される HTTP レスポンスの構造と内容の例です。

```json
HTTP/1.1 200 OK
Headers: Content-Type: application/json
...
Body:
{
    "stored_key": "008F5E0CC6316BB172F511E93E4756EEA876B5B5125F1CD2FD69A2C30F9A0D73",
    "server_key": "81466E185EC642AFAE1EFA75953735D6C0934D099149AAAB601D59F8F8162580",
    "salt": "6633653634383437393466356532333165656435346432393464366165393137",
    "is_superuser": true, // オプション: true | false、デフォルトは false
    "client_attrs": { // オプション
        "role": "admin",
        "sn": "10c61f1a1f47"
    },
    "expire_at": 1654254601, // オプション
    "acl": // オプション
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

EMQX ダッシュボードから SCRAM 認証機構を設定できます。

1. EMQX ダッシュボードにログインします。

2. 左側のナビゲーションメニューで **アクセス制御** -> **認証** をクリックし、**認証** ページを開きます。

3. 右上の **作成** をクリックします。

4. **Mechanism** に **SCRAM** を、**Backend** に **HTTP Server** を選択します。**次へ** をクリックすると、以下のような **設定** ステップのページに進みます。

   ![authn-scram-http](./assets/authn-scram-restapi.png)

5. バックエンドの設定を行います。

   - **Method**: HTTP リクエストメソッドを選択します（`GET` または `POST`）。

     ::: tip

     `POST` メソッドはパスワードなどの機密情報がサーバーログに露出するのを防ぐため推奨されます。信頼できない環境では HTTPS を使用してください。

     :::

   - **URL**: HTTP サービスの URL を入力します。

   - **Precondition**: [Variform 式](../../configuration/configuration.md#variform-expressions)を用いて、この HTTP Server 認証機構をクライアント接続に適用するか制御します。この式はクライアントの属性（`username`、`clientid`、`listener` など）に対して評価され、結果が文字列 `"true"` の場合のみ認証機構が呼び出されます。それ以外の場合はスキップされます。詳細は[認証の前提条件](./authn.md#authentication-preconditions)を参照してください。

   - **Headers**（オプション）: 追加の HTTP リクエストヘッダーを指定します。

   - **認証設定**:

     - **Password Hash**: パスワードハッシュアルゴリズムを選択します（`sha256` または `sha512`）。
     - **TLS 有効化**: スイッチを切り替えて TLS を有効化します。TLS 有効化の詳細は[外部リソースアクセスの TLS](../../network/overview.md#tls-for-external-resource-access)を参照してください。
     - **Body**: リクエストテンプレートを定義します。`POST` リクエストの場合は JSON 形式でリクエストボディに送信され、`GET` リクエストの場合は URL のクエリ文字列としてエンコードされます。[プレースホルダー](./authn.md#authentication-placeholders)を使ってキーと値をマッピングしてください。

   - **詳細設定**:

     - **コネクションプールサイズ**（オプション）: EMQX ノードから HTTP サーバーへの同時接続数（整数値）を設定します。デフォルトは `8`。
     - **接続タイムアウト**（オプション）: EMQX が接続タイムアウトと判断するまでの待機時間を指定します。単位は `milliseconds`、`second`、`minute`、`hour` がサポートされています。
     - **HTTP パイプライニング**（オプション）: 応答を待たずに送信可能な最大 HTTP リクエスト数を正の整数で指定します。デフォルトは `100`。
     - **リクエストタイムアウト**（オプション）: EMQX がリクエストタイムアウトと判断するまでの待機時間を指定します。単位は `milliseconds`、`second`、`minute`、`hour` がサポートされています。
     - **イテレーションカウント**（オプション）: SCRAM のイテレーション回数を設定します。デフォルトは `4096`。

6. 設定が完了したら **作成** をクリックして設定を確定します。
