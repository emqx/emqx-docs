# Client-Info 認証

Client-Info 認証（`cinfo` タイプ）は、クライアントのプロパティや属性をユーザー定義のルールに基づいて検証する軽量な認証機構です。これらのルールは Variform 式を用いてマッチング条件を定義し、条件に合致した場合の認証結果を決定します。例えば、ユーザー名が空のクライアントを素早くブロックするには、`str_eq(username, '')` という条件を使用し、結果を `deny` に設定します。

## ダッシュボードでの Client-Info 認証の設定

1. EMQX ダッシュボードの左メニューから **アクセス制御** -> **認証** に移動し、**認証** ページを開きます。
2. 右上の **作成** をクリックし、**メカニズム** にて **Client Info** を選択します。Client-Info 認証はバックエンドの選択を必要としないため、**次へ** をクリックして **パラメーターの設定** に進みます。
3. 以下の手順に従ってバックエンドを設定します：
   - **前提条件**：この Client Info 認証器をクライアント接続に適用するかどうかを制御するための [Variform 式](../../configuration/configuration.md#variform-expressions) です。この式はクライアントの属性（`username`、`clientid`、`listener` など）に対して評価されます。式が文字列 `"true"` を返す場合にのみ認証器が呼び出され、それ以外の場合はスキップされます。前提条件の詳細は [認証の前提条件](./authn.md#authentication-preconditions) を参照してください。
   - **チェック** の **追加** をクリックします。
     - **マッチ条件** 入力欄にクライアント情報をマッチングするための Variform 式を入力します。複数の式がある場合は改行してそれぞれ入力してください。すべての式が `true` を返すと認証器は該当する結果を返し、そうでなければ現在のチェックはスキップされます。式で使用可能な変数は以下の通りです：
       - `username`：ユーザー名
       - `clientid`：クライアントID
       - `client_attrs.*`：クライアント属性
       - `peerhost`：クライアントのIPアドレス
       - `cert_subject`：TLS証明書のサブジェクト
       - `cert_common_name`：TLS証明書のコモンネーム
     - **結果** のドロップダウンメニューから、マッチ条件が真の場合に返す結果を選択します：
       - `allow`：クライアントの接続を許可します。
       - `ignore`：認証チェーンの次の認証器に認証を委ねます。
       - `deny`：クライアントの接続を拒否します。
4. **作成** をクリックして認証設定を完了します。

## 設定ファイルでの Client-Info 認証の設定例

以下は Client-Info 認証器の設定例です：

```bash
authentication = [
  {
    mechanism = cinfo
    checks = [
      # ユーザー名が 'super-' で始まるクライアントを許可
      {
        is_match = "regex_match(username, '^super-.+$')"
        result = allow
      },
      # ユーザー名が空でクライアントIDが 'v1-' で始まるクライアントを拒否
      {
        # is_match が配列の場合、すべてのチェックが 'true' のとき 'true' を返す
        is_match = ["str_eq(username, '')", "str_eq(nth(1,tokens(clientid,'-')), 'v1')"]
        result = deny
      }
      # すべてのチェックが 'allow' または 'deny' を返さない場合は次の認証器へ進む
    ]
  },
  # ... 他の認証器 ...
  # ...
  # すべての認証器が 'allow' または 'deny' を返さない場合はクライアントを拒否
]
```

その他のマッチ条件例：

- すべてのクライアントにマッチ：`true`
- TLS証明書のコモンネームがユーザー名と一致するクライアントにマッチ：`str_eq(cert_common_name, username)`
- パスワードが環境変数 `EMQXVAR_SECRET` とクライアントIDを連結し、`sha1` ハッシュした値と一致するクライアントにマッチ：`str_eq(password, hash(sha1, concat([clientid, getenv('SECRET')])))`
- 属性 `client_attrs.group` が `g0` でないクライアントにマッチ：`str_neq(client_attrs.group, 'g0')`
- クライアントIDがゾーン名で始まるクライアントにマッチ：`regex_match(clientid, concat(['^', zone, '.+$']))`

## クライアントIDおよびユーザー名の形式検証

Client-Info 認証器を使用して、パスワード検証前にクライアントIDとユーザー名の形式を制限できます。特に MQTT の厳格モードが無効の場合に有効です。詳細は [セキュリティチェックリスト](../security-checklist.md) を参照してください。

以下の例は、空でないクライアントIDと、ASCII英字（A-Z、a-z）、数字、アンダースコア、ハイフンのみを含むユーザー名を要求します。該当する MQTT 認証チェーンの `authentication` 配列の最初の要素としてこの認証器を追加し、その直後にパスワード認証器を配置してください。

```hocon
{
  mechanism = cinfo
  checks = [
    {
      is_match = [
        "regex_match(clientid, '^[A-Za-z0-9_-]+\\z')",
        "regex_match(username, '^[A-Za-z0-9_-]+\\z')"
      ]
      result = ignore
    },
    {
      is_match = "true"
      result = deny
    }
  ]
}
```

EMQX は順番にチェックを評価します：

- 両方のフィールドが正規表現にマッチすると、最初のチェックは `ignore` を返し、EMQX はパスワード認証器へ進みます。
- いずれかのフィールドが形式チェックに失敗すると、2番目のチェックがマッチして `deny` を返し、EMQX は接続を拒否します。

この例では、`\z` を文字列の絶対終端にアンカーとして使用しているため、末尾の改行もマッチ失敗の原因となります。HOCON のクォート文字列では `\\z` を、ダッシュボードのマッチ条件では `\z` を使用してください。

これらのチェックは Client-Info 認証実行時のクライアントIDとユーザー名に適用され、認証前に割り当てられたクライアントIDも含まれます。後続の認証器でクライアントIDが上書きされる場合は、新しいクライアントIDも形式要件を満たすようにしてください。詳細は [識別フィールドのソース](./authn.md#sources-of-identity-fields) を参照してください。
