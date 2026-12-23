# Client-Info 認証

Client-Info 認証（`cinfo` タイプ）は、クライアントのプロパティや属性をユーザー定義のルールに基づいて検証する軽量な認証機構です。これらのルールは Variform 式を用いてマッチング条件を定義し、条件に合致した場合の認証結果を決定します。例えば、ユーザー名がないクライアントを素早くブロックするには、`str_eq(username, '')` という条件を使い、結果を `deny` に設定します。

## ダッシュボードによる Client-Info 認証の設定

1. EMQX ダッシュボードの左メニューから **アクセス制御** -> **認証** に移動し、**認証** ページを開きます。
2. 右上の **作成** をクリックし、**メカニズム** にて **Client Info** を選択します。Client-Info 認証はバックエンドの選択が不要なため、**次へ** をクリックして **パラメーターの設定** に進みます。
3. 以下の手順に従ってバックエンドを設定します：
   - **前提条件**：この Client Info 認証機構をクライアント接続に適用するかどうかを制御するための [Variform 式](../../configuration/configuration.md#variform-expressions) です。この式はクライアントの属性（`username`、`clientid`、`listener` など）に対して評価されます。式の評価結果が文字列 `"true"` の場合のみ認証機構が呼び出され、それ以外の場合はスキップされます。前提条件の詳細は [認証の前提条件](./authn.md#authentication-preconditions) を参照してください。
   - **チェック** の **追加** をクリックします。
     - **マッチ条件** 入力欄にクライアント情報をマッチングするための Variform 式を入力します。複数の式がある場合は改行してそれぞれ入力してください。すべての式が `true` を返した場合に認証機構は該当する結果を返し、それ以外は現在のチェックをスキップします。式で使用可能な変数は以下の通りです：
       - `username`：ユーザー名
       - `clientid`：クライアントID
       - `client_attrs.*`：クライアント属性
       - `peerhost`：クライアントIP
       - `cert_subject`：TLS証明書のサブジェクト
       - `cert_common_name`：TLS証明書のコモンネーム
     - **結果** のドロップダウンメニューから、マッチ条件が真の場合に返す結果を選択します：
       - `allow`：クライアントの接続を許可します。
       - `ignore`：認証を次の認証機構に委ねます。
       - `deny`：クライアントの接続を拒否します。
4. **作成** をクリックして認証設定を完了します。

## 設定ファイルによる Client-Info 認証の設定例

以下は Client-Info 認証機構の設定例です：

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
      # ユーザー名が空で、クライアントIDが 'v1-' で始まるクライアントを拒否
      {
        # is_match が配列の場合、すべてのチェックが 'true' の場合に 'true' を返す
        is_match = ["str_eq(username, '')", "str_eq(nth(1,tokens(clientid,'-')), 'v1')"]
        result = deny
      }
      # すべてのチェックが 'allow' または 'deny' を返さずに終了した場合は、次の認証機構に進む
    ]
  },
  # ... 他の認証機構 ...
  # ...
  # すべての認証機構が 'allow' または 'deny' を返さずに終了した場合、クライアントは拒否される
]
```

その他のマッチ式の例：

- すべてのクライアントにマッチ：`true`
- TLS証明書のコモンネームがユーザー名と一致するクライアントにマッチ：`str_eq(cert_common_name, username)`
- パスワードが環境変数 `EMQXVAR_SECRET` とクライアントIDを連結したものの `sha1` ハッシュと一致するクライアントにマッチ：`str_eq(password, hash(sha1, concat([clientid, getenv('SECRET')])))`
- 属性 `client_attrs.group` が `g0` でないクライアントにマッチ：`str_neq(client_attrs.group, 'g0')`
- クライアントIDがゾーン名で始まるクライアントにマッチ：`regex_match(clientid, concat(['^', zone, '.+$']))`

## クライアントIDとユーザー名の形式検証

Client-Info 認証器を使って、パスワード検証の前にクライアントIDとユーザー名の形式を制限できます。特に MQTT の厳格モードが無効な場合に有効です。詳細は [セキュリティチェックリスト](../security-checklist.md) を参照してください。

以下の例は、クライアントIDとユーザー名が空でなく、ASCII の英数字（A-Z、a-z）、アンダースコア、ハイフンのみを含むことを要求します。該当する MQTT 認証チェーンの `authentication` 配列の最初の要素としてこの認証器を追加し、直後にパスワード認証器を配置してください。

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

EMQX はチェックを順に評価します：

- 両方のフィールドが正規表現にマッチすると最初のチェックは `ignore` を返し、EMQX はパスワード認証器に処理を続行します。
- どちらかのフィールドが形式チェックに失敗すると、2番目のチェックがマッチして `deny` を返し、EMQX は接続を拒否します。

この例では文字列の絶対終端を示す `\z` を使用しているため、末尾の改行もマッチ失敗となります。HOCON の引用文字列内では `\\z`、ダッシュボードのマッチ条件では `\z` を使用してください。

これらのチェックは Client-Info 実行時のクライアントIDとユーザー名に適用され、認証前に割り当てられたクライアントIDも含みます。後続の認証器でクライアントIDが上書きされる場合は、置き換え後の値も必ず形式要件を満たすようにしてください。詳細は [身元フィールドのソース](./authn.md#身元フィールドのソース) を参照してください。
