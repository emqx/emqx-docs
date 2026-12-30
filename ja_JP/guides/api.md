# REST API

EMQXはOpenAPI 3.0仕様に準拠したHTTP管理APIを公開しています。

このページは、EMQXのREST APIを通じて統合や自動化を行う開発者および運用者を対象としています。

EMQXはREST APIを探索・操作するための複数の方法を提供しています。EMQX起動後、以下のAPI仕様エンドポイントが利用可能です：

| エンドポイント | フォーマット | 説明 |
| --- | --- | --- |
| `/api-spec.html` | HTML | 人間が読みやすいドリルダウン形式のAPIリファレンスページ。 |
| `/api-spec.md` | Markdown | Markdown形式のAPIリファレンス。AIエージェントや自動化ツールに適しています。 |
| `/api-spec.json` | JSON | JSON形式のOpenAPI 3.0仕様。スクリプトやプログラムツール向け。 |
| `/api-spec/:tag[/:name]` | JSON | APIタグに絞ったOpenAPI 3.0仕様。リクエストまたはレスポンススキーマ名でさらに絞り込み可能。 |
| `/api-docs/swagger.json` | JSON | 外部Swagger UI展開や互換ツール向けの完全なOpenAPI 3.0仕様。 |

上記のすべてのエンドポイントは、ダッシュボード設定で`swagger_support`が`true`（デフォルト）に設定されている必要があります。`false`に設定すると、すべてのAPIドキュメントエンドポイントが無効になります。詳細は[ダッシュボード設定](configuration/dashboard.md)を参照してください。

EMQX 6.3.0以降、EMQXはSwagger UIをバンドルしなくなりました。後方互換のため、`/api-docs`または`/api-docs/index.html`へのリクエストはHTTP 308を返し、`/api-spec.html`へリダイレクトします。リダイレクト先のエンドポイントは認証不要ですが、リダイレクト後の`/api-spec.html`は認証が必要です。`/api-docs/index.html`および`/api-docs/swagger.json`を除き、以前Swagger UIアセットを提供していた他の`/api-docs/*`サブパスはHTTP 404を返します。

このセクションでは、EMQX REST APIの利用方法を紹介します。

::: tip
EMQX 6.3.0以降、[feature gates](../get-started/deploy/feature-gates.md)により起動時にオプション機能を無効化できます。無効化された機能が提供するREST APIパスはアクセス可能なAPIエンドポイントとして読み込まれません。`dashboard`機能が有効な場合、`GET /api/v5/features`で解決済みの機能セットを確認できます。
:::

## API仕様エンドポイントへのアクセス

EMQX 6.3.0以降、上記のAPI仕様エンドポイントから仕様内容を取得するには認証が必要です。

### プログラムによるアクセス

APIリクエストは、APIキーとシークレットキーを用いたBasic認証またはベアラートークンで認証してください。詳細は[認証](#authentication)を参照してください。

API仕様へのアクセスは読み取り専用であり、APIキーのロールやスコープに依存しません。

`/api-spec.md`、`/api-spec.json`、`/api-spec/:tag[/:name]`、`/api-docs/swagger.json`に対し認証情報が欠落または無効なリクエストはHTTP `401`を返します。

レスポンスボディは要求されたフォーマットですが、要求されたAPI仕様内容の代わりに最小限のAPI仕様を含みます。この最小仕様はサポートされる認証方式を記述し、以下の公開認証・ステータスエンドポイントをリストします：

- `POST /api/v5/login/challenge`および`POST /api/v5/login/verify`（SCRAMログイン用）
- `POST /api/v5/login`（レガシーパスワードログイン用。`dashboard.password_login`が`both`に設定されている場合のみ受け付け）
- `GET /api/v5/status`（ブローカー稼働確認用）

### ブラウザアクセス

ブラウザからは`/api-spec.html`を開いてください。EMQXは有効な`emqx_auth`セッションCookieを受け入れます。認証されていないリクエストはHTTP `401`を返し、完全なAPI Spec Explorerの代わりにEMQXサインインページを表示します。ブラウザのネイティブBasic認証ダイアログは表示されません。

EMQX 6.3.1以降、サインインページはデフォルトでSCRAM-SHA-256を使用します。HTTPSまたは安全なブラウザコンテキスト経由でページを開いてください。TLSはリバースプロキシやロードバランサーで終端可能であり、EMQXダッシュボードリスナー自体がHTTPSを使用する必要はありません。

ダッシュボードのユーザー名とパスワードでサインインすると、EMQXは`emqx_auth`セッションCookieを作成し、完全なエクスプローラーを読み込みます。サインアウトするとセッションCookieはクリアされます。

## ベーシックパス

EMQXのREST APIはバージョン管理されており、EMQX 5.0.0以降のすべてのAPIパスは`/api/v5`で始まります。

## HTTPヘッダー

ほとんどのAPIリクエストでは`Accept`ヘッダーに`application/json`を設定する必要があります。そうするとレスポンスはJSON形式で返されます（特に指定がない限り）。

## HTTPレスポンスステータスコード

EMQXは[HTTPレスポンスステータスコード](https://developer.mozilla.org/en-US/docs/Web/HTTP/Status)標準に準拠しています。主なステータスコードは以下の通りです：

| コード | 説明 |
| ----- | ------------------------------------------------------------ |
| 200   | リクエスト成功。返却されるJSONデータに詳細情報が含まれます。 |
| 201   | 作成成功。新規オブジェクトがボディに返されます。 |
| 204   | リクエスト成功。通常は削除や更新操作で使用され、返却ボディは空です。 |
| 400   | 不正なリクエスト。リクエストボディやパラメータのエラー。 |
| 401   | 認証失敗。認証情報が欠落、無効、または期限切れ。 |
| 403   | 禁止。オブジェクトが使用中または依存関係がある可能性があります。 |
| 404   | 見つかりません。ボディの`message`フィールドで理由を確認可能。 |
| 409   | コンフリクト。オブジェクトが既に存在するか、数の上限を超過。 |
| 500   | サーバ内部エラー。ボディやログで原因を確認してください。 |

## 認証

EMQXのREST APIは主に2つの認証方法をサポートしています：APIキーを用いたBasic認証とベアラートークン認証です。

### APIキーを用いたBasic認証

この方法では、APIキーとシークレットキーをユーザー名とパスワードとして使用し、APIリクエストを認証します。EMQXのREST APIは[HTTP Basic認証](https://developer.mozilla.org/en-US/docs/Web/HTTP/Authentication#the_general_http_authentication_framework)に準拠しています。EMQX REST APIを利用する前にAPIキーを作成する必要があります。詳細は[APIキー管理](#api-key-management)を参照してください。

::: tip 注意

EMQX 5.0.0以降、ダッシュボードのユーザー名とパスワードはREST APIリクエストのBasic認証資格情報として直接使用できません。ローカルダッシュボードユーザー資格情報で認証するには、ダッシュボードのログインフローを使って短命のベアラートークンを取得してください。長時間のプログラムアクセスにはAPIキーを使用してください。

:::

ダッシュボードのログイン、SSOコールバック、APIキー自己管理エンドポイント（例：`/api_key`）は、キーの`scopes`設定に関わらずAPIキー認証を受け付けません。これはスコープモデルとは無関係のダッシュボードのセキュリティ境界です。

#### APIキーで認証する

APIキーとシークレットキーを入手したら、APIキーをユーザー名、シークレットキーをパスワードとしてBasic認証に使用してください。

各言語の例：

:::: tabs type:card
:::tab cURL

```bash
curl -X GET http://localhost:18083/api/v5/nodes \
     -u 4f33d24d7b8e448d:gwtbmFJZrnzUu8mPK1BxUkBA66PygETiDEegkf1q8dD \
     -H "Content-Type: application/json"
```

:::
::: tab Java

```java
import okhttp3.*;

import java.io.IOException;

public class EMQXNodesAPIExample {
    public static void main(String[] args) {
        try {
            String username = "4f33d24d7b8e448d";
            String password = "gwtbmFJZrnzUu8mPK1BxUkBA66PygETiDEegkf1q8dD";

            OkHttpClient client = new OkHttpClient();

            Request request = new Request.Builder()
                    .url("http://localhost:18083/api/v5/nodes")
                    .header("Content-Type", "application/json")
                    .header("Authorization", Credentials.basic(username, password))
                    .build();

            Response response = client.newCall(request).execute();
            System.out.println(response.body().string());
        } catch (IOException e) {
            e.printStackTrace();
        }
    }
}

```

:::
::: tab Python

```python
import urllib.request
import json
import base64

username = '4f33d24d7b8e448d'
password = 'gwtbmFJZrnzUu8mPK1BxUkBA66PygETiDEegkf1q8dD'

url = 'http://localhost:18083/api/v5/nodes'

req = urllib.request.Request(url)
req.add_header('Content-Type', 'application/json')

auth_header = "Basic " + base64.b64encode((username + ":" + password).encode()).decode()
req.add_header('Authorization', auth_header)

with urllib.request.urlopen(req) as response:
    data = json.loads(response.read().decode())

print(data)

```

:::
::: tab Go

```go
package main

import (
    "fmt"
    "net/http"
    "bytes"
    "encoding/json"
)

func main() {
    username := "4f33d24d7b8e448d"
    password := "gwtbmFJZrnzUu8mPK1BxUkBA66PygETiDEegkf1q8dD"

    url := "http://localhost:18083/api/v5/nodes"

    req, err := http.NewRequest("GET", url, nil)
    if err != nil {
        panic(err)
    }
    req.SetBasicAuth(username, password)
    req.Header.Set("Content-Type", "application/json")

    client := &http.Client{}
    resp, err := client.Do(req)
    if err != nil {
        panic(err)
    }
    defer resp.Body.Close()

    buf := new(bytes.Buffer)
    _, err = buf.ReadFrom(resp.Body)
    if err != nil {
        panic(err)
    }

    var data interface{}
    json.Unmarshal(buf.Bytes(), &data)
    fmt.Println(data)
}

```

:::
::: tab JavaScript

```js
const axios = require('axios')

const username = '4f33d24d7b8e448d'
const password = 'gwtbmFJZrnzUu8mPK1BxUkBA66PygETiDEegkf1q8dD'

axios
  .get('http://localhost:18083/api/v5/nodes', {
    auth: {
      username: username,
      password: password,
    },
    headers: {
      'Content-Type': 'application/json',
    },
  })
  .then((response) => {
    console.log(response.data)
  })
  .catch((error) => {
    console.log(error)
  })
```

:::
::::

### ベアラートークン認証

クライアントのEMQXへのアクセス方法に応じて認証方式を選択してください：

- 長時間稼働するサービスや無人の自動化には、ダッシュボードのログイントークンは期限切れになるためAPIキーを使用してください。
- EMQX 6.3.1以降、ローカルダッシュボードユーザー資格情報でSCRAM-SHA-256チャレンジレスポンス認証を使い、短命のベアラートークンを取得してください。

#### SCRAM-SHA-256でベアラートークンを取得する

パスワードをHTTPリクエストボディに送信せずにSCRAMでベアラートークンを取得する手順：

1. 20〜128文字のパディングなしBase64URL文字列からなるランダムなクライアントノンスを生成します。
2. ユーザー名とクライアントノンスを`POST /api/v5/login/challenge`に送信します。
3. 返されたサーバノンスをクライアントノンスに連結し、結合ノンスを作成します。
4. RFC 7677 SCRAM-SHA-256メッセージを以下のように構築します。`username`と`client_nonce`はチャレンジリクエストで保持し、`server_nonce`、`salt`、`iterations`はチャレンジレスポンスで受け取ります：

   ```text
   client-first-message-bare = n=<escaped_username>,r=<client_nonce>
   server-first-message = r=<combined_nonce>,s=<salt>,i=<iterations>
   client-final-message-without-proof = c=biws,r=<combined_nonce>
   auth-message = <client-first-message-bare>,<server-first-message>,<client-final-message-without-proof>
   ```

   ユーザー名はRFC 5802に従い、まず`=`を`=3D`に、次に`,`を`=2C`に置換してエスケープします。`server-first-message`の`salt`はチャレンジエンドポイントから返されたBase64エンコード済み値を使用します。
5. クライアント証明と期待されるサーバ署名を以下のように計算します。`HMAC-SHA-256(key, message)`はキーとメッセージの順で引数を取ります。`UTF8(value)`は文字列をUTF-8バイト列にエンコードし、`Base64Decode(value)`はBase64文字列をデコードし、`XOR`はバイト単位の排他的論理和を表します。

   ```text
   salted-password = PBKDF2-HMAC-SHA-256(UTF8(password), Base64Decode(salt), iterations, 32 bytes)
   client-key = HMAC-SHA-256(salted-password, "Client Key")
   stored-key = SHA-256(client-key)
   client-signature = HMAC-SHA-256(stored-key, UTF8(auth-message))
   client-proof = client-key XOR client-signature
   server-key = HMAC-SHA-256(salted-password, "Server Key")
   expected-server-signature = HMAC-SHA-256(server-key, UTF8(auth-message))
   ```

   `client-proof`をBase64エンコードし、チャレンジIDと結合ノンスと共に`POST /api/v5/login/verify`の`client_proof`フィールドに送信します。多要素認証が有効な場合は`mfa_token`も含めます。
6. レスポンスの`server_signature`をBase64デコードし、`expected-server-signature`と比較してから`token`フィールドのベアラートークンを使用してください。

チャレンジには有効期限があります。`POST /api/v5/login/verify`への正しいリクエストは認証の成否に関わらずチャレンジを消費します（`BAD_MFA_TOKEN`の場合も含む）。Base64エンコード不正やデコード長不正な`client_proof`、結合ノンス形式不正などの事前検証で拒否されたリクエストはチャレンジを消費せず再試行可能です。消費済みチャレンジが失敗した場合は新たにチャレンジを取得し、クライアント証明を再計算してください。

リクエスト・レスポンススキーマは[API仕様のdashboardセクション](#access-api-specification-endpoints)を参照してください。

ブラウザベースのSCRAMログインにはHTTPSまたは安全なブラウザコンテキストが必要です。

#### パスワードログインでベアラートークンを取得する

互換性のためのエンドポイント`POST /api/v5/login`は、`dashboard.password_login`が`both`に設定されている場合のみユーザー名とパスワードを受け付けます。`dashboard.password_login`が`scram_only`の場合、このエンドポイントはHTTP `403`とエラーコード`PASSWORD_LOGIN_DISABLED`を返します。上記のSCRAMフローまたはAPIキーを使用してください。

パスワードログインが有効な場合、ローカルアクセス用のエンドポイントは以下です：

```bash
POST http://localhost:18083/api/v5/login
```

**ヘッダー：**

- `Content-Type: application/json`

**リクエストボディ：**

```json
{
  "username": "admin",
  "password": "yourpassword"
}
```

- `"admin"`と`"yourpassword"`はEMQXダッシュボードの認証情報に置き換えてください。

この例はlocalhostのHTTPを使用しています。リモートアクセスの場合はHTTPSリスナーを設定し、HTTPS経由でリクエストを送信してください。

レスポンスにはベアラートークンが含まれ、APIリクエストの認証に使用できます。

#### ベアラートークンを使った認証

ベアラートークンを取得したら、APIリクエストの`Authorization`ヘッダーに以下のように含めてください：

```bash
--header "Authorization: Bearer <your-token>"
```

## APIキー管理

このセクションではAPIキーの作成・管理方法およびロール、ネームスペース、スコープの設定方法を説明します。

### APIキーの作成

#### ダッシュボード

ダッシュボードの**システム** -> **APIキー**から手動でAPIキーを作成できます：

1. 右上の**+ 作成**ボタンをクリックし、作成ダイアログを開きます。
2. APIキーの詳細を設定します：
   - **名前**（必須）：APIキーの名前を入力します。
   - **有効期限**：空欄の場合は期限なしとなります。
   - **有効化**：デフォルトで有効です。
   - **ロール**：ロールを選択します（任意）。[ロールと権限](#roles-and-permissions)を参照してください。
   - **ネームスペース**：デフォルトはオフです。グローバル管理者の場合はオフのままでグローバルAPIキーを作成します。オンにしてネームスペースを選択すると、そのネームスペース内のキーを作成します。ネームスペース管理者は自分のネームスペース内のみ作成可能です。
   - **権限モード**：管理者またはビューアキーの場合、スコープの割り当て方法を選択します。パブリッシャーキーには表示されません。スコープの動作と制限は[APIスコープ](#api-scopes)を参照してください。
     - **ロールデフォルトスコープ**：選択したロールのデフォルトを使用します。ロールデフォルトの変更は自動的に反映されます。
     - **システムレベル権限**：`system`スコープのみ付与します。
     - **カスタム制限付き権限**：アクセス可能なAPI領域を制限するために1つ以上のスコープを選択します。**スコープ**を空欄にするとスコープ保護されたAPIにアクセスできません。
   - **スコープ**：**カスタム制限付き権限**を選択した場合に表示され、付与するスコープを選択します。
   - **備考**：任意で説明を入力します。
3. **確認**をクリックすると、APIキーとシークレットキーが**作成成功**ダイアログに表示されます。

   ::: warning 重要

   APIキーとシークレットキーはすぐに保存してください。シークレットキーは再表示されません。

   :::

4. **閉じる**をクリックしてダイアログを閉じます。

**権限モード**はダッシュボードのみで利用可能です。REST API使用時は`scopes`フィールドを直接設定してください。詳細は[scopesのデフォルト動作](#default-behavior-of-scopes)を参照してください。

キー名をクリックすると詳細を表示できます。**編集**ボタンで有効期限、状態、ロール、権限モード、スコープ、備考を変更可能です。**削除**ボタンでキーを削除できます。

#### REST API

REST API経由でAPIキーを作成・更新するには、ダッシュボードユーザーのベアラートークンで認証してください。APIキー管理エンドポイントはAPIキー認証を受け付けません。

EMQX 6.0.4以降、`POST /api/v5/api_key`および`PUT /api/v5/api_key/:name`のリクエストボディにトップレベルの`namespace`フィールドを追加できます。例として、`team-a`ネームスペースに管理者APIキーを作成するリクエスト：

```bash
curl -X POST "http://localhost:18083/api/v5/api_key" \
  -H "Authorization: Bearer <your-token>" \
  -H "Content-Type: application/json" \
  -d '{
    "name": "team-a-key",
    "role": "administrator",
    "namespace": "team-a",
    "scopes": "unset"
  }'
```

`scopes`を`"unset"`に設定すると後方互換性のためスコープ許可リストを明示的に削除します。ロール、ネームスペース、APIキー固有のパス制限は引き続き適用されます。作成リクエストで`scopes`を省略するとロールデフォルトのスコープが適用されます。

ネームスペースは以下のいずれかの方法で指定可能です：

- `administrator`のような素のロールと`namespace`フィールドを併用する。
- `ns:<namespace>::<role>`の形式でロールにネームスペースを埋め込む。例：`ns:team-a::administrator`。

両形式は引き続きサポートされます。両方が含まれる場合はネームスペースが一致する必要があります。異なる場合や空の場合はEMQXはHTTP 400を返します。APIキー作成後はREST API経由でネームスペースを変更できません。

EMQX 6.3.0以降、どちらの形式も`multi_tenancy.deny_namespaces`にリストされたネームスペースは使用できません。設定詳細は[拒否されたネームスペース名](multi-tenancy/namespace-global-settings.md#denied-namespace-names)を参照してください。

グローバルAPIキーを作成するには、`namespace`を省略し、ネームスペースプレフィックスのないロールを使用してください。`namespace`に文字列`"global"`を設定してもグローバルスコープにはなりません。

#### ブートストラップファイル

ブートストラップファイル方式でもAPIキーを作成できます。ファイルの場所を指定する設定例：

```bash
api_key = {
  bootstrap_file = "etc/default_api_key.conf"
}
```

指定ファイルに複数のAPIキーを以下のフォーマットで改行区切りで記述します：

```
{API Key}:{Secret Key}:{?Role}:{?Scopes}
```

- **API Key**：キー識別子として任意の文字列。
- **Secret Key**：ランダムな文字列をシークレットキーとして使用。
- **Role（任意）**：キーの[ロール](#roles-and-permissions)。ネームスペース付きキーは`ns:<namespace>::<role>`形式。例：`ns:team-a::administrator`。
- **Scopes（任意）**：キーがアクセス可能な[APIスコープ](#api-scopes)をカンマ区切りで指定。省略時はロールのデフォルトが適用されます。検証動作は[ブートストラップスコープの検証](#validate-bootstrap-scopes)を参照。

例：

```bash
my-app:AAA4A275-BEEC-4AF8-B70B-DAAC0341F8EB
ec3907f865805db0:Ee3taYltUKtoBVD9C3XjQl9C6NXheip8Z9B69BpUv5JxVHL:viewer
foo:3CA92E5F-30AB-41F5-B3E6-8D7E213BE97E:publisher
integration-svc:6f1a9f2d09c84e6b:viewer:monitoring,cluster_operations
rules-mgr:2b8e4a1c9d7e4f3b:administrator:data_integration,access_control
team-a-ops:8d4f2a7c1e6b9035:ns:team-a::administrator:connections,monitoring
```

##### ブートストラップスコープの検証

ブートストラップエントリが以下のスコープルールに違反すると、EMQXは該当スコープを削除し、警告をログに記録してキーの作成・更新を続行します：

- **ログイン専用スコープ**：`user_management`、`mfa_management`、`sso_management`、`api_key_management`はAPIキーに無効です。EMQXはこれらを削除し、残りのスコープでキーを作成・更新します。
- **管理者相当スコープ**：APIキーに割り当て可能なスコープのうち、`system`のみが管理者相当権限を付与します。EMQX 6.0.4以降、管理者相当スコープと非管理者相当スコープが混在する場合、EMQXは管理者相当スコープをすべて削除し、残りのスコープを保持します。
- **ネームスペース付きスコープ**：ネームスペース付きエントリがネームスペースロールで保持できないスコープを明示的に指定した場合、EMQXは許可されないスコープを削除し、残りのスコープを保持します。スコープが残らない場合、キーはスコープ保護された業務APIにアクセスできません。許可されるスコープは[ネームスペース付き呼び出し元の制限](#restrictions-for-namespaced-callers)を参照してください。

##### ブートストラップAPIキーのリロード

ブートストラップファイルから作成されたAPIキーは無期限に有効です。EMQXは起動時にファイルを処理します。既存のAPIキーがある場合はロール、ネームスペース、スコープを更新します。

ファイル内のシークレットキーが変更されていなければ、EMQXは保存済みのシークレットハッシュを保持します。変更されていれば新しいハッシュを生成し、以前のシークレットキーは無効になります。

::: warning 重要

EMQX 6.2から6.3.1へのローリングアップグレード中は、すべてのノードがEMQX 6.3を実行するまでブートストラップAPIキーのシークレットキーを変更しないでください。変更されたシークレットキーは6.3のハッシュ形式で保存され、6.2のノードは検証できません。

:::

### ネームスペース管理者としてAPIキーを管理する

EMQX 6.0.4以降、ネームスペース付きダッシュボード管理者は自身のネームスペース内のAPIキーを管理できます。管理者はベアラートークンで認証する必要があります。

| 操作 | ネームスペース管理者の挙動 |
| --- | --- |
| APIキー作成 | 管理者のネームスペース内のみ作成可能。ネームスペース省略、グローバル指定、他ネームスペース指定はHTTP 403。 |
| APIキー一覧取得 | 管理者のネームスペース内のキーのみ表示。グローバルキーや他ネームスペースのキーはレスポンスから除外。 |
| APIキーの読み取り・更新・削除 | 管理者のネームスペース内のキーのみ操作可能。他ネームスペースのキーはHTTP 404。存在を秘匿。 |
| APIキーのネームスペース変更 | 他ネームスペースへの移動不可。更新はHTTP 400。 |

グローバルダッシュボード管理者は引き続き全ネームスペースのAPIキーを管理可能です。

## APIキーの権限

### ロールと権限

REST APIはロールベースアクセス制御を実装しています。APIキー作成時に以下の3つの事前定義ロールのいずれかを割り当てられます：

- **Administrator（管理者）**：すべてのリソースにアクセス可能。指定がなければデフォルト。ロール識別子は`administrator`。
- **Viewer（ビューア）**：許可された`GET`リクエストによるリソースおよびデータの読み取り専用アクセス。ロール識別子は`viewer`。
- **Publisher（パブリッシャー）**：MQTTメッセージのパブリッシュ専用。メッセージパブリッシュ関連APIのみアクセス可能。ロール識別子は`publisher`。

EMQX 6.3.3以降、以下のアクセス制限が適用されます。

- **設定のエクスポート**

  グローバル管理者のみが`GET /api/v5/configs`からHOCON設定を`text/plain`でエクスポート可能です。この出力は完全にマスクされていません。リクエストで`Accept`ヘッダーを省略または`Accept: */*`を送信した場合、エンドポイントはデフォルトで`text/plain`を選択します。ビューアおよびネームスペース管理者は`text/plain`選択時にHTTP `403`（`UNAUTHORIZED_ROLE`）を受け取ります。マスク済みJSON設定を取得するには`Accept: application/json`を送信してください。JSONの既存アクセスルールは引き続き適用されます。

- **バックアップファイルのダウンロード**

  グローバルおよびネームスペースビューアは`GET /api/v5/data/files`でバックアップファイル一覧を取得可能ですが、`GET /api/v5/data/files/{filename}`でのダウンロードリクエストはHTTP `403`（`UNAUTHORIZED_ROLE`）を返します。グローバル管理者はグローバルスコープまたはネームスペースからバックアップをダウンロード可能です。ネームスペース管理者は割り当てられたネームスペースからのみダウンロード可能です。詳細は[REST APIでのバックアップファイル管理](./backup-restore.md#manage-backup-files-through-rest-api)を参照してください。

::: tip 注意
`publisher`キーは`publish`スコープのみ受け入れます。スコープ割り当て時に`publish`以外のスコープが指定されるとHTTP 400を返します。キーのロールを`publisher`に変更する場合、同時リクエストに`"scopes": ["publish"]`または空リストを含めてください。既存スコープに`publish`以外が含まれているとリクエストは拒否されます。
:::

### APIスコープ

スコープはキーごとの権限の次元であり、キーがアクセス可能なREST APIの業務領域を宣言します。スコープと[ロールと権限](#roles-and-permissions)は独立しており、両方が適用されることで2層のアクセス制御を形成します：

| 次元 | 目的 | 粒度 |
| --------- | ------- | ----------- |
| **ロール** | HTTPメソッドの制限（読み取り専用、書き込み、パブリッシュ専用など） | リクエストアクション |
| **スコープ** | APIドメインの制限（クライアント、ルール、監視など） | リソース領域 |

すべてのリクエストはロールチェックとスコープチェックの両方を通過した場合にのみ受け入れられます。

マイクロサービスや統合シナリオでは、外部システムはEMQX管理領域の一部だけにアクセスすれば十分な場合が多いです。監視プラットフォームは`monitoring`スコープのみ、ルールパブリッシュサービスは`data_integration`のみ、クラスター運用ツールは`cluster_operations`のみ必要です。スコープにより最小権限の原則でキーを割り当てられ、キー漏洩時の影響範囲を最小化できます。

::: tip
スコープ名はEMQXのアップグレード間で変更されない安定した識別子です。OpenAPIタグ名が変更されても、同じスコープを設定したキーは引き続き動作します。
:::

#### 組み込みAPIキー用スコープ

EMQXはAPIキー用に11のスコープを提供しています：

| スコープ | 名称 | 典型的なAPI領域 |
| --- | --- | --- |
| `connections` | 接続管理 | `/clients`, `/subscriptions`, `/topics`, `/banned`, `/retainer`, `/file_transfer`, `/mqtt/delayed`, `/mqtt/topic_rewrite`, ... |
| `publish` | メッセージパブリッシュ | `/publish`, `/publish/bulk` |
| `data_integration` | データ統合 | `/rules`, `/connectors`, `/actions`, `/schema_registry`, `/schema_validations`, `/message_transformations`, `/exhooks`, `/ai/*` |
| `access_control` | アクセス制御 | `/authentication`, `/authorization/*` |
| `gateways` | プロトコルゲートウェイ | `/gateways`, `/coap/*`, `/lwm2m/*`, `/gcp_devices`, ... |
| `monitoring` | 監視データ | `/metrics`, `/stats`, `/monitor*`, `/alarms`, `/trace`, `/slow_subscriptions`, `/telemetry`, `/prometheus/{auth,stats,data_integration,...}`, ... |
| `cluster_operations` | クラスター操作 | `/cluster*`, `/nodes`, `/load_rebalance`, `/node_eviction`, `/mt/*`, ... |
| `system` | システム設定 | `/configs*`, `/listeners*`, `/plugins*`, `/ds/*`, `/data/*`, `/status`, `/relup`, `/opentelemetry*`, `/prometheus`, ... |
| `audit` | 監査ログ | `/audit` |
| `license` | ライセンス | `/license*` |
| `plugin_api` | プラグイン拡張API | `/plugin_api/{plugin}/...` |

`plugin_api`スコープはプラグインAPIゲートウェイを通じてプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、起動、停止、設定エンドポイント（`/plugins*`以下）は`system`スコープに属し、`plugin_api`スコープではアクセスできません。ゲートウェイは`system`も受け入れるため、すでに`system`を持つAPIキーはアクセスを維持します。

`plugin_api`スコープはゲートウェイへのアクセスを制御し、プラグインが実装する操作を制御するものではありません。プラグインが公開する各エンドポイントのセキュリティ影響を確認してからこのスコープを割り当ててください。

::: tip 注意

`audit`スコープはネームスペース付き呼び出し元に監査ログアクセスを付与しません。`GET /api/v5/audit`はグローバル管理者およびグローバルビューアのみ呼び出せます。詳細は[監査ログアクセス](./dashboard/audit-log.md#audit-log-access)を参照してください。

:::

::: warning 管理者相当スコープと制限付きスコープを混在させないでください

EMQXは`system`、`user_management`、`api_key_management`、`sso_management`を管理者相当スコープ（検証メッセージでは`privilege scopes`）として分類しています。これらを制限付きスコープと組み合わせても実効権限は減りません。4つのうちAPIキーに割り当て可能なのは`system`のみで、他3つは[ログイン専用スコープ](#login-only-scopes)に記載されています。

そのため、EMQX 6.0.4以降、APIキー作成・更新時に指定する明示的なスコープリストは`system`単独か、`system`を含まないスコープのいずれかでなければなりません。混在リストはHTTP 400を返し変更は適用されません。

既存の混在スコープリストは引き続き有効で`system`は有効なままです。次回の明示的なスコープ更新は`system`単独か`system`を含まないリストでなければなりません。ダッシュボードで編集する際は保存前に権限モードの選択を促されます。

:::

#### ログイン専用スコープ

11のAPIキー用スコープに加え、ダッシュボードログインユーザーには4つのログイン専用スコープがあり、ブラウザセッション専用でAPIキーには割り当てられません。割り当て・適用方法は[ログインユーザースコープ](dashboard/system.md#login-user-scopes)を参照してください。

| スコープ | 必要ロール | 目的 |
| --- | --- | --- |
| `user_management` | 管理者 | ダッシュボードユーザー管理。 |
| `sso_management` | 管理者 | SSOバックエンドおよびSSOユーザーレコード管理。 |
| `api_key_management` | 管理者 | APIキー管理。 |
| `mfa_management` | グローバル管理者またはグローバルビューア | 自身のMFA管理。管理者は他ユーザーのMFAも管理可能。 |

#### `scopes`のデフォルト動作

EMQX 6.0.4以降、APIキーの`scopes`フィールドは以下のルールに従います：

| `scopes`の値 | 意味 |
| --- | --- |
| **作成リクエストで省略** | 選択されたロールのデフォルトを使用。 |
| **更新リクエストで省略** | キーの現在のスコープ設定を保持。 |
| **解除用セントネル `"unset"`** | 明示的なスコープ設定を削除。後方互換のためスコープ許可リストは適用されません。ロール、ネームスペース、APIキー固有のパス制限は適用されます。 |
| **空リスト `[]`** | すべての業務エンドポイントを拒否。キーを削除せずにソフト無効化したい場合に有用。 |
| **明示的リスト**（例：`["monitoring", "cluster_operations"]`） | 指定したスコープ配下のリクエストのみ許可。 |

ロールデフォルトと同じスコープセットを含む明示的リストは`"unset"`に正規化され、同様の動作をします。比較は順不同です。

ブートストラップファイルのエントリでスコープ区切りが省略された場合、EMQXはファイル処理時に指定ロールのデフォルトを適用します。

スコープはキーがアクセス可能なAPI領域を決定します。ロールやネームスペース制限を上書きしません。リクエストはロール・スコープ・ネームスペースのすべてのチェックを通過した場合にのみ許可されます。

#### 利用可能なスコープの一覧取得

EMQXは利用可能なスコープカタログを問い合わせるために2つのエンドポイントを公開しています：

- `GET /api/v5/api_key_scopes`：APIキーに割り当て可能なスコープ（上記11の業務ドメインスコープ）を返します。APIキーで認証してください。
- `GET /api/v5/user_scopes`：ダッシュボードログインユーザーが利用可能なすべてのスコープ（4つのログイン専用スコープを含む）を返します。ベアラートークンで認証してください。

スコープ選択UIの構築や自動化スクリプトの検証に利用してください：

```bash
# APIキー用スコープ
curl -u "$API_KEY:$API_SECRET" http://localhost:18083/api/v5/api_key_scopes

# ログインユーザースコープ（ベアラートークン必要）
curl -H "Authorization: Bearer $TOKEN" http://localhost:18083/api/v5/user_scopes
```

#### スコープの割り当て

スコープは以下のいずれかの入口から設定可能です：

- **ダッシュボード**：**システム** -> **APIキー**でキー作成・編集時に**権限モード**を選択。**カスタム制限付き権限**の場合のみ個別スコープを選択。
- **REST API**：作成・更新リクエストボディに`"scopes": ["monitoring", "cluster_operations"]`を含める。
- **ブートストラップファイル**：各行の4番目の区切りとしてカンマ区切りスコープリストを指定。例：`my-app:my-secret:administrator:monitoring,cluster_operations`。

## ネームスペース付き呼び出し元の制限

ネームスペース付き呼び出し元（ロールが特定ネームスペースに制限されたユーザーまたはAPIキー）は、スコープチェックに加えてエンドポイントレベルの追加制限を受けます。スコープ付与はこれらの制限を上書きしません。

### ネームスペース付きAPIキーのスコープ制限

ネームスペース付きAPIキーのスコープ許可リストには`connections`、`monitoring`、`data_integration`、`access_control`、`system`、`cluster_operations`、`license`、`plugin_api`が含まれます。

- **デフォルトスコープ**：作成リクエストで`scopes`を省略すると、ネームスペース付きAPIキー（管理者またはビューアロール）は実行中のEMQXバージョンのネームスペース許可リストに含まれるすべてのスコープを受け取ります。許可リストには`publish`、`gateways`、`audit`は含まれません。
- **明示的スコープ**：ネームスペース付きAPIキーの作成・更新時に明示的なスコープリストは、実行中のEMQXバージョンのネームスペース許可リスト内に収める必要があります。そうでない場合、EMQXはHTTP 400を返し、許可されないスコープを特定して変更を適用しません。明示的リストは`system`と制限付きスコープの混在も不可です。

### 許可されないスコープを持つ既存キー

保存済みスコープリストに許可されないスコープを含むキーは自動的に変更されません。読み取り-修正-書き込みクライアントとの互換性のため、更新でスコープリストを変更せず、ロールとネームスペースも同じ場合は保存済みリストを受け入れます。ただし、保存済みスコープが`publish`のみのネームスペース付きキーは、変更なしの更新でもHTTP 400を返します。これはキーがAPIにアクセスできないためです。キーを削除してネームスペースなしで再作成してください。ロールやスコープの実際の変更は再検証され、許可リストに準拠する必要があります。ブートストラップエントリ再処理時は許可されないスコープを削除し、警告をログに記録し、残りのスコープを保持します。詳細は[ブートストラップスコープの検証](#validate-bootstrap-scopes)を参照してください。

### メッセージパブリッシュの制限

ネームスペース付きAPIキーはメッセージパブリッシュAPI（`POST /api/v5/publish`など）を呼び出せません。これは以前保存されたキーのスコープリストに`publish`が含まれていても適用されます。スコープ割り当てはネームスペースレベルの制限を上書きしません。

### メッセージ内容の制限

ネームスペース付き呼び出し元が`connections`または`monitoring`スコープを持っていても、保持・遅延メッセージストアを含むクラスタ全体の生のMQTTメッセージ内容を読み取ったり操作したりするエンドポイントにはアクセスできません。以下のメッセージ関連エンドポイントは`403 Forbidden`を返します：

- `GET /clients/:clientid/mqueue_messages`
- `GET /clients/:clientid/inflight_messages`
- `GET /mqtt/retainer/messages`
- `GET /mqtt/retainer/message/:topic`
- `DELETE /mqtt/retainer/message/:topic`
- `DELETE /mqtt/retainer/messages`
- `GET /mqtt/delayed/messages`
- `GET /mqtt/delayed/messages/:node/:msgid`
- `DELETE /mqtt/delayed/messages/:node/:msgid`
- `DELETE /mqtt/delayed/messages/:topic`

### ファイル転送の制限

ファイル転送ストアはグローバルでネームスペースを認識しません。ネームスペース付き呼び出し元は以下のファイル転送コンテンツエンドポイントにアクセスできず、スコープ付与もこの制限を上書きしません：

- `GET /file_transfer/files`
- `GET /file_transfer/files/:clientid/:fileid`
- `GET /file_transfer/file`

グローバル呼び出し元はロールとスコープに応じてこれらのエンドポイントにアクセス可能です。`/file_transfer`設定エンドポイントは影響を受けません。

### トレースの制限

トレース操作では、`GET /trace`は呼び出し元のネームスペース内のトレースのみを一覧表示します。以下のトレース単位操作はトレースが他のネームスペースに属する場合`404 Not Found`を返します：

- `PUT /trace/:name/stop`
- `GET /trace/:name/download`
- `GET /trace/:name/log`
- `GET /trace/:name/log_detail`
- `DELETE /trace/:name`

この動作は他ネームスペースのトレースの存在を秘匿します。トレースの一括削除操作（`DELETE /trace`）はネームスペース付き呼び出し元に対して`403 Forbidden`を返し、全トレースのクリアはグローバル管理者のみ可能です。

ダッシュボードログイン、SSOコールバック、APIキー自己管理エンドポイント（例：`/api_key`）はキーの`scopes`設定に関わらずAPIキー認証を受け付けません。これはスコープモデルとは無関係のダッシュボードのセキュリティ境界です。

## ページネーション

大量データを扱う一部APIではページネーション機能が提供されています。データの特性に応じて2種類のページネーション方式があります。

### ページ番号ページネーション

ページネーション対応の多くのAPIでは、`page`（ページ番号）と`limit`（ページサイズ）パラメータでページングを制御します。最大ページサイズは`10000`です。`limit`を指定しない場合はデフォルト`100`となります。

例：

```bash
GET /clients?page=1&limit=100
```

レスポンスの`meta`フィールドにページネーション情報が含まれます。EMQXは検索条件付きリクエストの総データ件数を予測できないため、`meta.hasnext`が次ページの有無を示します：

```json
{
  "data":[],
  "meta":{
    "count":0,
    "limit":20,
    "page":1,
    "hasnext":false
  }
}
```

### カーソルページネーション

データの変動が激しくページ番号ページネーションが非効率な一部APIではカーソルページネーションを使用します。

`position`または`cursor`（開始位置）パラメータで開始位置を指定し、`limit`（ページサイズ）パラメータで開始位置から読み込む件数を指定します。最大ページサイズは`10000`です。`limit`未指定時はデフォルト`100`です。

例：

```bash
GET /clients/{clientid}/mqueue_messages?position=1716187698257189921_0&limit=100
```

レスポンスの`meta`フィールドにページネーション情報が含まれ、`meta.position`または`meta.cursor`が次ページの開始位置を示します：

```json
{
    "meta": {
        "start": "1716187698009179275_0",
        "position": "1716187698491337643_0"
    },
    "data": [
        {
            "inserted_at": "1716187698260190832",
            "publish_at": 1716187698260,
            "from_clientid": "mqttx_70e2eecf_10",
            "from_username": "undefined",
            "msgid": "000618DD161F682DF4450000F4160011",
            "mqueue_priority": 0,
            "qos": 0,
            "topic": "t/1",
            "payload": "SGVsbG8gRnJvbSBNUVRUWCBDTEk="
        }
    ]
}
```

この方式はデータ変動が激しいシナリオで効率的かつ連続的なデータ取得を実現します。

## エラーコード

HTTPレスポンスステータスコードに加え、EMQXは特定のエラーを識別するためのエラーコード一覧を定義しています。

エラー発生時はボディにJSON形式でエラーコードが返されます：

```bash
# GET /clients/foo

{
  "code": "RESOURCE_NOT_FOUND",
  "reason": "Client id not found"
}
```

| エラーコード                                    | 説明                                                  |
| ---------------------------------------------- | ------------------------------------------------------------ |
| WRONG_USERNAME_OR_PWD                          | ユーザー名またはパスワードが間違っています <img width=200/>                  |
| WRONG_USERNAME_OR_PWD_OR_API_KEY_OR_API_SECRET | ユーザー名＆パスワードまたはキー＆シークレットが間違っています                    |
| BAD_REQUEST                                    | リクエストパラメータが不正です                                 |
| NOT_MATCH                                      | 条件が一致しません                                       |
| ALREADY_EXISTS                                 | リソースが既に存在します                                      |
| BAD_CONFIG_SCHEMA                              | 設定データが不正です                                 |
| BAD_LISTENER_ID                                | リスナーIDが不正です                                              |
| BAD_NODE_NAME                                  | ノード名が不正です                                                |
| BAD_RPC                                        | RPC失敗。クラスター状態および要求されたノード状態を確認してください。 |
| BAD_TOPIC                                      | トピック構文エラー。トピックはMQTTプロトコル標準に準拠する必要があります。 |
| EXCEED_LIMIT                                   | 作成しようとしたリソースが最大または最小制限を超えています。 |
| INVALID_PARAMETER                              | リクエストパラメータが不正または境界値を超えています。   |
| CONFLICT                                       | リクエストリソースが競合しています。                                |
| NO_DEFAULT_VALUE                               | リクエストパラメータがデフォルト値を使用していません。                 |
| DEPENDENCY_EXISTS                              | リソースが他のリソースに依存しています。                          |
| MESSAGE_ID_SCHEMA_ERROR                        | メッセージIDの解析エラー                                     |
| INVALID_ID                                     | IDスキーマが不正です。                                                |
| MESSAGE_ID_NOT_FOUND                           | メッセージIDが存在しません。                                    |
| NOT_FOUND                                      | リソースが見つかりません。                         |
| CLIENTID_NOT_FOUND                             | クライアントIDが見つかりません。                        |
| CLIENT_NOT_FOUND                               | クライアントが見つかりません（通常はMQTTクライアントではありません）。 |
| RESOURCE_NOT_FOUND                             | リソースが見つかりません。                                           |
| TOPIC_NOT_FOUND                                | トピックが見つかりません。                                              |
| USER_NOT_FOUND                                 | ユーザーが見つかりません。                                               |
| INTERNAL_ERROR                                 | サーバ内部エラー                                           |
| SERVICE_UNAVAILABLE                            | サービス利用不可                                          |
| SOURCE_ERROR                                   | ソースエラー                                                 |
| UPDATE_FAILED                                  | 更新失敗                                                 |
| REST_FAILED                                    | リセットソースまたは設定失敗                          |
| CLIENT_NOT_RESPONSE                            | クライアントが応答しません                                        |
