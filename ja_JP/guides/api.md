# REST API

EMQXはOpenAPI（Swagger）3.0仕様に準拠したHTTP管理APIを公開しています。

EMQX起動後、[http://localhost:18083/api-docs/index.html](http://localhost:18083/api-docs/index.html) にアクセスすると、APIドキュメントを閲覧でき、Swagger UIから管理APIを実行できます。デフォルトでは、ダッシュボード設定の下で `swagger_support` が `true` に設定されており、Swagger UIサポートが有効になっています。これにより、インタラクティブなAPIドキュメントの生成など、Swagger関連の機能がすべて有効になります。この機能を無効にするには `false` に設定してください。詳細は[ダッシュボード設定](./configuration/dashboard.md)をご覧ください。

本節では、EMQX REST APIの利用方法について説明します。

## Basic Path

EMQXのREST APIはバージョン管理されており、EMQX 5.0.0以降のすべてのAPIパスは `/api/v5` で始まります。

## HTTP Headers

ほとんどのAPIリクエストでは、`Accept` ヘッダーに `application/json` を設定する必要があります。特に指定がない限り、レスポンスはJSON形式で返されます。

## HTTP Response Status Code

EMQXは[HTTPレスポンスステータスコード](https://developer.mozilla.org/en-US/docs/Web/HTTP/Status)の標準に従っています。主なステータスコードは以下の通りです。

| コード | 説明                                                         |
| ------ | ------------------------------------------------------------ |
| 200    | リクエスト成功。返却されるJSONデータに詳細が含まれます。     |
| 201    | 作成成功。新規オブジェクトがBodyに返されます。               |
| 204    | リクエスト成功。通常は削除や更新操作で返却Bodyは空です。     |
| 400    | 不正なリクエスト。リクエストボディやパラメータのエラー。     |
| 401    | 認証失敗。APIキーが期限切れまたは存在しません。               |
| 403    | 禁止。オブジェクトが使用中または依存関係の制約がある場合。     |
| 404    | 見つかりません。Bodyの `message` フィールドで理由を確認可能。|
| 409    | コンフリクト。オブジェクトが既に存在するか、数の上限超過。    |
| 500    | サーバ内部エラー。Bodyやログで原因を確認してください。        |

## Authentication

EMQXのREST APIは、主にAPIキーを用いたベーシック認証とベアラートークン認証の2つの認証方式をサポートしています。

### APIキーを用いたベーシック認証

この方式では、APIキーとシークレットキーをユーザー名とパスワードとして使用し、APIリクエストを認証します。EMQXのREST APIは[HTTPベーシック認証](https://developer.mozilla.org/en-US/docs/Web/HTTP/Authentication#the_general_http_authentication_framework)に準拠しており、これらの認証情報が必要です。EMQX REST APIを使用する前に、APIキーを作成する必要があります。詳細は[APIキー管理](#api-key-management)をご参照ください。

::: tip 注意

セキュリティ上の理由から、EMQX 5.0.0以降はダッシュボードのユーザー認証情報をREST API認証に使用できません。代わりにAPIキーを作成し、認証に使用してください。

:::

#### APIキー認証の例

APIキーとシークレットキーを取得したら、APIキーをユーザー名、シークレットキーをパスワードとしてベーシック認証に使用します。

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

APIキー認証の代替として、ベアラートークンを使用してEMQX REST APIに安全かつプログラム的にアクセスできます。ベアラートークンを取得するには、以下のログインAPIエンドポイントにリクエストを送信します。

#### ベアラートークンの取得

ベアラートークンを取得するには、以下のログインAPIエンドポイントにHTTP `POST` リクエストを送信します。

```bash
POST http://your-emqx-address:8483/api/v5/login
```

**ヘッダー:**

- `Content-Type: application/json`

**リクエストボディ:**

```json
{
  "username": "admin",
  "password": "yourpassword"
}
```

- `your-emqx-address` はEMQXノードのアドレスまたはIPに置き換えてください。
- `"admin"` と `"yourpassword"` はEMQXダッシュボードの認証情報に置き換えてください。

レスポンスにはベアラートークンが含まれ、APIリクエストの認証に使用できます。

#### ベアラートークンの使用方法

ベアラートークンを取得したら、APIリクエストの `Authorization` ヘッダーに以下のように含めます。

```bash
--header "Authorization: Bearer <your-token>"
```

## APIキー管理

このセクションでは、APIキーの作成と管理、ロール、ネームスペース、スコープの設定方法について説明します。

### APIキーの作成

#### ダッシュボード

ダッシュボードの **System** -> **API Keys** から手動でAPIキーを作成できます。

1. 右上の **+ Create** ボタンをクリックし、作成ダイアログを開きます。
2. APIキーの詳細を設定します：
   - **Name**（必須）：APIキーの名前を入力します。
   - **Expire At**：空欄のままにすると期限なしになります。
   - **Enabled**：デフォルトで有効です。
   - **Role**：ロールを選択します（任意）。詳細は[ロールと権限](#roles-and-permissions)を参照してください。
   - **Namespace**：デフォルトはオフです。グローバル管理者の場合はオフのままでグローバルAPIキーが作成されます。オンにしてネームスペースを選択すると、そのネームスペース内のキーが作成されます。ネームスペース管理者は自分のネームスペース内でのみキーを作成可能です。
   - **Permission Mode**：管理者またはビューアのキーの場合、スコープの割り当て方法を選択します。パブリッシャーキーには表示されません。スコープの動作と制限は[APIスコープ](#api-scopes)を参照してください。
     - **Role Default Scopes**：選択したロールのデフォルトを使用します。ロールのデフォルト変更は自動的に反映されます。
     - **System-level Permissions**：`system` スコープのみを付与します。
     - **Custom Restricted Permissions**：アクセス可能なAPI領域を制限するために1つ以上のスコープを選択します。**Scopes** を空欄にするとスコープ保護されたAPIにアクセスできません。
   - **Scopes**：**Custom Restricted Permissions** 選択時に表示され、付与するスコープを選択します。
   - **Note**：任意で説明を入力します。
3. **Confirm** をクリックすると、APIキーとシークレットキーが **Created Successfully** ダイアログに表示されます。

   ::: warning 重要

   APIキーとシークレットキーはこの時点で必ず保存してください。シークレットキーは再表示されません。

   :::

4. **Close** をクリックしてダイアログを閉じます。

**Permission Mode** はダッシュボードのみで利用可能です。REST APIでは `scopes` フィールドを直接設定します。詳細は[scopesのデフォルト動作](#default-behavior-of-scopes)を参照してください。

キーの詳細は名前をクリックして確認できます。**Edit** ボタンで有効期限、状態、ロール、パーミッションモード、スコープ、メモを変更できます。**Delete** ボタンでキーを削除できます。

#### REST API

REST API経由でAPIキーを作成・更新するには、ダッシュボードユーザーのベアラートークンを使用してください。APIキー管理のエンドポイントはAPIキー認証を受け付けません。

EMQX 6.0.4以降、`POST /api/v5/api_key` および `PUT /api/v5/api_key/:name` のリクエストボディにトップレベルの `namespace` フィールドが追加されました。例として、`team-a` ネームスペースに管理者APIキーを作成するリクエストは以下の通りです。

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

`scopes` に `"unset"` を設定すると、ロールのデフォルトスコープが明示的に適用されます。`scopes` を省略した場合も同様の効果です。

ネームスペースは以下のいずれかの方法で指定可能です。

- `administrator` のようなロールと `namespace` フィールドを組み合わせる。
- ロールに `ns:<namespace>::<role>` の形式でネームスペースを埋め込む（例：`ns:team-a::administrator`）。

両方の形式がサポートされており、両方が含まれる場合はネームスペースが一致している必要があります。不一致や空の場合はHTTP 400が返されます。APIキー作成後はネームスペースの変更はできません。

#### ブートストラップファイル

ブートストラップファイル方式でもAPIキーを作成可能です。設定ファイルに以下を追加し、ファイルの場所を指定します。

```bash
api_key = {
  bootstrap_file = "etc/default_api_key.conf"
}
```

指定したファイルに複数のAPIキーを以下の形式で改行区切りで記述します。

```
{API Key}:{Secret Key}:{?Role}:{?Scopes}
```

- **API Key**：任意の文字列でキー識別子。
- **Secret Key**：ランダムな文字列をシークレットキーとして使用。
- **Role（任意）**：キーの[ロール](#roles-and-permissions)を指定。ネームスペース付きの場合は `ns:<namespace>::<role>` 形式を使用（例：`ns:team-a::administrator`）。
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

ブートストラップエントリが以下のスコープルールに違反すると、EMQXは該当スコープを削除し、警告ログを出力した上でキーの作成・更新を続行します。

- **ログイン専用スコープ**：`user_management`、`mfa_management`、`sso_management`、`api_key_management` はAPIキーに無効です。これらのスコープは削除され、残りのスコープでキーが作成・更新されます。
- **管理者相当スコープ**：APIキーに割り当て可能なスコープの中で、`system` のみが管理者相当の権限を付与します。EMQX 6.0.4以降、管理者相当スコープと管理者相当でないスコープが混在する場合、管理者相当スコープはすべて削除され、残りのスコープが保持されます。
- **ネームスペース付きスコープ**：EMQX 6.0.4以降、ネームスペース付きエントリがネームスペースロールで保持できないスコープを明示的に指定した場合、許可されないスコープは削除され、残りのスコープが保持されます。スコープが残らない場合、そのキーはスコープ保護されたビジネスAPIにアクセスできません。許可されるスコープは[ネームスペース付き呼び出し元の制限](#restrictions-for-namespaced-callers)を参照してください。

##### ブートストラップAPIキーのリロード

この方法で作成されたAPIキーは無期限に有効です。

EMQX起動時にファイルの内容がAPIキーリストに追加されます。既存のAPIキーがある場合は、シークレットキー、ロール、スコープが更新されます。

### ネームスペース管理者によるAPIキー管理

EMQX 6.0.4以降、ネームスペース付きダッシュボード管理者は自分のネームスペース内のAPIキーを管理できます。管理者はベアラートークンで認証する必要があります。

| 操作 | ネームスペース管理者の挙動 |
| --- | --- |
| APIキーの作成 | 管理者のネームスペース内でのみ作成可能。ネームスペース省略、グローバル指定、他のネームスペース指定はHTTP 403。 |
| APIキーの一覧取得 | 管理者のネームスペース内のキーのみ表示。グローバルキーや他ネームスペースのキーはレスポンスから除外。 |
| APIキーの読み取り・更新・削除 | 管理者のネームスペース内のキーのみ操作可能。他ネームスペースのキーはHTTP 404で存在を隠蔽。 |
| APIキーのネームスペース変更 | 他ネームスペースへの移動不可。更新はHTTP 400。 |

グローバルダッシュボード管理者は引き続き全ネームスペースのAPIキーを管理可能です。

## APIキーの権限

### ロールと権限

REST APIはロールベースアクセス制御を実装しています。APIキー作成時に以下の3つのプリセットロールのいずれかを割り当てられます。

- **Administrator**：すべてのリソースにアクセス可能。指定がなければデフォルト。ロール識別子は `administrator`。
- **Viewer**：許可された `GET` リクエストでリソースとデータを閲覧できます。ロール識別子は `viewer`。
- **Publisher**：MQTTメッセージのパブリッシュ専用。メッセージパブリッシュ関連APIのみアクセス可能。ロール識別子は `publisher`。

EMQX 6.1.6以降、`GET /api/v5/configs` でHOCON設定を `text/plain` 形式でエクスポートできるのはグローバル管理者のみです。この形式は完全にマスクされていないためです。リクエストで `Accept` ヘッダーを省略するか `Accept: */*` を送信すると `text/plain` が選択されます。ビューアやネームスペース管理者は `text/plain` 選択時にHTTP 403（`UNAUTHORIZED_ROLE`）を受け取ります。マスク済みJSON設定を取得するには `Accept: application/json` を送信してください。JSONのアクセスルールは従来通り適用されます。

EMQX 6.1.6以降、グローバルおよびネームスペースビューアは `GET /api/v5/data/files` でバックアップファイル一覧を取得可能ですが、`GET /api/v5/data/files/{filename}` でのファイルダウンロードはHTTP 403（`UNAUTHORIZED_ROLE`）となります。グローバル管理者はグローバルスコープまたはネームスペースのバックアップをダウンロード可能です。ネームスペース管理者は自身のネームスペースのバックアップのみダウンロード可能です。[REST APIによるバックアップファイル管理](./backup-restore.md#rest-apiによるバックアップファイル管理)を参照してください。

::: tip 注意
`publisher` キーは `publish` スコープのみ許容します。スコープ割り当て時に `publish` 以外のスコープがあるとHTTP 400が返されます。キーのロールを `publisher` に変更する場合は、同時リクエストで `"scopes": ["publish"]` または空リストを含めてください。そうしないと既存スコープに `publish` 以外がある場合リクエストは拒否されます。
:::

### APIスコープ

スコープはキーごとの権限の次元で、REST APIのどのビジネス領域にアクセス可能かを示します。スコープと[ロールと権限](#roles-and-permissions)は独立しており、両方が適用されることで2層のアクセス制御を形成します。

| 次元 | 目的 | 粒度 |
| ---- | ---- | ---- |
| **ロール** | HTTPメソッドの制限（読み取り専用、書き込み、パブリッシュ専用など） | リクエストアクション |
| **スコープ** | APIドメインの制限（クライアント、ルール、監視など） | リソース領域 |

すべてのリクエストはロールチェックとスコープチェックの両方を通過した場合にのみ許可されます。

マイクロサービスや統合シナリオでは、外部システムはEMQX管理面の一部のみアクセスすることが多いです。例えば監視プラットフォームは `monitoring` スコープのみ、ルールパブリッシュサービスは `data_integration` のみ、クラスター運用ツールは `cluster_operations` のみ必要です。スコープにより最小権限の原則を適用し、キー漏洩時の影響範囲を最小化できます。

::: tip
スコープ名は安定した識別子であり、EMQXのアップグレードによって変更されません。OpenAPIタグが変更されても、同じスコープを持つキーは引き続き動作します。
:::

#### 組み込みAPIキー用スコープ

EMQX 6.1.6以降、APIキー用に11のスコープが提供されています。

| スコープ | 名称 | 代表的なAPI領域 |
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

`plugin_api` スコープはプラグインAPIゲートウェイを通じてプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、起動、停止、設定を行う `/plugins*` 以下のエンドポイントは `system` スコープに含まれます。ゲートウェイは `system` スコープも受け付けるため、すでに `system` スコープを持つAPIキーはアクセスを維持します。

`plugin_api` スコープはゲートウェイへのアクセスを制御し、プラグインが実装する操作自体を制御するものではありません。プラグインが公開する各エンドポイントのセキュリティ影響を十分に確認してからこのスコープを割り当ててください。

::: tip 注意

EMQX 6.0.4以降、`audit` スコープはネームスペース付き呼び出し元に監査ログアクセスを付与しません。`GET /api/v5/audit` はグローバル管理者とグローバルビューアのみが呼び出せます。詳細は[監査ログアクセス](./dashboard/audit-log.md#audit-log-access)を参照してください。

:::

::: warning 管理者相当スコープと制限付きスコープを混在させないでください

EMQXは `system`、`user_management`、`api_key_management`、`sso_management` を管理者相当スコープ（検証メッセージでは `privilege scopes`）と分類しています。これらを制限付きスコープと組み合わせてもアカウントの実効権限は減りません。4つのうちAPIキーに割り当て可能なのは `system` のみで、他3つは[ログイン専用スコープ](#login-only-scopes)に分類されます。

そのため、EMQX 6.0.4以降、APIキー作成・更新時の明示的なスコープリストは `system` のみ、または `system` を含まないスコープ群のいずれかでなければなりません。混在するとHTTP 400が返され、変更は適用されません。

既存の混在スコープリストは引き続き動作し、`system` は有効なままです。次回の明示的なスコープ更新は `system` のみ、または `system` を含まないリストのいずれかである必要があります。ダッシュボードで編集する際は保存前にパーミッションモードの選択を促されます。

:::

#### ログイン専用スコープ

これら11のAPIキー用スコープに加え、ダッシュボードログインユーザーには4つのログイン専用スコープがあり、ブラウザセッション専用でAPIキーには割り当てられません。ログインユーザーへの割り当てと適用方法は[ログインユーザースコープ](./dashboard/system.md#login-user-scopes)を参照してください。

| スコープ | 必要ロール | 用途 |
| --- | --- | --- |
| `user_management` | Administrator | ダッシュボードユーザー管理 |
| `sso_management` | Administrator | SSOバックエンドおよびSSOユーザーレコード管理 |
| `api_key_management` | Administrator | APIキー管理 |
| `mfa_management` | グローバル管理者またはグローバルビューア | 自身のMFA管理。管理者は他ユーザーのMFAも管理可能 |

#### `scopes` のデフォルト動作

EMQX 6.0.4以降、APIキーの `scopes` フィールドは以下のルールに従います。

| `scopes` の値 | 意味 |
| --- | --- |
| **作成リクエストで未指定** | 選択したロールのデフォルトを使用 |
| **更新リクエストで未指定** | キーの現在のスコープ設定を維持 |
| **未設定セントネル `"unset"`** | 明示的なスコープ設定を解除。後方互換のため、スコープ許可リストは適用されません。ロール、ネームスペース、APIキー固有のパス制限は適用されます。 |
| **空リスト `[]`** | すべてのビジネスエンドポイントを拒否。キーを削除せずに一時無効化する用途に有効。 |
| **明示的リスト**（例：`["monitoring", "cluster_operations"]`） | 指定したスコープ内のリクエストのみ許可 |

ロールデフォルトと同じスコープセットを明示的に指定した場合は `"unset"` に正規化され、同じ動作になります。順序は無関係です。

ブートストラップファイルのエントリでスコープセグメントを省略した場合、処理時に指定ロールのデフォルトが適用されます。

スコープはキーがアクセス可能なAPI領域を決定し、ロールやネームスペース制限を上書きしません。リクエストはロール、スコープ、ネームスペースのすべてのチェックを通過した場合にのみ許可されます。

#### 利用可能なスコープ一覧の取得

EMQXは以下の2つのエンドポイントでスコープカタログを取得可能です。

- `GET /api/v5/api_key_scopes`：APIキーに割り当て可能なスコープ（上記11のビジネスドメインスコープ）を返します。APIキー認証が必要です。
- `GET /api/v5/user_scopes`：ダッシュボードログインユーザーが利用可能なすべてのスコープ（ログイン専用4スコープ含む）を返します。ベアラートークン認証が必要です。

スコープ選択UIの作成や自動化スクリプトの検証に利用してください。

```bash
# APIキー用スコープ
curl -u "$API_KEY:$API_SECRET" http://localhost:18083/api/v5/api_key_scopes

# ログインユーザースコープ（ベアラートークン必要）
curl -H "Authorization: Bearer $TOKEN" http://localhost:18083/api/v5/user_scopes
```

#### スコープの割り当て

スコープは以下のいずれかの方法で設定可能です。

- **ダッシュボード**：**System** -> **API Keys** でキー作成・編集時に **Permission Mode** を選択。**Custom Restricted Permissions** 選択時に個別スコープを選択。
- **REST API**：作成・更新リクエストボディに `"scopes": ["monitoring", "cluster_operations"]` を含める。
- **ブートストラップファイル**：各行の4番目のセグメントにカンマ区切りでスコープリストを指定（例：`my-app:my-secret:administrator:monitoring,cluster_operations`）。

## ネームスペース付き呼び出し元の制限

ネームスペース付き呼び出し元（ロールが特定ネームスペースに制限されたユーザーまたはAPIキー）は、スコープチェックに加えてエンドポイントレベルの追加制限を受けます。スコープ付与はこれらの制限を上書きしません。

### ネームスペース付きAPIキーのスコープ制限

EMQX 6.0.4以降、作成リクエストで `scopes` を省略した場合、ネームスペース付きの管理者またはビューアロールのAPIキーは以下のスコープが付与されます。

- `connections`
- `monitoring`
- `data_integration`
- `access_control`
- `system`
- `cluster_operations`
- `license`

EMQX 6.1.6以降は `plugin_api` も追加されます。これらのデフォルトには `publish`、`gateways`、`audit` は含まれません。

ネームスペース付き管理者またはビューアロールのAPIキー作成時、または既存キーの明示的スコープリスト変更時、リクエストにこれら7（6.1.6以降は8）以外のスコープ（例：`publish`、`gateways`、`audit`）が含まれるとHTTP 400が返され、禁止されたスコープが特定されて変更は適用されません。`system` と制限付きスコープの混在禁止も明示的スコープリストに適用されます。

### 禁止スコープを持つ既存キー

禁止スコープを含む既存キーは自動的に変更されません。読み取り・変更クライアントの互換性のため、更新時に同じスコープリストを再送信し、ロールとネームスペースが同じなら許可されます。

例外は、禁止スコープが `publish` のみのネームスペース付きキーで、変更なしの更新でもHTTP 400が返されます。これはAPIアクセス不可のためです。この場合はキーを削除し、ネームスペースなしで再作成してください。ロールやスコープの実際の変更は再検証され、許可リストに準拠する必要があります。

禁止スコープを含むネームスペース付きAPIキーは、キーのローテーションまで以前の権限が有効です。ただしネームスペースのエンドポイント制限は適用されます。ブートストラップエントリ再処理時は禁止スコープを削除し、警告ログを出力し、残りのスコープを保持します。詳細は[ブートストラップスコープの検証](#validate-bootstrap-scopes)を参照してください。

### メッセージパブリッシュの制限

ネームスペース付きAPIキーはメッセージパブリッシュAPI（例：`POST /api/v5/publish`）を呼び出せません。以前のスコープリストに `publish` が含まれていても、ネームスペースレベルの制限が優先されます。

### メッセージコンテンツの制限

ネームスペース付き呼び出し元が `connections` または `monitoring` スコープを持っていても、クラスター全体のMQTTメッセージコンテンツ（保持メッセージや遅延メッセージストア）を読み書きするエンドポイントにはアクセスできません。以下のメッセージ関連エンドポイントは `403 Forbidden` を返します。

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

ファイル転送ストアはグローバルでネームスペース非対応です。ネームスペース付き呼び出し元は以下のファイル転送コンテンツエンドポイントにアクセスできず、スコープ付与もこの制限を上書きしません。

- `GET /file_transfer/files`
- `GET /file_transfer/files/:clientid/:fileid`
- `GET /file_transfer/file`

グローバル呼び出し元はロールとスコープに応じてこれらのエンドポイントにアクセス可能です。`/file_transfer` 設定エンドポイントは影響を受けません。

### トレースの制限

トレース操作では、`GET /trace` は呼び出し元のネームスペース内のトレースのみを一覧表示します。以下のトレース単位操作は、トレースが異なるネームスペースに属する場合 `404 Not Found` を返します。

- `PUT /trace/:name/stop`
- `GET /trace/:name/download`
- `GET /trace/:name/log`
- `GET /trace/:name/log_detail`
- `DELETE /trace/:name`

この動作は他ネームスペースのトレース情報漏洩を防止します。トレースの一括削除（`DELETE /trace`）はネームスペース付き呼び出し元に対して `403 Forbidden` を返し、全トレースのクリアはグローバル管理者のみ可能です。

ダッシュボードログイン、SSOコールバック、APIキー自己管理エンドポイント（例：`/api_key`）は、キーの `scopes` 設定に関わらずAPIキー認証を受け付けません。これはスコープモデルとは無関係のダッシュボードのセキュリティ境界です。

## ページネーション

大量データを扱う一部APIではページネーション機能が提供されています。データ特性に応じて2種類のページネーション方法があります。

### ページ番号ページネーション

ページネーション対応APIの多くは、`page`（ページ番号）と `limit`（ページサイズ）パラメータで制御可能です。最大ページサイズは `10000` です。`limit` 未指定時はデフォルトで `100` となります。

例：

```bash
GET /clients?page=1&limit=100
```

レスポンスの `meta` フィールドにページネーション情報が含まれます。EMQXは検索条件付きリクエストの総データ数を予測できないため、`meta.hasnext` フィールドで次ページの有無を示します。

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

データ変動が激しくページ番号方式が非効率なAPIではカーソルページネーションを使用します。

`position` または `cursor`（開始位置）パラメータで読み込み開始位置を指定し、`limit`（ページサイズ）で開始位置から読み込む件数を指定します。最大ページサイズは `10000` です。`limit` 未指定時はデフォルトで `100` となります。

例：

```bash
GET /clients/{clientid}/mqueue_messages?position=1716187698257189921_0&limit=100
```

レスポンスの `meta` フィールドにページネーション情報が含まれ、`meta.position` または `meta.cursor` に次ページの開始位置が示されます。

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

このページネーション方式はデータ変動が激しいシナリオで連続性と効率性を確保します。

## エラーコード

HTTPレスポンスステータスコードに加え、EMQXは特定のエラーを識別するためのエラーコード一覧を定義しています。

エラー発生時は、BodyにJSON形式でエラーコードが返されます。

```bash
# GET /clients/foo

{
  "code": "RESOURCE_NOT_FOUND",
  "reason": "Client id not found"
}
```

| エラーコード                                   | 説明                                                         |
| --------------------------------------------- | ------------------------------------------------------------ |
| WRONG_USERNAME_OR_PWD                          | ユーザー名またはパスワードが間違っています                   |
| WRONG_USERNAME_OR_PWD_OR_API_KEY_OR_API_SECRET | ユーザー名＆パスワードまたはAPIキー＆シークレットが間違っています |
| BAD_REQUEST                                   | リクエストパラメータが不正です                               |
| NOT_MATCH                                     | 条件が一致しません                                           |
| ALREADY_EXISTS                                | リソースがすでに存在します                                   |
| BAD_CONFIG_SCHEMA                             | 設定データが不正です                                         |
| BAD_LISTENER_ID                               | リスナーIDが不正です                                         |
| BAD_NODE_NAME                                 | ノード名が不正です                                           |
| BAD_RPC                                       | RPC失敗。クラスター状態と対象ノードの状態を確認してください。 |
| BAD_TOPIC                                     | トピック構文エラー。MQTTプロトコル標準に準拠する必要があります。 |
| EXCEED_LIMIT                                  | 作成しようとするリソースが最大または最小制限を超えています。   |
| INVALID_PARAMETER                             | リクエストパラメータが不正で境界値を超えています。           |
| CONFLICT                                      | リクエストリソースが競合しています                           |
| NO_DEFAULT_VALUE                              | リクエストパラメータにデフォルト値が使用されていません。     |
| DEPENDENCY_EXISTS                             | リソースが他のリソースに依存しています                       |
| MESSAGE_ID_SCHEMA_ERROR                       | メッセージIDの解析エラー                                     |
| INVALID_ID                                    | 不正なIDスキーマ                                            |
| MESSAGE_ID_NOT_FOUND                          | メッセージIDが存在しません                                   |
| NOT_FOUND                                     | リソースが見つかりません                                     |
| CLIENTID_NOT_FOUND                            | クライアントIDが見つかりません                               |
| CLIENT_NOT_FOUND                              | クライアントが見つかりません（通常はMQTTクライアントではありません） |
| RESOURCE_NOT_FOUND                            | リソースが見つかりません                                     |
| TOPIC_NOT_FOUND                               | トピックが見つかりません                                     |
| USER_NOT_FOUND                                | ユーザーが見つかりません                                     |
| INTERNAL_ERROR                                | サーバ内部エラー                                            |
| SERVICE_UNAVAILABLE                           | サービス利用不可                                            |
| SOURCE_ERROR                                  | ソースエラー                                               |
| UPDATE_FAILED                                 | 更新失敗                                                  |
| REST_FAILED                                   | リセットソースまたは設定失敗                                |
| CLIENT_NOT_RESPONSE                           | クライアントが応答しません                                  |
