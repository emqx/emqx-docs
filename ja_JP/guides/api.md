# REST API

EMQXは、OpenAPI（Swagger）3.0仕様に準拠したHTTP管理APIを公開しています。

EMQXを起動後、[http://localhost:18083/api-docs/index.html](http://localhost:18083/api-docs/index.html) にアクセスすると、APIドキュメントを閲覧でき、Swagger UIから管理APIを実行できます。デフォルトでは、ダッシュボード設定の下で `swagger_support` が `true` に設定されており、Swagger UIのサポートが有効になっています。これにより、インタラクティブなAPIドキュメント生成など、Swagger関連の機能がすべて有効になります。無効にしたい場合は、`false` に設定可能です。詳細は[ダッシュボード設定](./configuration/dashboard.md)をご参照ください。

本節では、EMQX REST APIの利用方法について説明します。

## Basic Path

EMQXのREST APIはバージョン管理されており、EMQX 5.0.0以降のすべてのAPIパスは `/api/v5` から始まります。

## HTTP Headers

ほとんどのAPIリクエストでは、`Accept` ヘッダーに `application/json` を設定する必要があります。これにより、レスポンスはJSON形式で返されます（特に指定がない限り）。

## HTTP Response Status Code

EMQXは[HTTPレスポンスステータスコード](https://developer.mozilla.org/en-US/docs/Web/HTTP/Status)の標準に従っています。主なステータスコードは以下の通りです：

| コード | 説明                                                         |
| ------ | ------------------------------------------------------------ |
| 200    | リクエスト成功。返却されるJSONデータに詳細が含まれます。       |
| 201    | 作成成功。新規オブジェクトがBodyに返されます。                 |
| 204    | リクエスト成功。通常は削除や更新操作で、返却Bodyは空です。       |
| 400    | 不正なリクエスト。リクエストボディやパラメータのエラー。         |
| 401    | 認証失敗。APIキーが期限切れか存在しません。                      |
| 403    | 禁止。オブジェクトが使用中または依存関係の制約があります。        |
| 404    | 見つかりません。Bodyの `message` フィールドで理由を確認可能。     |
| 409    | 競合。オブジェクトが既に存在するか、数の上限を超えています。       |
| 500    | サーバ内部エラー。Bodyやログで原因を確認してください。            |

## Authentication

EMQXのREST APIは、主にAPIキーを用いたベーシック認証とベアラートークン認証の2種類の認証方式をサポートしています。

### APIキーを用いたベーシック認証

この方式では、APIキーとシークレットキーをユーザー名とパスワードとしてAPIリクエストの認証に使用します。EMQXのREST APIは[HTTPベーシック認証](https://developer.mozilla.org/en-US/docs/Web/HTTP/Authentication#the_general_http_authentication_framework)に準拠しており、これらの認証情報が必要です。EMQX REST APIを利用する前に、APIキーを作成する必要があります。詳細は[APIキー管理](#api-key-management)をご覧ください。

::: tip 注意

セキュリティ上の理由から、EMQX 5.0.0以降はダッシュボードのユーザー認証情報をREST API認証に使用できません。代わりにAPIキーを作成して認証に利用してください。ロールベースのAPI認証情報はEMQX Enterpriseエディションのみ利用可能です。

:::

#### APIキー認証の例

APIキーとシークレットキーを取得したら、APIキーをユーザー名、シークレットキーをパスワードとしてベーシック認証を行います。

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

APIキー認証の代替として、ベアラートークンを使用してEMQX REST APIへ安全かつプログラム的にアクセスできます。ベアラートークンを取得するには、以下のログインAPIエンドポイントにリクエストを送信します。

#### ベアラートークンの取得

ベアラートークンを取得するには、以下のエンドポイントにHTTP `POST` リクエストを送信します：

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

レスポンスにベアラートークンが含まれ、APIリクエストの認証に使用可能です。

#### ベアラートークンを使った認証

取得したベアラートークンは、APIリクエストの `Authorization` ヘッダーに以下のように含めます：

```bash
--header "Authorization: Bearer <your-token>"
```

## APIキー管理

このセクションでは、APIキーの作成・管理方法およびロールやスコープの設定について説明します。

### APIキーの作成

#### ダッシュボード

ダッシュボードの **System** -> **API Key** から手動でAPIキーを作成できます：

1. 右上の **+ Create** ボタンをクリックし、APIキー作成ダイアログを開きます。
2. APIキーの詳細を設定します：
   - **Name**（必須）：APIキーの名前を入力します。
   - **Expire At**：空欄の場合は期限なしとなります。
   - **Enabled**：デフォルトで有効です。
   - **Role**：ロールを選択（任意、EMQX Enterpriseのみ）。[ロールと権限](#roles-and-permissions)を参照してください。
   - **Scopes**：付与するスコープを選択（任意）。指定しない場合は選択したロールのデフォルトスコープが適用されます。[APIスコープ](#api-scopes)を参照してください。
   - **Note**：任意で説明を入力できます。
3. **Confirm** をクリックすると、APIキーとシークレットキーが **作成成功** ダイアログに表示されます。

   ::: warning 重要

   APIキーとシークレットキーはこの時点で必ず保存してください。シークレットキーは再度表示されません。

   :::

4. **Close** をクリックしてダイアログを閉じます。

キー名をクリックすると詳細を確認でき、**Edit** ボタンで有効期限、状態、ロール、スコープ、説明の変更が可能です。**Delete** ボタンでキーを削除できます。

#### ブートストラップファイル

ブートストラップファイルを使ってAPIキーを作成することも可能です。`emqx.conf` に以下の設定を追加し、ファイルの場所を指定します：

```bash
api_key {
  bootstrap_file = "etc/default_api_key.conf"
}
```

指定したファイルに、複数のAPIキーを以下の形式で改行区切りで記述します：

```
{API Key}:{Secret Key}:{?Role}:{?Scopes}
```

- **API Key**：任意の文字列でキー識別子。
- **Secret Key**：ランダムな文字列をシークレットキーとして使用。
- **Role（任意）**：キーの[ロール](#roles-and-permissions)を指定。Enterprise版のみ有効。
- **Scopes（任意）**：キーがアクセス可能な[APIスコープ](#api-scopes)をカンマ区切りで指定。省略時はロールのデフォルトスコープが適用されます。AdministratorやViewerは10個のAPIキー用スコープ、Publisherは `publish` がデフォルトです。ログイン専用スコープ（`user_management`、`mfa_management`、`sso_management`、`api_key_management`）はAPIキーには無効です。これらが含まれる場合、EMQXは削除して警告ログを出力し、キーの作成・更新を続行します。EMQX 5.10.5以降、`system` と他の有効なAPIキー用スコープが混在する場合、`system` を削除し他のスコープを保持、警告ログを出力し続行します。

例：

```bash
my-app:AAA4A275-BEEC-4AF8-B70B-DAAC0341F8EB
ec3907f865805db0:Ee3taYltUKtoBVD9C3XjQl9C6NXheip8Z9B69BpUv5JxVHL:viewer
foo:3CA92E5F-30AB-41F5-B3E6-8D7E213BE97E:publisher
integration-svc:6f1a9f2d09c84e6b:viewer:monitoring,cluster_operations
rules-mgr:2b8e4a1c9d7e4f3b:administrator:data_integration,access_control
```

この方法で作成したAPIキーは無期限で有効です。

EMQX起動時にファイル内のデータをAPIキーリストに追加します。既存のAPIキーがある場合は、シークレットキー、ロール、スコープが更新されます。

### ロールと権限

REST APIはロールベースアクセス制御を実装しています。APIキー作成時に以下の3つのプリセットロールのいずれかを割り当てられます：

- **Administrator**：すべてのリソースにアクセス可能で、ロール未指定時のデフォルトです。ロール識別子は `administrator`。
- **Viewer**：読み取り専用のリソースとデータに `GET` リクエストでアクセス可能ですが、セキュリティに関わる操作は除きます。ロール識別子は `viewer`。
  - **設定のエクスポート**：`GET /api/v5/configs` から未編集のHOCON形式を取得できるのは管理者のみです。`text/plain` をネゴシエートするリクエスト（`Accept: */*` や `Accept` ヘッダーなしも含む）はViewerに対し `403`（`UNAUTHORIZED_ROLE`）を返します。`Accept: application/json` を設定すると編集済みのJSON形式を取得できます。
  - **バックアップファイル**：Viewerは `GET /api/v5/data/files` でバックアップファイル一覧を取得可能ですが、`GET /api/v5/data/files/:filename` でのバックアップアーカイブのダウンロードはできません。ダウンロードリクエストは `403`（`UNAUTHORIZED_ROLE`）を返します。
- **Publisher**：MQTTメッセージのパブリッシュ専用に設計されたロールで、メッセージパブリッシュ関連APIのみアクセス可能です。ロール識別子は `publisher`。

::: tip 注意
`publisher` ロールのAPIキーは `publish` スコープのみ許容します。スコープを割り当てる際、`publish` 以外のスコープを指定するとHTTP 400が返されます。ロールを `publisher` に変更する場合は、同時に `"scopes": ["publish"]` または空リストをリクエストに含めてください。そうしないと既存スコープに `publish` 以外がある場合、リクエストは拒否されます。
:::

### APIスコープ

スコープはAPIキーごとの権限の次元で、キーがアクセス可能なREST APIの業務領域を宣言します。スコープと[ロールと権限](#roles-and-permissions)は独立しており、両方のチェックを通過する必要があります。これにより二層のアクセス制御が形成されます：

| 次元 | 目的 | 粒度 |
| --- | --- | --- |
| **ロール** | HTTPメソッドの制限（読み取り専用、書き込み、パブリッシュ専用など） | リクエストアクション |
| **スコープ** | APIドメインの制限（クライアント、ルール、モニタリングなど） | リソース領域 |

すべてのリクエストはロールチェックとスコープチェックの両方を通過しなければなりません。スコープにより、必要最低限の権限のみを統合に付与できます。

::: tip
スコープ名はEMQXのアップグレードを跨いでも変更されない安定した識別子です。OpenAPIタグが変更されても、同じスコープを持つキーは引き続き動作します。
:::

#### 組み込みAPIキー用スコープ

EMQX 5.10では、APIキー用に以下の10個のスコープを提供しています：

| スコープ | 名称 | 代表的なAPI領域 |
| --- | --- | --- |
| `connections` | 接続管理 | `/clients`, `/subscriptions`, `/topics`, `/banned`, `/retainer`, `/file_transfer`, `/mqtt/delayed`, `/mqtt/topic_rewrite`, ... |
| `publish` | メッセージパブリッシュ | `/publish`, `/publish/bulk` |
| `data_integration` | データ統合 | `/rules`, `/connectors`, `/actions`, `/schema_registry`, `/schema_validations`, `/message_transformations`, `/exhooks`, `/ai/*` |
| `access_control` | アクセス制御 | `/authentication`, `/authorization/*` |
| `gateways` | プロトコルゲートウェイ | `/gateways`, `/coap/*`, `/lwm2m/*`, `/gcp_devices`, ... |
| `monitoring` | モニタリングデータ | `/metrics`, `/stats`, `/monitor*`, `/alarms`, `/trace`, `/slow_subscriptions`, `/telemetry`, `/prometheus/{auth,stats,data_integration,...}`, ... |
| `cluster_operations` | クラスター操作 | `/cluster*`, `/nodes`, `/load_rebalance`, `/node_eviction`, `/mt/*`, ... |
| `system` | システム設定 | `/configs*`, `/listeners*`, `/plugins*`, `/ds/*`, `/data/*`, `/status`, `/relup`, `/opentelemetry*`, `/prometheus`, ... |
| `audit` | 監査ログ | `/audit` |
| `license` | ライセンス | `/license*` |

::: warning 重要

EMQXは `system`、`user_management`、`api_key_management`、`sso_management` を管理者相当のスコープ（検証メッセージでは「特権スコープ」）として分類しています。これらのスコープを制限付きスコープと組み合わせても、アカウントの実効権限は減りません。上記4つのうち、APIキーに割り当て可能なのは `system` のみで、他3つは[ログイン専用スコープ](#login-only-scopes)に該当します。`mfa_management` は管理者相当スコープではありません。

EMQX 5.10.5以降、REST APIまたはダッシュボードでAPIキーを作成・更新する際、明示的に指定するスコープリストは `system` 単独か、`system` を含まないスコープ群のいずれかでなければなりません。混在するリストを指定するとHTTP 400で拒否され、エラーメッセージは `Privilege scopes cannot be combined with other scopes` で始まります。拒否された作成リクエストはキーを作成せず、拒否された更新リクエストはキーを変更しません。スコープを省略または空リスト `[]` はこの制限に該当しません。

EMQX 5.10.5以前に作成された混在スコープのAPIキーは引き続き有効で、`system` は有効なままです。次回の明示的なスコープ指定更新時に、`system` 単独か `system` を含まないスコープ群に分割する必要があります。

:::

#### ログイン専用スコープ

10個のAPIキー用スコープに加え、ダッシュボードログインユーザーにはブラウザセッション専用の4つのログイン専用スコープがあり、APIキーには割り当てられません。これらのスコープの割り当てと適用については[ログインユーザースコープ](./dashboard/system.md#login-user-scopes)を参照してください。

| スコープ | 必要ロール | 目的 |
| --- | --- | --- |
| `user_management` | Administrator | ダッシュボードユーザー管理 |
| `sso_management` | Administrator | SSOバックエンドおよびSSOユーザーレコード管理 |
| `api_key_management` | Administrator | APIキー管理 |
| `mfa_management` | 任意 | 自身のMFA管理。管理者は他ユーザーのMFAも管理可能 |

ダッシュボードログイン、SSOコールバック、APIキー管理エンドポイント（例：`/api_key`）は、APIキー認証を受け付けません。これはダッシュボードのセキュリティ境界であり、スコープモデルとは無関係です。

#### `scopes` のデフォルト動作

APIキーの `scopes` フィールドは以下の動作をします：

| コンテキストまたは値 | 意味 |
| --- | --- |
| 作成時に省略 | 選択したロールのデフォルトスコープを使用：AdministratorまたはViewerは10個のAPIキー用スコープ、Publisherは `publish`。 |
| 更新時に省略 | キーの現在のスコープ設定を維持。 |
| **空リスト** `[]` | スコープ保護されたすべてのエンドポイントへのアクセスを拒否。マッピングされていないまたは公開エンドポイントは引き続きアクセス可能。 |
| **明示的リスト**（例：`["monitoring", "cluster_operations"]`） | 指定されたスコープの保護されたエンドポイントのみアクセス可能。 |

スコープ未対応の旧バージョンからアップグレードしたAPIキーは、レガシーの未設定スコープ値を保持できます。互換性のため、この値はAPIキーがアクセス可能なすべてのエンドポイントへのアクセスを許可します。

ブートストラップエントリでスコープを省略した場合、EMQXはロールのデフォルトスコープを保存します。

#### 利用可能スコープの一覧取得

EMQXは利用可能なスコープを照会するための2つのエンドポイントを提供しています：

- `GET /api/v5/api_key_scopes`：APIキーに割り当て可能な10個のスコープを返します。APIキー認証が必要です。
- `GET /api/v5/user_scopes`：ダッシュボードログインユーザーが利用可能なすべてのスコープ（ログイン専用スコープ含む）を返します。ベアラートークン認証が必要です。

```bash
# APIキー用スコープ
curl -u "$API_KEY:$API_SECRET" http://localhost:18083/api/v5/api_key_scopes

# ログインユーザースコープ（ベアラートークン必要）
curl -H "Authorization: Bearer $TOKEN" http://localhost:18083/api/v5/user_scopes
```

#### スコープの割り当て

スコープは以下のいずれかの方法で割り当て可能です：

- **ダッシュボード**：**System** -> **API Key** でキー作成・編集時に付与するスコープを選択。
- **REST API**：キー作成・更新時のリクエストボディに `"scopes": ["monitoring", "cluster_operations"]` を含める。
- **ブートストラップファイル**：各行の4番目のセグメントにカンマ区切りでスコープリストを指定（例：`my-app:my-secret:administrator:monitoring,cluster_operations`）。

## ページネーション

大量のデータを扱う一部のAPIではページネーション機能が提供されています。データの特性に応じて2種類のページネーション方法があります。

### ページ番号によるページネーション

ページネーション対応APIの多くは、`page`（ページ番号）と `limit`（ページサイズ）パラメータで制御します。最大ページサイズは `10000` です。`limit` を指定しない場合はデフォルトで `100` となります。

例：

```bash
GET /clients?page=1&limit=100
```

レスポンスの `meta` フィールドにページネーション情報が含まれます。EMQXは検索条件付きリクエストの総データ数を予測できないため、`meta.hasnext` フィールドで次ページの有無を示します：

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

### カーソルによるページネーション

データが急速に変化し、ページ番号によるページネーションが非効率なAPIでは、カーソルページネーションを使用します。

`position` または `cursor`（開始位置）パラメータでデータの開始位置を指定し、`limit`（ページサイズ）パラメータで開始位置から読み込む件数を指定します。最大ページサイズは `10000` です。`limit` を指定しない場合はデフォルトで `100` となります。

例：

```bash
GET /clients/{clientid}/mqueue_messages?position=1716187698257189921_0&limit=100
```

レスポンスの `meta` フィールドにページネーション情報が含まれ、`meta.position` または `meta.cursor` に次ページの開始位置が示されます：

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

このページネーション方法は、データの変動が激しいシナリオで連続性と効率性を確保します。

## エラーコード

HTTPレスポンスステータスコードに加え、EMQXは特定のエラーを識別するためのエラーコード一覧を定義しています。

エラー発生時は、BodyにJSON形式でエラーコードが返されます：

```bash
# GET /clients/foo

{
  "code": "RESOURCE_NOT_FOUND",
  "reason": "Client id not found"
}
```

| エラーコード                                   | 説明                                                         |
| ---------------------------------------------- | ------------------------------------------------------------ |
| WRONG_USERNAME_OR_PWD                          | ユーザー名またはパスワードが間違っています                   |
| WRONG_USERNAME_OR_PWD_OR_API_KEY_OR_API_SECRET | ユーザー名＆パスワードまたはAPIキー＆シークレットが間違っています |
| BAD_REQUEST                                    | リクエストパラメータが不正です                               |
| NOT_MATCH                                      | 条件が一致しません                                           |
| ALREADY_EXISTS                                 | リソースが既に存在します                                     |
| BAD_CONFIG_SCHEMA                              | 設定データが不正です                                        |
| BAD_LISTENER_ID                                | リスナーIDが不正です                                        |
| BAD_NODE_NAME                                  | ノード名が不正です                                          |
| BAD_RPC                                        | RPC失敗。クラスター状態および要求されたノード状態を確認してください |
| BAD_TOPIC                                      | トピック構文エラー。トピックはMQTTプロトコル標準に準拠する必要があります |
| EXCEED_LIMIT                                   | 作成しようとしたリソースが最大または最小制限を超えています     |
| INVALID_PARAMETER                              | リクエストパラメータが不正または境界値を超えています          |
| CONFLICT                                       | リクエストリソースが競合しています                           |
| NO_DEFAULT_VALUE                               | リクエストパラメータにデフォルト値が使用されていません       |
| DEPENDENCY_EXISTS                              | リソースが他のリソースに依存しています                       |
| MESSAGE_ID_SCHEMA_ERROR                        | メッセージIDの解析エラー                                     |
| INVALID_ID                                     | IDスキーマが不正です                                        |
| MESSAGE_ID_NOT_FOUND                           | メッセージIDが存在しません                                  |
| NOT_FOUND                                      | リソースが見つかりません                                    |
| CLIENTID_NOT_FOUND                             | クライアントIDが見つかりません                              |
| CLIENT_NOT_FOUND                               | クライアントが見つかりません（通常はMQTTクライアントではありません） |
| RESOURCE_NOT_FOUND                             | リソースが見つかりません                                    |
| TOPIC_NOT_FOUND                                | トピックが見つかりません                                    |
| USER_NOT_FOUND                                 | ユーザーが見つかりません                                    |
| INTERNAL_ERROR                                 | サーバ内部エラー                                           |
| SERVICE_UNAVAILABLE                            | サービス利用不可                                           |
| SOURCE_ERROR                                   | ソースエラー                                               |
| UPDATE_FAILED                                  | 更新失敗                                                 |
| REST_FAILED                                    | ソースまたは設定のリセット失敗                             |
| CLIENT_NOT_RESPONSE                            | クライアントが応答しません                                 |
