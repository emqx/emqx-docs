# ダッシュボードのセキュリティ

このページは、EMQX ダッシュボードへのアクセスを設定および保護する管理者および運用担当者向けです。初回ログイン、ローカルユーザー認証方式、トークンベースのログイン、パスワード管理、アカウントロック、HTTPS、およびロールベースアクセス制御について説明します。

## 初回ログイン

新規に EMQX をインストールした場合、<http://localhost:18083/> でダッシュボードを開き、デフォルトの認証情報（ユーザー名 `admin`、パスワード `public`）でログインしてください。

初回ログイン後、システムはデフォルト認証情報の使用を検出し、先に進む前にパスワード変更を強制します。新しいパスワードは元のものと異なる必要があり、`public` を再度使用することは推奨されません。

## ローカルダッシュボードユーザーの認証方式の設定

EMQX 6.3.1 以降、EMQX はローカルダッシュボードユーザー向けに SCRAM-SHA-256 チャレンジレスポンスのエンドポイントを提供しています。SCRAM とパスワードベースのログインは同じローカルユーザー認証情報を認証し、ダッシュボードのベアラートークンを発行します。SCRAM では、クライアントは HTTP リクエストボディにパスワードを送信せずにパスワードを知っていることを証明します。

### 認証モードの選択

`dashboard.password_login` を設定して受け入れる認証方式を選択します：

- `both`：SCRAM-SHA-256 とパスワードベースの `POST /api/v5/login` リクエストの両方を受け入れます。これはデフォルト値です。
- `scram_only`：SCRAM-SHA-256 のみを受け入れます。パスワードベースのエンドポイントは HTTP `403` とエラーコード `PASSWORD_LOGIN_DISABLED` を返します。

### SCRAM のみモードの準備

ローリングアップグレード中は `both` のままにしてください。すべての EMQX ノードおよびローカルダッシュボードユーザー認証情報でサインインするクライアントが SCRAM をサポートしていることを確認してから `scram_only` に設定します。ローカルダッシュボードユーザー認証情報でベアラートークンを取得するスクリプトやサードパーティクライアントは、`POST /api/v5/login/challenge` と `POST /api/v5/login/verify` に移行する必要があります。EMQX 管理 REST API のみを呼び出すプログラムは API キーを使用できます。

EMQX がサーバーログでローカルユーザーのパスワード移行が必要であると報告した場合は、`scram_only` を有効にする前に[パスワードをリセット](#reset-password)してください。

組み込みの API Spec Explorer のログインページはデフォルトで SCRAM を使用します。セキュアコンテキストの要件については [ブラウザアクセス](./api.md#browser-access) を参照してください。SCRAM の完全なフローについては [SCRAM-SHA-256 でベアラートークンを取得する](./api.md#obtain-a-bearer-token-with-scram-sha-256) をご覧ください。

設定の詳細は [ダッシュボード設定](./configuration/dashboard.md) を参照してください。

## URL 経由のトークンベースログイン

EMQX 5.6.0 以降、ダッシュボードは URL に認証情報を埋め込むトークンベースのログインをサポートしています。これは、ユーザーが手動で認証情報を入力せずに自動的にログインするシームレスなリダイレクトや統合シナリオに便利です。

トークンベースログインは既存のダッシュボードのベアラートークンを使用し、別の認証情報タイプではありません。

EMQX ダッシュボードは管理 REST API を使用してデータを取得し管理操作を実行します。トークンベースログイン後、ダッシュボードはベアラートークンでこれらの API リクエストを認証します。

### ダッシュボードトークンの取得

`dashboard.password_login` が `both` に設定されている場合、パスワードベースの `/login` エンドポイントからトークンを取得できます。レスポンスにはユーザー名が含まれないため、トークンを取得後にユーザー名を手動で追加し、完全な JSON ペイロードをエンコードしてください。以下のコマンドはトークンをリクエストし、ユーザー名を追加し、改行なしの Base64 にエンコードし、URL で使用できるようにパーセントエンコードします：

```bash
curl -s -X POST "http://127.0.0.1:18083/api/v5/login" \
  -H 'accept: application/json' \
  -H 'Content-Type: application/json' \
  -d '{"username": "admin","password": "public"}' \
  | jq -c '.username = "admin"' \
  | base64 \
  | tr -d '\n' \
  | jq -sRr @uri
```

`dashboard.password_login` が `scram_only` に設定されている場合は、[SCRAM-SHA-256 でトークンを取得](./api.md#obtain-a-bearer-token-with-scram-sha-256)してください。SCRAM レスポンスにユーザー名を追加し、改行なしの Base64 にエンコードし、パーセントエンコードしてログイン URL を構築します。

### ログイン URL の構築

パーセントエンコード済みの Base64 値を `login_meta` クエリパラメータに埋め込みます。

EMQX バージョン **5.6.0 未満** の場合：

```bash
http://localhost:18083?login_meta=URL_ENCODED_BASE64_STRING
```

これはデフォルトのクラスター概要ページにリダイレクトします。

EMQX **5.6.0 以降** の場合：

```bash
http://localhost:18083/#/dashboard/overview?login_meta=URL_ENCODED_BASE64_STRING
```

ログイン後の遷移先ページを指定できます。

トークンは安全に取り扱い、有効期限やスコープの制限を適切に設定してください。

## パスワード管理

### パスワードのリセット

`admins` CLI コマンドでダッシュボードユーザーのパスワードをリセットできます。詳細は [CLI - admins](./cli.md#admins) を参照してください。

```bash
./bin/emqx ctl admins passwd <Username> <Password>
```

### パスワード有効期限

ダッシュボードのログインパスワードが設定された `password_expired_time` を超えて使用された場合、次回ログイン時に新しいパスワードの設定を促されます。**Administrator** ロールのユーザーは [REST API](../guides/api.md) を通じてこの設定を更新できます。

**例**：パスワード有効期限を1日に設定する場合：

```bash
curl -X 'PUT' \
  'http://admin:ppp@localhost:18083/api/v5/configs/dashboard' \
  -H 'accept: application/json' \
  -H 'Content-Type: application/json' \
  -d '{"password_expired_time": "1d"}'
```

`password_expired_time` の全オプションは [ダッシュボード設定](./configuration/dashboard.md) を参照してください。

## アカウントロックとロック解除

ダッシュボードは、5分間に5回連続でログイン失敗が発生するとユーザーアカウントをロックします。アカウントは10分間ロックされ、その後自動的に解除されます。

**Administrator** ロールのユーザーは、CLI でユーザーのパスワードをリセットしていつでも手動でアカウントを解除できます：

```bash
./bin/emqx ctl admins passwd <Username> <NewPassword>
```

管理者はバックエンド設定でロック時間や失敗試行回数の閾値を調整できます。関連設定（`unsuccessful_login_max_attempts`、`unsuccessful_login_lock_duration`、`unsuccessful_login_interval`）は [ダッシュボード設定](./configuration/dashboard.md) を参照してください。

## ダッシュボードの HTTPS 有効化

デフォルトでは、ダッシュボードは HTTP ポート `18083` で待ち受けます。HTTPS でダッシュボードを提供するには、TLS 証明書とキーを指定して HTTPS リスナーを設定します：

```hocon
dashboard {
  listeners {
    https {
      bind = "0.0.0.0:18084"
      ssl_options {
        certfile = "${EMQX_ETC_DIR}/certs/cert.pem"
        keyfile  = "${EMQX_ETC_DIR}/certs/key.pem"
      }
    }
  }
}
```

HTTP リスナーを無効化し HTTPS のみのアクセスを強制するには、HTTP バインドポートを `0` に設定します：

```hocon
dashboard {
  listeners {
    http {
      bind = 0
    }
  }
}
```

リスナーおよび TLS オプションの詳細は [ダッシュボード設定](./configuration/dashboard.md) を参照してください。

## ロールベースアクセス制御

EMQX 5.3 以降、ダッシュボードユーザーには操作権限を制御する2つの事前定義ロールのいずれかが割り当てられます。ユーザー作成時に **システム > ユーザー** ページでロールを選択できます。

| ロール | 権限 |
|---|---|
| **Administrator** | クライアント管理、システム設定、API キー、ユーザー管理を含むすべての EMQX 機能とリソースへのフルアクセス。 |
| **Viewer** | 許可されたデータおよび設定の読み取り専用アクセス。データの作成、変更、削除はできません。EMQX 6.3.3 以降、グローバル管理者のみが[プレーンテキストの HOCON 設定をエクスポート](./api.md#roles-and-permissions)できます。ビューアーは[バックアップファイル一覧を閲覧](./backup-restore.md#manage-backup-files-in-dashboard)できますが、バックアップファイルのダウンロードは管理者のみ可能です。 |

::: tip
ダッシュボードのユーザー名とパスワードは REST API リクエストの Basic 認証資格情報として直接使用できません。プログラムによるアクセスには、[API キー](./api-keys.md) を使用するか、ダッシュボードのログインフローで短期間のベアラートークンを取得してください。長時間稼働するサービスや無人の自動化には API キーを推奨します。
:::

ユーザー管理の詳細は [システム > ユーザー](./dashboard/system.md#users) を参照してください。
