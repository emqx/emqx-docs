# ダッシュボードのセキュリティ

このページでは、EMQXダッシュボードのセキュリティ関連機能について説明します。内容はログイン認証、パスワード管理、アカウントロック、HTTPSアクセス、およびロールベースアクセス制御を含みます。

## 初回ログイン

新規にEMQXをインストールした場合、ダッシュボードを <http://localhost:18083/> で開き、デフォルトの認証情報（ユーザー名 `admin`、パスワード `public`）でログインしてください。

初回ログイン時にシステムはデフォルト認証情報の使用を検知し、先にパスワード変更を強制します。新しいパスワードは元のものと異なる必要があり、`public` の再使用は推奨されません。

## URLによるトークンベースログイン

EMQX 5.6.0以降、ダッシュボードは認証情報をURLに埋め込むトークンベースのログインをサポートしています。これはユーザーが手動で認証情報を入力せずに自動ログインできるシームレスなリダイレクトや統合シナリオに便利です。

### 利用方法

1. `/login` エンドポイントで認証トークンを取得します。レスポンスにユーザー名が含まれないため、JSONペイロードに手動で追加してからBase64エンコードしてください。以下のコマンドはトークン取得、ユーザー名挿入、Base64エンコードを一括で行います。

   ```bash
   curl -s -X POST "http://127.0.0.1:18083/api/v5/login" \
     -H 'accept: application/json' \
     -H 'Content-Type: application/json' \
     -d '{"username": "admin","password": "public"}' | jq '.username = "admin"' | base64
   ```

2. エンコードした文字列を `login_meta` クエリパラメータに埋め込み、ログインURLを作成します。

   EMQX **5.6.0未満**の場合：

   ```bash
   http://localhost:18083?login_meta=BASE64_ENCODED_STRING
   ```

   これによりデフォルトのクラスター概要ページにリダイレクトされます。

   EMQX **5.6.0以降**の場合：

   ```bash
   http://localhost:18083/#/dashboard/overview?login_meta=BASE64_ENCODED_STRING
   ```

   ログイン後の遷移先ページを指定できます。

トークンは安全に取り扱い、有効期限やスコープ制限を適切に設定してください。

## パスワードリセット

ダッシュボードユーザーのパスワードは `admins` CLIコマンドでリセット可能です。詳細は [CLI - admins](./cli.md#admins) を参照してください。

```bash
./bin/emqx ctl admins passwd <Username> <Password>
```

## パスワード有効期限

ダッシュボードのログインパスワードが設定された `password_expired_time` を超えて使用されている場合、次回ログイン時に新しいパスワードの設定を促されます。**Administrator** ロールのユーザーは [REST API](../guides/api.md) を通じてこの設定を更新可能です。

**例**：パスワード有効期限を1日に設定する場合：

```bash
curl -X 'PUT' \
  'http://admin:ppp@localhost:18083/api/v5/configs/dashboard' \
  -H 'accept: application/json' \
  -H 'Content-Type: application/json' \
  -d '{"password_expired_time": "1d"}'
```

`password_expired_time` の設定可能な値の一覧は [ダッシュボード設定](./configuration/dashboard.md) をご覧ください。

## アカウントロックと解除

ダッシュボードは5分間に連続して5回ログイン失敗が発生するとユーザーアカウントをロックします。ロック状態は10分間続き、その後自動的に解除されます。

**Administrator** ロールのユーザーはCLIでパスワードをリセットすることで、いつでも手動でアカウントを解除できます。

```bash
./bin/emqx ctl admins passwd <Username> <NewPassword>
```

管理者はバックエンド設定でロック時間や失敗試行回数の閾値を調整可能です。該当設定は [ダッシュボード設定](./configuration/dashboard.md) の `unsuccessful_login_max_attempts`、`unsuccessful_login_lock_duration`、`unsuccessful_login_interval` を参照してください。

## ダッシュボードのHTTPS有効化

デフォルトではダッシュボードはHTTPのポート `18083` で待ち受けています。HTTPSでダッシュボードを提供するには、TLS証明書と秘密鍵を設定したHTTPSリスナーを構成してください。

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

HTTPリスナーを無効化し、HTTPSのみのアクセスに制限するにはHTTPのバインドポートを `0` に設定します。

```hocon
dashboard {
  listeners {
    http {
      bind = 0
    }
  }
}
```

リスナーおよびTLSの詳細設定は [ダッシュボード設定](./configuration/dashboard.md) をご覧ください。

## ロールベースアクセス制御

EMQX 5.3以降、ダッシュボードユーザーには操作権限を制御する2種類のロールが割り当てられます。ユーザー作成時に **システム > ユーザー** ページでロールを選択可能です。

| ロール | 権限 |
|---|---|
| **Administrator** | クライアント管理、システム設定、APIキー、ユーザー管理など、EMQXの全機能とリソースへのフルアクセス権を持ちます。 |
| **Viewer** | 許可されたデータや設定の閲覧のみ可能で、作成・変更・削除はできません。EMQX 6.0.5以降では、グローバル管理者のみが[プレーンテキストのHOCON設定をエクスポート](./api.md#roles-and-permissions)可能です。ビューアーは[バックアップファイル一覧の閲覧](./backup-restore.md#manage-backup-files-in-dashboard)はできますが、バックアップファイルのダウンロードは管理者のみ可能です。 |

::: tip
セキュリティ上の理由から、ダッシュボードユーザーはREST API認証には使用できません（EMQX 5.0.0以降）。プログラムからのアクセスには [APIキー](./api-keys.md) をご利用ください。
:::

ユーザー管理の詳細は [システム > ユーザー](./dashboard/system.md#users) を参照してください。
