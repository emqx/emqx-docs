# ダッシュボードのセキュリティ

このページでは、EMQXダッシュボードのセキュリティ関連機能について説明します。内容はログイン認証、パスワード管理、アカウントロック、HTTPSアクセス、およびロールベースのアクセス制御を含みます。

## 初回ログイン

新規にEMQXをインストールした場合、<http://localhost:18083/> でダッシュボードを開き、デフォルトの認証情報（ユーザー名 `admin`、パスワード `public`）でログインしてください。

初回ログイン時に、システムはデフォルトの認証情報を使用していることを検出し、先にパスワード変更を強制します。新しいパスワードは元のものと異なる必要があり、`public` の再使用は推奨されません。

## URLによるトークンベースログイン

EMQX 5.6.0以降、ダッシュボードはURLに認証情報を埋め込むトークンベースのログインをサポートしています。これは、ユーザーが手動で認証情報を入力せずに自動的にログインできるシームレスなリダイレクトや統合シナリオに便利です。

### 利用方法

1. `/login` エンドポイントを使って認証トークンを取得します。レスポンスにはユーザー名が含まれないため、JSONペイロード全体をエンコードする前に手動でユーザー名を追加してください。以下のコマンドは、トークンの取得、ユーザー名の挿入、Base64エンコードを一度に実行します。

   ```bash
   curl -s -X POST "http://127.0.0.1:18083/api/v5/login" \
     -H 'accept: application/json' \
     -H 'Content-Type: application/json' \
     -d '{"username": "admin","password": "public"}' | jq '.username = "admin"' | base64
   ```

2. エンコードした文字列を `login_meta` クエリパラメータに埋め込んでログインURLを作成します。

   EMQXのバージョンが **5.6.0未満** の場合：

   ```bash
   http://localhost:18083?login_meta=BASE64_ENCODED_STRING
   ```

   これによりデフォルトのクラスター概要ページにリダイレクトされます。

   EMQX **5.6.0以降** の場合：

   ```bash
   http://localhost:18083/#/dashboard/overview?login_meta=BASE64_ENCODED_STRING
   ```

   ログイン後に表示するページを指定できます。

トークンは安全に取り扱い、有効期限やスコープの制限を適切に設定してください。

## パスワードリセット

ダッシュボードユーザーのパスワードは `admins` CLIコマンドでリセットできます。詳細は[CLI - admins](./cli.md#admins)を参照してください。

```bash
./bin/emqx ctl admins passwd <Username> <Password>
```

## パスワード有効期限

ダッシュボードのログインパスワードが設定された `password_expired_time` を超えて使用されている場合、次回ログイン時に新しいパスワードの設定を促されます。**Administrator** ロールのユーザーは、[REST API](../guides/api.md)を通じてこの設定を更新することも可能です。

**例**：パスワード有効期限を1日に設定する場合：

```bash
curl -X 'PUT' \
  'http://admin:ppp@localhost:18083/api/v5/configs/dashboard' \
  -H 'accept: application/json' \
  -H 'Content-Type: application/json' \
  -d '{"password_expired_time": "1d"}'
```

`password_expired_time` の全オプションについては、[ダッシュボード設定](./configuration/dashboard.md)を参照してください。

## アカウントロックと解除

ダッシュボードは、5分間に連続して5回ログイン失敗が発生するとユーザーアカウントをロックします。アカウントは10分間ロックされた後、自動的に解除されます。

**Administrator** ロールのユーザーは、CLIを使っていつでもパスワードをリセットすることで手動でアカウントを解除できます。

```bash
./bin/emqx ctl admins passwd <Username> <NewPassword>
```

また、管理者はバックエンド設定でロック時間や失敗試行回数の閾値を調整可能です。該当設定（`unsuccessful_login_max_attempts`、`unsuccessful_login_lock_duration`、`unsuccessful_login_interval`）は[ダッシュボード設定](./configuration/dashboard.md)を参照してください。

## ダッシュボードのHTTPS有効化

デフォルトでは、ダッシュボードはHTTPポート `18083` で待ち受けています。HTTPSでダッシュボードを提供するには、TLS証明書とキーを指定してHTTPSリスナーを設定してください。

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

HTTPリスナーを無効化してHTTPSのみのアクセスを強制するには、HTTPのバインドポートを `0` に設定します。

```hocon
dashboard {
  listeners {
    http {
      bind = 0
    }
  }
}
```

リスナーおよびTLSオプションの詳細は[ダッシュボード設定](./configuration/dashboard.md)を参照してください。

## ロールベースアクセス制御

EMQX 5.3以降、ダッシュボードユーザーには2つの事前定義されたロールのいずれかが割り当てられ、操作可能な範囲が制御されます。ユーザー作成時に **System > Users** ページでロールを選択できます。

| ロール | 権限 |
|---|---|
| **Administrator** | クライアント管理、システム設定、APIキー、ユーザー管理など、EMQXのすべての機能とリソースにフルアクセス可能です。 |
| **Viewer** | EMQXのデータおよび設定を読み取り専用でアクセスできます。閲覧時には編集不可のJSON設定が表示され、バックアップ一覧の参照が可能です。編集可能なHOCON設定のエクスポートやバックアップアーカイブのダウンロードはAdministratorロールが必要です。 |

::: tip
セキュリティ上の理由から、EMQX 5.0.0以降、ダッシュボードユーザーはREST API認証に使用できません。プログラムによるアクセスには[APIキー](./api-keys.md)を使用してください。
:::

ユーザー管理の詳細は[System > Users](./dashboard/system.md#users)を参照してください。
