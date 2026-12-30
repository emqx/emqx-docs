---
description: "EMQX が MQTT クライアントのパスワードを検証する場所を選択し、パスワード認証バックエンドを設定するための前提条件を確認します。"
---

# パスワード認証バックエンドを選択する

MQTT クライアントが CONNECT パケットでユーザー名またはクライアント ID とパスワードを送信する場合は、パスワード認証を使用します。EMQX がこれらの認証情報を検証する場所を選択して、対応する設定ガイドに従ってください。

パスワード認証は身元を確認します。パブリッシュとサブスクライブを制御するには、[認可](../authorization/index.md)を別途設定します。

<a id="choose-where-credentials-live"></a>

## 認証情報の保存先を選択する

| 状況 | 参照先 | EMQX がチェックする内容 |
| --- | --- | --- |
| EMQX に MQTT ユーザーを保存して管理したい。 | [組み込みデータベース](built-in-database.md) | 提供されたパスワードと、EMQX ダッシュボードまたは REST API で管理される認証情報を照合します。 |
| アプリケーションがすでに MySQL に認証情報を保存している。 | [MySQL](../../guides/access-control/authn/mysql.md) | SQL クエリで選択したパスワードハッシュ。 |
| アプリケーションがすでに PostgreSQL に認証情報を保存している。 | [PostgreSQL](../../guides/access-control/authn/postgresql.md) | SQL クエリで選択したパスワードハッシュ。 |
| ID レコードが MongoDB のドキュメントである。 | [MongoDB](../../guides/access-control/authn/mongodb.md) | ドキュメントフィルターで選択したパスワードハッシュ。フィールド名は設定できます。 |
| 認証情報が Redis のハッシュである。 | [Redis](../../guides/access-control/authn/redis.md) | `HGET` または `HMGET` コマンドで返されるフィールド。 |
| ユーザーが LDAP ディレクトリに存在する。 | [LDAP](../../guides/access-control/authn/ldap.md) | クライアントのパスワードを使用する LDAP バインド、またはディレクトリから取得した対応形式のパスワードハッシュ。 |
| アプリケーションが認証結果を決定する。 | [HTTP サービス](../../guides/access-control/authn/http.md) | EMQX の HTTP レスポンス仕様に従ってサービスから返される認証結果。 |

外部データベースの場合、設定したデータベースのユーザー名は EMQX のサービスアカウントです。MQTT のユーザー名は認証対象のデバイスやアプリケーションを識別します。これらは別の認証情報です。

<a id="before-enabling-a-backend"></a>

## バックエンドを有効にする前に

1. ID フィールドを選択します。ユーザー名は認証アカウントを識別し、クライアント ID はクライアントとその MQTT セッションを識別します。ID 管理モデルに合ったフィールドを選択してください。組み込みデータベースでは、どちらかを選択できます。外部バックエンドではクエリ、フィルター、リクエストテンプレートを使用します。
2. 既存の認証情報の形式に合わせます。パスワードをローカルで比較するデータベースバックエンドでは、設定したパスワードアルゴリズムとソルト設定を保存済みの認証情報の形式に一致させます。EMQX は外部ユーザーレコードを作成・更新しません。[パスワードハッシュ](../../guides/access-control/authn/authn.md#password-hashing)と[認証プレースホルダー](../../guides/access-control/authn/authn.md#authentication-placeholders)を参照してください。
3. MQTT クライアントから EMQX、および EMQX から外部サービスに至る両方のネットワーク経路を保護します。パスワード認証そのものはどちらの経路も暗号化しません。
4. チェーンの順序、事前条件、バックエンド障害時の動作を決定します。不明なユーザー、拒否されたパスワード、利用できないバックエンドはそれぞれ異なる結果です。バックエンドを組み合わせる前に、[認証の評価](../../guides/access-control/authn/authn.md#authentication-chain)を確認してください。バックエンドの障害処理は[セキュリティプロファイル](../../guides/access-control/security-profile.md#authentication)と `authentication_settings.ignore_backend_failures` にも依存します。
5. 通常のクライアントをスーパーユーザーに設定しないでください。`is_superuser = true` で認証が成功するとトピック認可をバイパスしますが、ダッシュボード管理者が作成されるわけではありません。

初回の設定には隔離されたテストリスナーまたはインスタンスを使用します。既存クライアントを新しいチェーンに移行する前に、有効なユーザー、誤ったパスワード、不明なユーザー、利用できないバックエンドでの動作を検証します。許可されるトピックと禁止されるトピックをそれぞれ 1 つ使用して、認可を別途テストしてください。

<a id="other-authentication-methods"></a>

## その他の認証方式

JWT、X.509 証明書、MQTT 5 拡張認証については、[MQTT クライアントの認証](index.md)を参照してください。これらの方式を使用するために、認証情報をパスワードデータベースに移行する必要はありません。
