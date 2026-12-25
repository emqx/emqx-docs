---
description: "EMQX の MQTT クライアント認証方式を選択し、認証チェーンの動作と設定の前提条件を確認します。"
---

# MQTT クライアントを認証する

EMQX が MQTT セッションを開始する前にクライアントの身元を検証する方法を選択します。次に[認可](../authorization/index.md)を設定し、そのクライアントがパブリッシュまたはサブスクライブできるトピックを制御します。

ローカル環境で初めて設定する場合は、[ユーザー名とパスワードによる認証](../../get-started/password-authentication.md)に従ってください。既存の ID サービスを使用する場合は、以下から方式を選択します。

<a id="before-you-configure-authentication"></a>

## 認証を設定する前に

- EMQX のバージョンと有効な[セキュリティプロファイル](../../guides/access-control/security-profile.md)を確認します。認証チェーンが空であるか、すべて無効になっている場合、`legacy` では接続が許可され、`hardened` では拒否されます。リスナーの `enable_authn = false` は MQTT 認証を明示的にバイパスします。
- ネットワークを介して認証情報を送信する場合は TLS を使用します。パスワード認証そのものは接続を暗号化しません。
- 例では一時的なブローカーを使用します。共有の認証チェーンを変更すると、その適用範囲内の新しい接続に影響します。
- 通常のテストユーザーは `is_superuser = false` に設定して作成します。スーパーユーザーはトピック認可をバイパスしますが、ダッシュボード管理者とは異なります。

<a id="choose-an-authentication-method"></a>

## 認証方式を選択する

以下からガイドを選択してください。TLS の方式も MQTT の方式と併せて記載していますが、チェックを実行するレイヤーは異なります。

| ID ソースまたは要件 | ガイド | チェックを実行する場所 |
| --- | --- | --- |
| ユーザー名またはクライアント ID とパスワード | [パスワード認証](password-backends.md) | MQTT 認証チェーン |
| ID サービスが発行する署名付きトークン | [JWT](../../guides/access-control/authn/jwt.md) | MQTT 認証チェーン |
| SCRAM を使用する MQTT 5 チャレンジ・レスポンス | [組み込みデータベースによる SCRAM](../../guides/access-control/authn/scram.md)または[HTTP による SCRAM](../../guides/access-control/authn/scram_restapi.md) | MQTT 拡張認証 |
| Kerberos チケットと対応する MQTT 5 クライアント | [Kerberos](../../guides/access-control/authn/kerberos.md) | MQTT 拡張認証 |
| 接続メタデータに対するルール | [クライアント情報](../../guides/access-control/authn/cinfo.md) | MQTT 認証チェーン |
| 信頼できる CA が発行するクライアント証明書 | [X.509 クライアント証明書](../../guides/access-control/authn/x509.md) | MQTT 認証前の TLS ハンドシェイク |
| TLS 事前共有鍵をサポートするクライアント | [TLS-PSK](../tls/psk.md) | MQTT 認証前の TLS ハンドシェイク |

<a id="combine-methods-deliberately"></a>

## 認証方式を組み合わせる

認証チェーンは認証器を順番に試行します。認証に成功するか、明示的に拒否されるとチェーンの処理が終了します。2 つの方式を組み合わせても、クライアントが両方の認証に成功する必要はありません。

[認証チェーンの評価](../../guides/access-control/authn/authn.md#authentication-chain)を確認して、各方式がどのクライアントに適用されるかを決定し、[チェーンを管理](../../guides/access-control/authn/authn.md#configure-authentication)します。JWT クライアントとパスワード認証のクライアントが MQTT の `password` フィールドを共有する場合、JWT 認証器の事前条件に `is_jwt(password)` を設定して、通常のパスワードは JWT 認証器をスキップし、後続のパスワード認証器に到達するようにします。

バックエンドの障害は「ユーザーが見つからない」場合や明示的な `ignore` とは異なります。EMQX 6.3.3 以降、`authentication_settings.ignore_backend_failures` のデフォルト値は `per_security_profile` です。`legacy` プロファイルは障害が発生したバックエンドをスキップして次の認証器に進みます。`hardened` プロファイルはクライアントを拒否します。`false` が明示的に保存されている場合、どちらのプロファイルもクライアントを拒否します。アップグレードと API については、[認証バックエンドの障害処理](../../guides/access-control/authn/authn.md#configure-authentication-backend-failure-handling)を参照してください。

<a id="verify-acceptance-and-rejection"></a>

## 許可と拒否を検証する

各方式で、有効な ID、誤った認証情報、不明な ID をテストします。方式をチェーンで組み合わせる場合は、認証情報の欠落、事前条件によるスキップ、バックエンドの利用不可もテストしてください。チェックに失敗したときに、意図せず許可する後続の方式に到達しないことを確認します。

MQTT 接続の許可で確認できるのは認証のみです。[認可ガイド](../authorization/index.md)に従い、通常のクライアントが許可されたメッセージを配信でき、権限外のトピックにパブリッシュまたはサブスクライブできないことを検証してください。

<a id="operate-authentication"></a>

## 認証を運用する

- [認証器の作成、順序変更、確認](../../guides/access-control/authn/authn.md#configure-authentication)。
- [API による組み込みユーザーの管理](../../guides/access-control/authn/user_management.md)。
- [外部認証のキャッシュの制御](../../guides/access-control/authn/authn.md#external-resource-cache)。
- [信頼できる置き換え用クライアント ID を返す](../../guides/access-control/authn/authn.md#override-client-ids-from-authentication-results)。
- [HTTP 認証または JWT で権限を返す](../../guides/access-control/authn/acl.md)。
