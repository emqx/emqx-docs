---
description: "EMQXでMQTTクライアントの認証方法を選択し、認証チェーンの動作と設定前提条件を理解します。"
---

# MQTTクライアントの認証

EMQXがMQTTセッションを開始する前にクライアントの身元をどのように検証するかを選択します。その後、[認可](../authorization/index.md)を設定して、そのクライアントがどのトピックにパブリッシュまたはサブスクライブできるかを制御します。

最初のローカルセットアップには、[ユーザー名とパスワードによる認証](../../get-started/password-authentication.md)を参照してください。既存のアイデンティティサービスがある場合は、以下の方法から選択してください。

## 認証を設定する前に

- EMQXのバージョンと有効な[セキュリティプロファイル](../../guides/access-control/security-profile.md)を確認してください。空または完全に無効化された認証チェーンは、`legacy`では接続を許可し、`hardened`では拒否します。`enable_authn = false`のリスナーは明示的にMQTT認証をバイパスします。
- 資格情報がネットワークを越えて送信される場合はTLSを使用してください。パスワード認証は接続を暗号化しません。
- 例では使い捨てのブローカーを使用してください。共有認証チェーンを変更すると、その範囲内の新しい接続すべてに影響します。
- `is_superuser = false`の通常のテストユーザーを作成してください。スーパーユーザーはトピック認可をバイパスしますが、ダッシュボード管理者ではありません。

## 認証方法を選択する

以下のガイドから選択してください。TLS方式はMQTT方式と並べて記載していますが、異なるレイヤーで動作します。

| アイデンティティのソースまたは要件 | ガイド | チェックが実行される場所 |
| --- | --- | --- |
| ユーザー名またはクライアントIDとパスワード | [パスワード認証](password-backends.md) | MQTT認証チェーン |
| アイデンティティサービスが発行する署名付きトークン | [JWT](../../guides/access-control/authn/jwt.md) | MQTT認証チェーン |
| MQTT 5のチャレンジ/レスポンス方式（SCRAM） | [組み込みデータベースによるSCRAM](../../guides/access-control/authn/scram.md) または [HTTPによるSCRAM](../../guides/access-control/authn/scram_restapi.md) | MQTT拡張認証 |
| Kerberosチケットと対応するMQTT 5クライアント | [Kerberos](../../guides/access-control/authn/kerberos.md) | MQTT拡張認証 |
| 接続メタデータに基づくルール | [クライアント情報](../../guides/access-control/authn/cinfo.md) | MQTT認証チェーン |
| 信頼されたCAが発行したクライアント証明書 | [X.509クライアント証明書](../../guides/access-control/authn/x509.md) | TLSハンドシェイク（MQTT認証の前） |
| TLS事前共有鍵をサポートするクライアント | [TLS-PSK](../tls/psk.md) | TLSハンドシェイク（MQTT認証の前） |

## 方法を意図的に組み合わせる

認証チェーンは認証器を順に試行します。認証に成功するとチェーンは終了し、明示的な拒否も終了します。2つの方法を組み合わせてもクライアントは両方を通過する必要はありません。

[チェーン評価](../../guides/access-control/authn/authn.md#authentication-chain)を使ってどのクライアントが各方法に到達するかを決め、[チェーンの管理](../../guides/access-control/authn/authn.md#configure-authentication)を行います。JWTとパスワード認証のクライアントが共にMQTTの`password`フィールドを使う場合は、JWT認証器の前提条件を`is_jwt(password)`に設定し、通常のパスワードはスキップして後のパスワード認証器に到達させます。

バックエンドの障害は「ユーザーが見つからない」や明示的な`ignore`とは異なります。EMQX 6.3.3以降、`authentication_settings.ignore_backend_failures`はデフォルトで`per_security_profile`です。`legacy`プロファイルは障害があっても次の認証器に進みますが、`hardened`プロファイルはクライアントを拒否します。明示的に`false`を設定するとどちらのプロファイルでも拒否します。アップグレードとAPIの詳細は[認証バックエンド障害処理](../../guides/access-control/authn/authn.md#configure-authentication-backend-failure-handling)を参照してください。

## 受け入れと拒否を検証する

各方法について、有効なアイデンティティ、不正な資格情報、未知のアイデンティティをテストしてください。方法がチェーンされている場合は、資格情報の欠如、スキップされた前提条件、利用不可のバックエンドもテストしてください。失敗したチェックが意図せず許容的な後続方法に到達しないことを確認してください。

MQTT接続が受け入れられた場合、それは認証が成功したことを証明します。[認可ガイド](../authorization/index.md)に従い、通常のクライアントが許可されたメッセージを配信でき、権限外のパブリッシュやサブスクライブができないことを確認してください。

## 認証の運用

- [認証器の作成、順序変更、確認](../../guides/access-control/authn/authn.md#configure-authentication)
- [APIを通じた組み込みユーザーの管理](../../guides/access-control/authn/user_management.md)
- [外部認証キャッシュの制御](../../guides/access-control/authn/authn.md#external-resource-cache)
- [信頼できる置換クライアントIDの返却](../../guides/access-control/authn/authn.md#override-client-ids-from-authentication-results)
- [HTTP認証またはJWTでの権限返却](../../guides/access-control/authn/acl.md)
