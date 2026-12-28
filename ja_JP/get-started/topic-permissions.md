---
description: "ローカルの EMQX ブローカーでトピックへのアクセス権限を設定し、MQTTX CLI を使用して許可されるパブリッシュおよびサブスクライブ操作と拒否される操作を確認します。"
---

# トピックへのアクセスを制御する

MQTT ユーザー `mqtt-user` のトピックへのアクセス権限を設定します。`docs/authz/allowed/#` の範囲内でパブリッシュおよびサブスクライブすることをユーザーに許可し、この範囲外の操作が拒否されることを確認します。

まず、[ユーザー名とパスワードで認証する](password-authentication.md)を完了してください。作成したアカウントとパスワードを再利用します。

<a id="before-you-change-the-policy"></a>

## ポリシーを変更する前に

ループバックアドレスにバインドされたクイックスタートの一時的なブローカーのみを使用します。EMQX Dashboard を開いたままにし、前の手順の MQTTX CLI を使用してください。これらの認可の変更は、新規接続と既存の接続の両方に影響します。

1. 前の手順の `mqtt-user` を再利用します。**Is superuser** のチェックは外したままにし、このアカウントに認証時の ACL を付与しないでください。
2. **Access Control** -> **Authorization** を開きます。認可器の一覧、順序、有効状態、**No Match Action**、**Deny Action**、クライアント認可キャッシュの設定を記録します。`mqtt-user` のルールセットがすでに存在する場合はその内容も記録します。テスト後にこれらの値を復元します。
3. **Settings** を開き、**No Match Action** を `deny`、**Deny Action** を `ignore` に設定して保存します。操作が拒否されても接続は切断されません。
4. **Enable Client Cache** を無効にして保存します。**Clear Client Cache** でキャッシュ済みの判定をクリアします。外部バックエンドを使用する場合は、外部リソースキャッシュも無効にするか、ポリシー変更のたびに両方のキャッシュをクリアしてください。[キャッシュの制御](../guides/access-control/authz/authz.md#client-authorization-cache)を参照してください。
5. このテストに関係のない認可器を無効にします。最後に許可ルールがあるファイル認可器が有効な場合、組み込みデータベースの認可器でマッチしないリクエストが許可されることがあります。

`no_match = deny` はどの認可器もマッチするルールを返さない場合にのみ操作を拒否します。`legacy` セキュリティプロファイルの付属ファイルポリシーでは、それ以外にマッチしない操作が許可されます。既存のファイルも末尾が `{allow, all}.` になっている場合があります。マッチしない場合の既定動作を変更するだけでは許可ルールは上書きされません。

<!-- include: ../develop/authorization/built-in-database.md#create-the-authorizer-in-the-dashboard -->

<a id="configure-authorization-rules"></a>

## 認可ルールを設定する

<!-- include: ../develop/authorization/built-in-database.md#add-a-username-rule -->

<a id="verify-authorization-rules"></a>

## 認可ルールを確認する

<!-- include: ../develop/authorization/index.md#verify-with-mqttx-cli -->

<a id="restore-the-local-learning-policy"></a>

## ローカル学習用のポリシーを復元する

1. テストクライアントを切断します。
2. この手順で作成した `mqtt-user` の認可ルールセットのみを削除します。既存のルールセットを変更した場合は以前の内容に戻します。認証アカウントとそのパスワードは保持します。
3. 認可器、その順序と有効状態、**No Match Action**、**Deny Action**、キャッシュ設定を記録した値に復元します。認可器を削除するのは、この手順で作成したものに限ります。再接続する前に、影響を受けた残りのキャッシュ済み判定をクリアします。
4. 有効な `mqtt-user` の認証情報で再接続し、想定されるローカルポリシーを確認します。このブローカーで後ほど TLS テストを行う前に、`docs/tls` でパブリッシュとサブスクライブの両方が許可されていることを確認します。

元のクイックスタートのポリシーは、手元のコンピューターにバインドされた一時的なブローカー向けに意図的に緩い設定になっています。これを復元しても、本番環境向けの認可設定にはなりません。ポートは `127.0.0.1` にバインドしたままにしてください。

<a id="continue-learning"></a>

## 学習を続ける

TLS 接続の場合はリスナー、信頼済み証明書、Docker のポートマッピングを準備したうえで、[TLS で接続する](connect-over-tls.md)に従ってください。クライアントのポートを変更するだけでは不十分です。MQTT の概念とセッションの動作については [MQTT の基礎](../develop/mqtt/basics.md)を参照してください。

<!-- Migration follow-up: Replace the MQTT concept link after its introductory task is migrated. -->

その他のルール適用範囲、バックエンドの選択肢、ポリシーの評価については [MQTT 認可](../develop/authorization/index.md)を参照してください。テスト用ブローカーの使用を終えたら、[クイックスタート：クリーンアップ](quick-start.md#clean-up)に従ってください。
