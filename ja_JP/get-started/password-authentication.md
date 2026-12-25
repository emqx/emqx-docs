---
description: "ローカルの EMQX ブローカーでユーザー名とパスワードによる認証を設定し、許可される MQTT 接続と拒否される MQTT 接続を確認します。"
---

# ユーザー名とパスワードで認証する

ローカルのクイックスタート用ブローカーでユーザー名とパスワードによる認証を設定します。MQTT ユーザーを作成し、有効な認証情報で接続できること、および無効な認証情報や認証情報のない接続が拒否されることを確認します。[トピックへのアクセスを制御する](topic-permissions.md)の手順で使用するため、このアカウントを保持してください。

<a id="prerequisites"></a>

## 前提条件

[QoS を理解する](qos.md)を完了し、ポートを `127.0.0.1` にバインドした[クイックスタートのブローカー](quick-start.md)を起動したままにします。[EMQX Dashboard](http://127.0.0.1:18083) を開き、管理者アクセスを維持してください。必要に応じてクイックスタートに記載されているログインとパスワードの変更を行います。

手元のコンピューターでクイックスタートの MQTTX CLI を使用します。以下のテストではホスト `127.0.0.1`、ポート `1883`、MQTT over TCP、MQTT 5 を使用します。MQTT のホストポートを変更している場合は `1883` を置き換えてください。暗号化されていない認証情報を使用するのはこの一時的なループバックテストに限定し、リモート接続には TLS を使用してください。

認証を変更する前に、以前のテストクライアントを切断します。この一時的なブローカーのみを使用し、別の認証器でテストユーザーが認証を通過しないことを確認してください。MQTT アカウントは Dashboard 管理者や API キーとは別のものです。

<!-- include: ../develop/authentication/built-in-database.md#create-the-authenticator -->

<!-- include: ../develop/authentication/built-in-database.md#add-an-mqtt-user -->

<!-- include: ../develop/authentication/built-in-database.md#verify-accepted-and-rejected-connections -->

<a id="continue-learning"></a>

## 学習を続ける

テストクライアントを切断しますが、認証器と非スーパーユーザーのアカウント `mqtt-user` およびそのパスワードは保持します。次に、[トピックへのアクセスを制御する](topic-permissions.md)に進みます。

以降のクライアントは MQTT 認証情報を指定する必要があります。クイックスタートや MQTT 入門の匿名接続用コマンドはそのままでは使用できません。

学習を終えたら[クイックスタート：クリーンアップ](quick-start.md#clean-up)に従ってください。一時的なコンテナを削除すると、ローカルのユーザー、ルール、その他のデータも削除されます。ユーザーのプロビジョニング、パスワード移行、接続失敗については[組み込みデータベースを使用したクライアント認証](../develop/authentication/built-in-database.md)を参照してください。
