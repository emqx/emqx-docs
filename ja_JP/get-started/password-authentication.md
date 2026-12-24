---
description: "ローカルのEMQXブローカーでユーザー名とパスワード認証を設定し、許可されたMQTT接続と拒否された接続を検証します。"
---

# ユーザー名とパスワードによる認証

ローカルのQuick Startブローカーでユーザー名とパスワード認証を設定します。MQTTユーザーを作成し、有効な認証情報で接続が許可され、無効または認証情報がない場合は拒否されることを確認します。このアカウントは[トピックへのアクセス制御](topic-permissions.md)で使用します。

## 前提条件

[QoSの理解](qos.md)を完了し、[Quick Startブローカー](quick-start.md)を`127.0.0.1`にバインドされたポートで稼働させてください。[EMQXダッシュボード](http://127.0.0.1:18083)を開き、管理者権限でログインした状態を維持します。必要に応じてQuick Startで説明されているサインインとパスワード変更を完了してください。

コンピューター上でQuick StartのMQTTX CLIを使用します。これらのテストはホスト`127.0.0.1`、ポート`1883`、TCP上のMQTT、MQTT 5を使用します。MQTTホストポートを変更している場合は`1883`を置き換えてください。暗号化されていない認証情報はこの一時的なループバックテストのみ許容されます。リモート接続にはTLSを使用してください。

認証を変更する前に、以前のテストクライアントを閉じてください。この一時的なブローカーのみを使用し、他の認証機構がテストユーザーを受け入れないことを確認してください。MQTTアカウントはダッシュボードの管理者やAPIキーとは別です。

<!-- include: ../develop/authentication/built-in-database.md#create-the-authenticator -->

<!-- include: ../develop/authentication/built-in-database.md#add-an-mqtt-user -->

<!-- include: ../develop/authentication/built-in-database.md#verify-accepted-and-rejected-connections -->

## 継続して学習する

テストクライアントの接続を切断しますが、認証機構と非スーパーユーザーアカウント`mqtt-user`およびそのパスワードは保持します。次に、[トピックへのアクセス制御](topic-permissions.md)を行います。

以降のクライアントはMQTT認証情報を必ず提供する必要があります。Quick StartやMQTT Essentialsの匿名コマンドはそのままでは適用されません。

学習パスを終了したら、[Quick Start: クリーンアップ](quick-start.md#clean-up)に従ってください。一時的なコンテナを削除すると、そのローカルユーザー、ルール、その他のデータも削除されます。プロビジョニング、パスワード移行、接続失敗については[組み込みデータベースによるクライアント認証](../develop/authentication/built-in-database.md)を参照してください。
