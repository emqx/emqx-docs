---
description: "MQTTのQoSレベルを比較し、配信のアック（ACK）がアプリケーション処理に対して何を保証し、何を保証しないかを理解します。"
---

# QoSを理解する

各メッセージ交換に対してQoS（サービス品質）レベルを選択します。[パブリッシュとサブスクライブ](publish-subscribe.md)では両クライアントにQoS 1を使用しました。以下の比較を参照して、その選択を理解してください。

<!-- include: ../develop/mqtt/basics.md#quality-of-service-qos -->

## 結果を正しく読み取る

前のタスクでは、正確なペイロードを受信することが成功の確認でした。別のQoSを選択する際もその確認を維持してください。パブリッシャーのアック（ACK）だけでは、受信側のアプリケーションがメッセージを処理したことを示しません。

## 学習を続ける

次に、[ユーザー名とパスワードによる認証](password-authentication.md)を行い、ローカルブローカーがクライアントを識別できるようにします。

<!-- Migration follow-up: Update the messaging overview link after its rebuilt destination is migrated. -->

配信動作、セッション設定、および関連するMQTT機能については、[メッセージング機能](messaging/introduction.md)をご覧ください。

テスト用ブローカーの使用が終わったら、[クイックスタート：クリーンアップ](quick-start.md#clean-up)に従ってください。
