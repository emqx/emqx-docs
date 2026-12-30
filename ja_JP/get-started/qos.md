---
description: "MQTT の QoS レベルを比較し、配信の確認応答がアプリケーションのメッセージ処理に対してどのような保証を提供するかを理解します。"
---

# QoS を理解する

メッセージの送受信ごとにサービス品質（QoS）レベルを選択します。[パブリッシュとサブスクライブ](publish-subscribe.md)では両方のクライアントで QoS 1 を使用しました。以下の比較を通じてその選択の理由を理解してください。

<!-- include: ../develop/mqtt/basics.md#quality-of-service-qos -->

<a id="read-the-result-correctly"></a>

## 結果を正しく理解する

以前の手順では、送信したペイロードと完全に一致する内容を受信したことが成功の確認でした。別の QoS を選択した場合も同様に確認してください。パブリッシャーへの確認応答だけでは、受信側のアプリケーションがメッセージを処理したことを確認できません。

<a id="continue-learning"></a>

## 学習を続ける

次に、ローカルブローカーがクライアントを識別できるように、[ユーザー名とパスワードで認証する](password-authentication.md)に進みます。

<!-- Migration follow-up: Update the messaging overview link after its rebuilt destination is migrated. -->

配信動作、セッション設定、関連する MQTT の機能については[メッセージング機能](messaging/introduction.md)を参照してください。

テスト用ブローカーの使用を終えたら、[クイックスタート：クリーンアップ](quick-start.md#clean-up)に従ってください。
