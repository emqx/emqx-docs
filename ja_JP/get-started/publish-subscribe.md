---
description: "MQTTX CLI を使用して、異なるクライアントID、QoS 1、および JSON ペイロードでローカル EMQX ブローカーにパブリッシュおよびサブスクライブします。"
---

# Publish and Subscribe

[Quick Start](quick-start.md) の最初のメッセージ交換を基に、新しいトピック、異なるクライアントID、QoS 1、および JSON ペイロードを使用します。このタスクではコマンドオプションの説明とペイロードの変更方法、結果の検証方法を示します。[Connect a Client](connect-client.md) で確認したローカルブローカー接続を使用してください。

## Prerequisites

- [Connect a Client](connect-client.md) を完了し、ローカルの Quick Start ブローカーを起動したままにしてください。`docs-connect` クライアントがまだ動作している場合は Ctrl+C で切断してください。
- 2つのターミナルウィンドウを用意し、Quick Start 用にインストールした MQTTX CLI を使用します。コマンドはブローカーコンテナ内ではなく、ご自身のコンピューターで実行してください。

Connect a Client と同じブローカーアドレスと MQTT ホストポートを使用します。以下のコマンドは `127.0.0.1:1883` を使用しています。MQTT ホストポートを変更した場合は、両方のコマンド内の `1883` を置き換えてください。このローカルブローカーは認証なしで接続を受け入れます。認証やトピック権限を有効にする前に、これらの基本演習を完了してください。

## Subscribe to a Topic

両方のクライアントは TCP (`-l mqtt`) 上の MQTT 5.0 (`-V 5.0`) を使用します。`-t` オプションでトピックを指定し、`-i` でクライアントごとに異なるクライアントIDを指定して互いに切断しないようにします。

1. ターミナル1で `docs/test` をサブスクライブします。

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-reader -t docs/test -q 1 -v
   ```

   `-q 1` はサブスクライブの QoS 1 を要求し、`-v` は受信メッセージ出力にトピックを含めます。

2. MQTTX がクライアントの接続とサブスクライブ成功を報告するまで待ちます。パブリッシュする前にターミナル1を実行したままにしてください。

## Publish a Message

1. ターミナル2で同じトピックにメッセージをパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-writer -t docs/test -q 1 -m '{"message":"hello-001"}'
   ```

   `-q 1` は QoS 1 でパブリッシュし、`-m` はペイロードを指定します。

2. ターミナル1に戻り、受信を確認します。接続成功やパブリッシュコマンドの完了だけでは、サブスクライバーがメッセージを受け取ったことにはなりません。

## Verify Message Delivery

1. ターミナル1にトピック `docs/test` と以下のペイロードが表示されていることを確認します。

   ```json
   {"message":"hello-001"}
   ```

2. テストを繰り返すには、ターミナル2から `{"message":"hello-002"}` のように異なる値をパブリッシュし、ターミナル1でその値を確認してください。テスト中はサブスクライバーを実行し続けてください。
3. 検証後、ターミナル1で Ctrl+C を押してサブスクライバーを停止します。次のタスクのためにブローカーは起動したままにしてください。学習パスを終了する際は、[Quick Start: Clean Up](quick-start.md#clean-up) に従ってください。

これらのコマンドはセッション保持や保持パブリッシュを要求しないため、オフラインセッションや保持値を意図的に残しません。

## If the Message Does Not Arrive

| 見た内容 | 確認すべきこと |
| --- | --- |
| 接続に失敗する | Connect a Client と同じホストと MQTT ポートを使用しているか確認してください。ブローカーが起動しているか確認してください。[Quick Start のチェック](quick-start.md#if-the-message-does-not-arrive)も参照してください。 |
| 片方のクライアントがもう一方の接続時に切断される | 異なるクライアントIDを使用してください。サブスクライバーは `docs-reader`、パブリッシャーは `docs-writer` にしてください。サブスクライバーを再起動し、サブスクライブ成功を待ってから再度パブリッシュしてください。 |
| サブスクライブに失敗する | 表示されるサブスクライブエラーを確認してください。Quick Start 後にトピック権限を有効にした場合、サブスクライバーが `docs/test` をサブスクライブできるか確認してください。[認可](../develop/authorization/index.md)を参照してください。 |
| 接続は成功しているがメッセージが届かない | ターミナル1を実行したままにし、サブスクライブ成功を確認してから再度パブリッシュしてください。両方のコマンドで同じホスト、ポート、正確なトピック `docs/test` を使用してください。送信したペイロードを確認してください。 |

その他の障害については、[クライアントテストのチェック](../develop/clients/test-clients.md#if-the-message-does-not-arrive)を参照してください。

## Continue Learning

次に、[トピックとワイルドカードの使用](topics-and-wildcards.md)で、1つのサブスクリプションで複数の関連トピックを受信する方法を学びます。

グラフィカルまたはブラウザベースのテストについては、[MQTTX Desktop](../develop/clients/test-clients.md#test-with-mqttx-desktop) または [MQTTX Web](../develop/clients/test-clients.md#test-with-mqttx-web) を参照してください。ダッシュボード経由のテストは、[Dashboard WebSocket Client](../develop/clients/test-clients.md#test-with-the-dashboard-websocket-client) をご覧ください。
