# 接続方式を選択する

クライアントの環境、暗号化の要件、ネットワークアクセスに応じて接続方式を選択します。対応する EMQX リスナーのトランスポート、アドレス、ポートを使用するようにクライアントを設定してください。

| 接続方式 | 使用する場面 | 設定 |
| --- | --- | --- |
| MQTT over TCP | 暗号化が不要なローカルテストや信頼できるネットワーク内でネイティブ MQTT クライアントを使用する場合。 | [クライアントを接続する](../../get-started/connect-client.md) |
| MQTT over TLS | ネイティブ MQTT クライアントで通信の暗号化とブローカー証明書の検証が必要な場合。ブローカー側でもクライアント証明書を検証する必要がある場合は相互 TLS を使用します。 | [TLS と相互 TLS を有効にする](../tls/enable.md)、[クライアントの TLS 設定](../tls/client-examples.md) |
| MQTT over WebSocket | ブラウザークライアントに使用する場合。HTTPS で提供されるクライアントにはセキュア WebSocket（`wss://`）を使用します。リスナーのポートと WebSocket パスを確認してください。 | [MQTT over WebSocket](../connect-emqx/mqtt-over-websocket.md) |
| MQTT over QUIC | 不安定なネットワーク上のモバイルクライアントで使用することを検討します。クライアントが MQTT over QUIC に対応し、ネットワークで QUIC リスナーへの UDP トラフィックが許可されていることを確認します。 | [MQTT over QUIC を使用する](../mqtt-over-quic/getting-started.md) |

IPv6 アドレスについては [IPv6](../../guides/network/ipv6.md) を参照してください。デプロイメントの準備時には、[セキュリティプロファイル](../../guides/access-control/security-profile.md)がリスナーの公開とクライアントアクセスに与える影響を確認してください。接続やメッセージのレート制限については[レート制限](../../guides/rate-limit.md)を参照してください。

リスナーとクライアントを設定したら、[接続とメッセージ配信をテストする](./test-clients.md)に進みます。接続が成功してもパブリッシュやサブスクライブに失敗する場合はトピックへのアクセス権限を確認してください。
