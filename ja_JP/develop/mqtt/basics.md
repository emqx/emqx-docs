---
description: "EMQXクライアントアプリケーション開発時におけるMQTTメッセージフロー、接続設定、トピック、QoS、セッション、およびキープアライブについて理解します。"
---

# MQTT Basics

MQTTは、デバイスがブローカーを介してメッセージを交換し、すべての受信者と直接接続を維持する必要がない仕組みを提供します。プロトコルのオーバーヘッドが小さく、パブリッシュ／サブスクライブモデルはテレメトリ、デバイス状態、コマンドに適しています。ペイロード形式、トピックスキーム、セキュリティ設定、復旧動作はアプリケーション側で選択します。

## How MQTT Messages Flow

1. サブスクライバーがEMQXに接続し、`factory/line1/temperature`をサブスクライブします。
2. パブリッシャーが接続し、そのトピックに`23.5`をパブリッシュします。
3. EMQXは権限を確認し、該当するサブスクライバーにパブリッシュをルーティングします。
4. サブスクライバーはペイロードを処理します。パブリッシャーが処理成功を知る必要がある場合、アプリケーションは別途アックを送信します。

1つのクライアントが両方の役割を担うことも可能です。このやり取りは[MQTTX](../clients/test-clients.md)で実行できます。

## MQTT Connection Settings

ブローカーのアドレスとリスナーポート、トランスポート、Client ID、認証情報、プロトコルバージョンを設定します。TCP、TLS、WebSocket接続には対応するリスナーが必要であり、WebSocketクライアントは通常のTCPポートを使用できません。

同じセッションに再接続する際は安定したClient IDを使用し、同時に動作するクライアントには異なるIDを設定してください。TLSでは証明書検証を設定し、ブローカーの[認証チェーン](../authentication/index.md)で受け入れられる認証情報を提供します。認証が成功してもすべてのトピックが自動的に認可されるわけではありません。

キープアライブはブローカーが非アクティブな接続を検出するための仕組みです。キープアライブがゼロ以外の場合、クライアントはその間隔内に他のMQTT制御パケットを送信しなければ`PINGREQ`を送信する必要があります。詳細は[キープアライブの詳細](../../get-started/mqtt-advanced.md#keep-alive)をご覧ください。

## Topics and Subscription Filters

`factory/<line>/<device>/temperature`のような意味のあるレベルを使用してください。トピック名は大文字小文字を区別し、スラッシュはファイルシステムのパスではなくレベルを区切ります。トピック名に認証情報やその他の秘密情報を含めないでください。

| フィルター | マッチするもの |
| --- | --- |
| `factory/line1/temperature` | そのままのトピック。 |
| `factory/+/temperature` | 1つの中間レベル、例：`line1`や`line2`。 |
| `factory/#` | `factory`とその下位のトピックすべて。 |

ワイルドカードはサブスクリプションフィルターにのみ使用してください。空レベルや`$`プレフィックスを含むフィルター設計の前に[フィルターの選択](wildcard-subscriptions.md#choose-a-filter)を参照してください。

## Session Persistence and Recovery

MQTT 5では、**Clean Start**が接続開始時に新しいセッションを開始するかを決定します。**Session Expiry Interval**は切断後にそのセッションがどのくらい保持されるかを決めます。Expiryを省略するとゼロがデフォルトとなり、Clean Startをfalseにしても新しいセッションは保持されません。

再接続するクライアントは、非ゼロのExpiry間隔を設定し、同じClient IDを使用してください。再接続時はClean Startをfalseにし、CONNACKのSession Presentフラグを確認します。falseの場合は必要なサブスクリプションを再作成します。Clean Startをtrueにすると、そのIDの既存セッションは破棄されます。

MQTT 3.1.1では、Clean Sessionをfalseにすると再利用と保持が要求され、EMQXは設定されたセッションExpiryポリシーを適用します。ブローカー再起動後もセッションを維持するには、[耐久セッション](../../guides/durability/durability_introduction.md)に従い、ブローカーのデータとノードIDを保持してください。

## Quality of Service (QoS)

| QoS | ワイヤー交換 | 選択すべき場合 |
| --- | --- | --- |
| 0 | PUBLISH | アプリケーションが最新のセンサー値のみ必要で、メッセージの一部損失を許容し、オーバーヘッドを低く抑えたい場合。 |
| 1 | PUBLISH → PUBACK | 配信の再試行が重要で、重複メッセージを処理可能な場合。 |
| 2 | PUBLISH → PUBREC → PUBREL → PUBCOMP | 重複配信を抑制する必要があり、追加のプロトコル状態とオーバーヘッドを許容できる場合。 |

これらの交換はパブリッシャーとブローカー間、およびブローカーとサブスクライバー間で別々に行われます。QoS 2のパブリッシュは、QoS 1を要求したサブスクライバーにQoS 1で配信されることがあります。QoSはExpiryを防止せず、リソース制限を上書きせず、受信アプリケーションのデータベーストランザクションを保証しません。

重複した業務処理が問題となる場合は、アプリケーション側でメッセージIDと冪等処理を使用してください。同じメッセージを再処理しても追加の業務影響がないようにします。順序保証や再接続動作に依存する前に、[再送](../design/retransmission.md)と[フロー制御](../design/inflight-window-and-message-queue.md)をお読みください。

## Related Resources

- [Publish/Subscribe](../../get-started/messaging/introduction.md)では共有サブスクリプション、保持メッセージ、Willメッセージ、遅延パブリッシュについて説明しています。
- [Message Queue](../message-queue/message-queue-concept.md)および[MQTT Streams](../mqtt-stream/mqtt-stream-concept.md)ではキューイングされたメッセージの消費やストリームからのメッセージ再生方法を解説しています。
- [MQTT Reference](../mqtt-reference.md)ではプロトコルバージョン、機能、理由コードを扱っています。

MQTTの概念について詳しくは、以下の記事をご覧ください：

- [Mastering MQTT: The Ultimate Beginner's Guide for 2025](https://www.emqx.com/en/blog/the-easiest-guide-to-getting-started-with-mqtt)
- [Introduction to MQTT Publish-Subscribe Pattern](https://www.emqx.com/en/blog/mqtt-5-introduction-to-publish-subscribe-model)
- [How to Set Parameters When Establishing an MQTT Connection?](https://www.emqx.com/en/blog/how-to-set-parameters-when-establishing-an-mqtt-connection)
- [MQTT Topics and Wildcards: A Beginner's Guide](https://www.emqx.com/en/blog/advanced-features-of-mqtt-topics)
- [Introduction to MQTT Clean Start and Session Expiry Interval | MQTT 5 Features](https://www.emqx.com/en/blog/mqtt5-new-feature-clean-start-and-session-expiry-interval)
- [MQTT QoS 0, 1, 2 Explained: A Quickstart Guide](https://www.emqx.com/en/blog/introduction-to-mqtt-qos)
