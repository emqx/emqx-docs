---
description: "EMQX クライアントアプリケーションの開発時に必要な MQTT メッセージの流れ、接続設定、トピック、QoS、セッション、Keep Alive を理解します。"
---

# MQTT の基礎

MQTT（Message Queuing Telemetry Transport）は軽量なメッセージングプロトコルです。MQTT を使用すると、デバイスはすべての受信側と直接接続する必要なく、ブローカーを介してメッセージをやり取りできます。プロトコルのオーバーヘッドが小さく、パブリッシュ／サブスクライブモデルを採用しているため、テレメトリ、デバイス状態、コマンドの送受信に適しています。ペイロードの形式、トピックの構成、セキュリティ設定、復旧時の動作はアプリケーションで選択します。

<a id="how-mqtt-messages-flow"></a>

## MQTT メッセージの流れ

1. サブスクライバーが EMQX に接続し、`factory/line1/temperature` をサブスクライブします。
2. パブリッシャーが接続し、そのトピックに `23.5` をパブリッシュします。
3. EMQX がアクセス権限を確認し、マッチするサブスクライバーにメッセージをルーティングします。
4. サブスクライバーがペイロードを処理します。パブリッシャーが処理の成功を知る必要がある場合は、アプリケーションが個別の確認応答を送信します。

1 つのクライアントが両方の役割を担うこともできます。[MQTTX](../clients/test-clients.md) でこの送受信を実行できます。

<a id="mqtt-connection-settings"></a>

## MQTT の接続設定

ブローカーアドレスとリスナーポート、トランスポート、クライアント ID、認証情報、プロトコルバージョンを設定します。TCP、TLS、WebSocket 接続にはそれぞれ互換性のあるリスナーが必要です。WebSocket クライアントは一般的な TCP ポートを使用できません。

同じセッションに再接続する場合は固定のクライアント ID を使用し、同時に実行するクライアントには異なる ID を使用します。TLS の証明書検証を設定し、ブローカーの[認証チェーン](../authentication/index.md)で受け入れられる認証情報を提供してください。認証に成功しても、すべてのトピックへのアクセスが自動的に認可されるわけではありません。

Keep Alive はブローカーが非アクティブな接続を検出するための仕組みです。Keep Alive が 0 でない場合、クライアントはその間隔内に他の MQTT 制御パケットを送信しなければ `PINGREQ` を送信する必要があります。[Keep Alive の詳細](../../get-started/mqtt-advanced.md#keep-alive)を参照してください。

<a id="topics-and-subscription-filters"></a>

## トピックとサブスクリプションフィルター

`factory/<line>/<device>/temperature` のように意味のある階層を使用します。トピック名は大文字と小文字を区別します。スラッシュはファイルシステムパスではなく、トピックの階層を区切ります。認証情報やその他のシークレットをトピック名に含めないでください。

| フィルター | マッチ対象 |
| --- | --- |
| `factory/line1/temperature` | そのトピックと完全に一致するもの。 |
| `factory/+/temperature` | `line1` や `line2` など、中間に 1 つのレベルがあるもの。 |
| `factory/#` | `factory` およびその配下のトピック。 |

ワイルドカードはサブスクリプションフィルターにのみ使用します。空のレベルや `$` プレフィックスを含むフィルターを設計する前に[フィルターを選択する](wildcard-subscriptions.md#choose-a-filter)を参照してください。

<a id="session-persistence-and-recovery"></a>

## セッションの永続化と復旧

MQTT 5 では **Clean Start** によって接続時に新しいセッションを開始するかどうかを指定します。**Session Expiry Interval** によって切断後にセッションを保持できる期間を指定します。有効期限を省略した場合のデフォルト値は 0 です。Clean Start を false に設定するだけでは新規セッションは保持されません。

再接続するクライアントには 0 以外の有効期限を設定し、クライアント ID を維持します。再接続時は Clean Start を false にして CONNACK の Session Present フラグを確認します。false の場合は必要なサブスクリプションを作り直してください。Clean Start が true の場合、その ID の既存セッションは破棄されます。

MQTT 3.1.1 では Clean Session を false にすると、セッションの再利用と保持の両方が要求されます。EMQX は設定済みのセッション有効期限ポリシーを適用します。ブローカーの再起動後もセッションを維持するには、[永続セッション](../../guides/durability/durability_introduction.md)の手順に従い、ブローカーのデータとノード ID を保持してください。

<a id="quality-of-service-qos"></a>

## サービス品質（QoS）

| QoS | プロトコルのパケット交換 | 選択する場面 |
| --- | --- | --- |
| 0（最大 1 回） | PUBLISH | アプリケーションが最新のセンサー測定値のみを必要とし、一時的なメッセージ損失を許容でき、オーバーヘッドを抑えたい場合。 |
| 1（少なくとも 1 回） | PUBLISH → PUBACK | 配信の再試行が重要であり、アプリケーションが重複メッセージを処理できる場合。 |
| 2（正確に 1 回） | PUBLISH → PUBREC → PUBREL → PUBCOMP | プロトコル状態とオーバーヘッドの増加を伴っても、MQTT のメッセージ交換で重複配信を防ぐ必要がある場合。 |

これらのパケット交換はパブリッシャーとブローカー間、およびブローカーとサブスクライバー間でそれぞれ独立して行われます。QoS 2 でパブリッシュしたメッセージは QoS 1 を要求したサブスクライバーには QoS 1 で配信される場合があります。QoS は有効期限切れを防止したり、リソース制限を上書きしたり、受信側アプリケーションでのデータベーストランザクションを確認したりするものではありません。

業務処理の重複が問題となる場合は、アプリケーションでメッセージ ID とべき等な処理を使用します。同じメッセージを再処理しても業務上の効果が追加で発生しないようにしてください。順序や再接続時の動作に依存する前に、[再送信](../design/retransmission.md)と[フロー制御](../design/inflight-window-and-message-queue.md)を参照してください。

<a id="related-resources"></a>

## 関連リソース

- [パブリッシュ／サブスクライブ](../../get-started/messaging/introduction.md)では共有サブスクリプション、保持メッセージ、Will メッセージ、遅延パブリッシュを説明しています。
- [メッセージキュー](../message-queue/message-queue-concept.md)と [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md) ではキューに格納されたメッセージの取得方法とストリームからのメッセージのリプレイ方法を説明しています。
- [MQTT リファレンス](../mqtt-reference.md)ではプロトコルのバージョン、機能、理由コードを説明しています。

MQTT の各概念については、以下の記事も参考にしてください。

- [Mastering MQTT: The Ultimate Beginner's Guide for 2025](https://www.emqx.com/en/blog/the-easiest-guide-to-getting-started-with-mqtt)
- [Introduction to MQTT Publish-Subscribe Pattern](https://www.emqx.com/en/blog/mqtt-5-introduction-to-publish-subscribe-model)
- [How to Set Parameters When Establishing an MQTT Connection?](https://www.emqx.com/en/blog/how-to-set-parameters-when-establishing-an-mqtt-connection)
- [MQTT Topics and Wildcards: A Beginner's Guide](https://www.emqx.com/en/blog/advanced-features-of-mqtt-topics)
- [Introduction to MQTT Clean Start and Session Expiry Interval | MQTT 5 Features](https://www.emqx.com/en/blog/mqtt5-new-feature-clean-start-and-session-expiry-interval)
- [MQTT QoS 0, 1, 2 Explained: A Quickstart Guide](https://www.emqx.com/en/blog/introduction-to-mqtt-qos)
