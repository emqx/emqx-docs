---
description: "RabbitMQ キューからメッセージを受信し、各メッセージのボディを MQTT トピックに再パブリッシュします。先にサブスクライブしてからキューに2件のメッセージをパブリッシュし、両方が MQTT クライアントに到達することを確認します。"
---

# RabbitMQ メッセージを MQTT で受信する

RabbitMQ キューからメッセージを受信し、各メッセージのボディを MQTT トピックに再パブリッシュします。先にサブスクライブしてからキューに2件のメッセージをパブリッシュし、両方が MQTT クライアントに到達することを確認します。

**テスト済み環境:** macOS ARM64 の Docker ホスト上の EMQX 6.3.1、RabbitMQ 4.1.8、および MQTTX CLI 1.13.0。共有コネクターを使用し、No Ack をオフにしてダッシュボードで Source とルールを作成しました。パブリッシュ前に接続したサブスクライバーは、設定済みのトピックで想定された2件の JSON ボディを QoS `1` で受信しました。

<a id="before-you-begin"></a>

## 前提条件

[MQTT メッセージを RabbitMQ に送信する](data-bridge-rabbitmq.md) の一時的なテスト環境（EMQX Enterprise 6.3.1 と RabbitMQ 4.1.8）を使用します。Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、`curl`、および EMQX ダッシュボードへのアクセスが必要です。

ここから始める場合は、送信チュートリアルの [前提条件](data-bridge-rabbitmq.md#before-you-begin)、[RabbitMQ を準備する](data-bridge-rabbitmq.md#prepare-rabbitmq)、[コネクターを作成する](data-bridge-rabbitmq.md#create-the-connector) の手順を完了してからここに戻ってください。この受信タスクには送信用のエクスチェンジ、キュー、Sink、ルールは必要ありません。そこで準備したアプリケーションアカウントには、以下で使用する受信用キューに対する読み取り権限がすでに付与されています。

既存の環境では、アクセス可能な AMQP アドレス、仮想ホスト、キュー、認証情報、および TLS 設定を使用します。EMQX ノードから RabbitMQ へのアクセスが可能である必要があります。RabbitMQ のデフォルトの `guest` アカウントによるリモートアクセスに依存しないでください。

<a id="create-the-connector"></a>

## コネクターを作成する

`docs_rabbitmq` がすでに接続されている場合は再利用します。それ以外の場合は、[コネクターを作成する](data-bridge-rabbitmq.md#create-the-connector) の手順に従ってから続行します。ローカルテスト環境では、サーバー `rabbitmq`、ポート `5672`、仮想ホスト `docs-di`、およびアプリケーションアカウント `emqx` / `emqx-local-demo` を使用します。

1つのコネクターを双方向で使用できます。この例では、メッセージが送信ルートに戻らないよう、Source と Sink に別々のキューを使用します。複数ノードの設定およびメッセージプロパティについては、[RabbitMQ リファレンス](data-bridge-rabbitmq-reference.md) を参照してください。

<a id="1-create-the-incoming-queue"></a>

<a id="create-the-incoming-queue"></a>

## 受信用キューを作成する

コンピューター上でテスト環境のセットアップ用アカウントを使用して、次を実行します。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_incoming -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/queues/docs-di/docs_incoming
```

仮想ホスト `docs-di` で、キュー名が `docs_incoming` であることを確認します。これは送信タスクで使用する `docs_outgoing` とは別のキューです。Source は既存のキューからメッセージを取得します。キューを作成することはありません。

<a id="2-create-the-source-and-rule"></a>

<a id="create-the-source-and-rule"></a>

## Source とルールを作成する

1. **Integration -> Rules -> Create** を開き、**ID** を `docs_rabbitmq_receive` に設定します。
2. **Data Inputs** でデフォルトの **Message** 入力カードを選択し、**Delete** を選択して削除を確定します。続いて **Add Input** を選択し、**Input Type** を **RabbitMQ** に設定します。**Source** は **Create Source** のままにします。
3. **Name** を `docs_rabbitmq_source` に設定し、**Connectors** で `docs_rabbitmq` を選択します。
4. **Queue** を `docs_incoming` に設定します。この例では **No Ack** を **off** に設定します。この EMQX 6.3.1 のフォームではデフォルトでオンになっています。
5. Source を作成し、SQL が次のとおりであることを確認します。

```sql
SELECT * FROM "$sources/rabbitmq:docs_rabbitmq_source"
```

No Ack がオンの場合、RabbitMQ はコンシューマーの確認応答を待たずにメッセージを配信済みと見なします。オフの場合、EMQX はルールフックを実行した後に確認応答を送信します。最終的な MQTT サブスクライバーを待つことや、エンドツーエンドのトランザクションを作成することはありません。

<a id="3-republish-the-body"></a>

<a id="republish-the-body"></a>

## ボディを再パブリッシュする

**Add Action** を選択して **Republish** を選択します。次のように設定します。

| フィールド | 値 |
| --- | --- |
| Topic | `docs/rabbitmq/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

Republish フォームで **Add** を選択して、アクションが **Action Outputs** に表示されることを確認します。その後、メインルールページで **Save** を選択します。Source やアクションを作成するだけではルールは保存されません。

RabbitMQ メッセージには `${qos}` に代入できる受信 MQTT QoS がないため、新しい MQTT パブリッシュの QoS を選択してください。`${payload}` はメッセージボディを転送します。空のテンプレートやレコード全体を指定するテンプレートには、MQTT アプリケーションが想定していないメタデータが含まれる可能性があります。

<a id="4-verify-the-mqtt-message"></a>

<a id="verify-the-mqtt-message"></a>

## MQTT メッセージを検証する

コンピューターのターミナルで、まずサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-sub -t docs/rabbitmq/incoming -q 1
```

サブスクライブが成功するまで待ち、ダッシュボードで Source が接続されていることを確認します。サブスクライバーを実行したまま、別のターミナルで RabbitMQ の管理 API を使用してメッセージを2件パブリッシュします。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-001\",\"temperature\":23.5}","payload_encoding":"string"}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-002\",\"temperature\":24.5}","payload_encoding":"string"}'
```

各リクエストは `{"routed":true}` を返す必要があります。デフォルトのエクスチェンジは、`routing_key` で指定されたキューにメッセージをルーティングします。この HTTP API は小規模なテストに便利です。アプリケーションのトラフィックには AMQP パブリッシャーを使用してください。あるいは、RabbitMQ の管理 UI で **Queues and Streams -> docs_incoming -> Publish message** を開き、デフォルトのエクスチェンジを介して同じ JSON ボディをパブリッシュします。

MQTT サブスクライバーが `docs/rabbitmq/incoming` で2件のイベント ID と、温度 `23.5` および `24.5` を受信することを確認します。JSON のフィールド順序は変わる可能性があります。フィールドの値を照合し、ボディがルールのメタデータを含むラッパーになっていないことを確認します。テストを繰り返す場合は新しいイベント ID を使用してください。

メッセージが見つからない場合は、ダッシュボードで `docs_rabbitmq_receive` とその Source の統計を確認します。キューが空になったことや HTTP リクエストの成功だけでは、MQTT サブスクライバーがデータを受信したことは証明できません。

<a id="if-the-mqtt-message-is-missing"></a>

## MQTT メッセージが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| Source が切断されている | コネクターの接続、既存のキュー `docs_incoming`、仮想ホストの一致、およびアプリケーションアカウントの読み取り権限を確認します。 |
| パブリッシュで HTTP 405 が返される | この RabbitMQ 4.1.8 テスト環境では、パブリッシュエンドポイントに `POST` を使用します。 |
| パブリッシュで `routed:false` が返される | パブリッシュリクエストのキュー名と仮想ホストを確認します。RabbitMQ がメッセージをルーティングするまで続行しないでください。 |
| メッセージがキューに残る | Source が有効で接続されていること、キューのコンシューマー、および Source のエラーを確認します。 |
| キューが空になるが MQTT メッセージが届かない | ルールのマッチ回数と Republish のエラー、正確な宛先トピック、パブリッシュ前にサブスクライバーが接続済みであることを確認します。セキュリティが設定された環境では、サブスクライバーのトピック権限を確認します。 |
| MQTT ボディにメタデータが含まれる | Republish の Payload は `${payload}` に設定する必要があります。 |

<a id="clean-up"></a>

## クリーンアップ

**Ctrl+C** でサブスクライバーを停止します。ルール `docs_rabbitmq_receive` を削除し、その後 Source `docs_rabbitmq_source` を削除します。Sink が使用している間は共有コネクターを保持してください。

両方の RabbitMQ タスクが終了したら、残りのデータ統合オブジェクトを削除し、[RabbitMQ テスト環境のクリーンアップ](data-bridge-rabbitmq.md#clean-up) の手順に従います。テスト用コンテナを削除すると、キューと残りのメッセージが削除されます。別のデータ統合を続行する場合は共有 EMQX ブローカーとネットワークを保持してください。

<a id="next-steps"></a>

## 次のステップ

- [RabbitMQ 設定を確認する](data-bridge-rabbitmq-reference.md)。
- [配信と障害処理を理解する](delivery.md)。
