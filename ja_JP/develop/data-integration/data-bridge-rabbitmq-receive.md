---
description: "RabbitMQのキューを消費し、各メッセージの本文をMQTTトピックに再パブリッシュします。最初にサブスクライブし、2つのキューメッセージをパブリッシュして、両方がMQTTクライアントに届くことを確認します。"
---

# MQTTでRabbitMQメッセージを受信する

RabbitMQのキューを消費し、各メッセージの本文をMQTTトピックに再パブリッシュします。最初にサブスクライブし、2つのキューメッセージをパブリッシュして、両方がMQTTクライアントに届くことを確認します。

**検証環境:** EMQX 6.3.1、RabbitMQ 4.1.8、およびmacOS ARM64のDockerホスト上のMQTTX CLI 1.13.0。Sourceとルールは共有コネクターを使ってダッシュボードで作成し、No Ackはオフに設定しました。パブリッシュ前に接続したサブスクライバーは、設定したトピックでQoS `1` のJSON本文を両方受信しました。

## はじめに

[Send MQTT messages to RabbitMQ](data-bridge-rabbitmq.md)から提供されるEMQX Enterprise 6.3.1とRabbitMQ 4.1.8の使い捨てテスト環境を利用してください。Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、`curl`、およびEMQXダッシュボードへのアクセスが必要です。

ここから始める場合は、送信チュートリアルの[はじめに](data-bridge-rabbitmq.md#before-you-begin)、[RabbitMQの準備](data-bridge-rabbitmq.md#prepare-rabbitmq)、および[コネクターの作成](data-bridge-rabbitmq.md#create-the-connector)を完了してから戻ってください。この受信タスクには送信用のexchange、キュー、Sink、ルールは不要です。そこで準備したアプリケーションアカウントは、以下で使用する受信用キューの読み取り権限を既に持っています。

既存のデプロイメントを使用する場合は、到達可能なAMQPアドレス、仮想ホスト、キュー、認証情報、およびTLS設定を使用してください。EMQXノードはRabbitMQに到達可能でなければなりません。RabbitMQのデフォルト`guest`アカウントによるリモートアクセスには依存しないでください。

## コネクターの作成

`docs_rabbitmq`が既に接続されている場合は再利用してください。そうでなければ、続行前に[コネクターの作成](data-bridge-rabbitmq.md#create-the-connector)に従ってください。ローカルテスト環境ではサーバー`rabbitmq`、ポート`5672`、仮想ホスト`docs-di`、アプリケーションアカウント`emqx` / `emqx-local-demo`を使用します。

両方向に1つのコネクターを使うことも可能です。この例では、送信用ルートにメッセージが戻らないようにSourceとSinkで別々のキューを使用しています。複数ノード設定やメッセージプロパティについては[RabbitMQリファレンス](data-bridge-rabbitmq-reference.md)を参照してください。

<a id="1-create-the-incoming-queue"></a>

## 受信用キューの作成

テストセットアップアカウントを使い、PC上で以下を実行してください。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_incoming -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/queues/docs-di/docs_incoming
```

キュー名が`docs_incoming`、仮想ホストが`docs-di`であることを確認してください。これは送信用タスクの`docs_outgoing`とは別です。Sourceは既存のキューを消費し、新規作成はしません。

<a id="2-create-the-source-and-rule"></a>

## Sourceとルールの作成

1. **Integration -> Rules -> Create**を開き、**ID**に`docs_rabbitmq_receive`を設定します。
2. **Data Inputs**でデフォルトの**Message**入力カードを選択し、**Delete**を選んで削除を確認します。次に**Add Input**を選択し、**Input Type**を**RabbitMQ**に設定、**Source**は**Create Source**のままにします。
3. **Name**に`docs_rabbitmq_source`を設定し、**Connectors**で`docs_rabbitmq`を選択します。
4. **Queue**に`docs_incoming`を設定します。この例ではNo Ackを**off**にします。EMQX 6.3.1のフォームではデフォルトでオンになっています。
5. Sourceを作成し、SQLが以下のように読まれることを確認します。

```sql
SELECT * FROM "$sources/rabbitmq:docs_rabbitmq_source"
```

No Ackがオンの場合、RabbitMQはコンシューマのアックを待たずにメッセージを配信済みとみなします。オフの場合、EMQXはルールフック実行後にアックを送信しますが、これは最終的なMQTTサブスクライバーの受信やエンドツーエンドのトランザクションを待つものではありません。

<a id="3-republish-the-body"></a>

## 本文の再パブリッシュ

**Add Action**を選択し、**Republish**を選びます。以下を設定してください。

| フィールド | 値 |
| --- | --- |
| Topic | `docs/rabbitmq/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

Republishフォームで**Add**を選択し、アクションが**Action Outputs**に表示されることを確認してから、メインのルールページで**Save**を選択します。SourceやActionだけを作成してもルールは保存されません。

RabbitMQメッセージにはMQTTのQoSがないため`${qos}`に代入できません。新しいMQTTパブリッシュのQoSを選択してください。`${payload}`はメッセージ本文を転送します。空や全レコードのテンプレートは、MQTTアプリケーションが期待しないメタデータを含む可能性があります。

<a id="4-verify-the-mqtt-message"></a>

## MQTTメッセージの検証

PCのターミナルで最初にサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-sub -t docs/rabbitmq/incoming -q 1
```

サブスクライブ成功を待ち、ダッシュボードでSourceが接続されていることを確認してください。サブスクライバーを起動したままにします。別のターミナルでRabbitMQの管理APIを使い、2つのメッセージをパブリッシュします。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-001\",\"temperature\":23.5}","payload_encoding":"string"}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-002\",\"temperature\":24.5}","payload_encoding":"string"}'
```

各リクエストは`{"routed":true}`を返す必要があります。デフォルトのexchangeは`routing_key`で指定されたキューにメッセージをルーティングします。このHTTP APIは小規模テストに便利です。アプリケーションのトラフィックにはAMQPパブリッシャーを使用してください。あるいはRabbitMQ管理UIの**Queues and Streams -> docs_incoming -> Publish message**を開き、同じJSON本文をデフォルトexchange経由でパブリッシュしても構いません。

MQTTサブスクライバーが`docs/rabbitmq/incoming`で温度`23.5`と`24.5`の両方のイベントIDを受信することを確認してください。JSONのフィールド順は変わることがあります。フィールド値を照合し、本文がルールメタデータを含むラッパーでないことを確認してください。テストを繰り返す場合は新しいイベントIDを使用してください。

ダッシュボードで`docs_rabbitmq_receive`とそのSource統計を確認し、メッセージが欠落していないか調べてください。キューが空になったりHTTPリクエストが成功しただけでは、MQTTサブスクライバーがデータを受信した証明にはなりません。

## MQTTメッセージが届かない場合

| 症状 | 確認事項 |
| --- | --- |
| Sourceが切断されている | 接続されたコネクター、存在するキュー`docs_incoming`、一致する仮想ホスト、アプリケーションアカウントの読み取り権限 |
| パブリッシュがHTTP 405を返す | このRabbitMQ 4.1.8テスト環境ではパブリッシュエンドポイントに`POST`を使用してください |
| パブリッシュが`routed:false`を返す | パブリッシュリクエストのキュー名と仮想ホスト。RabbitMQがメッセージをルーティングするまで進めないでください |
| メッセージがキューに残る | Sourceの有効状態と接続、キューのコンシューマ、Sourceのエラー |
| キューは空になるがMQTTメッセージが届かない | ルールのマッチとRepublishのエラー、正確な送信先トピック、パブリッシュ前に接続されたサブスクライバー。セキュアな環境ではサブスクライバーのトピック権限も確認してください |
| MQTT本文にメタデータが含まれる | RepublishのPayloadは`${payload}`である必要があります |

## クリーンアップ

サブスクライバーを**Ctrl+C**で停止します。ルール`docs_rabbitmq_receive`を削除し、続いてSource`docs_rabbitmq_source`を削除します。Sinkがまだ使用している場合は共有コネクターは保持してください。

両方のRabbitMQタスクが完了したら、残りの統合オブジェクトを削除し、[RabbitMQテスト環境のクリーンアップ](data-bridge-rabbitmq.md#clean-up)に従ってください。テストコンテナの削除でキューや残存メッセージも削除されます。別の統合に進む場合は共有のEMQXブローカーとネットワークは維持してください。

## 次のステップ

- [RabbitMQ設定の確認](data-bridge-rabbitmq-reference.md)
- [配信と障害処理の理解](delivery.md)
