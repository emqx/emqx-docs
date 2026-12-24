---
description: "RabbitMQのキューを消費し、各メッセージの本文をMQTTトピックに再パブリッシュします。最初にサブスクライブし、キューに2つのメッセージをパブリッシュして、両方がMQTTクライアントに届くことを確認します。"
---

# MQTTでRabbitMQメッセージを受信する

RabbitMQのキューを消費し、各メッセージの本文をMQTTトピックに再パブリッシュします。最初にサブスクライブし、キューに2つのメッセージをパブリッシュして、両方がMQTTクライアントに届くことを確認します。

**動作確認環境:** EMQX 6.3.1、RabbitMQ 4.1.8、MQTTX CLI 1.13.0（macOS ARM64 Dockerホスト）。Sourceとルールはダッシュボードで共有コネクターを使い、No Ackはオフで作成しました。パブリッシュ前に接続したサブスクライバーは、設定したトピックでQoS `1` のJSON本文2件を受信しました。

## はじめに

[Send MQTT messages to RabbitMQ](data-bridge-rabbitmq.md)の使い捨てEMQX Enterprise 6.3.1とRabbitMQ 4.1.8のラボを使用してください。Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、`curl`、EMQXダッシュボードへのアクセスが必要です。

ここから始める場合は、送信チュートリアルの[はじめに](data-bridge-rabbitmq.md#before-you-begin)、[RabbitMQの準備](data-bridge-rabbitmq.md#prepare-rabbitmq)、[コネクターの作成](data-bridge-rabbitmq.md#create-the-connector)を完了してから戻ってきてください。この受信タスクでは、送信で使ったアウトゴーイングエクスチェンジ、キュー、Sink、ルールは不要です。そこで準備したアプリケーションアカウントは、以下で使う受信用キューの読み取り権限を持っています。

既存のデプロイメントを使う場合は、到達可能なAMQPアドレス、仮想ホスト、キュー、認証情報、TLS設定を利用してください。EMQXノードはRabbitMQに接続可能でなければなりません。RabbitMQのデフォルト`guest`アカウントでのリモートアクセスに依存しないでください。

## コネクターの作成

`docs_rabbitmq`が既に接続済みなら再利用してください。そうでなければ、[コネクターの作成](data-bridge-rabbitmq.md#create-the-connector)に従ってから続行します。ローカルラボではサーバー名`rabbitmq`、ポート`5672`、仮想ホスト`docs-di`、アプリケーションアカウント`emqx` / `emqx-local-demo`を使用します。

両方向に1つのコネクターを使えます。この例では、SourceとSinkで別々のキューを使い、メッセージが送信経路に戻らないようにしています。複数ノード設定やメッセージプロパティは[RabbitMQリファレンス](data-bridge-rabbitmq-reference.md)を参照してください。

<a id="1-create-the-incoming-queue"></a>

## 受信用キューの作成

ラボセットアップアカウントを使い、ローカルで実行してください。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_incoming -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/queues/docs-di/docs_incoming
```

仮想ホスト`docs-di`に`docs_incoming`という名前のキューがあることを確認してください。送信タスクの`docs_outgoing`とは別です。Sourceは既存のキューを消費し、キューを作成しません。

<a id="2-create-the-source-and-rule"></a>

## Sourceとルールの作成

1. **Integration -> Rules -> Create**を開き、**ID**に`docs_rabbitmq_receive`を設定します。
2. **Data Inputs**でデフォルトの**Message**入力カードを選択し、**Delete**を選んで削除を確認します。次に**Add Input**を選択し、**Input Type**を**RabbitMQ**に設定、**Source**は**Create Source**のままにします。
3. **Name**に`docs_rabbitmq_source`を設定し、**Connectors**で`docs_rabbitmq`を選択します。
4. **Queue**に`docs_incoming`を設定します。この例ではNo Ackを**off**にします。EMQX 6.3.1のフォームではデフォルトでオンです。
5. Sourceを作成し、SQLが以下のように読まれることを確認します。

```sql
SELECT * FROM "$sources/rabbitmq:docs_rabbitmq_source"
```

No Ackがオンの場合、RabbitMQはコンシューマのアックを待たずにメッセージを配信済みとみなします。オフの場合、EMQXはルールフック実行後にアックを送信しますが、これは最終的なMQTTサブスクライバーの応答やエンドツーエンドのトランザクションを待つものではありません。

<a id="3-republish-the-body"></a>

## 本文の再パブリッシュ

**Add Action**を選択し、**Republish**を選びます。設定は以下の通りです。

| フィールド | 値 |
| --- | --- |
| Topic | `docs/rabbitmq/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${payload}` |

Republishフォームで**Add**を選択し、アクションが**Action Outputs**に表示されることを確認してから、メインのルールページで**Save**を選択します。Sourceやアクションだけを作成してもルールは保存されません。

RabbitMQメッセージにはMQTTのQoS情報がないため、`${qos}`に代入できません。新しいMQTTパブリッシュのQoSを選択してください。`${payload}`はメッセージ本文を転送します。空や全レコードのテンプレートは、MQTTアプリケーションが期待しないメタデータを含む可能性があります。

<a id="4-verify-the-mqtt-message"></a>

## MQTTメッセージの確認

コンピューターのターミナルで、最初にサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-sub -t docs/rabbitmq/incoming -q 1
```

サブスクリプションが成功し、ダッシュボードでSourceが接続されていることを確認してください。サブスクライバーを起動したままにします。別のターミナルでRabbitMQの管理APIを使い、2つのメッセージをパブリッシュします。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-001\",\"temperature\":23.5}","payload_encoding":"string"}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/exchanges/docs-di/amq.default/publish -d '{"properties":{"delivery_mode":2},"routing_key":"docs_incoming","payload":"{\"event_id\":\"rabbitmq-in-002\",\"temperature\":24.5}","payload_encoding":"string"}'
```

各リクエストは`{"routed":true}`を返す必要があります。デフォルトエクスチェンジは`routing_key`で指定したキューにメッセージをルーティングします。このHTTP APIは小規模テストに便利ですが、アプリケーショントラフィックにはAMQPパブリッシャーを使用してください。あるいはRabbitMQ管理UIの**Queues and Streams -> docs_incoming -> Publish message**から同じJSON本文をデフォルトエクスチェンジ経由でパブリッシュできます。

MQTTサブスクライバーが`docs/rabbitmq/incoming`で温度`23.5`と`24.5`の両方のイベントIDを受信することを確認してください。JSONのフィールド順は変わることがあります。フィールド値を照合し、本文がルールメタデータを含むラッパーでないことを確認してください。テストを繰り返す場合は新しいイベントIDを使ってください。

ダッシュボードで`docs_rabbitmq_receive`とそのSource統計を確認し、メッセージが欠落していないか調べてください。キューが空になったりHTTPリクエストが成功しただけでは、MQTTサブスクライバーがデータを受信した証明にはなりません。

## MQTTメッセージが届かない場合

| 症状 | チェック項目 |
| --- | --- |
| Sourceが切断されている | コネクターが接続済みか、`docs_incoming`キューが存在するか、仮想ホストが一致しているか、アプリケーションアカウントに読み取り権限があるか。 |
| PublishがHTTP 405を返す | RabbitMQ 4.1.8ラボではパブリッシュエンドポイントに`POST`を使う必要があります。 |
| Publishが`routed:false`を返す | パブリッシュリクエストのキュー名と仮想ホストを確認してください。RabbitMQがメッセージをルーティングするまで進めないでください。 |
| メッセージがキューに残る | Sourceの有効状態と接続状況、キューのコンシューマ、Sourceのエラーを確認してください。 |
| キューは空になるがMQTTメッセージが届かない | ルールのマッチとRepublishのエラー、正確な送信先トピック、パブリッシュ前に接続されたサブスクライバーを確認してください。セキュアな環境ではサブスクライバーのトピック権限も確認してください。 |
| MQTT本文にメタデータが含まれる | RepublishのPayloadは`${payload}`である必要があります。 |

## クリーンアップ

サブスクライバーを**Ctrl+C**で停止します。ルール`docs_rabbitmq_receive`を削除し、続いてSource`docs_rabbitmq_source`を削除します。Sinkがまだ使っている間は共有コネクターは残してください。

両方のRabbitMQタスクが終了したら、残った統合オブジェクトを削除し、[RabbitMQラボのクリーンアップ](data-bridge-rabbitmq.md#clean-up)に従ってください。ラボコンテナを削除するとキューと残ったメッセージも削除されます。別の統合に進む場合は共有のEMQXブローカーとネットワークは維持してください。

## 次のステップ

- [RabbitMQ設定の確認](data-bridge-rabbitmq-reference.md)
- [配信と障害処理の理解](delivery.md)
