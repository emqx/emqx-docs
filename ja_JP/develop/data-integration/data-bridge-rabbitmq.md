---
description: "MQTTペイロードをRabbitMQのエクスチェンジ経由でキューにルーティングします。2つのメッセージをパブリッシュし、両方が到達したことをキューで確認します。"
---

# MQTTメッセージをRabbitMQに送信する

MQTTペイロードをRabbitMQのエクスチェンジ経由でキューにルーティングします。2つのメッセージをパブリッシュし、両方が到達したことをキューで確認します。

**テスト環境:** EMQX 6.3.1、RabbitMQ 4.1.8、MQTTX CLI 1.13.0をmacOS ARM64のDockerホスト上で使用しました。コネクター、シンク、およびルールはダッシュボードでバッチサイズ`1`に設定して作成しました。両方のペイロードは、期待どおりのエクスチェンジ、ルーティングキー、およびパーシステントな配信モードで宛先キューから取得されました。

## はじめる前に

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、`curl`、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは、EMQX Enterprise 6.3.1とRabbitMQ 4.1.8を使った使い捨てのローカルテスト環境を、公開サンプル認証情報で構築します。既存のデプロイメントでは、**すべてのEMQXノードから到達可能な**アドレス、必要な仮想ホスト権限を持つアカウント、および適切なTLS設定を使用してください。

共有Dockerネットワーク`emqx-integration-network`が既に存在し、EMQXコンテナ`emqx-integration`がその上で稼働している場合は、この共有テスト環境を再利用できます。そうでなければ、HTTPチュートリアルの[共有テスト環境のセットアップ](data-bridge-webhook.md#before-you-begin)を参照して設定し、ここに戻ってください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。

[ダッシュボード](http://127.0.0.1:18083)を開きます。この別のテストブローカーは認証情報なしでMQTT接続を受け入れ、クイックスタートの認証・認可設定を継承しません。

## RabbitMQの準備

ご自身のコンピューター上で実行してください。AMQPリスナーはDockerネットワーク内に留まり、管理APIはコンピューター上のポート`15672`でのみ利用可能です。

```bash
docker run -d --name docs-di-rabbitmq --network emqx-integration-network --network-alias rabbitmq --hostname docs-di-rabbitmq -e RABBITMQ_DEFAULT_USER=setup -e RABBITMQ_DEFAULT_PASS=emqx-root-local-demo -e RABBITMQ_DEFAULT_VHOST=docs-di -p 127.0.0.1:15672:15672 rabbitmq:4.1.8-management
docker exec docs-di-rabbitmq rabbitmq-diagnostics -q ping
```

初期化には1分ほどかかる場合があります。準備完了チェックが成功するまで繰り返し実行し、その後管理APIの応答を確認してください。

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/overview
```

EMQXコネクターで使用するアプリケーションアカウントを作成します。

```bash
docker exec docs-di-rabbitmq rabbitmqctl add_user emqx emqx-local-demo
docker exec docs-di-rabbitmq rabbitmqctl set_permissions -p docs-di emqx '^$' '^docs_out$' '^docs_incoming$'
```

これらの権限により、`emqx`は仮想ホスト`docs-di`内のエクスチェンジ`docs_out`へのパブリッシュとキュー`docs_incoming`のコンシュームが可能です。アカウントはリソース作成や管理アクセスはできません。`setup`アカウントはテスト環境の準備と検査用であり、コネクターでは使用しないでください。これらの公開認証情報は使い捨てのテスト環境用です。RabbitMQのデフォルト`guest`アカウントのリモートアクセスは有効にしないでください。

<a id="1-create-the-exchange-and-queue"></a>

## エクスチェンジとキューの作成

ご自身のコンピューター上で、テストセットアップアカウントを使って実行します。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/exchanges/docs-di/docs_out -d '{"type":"direct","durable":true,"auto_delete":false,"internal":false,"arguments":{}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing -d '{"routing_key":"docs.telemetry","arguments":{}}'
```

成功すると空のレスポンスが返ることがあります。バインディングを確認します。

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing
```

結果にはソース`docs_out`、宛先`docs_outgoing`、ルーティングキー`docs.telemetry`が含まれている必要があります。あるいは[RabbitMQ管理UI](http://127.0.0.1:15672)に`setup` / `emqx-root-local-demo`でログインし、仮想ホスト`docs-di`内の同じエクスチェンジ、キュー、バインディングを確認してください。

エクスチェンジ、キュー、バインディングはシンクのテスト前に存在している必要があります。耐久性のあるエクスチェンジはエクスチェンジのメタデータを保持しますが、メッセージ自体をすべて耐久化するわけではありません。

## コネクターの作成

1. ダッシュボードで **Integration -> Connectors** を開きます。空のリストの場合は **RabbitMQ** カードを選択します。すでにコネクターがある場合は **Create -> RabbitMQ -> Next** を選択し、以下を入力します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_rabbitmq` |
   | Servers | `rabbitmq` |
   | Port | `5672` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Virtual Host | `docs-di` |
   | Enable TLS | このローカルテスト環境ではオフ |

2. **Test Connectivity** を選択し成功を確認後、**Create** を選択します。作成成功ダイアログで **Back to Connector List** を選択し、`docs_rabbitmq`が接続済みであることを確認します。

EMQXコンテナ内の`127.0.0.1`はそのコンテナ自身を指し、RabbitMQではありません。ネットワークエイリアス`rabbitmq`とAMQPポート`5672`を使用し、管理ポート`15672`は使いません。

このコネクターは[受信タスク](data-bridge-rabbitmq-receive.md)でも再利用可能です。[RabbitMQリファレンス](data-bridge-rabbitmq-reference.md)では複数ノードやメッセージプロパティについて説明しています。

<a id="2-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** を開き、**ID**に`docs_rabbitmq_send`を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT payload
   FROM "docs/rabbitmq"
   ```

2. **Add Action** を選択し、**Type of Action**を**RabbitMQ**に設定、**Action**は**Create Action**のままにします。以下を入力します。

   | フィールド | 値 |
   | --- | --- |
   | Name | `docs_rabbitmq_sink` |
   | Connectors | `docs_rabbitmq` |
   | Exchange | `docs_out` |
   | Routing Key | `docs.telemetry` |
   | Message Delivery Mode | `persistent` |
   | Wait for Publish Confirmations | オン |
   | Payload Template | `${payload}` |

   **Headers Template** と **Properties Template** は空のままにします。**Advanced Settings**でバッチサイズを初回テスト用に`1`に設定し、その他の設定は変更しません。

3. アクションフォームで**Create**を選択し、`docs_rabbitmq_sink`が**Action Outputs**に表示されることを確認後、メインルールページで**Save**を選択します。シンクを作成しただけではルールは保存されません。

   パーシステントモードと耐久リソースはRabbitMQの永続化に対応します。パブリッシャー確認はブローカー受理のチェックポイントであり、コンシューマーがメッセージを処理した証明ではありません。

<a id="3-verify-the-queued-message"></a>

## キューに入ったメッセージの確認

ご自身のコンピューター上で実行します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-001","temperature":21.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-002","temperature":22.5}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing/get -d '{"count":10,"ackmode":"ack_requeue_true","encoding":"auto","truncate":50000}'
```

レスポンスに両方のイベントIDが`payload`フィールドに含まれ、温度が`21.5`と`22.5`であることを確認してください。各レコードはエクスチェンジ`docs_out`、ルーティングキー`docs.telemetry`、および`properties.delivery_mode`が`2`（パーシステント）である必要があります。配信に数秒かかる場合があるため、必要に応じてキューのクエリを繰り返してください。繰り返す場合は新しいイベントIDを使用してください。

このクエリは取得したメッセージを再キューイングするため、別のクエリで同じレコードを取得できます。これは開発時の確認用であり、アプリケーショントラフィックにはAMQPコンシューマーを使用してください。あるいはRabbitMQ管理UIの**Queues and Streams -> docs_outgoing -> Get messages**を開き、テストメッセージを再キューイングするアックモードを選択してください。アックして再キューしないモードで読み取るとメッセージは削除されます。

ダッシュボードでルールとシンクのカウンターを確認し、メッセージが欠落している場合は調査してください。接続済みのコネクターや増加したマッチ数は中間チェックであり、キューのレコードが一致して初めてこのルートが機能していることが確認できます。

## キューが空の場合

| 症状 | チェック項目 |
| --- | --- |
| コネクターが切断されている | RabbitMQの準備状況、共有Dockerネットワーク、`rabbitmq:5672`、仮想ホスト`docs-di`、アカウント権限、TLS設定 |
| ルールがマッチしない | 正確なMQTTトピック`docs/rabbitmq`、ルールが有効か、パブリッシュを受け取ったEMQXインスタンス |
| ルールはマッチするがシンクが失敗 | エクスチェンジの存在、`docs_out`への書き込み権限、シンクのエラー詳細 |
| シンクは成功するがメッセージが見えない | キューのバインディング、ルーティングキー`docs.telemetry`、仮想ホストの一致、別のコンシューマーが既にメッセージを削除していないか。パブリッシャー確認は、ルーティング不能なメッセージがキューに到達した証明ではありません。 |
| 以前のレコードが再度現れる | この検証クエリはメッセージを再キューイングします。新しいイベントIDで新規配信を区別してください。 |

## クリーンアップ

[MQTTでRabbitMQメッセージを受信する](data-bridge-rabbitmq-receive.md)を続ける場合は、RabbitMQコンテナと共有コネクターを保持してください。送信フローが不要になったら、ルール`docs_rabbitmq_send`とシンク`docs_rabbitmq_sink`を削除できます。

両方のRabbitMQタスクが完了したら、未使用のコネクターを削除する前にルール、シンク、ソースを削除してください。以下のコマンドはこのテスト環境のRabbitMQデータ、アカウント、仮想ホスト、キュー、メッセージを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-rabbitmq
docker rm -v docs-di-rabbitmq
```

別のインテグレーションを続ける場合は`emqx-integration`と`emqx-integration-network`を保持してください。すべてのインテグレーションチュートリアルが終了したら、HTTPチュートリアルの[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## 次のステップ

- [MQTTでRabbitMQメッセージを受信する](data-bridge-rabbitmq-receive.md) — コネクターとローカルテスト環境を再利用
- [メッセージヘッダーとプロパティの設定](data-bridge-rabbitmq-reference.md)
- [配信と障害処理の理解](delivery.md)
