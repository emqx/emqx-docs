---
description: "MQTTペイロードをRabbitMQのエクスチェンジ経由でキューにルーティングします。2つのメッセージをパブリッシュし、両方が到着したことをキューで確認します。"
---

# MQTTメッセージをRabbitMQに送信する

MQTTペイロードをRabbitMQのエクスチェンジ経由でキューにルーティングします。2つのメッセージをパブリッシュし、両方が到着したことをキューで確認します。

**テスト環境:** EMQX 6.3.1、RabbitMQ 4.1.8、およびmacOS ARM64のDockerホスト上のMQTTX CLI 1.13.0。コネクター、シンク、およびルールはダッシュボードでバッチサイズ `1` に設定して作成しました。両方のペイロードは、宛先キューから期待通りのエクスチェンジ、ルーティングキー、およびパーシステント配信モードで取得されました。

## はじめに

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、`curl`、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルではEMQX Enterprise 6.3.1とRabbitMQ 4.1.8を使い、公開されたサンプル認証情報で使い捨てのローカルラボを構築します。既存のデプロイメントでは、**すべてのEMQXノードから到達可能な**アドレス、必要な仮想ホスト権限を持つアカウント、および適切なTLSを使用してください。

`docs-di-lab` と `docs-di-emqx` が既に起動している場合は再利用してください。新しいラボの場合は、[HTTPチュートリアルのはじめに](data-bridge-webhook.md#before-you-begin)だけを完了し、ここに戻ってきてください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。

[ダッシュボード](http://127.0.0.1:18083)を開きます。この別ラボのブローカーは認証情報なしでMQTT接続を受け入れ、クイックスタートの認証・認可設定は継承しません。

## RabbitMQの準備

ご自身のコンピューターで実行してください。AMQPリスナーはDockerネットワーク内にとどまり、管理APIはコンピューターのポート`15672`でのみ利用可能です：

```bash
docker run -d --name docs-di-rabbitmq --network docs-di-lab --network-alias rabbitmq --hostname docs-di-rabbitmq -e RABBITMQ_DEFAULT_USER=setup -e RABBITMQ_DEFAULT_PASS=emqx-root-local-demo -e RABBITMQ_DEFAULT_VHOST=docs-di -p 127.0.0.1:15672:15672 rabbitmq:4.1.8-management
docker exec docs-di-rabbitmq rabbitmq-diagnostics -q ping
```

初期化には1分ほどかかることがあります。準備完了チェックが成功するまで繰り返し、その後管理APIの応答を確認してください：

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/overview
```

EMQXコネクターで使用するアプリケーションアカウントを作成します：

```bash
docker exec docs-di-rabbitmq rabbitmqctl add_user emqx emqx-local-demo
docker exec docs-di-rabbitmq rabbitmqctl set_permissions -p docs-di emqx '^$' '^docs_out$' '^docs_incoming$'
```

これらの権限により、`emqx` は仮想ホスト `docs-di` 内でエクスチェンジ `docs_out` にパブリッシュし、キュー `docs_incoming` をコンシュームできます。アカウントはリソースの作成権限や管理アクセスを持ちません。`setup` アカウントはこのラボの準備と検査用であり、コネクターで使用しないでください。これらの公開認証情報は使い捨てラボ用です。RabbitMQのデフォルト `guest` アカウントのリモートアクセスは有効にしないでください。

<a id="1-create-the-exchange-and-queue"></a>

## エクスチェンジとキューの作成

ご自身のコンピューターで、ラボ準備用アカウントを使って実行します：

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/exchanges/docs-di/docs_out -d '{"type":"direct","durable":true,"auto_delete":false,"internal":false,"arguments":{}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing -d '{"routing_key":"docs.telemetry","arguments":{}}'
```

成功すると空のレスポンスが返ることがあります。バインディングを確認します：

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing
```

結果にはソースが `docs_out`、宛先が `docs_outgoing`、ルーティングキーが `docs.telemetry` と含まれている必要があります。あるいは、[RabbitMQ管理UI](http://127.0.0.1:15672)に `setup` / `emqx-root-local-demo` でログインし、仮想ホスト `docs-di` 内の同じエクスチェンジ、キュー、バインディングを確認してください。

テスト前にエクスチェンジ、キュー、バインディングが存在している必要があります。耐久性のあるエクスチェンジはエクスチェンジのメタデータを保持しますが、メッセージ自体をすべて耐久化するわけではありません。

## コネクターの作成

1. ダッシュボードで **Integration -> Connectors** を開きます。リストが空の場合は **RabbitMQ** カードを選択します。既にコネクターがある場合は **Create -> RabbitMQ -> Next** を選択し、以下を入力します：

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_rabbitmq` |
   | Servers | `rabbitmq` |
   | Port | `5672` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Virtual Host | `docs-di` |
   | Enable TLS | このローカルラボではオフ |

2. **Test Connectivity** を選択し成功を確認後、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_rabbitmq` が接続済みであることを確認します。

EMQXコンテナ内の `127.0.0.1` はそのコンテナ自身を指し、RabbitMQではありません。ネットワークエイリアス `rabbitmq` とAMQPポート `5672` を使い、管理ポート `15672` は使わないでください。

このコネクターは[受信タスク](data-bridge-rabbitmq-receive.md)でも再利用可能です。[RabbitMQリファレンス](data-bridge-rabbitmq-reference.md)では複数ノードやメッセージプロパティについて説明しています。

<a id="2-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** を開き、**ID** に `docs_rabbitmq_send` を設定し、SQLを以下に置き換えます：

   ```sql
   SELECT payload
   FROM "docs/rabbitmq"
   ```

2. **Add Action** を選択し、**Type of Action** を **RabbitMQ** に設定、**Action** は **Create Action** のままにします。以下を入力します：

   | フィールド | 値 |
   | --- | --- |
   | Name | `docs_rabbitmq_sink` |
   | Connectors | `docs_rabbitmq` |
   | Exchange | `docs_out` |
   | Routing Key | `docs.telemetry` |
   | Message Delivery Mode | `persistent` |
   | Wait for Publish Confirmations | On |
   | Payload Template | `${payload}` |

   **Headers Template** と **Properties Template** は空のままにします。**Advanced Settings** でバッチサイズをこの最初のテスト用に `1` に設定し、他の設定は変更しません。

3. アクションフォームで **Create** を選択し、`docs_rabbitmq_sink` が **Action Outputs** に表示されることを確認後、ルールのメインページで **Save** を選択します。シンクのみの作成ではルールは保存されません。

パーシステントモードと耐久リソースはRabbitMQの永続化に関係します。パブリッシャー確認はブローカーが受け入れたことのチェックポイントであり、コンシューマーがメッセージを処理した証明ではありません。

<a id="3-verify-the-queued-message"></a>

## キューに入ったメッセージの確認

ご自身のコンピューターで実行します：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-001","temperature":21.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-002","temperature":22.5}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing/get -d '{"count":10,"ackmode":"ack_requeue_true","encoding":"auto","truncate":50000}'
```

レスポンスに両方のイベントIDが `payload` フィールドに含まれ、温度がそれぞれ `21.5` と `22.5` であることを確認してください。各レコードにはエクスチェンジ `docs_out`、ルーティングキー `docs.telemetry`、および `properties.delivery_mode` が `2`（パーシステント）であることが表示されます。配信に数秒かかる場合があるため、必要に応じてキューのクエリを繰り返してください。パブリッシュを繰り返す際は新しいイベントIDを使用してください。

このクエリは取得したメッセージを再キューイングするため、別のクエリで同じレコードが返されます。これは開発時の確認用であり、アプリケーションのトラフィックにはAMQPコンシューマーを使用してください。あるいはRabbitMQ管理UIの **Queues and Streams -> docs_outgoing -> Get messages** を開き、テストメッセージを再キューイングするアックモードを選択してください。アックして再キューイングしないモードで読み取るとメッセージは削除されます。

ダッシュボードでルールとシンクのカウンターを確認し、メッセージが欠落していないかを調べてください。コネクターが接続済みでマッチ数が増えていることは中間チェックであり、キューのレコードが一致することでルートが確認できます。

## キューが空の場合

| 症状 | チェック項目 |
| --- | --- |
| コネクターが切断されている | RabbitMQの準備状況、共有Dockerネットワーク、`rabbitmq:5672`、仮想ホスト `docs-di`、アカウント権限、TLS設定 |
| ルールがマッチしない | 正確なMQTTトピック `docs/rabbitmq`、有効なルール、パブリッシュを受信しているEMQXインスタンス |
| ルールはマッチするがシンクが失敗する | エクスチェンジの存在、`docs_out` への書き込み権限、シンクのエラー詳細 |
| シンクは成功するがメッセージが見えない | キューのバインディング、ルーティングキー `docs.telemetry`、仮想ホストの一致、他のコンシューマーが既にメッセージを削除していないか。パブリッシャー確認はルーティング不能なメッセージがキューに届いた証明ではありません。 |
| 以前のレコードが再度現れる | この検証クエリはメッセージを再キューイングします。新しいイベントIDで新規配信を識別してください。 |

## クリーンアップ

[MQTTでRabbitMQメッセージを受信する](data-bridge-rabbitmq-receive.md)を続ける場合は、RabbitMQコンテナと共有コネクターを保持してください。送信フローが不要になったら、ルール `docs_rabbitmq_send` とシンク `docs_rabbitmq_sink` を削除できます。

両方のRabbitMQタスクが終了したら、未使用のコネクターを削除する前にルール、シンク、ソースを削除してください。以下のコマンドはこのラボのRabbitMQデータ、アカウント、仮想ホスト、キュー、メッセージを削除します。上記で作成したコンテナに対してのみ実行してください：

```bash
docker stop docs-di-rabbitmq
docker rm -v docs-di-rabbitmq
```

別のインテグレーションを続ける場合は `docs-di-emqx` と `docs-di-lab` を保持してください。すべてのインテグレーションチュートリアルが終了したら、[HTTPチュートリアルの共有ラボクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## 次のステップ

- [MQTTでRabbitMQメッセージを受信する](data-bridge-rabbitmq-receive.md)、コネクターとローカルラボを再利用
- [メッセージヘッダーとプロパティの設定](data-bridge-rabbitmq-reference.md)
- [配信と障害処理の理解](delivery.md)
