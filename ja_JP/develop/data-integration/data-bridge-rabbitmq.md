---
description: "RabbitMQ のエクスチェンジを経由して MQTT ペイロードをキューにルーティングします。2 つのメッセージをパブリッシュし、キューで両方の到着を確認します。"
---

# MQTT メッセージを RabbitMQ に送信する

RabbitMQ のエクスチェンジを経由して MQTT ペイロードをキューにルーティングします。2 つのメッセージをパブリッシュし、キューで両方の到着を確認します。

**テスト済み環境:** macOS ARM64 の Docker ホスト上の EMQX 6.3.1、RabbitMQ 4.1.8、MQTTX CLI 1.13.0。ダッシュボードでコネクター、Sink、ルールを作成し、Batch Size を `1` に設定しました。想定されたエクスチェンジ、ルーティングキー、永続化配信モードで両方のペイロードを送信先キューから取得できました。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、`curl`、EMQX ダッシュボードへのアクセス権が必要です。このチュートリアルでは、公開されたサンプル認証情報を使用する一時的なローカル環境で EMQX Enterprise 6.3.1 と RabbitMQ 4.1.8 を使用します。既存のデプロイメントを使用する場合は、**すべての EMQX ノードから**アクセス可能なアドレス、必要な仮想ホスト権限を持つアカウント、必要に応じて TLS を使用してください。

共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用します。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。

[ダッシュボード](http://127.0.0.1:18083)を開きます。この独立したテスト用ブローカーは認証情報なしで MQTT 接続を受け入れます。クイックスタートの認証および認可設定は引き継がれません。

<a id="prepare-rabbitmq"></a>

## RabbitMQ を準備する

作業用マシンで実行します。AMQP リスナーは Docker ネットワーク内にとどまります。管理 API は作業用マシンのポート `15672` でのみ利用できます。

```bash
docker run -d --name docs-di-rabbitmq --network emqx-integration-network --network-alias rabbitmq --hostname docs-di-rabbitmq -e RABBITMQ_DEFAULT_USER=setup -e RABBITMQ_DEFAULT_PASS=emqx-root-local-demo -e RABBITMQ_DEFAULT_VHOST=docs-di -p 127.0.0.1:15672:15672 rabbitmq:4.1.8-management
docker exec docs-di-rabbitmq rabbitmq-diagnostics -q ping
```

初期化には 1 分ほどかかる場合があります。準備完了のチェックが成功するまで繰り返し、管理 API が応答することを確認します。

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/overview
```

EMQX コネクターが使用するアプリケーションアカウントを作成します。

```bash
docker exec docs-di-rabbitmq rabbitmqctl add_user emqx emqx-local-demo
docker exec docs-di-rabbitmq rabbitmqctl set_permissions -p docs-di emqx '^$' '^docs_out$' '^docs_incoming$'
```

これらの権限により、`emqx` は仮想ホスト `docs-di` 内のエクスチェンジ `docs_out` にパブリッシュし、キュー `docs_incoming` から消費できます。このアカウントはリソースを作成できず、管理アクセス権もありません。`setup` アカウントはこのテスト環境の準備と確認に使用します。コネクターには使用しないでください。公開された認証情報はこの一時的な環境でのみ使用します。RabbitMQ のデフォルトの `guest` アカウントへのリモートアクセスを有効にしないでください。

<a id="1-create-the-exchange-and-queue"></a>

<a id="create-the-exchange-and-queue"></a>

## エクスチェンジとキューを作成する

テスト環境のセットアップ用アカウントを使用して、作業用マシンで実行します。

```bash
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/exchanges/docs-di/docs_out -d '{"type":"direct","durable":true,"auto_delete":false,"internal":false,"arguments":{}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X PUT http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing -d '{"durable":true,"auto_delete":false,"arguments":{"x-queue-type":"classic"}}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing -d '{"routing_key":"docs.telemetry","arguments":{}}'
```

作成に成功しても空のレスポンスボディが返ることがあります。バインディングを確認します。

```bash
curl -fsS -u setup:emqx-root-local-demo http://127.0.0.1:15672/api/bindings/docs-di/e/docs_out/q/docs_outgoing
```

結果にはソース `docs_out`、宛先 `docs_outgoing`、ルーティングキー `docs.telemetry` が含まれている必要があります。または [RabbitMQ 管理 UI](http://127.0.0.1:15672) を開き、`setup` / `emqx-root-local-demo` でサインインして、仮想ホスト `docs-di` 内の同じエクスチェンジ、キュー、バインディングを確認します。

Sink をテストする前に、エクスチェンジ、キュー、バインディングが存在する必要があります。耐久性のあるエクスチェンジはエクスチェンジのメタデータを保持します。すべてのメッセージを永続化するには、メッセージ側の設定も必要です。

<a id="create-the-connector"></a>

## コネクターの作成

1. ダッシュボードで **Integration -> Connectors** を開きます。リストが空の場合は **RabbitMQ** カードを選択します。すでにコネクターがある場合は **Create -> RabbitMQ -> Next** を選択します。以下の設定を入力します。

   | 設定 | 値 |
   | --- | --- |
   | Connector Name | `docs_rabbitmq` |
   | Servers | `rabbitmq` |
   | Port | `5672` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Virtual Host | `docs-di` |
   | Enable TLS | この隔離されたローカル環境では無効 |

2. **Test Connectivity** を選択して成功を確認し、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択します。`docs_rabbitmq` が接続済みであることを確認します。

EMQX コンテナ内の `127.0.0.1` はコンテナ自身を指します。RabbitMQ への接続にはネットワークエイリアス `rabbitmq` と AMQP ポート `5672` を使用し、管理ポート `15672` は使用しません。

このコネクターは[受信タスク](data-bridge-rabbitmq-receive.md)で再利用できます。[RabbitMQ リファレンス](data-bridge-rabbitmq-reference.md)では複数ノードとメッセージプロパティについて説明しています。

<a id="2-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** を開きます。**ID** を `docs_rabbitmq_send` に設定し、SQL を以下に置き換えます。

   ```sql
   SELECT payload
   FROM "docs/rabbitmq"
   ```

2. **Add Action** を選択します。**Type of Action** を **RabbitMQ** に設定し、**Action** は **Create Action** のままにします。以下の設定を入力します。

   | フィールド | 値 |
   | --- | --- |
   | Name | `docs_rabbitmq_sink` |
   | Connectors | `docs_rabbitmq` |
   | Exchange | `docs_out` |
   | Routing Key | `docs.telemetry` |
   | Message Delivery Mode | `persistent` |
   | Wait for Publish Confirmations | 有効 |
   | Payload Template | `${payload}` |

   **Headers Template** と **Properties Template** は空のままにします。初回のテストでは **Advanced Settings** の **Batch Size** を `1` に設定します。他の設定は変更しません。

3. アクションフォームで **Create** を選択します。**Action Outputs** に `docs_rabbitmq_sink` が表示されることを確認し、ルールのメインページで **Save** を選択します。Sink の作成後、ルールも保存する必要があります。

   永続化モードと耐久性のあるリソースは RabbitMQ の永続化に関する設定です。パブリッシャー確認応答はブローカーによる受け入れを示します。コンシューマーの処理完了は別途確認してください。

<a id="3-verify-the-queued-message"></a>

<a id="verify-the-queued-message"></a>

## キュー内のメッセージを確認する

作業用マシンで実行します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-001","temperature":21.5}'
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-rabbitmq-pub -t docs/rabbitmq -m '{"event_id":"rabbitmq-out-002","temperature":22.5}'
curl -fsS -u setup:emqx-root-local-demo -H 'content-type: application/json' -X POST http://127.0.0.1:15672/api/queues/docs-di/docs_outgoing/get -d '{"count":10,"ackmode":"ack_requeue_true","encoding":"auto","truncate":50000}'
```

レスポンスの `payload` フィールドに両方のイベント ID が含まれ、温度が `21.5` と `22.5` であることを確認します。各レコードにはエクスチェンジ `docs_out`、ルーティングキー `docs.telemetry`、`properties.delivery_mode` の値 `2` (永続化) が表示されるはずです。数秒待ち、必要に応じてキューのクエリを繰り返します。再度パブリッシュする場合は新しいイベント ID を使用します。

クエリは取得したメッセージをキューに戻すため、次のクエリで同じレコードが返る場合があります。これは開発用の確認手順です。アプリケーションのトラフィックには AMQP コンシューマーを使用してください。または RabbitMQ 管理 UI の **Queues and Streams -> docs_outgoing -> Get messages** を開き、テストメッセージをキューに戻す確認応答モードを選択します。確認応答を行い再キューイングしないモードで読み取ると、メッセージは削除されます。

メッセージが見つからない場合は、ダッシュボードでルールと Sink のカウンターを確認します。コネクターの接続状態やルールのマッチ数の増加は中間的な確認です。キュー内の一致するレコードでこのルートの配信を確認できます。

<a id="if-the-queue-is-empty"></a>

## キューが空の場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | RabbitMQ の準備状態、共有 Docker ネットワーク、`rabbitmq:5672`、仮想ホスト `docs-di`、アカウントの権限、TLS 設定。 |
| ルールがマッチしない | 正確な MQTT トピック `docs/rabbitmq`、ルールの有効化、パブリッシュを受信する EMQX インスタンス。 |
| ルールはマッチするが Sink が失敗する | エクスチェンジの存在、`docs_out` への書き込み権限、Sink のエラー詳細。 |
| Sink は成功するがメッセージが見つからない | キューのバインディング、ルーティングキー `docs.telemetry`、仮想ホストの一致、他のコンシューマーがすでにメッセージを削除したかどうか。パブリッシャー確認応答ではルーティングできなかったメッセージのキューへの到着を保証できません。 |
| 以前のレコードが再び表示される | この確認クエリはメッセージをキューに戻します。新しい配信を識別するには、新しいイベント ID を照合してください。 |

<a id="clean-up"></a>

## クリーンアップ

[RabbitMQ メッセージを MQTT で受信する](data-bridge-rabbitmq-receive.md)に進む場合は、RabbitMQ コンテナと共有コネクターを保持します。送信フローが不要になったら、ルール `docs_rabbitmq_send`、Sink `docs_rabbitmq_sink` の順に削除できます。

両方の RabbitMQ タスクが完了したら、ルール、Sink、Source を削除してから未使用のコネクターを削除します。以下のコマンドは、このテスト環境の RabbitMQ データ、アカウント、仮想ホスト、キュー、メッセージを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-rabbitmq
docker rm -v docs-di-rabbitmq
```

別のデータ統合を試す場合は `emqx-integration` と `emqx-integration-network` を保持します。すべてのデータ統合チュートリアルが完了したら、[HTTP チュートリアルの共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していない HTTP 固有のリソースに関する手順はスキップします。

<a id="next-steps"></a>

## 次のステップ

- コネクターとローカル環境を再利用して [RabbitMQ メッセージを MQTT で受信する](data-bridge-rabbitmq-receive.md)。
- [メッセージのヘッダーとプロパティを設定する](data-bridge-rabbitmq-reference.md)。
- [配信と障害処理を理解する](delivery.md)。
