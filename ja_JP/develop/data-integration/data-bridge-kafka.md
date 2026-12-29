---
description: "EMQX の Producer コネクターと Sink を使用して MQTT メッセージを Apache Kafka に送信し、レコードを読み取って配信を確認します。"
---

# MQTT メッセージを Apache Kafka に送信する

`t/#` の MQTT メッセージを `testtopic-in` に書き込み、Kafka から対応するレコードを読み取ります。

**検証済みの環境:** Docker 上の EMQX Enterprise 6.3.1 と Apache Kafka 3.9.1。コネクター、Sink、ルールは Dashboard で作成し、異なる 2 件の MQTT ペイロードを Kafka から読み取ることを確認しました。Kafka のツールは Kafka コンテナ内で実行します。

<a id="before-you-begin"></a>

## 前提条件

- Docker を起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) をインストールします。
- 共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用します。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。共有テスト環境では別の EMQX ブローカーを起動するため、既存のクイックスタート用コンテナのデータと認証設定は保持されます。
- コネクターとルールを作成できるアカウントで [Dashboard](http://127.0.0.1:18083) を開きます。この独立したテスト環境では匿名の MQTT 接続を受け入れます。別のブローカーを使用する場合は、その MQTT 認証情報を指定し、クライアントが `t/1` にパブリッシュできることを確認してください。

すでに Kafka クラスターが存在する場合は、以下のコンテナを作成せず、そのクラスターの接続設定と Kafka クライアントツールを使用します。EMQX はブートストラップホスト**および Kafka メタデータで返されるすべてのブローカーアドレス**にアクセスできる必要があります。クラスターの TLS 設定、認証、トピック権限を使用してください。EMQX コンテナ内の `127.0.0.1` は他のコンテナや手元のコンピューターを指しません。

<a id="1-prepare-the-kafka-topic"></a>

<a id="prepare-the-kafka-topic"></a>

## Kafka トピックを準備する

手元のコンピューターで以下を実行します。受信チュートリアルで `docs-di-kafka` をすでに作成している場合は再利用し、コンテナ作成コマンドはスキップします。

```bash
docker run -d --name docs-di-kafka --hostname kafka --network emqx-integration-network --network-alias kafka \
  -e KAFKA_NODE_ID=1 \
  -e KAFKA_PROCESS_ROLES=broker,controller \
  -e KAFKA_LISTENERS=PLAINTEXT://:9092,CONTROLLER://:9093 \
  -e KAFKA_ADVERTISED_LISTENERS=PLAINTEXT://kafka:9092 \
  -e KAFKA_LISTENER_SECURITY_PROTOCOL_MAP=PLAINTEXT:PLAINTEXT,CONTROLLER:PLAINTEXT \
  -e KAFKA_CONTROLLER_LISTENER_NAMES=CONTROLLER \
  -e KAFKA_CONTROLLER_QUORUM_VOTERS=1@kafka:9093 \
  -e KAFKA_INTER_BROKER_LISTENER_NAME=PLAINTEXT \
  -e KAFKA_OFFSETS_TOPIC_REPLICATION_FACTOR=1 \
  -e KAFKA_GROUP_INITIAL_REBALANCE_DELAY_MS=0 \
  -e KAFKA_TRANSACTION_STATE_LOG_REPLICATION_FACTOR=1 \
  -e KAFKA_TRANSACTION_STATE_LOG_MIN_ISR=1 \
  apache/kafka:3.9.1
```

この単一ノードの KRaft セットアップでは [Apache Kafka の公式イメージ](https://kafka.apache.org/39/getting-started/docker/)を使用します。Kafka は共有 Docker ネットワーク上で `kafka:9092` として利用できます。Kafka のポートは手元のコンピューターには公開されません。Kafka の認証や TLS は使用しないため、この一時的なローカルテスト環境でのみ使用してください。

Kafka が起動するまで待ち、送信用のトピックを作成します。

```bash
docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --create --if-not-exists --topic testtopic-in --partitions 1 --replication-factor 1
docker exec docs-di-kafka /opt/kafka/bin/kafka-topics.sh --bootstrap-server kafka:9092 --describe --topic testtopic-in
```

トピックに 1 つのパーティションがあり、リーダーが選出されていることを確認します。起動中に最初のコマンドが Kafka にアクセスできない場合は、`docker logs docs-di-kafka` を確認し、起動完了を待って再試行します。`--if-not-exists` オプションを使用するとトピック作成を安全に再試行できます。

<a id="2-connect-emqx-to-kafka"></a>

<a id="connect-emqx-to-kafka"></a>

## EMQX を Kafka に接続する

1. **Integration -> Connectors -> Create** を開き、**Kafka Producer** を選択して **Next** を選択します。コネクター一覧が空の場合は **Kafka Producer** カードを直接選択します。**Connector Name** を `my-kafka` に設定し、以下のように設定します。

   | フィールド | このテスト環境で使用する値 |
   | --- | --- |
   | Bootstrap Hosts | `kafka:9092`。IPv6 アドレスの形式と **IP Family** の設定については[ネットワーク要件](data-bridge-kafka-reference.md#network-requirements)を参照してください。 |
   | Authentication | `None` |
   | Enable TLS | 無効 |

2. **Test Connectivity** を選択し、成功したことを確認してから **Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択します。続行する前にコネクターが接続済みであることを確認します。別の Kafka 環境については[認証方式](data-bridge-kafka-reference.md#authentication-method)を参照してください。

EMQX 6.3.4 以降を使用し、Kafka 環境で特定のクライアント ID が必要な場合は、[Kafka Producer クライアント ID を設定する](data-bridge-kafka-reference.md#configure-the-kafka-producer-client-id)を参照してください。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開きます。**ID** を `mqtt-to-kafka` に設定し、次の SQL を使用します。

   ```sql
   SELECT * FROM "t/#"
   ```

2. **Add Action** を選択します。**Type of Action** を **Kafka Producer** に設定し、**Action** は **Create Action** のままにします。**Name** を `kafka-send` に設定し、以下のように設定します。

   | フィールド | 値 |
   | --- | --- |
   | Connectors | `my-kafka` |
   | Kafka Topic | `testtopic-in` |
   | Message Key | `${clientid}` |
   | Message Value | `${payload}` |
   | Message Timestamp | `${timestamp}` |
   | Partition Strategy | `key_dispatch` |

   MQTT ペイロードのみを送信するために、デフォルトの **Message Value** `${.}` を `${payload}` に置き換えます。アクションフォームで **Create** を選択します。**Action Outputs** に `kafka-send` が表示されていることを確認してから、ルールのメインページで **Save** を選択します。

   テンプレートで使用するすべてのフィールドが SQL の結果に含まれる必要があります。`SELECT *` にはここで使用するフィールドが含まれています。ヘッダー、圧縮、動的トピック、確認応答、バッファーについては [Kafka リファレンス](data-bridge-kafka-reference.md)を参照してください。

<a id="4-verify-the-kafka-record"></a>

<a id="verify-the-kafka-record"></a>

## Kafka レコードを確認する

1. 手元のコンピューターのターミナルでコンシューマーを起動し、そのまま実行しておきます。

   ```bash
   docker exec docs-di-kafka /opt/kafka/bin/kafka-console-consumer.sh --bootstrap-server kafka:9092 --topic testtopic-in --from-beginning
   ```

   `--from-beginning` は保存済みレコードも表示するため、書き込み後にコンシューマーを起動した場合でもレコードを確認できます。新しいメッセージの識別にはテスト ID を使用してください。

2. 手元のコンピューターの別のターミナルからパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"kafka-001","temperature":25.6}'
   ```

   Kafka コンシューマーに対応するペイロードが出力されることを確認します。

   ```json
   {"test_id":"kafka-001","temperature":25.6}
   ```

3. 2 件目のメッセージをパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"kafka-002","temperature":25.6}'
   ```

   新しいレコードに `kafka-002` と `25.6` が含まれることを確認します。チュートリアルを繰り返す場合は新しいテスト ID を使用してください。ルールのマッチ数とアクションの成功数は失敗箇所の特定に役立ちます。対応するレコードを Kafka から読み取ることによって Kafka への配信を確認できますが、その後のアプリケーションでレコードが処理されたことまでは確認できません。

<a id="troubleshoot"></a>

## トラブルシューティング

| 症状 | 確認事項 |
| --- | --- |
| コネクターが接続できない | 両方のコンテナが `emqx-integration-network` 上にある必要があります。このテスト環境の Bootstrap Hosts は `kafka:9092` です。Kafka の起動ログを確認します。 |
| 接続は成功するが、その後の書き込みが失敗する | ブローカーの `advertised.listeners` アドレス、TLS、認証情報、トピック権限。 |
| ルールがマッチしない | パブリッシュトピックが `t/1`、ルールフィルターが `t/#` であり、ルールが有効になっていることを確認します。 |
| 不明なトピックまたはテンプレート展開エラー | `testtopic-in` を事前に作成し、テンプレートの各フィールドをルールの結果に含めます。 |
| コンシューマーが以前のレコードを出力する | `--from-beginning` には保存済みレコードも含まれます。一意のテスト ID を検索するか、新しいテスト ID でパブリッシュします。 |
| 再接続後に重複が発生する | リクエストのタイムアウトと確認応答の遅延を確認し、後続の処理で重複したテスト ID を扱えるようにします。 |

<a id="clean-up"></a>

## クリーンアップ

Ctrl+C でコンシューマーを停止します。Dashboard で `mqtt-to-kafka`、次に `kafka-send` を削除し、使用されていない場合は `my-kafka` を削除します。

[Kafka メッセージを MQTT で受信する](data-bridge-kafka-receive.md)に進む場合は、`docs-di-kafka`、`emqx-integration`、`emqx-integration-network` を起動したままにします。受信チュートリアルでは別の Kafka トピックとコネクターを使用します。

Kafka の双方向の転送テストが終了したら、`kafka-to-mqtt`、`kafka-in`、使用されなくなった `my-kafka-consumer` コネクターを作成している場合は、それらを削除します。続いて Kafka コンテナを削除します。以下のコマンドはこのテスト環境の Kafka レコードを削除します。

```bash
docker stop docs-di-kafka
docker rm -v docs-di-kafka
```

他のデータ統合チュートリアル用に共有ブローカーとネットワークは保持します。すべてのチュートリアルが完了した後、[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。

次のステップ：[Kafka メッセージを MQTT で受信する](data-bridge-kafka-receive.md)、[別のデータ統合を選択する](data-bridges.md)、または[配信動作](delivery.md)を参照してください。
