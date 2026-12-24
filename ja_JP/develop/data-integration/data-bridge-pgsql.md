---
description: "EMQXのルールとSinkを使ってMQTTメッセージをPostgreSQLに保存し、宛先の行をクエリして配信を検証します。"
---

# MQTTメッセージをPostgreSQLに保存する

JSON形式のテレメトリをPostgreSQLテーブルに書き込むルールを作成します。メッセージをパブリッシュし、テーブルをクエリして到達を確認します。

**検証環境:** EMQX Enterprise 6.3.1、PostgreSQL 17.9、MQTTX CLI 1.13.0、macOS ARM64ホスト上のDocker Engine 29.8.2。コネクター、Sink、およびルールはダッシュボードで作成しました。両方のテストメッセージはPostgreSQLから期待されるフィールドとタイムスタンプでクエリされました。

## はじめに

Linuxコンテナを実行するDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは使い捨てのローカルネットワークとサンプル認証情報を使用します。既存のデプロイメントの場合は、**EMQXから到達可能な**データベースアドレス、必要なテーブル権限を持つデータベースアカウント、および適切なTLSを使用してください。

もし別の統合チュートリアルで`docs-di-lab`と`docs-di-emqx`がすでに起動している場合は、それらを再利用して以下の**PostgreSQLの準備**に進んでください。

新しいラボの場合は、[HTTPチュートリアルのはじめに](data-bridge-webhook.md#before-you-begin)だけを完了してからここに戻ってください。そのセクションでは共有のEMQXブローカーを起動し、既存のQuick Startコンテナのデータを削除せずに処理します。HTTPレシーバーの起動やHTTP統合の作成は不要です。

この統合ラボには[ダッシュボード](http://127.0.0.1:18083)を使用します。この別ノードは認証情報なしでMQTTクライアントを受け入れ、Quick Startから認証や認可設定を継承しません。ローカルに保ち、他のコンピューターに公開する前に[セキュリティガイド](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-postgresql"></a>

## PostgreSQLの準備

ご自身のコンピューターで実行してください。PostgreSQLは`docs-di-lab`ネットワーク上の他のコンテナから到達可能です。このコマンドはホストへのポート公開を行いません。

```bash
docker run -d --name docs-di-postgres --network docs-di-lab --network-alias postgres -e POSTGRES_USER=emqx -e POSTGRES_PASSWORD=emqx-local-demo -e POSTGRES_DB=emqx_data postgres:17.9
docker exec docs-di-postgres pg_isready -U emqx -d emqx_data
```

**accepting connections**が表示されるまで待ち、次にデータベースシェルを開きます。

```bash
docker exec -it docs-di-postgres psql -U emqx -d emqx_data
```

`psql`内でテーブルを作成します。

```sql
CREATE TABLE mqtt_messages (
  id BIGSERIAL PRIMARY KEY,
  event_id TEXT NOT NULL,
  client_id TEXT,
  topic TEXT,
  temperature DOUBLE PRECISION,
  received_at TIMESTAMPTZ NOT NULL
);
```

`\q`で`psql`を終了します。アプリケーションレベルの`event_id`によりテストメッセージの検索が容易になります。この例では重複排除は実装していません。

<a id="2-connect-emqx-to-postgresql"></a>

## EMQXをPostgreSQLに接続する

1. ダッシュボードで**Integration -> Connectors**を開きます。空のリストの場合は**PostgreSQL**カードを選択します。すでにコネクターがある場合は**Create -> PostgreSQL -> Next**を選択します。以下を入力してください。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_postgres` |
   | Server Host | `postgres:5432` |
   | Database Name | `emqx_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Enable TLS | このローカルラボではオフ |

2. **Test Connectivity**を選択し成功を確認後、**Create**を選択します。**Created Successfully**ダイアログで**Back to Connector List**を選択し、`docs_postgres`が接続済みであることを確認して続行してください。

EMQXコンテナ内部の`127.0.0.1`はそのコンテナ自身を指すため、PostgreSQLにはネットワークエイリアス`postgres`を使用してください。

<a id="3-route-messages-to-the-table"></a>

## メッセージをテーブルにルーティングする

**Integration -> Rules -> Create**を開きます。**ID**に`docs_postgres_rule`を設定し、SQLを以下に置き換えます。

```sql
SELECT
  payload.event_id AS event_id,
  payload.temperature AS temperature,
  clientid,
  topic,
  timestamp
FROM "docs/postgresql"
```

**Add Action**を選択します。**Type of Action**を**PostgreSQL**に設定し、**Action**は**Create Action**のままにします。**Name**を`docs_postgres_sink`に設定し、**Connectors**で`docs_postgres`を選択します。**SQL Template**を以下に設定してください。

```sql
INSERT INTO mqtt_messages(event_id, client_id, topic, temperature, received_at)
VALUES (${event_id}, ${clientid}, ${topic}, ${temperature}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

これらのプレースホルダーはプリペアドステートメントのパラメータとしてバインドされます。引用符を付けたり末尾にセミコロンを追加しないでください。すべてのプレースホルダーはルールで選択されている必要があります。

アクションフォームで**Create**を選択し、`docs_postgres_sink`が**Action Outputs**に表示されていることを確認してから、メインのルールページで**Save**を選択します。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. ご自身のコンピューターで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-001","temperature":21.5}'
   ```

2. 対象テーブルをクエリします。

   ```bash
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id = 'pg-001';"
   ```

   結果には`pg-001`、`docs-integration-pub`、`docs/postgresql`、および`21.5`が含まれている必要があります。このラボの書き込みは非同期です。行がすぐに見えない場合は数秒待ってから再度クエリしてください。設定したバッチ遅延も考慮してください。

3. 2つ目のイベントをパブリッシュし、両方のIDをクエリして新しい受信が最初の行と区別できることを確認します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-002","temperature":21.5}'
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id IN ('pg-001', 'pg-002') ORDER BY id;"
   ```

   両方のイベントIDが期待されるクライアントID、トピック、および温度と共に表示される必要があります。コネクターのステータスとルールのメトリクスは配信の診断に役立ち、データベースの行がこのタスクの結果を確認します。

## 行が見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | データベースの準備状況、`postgres:5432`、共有Dockerネットワーク、データベース名、認証情報、TLS設定。 |
| ルールのマッチ数が増えない | 正確なトピック`docs/postgresql`、ルールの有効状態、パブリッシュを受け取るEMQXインスタンス。 |
| ルールはマッチするがSinkが失敗する | テーブル・カラム名、アカウント権限、選択されたエイリアス、プリペアドステートメントのサポート、Sinkのエラー詳細。 |
| 重複行がある | リトライやアプリケーションの再送を調査。重複排除が必要な場合は安定したビジネスイベントIDと意図的なユニークネス／アップサート戦略を使用。 |

## 接続イベントを記録する

メッセージフィールドと区別するため、別のルールとSinkを使用します。`emqx_data`に以下を作成してください。

```sql
CREATE TABLE emqx_client_events (
  id BIGSERIAL PRIMARY KEY,
  client_id TEXT,
  event TEXT,
  occurred_at TIMESTAMPTZ
);
```

ルールSQL:

```sql
SELECT clientid, event, timestamp
FROM "$events/client/connected", "$events/client/disconnected"
```

同じコネクターを再利用したSinkのSQLテンプレート:

```sql
INSERT INTO emqx_client_events(client_id, event, occurred_at)
VALUES (${clientid}, ${event}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

識別可能なクライアントIDでクライアントを接続・切断し、そのIDを`emqx_client_events`でクエリしてください。古いイベントトピックエイリアスも引き続きサポートされていますが、新しいルールには上記の現在の名前を使用してください。[イベントフィールドリファレンス](rule-sql-events-and-fields.md)も参照してください。

## 本番環境向け設定

- SQLに必要な権限のみを持つデータベースアカウントを使用してください。[外部リソースのTLS設定](../../guides/network/overview.md#tls-for-external-resource-access)も行ってください。
- EMQX 5.7.1以降で利用可能な**Prepared Statementsを無効化**は、データベースサービスやプーラーがそのモードを要求する場合のみ有効にしてください。サービスおよびプーラーのバージョンでサポートを確認し、PgBouncerのトランザクションプーリング展開がすべて同じ機能を持つとは限らないことに注意してください。
- PostgreSQL統合はソースドキュメントでMatrixDBもカバーしています。SQLおよびサービスの互換性をデプロイメントに合わせて確認してください。
- 必要な障害時の動作には[バッファリング、期限切れ、リトライ、フォールバックアクション](delivery.md)を設定してください。MQTTのアックはコミット済みのデータベース行を保証しません。

## クリーンアップ

このチュートリアルのルールを削除し、続いてそのSink、最後にダッシュボードでコネクター`docs_postgres`を削除してください。コネクターが他で使用されている場合は、その統合に影響するため、リンクされたリソースを事前に確認してください。

以下のコマンドはこのラボのデータベースとデータを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-postgres
docker rm -v docs-di-postgres
```

[Kafka](data-bridge-kafka.md)や他の統合を続ける場合は`docs-di-emqx`と`docs-di-lab`を保持してください。すべての統合チュートリアルが終了したら、[HTTPチュートリアルの最後の共有ラボクリーンアップ](data-bridge-webhook.md#clean-up)に従い、ラボブローカーとネットワークを削除し、保存したQuick Startコンテナを再起動してください。HTTP固有のクリーンアップコマンドは、HTTP統合を作成していない場合はスキップしてください。

## 次のステップ

- [Kafkaにメッセージを送信](data-bridge-kafka.md)し、続けて[KafkaメッセージをMQTTで受信](data-bridge-kafka-receive.md)、統合ラボを再利用します。
- ここから開始し、次にエンドポイントを試したい場合は[HTTPにメッセージを送信](data-bridge-webhook.md)。
- [ルール出力の変換やフィルタリング](rule-get-started.md)。
- [配信失敗とメトリクスの検査](delivery.md#metrics-and-health)。
- [他の統合を選択](data-bridges.md)。
