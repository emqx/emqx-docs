---
description: "EMQXのルールとSinkを使ってMQTTメッセージをPostgreSQLに保存し、配信を確認するために宛先の行をクエリします。"
---

# MQTTメッセージをPostgreSQLに保存する

JSON形式のテレメトリをPostgreSQLのテーブルに書き込むルールを作成します。メッセージをパブリッシュし、テーブルをクエリして到達を確認します。

**動作検証環境:** EMQX Enterprise 6.3.1、PostgreSQL 17.9、MQTTX CLI 1.13.0、macOS ARM64ホスト上のDocker Engine 29.8.2。コネクター、Sink、ルールはダッシュボードで作成しました。テストメッセージはPostgreSQLから期待されるフィールドとタイムスタンプでクエリできました。

## はじめに

Linuxコンテナを実行可能なDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。このチュートリアルでは使い捨てのローカルネットワークとサンプル認証情報を使用します。既存のデプロイメントでは、**EMQXから到達可能な**データベースアドレス、必要なテーブル権限を持つデータベースアカウント、および適切なTLS設定を使用してください。

共有Dockerネットワーク `emqx-integration-network` が既に存在し、EMQXコンテナ `emqx-integration` がその上で稼働している場合は、この共有テスト環境を再利用し、以下の[PostgreSQLの準備](#1-prepare-postgresql)に進んでください。そうでない場合は、HTTPチュートリアルの[共有テスト環境セットアップ](data-bridge-webhook.md#before-you-begin)に従い、ここに戻ってきてください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。このセットアップは共有EMQXブローカーを起動し、既存のQuick Startコンテナ内のデータを保持します。

この共有テスト環境には[ダッシュボード](http://127.0.0.1:18083)を使用します。この独立したノードは認証情報なしでMQTTクライアントを受け入れ、Quick Startから認証や認可設定を継承しません。ローカル環境に留め、他のコンピューターに公開する前に[セキュリティガイド](../../guides/security-guide.md)を必ず確認してください。

<a id="1-prepare-postgresql"></a>

## PostgreSQLの準備

ご自身のコンピューターで実行してください。PostgreSQLは `emqx-integration-network` 上の他のコンテナから到達可能です。このコマンドはホストへのポート公開を行いません。

```bash
docker run -d --name docs-di-postgres --network emqx-integration-network --network-alias postgres -e POSTGRES_USER=emqx -e POSTGRES_PASSWORD=emqx-local-demo -e POSTGRES_DB=emqx_data postgres:17.9
docker exec docs-di-postgres pg_isready -U emqx -d emqx_data
```

**accepting connections** が表示されるまで待ち、データベースシェルを開きます。

```bash
docker exec -it docs-di-postgres psql -U emqx -d emqx_data
```

`psql` 内でテーブルを作成します。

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

`\q` で `psql` を終了します。アプリケーションレベルの `event_id` はテストメッセージの検索を容易にします。この例では重複排除は実装していません。

<a id="2-connect-emqx-to-postgresql"></a>

## EMQXをPostgreSQLに接続する

1. ダッシュボードで **Integration -> Connectors** を開きます。空のリストの場合は **PostgreSQL** カードを選択します。既にコネクターがある場合は **Create -> PostgreSQL -> Next** を選択し、以下を入力します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_postgres` |
   | Server Host | `postgres:5432` |
   | Database Name | `emqx_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Enable TLS | この孤立したローカルテスト環境ではオフ |

2. **Test Connectivity** を選択し成功を確認後、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_postgres` が接続済みであることを確認して続行します。

EMQXコンテナ内の `127.0.0.1` はそのコンテナ自身を指し、PostgreSQLではありません。このテスト環境ではネットワークエイリアス `postgres` を使用してください。

<a id="3-route-messages-to-the-table"></a>

## メッセージをテーブルにルーティングする

**Integration -> Rules -> Create** を開きます。**ID** に `docs_postgres_rule` を設定し、SQLを以下に置き換えます。

```sql
SELECT
  payload.event_id AS event_id,
  payload.temperature AS temperature,
  clientid,
  topic,
  timestamp
FROM "docs/postgresql"
```

**Add Action** を選択します。**Type of Action** を **PostgreSQL** に設定し、**Action** は **Create Action** のままにします。**Name** に `docs_postgres_sink` を設定し、**Connectors** で `docs_postgres` を選択します。**SQL Template** に以下を設定します。

```sql
INSERT INTO mqtt_messages(event_id, client_id, topic, temperature, received_at)
VALUES (${event_id}, ${clientid}, ${topic}, ${temperature}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

これらのプレースホルダーはプリペアドステートメントのパラメーターとしてバインドされます。引用符で囲んだり、末尾にセミコロンを付けたりしないでください。すべてのプレースホルダーはルールで選択されている必要があります。

アクションフォームで **Create** を選択します。`docs_postgres_sink` が **Action Outputs** に表示されていることを確認し、メインのルールページで **Save** を選択します。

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

   結果に `pg-001`、`docs-integration-pub`、`docs/postgresql`、および `21.5` が含まれている必要があります。このテスト環境では書き込みは非同期です。行がすぐに見えない場合は数秒待って再度クエリしてください。設定したバッチ遅延も考慮してください。

3. 2つ目のイベントをパブリッシュし、両方のIDをクエリして最初の行と区別します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-002","temperature":21.5}'
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id IN ('pg-001', 'pg-002') ORDER BY id;"
   ```

   両方のイベントIDが期待されるクライアントID、トピック、温度と共に表示される必要があります。コネクターの状態やルールのメトリクスは配信の診断に役立ちます。データベースの行はこのタスクの結果を確認します。

## 行が見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | データベースの準備状況、`postgres:5432`、共有Dockerネットワーク、データベース名、認証情報、TLS設定。 |
| ルールのマッチカウントが増えない | 正確なトピック `docs/postgresql`、ルールの有効状態、パブリッシュを受信しているEMQXインスタンス。 |
| ルールはマッチするがSinkが失敗する | テーブル／カラム名、アカウント権限、選択されたエイリアス、プリペアドステートメント対応、Sinkのエラー詳細。 |
| 重複行がある | リトライやアプリケーションの再送を確認。重複排除が必要な場合は安定したビジネスイベントIDと意図的な一意性／アップサート戦略を使用してください。 |

## 接続イベントの記録

メッセージフィールドと区別するため、別のルールとSinkを使用します。`emqx_data` に以下を作成します。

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

同じコネクターを使うSinkのSQLテンプレート:

```sql
INSERT INTO emqx_client_events(client_id, event, occurred_at)
VALUES (${clientid}, ${event}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

識別可能なクライアントIDでクライアントを接続・切断し、そのIDを `emqx_client_events` でクエリします。古いイベントトピックエイリアスは引き続きサポートされていますが、新しいルールでは上記の名前を使用してください。[イベントフィールドリファレンス](rule-sql-events-and-fields.md)も参照してください。

## 本番環境向け設定

- SQLに必要な権限のみを持つデータベースアカウントを使用してください。[外部リソース向けTLS設定](../../guides/network/overview.md#tls-for-external-resource-access)を行ってください。
- **Disable Prepared Statements** はEMQX 5.7.1以降で利用可能です。データベースサービスやプーラーがそのモードを必要とする場合のみ有効化し、サービスとプーラーのバージョンでサポートを確認してください。すべてのPgBouncerトランザクションプーリング環境が同じ機能を持つとは限りません。
- PostgreSQLインテグレーションはソースドキュメントでMatrixDBもカバーしています。SQLとサービスの互換性をデプロイ環境で確認してください。
- 必要な障害時動作のために[バッファリング、期限切れ、リトライ、フォールバックアクション](delivery.md)を設定してください。MQTTのアックはデータベース行のコミットを保証しません。

## クリーンアップ

このチュートリアルのルールを削除し、次にそれらのSink、最後にダッシュボードでコネクター `docs_postgres` を削除します。コネクターが他で使用されている場合は、それらの連携先を先に確認してください。

以下のコマンドはテスト用データベースとデータを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-postgres
docker rm -v docs-di-postgres
```

[Kakfa](data-bridge-kafka.md)や他のインテグレーションを続ける場合は `emqx-integration` と `emqx-integration-network` を保持してください。すべてのインテグレーションチュートリアルが完了したら、HTTPチュートリアルの[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従い、テストブローカーとネットワークを削除し、保存されたQuick Startコンテナを再起動してください。HTTP固有のクリーンアップコマンドはHTTPインテグレーションを作成していない場合はスキップしてください。

## 次のステップ

- [Kafkaにメッセージを送信](data-bridge-kafka.md)し、共有テスト環境を再利用して[KafkaメッセージをMQTTで受信](data-bridge-kafka-receive.md)します。
- ここから開始し、次にエンドポイントを試したい場合は[HTTPにメッセージを送信](data-bridge-webhook.md)します。
- [ルール出力の変換やフィルタリング](rule-get-started.md)を行います。
- [配信失敗やメトリクスの検査](delivery.md#metrics-and-health)を行います。
- [他のインテグレーションを選択](data-bridges.md)します。
