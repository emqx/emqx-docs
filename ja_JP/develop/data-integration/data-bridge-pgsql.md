---
description: "EMQX のルールと Sink で MQTT メッセージを PostgreSQL に保存し、対象テーブルの行をクエリして配信を検証します。"
---

# MQTT メッセージを PostgreSQL に保存する

JSON 形式のテレメトリデータを PostgreSQL テーブルに書き込むルールを作成します。メッセージをパブリッシュしてテーブルをクエリし、到達を確認します。

**テスト環境:** Docker Engine 29.8.2 を使用する macOS ARM64 ホスト上の EMQX Enterprise 6.3.1、PostgreSQL 17.9、MQTTX CLI 1.13.0。コネクター、Sink、ルールはダッシュボードで作成しました。PostgreSQL から 2 件のテストメッセージをクエリし、想定したフィールドとタイムスタンプを確認しました。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、EMQX ダッシュボードへのアクセスが必要です。このチュートリアルでは一時的なローカルネットワークとサンプルの認証情報を使用します。既存の環境では、**EMQX から**アクセス可能なデータベースのアドレス、必要なテーブル権限を持つデータベースアカウントを使用し、必要に応じて TLS を設定してください。

共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用し、[PostgreSQL を準備する](#1-prepare-postgresql)に進んでください。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。共有テスト環境では別の EMQX ブローカーを起動するため、既存のクイックスタート用コンテナのデータと認証設定は保持されます。

この統合テスト環境では[ダッシュボード](http://127.0.0.1:18083)を使用します。独立したノードは認証情報なしの MQTT クライアントを受け入れ、クイックスタートの認証・認可設定を継承しません。ローカル環境で使用し、別のマシンからアクセス可能にする前に[セキュリティガイド](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-postgresql"></a>

<a id="prepare-postgresql"></a>

## PostgreSQL を準備する

コンピューターで次を実行します。PostgreSQL には `emqx-integration-network` 上の他のコンテナからアクセスできます。このコマンドではホストへのポート公開は行いません。

```bash
docker run -d --name docs-di-postgres --network emqx-integration-network --network-alias postgres -e POSTGRES_USER=emqx -e POSTGRES_PASSWORD=emqx-local-demo -e POSTGRES_DB=emqx_data postgres:17.9
docker exec docs-di-postgres pg_isready -U emqx -d emqx_data
```

**accepting connections** が表示されるまで待ち、データベースシェルを開きます。

```bash
docker exec -it docs-di-postgres psql -U emqx -d emqx_data
```

`psql` でテーブルを作成します。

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

`\q` を入力して `psql` を終了します。アプリケーションレベルの `event_id` を使用するとテストメッセージを簡単に見つけられます。この例では重複排除は実装していません。

<a id="2-connect-emqx-to-postgresql"></a>

<a id="connect-emqx-to-postgresql"></a>

## EMQX を PostgreSQL に接続する

1. ダッシュボードで **Integration -> Connectors** を開きます。一覧が空の場合は **PostgreSQL** カードを選択します。既存のコネクターがある場合は **Create -> PostgreSQL -> Next** を選択します。次の値を入力します。

   | 設定 | 値 |
   | --- | --- |
   | Connector Name | `docs_postgres` |
   | Server Host | `postgres:5432` |
   | Database Name | `emqx_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Enable TLS | この隔離されたローカルテスト環境では無効 |

2. **Test Connectivity** を選択して成功を確認し、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択します。続行する前に `docs_postgres` が接続されていることを確認してください。

EMQX コンテナ内の `127.0.0.1` は、そのコンテナ自身を指します。このテスト環境ではネットワークエイリアス `postgres` を使用してください。

<a id="3-route-messages-to-the-table"></a>

<a id="route-messages-to-the-table"></a>

## メッセージをテーブルにルーティングする

**Integration -> Rules -> Create** を開きます。**ID** に `docs_postgres_rule` を設定し、SQL を以下に置き換えます。

```sql
SELECT
  payload.event_id AS event_id,
  payload.temperature AS temperature,
  clientid,
  topic,
  timestamp
FROM "docs/postgresql"
```

**Add Action** を選択します。**Type of Action** に **PostgreSQL** を設定し、**Action** は **Create Action** のままにします。**Name** に `docs_postgres_sink` を設定し、**Connectors** で `docs_postgres` を選択します。**SQL Template** を以下のように設定します。

```sql
INSERT INTO mqtt_messages(event_id, client_id, topic, temperature, received_at)
VALUES (${event_id}, ${clientid}, ${topic}, ${temperature}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

これらのプレースホルダーはプリペアドステートメントのパラメーターとしてバインドされます。引用符で囲んだり、末尾にセミコロンを追加したりしないでください。すべてのプレースホルダーをルールで選択する必要があります。

アクションフォームで **Create** を選択します。**Action Outputs** に `docs_postgres_sink` が表示されることを確認し、メインのルールページで **Save** を選択します。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

1. コンピューターで次を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-001","temperature":21.5}'
   ```

2. 対象テーブルをクエリします。

   ```bash
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id = 'pg-001';"
   ```

   結果に `pg-001`、`docs-integration-pub`、`docs/postgresql`、`21.5` が含まれることを確認します。このテスト環境では書き込みは非同期で行われます。行がすぐに表示されない場合は、数秒待ってからクエリを繰り返してください。バッチ処理を設定している場合は、その遅延も考慮してください。

3. 2 件目のイベントをパブリッシュし、両方の ID をクエリして、新しい受信結果を最初の行と区別します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/postgresql -m '{"event_id":"pg-002","temperature":21.5}'
   docker exec docs-di-postgres psql -U emqx -d emqx_data -c "SELECT event_id, client_id, topic, temperature FROM mqtt_messages WHERE event_id IN ('pg-001', 'pg-002') ORDER BY id;"
   ```

   両方のイベント ID が、想定したクライアント ID、トピック、温度とともに表示されることを確認します。コネクターのステータスとルールのメトリクスは配信の診断に役立ちます。データベースの行によってこのタスクの結果を確認します。

<a id="if-the-row-is-missing"></a>

## 行が見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | データベースの起動状態、`postgres:5432`、共有 Docker ネットワーク、データベース名、認証情報、TLS 設定。 |
| ルールのマッチ件数が増加しない | 正確なトピック `docs/postgresql`、ルールの有効状態、パブリッシュを受信する EMQX インスタンス。 |
| ルールがマッチするが Sink が失敗する | テーブル名と列名、アカウント権限、選択したエイリアス、プリペアドステートメントのサポート、および Sink のエラー詳細。 |
| 行が重複する | 再試行とアプリケーションによる再送を確認します。重複排除が必要な場合は、固定のビジネスイベント ID と適切な一意性制約または upsert の方針を使用してください。 |

<a id="record-connection-events"></a>

## 接続イベントを記録する

イベントフィールドとメッセージフィールドを分離するため、別のルールと Sink を使用します。`emqx_data` で次を作成します。

```sql
CREATE TABLE emqx_client_events (
  id BIGSERIAL PRIMARY KEY,
  client_id TEXT,
  event TEXT,
  occurred_at TIMESTAMPTZ
);
```

ルール SQL は以下のとおりです。

```sql
SELECT clientid, event, timestamp
FROM "$events/client/connected", "$events/client/disconnected"
```

同じコネクターを再利用して、次の Sink SQL テンプレートを使用します。

```sql
INSERT INTO emqx_client_events(client_id, event, occurred_at)
VALUES (${clientid}, ${event}, TO_TIMESTAMP((${timestamp}::double precision)/1000))
```

識別可能なクライアント ID を持つクライアントを接続および切断し、`emqx_client_events` でその ID をクエリします。以前のイベントトピックのエイリアスも引き続きサポートされていますが、新しいルールでは上記の現在の名前を使用してください。[イベントフィールドのリファレンス](rule-sql-events-and-fields.md)を参照してください。

<a id="production-settings"></a>

## 本番環境の設定

- SQL の実行に必要な権限のみを持つデータベースアカウントを使用します。[外部リソース用の TLS](../../guides/network/overview.md#tls-for-external-resource-access)を設定してください。
- **Disable Prepared Statements** は EMQX 5.7.1 以降で利用できます。データベースサービスまたはコネクションプーラーでこのモードが必要な場合にのみ有効にし、サービスやプーラーのバージョンでの対応状況を確認してください。PgBouncer のトランザクションプーリングを使用するすべての環境が同じ機能に対応しているとは限りません。
- 元のドキュメントでは PostgreSQL 統合で MatrixDB も対象としています。環境に合わせて SQL とサービスの互換性を確認してください。
- 必要な障害時の動作に合わせて、[バッファリング、有効期限、再試行、フォールバックアクション](delivery.md)を設定します。MQTT の確認応答だけではデータベースの行がコミットされたことを確認できません。

<a id="clean-up"></a>

## クリーンアップ

ダッシュボードでこのチュートリアルのルール、Sink、コネクター `docs_postgres` の順に削除します。他で使用されているコネクターを削除すると関連する統合に影響するため、最初に関連リソースを確認してください。

次のコマンドはテスト用データベースとそのデータを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-postgres
docker rm -v docs-di-postgres
```

[Kafka](data-bridge-kafka.md) や別の統合を続ける場合は、`emqx-integration` と `emqx-integration-network` を維持します。すべての統合チュートリアルが完了したら、[HTTP チュートリアル末尾の共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従い、テストブローカーとネットワークを削除して、保持していたクイックスタートコンテナを再起動します。HTTP 統合を作成していない場合は、HTTP 固有のクリーンアップコマンドをスキップします。

<a id="next-steps"></a>

## 次のステップ

- 統合テスト環境を再利用して、[Kafka にメッセージを送信する](data-bridge-kafka.md)、続いて[Kafka メッセージを MQTT で受信する](data-bridge-kafka-receive.md)。
- このページから始めて次にエンドポイントを試したい場合は、[HTTP にメッセージを送信する](data-bridge-webhook.md)。
- [ルール出力を変換またはフィルタリングする](rule-get-started.md)。
- [配信の失敗とメトリクスを確認する](delivery.md#metrics-and-health)。
- [別の統合先を選択する](data-bridges.md)。
