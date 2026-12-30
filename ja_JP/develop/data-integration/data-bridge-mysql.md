---
description: "EMQX のルールと Sink で MQTT ペイロードを MySQL に書き込み、送信先のレコードとタイムスタンプを確認します。"
---

# MQTT データを MySQL に送信する

MQTT ペイロードを MySQL テーブルに書き込むルールを作成します。2 つのメッセージをパブリッシュし、イベント ID をクエリして両方の到着を確認します。

**テスト済み環境:** macOS ARM64 の Docker ホスト上の EMQX Enterprise 6.3.1、MySQL 8.4.5、MQTTX CLI 1.13.0。ダッシュボードでコネクター、Sink、ルールを作成し、Batch Size を `1` に設定しました。両方のメッセージを MySQL からクエリして、想定されたペイロード、クライアント ID、トピック、タイムスタンプを確認しました。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、EMQX ダッシュボードへのアクセス権が必要です。このチュートリアルでは、公開されたサンプル認証情報を使用する一時的なローカル環境で EMQX Enterprise 6.3.1 と MySQL 8.4.5 を使用します。既存のデプロイメントの場合は、**すべての EMQX ノードから**アクセス可能なアドレス、必要なテーブル権限を持つアカウント、必要に応じて TLS を使用してください。

共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用し、[送信先の準備](#1-prepare-the-destination)に進んでください。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。共有テスト環境では別の EMQX ブローカーを起動するため、既存のクイックスタート用コンテナのデータと認証設定は保持されます。

この演習には[ダッシュボード](http://127.0.0.1:18083)を使用します。この独立した EMQX ノードは認証情報なしで MQTT クライアントを受け入れ、クイックスタートの認証や認可設定は引き継ぎません。ローカルでのみ使用してください。デプロイメントを他のマシンに公開する前に[セキュリティガイド](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

作業用マシンで実行します。MySQL は `emqx-integration-network` 内からアクセスでき、ポートはホストに公開されません。イメージの初回起動時にデータベース `emqx_data` とアプリケーションアカウント `emqx` が作成されます。

```bash
docker run -d --name docs-di-mysql --network emqx-integration-network --network-alias mysql -e MYSQL_ROOT_PASSWORD=emqx-root-local-demo -e MYSQL_DATABASE=emqx_data -e MYSQL_USER=emqx -e MYSQL_PASSWORD=emqx-local-demo mysql:8.4.5 --character-set-server=utf8mb4 --collation-server=utf8mb4_unicode_ci
```

アプリケーションアカウントを使用して準備完了を確認します。

```bash
docker exec docs-di-mysql mysql --protocol=TCP -h 127.0.0.1 -u emqx -pemqx-local-demo -D emqx_data -e "SELECT 1;"
```

初期化には 1 分ほどかかる場合があります。接続に失敗した場合は、待機して確認を繰り返します。`1` が返されたら続行してください。コマンドラインでのパスワードに関する警告はこの公開ローカルデモ用認証情報では想定されています。実際のデプロイメントでは通常のシークレット管理方法を使用してください。

データベースシェルを開きます。

```bash
docker exec -it docs-di-mysql mysql -u emqx -p emqx_data
```

入力を求められたら `emqx-local-demo` を入力し、テーブルを作成します。

```sql
CREATE TABLE emqx_messages (
  id INT AUTO_INCREMENT PRIMARY KEY,
  clientid VARCHAR(255),
  topic VARCHAR(255),
  payload TEXT,
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

`exit` を入力してシェルを終了します。このテーブルはテキストペイロードを保存します。以下の例では JSON を使用します。バイナリペイロードの場合は `BLOB` などの適切な列型を選択し、実際のペイロード形式に対してテンプレートを検証してください。

ローカルのアカウントは `emqx_data` 内でテーブルを作成できます。本番環境では管理者がデータベースオブジェクトを作成し、コネクターのアカウントに実行する文で必要な権限のみを付与してください。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. ダッシュボードで **Integration -> Connectors** を開きます。リストが空の場合は **MySQL** カードを選択します。すでにコネクターがある場合は **Create -> MySQL -> Next** を選択します。以下を入力します。

   | 設定 | 値 |
   | --- | --- |
   | Connector Name | `docs_mysql` |
   | Server Host | `mysql:3306` |
   | Database Name | `emqx_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Enable TLS | この隔離されたローカル環境では無効 |

2. **Test Connectivity** を選択して成功を確認し、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択します。`docs_mysql` が接続済みであることを確認してから続行します。

EMQX コンテナ内の `127.0.0.1` はそのコンテナ自身を指します。この演習では MySQL への接続にネットワークエイリアス `mysql` を使用します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** を開き、**ID** を `docs_mysql_send` に設定し、SQL を以下に置き換えます。

   ```sql
   SELECT clientid, topic, payload, timestamp
   FROM "docs/mysql"
   ```

2. **Add Action** を選択します。**Type of Action** を **MySQL** に設定し、**Action** は **Create Action** のままにします。**Name** を `docs_mysql_sink` に設定し、**Connectors** で `docs_mysql` を選択します。**SQL Template** を以下に置き換えます。

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES (
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

   **Advanced Settings** で、初回テスト用に **Batch Size** を `1` に設定します。他の設定は変更しません。このモードはプリペアドステートメントを使用します。プレースホルダーは引用符で囲まず、末尾のセミコロンを省略してください。

3. アクションフォームで **Create** を選択し、**Action Outputs** に `docs_mysql_sink` が表示されることを確認して、ルールのメインページで **Save** を選択します。Sink の作成後、ルールも保存する必要があります。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

1. 作業用マシンで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mysql-pub -t docs/mysql -m '{"event_id":"mysql-001","temperature":21.5}'
   docker exec docs-di-mysql mysql -u emqx -pemqx-local-demo -D emqx_data -e "SELECT clientid, topic, payload, created_at FROM emqx_messages WHERE JSON_UNQUOTE(JSON_EXTRACT(payload, '$.event_id')) = 'mysql-001';"
   ```

   行にはクライアント ID `docs-mysql-pub`、トピック `docs/mysql`、イベント ID `mysql-001`、温度 `21.5`、直近の `created_at` タイムスタンプが含まれている必要があります。デフォルトのクエリモードでは書き込みは非同期です。行がすぐに表示されない場合は、数秒待ってクエリを繰り返してください。

2. 別のイベントをパブリッシュし、両方の ID をクエリします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mysql-pub -t docs/mysql -m '{"event_id":"mysql-002","temperature":22.5}'
   docker exec docs-di-mysql mysql -u emqx -pemqx-local-demo -D emqx_data -e "SELECT clientid, topic, payload, created_at FROM emqx_messages WHERE JSON_UNQUOTE(JSON_EXTRACT(payload, '$.event_id')) IN ('mysql-001', 'mysql-002') ORDER BY id;"
   ```

   両方のイベント ID とそれぞれの温度が表示されることを確認します。以前の行を新しい書き込みと誤認しないよう、テストを繰り返すたびに新しいイベント ID を使用します。この例では重複排除を実装していません。

   書き込みが失敗した場合は、ダッシュボードで `docs_mysql_send` とその Sink の統計を確認します。コネクターの接続状態やマッチ数の増加は中間的な確認です。データベース内の一致する行で結果を確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | MySQL の準備状態、`mysql:3306`、共有 Docker ネットワーク、データベース名、認証情報、TLS 設定。 |
| ルールがマッチしない | 正確なトピック `docs/mysql`、ルールの有効化、パブリッシュを受信する EMQX インスタンス。 |
| ルールはマッチするが書き込みが失敗する | テーブル名と列名、アカウントの権限、SQL テンプレートが使用する選択フィールド、Sink のエラー詳細。 |
| 書き込みに成功したがクエリ結果が空である | 同じ MySQL インスタンスで `emqx_data.emqx_messages` をクエリします。現在のイベント ID を照合し、非同期配信や設定されたバッチ処理の遅延を考慮して待機します。 |
| 重複行 | 再試行とアプリケーションの再送信を確認します。重複排除が必要な場合は、安定したビジネス上のイベント ID と、一意性やアップサートのための適切な方針を使用してください。 |

<a id="clean-up"></a>

## クリーンアップ

ダッシュボードでこのチュートリアルのルール、Sink `docs_mysql_sink`、コネクター `docs_mysql` の順に削除します。以下のオプションのクライアントイベント用ルールを作成した場合は、そのルールと Sink を先に削除してください。他のデータ統合で使用しているコネクターを削除する前に、関連付けられたリソースを確認します。

以下のコマンドはこのテスト用データベースとそのデータを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-mysql
docker rm -v docs-di-mysql
```

[Redis](data-bridge-redis.md) や別のデータ統合を続ける場合は `emqx-integration` と `emqx-integration-network` を保持します。すべてのデータ統合チュートリアルが完了したら、[HTTP チュートリアルの共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していない HTTP 固有のリソースの手順はスキップします。

<a id="options-and-behavior"></a>

## オプションと動作

確認応答の範囲、再試行、重複、バッファ、フォールバックの動作については、[配信と障害処理](delivery.md)を参照してください。サンプルの書き込みが成功しても障害や再起動時の配信が保証されるわけではありません。

<a id="sql-template-compatibility"></a>

### SQL テンプレートの互換性

EMQX 6.3.1 以降、バッチモードは Sink の作成時に制限付きのパーサーで SQL テンプレートを検証します。1 行分の値を設定した単一の MySQL `INSERT INTO ... VALUES` 文を使用してください。定数、文字列リテラル内のプレースホルダー、算術式、関数、条件式、`ON DUPLICATE KEY UPDATE` がサポートされます。`ON DUPLICATE KEY UPDATE` 句の代入式にはプレースホルダーを含められません。SQL コメント、追加の文、識別子でのプレースホルダーはサポートされません。

EMQX は MySQL 接続で `ANSI_QUOTES` と `NO_BACKSLASH_ESCAPES` SQL モードを無効にします。これらを再度有効にする複合モードも対象です。アップグレード前に、これらのモードに依存するテンプレートやサポートされていない構文を使用するテンプレートを修正してください。

ルールでテンプレートのフィールドが欠落する可能性がある場合は **Undefined Vars as Null** を有効にし、欠落した値に SQL の `NULL` を書き込むようにします。デフォルトの無効設定では、文字列 `undefined` が書き込まれることがあります。有効にする前に送信先の列が `NULL` を許容することを確認してください。

<a id="record-client-events"></a>

### クライアントイベントの記録

このオプションでは別のルールと Sink を使用します。`emqx_data` にイベント用テーブルを作成して、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
  id INT AUTO_INCREMENT PRIMARY KEY,
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

次のルール SQL を使用します。

```sql
SELECT clientid, event, timestamp
FROM "$events/client/connected", "$events/client/disconnected"
```

次の Sink SQL テンプレートを使用します。

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  FROM_UNIXTIME(${timestamp}/1000)
)
```

イベントルールを保存した後、テスト用 MQTT クライアントを接続して切断します。イベント用テーブルをクエリし、クライアント ID と新しいイベントのタイムスタンプを照合します。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-mysql-pub';
```

対応する `client.connected` イベントと `client.disconnected` イベントが確認できるはずです。以前のクライアント ID を再利用すると過去のイベントも返されることがあります。現在のイベントトピック名にはスラッシュを使用します。互換性のため、従来のアンダースコアを使用した別名も引き続きサポートされています。[イベントフィールドリファレンス](rule-sql-events-and-fields.md)を参照してください。
