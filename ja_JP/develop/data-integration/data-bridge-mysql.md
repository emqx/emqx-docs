---
description: "EMQXルールとSinkを使ってMQTTペイロードをMySQLに書き込み、宛先のレコードとタイムスタンプを検証します。"
---

# MQTTデータをMySQLに送信する

MQTTペイロードをMySQLテーブルに書き込むルールを作成します。2つのメッセージをパブリッシュし、それらのイベントIDをクエリして両方が到着したことを確認します。

**テスト環境:** EMQX Enterprise 6.3.1、MySQL 8.4.5、macOS ARM64 Dockerホスト上のMQTTX CLI 1.13.0。コネクター、Sink、ルールはダッシュボードでバッチサイズ`1`に設定して作成しました。両方のメッセージはMySQLから期待通りのペイロード、クライアントID、トピック、タイムスタンプとともにクエリされました。

## はじめる前に

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは、EMQX Enterprise 6.3.1とMySQL 8.4.5を使い、公開されたサンプル認証情報で使い捨てのローカルラボを構築します。既存のデプロイメントでは、**すべてのEMQXノードから到達可能な**アドレス、必要なテーブル権限を持つアカウント、および適切なTLS設定を使用してください。

別の統合チュートリアルで`docs-di-lab`と`docs-di-emqx`が既に起動している場合は、それらを再利用して以下の**宛先の準備**に進んでください。

新しいラボの場合は、[HTTPチュートリアルの「はじめる前に」](data-bridge-webhook.md#before-you-begin)のみを完了し、ここに戻ってきてください。そのセクションでは共有のEMQXブローカーを起動し、既存のQuick Startコンテナのデータを削除せずに処理します。HTTPレシーバーの起動やHTTP統合の作成は不要です。

このラボでは[ダッシュボード](http://127.0.0.1:18083)を使用します。別のEMQXノードは認証情報なしでMQTTクライアントを受け入れ、Quick Startから認証や認可設定を継承しません。ローカルに留めてください。デプロイメントを他のコンピューターに公開する前に[セキュリティガイド](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

お使いのコンピューターで実行してください。MySQLは`docs-di-lab`内で到達可能ですが、ポートはホストに公開されていません。イメージは初回起動時にデータベース`emqx_data`とアプリケーションアカウント`emqx`を作成します。

```bash
docker run -d --name docs-di-mysql --network docs-di-lab --network-alias mysql -e MYSQL_ROOT_PASSWORD=emqx-root-local-demo -e MYSQL_DATABASE=emqx_data -e MYSQL_USER=emqx -e MYSQL_PASSWORD=emqx-local-demo mysql:8.4.5 --character-set-server=utf8mb4 --collation-server=utf8mb4_unicode_ci
```

アプリケーションアカウントを使って準備完了を確認します。

```bash
docker exec docs-di-mysql mysql --protocol=TCP -h 127.0.0.1 -u emqx -pemqx-local-demo -D emqx_data -e "SELECT 1;"
```

初期化には1分ほどかかる場合があります。接続に失敗したら待ってから再度チェックしてください。`1`が返れば続行します。コマンドラインのパスワード警告は公開されたローカルデモ認証情報のため想定内です。実際のデプロイメントでは通常の秘密管理方法を使用してください。

データベースシェルを開きます。

```bash
docker exec -it docs-di-mysql mysql -u emqx -p emqx_data
```

パスワードに`emqx-local-demo`を入力し、以下のテーブルを作成します。

```sql
CREATE TABLE emqx_messages (
  id INT AUTO_INCREMENT PRIMARY KEY,
  clientid VARCHAR(255),
  topic VARCHAR(255),
  payload TEXT,
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

`exit`でシェルを終了します。このテーブルはテキストペイロードを格納します。以下の例ではJSONを使用しています。バイナリペイロードの場合は`BLOB`など適切なカラムを選び、テンプレートが実際のペイロード形式に合っているか確認してください。

ローカルアカウントは`emqx_data`内でテーブルを作成できます。運用環境では管理者がデータベースオブジェクトを作成し、コネクターアカウントには必要な権限のみを付与してください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. ダッシュボードで**Integration -> Connectors**を開きます。空のリストの場合は**MySQL**カードを選択します。既にコネクターがある場合は**Create -> MySQL -> Next**を選択し、以下を入力します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_mysql` |
   | Server Host | `mysql:3306` |
   | Database Name | `emqx_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Enable TLS | このローカルラボではオフ |

2. **Test Connectivity**を選択して成功を確認し、**Create**を選択します。**Created Successfully**ダイアログで**Back to Connector List**を選択し、`docs_mysql`が接続済みであることを確認して続行します。

EMQXコンテナ内の`127.0.0.1`はそのコンテナ自身を指し、MySQLではありません。このラボではネットワークエイリアス`mysql`を使用してください。

<a id="3-create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create**を開きます。**ID**に`docs_mysql_send`を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT clientid, topic, payload, timestamp
   FROM "docs/mysql"
   ```

2. **Add Action**を選択します。**Type of Action**を**MySQL**に設定し、**Action**は**Create Action**のままにします。**Name**に`docs_mysql_sink`を設定し、**Connectors**で`docs_mysql`を選択します。**SQL Template**を以下に置き換えます。

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES (
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

   **Advanced Settings**で**Batch Size**をこの最初のテスト用に`1`に設定します。他の設定は変更しません。このモードはプリペアドステートメントを使用します。プレースホルダーはクォートせず、末尾のセミコロンも省略してください。

3. アクションフォームで**Create**を選択します。`docs_mysql_sink`が**Action Outputs**に表示されていることを確認し、メインのルールページで**Save**を選択します。Sinkだけを作成してもルールは保存されません。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. お使いのコンピューターで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mysql-pub -t docs/mysql -m '{"event_id":"mysql-001","temperature":21.5}'
   docker exec docs-di-mysql mysql -u emqx -pemqx-local-demo -D emqx_data -e "SELECT clientid, topic, payload, created_at FROM emqx_messages WHERE JSON_UNQUOTE(JSON_EXTRACT(payload, '$.event_id')) = 'mysql-001';"
   ```

   この行にはクライアントID `docs-mysql-pub`、トピック `docs/mysql`、イベントID `mysql-001`、温度 `21.5`、および最近の`created_at`タイムスタンプが含まれている必要があります。書き込みはデフォルトのクエリモードで非同期です。行がすぐに見えない場合は数秒待って再度クエリしてください。

2. 別のイベントをパブリッシュし、両方のIDをクエリします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mysql-pub -t docs/mysql -m '{"event_id":"mysql-002","temperature":22.5}'
   docker exec docs-di-mysql mysql -u emqx -pemqx-local-demo -D emqx_data -e "SELECT clientid, topic, payload, created_at FROM emqx_messages WHERE JSON_UNQUOTE(JSON_EXTRACT(payload, '$.event_id')) IN ('mysql-001', 'mysql-002') ORDER BY id;"
   ```

   両方のイベントIDとそれぞれの温度が表示されることを確認してください。テストを繰り返す際は、新しいイベントIDを使い、以前の行が新しい書き込みと誤認されないようにしてください。この例では重複排除は実装していません。

   書き込みが失敗した場合はダッシュボードで`docs_mysql_send`とそのSinkの統計を確認してください。コネクターが接続済みかつマッチ数が増えていることは中間チェックであり、実際のデータベース行が結果を確定します。

## データが見つからない場合

| 症状 | チェック項目 |
| --- | --- |
| コネクターが切断されている | MySQLの準備状況、`mysql:3306`、共有Dockerネットワーク、データベース名、認証情報、TLS設定 |
| ルールがマッチしない | 正確なトピック`docs/mysql`、ルールの有効状態、パブリッシュを受け取るEMQXインスタンス |
| ルールはマッチするが書き込みが失敗する | テーブル・カラム名、アカウント権限、SQLテンプレートで使用する選択フィールド、Sinkのエラー詳細 |
| 書き込みは成功するがクエリが空 | 同じMySQLインスタンスの`emqx_data.emqx_messages`をクエリ。現在のイベントIDと非同期配信や設定されたバッチ遅延を考慮 |
| 重複行 | リトライやアプリケーションの再送を確認。重複排除が必要なら安定したビジネスイベントIDと意図的な一意性／アップサート戦略を使用 |

## クリーンアップ

このチュートリアルのルールを削除し、次にSink `docs_mysql_sink`、最後にコネクター`docs_mysql`をダッシュボードで削除してください。下記の任意のクライアントイベントルールを作成している場合は、そのルールとSinkを先に削除してください。別の統合で使用されているコネクターを削除する前に関連リソースを確認してください。

以下のコマンドはこのラボのデータベースとデータを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-mysql
docker rm -v docs-di-mysql
```

[Redis](data-bridge-redis.md)や他の統合を続ける場合は`docs-di-emqx`と`docs-di-lab`を保持してください。すべての統合チュートリアルが終了したら、[HTTPチュートリアルの共有ラボクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## オプションと動作

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功したサンプル書き込みは障害や再起動時の配信保証を確立するものではありません。

### SQLテンプレートの互換性

EMQX 6.3.1以降、バッチモードはSink作成時に制限付きパーサーでSQLテンプレートを検証します。1行分のMySQLの`INSERT INTO ... VALUES`文を使用してください。定数、文字列リテラル内のプレースホルダー、算術式、関数、条件式、`ON DUPLICATE KEY UPDATE`がサポートされます。`ON DUPLICATE KEY UPDATE`句内の代入式にプレースホルダーは使えません。SQLコメント、追加文、識別子内のプレースホルダーはサポートされません。

EMQXはMySQLの`ANSI_QUOTES`と`NO_BACKSLASH_ESCAPES` SQLモードを接続で無効化します。これらのモードに依存するテンプレートやサポート外の構文はアップグレード前に見直してください。

ルールがテンプレートフィールドを省略可能な場合は、**Undefined Vars as Null**を有効にして欠損値をSQLの`NULL`として書き込めます。デフォルト無効時は文字列`undefined`が書き込まれる可能性があります。有効化前に宛先カラムが`NULL`を許容することを確認してください。

### クライアントイベントの記録

このオプションのバリアントは別のルールとSinkを使用します。`emqx_data`に以下のイベントテーブルを作成し、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
  id INT AUTO_INCREMENT PRIMARY KEY,
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

ルールSQLは以下を使用します。

```sql
SELECT clientid, event, timestamp
FROM "$events/client/connected", "$events/client/disconnected"
```

SinkのSQLテンプレートは以下です。

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  FROM_UNIXTIME(${timestamp}/1000)
)
```

イベントルールを保存後、テスト用MQTTクライアントを接続・切断してください。イベントテーブルをクエリし、該当クライアントIDと新しいイベントタイムスタンプを照合します。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-mysql-pub';
```

対応する`client.connected`と`client.disconnected`イベントが見つかるはずです。古いクライアントIDを再利用すると過去のイベントも返される場合があります。現在のイベントトピック名はスラッシュ区切りで、互換性のため古いアンダースコア別名もサポートされています。[イベントフィールドリファレンス](rule-sql-events-and-fields.md)を参照してください。
