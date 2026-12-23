---
description: "MQTT ペイロードを ClickHouse の MergeTree テーブルに書き込みます。識別可能な 2 つのメッセージをパブリッシュし、内容と到着時刻をクエリして配信を確認します。"
---

# MQTT データを ClickHouse に送信する

MQTT ペイロードを ClickHouse の MergeTree テーブルに書き込みます。識別可能な 2 つのメッセージをパブリッシュし、内容と到着時刻をクエリして配信を確認します。

**テスト済み環境:** macOS ARM64 の Docker ホスト上の EMQX Enterprise 6.3.1、ClickHouse 25.3.6.56、MQTTX CLI 1.13.0。コネクター、Sink、ルールはダッシュボードで作成しました。2 つのペイロードがテーブルに到着し、イベント ID とミリ秒単位のタイムスタンプが一致しました。アポストロフィとバックスラッシュも保持されました。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、EMQX ダッシュボードへのアクセス権が必要です。このチュートリアルでは一時的なローカル環境で ClickHouse 25.3.6.56 と EMQX Enterprise 6.3.1 を使用します。

共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用します。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。[InfluxDB](data-bridge-influxdb.md) のチュートリアルで使用した環境も再利用できます。

以下のデータベースはホストポートを公開していません。EMQX は共有 Docker ネットワーク経由で HTTP インターフェースにアクセスします。本番環境では、すべての EMQX ノードから名前解決可能な安定したアドレス、必要な権限を持つデータベースアカウント、必要に応じて HTTPS を使用してください。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

作業用マシンで実行します。

```bash
docker run -d --name docs-di-clickhouse --network emqx-integration-network --network-alias clickhouse --ulimit nofile=262144:262144 -e CLICKHOUSE_DB=mqtt_data -e CLICKHOUSE_USER=setup -e CLICKHOUSE_PASSWORD=emqx-root-local-demo -e CLICKHOUSE_DEFAULT_ACCESS_MANAGEMENT=1 clickhouse/clickhouse-server:25.3.6.56
docker exec docs-di-clickhouse clickhouse-client --user setup --password emqx-root-local-demo --query 'SELECT version()'
```

2 番目のコマンドがサーバーのバージョンを返すまで待ちます。このチュートリアルのパスワードは隔離されたテスト環境用の公開サンプルです。

セットアップ用アカウントを使用してテーブルとアプリケーションアカウントを作成します。作業用マシンで以下のブロック全体を実行します。

```bash
docker exec -i docs-di-clickhouse clickhouse-client --user setup --password emqx-root-local-demo --multiquery <<'SQL'
CREATE TABLE mqtt_data.messages (
  data String,
  arrived DateTime64(3, 'UTC')
) ENGINE = MergeTree() ORDER BY arrived;
CREATE USER emqx IDENTIFIED WITH sha256_password BY 'emqx-local-demo';
GRANT INSERT, SELECT ON mqtt_data.messages TO emqx;
SQL
```

`DateTime64(3, 'UTC')` はミリ秒単位のタイムスタンプを保持します。コネクターと確認用クエリは `emqx` を使用します。このアカウントの権限はこのテーブルへの行の挿入と選択に限定されます。既存のテーブルやユーザーに対して作成ブロックを再実行せず、そのテスト用リソースを使用して続行してください。

共有演習ネットワーク上のコンテナのアドレスを取得します。

```bash
docker inspect --format '{{(index .NetworkSettings.Networks "emqx-integration-network").IPAddress}}' docs-di-clickhouse
```

返された IPv4 アドレスを次の手順で使用するためにコピーします。テストした Docker ホストではコネクターの HTTP クライアントのホスト名検索がタイムアウトしたため、このローカル環境ではアドレスを直接使用します。ClickHouse コンテナを再作成する場合は、このコマンドを再実行し、コネクターの URL を新しいアドレスに更新してください。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. **Integration -> Connectors** を開きます。リストが空の場合は **ClickHouse** カードを選択します。すでにコネクターがある場合は **Create -> ClickHouse -> Next** を選択します。以下を設定します。

   | 設定 | 値 |
   | --- | --- |
   | Connector Name | `docs_clickhouse` |
   | Server URL | `http://CLICKHOUSE_IP:8123` — `CLICKHOUSE_IP` を上記のアドレスに置き換えます |
   | Database Name | `mqtt_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |

2. **Test Connectivity** を選択してから **Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_clickhouse` が接続済みであることを確認してから続行します。

コネクターは ClickHouse の HTTP ポート `8123` を使用します。ネイティブクライアントのポート `9000` は使用しません。この URL 内の `localhost` や `127.0.0.1` は ClickHouse ではなく EMQX コンテナを指します。

ClickHouse への HTTPS 接続では、EMQX 6.3.3 以降、**Enable TLS** によりアウトバウンド TLS を設定できます。サーバー証明書の検証はデフォルトで有効です。エンドポイントがプライベート CA を使用している場合は、発行元の CA を指定してください。[外部リソースへのアクセス用 TLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** を開きます。**ID** を `docs_clickhouse_send` に設定し、SQL を以下に置き換えます。

   ```sql
   SELECT payload AS data, timestamp
   FROM "docs/clickhouse"
   ```

2. **Add Action** を選択します。**Type of Action** を **ClickHouse** に設定し、**Action** は **Create Action** のままにし、Sink の名前を `docs_clickhouse_sink` に設定します。**Connectors** で `docs_clickhouse` を選択し、**SQL Template** を以下に置き換えます。

   ```sql
   INSERT INTO messages(data, arrived) VALUES ('${data}', fromUnixTimestamp64Milli(toInt64(${timestamp})))
   ```

   ルールは MQTT ペイロードを `data` として選択し、メッセージのタイムスタンプをミリ秒単位で選択します。ClickHouse の変換により `arrived` にミリ秒が保持されます。元の整数を秒単位のタイムスタンプフィールドに挿入すると単位が合いません。EMQX 6.3.1 は SQL の文字列コンテキストに合わせて `${data}` をエスケープするため、テンプレートの一重引用符を保持し、手動で SQL エスケープせずに元のペイロードを渡します。

   **Advanced Settings** で、初回テスト用に **Batch Size** を `1` に設定し、他の設定は変更しません。アクションフォームで **Create** を選択し、**Action Outputs** に `docs_clickhouse_sink` が表示されていることを確認してから、ルールのメインページで **Save** を選択します。Sink を作成した後、ルールも保存する必要があります。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

1. 作業用マシンで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-clickhouse-pub -t docs/clickhouse -m '{"event_id":"clickhouse-001","temperature":21.5}'
   docker exec docs-di-clickhouse clickhouse-client --user emqx --password emqx-local-demo --query "SELECT data, arrived FROM mqtt_data.messages WHERE JSONExtractString(data, 'event_id') IN ('clickhouse-001', 'clickhouse-002') ORDER BY arrived FORMAT JSONEachRow"
   ```

   結果には `clickhouse-001`、温度 `21.5`、ミリ秒精度の直近の UTC タイムスタンプ `arrived` が含まれている必要があります。書き込みはデフォルトで非同期です。結果が空の場合は数秒待ってクエリを再実行してください。

2. アポストロフィと JSON エスケープされたバックスラッシュを含む 2 番目のペイロードをパブリッシュします。以下の引用符付きブロックにより、シェルでこれらの文字が保持されます。

   ```bash
   CLICKHOUSE_TEST_PAYLOAD=$(cat <<'JSON'
   {"event_id":"clickhouse-002","temperature":22.5,"note":"O'Brien","path":"C:\\lab"}
   JSON
   )
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-clickhouse-pub -t docs/clickhouse -m "$CLICKHOUSE_TEST_PAYLOAD"
   unset CLICKHOUSE_TEST_PAYLOAD
   ```

   クエリを繰り返して両方のイベント ID を確認します。2 番目のペイロードのデコードされた値を確認するには以下を実行します。

   ```bash
   docker exec docs-di-clickhouse clickhouse-client --user emqx --password emqx-local-demo --query "SELECT JSONExtractString(data, 'event_id') AS event_id, JSONExtractFloat(data, 'temperature') AS temperature, JSONExtractString(data, 'note') AS note, JSONExtractString(data, 'path') AS path, arrived FROM mqtt_data.messages WHERE JSONExtractString(data, 'event_id') = 'clickhouse-002' FORMAT Vertical"
   ```

   `event_id: clickhouse-002`、`temperature: 22.5`、`note: O'Brien`、`path: C:\lab` が期待される値です。タイムスタンプは新しいパブリッシュの時刻と対応する必要があります。テストを繰り返す場合は新しいイベント ID を使用し、以前の行を新しい書き込みと誤認しないようにしてください。この MergeTree の例ではイベント ID に基づく重複排除は実装していません。

   配信に失敗した場合は、ダッシュボードで `docs_clickhouse_send` と Sink の統計を確認します。コネクターの接続状態やマッチ数の増加は中間的な確認です。このフローの配信はデータベース内の一致する行で確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | 送信先の準備状態、`emqx-integration-network` 上の現在のコンテナアドレス、ポート `8123`、認証情報、HTTP/HTTPS 設定。 |
| ホスト名ではタイムアウトするがデータベースにはアクセスできる | コネクターの設定と同じネットワーク上の送信先の現在の IP を比較します。IP で接続できる場合は、タイムアウトを変更したり本番用の安定したホスト名を選んだりする前に EMQX からの名前解決を調査します。 |
| ルールがマッチしない | 正確なトピック `docs/clickhouse`、ルールの有効化、パブリッシュを受信する EMQX インスタンス。 |
| ルールはマッチするが書き込みが失敗する | テーブル名と列名、`INSERT` 権限、テンプレートで使用する選択フィールド、Sink のエラー詳細。 |
| クエリ結果が空である | 同じ ClickHouse インスタンス上の `mqtt_data.messages` をクエリします。現在のイベント ID を照合し、非同期配信を待ちます。 |
| 到着時刻が正しくない | Sink テンプレートのミリ秒変換とテーブル定義の `DateTime64(3, 'UTC')` を保持します。 |
| 引用符を含むペイロードが失敗するか変更される | 独自の SQL エスケープを追加せず上記のテンプレートを使用します。保存された `data` と Sink のエラーを確認します。JSON と SQL のエスケープは異なる処理です。 |

<a id="clean-up"></a>

## クリーンアップ

ダッシュボードでこのチュートリアルのルール、Sink `docs_clickhouse_sink`、コネクター `docs_clickhouse` の順に削除します。他のデータ統合で使用しているコネクターを削除する前に、関連付けられたリソースを確認してください。

以下のコマンドはこのテスト用データベース、アカウント、データを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-clickhouse
docker rm -v docs-di-clickhouse
```

別のデータ統合を試す場合は `emqx-integration` と `emqx-integration-network` を保持します。すべてのデータ統合チュートリアルが完了したら、[HTTP チュートリアルの共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していない HTTP 固有のリソースに関する手順はスキップします。

<a id="options-and-behavior"></a>

## オプションと動作

確認応答の範囲、再試行、重複、バッファ、フォールバックの動作については、[配信と障害処理](delivery.md)を参照してください。サンプルの書き込みが成功しても障害や再起動時の配信が保証されるわけではありません。

<a id="sql-template-compatibility"></a>

### SQL テンプレートの互換性

EMQX 6.3.1 以降、EMQX は Sink の作成時に SQL テンプレートを解析し、SQL のコンテキストに応じてプレースホルダーの値をエスケープし、サポートされていない構文を拒否します。テンプレートは `VALUES`、`FORMAT Values`、`FORMAT JSONCompactEachRow` のいずれかを使用する単一の ClickHouse `INSERT` 文である必要があります。プレースホルダーは値の位置と文字列リテラル内で使用できます。SQL コメント、追加の文、識別子でのプレースホルダーはサポートされません。

この検証によって、以前のバージョンで受け入れられていたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。EMQX 6.3.1 以降、従来の **Batch Value Separator** 設定は互換性のために保持されます。区切り文字は SQL の形式によって決まります。

<a id="handle-undefined-variables"></a>

### 未定義変数の処理

**Undefined Vars as Null** (`undefined_vars_as_null`) はルールの出力にフィールドが存在しない場合の SQL テンプレートの動作を制御します。引用符で囲まれていない値の位置では、有効にすると SQL の `NULL`、無効にすると文字列 `undefined` が出力されます。JSON 形式の場合、対応する値は JSON の `null` と文字列 `"undefined"` です。SQL 文字列リテラル内では出力されたテキストはその文字列の一部になります。SQL の `NULL` を書き込むには引用符で囲まれていないプレースホルダーを使用し、送信先の列が NULL 許容であることを確認してください。

<a id="tune-the-connector-and-sink"></a>

### コネクターと Sink を調整する

コネクターの **Advanced Settings** で、ノードごとの[接続プールサイズ](connector.md#size-a-connection-pool)、ClickHouse 接続タイムアウト、開始タイムアウト、ヘルスチェック間隔を調整します。接続タイムアウトは接続を確立するために許容される時間を制限します。Sink のリクエスト TTL はバッファリングされたリクエストの有効期間を制御します。

Sink の **Advanced Settings** で、バッファプールサイズ、ワーカーごとのバッファ容量、リクエスト TTL、バッチサイズ、クエリモード、インフライトウィンドウを調整します。レコードを個別に送信するにはバッチサイズを `1` に設定します。ワークロードに合わせて[バッチ処理](delivery.md#batching)と[バッファと有効期限](delivery.md#buffers-and-expiry)を調整する前に、書き込みを確認してください。

<a id="next-steps"></a>

## 次のステップ

- [別のデータ統合を選択する](data-bridges.md)。
- [MQTT ドキュメントを MongoDB に保存する](data-bridge-mongodb.md)、または[時系列測定値を InfluxDB に保存する](data-bridge-influxdb.md)。
- [ルール出力を変換またはフィルタリングする](rule-get-started.md)。
