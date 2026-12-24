---
description: "MQTTペイロードをClickHouseのMergeTreeテーブルに書き込みます。識別可能な2つのメッセージをパブリッシュし、その内容と到着時間をクエリして配信を確認します。"
---

# MQTTデータをClickHouseに送信する

MQTTペイロードをClickHouseのMergeTreeテーブルに書き込みます。識別可能な2つのメッセージをパブリッシュし、その内容と到着時間をクエリして配信を確認します。

**動作確認済み環境:** EMQX Enterprise 6.3.1、ClickHouse 25.3.6.56、MQTTX CLI 1.13.0（macOS ARM64 Dockerホスト）。コネクター、シンク、ルールはダッシュボードで作成しました。2つのペイロードはイベントIDとミリ秒単位のタイムスタンプが一致してテーブルに到達し、アポストロフィとバックスラッシュも保持されました。

## はじめる前に

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルではClickHouse 25.3.6.56とEMQX Enterprise 6.3.1を使った使い捨てのローカルラボを使用します。

[HTTPラボセットアップ](data-bridge-webhook.md#before-you-begin)の`docs-di-lab`と`docs-di-emqx`を再利用してください。存在しない場合は、そのセットアップ部分だけ完了してからここに戻ってください。HTTPレシーバーは不要です。また、同じラボブローカーを使って[InfluxDB](data-bridge-influxdb.md)から続けることもできます。

以下のデータベースは公開ホストポートを持ちません。EMQXは共有Dockerネットワーク経由でHTTPインターフェースにアクセスします。本番環境では、すべてのEMQXノードから解決可能な安定したアドレス、必要な権限を持つデータベースアカウント、および適切にHTTPSを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ご自身のコンピューターで以下を実行してください。

```bash
docker run -d --name docs-di-clickhouse --network docs-di-lab --network-alias clickhouse --ulimit nofile=262144:262144 -e CLICKHOUSE_DB=mqtt_data -e CLICKHOUSE_USER=setup -e CLICKHOUSE_PASSWORD=emqx-root-local-demo -e CLICKHOUSE_DEFAULT_ACCESS_MANAGEMENT=1 clickhouse/clickhouse-server:25.3.6.56
docker exec docs-di-clickhouse clickhouse-client --user setup --password emqx-root-local-demo --query 'SELECT version()'
```

2つ目のコマンドがサーバーバージョンを返すまで待ちます。本チュートリアルのパスワードはこの分離されたラボ用の公開例です。

セットアップアカウントを使ってテーブルとアプリケーションアカウントを作成します。ご自身のコンピューターで以下のブロックをまとめて実行してください。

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

`DateTime64(3, 'UTC')`はミリ秒単位のタイムスタンプを保持します。コネクターと検証クエリは`emqx`を使用し、このユーザーの権限はこのテーブルへの行の挿入と選択に限定されています。既存のテーブルやユーザーに対して作成ブロックを再実行しないでください。既存のラボリソースを使い続けてください。

共有ラボネットワーク上のコンテナのアドレスを取得します。

```bash
docker inspect --format '{{(index .NetworkSettings.Networks "docs-di-lab").IPAddress}}' docs-di-clickhouse
```

返されたIPv4アドレスを次のステップで使用します。このローカルラボでは、テストしたDockerホストでコネクターのHTTPクライアントのホスト名解決がタイムアウトしたため、アドレスを直接使っています。ClickHouseコンテナを再作成した場合はこのコマンドを再度実行し、コネクターのURLを新しいアドレスに更新してください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. **Integration -> Connectors** を開きます。リストが空の場合は **ClickHouse** カードを選択します。既にコネクターがある場合は **Create -> ClickHouse -> Next** を選択し、以下を設定します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_clickhouse` |
   | Server URL | `http://CLICKHOUSE_IP:8123` — 上記で取得したアドレスに置き換えてください |
   | Database Name | `mqtt_data` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |

2. **Test Connectivity** を選択し、続けて **Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_clickhouse` が接続済みであることを確認してから続行してください。

コネクターはClickHouseのネイティブクライアントポート`9000`ではなく、HTTPポート`8123`を使用します。このURLの`localhost`や`127.0.0.1`はEMQXコンテナを指し、ClickHouseではありません。

ClickHouseへのHTTPS接続の場合、EMQX 6.3.3以降で利用可能な**Enable TLS**によりアウトバウンドTLSを設定できます。サーバー証明書の検証はデフォルトで有効です。プライベートCAを使用する場合は発行元CAを提供してください。詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** を開きます。**ID**に`docs_clickhouse_send`を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT payload AS data, timestamp
   FROM "docs/clickhouse"
   ```

2. **Add Action** を選択します。**Type of Action**を**ClickHouse**にし、**Action**は**Create Action**のままにしてシンク名を`docs_clickhouse_sink`とします。**Connectors**で`docs_clickhouse`を選択し、**SQL Template**を以下に置き換えます。

   ```sql
   INSERT INTO messages(data, arrived) VALUES ('${data}', fromUnixTimestamp64Milli(toInt64(${timestamp})))
   ```

   ルールはMQTTペイロードを`data`として、メッセージのミリ秒単位タイムスタンプを選択します。ClickHouseの変換により`arrived`にミリ秒が保持されます。秒単位のタイムスタンプフィールドに生の整数を挿入すると単位が異なり誤ります。EMQX 6.3.1は`${data}`をSQL文字列コンテキスト用にエスケープするため、テンプレートのシングルクォートはそのままにし、ペイロードを手動でSQLエスケープしないでください。

   **Advanced Settings**で**Batch Size**を`1`に設定し、他は変更せずに最初のテストを行います。アクションフォームで**Create**を選択し、`docs_clickhouse_sink`が**Action Outputs**に表示されていることを確認してから、ルールのメインページで**Save**を選択します。シンクを作成しただけではルールは保存されません。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. ご自身のコンピューターで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-clickhouse-pub -t docs/clickhouse -m '{"event_id":"clickhouse-001","temperature":21.5}'
   docker exec docs-di-clickhouse clickhouse-client --user emqx --password emqx-local-demo --query "SELECT data, arrived FROM mqtt_data.messages WHERE JSONExtractString(data, 'event_id') IN ('clickhouse-001', 'clickhouse-002') ORDER BY arrived FORMAT JSONEachRow"
   ```

   結果に`clickhouse-001`、温度`21.5`、ミリ秒精度の最近のUTC `arrived`タイムスタンプが含まれている必要があります。書き込みはデフォルトで非同期です。結果が空の場合は数秒待ってクエリを繰り返してください。

2. アポストロフィとJSONエスケープされたバックスラッシュを含む2つ目のペイロードをパブリッシュします。以下の引用ブロックはこれらの文字をシェルで保持します。

   ```bash
   CLICKHOUSE_TEST_PAYLOAD=$(cat <<'JSON'
   {"event_id":"clickhouse-002","temperature":22.5,"note":"O'Brien","path":"C:\\lab"}
   JSON
   )
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-clickhouse-pub -t docs/clickhouse -m "$CLICKHOUSE_TEST_PAYLOAD"
   unset CLICKHOUSE_TEST_PAYLOAD
   ```

   クエリを繰り返して両方のイベントIDを確認してください。2つ目のペイロードのデコード済み値を確認するには以下を実行します。

   ```bash
   docker exec docs-di-clickhouse clickhouse-client --user emqx --password emqx-local-demo --query "SELECT JSONExtractString(data, 'event_id') AS event_id, JSONExtractFloat(data, 'temperature') AS temperature, JSONExtractString(data, 'note') AS note, JSONExtractString(data, 'path') AS path, arrived FROM mqtt_data.messages WHERE JSONExtractString(data, 'event_id') = 'clickhouse-002' FORMAT Vertical"
   ```

   `event_id: clickhouse-002`、`temperature: 22.5`、`note: O'Brien`、`path: C:\lab`が期待されます。タイムスタンプは新しいパブリッシュをカバーしている必要があります。テストを繰り返す際は新しいイベントIDを使い、古い行が新規書き込みと誤認されないようにしてください。このMergeTreeの例はイベントIDの重複排除を実装していません。

   ダッシュボードで`docs_clickhouse_send`とそのシンク統計を確認し、配信に失敗した場合は調査してください。コネクターが接続済みか、マッチ数が増えていることは中間チェックです。データベースの行が一致していることがこのフローの確認となります。

## データが見つからない場合

| 症状 | 確認すべきこと |
| --- | --- |
| コネクターが切断されている | 宛先の準備状況、`docs-di-lab`上の現在のコンテナアドレス、ポート`8123`、認証情報、HTTP/HTTPS設定。 |
| ホスト名がタイムアウトするがデータベースには接続できる | 同じネットワーク上でコネクターの宛先IPと比較。IPが有効ならEMQXからの名前解決を調査し、タイムアウトや安定した本番ホスト名の変更は後回しに。 |
| ルールがマッチしない | 正確なトピック`docs/clickhouse`、ルールの有効状態、パブリッシュを受信しているEMQXインスタンス。 |
| ルールはマッチするが書き込みに失敗する | テーブル・カラム名、`INSERT`権限、テンプレートで使用される選択フィールド、シンクのエラー詳細。 |
| クエリが空 | 同じClickHouseインスタンスの`mqtt_data.messages`をクエリ。現在のイベントIDに合致し、非同期配信を考慮。 |
| 到着時間が誤っている | シンクテンプレートのミリ秒変換とテーブル定義の`DateTime64(3, 'UTC')`を維持。 |
| 引用されたペイロードが失敗または変化する | 上記テンプレートを使い、自身でSQLエスケープを追加しない。保存された`data`とシンクのエラーを調査。JSONエスケープとSQLエスケープは異なる層。 |

## クリーンアップ

このチュートリアルのルール、次にシンク`docs_clickhouse_sink`、最後にコネクター`docs_clickhouse`をダッシュボードで削除してください。別の統合で使われているコネクターを削除する前に関連リソースを確認してください。

以下のコマンドはこのラボのデータベース、アカウント、データを削除します。上記で作成したコンテナに対してのみ実行してください。

```bash
docker stop docs-di-clickhouse
docker rm -v docs-di-clickhouse
```

別の統合を続ける場合は`docs-di-emqx`と`docs-di-lab`を保持してください。すべての統合チュートリアルが完了したら、[HTTPチュートリアルの共有ラボクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## オプションと動作

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功したサンプル書き込みは障害や再起動時の配信保証を確立しません。

### SQLテンプレートの互換性

EMQX 6.3.1以降、シンク作成時にSQLテンプレートを解析し、SQLコンテキストに基づいてプレースホルダー値をエスケープし、非対応の構文を拒否します。テンプレートは単一のClickHouse `INSERT`文で、`VALUES`、`FORMAT Values`、または`FORMAT JSONCompactEachRow`を使用する必要があります。プレースホルダーは値の位置および文字列リテラル内でサポートされます。SQLコメント、追加文、識別子内のプレースホルダーはサポートされません。

この検証により、以前のバージョンで受け入れられたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。EMQX 6.3.1時点でレガシーの**Batch Value Separator**設定は互換性のため残されています。SQLフォーマットがセパレーターを決定します。

### 未定義変数の扱い

**Undefined Vars as Null** (`undefined_vars_as_null`)は、ルール出力フィールドが欠落した場合のSQLテンプレートの動作を制御します。引用されていない値の位置で有効にするとSQLの`NULL`をレンダリングし、無効にすると文字列`undefined`をレンダリングします。JSONフォーマットでは対応する値はJSONの`null`と文字列`"undefined"`です。SQL文字列リテラル内ではレンダリングされたテキストはその文字列の一部のままです。SQLの`NULL`を書きたい場合は引用されていないプレースホルダーを使い、宛先カラムがNULL可能であることを確認してください。

### コネクターとシンクの調整

コネクターの**Advanced Settings**でノードあたりの[接続プールサイズ](connector.md#size-a-connection-pool)、ClickHouse接続タイムアウト、開始タイムアウト、ヘルスチェック間隔を調整できます。接続タイムアウトは接続確立に許される時間を制限します。シンクのリクエストTTLはバッファされたリクエストの有効期間を制御します。

シンクの**Advanced Settings**でバッファプールサイズ、ワーカーごとのバッファ容量、リクエストTTL、バッチサイズ、クエリモード、インフライトウィンドウを調整可能です。バッチサイズを`1`に設定するとレコードを個別に送信します。負荷に応じて[バッチ処理](delivery.md#batching)や[バッファと有効期限](delivery.md#buffers-and-expiry)を調整する前に書き込みを検証してください。

## 次のステップ

- [他の統合を選択する](data-bridges.md)
- [MQTTドキュメントをMongoDBに保存する](data-bridge-mongodb.md) または [時系列データをInfluxDBに保存する](data-bridge-influxdb.md)
- [ルール出力を変換またはフィルタリングする](rule-get-started.md)
