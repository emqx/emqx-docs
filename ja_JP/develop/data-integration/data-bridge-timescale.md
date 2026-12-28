---
description: "MQTTの測定値をTimescaleDBのハイパーテーブルに書き込みます。"
---

# MQTTデータをTimescaleDBに送信する

MQTTの測定値をTimescaleDBのハイパーテーブルに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして送信先で確認します。

この手順はEMQX Enterprise 6.3.1に適用されます。以下のテーブルの作成、ハイパーテーブルへの変換、MQTTデータの書き込みは、PostgreSQL 16.6上のTimescaleDB 2.17.2で検証済みです。別のバージョンの場合は、スキーマを適用する前に対応するハイパーテーブルAPIを確認してください。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から送信先へのネットワークアクセスが可能で、ポート、認証、TLSの要件を満たしていること。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有する場合に限られます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックにパブリッシュする権限。CLIの例ではポート `1883` の平文ローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

マネージド環境の場合は、Tiger Dataコンソールでサービスを作成します。パスワードを保存し、サービスの概要からデータベース名、ホスト、ポート、ユーザー名をコピーします。`sslmode=require` を指定したサービスの接続URIを使用して `psql` で接続し、以下のSQLを実行してください。セルフホスト環境の場合は、SQLを実行する前にTimescaleDBをインストールして起動します。

PostgreSQLクライアントを対象のデータベース（この例では `tsdb`）に接続します。データベース管理者として、インストール済みの拡張機能がまだ有効でない場合は有効にしてから、テーブルを作成します。

```sql
CREATE EXTENSION IF NOT EXISTS timescaledb;
CREATE TABLE sensor_data (
  time TIMESTAMPTZ NOT NULL,
  location TEXT NOT NULL,
  temperature DOUBLE PRECISION,
  humidity DOUBLE PRECISION
);
SELECT create_hypertable('sensor_data', 'time');
```

EMQXを設定する前に、このデータベースにハイパーテーブルがあることを確認してください。

```sql
SELECT hypertable_schema, hypertable_name
FROM timescaledb_information.hypertables
WHERE hypertable_name = 'sensor_data';
```

デフォルトのスキーマを使用している場合は、`public` と `sensor_data` が表示されます。コネクターのデータベースアカウントにこのテーブルへの挿入権限を付与してください。拡張機能をインストールした管理者アカウントを使用する必要はありません。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **TimescaleDB** を選択し、コネクター名を `docs_timescaledb` に設定します。
3. 接続設定を入力します。

   | フィールド | この手順での値 |
   | --- | --- |
   | Server Host | TimescaleDBのSQLエンドポイントとポート |
   | Database Name | `tsdb` |
   | Username / Password | TimescaleDBのユーザーの認証情報 |
   | TLS | サービスの接続要件に合わせます。 |

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テストが失敗した場合のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDに `docs_timescaledb_send` を使用します。
2. 次のルールSQLを入力します。

   ```sql
   SELECT
     payload.temp as temp,
     payload.humidity as humidity,
     payload.location as location
   FROM
       "t/#"
   ```

3. **Add Action** をクリックし、**TimescaleDB** を選択して新しいアクション（Sink）を作成します。名前を `docs_timescaledb_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** を以下のINSERT文に設定します。この例では `time` 列にデータベースの時刻を使用します。プリペアドステートメントのプレースホルダーを引用符で囲まず、末尾のセミコロンは省略してください。

   ```sql
   INSERT INTO
   sensor_data (time, location, temperature, humidity)
    VALUES
     (NOW(), ${location}, ${temp}, ${humidity})
   ```

5. Sinkを作成し、ルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認してください。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントが稼働するマシンから次のコマンドを実行します。`MQTT_HOST` にアクセス可能なブローカーアドレスを設定し、必要に応じてリスナーの認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timescaledb-001 -t t/1 -m '{"temp":24,"humidity":30,"location":"docs-timescaledb-001"}'
```

データベースクライアントで次を実行します。

```sql
SELECT * FROM sensor_data WHERE location = 'docs-timescaledb-001' ORDER BY time DESC;
```

`temperature=24` と `humidity=30` を含む行があることを確認します。

テストを繰り返す場合は、新しい書き込みを以前の結果と取り違えないように異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとSinkの統計は障害箇所の特定に役立ちますが、完了の確認は送信先の結果に基づいて行います。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを含むことを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラーを確認し、SQLで選択したフィールドをテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限と照合します。 |
| 送信先固有の確認事項 | データベース `tsdb` に接続して `public.sensor_data` をクエリします。`NOW()` はデータベースへの書き込み時刻を記録することに注意してください。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。不要になったテストルールを無効化します。Sinkを削除する前に処理待ちリクエストと配信結果を確認し、他のアクションまたはSourceが使用していない場合に限りコネクターを削除してください。送信先のレコードやオブジェクトは、このテストで作成したもので、不要になった場合にのみ削除します。ルールを削除しても、送信先に既に書き込まれたデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

挿入テンプレートでは行の時刻にデータベースの `NOW()` を使用します。これは書き込み時刻であり、デバイスがサンプリングした元の時刻ではありません。マネージドTimescaleサービスの場合は、そのエンドポイント、ポート、認証情報、TLS要件を使用してください。ローカルの `postgres` アカウントはマネージドサービスのデフォルトではありません。

アックの境界、再試行、重複、バッファー、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。サンプル手順が成功したからといって配信が保証されるわけではありません。本番環境の設定は測定した要件に基づいて選択してください。
