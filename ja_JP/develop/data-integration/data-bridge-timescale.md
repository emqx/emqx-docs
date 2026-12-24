---
description: "MQTTの読み取り値をTimescaleDBのハイパーテーブルに書き込む方法。"
---

# MQTTデータをTimescaleDBに送信する

MQTTの読み取り値をTimescaleDBのハイパーテーブルに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、送信先で確認します。

EMQX Enterprise 6.3.1に適用されます。以下のテーブル作成、ハイパーテーブル変換、MQTT書き込みはTimescaleDB 2.17.2（PostgreSQL 16.6上）で検証済みです。別バージョンの場合は、スキーマ適用前にハイパーテーブルAPIを確認してください。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から送信先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別コンテナに到達します。
- MQTTクライアント（例：MQTTX CLI）と、以下で使用するトピックへのパブリッシュ権限。CLI例はポート`1883`のプレーンテキストローカルリスナーを使用しているため、ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト送信先、または既存の送信先にテストデータを追加する権限。データベースオブジェクトは管理者権限で作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 送信先の準備

マネージドデプロイメントの場合はTiger Dataコンソールでサービスを作成し、パスワードを保存、サービス概要からデータベース名、ホスト、ポート、ユーザー名をコピーします。`psql`でサービス接続URI（`sslmode=require`付き）を使って接続し、以下のSQLを実行してください。セルフホスト型の場合はTimescaleDBをインストール・起動後にSQLを実行します。

PostgreSQLクライアントをターゲットデータベース（例：`tsdb`）に接続し、管理者権限で拡張機能が有効でなければ有効化し、テーブルを作成します。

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

EMQX設定前に、このデータベースにハイパーテーブルが存在することを確認します。

```sql
SELECT hypertable_schema, hypertable_name
FROM timescaledb_information.hypertables
WHERE hypertable_name = 'sensor_data';
```

デフォルトスキーマ使用時は`public`と`sensor_data`が返るはずです。コネクターのデータベースアカウントにこのテーブルへのINSERT権限を付与してください。拡張機能をインストールした管理者である必要はありません。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **TimescaleDB**を選択し、コネクター名を`docs_timescaledb`にします。
3. 接続設定を構成します。

   | フィールド | 本タスクの値 |
   | --- | --- |
   | Server Host | TimescaleDBのSQLエンドポイントとポート |
   | Database Name | `tsdb` |
   | Username / Password | TimescaleDBのユーザー |
   | TLS | サービスの接続要件に合わせる |

4. **Test Connectivity**をクリックします。失敗した場合は[接続テスト失敗のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら、**Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_timescaledb_send`にします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     payload.temp as temp,
     payload.humidity as humidity,
     payload.location as location
   FROM
       "t/#"
   ```

3. **Add Action**をクリックし、**TimescaleDB**を選択して新規アクション（シンク）を作成します。名前は`docs_timescaledb_sink`、先ほど作成したコネクターを選択します。
4. **SQL Template**に以下のINSERT文を設定します。この例では`time`列にデータベースのクロックを使用しています。プリペアドステートメントのプレースホルダーは引用符なしで、末尾のセミコロンは省略してください。

   ```sql
   INSERT INTO
   sensor_data (time, location, temperature, humidity)
    VALUES
     (NOW(), ${location}, ${temp}, ${humidity})
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと確認

MQTTクライアントマシンで以下を実行します。`MQTT_HOST`はブローカーの到達可能なアドレスに設定し、認証やTLSオプションが必要な場合は追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timescaledb-001 -t t/1 -m '{"temp":24,"humidity":30,"location":"docs-timescaledb-001"}'
```

データベースクライアントで以下を実行します。

```sql
SELECT * FROM sensor_data WHERE location = 'docs-timescaledb-001' ORDER BY time DESC;
```

`temperature=24`および`humidity=30`を含む行があることを確認してください。

テストを繰り返す場合は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、送信先の結果が完了確認となります。

## データが見つからない場合

| 症状 | チェックポイント |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 送信先固有のチェック | データベース`tsdb`に接続し、`public.sensor_data`をクエリしてください。`NOW()`はデータベース書き込み時刻を記録します。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースが使用していなければコネクターも削除します。送信先のレコードやオブジェクトはテスト用に作成し不要になった場合のみ削除してください。ルールを削除しても送信先の既存データは削除されません。

## オプションと動作

挿入テンプレートは行の時間にデータベースの`NOW()`を使用しています。これは書き込み時刻であり、元のデバイスのサンプリング時刻ではありません。マネージドTimescaleサービスの場合は、そのエンドポイント、ポート、認証情報、TLS要件を使用してください。ローカルの`postgres`アカウントはマネージドサービスのデフォルトではありません。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、測定した要件に基づいた本番構成を選択してください。
