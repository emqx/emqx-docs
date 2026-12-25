---
description: "MQTTの読み取り値をTimescaleDBのハイパーテーブルに書き込む方法。"
---

# MQTTデータをTimescaleDBに送信する

MQTTの読み取り値をTimescaleDBのハイパーテーブルに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

EMQX Enterprise 6.3.1に適用されます。以下のテーブル作成、ハイパーテーブル変換、およびMQTT書き込みはTimescaleDB 2.17.2（PostgreSQL 16.6上）で検証済みです。別バージョンを使用する場合は、スキーマ適用前にハイパーテーブルAPIを確認してください。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有しない限り別コンテナには届きません。
- MQTTクライアント（例：MQTTX CLI）と、以下で使用するトピックへのパブリッシュ権限。CLI例はポート`1883`の平文ローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限。データベースオブジェクトは管理者アカウントで作成し、コネクターにはアプリケーション用アカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

マネージドデプロイメントの場合はTiger Dataコンソールでサービスを作成し、パスワードを保存、サービス概要からデータベース名、ホスト、ポート、ユーザー名をコピーします。`psql`でサービス接続URI（`sslmode=require`付き）を使って接続し、以下のSQLを実行してください。セルフホスト環境ではTimescaleDBをインストール・起動後にSQLを実行します。

PostgreSQLクライアントをターゲットデータベース（この例では`tsdb`）に接続し、管理者権限で拡張機能が有効でなければ有効化し、テーブルを作成します。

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

EMQX設定前にこのデータベースにハイパーテーブルが存在することを確認します。

```sql
SELECT hypertable_schema, hypertable_name
FROM timescaledb_information.hypertables
WHERE hypertable_name = 'sensor_data';
```

デフォルトスキーマ使用時は`public`と`sensor_data`が返るはずです。コネクター用のデータベースアカウントにこのテーブルへのINSERT権限を付与してください。拡張機能をインストールした管理者である必要はありません。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **TimescaleDB** を選択し、コネクター名を `docs_timescaledb` とします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Server Host | TimescaleDBのSQLエンドポイントとポート |
   | Database Name | `tsdb` |
   | Username / Password | TimescaleDBのユーザー |
   | TLS | サービスの接続要件に合わせる |

4. **Test Connectivity** をクリックします。テストが失敗した場合は [接続テスト失敗時のトラブルシュート](connector.md#troubleshoot-a-failed-connection-test) を参照し、再試行してください。
5. テストが成功したら **Create** をクリックします。**作成成功**ダイアログで **Back to Connector List** をクリックし、コネクターが **Connected** になっていることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDを `docs_timescaledb_send` とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     payload.temp as temp,
     payload.humidity as humidity,
     payload.location as location
   FROM
       "t/#"
   ```

3. **Add Action** をクリックし、**TimescaleDB** を選択して新しいアクション（シンク）を作成します。名前を `docs_timescaledb_sink` とし、上記で作成したコネクターを選択します。
4. **SQL Template** に以下のINSERT文を設定します。この例では`time`列にデータベースのクロックを使用しています。プリペアドステートメントのプレースホルダーは引用符なしで、末尾のセミコロンは省略してください。

   ```sql
   INSERT INTO
   sensor_data (time, location, temperature, humidity)
    VALUES
     (NOW(), ${location}, ${temp}, ${humidity})
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示されるはずです。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと確認

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST`はブローカーの接続可能なアドレスに設定してください。認証やTLSオプションが必要な場合は追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-timescaledb-001 -t t/1 -m '{"temp":24,"humidity":30,"location":"docs-timescaledb-001"}'
```

データベースクライアントで以下を実行します。

```sql
SELECT * FROM sensor_data WHERE location = 'docs-timescaledb-001' ORDER BY time DESC;
```

`temperature=24` と `humidity=30` の行が含まれていることを確認してください。

テストを繰り返す際は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが存在しない場合

| 症状 | 確認すべきこと |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含むか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択されたSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有の確認 | データベース`tsdb`に接続し、`public.sensor_data`をクエリしてください。`NOW()`はデータベース書き込み時刻を記録します。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使われていなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成し不要になった場合のみ削除してください。ルールを削除しても既存の宛先データは削除されません。

## オプションと動作

挿入テンプレートは行の時刻にデータベースの`NOW()`を使用します。これは書き込み時刻であり、元のデバイスのサンプリング時刻ではありません。マネージドTimescaleサービスを使用する場合は、そのエンドポイント、ポート、認証情報、TLS要件を使用してください。ローカルの`postgres`アカウントはマネージドサービスのデフォルトではありません。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、測定した要件に基づいて本番構成を選択してください。
