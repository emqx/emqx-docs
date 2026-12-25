---
description: "MQTTメッセージをCassandraテーブルに書き込み、保存されたペイロードを読み返します。"
---

# MQTTデータをCassandraに送信する

MQTTメッセージをCassandraテーブルに書き込み、保存されたペイロードを読み返します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュしてから、宛先で確認します。

## はじめに

- CassandraコネクターはCassandra 3.xをサポートしています。Cassandra 4.xはサポート対象外です。
- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、ネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTクライアント（例：MQTTX CLI）と、以下で使用するトピックへのパブリッシュ権限。CLI例はポート`1883`のプレーンテキストローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限。データベースオブジェクトは管理者で作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

すでにCassandra 3.xインスタンスがある場合は直接接続してください。EMQXが同じホストで動作している場合は、Dockerで一時的なCassandraインスタンスを起動し、ポートをlocalhostにバインドできます。

```bash
docker run -d --name cassa --rm -p 127.0.0.1:9042:9042 cassandra:3.11.14
docker exec -it cassa cqlsh
```

Cassandraが起動中の場合は待機し、`cqlsh`を再試行してください。EMQXが別コンテナで動作している場合は、共有コンテナネットワークを使用し、EMQXから到達可能なCassandraアドレスを指定してください。

稼働中のCassandraサービスに接続し、`cqlsh`を開いて以下のテスト用キー スペースとテーブルを作成します。単一レプリカの`SimpleStrategy`キー スペースはこの例用です。実運用ではトポロジー対応のレプリケーションポリシーを選択してください。

```sql
CREATE KEYSPACE mqtt WITH REPLICATION = {'class': 'SimpleStrategy', 'replication_factor': 1};
CREATE TABLE mqtt.mqtt_msg (
  msgid text, topic text, qos int, payload text, arrived timestamp,
  PRIMARY KEY (msgid, topic)
);
```

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで、**Integration -> Connectors -> Create** に移動します。
2. **Cassandra**を選択し、コネクター名を`docs_cassandra`とします。
3. 接続設定を構成します。

   | フィールド | 本タスクの値 |
   | --- | --- |
   | Servers | Cassandraノードのアドレス。ローカル例：`127.0.0.1:9042` |
   | Keyspace | `mqtt` |
   | Authentication / TLS | Cassandraのデプロイに合わせて設定します。詳細は[アウトバウンドTLSの設定](connector.md#configure-outbound-tls)を参照してください。 |

4. **Test Connectivity**をクリックします。テストが失敗した場合は[接続テスト失敗時のトラブルシュート](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら**Create**をクリックします。**作成成功**ダイアログで**Back to Connector List**をクリックし、コネクターの状態が**Connected**であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_cassandra_send`とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action**をクリックし、**Cassandra**を選択して新しいアクション（シンク）を作成します。名前を`docs_cassandra_sink`とし、先ほど作成したコネクターを選択します。
4. **CQL template**に以下のINSERT文を設定します。キー スペースはコネクターで選択済みです。

   ```sql
   insert into mqtt_msg(msgid, topic, qos, payload, arrived) values (${id}, ${topic}, ${qos}, ${payload}, ${timestamp})
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと確認

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST`をブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-cassandra-001 -t t/1 -m '{"sample_id":"docs-cassandra-001","msg":"hello Cassandra"}'
```

`cqlsh`で以下を実行します。

```sql
SELECT * FROM mqtt.mqtt_msg;
```

`payload`に`docs-cassandra-001`があることを確認してください。キーはEMQXのメッセージIDとトピックです。固定の行数を期待せず、新しい行を検証してください。

テストを繰り返す際は異なるサンプルマーカーやテスト値を使用し、古い結果と混同しないようにしてください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが存在しない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるかを確認してください。 |
| ルールはマッチするが書き込みが失敗する | シンクのエラーを調査し、選択されたSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 書き込みは成功するがクエリ結果が空 | データベース／テーブル／バケット／インデックス、クエリの時間範囲、読み取り権限、サンプルマーカーを確認してください。インデックス付きシステムでは関連インデックスやリフレッシュの反映を待つ必要があります。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースが使用していなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成し不要になった場合のみ削除してください。ルールを削除しても、既に書き込まれた宛先データは削除されません。

## オプションと動作

ワークロードに応じて[同期または非同期クエリモード](delivery.md#synchronous-and-asynchronous-requests)を選択してください。書き込み失敗時は[フォールバックアクション](delivery.md#fallback-actions)を利用できます。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、計測した要件に基づく本番構成を選択してください。
