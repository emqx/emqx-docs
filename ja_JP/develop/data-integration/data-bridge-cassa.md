---
description: "MQTTメッセージをCassandraのテーブルに書き込み、保存されたペイロードを読み取ります。"
---

# MQTTデータをCassandraに送信する

MQTTメッセージをCassandraのテーブルに書き込み、保存されたペイロードを読み取ります。

コネクターとルールを作成し、サンプルメッセージをパブリッシュしてから、送信先で確認します。

<a id="before-you-begin"></a>

## はじめる前に

- CassandraコネクターはCassandra 3.xをサポートします。Cassandra 4.xはサポートされていません。
- 既存のEMQX Enterprise環境と、コネクター、ルール、およびアクション（Sink）を作成できるDashboardアカウント。
- **すべてのEMQXノード** から送信先にアクセスできるネットワーク環境（ポート、認証、TLSの要件を含む）。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナには同じネットワークネームスペースを共有している場合にのみアクセスできます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限。CLIの例ではポート `1883` の暗号化されていないローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、およびTLSオプションを変更してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。データベースオブジェクトは管理者アカウントで作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

既存のCassandra 3.xインスタンスがある場合は、直接接続してください。EMQXが同じホスト上で実行されている場合は、ポートをlocalhostにバインドして一時的なCassandraインスタンスをDockerで起動できます。

```bash
docker run -d --name cassa --rm -p 127.0.0.1:9042:9042 cassandra:3.11.14
docker exec -it cassa cqlsh
```

Cassandraの起動が完了していない場合は、しばらく待ってから `cqlsh` を再試行してください。EMQXが別のコンテナで実行されている場合は、共有コンテナネットワークとEMQXから到達可能なCassandraのアドレスを使用します。

実行中のCassandraサービスに対して `cqlsh` を開きます。以下のテスト用キースペースとテーブルを作成します。単一レプリカの `SimpleStrategy` キースペースはこの例のためのものです。本番環境ではトポロジーを考慮したレプリケーションポリシーを選択してください。

```sql
CREATE KEYSPACE mqtt WITH REPLICATION = {'class': 'SimpleStrategy', 'replication_factor': 1};
CREATE TABLE mqtt.mqtt_msg (
  msgid text, topic text, qos int, payload text, arrived timestamp,
  PRIMARY KEY (msgid, topic)
);
```

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQX Dashboardで **Integration -> Connectors -> Create** に移動します。
2. **Cassandra** を選択し、コネクターの名前を `docs_cassandra` とします。
3. 接続設定を行います。

   | フィールド | このタスクで使用する値 |
   | --- | --- |
   | Servers | Cassandraノードのアドレス（ローカル環境の例：`127.0.0.1:9042`） |
   | Keyspace | `mqtt` |
   | Authentication / TLS | Cassandra環境に合わせて設定します。[アウトバウンドTLSの設定](connector.md#configure-outbound-tls)を参照してください。 |

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を実施してから再試行してください。
5. テストが成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDを `docs_cassandra_send` とします。
2. 次のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックして **Cassandra** を選択し、新しいアクション（Sink）を作成します。名前を `docs_cassandra_sink` とし、上記で作成したコネクターを選択します。
4. **CQL template** に以下のINSERT文を設定します。キースペースはコネクターで選択されます。

   ```sql
   insert into mqtt_msg(msgid, topic, qos, payload, arrived) values (${id}, ${topic}, ${qos}, ${payload}, ${timestamp})
   ```

5. Sinkを作成してからルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認します。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントのマシンから次のコマンドを実行します。`MQTT_HOST` に到達可能なブローカーのアドレスを設定し、必要に応じてリスナーの認証/TLSオプションを追加します。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-cassandra-001 -t t/1 -m '{"sample_id":"docs-cassandra-001","msg":"hello Cassandra"}'
```

`cqlsh` で次のクエリを実行します。

```sql
SELECT * FROM mqtt.mqtt_msg;
```

`payload` 内の `docs-cassandra-001` を確認します。キーはEMQXのメッセージIDとトピックです。固定の行数を期待するのではなく、新しく追加された行を確認してください。

繰り返しテストを行う際は、過去の結果を新しい書き込みと誤認しないように、異なるサンプルマーカーまたはテスト値を使用してください。EMQXではルールとSinkの統計情報が障害箇所の特定に役立ちますが、完了の判定には送信先の結果を使用します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュされたメッセージが当該ブローカーに届いていること、ルールが有効であること、トピックフィルターとネームスペースが当該クライアントに対応していることを確認します。 |
| ルールがマッチするが書き込みに失敗する | Sinkのエラーを確認します。SQLで選択したフィールドとテンプレート変数、送信先のオブジェクト名、フィールド型、およびアカウントの権限を照合します。 |
| 書き込みは成功するがクエリ結果が空である | データベース／テーブル／バケット／インデックス、クエリの時間範囲、読み取り権限、サンプルマーカーを確認します。インデックスを使用するシステムでは、該当するインデックスの更新が完了するまで待ちます。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。テストルールが不要になったら無効にします。Sinkを削除する前に保留中のリクエストと配信結果を確認し、他のアクションやSourceが使用していない場合にのみコネクターを削除します。送信先のレコードやオブジェクトは、このテストのために作成されたもので、かつ不要になった場合にのみ削除してください。ルールを削除しても、送信先に書き込み済みのデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

ワークロードに応じて[同期または非同期のクエリモード](delivery.md#synchronous-and-asynchronous-requests)を選択してください。書き込み失敗時には[フォールバックアクション](delivery.md#fallback-actions)を使用します。

ACKの境界、再試行、重複、バッファー、およびフォールバックの動作については、[配信と障害処理](delivery.md)を参照してください。本番環境ではサンプルの成功を配信保証とみなすことなく、実測に基づく要件に合わせて設定を選択してください。
