---
description: "各 MQTT メッセージを emqx_data.t_mqtt_msg に書き込み、保存されたペイロードを確認します。"
---

# MQTT データを CockroachDB に送信する

各 MQTT メッセージを `emqx_data.t_mqtt_msg` に書き込み、保存されたペイロードを確認します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして送信先で確認します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から送信先へのネットワークアクセスが可能で、ポート、認証、TLSの要件を満たしていること。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有する場合に限られます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックにパブリッシュする権限。CLIの例ではポート `1883` の平文ローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

クラスターがまだない場合は、[CockroachDB Cloud ドキュメント](https://www.cockroachlabs.com/docs/cockroachcloud)に従って作成するか、[インストールガイド](https://www.cockroachlabs.com/docs/stable/install-cockroachdb-linux.html)に従って自分で実行してください。Cloud クラスターの場合は接続文字列の SQL ホストとポートを使用します。セルフホスト型クラスターの場合は EMQX ノードからアクセス可能な SQL リスナーのアドレスを使用します。

稼働中の CockroachDB デプロイメントを使用します。データベース `emqx_data` と、そのデータベースへのアクセス権を持つ SQL ユーザー `emqx_user` を作成します。データベース管理者として以下のテーブルを作成します。コネクターのアカウントにはテーブルへの書き込み権限が必要です。PostgreSQL 互換の SQL クライアントを `emqx_data` に接続します。

```sql
CREATE TABLE t_mqtt_msg (
  id SERIAL primary key,
  msgid character varying(64),
  sender character varying(64),
  topic character varying(255),
  qos integer,
  retain integer,
  payload text,
  arrived timestamp without time zone
);
```

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **CockroachDB** を選択し、コネクター名を `docs_cockroachdb` に設定します。
3. 接続設定を入力します。

   | フィールド | この手順での値 |
   | --- | --- |
   | Server Host | CockroachDB の接続文字列に含まれる SQL ホストとポート |
   | Database Name | `emqx_data` |
   | Username / Password | `emqx_user` とそのパスワード |
   | TLS | クラスターの接続設定に合わせます |

   コネクター名は英数字で始まり、英数字、ハイフン、アンダースコアを使用できます。TLS を有効にする場合は、[アウトバウンド TLS の設定](connector.md#configure-outbound-tls)を参照してください。必要に応じて詳細設定で接続プールのサイズ、アイドルタイムアウト、リクエストタイムアウトを調整します。

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テストが失敗した場合のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルール ID を `docs_cockroachdb_send` に設定します。
2. 次のルールSQLを入力します。

   ```sql
   SELECT
   *
   FROM
   "t/#"
   ```

3. **Add Action** をクリックして **CockroachDB** を選択し、新しいアクション (Sink) を作成します。名前を `docs_cockroachdb_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** に以下の INSERT 文を設定します。プリペアドステートメントのプレースホルダーは引用符で囲まず、末尾のセミコロンは省略してください。

   ```sql
   INSERT INTO t_mqtt_msg(msgid, sender, topic, qos, payload, arrived) VALUES(
     ${id},
     ${clientid},
     ${topic},
     ${qos},
     ${payload},
     TO_TIMESTAMP((${timestamp} :: bigint)/1000)
   )
   ```

5. Sinkを作成し、ルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認してください。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントが稼働するマシンから次のコマンドを実行します。`MQTT_HOST` にアクセス可能なブローカーアドレスを設定し、必要に応じてリスナーの認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-cockroachdb-001 -t t/1 -m '{"sample_id":"docs-cockroachdb-001","msg":"hello CockroachDB"}'
```

データベースクライアントで次を実行します。

```sql
SELECT topic, payload, arrived FROM t_mqtt_msg WHERE topic = 't/1' ORDER BY arrived DESC;
```

ペイロードに `docs-cockroachdb-001` が含まれる行を探します。ペイロードを比較し、自動生成されたメッセージ ID やタイムスタンプは比較対象にしません。

テストを繰り返す場合は、新しい書き込みを以前の結果と取り違えないように異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとSinkの統計は障害箇所の特定に役立ちますが、完了の確認は送信先の結果に基づいて行います。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを含むことを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラーを確認し、SQLで選択したフィールドをテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限と照合します。 |
| 書き込みに成功したがクエリ結果が空である | データベース、テーブル、バケット、インデックス、クエリの時間範囲、読み取り権限、サンプルの識別子を確認します。インデックスを使用するシステムでは、該当するインデックスの更新を待ちます。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。不要になったテストルールを無効化します。Sinkを削除する前に処理待ちリクエストと配信結果を確認し、他のアクションまたはSourceが使用していない場合に限りコネクターを削除してください。送信先のレコードやオブジェクトは、このテストで作成したもので、不要になった場合にのみ削除します。ルールを削除しても、送信先に既に書き込まれたデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

アックの境界、再試行、重複、バッファー、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。サンプル手順が成功したからといって配信が保証されるわけではありません。本番環境の設定は測定した要件に基づいて選択してください。

<a id="record-client-events"></a>

### クライアントイベントの記録

このオプションでは、別のルールと Sink を使用します。同じデータベースにイベント用テーブルを作成し、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
  id SERIAL primary key,
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

次のルール SQL を使用します。

```sql
SELECT
  *
FROM
  "$events/client/connected", "$events/client/disconnected"
```

次の Sink SQL テンプレートを使用します。

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  TO_TIMESTAMP((${timestamp} :: bigint)/1000)
)
```

イベントルールを保存した後、テスト用 MQTT クライアントを接続して切断します。イベント用テーブルをクエリし、クライアント ID と新しいイベントのタイムスタンプを照合します。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-cockroachdb-001';
```

対応する `client.connected` イベントと `client.disconnected` イベントが確認できるはずです。以前のクライアント ID を再利用すると、過去のイベントも返されることがあります。現在のイベントトピック名にはスラッシュを使用します。互換性のため、従来のアンダースコアを使用した別名も引き続きサポートされています。
