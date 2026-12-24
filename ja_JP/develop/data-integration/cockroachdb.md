---
description: "各MQTTメッセージをemqx_data.t_mqtt_msgに書き込み、保存されたペイロードを検証します。"
---

# MQTTデータをCockroachDBに送信する

各MQTTメッセージを`emqx_data.t_mqtt_msg`に書き込み、保存されたペイロードを検証します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントがあること。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）があること。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限があること。CLIの例はポート`1883`のプレーンテキストのローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存の宛先にテストデータを追加する権限があること。データベースオブジェクトは管理者権限で作成し、コネクター用にはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

クラスターをまだお持ちでない場合は、[CockroachDB Cloudドキュメント](https://www.cockroachlabs.com/docs/cockroachcloud)に従ってプロビジョニングするか、[インストールガイド](https://www.cockroachlabs.com/docs/stable/install-cockroachdb-linux.html)を参照して自分で構築してください。Cloudクラスターの場合は接続文字列のSQLホストとポートを使用し、セルフホストクラスターの場合はEMQXノードから到達可能なSQLリスナーアドレスを使用します。

稼働中のCockroachDBデプロイメントを使用します。`emqx_data`データベースと、アクセス権を持つSQLユーザー`emqx_user`を作成してください。テーブルはデータベース管理者が作成し、コネクター用アカウントはテーブルへの書き込み権限を持つ必要があります。PostgreSQL互換のSQLクライアントで`emqx_data`に接続してください。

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

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **CockroachDB** を選択し、コネクター名を `docs_cockroachdb` とします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Server Host | CockroachDB接続文字列のSQLホストとポート |
   | Database Name | `emqx_data` |
   | Username / Password | `emqx_user` とそのパスワード |
   | TLS | クラスター接続設定に合わせる |

   コネクター名は英数字で始め、英数字、ハイフン、アンダースコアを含めることができます。TLSを有効にする場合は[アウトバウンドTLSの設定](connector.md#configure-outbound-tls)を参照してください。詳細設定で接続プールサイズ、アイドルタイムアウト、リクエストタイムアウトを必要に応じて調整できます。

4. **Test Connectivity** をクリックします。テストに失敗した場合は[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら、**Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDを `docs_cockroachdb_send` とします。
2. ルールSQLに以下を入力します。

   ```sql
   SELECT
   *
   FROM
   "t/#"
   ```

3. **Add Action** をクリックし、**CockroachDB** を選択して新しいアクション（シンク）を作成します。名前は `docs_cockroachdb_sink` とし、先ほど作成したコネクターを選択します。
4. **SQL Template** に以下のINSERT文を設定します。プリペアドステートメントのプレースホルダーは引用符で囲まず、末尾のセミコロンは省略してください。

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

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST` はブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-cockroachdb-001 -t t/1 -m '{"sample_id":"docs-cockroachdb-001","msg":"hello CockroachDB"}'
```

データベースクライアントで以下を実行します。

```sql
SELECT topic, payload, arrived FROM t_mqtt_msg WHERE topic = 't/1' ORDER BY arrived DESC;
```

ペイロードに`docs-cockroachdb-001`を含む行を見つけてください。生成されたメッセージIDやタイムスタンプではなく、ペイロードを比較してください。

テストを繰り返す場合は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含むか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 書き込みは成功するがクエリ結果が空 | データベース／テーブル／バケット／インデックス、クエリの時間範囲、読み取り権限、サンプルマーカーを確認してください。インデックスシステムの場合は関連インデックスやリフレッシュの反映を待ってください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成され、不要になった場合のみ削除してください。ルールを削除しても既存の宛先データは削除されません。

## オプションと動作

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、計測した要件に基づいて本番構成を選択してください。

### クライアントイベントの記録

このオプションのバリアントは別のルールとシンクを使用します。同じデータベースにイベントテーブルを作成し、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
  id SERIAL primary key,
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);
```

ルールSQLは以下を使用します。

```sql
SELECT
  *
FROM
  "$events/client/connected", "$events/client/disconnected"
```

シンクのSQLテンプレートは以下です。

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  TO_TIMESTAMP((${timestamp} :: bigint)/1000)
)
```

イベントルールを保存後、テストMQTTクライアントを接続および切断します。イベントテーブルをクエリし、クライアントIDと新しいイベントタイムスタンプを照合してください。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-cockroachdb-001';
```

対応する`client.connected`と`client.disconnected`イベントが見つかるはずです。古いクライアントIDを再利用すると過去のイベントも返される可能性があります。現在のイベントトピック名はスラッシュ区切りですが、互換性のために旧来のアンダースコア別名もサポートされています。
