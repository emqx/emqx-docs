---
description: "MQTTメッセージをOracleデータベースのテーブルに挿入します。"
---

# MQTTデータをOracleデータベースに送信する

MQTTメッセージをOracleデータベースのテーブルに挿入します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュしてから、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントが必要です。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）が必要です。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックにパブリッシュする権限が必要です。CLIの例はポート`1883`のプレーンテキストローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存の宛先にテストデータを追加する権限が必要です。データベースオブジェクトは管理者権限で作成し、コネクターにはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

Oracleデータベースサービス、リスナーのエンドポイント、データベース名／サービス名またはSID、および対象テーブルへの挿入権限を持つアカウントを使用します。テーブル所有者としてSQLクライアントに接続し、以下を作成してください。

```sql
CREATE TABLE t_mqtt_msgs (
  msgid VARCHAR2(64),
  sender VARCHAR2(64),
  topic VARCHAR2(255),
  qos NUMBER(1),
  retain NUMBER(1),
  payload NCLOB,
  arrived TIMESTAMP
);
```

通常のアプリケーションアカウントには**normal**接続ロールを使用します。この作業に`sysdba`は不要です。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで、**Integration -> Connectors -> Create** に移動します。
2. **Oracle Database**を選択し、コネクター名を`docs_oracle`とします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Server Host | Oracleリスナーのエンドポイント。ローカル例：`127.0.0.1:1521` |
   | Database Name / Oracle Database SID | データベースの値。`XE`を前提にしないでください |
   | Username / Password | 対象テーブルにアクセスできるアカウント |
   | Role | `normal` |

4. **Test Connectivity**をクリックします。テストが失敗した場合は[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら、**Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDを`docs_oracle_send`とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action**をクリックし、**Oracle Database**を選択して新しいアクション（シンク）を作成します。名前を`docs_oracle_sink`とし、上で作成したコネクターを選択します。
4. **SQL Template**に以下のINSERT文を設定します。ペイロードは`NCLOB`型を使用しています。

   ```sql
   INSERT INTO t_mqtt_msgs(msgid, sender, topic, qos, retain, payload, arrived) VALUES(
     ${id},
     ${clientid},
     ${topic},
     ${qos},
     ${flags.retain},
     ${payload},
     TO_TIMESTAMP('1970-01-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS') + NUMTODSINTERVAL(${timestamp}/1000, 'SECOND')
   )
   ```

5. シンクを作成し、ルールを保存します。シンクがルールのアクション出力に表示されていることを確認してください。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと確認

MQTTクライアントのマシンから以下を実行します。`MQTT_HOST`をブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-oracle-001 -t t/1 -m '{"sample_id":"docs-oracle-001","msg":"hello Oracle Database"}'
```

Oracle SQLクライアントで以下を実行します。

```sql
SELECT sender, topic, payload FROM t_mqtt_msgs WHERE sender = 'docs-oracle-001';
```

`NCLOB`型のペイロードに`docs-oracle-001`が含まれていることを確認してください。

テストを繰り返す際は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、宛先のオブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 書き込みは成功するがクエリ結果が空 | データベース／テーブル／バケット／インデックス、クエリの時間範囲、読み取り権限、サンプルマーカーを確認してください。インデックス型システムでは関連インデックスやリフレッシュの反映を待つ必要があります。 |

## クリーンアップ

テストパブリッシャーを停止してください。不要になったらテストルールを無効化します。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除してください。宛先のレコードやオブジェクトは、このテスト用に作成され不要になった場合のみ削除してください。ルールを削除しても、既に書き込まれた宛先データは削除されません。

## オプションと動作

テンプレートはMQTTペイロードを`NCLOB`に格納し、EMQXのミリ秒タイムスタンプをOracleの時刻に変換します。デプロイメントのデータベース識別子と認証情報を使用してください。古いローカル例の`XE`、`system`、`oracle`は普遍的なデフォルトではありません。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、計測した要件に基づく本番構成を選択してください。

### クライアントイベントの記録

このオプションのバリアントは別のルールとシンクを使用します。同じデータベースにイベント用テーブルを作成し、コネクターを再利用してください。

```sql
CREATE TABLE t_emqx_client_events (
  clientid VARCHAR2(255),
  event VARCHAR2(255),
  created_at TIMESTAMP
);
```

以下のルールSQLを使用します。

```sql
SELECT
  *
FROM
  "$events/client/connected", "$events/client/disconnected"
```

シンクのSQLテンプレートは以下です。

```sql
INSERT INTO t_emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  TO_TIMESTAMP('1970-01-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS') + NUMTODSINTERVAL(${timestamp}/1000, 'SECOND')
)
```

イベントルールを保存後、テスト用MQTTクライアントを接続・切断します。イベントテーブルをクエリし、該当クライアントIDと新しいイベントタイムスタンプを照合してください。

```sql
SELECT * FROM t_emqx_client_events WHERE clientid = 'docs-oracle-001';
```

対応する`client.connected`および`client.disconnected`イベントが見つかるはずです。古いクライアントIDを再利用すると過去のイベントも返される場合があります。現在のイベントトピック名はスラッシュ区切りですが、互換性のために旧来のアンダースコア別名もサポートされています。
