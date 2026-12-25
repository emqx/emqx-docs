---
description: "MQTT メッセージを Oracle Database のテーブルに挿入します。"
---

# MQTT データを Oracle Database に送信する

MQTT メッセージを Oracle Database のテーブルに挿入します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、対象システムで確認します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中の EMQX Enterprise と、コネクター、ルール、およびアクション（Sink）を作成できるダッシュボードアカウント。
- **すべての EMQX ノード**から対象システムにネットワークアクセスできること。ポート、認証、TLS の要件を満たしてください。`127.0.0.1` は現在のプロセスまたはコンテナを指します。異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有している場合のみです。
- MQTTX CLI などの MQTT クライアントと、以下で使用するトピックへのパブリッシュ権限。CLI の例ではポート `1883` のローカルの平文リスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLS のオプションを変更してください。
- 専用のテスト用システム、または既存のシステムにテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成してから、コネクターにはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 対象システムを準備する

Oracle Database サービス、そのリスナーエンドポイント、データベース名またはサービス名あるいは SID、対象テーブルへの挿入権限を持つアカウントを使用します。SQL クライアントをテーブルの所有者として接続し、次を作成します。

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

通常のアプリケーションアカウントには **normal** 接続ロールを使用します。このタスクでは `sysdba` は必要ありません。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. EMQX ダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Oracle Database** を選択し、コネクター名を `docs_oracle` に設定します。
3. 接続設定を行います。

   | フィールド | このタスクで使用する値 |
   | --- | --- |
   | Server Host | Oracle リスナーエンドポイント。ローカルの例は `127.0.0.1:1521` |
   | Database Name / Oracle Database SID | 使用するデータベースの値。`XE` と決めつけないでください |
   | Username / Password | 対象テーブルにアクセス権限を持つアカウント |
   | Role | `normal` |

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テストの失敗をトラブルシューティングする](connector.md#troubleshoot-a-failed-connection-test) の手順に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** に移動し、ルール ID に `docs_oracle_send` を指定します。
2. 次のルール SQL を入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Oracle Database** を選択して新しいアクション（Sink）を作成します。名前を `docs_oracle_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** に以下の INSERT を設定します。対象スキーマではペイロードに `NCLOB` を使用します。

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

5. Sink を作成してルールを保存します。ルールの Action Outputs に Sink が表示されている必要があります。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

MQTT クライアントのマシンから次を実行します。`MQTT_HOST` にアクセス可能なブローカーのアドレスを設定し、必要に応じてリスナーの認証や TLS のオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-oracle-001 -t t/1 -m '{"sample_id":"docs-oracle-001","msg":"hello Oracle Database"}'
```

Oracle SQL クライアントで次を実行します。

```sql
SELECT sender, topic, payload FROM t_mqtt_msgs WHERE sender = 'docs-oracle-001';
```

NCLOB ペイロードに `docs-oracle-001` が含まれることを確認します。

テストを繰り返すときは異なるサンプルマーカーやテスト値を使用し、以前の結果を新しい書き込みと誤認しないようにしてください。EMQX のルールと Sink の統計は障害箇所の特定に役立ちますが、完了は対象システムでの結果によって確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストし、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いていること、ルールが有効であること、トピックフィルターとネームスペースにこのクライアントが含まれることを確認します。 |
| ルールはマッチするが書き込みに失敗する | Sink のエラーを調べ、選択した SQL フィールドとテンプレート変数、対象オブジェクト名、フィールド型、およびアカウントの権限を比較します。 |
| 書き込みは成功するがクエリ結果が空である | データベース、テーブル、バケット、インデックス、クエリの時間範囲、読み取り権限、およびサンプルマーカーを確認します。インデックス付きシステムの場合は、関連するインデックス作成やリフレッシュの完了を待ちます。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。テストルールが不要になったら無効化します。Sink を削除する前に保留中のリクエストと配信結果を確認し、他のアクションや Source が使用していない場合に限りコネクターを削除します。対象システムのレコードやオブジェクトは、このテスト用に作成され、不要になった場合に限り削除してください。ルールを削除しても対象システムに書き込み済みのデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

このテンプレートは MQTT ペイロードを `NCLOB` に格納し、EMQX のミリ秒単位のタイムスタンプを Oracle の時刻に変換します。環境のデータベース識別子と認証情報を使用してください。古いローカルの例にある `XE`、`system`、`oracle` は共通のデフォルト値ではありません。

確認応答の境界、リトライ、重複、バッファ、およびフォールバック動作については、[配信と障害処理](delivery.md) を参照してください。サンプルの成功を配信保証と見なさず、計測した要件に基づいて本番設定を選択してください。

<a id="record-client-events"></a>

### クライアントイベントを記録する

このオプションの構成では、別のルールと Sink を使用します。同じデータベースにイベント用テーブルを作成した後、コネクターを再利用します。

```sql
CREATE TABLE t_emqx_client_events (
  clientid VARCHAR2(255),
  event VARCHAR2(255),
  created_at TIMESTAMP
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
INSERT INTO t_emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  TO_TIMESTAMP('1970-01-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS') + NUMTODSINTERVAL(${timestamp}/1000, 'SECOND')
)
```

イベントルールを保存した後、テスト用 MQTT クライアントを接続して切断します。イベントテーブルにクエリを実行し、そのクライアント ID と新しいイベントのタイムスタンプを照合します。

```sql
SELECT * FROM t_emqx_client_events WHERE clientid = 'docs-oracle-001';
```

対応する `client.connected` イベントと `client.disconnected` イベントが見つかることを確認します。古いクライアント ID を再利用すると、過去のイベントも返される可能性があります。現在のイベントトピック名ではスラッシュが使用されます。互換性のため、従来のアンダースコアを使用したエイリアスも引き続きサポートされます。
