---
description: "各 MQTT メッセージを emqx_data.t_mqtt_msg に書き込み、保存されたペイロードを確認します。"
---

# MQTT データを AlloyDB に送信する

各 MQTT メッセージを `emqx_data.t_mqtt_msg` に書き込み、保存されたペイロードを確認します。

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

新しい環境を構築する場合は、[Google Cloud AlloyDB クイックスタート](https://cloud.google.com/alloydb/docs/quickstart/create-and-connect)に従ってインスタンスをプロビジョニングし、アクセス可能なネットワークから接続してください。データベースアカウントはプロビジョニング時に作成するか、後から Google Cloud コンソール、`gcloud` CLI、または SQL を使用して作成します。

稼働中の AlloyDB 環境を使用します。データベース `emqx_data` と、このデータベースへのアクセス権限がある SQL ユーザー `emqx_user` を作成します。データベース管理者として以下のテーブルを作成してください。コネクターのアカウントにはテーブルへの書き込み権限が必要です。PostgreSQL 互換の SQL クライアントを `emqx_data` に接続します。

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

## コネクターを作成する

1. EMQX ダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **AlloyDB** を選択し、コネクター名を `docs_alloydb` に設定します。
3. 接続設定を行います。

   | フィールド | このタスクで使用する値 |
   | --- | --- |
   | Server Host | AlloyDB の SQL エンドポイント |
   | Database Name | `emqx_data` |
   | Username / Password | `emqx_user` とそのパスワード |
   | TLS | サービスの暗号化および CA 要件に合わせます |

   コネクター名は英数字で始めてください。英数字、ハイフン、アンダースコアを使用できます。TLS を有効にする場合は、[アウトバウンド TLS の設定](connector.md#configure-outbound-tls)に従って証明書検証を設定します。必要に応じて **Advanced Settings** で接続プールサイズ、アイドルタイムアウト、リクエストタイムアウトを調整してください。

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テストの失敗をトラブルシューティングする](connector.md#troubleshoot-a-failed-connection-test)の手順に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** に移動し、ルール ID に `docs_alloydb_send` を指定します。
2. 次のルール SQL を入力します。

   ```sql
   SELECT
   *
   FROM
   "t/#"
   ```

3. **Add Action** をクリックし、**AlloyDB** を選択して新しいアクション（Sink）を作成します。名前を `docs_alloydb_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** に次の INSERT 文を設定します。このコネクターはプリペアドステートメントを使用するため、プレースホルダーを引用符で囲まないでください。末尾にセミコロンを追加しないでください。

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

5. Sink を作成してルールを保存します。ルールの Action Outputs に Sink が表示されている必要があります。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

MQTT クライアントのマシンから次を実行します。`MQTT_HOST` にアクセス可能なブローカーのアドレスを設定し、必要に応じてリスナーの認証や TLS のオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-alloydb-001 -t t/1 -m '{"sample_id":"docs-alloydb-001","msg":"hello AlloyDB"}'
```

データベースクライアントで次を実行します。

```sql
SELECT topic, payload, arrived FROM t_mqtt_msg WHERE topic = 't/1' ORDER BY arrived DESC;
```

ペイロードに `docs-alloydb-001` が含まれる行を探します。生成されたメッセージ ID やタイムスタンプではなく、ペイロードを比較してください。

テストを繰り返すときは異なるサンプルマーカーやテスト値を使用し、以前の結果を新しい書き込みと誤認しないようにしてください。EMQX のルールと Sink の統計は障害箇所の特定に役立ちますが、完了は対象システムでの結果によって確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストした後、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを対象としていることを確認します。 |
| ルールがマッチするが書き込みが失敗する | Sink のエラーを確認し、SQL で選択したフィールドとテンプレート変数、対象オブジェクト名、フィールド型、アカウント権限を照合します。 |
| 書き込みは成功するがクエリ結果が空である | データベース、テーブル、バケット、インデックス、クエリの時間範囲、読み取り権限、サンプルマーカーを確認します。インデックスを使用するシステムでは、インデックスの更新が反映されるまで待機します。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。テストルールが不要になったら無効化します。Sink を削除する前に保留中のリクエストと配信結果を確認し、他のアクションや Source が使用していない場合に限りコネクターを削除します。対象システムのレコードやオブジェクトは、このテスト用に作成され、不要になった場合に限り削除してください。ルールを削除しても対象システムに書き込み済みのデータは削除されません。

<a id="options-and-behavior"></a>

## 設定オプションと動作

確認応答の境界、リトライ、重複、バッファ、およびフォールバック動作については、[配信と障害処理](delivery.md) を参照してください。サンプルの成功を配信保証と見なさず、計測した要件に基づいて本番設定を選択してください。

SQL テンプレートを変更して行の更新や削除を行う場合は、アプリケーションアカウントに対応する権限を付与してください。

<a id="record-client-events"></a>

### クライアントイベントを記録する

このオプションの手順では別のルールと Sink を使用します。同じデータベースにイベントテーブルを作成して、コネクターを再利用します。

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

イベントルールを保存した後、テスト用 MQTT クライアントを接続し、切断します。イベントテーブルをクエリし、該当するクライアント ID と新しいイベントのタイムスタンプを照合します。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-alloydb-001';
```

対応する `client.connected` および `client.disconnected` イベントを確認できます。以前使用したクライアント ID を再利用すると、過去のイベントも返される場合があります。現在のイベントトピック名ではスラッシュを使用しています。互換性のため、以前のアンダースコア付きのエイリアスも引き続きサポートされています。
