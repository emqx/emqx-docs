---
description: "MQTT メッセージを mqtt.emqx_messages テーブルに書き込みます。"
---

# MQTT データを Apache Doris に送信する

MQTT メッセージを `mqtt.emqx_messages` テーブルに書き込みます。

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

ローカルのテスト環境を構築する場合は、[Apache Doris Docker Compose クイックスタート](https://doris.apache.org/docs/dev/getting-started/quick-start/#quick-deployment-with-docker)に従ってください。[MySQL クライアント](https://doris.apache.org/docs/dev/getting-started/quick-start/#run-your-first-query)で Frontend に接続し、以下の SQL を実行します。

アクセス可能な MySQL 互換エンドポイントを持つ Apache Doris 環境を使用します。テスト用のデータベースとテーブルを作成できる認証情報で、MySQL クライアントを Frontend に接続します。本番環境では、コネクターに必要なテーブル権限を付与した別のアカウントを使用してください。

```sql
CREATE DATABASE mqtt;
USE mqtt;
CREATE TABLE emqx_messages (
  clientid VARCHAR(255),
  topic STRING,
  payload STRING,
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
```

上記のレプリケーション設定は、レプリカが 1 つのテスト用テーブルを対象としています。本番クラスターに適したレプリケーションポリシーを選択してください。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. EMQX ダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Doris** を選択し、コネクター名を `docs_apache_doris` に設定します。
3. 接続設定を行います。

   | フィールド | このタスクで使用する値 |
   | --- | --- |
   | Server Host | Doris Frontend の MySQL エンドポイント（例：`127.0.0.1:9030`） |
   | Database Name | `mqtt` |
   | Username / Password | このテーブル用に用意した Doris アカウント |

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テストの失敗をトラブルシューティングする](connector.md#troubleshoot-a-failed-connection-test)の手順に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** に移動し、ルール ID に `docs_apache_doris_send` を指定します。
2. 次のルール SQL を入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Apache Doris** を選択して新しいアクション（Sink）を作成します。名前を `docs_apache_doris_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** に以下の INSERT 文を設定します。最初のテストでは **Batch Size** を `1` に設定します。**Undefined Vars as Null** は、欠落している値の保存方法に影響するため、意図した動作に合わせて設定してください。

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES(
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

5. Sink を作成してルールを保存します。ルールの Action Outputs に Sink が表示されている必要があります。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="sql-template-compatibility"></a>

### SQL テンプレートの互換性

EMQX 6.3.1 以降、バッチモードが有効な場合、EMQX は Sink の作成時に SQL テンプレートを解析し、テキストおよびバイナリのプレースホルダー値を Doris 互換の構文でエスケープし、未対応のテンプレートを拒否します。テンプレートは、1 行分の値を指定した単一の Apache Doris の `INSERT INTO ... VALUES` 文である必要があります。プレースホルダーは値全体として、また通常の文字列リテラルや raw 文字列リテラル内で使用できます。SQL コメント、動的識別子、複数行の値の指定、`INSERT SELECT`、行エイリアス、および `ON DUPLICATE KEY UPDATE` はサポートされません。

この検証により、以前のバージョンで許可されていたテンプレートが拒否されることがあります。互換性のないテンプレートはアップグレード前に修正してください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

MQTT クライアントのマシンから次を実行します。`MQTT_HOST` にアクセス可能なブローカーのアドレスを設定し、必要に応じてリスナーの認証や TLS のオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-apache-doris-001 -t t/1 -m '{"sample_id":"docs-apache-doris-001","msg":"hello Apache Doris"}'
```

Doris に接続した MySQL クライアントで次を実行します。

```sql
SELECT clientid, topic, payload FROM mqtt.emqx_messages WHERE clientid = 'docs-apache-doris-001';
```

テストを繰り返すときは異なるサンプルマーカーやテスト値を使用し、以前の結果を新しい書き込みと誤認しないようにしてください。EMQX のルールと Sink の統計は障害箇所の特定に役立ちますが、完了は対象システムでの結果によって確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストした後、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを対象としていることを確認します。 |
| ルールがマッチするが書き込みが失敗する | Sink のエラーを確認し、SQL で選択したフィールドとテンプレート変数、対象オブジェクト名、フィールド型、アカウント権限を照合します。 |
| 対象システム固有の確認 | Doris コネクターとデータベース `mqtt` を選択し、使用中の EMQX バージョンが INSERT テンプレートをサポートすることを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。テストルールが不要になったら無効化します。Sink を削除する前に保留中のリクエストと配信結果を確認し、他のアクションや Source が使用していない場合に限りコネクターを削除します。対象システムのレコードやオブジェクトは、このテスト用に作成され、不要になった場合に限り削除してください。ルールを削除しても対象システムに書き込み済みのデータは削除されません。

<a id="options-and-behavior"></a>

## 設定オプションと動作

確認応答の境界、リトライ、重複、バッファ、およびフォールバック動作については、[配信と障害処理](delivery.md) を参照してください。サンプルの成功を配信保証と見なさず、計測した要件に基づいて本番設定を選択してください。

<a id="record-client-events"></a>

### クライアントイベントを記録する

このオプションの手順では別のルールと Sink を使用します。同じデータベースにイベントテーブルを作成して、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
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
  FROM_UNIXTIME(${timestamp}/1000)
)
```

イベントルールを保存した後、テスト用 MQTT クライアントを接続し、切断します。イベントテーブルをクエリし、該当するクライアント ID と新しいイベントのタイムスタンプを照合します。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-apache-doris-001';
```

対応する `client.connected` および `client.disconnected` イベントを確認できます。以前使用したクライアント ID を再利用すると、過去のイベントも返される場合があります。現在のイベントトピック名ではスラッシュを使用しています。互換性のため、以前のアンダースコア付きのエイリアスも引き続きサポートされています。

<a id="tune-the-connector-and-sink"></a>

### コネクターと Sink のチューニング

コネクターの **Advanced Settings** で接続プールサイズ、起動タイムアウト、ヘルスチェック間隔を調整します。接続プールサイズは EMQX ノードごとに適用されます。[接続プールのサイズ設定](connector.md#size-a-connection-pool)を参照してください。

Sink ではバッファプールサイズ、ワーカーごとのキュー容量、リクエスト TTL、バッチサイズ、クエリモード、インフライトウィンドウを調整します。バッチサイズが `1` の場合、レコードは個別に送信されます。バッチ処理を有効にする前に、このページの SQL テンプレートの互換性を確認してください。非同期モードでは、パブリッシュ後に対象テーブルを確認して配信を検証します。
