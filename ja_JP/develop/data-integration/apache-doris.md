---
description: "mqtt.emqx_messages テーブルに MQTT メッセージを書き込みます。"
---

# MQTT データを Apache Doris に送信する

MQTT メッセージを `mqtt.emqx_messages` テーブルに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存の EMQX Enterprise デプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントが必要です。
- **すべての EMQX ノード** から宛先へのネットワークアクセス（ポート、認証、TLS 要件を含む）が必要です。`127.0.0.1` は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLI などの MQTT クライアントと、以下で使用するトピックへのパブリッシュ権限。CLI の例はポート `1883` のプレーンテキストローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLS オプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限。データベースオブジェクトは管理者で作成し、コネクター用にアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ローカルテスト環境の場合は、[Apache Doris Docker Compose クイックスタート](https://doris.apache.org/docs/dev/getting-started/quick-start/#quick-deployment-with-docker) に従ってください。[MySQL クライアント](https://doris.apache.org/docs/dev/getting-started/quick-start/#run-your-first-query) で Frontend に接続し、以下の SQL を実行します。

MySQL 互換のエンドポイントにアクセス可能な Apache Doris デプロイメントを使用してください。テスト用のデータベースとテーブルを作成できる資格情報で Frontend に接続します。本番環境では、コネクターが必要とするテーブル権限を持つ別アカウントを使用してください。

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

上記のレプリケーション設定は単一レプリカのテスト用テーブル向けです。本番クラスターに適したレプリケーションポリシーを選択してください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQX ダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Doris** を選択し、コネクター名を `docs_apache_doris` とします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Server Host | Doris Frontend の MySQL エンドポイント。例: `127.0.0.1:9030` |
   | Database Name | `mqtt` |
   | Username / Password | このテーブル用にプロビジョニングされた Doris アカウント |

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テスト失敗のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test) を参照し、再試行してください。
5. テストが成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターが **Connected** 状態であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** に移動し、ルール ID を `docs_apache_doris_send` とします。
2. 以下のルール SQL を入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Apache Doris** を選択して新しいアクション（シンク）を作成します。名前を `docs_apache_doris_sink` とし、上記で作成したコネクターを選択します。
4. **SQL Template** に以下の INSERT 文を設定します。初回テストのため **Batch Size** は `1` に設定してください。**Undefined Vars as Null** は意図的に設定し、欠損値の保存方法を変更します。

   ```sql
   INSERT INTO emqx_messages(clientid, topic, payload, created_at) VALUES(
     ${clientid},
     ${topic},
     ${payload},
     FROM_UNIXTIME(${timestamp}/1000)
   )
   ```

5. シンクを作成し、ルールを保存します。シンクがルールのアクション出力に表示されることを確認してください。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

### SQL テンプレートの互換性

EMQX 6.3.1 以降、バッチモードが有効な場合、EMQX はシンク作成時に SQL テンプレートを解析し、Doris 互換の構文でテキストおよびバイナリのプレースホルダー値をエスケープし、サポートされていないテンプレートを拒否します。テンプレートは単一の Apache Doris `INSERT INTO ... VALUES` 文で、1 行のみ設定可能です。プレースホルダーは完全な値として、または通常・生文字列リテラル内でサポートされます。SQL コメント、動的識別子、複数行設定、`INSERT SELECT`、行エイリアス、`ON DUPLICATE KEY UPDATE` はサポートされません。

この検証は以前のバージョンで許容されたテンプレートを拒否する場合があります。アップグレード前に互換性のないテンプレートを修正してください。

<a id="4-publish-and-verify"></a>

## パブリッシュと確認

MQTT クライアントのマシンから以下を実行します。`MQTT_HOST` はブローカーの到達可能なアドレスに設定し、認証や TLS オプションが必要な場合は追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-apache-doris-001 -t t/1 -m '{"sample_id":"docs-apache-doris-001","msg":"hello Apache Doris"}'
```

Doris に接続した MySQL クライアントで以下を実行します。

```sql
SELECT clientid, topic, payload FROM mqtt.emqx_messages WHERE clientid = 'docs-apache-doris-001';
```

テストを繰り返す場合は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQX ではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが存在しない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストし、エンドポイント、資格情報、TLS 証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効であるか、トピックフィルターとネームスペースがこのクライアントを含むか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択した SQL フィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有の確認 | Doris コネクターを選択し、データベース `mqtt` と EMQX バージョンでサポートされる INSERT テンプレートを使用しているか確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。テスト用に作成した宛先のレコードやオブジェクトは不要になったら削除してください。ルールを削除しても、既に書き込まれた宛先データは削除されません。

## オプションと動作

アック境界、リトライ、重複、バッファ、フォールバック動作については [Delivery and failure handling](delivery.md) を参照してください。成功例を配信保証とせず、計測された要件に基づいて本番構成を選択してください。

### クライアントイベントの記録

このオプションは別のルールとシンクを使用します。同じデータベースにイベントテーブルを作成し、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
  clientid VARCHAR(255),
  event VARCHAR(255),
  created_at DATETIME
) PROPERTIES ("replication_num" = "1");
```

以下のルール SQL を使用します。

```sql
SELECT
  *
FROM
  "$events/client/connected", "$events/client/disconnected"
```

シンクの SQL テンプレートは以下です。

```sql
INSERT INTO emqx_client_events(clientid, event, created_at) VALUES (
  ${clientid},
  ${event},
  FROM_UNIXTIME(${timestamp}/1000)
)
```

イベントルールを保存後、テスト用 MQTT クライアントを接続・切断します。イベントテーブルをクエリし、クライアント ID と新しいイベントタイムスタンプを照合してください。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-apache-doris-001';
```

対応する `client.connected` と `client.disconnected` イベントが見つかるはずです。古いクライアント ID を再利用すると過去のイベントも返されます。現在のイベントトピック名はスラッシュ区切りで、旧形式のアンダースコア別名も互換性のためサポートされています。

### コネクターとシンクのチューニング

コネクターの **Advanced Settings** で接続プールサイズ、起動タイムアウト、ヘルスチェック間隔を調整できます。接続プールサイズは EMQX ノードごとです。[接続プールのサイズ設定](connector.md#size-a-connection-pool) を参照してください。

シンクではバッファプールサイズ、ワーカーごとのキュー容量、リクエスト TTL、バッチサイズ、クエリモード、インフライトウィンドウを調整可能です。バッチサイズ `1` はレコードを個別送信します。バッチングを有効にする前にこのページの SQL テンプレート互換性を確認してください。非同期モードではパブリッシュ後に宛先テーブルを確認し、配信を確かめてください。
