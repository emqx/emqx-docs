---
description: "MQTTメッセージをTDengineテーブルに書き込む方法。"
---

# MQTTデータをTDengineに送信する

MQTTメッセージをTDengineテーブルに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウントがあること。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）が可能であること。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限があること。CLIの例はポート`1883`のプレーンテキストローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存の宛先にテストデータを追加する権限があること。データベースオブジェクトは管理者アカウントで作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

EMQXからHTTPエンドポイントにアクセス可能なTDengineデプロイメントを使用します。`CREATE DATABASE mqtt;`で`mqtt`データベースを作成し、`USE mqtt;`で選択します。セルフホスト環境では`taos`コマンドで、TDengine Cloudの場合は**Explorer**で実行してください。

![TDengine Cloud Explorerでmqttデータベースを作成・選択](./assets/tdengine_cloud_create_db.jpg)

次にテーブルを作成します。

```sql
CREATE TABLE t_mqtt_msg (
    ts timestamp,
    msgid NCHAR(64),
    mqtt_topic NCHAR(255),
    qos TINYINT,
    payload BINARY(1024),
    arrived timestamp
  );
```

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで、**Integration -> Connectors -> Create** に移動します。
2. **TDengine**を選択し、コネクター名を`docs_tdengine`とします。
3. 接続設定を構成します。

   :::: tabs

   ::: tab セルフホストTDengine

   | 項目 | このタスクの値 |
   | --- | --- |
   | Server Host | TDengine HTTPエンドポイント。ローカル例：`http://127.0.0.1:6041` |
   | Database Name | `mqtt` |
   | Username / Password | セルフホストTDengineの認証情報 |
   | Token | ユーザー名／パスワード認証の場合は空欄 |

   :::

   ::: tab TDengine Cloud

   TDengine Cloudコンソールでインスタンスを選択し、**Programming** → **REST API**を開きます。接続URLとトークンをコピーします。

   | 項目 | 値 |
   | --- | --- |
   | Server Host | コンソールの`TDENGINE_CLOUD_URL` |
   | Database Name | `mqtt` |
   | Username / Password | 両方空欄のまま |
   | Token | コンソールの`TDENGINE_CLOUD_TOKEN` |

   :::

   ::::

4. **Test Connectivity**をクリックします。テストに失敗した場合は[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら、**Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

TDengineへのHTTPS接続では、EMQX 6.3.3以降で**Enable TLS**を有効にするとアウトバウンドTLSを設定できます。サーバー証明書の検証はデフォルトで有効です。プライベートCAを使用している場合は発行元CAを指定してください。[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)もご参照ください。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_tdengine_send`とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *,
     now_timestamp('millisecond')  as ts
   FROM
     "t/#"
   ```

3. **Add Action**をクリックし、**TDengine**を選択して新しいアクション（シンク）を作成します。名前を`docs_tdengine_sink`とし、先ほど作成したコネクターを選択します。
4. **SQL Template**に以下のINSERT文を設定します。既存テンプレートを再利用する場合はEMQXバージョン固有のSQL制限を確認してください。

   ```sql
   INSERT INTO t_mqtt_msg(ts, msgid, mqtt_topic, qos, payload, arrived)
       VALUES (${ts}, '${id}', '${topic}', ${qos}, '${payload}', ${timestamp})
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

### SQLテンプレートの互換性

EMQX 6.3.1以降、シンク作成時にSQLテンプレートを解析し、SQLコンテキストに応じてプレースホルダー値をエスケープし、サポートされていない構文を拒否します。テンプレートは単一のTDengine `INSERT`文である必要があります。複数テーブルの`VALUES`挿入や`USING ... TAGS`句をサポートします。ターゲットテーブル名はプレースホルダーを含む裸名またはバッククォート付き名が可能で、例：`test_${clientid}`。EMQXは完全なターゲット名を1つの引用識別子としてレンダリングします。SQLコメント、`FILE`入力、追加文はサポートされません。

EMQX 6.3.0では文字列プレースホルダーをSQL文字列リテラル内に置く必要がありましたが、6.3.1以降は完全な値としても文字列リテラル内でも使用可能です。

この検証により、以前のバージョンで受け入れられたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントマシンから以下を実行します。`MQTT_HOST`をブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-tdengine-001 -t t/1 -m '{"sample_id":"docs-tdengine-001","msg":"hello TDengine"}'
```

`taos`またはTDengine Cloudの**Explorer**で`mqtt`データベースを選択し、以下のクエリを実行します。

```sql
SELECT * FROM t_mqtt_msg WHERE mqtt_topic = 't/1';
```

`payload`に`docs-tdengine-001`が含まれ、テストのタイムスタンプが確認できるはずです。

テストを繰り返す際は異なるサンプルマーカーやテスト値を使用し、古い結果と新しい書き込みを混同しないようにしてください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | チェックポイント |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効であるか、トピックフィルターとネームスペースがこのクライアントを含むか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有のチェック | `mqtt`データベース、タイムスタンプの挙動、パスワード認証またはクラウドトークンの設定を確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースが使用していなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成し不要になった場合のみ削除してください。ルールを削除しても既存の宛先データは削除されません。

## オプションと挙動

このタスクはセルフホストのTDengineエンドポイントをユーザー名とパスワードで使用します。TDengine Cloudの場合はクラウドURLとトークンを使用し、ユーザー名とパスワードは空欄にします。データベース名はシンクテンプレートと一致させてください。主なタイムスタンプが行を区別するため、テーブル設計時に衝突に注意してください。

ルールでテンプレートが使用するフィールドを省略可能な場合は、**Undefined Vars as Null**（`undefined_vars_as_null`）を有効にすると、欠損値をSQLの`NULL`として扱います。デフォルト無効の場合、欠損値は文字列`undefined`として書き込まれることがあります。有効化前に対象カラムが`NULL`を許容するか確認してください。

### SQLテンプレートへのフィールドインポート

1. **SQL Template**の下にある**Batch Setting**をクリックし、CSVテンプレートをダウンロードします。
2. **Field**と**Value**に定数またはプレースホルダーを記入します。文字列値の場合は**Char Value**を`TRUE`または`1`に設定し、EMQXがSQLクォートを追加するようにします。その他の値は`FALSE`または`0`を使用します。最大2048行まで入力可能です。任意の**Remarks**列はインポート時に無視されます。
3. ファイルをアップロードし、**Import**をクリックして生成されたSQL（宛先テーブル名を含む）を確認します。

アック境界、リトライ、重複、バッファ、フォールバックの挙動については[配信と障害処理](delivery.md)をご覧ください。成功例を配信保証とせず、実測要件に基づく本番構成を選択してください。

### クライアントイベントの記録

このオプションは別のルールとシンクを使用します。同じデータベースにイベントテーブルを作成し、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
    ts timestamp,
    clientid VARCHAR(255),
    event VARCHAR(255)
  );
```

以下のルールSQLを使用します。

```sql
SELECT
      *,
      now_timestamp('millisecond')  as ts
    FROM
      "$events/client/connected", "$events/client/disconnected"
```

シンクのSQLテンプレートは以下の通りです。

```sql
INSERT INTO emqx_client_events(ts, clientid, event) VALUES (
      ${ts},
      '${clientid}',
      '${event}'
    )
```

イベントルールを保存後、テスト用MQTTクライアントを接続・切断します。イベントテーブルをクエリし、クライアントIDと新しいイベントのタイムスタンプを照合してください。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-tdengine-001';
```

対応する`client.connected`および`client.disconnected`イベントが見つかるはずです。古いクライアントIDを再利用すると過去のイベントも返されることがあります。現在のイベントトピック名はスラッシュ区切りですが、互換性のため古いアンダースコア区切りの別名もサポートされています。
