---
description: "MQTT メッセージを TDengine のテーブルに書き込みます。"
---

# MQTT データを TDengine に送信する

MQTT メッセージを TDengine のテーブルに書き込みます。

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

EMQX から HTTP エンドポイントにアクセスできる TDengine 環境を使用します。`CREATE DATABASE mqtt;` と `USE mqtt;` でデータベース `mqtt` を作成し、選択します。セルフホスト環境では `taos` で、TDengine Cloud インスタンスでは **Explorer** でこれらの文を実行します。

![TDengine Cloud Explorer で mqtt データベースを作成して選択する](./assets/tdengine_cloud_create_db.jpg)

続いて、テーブルを作成します。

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

<a id="create-the-connector"></a>

## コネクターを作成する

1. EMQX ダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **TDengine** を選択し、コネクター名を `docs_tdengine` に設定します。
3. 接続設定を行います。

   :::: tabs

   ::: tab セルフホスト型 TDengine

   | フィールド | このタスクで使用する値 |
   | --- | --- |
   | Server Host | TDengine HTTP エンドポイント（ローカルの例：`http://127.0.0.1:6041`） |
   | Database Name | `mqtt` |
   | Username / Password | セルフホスト型 TDengine の認証情報 |
   | Token | ユーザー名とパスワードを使用する場合は空欄 |

   :::

   ::: tab TDengine Cloud

   TDengine Cloud コンソールでインスタンスを選択し、**Programming** → **REST API** を開きます。接続 URL とトークンをコピーします。

   | フィールド | 値 |
   | --- | --- |
   | Server Host | コンソールの `TDENGINE_CLOUD_URL` |
   | Database Name | `mqtt` |
   | Username / Password | 両方とも空欄 |
   | Token | コンソールの `TDENGINE_CLOUD_TOKEN` |

   :::

   ::::

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テストの失敗をトラブルシューティングする](connector.md#troubleshoot-a-failed-connection-test)の手順に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

TDengine への HTTPS 接続では、EMQX 6.3.3 以降 **Enable TLS** でアウトバウンド TLS を設定できます。サーバー証明書の検証はデフォルトで有効です。エンドポイントでプライベート CA を使用する場合は、発行元 CA の証明書を指定します。[外部リソースへのアクセス用 TLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** に移動し、ルール ID に `docs_tdengine_send` を指定します。
2. 次のルール SQL を入力します。

   ```sql
   SELECT
     *,
     now_timestamp('millisecond')  as ts
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**TDengine** を選択して新しいアクション（Sink）を作成します。名前を `docs_tdengine_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** に以下の INSERT 文を設定します。既存のテンプレートを再利用する前に、EMQX のバージョン固有の SQL の制限事項を確認してください。

   ```sql
   INSERT INTO t_mqtt_msg(ts, msgid, mqtt_topic, qos, payload, arrived)
       VALUES (${ts}, '${id}', '${topic}', ${qos}, '${payload}', ${timestamp})
   ```

5. Sink を作成してルールを保存します。ルールの Action Outputs に Sink が表示されている必要があります。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="sql-template-compatibility"></a>

### SQL テンプレートの互換性

EMQX 6.3.1 以降、EMQX は Sink の作成時に SQL テンプレートを解析し、SQL のコンテキストに応じてプレースホルダーの値をエスケープし、未対応の構文を拒否します。テンプレートは単一の TDengine の `INSERT` 文である必要があります。複数のテーブルへの `VALUES` による挿入や `USING ... TAGS` 句に対応しています。引用符なし、またはバッククォートで囲まれた対象テーブル名には、`test_${clientid}` のようにプレースホルダーを含めることができます。EMQX は対象名全体を、引用符付きの単一の識別子として生成します。SQL コメント、`FILE` 入力、追加の SQL 文はサポートされません。

EMQX 6.3.0 では、文字列のプレースホルダーを SQL の文字列リテラル内に記述してください。6.3.1 以降は、値全体として、または文字列リテラル内でプレースホルダーを使用できます。

この検証により、以前のバージョンで許可されていたテンプレートが拒否されることがあります。互換性のないテンプレートはアップグレード前に修正してください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

MQTT クライアントのマシンから次を実行します。`MQTT_HOST` にアクセス可能なブローカーのアドレスを設定し、必要に応じてリスナーの認証や TLS のオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-tdengine-001 -t t/1 -m '{"sample_id":"docs-tdengine-001","msg":"hello TDengine"}'
```

`taos` または TDengine Cloud の **Explorer** でデータベース `mqtt` を選択して以下のクエリを実行します。

```sql
SELECT * FROM t_mqtt_msg WHERE mqtt_topic = 't/1';
```

`payload` に `docs-tdengine-001` が含まれ、このテストのタイムスタンプがあることを確認します。

テストを繰り返すときは異なるサンプルマーカーやテスト値を使用し、以前の結果を新しい書き込みと誤認しないようにしてください。EMQX のルールと Sink の統計は障害箇所の特定に役立ちますが、完了は対象システムでの結果によって確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストした後、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを対象としていることを確認します。 |
| ルールがマッチするが書き込みが失敗する | Sink のエラーを確認し、SQL で選択したフィールドとテンプレート変数、対象オブジェクト名、フィールド型、アカウント権限を照合します。 |
| 対象システム固有の確認 | データベース `mqtt`、タイムスタンプの動作、パスワード認証とクラウドトークンのどちらを設定したかを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。テストルールが不要になったら無効化します。Sink を削除する前に保留中のリクエストと配信結果を確認し、他のアクションや Source が使用していない場合に限りコネクターを削除します。対象システムのレコードやオブジェクトは、このテスト用に作成され、不要になった場合に限り削除してください。ルールを削除しても対象システムに書き込み済みのデータは削除されません。

<a id="options-and-behavior"></a>

## 設定オプションと動作

このタスクではユーザー名とパスワードを使用してセルフホスト型 TDengine のエンドポイントに接続します。TDengine Cloud ではクラウド URL と Token を使用し、ユーザー名とパスワードを空欄にします。データベース名を Sink テンプレートと一致させてください。主キーとなるタイムスタンプで行が区別されるため、テーブルの設計時にはタイムスタンプの衝突を考慮します。

テンプレートが使用するフィールドがルールの出力から欠落する可能性がある場合は、**Undefined Vars as Null**（`undefined_vars_as_null`）を有効にして、欠落値に SQL の `NULL` を使用できます。デフォルトの無効設定では、欠落値が文字列 `undefined` として書き込まれることがあります。この設定を有効にする前に、対象カラムが `NULL` を許容することを確認してください。

<a id="import-fields-into-the-sql-template"></a>

### SQL テンプレートにフィールドをインポートする

1. **SQL Template** の下にある **Batch Setting** をクリックして CSV テンプレートをダウンロードします。
2. **Field** と **Value** に定数またはプレースホルダーを入力します。文字列値の場合は、**Char Value** に `TRUE` または `1` を設定すると EMQX が SQL の引用符を追加します。それ以外の値には `FALSE` または `0` を使用します。データ行は最大 2048 行まで指定できます。オプションの **Remarks** カラムはインポート時にスキップされます。
3. ファイルをアップロードして **Import** をクリックし、対象テーブル名を含む生成された SQL を確認します。

確認応答の境界、リトライ、重複、バッファ、およびフォールバック動作については、[配信と障害処理](delivery.md) を参照してください。サンプルの成功を配信保証と見なさず、計測した要件に基づいて本番設定を選択してください。

<a id="record-client-events"></a>

### クライアントイベントを記録する

このオプションの手順では別のルールと Sink を使用します。同じデータベースにイベントテーブルを作成して、コネクターを再利用します。

```sql
CREATE TABLE emqx_client_events (
    ts timestamp,
    clientid VARCHAR(255),
    event VARCHAR(255)
  );
```

次のルール SQL を使用します。

```sql
SELECT
      *,
      now_timestamp('millisecond')  as ts
    FROM
      "$events/client/connected", "$events/client/disconnected"
```

次の Sink SQL テンプレートを使用します。

```sql
INSERT INTO emqx_client_events(ts, clientid, event) VALUES (
      ${ts},
      '${clientid}',
      '${event}'
    )
```

イベントルールを保存した後、テスト用 MQTT クライアントを接続し、切断します。イベントテーブルをクエリし、該当するクライアント ID と新しいイベントのタイムスタンプを照合します。

```sql
SELECT * FROM emqx_client_events WHERE clientid = 'docs-tdengine-001';
```

対応する `client.connected` および `client.disconnected` イベントを確認できます。以前使用したクライアント ID を再利用すると、過去のイベントも返される場合があります。現在のイベントトピック名ではスラッシュを使用しています。互換性のため、以前のアンダースコア付きのエイリアスも引き続きサポートされています。
