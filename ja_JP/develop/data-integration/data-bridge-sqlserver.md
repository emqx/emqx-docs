---
description: "ODBC を利用できる EMQX デプロイメントを使用し、MQTT ペイロードを SQL Server に書き込みます。"
---

# MQTT データを Microsoft SQL Server に送信する

ODBC を利用できる EMQX デプロイメントを使用し、MQTT ペイロードを SQL Server に書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして送信先で確認します。

EMQX Enterprise 6.3.1 が対象です。メッセージの書き込み、クライアントイベント、以下の Unicode の例は FreeTDS 1.3.17 と SQL Server 2022 CU15 で検証済みです。テストではネイティブ ARM64 の EMQX とエミュレーション環境上の x86 SQL Server コンテナを使用しました。これらの例の動作は確認済みですが、Microsoft はそのようなエミュレーション環境でのデータベースの本番運用をサポートしていません。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から送信先へのネットワークアクセスが可能で、ポート、認証、TLSの要件を満たしていること。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有する場合に限られます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックにパブリッシュする権限。CLIの例ではポート `1883` の平文ローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

SQL Server のデプロイメントと、テスト用テーブルへのアクセス権を持つデータベースユーザーを用意します。Microsoft ODBC Driver 18 または FreeTDS を **各ノードの EMQX 実行環境内**にインストールします。コンテナデプロイメントの場合はイメージ内にインストールしてください。`odbcinst.ini` に大文字と小文字を区別する名前 `ms-sql` でドライバーを登録するか、任意の名前を一貫して使用します。EMQX イメージには Microsoft ODBC Driver 18 が含まれていません。ドライバーのライセンスと [Microsoft のインストール手順](https://learn.microsoft.com/en-us/sql/connect/odbc/linux-mac/installing-the-microsoft-odbc-driver-for-sql-server)を確認してください。

Microsoft がサポートしている SQL Server ホストを選択してください。Linux コンテナには Intel または AMD x86-64 Linux ホストが必要であり、[Microsoft は Rosetta、QEMU などのエミュレーション環境をサポートしていません](https://learn.microsoft.com/en-us/sql/linux/sql-server-linux-docker-container-deployment)。EMQX のクライアントドライバーは EMQX プロセスのアーキテクチャに適合する必要があります。データベースサーバーのアーキテクチャとは異なる場合があります。

公式の EMQX 6.3.1 コンテナを拡張する場合は、まずベースイメージを確認してください。セキュリティを強化した Debian の実行環境にはパッケージマネージャーや `root` ユーザーのエントリーがありません。互換性のあるビルドステージを使用して ODBC ドライバーと依存関係を用意するか、サポートされるパッケージデプロイメントとともにドライバーをインストールします。従来の `USER root` / `apt-get` を使用する Dockerfile はそのまま適用できません。

テスト用データベースに接続した SQL Server クライアントで、メッセージ用テーブルを作成します。

```sql
CREATE TABLE dbo.t_mqtt_msg (id int PRIMARY KEY IDENTITY(1000000001,1) NOT NULL,
                             msgid   VARCHAR(64) NULL,
                             topic   VARCHAR(100) NULL,
                             qos     tinyint NOT NULL DEFAULT 0,
                             payload VARCHAR(100) NULL,
                             arrived DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP);
GO
```

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Microsoft SQL Server** を選択し、コネクター名を `docs_sqlserver` に設定します。
3. 接続設定を入力します。

   | フィールド | この手順での値 |
   | --- | --- |
   | Server Host | SQL Server のホスト名と明示的なポート (名前付きインスタンスも含む) |
   | Database Name | `dbo.t_mqtt_msg` を含むデータベース |
   | Username / Password | SQL Server のアプリケーションアカウント |
   | SQL Server Driver Name | インストールしたドライバーの登録名と一致する `ms-sql` |

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テストが失敗した場合のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルール ID を `docs_sqlserver_send` に設定します。
2. 次のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Microsoft SQL Server** を選択して新しいアクション (Sink) を作成します。名前を `docs_sqlserver_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** に以下の INSERT 文を設定します。この例では通常のテキストを使用します。異なる形式に合わせてスキーマとルールを変更する前に、Unicode の処理に関するリファレンスを確認してください。

   ```sql
   INSERT INTO dbo.t_mqtt_msg(msgid, topic, qos, payload)
   VALUES (${id}, ${topic}, ${qos}, ${payload})
   ```

5. Sinkを作成し、ルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認してください。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="sql-template-compatibility"></a>

### SQL テンプレートの互換性

EMQX 6.3.1 以降、EMQX は Sink の作成時に SQL テンプレートを解析し、SQL のコンテキストに応じてプレースホルダーの値をエスケープし、サポートされていない構文を拒否します。テンプレートは、1 行分の値が設定された単一の Microsoft SQL Server `INSERT INTO ... VALUES` 文である必要があります。プレースホルダーは値の位置と文字列リテラル内で使用できます。SQL コメント、追加の文、複数行分の値、識別子でのプレースホルダーはサポートされません。

この検証によって、以前のバージョンで受け入れられていたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントが稼働するマシンから次のコマンドを実行します。`MQTT_HOST` にアクセス可能なブローカーアドレスを設定し、必要に応じてリスナーの認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-001 -t t/1 -m '{"sample_id":"docs-sqlserver-001","msg":"hello Microsoft SQL Server"}'
```

設定したデータベースに接続した `sqlcmd` で以下を実行します。

```sql
SELECT topic, payload FROM dbo.t_mqtt_msg WHERE topic = 't/1';
GO
```

`docs-sqlserver-001` を含む正確なペイロードを探します。

テストを繰り返す場合は、新しい書き込みを以前の結果と取り違えないように異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとSinkの統計は障害箇所の特定に役立ちますが、完了の確認は送信先の結果に基づいて行います。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを含むことを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラーを確認し、SQLで選択したフィールドをテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限と照合します。 |
| 送信先固有の確認事項 | ODBC ドライバーがすべてのノードの EMQX 実行環境にインストールされ、`ms-sql` が大文字と小文字を区別する登録名に一致していることを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。不要になったテストルールを無効化します。Sinkを削除する前に処理待ちリクエストと配信結果を確認し、他のアクションまたはSourceが使用していない場合に限りコネクターを削除してください。送信先のレコードやオブジェクトは、このテストで作成したもので、不要になった場合にのみ削除します。ルールを削除しても、送信先に既に書き込まれたデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

SQL Server の名前付きインスタンスの場合、**Server Host** にポートを明示します。FreeTDS の場合は、EMQX 実行環境のアーキテクチャに対応する unixODBC と FreeTDS ODBC ドライバーをインストールします。`odbcinst.ini` の `[ms-sql]` セクションで、`Driver` をインストール済みの `libtdsodbc.so` のパスに設定します。ディストリビューションが別個のセットアップライブラリを提供する場合は、`Setup` をそのライブラリに設定します。セクション名は大文字と小文字を区別し、コネクターの設定と一致する必要があります。

アックの境界、再試行、重複、バッファー、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。サンプル手順が成功したからといって配信が保証されるわけではありません。本番環境の設定は測定した要件に基づいて選択してください。

<a id="record-client-events"></a>

### クライアントイベントの記録

このオプションでは、別のルールと Sink を使用します。同じデータベースにイベント用テーブルを作成し、コネクターを再利用します。

```sql
CREATE TABLE dbo.t_mqtt_events (id int PRIMARY KEY IDENTITY(1000000001,1) NOT NULL,
                                clientid VARCHAR(255) NULL,
                                event_type VARCHAR(255) NULL,
                                event_time DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP);
GO
```

次のルール SQL を使用します。

```sql
SELECT
  *,
  floor(timestamp / 1000) as s_shift,
  timestamp mod 1000 as ms_shift
FROM
  "$events/client/connected", "$events/client/disconnected"
```

次の Sink SQL テンプレートを使用します。

```sql
insert into dbo.t_mqtt_events(clientid, event_type, event_time) values ( ${clientid}, ${event}, DATEADD(MS, ${ms_shift}, DATEADD(S, ${s_shift}, '19700101 00:00:00:000') ) )
```

イベントルールを保存した後、テスト用 MQTT クライアントを接続して切断します。イベント用テーブルをクエリし、クライアント ID と新しいイベントのタイムスタンプを照合します。

```sql
SELECT * FROM dbo.t_mqtt_events WHERE clientid = 'docs-sqlserver-001';
```

対応する `client.connected` イベントと `client.disconnected` イベントが確認できるはずです。以前のクライアント ID を再利用すると、過去のイベントも返されることがあります。現在のイベントトピック名にはスラッシュを使用します。互換性のため、従来のアンダースコアを使用した別名も引き続きサポートされています。

<a id="store-unicode-payloads"></a>

### Unicode ペイロードを保存する

CJK 文字や絵文字の場合は、`NVARCHAR` 列を使用し、ルール内で MQTT ペイロードを UTF-16 リトルエンディアンのバイト列に変換します。この別の例では、メインルールの `t/#` フィルターに含まれないトピックを使用します。

同じデータベースに以下を作成します。

```sql
CREATE TABLE dbo.t_mqtt_unicode (
  id int IDENTITY PRIMARY KEY,
  payload NVARCHAR(100)
);
GO
```

以下の SQL で別のルールを作成し、既存のコネクターを使用する新しい SQL Server Sink を追加します。

```sql
SELECT sqlserver_bin2hexstr(str_utf16_le(payload)) AS payload
FROM "docs/sqlserver/unicode"
```

以下の Sink テンプレートを使用します。SQL Server がバイナリデータを受信できるよう、16 進数の値のプレースホルダーは引用符で囲まないでください。

```sql
INSERT INTO dbo.t_mqtt_unicode(payload)
VALUES (CONVERT(NVARCHAR(100), ${payload}))
```

メインタスクと同じブローカー設定を使用して、MQTT クライアントマシンからパブリッシュします。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-unicode-001 \
  -t docs/sqlserver/unicode -m '温度🌡️'
```

SQL Server の最新の行をクエリします。

```sql
SELECT TOP (1) payload,
  CONVERT(VARCHAR(MAX), CONVERT(VARBINARY(MAX), payload), 2) AS utf16_hex
FROM dbo.t_mqtt_unicode
ORDER BY id DESC;
GO
```

`payload` が `温度🌡️`、`utf16_hex` が `296EA65E3CD821DF0FFE` であることを確認します。ターミナルで文字を表示できない場合でも、16 進数で確認できます。より長いアプリケーションペイロードを扱う場合は、列と変換の長さを合わせて増やしてください。完了したらこの例のルールと Sink を削除します。
