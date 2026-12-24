---
description: "ODBC対応のEMQXデプロイメントを使用して、MQTTペイロードをSQL Serverに書き込む方法。"
---

# MQTTデータをMicrosoft SQL Serverに送信する

ODBC対応のEMQXデプロイメントを使用して、MQTTペイロードをSQL Serverに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

対象はEMQX Enterprise 6.3.1です。メッセージ書き込み、クライアントイベント、および以下のUnicodeバリアントはFreeTDS 1.3.17とSQL Server 2022 CU15で検証済みです。テストはARM64ネイティブのEMQXとx86 SQL Serverコンテナのエミュレーション環境で実施しました。これらの例を検証していますが、Microsoftはそのエミュレーション環境での本番データベース展開をサポートしていません。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別コンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限。CLI例はポート`1883`の平文ローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限。データベースオブジェクトは管理者権限で作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

SQL Serverのデプロイメントと、テストテーブルへのアクセス権を持つデータベースユーザーを用意します。Microsoft ODBC Driver 18またはFreeTDSを**すべてのEMQXノードのEMQXランタイム内にインストール**してください。コンテナ展開の場合はイメージ内に含めます。ドライバーは`odbcinst.ini`の大文字小文字を区別する名前`ms-sql`で登録するか、一貫して任意の名前を使用してください。EMQXイメージにはMicrosoft ODBC Driver 18は含まれていません。ドライバーのライセンスと[Microsoftのインストール手順](https://learn.microsoft.com/en-us/sql/connect/odbc/linux-mac/installing-the-microsoft-odbc-driver-for-sql-server)を確認してください。

MicrosoftがサポートするSQL Serverホストを選択してください。LinuxコンテナはIntelまたはAMDのx86-64 Linuxホストが必要です。[MicrosoftはRosetta、QEMU、その他のエミュレーション環境をサポートしていません](https://learn.microsoft.com/en-us/sql/linux/sql-server-linux-docker-container-deployment)。EMQXクライアントドライバーはEMQXプロセスのアーキテクチャに合わせる必要があり、データベースサーバーのアーキテクチャと異なる場合があります。

公式EMQX 6.3.1コンテナを拡張する場合は、まずベースイメージを確認してください。Debianベースのハードニングされたランタイムにはパッケージマネージャーや`root`ユーザーがありません。ODBCドライバーと依存関係を供給する互換性のあるビルドステージを使用するか、サポートされるパッケージ展開とともにドライバーをインストールしてください。古い`USER root` / `apt-get`を使ったDockerfileはそのまま適用できません。

テスト用データベースに接続したSQL Serverクライアントで、メッセージテーブルを作成します。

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

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Microsoft SQL Server** を選択し、コネクター名を `docs_sqlserver` にします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Server Host | SQL Serverのホスト名と明示的なポート（名前付きインスタンスも含む） |
   | Database Name | `dbo.t_mqtt_msg`を含むデータベース名 |
   | Username / Password | SQL Serverのアプリケーションアカウント |
   | SQL Server Driver Name | インストール済みドライバー登録名 `ms-sql` |

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テスト失敗時のトラブルシュート](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら、**Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** に移動し、ルールIDを `docs_sqlserver_send` とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Microsoft SQL Server** を選択して新しいアクション（シンク）を作成します。名前は `docs_sqlserver_sink` とし、上記で作成したコネクターを選択します。
4. **SQL Template** に以下のINSERT文を設定します。この例は通常のテキストパスを使用しています。異なる表現に適応する前にUnicode処理のリファレンスを参照してください。

   ```sql
   INSERT INTO dbo.t_mqtt_msg(msgid, topic, qos, payload)
   VALUES (${id}, ${topic}, ${qos}, ${payload})
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

### SQLテンプレートの互換性

EMQX 6.3.1以降、EMQXはシンク作成時にSQLテンプレートを解析し、SQLコンテキストに基づいてプレースホルダー値をエスケープし、サポートされない構文を拒否します。テンプレートは単一のMicrosoft SQL Serverの`INSERT INTO ... VALUES`文で、1行のみ設定可能です。プレースホルダーは値の位置と文字列リテラル内でサポートされます。SQLコメント、追加の文、複数行の設定、識別子内のプレースホルダーはサポートされません。

この検証により、以前のバージョンで受け入れられたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントマシンから以下を実行します。`MQTT_HOST`はブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-001 -t t/1 -m '{"sample_id":"docs-sqlserver-001","msg":"hello Microsoft SQL Server"}'
```

設定済みデータベースに接続した`sqlcmd`で以下を実行します。

```sql
SELECT topic, payload FROM dbo.t_mqtt_msg WHERE topic = 't/1';
GO
```

`docs-sqlserver-001`を含む正確なペイロードが見つかるはずです。

テストを繰り返す場合は、古い結果と混同しないように異なるサンプルマーカーやテスト値を使用してください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効であるか、トピックフィルターとネームスペースがこのクライアントを含むか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを確認し、選択したSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有の確認 | すべてのノードのEMQXランタイム内にODBCドライバーがインストールされているか、`ms-sql`が大文字小文字を区別して登録名と一致しているか確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストと配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成し不要になった場合のみ削除してください。ルールを削除しても、以前に書き込まれた宛先データは削除されません。

## オプションと動作

名前付きSQL Serverインスタンスの場合、**Server Host**に明示的なポートを指定してください。FreeTDSを使用する場合は、EMQXランタイムアーキテクチャに対応したunixODBCとFreeTDS ODBCドライバーをインストールします。`odbcinst.ini`の`[ms-sql]`セクションで`Driver`にインストール済みの`libtdsodbc.so`のパスを設定してください。ディストリビューションが別のセットアップライブラリを提供する場合は`Setup`にそのライブラリを設定します。セクション名は大文字小文字を区別し、コネクター設定と一致させる必要があります。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、計測された要件に基づいて本番構成を選択してください。

### クライアントイベントの記録

このオプションのバリアントは別のルールとシンクを使用します。同じデータベースにイベントテーブルを作成し、コネクターを再利用します。

```sql
CREATE TABLE dbo.t_mqtt_events (id int PRIMARY KEY IDENTITY(1000000001,1) NOT NULL,
                                clientid VARCHAR(255) NULL,
                                event_type VARCHAR(255) NULL,
                                event_time DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP);
GO
```

以下のルールSQLを使用します。

```sql
SELECT
  *,
  floor(timestamp / 1000) as s_shift,
  timestamp mod 1000 as ms_shift
FROM
  "$events/client/connected", "$events/client/disconnected"
```

シンクSQLテンプレートは以下の通りです。

```sql
insert into dbo.t_mqtt_events(clientid, event_type, event_time) values ( ${clientid}, ${event}, DATEADD(MS, ${ms_shift}, DATEADD(S, ${s_shift}, '19700101 00:00:00:000') ) )
```

イベントルールを保存後、テスト用MQTTクライアントを接続・切断します。イベントテーブルをクエリし、クライアントIDと新しいイベントタイムスタンプを照合してください。

```sql
SELECT * FROM dbo.t_mqtt_events WHERE clientid = 'docs-sqlserver-001';
```

対応する`client.connected`および`client.disconnected`イベントが見つかるはずです。古いクライアントIDを再利用すると過去のイベントも返されます。現在のイベントトピック名はスラッシュ区切りで、旧形式のアンダースコア別名も互換性のためサポートされています。

### Unicodeペイロードの保存

CJK文字や絵文字の場合、`NVARCHAR`カラムを使用し、ルールでMQTTペイロードをUTF-16リトルエンディアンバイト列に変換します。この別例はメインルールの`t/#`フィルター外のトピックを使用します。

同じデータベースに以下を作成します。

```sql
CREATE TABLE dbo.t_mqtt_unicode (
  id int IDENTITY PRIMARY KEY,
  payload NVARCHAR(100)
);
GO
```

別のルールを作成し、このSQLを使用して既存コネクターに新しいSQL Serverシンクをアタッチします。

```sql
SELECT sqlserver_bin2hexstr(str_utf16_le(payload)) AS payload
FROM "docs/sqlserver/unicode"
```

シンクテンプレートは以下の通りです。16進値のプレースホルダーは引用符で囲まず、SQL Serverにバイナリデータとして渡します。

```sql
INSERT INTO dbo.t_mqtt_unicode(payload)
VALUES (CONVERT(NVARCHAR(100), ${payload}))
```

メインタスクと同じブローカー設定でMQTTクライアントマシンからパブリッシュします。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-unicode-001 \
  -t docs/sqlserver/unicode -m '温度🌡️'
```

SQL Serverで最新行をクエリします。

```sql
SELECT TOP (1) payload,
  CONVERT(VARCHAR(MAX), CONVERT(VARBINARY(MAX), payload), 2) AS utf16_hex
FROM dbo.t_mqtt_unicode
ORDER BY id DESC;
GO
```

`payload`が`温度🌡️`であり、`utf16_hex`が`296EA65E3CD821DF0FFE`であることを確認してください。端末で文字が表示できない場合は16進チェックが有用です。長いペイロードにはカラムと変換長を同時に増やしてください。完了後はこのバリアントのルールとシンクを削除してください。
