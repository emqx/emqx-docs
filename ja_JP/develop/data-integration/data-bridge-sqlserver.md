---
description: "ODBC対応のEMQXデプロイメントを使用して、MQTTペイロードをSQL Serverに書き込みます。"
---

# MQTTデータをMicrosoft SQL Serverに送信する

ODBC対応のEMQXデプロイメントを使用して、MQTTペイロードをSQL Serverに書き込みます。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

対象はEMQX Enterprise 6.3.1です。メッセージ書き込み、クライアントイベント、および以下のUnicodeバリアントはFreeTDS 1.3.17とSQL Server 2022 CU15で検証済みです。テストはARM64ネイティブのEMQXとx86 SQL Serverコンテナのエミュレーション下で行いました。これらの例を検証していますが、Microsoftはそのエミュレーション環境での本番データベース展開をサポートしていません。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有しない限り別のコンテナには届きません。
- MQTTX CLIなどのMQTTクライアントと、以下のトピックにパブリッシュする権限。CLI例はポート`1883`の平文ローカルリスナーを使用しています。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限。データベースオブジェクトは管理者権限で作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

SQL Serverのデプロイメントと、テストテーブルにアクセスできるデータベースユーザーを用意します。Microsoft ODBC Driver 18またはFreeTDSを**すべてのEMQXノードのEMQXランタイム内にインストール**してください。コンテナ展開の場合はイメージ内にも含めます。ドライバーは`odbcinst.ini`の大文字小文字を区別する名前`ms-sql`で登録するか、一貫して使用する任意の名前を使ってください。EMQXイメージにはMicrosoft ODBC Driver 18は含まれていません。ドライバーのライセンスと[Microsoftのインストール手順](https://learn.microsoft.com/en-us/sql/connect/odbc/linux-mac/installing-the-microsoft-odbc-driver-for-sql-server)を確認してください。

MicrosoftがサポートするSQL Serverホストを選択してください。LinuxコンテナはIntelまたはAMDのx86-64 Linuxホストが必要です。[MicrosoftはRosetta、QEMU、その他のエミュレーション環境をサポートしていません](https://learn.microsoft.com/en-us/sql/linux/sql-server-linux-docker-container-deployment)。EMQXクライアントドライバーはEMQXプロセスのアーキテクチャに合わせる必要があり、データベースサーバーのアーキテクチャとは異なる場合があります。

公式EMQX 6.3.1コンテナを拡張する場合、まずベースイメージを確認してください。ハードニングされたDebianランタイムで、パッケージマネージャーや`root`ユーザーエントリがありません。ODBCドライバーと依存関係を提供する互換ビルドステージを使用するか、サポートされているパッケージ展開と共にドライバーをインストールしてください。古い`USER root` / `apt-get`を使ったDockerfileはそのまま適用できません。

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

1. EMQXダッシュボードで、**Integration -> Connectors -> Create** に移動します。
2. **Microsoft SQL Server**を選択し、コネクター名を`docs_sqlserver`にします。
3. 接続設定を構成します。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Server Host | SQL Serverのホスト名と明示的なポート（名前付きインスタンスも含む） |
   | Database Name | `dbo.t_mqtt_msg`を含むデータベース名 |
   | Username / Password | SQL Serverのアプリケーションアカウント |
   | SQL Server Driver Name | インストール済みドライバー登録名`ms-sql` |

4. **Test Connectivity**をクリックします。テストが失敗した場合は[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら**Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**になっていることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_sqlserver_send`にします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action**をクリックし、**Microsoft SQL Server**を選択して新しいアクション（シンク）を作成します。名前は`docs_sqlserver_sink`とし、上記で作成したコネクターを選択します。
4. **SQL Template**に以下のINSERT文を設定します。この例は通常のテキストパスを使用しています。スキーマやルールを異なる表現に適応する前にUnicode処理のリファレンスを参照してください。

   ```sql
   INSERT INTO dbo.t_mqtt_msg(msgid, topic, qos, payload)
   VALUES (${id}, ${topic}, ${qos}, ${payload})
   ```

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

### SQLテンプレートの互換性

EMQX 6.3.1以降、EMQXはシンク作成時にSQLテンプレートを解析し、SQLコンテキストに基づいてプレースホルダー値をエスケープし、サポートされていない構文を拒否します。テンプレートは、1行のMicrosoft SQL Serverの`INSERT INTO ... VALUES`文でなければなりません。プレースホルダーは値の位置および文字列リテラル内でサポートされます。SQLコメント、追加文、複数行の設定、識別子内のプレースホルダーはサポートされません。

この検証により、以前のバージョンで受け入れられたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントマシンから以下を実行します。`MQTT_HOST`をブローカーのアクセス可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-sqlserver-001 -t t/1 -m '{"sample_id":"docs-sqlserver-001","msg":"hello Microsoft SQL Server"}'
```

設定済みデータベースに接続した`sqlcmd`で以下を実行します。

```sql
SELECT topic, payload FROM dbo.t_mqtt_msg WHERE topic = 't/1';
GO
```

`docs-sqlserver-001`を含む正確なペイロードを見つけてください。

テストを繰り返す場合は異なるサンプルマーカーやテスト値を使用し、古い結果と混同しないようにしてください。EMQXのルールとシンクの統計情報は障害箇所の特定に役立ちますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | 確認すべき事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含むか確認してください。 |
| ルールはマッチするが書き込みに失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールド型、アカウント権限を比較してください。 |
| 宛先固有の確認 | すべてのノードのEMQXランタイム内にODBCドライバーがインストールされているか、`ms-sql`が大文字小文字を区別する登録名と一致しているか確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースが使用していなければコネクターを削除します。宛先のレコードやオブジェクトはテスト用に作成され、不要になった場合のみ削除してください。ルールを削除しても、既に書き込まれた宛先データは削除されません。

## オプションと動作

名前付きSQL Serverインスタンスの場合、**Server Host**に明示的なポートを指定してください。FreeTDSを使用する場合は、EMQXランタイムアーキテクチャ用のunixODBCとFreeTDS ODBCドライバーをインストールします。`odbcinst.ini`の`[ms-sql]`セクションで`Driver`をインストール済みの`libtdsodbc.so`のパスに設定します。ディストリビューションが別のセットアップライブラリを提供する場合は`Setup`にそのライブラリを設定してください。セクション名は大文字小文字を区別し、コネクター設定と一致させる必要があります。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とみなさず、計測した要件に基づいて本番構成を選択してください。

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

このシンクSQLテンプレートを使用します。

```sql
insert into dbo.t_mqtt_events(clientid, event_type, event_time) values ( ${clientid}, ${event}, DATEADD(MS, ${ms_shift}, DATEADD(S, ${s_shift}, '19700101 00:00:00:000') ) )
```

イベントルールを保存後、テスト用MQTTクライアントを接続・切断します。イベントテーブルをクエリし、クライアントIDと新しいイベントタイムスタンプを照合します。

```sql
SELECT * FROM dbo.t_mqtt_events WHERE clientid = 'docs-sqlserver-001';
```

対応する`client.connected`および`client.disconnected`イベントが見つかるはずです。古いクライアントIDを再利用すると過去のイベントも返されます。現在のイベントトピック名はスラッシュ区切りですが、互換性のために旧式のアンダースコア別名もサポートされています。

### Unicodeペイロードの保存

CJK文字や絵文字の場合、`NVARCHAR`カラムを使用し、ルール内でMQTTペイロードをUTF-16リトルエンディアンバイトに変換します。この別例はメインルールの`t/#`フィルター外のトピックを使用します。

同じデータベースに以下を作成します。

```sql
CREATE TABLE dbo.t_mqtt_unicode (
  id int IDENTITY PRIMARY KEY,
  payload NVARCHAR(100)
);
GO
```

別のルールを作成し、このSQLを使用して既存コネクターで新しいSQL Serverシンクをアタッチします。

```sql
SELECT sqlserver_bin2hexstr(str_utf16_le(payload)) AS payload
FROM "docs/sqlserver/unicode"
```

このシンクテンプレートを使用します。16進値のプレースホルダーは引用符で囲まず、SQL Serverがバイナリデータとして受け取れるようにします。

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

`payload`が`温度🌡️`であり、`utf16_hex`が`296EA65E3CD821DF0FFE`であることを確認してください。端末で文字が表示できない場合でも16進チェックは有用です。より長いアプリケーションペイロードにはカラムと変換長を同時に増やしてください。完了後、このバリアントのルールとシンクを削除してください。
