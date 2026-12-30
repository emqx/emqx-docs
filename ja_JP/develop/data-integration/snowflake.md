---
description: "MQTTフィールドをSnowflakeテーブルにマッピングします。資格情報とリソースの設定前に、ステージングされたCSVアップロードまたはSnowpipe Streaming APIを選択してください。"
---

# MQTTメッセージをSnowflakeに保存する

MQTTフィールドを[Snowflake](https://docs.snowflake.com/en/user-guide/intro-key-concepts)テーブルにマッピングします。資格情報とリソースの設定前に、ステージングされたCSVアップロードまたはSnowpipe Streaming APIを選択してください。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウントが必要です。
- Snowflakeアカウント、専用のインジェストリソースを作成する管理者、およびインジェスト用のアイデンティティを準備してください。テスト用の別の宛先とアクセス権のある資格情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、資格情報を指定してください。

## Snowflakeの準備

まずアップロードモードを選択し、そのモードに必要なドライバーとSnowflakeリソースを準備します。

### アップロードモードの選択

**モードはEMQXとSnowflake環境の両方の設定方法を決定するため、最初に選択してください。**

EMQXはSnowflakeへのデータ送信に以下の2つのモードをサポートしています。

| モード       | 説明                                                  | ODBC必要性 |
| ---------- | ------------------------------------------------------------ | ------------- |
| Aggregated | EMQXはMQTTメッセージをローカルファイルにバッファし、それをSnowflakeのステージにアップロードします。`COPY INTO`文で設定されたパイプが自動的にステージされたファイルをターゲットテーブルにロードします。詳細は[Snowflake Snowpipeドキュメント](https://docs.snowflake.com/en/user-guide/data-load-snowpipe-intro)を参照してください。 | 必須           |
| Streaming | Snowpipe Streaming HTTPS APIを通じて行単位で送信します。 | 不要 |

### Aggregatedモード用Snowflake ODBCドライバーの初期化

Aggregatedアップロード用のみこの節を実施してください。アップロードを行うすべてのEMQXノードにSnowflake ODBCドライバーをインストールし、EMQXサービスユーザーが読めるDSNを設定します。Streamingモードはこの節をスキップしてください。

詳細は公式の[ODBCドライバー](https://docs.snowflake.com/en/developer-guide/odbc/odbc)ページと[ライセンス契約](https://sfc-repo.snowflakecomputing.com/odbc/Snowflake_ODBC_Driver_License_Agreement.pdf)を参照してください。

#### LinuxでのSnowflake ODBCドライバー初期化

EMQXはDebian系（Ubuntuなど）向けにSnowflake ODBCドライバーの迅速なデプロイ用に設計された[インストールスクリプト](https://github.com/emqx/emqx/blob/master/scripts/install-snowflake-driver.sh)を提供しています。

**注意**

このスクリプトはテスト用であり、本番環境でのODBCドライバー設定方法の推奨ではありません。公式の[Linux向けインストール手順](https://docs.snowflake.com/en/developer-guide/odbc/odbc-linux)を参照してください。

**インストールスクリプトの実行**

`scripts/install-snowflake-driver.sh`スクリプトをローカルマシンにコピーし、`chmod a+x`で実行権限を付与してから`sudo`で実行します。

```bash
chmod a+x scripts/install-snowflake-driver.sh
sudo ./scripts/install-snowflake-driver.sh
```

スクリプトは現在の作業ディレクトリにSnowflake ODBCの`.deb`インストールパッケージ（例：`snowflake-odbc-3.4.1.x86_64.deb`）を自動ダウンロードし、ドライバーをインストール、以下のシステム設定ファイルを更新します。

- `/etc/odbc.ini`：Snowflakeデータソース設定を追加
- `/etc/odbcinst.ini`：Snowflakeドライバーのパスを登録

**設定例**

`/etc/odbc.ini`の設定を確認するには以下を実行してください。

```
emqx@emqx-0:~$ cat /etc/odbc.ini

[snowflake]
Description=SnowflakeDB
Driver=SnowflakeDSIIDriver
Locale=en-US
PORT=443
SSL=on

[ODBC Data Sources]
snowflake = SnowflakeDSIIDriver
```

`/etc/odbcinst.ini`の設定を確認するには以下を実行してください。

```
emqx@emqx-0:~$ cat /etc/odbcinst.ini

[SnowflakeDSIIDriver]
APILevel=1
ConnectFunctions=YYY
Description=Snowflake DSII
Driver=/usr/lib/snowflake/odbc/lib/libSnowflake.so
DriverODBCVer=03.52
SQLLevel=1
UsageCount=1
```

#### macOSでのSnowflake ODBCドライバー初期化

macOSでSnowflake ODBCドライバーをインストール・設定する手順は以下の通りです。

1. unixODBCをインストールします（例）：

   ```
   brew install unixodbc
   ```

2. [iODBCをダウンロードしてインストール](https://github.com/openlink/iODBC/releases/download/v3.52.16/iODBC-SDK-3.52.16-macOS11.dmg)します。

3. [Snowflake ODBCドライバーをダウンロードしてインストール](https://sfc-repo.snowflakecomputing.com/odbc/macuniversal/3.3.2/snowflake_odbc_mac_64universal-3.3.2.dmg)します。

4. 詳細なインストール・設定手順は[macOS向けODBCドライバーのインストールと設定](https://docs.snowflake.com/en/developer-guide/odbc/odbc-mac)を参照してください。

5. インストール後、以下の設定ファイルを更新します。

   - Snowflake ODBCドライバーの権限と設定を更新：

     ```bash
     chown $(id -u):$(id -g) /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     echo 'ODBCInstLib=libiodbcinst.dylib' >> /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     ```

   - ODBC接続を設定するために`~/.odbc.ini`ファイルを作成または更新：

     ```
     ; これらのエントリをEMQXサービスユーザーの.odbc.iniに統合し、既存のDSNは保持してください。
     [ODBC]
     Trace=no
     TraceFile=

     [ODBC Drivers]
     Snowflake = Installed

     [ODBC Data Sources]
     snowflake = Snowflake

     [Snowflake]
     Driver = /opt/snowflake/snowflakeodbc/lib/universal/libSnowflake.dylib
     ```

### ユーザーアカウントとSnowflakeリソースの作成

アップロードモードにかかわらず、Snowflake環境の設定（ユーザーアカウント、データベース、関連リソースの作成）が必要です。以下の資格情報は後でEMQXのコネクターとSinkの設定に使用します。

| 項目                   | 値                                               | 説明                                                        |
| ---------------------- | ------------------------------------------------ | ------------------------------------------------------------ |
| Data Source Name (DSN) | `snowflake`（aggregatedのみ）                     | `/etc/odbc.ini`に設定されたODBC DSN。aggregatedアップロード用。 |
| Username               | `snowpipeuser`                                    | Snowflake接続認証に使用するユーザー。適切な権限が必要。       |
| Password               | ODBCで使用する場合は別管理の資格情報              | キーペア認証の場合は任意。                                    |
| Database Name          | `testdatabase`                                    | 対象テーブルがあるSnowflakeデータベース。                     |
| Schema                 | `public`                                          | データベース内のスキーマ。テーブルとパイプが含まれる。         |
| Stage (aggregated)     | `emqx`                                            | データをインジェスト前に保持するSnowflakeステージ。            |
| Pipe (aggregated)      | `emqx`                                            | ステージからテーブルへデータをロードするパイプ。               |
| Pipe (streaming)       | `emqxstreaming`                                   | Snowpipe Streaming API経由でデータをインジェストするためのパイプ。 |
| Private Key            | PEM全体の内容または`file://<path to snowflake_rsa_key.private.pem>` | API認証用JWT署名に使うRSA秘密鍵。名前空間内のストリーミングコネクターやaggregated Sinkで使用。 |

#### Pipe API用RSAキーペアの生成

aggregatedコネクターはODBCアップロードの認証にパスワードまたはキーペアを使えます。SinkはSnowpipe APIリクエスト用にパイプユーザーのRSA秘密鍵が必要です。StreamingはコネクターでRSA鍵を使用します。エンドツーエンドで使うためにキーペアを準備してください。

専用のインジェストユーザーとロールを使い、鍵はEMQXサービスユーザーのみが読めるようにし、各ノードで同じパスに配置してください。暗号化鍵を使う場合は**Private Key Password**を設定します。

**キーペア認証を使う場合**

RSAキーペア認証を使う場合（例：`streaming`モード）、以下のコマンドで鍵を生成・設定します。

```bash
# 秘密鍵の生成
openssl genrsa 2048 | openssl pkcs8 -topk8 -inform PEM -out snowflake_rsa_key.private.pem -nocrypt

# 公開鍵の生成
openssl rsa -in snowflake_rsa_key.private.pem -pubout -out snowflake_rsa_key.public.pem
```

EMQXがキーペア認証を使う場合（aggregated、streaming両モード対応）：

- EMQXは秘密鍵でJWTに署名し、安全で検証可能なIDトークンとして使用します。
- Snowflakeは公開鍵でトークンの署名を検証します。

詳細は[キーペア認証とキーペアローテーション](https://docs.snowflake.com/en/user-guide/key-pair-auth)を参照してください。

#### SQLでSnowflakeリソースをセットアップ

以下のSQLは専用のテストデータベースでのみ実行してください。既存オブジェクトは置き換えられませんので、スキーマを確認してから続行してください。RSAキーペア生成後、`aggregated`または`streaming`のいずれかのインジェスト用に必要なSnowflakeオブジェクトをSQLで作成します。

内容：

- データベースとテーブルの作成
- ステージとパイプの作成（`aggregated`用）
- ストリーミングパイプの作成（`streaming`用）
- ユーザーとロールの作成および権限付与

1. SnowflakeコンソールでSQLワークシートを開き、以下のSQLを実行してデータベース、テーブル、ステージ、パイプを作成します。

   ```sql
   USE ROLE accountadmin;

   -- データ格納用データベースの作成（存在しない場合）
   CREATE DATABASE IF NOT EXISTS testdatabase;

   -- MQTTデータ受け取り用テーブルの作成
   CREATE TABLE IF NOT EXISTS testdatabase.public.emqx (
       clientid STRING,
       topic STRING,
       payload STRING,
       publish_received_at TIMESTAMP_LTZ
   );

   -- ファイルアップロード用Snowflakeステージの作成（aggregatedモードのみ）
   CREATE STAGE IF NOT EXISTS testdatabase.public.emqx
   FILE_FORMAT = (TYPE = CSV PARSE_HEADER = TRUE FIELD_OPTIONALLY_ENCLOSED_BY = '"')
   COPY_OPTIONS = (ON_ERROR = CONTINUE PURGE = TRUE);

   -- ステージからコピーするaggregatedモード用パイプの作成
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqx AS
   COPY INTO testdatabase.public.emqx
   FROM @testdatabase.public.emqx
   MATCH_BY_COLUMN_NAME = CASE_INSENSITIVE;

   -- ストリーミングモード用パイプの作成（直接インジェスト）
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqxstreaming AS
   COPY INTO testdatabase.public.emqx (
       clientid,
       topic,
       payload,
       publish_received_at
   )
   FROM (
       SELECT
           $1:clientid::STRING,
           $1:topic::STRING,
           $1:payload::STRING,
           $1:publish_received_at::TIMESTAMP_LTZ
       FROM TABLE(DATA_SOURCE(TYPE => 'STREAMING'))
   );

   ```

   - パイプ内の`COPY INTO`により、Snowflakeはステージまたはストリームされたデータを自動的にテーブルにロードします。
   - ストリーミングパイプの`$1:field`構文は、EMQX経由でインジェストされたJSONペイロードからフィールドを抽出します。

2. EMQX認証用に専用ユーザー（例：`snowpipeuser`）を作成し、RSA公開鍵をバインドします。

   ```sql
   -- ユーザーアカウントの作成
   CREATE USER IF NOT EXISTS snowpipeuser
       TYPE = SERVICE;

   -- RSA公開鍵のユーザーへの設定
   ALTER USER snowpipeuser SET RSA_PUBLIC_KEY = '
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_1>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_2>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_3>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_4>
   ';
   ```

   **PEMファイルの`-----BEGIN PUBLIC KEY-----`と`-----END PUBLIC KEY-----`の行は削除し、残りの内容は改行を保持して含めてください。**

   この鍵はSnowflakeユーザーにアップロードされ、Snowflake内に保存されます。

3. ユーザーに必要なロールを作成し、権限を付与します。

   ```sql
   CREATE ROLE IF NOT EXISTS snowpipe;

   -- データベースとスキーマの使用権限付与
   GRANT USAGE ON DATABASE testdatabase TO ROLE snowpipe;
   GRANT USAGE ON SCHEMA testdatabase.public TO ROLE snowpipe;
   GRANT INSERT, SELECT ON testdatabase.public.emqx TO ROLE snowpipe;

   -- aggregatedモード用にステージとパイプへのアクセス権限付与
   GRANT READ, WRITE ON STAGE testdatabase.public.emqx TO ROLE snowpipe;
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqx TO ROLE snowpipe;

   -- streamingモード用にストリーミングパイプへの権限付与
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqxstreaming TO ROLE snowpipe;

   -- ユーザーにロールを割り当て、デフォルトに設定
   GRANT ROLE snowpipe TO USER snowpipeuser;
   ALTER USER snowpipeuser SET DEFAULT_ROLE = snowpipe;
   ```

## Aggregatedモード用Snowflakeコネクターの作成

aggregatedアップロードモードをSnowflake Sinkで使用する場合、Snowflake環境との接続を確立するためにODBC（DSN経由）を使うSnowflakeコネクターを作成する必要があります。

1. ダッシュボードの**Integration** -> **Connector**ページに移動します。

2. 右上の**Create**ボタンをクリックします。

3. コネクタータイプで**Snowflake**を選択し、次へ進みます。

4. コネクター名を入力します。英数字の組み合わせで、ここでは`my-snowflake`と入力します。

5. 接続情報を入力します。

   - **Server Host**：SnowflakeのエンドポイントURL。通常`<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com`形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>`はSnowflakeインスタンス固有のサブドメインに置き換えてください。

   - **Account**：Snowflake組織IDとアカウント名をダッシュ（`-`）で区切って入力します。Snowflakeコンソールで確認可能です。

   - **Data Source Name (DSN)**：ODBCドライバー設定時に`.odbc.ini`で設定した`snowflake`を入力します。

   - **Username**：前節で設定した`snowpipeuser`を入力します。

   - **Password**：ODBCのユーザー名/パスワード認証でSnowflakeに接続するためのパスワードです。任意入力です。
     - 管理されたODBC資格情報のパスワードをここに入力するか、
     - `/etc/odbc.ini`に設定するか、
     - キーペア認証を使う場合は空欄にしてください。

     **認証にはパスワードか秘密鍵のいずれか一方を使い、両方は使いません。どちらも設定しない場合は`/etc/odbc.ini`に適切な資格情報が設定されていることを確認してください。**

   - **Private Key Path**：ODBC経由でSnowflake認証に使うRSA秘密鍵の絶対ファイルパス。クラスター内すべてのノードで同じパスである必要があります。例：`/etc/emqx/certs/snowflake_rsa_key.private.pem`

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した鍵は空欄にします。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートしていません。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力します。
     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス
     - **Proxy Port**：プロキシサーバーのポート番号

6. Snowflake HTTPSエンドポイントのTLSを有効にします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。StreamingモードはHTTPS通信のためTLS必須です。

7. 詳細設定（任意）：[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeへの接続テストが可能です。

9. **Create**をクリックします。作成成功ダイアログで**Back to Connector List**をクリックし、コネクターの状態が**Connected**であることを確認してください。

## Snowflake Streamingコネクターの作成

StreamingアップロードモードをSnowflake Sinkで使う場合、HTTPSとSnowpipe Streaming REST APIを使うSnowflake Streamingコネクターを作成します。

1. ダッシュボードの**Integration** -> **Connector**ページに移動します。

2. 右上の**Create**ボタンをクリックします。

3. コネクタータイプで**Snowflake Streaming**を選択し、次へ進みます。

4. コネクター名を入力します。英数字の組み合わせで、ここでは`my-snowflake-streaming`と入力します。

5. 接続情報を入力します。

   - **Server Host**：SnowflakeのエンドポイントURL。通常`<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com`形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>`はSnowflakeインスタンス固有のサブドメインに置き換えてください。

   - **Account**：Snowflake組織IDとアカウント名をダッシュ（`-`）で区切って入力します。Snowflakeコンソールで確認可能です。

   - **Pipe User**：対象パイプを操作する権限を持つSnowflakeユーザー名（例：`snowpipeuser`）。`OPERATE`と`MONITOR`権限が必要です。

   - **Private Key Path**：EMQXがSnowflake API認証用JWTに署名するためのRSA秘密鍵。名前空間内のコネクター設定ではPEM形式の秘密鍵全文を貼り付けます。グローバル設定では`file://`参照（例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`）も使用可能です。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した鍵は空欄にします。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートしていません。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力します。
     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス
     - **Proxy Port**：プロキシサーバーのポート番号

6. Snowflake HTTPSエンドポイントのTLSを有効にします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。StreamingモードはHTTPS通信のためTLS必須です。

7. 詳細設定（任意）：[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeへの接続テストが可能です。

9. **Create**をクリックします。作成成功ダイアログで**Back to Connector List**をクリックし、コネクターの状態が**Connected**であることを確認してください。

## Snowflake Sink付きルールの作成

### SQLを定義したルールの作成

1. ダッシュボードの**Integration** -> **Rules**ページに移動します。

2. 右上の**Create**ボタンをクリックします。

3. ルールIDに`my_rule`を入力し、SQLエディターに以下のルールSQLを入力します。

   ```sql
   SELECT
     clientid,
     unix_ts_to_rfc3339(publish_received_at, 'millisecond') as publish_received_at,
     topic,
     payload
   FROM
       "t/#"
   ```

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使いルールを検証してください。

   **Snowflake連携では、選択したフィールドがSnowflakeのテーブル定義のカラム数と名前に正確に一致することが重要です。余分なフィールドを追加したり`*`を使って選択しないでください。**

4. Sinkを設定してルールにアクションを追加します。
   - aggregatedアップロードモードでSnowflakeに書き込む場合は[Add Snowflake Sink with Aggregated Upload Mode](#add-snowflake-sink-with-aggregated-upload-mode)を参照してください。
   - streamingアップロードモードでSnowflakeに書き込む場合は[Add Snowflake Sink with Streaming Upload Mode](#add-snowflake-sink-with-streaming-upload-mode)を参照してください。
5. アクション追加後、**Action Outputs**セクションに新しいSinkが表示されます。**Create Rule**ページの**Save**ボタンをクリックしてルール作成を完了してください。

### AggregatedアップロードモードでSnowflake Sinkを追加する

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新しいSinkを作成してルールに追加します。

3. Sink名（例：`snowflake_sink`）と簡単な説明を入力します。

4. 先に作成した`my-snowflake`コネクターを**Connectors**ドロップダウンから選択します。ドロップダウン横の作成ボタンでポップアップから新規コネクター作成も可能です。必要な設定パラメーターは[Aggregatedモード用Snowflakeコネクターの作成](#create-a-snowflake-connector-for-aggregated-mode)を参照してください。

5. Aggregatedアップロードモードの設定を行います。

   - **Database Name**：`testdatabase`を入力。EMQXデータ格納用に作成したSnowflakeデータベースです。
   - **Schema**：`public`を入力。`testdatabase`内のデータテーブルがあるスキーマです。
   - **Stage**：`emqx`を入力。Snowflakeでデータをテーブルにロードする前に保持するステージです。
   - **Pipe**：`emqx`を入力。ステージからテーブルへ自動ロードするパイプです。
   - **Pipe User**：`snowpipeuser`を入力。パイプ管理権限を持つSnowflakeユーザーです。
   - **Private Key**：パイプユーザーがSnowflakeパイプに安全にアクセスするためのRSA秘密鍵。
     - **プレーンテキスト**：PEM形式の秘密鍵全文を文字列として直接貼り付けます。名前空間内のSink設定で使用します。
     - **ファイルパス**：グローバル設定のSinkでは、`file://`プレフィックス付きの秘密鍵ファイルパスを指定します。例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`。クラスター内すべてのノードで同じパスであり、EMQXアプリケーションユーザーが読み取り可能である必要があります。[ファイルからシークレットを読み込む](../../guides/configuration/secret-from-file.md)を参照してください。
   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した鍵は空欄にします。

   - **Aggregation Upload Format**：現在は`csv`のみサポート。データはカンマ区切りCSV形式でSnowflakeにステージされます。
   - **Column Order**：ドロップダウンから列の並び順を選択します。生成されるCSVファイルは選択した列順にソートされ、未選択列はアルファベット順に並びます。
   - **Max Records**：集約をトリガーする最大レコード数。例：`1000`に設定すると1000レコード収集後にアップロードします。最大レコード数到達時にファイル集約が完了してアップロードされ、時間間隔がリセットされます。
   - **Time Interval**：集約を行う時間間隔（秒）。例：`60`に設定すると最大レコード数に達していなくても60秒ごとにアップロードされ、最大レコード数がリセットされます。
   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートしていません。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力します。
     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス
     - **Proxy Port**：プロキシサーバーのポート番号

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義可能です。プライマリSinkがメッセージ処理に失敗した場合にトリガーされます。[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

7. **詳細設定**を展開し、必要に応じて高度な設定オプションを構成します（任意）。詳細は[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSinkがSnowflakeサーバーに接続可能かテストできます。

9. **Create**をクリックしてSink作成を完了します。作成成功後、ルール作成画面に戻り、新しいSinkがルールアクションに追加されます。

### StreamingアップロードモードでSnowflake Sinkを追加する

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake Streaming`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新しいSinkを作成してルールに追加します。

3. Sink名（例：`snowflake_sink_streaming`）と簡単な説明を入力します。

4. 先に作成した`my-snowflake-streaming`コネクターをコネクタードロップダウンから選択します。ドロップダウン横の作成ボタンでポップアップから新規コネクター作成も可能です。必要な設定パラメーターは[Snowflake Streamingコネクターの作成](#create-a-snowflake-streaming-connector)を参照してください。

5. Streamingアップロードモードの設定を行います。

   - **Database Name**：`testdatabase`を入力。EMQXデータ格納用に作成したSnowflakeデータベースです。
   - **Schema**：`public`を入力。`testdatabase`内のデータテーブルがあるスキーマです。
   - **Pipe**：`emqxstreaming`を入力。SQL文で作成したSnowflake Streamingパイプの名前で、Snowflakeで定義した名前と完全に一致する必要があります。
   - **HTTP Pipelining**：応答を待たずに送信可能な最大HTTPリクエスト数。デフォルトは`100`です。
   - **Connect Timeout**：Snowflakeへの接続確立のタイムアウト時間（秒）。デフォルトは`15`秒です。
   - **Connection Pool Size**：このSinkがSnowflakeに対して維持可能な同時接続数の最大値。デフォルトは`8`です。
   - **Max Inactive**：アイドル状態の接続が閉じられるまでの最大時間（秒）。デフォルトは`10`秒です。

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義可能です。プライマリSinkがメッセージ処理に失敗した場合にトリガーされます。[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

7. **詳細設定**を展開し、必要に応じて高度な設定オプションを構成します（任意）。詳細は[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSinkがSnowflakeサーバーに接続可能かテストできます。

9. **Create**をクリックしてSink作成を完了します。作成成功後、ルール作成画面に戻り、新しいSinkがルールアクションに追加されます。

## 配信の検証

MQTTクライアントマシンで以下をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"snowflake-001","temperature":25.6}'
```

aggregatedアップロードの場合、**Time Interval**または**Max Records**がトリガーされアップロードされ、パイプがファイルをロードするまで待ちます。その後Snowflakeで以下をクエリします。

```sql
SELECT clientid, topic, payload, publish_received_at
FROM testdatabase.public.emqx
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

ペイロードに`snowflake-001`が含まれていることを確認してください。ステージされたファイルは中間チェックポイントであり、パイプがテーブルにロードしたことの証明ではありません。アップロード成功後に行が存在しない場合はパイプのロードエラーやカラム型を確認してください。`ON_ERROR = CONTINUE`は無効な行をスキップするため、拒否された行の詳細と成功した行の両方を確認してください。

## 詳細設定

両Snowflake Sinkは以下のAction `resource_opts`のデフォルトを使用します。Sinkの**詳細設定**で調整可能です。

| 設定項目 | デフォルト | 意味 |
| --- | --- | --- |
| `worker_pool_size` | `16` | バッファワーカーの数。 |
| `request_ttl` | `45s` | バッファされたリクエストの最大有効期間。 |
| `health_check_interval` | `15s` | ヘルスチェック間隔。 |
| `health_check_interval_jitter` | `0ms` | ヘルスチェック間隔に加えるランダム遅延の上限。 |
| `health_check_timeout` | `60s` | ヘルスチェックのタイムアウト。 |
| `max_buffer_bytes` | `256MB` | ワーカーごとの最大バッファバイト数。 |
| `query_mode` | `async` | `sync`はアクション結果を待つ。`async`は非同期で処理を送信。 |
| `batch_size` | `100` | アクションバッチの最大レコード数。`1`にすると個別送信。 |
| `batch_time` | `10ms` | アクションバッチが満たされるまでの最大待機時間。 |
| `inflight_window` | `100` | 非同期モードでワーカーごとに応答待ち可能な最大同時リクエスト数。 |

aggregatedモードではファイル集約設定がEMQXがアップロード用ファイルを確定するタイミングを別途決定します。aggregatedコネクターはODBCヘルスチェック用に独自の`resource_opts.health_check_timeout`も使用します。[バッチ処理](delivery.md#batching)および[バッファと有効期限設定](delivery.md#buffers-and-expiry)を参照してください。

## レコードが届かない場合

ルールのマッチカウンターと失敗カウンター、アクションのステータスとエラー詳細を確認してください。ルールがマッチしない場合はMQTTトピックがSQLフィルターと異なる可能性があります。マッチはするが配信されない場合は宛先名、資格情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDをパブリッシュしSnowflakeで確認してください。Connectedステータスだけでは配信を証明しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとこのテストでのみ使ったコネクターを削除してください。共有の宛先や資格情報は他のアプリケーションで使われている可能性があるため削除しないでください。検証後はローカルテストコンテナを停止してください。クラウドリソースは削除するまで料金が発生し続けます。

## 配信と障害時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTパブリッシュ成功は宛先受理やアプリケーションによる消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をこれらの境界で考慮してください。
