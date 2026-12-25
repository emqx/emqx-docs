---
description: "MQTT フィールドを Snowflake テーブルにマッピングします。認証情報とリソースを設定する前に、ステージ経由の CSV アップロードまたは Snowpipe Streaming API を選択します。"
---

# MQTT メッセージを Snowflake に保存する

MQTT フィールドを [Snowflake](https://docs.snowflake.com/en/user-guide/intro-key-concepts) テーブルにマッピングします。認証情報とリソースを設定する前に、ステージ経由の CSV アップロードまたは Snowpipe Streaming API を選択してください。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中の EMQX Enterprise と、コネクター、ルール、およびアクション（Sink）を作成できるダッシュボードアカウント。
- Snowflake アカウント、データ取り込み専用リソースを作成する管理者、データ取り込み用の ID を準備します。専用のテスト用システムとそのアクセス権限を持つ認証情報を使用してください。
- この統合が稼働するすべての EMQX ノードからの接続を許可します。コネクターの `127.0.0.1` はその EMQX ノードまたはコンテナ自身を指します。別々のコンテナでは共有ネットワークとサービス名を使用し、ホスト上のサービスにはコンテナからアクセス可能なアドレスを使用してください。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドは、そのマシンから EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。異なる場合はリスナーのアドレス、TLS 設定、認証情報を指定します。

<a id="prepare-snowflake"></a>

## Snowflake を準備する

最初にアップロードモードを選択し、そのモードに必要なドライバーと Snowflake リソースを準備します。

<a id="choose-upload-mode"></a>

### アップロードモードの選択

**モードの選択は、EMQX および Snowflake 環境の設定方法に影響するため、最初に決定してください。**

EMQX は Snowflake へのデータ送信に以下の 2 つのモードをサポートしています。

| モード | 説明 | ODBC が必要か |
| --- | --- | --- |
| 集約（Aggregated） | EMQX は MQTT メッセージをローカルファイルにバッファリングし、それを Snowflake のステージにアップロードします。`COPY INTO` 文で構成されたパイプがステージ上のファイルを対象テーブルに自動的にロードします。詳細は [Snowflake Snowpipe ドキュメント](https://docs.snowflake.com/en/user-guide/data-load-snowpipe-intro)を参照してください。 | はい |
| ストリーミング（Streaming） | Snowpipe Streaming HTTPS API で行を送信します。 | いいえ |

<a id="initialize-snowflake-odbc-driver-for-aggregated-mode"></a>

### 集約モード用 Snowflake ODBC ドライバーの初期化

このサブセクションは集約アップロードを使用する場合のみ実施してください。アップロードを行うすべての EMQX ノードに Snowflake ODBC ドライバーをインストールし、EMQX サービスユーザーが読み取れる DSN を設定します。ストリーミングモードではこのサブセクションをスキップします。

詳細は公式の[ODBCドライバー](https://docs.snowflake.com/en/developer-guide/odbc/odbc)ページおよび[ライセンス契約](https://sfc-repo.snowflakecomputing.com/odbc/Snowflake_ODBC_Driver_License_Agreement.pdf)を参照してください。

<a id="initialize-snowflake-odbc-driver-on-linux"></a>

#### LinuxでのSnowflake ODBCドライバー初期化

EMQXはDebian系（Ubuntuなど）向けにSnowflake ODBCドライバーの迅速な展開と必要なシステム設定を行う[インストールスクリプト](https://github.com/emqx/emqx/blob/master/scripts/install-snowflake-driver.sh)を提供しています。

**注**

このスクリプトはテスト用であり、本番環境でのODBCドライバー設定方法の推奨ではありません。公式の[Linux向けインストール手順](https://docs.snowflake.com/en/developer-guide/odbc/odbc-linux)を参照してください。


**インストールスクリプトの実行**

`scripts/install-snowflake-driver.sh`スクリプトをローカルにコピーし、`chmod a+x`で実行権限を付与してから、`sudo`で実行します。

```bash
chmod a+x scripts/install-snowflake-driver.sh
sudo ./scripts/install-snowflake-driver.sh
```

スクリプトはSnowflake ODBCの`.deb`インストールパッケージ（例：`snowflake-odbc-3.4.1.x86_64.deb`）をカレントディレクトリにダウンロードし、ドライバーをインストール後、以下のシステム設定ファイルを更新します。

- `/etc/odbc.ini`：Snowflakeのデータソース設定を追加
- `/etc/odbcinst.ini`：Snowflakeドライバーのパスを登録

**設定例**

`/etc/odbc.ini`の設定を確認するコマンド例：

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

`/etc/odbcinst.ini`の設定を確認するコマンド例：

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

<a id="initialize-snowflake-odbc-driver-on-macos"></a>

#### macOSでのSnowflake ODBCドライバー初期化

macOSでSnowflake ODBCドライバーをインストール・設定するには以下の手順に従います。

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
     ; Merge these entries into the EMQX service user's .odbc.ini; preserve existing DSNs.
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

<a id="create-a-user-account-and-set-up-snowflake-resources"></a>

### ユーザーアカウントの作成とSnowflakeリソースの設定

アップロードモードに関わらず、Snowflake環境を設定し、データ取り込み用のユーザーアカウント、データベース、関連リソースを準備する必要があります。以下の認証情報は後でEMQXのコネクターおよびSink設定時に使用します。

| 項目名                  | 値                                               | 説明                                                         |
| ---------------------- | ------------------------------------------------ | ------------------------------------------------------------ |
| データソース名（DSN）  | `snowflake`（集約モードのみ）                    | `/etc/odbc.ini`に設定されたODBC DSN。集約アップロード用。   |
| ユーザー名              | `snowpipeuser`                                   | Snowflake 接続認証に使用するユーザー。いずれのモードでも適切な権限が必要です。      |
| パスワード              | ODBC で使用する場合は別途管理する認証情報                                 | キーペア認証使用時は省略可能。                                |
| データベース名          | `testdatabase`                                   | 取り込み対象テーブルが存在するSnowflakeデータベース名。      |
| スキーマ                | `public`                                         | データベース内のスキーマ名。テーブルやパイプが存在する場所。  |
| ステージ（集約モード）  | `emqx`                                           | ファイルを一時保管するSnowflakeステージ名。                   |
| パイプ（集約モード）    | `emqx`                                           | ステージからテーブルにデータをロードするパイプ名。             |
| パイプ（ストリーミング）| `emqxstreaming`                                  | `DATA_SOURCE(TYPE => 'STREAMING')` を使用して作成する、Snowpipe Streaming API でデータを取り込むためのストリーミングパイプ。 |
| プライベートキー        | PEM全文または`file://<snowflake_rsa_key.private.pemのパス>` | API 認証のための JWT 署名に使用する RSA プライベートキー。EMQX 6.3.4 以降、ネームスペース内のストリーミングコネクターまたは集約 Sink には PEM 全文を使用します。 |


<a id="generate-an-rsa-key-pair-for-the-pipe-api"></a>

#### パイプ API 用の RSA キーペアを生成する

集約コネクターは **ODBC アップロード**の認証にパスワードまたはキーペアを使用できます。Sink には Snowpipe API リクエスト用にパイプユーザーの RSA プライベートキーが必要です。ストリーミングではコネクターの RSA キーを使用します。どちらのエンドツーエンドのフローでもキーペアを準備してください。

専用の取り込みユーザーとロールを使用します。キーは EMQX サービスユーザーのみが読み取れるようにし、各ノードで同じパスに配置してください。暗号化したキーの場合は **Private Key Password** を設定します。

**キーペア認証を使用する場合**

RSAキーペア認証を使用する場合（例：ストリーミングモード）、以下のコマンドでキーを生成します。

```bash
# Generate private key
openssl genrsa 2048 | openssl pkcs8 -topk8 -inform PEM -out snowflake_rsa_key.private.pem -nocrypt

# Generate public key
openssl rsa -in snowflake_rsa_key.private.pem -pubout -out snowflake_rsa_key.public.pem
```

EMQXがキーペア認証を使用する場合（集約・ストリーミング両モード対応）：

- EMQXはプライベートRSAキーでJWTに署名し、安全かつ検証可能なIDトークンとして使用します。
- Snowflakeはパブリックキーでトークンの署名を検証します。

詳細は[キーペア認証とキーペアローテーション](https://docs.snowflake.com/en/user-guide/key-pair-auth)を参照してください。

<a id="set-up-snowflake-resources-using-sql"></a>

#### SQLでSnowflakeリソースをセットアップ

以下の SQL は専用のテストデータベースでのみ実行してください。既存のオブジェクトは置き換えられないため、続行前にスキーマを確認してください。RSA キーペア生成後、`aggregated` または `streaming` の取り込み用に必要な Snowflake オブジェクトを SQL で作成します。

対象は以下を含みます。

- データベースとテーブルの作成
- ステージとパイプの作成（集約モード）
- ストリーミングパイプの作成（ストリーミングモード）
- ユーザーとロールの作成および権限付与

1. SnowflakeコンソールのSQLワークシートで以下のSQLを実行し、データベース、テーブル、ステージ、パイプを作成します。

   ```sql
   USE ROLE accountadmin;

   -- Create a database to store your data (if not exists)
   CREATE DATABASE IF NOT EXISTS testdatabase;

   -- Create a table to receive MQTT data
   CREATE TABLE IF NOT EXISTS testdatabase.public.emqx (
       clientid STRING,
       topic STRING,
       payload STRING,
       publish_received_at TIMESTAMP_LTZ
   );

   -- Create a Snowflake stage for uploading files (aggregated mode only)
   CREATE STAGE IF NOT EXISTS testdatabase.public.emqx
   FILE_FORMAT = (TYPE = CSV PARSE_HEADER = TRUE FIELD_OPTIONALLY_ENCLOSED_BY = '"')
   COPY_OPTIONS = (ON_ERROR = CONTINUE PURGE = TRUE);

   -- Create a pipe for aggregated mode that copies from the stage
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqx AS
   COPY INTO testdatabase.public.emqx
   FROM @testdatabase.public.emqx
   MATCH_BY_COLUMN_NAME = CASE_INSENSITIVE;

   -- Create a pipe for streaming mode (direct ingestion)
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

   - パイプ内の`COPY INTO`文は、Snowflakeがステージまたはストリームされたデータを自動的にテーブルにロードすることを保証します。
   - ストリーミングパイプの`$1:field`構文は、EMQX経由で取り込まれたJSONペイロードからフィールドを抽出します。

2. EMQXが認証に使用する専用ユーザー（例：`snowpipeuser`）を作成し、そのユーザーにRSA公開キーをバインドします。

   ```sql
   -- Create the user account
   CREATE USER IF NOT EXISTS snowpipeuser
       TYPE = SERVICE;

   -- Bind the RSA public key to the user
   ALTER USER snowpipeuser SET RSA_PUBLIC_KEY = '
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_1>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_2>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_3>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_4>
   ';
   ```

   **PEMファイルの`-----BEGIN PUBLIC KEY-----`および`-----END PUBLIC KEY-----`行は削除し、改行を保持したまま残りの内容を含めてください。**

   このキーはSnowflakeユーザーにアップロードされ、Snowflake内に保存されます。

3. 必要なロールを作成し、ユーザーに割り当ててSnowflakeリソースの管理権限を付与します。

   ```sql
   CREATE ROLE IF NOT EXISTS snowpipe;

   -- Grant usage and read/write permissions
   GRANT USAGE ON DATABASE testdatabase TO ROLE snowpipe;
   GRANT USAGE ON SCHEMA testdatabase.public TO ROLE snowpipe;
   GRANT INSERT, SELECT ON testdatabase.public.emqx TO ROLE snowpipe;

   -- Aggregated mode requires access to stage and pipe
   GRANT READ, WRITE ON STAGE testdatabase.public.emqx TO ROLE snowpipe;
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqx TO ROLE snowpipe;

   -- Streaming mode requires permissions on the streaming pipe
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqxstreaming TO ROLE snowpipe;

   -- Link role to the user and set it as default
   GRANT ROLE snowpipe TO USER snowpipeuser;
   ALTER USER snowpipeuser SET DEFAULT_ROLE = snowpipe;
   ```

<a id="create-a-snowflake-connector-for-aggregated-mode"></a>

## 集約モード用Snowflakeコネクターの作成

Snowflake Sinkで集約アップロードモードを使用する場合、Snowflake環境との接続を確立するためにSnowflakeコネクターを作成する必要があります。このコネクターはODBC（DSN経由）を使用してステージに接続します。

1. ダッシュボードの **Integration** -> **Connector** ページに移動します。

2. 右上の **Create** ボタンをクリックします。

3. コネクタータイプで **Snowflake** を選択し、次へ進みます。

4. コネクター名を入力します。英数字の組み合わせで、ここでは `my-snowflake` とします。大文字・小文字の英字と数字を使用します。

5. 接続情報を入力します。

   - **Server Host**：SnowflakeのエンドポイントURL。通常は `<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com` の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>` はSnowflakeインスタンス固有のサブドメインに置き換えてください。

   - **Account**：Snowflakeの組織IDとアカウント名をハイフン（`-`）で区切って入力します。Snowflake プラットフォームにアクセスする URL の一部で、Snowflake コンソールで確認できます。

   - **Data Source Name (DSN)**：ODBCドライバー設定時に`.odbc.ini`で設定した`snowflake`を入力します。

   - **Username**：前述の設定で作成した`snowpipeuser`を入力します。

   - **Password**：ユーザー名/パスワード認証でSnowflakeに接続するためのパスワード。任意入力です。

     - 前述の設定に従い、管理している ODBC 認証情報のパスワードをここに入力するか、

     - `/etc/odbc.ini`に設定するか、

     - キーペア認証を使う場合は空欄のままにします。

       **認証にはパスワードかプライベートキーのいずれかを使用してください。ここでどちらも設定しない場合は、`/etc/odbc.ini` に適切な認証情報が設定されていることを確認してください。**

   - **Private Key Path**：ODBC経由でSnowflake認証に使うRSAプライベートキーの絶対パス。クラスター内の全ノードで同一パスである必要があります。例：`/etc/emqx/certs/snowflake_rsa_key.private.pem`

   - **Private Key Password**：プライベートキーが暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した場合は空欄で構いません。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシは非対応。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力します。

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. Snowflake HTTPS エンドポイントに対して TLS を有効にします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。ストリーミングモードではHTTPS通信のためTLSが必須です。

7. 高度な設定（任意）：[高度な設定](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeへの接続テストが可能です。

9. **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="create-a-snowflake-streaming-connector"></a>

## Snowflakeストリーミングコネクターの作成

Snowflake Sinkでストリーミングアップロードモードを使用する場合、Snowflake環境との接続を確立するためにSnowflakeストリーミングコネクターを作成します。このコネクターはHTTPSとSnowpipe Streaming REST APIを使用します。

1. ダッシュボードの **Integration** -> **Connector** ページに移動します。

2. 右上の **Create** ボタンをクリックします。

3. コネクタータイプで **Snowflake Streaming** を選択し、次へ進みます。

4. コネクター名を入力します。英数字の組み合わせで、ここでは `my-snowflake-streaming` とします。大文字・小文字の英字と数字を使用します。

5. 接続情報を入力します。

   - **Server Host**：SnowflakeのエンドポイントURL。通常は `<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com` の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>` はSnowflakeインスタンス固有のサブドメインに置き換えてください。

   - **Account**：Snowflakeの組織IDとアカウント名をハイフン（`-`）で区切って入力します。Snowflake プラットフォームにアクセスする URL の一部で、Snowflake コンソールで確認できます。

   - **Pipe User**：対象パイプを操作する権限を持つロールが割り当てられた Snowflake ユーザー名（例：`snowpipeuser`）。ロールには少なくとも `OPERATE` と `MONITOR` 権限が必要です。

   - **Private Key Path**：EMQX が Snowflake API 認証の JWT 署名に使用する RSA プライベートキー。EMQX 6.3.4 以降、ネームスペース内でコネクターを設定する場合は PEM 形式のプライベートキー全文を貼り付けます。グローバル設定では`file://`参照（例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`）も使用可能。

   - **Private Key Password**：プライベートキー復号パスワード。OpenSSLの`-nocrypt`オプションで生成した場合は空欄で構いません。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシは非対応。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力します。

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. Snowflake HTTPS エンドポイントに対して TLS を有効にします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。ストリーミングモードではHTTPS通信のためTLSが必須です。

7. 高度な設定（任意）：[高度な設定](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeへの接続テストが可能です。

9. **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="create-a-rule-with-snowflake-sink"></a>

## Snowflake Sinkを使ったルールの作成

<a id="create-a-rule-with-defined-sql"></a>

### SQLを定義したルールの作成

1. ダッシュボードの **Integration** -> **Rules** ページに移動します。

2. 右上の **Create** ボタンをクリックします。

3. ルールIDに `my_rule` を入力し、SQLエディターに以下のルールSQLを入力します。

   ```sql
   SELECT
     clientid,
     unix_ts_to_rfc3339(publish_received_at, 'millisecond') as publish_received_at,
     topic,
     payload
   FROM
       "t/#"
   ```

   [ダッシュボードの SQL テスト](rule-get-started.md#test-the-sql-before-adding-an-action)を使用してサンプルデータでルールを確認します。

   **Snowflake連携では、選択するフィールドがSnowflakeのテーブルの列数と名前に完全に一致することが重要です。余分なフィールドを追加したり、`*`で選択したりしないでください。**

4. ルールにアクションを追加し、Sinkを設定します。

   - 集約アップロードモードでSnowflakeに書き込む場合は、[集約アップロードモードでSnowflake Sinkを追加](#add-snowflake-sink-with-aggregated-upload-mode)を参照してください。

   - ストリーミングアップロードモードでSnowflakeに書き込む場合は、[ストリーミングアップロードモードでSnowflake Sinkを追加](#add-snowflake-sink-with-streaming-upload-mode)を参照してください。

5. アクション追加後、**Action Outputs**セクションに新規Sinkが表示されます。**Create Rule**ページの**Save**ボタンをクリックしてルール作成を完了します。

<a id="add-snowflake-sink-with-aggregated-upload-mode"></a>

### 集約アップロードモードでSnowflake Sinkを追加

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新規Sinkを作成してルールに追加します。

3. Sinkの名前（例：`snowflake_sink`）と簡単な説明を入力します。

4. **Connectors**ドロップダウンから先に作成した`my-snowflake`コネクターを選択します。隣の作成ボタンをクリックするとポップアップで新規コネクター作成も可能です。必要な設定パラメーターは[集約モード用Snowflakeコネクターの作成](#create-a-snowflake-connector-for-aggregated-mode)を参照してください。

5. 集約アップロードモードの設定を行います。

   - **Database Name**：`testdatabase`。EMQXデータ格納用に作成したSnowflakeデータベース名。

   - **Schema**：`public`。`testdatabase`内のデータテーブルが存在するスキーマ名。

   - **Stage**：`emqx`。Snowflakeで作成した、データをテーブルにロードする前に保持するステージ名。

   - **Pipe**：`emqx`。ステージからテーブルへのロードを自動化するパイプ名。

   - **Pipe User**：`snowpipeuser`。パイプ管理権限を持つSnowflakeユーザー名。

   - **Private Key**：パイプユーザーがSnowflakeパイプに安全にアクセスするためのRSAプライベートキー。

     - **プレーンテキスト**：PEM形式のプライベートキー全文を文字列として直接貼り付けます。EMQX 6.3.4以降は名前空間設定でこの形式を使用します。

     - **ファイルパス**：グローバル設定のSinkの場合、`file://`プレフィックス付きでプライベートキーファイルのパスを指定します。例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`。クラスター内全ノードで同一パスであり、EMQXアプリケーションユーザーが読み取り権限を持つ必要があります。詳細は[ファイルからシークレットを読み込む](../../guides/configuration/secret-from-file.md)を参照してください。

   - **Private Key Password**：プライベートキーが暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した場合は空欄で構いません。

   - **Aggregation Upload Format**：現在は`csv`のみサポート。データはカンマ区切りCSV形式でSnowflakeにステージングされます。

   - **Column Order**：ドロップダウンから列の並び順を選択します。生成されるCSVファイルは選択した列を優先的に並べ、未選択列はアルファベット順に並びます。

   - **Max Records**：集約をトリガーする最大レコード数。例：`1000`に設定すると1000 レコードの収集後にアップロードされます。最大レコード数に達すると、単一ファイルへの集約が完了してアップロードされ、時間間隔がリセットされます。

   - **Time Interval**：集約が発生する時間間隔（秒）。例：`60`に設定すると最大レコード数に達していなくても60秒ごとにアップロードされ、最大レコード数がリセットされます。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシは非対応。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力します。

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1 つ以上のフォールバックアクションを定義できます。プライマリ Sink がメッセージの処理に失敗した場合にこれらのアクションがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

7. **高度な設定**を展開し、必要に応じて詳細設定を行います（任意）。詳細は[高度な設定](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeサーバーへの接続テストが可能です。

9. **Create**ボタンをクリックしてSink作成を完了します。作成成功後、ルール作成画面に戻り、新規Sinkがルールアクションに追加されます。

<a id="add-snowflake-sink-with-streaming-upload-mode"></a>

### ストリーミングアップロードモードでSnowflake Sinkを追加

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake Streaming`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新規Sinkを作成してルールに追加します。

3. Sinkの名前（例：`snowflake_sink_streaming`）と簡単な説明を入力します。

4. コネクタードロップダウンから先に作成した`my-snowflake-streaming`コネクターを選択します。隣の作成ボタンをクリックするとポップアップで新規コネクター作成も可能です。必要な設定パラメーターは[ストリーミングコネクターの作成](#create-a-snowflake-streaming-connector)を参照してください。

5. ストリーミングアップロードモードの設定を行います。

   - **Database Name**：`testdatabase`。EMQXデータ格納用に作成したSnowflakeデータベース名。

   - **Schema**：`public`。`testdatabase`内のデータテーブルが存在するスキーマ名。

   - **Pipe**：`emqxstreaming`。SQLで作成したSnowflakeストリーミングパイプ名。Snowflakeで定義した名前と完全に一致させる必要があります。

   - **HTTP Pipelining**：レスポンスを待たずに送信可能な最大HTTPリクエスト数。デフォルト：`100`。

   - **Connect Timeout**：Snowflakeへの接続確立のタイムアウト時間（秒）。デフォルト：`15`秒。

   - **Connection Pool Size**：このSinkがSnowflakeに対して維持できる同時接続数の最大値。デフォルト：`8`。

   - **Max Inactive**：アイドル接続を閉じるまで開いた状態で保持できる最大時間。デフォルト：`10` 秒。

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1 つ以上のフォールバックアクションを定義できます。プライマリ Sink がメッセージの処理に失敗した場合にこれらのアクションがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

7. **高度な設定**を展開し、必要に応じて詳細設定を行います（任意）。詳細は[高度な設定](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeサーバーへの接続テストが可能です。

9. **Create**ボタンをクリックしてSink作成を完了します。作成成功後、ルール作成画面に戻り、新規Sinkがルールアクションに追加されます。


<a id="verify-delivery"></a>

## 配信を検証する

MQTT クライアントのマシンでパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"snowflake-001","temperature":25.6}'
```

集約アップロードの場合は、**Time Interval** または **Max Records** によるアップロードのトリガーと、パイプでのファイルのロードを待ちます。その後 Snowflake でクエリを実行します。

```sql
SELECT clientid, topic, payload, publish_received_at
FROM testdatabase.public.emqx
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

ペイロードに `snowflake-001` が含まれることを確認します。ステージにファイルがあることは中間段階の確認であり、パイプでテーブルへのロードが完了したことを示すものではありません。アップロードに成功していても行が存在しない場合は、パイプのロードエラーとカラムのデータ型を確認してください。`ON_ERROR = CONTINUE` によって無効な行がスキップされる場合があるため、成功した行に加えて拒否された行の詳細も確認します。

<a id="advanced-settings"></a>

## 高度な設定

どちらの Snowflake Sink でも、以下のアクションの `resource_opts` のデフォルト値を使用します。Sink の **Advanced Settings** で調整できます。

| 設定 | デフォルト | 意味 |
| --- | --- | --- |
| `worker_pool_size` | `16` | バッファワーカー数。 |
| `request_ttl` | `45s` | バッファ内のリクエストの最大有効期間。 |
| `health_check_interval` | `15s` | ヘルスチェック間隔。 |
| `health_check_interval_jitter` | `0ms` | ヘルスチェック間隔に追加されるランダムな遅延の上限。 |
| `health_check_timeout` | `60s` | ヘルスチェックの期限。 |
| `max_buffer_bytes` | `256MB` | ワーカーごとの最大バッファ容量（バイト）。 |
| `query_mode` | `async` | `sync` を使用してアクション結果を待機するか、`async` を使用して処理を非同期で送信します。 |
| `batch_size` | `100` | アクションのバッチごとの最大レコード数。`1` に設定すると各レコードを個別に送信します。 |
| `batch_time` | `10ms` | アクションのバッチが満杯になるまでの最大待機時間。 |
| `inflight_window` | `100` | 非同期モードでバッファワーカーごとに応答を待機している同時リクエストの最大数。 |

集約モードでは、ファイル集約の設定によって EMQX がアップロード用ファイルを確定するタイミングが別途決まります。集約コネクターも ODBC ヘルスチェックに固有の `resource_opts.health_check_timeout` を使用します。[バッチ処理](delivery.md#batching)と[バッファと有効期限の設定](delivery.md#buffers-and-expiry)を参照してください。

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ件数と失敗件数のカウンターを確認し、続いてアクションのステータスとエラーの詳細を確認します。ルールがマッチしない場合は、多くの場合、MQTT トピックと SQL フィルターが一致していません。マッチするにもかかわらず配信されない場合は、対象名、認証情報、ネットワークアクセス、ペイロードまたはスキーマのエラーを確認してください。原因を修正したら、**新しい**テスト ID でパブリッシュして Snowflake 側で確認します。Connected ステータスだけでは配信を確認できません。

<a id="clean-up"></a>

## クリーンアップ

最初にテストルールを無効化し、そのアクションと、このテストだけで使用したコネクターを削除します。作成したテストレコードやリソースのみを削除してください。他のアプリケーションが使用する共有の対象システムや認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除するまで料金が発生し続ける場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と障害時の動作

[配信、バッファリング、再試行、フォールバックアクション](delivery.md)を確認してください。MQTT パブリッシュの成功、対象システムでの受け付け、アプリケーションによるコンシュームは、それぞれ異なる確認ポイントです。各境界での再試行、重複、容量制限、復旧を計画してください。
