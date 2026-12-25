---
description: "MQTTフィールドをSnowflakeテーブルにマッピングします。認証情報とリソースの設定前に、ステージされたCSVアップロードまたはSnowpipe Streaming APIを選択してください。"
---

# MQTTメッセージをSnowflakeに保存する

MQTTフィールドを[Snowflake](https://docs.snowflake.com/en/user-guide/intro-key-concepts)のテーブルにマッピングします。認証情報とリソースを設定する前に、ステージされたCSVアップロードまたはSnowpipe Streaming APIのいずれかを選択してください。

## はじめに

- 既存のEMQX Enterpriseのデプロイメントと、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウントが必要です。
- Snowflakeアカウント、専用のインジェストリソースを作成する管理者、およびインジェスト用のアイデンティティを準備してください。アクセス権のある別のテスト用宛先と認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`でアクセス可能であることを想定しています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## Snowflakeの準備

まずアップロードモードを選択し、そのモードに必要なドライバーとSnowflakeリソースを準備します。

### アップロードモードの選択

**モードの選択は、EMQXとSnowflake環境の両方の設定方法を決定するため、最初に行ってください。**

EMQXはSnowflakeへのデータ送信に以下の2つのモードをサポートしています：

| モード       | 説明                                                  | ODBC必要性 |
| ---------- | ------------------------------------------------------------ | ------------- |
| Aggregated | EMQXはMQTTメッセージをローカルファイルにバッファリングし、その後Snowflakeのステージにアップロードします。`COPY INTO`文で設定されたパイプが自動的にステージされたファイルをターゲットテーブルにロードします。詳細は[Snowflake Snowpipeドキュメント](https://docs.snowflake.com/en/user-guide/data-load-snowpipe-intro)を参照してください。 | 必須           |
| Streaming | Snowpipe Streaming HTTPS APIを通じて行を送信します。 | 不要 |

### Aggregatedモード用Snowflake ODBCドライバーの初期化

Aggregatedアップロードの場合のみこの節を実施してください。アップロードを行うすべてのEMQXノードにSnowflake ODBCドライバーをインストールし、EMQXサービスユーザーが読み取れるDSNを設定します。Streamingモードではこの節は不要です。

詳細は公式の[ODBCドライバー](https://docs.snowflake.com/en/developer-guide/odbc/odbc)ページおよび[ライセンス契約](https://sfc-repo.snowflakecomputing.com/odbc/Snowflake_ODBC_Driver_License_Agreement.pdf)を参照してください。

#### LinuxでのSnowflake ODBCドライバー初期化

EMQXはDebian系（Ubuntuなど）向けにSnowflake ODBCドライバーの迅速な展開と必要なシステム設定を行う[インストールスクリプト](https://github.com/emqx/emqx/blob/master/scripts/install-snowflake-driver.sh)を提供しています。

**注意**

このスクリプトはテスト用であり、本番環境でのODBCドライバー設定方法の推奨ではありません。公式の[Linux向けインストール手順](https://docs.snowflake.com/en/developer-guide/odbc/odbc-linux)を参照してください。

**インストールスクリプトの実行**

`scripts/install-snowflake-driver.sh`スクリプトをローカルマシンにコピーし、`chmod a+x`で実行可能にしてから`sudo`で実行します：

```bash
chmod a+x scripts/install-snowflake-driver.sh
sudo ./scripts/install-snowflake-driver.sh
```

スクリプトはSnowflake ODBCの`.deb`インストールパッケージ（例：`snowflake-odbc-3.4.1.x86_64.deb`）をカレントディレクトリに自動ダウンロードし、ドライバーをインストールした後、以下のシステム設定ファイルを更新します：

- `/etc/odbc.ini`：Snowflakeデータソースの設定を追加
- `/etc/odbcinst.ini`：Snowflakeドライバーのパスを登録

**設定例**

`/etc/odbc.ini`の設定内容を確認するには以下を実行：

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

`/etc/odbcinst.ini`の設定内容を確認するには以下を実行：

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

macOSでSnowflake ODBCドライバーをインストール・設定するには以下の手順に従ってください：

1. unixODBCをインストールします（例）：

   ```
   brew install unixodbc
   ```

2. [iODBCをダウンロードしてインストール](https://github.com/openlink/iODBC/releases/download/v3.52.16/iODBC-SDK-3.52.16-macOS11.dmg)します。

3. [Snowflake ODBCドライバーをダウンロードしてインストール](https://sfc-repo.snowflakecomputing.com/odbc/macuniversal/3.3.2/snowflake_odbc_mac_64universal-3.3.2.dmg)します。

4. 詳細なインストールと設定手順は[macOS向けODBCドライバーのインストールと設定](https://docs.snowflake.com/en/developer-guide/odbc/odbc-mac)を参照してください。

5. インストール後、以下の設定ファイルを更新します：

   - Snowflake ODBCドライバーの権限と設定を更新：

     ```bash
     chown $(id -u):$(id -g) /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     echo 'ODBCInstLib=libiodbcinst.dylib' >> /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     ```

   - `~/.odbc.ini`ファイルを作成または更新し、ODBC接続を設定：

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

### ユーザーアカウントの作成とSnowflakeリソースのセットアップ

アップロードモードに関わらず、Snowflake環境（ユーザーアカウント、データベース、関連リソース）を設定し、データインジェスト用の準備を行う必要があります。以下の認証情報は後でEMQXのコネクターおよびSinkの設定に使用します：

| フィールド               | 値                                               | 説明                                                         |
| ---------------------- | ------------------------------------------------ | ------------------------------------------------------------ |
| Data Source Name (DSN) | `snowflake`（aggregatedのみ）                    | `/etc/odbc.ini`で設定されたODBC DSN。aggregatedアップロード用。 |
| Username               | `snowpipeuser`                                   | 接続認証に使用するSnowflakeユーザー。適切な権限が必要。       |
| Password               | ODBCで使用する場合は別管理の認証情報              | キーペア認証使用時は省略可能。                                 |
| Database Name          | `testdatabase`                                   | 対象テーブルが存在するSnowflakeデータベース。                 |
| Schema                 | `public`                                         | データベース内のスキーマ。テーブルとパイプが存在する場所。     |
| Stage (aggregated)     | `emqx`                                           | データをインジェスト前に保持するSnowflakeステージ。            |
| Pipe (aggregated)      | `emqx`                                           | ステージからテーブルへデータをロードするパイプ。               |
| Pipe (streaming)       | `emqxstreaming`                                  | Snowpipe Streaming API経由でデータをインジェストするパイプ。   |
| Private Key            | PEM全体の内容または`file://<path to snowflake_rsa_key.private.pem>` | API認証用JWTを署名するRSA秘密鍵。EMQX 6.3.4以降はネームスペースのストリーミングコネクターやaggregated SinkでPEM全体を使用。 |

#### Pipe API用RSAキーペアの生成

aggregatedコネクターはODBCアップロードの認証にパスワードまたはキーペアを使用可能です。SinkはSnowpipe APIリクエスト用にパイプユーザーのRSA秘密鍵を必要とします。StreamingはコネクターでRSA鍵を使用します。エンドツーエンドで使用するキーペアを準備してください。

専用のインジェストユーザーとロールを使用し、鍵はEMQXサービスユーザーのみが読み取れるようにし、各ノードで同じパスに配置してください。暗号化鍵を使用する場合は**Private Key Password**を設定してください。

**キーペア認証を使用する場合**

RSAキーペア認証を選択または要求される場合（例：`streaming`モード）、以下のコマンドで鍵を生成・設定します：

```bash
# 秘密鍵の生成
openssl genrsa 2048 | openssl pkcs8 -topk8 -inform PEM -out snowflake_rsa_key.private.pem -nocrypt

# 公開鍵の生成
openssl rsa -in snowflake_rsa_key.private.pem -pubout -out snowflake_rsa_key.public.pem
```

EMQXがキーペア認証を使用する場合（aggregatedおよびstreaming両モード対応）：

- EMQXは秘密鍵でJWTに署名し、安全で検証可能なIDトークンとして使用します。
- Snowflakeは公開鍵でトークンの署名を検証します。

詳細は[キーペア認証とキーペアローテーション](https://docs.snowflake.com/en/user-guide/key-pair-auth)を参照してください。

#### SQLでSnowflakeリソースをセットアップ

以下のSQLは専用のテストデータベースでのみ実行してください。既存オブジェクトは置き換えられないため、スキーマを確認してから実行してください。RSAキーペア生成後、`aggregated`または`streaming`のいずれかのインジェスト用に必要なSnowflakeオブジェクトを作成します。

内容は以下を含みます：

- データベースとテーブルの作成
- ステージとパイプの作成（`aggregated`用）
- ストリーミングパイプの作成（`streaming`用）
- ユーザーとロールの作成および権限付与

1. SnowflakeコンソールでSQLワークシートを開き、以下のSQLを実行してデータベース、テーブル、ステージ、パイプを作成します：

   ```sql
   USE ROLE accountadmin;

   -- データ保存用データベースの作成（存在しない場合）
   CREATE DATABASE IF NOT EXISTS testdatabase;

   -- MQTTデータ受信用テーブルの作成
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

   - パイプ内の`COPY INTO`文により、Snowflakeはステージまたはストリームされたデータを自動的にテーブルにロードします。
   - ストリーミングパイプの`$1:field`構文は、EMQX経由でインジェストされたJSONペイロードからフィールドを抽出します。

2. EMQXが認証に使用する専用ユーザー（例：`snowpipeuser`）を作成し、そのユーザーにRSA公開鍵をバインドします：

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

   **PEMファイルの`-----BEGIN PUBLIC KEY-----`および`-----END PUBLIC KEY-----`行は削除し、残りの内容は改行を保持して含めてください。**

   この鍵はSnowflakeユーザーにアップロードされ、Snowflake内に保存されます。

3. 必要なロールを作成し、ユーザーに割り当ててSnowflakeリソースの管理権限を付与します：

   ```sql
   CREATE ROLE IF NOT EXISTS snowpipe;

   -- データベースとスキーマの使用権限付与
   GRANT USAGE ON DATABASE testdatabase TO ROLE snowpipe;
   GRANT USAGE ON SCHEMA testdatabase.public TO ROLE snowpipe;
   GRANT INSERT, SELECT ON testdatabase.public.emqx TO ROLE snowpipe;

   -- aggregatedモード用にステージとパイプのアクセス権限付与
   GRANT READ, WRITE ON STAGE testdatabase.public.emqx TO ROLE snowpipe;
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqx TO ROLE snowpipe;

   -- streamingモード用にストリーミングパイプの権限付与
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqxstreaming TO ROLE snowpipe;

   -- ユーザーにロールを割り当て、デフォルトロールに設定
   GRANT ROLE snowpipe TO USER snowpipeuser;
   ALTER USER snowpipeuser SET DEFAULT_ROLE = snowpipe;
   ```

## Aggregatedモード用Snowflakeコネクターの作成

Snowflake Sinkでaggregatedアップロードモードを使用する場合は、Snowflake環境との接続を確立するためにSnowflakeコネクターを作成する必要があります。このコネクターはODBC（DSN経由）を使用してステージを通じて接続します。

1. ダッシュボードの**Integration** -> **Connector**ページに移動します。

2. 右上の**Create**ボタンをクリックします。

3. コネクタータイプとして**Snowflake**を選択し、次へ進みます。

4. コネクター名を入力します。英数字の組み合わせで、ここでは`my-snowflake`と入力します。

5. 接続情報を入力します。

   - **Server Host**：SnowflakeのエンドポイントURL。通常は`<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com`の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>`はSnowflakeインスタンス固有のサブドメインに置き換えてください。

   - **Account**：Snowflakeの組織IDとアカウント名をダッシュ（`-`）で区切って入力します。これはSnowflakeプラットフォームにアクセスするURLの一部で、Snowflakeコンソールで確認できます。

   - **Data Source Name (DSN)**：ODBCドライバー設定時に`.odbc.ini`で設定した`snowflake`を入力します。

   - **Username**：前述の設定で作成した`snowpipeuser`を入力します。

   - **Password**：ユーザー名/パスワード認証でSnowflakeに接続するためのパスワード。任意項目です：

     - 管理されたODBC認証情報を使用する場合はここに入力可能です。

     - または`/etc/odbc.ini`で設定してください。

     - キーペア認証を使用する場合は空欄にしてください。

       **認証にはパスワードか秘密鍵のいずれかを使用し、両方を設定しないでください。どちらも設定しない場合は`/etc/odbc.ini`に適切な認証情報が設定されていることを確認してください。**

   - **Private Key Path**：ODBC経由でSnowflake認証に使用するRSA秘密鍵ファイルの絶対パス。クラスタのすべてのノードで同一のパスである必要があります。例：`/etc/emqx/certs/snowflake_rsa_key.private.pem`。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した鍵は空欄にしてください。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートされていません。デフォルトはプロキシなしです。プロキシを有効にするには`Enable Proxy`を選択し、以下を入力します：

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. Snowflake HTTPSエンドポイントに対してTLSを有効にします。TLS接続の詳細は[TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。StreamingモードではHTTPS通信のためTLSが必須です。

7. 詳細設定（任意）：[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でコネクターがSnowflakeに接続可能かテストできます。

9. **Create**をクリックします。作成成功ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**状態であることを確認してください。

## Snowflake Streamingコネクターの作成

Snowflake Sinkでstreamingアップロードモードを使用する場合は、Snowflake環境との接続を確立するためにSnowflake Streamingコネクターを作成します。このコネクターはHTTPSとSnowpipe Streaming REST APIを使用します。

1. ダッシュボードの**Integration** -> **Connector**ページに移動します。

2. 右上の**Create**ボタンをクリックします。

3. コネクタータイプとして**Snowflake Streaming**を選択し、次へ進みます。

4. コネクター名を入力します。英数字の組み合わせで、ここでは`my-snowflake-streaming`と入力します。

5. 接続情報を入力します。

   - **Server Host**：SnowflakeのエンドポイントURL。通常は`<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com`の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>`はSnowflakeインスタンス固有のサブドメインに置き換えてください。

   - **Account**：Snowflakeの組織IDとアカウント名をダッシュ（`-`）で区切って入力します。これはSnowflakeプラットフォームにアクセスするURLの一部で、Snowflakeコンソールで確認できます。

   - **Pipe User**：対象パイプを操作する権限を持つSnowflakeユーザー名（例：`snowpipeuser`）。ロールは少なくとも`OPERATE`と`MONITOR`権限を持つ必要があります。

   - **Private Key Path**：EMQXがSnowflake API認証用JWTに署名するために使用するRSA秘密鍵。EMQX 6.3.4以降はネームスペースでのコネクター設定時にPEM形式の秘密鍵全体を貼り付け可能です。グローバル設定では`file://`参照（例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`）も使用できます。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した鍵は空欄にしてください。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートされていません。デフォルトはプロキシなしです。プロキシを有効にするには`Enable Proxy`を選択し、以下を入力します：

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. Snowflake HTTPSエンドポイントに対してTLSを有効にします。TLS接続の詳細は[TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。StreamingモードではHTTPS通信のためTLSが必須です。

7. 詳細設定（任意）：[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でコネクターがSnowflakeに接続可能かテストできます。

9. **Create**をクリックします。作成成功ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**状態であることを確認してください。

## Snowflake Sinkを使用したルールの作成

### SQLを指定したルールの作成

1. ダッシュボードの**Integration** -> **Rules**ページに移動します。

2. 右上の**Create**ボタンをクリックします。

3. ルールIDに`my_rule`を入力し、SQLエディターに以下のルールSQLを入力します：

   ```sql
   SELECT
     clientid,
     unix_ts_to_rfc3339(publish_received_at, 'millisecond') as publish_received_at,
     topic,
     payload
   FROM
       "t/#"
   ```

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使ってルールを検証してください。

   **Snowflake連携では、選択するフィールドはSnowflakeのテーブル定義の列数と名前に正確に一致させる必要があります。余分なフィールドの追加や`*`での選択は避けてください。**

4. Sinkを設定してルールにアクションを追加します。

   - aggregatedアップロードモードでSnowflakeに書き込む場合は[Add Snowflake Sink with Aggregated Upload Mode](#add-snowflake-sink-with-aggregated-upload-mode)を参照してください。

   - streamingアップロードモードでSnowflakeに書き込む場合は[Add Snowflake Sink with Streaming Upload Mode](#add-snowflake-sink-with-streaming-upload-mode)を参照してください。

5. アクション追加後、**Action Outputs**セクションに新しいSinkが表示されます。**Create Rule**ページの**Save**ボタンをクリックしてルール作成を完了してください。

### AggregatedアップロードモードでSnowflake Sinkを追加

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新しいSinkを作成してルールに追加します。

3. Sink名（例：`snowflake_sink`）と簡単な説明を入力します。

4. **Connectors**ドロップダウンから先ほど作成した`my-snowflake`コネクターを選択します。隣の作成ボタンをクリックするとポップアップで新規コネクターを素早く作成できます。必要な設定パラメーターは[Create a Snowflake Connector for Aggregated Mode](#create-a-snowflake-connector-for-aggregated-mode)を参照してください。

5. Aggregatedアップロードモードの設定を行います。

   - **Database Name**：`testdatabase`を入力。EMQXデータ保存用に作成したSnowflakeデータベースです。

   - **Schema**：`public`を入力。`testdatabase`内のデータテーブルがあるスキーマです。

   - **Stage**：`emqx`を入力。Snowflakeでデータをテーブルにロードする前に保持するステージです。

   - **Pipe**：`emqx`を入力。ステージからテーブルへのロードを自動化するパイプです。

   - **Pipe User**：`snowpipeuser`を入力。パイプ管理権限を持つSnowflakeユーザーです。

   - **Private Key**：パイプユーザーがSnowflakeパイプに安全にアクセスするためのRSA秘密鍵です。

     - **Plain Text**：PEM形式の秘密鍵全体を文字列として直接貼り付けます。EMQX 6.3.4以降はネームスペースのSink設定時にこの形式を使用します。

     - **File Path**：グローバル設定のSinkの場合は`file://`プレフィックス付きで秘密鍵ファイルのパスを指定します（例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`）。クラスタのすべてのノードで同じパスであり、EMQXアプリケーションユーザーが読み取り可能である必要があります。詳細は[Load Secrets from a File](../../guides/configuration/secret-from-file.md)を参照してください。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した鍵は空欄にしてください。

   - **Aggregation Upload Format**：現在は`csv`のみサポート。データはカンマ区切りCSV形式でSnowflakeにステージされます。

   - **Column Order**：ドロップダウンから列の並び順を選択します。生成されるCSVファイルは選択した列順にソートされ、未選択列はアルファベット順にソートされます。

   - **Max Records**：集約をトリガーする最大レコード数を設定します。例：`1000`に設定すると1000レコード収集後にアップロードされます。最大レコード数に達すると単一ファイルの集約が完了しアップロードされ、時間間隔はリセットされます。

   - **Time Interval**：集約が発生する時間間隔（秒）を設定します。例：`60`に設定すると最大レコード数に達していなくても60秒ごとにデータがアップロードされ、最大レコード数はリセットされます。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートされていません。デフォルトはプロキシなしです。プロキシを有効にするには`Enable Proxy`を選択し、以下を入力します：

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にこれらのアクションがトリガーされます。詳細は[Fallback Actions](delivery.md#fallback-actions)を参照してください。

7. **Advanced Settings**を展開し、必要に応じて詳細設定を行います（任意）。詳細は[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSinkがSnowflakeサーバーに接続可能かテストできます。

9. **Create**をクリックしてSinkの作成を完了します。作成成功後、ルール作成画面に戻り、新しいSinkがルールのアクションに追加されます。

### StreamingアップロードモードでSnowflake Sinkを追加

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake Streaming`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新しいSinkを作成してルールに追加します。

3. Sink名（例：`snowflake_sink_streaming`）と簡単な説明を入力します。

4. コネクタードロップダウンから先ほど作成した`my-snowflake-streaming`コネクターを選択します。隣の作成ボタンをクリックするとポップアップで新規コネクターを素早く作成できます。必要な設定パラメーターは[Create a Snowflake Streaming Connector](#create-a-snowflake-streaming-connector)を参照してください。

5. Streamingアップロードモードの設定を行います。

   - **Database Name**：`testdatabase`を入力。EMQXデータ保存用に作成したSnowflakeデータベースです。

   - **Schema**：`public`を入力。`testdatabase`内のデータテーブルがあるスキーマです。

   - **Pipe**：`emqxstreaming`を入力。SQL文で作成したSnowflake Streamingパイプの名前で、Snowflakeで定義した名前と正確に一致する必要があります。

   - **HTTP Pipelining**：レスポンスを待たずに送信可能なHTTPリクエストの最大数。デフォルトは`100`。

   - **Connect Timeout**：Snowflakeへの接続確立を試みる最大時間（秒）。デフォルトは`15`秒。

   - **Connection Pool Size**：このSinkがSnowflakeに対して維持可能な同時接続数の最大値。デフォルトは`8`。

   - **Max Inactive**：アイドル状態の接続が閉じられるまでの最大時間（秒）。デフォルトは`10`秒。

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にこれらのアクションがトリガーされます。詳細は[Fallback Actions](delivery.md#fallback-actions)を参照してください。

7. **Advanced Settings**を展開し、必要に応じて詳細設定を行います（任意）。詳細は[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSinkがSnowflakeサーバーに接続可能かテストできます。

9. **Create**をクリックしてSinkの作成を完了します。作成成功後、ルール作成画面に戻り、新しいSinkがルールのアクションに追加されます。

## 配信の検証

MQTTクライアントマシンで以下をパブリッシュします：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"snowflake-001","temperature":25.6}'
```

aggregatedアップロードの場合は、**Time Interval**または**Max Records**がトリガーされアップロードが行われ、パイプがファイルをロードするまで待ちます。その後、Snowflakeで以下をクエリします：

```sql
SELECT clientid, topic, payload, publish_received_at
FROM testdatabase.public.emqx
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

ペイロード内に`snowflake-001`が含まれていることを確認してください。ステージされたファイルは中間チェックポイントであり、パイプがテーブルにロードしたことを保証しません。アップロード成功後に行が存在しない場合はパイプのロードエラーや列の型を確認してください。`ON_ERROR = CONTINUE`は無効な行をスキップするため、拒否された行の詳細と成功した行の両方を確認してください。

## 詳細設定

両Snowflake Sinkは以下のAction `resource_opts`のデフォルト値を使用します。Sinkの**Advanced Settings**で調整可能です。

| 設定項目 | デフォルト | 意味 |
| --- | --- | --- |
| `worker_pool_size` | `16` | バッファワーカーの数。 |
| `request_ttl` | `45s` | バッファされたリクエストの最大寿命。 |
| `health_check_interval` | `15s` | ヘルスチェック間隔。 |
| `health_check_interval_jitter` | `0ms` | ヘルスチェック間隔に加えるランダム遅延の上限。 |
| `health_check_timeout` | `60s` | ヘルスチェックのタイムアウト。 |
| `max_buffer_bytes` | `256MB` | ワーカーごとの最大バッファバイト数。 |
| `query_mode` | `async` | `sync`はアクション結果を待機、`async`は非同期で作業を送信。 |
| `batch_size` | `100` | アクションバッチ内の最大レコード数。`1`に設定すると個別送信。 |
| `batch_time` | `10ms` | アクションバッチが満たされるまでの最大待機時間。 |
| `inflight_window` | `100` | 非同期モードでワーカーごとに応答待ち可能な最大同時リクエスト数。 |

aggregatedモードではファイル集約設定がEMQXがアップロード用ファイルを確定するタイミングを別途決定します。aggregatedコネクターはODBCヘルスチェック用に独自の`resource_opts.health_check_timeout`も使用します。[batching](delivery.md#batching)および[buffer and expiry settings](delivery.md#buffers-and-expiry)を参照してください。

## レコードが届かない場合

ルールのマッチカウンターと失敗カウンター、次にアクションのステータスとエラー詳細を確認してください。ルールにマッチしない場合は、MQTTトピックがSQLフィルターと異なる可能性があります。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDをパブリッシュし、Snowflakeで確認してください。Connectedステータスだけでは配信成功を保証しません。

## クリーンアップ

まずテストルールを無効化し、次にそのアクションとテスト専用のコネクターを削除してください。作成したテストレコードやリソースのみを削除し、他のアプリケーションで共有している宛先や認証情報は残してください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除するまで課金が継続されます。

## 配信と障害時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTパブリッシュ成功は、宛先による受理やアプリケーションによる消費とは異なるチェックポイントです。リトライ、重複、容量制限、回復をそれぞれの境界で考慮してください。
