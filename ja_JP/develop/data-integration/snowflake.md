---
description: "MQTTフィールドをSnowflakeテーブルにマッピングします。認証情報とリソースの設定前にステージドCSVアップロードまたはSnowpipe Streaming APIを選択してください。"
---

# MQTTメッセージをSnowflakeに保存する

MQTTフィールドを[Snowflake](https://docs.snowflake.com/en/user-guide/intro-key-concepts)テーブルにマッピングします。認証情報とリソースの設定前に、ステージドCSVアップロードまたはSnowpipe Streaming APIのいずれかを選択してください。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウントが必要です。
- Snowflakeアカウント、専用のインジェストリソースを作成する管理者、およびインジェスト用のIDを準備してください。アクセス権を持つ別のテスト用宛先と認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドは、EMQXのMQTTリスナーが`127.0.0.1:1883`でアクセス可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## Snowflakeの準備

まずアップロードモードを選択し、そのモードに必要なドライバーとSnowflakeリソースを準備します。

### アップロードモードの選択

**モードの選択は、EMQXとSnowflake環境の両方の設定方法を決定するため、最初に行ってください。**

EMQXはSnowflakeへのデータ送信に以下の2つのモードをサポートしています。

| モード       | 説明                                                  | ODBCが必要か |
| ---------- | ------------------------------------------------------------ | ------------- |
| Aggregated | EMQXはMQTTメッセージをローカルファイルにバッファリングし、それをSnowflakeのステージにアップロードします。`COPY INTO`文で設定されたパイプが自動的にステージファイルをターゲットテーブルにロードします。詳細は[Snowflake Snowpipeドキュメント](https://docs.snowflake.com/en/user-guide/data-load-snowpipe-intro)を参照してください。 | 必須           |
| Streaming | Snowpipe Streaming HTTPS APIを通じて行単位で送信します。 | 不要 |

### Aggregatedモード用Snowflake ODBCドライバーの初期化

Aggregatedアップロードの場合のみこの節を実施してください。アップロードを行うすべてのEMQXノードにSnowflake ODBCドライバーをインストールし、EMQXサービスユーザーが読み取れるDSNを設定します。Streamingモードではこの節は不要です。

詳細は公式の[ODBCドライバー](https://docs.snowflake.com/en/developer-guide/odbc/odbc)ページおよび[ライセンス契約](https://sfc-repo.snowflakecomputing.com/odbc/Snowflake_ODBC_Driver_License_Agreement.pdf)を参照してください。

#### LinuxでのSnowflake ODBCドライバー初期化

EMQXはDebian系（Ubuntuなど）向けにSnowflake ODBCドライバーを迅速にデプロイするための[インストールスクリプト](https://github.com/emqx/emqx/blob/master/scripts/install-snowflake-driver.sh)を提供しています。

**注意**

このスクリプトはテスト用であり、本番環境でのODBCドライバー設定方法の推奨ではありません。公式の[Linux向けインストール手順](https://docs.snowflake.com/en/developer-guide/odbc/odbc-linux)を参照してください。

**インストールスクリプトの実行**

`scripts/install-snowflake-driver.sh`スクリプトをローカルマシンにコピーし、`chmod a+x`で実行権限を付与してから`sudo`で実行します。

```bash
chmod a+x scripts/install-snowflake-driver.sh
sudo ./scripts/install-snowflake-driver.sh
```

スクリプトはSnowflake ODBCの`.deb`インストールパッケージ（例：`snowflake-odbc-3.4.1.x86_64.deb`）をカレントディレクトリに自動ダウンロードし、ドライバーをインストール後、以下のシステム設定ファイルを更新します。

- `/etc/odbc.ini`：Snowflakeデータソース設定を追加
- `/etc/odbcinst.ini`：Snowflakeドライバーパスを登録

**設定例**

`/etc/odbc.ini`の内容確認コマンド：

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

`/etc/odbcinst.ini`の内容確認コマンド：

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

macOSでSnowflake ODBCドライバーをインストールおよび設定するには、以下の手順に従ってください。

1. unixODBCをインストールします（例）:

   ```
   brew install unixodbc
   ```

2. [iODBCをダウンロードしてインストール](https://github.com/openlink/iODBC/releases/download/v3.52.16/iODBC-SDK-3.52.16-macOS11.dmg)します。

3. [Snowflake ODBCドライバーをダウンロードしてインストール](https://sfc-repo.snowflakecomputing.com/odbc/macuniversal/3.3.2/snowflake_odbc_mac_64universal-3.3.2.dmg)します。

4. 詳細なインストールおよび設定手順は[macOS向けODBCドライバーのインストールと設定](https://docs.snowflake.com/en/developer-guide/odbc/odbc-mac)を参照してください。

5. インストール後、以下の設定ファイルを更新します。

   - Snowflake ODBCドライバーの権限と設定を更新：

     ```bash
     chown $(id -u):$(id -g) /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     echo 'ODBCInstLib=libiodbcinst.dylib' >> /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     ```

   - `~/.odbc.ini`ファイルを作成または更新してODBC接続を設定：

     ```
     ; これらのエントリをEMQXサービスユーザーの.odbc.iniにマージし、既存のDSNは保持してください。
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

### ユーザーアカウント作成とSnowflakeリソースのセットアップ

アップロードモードに関わらず、Snowflake環境（ユーザーアカウント、データベース、関連リソース）を設定する必要があります。以下の認証情報は後でEMQXのコネクターとSinkの設定に使用します。

| フィールド               | 値                                               | 説明                                                     |
| ---------------------- | ------------------------------------------------ | -------------------------------------------------------- |
| Data Source Name (DSN) | `snowflake`（aggregatedモードのみ）              | `/etc/odbc.ini`に設定されたODBC DSN。aggregatedアップロード用。 |
| Username               | `snowpipeuser`                                   | 接続認証に使用するSnowflakeユーザー。適切な権限が必要。   |
| Password               | ODBC用に別途管理される認証情報（使用する場合）    | キーペア認証を使う場合は省略可能。                         |
| Database Name          | `testdatabase`                                   | 対象テーブルがあるSnowflakeデータベース名。               |
| Schema                 | `public`                                         | データベース内のスキーマ名。テーブルとパイプが存在。       |
| Stage (aggregated)     | `emqx`                                           | データをインジェスト前に保持するSnowflakeステージ名。      |
| Pipe (aggregated)      | `emqx`                                           | ステージからテーブルへデータをロードするパイプ名。          |
| Pipe (streaming)       | `emqxstreaming`                                  | Snowpipe Streaming API用に`DATA_SOURCE(TYPE => 'STREAMING')`で作成したパイプ名。 |
| Private Key            | PEM形式の全文または`file://<path to snowflake_rsa_key.private.pem>` | API認証用JWT署名に使うRSA秘密鍵。EMQX 6.3.4以降は名前空間内のストリーミングコネクターやaggregated SinkでPEM全文を使用。 |

#### Pipe API用RSAキーペアの生成

AggregatedコネクターはODBCアップロードの認証にパスワードまたはキーペアを使えますが、SinkはSnowpipe APIリクエスト用にパイプユーザーのRSA秘密鍵が必要です。StreamingはコネクターでRSA鍵を使用します。エンドツーエンドで使用するためにキーペアを準備してください。

専用のインジェストユーザーとロールを使用し、鍵はEMQXサービスユーザーのみが読み取れるようにし、各ノードで同じパスに配置してください。暗号化鍵を使う場合は**Private Key Password**を設定してください。

**キーペア認証を使用する場合**

RSAキーペア認証（例：`streaming`モード）を使う場合は、以下のコマンドで鍵を生成し設定してください。

```bash
# 秘密鍵の生成
openssl genrsa 2048 | openssl pkcs8 -topk8 -inform PEM -out snowflake_rsa_key.private.pem -nocrypt

# 公開鍵の生成
openssl rsa -in snowflake_rsa_key.private.pem -pubout -out snowflake_rsa_key.public.pem
```

EMQXがキーペア認証を使う場合（aggregatedおよびstreaming両モード対応）：

- EMQXは秘密鍵でJWTに署名し、安全で検証可能なIDトークンとして使用します。
- Snowflakeは公開鍵でトークンの署名を検証します。

詳細は[キーペア認証とキーペアローテーション](https://docs.snowflake.com/en/user-guide/key-pair-auth)を参照してください。

#### SQLでSnowflakeリソースをセットアップ

以下のSQLは専用のテストデータベースでのみ実行してください。既存オブジェクトは置き換えられませんのでスキーマを確認してください。RSAキーペア生成後、`aggregated`または`streaming`のいずれかのインジェスト用に必要なSnowflakeオブジェクトを作成します。

- データベースとテーブルの作成
- ステージとパイプの作成（aggregated用）
- ストリーミングパイプの作成（streaming用）
- ユーザーとロールの作成および権限付与

1. SnowflakeコンソールのSQLワークシートで以下を実行し、データベース、テーブル、ステージ、パイプを作成します。

   ```sql
   USE ROLE accountadmin;

   -- データ格納用データベース作成（存在しなければ）
   CREATE DATABASE IF NOT EXISTS testdatabase;

   -- MQTTデータ受け取り用テーブル作成
   CREATE TABLE IF NOT EXISTS testdatabase.public.emqx (
       clientid STRING,
       topic STRING,
       payload STRING,
       publish_received_at TIMESTAMP_LTZ
   );

   -- ファイルアップロード用Snowflakeステージ作成（aggregatedモードのみ）
   CREATE STAGE IF NOT EXISTS testdatabase.public.emqx
   FILE_FORMAT = (TYPE = CSV PARSE_HEADER = TRUE FIELD_OPTIONALLY_ENCLOSED_BY = '"')
   COPY_OPTIONS = (ON_ERROR = CONTINUE PURGE = TRUE);

   -- ステージからのコピーを行うaggregatedモード用パイプ作成
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqx AS
   COPY INTO testdatabase.public.emqx
   FROM @testdatabase.public.emqx
   MATCH_BY_COLUMN_NAME = CASE_INSENSITIVE;

   -- ストリーミングモード用パイプ作成（直接インジェスト）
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

   - パイプ内の`COPY INTO`はSnowflakeがステージまたはストリームデータを自動的にテーブルにロードすることを保証します。
   - ストリーミングパイプの`$1:field`構文はEMQX経由でインジェストされたJSONペイロードからフィールドを抽出します。

2. EMQX認証用の専用ユーザー（例：`snowpipeuser`）を作成し、そのユーザーにRSA公開鍵をバインドします。

   ```sql
   -- ユーザーアカウント作成
   CREATE USER IF NOT EXISTS snowpipeuser
       TYPE = SERVICE;

   -- RSA公開鍵をユーザーに設定
   ALTER USER snowpipeuser SET RSA_PUBLIC_KEY = '
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_1>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_2>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_3>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_4>
   ';
   ```

   **PEMファイルの`-----BEGIN PUBLIC KEY-----`と`-----END PUBLIC KEY-----`の行は削除し、残りの内容は改行を保持して含めてください。**

   この鍵はSnowflakeユーザーにアップロードされ、Snowflake内部に保存されます。

3. 必要なロールを作成し、ユーザーに割り当てて権限を付与します。

   ```sql
   CREATE ROLE IF NOT EXISTS snowpipe;

   -- データベースとスキーマの使用権限付与
   GRANT USAGE ON DATABASE testdatabase TO ROLE snowpipe;
   GRANT USAGE ON SCHEMA testdatabase.public TO ROLE snowpipe;

   -- テーブルへの挿入・選択権限付与
   GRANT INSERT, SELECT ON testdatabase.public.emqx TO ROLE snowpipe;

   -- Aggregatedモード用にステージとパイプの権限付与
   GRANT READ, WRITE ON STAGE testdatabase.public.emqx TO ROLE snowpipe;
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqx TO ROLE snowpipe;

   -- Streamingモード用にストリーミングパイプの権限付与
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqxstreaming TO ROLE snowpipe;

   -- ユーザーにロールを割り当て、デフォルトに設定
   GRANT ROLE snowpipe TO USER snowpipeuser;
   ALTER USER snowpipeuser SET DEFAULT_ROLE = snowpipe;
   ```

## Aggregatedモード用Snowflakeコネクターの作成

Snowflake Sinkでaggregatedアップロードモードを使用する場合、Snowflake環境との接続を確立するためにSnowflakeコネクターを作成する必要があります。このコネクターはODBC（DSN経由）を使い、ステージを通じて接続します。

1. ダッシュボードの**Integration** -> **Connector**ページに移動します。

2. 右上の**Create**ボタンをクリックします。

3. コネクタータイプで**Snowflake**を選択し、次へ進みます。

4. コネクター名を入力します。英数字の組み合わせで、ここでは`my-snowflake`とします。

5. 接続情報を入力します。

   - **Server Host**：SnowflakeのエンドポイントURL。通常`<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com`の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>`はSnowflake環境固有のサブドメインに置き換えてください。

   - **Account**：Snowflake組織IDとアカウント名をハイフン（`-`）で区切って入力します。Snowflakeコンソールで確認できます。

   - **Data Source Name (DSN)**：ODBCドライバー設定時に`.odbc.ini`で設定した`snowflake`を入力します。

   - **Username**：前述のセットアップで作成した`snowpipeuser`を入力します。

   - **Password**：ODBCのユーザー名/パスワード認証でSnowflakeに接続するためのパスワード。任意入力です。

     - 管理されたODBC認証情報をここに入力するか、

     - `/etc/odbc.ini`に設定するか、

     - キーペア認証を使う場合は空欄にしてください。

       **認証にはパスワードか秘密鍵のいずれかを使用し、両方は使わないでください。どちらも設定しない場合は`/etc/odbc.ini`に適切な認証情報が設定されていることを確認してください。**

   - **Private Key Path**：ODBC経由の認証に使うRSA秘密鍵の絶対パス。クラスター内すべてのノードで同一パスである必要があります。例：`/etc/emqx/certs/snowflake_rsa_key.private.pem`。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。暗号化なしで生成した場合（OpenSSLの`-nocrypt`オプション使用）は空欄にします。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートされません。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力してください。

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. Snowflake HTTPSエンドポイントに対してTLSを有効にします。TLS接続の詳細は[TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。StreamingモードではHTTPS通信のためTLS必須です。

7. 詳細設定（任意）：[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeへの接続テストが可能です。

9. **Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

## Snowflake Streamingコネクターの作成

Snowflake Sinkでstreamingアップロードモードを使用する場合、Snowflake環境との接続を確立するためにSnowflake Streamingコネクターを作成する必要があります。このコネクターはHTTPSとSnowpipe Streaming REST APIを使用します。

1. ダッシュボードの**Integration** -> **Connector**ページに移動します。

2. 右上の**Create**ボタンをクリックします。

3. コネクタータイプで**Snowflake Streaming**を選択し、次へ進みます。

4. コネクター名を入力します。英数字の組み合わせで、ここでは`my-snowflake-streaming`とします。

5. 接続情報を入力します。

   - **Server Host**：SnowflakeのエンドポイントURL。通常`<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com`の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>`はSnowflake環境固有のサブドメインに置き換えてください。

   - **Account**：Snowflake組織IDとアカウント名をハイフン（`-`）で区切って入力します。Snowflakeコンソールで確認できます。

   - **Pipe User**：対象パイプを操作する権限を持つSnowflakeユーザー名（例：`snowpipeuser`）。`OPERATE`と`MONITOR`権限が必要です。

   - **Private Key Path**：EMQXがSnowflake API認証用JWTに署名するためのRSA秘密鍵。EMQX 6.3.4以降、名前空間内のコネクター設定ではPEM形式の秘密鍵全文を貼り付けます。グローバル設定では`file://`参照（例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`）も可能です。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。暗号化なしで生成した場合は空欄にします。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートされません。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力してください。

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. Snowflake HTTPSエンドポイントに対してTLSを有効にします。TLS接続の詳細は[TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。StreamingモードではHTTPS通信のためTLS必須です。

7. 詳細設定（任意）：[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeへの接続テストが可能です。

9. **Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

## Snowflake Sinkを使ったルールの作成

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

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使いルールを確認してください。

   **Snowflake連携では、選択するフィールドがSnowflakeのテーブルで定義されたカラム数と名前に正確に一致することが重要です。余分なフィールドを追加したり`*`で選択しないでください。**

4. ルールにアクションを追加し、Sinkを設定します。

   - AggregatedアップロードモードでSnowflakeに書き込む場合は[Add Snowflake Sink with Aggregated Upload Mode](#add-snowflake-sink-with-aggregated-upload-mode)を参照してください。

   - StreamingアップロードモードでSnowflakeに書き込む場合は[Add Snowflake Sink with Streaming Upload Mode](#add-snowflake-sink-with-streaming-upload-mode)を参照してください。

5. アクション追加後、**Action Outputs**セクションに新しいSinkが表示されます。**Create Rule**ページで**Save**をクリックし、ルール作成を完了します。

### AggregatedアップロードモードでSnowflake Sinkを追加

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新規Sinkを作成してルールに追加します。

3. Sink名（例：`snowflake_sink`）と簡単な説明を入力します。

4. **Connectors**ドロップダウンから前述で作成した`my-snowflake`コネクターを選択します。隣の作成ボタンをクリックしてポップアップで新規コネクターを作成することも可能です。必要な設定パラメータは[Create a Snowflake Connector for Aggregated Mode](#create-a-snowflake-connector-for-aggregated-mode)を参照してください。

5. Aggregatedアップロードモードの設定を行います。

   - **Database Name**：`testdatabase`を入力。EMQXデータ格納用のSnowflakeデータベースです。

   - **Schema**：`public`を入力。`testdatabase`内のデータテーブルがあるスキーマです。

   - **Stage**：`emqx`を入力。Snowflakeで作成したデータを一時保持するステージ名です。

   - **Pipe**：`emqx`を入力。ステージからテーブルへのロードを自動化するパイプ名です。

   - **Pipe User**：`snowpipeuser`を入力。パイプ管理権限を持つSnowflakeユーザー名です。

   - **Private Key**：パイプユーザーがSnowflakeパイプに安全にアクセスするためのRSA秘密鍵です。

     - **Plain Text**：PEM形式の秘密鍵全文を文字列として直接貼り付けます。EMQX 6.3.4以降、名前空間内のSink設定ではこの形式を使用します。

     - **File Path**：グローバル設定のSinkでは秘密鍵ファイルのパスを`file://`プレフィックス付きで指定します。例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`。クラスター内すべてのノードで同じパスであり、EMQXアプリケーションユーザーが読み取り可能である必要があります。[Load Secrets from a File](../../guides/configuration/secret-from-file.md)を参照してください。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。暗号化なしで生成した場合は空欄にします。

   - **Aggregation Upload Format**：現在は`csv`のみサポート。データはカンマ区切りCSV形式でSnowflakeにステージされます。

   - **Column Order**：ドロップダウンから列の並び順を選択します。生成されるCSVファイルは選択した列順でソートされ、未選択列はアルファベット順に並びます。

   - **Max Records**：集約トリガーとなる最大レコード数を設定します。例：`1000`に設定すると1000件集まった時点でアップロードされます。最大レコード数に達するとファイル集約が完了しアップロードされ、時間間隔がリセットされます。

   - **Time Interval**：集約が発生する時間間隔（秒）を設定します。例：`60`に設定すると最大レコード数に達していなくても60秒ごとにデータがアップロードされ、最大レコード数がリセットされます。

   - **Proxy**：HTTPプロキシ経由でSnowflakeに接続する設定。HTTPSプロキシはサポートされません。デフォルトはプロキシなし。プロキシを使う場合は`Enable Proxy`を選択し、以下を入力してください。

     - **Proxy Host**：プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にこれらがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

7. **Advanced Settings**を展開し、必要に応じて詳細設定を行います（任意）。詳細は[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSinkがSnowflakeサーバーに接続できるかテストできます。

9. **Create**ボタンをクリックしてSink作成を完了します。作成成功後、ルール作成画面に戻り、新しいSinkがルールアクションに追加されます。

### StreamingアップロードモードでSnowflake Sinkを追加

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake Streaming`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新規Sinkを作成してルールに追加します。

3. Sink名（例：`snowflake_sink_streaming`）と簡単な説明を入力します。

4. コネクタードロップダウンから前述で作成した`my-snowflake-streaming`コネクターを選択します。隣の作成ボタンをクリックしてポップアップで新規コネクターを作成することも可能です。必要な設定パラメータは[Create a Snowflake Streaming Connector](#create-a-snowflake-streaming-connector)を参照してください。

5. Streamingアップロードモードの設定を行います。

   - **Database Name**：`testdatabase`を入力。EMQXデータ格納用のSnowflakeデータベースです。

   - **Schema**：`public`を入力。`testdatabase`内のデータテーブルがあるスキーマです。

   - **Pipe**：`emqxstreaming`を入力。SQL文で作成したSnowflake Streamingパイプ名で、Snowflakeで定義した名前と正確に一致する必要があります。

   - **HTTP Pipelining**：レスポンスを待たずに送信可能な最大HTTPリクエスト数。デフォルトは`100`。

   - **Connect Timeout**：Snowflakeへの接続確立のタイムアウト秒数。デフォルトは`15`秒。

   - **Connection Pool Size**：EMQXがこのSinkのためにSnowflakeに維持できる同時接続数の最大値。デフォルトは`8`。

   - **Max Inactive**：アイドル状態の接続が閉じられるまでの最大時間（秒）。デフォルトは`10`秒。

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にこれらがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

7. **Advanced Settings**を展開し、必要に応じて詳細設定を行います（任意）。詳細は[Advanced Settings](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSinkがSnowflakeサーバーに接続できるかテストできます。

9. **Create**ボタンをクリックしてSink作成を完了します。作成成功後、ルール作成画面に戻り、新しいSinkがルールアクションに追加されます。

## 配信の検証

MQTTクライアントマシンで以下をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"snowflake-001","temperature":25.6}'
```

Aggregatedアップロードの場合は、**Time Interval**または**Max Records**がトリガーされてアップロードされ、パイプがファイルをロードするのを待ちます。その後、Snowflakeで以下をクエリします。

```sql
SELECT clientid, topic, payload, publish_received_at
FROM testdatabase.public.emqx
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

ペイロードに`snowflake-001`が含まれていることを確認してください。ステージファイルは中間チェックポイントであり、パイプがテーブルをロードした証明にはなりません。アップロード成功後に行が存在しない場合はパイプのロードエラーやカラム型を確認してください。`ON_ERROR = CONTINUE`は無効な行をスキップするため、拒否された行の詳細と成功した行の両方を確認してください。

## 詳細設定

両方のSnowflake Sinkは以下のAction `resource_opts`のデフォルト値を使用します。Sinkの**Advanced Settings**で調整可能です。

| 設定項目 | デフォルト | 意味 |
| --- | --- | --- |
| `worker_pool_size` | `16` | バッファワーカー数。 |
| `request_ttl` | `45s` | バッファされたリクエストの最大寿命。 |
| `health_check_interval` | `15s` | ヘルスチェック間隔。 |
| `health_check_interval_jitter` | `0ms` | ヘルスチェック間隔に加えるランダム遅延の上限。 |
| `health_check_timeout` | `60s` | ヘルスチェックのタイムアウト。 |
| `max_buffer_bytes` | `256MB` | ワーカーごとの最大バッファサイズ（バイト）。 |
| `query_mode` | `async` | `sync`はアクション結果を待つ、`async`は非同期で送信。 |
| `batch_size` | `100` | アクションバッチ内の最大レコード数。`1`にすると個別送信。 |
| `batch_time` | `10ms` | アクションバッチが満たされるまでの最大待機時間。 |
| `inflight_window` | `100` | 非同期モードでワーカーごとに応答待ち可能な最大同時リクエスト数。 |

Aggregatedモードではファイル集約設定がEMQXがファイルをアップロード用に確定するタイミングを別途決定します。AggregatedコネクターもODBCヘルスチェック用に独自の`resource_opts.health_check_timeout`を使用します。[バッチ処理](delivery.md#batching)および[バッファと有効期限設定](delivery.md#buffers-and-expiry)を参照してください。

## レコードが届かない場合

ルールのマッチカウンターと失敗カウンターを確認し、次にアクションのステータスとエラー詳細を確認してください。ルールにマッチしない場合は、MQTTトピックがSQLフィルターと異なる可能性があります。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDをパブリッシュし、Snowflakeで確認してください。Connectedステータスだけでは配信成功の証明にはなりません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとこのテストでのみ使用したコネクターを削除してください。共有宛先や他のアプリケーションで使われている認証情報は削除しないでください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除しない限り課金が継続します。

## 配信と障害時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTパブリッシュ成功は宛先受理やアプリケーション消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をこれらの境界で考慮してください。
