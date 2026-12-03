# Snowflake への MQTT データ取り込み

[Snowflake](https://www.snowflake.com/en/) は、クラウドベースのデータプラットフォームであり、高いスケーラビリティと柔軟性を備えたデータウェアハウジング、分析、セキュアなデータ共有のソリューションを提供します。構造化データおよび半構造化データの処理に優れており、大量のデータを高速なクエリ性能で保存し、多様なツールやサービスとのシームレスな統合を実現します。

本ページでは、EMQX と Snowflake 間のデータ統合について詳細に解説し、ルールおよびSinkの作成手順を実践的に案内します。

## 動作の仕組み

EMQX における Snowflake データ統合は、複雑な IoT ビジネスワークフローを簡単にサポートできる即利用可能な機能です。典型的な IoT アプリケーションでは、EMQX がデバイス接続とメッセージ送受信を担う IoT プラットフォームとして機能し、Snowflake はメッセージデータの取り込み、保存、分析を行うデータストレージおよび処理プラットフォームとして役割を果たします。

![snowflake-architecture](./assets/snowflake-architecture.png)

EMQX はルールエンジンとSinkを利用してデバイスイベントやデータを Snowflake に転送します。エンドユーザーやアプリケーションは Snowflake のテーブルに格納されたデータにアクセスできます。具体的なワークフローは以下の通りです。

1. **デバイスの EMQX への接続**：IoT デバイスは MQTT プロトコルで正常に接続されるとオンラインイベントをトリガーします。このイベントにはデバイスID、送信元IPアドレスなどの識別情報が含まれます。

2. **デバイスメッセージのパブリッシュと受信**：デバイスは特定のトピックを通じてテレメトリやステータスデータをパブリッシュします。EMQX はこれらのメッセージを受信し、ルールエンジン内で比較処理を行います。

3. **ルールエンジンによるメッセージ処理**：組み込みのルールエンジンはトピックマッチングに基づいて特定のソースからのメッセージやイベントを処理します。対応するルールにマッチしたメッセージやイベントに対し、データ形式の変換、特定情報のフィルタリング、コンテキスト情報の付加などの処理を行います。

4. **Snowflake への書き込み**：ルールはメッセージデータを Snowflake に書き込むアクションをトリガーします。これはメッセージをファイルにバッチングし Stage と Pipe を介してロードする（集約モード）、または Snowpipe Streaming API を使ってリアルタイムにストリーミングする（ストリーミングモード）方法で行われます。

イベントやメッセージデータが Snowflake に書き込まれた後は、以下のようなビジネスや技術的な目的で活用できます。

- **データアーカイブ**：IoT データを Snowflake に安全に長期保存し、コンプライアンスや過去データの参照を保証します。
- **データ分析**：Snowflake のデータウェアハウジングおよび分析機能を活用し、リアルタイムまたはバッチ分析を実施。予知保全、運用インサイト、デバイス性能評価などを可能にします。

## 特長とメリット

EMQX の Snowflake データ統合を利用することで、以下の特長とメリットが得られます。

- **メッセージ変換**：メッセージは EMQX のルール内で高度に処理・変換されてから Snowflake に書き込まれるため、後続の保存や利用が容易になります。
- **柔軟なデータ操作**：Snowflake Sink は書き込むフィールドを選択可能で、ビジネスニーズに応じた効率的かつ動的なストレージ構成を実現します。
- **統合されたビジネスプロセス**：Snowflake Sink により、デバイスデータを Snowflake の豊富なエコシステムアプリケーションと組み合わせ、多様なビジネスシナリオ（データ分析やアーカイブなど）を実現します。
- **低コストの長期保存**：Snowflake のスケーラブルなストレージ基盤は、従来のデータベースに比べて低コストでの長期データ保持に最適であり、大量の IoT データ保存に適しています。

これらの特長により、効率的で信頼性が高くスケーラブルな IoT アプリケーションを構築し、ビジネスの意思決定や最適化に役立てることができます。

## はじめる前に

本節では、EMQX で Snowflake Sink を作成する前の準備事項を紹介します。

### 前提条件

- EMQX の[ルール](./rules.md)および[データ統合](./data-bridges.md)の基本概念を理解していること。
- 管理者権限を持つ Snowflake アカウントがあること。

### アップロードモードの選択

::: tip

モードの選択は、EMQX と Snowflake 環境の両方の設定方法を決定するため、最初に選択してください。

:::

EMQX は Snowflake へのデータ送信に以下の2つのモードをサポートしています。

| モード       | 説明                                                         | ODBC 必須か |
| ------------ | ------------------------------------------------------------ | ----------- |
| 集約モード   | EMQX は MQTT メッセージをローカルファイルにバッファリングし、Snowflake のステージにアップロードします。`COPY INTO` ステートメントで設定されたパイプが自動的にこれらのファイルをターゲットテーブルにロードします。詳細は [Snowflake Snowpipe ドキュメント](https://docs.snowflake.com/en/user-guide/data-load-snowpipe-intro) を参照してください。 | はい        |
| ストリーミングモード | Snowpipe Streaming API を通じてリアルタイムにデータを送信し、行を直接 Snowflake テーブルに書き込みます。 | はい        |

### Snowflake ODBC ドライバーの初期化

EMQX が Snowflake と通信し効率的にデータ転送を行うには、Snowflake Open Database Connectivity（ODBC）ドライバーのインストールと設定が必要です。このドライバーは EMQX が Snowflake ステージにデータを書き込むための通信ブリッジとして機能し、データの適切なフォーマット、認証、転送を保証します。

詳細は公式の[ODBC ドライバー](https://docs.snowflake.com/en/developer-guide/odbc/odbc)ページおよび[ライセンス契約](https://sfc-repo.snowflakecomputing.com/odbc/Snowflake_ODBC_Driver_License_Agreement.pdf)を参照してください。

#### Linux での Snowflake ODBC ドライバー初期化

EMQX は Debian 系（Ubuntu など）向けに Snowflake ODBC ドライバーの迅速な展開と必要なシステム設定を行う[インストールスクリプト](https://github.com/emqx/emqx/blob/master/scripts/install-snowflake-driver.sh)を提供しています。

::: tip 注意

このスクリプトはテスト用であり、本番環境での ODBC ドライバー設定方法の推奨ではありません。公式の[Linux 向けインストール手順](https://docs.snowflake.com/en/developer-guide/odbc/odbc-linux)を参照してください。

:::

**インストールスクリプトの実行**

`scripts/install-snowflake-driver.sh` スクリプトをローカルにコピーし、`chmod a+x` で実行権限を付与した後、`sudo` で実行します。

```bash
chmod a+x scripts/install-snowflake-driver.sh
sudo ./scripts/install-snowflake-driver.sh
```

スクリプトは Snowflake ODBC の `.deb` インストールパッケージ（例：`snowflake-odbc-3.4.1.x86_64.deb`）をカレントディレクトリにダウンロードし、ドライバーをインストールします。その後、以下のシステム設定ファイルを更新します。

- `/etc/odbc.ini`：Snowflake データソース設定を追加
- `/etc/odbcinst.ini`：Snowflake ドライバーのパスを登録

**設定例**

`/etc/odbc.ini` の設定を確認するコマンド：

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

`/etc/odbcinst.ini` の設定を確認するコマンド：

```
emqx@emqx-0:~$ cat /etc/odbcinst.ini

[ODBC Driver 18 for SQL Server]
Description=Microsoft ODBC Driver 18 for SQL Server
Driver=/opt/microsoft/msodbcsql18/lib64/libmsodbcsql-18.5.so.1.1
UsageCount=1

[ODBC Driver 17 for SQL Server]
Description=Microsoft ODBC Driver 17 for SQL Server
Driver=/opt/microsoft/msodbcsql17/lib64/libmsodbcsql-17.10.so.6.1
UsageCount=1

[SnowflakeDSIIDriver]
APILevel=1
ConnectFunctions=YYY
Description=Snowflake DSII
Driver=/usr/lib/snowflake/odbc/lib/libSnowflake.so
DriverODBCVer=03.52
SQLLevel=1
UsageCount=1
```

#### macOS での Snowflake ODBC ドライバー初期化

macOS で Snowflake ODBC ドライバーをインストール・設定する手順は以下の通りです。

1. unixODBC をインストール（例）：

   ```
   brew install unixodbc
   ```

2. [iODBC のダウンロードとインストール](https://github.com/openlink/iODBC/releases/download/v3.52.16/iODBC-SDK-3.52.16-macOS11.dmg)

3. [Snowflake ODBC ドライバーのダウンロードとインストール](https://sfc-repo.snowflakecomputing.com/odbc/macuniversal/3.3.2/snowflake_odbc_mac_64universal-3.3.2.dmg)

4. 詳細なインストール・設定手順は[macOS 向け ODBC ドライバーのインストールと設定](https://docs.snowflake.com/en/developer-guide/odbc/odbc-mac)を参照。

5. インストール後、以下の設定ファイルを更新：

   - Snowflake ODBC ドライバーの権限と設定を更新：

     ```bash
     chown $(id -u):$(id -g) /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     echo 'ODBCInstLib=libiodbcinst.dylib' >> /opt/snowflake/snowflakeodbc/lib/universal/simba.snowflake.ini
     ```

   - ODBC 接続設定のため `~/.odbc.ini` ファイルを作成または更新：

     ```
     cat << EOF > ~/.odbc.ini
     [ODBC]
     Trace=no
     TraceFile=

     [ODBC Drivers]
     Snowflake = Installed

     [ODBC Data Sources]
     snowflake = Snowflake

     [Snowflake]
     Driver = /opt/snowflake/snowflakeodbc/lib/universal/libSnowflake.dylib
     EOF
     ```

### ユーザーアカウント作成と Snowflake リソース設定

アップロードモードに関わらず、Snowflake 環境においてユーザーアカウント、データベース、関連リソースを設定し、データ取り込み用の準備を行う必要があります。以下の認証情報は後に EMQX のコネクターおよび Sink 設定で使用します。

| 項目名                  | 値                                                  | 説明                                                         |
| ----------------------- | --------------------------------------------------- | ------------------------------------------------------------ |
| Data Source Name (DSN)  | `snowflake`（集約モードのみ）                        | `/etc/odbc.ini` に設定した ODBC DSN。集約アップロードで使用。 |
| Username                | `snowpipeuser`                                      | Snowflake 接続認証に使用するユーザー。モードに応じて適切な権限が必要。 |
| Password                | `Snowpipeuser99`                                    | キーペア認証使用時は省略可能。                               |
| Database Name           | `testdatabase`                                      | 対象テーブルが存在する Snowflake データベース名。            |
| Schema                  | `public`                                            | データベース内のスキーマ名。テーブルやパイプが格納されている。 |
| Stage (集約モード)       | `emqx`                                              | データ取り込み前にファイルを保持する Snowflake ステージ名。   |
| Pipe (集約モード)        | `emqx`                                              | ステージからテーブルへデータをロードするパイプ名。             |
| Pipe (ストリーミング)    | `emqxstreaming`                                     | Snowpipe Streaming API でデータを取り込むためのストリーミングパイプ名。 |
| Private Key             | PEM 形式の完全な内容または `file://<path>`         | API 認証用 JWT に署名するための RSA 秘密鍵。EMQX 6.0.5 以降は名前空間設定で PEM 内容を直接使用。 |

#### RSA キーペアの生成（集約モードは任意）

Snowflake は複数の認証方式をサポートしており、EMQX ではアップロードモードと接続設定により認証方法が異なります。

| アップロードモード | 認証方式                                                    | キーペア必須か |
| ----------------- | ------------------------------------------------------------ | ------------- |
| ストリーミング（HTTPS） | RSA キーペア + JWT（唯一のサポート方式）                     | 必須          |
| 集約（ODBC）       | ユーザー名/パスワード（DSN または EMQX 経由）<br>RSA キーペア + JWT（オプション、EMQX でのみ設定） | 任意          |

キーペア認証はストリーミングモードで必須であり、EMQX は JWT に署名して Snowflake Streaming API に安全に認証します。

集約モードではユーザー名/パスワードまたは RSA キーペアのいずれかを使用可能です。認証情報は以下のいずれかで提供します。

- ダッシュボードの EMQX コネクター設定にユーザー名とパスワードを直接入力。
- キーペア認証を使う場合は秘密鍵ファイルのパスを指定。
- EMQX で指定しない場合は、Linux の `/etc/odbc.ini` や macOS の `~/.odbc.ini` に正しく設定されていることを確認。

::: tip

認証にはパスワードまたは秘密鍵のいずれかを使用し、両方を同時に使わないでください。

EMQX でどちらも設定されていない場合、コネクターは `/etc/odbc.ini` の認証情報を参照します。

:::

**例：ユーザー名/パスワードを使った `/etc/odbc.ini`**

```ini
[snowflake]
Driver=SnowflakeDSIIDriver
Server=<account>.snowflakecomputing.com
UID=snowpipeuser
PWD=Snowpipeuser99
Database=testdatabase
Schema=public
Warehouse=compute_wh
Role=snowpipe
```

> この方法により、EMQX は設定で認証情報を直接含めずに DSN (`snowflake`) を参照できます。

**キーペア認証を使う場合**

RSA キーペア認証を使用する場合（例：ストリーミングモード）、以下のコマンドで鍵を生成します。

```bash
# 秘密鍵の生成
openssl genrsa 2048 | openssl pkcs8 -topk8 -inform PEM -out snowflake_rsa_key.private.pem -nocrypt

# 公開鍵の生成
openssl rsa -in snowflake_rsa_key.private.pem -pubout -out snowflake_rsa_key.public.pem
```

EMQX がキーペア認証を使う場合（集約・ストリーミング両モード対応）：

- EMQX は秘密鍵で JWT に署名し、安全で検証可能なトークンとして使用。
- Snowflake は公開鍵でトークンの署名を検証。

詳細は[キーペア認証とキーペアローテーション](https://docs.snowflake.com/en/user-guide/key-pair-auth)を参照してください。

#### SQL での Snowflake リソース設定

RSA キーペア生成後、`aggregated` または `streaming` の取り込み用に必要な Snowflake オブジェクトを SQL で作成します。

対象は以下を含みます。

- データベースとテーブルの作成
- ステージとパイプの作成（集約モード）
- ストリーミングパイプの作成（ストリーミングモード）
- ユーザーとロールの作成および権限付与

1. Snowflake コンソールの SQL ワークシートで以下の SQL を実行し、データベース、テーブル、ステージ、パイプを作成します。

   ```sql
   USE ROLE accountadmin;

   -- データ保存用データベースの作成（存在しない場合）
   CREATE DATABASE IF NOT EXISTS testdatabase;

   -- MQTT データ受け取り用テーブルの作成
   CREATE OR REPLACE TABLE testdatabase.public.emqx (
       clientid STRING,
       topic STRING,
       payload STRING,
       publish_received_at TIMESTAMP_LTZ
   );

   -- ファイルアップロード用 Snowflake ステージの作成（集約モードのみ）
   CREATE STAGE IF NOT EXISTS testdatabase.public.emqx
   FILE_FORMAT = (TYPE = CSV PARSE_HEADER = TRUE FIELD_OPTIONALLY_ENCLOSED_BY = '"')
   COPY_OPTIONS = (ON_ERROR = CONTINUE PURGE = TRUE);

   -- ステージからデータをコピーするパイプの作成（集約モード）
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqx AS
   COPY INTO testdatabase.public.emqx
   FROM @testdatabase.public.emqx
   MATCH_BY_COLUMN_NAME = CASE_INSENSITIVE;

   -- ストリーミングモード用パイプの作成（直接取り込み）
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

   - パイプ内の `COPY INTO` により、Snowflake はステージまたはストリーミングされたデータを自動的にテーブルにロードします。
   - ストリーミングパイプの `$1:field` 構文は EMQX から取り込んだ JSON ペイロードのフィールドを抽出します。

2. EMQX 認証用の専用ユーザー（例：`snowpipeuser`）を作成し、RSA 公開鍵をバインドします。

   ```sql
   -- ユーザーアカウントの作成
   CREATE USER IF NOT EXISTS snowpipeuser
       PASSWORD = 'Snowpipeuser99'
       MUST_CHANGE_PASSWORD = FALSE;

   -- RSA 公開鍵のユーザーへの設定
   ALTER USER snowpipeuser SET RSA_PUBLIC_KEY = '
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_1>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_2>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_3>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_4>
   ';
   ```

   ::: tip

   PEM ファイルの `-----BEGIN PUBLIC KEY-----` と `-----END PUBLIC KEY-----` の行は削除し、改行を保持したまま残りの内容を貼り付けてください。

   :::

   この鍵は Snowflake ユーザーにアップロードされ、Snowflake 内部に保存されます。

3. ユーザーに必要なロールを作成し、Snowflake リソース管理権限を付与します。

   ```sql
   CREATE OR REPLACE ROLE snowpipe;

   -- データベースとスキーマの使用権限付与
   GRANT USAGE ON DATABASE testdatabase TO ROLE snowpipe;
   GRANT USAGE ON SCHEMA testdatabase.public TO ROLE snowpipe;
   GRANT INSERT, SELECT ON testdatabase.public.emqx TO ROLE snowpipe;

   -- 集約モード用にステージとパイプの権限付与
   GRANT READ, WRITE ON STAGE testdatabase.public.emqx TO ROLE snowpipe;
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqx TO ROLE snowpipe;

   -- ストリーミングモード用パイプの権限付与
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqxstreaming TO ROLE snowpipe;

   -- ユーザーにロールを割り当て、デフォルトロールに設定
   GRANT ROLE snowpipe TO USER snowpipeuser;
   ALTER USER snowpipeuser SET DEFAULT_ROLE = snowpipe;
   ```

## 集約モード用 Snowflake コネクターの作成

Snowflake Sink で集約アップロードモードを使用する場合、Snowflake 環境との接続を確立するために Snowflake コネクターを作成する必要があります。このコネクターは ODBC（DSN 経由）を使い、ステージを介して接続します。

1. ダッシュボードの **Integration** -> **Connector** ページに移動します。

2. 右上の **Create** ボタンをクリックします。

3. コネクタータイプとして **Snowflake** を選択し、次へ進みます。

4. コネクター名を英数字の組み合わせで入力します。ここでは `my-snowflake` とします。

5. 接続情報を入力します。

   - **Server Host**：Snowflake のエンドポイント URL。通常は `<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com` の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>` は Snowflake インスタンス固有のサブドメインに置き換えてください。

   - **Account**：Snowflake コンソールで確認できる Snowflake Organization ID とアカウント名をハイフン（`-`）で区切って入力します。

   - **Data Source Name (DSN)**：ODBC ドライバー設定時に `.odbc.ini` に登録した `snowflake` を入力します。

   - **Username**：前述の設定で作成した `snowpipeuser` を入力します。

   - **Password**：Snowflake への ODBC 認証に使うパスワード。任意入力です。

     - ここにパスワード（例：`Snowpipeuser99`）を入力するか、

     - `/etc/odbc.ini` に設定するか、

     - キーペア認証を使う場合は空欄にします。

       ::: tip

       認証にはパスワードまたは秘密鍵のいずれかを使用し、両方を同時に使わないでください。ここでどちらも設定しない場合は `/etc/odbc.ini` の認証情報が使われます。

       :::

   - **Private Key Path**：ODBC 経由で Snowflake 認証に使用する秘密鍵ファイルの絶対パス。クラスター内の全ノードで同一パスである必要があります。例：`/etc/emqx/certs/snowflake_rsa_key.private.pem`

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSL の `-nocrypt` オプションで生成した鍵は空欄にします。

   - **Proxy**：HTTP プロキシ経由で Snowflake に接続する場合の設定。HTTPS プロキシは非対応。デフォルトはプロキシなし。プロキシを使う場合は `Enable Proxy` を選択し、以下を入力：

     - **Proxy Host**：プロキシサーバーのホスト名または IP アドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. 暗号化接続を有効にする場合は **Enable TLS** をオンにします。TLS 接続の詳細は [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access) を参照してください。ストリーミングモードでは HTTPS 通信のため TLS が必須です。

7. 詳細設定（任意）：[Advanced Settings](#advanced-settings) を参照してください。

8. **Create** をクリックする前に **Test Connectivity** を押して接続テストが可能です。

9. **Create** ボタンをクリックしてコネクター作成を完了します。

これでコネクター作成が完了し、Snowflake へのデータ書き込み方法を指定するルールと Sink の作成に進めます。

## Snowflake ストリーミングコネクターの作成

Snowflake Sink でストリーミングアップロードモードを使用する場合、Snowflake 環境との接続を確立するために Snowflake ストリーミングコネクターを作成します。このコネクターは HTTPS と Snowpipe Streaming REST API を利用します。

1. ダッシュボードの **Integration** -> **Connector** ページに移動します。

2. 右上の **Create** ボタンをクリックします。

3. コネクタータイプとして **Snowflake Streaming** を選択し、次へ進みます。

4. コネクター名を英数字の組み合わせで入力します。ここでは `my-snowflake-streaming` とします。

5. 接続情報を入力します。

   - **Server Host**：Snowflake のエンドポイント URL。通常は `<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com` の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>` は Snowflake インスタンス固有のサブドメインに置き換えてください。

   - **Account**：Snowflake コンソールで確認できる Snowflake Organization ID とアカウント名をハイフン（`-`）で区切って入力します。

   - **Pipe User**：対象パイプを操作できる権限を持つ Snowflake ユーザー名（例：`snowpipeuser`）。`OPERATE` と `MONITOR` 権限が必要です。

   - **Private Key Path**：EMQX が JWT に署名するための RSA 秘密鍵。EMQX 6.0.5 以降は名前空間設定で PEM 形式の秘密鍵全文を貼り付け可能。グローバル設定では `file://` 参照（例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`）も使用可能。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSL の `-nocrypt` オプションで生成した鍵は空欄にします。

   - **Proxy**：HTTP プロキシ経由で Snowflake に接続する場合の設定。HTTPS プロキシは非対応。デフォルトはプロキシなし。プロキシを使う場合は `Enable Proxy` を選択し、以下を入力：

     - **Proxy Host**：プロキシサーバーのホスト名または IP アドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. 暗号化接続を有効にする場合は **Enable TLS** をオンにします。TLS 接続の詳細は [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access) を参照してください。ストリーミングモードでは HTTPS 通信のため TLS が必須です。

7. 詳細設定（任意）：[Advanced Settings](#advanced-settings) を参照してください。

8. **Create** をクリックする前に **Test Connectivity** を押して接続テストが可能です。

9. **Create** ボタンをクリックしてコネクター作成を完了します。

これでコネクター作成が完了し、Snowflake へのデータ書き込み方法を指定するルールと Sink の作成に進めます。

## Snowflake Sink を使ったルールの作成

本節では、EMQX でルールを作成し、例えばソース MQTT トピック `t/#` からのメッセージを処理し、処理結果を設定済みの Snowflake Sink を通じて Snowflake に書き込む方法を示します。

### SQL を定義したルールの作成

1. ダッシュボードの **Integration** -> **Rules** ページに移動します。

2. 右上の **Create** ボタンをクリックします。

3. ルール ID に `my_rule` を入力し、SQL エディターに以下のルール SQL を入力します。

   ```sql
   SELECT
     clientid,
     unix_ts_to_rfc3339(publish_received_at, 'millisecond') as publish_received_at,
     topic,
     payload
   FROM
       "t/#"
   ```

   ::: tip

   SQL に不慣れな場合は **SQL Examples** や **Enable Debug** をクリックして、ルール SQL の結果を学習・テストできます。

   :::

   ::: tip

   Snowflake 統合では、選択するフィールドは Snowflake 側のテーブルのカラム数および名前と完全に一致させる必要があります。余分なフィールドを追加したり、`*` で全選択しないよう注意してください。

   :::

4. ルールにアクションを追加し、Sink を設定します。

   - 集約アップロードモードで Snowflake に書き込む場合は、[集約アップロードモードでの Snowflake Sink 追加](#add-snowflake-sink-with-aggregated-upload-mode)を参照してください。

   - ストリーミングアップロードモードで Snowflake に書き込む場合は、[ストリーミングアップロードモードでの Snowflake Sink 追加](#add-snowflake-sink-with-streaming-upload-mode)を参照してください。

5. アクション追加後、**Action Outputs** セクションに新しい Sink が表示されます。**Create Rule** ページで **Save** をクリックし、ルール作成を完了します。

これでルールが正常に作成され、**Rules** ページで新規ルールを確認でき、**Actions (Sink)** タブで新しい Snowflake Sink が表示されます。

また、**Integration** -> **Flow Designer** でトポロジーを確認可能です。トポロジーはトピック `t/#` のメッセージがルール `my_rule` によって解析され、Snowflake に書き込まれる流れを視覚的に示します。

### 集約アップロードモードでの Snowflake Sink 追加

本節では、ルールに Sink を追加し、集約アップロードモードで処理結果を Snowflake に書き込む方法を示します。このモードは複数のルールトリガー結果を単一ファイル（例：CSV）にまとめてアップロードし、ファイル数を減らして書き込み効率を向上させます。

1. **Create Rule** ページの **Action Outputs** セクションで **Add Action** をクリックし、ルールにアクションを追加します。

2. **Action Type** ドロップダウンから `Snowflake` を選択し、**Action** はデフォルトの `Create Action` のままか、既存の Snowflake アクションを選択します。ここでは新規 Sink を作成してルールに追加します。

3. Sink 名（例：`snowflake_sink`）と簡単な説明を入力します。

4. **Connectors** ドロップダウンから先に作成した `my-snowflake` コネクターを選択します。隣の作成ボタンからポップアップで新規コネクター作成も可能です。必要な設定は[集約モード用 Snowflake コネクターの作成](#create-a-snowflake-connector-for-aggregated-mode)を参照してください。

5. 集約アップロードモードの設定を行います。

   - **Database Name**：`testdatabase`。EMQX データ保存用に作成した Snowflake データベース名。

   - **Schema**：`public`。`testdatabase` 内のデータテーブルがあるスキーマ名。

   - **Stage**：`emqx`。Snowflake で作成した、テーブルにロードする前のファイルを保持するステージ名。

   - **Pipe**：`emqx`。ステージからテーブルへのロードを自動化するパイプ名。

   - **Pipe User**：パイプ管理権限を持つ Snowflake ユーザー名（例：`snowpipeuser`）。

   - **Private Key**：パイプユーザーが Snowflake パイプに安全にアクセスするための RSA 秘密鍵。

     - **プレーンテキスト**：PEM 形式の秘密鍵全文を文字列として直接貼り付け。EMQX 6.0.5 以降は名前空間設定でこの形式を使用。

     - **ファイルパス**：グローバル設定の Sink では秘密鍵ファイルのパスを `file://` プレフィックス付きで指定（例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`）。クラスター内全ノードで同一パスかつ EMQX アプリケーションユーザーに読み取り権限が必要。詳細は[ファイルからのシークレット読み込み](../../guides/configuration/secret-from-file.md)を参照。

   - **Private Key Password**：秘密鍵ファイルが暗号化されている場合の復号パスワード。OpenSSL の `-nocrypt` オプションで生成した鍵は空欄にします。

   - **Aggregation Upload Format**：現在は `csv` のみサポート。データはカンマ区切り CSV 形式で Snowflake にステージングされます。

   - **Column Order**：カラムの並び順をドロップダウンから選択。生成される CSV ファイルは選択したカラム順にソートされ、未選択カラムはアルファベット順に続きます。

   - **Max Records**：集約トリガーとなる最大レコード数。例：`1000` に設定すると 1000 レコード収集後にアップロードされ、タイムインターバルがリセットされます。

   - **Time Interval**：集約が発生する時間間隔（秒）。例：`60` に設定すると最大レコード数に達していなくても 60 秒ごとにアップロードされ、最大レコード数がリセットされます。

   - **Proxy**：HTTP プロキシ経由で Snowflake に接続する場合の設定。HTTPS プロキシは非対応。デフォルトはプロキシなし。プロキシを使う場合は `Enable Proxy` を選択し、以下を入力：

     - **Proxy Host**：プロキシサーバーのホスト名または IP アドレス。

     - **Proxy Port**：プロキシサーバーのポート番号。

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義可能です。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

7. **詳細設定**を展開し、必要に応じて高度な設定を行います（任意）。詳細は[Advanced Settings](#advanced-settings)を参照してください。

8. **Create** をクリックする前に **Test Connectivity** を押して Snowflake サーバーへの接続テストが可能です。

9. **Create** ボタンをクリックし Sink 作成を完了します。作成成功後、ルール作成画面に戻り、新しい Sink がルールアクションに追加されます。

### ストリーミングアップロードモードでの Snowflake Sink 追加

本節では、ルールに Sink を追加し、ストリーミングアップロードモードで処理結果を Snowflake に書き込む方法を示します。このモードは Snowpipe Streaming API を使ったリアルタイム取り込みを可能にします。

1. **Create Rule** ページの **Action Outputs** セクションで **Add Action** をクリックし、ルールにアクションを追加します。

2. **Action Type** ドロップダウンから `Snowflake Streaming` を選択し、**Action** はデフォルトの `Create Action` のままか、既存の Snowflake アクションを選択します。ここでは新規 Sink を作成してルールに追加します。

3. Sink 名（例：`snowflake_sink_streaming`）と簡単な説明を入力します。

4. コネクター ドロップダウンから先に作成した `my-snowflake-streaming` コネクターを選択します。隣の作成ボタンからポップアップで新規コネクター作成も可能です。必要な設定は[ストリーミングコネクターの作成](#create-a-snowflake-streaming-connector)を参照してください。

5. ストリーミングアップロードモードの設定を行います。

   - **Database Name**：`testdatabase`。EMQX データ保存用に作成した Snowflake データベース名。

   - **Schema**：`public`。`testdatabase` 内のデータテーブルがあるスキーマ名。

   - **Pipe**：`emqxstreaming`。SQL で作成した Snowflake ストリーミングパイプ名。Snowflake 定義と完全に一致させる必要があります。

   - **HTTP Pipelining**：レスポンスを待たずに送信可能な最大 HTTP リクエスト数。デフォルト：`100`

   - **Connect Timeout**：Snowflake への接続確立のタイムアウト時間（秒）。デフォルト：`15`

   - **Connection Pool Size**：この Sink が Snowflake に対して維持可能な最大同時接続数。デフォルト：`8`

   - **Max Inactive**：HTTP クライアントが再接続を試みるまでの最大非アクティブ時間。EMQX 6.0.4 以降、レスポンス待ち状態で 60 秒間リクエスト送信がない場合に再接続。60 秒より長い値を設定すると優先されます。レスポンスが 60 秒以上かかる可能性がある場合は、最大応答時間以上に設定してください。デフォルト：`10`

6. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義可能です。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

7. **詳細設定**を展開し、必要に応じて高度な設定を行います（任意）。詳細は[Advanced Settings](#advanced-settings)を参照してください。

8. **Create** をクリックする前に **Test Connectivity** を押して Snowflake サーバーへの接続テストが可能です。

9. **Create** ボタンをクリックし Sink 作成を完了します。作成成功後、ルール作成画面に戻り、新しい Sink がルールアクションに追加されます。

## ルールのテスト

本節では、設定したルールの動作確認方法を示します。

### テストメッセージのパブリッシュ

MQTTX を使い、トピック `t/1` にメッセージをパブリッシュします。

```bash
mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Snowflake" }'
```

複数回繰り返してテストメッセージを生成してください。

### Snowflake 内のデータ確認

テストメッセージ送信後、Snowflake に正常にデータが書き込まれたかを確認します。

1. Snowflake Web インターフェースにログインします。

2. Snowflake コンソールで以下の SQL クエリを実行し、ルールで書き込まれた `emqx` テーブルのデータを表示します。

   ```
   SELECT * FROM testdatabase.public.emqx;
   ```

3. 送信したテストメッセージ（例：`{ "msg": "Hello Snowflake" }`）や、トピック、タイムスタンプなどのメタデータが表示されることを確認してください。

## 詳細設定

本節では、Snowflake Sink の詳細設定オプションについて説明します。ダッシュボードの Sink 設定画面で **Advanced Settings** を展開し、用途に応じて以下のパラメーターを調整できます。

| 項目名                       | 説明                                                         | デフォルト値   |
| ---------------------------- | ------------------------------------------------------------ | ------------- |
| **Buffer Pool Size**          | EMQX と Snowflake 間のデータフローを管理するバッファワーカーの数を指定します。これらのワーカーはデータを一時的に保存・処理し、ターゲットサービスへの送信を最適化しスムーズなデータ伝送を保証します。 | `16`          |
| **Request TTL**               | バッファに入ったリクエストが有効とみなされる最大時間（秒）です。バッファに入った時点からカウントし、TTL を超えたリクエストや、送信済みで Snowflake からの応答・アックが期限内にない場合は期限切れと判定されます。 | `45`          |
| **Health Check Interval**     | Snowflake との接続状態を自動的にチェックする間隔（秒）を指定します。 | `15`          |
| **Health Check Interval Jitter** | 複数ノードが同時にヘルスチェックを開始するのを避けるために、基本間隔に加える一様ランダム遅延です。複数のアクションやソースが同じコネクターを共有する場合に有効です。 | `0` ミリ秒    |
| **Health Check Timeout**      | Snowflake との接続ヘルスチェックのタイムアウト時間（秒）を指定します。 | `60`          |
| **Max Buffer Queue Size**     | Snowflake Sink の各バッファワーカーが一時的に保持可能な最大バイト数です。バッファワーカーはデータを一時保存し、効率的にデータストリームを処理します。システム性能やデータ転送要件に応じて調整してください。 | `256` MB      |
| **Query Mode**                | リクエストモードを `synchronous` または `asynchronous` から選択し、メッセージ送信の最適化を図れます。非同期モードでは Snowflake への書き込みが MQTT メッセージパブリッシュをブロックしませんが、クライアントがメッセージ到達前に受信する可能性があります。 | `Asynchronous`|
| **Batch Size**                | EMQX から Snowflake へ一度に転送するデータバッチの最大サイズです。サイズ調整により転送効率を最適化できます。<br />`1` に設定するとバッチ化せず個別送信となります。 | `100`         |
| **Inflight Window**           | 送信済みで応答・アック待ちのリクエスト数の最大値を制御します。<br />`Request Mode` が `asynchronous` の場合に重要です。同一 MQTT クライアントからのメッセージを厳密に順序処理したい場合は `1` に設定してください。 | `100`         |
