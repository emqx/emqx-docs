# SnowflakeへのMQTTデータ取り込み

[Snowflake](https://www.snowflake.com/en/) は、クラウドベースのデータプラットフォームであり、高いスケーラビリティと柔軟性を備えたデータウェアハウジング、分析、セキュアなデータ共有のソリューションを提供します。構造化データおよび半構造化データの処理に優れており、大量のデータを高速なクエリ性能で保存し、さまざまなツールやサービスとのシームレスな統合を実現しています。

本ページでは、EMQXとSnowflake間のデータ統合について詳しく紹介し、ルールおよびSinkの作成方法について実践的なガイダンスを提供します。

## 動作概要

EMQXにおけるSnowflakeデータ統合は、すぐに利用可能な機能であり、複雑なIoTビジネスワークフローを簡単にサポートできるように構成可能です。典型的なIoTアプリケーションでは、EMQXがデバイス接続とメッセージ送信を担うIoTプラットフォームとして機能し、Snowflakeはメッセージデータの取り込み、保存、分析を行うデータストレージおよび処理プラットフォームとして役割を果たします。

![snowflake-architecture](./assets/snowflake-architecture.png)

EMQXはルールエンジンとSinkを利用してデバイスイベントやデータをSnowflakeに転送します。エンドユーザーやアプリケーションはSnowflakeのテーブル内のデータにアクセスできます。具体的なワークフローは以下の通りです。

1. **デバイスのEMQXへの接続**: IoTデバイスはMQTTプロトコルを介して正常に接続されると、オンラインイベントをトリガーします。このイベントにはデバイスID、送信元IPアドレスなどの識別情報が含まれます。

2. **デバイスからのメッセージパブリッシュと受信**: デバイスは特定のトピックを通じてテレメトリやステータスデータをパブリッシュします。EMQXはこれらのメッセージを受信し、ルールエンジン内で比較処理を行います。

3. **ルールエンジンによるメッセージ処理**: 組み込みのルールエンジンは、トピックマッチングに基づいて特定のソースからのメッセージやイベントを処理します。対応するルールにマッチしたメッセージやイベントに対して、データフォーマット変換、特定情報のフィルタリング、コンテキスト情報の付加などの処理を行います。

4. **Snowflakeへの書き込み**: ルールはメッセージデータをSnowflakeに書き込むアクションをトリガーします。メッセージをファイルにバッチングしてStageとPipe経由でロードする（集約モード）か、Snowpipe Streaming APIを使ってリアルタイムにストリーミングする（ストリーミングモード）方法があります。

イベントやメッセージデータがSnowflakeに書き込まれた後は、以下のようなビジネスおよび技術的用途に活用できます。

- **データアーカイブ**: IoTデータをSnowflakeに安全に長期保存し、コンプライアンスや履歴データの利用を保証します。
- **データ分析**: Snowflakeのデータウェアハウジングおよび分析機能を活用し、リアルタイムまたはバッチ分析を行い、予知保全、運用インサイト、デバイス性能評価を可能にします。

## 特長と利点

EMQXでSnowflakeデータ統合を利用することで、以下の特長と利点が得られます。

- **メッセージ変換**: メッセージはEMQXのルール内で高度に処理・変換されてからSnowflakeに書き込まれるため、後続の保存や利用が容易になります。
- **柔軟なデータ操作**: Snowflake Sinkは、Snowflakeに書き込む特定のフィールドを選択可能で、ビジネスニーズに応じた効率的かつ動的な保存設定を実現します。
- **統合されたビジネスプロセス**: Snowflake Sinkにより、デバイスデータとSnowflakeの豊富なエコシステムアプリケーションを組み合わせ、データ分析やアーカイブなど多様なビジネスシナリオを実現します。
- **低コストの長期保存**: Snowflakeのスケーラブルなストレージ基盤は、従来のデータベースより低コストで長期データ保持に最適なソリューションを提供し、大量のIoTデータ保存に適しています。

これらの特長により、効率的で信頼性が高くスケーラブルなIoTアプリケーションを構築し、ビジネスの意思決定や最適化に役立てることが可能です。

## はじめる前に

本節では、EMQXでSnowflake Sinkを作成する前に必要な準備について説明します。

### 前提条件

- EMQXの[ルール](./rules.md)および[データ統合](./data-bridges.md)の基本概念の理解。
- 管理者権限を持つ動作中のSnowflakeアカウント。

### アップロードモードの選択

::: tip

最初にモードを選択してください。これにより、EMQXおよびSnowflake環境の設定方法が決まります。

:::

EMQXはSnowflakeへのデータ送信に以下の2つのモードをサポートしています。

| モード       | 説明                                                         | ODBC 必須か   |
| ---------- | ------------------------------------------------------------ | ------------- |
| 集約（Aggregated） | EMQXはMQTTメッセージをローカルファイルにバッファリングし、SnowflakeのStageにアップロードします。`COPY INTO`文で設定されたPipeが自動的にファイルをターゲットテーブルにロードします。詳細は[Snowflake Snowpipeドキュメント](https://docs.snowflake.com/en/user-guide/data-load-snowpipe-intro)を参照してください。 | はい          |
| ストリーミング（Streaming） | Snowpipe Streaming APIを介してリアルタイムにデータを送信し、行単位でSnowflakeテーブルに直接書き込みます。 | はい          |

### Snowflake ODBCドライバーの初期化

EMQXがSnowflakeと通信し、効率的にデータ転送を行うためには、Snowflake Open Database Connectivity（ODBC）ドライバーのインストールと設定が必要です。このドライバーはEMQXがSnowflakeのStageにデータを書き込むための通信ブリッジとして機能し、データの適切なフォーマット、認証、転送を保証します。

詳細は公式の[ODBCドライバー](https://docs.snowflake.com/en/developer-guide/odbc/odbc)ページおよび[ライセンス契約](https://sfc-repo.snowflakecomputing.com/odbc/Snowflake_ODBC_Driver_License_Agreement.pdf)を参照してください。

#### LinuxでのSnowflake ODBCドライバー初期化

EMQXはDebian系（Ubuntuなど）向けにSnowflake ODBCドライバーの迅速な導入と必要なシステム設定を行う[インストールスクリプト](https://github.com/emqx/emqx/blob/master/scripts/install-snowflake-driver.sh)を提供しています。

::: tip 注意

このスクリプトはテスト用であり、本番環境でのODBCドライバー設定方法の推奨ではありません。公式の[Linux向けインストール手順](https://docs.snowflake.com/en/developer-guide/odbc/odbc-linux)を参照してください。

:::

**インストールスクリプトの実行**

`scripts/install-snowflake-driver.sh`スクリプトをローカルにコピーし、`chmod a+x`で実行権限を付与してから`sudo`で実行します。

```bash
chmod a+x scripts/install-snowflake-driver.sh
sudo ./scripts/install-snowflake-driver.sh
```

スクリプトはSnowflake ODBCの`.deb`インストールパッケージ（例：`snowflake-odbc-3.4.1.x86_64.deb`）をカレントディレクトリにダウンロードし、ドライバーをインストール後、以下のシステム設定ファイルを更新します。

- `/etc/odbc.ini`: Snowflakeデータソース設定を追加
- `/etc/odbcinst.ini`: Snowflakeドライバーパスを登録

**設定例**

`/etc/odbc.ini`の内容確認：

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

`/etc/odbcinst.ini`の内容確認：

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

#### macOSでのSnowflake ODBCドライバー初期化

macOSでSnowflake ODBCドライバーをインストールおよび設定する手順は以下の通りです。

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

   - `~/.odbc.ini`ファイルを作成または更新し、ODBC接続を設定：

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

### ユーザーアカウント作成およびSnowflakeリソースのセットアップ

アップロードモードに関わらず、Snowflake環境においてユーザーアカウント、データベース、関連リソースを設定する必要があります。以下の認証情報は後でEMQXのコネクターおよびSink設定時に使用します。

| 項目名                 | 値                                                  | 説明                                                         |
| ---------------------- | --------------------------------------------------- | ------------------------------------------------------------ |
| データソース名（DSN）  | `snowflake`（集約モードのみ）                       | `/etc/odbc.ini`に設定したODBC DSN。集約アップロードで使用。 |
| ユーザー名             | `snowpipeuser`                                      | Snowflake接続認証用ユーザー。適切な権限を持つ必要あり。      |
| パスワード             | `Snowpipeuser99`                                    | キーペア認証使用時は省略可能。                                |
| データベース名         | `testdatabase`                                      | 対象テーブルが存在するSnowflakeデータベース。                |
| スキーマ               | `public`                                            | データベース内のスキーマ。テーブルやパイプが存在する場所。    |
| ステージ（集約モード） | `emqx`                                              | データ取り込み前にファイルを保持するSnowflakeステージ。      |
| パイプ（集約モード）   | `emqx`                                              | ステージからテーブルへデータをロードするパイプ。              |
| パイプ（ストリーミング） | `emqxstreaming`                                    | Snowpipe Streaming APIでデータを取り込むためのパイプ。        |
| プライベートキー       | PEM全体の内容または`file://<path to snowflake_rsa_key.private.pem>` | API認証用JWT署名に使うRSA秘密鍵。EMQX 6.1.6以降は名前空間内のストリーミングコネクターや集約SinkでPEM全体を使用。 |

#### RSAキーペアの生成（集約モードは任意）

Snowflakeは複数の認証方法をサポートしています。EMQXでの認証方法はアップロードモードと接続設定に依存します。

| アップロードモード | 認証オプション                                                 | キーペア必須か |
| ----------------- | ------------------------------------------------------------ | ------------- |
| ストリーミング（HTTPS） | RSAキーペア + JWT（唯一のサポート認証方式）                 | 必須          |
| 集約（ODBC）       | ユーザー名/パスワード（DSNまたはEMQX経由）<br>RSAキーペア + JWT（任意、EMQX内で設定） | 任意          |

キーペア認証はストリーミングモードで必須であり、EMQXはJWTに署名してSnowflake Streaming APIへ安全に認証します。

集約モードではユーザー名/パスワードまたはRSAキーペアのいずれかを使用可能です。認証情報の提供方法は以下の通りです。

- DashboardのEMQXコネクター設定でユーザー名とパスワードを直接入力。
- キーペア認証時は秘密RSAキーのパスを指定。
- EMQXにどちらも設定しない場合は、Linuxの`/etc/odbc.ini`やmacOSの`~/.odbc.ini`などシステムのODBC DSNに正しく設定されていることを確認。

::: tip

パスワードかプライベートキーのいずれか一方を使用してください。両方は使用しません。

EMQXにどちらも設定しない場合、コネクターは`/etc/odbc.ini`の認証情報を参照します。

:::

**例：ユーザー名/パスワードを使った`/etc/odbc.ini`**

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

> この方法により、EMQXは設定内で`DSN`（`snowflake`）を参照し、認証情報を直接含める必要がなくなります。

**キーペア認証を使う場合**

RSAキーペア認証を使用する場合（例：ストリーミングモード）、以下のコマンドで鍵を生成します。

```bash
# 秘密鍵生成
openssl genrsa 2048 | openssl pkcs8 -topk8 -inform PEM -out snowflake_rsa_key.private.pem -nocrypt

# 公開鍵生成
openssl rsa -in snowflake_rsa_key.private.pem -pubout -out snowflake_rsa_key.public.pem
```

EMQXがキーペア認証を使う場合（集約・ストリーミング両モード対応）：

- EMQXは秘密RSA鍵でJWTに署名し、安全で検証可能なIDトークンを生成。
- Snowflakeは公開鍵でトークンの署名を検証。

詳細は[キーペア認証とキーペアローテーション](https://docs.snowflake.com/en/user-guide/key-pair-auth)を参照してください。

#### SQLでSnowflakeリソースをセットアップ

RSAキーペア生成後、`aggregated`または`streaming`取り込み用に必要なSnowflakeオブジェクトをSQLで作成します。

対象は以下を含みます。

- データベースとテーブルの作成
- ステージとパイプの作成（集約用）
- ストリーミングパイプの作成（ストリーミング用）
- ユーザーとロールの作成および権限付与

1. SnowflakeコンソールでSQLワークシートを開き、以下のSQLを実行してデータベース、テーブル、ステージ、パイプを作成します。

   ```sql
   USE ROLE accountadmin;

   -- データ保存用データベース作成（存在しない場合）
   CREATE DATABASE IF NOT EXISTS testdatabase;

   -- MQTTデータ受け取り用テーブル作成
   CREATE OR REPLACE TABLE testdatabase.public.emqx (
       clientid STRING,
       topic STRING,
       payload STRING,
       publish_received_at TIMESTAMP_LTZ
   );

   -- ファイルアップロード用Snowflakeステージ作成（集約モードのみ）
   CREATE STAGE IF NOT EXISTS testdatabase.public.emqx
   FILE_FORMAT = (TYPE = CSV PARSE_HEADER = TRUE FIELD_OPTIONALLY_ENCLOSED_BY = '"')
   COPY_OPTIONS = (ON_ERROR = CONTINUE PURGE = TRUE);

   -- ステージからコピーする集約モード用パイプ作成
   CREATE PIPE IF NOT EXISTS testdatabase.public.emqx AS
   COPY INTO testdatabase.public.emqx
   FROM @testdatabase.public.emqx
   MATCH_BY_COLUMN_NAME = CASE_INSENSITIVE;

   -- ストリーミングモード用パイプ作成（直接取り込み）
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

   - パイプ内の`COPY INTO`により、Snowflakeはステージまたはストリーミングデータを自動的にテーブルにロードします。
   - ストリーミングパイプの`$1:field`構文は、EMQX経由で取り込まれたJSONペイロードからフィールドを抽出します。

2. EMQXが認証に使う専用ユーザー（例：`snowpipeuser`）を作成し、RSA公開鍵をバインドします。

   ```sql
   -- ユーザーアカウント作成
   CREATE USER IF NOT EXISTS snowpipeuser
       PASSWORD = 'Snowpipeuser99'
       MUST_CHANGE_PASSWORD = FALSE;

   -- RSA公開鍵をユーザーに設定
   ALTER USER snowpipeuser SET RSA_PUBLIC_KEY = '
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_1>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_2>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_3>
   <YOUR_PUBLIC_KEY_CONTENTS_LINE_4>
   ';
   ```

   ::: tip

   PEMファイルの`-----BEGIN PUBLIC KEY-----`および`-----END PUBLIC KEY-----`の行は削除し、残りの内容を改行を保持して含めてください。

   :::

   この鍵はSnowflakeユーザーにアップロードされ、Snowflake内部に保存されます。

3. Snowflakeリソース管理用のロールを作成し、ユーザーに割り当てます。

   ```sql
   CREATE OR REPLACE ROLE snowpipe;

   -- データベースおよびスキーマの使用権限付与
   GRANT USAGE ON DATABASE testdatabase TO ROLE snowpipe;
   GRANT USAGE ON SCHEMA testdatabase.public TO ROLE snowpipe;
   GRANT INSERT, SELECT ON testdatabase.public.emqx TO ROLE snowpipe;

   -- 集約モード用にステージとパイプの権限付与
   GRANT READ, WRITE ON STAGE testdatabase.public.emqx TO ROLE snowpipe;
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqx TO ROLE snowpipe;

   -- ストリーミングモード用にストリーミングパイプの権限付与
   GRANT OPERATE, MONITOR ON PIPE testdatabase.public.emqxstreaming TO ROLE snowpipe;

   -- ユーザーにロールを割り当て、デフォルトに設定
   GRANT ROLE snowpipe TO USER snowpipeuser;
   ALTER USER snowpipeuser SET DEFAULT_ROLE = snowpipe;
   ```

## 集約モード用Snowflakeコネクターの作成

Snowflake Sinkで集約アップロードモードを使用する場合、Snowflake環境との接続を確立するためにSnowflakeコネクターを作成します。このコネクターはODBC（DSN経由）を使用してStageを介して接続します。

1. ダッシュボードの **Integration** -> **Connector** ページに移動します。

2. 右上の **Create** ボタンをクリックします。

3. コネクタータイプで **Snowflake** を選択し、次へ進みます。

4. コネクター名を英数字の組み合わせで入力します。ここでは `my-snowflake` と入力します。

5. 接続情報を入力します。

   - **Server Host**: SnowflakeのエンドポイントURL。通常は `<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com` の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>` はご自身のSnowflakeインスタンスに合わせて置き換えてください。

   - **Account**: Snowflakeコンソールで確認できる、Snowflake組織IDとアカウント名をハイフン（`-`）で区切った文字列。

   - **Data Source Name (DSN)**: ODBCドライバー設定時に`.odbc.ini`で設定した`snowflake`を入力。

   - **Username**: 前述の設定で作成した`snowpipeuser`を入力。

   - **Password**: SnowflakeへのODBC接続でユーザー名/パスワード認証を使用する場合のパスワード。任意入力です。

     - ここにパスワード（例：`Snowpipeuser99`）を入力するか、

     - `/etc/odbc.ini`に設定するか、

     - キーペア認証を使用する場合は空欄にします。

       ::: tip

       認証にはパスワードかプライベートキーのいずれか一方を使用してください。両方は使用しません。ここにどちらも設定しない場合は`/etc/odbc.ini`の認証情報を確認してください。

       :::

   - **Private Key Path**: ODBC経由でSnowflake認証に使うRSA秘密鍵の絶対パス。クラスタの全ノードで同じパスである必要があります。例：`/etc/emqx/certs/snowflake_rsa_key.private.pem`

   - **Private Key Password**: 秘密鍵が暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した場合は空欄。

   - **Proxy**: HTTPプロキシ経由でSnowflakeに接続する場合の設定。HTTPSプロキシは非対応。デフォルトはプロキシなし。プロキシを有効にするには`Enable Proxy`を選択し、以下を入力。

     - **Proxy Host**: プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**: プロキシサーバーのポート番号。

6. 暗号化接続を有効にする場合は、**Enable TLS** トグルをオンにします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。ストリーミングモードではHTTPS通信のためTLS必須です。

7. 詳細設定（任意）：[詳細設定](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeへの接続確認が可能です。

9. **Create**ボタンをクリックし、コネクター作成を完了します。

これでコネクター作成が完了し、続けてルールとSinkを作成してSnowflakeへのデータ書き込みを指定できます。

## Snowflakeストリーミングコネクターの作成

Snowflake Sinkでストリーミングアップロードモードを使用する場合、Snowflake環境との接続を確立するためにSnowflakeストリーミングコネクターを作成します。このコネクターはHTTPSおよびSnowpipe Streaming REST APIを使用します。

1. ダッシュボードの **Integration** -> **Connector** ページに移動します。

2. 右上の **Create** ボタンをクリックします。

3. コネクタータイプで **Snowflake Streaming** を選択し、次へ進みます。

4. コネクター名を英数字の組み合わせで入力します。ここでは `my-snowflake-streaming` と入力します。

5. 接続情報を入力します。

   - **Server Host**: SnowflakeのエンドポイントURL。通常は `<Your Snowflake Organization ID>-<Your Snowflake Account Name>.snowflakecomputing.com` の形式です。`<Your Snowflake Organization ID>-<Your Snowflake Account Name>` はご自身のSnowflakeインスタンスに合わせて置き換えてください。

   - **Account**: Snowflakeコンソールで確認できる、Snowflake組織IDとアカウント名をハイフン（`-`）で区切った文字列。

   - **Pipe User**: 対象Pipeを操作できる権限を持つSnowflakeユーザー名。例：`snowpipeuser`。`OPERATE`および`MONITOR`権限が必要。

   - **Private Key Path**: EMQXがSnowflake API認証用JWTに署名するためのRSA秘密鍵。EMQX 6.1.6以降は名前空間内のコネクター設定でPEM形式の秘密鍵全文を貼り付けます。グローバル設定では`file://`参照（例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`）も可能。

   - **Private Key Password**: 秘密鍵が暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した場合は空欄。

   - **Proxy**: HTTPプロキシ経由でSnowflakeに接続する場合の設定。HTTPSプロキシは非対応。デフォルトはプロキシなし。プロキシを有効にするには`Enable Proxy`を選択し、以下を入力。

     - **Proxy Host**: プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**: プロキシサーバーのポート番号。

6. 暗号化接続を有効にする場合は、**Enable TLS** トグルをオンにします。TLS接続の詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。ストリーミングモードではHTTPS通信のためTLS必須です。

7. 詳細設定（任意）：[詳細設定](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSnowflakeへの接続確認が可能です。

9. **Create**ボタンをクリックし、コネクター作成を完了します。

これでコネクター作成が完了し、続けてルールとSinkを作成してSnowflakeへのデータ書き込みを指定できます。

## Snowflake Sinkを使ったルールの作成

本節では、EMQXでルールを作成し、メッセージ（例：ソースMQTTトピック`t/#`）を処理して、処理結果を設定済みのSnowflake Sinkを通じてSnowflakeに書き込む方法を示します。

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

   ::: tip

   SQLに不慣れな場合は、**SQL Examples**や**Enable Debug**をクリックしてルールSQLの学習やテストが可能です。

   :::

   ::: tip

   Snowflake連携では、選択するフィールドがSnowflakeのテーブルのカラム数および名前と完全に一致していることが重要です。余分なフィールドを追加したり`*`を使って選択しないでください。

   :::

4. ルールにアクションを追加し、Sinkを設定します。

   - 集約アップロードモードでSnowflakeに書き込みたい場合は、[集約アップロードモードでSnowflake Sinkを追加する](#add-snowflake-sink-with-aggregated-upload-mode)を参照してください。

   - ストリーミングアップロードモードでSnowflakeに書き込みたい場合は、[ストリーミングアップロードモードでSnowflake Sinkを追加する](#add-snowflake-sink-with-streaming-upload-mode)を参照してください。

5. アクション追加後、**Action Outputs**セクションに新しく追加されたSinkが表示されます。**Create Rule**ページで**Save**ボタンをクリックし、ルール作成を完了します。

これでルールが正常に作成されました。**Rules**ページで新規ルールを確認でき、**Actions (Sink)** タブで新しいSnowflake Sinkを確認できます。

また、**Integration** -> **Flow Designer**をクリックするとトポロジーが表示され、トピック`t/#`のメッセージがルール`my_rule`で解析されてSnowflakeに書き込まれる様子を視覚的に確認できます。

### 集約アップロードモードでSnowflake Sinkを追加する

本節では、ルールにSinkを追加して集約アップロードモードで処理結果をSnowflakeに書き込む方法を示します。このモードは複数のルールトリガー結果を単一ファイル（例：CSVファイル）にまとめてSnowflakeにアップロードするため、ファイル数を減らし書き込み効率を向上させます。

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新規Sinkを作成してルールに追加します。

3. Sinkの名前（例：`snowflake_sink`）と簡単な説明を入力します。

4. 先に作成した`my-snowflake`コネクターを**Connectors**ドロップダウンから選択します。ドロップダウン横の作成ボタンをクリックするとポップアップで新規コネクター作成も可能です。必要な設定パラメーターは[集約モード用Snowflakeコネクターの作成](#create-a-snowflake-connector-for-aggregated-mode)を参照してください。

5. 集約アップロードモードの設定を行います。

   - **Database Name**: `testdatabase` を入力。EMQXデータ保存用に作成したSnowflakeデータベース。

   - **Schema**: `public` を入力。`testdatabase`内のデータテーブルがあるスキーマ。

   - **Stage**: `emqx` を入力。Snowflakeで作成したデータロード前のステージ。

   - **Pipe**: `emqx` を入力。ステージからテーブルへのロードを自動化するパイプ。

   - **Pipe User**: `snowpipeuser` を入力。パイプ管理権限を持つSnowflakeユーザー。

   - **Private Key**: パイプユーザーがSnowflakeパイプに安全にアクセスするためのRSA秘密鍵。

     - **プレーンテキスト**: PEM形式の秘密鍵全文を文字列として直接貼り付け。EMQX 6.1.6以降は名前空間内Sink設定でこの形式を使用。

     - **ファイルパス**: グローバル設定のSinkでは`file://`プレフィックス付きで秘密鍵ファイルのパスを指定。例：`file:///etc/emqx/certs/snowflake_rsa_key.private.pem`。クラスタ全ノードで同一パスかつEMQX実行ユーザーに読み取り権限が必要。詳細は[ファイルからシークレットを読み込む](../../guides/configuration/secret-from-file.md)を参照。

   - **Private Key Password**: 秘密鍵が暗号化されている場合の復号パスワード。OpenSSLの`-nocrypt`オプションで生成した場合は空欄。

   - **Aggregation Upload Format**: 現状`csv`のみ対応。データはカンマ区切りCSV形式でSnowflakeにステージングされます。

   - **Column Order**: ドロップダウンからカラムの並び順を選択。生成されるCSVファイルは選択したカラム順にソートされ、未選択カラムはアルファベット順に続きます。

   - **Max Records**: 集約をトリガーする最大レコード数。例：`1000`に設定すると1000件集まった時点でアップロードされ、時間間隔はリセットされます。

   - **Time Interval**: 集約を行う時間間隔（秒）。例：`60`に設定すると最大レコード数に達していなくても60秒ごとにアップロードされ、最大レコード数はリセットされます。

   - **Proxy**: HTTPプロキシ経由でSnowflakeに接続する場合の設定。HTTPSプロキシは非対応。デフォルトはプロキシなし。プロキシを有効にするには`Enable Proxy`を選択し、以下を入力。

     - **Proxy Host**: プロキシサーバーのホスト名またはIPアドレス。

     - **Proxy Port**: プロキシサーバーのポート番号。

6. **フォールバックアクション（任意）**: メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義可能です。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

7. **詳細設定**を展開し、必要に応じて高度な設定を行います（任意）。詳細は[詳細設定](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSinkがSnowflakeサーバーに接続できるかテスト可能です。

9. **Create**ボタンをクリックし、Sink作成を完了します。作成成功後、ルール作成画面に戻り、新規Sinkがルールアクションに追加されます。

### ストリーミングアップロードモードでSnowflake Sinkを追加する

本節では、ルールにSinkを追加してストリーミングアップロードモードで処理結果をSnowflakeに書き込む方法を示します。このモードはSnowpipe Streaming APIを使ったリアルタイム取り込みを可能にします。

1. **Create Rule**ページの**Action Outputs**セクションで**Add Action**をクリックし、ルールにアクションを追加します。

2. **Action Type**ドロップダウンから`Snowflake Streaming`を選択し、**Action**はデフォルトの`Create Action`のままか、既存のSnowflakeアクションを選択します。ここでは新規Sinkを作成してルールに追加します。

3. Sinkの名前（例：`snowflake_sink_streaming`）と簡単な説明を入力します。

4. 先に作成した`my-snowflake-streaming`コネクターをコネクタードロップダウンから選択します。ドロップダウン横の作成ボタンをクリックするとポップアップで新規コネクター作成も可能です。必要な設定パラメーターは[Snowflakeストリーミングコネクターの作成](#create-a-snowflake-streaming-connector)を参照してください。

5. ストリーミングアップロードモードの設定を行います。

   - **Database Name**: `testdatabase` を入力。EMQXデータ保存用に作成したSnowflakeデータベース。

   - **Schema**: `public` を入力。`testdatabase`内のデータテーブルがあるスキーマ。

   - **Pipe**: `emqxstreaming` を入力。SQL文で作成したSnowflakeストリーミングパイプの名前。Snowflakeで定義した名前と完全一致させる必要があります。

   - **HTTP Pipelining**: レスポンスを待たずに送信可能なHTTPリクエストの最大数。デフォルトは`100`。

   - **Connect Timeout**: Snowflakeへの接続確立を試みる最大時間（秒）。デフォルトは`15`秒。

   - **Connection Pool Size**: EMQXがこのSink用にSnowflakeとの同時接続数の最大値。デフォルトは`8`。

   - **Max Inactive**: アクティビティなしでHTTPクライアントが再接続を試みるまでの最大時間（秒）。EMQX 6.0.4以降、レスポンス待ちで60秒間リクエスト送信がない場合に再接続します。60秒より長い値を設定すると優先されます。レスポンスが60秒以上かかる場合は、最大応答時間以上に設定してください。デフォルトは`10`秒。

6. **フォールバックアクション（任意）**: メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義可能です。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

7. **詳細設定**を展開し、必要に応じて高度な設定を行います（任意）。詳細は[詳細設定](#advanced-settings)を参照してください。

8. **Create**をクリックする前に、**Test Connectivity**でSinkがSnowflakeサーバーに接続できるかテスト可能です。

9. **Create**ボタンをクリックし、Sink作成を完了します。作成成功後、ルール作成画面に戻り、新規Sinkがルールアクションに追加されます。

## ルールのテスト

本節では、設定したルールのテスト方法を示します。

### テストメッセージのパブリッシュ

MQTTクライアントMQTTXを使い、トピック`t/1`にメッセージをパブリッシュします。

```bash
mqttx pub -i emqx_c -t t/1 -m '{ "msg": "Hello Snowflake" }'
```

複数回繰り返して複数のテストメッセージを生成してください。

### Snowflake内のデータ確認

テストメッセージ送信後、Snowflakeにデータが正常に書き込まれたかを確認します。

1. SnowflakeのWebインターフェースにログインします。

2. Snowflakeコンソールで以下のSQLを実行し、ルールで書き込まれた`emqx`テーブルのデータを確認します。

   ```
   SELECT * FROM testdatabase.public.emqx;
   ```

   `clientid`、`topic`、`payload`、`publish_received_at`などのフィールドを含む全レコードが表示されます。

3. 送信したテストメッセージ（例：`{ "msg": "Hello Snowflake" }`）や、トピック、タイムスタンプなどのメタデータが確認できます。

## 詳細設定

本節では、Snowflake Sinkの高度な設定オプションについて説明します。ダッシュボードのSink設定画面で**Advanced Settings**を展開し、用途に応じて以下のパラメーターを調整できます。

| 項目名                         | 説明                                                         | デフォルト値    |
| ------------------------------ | ------------------------------------------------------------ | --------------- |
| **Buffer Pool Size**            | EMQXとSnowflake間のデータフローを管理するバッファワーカーの数を指定します。これらのワーカーはデータを一時的に保持・処理し、送信前のパフォーマンス最適化とスムーズなデータ転送に重要です。 | `16`            |
| **Request TTL**                 | バッファに入ったリクエストが有効とみなされる最大時間（秒）です。リクエストがこのTTLを超えてバッファに留まるか、Snowflakeからの応答やアックがタイムリーに得られない場合、リクエストは期限切れとみなされます。 | `45`            |
| **Health Check Interval**       | SinkがSnowflakeとの接続状態を自動的にヘルスチェックする間隔（秒）を指定します。 | `15`            |
| **Health Check Interval Jitter**| 複数ノードが同時にヘルスチェックを開始するのを防ぐため、基本間隔に加える一様ランダム遅延（ミリ秒）です。複数のアクションやソースが同じコネクターを共有する場合に有効です。 | `0`             |
| **Health Check Timeout**        | コネクターがSnowflake接続のヘルスチェックを行う際のタイムアウト時間（秒）を指定します。 | `60`            |
| **Max Buffer Queue Size**       | Snowflake Sinkの各バッファワーカーが保持可能な最大バイト数です。バッファワーカーはデータを一時的に保持し、効率的なデータストリーム処理を行います。システム性能やデータ転送要件に応じて調整してください。 | `256` MB        |
| **Query Mode**                  | メッセージ送信の最適化のため、`synchronous`または`asynchronous`のリクエストモードを選択できます。非同期モードではSnowflakeへの書き込みがMQTTメッセージパブリッシュをブロックしませんが、クライアントがSnowflake到達前にメッセージを受け取る可能性があります。 | `Asynchronous`  |
| **Batch Size**                  | EMQXからSnowflakeへ一度に送信するデータバッチの最大サイズです。サイズ調整により転送効率と性能を最適化できます。<br />`1`に設定するとレコードを個別送信し、バッチ化しません。 | `100`           |
| **Inflight Window**             | 送信済みで応答やアックをまだ受け取っていない「インフライト」キューリクエストの最大数を制御します。<br/>`Request Mode`が`asynchronous`の場合、同一MQTTクライアントからのメッセージを厳密に順序処理したい場合は`1`に設定してください。 | `100`           |
