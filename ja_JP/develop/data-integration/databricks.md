---
description: "MQTT ペイロードを S3 の外部ロケーションに書き込み、Databricks から JSON ファイルをクエリします。この方法では EMQX の Amazon S3 コネクターを使用します。"
---

# Databricks で MQTT メッセージをクエリする

EMQX は MQTT ペイロードを JSON ファイルとして S3 に書き込みます。このガイドでは、Databricks からこれらのファイルにアクセスできるように設定し、Notebook でテストメッセージをクエリする方法を説明します。

<a id="before-you-begin"></a>

## 前提条件

- 既存の EMQX Enterprise 環境と、コネクター、ルール、アクション（Sink）を作成できる Dashboard アカウント。
- Databricks ワークスペース、書き込み可能な S3 プレフィックス、およびクエリを実行する ID にアクセスを許可する Unity Catalog の外部ロケーションを用意します。独立したテスト用の転送先と、それにアクセスできる認証情報を使用してください。
- このデータ統合を実行するすべての EMQX ノードからの接続を許可します。コネクターの `127.0.0.1` は EMQX ノードまたはコンテナ自体を指します。別のコンテナには共有ネットワークとサービス名を使用し、ホスト上のサービスにはコンテナからアクセス可能なアドレスを使用します。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドでは EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。環境が異なる場合はリスナーのアドレス、TLS 設定、認証情報を指定してください。

<a id="prepare-an-s3-external-location"></a>

## S3 外部ロケーションを準備する

このセットアップでは、Databricks の 3 つの概念を使用します。

- **Workspace**（ワークスペース）は Databricks のリソースにアクセスし、Notebook を実行する場所です。
- Unity Catalog の **External Location**（外部ロケーション）は S3 パスとストレージ認証情報を関連付けます。外部ロケーションへのアクセス権があれば、Databricks からそのパスのファイルをクエリできます。
- **Storage Credential**（ストレージ認証情報）は Databricks にクラウドストレージへのアクセスを許可します。

1. AWS アカウントでこのテスト専用のプライベートバケットまたはプレフィックスを作成します。以下の例では `s3://emqx-docs-example/emqx-iot-data-new/` を使用します。`emqx-docs-example` はすべて実際のバケット名に置き換えてください。
2. EMQX の AWS ID にそのプレフィックスへのアップロード権限を付与します。
3. Databricks で **Catalog** > **Govern** > **External locations** を開きます。

   ![Govern メニューから外部ロケーションを開く](./assets/databricks-external-locations.png)

4. **Create location** をクリックします。**External location name** を入力し、**Storage type** に **S3** を選択して、**URL** にテスト用 S3 パスを入力します。パスを読み取ることができる **Storage credential** を選択します。クエリを実行する ID にロケーションへのアクセス権を付与します。[外部ロケーションの作成](https://docs.databricks.com/aws/en/connect/unity-catalog/cloud-storage/external-locations)を参照してください。

   ![S3 外部ロケーションを作成するためのフィールド](./assets/databricks-create-external-locations.png)

5. この外部ロケーションを使用できるコンピューティングリソースを選択します。EMQX を設定する前に、ストレージ認証情報でパスを読み取れることを確認してください。

EMQX は S3 を介して通常のファイルを書き込みます。この手順ではマネージド Delta テーブルの作成や、Databricks の内部ワークスペースストレージへの直接の書き込みは行いません。

<a id="create-a-connector"></a>

## コネクターを作成する

1. Dashboard の **Integration** -> **Connectors** ページに移動します。
2. 右上の **Create** ボタンをクリックします。
3. コネクタータイプとして **Amazon S3** を選択し、**Next** をクリックします。
4. コネクター名を入力します。名前は英数字で始まり、英数字、ハイフン、アンダースコアを含めることができます。この例では `my-databricks` と入力します。
5. 接続情報を入力します。
   - **Host**: 対象の S3 バケットがある AWS リージョンの S3 エンドポイントを `s3.{region}.amazonaws.com` 形式で入力します。
   - **Port**: `443` を入力し、TLS を有効にします。
   - **Access Key ID** と **Secret Access Key**: [S3 外部ロケーションの準備](#prepare-an-s3-external-location)でアップロードが許可された ID の AWS アクセス認証情報を入力します。
6. 残りの設定はデフォルト値を使用します。
7. **Create** をクリックする前に、**Test Connectivity** をクリックして、EMQX が S3 サービスに接続できるか確認できます。
8. **Create** ボタンをクリックしてコネクターの設定を完了します。**Created Successfully** ダイアログが表示され、続けてルールを作成するか確認されます。**Create Rule** をクリックするとコネクターが事前選択された状態でルール作成に進めます。**Back To Connector List** をクリックするとコネクター一覧に戻り、後でルールを作成できます。

<a id="create-a-rule-with-amazon-s3-sink"></a>

## Amazon S3 Sink を使用したルールを作成する

1. 前の手順で **Create Rule** をクリックした場合、**Add Action** パネルが自動的に開き、**Type of Action** が `Amazon S3`、コネクターが事前選択された状態になります。手順 5 に進んでください。それ以外の場合は Dashboard の **Integration** -> **Rules** ページを開き、右上の **Create** をクリックします。

2. ルール ID を入力し、SQL エディターに以下のルール SQL を入力します。

   ```sql
   SELECT
     *
   FROM
       "t/#"
   ```

   [Dashboard の SQL テスト](rule-get-started.md#test-the-sql-before-adding-an-action)を使用してサンプルデータでルールを確認します。

3. 右側の **+ Add Action** をクリックします。**Add Action** パネルの **Type of Action** ドロップダウンから `Amazon S3` を選択し、**Action** ドロップダウンはデフォルトの `Create Action` のままにします。

4. 先ほど作成した `my-databricks` コネクターを **Connectors** ドロップダウンから選択します。ドロップダウンの横の作成ボタンをクリックすると、ポップアップで新しいコネクターを作成することもできます。必要な設定パラメーターについては[コネクターの作成](#create-a-connector)を参照してください。

5. Sink の名前と、必要に応じて説明を入力します。

6. **Bucket** に `emqx-docs-example` を入力します。このフィールドは `${var}` 形式のプレースホルダーにも対応していますが、対応するバケットが S3 に存在する必要があります。

7. オブジェクトはプライベートのままにして、バケットに設定されているアクセス制御を使用します。バケットで **Bucket owner enforced** を使用している場合は **ACL** フィールドを空にします。

8. **Upload Method** を選択します。

   - **Direct Upload**: ルールがトリガーされるたびに、設定済みのオブジェクトキーとコンテンツに従って S3 に直接データをアップロードします。この方法はバイナリデータや大容量のテキストデータの保存に適しています。
   - **Aggregated Upload**: 複数回のルール実行結果を 1 つのファイル（CSV ファイルなど）にまとめて S3 にアップロードします。構造化データの保存に適しており、ファイル数を削減し、書き込み効率を向上させることができます。

   アップロード方法によって設定パラメーターが異なります。選択した方法に応じて設定してください。

   :::: tabs type

   ::: tab Direct Upload

   直接アップロードでは次のフィールドを設定する必要があります。

   - **Object Key**: バケットにアップロードするオブジェクトの場所を指定します。`${var}` 形式のプレースホルダーに対応しており、`/` を使用して保存先のディレクトリを指定できます。この例では `emqx-iot-data-new/${clientid}_${timestamp}.json` を入力します。`${clientid}` はクライアント ID、`${timestamp}` はメッセージのタイムスタンプです。
   - **Object Content**: デフォルトはすべてのフィールドを含む JSON テキスト形式です。`${var}` 形式のプレースホルダーに対応しています。ここではメッセージ本文をオブジェクトの内容として使用するため `${payload}` と入力します。

   :::

   ::: tab Aggregate Upload

   集約アップロードでは次のパラメーターを設定する必要があります。

   - **Object Key**: オブジェクトの保存パスを指定します。次の変数を使用できます。

     - **`${action}`**: アクション名（必須）。
     - **`${node}`**: アップロードを行う EMQX ノード名（必須）。
     - **`${datetime.{format}}`**: 集約の開始日時。`{format}` 文字列で形式を指定します（必須）。
       - **`${datetime.rfc3339utc}`**: UTC 形式の RFC3339 日時。
       - **`${datetime.rfc3339}`**: ローカルタイムゾーン形式の RFC3339 日時。
       - **`${datetime.unix}`**: Unix タイムスタンプ。
     - **`${datetime_until.{format}}`**: 集約の終了日時。形式は上記と同じです。
     - **`${sequence}`**: 同じ時間間隔内の集約アップロードのシーケンス番号（必須）。

   - **Aggregation Type**: Sink と Databricks の読み取り側が対応しているフォーマットを選択します。Parquet の設定については [Parquet フォーマットのオプション](s3.md#parquet-format-options)を参照してください。以下のオプションでは Parquet スキーマは不要です。
     - `CSV`: データをカンマ区切りの CSV 形式で S3 に書き込みます。
     - `JSON Lines`: データを [JSON Lines](https://jsonlines.org/) 形式で S3 に書き込みます。

   - **Column Order**（Aggregation Type が `CSV` の場合のみ適用）: ドロップダウンでルール結果の列の順序を調整します。

   - **Max Records**: 最大レコード数に達した時点で 1 ファイル分の集約を完了し、アップロードします。

   - **Time Interval**: 指定された時間間隔に達すると、最大レコード数に達していなくても 1 ファイル分の集約を完了し、アップロードします。

   :::

   ::::

9. **Fallback Actions (Optional)**: メッセージ配信に失敗した場合の信頼性を高めるため、1 つ以上のフォールバックアクションを定義できます。詳細については[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

10. **Advanced Settings** を展開し、必要に応じて詳細設定のオプションを設定します（任意）。詳細については[バッファーと有効期限](delivery.md#buffers-and-expiry)を参照してください。

11. 残りの設定にはデフォルト値を使用します。**Create** をクリックする前に、**Test Connectivity** をクリックして Sink が S3 サービスに接続できるか確認できます。

12. **Create** ボタンをクリックして Sink の作成を完了します。作成に成功するとルール作成ページに戻り、新しい Sink がルールのアクションに追加されます。

13. ルール作成ページで **Save** ボタンをクリックしてルールの作成を完了します。

<a id="verify-delivery"></a>

## 配信を確認する

1. この例では **Direct Upload**、オブジェクトキー `emqx-iot-data-new/${clientid}_${timestamp}.json`、オブジェクト内容 `${payload}` を使用します。

2. MQTT クライアントマシンでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"databricks-001","temperature":25.6}'
   ```

3. Databricks の **Workspace** で **Create** > **Notebook** を選択します。外部ロケーションにアクセス可能なコンピューティングリソースをアタッチし、セルの言語を **SQL** に設定します。バケット名を置き換えて次のクエリを実行します。

   ```sql
   SELECT * FROM json.`s3://emqx-docs-example/emqx-iot-data-new/`
   WHERE test_id = 'databricks-001';
   ```

   行に `temperature = 25.6` が含まれることを確認します。ファイルが S3 に存在してもクエリで読み取れない場合は、Databricks のストレージ認証情報、外部ロケーションのアクセス権、コンピューティングリソースのアクセス権限、ファイル形式を確認してください。

<a id="other-upload-formats"></a>

## その他のアップロード形式

CSV、JSON Lines、Parquet、集約テンプレート、マルチパートサイズおよび S3 認証情報については [S3 データ統合](s3.md)を参照してください。ファイル形式に対応する Databricks の読み取り方法を選択します。

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ数と失敗数のカウンターを確認し、続いてアクションのステータスとエラーの詳細を確認します。マッチ数が 0 の場合は通常 MQTT トピックが SQL フィルターと異なっています。マッチするのに配信されない場合は、転送先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認します。原因を修正した後、**新しい**テスト ID をパブリッシュし、Databricks で確認します。接続済みというステータスだけでは配信が成功したことを確認できません。

<a id="clean-up"></a>

## クリーンアップ

最初にテストルールを無効にしてから、そのアクションとこのテスト専用のコネクターを削除します。作成したテストレコードやリソースのみを削除し、他のアプリケーションが使用する共有の転送先や認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除するまで料金が発生し続ける場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と障害時の動作

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTT パブリッシュの成功、転送先での受け入れ、アプリケーションでの消費はそれぞれ異なる確認ポイントです。各段階でのリトライ、重複、容量制限、復旧を考慮してください。
