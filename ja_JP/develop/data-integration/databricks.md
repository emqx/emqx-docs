---
description: "MQTTペイロードをS3の外部ロケーションに書き込み、DatabricksからJSONファイルをクエリします。EMQXはこの経路にAmazon S3コネクターを使用します。"
---

# DatabricksでMQTTメッセージをクエリする

EMQXはMQTTペイロードをJSONファイルとしてS3に書き込みます。このガイドでは、それらのファイルをDatabricksでアクセス可能にし、Notebookでテストメッセージをクエリする方法を説明します。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- Databricksワークスペース、書き込み可能なS3プレフィックス、およびクエリIDにアクセス権を付与したUnity Catalogの外部ロケーションを準備します。別のテスト用宛先とそれにアクセス可能な認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可します。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別コンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能と仮定しています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## S3外部ロケーションの準備

このセットアップではDatabricksの3つの概念を使用します。

- **Workspace** はDatabricksリソースにアクセスし、Notebookを実行する場所です。
- Unity Catalogの**External Location**はS3パスとストレージ認証情報を紐付けます。このロケーションへのアクセス権があれば、Databricksからそのパスのファイルをクエリできます。
- **Storage Credential**はDatabricksがクラウドストレージにアクセスするための認証情報です。

1. AWSアカウントで、このテスト専用のプライベートバケットまたはプレフィックスを作成します。以下の例では`s3://emqx-docs-example/emqx-iot-data-new/`を使用しています。`emqx-docs-example`はご自身のバケット名に置き換えてください。
2. EMQXのAWSアイデンティティに、そのプレフィックスへのアップロード権限を付与します。
3. Databricksで**Catalog** > **Govern** > **External locations**に移動します。

   ![GovernメニューのExternal locationsを開く](./assets/databricks-external-locations.png)

4. **Create location**をクリックし、**External location name**を入力、**Storage type**に**S3**を選択、テスト用S3パスを**URL**に入力、パスを読み取れる**Storage credential**を選択します。クエリIDにロケーションへのアクセス権を付与してください。詳細は[外部ロケーションの作成](https://docs.databricks.com/aws/en/connect/unity-catalog/cloud-storage/external-locations)を参照してください。

   ![S3外部ロケーション作成のフィールド](./assets/databricks-create-external-locations.png)

5. この外部ロケーションを使用可能なコンピュートを選択します。EMQXの設定前にストレージ認証情報がパスを読み取れることを確認してください。

EMQXはS3を通じて通常のファイルを書き込みます。この手順では管理されたDeltaテーブルの作成やDatabricks内部のワークスペースストレージへの直接書き込みは行いません。

## コネクターの作成

1. ダッシュボードの**Integration** -> **Connectors**ページに移動します。
2. 右上の**Create**ボタンをクリックします。
3. コネクタータイプとして**Amazon S3**を選択し、**Next**をクリックします。
4. コネクター名を入力します。名前は英数字で始まり、英数字、ハイフン、アンダースコアを含めることができます。例では`my-databricks`と入力します。
5. 接続情報を入力します：
   - **Host**：対象S3バケットのあるAWSリージョンのS3エンドポイントを`s3.{region}.amazonaws.com`形式で入力します。
   - **Port**：`443`を入力しTLSを有効にします。
   - **Access Key ID**と**Secret Access Key**：[S3外部ロケーションの準備](#s3外部ロケーションの準備)でアップロード権限を付与したAWS認証情報を入力します。
6. 残りの設定はデフォルト値を使用します。
7. **Create**をクリックする前に、**Test Connectivity**をクリックしてEMQXがS3サービスに接続できるか確認できます。
8. **Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

## Amazon S3シンク付きルールの作成

1. ダッシュボードで **Integration** -> **Rules** に移動し、**Create** をクリックします。

2. ルールIDを入力し、SQLエディターに以下のルールSQLを入力します：

   ```sql
   SELECT
     *
   FROM
       "t/#"
   ```

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使ってルールを確認してください。

3. 右側の**+ Add Action**をクリックします。**Add Action**パネルで、**Type of Action**ドロップダウンから`Amazon S3`を選択し、**Action**はデフォルトの`Create Action`のままにします。

4. **Connectors**ドロップダウンから先ほど作成した`my-databricks`コネクターを選択します。ドロップダウン横の作成ボタンでポップアップから新規コネクターを素早く作成することも可能です。必要な設定項目は[コネクターの作成](#コネクターの作成)を参照してください。

5. シンクの名前と任意で説明を入力します。

6. **Bucket**に`emqx-docs-example`を入力します。このフィールドは`${var}`形式のプレースホルダーもサポートしますが、対応するバケットがS3に存在することを確認してください。

7. オブジェクトはプライベートのままにし、バケットのアクセス制御を使用します。バケットが**Bucket owner enforced**を使用している場合は**ACL**フィールドを空にしてください。

8. **Upload Method**を選択します：

   - **Direct Upload**：ルールがトリガーされるたびに、設定されたオブジェクトキーと内容に従ってデータを直接S3にアップロードします。バイナリや大きなテキストデータの保存に適しています。
   - **Aggregated Upload**：複数のルールトリガー結果を1つのファイル（例：CSV）にまとめてS3にアップロードします。構造化データの保存に適し、ファイル数を減らし書き込み効率を向上させます。

   設定項目はアップロード方法により異なります。選択した方法に従って設定してください。

   :::: tabs type

   ::: tab Direct Upload

   Direct Uploadで設定する項目：

   - **Object Key**：バケット内のオブジェクトの保存場所を指定します。`${var}`形式のプレースホルダーをサポートし、`/`でディレクトリ指定も可能です。ここでは`emqx-iot-data-new/${clientid}_${timestamp}.json`と入力します。`${clientid}`はクライアントID、`${timestamp}`はメッセージのタイムスタンプです。
   - **Object Content**：デフォルトで全フィールドを含むJSONテキスト形式です。`${var}`形式のプレースホルダーをサポートします。ここでは`${payload}`を入力し、メッセージ本文をオブジェクト内容として使用します。

   :::

   ::: tab Aggregate Upload

   Aggregate Uploadで設定する項目：

   - **Object Key**：オブジェクトの保存パスを指定します。以下の変数が使用可能です：

     - **`${action}`**：アクション名（必須）。
     - **`${node}`**：アップロードを行うEMQXノード名（必須）。
     - **`${datetime.{format}}`**：集約開始日時。`{format}`で指定した形式（必須）：
       - **`${datetime.rfc3339utc}`**：UTC形式のRFC3339日時。
       - **`${datetime.rfc3339}`**：ローカルタイムゾーン形式のRFC3339日時。
       - **`${datetime.unix}`**：Unixタイムスタンプ。
     - **`${datetime_until.{format}}`**：集約終了日時。上記と同様のフォーマット指定。
     - **`${sequence}`**：同一時間間隔内の集約アップロードの連番（必須）。

   - **Aggregation Type**：シンクとDatabricksリーダーがサポートする形式を選択します。Parquet設定は[Parquetフォーマットオプション](s3.md#parquet-format-options)を参照してください。以下の形式はParquetスキーマ不要です。
     - `CSV`：カンマ区切りCSV形式でS3に書き込みます。
     - `JSON Lines`：[JSON Lines](https://jsonlines.org/)形式でS3に書き込みます。

   - **Column Order**（`CSV`選択時のみ）：ルール結果のカラム順をドロップダウンで調整します。

   - **Max Records**：最大レコード数に達した場合、1ファイルの集約を完了しアップロードします。

   - **Time Interval**：最大レコード数に達していなくても、指定時間経過で1ファイルの集約を完了しアップロードします。

   :::

   ::::

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

10. **Advanced Settings**を展開し、必要に応じて詳細設定を行います（任意）。詳細は[バッファと有効期限](delivery.md#buffers-and-expiry)を参照してください。

11. 残りの設定はデフォルト値を使用します。**Create**をクリックする前に、**Test Connectivity**をクリックしてシンクがS3サービスに接続できるか確認できます。

12. **Create**をクリックしてシンク作成を完了します。作成成功後、ルール作成画面に戻り、新しいシンクがルールのアクションに追加されます。

13. ルール作成画面で**Save**をクリックし、ルール作成全体を完了します。

## 配信の検証

1. 例として、**Direct Upload**、オブジェクトキー`emqx-iot-data-new/${clientid}_${timestamp}.json`、オブジェクト内容`${payload}`を使用します。

2. MQTTクライアントマシンで以下をパブリッシュします：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"databricks-001","temperature":25.6}'
   ```

3. Databricksの**Workspace**で**Create** > **Notebook**を選択します。外部ロケーションにアクセス可能なコンピュートをアタッチし、セルの言語を**SQL**に設定します。バケット名を置き換えて以下のクエリを実行します。

   ```sql
   SELECT * FROM json.`s3://emqx-docs-example/emqx-iot-data-new/`
   WHERE test_id = 'databricks-001';
   ```

   行に`temperature = 25.6`が含まれていることを確認してください。S3にファイルが存在するのにクエリで読み込めない場合は、Databricksのストレージ認証情報、外部ロケーションの権限、コンピュートアクセス、ファイル形式を確認してください。

## その他のアップロード形式

CSV、JSON Lines、Parquet、集約テンプレート、マルチパートサイズ、S3認証情報については[S3統合](s3.md)を参照してください。ファイル形式に合ったDatabricksリーダーを選択してください。

## レコードが届かない場合

ルールのマッチ数と失敗数を確認し、アクションの状態とエラー詳細をチェックしてください。ルールにマッチしない場合は、MQTTトピックがSQLフィルターと異なる可能性があります。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDをパブリッシュし、Databricksで確認してください。接続済みステータスだけでは配信を証明しません。

## クリーンアップ

まずテストルールを無効化し、次にそのアクションとこのテストでのみ使用したコネクターを削除します。共有の宛先や認証情報は他のアプリケーションで使用されている場合があるため削除しないでください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除するまで料金が発生し続けます。

## 配信と障害時の動作

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTパブリッシュ成功は、宛先での受理やアプリケーションでの消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をこれらの境界で計画してください。
