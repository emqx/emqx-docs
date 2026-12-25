---
description: "MQTT ペイロードを iot-data コンテナ内の BLOB に書き込み、BLOB をダウンロードして内容を照合します。"
---

# MQTT メッセージを Azure Blob Storage に保存する

MQTT ペイロードを `iot-data` コンテナ内の BLOB に書き込み、BLOB をダウンロードして内容を照合します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- Azure Storage アカウント、プライベートコンテナ、アカウントキーを用意します。専用のテスト送信先と、そのアクセス権を持つ認証情報を使用します。
- このデータ統合を実行するすべての EMQX ノードから接続できるようにします。コネクター内の `127.0.0.1` は、その EMQX ノードまたはコンテナを指します。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホスト上のサービスの場合はコンテナからアクセスできるアドレスを使用します。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドは、そのマシンから EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。異なる場合は、使用するリスナーのアドレス、TLS 設定、認証情報を指定してください。

<a id="create-a-container-in-azure-storage"></a>

## Azure Storage にコンテナを作成する

1. Azure Storage にアクセスするには Azure サブスクリプションが必要です。サブスクリプションがない場合は、開始前に[無料アカウント](https://azure.microsoft.com/free/)を作成してください。

2. Azure Storage へのアクセスはすべてストレージアカウントを経由します。このクイックスタートでは [Azure portal](https://portal.azure.com/)、Azure PowerShell、Azure CLI のいずれかを使用してストレージアカウントを作成します。詳細は[ストレージアカウントの作成](https://learn.microsoft.com/en-us/azure/storage/common/storage-account-create)を参照してください。

3. Azure portal でストレージアカウントを開き、**Data storage** > **Containers** に移動します。**+ Container** を選択し、**Name** に `iot-data` を入力します。**Anonymous access level** は **Private (no anonymous access)** のままにして **Create** をクリックします。

   ![Azure portal でプライベートコンテナ iot-data を作成する](./assets/azure-storage-container-create.png)

4. **Security + networking** > **Access keys** に移動し、EMQX コネクターで使用する **Key** をコピーします。

<a id="create-a-connector"></a>

## コネクターの作成

1. ダッシュボードの **Integration** -> **Connector** ページに移動します。
2. ページ右上の **Create** ボタンをクリックします。
3. コネクターの種類として **Azure Blob Storage** を選択し、次に進みます。
4. 大文字、小文字、数字を組み合わせたコネクター名を入力します。ここでは `my-azure` を入力します。
5. 接続情報を入力します。
   - **Account Name**: ストレージアカウント名。
   - **Account Key**: 前の手順で取得したストレージアカウントキー。
6. **Create** をクリックする前に **Test Connectivity** をクリックし、コネクターが Azure Storage に接続できるか確認できます。
7. **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="create-a-rule-with-azure-blob-storage-sink"></a>

## Azure Blob Storage Sink を使用したルールの作成

1. ダッシュボードの **Integration** -> **Rules** ページに移動します。

2. ページ右上の **Create** ボタンをクリックします。

3. ルール ID `my_rule` を入力し、SQL エディターに以下のルール SQL を入力します。

   ```sql
   SELECT
     *
   FROM
       "t/#"
   ```

   [ダッシュボードの SQL テスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使用してルールを確認します。

4. アクションを追加し、**Action Type** ドロップダウンから `Azure Blob Storage` を選択します。アクションのドロップダウンはデフォルトの `create action` のままにするか、作成済みの Azure Blob Storage アクションを選択します。ここでは新しい Sink を作成してルールに追加します。

5. Sink の名前と説明を入力します。

6. コネクターのドロップダウンから先ほど作成した `my-azure` を選択します。ドロップダウンの隣にある作成ボタンをクリックして、ポップアップボックスで新しいコネクターをすぐに作成することもできます。必要な設定パラメーターは[コネクターの作成](#create-a-connector)を参照してください。

7. **Container** に `iot-data` を入力します。

8. **Upload Method** を選択します。2 つの方法の違いは以下のとおりです。

   - **Direct Upload**: ルールがトリガーされるたびに、あらかじめ設定されたオブジェクトキーと内容に従ってデータを Azure Blob Storage に直接アップロードします。バイナリデータや大きなテキストデータの保存に適していますが、多数のファイルが生成される可能性があります。
   - **Aggregated Upload**: 複数回のルール実行結果を 1 つのファイル (CSV ファイルなど) にまとめて Azure Blob Storage にアップロードします。構造化データの保存に適しており、ファイル数の削減と書き込み効率の向上が可能です。

   選択した方法に応じて設定パラメーターが異なります。以下の項目を設定してください。

   :::: tabs type

   ::: tab 直接アップロード

   直接アップロードでは以下のフィールドを設定します。

   - **Blob Name**: コンテナにアップロードするオブジェクトの場所を定義します。`${var}` 形式のプレースホルダーをサポートし、`/` を使用して保存ディレクトリを指定できます。管理や識別のため、オブジェクトの拡張子も設定する必要があります。ここでは `msgs/${clientid}_${timestamp}.json` を入力します。`${clientid}` はクライアント ID、`${timestamp}` はメッセージのタイムスタンプです。同じクライアント ID とタイムスタンプを持つ 2 つのメッセージは名前が重複する可能性があります。各メッセージに個別のオブジェクトが必要な場合は、一意の識別子を使用してください。
   - **Object Content**: デフォルトではすべてのフィールドを含む JSON テキスト形式です。`${var}` 形式のプレースホルダーをサポートします。ここでは `${payload}` を入力してメッセージ本文をオブジェクトの内容として使用します。オブジェクトの保存形式はメッセージ本文の形式によって決まり、圧縮ファイル、画像、その他のバイナリ形式もサポートされます。

   :::

   ::: tab 集約アップロード

   集約アップロードでは以下のパラメーターを設定します。

   - **Blob Name**: オブジェクトの保存パスを指定します。以下の変数を使用できます。

     - **`${action}`**: アクション名 (必須)。
     - **`${node}`**: アップロードを実行する EMQX ノードの名前 (必須)。
     - **`${datetime.{format}}`**: 集約の開始日時。`{format}` 文字列で形式を指定します (必須)。
       - **`${datetime.rfc3339utc}`**: UTC 形式の RFC3339 日時。
       - **`${datetime.rfc3339}`**: ローカルタイムゾーン形式の RFC3339 日時。
       - **`${datetime.unix}`**: Unix タイムスタンプ。
     - **`${datetime_until.{format}}`**: 集約の終了日時。形式の選択肢は上記と同じです。
     - **`${sequence}`**: 同じ時間間隔内の集約アップロードのシーケンス番号 (必須)。

     必須とされているプレースホルダーがすべてテンプレート内に含まれていない場合は、重複を防止するため、未指定のプレースホルダーが Blob Name のパスの末尾に自動的に追加されます。その他のプレースホルダーは無効です。

   - **Aggregation Type**: Azure Storage にバッチ化した MQTT メッセージを保存するデータファイルの形式を定義します。サポートされる値は以下のとおりです。

      - `CSV`: カンマ区切りの CSV 形式で Azure Blob Storage に書き込みます。

      - `JSON Lines`: [JSON Lines](https://jsonlines.org/) 形式で Azure Blob Storage に書き込みます。

      - `parquet`: [Apache Parquet](https://parquet.apache.org/) 形式で Azure Blob Storage に書き込みます。列指向で、大規模データセットに対する分析クエリに最適化されています。

        > スキーマ定義、圧縮、行グループ設定などの詳細な設定オプションは [Parquet 形式のオプション](#parquet-format-options)を参照してください。

   - **Column Order** (`CSV` 用): ドロップダウンからルール結果の列順序を調整します。生成された CSV ファイルでは選択した列が先に指定順で並び、未選択の列がその後にアルファベット順で並びます。

   - **Max Records**: 最大レコード数に達すると、単一ファイルの集約が完了してアップロードされ、時間間隔がリセットされます。

   - **Time Interval**: 時間間隔に達すると、最大レコード数に達していなくても単一ファイルの集約が完了してアップロードされ、レコード数のカウントがリセットされます。

   :::

   ::::

9. **Fallback Actions (任意)**: メッセージ配信の失敗時の信頼性を向上させるため、1 つ以上のフォールバックアクションを定義できます。メイン Sink がメッセージの処理に失敗すると、これらのアクションがトリガーされます。詳細は [フォールバックアクション](delivery.md#fallback-actions)を参照してください。

10. **Advanced Settings** を展開し、必要に応じて詳細設定のオプションを設定します (任意)。詳細は[詳細設定](#advanced-settings)を参照してください。

11. 残りの設定にはデフォルト値を使用します。**Create** ボタンをクリックして Sink の作成を完了します。作成に成功するとルール作成ページに戻り、新しい Sink がルールアクションに追加されます。

12. ルール作成ページに戻り、**Action Outputs** に Sink が表示されていることを確認してから **Save** をクリックします。

<a id="verify-delivery"></a>

## 配信を確認する

最初の確認では **Direct Upload** を選択し、内容を `${payload}`、キーまたは BLOB 名を `msgs/${clientid}_${timestamp}.json` に設定します。

1. MQTT クライアントマシンでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"azure-blob-001","temperature":25.6}'
   ```

2. ストレージコンソールで `iot-data` を開き、`msgs/` 内の新しいオブジェクトを探してダウンロードします。ダウンロードした内容にテスト ID `azure-blob-001` と温度 `25.6` が含まれていることを確認します。

   **Aggregated Upload** の場合は、設定された **Time Interval** または **Max Records** のしきい値に達するまで待ち、新しいファイルをダウンロードして一致するテスト ID の行を確認します。ルールでは設定されたファイルのスキーマと一致するフィールドを選択してください。

<a id="parquet-format-options"></a>

## Parquet 形式のオプション

**Aggregation Type** が `parquet` に設定されている場合、EMQX は集約したルール結果を Apache Parquet 形式で保存します。これは分析ワークロードに最適化された列指向の圧縮ファイル形式です。

<a id="parquet-schema-avro"></a>

### Parquet スキーマ (Avro)

このオプションは MQTT メッセージのフィールドを Parquet ファイルの列にマッピングする方法を定義します。EMQX は Apache Avro スキーマ仕様を使用して Parquet データの構造を記述します。

以下のいずれかのオプションを選択できます。

- **Avro Schema That Lives in Schema Registry**: EMQX の[スキーマレジストリ](schema-registry.md)で管理されている既存の [Avro スキーマ](schema-registry-example-avro.md)を使用します。

  このオプションを選択した場合は、シリアライズに使用するスキーマを識別する **Schema Name** も指定する必要があります。

  **スキーマをレジストリで一元管理し、複数のシステム間で一貫したスキーマの変更を行いたい場合に使用します。**

- **Avro Schema Defined**: **Schema Definition** フィールドにスキーマの JSON 構造を入力し、EMQX 内で Avro スキーマを直接定義します。

  例:

  ```json
  {
    "type": "record",
    "name": "MessageRecord",
    "fields": [
      {"name": "clientid", "type": "string"},
      {"name": "timestamp", "type": "long"},
      {"name": "payload", "type": "string"}
    ]
  }
  ```

**フィールド名とデータ型がルール SQL で返されるフィールドと一致していることを確認してください。フィールドが不正または欠落していると、Parquet への書き込み時にシリアライズエラーが発生する可能性があります。**

<a id="parquet-default-compression"></a>

### Parquet のデフォルト圧縮

このオプションは、各行グループ内の Parquet データページに適用する圧縮アルゴリズムを指定します。圧縮により保存容量を削減し、データクエリ時の I/O 効率を向上させることができます。

サポートされる値:

| 値 | 説明 |
| ------------------ | ------------------------------------------------------------ |
| `snappy` (デフォルト) | 高速な圧縮と展開、良好な圧縮率のバランスが取れた選択肢です。ほとんどの場合に推奨されます。 |
| `zstd` | 中程度の CPU 使用量でより高い圧縮率を実現します。大規模な分析データや長期保存に適しています。 |
| `None` | 圧縮を無効にします。デバッグ時や圧縮が不要な場合に適しています。 |

<a id="parquet-max-row-group-bytes"></a>

### Parquet の行グループ最大バイト数

データの読み書きの基本単位となる Parquet 行グループごとの最大サイズ (バイト単位) を指定します。バッファリングされたデータサイズがこのしきい値を超えると、EMQX は現在の行グループを書き出して新しい行グループを開始します。

- **デフォルト値:** `128 MB`

設定の目安:

- 分析クエリ、特に Athena や Spark の読み取り性能を向上させるには**値を増やします**。
- 書き込み時のメモリ使用量を制限する場合や、小規模なデータセットを使用する場合は**値を減らします**。

**Parquet リーダーは行グループ単位でデータを読み込みます。通常、行グループが大きいほどメタデータのオーバーヘッドが減少し、分析クエリの性能が向上します。**

<a id="advanced-settings"></a>

## 詳細設定

**Aggregated Upload** の場合、アクションのリソース設定ではバッチサイズのデフォルトは `100`、バッチ時間は `10ms` です。アップロードモードの **Max Records** と **Time Interval** は EMQX が BLOB を確定するタイミングを制御します。[バッチ処理](delivery.md#batching)と[バッファと有効期限の設定](delivery.md#buffers-and-expiry)を参照してください。

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ数と失敗数のカウンターを確認し、次にアクションの状態とエラー詳細を確認します。マッチしない場合は通常、MQTT トピックと SQL フィルターが一致していません。マッチしても配信されない場合は、送信先の名前、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認します。原因を修正してから**新しい**テスト ID をパブリッシュし、azure-blob で確認してください。Connected 状態だけでは配信を確認できません。

<a id="clean-up"></a>

## クリーンアップ

まずテストルールを無効にし、次にアクションと、このテスト専用のコネクターを削除します。作成したテストレコードやリソースのみを削除し、他のアプリケーションで使用する共有の送信先と認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除されるまで課金が続く場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と失敗時の動作

[配信、バッファリング、再試行、フォールバックアクション](delivery.md)を参照してください。MQTT のパブリッシュ成功、送信先による受け入れ、アプリケーションによる消費はそれぞれ別の確認ポイントです。これらの境界における再試行、重複、容量制限、復旧を考慮してください。
