---
description: "BigQuery テーブルに対応する MQTT フィールドを選択し、Sink 経由で行を挿入して、ペイロードをクエリし配信を確認します。"
---

# MQTT メッセージを BigQuery に保存する

BigQuery テーブルに対応する MQTT フィールドを選択し、Sink 経由で行を挿入して、ペイロードをクエリし配信を確認します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中の EMQX Enterprise と、コネクター、ルール、およびアクション（Sink）を作成できるダッシュボードアカウント。
- Google Cloud プロジェクト、データセット、テーブル、テーブルへの書き込み権限を持つサービスアカウントを準備します。専用のテスト用システムとそのアクセス権限を持つ認証情報を使用してください。
- この統合が稼働するすべての EMQX ノードからの接続を許可します。コネクターの `127.0.0.1` はその EMQX ノードまたはコンテナ自身を指します。別々のコンテナでは共有ネットワークとサービス名を使用し、ホスト上のサービスにはコンテナからアクセス可能なアドレスを使用してください。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドは、そのマシンから EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。異なる場合はリスナーのアドレス、TLS 設定、認証情報を指定します。

<a id="prepare-bigquery"></a>

## BigQuery を準備する

いずれかの認証方式の設定を完了してから、データセットとテーブルを作成します。

<a id="create-service-account-key-in-gcp"></a>

### GCP でサービスアカウントキーを作成する

**Service Account JSON** 認証を使用する場合は、Google Cloud でサービスアカウントを作成し、JSON 形式のキーを生成します。

1. GCP アカウントで[サービスアカウント](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount)を作成します。使用するデータセットとテーブルへのアクセスに必要な権限があることを確認します。たとえば「BigQuery Data Editor」ロールを付与して必要なデータセットまたはテーブルの読み書きを許可するか、少なくともそれらのデータへの読み書き権限があることを確認してください。

2. 作成したサービスアカウントのメールアドレスをクリックします。

3. **Key** タブをクリックします。**Add key** ドロップダウンリストから **Create new key** を選択して、そのアカウントのサービスアカウントキーを作成し、JSON 形式でダウンロードします。

   **ダウンロードしたサービスアカウントキーファイルは、後で EMQX の BigQuery 認証に使用するため、安全に保管してください。**

<a id="set-up-workload-identity-federation-in-gcp"></a>

### GCP で Workload Identity Federation を設定する

Workload Identity Federation（WIF）により、EMQX は長期間有効なサービスアカウントキーファイルを使用せずに GCP リソースにアクセスできます。EMQX は外部 ID プロバイダー（Microsoft Azure など）から取得したトークンを GCP の Security Token Service で一時的な GCP トークンに交換し、GCP サービスアカウントになりすまします。トークンは自動的に更新されます。

WIF を使用するには、コネクターを作成する前に GCP プロジェクトで以下の設定を完了します。

1. Google Cloud コンソールで **IAM & Admin** -> **Workload Identity Federation** を開き、Workload Identity プールを作成し、**Pool ID** と **Project Number** を控えます。

2. プールにプロバイダーを追加し、**Provider ID** を控えます。OIDC ベースの認証では、外部 ID プロバイダーから OAuth 2.0 のクライアント認証情報（クライアント ID、クライアントシークレット、トークンエンドポイント URI）を取得します。

3. BigQuery のデータセットとテーブルへのアクセス権限を持つ GCP サービスアカウントへのなりすまし権限を Workload Identity プールに付与します。コネクターの設定にはサービスアカウントのメールアドレスが必要です。

   **詳細な手順は [Workload Identity Federation の設定](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers)を参照してください。**

**例: Microsoft Azure（Entra ID）**

[Microsoft Entra ID](https://portal.azure.com/) で API を公開するアプリケーションを登録し、そのクライアントシークレットを作成します。コネクターの設定で以下の値を使用します。

| コネクターフィールド | 値 |
|---|---|
| **Endpoint URI** | `https://login.microsoftonline.com/<tenant-id>/oauth2/v2.0/token` |
| **OAuth Client ID** | アプリケーション（クライアント）ID の GUID |
| **OAuth Client Secret** | アプリケーション用に生成したクライアントシークレット |
| **OAuth Request Scope** | `api://<application-id>/.default` |

**注**

対象アプリケーションのスコープを要求します。取得したトークンの `aud` クレームは、GCP WIF プロバイダーに設定したオーディエンスの要件を満たす必要があります。詳細は Microsoft ドキュメントの [OAuth 2.0 クライアントクレデンシャルフロー](https://learn.microsoft.com/en-us/entra/identity-platform/v2-oauth2-client-creds-grant-flow)を参照してください。

サービスアカウントに対して WIF プールへのアクセス権限を付与する際は、Subject をプロバイダーの `google.subject` 属性マッピングに一致させてください。`assertion.oid` にマッピングされている場合は、アプリケーション ID ではなくサービスプリンシパルの **Object ID** を使用します。Object ID は Azure ポータルの **Enterprise applications** にあるアプリケーションの Overview ページで確認できます。

<a id="attached-service-account-prerequisites"></a>

### アタッチされたサービスアカウントの前提条件

**Attached Service Account** 認証を使用するには、サービスアカウントがアタッチされた GCP Compute Engine インスタンス上で EMQX を実行する必要があります。インスタンスの OAuth アクセススコープが BigQuery へのアクセスを許可することを確認してください。Google は `cloud-platform` スコープ（`https://www.googleapis.com/auth/cloud-platform`）を使用し、IAM ロールでサービスアカウントの権限を制限することを推奨しています。サービスアカウントには対象の BigQuery データセットとテーブルへのアクセス権限が必要です。詳細は Google Cloud ドキュメントの[サービスアカウント](https://cloud.google.com/compute/docs/access/service-accounts)を参照してください。

クラスターでは、アタッチされた認証情報を使用するすべてのノードを適切に設定された Compute Engine インスタンス上で実行する必要があります。ここからデフォルトのプロジェクトが取得されます。ID が別の対象プロジェクトへの権限を持つ場合、Sink の **Project ID** でそのプロジェクトを選択できます。

コネクターの起動時に EMQX はインスタンスのメタデータエンドポイントから GCP プロジェクト ID とアクセストークンを自動的に取得します。サービスアカウントのキーファイルをアップロードする必要はありません。

<a id="create-and-manage-datasets-and-tables-in-gcp"></a>

### GCP でデータセットとテーブルを作成・管理する

EMQX 上で BigQuery データ統合を設定する前に、GCP で必要なデータセットとテーブルを作成してください。

1. Google Cloud コンソールで **BigQuery** -> **Studio** ページを開きます。詳細な手順は[データの読み込みとクエリ](https://cloud.google.com/bigquery/docs/quickstarts/load-data-console)クイックスタートガイドを参照してください。

   **使用するサービスアカウントにはデータセット内の対象テーブルへの書き込み権限が必要です。**

2. **Explorer** ペインで縦三点アイコン（⋮）をクリックし、**Create dataset** を選択します。データセットの名前を定義して **Create dataset** をクリックします。

3. データセットが作成されたら、**Explorer** ペインでそのデータセットをクリックし、**(+) Create table** をクリックします。

   - ソースを「Empty Table」に設定します。

   - テーブル名を指定します。

   - テーブルのスキーマを定義します。たとえば **Edit as text** のトグルをクリックして、以下のスキーマ定義をテキストフィールドに貼り付けます。

     ```
     clientid:string,payload:bytes,topic:string,publish_received_at:timestamp
     ```

   - **Create table** をクリックして設定を完了します。

4. EMQX がデータを書き込めるよう権限を設定します。

   - データセットを選択して **Share** をクリックします。
   - サービスアカウントのメールアドレスをプリンシパルとして追加します。
   - 次のような適切なロールを割り当てます。
     - データセットの「BigQuery Data Viewer」（読み取り権限）
     - 対象データセットまたはテーブルの「BigQuery Data Editor」

5. テーブルの作成後、クエリを実行して検証できます。

   - テーブルをクリックし、**Query** をクリックします。

   - 簡単な SQL 文を実行して、テーブルにアクセスできることを確認します。

     ```sql
     SELECT * FROM `my_project.my_dataset.my_tab` LIMIT 1000
     ```

<a id="create-a-bigquery-connector"></a>

## BigQuery コネクターを作成する

1. EMQX ダッシュボードで **Integration** -> **Connector** をクリックします。
2. ページ右上の **Create** をクリックし、コネクター選択ページで **BigQuery** を選択して **Next** をクリックします。
3. `my_bigquery` などの名前と説明を入力します。この名前は BigQuery Sink とコネクターの関連付けに使用され、クラスター内で一意である必要があります。
4. **Authentication** の一覧から以下のいずれかの認証方式を選択し、対応するフィールドを設定します。
   - **Service Account JSON**: [GCP でサービスアカウントキーを作成する](#create-service-account-key-in-gcp)でエクスポートした JSON 形式のサービスアカウント認証情報をアップロードします。
   - **Workload Identity Federation (WIF)**: 以下のフィールドを入力します。この方式ではサービスアカウントの JSON ファイルを使用しません。前提条件については [GCP で Workload Identity Federation を設定する](#set-up-workload-identity-federation-in-gcp)を参照してください。
     - **GCP Project ID**: コネクターがアクセスするリソースのプロジェクト ID。
     - **GCP Project Number**: コネクターがアクセスするリソースのプロジェクト番号。
     - **Service Account Email**: なりすまし対象のサービスアカウントのメールアドレス。
     - **Workload Identity Pool ID**: WIF トークン交換に使用する Workload Identity プールの ID。
     - **Workload Identity Provider ID**: WIF トークン交換に使用する Workload Identity プロバイダーの ID。
     - **Initial Token Configuration** で認証情報のタイプを選択し、対応するフィールドを入力します。現在、**OIDC with Client Credentials Grant Type** のみをサポートしています。
       - **Endpoint URI**: OIDC プロバイダーの OAuth トークンエンドポイント URI。
       - **OAuth Client ID**: OAuth サーバーにトークンを要求する際に使用するクライアント ID。
       - **OAuth Client Secret**: OAuth サーバーにトークンを要求する際に使用するクライアントシークレット。
       - **OAuth Request Scope**: プロバイダーで必要な場合、OAuth アクセストークンの要求時に指定する `scope`。
   - **Attached Service Account**: 追加のフィールドは必要ありません。EMQX はインスタンスのメタデータエンドポイントから GCP プロジェクト ID とアクセストークンを自動的に取得します。前提条件については[アタッチされたサービスアカウントの前提条件](#attached-service-account-prerequisites)を参照してください。
5. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターが BigQuery サーバーに接続できるかテストできます。
6. 下部にある **Create** ボタンをクリックしてコネクターの作成を完了します。ポップアップダイアログでは **Back to Connector List** をクリックするか、**Create Rule** をクリックして Sink を使用するルールの作成を続け、BigQuery に転送するデータを指定できます。詳細な手順は [BigQuery Sink を使用するルールを作成する](#create-a-rule-with-bigquery-sink)を参照してください。

EMQX 6.3.3 以降、Workload Identity Federation の初期トークン設定の **Enable TLS** を使用して、OIDC トークンエンドポイントへのリクエストの TLS を制御できます。TLS とサーバー証明書の検証はデフォルトで有効です。プライベート CA の証明書の場合は発行元 CA を指定してください。以降の Google トークンエンドポイントへのリクエストでは、ノード全体のアウトバウンド接続用 CA 信頼ストアを使用してサーバー証明書を検証します。

<a id="create-a-rule-with-bigquery-sink"></a>

## BigQuery Sink を使用するルールを作成する

1. EMQX ダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID に `my_rule` を入力します。

4. **SQL Editor** でルールを設定します。この例では、トピック `t/bq` の MQTT メッセージを BigQuery に保存する場合に以下の SQL 構文を使用できます。

   注: 独自の SQL 構文を指定する場合は、Sink のペイロードテンプレートに必要なすべてのフィールドが `SELECT` 句に含まれていることを確認してください。

   ```sql
   SELECT
     clientid,
     topic,
     base64_encode(payload) AS payload,
     timestamp/1000 AS publish_received_at
   FROM
     "t/bq"
   ```

   **注**

   BigQuery テーブルのカラムに対応するフィールドのみを選択してください。対応するカラムがないフィールドは BigQuery で認識されません。

   [ダッシュボードの SQL テスト](rule-get-started.md#test-the-sql-before-adding-an-action)を使用して、サンプルデータでルールを確認します。

5. **Add Action** ボタンをクリックして、ルールによってトリガーされるアクションを定義します。EMQX がルールで処理したデータを BigQuery に送信するため、**Type of Action** のドロップダウンリストから `BigQuery` を選択します。

6. **Action** ドロップダウンリストの値を `Create Action` のままにします。作成済みの BigQuery Sink を選択することもできます。この例では新しい Sink を作成してルールに追加します。

7. **Name** フィールドに Sink の名前を入力します。名前は英大文字・小文字と数字の組み合わせにしてください。

8. **Connector** のドロップダウンリストから、先ほど作成した `my_bigquery` を選択します。ドロップダウンリストの横にあるボタンをクリックして新しいコネクターを作成することもできます。設定パラメーターについては[コネクターを作成する](#create-a-bigquery-connector)を参照してください。

9. 以下の BigQuery リソースパラメーターを設定します。
   - **Project ID**（オプション）: 対象のデータセットとテーブルを含む GCP プロジェクトの ID を入力します。指定すると、選択したコネクターの認証設定から抽出したプロジェクト ID を上書きし、この Sink にのみ適用されます。空欄の場合、EMQX は認証設定から取得したプロジェクト ID を使用します。
   - **Dataset** と **Table**: [GCP でデータセットとテーブルを作成・管理する](#create-and-manage-datasets-and-tables-in-gcp)で作成したデータセットとテーブルの名前をそれぞれ入力します。

10. **Fallback Actions（オプション）**: メッセージ配信に失敗した場合の信頼性を向上させるために、1 つ以上のフォールバックアクションを定義できます。プライマリ Sink がメッセージの処理に失敗した場合に、これらのアクションがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

11. **Advanced settings（オプション）**: 必要に応じて詳細設定を行います。詳細は[詳細設定](#advanced-settings)を参照してください。

12. Sink フォームに **Test Connectivity** がある場合は、それを使用して接続を確認します。

13. **Create** ボタンをクリックして Sink の設定を完了すると、**Action Outputs** タブに新しい Sink が表示されます。

14. **Create Rule** ページに戻り、**Create** をクリックしてルールを作成します。

<a id="verify-delivery"></a>

## 配信を検証する

MQTT クライアントのマシンでパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/bq' -m '{"test_id":"bigquery-001","temperature":25.6}'
```

BigQuery Studio でプロジェクトとデータセットを置き換えて、次を実行します。

```sql
SELECT clientid, topic, CAST(payload AS STRING) AS message, publish_received_at
FROM `my_project.my_dataset.my_tab`
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

`topic = t/bq` であること、および `message` に `bigquery-001` が含まれることを確認します。ルールは BigQuery の BYTES 型の入力に合わせてペイロードを Base64 エンコードし、クエリは保存されたバイトデータを読み取り可能なテキストにデコードします。

<a id="advanced-settings"></a>

## 詳細設定

Sink の **Batch Size** はデフォルトで `1000` レコードです。挿入の遅延とリクエスト量のバランスを取るときは、バッチサイズとバッチ時間を併せて調整してください。[バッチ処理](delivery.md#batching)と[バッファと有効期限の設定](delivery.md#buffers-and-expiry)を参照してください。

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ件数と失敗件数のカウンターを確認し、続いてアクションのステータスとエラーの詳細を確認します。ルールがマッチしない場合は、多くの場合、MQTT トピックと SQL フィルターが一致していません。マッチするにもかかわらず配信されない場合は、対象名、認証情報、ネットワークアクセス、ペイロードまたはスキーマのエラーを確認してください。原因を修正したら、**新しい**テスト ID でパブリッシュして BigQuery 側で確認します。Connected ステータスだけでは配信を確認できません。

<a id="clean-up"></a>

## クリーンアップ

最初にテストルールを無効化し、そのアクションと、このテストだけで使用したコネクターを削除します。作成したテストレコードやリソースのみを削除してください。他のアプリケーションが使用する共有の対象システムや認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除するまで料金が発生し続ける場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と障害時の動作

[配信、バッファリング、再試行、フォールバックアクション](delivery.md)を確認してください。MQTT パブリッシュの成功、対象システムでの受け付け、アプリケーションによるコンシュームは、それぞれ異なる確認ポイントです。各境界での再試行、重複、容量制限、復旧を計画してください。
