---
description: "BigQueryテーブルにマッチするMQTTフィールドを選択し、Sinkを通じて行を挿入し、ペイロードをクエリして配信を確認します。"
---

# MQTTメッセージをBigQueryに保存する

BigQueryテーブルにマッチするMQTTフィールドを選択し、Sinkを通じて行を挿入し、ペイロードをクエリして配信を確認します。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウントが必要です。
- Google Cloudプロジェクト、データセット、テーブル、およびそのテーブルへの書き込み権限を持つサービスアカウントを準備してください。テスト用の別の宛先とアクセス権限のある認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## BigQueryの準備

認証方法のセットアップを完了し、データセットとテーブルを作成してください。

### GCPでサービスアカウントキーを作成する

**Service Account JSON**認証を使用する場合、Google Cloudでサービスアカウントを作成し、JSON形式のキーを生成します。

1. GCPアカウントで[サービスアカウント](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount)を作成します。サービスアカウントには、使用するデータセットやテーブルにアクセスできる必要な権限が付与されていることを確認してください。例えば、「BigQuery Data Editor」ロールを付与して対象のデータセットやテーブルの読み書きを許可するか、少なくともデータへの読み書き権限があることが必要です。

2. 作成したサービスアカウントのメールアドレスをクリックします。

3. **Key**タブをクリックし、**Add key**のドロップダウンリストから**Create new key**を選択して、サービスアカウントキーを作成し、JSON形式でダウンロードします。

   **ダウンロードしたサービスアカウントキーはEMQXがBigQuery認証に使用するため、安全に保管してください。**

### GCPでWorkload Identity Federationを設定する

Workload Identity Federation（WIF）を使うと、長期間有効なサービスアカウントキーを使わずにEMQXがGCPリソースにアクセスできます。EMQXは外部IDプロバイダー（例：Microsoft Azure）からトークンを受け取り、GCPのSecurity Token Serviceを介して一時的なGCPトークンと交換し、そのトークンでGCPサービスアカウントをなりすまします。トークンの更新は自動で行われます。

WIFを使用するには、コネクター作成前にGCPプロジェクトで以下を完了してください。

1. Google Cloudコンソールで**IAM & Admin** -> **Workload Identity Federation**に移動し、ワークロードアイデンティティプールを作成し、**Pool ID**と**Project Number**を控えます。

2. プールにプロバイダーを追加し、**Provider ID**を控えます。OIDCベースの認証の場合は、外部IDプロバイダーからOAuth 2.0クライアント認証情報（クライアントID、クライアントシークレット、トークンエンドポイントURI）を取得してください。

3. ワークロードアイデンティティプールにBigQueryデータセットやテーブルにアクセスできるGCPサービスアカウントのなりすまし権限を付与します。コネクター設定時にサービスアカウントのメールアドレスが必要です。

   **詳細は[Workload Identity Federationの設定](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers)を参照してください。**

**例：Microsoft Azure（Entra ID）**

[Microsoft Entra ID](https://portal.azure.com/)でAPIを公開するアプリケーションを登録し、クライアントシークレットを作成します。コネクター設定時に以下の値を使用します。

| コネクター項目 | 値 |
|---|---|
| **Endpoint URI** | `https://login.microsoftonline.com/<tenant-id>/oauth2/v2.0/token` |
| **OAuth Client ID** | アプリケーション（クライアント）IDのGUID |
| **OAuth Client Secret** | アプリケーション用に生成したクライアントシークレット |
| **OAuth Request Scope** | `api://<application-id>/.default` |

**注意**

対象アプリケーションのスコープをリクエストしてください。発行されるトークンの`aud`クレームは、GCP WIFプロバイダーで設定したオーディエンスと一致する必要があります。詳細はMicrosoftの[OAuth 2.0クライアント認証フロー](https://learn.microsoft.com/en-us/entra/identity-platform/v2-oauth2-client-creds-grant-flow)を参照してください。

サービスアカウントにWIFプールへのアクセス権を付与する際は、Subjectをプロバイダーの`google.subject`属性マッピングに合わせてください。`assertion.oid`にマップされる場合は、アプリケーションIDではなくサービスプリンシパルの**Object ID**を使用します。Object IDはAzureポータルの**Enterprise applications**のアプリケーション概要ページで確認できます。

### Attached Service Accountの前提条件

**Attached Service Account**認証を使用するには、EMQXがGCP Compute Engineインスタンス上で実行され、そのインスタンスにサービスアカウントがアタッチされている必要があります。インスタンスのOAuthアクセススコープがBigQueryへのアクセスを許可していることを確認してください。Googleは`cloud-platform`スコープ（`https://www.googleapis.com/auth/cloud-platform`）の使用を推奨し、サービスアカウントの権限はIAMロールで制限してください。サービスアカウントは対象のBigQueryデータセットとテーブルにアクセスできる権限を持つ必要があります。詳細はGoogle Cloudドキュメントの[サービスアカウント](https://cloud.google.com/compute/docs/access/service-accounts)を参照してください。

クラスター環境では、アタッチされた認証情報を使うすべてのノードが適切に設定されたCompute Engineインスタンス上で実行されている必要があります。これによりデフォルトのプロジェクトが供給されます。Sinkの**Project ID**は、認証情報が許可されていれば別のターゲットプロジェクトを指定できます。

コネクター起動時にEMQXは自動的にインスタンスメタデータエンドポイントからGCPプロジェクトIDとアクセストークンを取得します。サービスアカウントキーのアップロードは不要です。

### GCPでデータセットとテーブルを作成・管理する

EMQXでBigQueryデータ統合を設定する前に、GCPで必要なデータセットとテーブルを作成してください。

1. Google Cloudコンソールで**BigQuery** -> **Studio**ページに移動します。詳細は[データのロードとクエリ](https://cloud.google.com/bigquery/docs/quickstarts/load-data-console)のクイックスタートガイドを参照してください。

   **使用するサービスアカウントが対象テーブルに書き込み権限を持っている必要があります。**

2. **Explorer**ペインでケバブメニュー（⋮）をクリックし、**Create dataset**を選択します。データセット名を定義し、**Create dataset**をクリックします。

3. データセット作成後、**Explorer**ペインでデータセットをクリックし、**(+) Create table**をクリックします。

   - ソースを「Empty Table」に設定します。

   - テーブル名を入力します。

   - テーブルスキーマを定義します。例として、**Edit as text**トグルをクリックし、以下のスキーマ定義をテキストフィールドに貼り付けます。

     ```
     clientid:string,payload:bytes,topic:string,publish_received_at:timestamp
     ```

   - **Create table**をクリックして設定を完了します。

4. EMQXがデータを書き込めるように権限を設定します。

   - データセットを選択し、**Share**をクリックします。

   - サービスアカウントのメールアドレスをプリンシパルとして追加します。

   - 適切なロールを割り当てます。例：

     - データセットに対して「BigQuery Data Viewer」（読み取りアクセス）

     - 対象データセットまたはテーブルに対して「BigQuery Data Editor」

5. テーブル作成後、クエリを実行して確認できます。

   - テーブルをクリックし、**Query**をクリックします。

   - 以下の簡単なSQL文を実行してテーブルにアクセスできることを確認します。

     ```sql
     SELECT * FROM `my_project.my_dataset.my_tab` LIMIT 1000
     ```

## BigQueryコネクターを作成する

1. EMQXダッシュボードで **Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックし、コネクター選択画面で **BigQuery** を選択して **Next** をクリックします。

3. 名前と説明を入力します。例：`my_bigquery`。この名前はBigQuery Sinkとコネクターを関連付けるために使用され、クラスター内で一意である必要があります。

4. **Authentication**リストから以下のいずれかの認証方法を選択し、対応するフィールドを設定します。

   - **Service Account JSON**：前述の[サービスアカウントキー作成](#gcpでサービスアカウントキーを作成する)でエクスポートしたJSON形式のサービスアカウント認証情報をアップロードします。

   - **Workload Identity Federation (WIF)**：以下のフィールドを入力します。この方法はサービスアカウントJSONファイルを使用しません。[Workload Identity Federationの設定](#gcpでworkload-identity-federationを設定する)の前提条件を参照してください。

     - **GCP Project ID**：コネクターがアクセスするリソースのプロジェクトID。

     - **GCP Project Number**：コネクターがアクセスするリソースのプロジェクト番号。

     - **Service Account Email**：なりすますサービスアカウントのメールアドレス。

     - **Workload Identity Pool ID**：WIFトークン交換に使用するワークロードアイデンティティプールのID。

     - **Workload Identity Provider ID**：WIFトークン交換に使用するワークロードアイデンティティプロバイダーのID。

     - **Initial Token Configuration**で認証情報タイプを選択し、対応するフィールドを入力します。現在は**OIDC with Client Credentials Grant Type**のみサポートされています。

       - **Endpoint URI**：OIDCプロバイダーのOAuthトークンエンドポイントURI。

       - **OAuth Client ID**：OAuthサーバーからトークンを要求するためのクライアントID。

       - **OAuth Client Secret**：OAuthサーバーからトークンを要求するためのクライアントシークレット。

       - **OAuth Request Scope**：OAuthアクセストークン要求時に指定するスコープ（プロバイダーによって必要な場合）。

   - **Attached Service Account**：追加のフィールドは不要です。EMQXはインスタンスメタデータエンドポイントからGCPプロジェクトIDとアクセストークンを自動取得します。[Attached Service Accountの前提条件](#attached-service-accountの前提条件)を参照してください。

5. **Create**をクリックする前に、**Test Connectivity**をクリックしてコネクターがBigQueryサーバーに接続できるかテストできます。

6. **Create**をクリックします。作成成功ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**状態であることを確認します。詳細は[BigQuery Sinkを使ったルール作成](#create-a-rule-with-bigquery-sink)を参照してください。

EMQX 6.3.3以降では、Workload Identity Federationの初期トークン設定で**Enable TLS**を使い、OIDCトークンエンドポイントへのTLS制御が可能です。TLSおよびサーバー証明書検証はデフォルトで有効です。プライベートCA証明書の場合は発行元CAを指定してください。以降のGoogleトークンエンドポイントへのリクエストはノード全体のアウトバウンドCAトラストストアでサーバー証明書を検証します。

## BigQuery Sinkを使ったルールを作成する

1. EMQXダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDに `my_rule` を入力します。

4. **SQL Editor**でルールを設定します。例えば、トピック`t/bq`のMQTTメッセージをBigQueryに保存する場合、以下のSQLを使用できます。

   注意：独自のSQLを指定する場合は、Sinkのペイロードテンプレートで必要なすべてのフィールドが`SELECT`に含まれていることを確認してください。

   ```sql
   SELECT
     clientid,
     topic,
     base64_encode(payload) AS payload,
     timestamp/1000 AS publish_received_at
   FROM
     "t/bq"
   ```

   **注意**

   BigQueryテーブルのカラムに対応するフィールドのみを選択してください。そうしないとBigQueryが未知のフィールドとして認識しません。

   [ダッシュボードのSQLテスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使ってルールを検証できます。

5. **Add Action**ボタンをクリックして、ルールでトリガーされるアクションを定義します。**Type of Action**ドロップダウンリストから`BigQuery`を選択すると、EMQXはルールで処理されたデータをBigQueryに送信します。

6. **Action**ドロップダウンはデフォルトで`Create Action`のままにします。既存のBigQuery Sinkを選択することも可能です。このデモでは新しいSinkを作成し、ルールに追加します。

7. **Name**フィールドにSinkの名前を入力します。英数字の組み合わせが推奨されます。

8. **Connector**ドロップダウンから先ほど作成した`my_bigquery`を選択します。隣のボタンから新しいコネクターを作成することも可能です。設定パラメーターは[コネクター作成](#bigqueryコネクターを作成する)を参照してください。

9. 以下のBigQueryリソースパラメーターを設定します。

   - **Project ID**（任意）：ターゲットのデータセットとテーブルが含まれるGCPプロジェクトのIDを入力します。指定すると、選択したコネクターの認証設定から取得したプロジェクトIDを上書きし、このSinkにのみ適用されます。空欄の場合は認証設定から取得したプロジェクトIDが使用されます。

   - **Dataset**および**Table**：それぞれ[データセットとテーブルの作成・管理](#gcpでデータセットとテーブルを作成・管理する)で作成した名前を入力します。

10. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。これらはプライマリSinkがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

11. **詳細設定（任意）**：必要に応じて詳細設定オプションを構成します。詳細は[詳細設定](#advanced-settings)を参照してください。

12. Sinkフォームに**Test Connectivity**があれば、接続確認に使用してください。

13. **Create**ボタンをクリックしてSink設定を完了すると、新しいSinkが**Action Outputs**タブに表示されます。

14. **Create Rule**ページに戻り、**Create**をクリックしてルールを作成します。

## 配信の確認

MQTTクライアントのマシンで以下をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/bq' -m '{"test_id":"bigquery-001","temperature":25.6}'
```

BigQuery Studioでプロジェクトとデータセットを置き換え、以下を実行します。

```sql
SELECT clientid, topic, CAST(payload AS STRING) AS message, publish_received_at
FROM `my_project.my_dataset.my_tab`
WHERE clientid = 'emqx-integration-test'
ORDER BY publish_received_at DESC
LIMIT 10;
```

`topic = t/bq`および`message`に`bigquery-001`が含まれていることを確認してください。ルールはペイロードをBigQueryのBYTES入力用にBase64エンコードしており、クエリは格納されたバイトを読み取り可能なテキストにデコードしています。

## 詳細設定

Sinkのデフォルトの**Batch Size**は`1000`レコードです。挿入レイテンシとリクエスト量のバランスを取るため、バッチサイズとバッチ時間を調整してください。[バッチ処理](delivery.md#batching)および[バッファと有効期限設定](delivery.md#buffers-and-expiry)を参照してください。

## レコードが届かない場合

ルールのマッチ数と失敗数を確認し、次にアクションのステータスとエラー詳細を確認してください。ルールがマッチしない場合は、MQTTトピックがSQLフィルターと異なっている可能性があります。マッチはしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDをパブリッシュしてBigQueryで確認してください。Connectedステータスだけでは配信を保証しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとこのテストでのみ使用したコネクターを削除してください。作成したテストレコードやリソースのみを削除し、他のアプリケーションで共有している宛先や認証情報は残してください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除しない限り課金が継続します。

## 配信および失敗時の動作

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTパブリッシュの成功は、宛先での受理やアプリケーションによる消費とは異なるチェックポイントです。リトライ、重複、容量制限、回復をこれらの境界で考慮してください。
