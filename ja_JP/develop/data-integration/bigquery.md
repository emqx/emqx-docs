---
description: "BigQueryテーブルに一致するMQTTフィールドを選択し、Sinkを通じて行を挿入し、ペイロードをクエリして配信を確認します。"
---

# MQTTメッセージをBigQueryに保存する

BigQueryテーブルに一致するMQTTフィールドを選択し、Sinkを通じて行を挿入し、ペイロードをクエリして配信を確認します。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウントが必要です。
- Google Cloudプロジェクト、データセット、テーブル、およびテーブルへの書き込み権限を持つサービスアカウントを準備してください。テスト用の別の宛先とアクセス権限を持つ認証情報を使用してください。
- この統合を実行するすべてのEMQXノードからの接続を許可してください。コネクター内の`127.0.0.1`は、そのEMQXノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。以下のコマンドはEMQXのMQTTリスナーが`127.0.0.1:1883`で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS設定、認証情報を指定してください。

## BigQueryの準備

認証方法のセットアップを完了し、データセットとテーブルを作成します。

### GCPでサービスアカウントキーを作成する

**Service Account JSON**認証を使用する場合は、Google Cloudでサービスアカウントを作成し、JSON形式のキーを生成してください。

1. GCPアカウントで[サービスアカウント](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount)を作成します。サービスアカウントには、使用するデータセットとテーブルへのアクセス権限が必要です。例えば、「BigQuery Data Editor」ロールを付与して対象データセットやテーブルの読み書きを許可するか、少なくともデータの読み書き権限を持つようにしてください。

2. 作成したサービスアカウントのメールアドレスをクリックします。

3. **Key**タブをクリックし、**Add key**のドロップダウンから**Create new key**を選択してサービスアカウントキーを作成し、JSON形式でダウンロードします。

   **ダウンロードしたサービスアカウントキーはEMQXがBigQuery認証に使用するため、安全に保管してください。**

### GCPでワークロードアイデンティティフェデレーションを設定する

ワークロードアイデンティティフェデレーション（WIF）を使うと、長期間有効なサービスアカウントキーを使わずにEMQXがGCPリソースにアクセスできます。EMQXは外部IDプロバイダー（例：Microsoft Azure）からのトークンをGCPのセキュリティトークンサービスで一時的なGCPトークンに交換し、そのトークンでGCPサービスアカウントをなりすまします。トークンの更新は自動で行われます。

WIFを使うには、コネクター作成前にGCPプロジェクトで以下を完了してください。

1. Google Cloudコンソールで**IAM & Admin** -> **Workload Identity Federation**に移動し、ワークロードアイデンティティプールを作成し、**Pool ID**と**Project Number**を控えます。

2. プールにプロバイダーを追加し、**Provider ID**を控えます。OIDC認証の場合は、外部IDプロバイダーからOAuth 2.0クライアント認証情報（クライアントID、クライアントシークレット、トークンエンドポイントURI）を取得してください。

3. ワークロードアイデンティティプールに、BigQueryデータセットとテーブルにアクセスできるGCPサービスアカウントをなりすます権限を付与します。コネクター設定時にサービスアカウントのメールアドレスが必要です。

   **詳細は[Configure Workload Identity Federation](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers)を参照してください。**

**例：Microsoft Azure (Entra ID)**

[Microsoft Entra ID](https://portal.azure.com/)でAPIを公開するアプリケーションを登録し、クライアントシークレットを作成します。コネクター設定時に以下の値を使用します。

| コネクター項目 | 値 |
|---|---|
| **Endpoint URI** | `https://login.microsoftonline.com/<tenant-id>/oauth2/v2.0/token` |
| **OAuth Client ID** | アプリケーション（クライアント）IDのGUID |
| **OAuth Client Secret** | アプリケーション用に生成したクライアントシークレット |
| **OAuth Request Scope** | `api://<application-id>/.default` |

**注意**

対象アプリケーションのスコープをリクエストしてください。取得したトークンの`aud`クレームはGCP WIFプロバイダーの設定と一致する必要があります。詳細はMicrosoftの[OAuth 2.0クライアント認証フロー](https://learn.microsoft.com/en-us/entra/identity-platform/v2-oauth2-client-creds-grant-flow)を参照してください。

サービスアカウントにWIFプールへのアクセス権を付与する際は、Subjectをプロバイダーの`google.subject`属性マッピングに合わせてください。`assertion.oid`にマッピングされる場合は、アプリケーションIDではなくサービスプリンシパルの**Object ID**を使用します。Object IDはAzureポータルの**Enterprise applications**のアプリケーション概要ページで確認できます。

### アタッチドサービスアカウントの前提条件

**Attached Service Account**認証を使うには、EMQXがGCP Compute Engineインスタンス上で実行され、サービスアカウントがアタッチされている必要があります。インスタンスのOAuthアクセススコープはBigQueryへのアクセスを許可している必要があります。Googleは`cloud-platform`スコープ（`https://www.googleapis.com/auth/cloud-platform`）の使用を推奨し、サービスアカウントの権限はIAMロールで制限してください。サービスアカウントは対象のBigQueryデータセットとテーブルにアクセスできる権限を持つ必要があります。詳細はGoogle Cloudの[サービスアカウント](https://cloud.google.com/compute/docs/access/service-accounts)を参照してください。

クラスター環境では、アタッチド認証を使うすべてのノードが適切に設定されたCompute Engineインスタンス上で実行される必要があります。これによりデフォルトのプロジェクトが提供され、Sinkの**Project ID**で別の対象プロジェクトを指定できます（そのIDに権限がある場合）。

コネクター起動時、EMQXはインスタンスメタデータエンドポイントからGCPプロジェクトIDとアクセストークンを自動取得します。サービスアカウントキーのアップロードは不要です。

### GCPでデータセットとテーブルを作成・管理する

EMQXでBigQueryデータ統合を設定する前に、GCPで必要なデータセットとテーブルを作成してください。

1. Google Cloudコンソールで**BigQuery** -> **Studio**ページに移動します。詳細は[データのロードとクエリ](https://cloud.google.com/bigquery/docs/quickstarts/load-data-console)クイックスタートガイドを参照してください。

   **使用するサービスアカウントに対象テーブルの書き込み権限が必要です。**

2. **Explorer**ペインでケバブメニュー（⋮）をクリックし、**Create dataset**を選択します。データセット名を指定して**Create dataset**をクリックします。

3. データセット作成後、**Explorer**ペインでデータセットをクリックし、**(+) Create table**をクリックします。

   - ソースを「Empty Table」に設定します。

   - テーブル名を入力します。

   - テーブルスキーマを定義します。例えば、**Edit as text**トグルをクリックし、以下のスキーマ定義をテキストフィールドに貼り付けます。

     ```
     clientid:string,payload:bytes,topic:string,publish_received_at:timestamp
     ```

   - **Create table**をクリックして設定を完了します。

4. EMQXが書き込み可能なように権限を設定します。

   - データセットを選択し、**Share**をクリックします。

   - サービスアカウントのメールアドレスをプリンシパルとして追加します。

   - 適切なロールを割り当てます。例：

     - データセットに対して「BigQuery Data Viewer」（読み取りアクセス）

     - 対象データセットまたはテーブルに対して「BigQuery Data Editor」

5. テーブル作成後、クエリを実行して確認できます。

   - テーブルをクリックし、**Query**をクリックします。

   - 以下のような簡単なSQLを実行してテーブルにアクセスできることを確認します。

     ```sql
     SELECT * FROM `my_project.my_dataset.my_tab` LIMIT 1000
     ```

## BigQueryコネクターを作成する

1. EMQXダッシュボードで**Integration** -> **Connector**をクリックします。

2. ページ右上の**Create**をクリックし、コネクター選択ページで**BigQuery**を選択して**Next**をクリックします。

3. 名前と説明を入力します（例：`my_bigquery`）。名前はBigQuery Sinkとコネクターを関連付けるために使われ、クラスター内で一意である必要があります。

4. **Authentication**リストから以下の認証方法のいずれかを選択し、対応する項目を設定します。

   - **Service Account JSON**：前述の[サービスアカウントキー作成](#gcpでサービスアカウントキーを作成する)でエクスポートしたJSON形式のサービスアカウント認証情報をアップロードします。

   - **Workload Identity Federation (WIF)**：以下の項目を入力します。この方法はサービスアカウントJSONファイルを使用しません。[WIFのセットアップ](#gcpでワークロードアイデンティティフェデレーションを設定する)の前提条件を満たしてください。

     - **GCP Project ID**：コネクターがアクセスするリソースのプロジェクトID。

     - **GCP Project Number**：コネクターがアクセスするリソースのプロジェクト番号。

     - **Service Account Email**：なりすますサービスアカウントのメールアドレス。

     - **Workload Identity Pool ID**：WIFトークン交換に使うワークロードアイデンティティプールのID。

     - **Workload Identity Provider ID**：WIFトークン交換に使うワークロードアイデンティティプロバイダーのID。

     - **Initial Token Configuration**で認証情報タイプを選択し、対応する項目を入力します。現在サポートされているのは**OIDC with Client Credentials Grant Type**のみです。

       - **Endpoint URI**：OIDCプロバイダーのOAuthトークンエンドポイントURI。

       - **OAuth Client ID**：OAuthサーバーからトークンを要求するためのクライアントID。

       - **OAuth Client Secret**：OAuthサーバーからトークンを要求するためのクライアントシークレット。

       - **OAuth Request Scope**：OAuthアクセストークンを要求する際に指定するスコープ（プロバイダーによって必要な場合）。

   - **Attached Service Account**：追加の項目は不要です。EMQXはインスタンスメタデータエンドポイントからGCPプロジェクトIDとアクセストークンを自動取得します。[アタッチドサービスアカウントの前提条件](#アタッチドサービスアカウントの前提条件)を参照してください。

5. **Create**をクリックする前に、**Test Connectivity**をクリックしてコネクターがBigQueryサーバーに接続できるかテストできます。

6. **Create** をクリックします。成功ダイアログ（**Created Successfully**）で **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。詳細は[BigQuery Sink付きルールの作成](#create-a-rule-with-bigquery-sink)を参照してください。

EMQX 6.3.3以降では、Workload Identity Federationの初期トークン設定で**Enable TLS**を使い、OIDCトークンエンドポイントへのTLS制御が可能です。TLSおよびサーバー証明書検証はデフォルトで有効です。プライベートCA証明書の場合は発行元CAを指定してください。Googleトークンエンドポイントへの後続リクエストはノード全体のアウトバウンドCAトラストストアでサーバー証明書を検証します。

## BigQuery Sink付きルールを作成する

1. EMQXダッシュボードで**Integration** -> **Rules**をクリックします。

2. ページ右上の**Create**をクリックします。

3. ルールIDに`my_rule`を入力します。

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

   BigQueryテーブルのカラムに対応するフィールドのみを選択してください。そうしないとBigQueryは不明なフィールドを認識しません。

   ダッシュボードのSQLテスト機能を使い、サンプルデータでルールを検証してください（[SQLテストの詳細](rule-get-started.md#test-the-sql-before-adding-an-action)）。

5. **Add Action**ボタンをクリックして、ルールにトリガーされるアクションを定義します。**Type of Action**ドロップダウンから`BigQuery`を選択すると、EMQXはルールで処理したデータをBigQueryに送信します。

6. **Action**ドロップダウンは`Create Action`のままにするか、既存のBigQuery Sinkを選択できます。この例では新しいSinkを作成してルールに追加します。

7. **Name**フィールドにSinkの名前を入力します。名前は英数字の組み合わせにしてください。

8. **Connector**ドロップダウンから先ほど作成した`my_bigquery`を選択します。新しいコネクターを作成する場合は隣のボタンをクリックしてください。設定パラメーターは[コネクター作成](#bigqueryコネクターを作成する)を参照してください。

9. 以下のBigQueryリソースパラメーターを設定します。

   - **Project ID**（任意）：対象のデータセットとテーブルがあるGCPプロジェクトIDを入力します。指定すると、選択したコネクターの認証設定から抽出されたプロジェクトIDを上書きし、このSinkにのみ適用されます。空欄の場合は認証設定から取得したプロジェクトIDが使用されます。

   - **Dataset**および**Table**：[GCPでデータセットとテーブルを作成・管理する](#gcpでデータセットとテーブルを作成・管理する)で作成したデータセット名とテーブル名をそれぞれ入力します。

10. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリSinkがメッセージ処理に失敗した場合にこれらのアクションがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

11. **詳細設定（任意）**：必要に応じて詳細設定オプションを構成します。詳細は[詳細設定](#advanced-settings)を参照してください。

12. Sinkフォームに**Test Connectivity**があれば、接続確認に使用してください。

13. **Create**ボタンをクリックしてSinkの設定を完了すると、新しいSinkが**Action Outputs**タブに表示されます。

14. **Create Rule**ページに戻り、**Create**をクリックしてルールを作成します。

## 配信の検証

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

`topic = t/bq`および`message`に`bigquery-001`が含まれていることを確認してください。ルールはペイロードをBigQueryのBYTES入力用にBase64エンコードし、クエリは格納されたバイトを可読テキストにデコードしています。

## 詳細設定

Sinkのデフォルトの**Batch Size**は`1000`レコードです。挿入レイテンシーとリクエスト量のバランスを取るためにバッチサイズとバッチ時間を調整してください。[バッチ処理](delivery.md#batching)および[バッファと有効期限設定](delivery.md#buffers-and-expiry)を参照してください。

## レコードが届かない場合

ルールのマッチ数と失敗数を確認し、次にアクションのステータスとエラー詳細を確認してください。ルールがマッチしない場合は、MQTTトピックがSQLフィルターと異なっていることが多いです。マッチしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正したら、新しいテストIDをパブリッシュしてBigQueryで確認してください。Connectedステータスだけでは配信成功を保証しません。

## クリーンアップ

まずテストルールを無効化し、次にそのアクションとテスト専用のコネクターを削除してください。共有の宛先や認証情報は他のアプリケーションで使われている場合は残してください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除しない限り課金が続く可能性があります。

## 配信と失敗時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md)を確認してください。MQTTパブリッシュ成功は宛先の受け入れやアプリケーションの消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をこれらの境界で考慮してください。
