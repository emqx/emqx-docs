---
description: "MQTTペイロードをBigtableのセルに書き込み、行キーとセルの値を検証します。"
---

# MQTTデータをBigtableに送信する

MQTTペイロードをBigtableのセルに書き込み、行キーとセルの値を検証します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、宛先で確認します。

## はじめに

- 既存のEMQX Enterpriseデプロイメントと、コネクター、ルール、アクション（シンク）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から宛先へのネットワークアクセス（ポート、認証、TLS要件を含む）。`127.0.0.1`は現在のプロセス／コンテナを指し、同じネットワークネームスペースを共有している場合のみ別のコンテナに到達します。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックへのパブリッシュ権限。CLIの例はポート`1883`のプレーンテキストローカルリスナーを使用しています。ブローカーに応じてホスト、ポート、認証、TLSオプションを調整してください。
- 専用のテスト宛先、または既存宛先にテストデータを追加する権限。データベースオブジェクトは管理者アカウントで作成し、コネクターはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

### GCPでBigtableリソースを作成・管理する

EMQXでBigtableデータ統合を設定する前に、Google Cloudで対象のBigtableリソースを作成してください。

1. Google Cloudコンソールで**Bigtable**ページに移動します。
2. Bigtableインスタンスを作成または選択します。インスタンス作成時、**インスタンス名**はGoogle Cloudコンソール上の表示名としてのみ使用されます。`EMQX MQTT Messages`のような読みやすい名前を入力できます。**インスタンスID**は後でEMQXで使用する値で、`emqxinst`のようなシンプルで一意な識別子にしてください。
3. テーブルを作成します。テーブルID（例：`mqtt_messages`）を控えておきます。
4. テーブル内に少なくとも1つのカラムファミリーを作成します（例：`cf`）。

   ::: tip

   EMQXはGoogle Cloudコンソールのインスタンス表示名や`projects/<project-id>/instances/<instance-id>`のような完全修飾リソース名ではなく、**インスタンスID**と**テーブルID**を使用します。

   :::

### GCPでサービスアカウントキーを作成する

**サービスアカウントJSON**認証を使用する場合、Google Cloudでサービスアカウントを作成し、JSON形式のキーを生成します。

1. GCPアカウントで[サービスアカウント](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount)を作成します。
2. サービスアカウントにBigtableインスタンスとテーブルへの書き込み権限を付与します。例として、対象テーブルのデータ読み書きを許可するBigtableロールを割り当てます。
3. 作成したサービスアカウントのメールアドレスをクリックします。
4. **Keys**タブを開き、**Add key**のドロップダウンから**Create new key**を選択し、JSON形式のキーをダウンロードします。

   ::: tip

   サービスアカウントキーは安全に保管してください。後でBigtableコネクター作成時に使用します。

   :::

### GCPでWorkload Identity Federationを設定する

Workload Identity Federation（WIF）は、長期間有効なサービスアカウントキーを使わずにEMQXがGCPリソースにアクセスできる仕組みです。EMQXはMicrosoft Azureなどの外部IDプロバイダーからトークンを受け取り、GCPのSecurity Token Serviceを通じて一時的なGCPトークンと交換し、GCPサービスアカウントを代行します。トークンの更新は自動で行われます。

WIFを使用するには、コネクター作成前にGCPプロジェクトで以下を完了してください。

1. Google Cloudコンソールで**IAM & Admin** -> **Workload Identity Federation**に移動し、ワークロードアイデンティティプールを作成します。**Pool ID**と**Project Number**を控えます。
2. プールにプロバイダーを追加し、**Provider ID**を控えます。OIDC認証の場合、外部IDプロバイダーからOAuth 2.0クライアント認証情報（クライアントID、クライアントシークレット、トークンエンドポイントURI、リクエストスコープ）を取得します。
3. ワークロードアイデンティティプールに、Bigtableインスタンスとテーブルにアクセス可能なGCPサービスアカウントを代行する権限を付与します。サービスアカウントのメールアドレスを控えます。
4. Bigtableリソースを含むプロジェクトの**GCPプロジェクトID**を控えます。

::: tip

詳細な手順は[Workload Identity Federationの設定](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers)を参照してください。

:::

例：Microsoft Azure（Entra ID）

[Microsoft Entra ID](https://portal.azure.com/)でAPIを公開するアプリケーションを登録し、クライアントシークレットを作成します。コネクター設定時に以下の値を使用します。

| コネクターフィールド | 値 |
| --- | --- |
| **OAuthトークンエンドポイントURI** | `https://login.microsoftonline.com/<tenant-id>/oauth2/v2.0/token` |
| **OAuthクライアントID** | アプリケーション（クライアント）ID（GUID） |
| **OAuthクライアントシークレット** | アプリケーション用に生成されたクライアントシークレット |
| **OAuthリクエストスコープ** | `api://<application-id>/.default` |

::: note

対象アプリケーションのスコープをリクエストし、トークンの`aud`クレームがGCP WIFプロバイダーのaudience設定に合致していることを確認してください。サービスアカウントの代行権限を付与する際は、プロバイダーの`google.subject`マッピングに合わせてサブジェクトを設定します。`assertion.oid`にマップされる場合は、Azureポータルの**Enterprise applications**にあるサービスプリンシパルの**Object ID**を使用してください。

:::

<a id="2-create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで**Integration -> Connectors -> Create**に移動します。
2. **Bigtable**を選択し、コネクター名を`docs_bigtable`とします。
3. 接続設定を行います。

   | フィールド | このタスクの値 |
   | --- | --- |
   | Authentication | `Service Account JSON` |
   | GCP Service Account Credentials | サービスアカウントキーJSONをアップロード |
   | TLS | Bigtableサービス接続のTLSおよびサーバー証明書検証は有効のままにします（デフォルトで有効） |

   例ではJSONキーを使用しています。キーなし認証の場合は以下のいずれかを選択してください。

   - **Workload Identity Federation (WIF)**。GCPプロジェクトIDと番号、サービスアカウントメール、ワークロードアイデンティティプールおよびプロバイダーID、OIDCトークンエンドポイント、クライアントID、クライアントシークレットを入力します。認証タイプは**OIDC Client Credentials**を選択します。必要に応じてリクエストスコープやオーディエンスを設定します。[WIF設定手順](#set-up-workload-identity-federation-in-gcp)を参照してください。
   - **Attached Service Account**。各EMQXノードを対象Bigtableインスタンスとテーブルを含むプロジェクトのCompute Engineインスタンスで実行し、IAM権限を持つサービスアカウントをアタッチします。Bigtableアクセスを許可するOAuthアクセススコープ（例：`cloud-platform`）を使用します。EMQXはインスタンスメタデータからプロジェクトIDとアクセストークンを取得します。この方法ではコネクターに追加認証フィールドは不要です。

   EMQX 6.3.3以降では、WIF初期トークン設定の**Enable TLS**でOIDCトークンエンドポイントへのTLS制御が可能です。TLSおよびサーバー証明書検証はデフォルトで有効です。プライベートCA証明書の発行元CAを指定できます。Googleトークンエンドポイントへの後続リクエストはノード全体のアウトバウンドCAトラストストアでサーバー証明書を検証します。

4. **Test Connectivity**をクリックします。テストが失敗した場合は[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)を参照し、再試行してください。
5. テストが成功したら**Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**になっていることを確認します。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**に移動し、ルールIDを`docs_bigtable_send`とします。
2. 以下のルールSQLを入力します。

   ```sql
   SELECT
     clientid AS rk,
     'cf' AS fn,
     '' AS cq,
     payload AS v,
     publish_received_at * 1000 AS tm
   FROM
     "t/bigtable"
   ```

3. **Add Action**をクリックし、**Bigtable**を選択して新しいアクション（シンク）を作成します。名前を`docs_bigtable_sink`とし、上記で作成したコネクターを選択します。
4. Bigtableインスタンスの**Instance ID**とテーブルID`mqtt_messages`（リソースパスではなくシンプルなID）を使用します。**Row Key**に`rk`を設定します。**Set Cell**ミューテーションを1つ追加し、**Column Family**に`fn`、**Column Qualifier**に`cq`、**Timestamp (microseconds)**に`tm`、**Value**に`v`を設定します。これらは`${...}`なしのフィールド名です。

5. シンクを作成し、ルールを保存します。シンクはルールのアクション出力に表示される必要があります。基本的な書き込みが成功するまで、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. MQTTクライアントマシンで以下を実行します。`MQTT_HOST`はブローカーの到達可能なアドレスに設定し、必要に応じて認証やTLSオプションを追加してください。

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-bigtable-001 -t t/bigtable -m '{"sample_id":"docs-bigtable-001","msg":"hello Bigtable"}'
   ```

2. Google Cloud Bigtableコンソールで`mqtt_messages`を開きます。キー`docs-bigtable-001`、カラムファミリー`cf`、空のカラムクオリファイアの行を読み取り、最新のセル値に`docs-bigtable-001`が含まれていることを確認します。タイムスタンプはマイクロ秒単位です。

   テストを繰り返す場合は異なるサンプルマーカーやテスト値を使用し、古い結果と新しい書き込みを混同しないようにしてください。EMQXではルールとシンクの統計情報で障害箇所を特定できますが、宛先の結果が完了確認となります。

## データが見つからない場合

| 症状 | チェック項目 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認してください。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いているか、ルールが有効か、トピックフィルターとネームスペースがこのクライアントを含んでいるか確認してください。 |
| ルールはマッチするが書き込みが失敗する | シンクのエラーを調査し、選択したSQLフィールドとテンプレート変数、宛先オブジェクト名、フィールドタイプ、アカウント権限を比較してください。 |
| 宛先固有のチェック | 出力フィールド名は`rk`、`fn`、`cq`、`tm`、`v`でプレースホルダー構文なしを使用し、カラムファミリー`cf`が存在するか確認してください。 |

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効化してください。シンクを削除する前に保留中のリクエストや配信結果を確認し、他のアクションやソースで使用されていなければコネクターを削除してください。テスト用に作成した宛先のレコードやオブジェクトは不要になったら削除してください。ルールを削除しても既存の宛先データは削除されません。

## オプションと動作

コネクターの接続プールサイズはEMQXノードごとにデフォルト`8`です。シンクの**Batch Size**はデフォルト`1000`です。リクエスト量やレイテンシに基づきこれらの設定を調整してください。

Bigtableシンクのフィールドは**ルール出力フィールド名**であり、`${...}`テンプレートではありません。上記ルールSQLの`rk`、`fn`、`cq`、`tm`、`v`を使用します。ここではSet Cellミューテーションのみを扱います。同じ行キー、カラム、タイムスタンプでの後続書き込みは同じセルバージョンを置き換えます。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。成功例を配信保証とせず、計測した要件に基づく本番構成を選択してください。

## 高度な設定

このセクションではBigtableコネクターとシンクの一般的な高度な設定を説明します。

### コネクターの高度な設定

| フィールド | 説明 | デフォルト値 |
| --- | --- | --- |
| **Connection Pool Size** | Bigtable用接続プールの接続数。 | `8` |
| **Connect Timeout** | Bigtableへの接続確立タイムアウト。 | `5s` |
| **Start Timeout** | コネクター起動タイムアウト。 | `5s` |
| **Health Check Interval** | Bigtable接続のヘルスチェック間隔。 | `15s` |
| **Health Check Timeout** | コネクターヘルスチェックのタイムアウト。 | `60s` |

### シンクの高度な設定

| フィールド | 説明 | デフォルト値 |
| --- | --- | --- |
| **Buffer Pool Size** | Bigtableへ送信するデータ処理用のバッファワーカープロセス数。 | `16` |
| **Dispatch Strategy** | バッファワーカーへのリクエスト振り分け戦略。デフォルトはMQTTクライアントID単位。 | `Per Client ID` |
| **Request TTL** | バッファに入ってからリクエストが有効な最大時間。有効期限切れは送信またはアック前に期限切れと判断。 | `45s` |
| **Health Check Interval** | Bigtable接続のヘルスチェック間隔。 | `15s` |
| **Health Check Interval Jitter** | ヘルスチェック間隔に加えるランダムジッター。 | `0ms` |
| **Health Check Timeout** | コネクターヘルスチェックのタイムアウト。 | `60s` |
| **Max Buffer Queue Size** | 各バッファワーカーの最大バッファキューサイズ。 | `256MB` |
| **Batch Size** | 1バッチあたりの最大レコード数。`1`に設定するとバッチ処理を無効化。 | `1000` |
| **Query Mode** | リクエストモード。非同期モードではBigtableへの書き込みがMQTTメッセージパブリッシュをブロックしません。 | `Async` |
| **Inflight Window** | 非同期モードでの最大同時処理リクエスト数。`1`に設定すると非同期の同時実行を制限。順序は振り分け、リトライ、宛先の動作にも依存します。 | `100` |

接続プールサイズはEMQXノードごとです。バッファプール、振り分け戦略、バッチサイズ、インフライトウィンドウと合わせて調整し、クラスターの代表的なワークロードで設定を検証してください。
