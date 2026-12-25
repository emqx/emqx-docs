---
description: "MQTT ペイロードを Bigtable のセルに書き込み、行キーとセルの値を確認します。"
---

# MQTT データを Bigtable に送信する

MQTT ペイロードを Bigtable のセルに書き込み、行キーとセルの値を確認します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュした後、転送先で確認します。

<a id="before-you-begin"></a>

## 前提条件

- 既存の EMQX Enterprise 環境と、コネクター、ルール、アクション（Sink）を作成できる Dashboard アカウント。
- **すべての EMQX ノード**から転送先へのネットワークアクセス。ポート、認証、TLS の要件も満たす必要があります。`127.0.0.1` は現在のプロセスまたはコンテナを指します。異なるコンテナにアクセスできるのは同じネットワーク名前空間を共有している場合のみです。
- MQTTX CLI などの MQTT クライアントと、以下のトピックにパブリッシュする権限。CLI の例ではポート `1883` の暗号化されていないローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証および TLS オプションを調整してください。
- テスト専用の転送先、または既存の転送先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 転送先を準備する

<a id="create-and-manage-bigtable-resources-in-gcp"></a>

### GCP で Bigtable リソースを作成および管理する

EMQX で Bigtable データ統合を設定する前に、Google Cloud で対象の Bigtable リソースを作成します。

1. Google Cloud コンソールで **Bigtable** ページを開きます。
2. Bigtable インスタンスを作成または選択します。インスタンスを作成する際の **Instance name** は Google Cloud コンソール上の表示名としてのみ使用されます。`EMQX MQTT Messages` など、識別しやすい名前を入力できます。**Instance ID** は後で EMQX で使用する値です。`emqxinst` などのシンプルで一意の識別子を指定してください。
3. テーブルを作成します。`mqtt_messages` などのテーブル ID を控えておきます。
4. テーブルに `cf` などの列ファミリーを 1 つ以上作成します。

   ::: tip

   EMQX では **Instance ID** と **Table ID** を使用します。Google Cloud コンソール上のインスタンス表示名や `projects/<project-id>/instances/<instance-id>` などの完全修飾リソース名は使用しません。

   :::

<a id="create-service-account-key-in-gcp"></a>

### GCP でサービスアカウントキーを作成する

**Service Account JSON** 認証を使用するには、Google Cloud のサービスアカウントを作成し、JSON 形式のキーを生成します。

1. GCP アカウントで[サービスアカウント](https://developers.google.com/identity/protocols/oauth2/service-account#creatinganaccount)を作成します。
2. サービスアカウントに Bigtable インスタンスとテーブルへの書き込み権限を付与します。例えば、対象テーブルのデータの読み取りと書き込みを許可する Bigtable ロールを割り当てます。
3. 作成したサービスアカウントのメールアドレスをクリックします。
4. **Keys** タブをクリックします。**Add key** ドロップダウンリストから **Create new key** を選択し、JSON 形式のキーをダウンロードします。

   ::: tip

   サービスアカウントキーは安全に保管してください。後で Bigtable コネクターを作成する際に使用します。

   :::

<a id="set-up-workload-identity-federation-in-gcp"></a>

### GCP で Workload Identity Federation を設定する

Workload Identity Federation（WIF）を使用すると、EMQX は長期間有効なサービスアカウントキーファイルを使用せずに GCP リソースにアクセスできます。EMQX は Microsoft Azure などの外部 ID プロバイダーから取得したトークンを GCP Security Token Service を介して一時的な GCP トークンに交換し、そのトークンを使用して GCP サービスアカウントを偽装します。トークンは自動的に更新されます。

WIF を使用する場合は、コネクターを作成する前に GCP プロジェクトで以下の設定を行います。

1. Google Cloud コンソールで **IAM & Admin** -> **Workload Identity Federation** を開き、Workload Identity プールを作成して **Pool ID** と **Project Number** を控えておきます。
2. プールにプロバイダーを追加し、**Provider ID** を控えておきます。OIDC ベースの認証では、クライアント ID、クライアントシークレット、トークンエンドポイント URI、リクエストスコープを含む OAuth 2.0 クライアント認証情報を外部 ID プロバイダーから取得します。
3. Workload Identity プールに、Bigtable インスタンスとテーブルへのアクセス権を持つ GCP サービスアカウントを偽装する権限を付与します。サービスアカウントのメールアドレスを控えておきます。
4. Bigtable リソースが含まれるプロジェクトの **GCP Project ID** を控えておきます。

::: tip

詳細な手順については [Workload Identity Federation の構成](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers)を参照してください。

:::

例：Microsoft Azure（Entra ID）

[Microsoft Entra ID](https://portal.azure.com/) で API を公開するアプリケーションを登録し、クライアントシークレットを作成します。コネクターの設定時には以下の値を使用します。

| コネクターフィールド | 値 |
| --- | --- |
| **OAuth Token Endpoint URI** | `https://login.microsoftonline.com/<tenant-id>/oauth2/v2.0/token` |
| **OAuth Client ID** | アプリケーション（クライアント）ID（GUID） |
| **OAuth Client Secret** | アプリケーション用に生成したクライアントシークレット |
| **OAuth Request Scope** | `api://<application-id>/.default` |

::: note

対象アプリケーションのスコープをリクエストし、トークンの `aud` クレームが GCP WIF プロバイダーのオーディエンス設定を満たすことを確認してください。サービスアカウントの偽装権限を付与する際は、サブジェクトをプロバイダーの `google.subject` マッピングに合わせます。`assertion.oid` にマッピングされている場合は、Azure ポータルの **Enterprise applications** にあるサービスプリンシパルの **Object ID** を使用します。

:::

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. EMQX Dashboard で **Integration -> Connectors -> Create** を開きます。
2. **Bigtable** を選択し、コネクターの名前を `docs_bigtable` に設定します。
3. 接続設定を行います。

   | フィールド | この手順で使用する値 |
   | --- | --- |
   | Authentication | `Service Account JSON` |
   | GCP Service Account Credentials | サービスアカウントキーの JSON をアップロード |
   | TLS | Bigtable サービスへの接続で TLS とサーバー証明書の検証を有効のままにします。どちらもデフォルトで有効です。 |

   この例では JSON キーを使用します。キーを使用しない認証では、次のいずれかを選択します。

   - **Workload Identity Federation (WIF)**。GCP のプロジェクト ID と番号、サービスアカウントのメールアドレス、Workload Identity プールとプロバイダーの ID、OIDC トークンエンドポイント、クライアント ID、クライアントシークレットを入力します。認証情報のタイプとして **OIDC Client Credentials** を選択します。プロバイダーの要件に応じてリクエストスコープまたはオーディエンスを設定してください。[WIF の設定手順](#set-up-workload-identity-federation-in-gcp)を参照してください。
   - **Attached Service Account**。対象の Bigtable インスタンスとテーブルが含まれるプロジェクト内の Compute Engine インスタンスで各 EMQX ノードを実行します。対象リソースへのアクセスを許可する IAM 権限を持つサービスアカウントをアタッチし、`cloud-platform` など Bigtable へのアクセスを許可する OAuth アクセススコープを使用します。EMQX はインスタンスメタデータからプロジェクト ID とアクセストークンを取得します。この方法ではコネクターに追加の認証フィールドを設定する必要はありません。

   WIF のトークン取得用の個別の接続では、EMQX 6.3.3 以降、Workload Identity Federation の初期トークン設定にある **Enable TLS** で OIDC トークンエンドポイントへのリクエストに対する TLS を制御できます。TLS とサーバー証明書の検証はデフォルトで有効です。プライベート CA の証明書を使用している場合は、その発行元の CA を指定してください。その後の Google トークンエンドポイントへのリクエストでは、ノード全体に適用される送信接続用の CA 信頼ストアを使用してサーバー証明書を検証します。

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テスト失敗時のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って対処し、再試行してください。
5. テストが成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開き、ルール ID に `docs_bigtable_send` を使用します。
2. 以下のルール SQL を入力します。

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

3. **Add Action** をクリックし、**Bigtable** を選択して新しいアクション（Sink）を作成します。名前を `docs_bigtable_sink` に設定し、上で作成したコネクターを選択します。
4. Bigtable インスタンスの **Instance ID** と **Table ID** `mqtt_messages` を使用します（リソースパスではなくシンプルな ID）。**Row Key** を `rk` に設定します。**Set Cell** ミューテーションを 1 つ追加し、**Column Family** を `fn`、**Column Qualifier** を `cq`、**Timestamp (microseconds)** を `tm`、**Value** を `v` に設定します。これらは `${...}` を付けないフィールド名です。

5. Sink を作成し、ルールを保存します。ルールの Action Outputs に Sink が表示される必要があります。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと確認

1. MQTT クライアントマシンから以下を実行します。`MQTT_HOST` はブローカーのアクセス可能なアドレスに設定し、必要に応じてリスナーの認証オプションや TLS オプションを追加します。

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-bigtable-001 -t t/bigtable -m '{"sample_id":"docs-bigtable-001","msg":"hello Bigtable"}'
   ```

2. Google Cloud Bigtable コンソールで `mqtt_messages` を開きます。行キーが `docs-bigtable-001`、列ファミリーが `cf`、列修飾子が空の行を読み取ります。最新のセル値に `docs-bigtable-001` が含まれることを確認してください。タイムスタンプの単位はマイクロ秒です。

   テストを繰り返す場合は別のサンプル識別子やテスト値を使用し、以前の書き込み結果を新しい結果と取り違えないようにします。EMQX のルールと Sink の統計は失敗箇所の特定に役立ちます。完了したことは転送先の結果によって確認してください。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストし、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュが対象のブローカーに届いたこと、ルールが有効であること、トピックフィルターと名前空間がこのクライアントを対象としていることを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sink のエラーを確認します。SQL で選択したフィールドとテンプレート変数、転送先のオブジェクト名、フィールド型、アカウント権限を比較します。 |
| 転送先固有の確認事項 | プレースホルダー構文を付けずに出力フィールド名 `rk`、`fn`、`cq`、`tm`、`v` を使用し、列ファミリー `cf` が存在することを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。不要になったらテストルールを無効にします。Sink を削除する前に未処理のリクエストと配信結果を確認します。コネクターは他のアクションや Source が使用していない場合にのみ削除します。転送先のレコードやオブジェクトは、このテスト専用に作成され、不要になった場合にのみ削除してください。ルールを削除しても、書き込み済みのデータは転送先から削除されません。

<a id="options-and-behavior"></a>

## 設定オプションと動作

コネクターの接続プールサイズのデフォルトは EMQX ノードごとに `8` です。Sink の **Batch Size** のデフォルトは `1000` です。実測したリクエスト量とレイテンシーに基づいて調整してください。

Bigtable Sink のフィールドは **ルール出力のフィールド名**です。`${...}` テンプレートではなく、上記のルール SQL の `rk`、`fn`、`cq`、`tm`、`v` を使用します。ここでは Set Cell ミューテーションのみを扱います。同じ行キー、列、タイムスタンプを使用した後続の書き込みによって同じセルのバージョンが置き換えられる場合があります。

確認応答の範囲、リトライ、重複、バッファー、フォールバックの動作については[配信と障害処理](delivery.md)を参照してください。本番環境の設定はサンプルの成功だけで配信が保証されると判断せず、測定した要件に基づいて選択してください。

<a id="advanced-settings"></a>

## 詳細設定

このセクションでは Bigtable コネクターと Sink の一般的な詳細設定について説明します。

<a id="connector-advanced-settings"></a>

### コネクターの詳細設定

| フィールド | 説明 | デフォルト値 |
| --- | --- | --- |
| **Connection Pool Size** | Bigtable の接続プール内の接続数。 | `8` |
| **Connect Timeout** | Bigtable への接続確立時のタイムアウト。 | `5s` |
| **Start Timeout** | コネクター起動時のタイムアウト。 | `5s` |
| **Health Check Interval** | Bigtable 接続のヘルスチェック間隔。 | `15s` |
| **Health Check Timeout** | コネクターのヘルスチェックのタイムアウト。 | `60s` |

<a id="sink-advanced-settings"></a>

### Sink の詳細設定

| フィールド | 説明 | デフォルト値 |
| --- | --- | --- |
| **Buffer Pool Size** | Bigtable に送信するデータの処理に使用するバッファーワーカープロセス数。 | `16` |
| **Dispatch Strategy** | バッファーワーカーへのリクエストの振り分け方式。デフォルトでは MQTT クライアント ID に基づいて振り分けます。 | `Per Client ID` |
| **Request TTL** | リクエストがバッファーに入った後、有効でいられる最大時間。送信または確認応答の前に期限が切れたリクエストは期限切れとして扱われます。 | `45s` |
| **Health Check Interval** | Bigtable 接続のヘルスチェック間隔。 | `15s` |
| **Health Check Interval Jitter** | ヘルスチェック間隔に追加されるランダムな時間のばらつき。 | `0ms` |
| **Health Check Timeout** | コネクターのヘルスチェックのタイムアウト。 | `60s` |
| **Max Buffer Queue Size** | バッファーワーカーごとのバッファーキューの最大サイズ。 | `256MB` |
| **Batch Size** | 1 バッチで書き込む最大レコード数。`1` に設定するとバッチ処理が無効になります。 | `1000` |
| **Query Mode** | リクエストモード。非同期モードでは Bigtable への書き込みが MQTT メッセージのパブリッシュをブロックしません。 | `Async` |
| **Inflight Window** | 非同期モードで処理中のリクエストの最大数。非同期の同時処理を制限するには `1` に設定します。順序も振り分け、リトライ、転送先の動作によって異なります。 | `100` |

接続プールサイズは EMQX ノードごとの設定です。バッファープール、振り分け方式、バッチサイズ、Inflight Window と合わせて調整します。クラスターの実際の負荷を代表するワークロードで設定を検証してください。
