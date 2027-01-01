---
description: "認証情報、リソースの命名、Source のフィールド、属性、確認応答の設定を確認できます。"
---

# Google Cloud Pub/Sub データ統合リファレンス

認証情報、リソースの命名、Source のフィールド、属性、確認応答の設定を確認できます。

<a id="authentication"></a>

## 認証

どちらのコネクタータイプでも以下の認証方式を利用できます。統合に参加するすべての EMQX ノードから認証情報を使用できる必要があります。

| 方式 | 準備 | コネクターのフィールド |
| --- | --- | --- |
| Service Account JSON | サービスアカウントを作成して JSON キーをダウンロードし、必要な Pub/Sub 権限のみを付与します。 | **Service Account JSON** をアップロードします。キーは機密情報として保護してください。 |
| Workload Identity Federation | Workload Identity プール・プロバイダー、許可された外部 ID、サービスアカウントへのなりすまし権限、そのサービスアカウントの Pub/Sub アクセス権限。 | GCP Project ID、Project Number、Service Account Email、Workload Identity Pool ID、Workload Identity Provider ID。初期 OIDC トークンの Endpoint URI、OAuth Client ID、OAuth Client Secret、オプションの Scope。 |
| Attached Service Account | サービスアカウントをアタッチした Compute Engine 上の EMQX、適切な OAuth アクセススコープ、IAM 権限。 | キーのアップロードは不要です。EMQX はインスタンスのメタデータからプロジェクトとトークンを取得します。 |

Workload Identity Federation でサポートされている初期トークンフローは **OIDC with Client Credentials Grant Type** です。コネクターを作成する前に、プロバイダーの属性マッピング、許可されるオーディエンス、なりすましの権限バインディングを設定してください。[Google の WIF 設定](https://cloud.google.com/iam/docs/workload-identity-federation-with-other-providers)を参照してください。

Microsoft Entra ID の **OAuth Client ID** は、アプリケーションのクライアント ID の GUID です。`api://<resource-application-id>/.default` などのスコープで使用するリソースアプリケーションの ID URI とは異なります。発行されたトークンのオーディエンスを GCP プロバイダーに一致させ、IAM Subject をプロバイダーの `google.subject` マッピングに一致させてください。そのマッピングで `assertion.oid` を使用する場合は、サービスプリンシパルの Object ID を使用します。[Microsoft のクライアントクレデンシャルフロー](https://learn.microsoft.com/en-us/entra/identity-platform/v2-oauth2-client-creds-grant-flow)を参照してください。

アタッチされた認証情報を使用するには、各 Compute Engine ノードからメタデータにアクセスできる必要があります。ドキュメントでは、`cloud-platform` OAuth スコープと制限された IAM ロールを組み合わせて利用する方法を基本としています。トピック名は認証プロジェクト内で解決されます。権限があれば完全修飾トピックパスで別のプロジェクトを参照できますが、コンシューマーのサブスクリプションはサービスアカウントのプロジェクトに作成されます。

EMQX 6.3.3 以降、Workload Identity Federation の初期トークン設定の **Enable TLS** で、OIDC トークンエンドポイントへのリクエストの TLS を制御できます。TLS とサーバー証明書の検証はデフォルトで有効です。プライベート CA の証明書の場合は発行元 CA を指定してください。以降の Google トークンエンドポイントへのリクエストでは、ノード全体のアウトバウンド接続用 CA 信頼ストアを使用してサーバー証明書を検証します。

<a id="message-mappings"></a>

## メッセージマッピング

プロデューサーの **Payload Template** に `${payload}` を指定すると、MQTT ペイロードが転送されます。テンプレートが空の場合は、ルールで選択したすべてのフィールドがシリアライズされます。属性のキーと値にはテンプレートを使用できます。展開したキーが空の場合、その属性は省略されます。展開した順序キーが空の場合は `orderingKey` が省略されます。順序キーだけでエンドツーエンドの順序が保証されるわけではありません。

| Source フィールド | 意味 |
| --- | --- |
| `attributes` | オプションの文字列のキー・値属性 |
| `message_id` | Pub/Sub が割り当てた ID |
| `ordering_key` | オプションの順序キー |
| `publishing_time` | Pub/Sub のパブリッシュ時刻 |
| `topic` | 送信元の Pub/Sub トピック |
| `value` | オプションのメッセージデータ |

`${value}` はメッセージデータを抽出し、`${attributes.h1}` は属性を抽出します。欠落したテンプレート値は空文字列になるため、アクションの設定前に必要なフィールドを含めてください。

<a id="advanced-settings"></a>

## 詳細設定

<a id="connector-advanced-settings"></a>

### コネクターの詳細設定

GCP Pub/Sub Producer コネクターと Consumer コネクターでは、同じ詳細設定を使用します。

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| **HTTP Pipelining** | 各応答を待たずに送信できる HTTP リクエストの最大数。`1` に設定すると応答を待ってから次のリクエストを送信します。 | `100` |
| **Connection Pool Size** | 接続プールに保持する接続数。 | `8` |
| **Connect Timeout** | HTTP 接続の確立を待機する最大時間。 | `15` 秒 |
| **Max Inactive** | HTTP クライアントが再接続を試行するまでに許容される無通信状態の最大時間。 | `10` 秒 |
| **Max Retries** | リクエスト送信時にエラーが発生した後の最大再試行回数。 | `2` |
| **Start Timeout** | コネクター作成後、正常な状態になるまで待機する最大時間。 | `5` 秒 |
| **Health Check Interval** | コネクターのヘルスチェック間隔。 | `15` 秒 |
| **Health Check Timeout** | ヘルスチェック結果が返るまでの最大時間。タイムアウトするとコネクターは切断されたとみなされます。 | `60` 秒 |

<a id="advanced-settings-shared-by-the-producer-sink-and-consumer-source"></a>

### Producer Sink と Consumer Source の共通詳細設定

Producer Sink と Consumer Source では以下の詳細設定を共有します。**Health Check Interval** のデフォルト値は異なります。

| フィールド名 | 説明 | Producer Sink のデフォルト値 | Consumer Source のデフォルト値 |
| --- | --- | --- | --- |
| **Request TTL** | リクエストがバッファに入ってから応答または確認応答を受信するまでの最大時間。この時間内にバッファから送信されない場合、または応答や確認応答がない場合、リクエストは期限切れになります。 | `45` 秒 | `45` 秒 |
| **Health Check Interval** | Sink または Source のヘルスチェック間隔。 | `15` 秒 | `30` 秒 |
| **Health Check Interval Jitter** | コネクターを共有するアクションと Source が同時にヘルスチェックを開始しないようにするため、ヘルスチェック間隔に追加される一様ランダムな遅延。 | `0` ミリ秒 | `0` ミリ秒 |
| **Health Check Timeout** | ヘルスチェック結果が返るまでの最大時間。タイムアウトすると Sink または Source は切断されたとみなされます。 | `60` 秒 | `60` 秒 |

<a id="advanced-settings-specific-to-the-producer-sink"></a>

### Producer Sink 固有の詳細設定

GCP Pub/Sub Producer Sink には以下の追加の詳細設定があります。

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| **Buffer Pool Size** | GCP Pub/Sub に送信する前にデータを保存および処理するバッファワーカープロセス数。 | `16` |
| **Dispatch Strategy** | 明示的な選択キーがないリクエストをバッファワーカーに割り当てる方式。`Per Client ID` は同じクライアントからのリクエストを同じワーカーに割り当て、`Random` はワーカー間に分散します。 | `Per Client ID` |
| **Max Buffer Queue Size** | 各バッファワーカーが保持できる最大データ量。 | `256` MB |
| **Batch Size** | 1 バッチあたりの最大リクエスト数。`1` に設定するとバッチ処理が無効になります。 | `1` |
| **Query Mode** | リクエストを同期または非同期で送信するかを制御します。`Async` モードでは、EMQX は GCP Pub/Sub からの応答を待たずにメッセージの処理を続けます。 | `Async` |
| **Inflight Window** | **Query Mode** が `Async` の場合に、応答を受け取ることなく送信できるリクエストの最大数を指定します。`1` にするとこのレイヤーの同時実行数が制限されます。順序が必要な場合は Pub/Sub の順序キーと下流コンシューマーを別途設定してください。 | `100` |

<a id="advanced-settings-specific-to-the-consumer-source"></a>

### Consumer Source 固有の詳細設定

GCP Pub/Sub Consumer Source には以下の追加の詳細設定があります。

| フィールド名 | 説明 | デフォルト値 |
| --- | --- | --- |
| **Ack Deadline** | 配信済みメッセージに対して Source が確認応答を返すまで GCP Pub/Sub が待機するおおよその時間。期限を過ぎると GCP Pub/Sub はメッセージを再配信することがあります。対応範囲は `10` ～ `600` 秒です。 | `60` 秒 |

<a id="acknowledgment-and-replay"></a>

## 確認応答と再配信

確認応答の期限は、Pub/Sub が配信済みメッセージを再配信できるようになるまでの待機時間です。MQTT サブスクライバーの受信期限とは異なります。Source から Republish へのフローでは、Pub/Sub、ルール、ブローカーのパブリッシュ、サブスクライバーにそれぞれ異なる確認ポイントがあります。コンシューマーが重複を許容できるように設計し、メッセージ ID またはアプリケーション ID を使用して検証してください。[配信動作](delivery.md)を参照してください。

EMQX 6.3.4 以降では、Producer Sink と Consumer Source で HTTP エラーの処理が異なります。

- **Producer Sink**：EMQX は HTTP 429、500、502、503、504 を回復可能なエラーとして扱い、レスポンス本文が空でもパブリッシュリクエストを再試行できます。
- **Consumer Source**：HTTP 429、500、502、503、504 のいずれかを受信すると、EMQX はメッセージの取得を再試行する頻度を下げます。HTTP 403 を受信すると、権限の取り消しを検出するためにサブスクリプションを再確認します。

設定と検証の手順は[送信](data-bridge-gcp-pubsub.md)および[受信](data-bridge-gcp-pubsub-receive.md)のガイドを参照してください。
