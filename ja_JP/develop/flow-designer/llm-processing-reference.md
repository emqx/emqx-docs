# LLM 処理リファレンス

このページでは、プロバイダーと Completion Profile の設定方法、Rule SQL からのプロファイルの呼び出し方法、出力の解釈について説明します。

<span id="provider-types-and-endpoints"></span>

## プロバイダーの種類とエンドポイント

| 設定タイプ | Base URL に追加されるリクエストパス | デフォルトの Base URL | EMQX が抽出する結果 |
|---|---|---|---|
| `openai_response` | `responses` | `https://api.openai.com/v1` | `status: completed` の応答に含まれるアシスタントの `output_text` ブロックを連結したテキスト |
| `openai` | `chat/completions` | `https://api.openai.com/v1` | 選択肢が 1 つの想定どおりの応答に含まれる `choices[0].message.content` |
| `anthropic` | `messages` | `https://api.anthropic.com/v1` | 最初のコンテンツブロックのテキスト。このブロックはテキストブロックである必要があります。 |

Flow Designerの **OpenAI** ノードは `openai_response` を使用します。**Gemini** ノードは `openai` と `https://generativelanguage.googleapis.com/v1beta/openai/` を使用します。設定スキーマに `gemini` というプロバイダータイプはありません。Base URL に `chat/completions`、`responses`、`messages` を手動で追加しないでください。

カスタムエンドポイントは、選択したリクエスト形式を受け入れ、アダプターが想定する形式の応答を返す必要があります。URL を変更するだけでは API 間の変換は行われません。Google の [OpenAI 互換エンドポイント](https://ai.google.dev/gemini-api/docs/openai)と OpenAI の [Responses](https://developers.openai.com/api/docs/guides/text) および [Chat Completions](https://developers.openai.com/api/reference/resources/chat/subresources/completions/methods/create) のドキュメントを参照してください。

<span id="configure-the-node-fields"></span>

EMQX 6.3.3 以降では、AI Completion の組み込み HTTP クライアントは、サーバー証明書の検証に使用するデフォルトの CA バンドルを `node.trusted_certs` の設定に従って選択します。デフォルト値の `system_default` では、OS の CA バンドルを使用します。モデルのエンドポイントがプライベート CA の発行した証明書を使用する場合は、[アウトバウンド TLS 向け信頼済み CA 証明書](../../guides/network/tls-certificate.md#アウトバウンドtls向け信頼済みca証明書)を参照してください。

## ノードのフィールドを設定する

| フィールド | 仕様 |
|---|---|
| Input | 未加工の `payload` など、選択したルールのフィールドまたは式。テキストまたはバイナリデータを送信します。構造化データは明示的にシリアライズしてください。 |
| System Message | 呼び出しごとに使用するプロンプト。プロファイルのデフォルトは空文字列です。 |
| Model | プロバイダー名ではなく、プロバイダーのモデル ID を指定します。アカウントのアクセス権、API との互換性、モデルのライフサイクルを確認してください。 |
| API Key | プロバイダーの認証情報。公開する例や通常のクライアントのペイロードには含めないでください。 |
| Base URL | EMQX ノードからアクセスできる API のルート URL。UI で空欄にすると、対応するデフォルト値が使用されます。 |
| Output Result Alias | 生成されたテキストに付ける名前。たとえば `summary` を指定した場合、アクションテンプレートでは `${summary}` を使用します。 |
| Max Tokens | Anthropic のみ。正の整数を指定します。EMQX スキーマのデフォルトは `100` です。 |
| Anthropic Version | プロバイダーのヘッダー値 `2023-06-01`。旧プロファイルレベルのフィールドは 6.0.0 以降非推奨です。 |

単純なエイリアスは英字またはアンダースコアで始め、英数字とアンダースコアのみを使用します。SQL のキーワードは避けてください。エイリアスとアクションテンプレート内の参照名は一致する必要があります。

スキーマのデフォルトモデルは、OpenAI の API タイプでは `gpt-4o`、Anthropic では `claude-3-5-sonnet-20240620` です。これらは EMQX のデフォルト値であり、現在の推奨モデルを示すものではありません。Gemini のフォームに組み込まれたデフォルト値も過去のものです。現在利用できるモデルを明示的に選択してください。

## タイムアウトとリクエストパラメータ

| プロバイダーのトランスポートオプション | EMQX のデフォルト値 | 用途 |
|---|---|---|
| `connect_timeout` | `1s` | HTTP 接続の確立 |
| `recv_timeout` | `5s` | データの受信待ち |
| `checkout_timeout` | `1s` | HTTP 接続プールからの接続の取得待ち |
| `max_connections` | `50` | HTTP 接続プールに設定するサイズ |

選択したモデルとアプリケーションの許容遅延に合わせてタイムアウトを設定します。実際の環境で並行処理数とスループットを測定してください。これらの設定だけでメッセージ処理の SLA が保証されるわけではありません。

OpenAI Responses アダプターは `model`、`input`、`instructions` を送信します。Chat Completions アダプターは `model` と 2 件のメッセージ（システムとユーザー）を送信します。Anthropic は `model`、`system`、ユーザーメッセージ 1 件、`max_tokens` を送信します。これらのノードから設定できるプロバイダーパラメータは一部に限られます。会話履歴、ストリーミング応答、ツールの実行、汎用のエージェントループも提供されません。

## SQL から Completion Profile を呼び出す

```sql
SELECT
  clientid,
  ai_completion('sensor_summary', payload) AS summary
FROM "sensors/temp_humid"
WHERE summary != ''
```

`ai_completion` の第 1 引数は Completion Profile の名前で、フロー名とは独立しています。`sensor_summary` という名前のプロファイルを作成するか、Flow Designerが生成したプロファイルを再利用してください。再利用するには、**Integration** → **Rules** で対応するルールを開き、この例の `sensor_summary` を生成された SQL の `ai_completion` の第 1 引数に置き換えます。

空文字列を除外するフィルターを使用すると、一般的なプロバイダーエラーの応答が空のペイロードとして再パブリッシュされるのを防げます。生成されたテキストの正しさは検証されません。

次の 2 つのシグネチャをサポートしています。

| シグネチャ | 説明 |
|---|---|
| `ai_completion(profile_name, data)` | プロファイルのシステムプロンプトを使用します。 |
| `ai_completion(profile_name, prompt, data)` | 今回の呼び出しに限りプロンプトを上書きします。 |

引数が 3 つの場合の順序は **profile、prompt、data** です。生成結果が後続の重要な操作を制御する場合は、信頼できない入力からプロンプトを生成しないでください。

## API でプロバイダーとプロファイルを管理する

`/api/v5` プレフィックスと、必要なロールおよび `data_integration` スコープを持つ API キーを使用します。ダッシュボードのログイン認証情報やプロバイダーの API キーとは別の認証情報です。

| リソース | 操作 |
|---|---|
| `/ai/providers` | GET で一覧取得、POST で作成 |
| `/ai/providers/{name}` | GET、PUT、DELETE |
| `/ai/providers/{name}/models` | GET でプロバイダーのモデル ID を取得 |
| `/ai/models` | POST でプロバイダー設定を送信し、プロバイダーを保存せずにモデルを検出 |
| `/ai/completion_profiles` | GET で一覧取得、POST で作成 |
| `/ai/completion_profiles/{name}` | GET、PUT、DELETE |

先にプロバイダーを作成し、次に `provider_name` でそのプロバイダーを参照し、`type` が一致するプロファイルを作成します。設定のルートは `ai.providers` と `ai.completion_profiles` です。ファイルと API の優先順位および永続化については、[設定管理](../../guides/configuration/configuration.md)を参照してください。

複数のルールがプロバイダーやプロファイルを共有できます。変更や削除の前に参照元のルールを確認してください。削除する場合は、まずルールまたはその生成処理の式、次にプロファイル、最後に未使用のプロバイダーを削除します。キーのローテーション時にルール式にキーを貼り付けないでください。

<span id="interpret-failures-and-delivery"></span>

## 障害と配信結果の解釈

| 条件 | 動作または確認事項 |
|---|---|
| キーの拒否やレート制限などの HTTP エラー | アダプターがエラーを記録し、今回の呼び出しに対して空文字列を返します。 |
| HTTP クライアントが返す一般的な接続エラーまたは受信エラー | アダプターがエラーを記録し、空文字列を返します。 |
| Completion Profile が存在しない | `ai_completion` がルール評価エラーを発生させます。 |
| HTTP リクエストは成功したが応答形式が想定外 | 評価に失敗する場合があります。空文字列が返されるとは限りません。 |
| 生成テキストが空でない | モデルがコンテンツを返しました。次の処理の前に形式と意味を検証してください。 |
| MQTT パブリッシュの確認応答を受信した | ブローカーの確認応答だけでは、有用なモデル出力が得られたか、送信先で受信できたかはわかりません。 |

アダプターは同期リクエストを送信します。アクションバッファーや仕様に明記された生成処理の再試行キューは提供されず、モデルの呼び出しが厳密に 1 回だけ行われる保証もありません。アプリケーションが再送すると、モデルが再度呼び出され、追加料金が発生する場合があります。受信した出力に加えて、ルールのエラーとプロバイダーのログを確認してください。

フローを実際に動かすには、[OpenAI](openai-node-quick-start.md)、[Anthropic](anthropic-node-quick-start.md)、[Gemini](gemini-node-quick-start.md) のいずれかのガイドから始めてください。
