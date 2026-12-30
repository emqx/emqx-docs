<span id="llm-based-mqtt-data-processing"></span>

# LLM処理ノードの選択

LLMノードを使用して、選択したMQTTメッセージの内容を要約、分類、説明などのテキストに変換できます。まずは低ボリュームのテスト用トピックで試し、送信先で返されたテキストを確認してください。

決定論的な計算、検証、ルーティングには[Rule SQL](../data-integration/rule-sql-syntax.md)を使用します。ツールの発見と呼び出しを行うエージェントには[MCP over MQTT](../emqx-ai/mcp-over-mqtt/overview.md)を使用してください。

FlowデザイナーはEMQX 5.10.0以降でLLM処理をサポートしています。利用可能なAPIはEMQXのバージョンとプロバイダーによって異なります。

<span id="supported-llm-providers"></span><span id="quick-start"></span>

## APIとプロバイダーの選択

| ご利用のサービス | スタートポイント | EMQXで使用されるAPI |
|---|---|---|
| OpenAI | [センサー読み取り値の要約](openai-node-quick-start.md) | FlowデザイナーのOpenAIノードは`openai_response`プロファイルを作成し、`/responses`を呼び出します |
| Anthropic | [Claudeで読み取り値を処理](anthropic-node-quick-start.md) | `anthropic`で`/messages`を呼び出します |
| Google Gemini | [分析結果をパブリッシュ元クライアントへルーティング](gemini-node-quick-start.md) | `openai`でGeminiのOpenAI互換`/chat/completions`エンドポイントを呼び出します |
| その他のOpenAI互換サービス | [プロバイダーとプロファイルのリファレンス](llm-processing-reference.md#provider-types-and-endpoints) | 実際にResponsesまたはChat Completionsをサポートしていることが必要で、互換ブランドラベルだけでは不十分です。 |

プロバイダーアカウントでアクセス可能かつ選択したAPIをサポートするモデルを選択してください。ダッシュボードは検出に失敗した場合、バンドルされたモデルリストにフォールバックしますが、そのリストに表示されているモデルが利用可能である保証や、キーで使用可能である保証はありません。

<span id="feature-overview"></span><span id="key-concepts"></span><span id="how-it-works"></span>

## データパスの計画

```mermaid
graph LR
  A[MQTTメッセージ] --> B[Flowデザイナーノード]
  B --> C["Rule SQL (ai_completion)"]
  C --> D[LLM API]
  D --> E[LLMレスポンス]
  E --> F[下流ノード]
```

名前付きプロバイダーはエンドポイントと認証情報を保持します。Completionプロファイルはそのプロバイダー、モデル、プロンプトを選択します。フローは`ai_completion` Rule SQL関数を呼び出し、返されたテキストを`summary`などのエイリアスに割り当てます。Republishノード、データベースアクション、または他の対応するシンクがそれを消費できます。

LLM呼び出しはルール評価中に実行されます。そのレイテンシやプロバイダーの制限が処理に影響するため、高スループットのストリームで全てのメッセージを送るのは避け、容量計画を行ってください。アプリケーションの許す範囲でモデル呼び出し前にデータをフィルターまたは集約してください。

<span id="configure-llm-based-processing-nodes"></span>

## 処理ノードの設定

[Flowデザイナー](./introduction.md)で**Processing**からノードをドラッグし、**Messages**または**Data Processing**に接続して、`event`、`id`、`clientid`、`username`、`payload`などの入力を選択します。[ノードフィールドの設定](llm-processing-reference.md#configure-the-node-fields)を行い、ノードを保存してください。

<span id="configure-an-openai-node"></span>

### OpenAI

Responsesモデルを使用し、出力エイリアスを`summary`に設定します。[OpenAIノードの設定](./openai-node-quick-start.md)をご参照ください。

<span id="configure-an-anthropic-node"></span>

### Anthropic

Max TokensとAnthropic APIバージョンはモデルIDとは別に設定します。[Anthropicノードの設定](./anthropic-node-quick-start.md)をご参照ください。

<span id="configure-a-gemini-node"></span>

### Gemini

OpenAI互換のベースURLを使用し、クライアントごとの応答のために`clientid`を保持してください。[Geminiノードの設定](./gemini-node-quick-start.md)をご参照ください。

## トラフィック有効化前の受け入れ定義

- プロバイダーが受信可能なフィールドのみを送信してください。プロンプト、入力、出力はデバッグログやトレースにも表示される可能性があります。
- 出力は生成されたテキストとして扱い、機械的な操作、課金、機器保護に使用する前に検証してください。
- モデルレスポンス外で識別子を保持し、出力と入力の相関が取れるようにしてください。
- プロバイダー障害をテストしてください。一般的なHTTP/トランスポートエラーは空のcompletion文字列を返すため、通常の成功したSQL評価でも有用な結果がない場合があります。
- プロバイダーのエラー、経過時間、送信先の受信状況を監視してください。空でない結果のフィルターや、欠落・拒否された結果に対するアプリケーションポリシーを利用してください。

デフォルト値、APIタイプ、SQLシグネチャ、障害時の挙動については[LLM処理リファレンス](llm-processing-reference.md)をご参照ください。

<span id="more-information"></span>
