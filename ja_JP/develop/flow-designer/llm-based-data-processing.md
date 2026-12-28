<span id="llm-based-mqtt-data-processing"></span><span id="llmベースのmqttデータ処理"></span>

# LLM 処理ノードを選択する

LLM ノードを使用すると、MQTT メッセージから選択した内容を要約、分類結果、説明などのテキストに変換できます。まずはメッセージ量の少ないテスト用トピックを使用し、送信先で返されたテキストを確認してください。

計算、検証、ルーティングで同じ入力に対して常に同じ結果が必要な場合は、[Rule SQL](../data-integration/rule-sql-syntax.md) を使用します。エージェントがツールを検出して呼び出す場合は、[MCP over MQTT](../emqx-ai/mcp-over-mqtt/overview.md) を使用します。

Flow Designerは EMQX 5.10.0 以降で LLM 処理をサポートしています。使用できる API は EMQX のバージョンとプロバイダーによって異なります。

<span id="supported-llm-providers"></span><span id="対応llmプロバイダー"></span><span id="quick-start"></span><span id="クイックスタート"></span>

## API とプロバイダーを選択する

| サービス | ガイド | EMQX 6.3.4 で使用する API |
|---|---|---|
| OpenAI | [センサー測定値の要約](openai-node-quick-start.md) | Flow Designerの OpenAI ノードが `openai_response` プロファイルを作成し、`/responses` を呼び出します。 |
| Anthropic | [Claude による測定値の処理](anthropic-node-quick-start.md) | `anthropic` で `/messages` を呼び出します。 |
| Google Gemini | [分析結果をパブリッシャーに送信する](gemini-node-quick-start.md) | `openai` で Gemini の OpenAI 互換エンドポイント `/chat/completions` を呼び出します。 |
| その他の OpenAI 互換サービス | [プロバイダーとプロファイルのリファレンス](llm-processing-reference.md#provider-types-and-endpoints) | 互換性の表記だけで判断せず、実際に対応している Responses または Chat Completions に合わせます。 |

プロバイダーのアカウントで利用でき、選択した API に対応しているモデルを選択します。モデルの検出に失敗すると、ダッシュボードは同梱のモデル一覧を表示することがあります。一覧に表示されても、現在も提供されているモデルかどうかや、使用するキーでアクセスできるかどうかは保証されません。

<span id="feature-overview"></span><span id="機能概要"></span><span id="key-concepts"></span><span id="主要な概念"></span><span id="how-it-works"></span><span id="動作概要"></span>

## データの流れを設計する

```mermaid
graph LR
  A[MQTT Message] --> B[Flow Designer Node]
  B --> C["Rule SQL (ai_completion)"]
  C --> D[LLM API]
  D --> E[LLM Response]
  E --> F[Downstream Node]
```

名前を付けた**プロバイダー**にエンドポイントと認証情報を保存します。**Completion Profile** でそのプロバイダー、モデル、プロンプトを選択します。フローは Rule SQL 関数 `ai_completion` を呼び出し、返されたテキストに `summary` などのエイリアスを割り当てます。このテキストは Republish ノード、データベースアクション、その他のサポート対象の Sink で使用できます。

LLM の呼び出しはルールの評価中に行われます。呼び出しの遅延やプロバイダーの制限が処理に影響するため、スループットの高いストリームの全メッセージを送信する前に、実測に基づいて処理能力を見積もってください。アプリケーションの要件が許す場合は、モデルを呼び出す前にデータをフィルタリングまたは集約します。

<span id="configure-llm-based-processing-nodes"></span><span id="llmベース処理ノードの設定"></span>

## 処理ノードを設定する

[Flow Designer](./introduction.md)で **Processing** からノードをドラッグし、**Messages** または **Data Processing** に接続します。`event`、`id`、`clientid`、`username`、`payload` などから入力を選択し、[ノードのフィールド](llm-processing-reference.md#configure-the-node-fields)を設定してノードを保存します。

<span id="configure-an-openai-node"></span><span id="openaiノードの設定"></span>

### OpenAI

Responses 対応モデルを使用し、出力のエイリアスを `summary` に設定します。[OpenAI ノードの設定](./openai-node-quick-start.md)を参照してください。

<span id="configure-an-anthropic-node"></span><span id="anthropicノードの設定"></span>

### Anthropic

Max Tokens と Anthropic API のバージョンは、モデル ID とは別に設定します。[Anthropic ノードの設定](./anthropic-node-quick-start.md)を参照してください。

<span id="configure-a-gemini-node"></span><span id="geminiノードの設定"></span>

### Gemini

OpenAI 互換のベース URL を使用し、クライアントごとに応答を返すために `clientid` を保持します。[Gemini ノードの設定](./gemini-node-quick-start.md)を参照してください。

## トラフィックを流す前に受け入れ基準を決める

- プロバイダーへの送信が許可されたフィールドのみを送信します。プロンプト、入力、出力はデバッグログやトレースにも記録される場合があります。
- 出力は生成されたテキストとして扱います。機械の操作、課金、設備の保護に使用する前に検証してください。
- 出力と入力を照合できるよう、モデルの応答とは別に識別子を保持します。
- プロバイダーの障害を想定してテストします。一般的な HTTP エラーやトランスポートエラーでは空文字列が返されるため、SQL の評価が成功しても有用な結果が得られない場合があります。
- プロバイダーのエラー、経過時間、送信先での受信状況を監視します。空の結果を除外するフィルターを使用し、結果が得られない場合や拒否された場合の処理方針をアプリケーション側で定めます。

デフォルト値、API の種類、SQL のシグネチャ、障害時の動作は [LLM 処理リファレンス](llm-processing-reference.md)を参照してください。

<span id="more-information"></span><span id="さらに詳しく"></span>

[EMQX 5.10 の LLM 統合の紹介](https://www.emqx.com/en/blog/introducing-llm-integration-in-emqx-5-10)
