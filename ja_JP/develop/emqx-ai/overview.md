<span id="emqx-ai"></span>

# AI 連携

MQTT データをモデルで処理する、デバイスの機能をツールとして公開する、エージェント同士を連携させる、リアルタイム音声対話を組み込むといった目的に応じて、必要なコンポーネントと手順を選びます。

EMQX は MQTT メッセージの転送を担い、以下で紹介するブローカー機能を提供します。モデルの推論、音声・映像の処理、デバイスの操作には、それぞれに対応するプロバイダー、サービス、またはアプリケーションが必要です。

## 目的に応じて手順を選ぶ

| 目的 | 手順 | 必要なコンポーネント |
| --- | --- | --- |
| MQTT ペイロードの分類、要約、情報の付加 | [LLM プロバイダーの選択](../flow-designer/llm-based-data-processing.md) | EMQX の Flow Designer またはルール、対応するモデルプロバイダー、処理結果の出力先 |
| AI アプリケーションからデバイスのツールを呼び出す | [MCP over MQTT](mcp-over-mqtt/overview.md) | MCP ホストとクライアント、MQTT 対応 SDK を使用するデバイス側の MCP サーバー |
| HTTP ベースの MCP クライアントから MQTT デバイスのツールを呼び出す | [MCP ブリッジ](mcp-bridge/overview.md) | 互換性のあるブリッジプラグインと MQTT 経由でツールを提供するサーバー。プラグインのバージョン要件を確認してください。 |
| エージェントを検出し、タスクをやり取りする | [A2A over MQTT](a2a-over-mqtt/overview.md) | EMQX の A2A レジストリと、対応するトランスポートを実装したエージェント |
| Volcengine RTC で音声対話を実現する | [Volcengine RTC クイックスタート](rtc-services/volcengine-rtc/quick-start.md) | デモのバックエンドとフロントエンド、RTC サービスとモデルサービス、必要に応じて MQTT デバイスのツール |
| OpenAI Realtime で音声対話を実現する | [リアルタイム音声対話のクイックスタート](rtc-services/gpt-realtime/quick-start.md) | セッションを設定するバックエンド、ブラウザまたはデバイス上のメディアクライアント、Realtime API |
| デバイスから録音、画像、診断ファイルを送信する | [MQTT によるファイル転送](../file-transfer/introduction.md) | EMQX のファイル転送機能、そのコマンドプロトコルを実装したクライアント、ローカルまたは S3 互換のストレージ |

データ処理の手順は、プロバイダー別に [OpenAI](../flow-designer/openai-node-quick-start.md)、[Anthropic](../flow-designer/anthropic-node-quick-start.md)、[Gemini](../flow-designer/gemini-node-quick-start.md) を参照してください。[Flow Designer](../flow-designer/introduction.md) で入力、処理、出力を接続します。リクエストの処理や失敗時の動作については、[LLM 処理リファレンス](../flow-designer/llm-processing-reference.md)を参照してください。

<span id="an-intelligent-iot-architecture-centered-on-emqx-and-rtc-services"></span><span id="emqxとrtcサービスを中心としたインテリジェントiotアーキテクチャ"></span>

## データの流れと各コンポーネントの役割

<img src="./assets/overview2.png" alt="デバイス、MQTT、RTC、アプリケーションの各レイヤー" width="2136" height="880" style="height: auto;" />

| レイヤー | 役割 | 設計時の検討事項 |
| --- | --- | --- |
| デバイス入力 | センサーが状態とイベントをパブリッシュし、マイクとカメラが音声と映像を取得します。 | アプリケーションに必要な測定値、タイムスタンプ、識別情報、コンテキストを決めます。 |
| MQTT 通信 | EMQX がクライアントを認証し、トピックのアクセス権を適用してメッセージをルーティングします。 | トピックの所有者、配信要件、テナント間の境界を定めます。 |
| モデルとアプリケーション | アプリケーションや処理ノードがデバイスデータと利用を許可された外部知識を組み合わせ、モデルを呼び出します。 | モデル、入力ポリシー、検証方法、失敗時の処理を決めます。 |
| 音声・映像サービス | RTC または Realtime サービスがメディアを転送します。 | クライアントで扱うメディア、認証方法、セッションの管理方法を決めます。 |
| デバイスツール | MCP サーバーが個々の操作を公開し、MCP ホストのクライアントが呼び出します。 | デバイスの状態を変更する前に、呼び出し元の権限を確認し、引数を検証します。 |
| エージェント間の連携 | エージェントカードを使ってエージェントを検出し、A2A トランスポートでリクエストと結果をやり取りします。 | タスクの状態管理、タイムアウト、アプリケーションでの結果処理を実装します。 |

MQTT の確認応答、モデルの応答、デバイスの操作完了は、それぞれ別の段階です。デバイスを制御する場合は、操作後の状態を確認し、呼び出し元に報告してください。イベントを処理する場合は、通信プロトコルだけで遅延が保証されると考えず、センサーのイベント発生からアプリケーションの応答までの時間を測定してください。

<span id="core-of-ai-hardware-real-time-accurate-and-context-rich-perception-with-multimodal-interaction"></span><span id="aiハードウェアの核-リアルタイムかつ正確でコンテキスト豊かな知覚とマルチモーダルインタラクション"></span><span id="multi-source-data-enabling-ai-to-understand-the-real-world"></span><span id="マルチソースデータ-aiが現実世界を理解するために"></span><span id="real-time-event-awareness-understanding-changes-at-the-millisecond-level"></span><span id="リアルタイムイベント認識-ミリ秒単位の変化を理解する"></span><span id="perception-emqx-as-the-provider-of-real-time-context-for-ai-world-models"></span><span id="知覚-ai世界モデルのリアルタイムコンテキストを提供するemqx"></span><span id="further-reading"></span><span id="詳細はこちら"></span>

### モデルに必要なコンテキストを提供する

センサーの測定値には、デバイスの識別情報、測定時刻、単位を添えてください。タスクに必要な場合に限り、利用を許可されたクラウド上の知識やアプリケーションのコンテキストと組み合わせます。デバイスを EMQX に接続しただけでは、モデルはデバイスの現在の状態を把握できません。

ルールやアプリケーションロジックで、モデルを呼び出す必要がある状態変化を選別します。結果が一意に決まる計算や安全に関わる判断は、検証済みのコードで行ってください。特に機器の動作につながる場合は、モデルの出力を必ず検証してから使用します。

<span id="multimedia-interaction-enabling-natural-human–machine-communication"></span><span id="マルチメディアインタラクション-自然な人機コミュニケーションを実現"></span><span id="hearing-seeing-and-speaking-audio-and-video-stream-access-and-processing"></span><span id="聴覚・視覚・発話-音声・映像ストリームのアクセスと処理"></span><span id="further-reading-1"></span><span id="詳細はこちら-1"></span>

### メディア転送とデバイス制御を分ける

音声対話の例では、音声は RTC または Realtime サービスを経由します。デバイスイベントやツールの制御メッセージを利用する場合は、MQTT で送受信します。ファイル転送は作成済みのバイナリファイルを扱うため、リアルタイムの音声・映像セッションの代わりにはなりません。

<span id="six-essential-elements-for-building-intelligent-hardware"></span><span id="インテリジェントハードウェア構築のための6つの必須要素"></span><span id="input-capabilities"></span><span id="入力機能"></span><span id="output-capabilities"></span><span id="出力機能"></span>

### デバイスの入力を操作につなげる

デバイスでは、センサーの測定値、マイクの音声、カメラの画像を組み合わせて利用できます。たとえば、エッジアプリケーションでノイズ抑制やエコーキャンセルを行ってから音声を認識します。文字起こしの結果を LLM で解釈したり、画像とテキストを視覚言語モデル（VLM）で処理したりできます。その後、アプリケーションで応答音声を合成するか、ツールを呼び出して音量を調整したり、カメラを起動したりします。

<img src="./assets/overview1.png" alt="センサー、音声、画像の入力とデバイスの応答" width="1280" height="820" style="height: auto;" />

<span id="understanding-integrating-llms-and-vlms"></span><span id="理解-llmとvlmの統合"></span>

アプリケーション側でモデルを統合する場合は、[Qwen](https://www.aliyun.com/product/tongyi) と [Doubao](https://www.volcengine.com/product/doubao) を参照してください。Flow Designer のノードを使用する前に API の互換性を確認してください。

<span id="action-mcp-device-control-—-the-bridge-between-ai-and-devices"></span><span id="行動-mcpデバイス制御-—-aiとデバイスの架け橋"></span><span id="further-reading-2"></span><span id="詳細はこちら-2"></span>

### デバイスを制御し、エージェントを連携させる

[MCP over MQTT](mcp-over-mqtt/overview.md) を使ってデバイスの操作をツールとして公開します。成功を報告する前に、実行結果を確認してください。

<img src="./assets/overview3.png" alt="MCP によるデバイス制御" width="1920" height="285" style="height: auto;" />

<span id="coordination-a2a-over-mqtt-—-agent-to-agent-collaboration"></span><span id="連携-a2a-over-mqtt-—-エージェント間コラボレーション"></span><span id="further-reading-3"></span><span id="詳細はこちら-3"></span>

複数のエージェントが関わるタスクでは、[A2A over MQTT](a2a-over-mqtt/overview.md) を使ってエージェントを検出し、タスクをやり取りします。メディアの転送については、[Volcengine RTC](rtc-services/volcengine-rtc/overview.md) を参照してください。

<span id="typical-intelligent-agent-interaction-scenarios"></span><span id="典型的なインテリジェントエージェントの対話シナリオ"></span>

## 音声対話やデバイス制御のシナリオを選ぶ

| シナリオ | 手順 | 成功の確認方法 |
| --- | --- | --- |
| 音声対話 | [音声のみで対話する](rtc-services/volcengine-rtc/scenarios/voice-chat.md) | ユーザーが話しかけると応答が返り、セッションを停止できます。 |
| 音声による機器の制御 | [音声で機器を操作する](rtc-services/volcengine-rtc/scenarios/voice-control-hardware.md) | 許可されたツール呼び出しによって対象デバイスの状態が変わり、結果が返ります。 |
| デバイスを起点とする音声応答 | [デバイスイベントで音声応答を開始する](rtc-services/volcengine-rtc/scenarios/device-triggered-voice.md) | 選択したセンサーイベントに対して期待どおりの音声が返り、応答が繰り返し発生しません。 |

各例では特定のプロバイダーとコンポーネントのバージョンを使用しています。カメラ入力、別のモデル、別のハードウェアプラットフォームを追加するには、プロバイダーがサポートする API を確認し、アプリケーションを調整してください。EMQX の機能を有効にするだけでは利用できません。

## MCP SDK を選ぶ

アプリケーションやデバイスに合った SDK を選択してください。

- [Python](sdks/mcp-sdk-python.md)
- [TypeScript](sdks/mcp-sdk-typescript.md)
- [Erlang](sdks/mcp-sdk-erlang.md)
- [ESP32 C](sdks/mcp-sdk-esp32-c.md)
- [C（Paho MQTT）](sdks/mcp-sdk-paho-c.md)
- [Kotlin](sdks/mcp-sdk-kotlin.md)

プロトコルの詳細は、[MCP アーキテクチャ](mcp-over-mqtt/architecture.md)、[トランスポート仕様](mcp-over-mqtt/specification.md)、[A2A アーキテクチャ](a2a-over-mqtt/architecture.md)を参照してください。

## 本番環境への移行に備える

認証情報と権限を、デバイス、エージェント、アプリケーションの識別情報に関連付けます。プロバイダーのシークレットはバックエンドで保管し、処理に必要な MQTT トピックとツールにのみアクセスを許可します。モデルが生成したツールの引数を検証し、重要な操作には適切な承認を求めてください。

アプリケーションからプロバイダーを呼び出す際のタイムアウト、同時実行数、コストの上限を設定します。シークレットや不要なペイロードをログに残さず、入力と出力の対応関係を記録してください。展開範囲を広げる前に、正常終了、操作の拒否、プロバイダーやデバイスの障害の各ケースを検証します。[セキュリティチェックリスト](../../guides/access-control/security-checklist.md)と[テナントの分離](../../guides/multi-tenancy/namespace-overview.md)を参照してください。
