---
title: Volcengine 音声サービス
---

<span id="volcano-engine-speech-services"></span>

# Volcengine RTC を介した音声エージェントの接続

Volcengine RTC でデバイスの音声を伝送し、ASR で音声をテキストに変換して、TTS でエージェントの応答を読み上げます。エージェントがデバイスのツールを呼び出したり MQTT イベントを受信したりする場合は、EMQX を追加します。

**対象範囲**：EMQX Enterprise を利用したアプリケーション統合です。RTC、音声サービス、モデル推論、アプリケーションコードはブローカーの外部で実行されます。EMQX のデモでは、Volcengine の `2024-12-01` API と独立した CustomLLM バックエンドを使用します。

## 目的に応じた手順の選択

| 目的 | 参照先 |
| --- | --- |
| ブラウザでコンパニオンのデモを実行し、仮想デバイスを制御する | [音声エージェントのクイックスタート](quick-start.md) |
| 独自の Web アプリケーションに RTC を追加する | [統合のインストールとテスト](installation-and-testing.md) |
| プロバイダーのセッションを設定、開始、更新、停止する | [Volcengine API 統合リファレンス](api.md) |
| デバイス操作を伴わない音声対話を実現する | [音声対話の設計](scenarios/voice-chat.md) |
| 音声で指示されたデバイスコマンドを実行する | [音声制御の設計](scenarios/voice-control-hardware.md) |
| デバイスから受信したイベントを読み上げる | [デバイスイベントに応じた音声通知の設計](scenarios/device-triggered-voice.md) |

<span id="what-is-volcano-engine-speech-services"></span><span id="volcano-engine-speech-services-とは"></span><span id="core-components"></span><span id="コアコンポーネント"></span><span id="rtc-real-time-audio-and-video"></span><span id="rtc-リアルタイム音声・映像"></span><span id="asr-automatic-speech-recognition"></span><span id="asr-自動音声認識"></span><span id="tts-text-to-speech"></span><span id="tts-テキスト読み上げ"></span>

## コンポーネントの役割

| コンポーネント | 役割 | 設定項目 |
| --- | --- | --- |
| デバイスまたはブラウザの RTC クライアント | マイク音声の取得、ルームへの参加、リモート音声の再生 | RTC SDK、ルーム、ユーザー、トークン、メディアのアクセス許可 |
| Volcengine RTC | メディアの伝送と音声セッションの管理 | RTC アプリケーション、API 認証情報、サービス権限 |
| ASR | 受信音声をテキストに変換 | 音声アプリケーション、認識モード、ターン検出 |
| LLM | テキストの解釈、応答の生成、ツールの選択 | Ark エンドポイントまたは CustomLLM の URL と認証 |
| TTS | 生成されたテキストを音声に変換 | 音声アプリケーション、声の種類、互換性のあるリソース、合成設定 |
| アプリケーションエージェント | ビジネスロジックの適用と MCP ツールの呼び出し | モデルの認証情報、デバイスの識別情報、ツールの使用ポリシー、エラー処理 |
| EMQX | エージェントとデバイス間の MQTT メッセージの伝送 | MQTT リスナー、認証、トピックの認可 |

音声とデバイス通信は別々の経路を通ります。

```text
Speech:  browser → RTC → ASR → application agent → TTS → RTC → browser
Tools:   application agent ↔ MCP over MQTT ↔ EMQX ↔ device tools
Events:  device → MQTT → application agent → UpdateVoiceChat → RTC audio
```

<span id="llm-large-language-models"></span><span id="llm-大規模言語モデル"></span><span id="extended-capabilities"></span><span id="拡張機能"></span>

## モデルの呼び出し元の選択

EMQX のコンパニオンデモでは **CustomLLM** を使用します。Volcengine はアプリケーションの公開エンドポイント `/chat-stream` を呼び出します。アプリケーションはモデルとデバイスのツールを呼び出し、テキストをストリーミングで返します。モデル API の認証情報とコールバック認証用のシークレットは用途が異なります。

バックエンドは互換性のあるホスティング型モデルやローカルモデルを使用でき、非公開のナレッジベースから情報を取得することもできます。データの取得とアクセス制御はアプリケーション側で実装する必要があります。

Volcengine から Ark エンドポイントを直接呼び出す場合は **ArkV3** を使用します。この場合、デモの CustomLLM エージェントは対話経路から外れ、デモの MCP ツール呼び出しは自動的には引き継がれません。モデルのエンドポイントを変更するだけではデバイスを制御できません。

プロバイダーは、割り込み、字幕、ノイズ抑制、視覚入力、関数呼び出しのオプションも提供します。選択したモデル、SDK、API バージョンがサポートする機能だけを有効にしてください。対話の保存と長期記憶はアプリケーションまたは設定したプロバイダーサービスが担います。EMQX が RTC セッションにこれらの機能を追加することはありません。

<span id="pricing"></span><span id="料金"></span>

## デプロイとコストの計画

- RTC アプリケーションキーと API 署名用の認証情報はサーバーに保管します。認証済みのクライアントには、割り当てられたルームとユーザーに対応するルームトークンを返します。
- CustomLLM コールバックには **Volcengine から** HTTPS でアクセスできる必要があります。`app` などの Docker サービス名でアクセスできるのは、その Docker ネットワーク内だけです。
- ブラウザで HTTPS 経由でページを読み込む場合は、アプリケーションとプロキシに HTTPS、MQTT に WSS を使用します。マイク、スピーカー、サポート対象の RTC クライアントを用意します。オプションのカメラツールを使用するには、カメラへのアクセス許可も必要です。
- 展開前にプロバイダーのサービス提供状況、同時実行数、課金条件を確認します。RTC、ASR/TTS、モデルの使用料は個別に発生します。[Volcengine の料金](https://www.volcengine.com/docs/6348/1392584)を参照してください。デモが無料で使えても、本番環境で無料枠が適用されるとは限りません。
- デモではプロバイダーの旧 API バージョンを固定して使用します。新しいアプリケーションでは、アプリケーションとリソースの設定方法が異なる `2025-06-01` を使用する場合があります。バージョンを変更する前に[プロバイダーの移行ガイド](https://docs.volcengine.com/docs/real_time_communication/Migrationguide)に従ってください。

<span id="related-resources"></span><span id="関連リソース"></span>

## 次のステップ

[クイックスタート](quick-start.md)を実行するか、この処理の流れを [GPT-Realtime](../gpt-realtime/overview.md) と比較してください。

[Volcengine 対話型 AI ドキュメント](https://www.volcengine.com/docs/6348/1310537)
