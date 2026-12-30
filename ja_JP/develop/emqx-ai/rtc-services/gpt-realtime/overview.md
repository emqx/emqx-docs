<span id="gpt-realtime-overview"></span><span id="gpt-realtime-概要"></span>

# OpenAI Realtime で MQTT デバイスを制御する

OpenAI の Realtime API を使って音声アプリケーションを構築します。まずブラウザで音声対話を試し、次に EMQX MCP ブリッジを介してモデルから MQTT デバイスの操作をリクエストできるようにします。

## 接続方法を選ぶ

| 目的 | ガイド |
| --- | --- |
| 音声対話を試し、シミュレーション用デバイスの操作を承認する | [リアルタイム音声エージェントの構築](./quick-start.md) |
| MQTT デバイスのツールを単独で検証する | [MCP ブリッジのクイックスタート](../../mcp-bridge/quick-start.md) |
| 音声認識、言語モデル、音声合成を個別に設定する | [Volcengine RTC](../volcengine-rtc/overview.md) |

アプリケーションサーバーは、ブラウザ用の一時認証情報を取得するか、ブラウザの SDP オファーを OpenAI に送信してアンサーを受け取ります。ブラウザは [WebRTC](https://developers.openai.com/api/docs/guides/voice-webrtc) を介して OpenAI と直接音声を送受信します。EMQX はモデルのホスティングや音声の中継を行いません。

```text
Audio:    Browser ↔ OpenAI Realtime (WebRTC)
Session:  Browser ↔ Application server ↔ OpenAI
Tools:    OpenAI ↔ HTTPS gateway ↔ EMQX MCP Bridge ↔ MQTT device
```

<span id="traditional-rtc-real-time-voice-pipelines-with-multiple-models"></span><span id="複数モデルを用いた従来の-rtc-リアルタイム音声パイプライン"></span>

## 音声処理方式の比較

従来の方式では、音声認識（ASR）で音声をテキストに変換し、言語モデルに送信します。その応答を音声合成（TTS）で音声に変換します。

![音声認識、言語モデル、音声合成を組み合わせた処理](./assets/traditional-models-pipeline.png)

<span id="gpt-realtime-unified-capabilities-in-a-single-model"></span><span id="gpt-realtime-単一モデルによる統合機能"></span>

音声から音声へ直接変換するモデルは、音声の入力と出力を単一のモデルで処理します。これにより統合が簡単になり、遅延を抑えられる場合があります。実際に使用するネットワーク、オーディオデバイス、モデル、ツール呼び出しを含めて、エンドツーエンドの遅延を測定してください。

![音声から音声への直接変換](./assets/diagram-speech-to-speech.png)

Realtime API はテキストと音声の入出力、対話中の割り込み、関数呼び出し、リモート MCP ツールをサポートします。用途に応じて WebRTC、WebSocket、SIP を選択できます。Agents SDK を使うと、対話のライフサイクルを管理できます。クイックスタートでは、ブラウザ標準の WebRTC API を使ってメディアとイベントを直接処理します。

## デバイス操作の権限を管理する

アプリケーション、ゲートウェイ、デバイス側で、ユーザーごとに操作できるデバイスと操作内容を制限してください。プロンプト内のクライアント ID は対象を識別するためのもので、アクセス権を付与するものではありません。[ツール呼び出しの承認](https://developers.openai.com/api/docs/guides/realtime-mcp)を必須とし、実行後にデバイスの状態を読み取ります。音声による応答や `response.done` イベントだけでは、状態の変化は確認できません。

## クイックスタートの準備

マイクへのアクセスを許可したブラウザと、Realtime モデルを利用できる OpenAI プロジェクトが必要です。API キーはサーバー側で保管してください。OpenAI の利用制限と料金は EMQX のライセンスとは別に適用されます。

デバイスの制御には、互換性のあるブリッジと、OpenAI からアクセスできる認証付き HTTPS エンドポイント `/mcp` も必要です。EMQX Enterprise 6.3.4 では MCP ブリッジ 1.0.15 を起動できません。デバイスへのアクセスを設定する前に、[プラグインの互換性](../../mcp-bridge/quick-start.md)を確認してください。
