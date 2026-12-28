---
title: API リファレンス
---

<span id="api-reference"></span><span id="apiリファレンス"></span>

# Volcengine 音声 API の統合

以下のサーバー側の操作で、EMQX のコンパニオンデモが使用する音声タスクを管理します。これらは Volcengine の API であり、EMQX Management API には含まれません。

**バージョン**：`2024-12-01`。デモのコミット `58f15579ad0b7018383717d4c805e54de798f7ce` に対応します。Volcengine は新規の統合には新しい `2025-06-01` API を推奨しています。API バージョンやアプリケーション、リソースの識別子を変更する前に[移行ガイド](https://docs.volcengine.com/docs/real_time_communication/Migrationguide)に従ってください。

<span id="api-overview"></span><span id="api概要"></span><span id="response"></span><span id="レスポンス"></span><span id="response-2"></span><span id="レスポンス-2"></span>

## リクエストとレスポンスの仕様

署名済みの JSON `POST` リクエストを `https://rtc.volcengineapi.com` に送信し、クエリパラメーターに `Action` と `Version` を指定します。デモでは V4 署名、サービス `rtc`、リージョン `cn-north-1` を `@volcengine/openapi` 経由で使用します。サーバー側の認証情報を使用して実際に送信するボディに署名します。[プロバイダーの署名方法](https://www.volcengine.com/docs/6369/67269)を参照してください。

| アクション | 必須のタスク識別情報 | 用途 |
| --- | --- | --- |
| `StartVoiceChat` | `AppId`、`RoomId`、`TaskId` | 設定済みの音声タスクを送信 |
| `UpdateVoiceChat` | 上記と同じ 3 つの値 | 割り込み、テキストや結果の提供、対応するタスク設定の更新 |
| `StopVoiceChat` | 上記と同じ 3 つの値 | タスクを終了し、エージェントのリソースを解放 |

HTTP ステータスと `ResponseMetadata.Error` の両方を確認します。診断用に `ResponseMetadata.RequestId` を保存してください。`Result` が `{}` と一致することを必須条件にしないでください。プロバイダーの例や操作によって形式が異なり、成功時でも操作固有の結果フィールドが省略される場合があります。

開始リクエストが受け付けられても、ルームへの参加、ASR の動作、実際の音声出力までは確認できません。プロバイダーのタスクイベントと、発話から応答までの 1 ターン全体を確認します。HTTP レスポンスが失われると操作結果が不明になる場合があります。重複してタスクを開始したり成功を通知したりする前に、既知のタスクの状態を照合してください。

<span id="request-parameters"></span><span id="リクエストパラメータ"></span>

## StartVoiceChat

エンドポイント：`POST https://rtc.volcengineapi.com?Action=StartVoiceChat&Version=2024-12-01`。

| フィールド | 型 | 仕様 |
| --- | --- | --- |
| `AppId` | string | 必須。トークンのアプリケーションと一致する RTC アプリケーション ID |
| `RoomId` | string | 必須。クライアントが参加したルームと一致するルーム ID |
| `TaskId` | string | 必須。アプリケーションが割り当てる ID。AppId と RoomId の組み合わせごとに一意とし、更新と停止のために保持 |
| `AgentConfig` | object | 必須。エージェントと対象ユーザーの設定 |
| `Config` | object | 必須。選択した音声サービスとモデルの設定 |

<span id="agentconfig"></span>

### エージェントの設定

| フィールド | 型 | 用途 |
| --- | --- | --- |
| `TargetUserId` | string array | クライアントの RTC UserId。旧 API はエージェントとは異なる対象ユーザー 1 人に対応 |
| `UserId` | string | エージェント ID。プロバイダーのコールバックで一意性が必要な場合、同一アプリケーションのルーム間で異なる ID を使用 |
| `WelcomeMessage` | string | 開始時の発話（任意） |
| `EnableConversationStateCallback` | boolean | 対話状態のコールバックを要求 |
| `AnsMode` | integer | サーバー側のノイズ抑制。0 は無効、1 は弱、2 は中、3 は強。実際の音声環境に合わせて選択 |
| `VoicePrint` | object | プロバイダーの声紋設定。`Mode` と、対応している場合は `IdList` を含む。ノイズ抑制と併用する前に制限を確認 |
| `IdleTimeout` | integer | `TargetUserId` で指定したユーザーの退室後、タスクを停止するまでの待機時間（秒）。デフォルトは 180 秒。待機中も課金が続くため、セッション終了後すぐに `StopVoiceChat` を呼び出す |

コンパニオンデモのデフォルトのエージェント ID とルームは、単一シーンの例を想定しています。本番用プロキシではルーム、ユーザー、タスクの識別情報を割り当て、それぞれへのアクセスを認可する必要があります。

<span id="config"></span>

### セッションの設定

`Config.ASRConfig`、`Config.TTSConfig`、`Config.LLMConfig` で後述の音声とモデルの処理パイプラインを選択します。`Config.InterruptMode` は UpdateVoiceChat の音声通知の優先度とは**異なります**。

| `Config.InterruptMode` | 動作 |
| --- | --- |
| `0` | 音声による自動割り込みを許可。ASR の割り込み設定で発動条件を調整 |
| `1` | 音声による自動割り込みを無効化。このモードではエージェントの発話中に受信した音声を無視 |

アプリケーションから割り込む必要がある場合は[手動割り込み](#updatevoicechat)を使用します。バージョン別の詳細な仕様とプロバイダーのタスクコールバックについては [StartVoiceChat](https://docs.volcengine.com/docs/real_time_communication/StartAIconversationStartVoiceChat) を参照してください。

<span id="request-parameters-1"></span><span id="リクエストパラメータ-1"></span><span id="response-1"></span><span id="レスポンス-1"></span>

## StopVoiceChat

エンドポイント：`POST https://rtc.volcengineapi.com?Action=StopVoiceChat&Version=2024-12-01`。

タスクを識別するリクエストボディの全体を以下に示します。

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id"
}
```

StartVoiceChat と同じ識別子を使用して、信頼できるサーバーから送信します。レスポンスを確認し、クライアントの音声取得とルームのリソースを解放します。リクエストが失敗した場合もローカルのメディアを解放し、クリーンアップを再試行できるようにタスク識別情報を保持します。ブラウザを閉じるだけでは、アイドル時のポリシーが適用されるまでプロバイダーのタスクが実行され続ける場合があります。

[StopVoiceChat](https://www.volcengine.com/docs/6348/1404672) と[クライアントのクリーンアップ手順](installation-and-testing.md#stop-and-release-resources)を参照してください。

<span id="request-parameters-2"></span><span id="リクエストパラメータ-2"></span><span id="command-types"></span><span id="コマンドタイプ"></span>

## UpdateVoiceChat

エンドポイント：`POST https://rtc.volcengineapi.com?Action=UpdateVoiceChat&Version=2024-12-01`。

すべてのリクエストに `AppId`、`RoomId`、`TaskId`、および大文字と小文字を区別する `Command` が必要です。追加フィールドはコマンドによって異なります。

| コマンド | フィールドと動作 |
| --- | --- |
| `interrupt` | エージェントの現在の出力を停止。プロバイダーの仕様により小文字での指定が必須 |
| `function` | `Message` は `ToolCallID` と `Content` を含むエスケープ済み JSON 文字列。ID は受信した関数呼び出しと一致する必要がある |
| `ExternalTextToSpeech` | `Message` と `InterruptMode` が必須。指定したテキストを読み上げる |
| `ExternalPromptsForLLM` | `Message` が必須。すぐには応答せず、次の発話ターンにコンテキストを追加 |
| `ExternalTextToLLM` | `Message` でテキスト、または `ImageConfig` で画像を入力。対応する優先度とプロバイダーの画像パラメーターが必要 |
| `FinishSpeechRecognition` | 現在のターンの音声認識を終了し、次のターンを開始 |
| `UpdateParameters` | `Parameters` に指定できるのはプロバイダーが変更をサポートする設定のみ。反映タイミングを確認 |
| `SetTTSContext` | `Message` でプロバイダー固有の形式にエンコードした TTS コンテキストを渡す。互換性のある TTS 設定が必要 |
| `AudioCtrl` | プロバイダーの制限に従い、`AudioConfig.Action` で現在のターンの `pause` または `play` を選択 |
| `UpdateVoicePrintSV` | 声紋に基づくノイズ抑制を更新。`VoicePrint.Mode` を `1` に設定しておく必要がある（`StartVoiceChat` 内） |
| `UpdateFarfieldConfig` | 遠距離音声の抑制を更新。音声認識または音声クローン用の Doubao Speech 大規模モデルが必要 |

コンパニオンデモのプロキシが転送するのは `StartVoiceChat`、`StopVoiceChat`、`GetAccessInfo` だけです。これらの更新操作には個別に認可を行うルートを実装してください。無制限に署名できるプロキシを追加しないでください。

<span id="interruptmode-priority"></span><span id="interruptmodeの優先度"></span>

### 音声通知の優先度

`ExternalTextToSpeech` と、対応する `ExternalTextToLLM` リクエストでは `InterruptMode` が必須です。

| 値 | 動作 |
| --- | --- |
| `1` | 現在のやり取りを終了し、直ちに実行 |
| `2` | 現在のやり取りが終わるまで待機 |
| `3` | やり取りの進行中はリクエストを破棄 |

プロバイダーは合成のレイテンシを抑えるために通知を 200 文字以内にすることを推奨しています。これは目安であり、厳密な上限ではありません。[デバイスイベントに応じた音声通知](scenarios/device-triggered-voice.md)を参照して、アプリケーションの再試行と重複排除の動作を定義してください。

<span id="examples"></span><span id="例"></span>

### リクエスト例

手動で割り込む場合

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "interrupt"
}
```

現在のやり取りが終了するまで音声通知を待つ場合

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "ExternalTextToSpeech",
  "Message": "Device demo-light has completed its self-test.",
  "InterruptMode": 2
}
```

プロバイダーに関数の結果を返す場合

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "function",
  "Message": "{\"ToolCallID\":\"replace-with-received-call-id\",\"Content\":\"The light state is on.\"}"
}
```

このプロバイダーの関数結果 API は、コンパニオンエージェント内部での MCP リクエストと結果のやり取りとは異なります。画像、設定、音声、通知のメタデータを含むコマンド別の全フィールドについては [UpdateVoiceChat](https://docs.volcengine.com/docs/real_time_communication/UpdateVoiceChat) を参照してください。

<span id="configuration-details"></span><span id="設定詳細"></span>

<span id="configure-asr-tts-and-the-model"></span>

## ASR、TTS、モデルの設定

プロバイダーのフィールド名では大文字と小文字を正確に区別してください。デモの `runtimeConfig` はアプリケーション側のスキーマです。シーンローダーがこれをプロバイダーのフィールドに変換するため、プロバイダーへのリクエストボディとは異なります。

<span id="asrconfig"></span>

### ASR の設定

| 設定 | 用途と制約 |
| --- | --- |
| `Provider` / `ProviderParams` | 音声プロバイダーと必要なリソース認証情報を選択 |
| `ProviderParams.AppId` | 音声アプリケーション。RTC アプリケーションとは別 |
| `Mode`、`Cluster` | モデルとサービスの選択。指定バージョンのデモが使用する `smallmodel` と `volcengine_streaming_common` をアカウントで有効にする必要がある |
| `AccessToken`、`ApiResourceId`、`StreamMode` | 対応する大規模モデルの ASR 構成で使用する追加パラメーター。最新の値をプロバイダーから取得 |
| `context`、`boosting_table_id`、`correct_table_id` | モデル固有のホットワードと補正設定 |
| `VADConfig` | `SilenceTime` を含むターン終了設定。追加で使用できる VAD フィールドはモデルとバージョンによって異なる |
| `VolumeGain` | 入力ゲイン。実際の収録音量に合わせて調整 |
| `TurnDetectionMode` | 自動またはアプリケーション制御によるターンの開始 |
| `InterruptConfig` | `InterruptSpeechDuration` と `InterruptKeywords`。両者の関係は選択した割り込みモードによって異なる |

デモのソースにある無音しきい値 600 ms、ゲイン 0.5、割り込みしきい値 400 ms は**デモで設定した値**です。プロバイダーのデフォルト値ではありません。小規模モデルの設定を新しい ASR リソースにそのまま移さないでください。`SpeechTime`、`PrefixTime`、`SuffixTime`、`Sensitivity`、`AIVAD` などの高度な VAD オプションは選択したサービスでサポートされている場合だけ使用します。最新のフィールドはプロバイダーの [ASR 設定ガイド](https://docs.volcengine.com/docs/real_time_communication/StartAIconversationStartVoiceChat)とバージョン別 API で確認してください。

<span id="ttsconfig"></span>

### TTS の設定

デモは以下の設定を `TTSConfig.ProviderParams` に変換します。

| 設定 | プロバイダーへのリクエストボディ内の位置 |
| --- | --- |
| TTS アプリケーション、トークン、クラスター | `app.appid`、`app.token`、該当する場合は `app.cluster` |
| 声の種類 | `audio.voice_type`。`ResourceId` と互換性のある声を選択 |
| 標準モードの話速、ピッチ、音量 | `audio.speed_ratio`、`audio.pitch_ratio`、`audio.volume_ratio` |
| デモの `bigtts` モード | `audio.speech_ratio`、`audio.pitch_rate`、`audio.volume_ratio` |
| デモの `bidirection` モード | `audio.speech_rate` とシーンローダーが出力するフィールド |
| 感情 | `audio.emotion` と `audio.emotion_strength`。対応する声とモデルでのみ使用可能 |
| リソースと追加動作 | `ResourceId`、モード固有の追加項目、親レベルの `TTSConfig.IgnoreBracketText` |

`ttsConfig.Mode` はデモのフィールドの対応付けを変更します。適切なプロバイダー、声、リソースが自動的に選ばれるわけではありません。指定バージョンの例は旧世代の標準音声 `BV033_streaming` を使用します。異なる世代の TTS に同じ値や範囲を流用しないでください。[プロバイダーの TTS 設定](https://docs.volcengine.com/docs/real_time_communication/ConfigureTextToSpeechTTS)と[音声カタログ](https://www.volcengine.com/docs/6561)を参照し、リソースとフィールドを組み合わせて選択します。

<span id="llmconfig"></span>

### LLM の設定

| フィールド | 用途 |
| --- | --- |
| `Mode` | 独自のコールバックサービスには `CustomLLM`、プロバイダーがホストするエンドポイントには `ArkV3` を使用 |
| `Url` / `APIKey` | CustomLLM コールバックの HTTPS URL と認証キー |
| `EndPointId` | この旧 API で使用する Ark エンドポイント識別子 |
| `ModelName` | 対応している場合にカスタムサービスに転送するモデル名 |
| `SystemMessages` | システム指示の文字列 |
| `UserPrompts` | `Role` と `Content` のエントリを含む初期履歴 |
| `Temperature`、`TopP`、`MaxTokens` | モデルの生成制御。使用可能な範囲はモデルとプロバイダーによって異なる |
| `HistoryLength` | 保持する対話履歴。モデルのコンテキストサイズによる制限あり |
| `EnableRoundId` | プロバイダーのラウンド識別子を要求 |
| `VisionConfig` | 対応する視覚入力とスナップショット設定を有効化 |
| `Custom` | カスタムバックエンドに渡す JSON エンコード済みのアプリケーションデータ |

CustomLLM の最小構成の設定オブジェクトを以下に示します。

```json
{
  "Mode": "CustomLLM",
  "Url": "https://voice-demo.example.com/chat-stream",
  "APIKey": "replace-with-callback-secret",
  "ModelName": "qwen-flash",
  "Custom": "{\"device_id\":\"web-ui-hardware-controller/demo\"}"
}
```

対応する Ark オブジェクトでは `Mode: "ArkV3"` と `EndPointId` を使用します。デモの設定ファイルでは `llmConfig.EndpointId` と表記し、ローダーがプロバイダー用の `EndPointId` を出力します。デモの生成設定（temperature 0.5、top-p 0.9、256 トークン、履歴 15 ターン）はアプリケーションで明示的に指定した値であり、プロバイダー共通のデフォルト値ではありません。

<span id="customllm-callback"></span><span id="customllmコールバック"></span><span id="callback-flow"></span><span id="コールバックフロー"></span><span id="request-format"></span><span id="リクエスト形式"></span><span id="response-format"></span><span id="レスポンス形式"></span>

## CustomLLM コールバックの実装

プロバイダーはモデルへの対話入力を含む POST リクエストを `LLMConfig.Url` に送信します。処理の前に Bearer キーを検証してください。アプリケーションはこのルートを公開 HTTPS で提供し、生成結果をストリーミングで返す必要があります。Docker 内部専用のアドレスにはプロバイダーからアクセスできません。

リクエストボディの構成例

```json
{
  "messages": [{"role": "user", "content": "What is the light state?"}],
  "stream": true,
  "model": "qwen-flash",
  "custom": {"device_id": "web-ui-hardware-controller/demo"}
}
```

カスタムメタデータでは、常にトップレベルに `device_id` があるとは限りません。指定バージョンのデモではトップレベルの `device_id` を受け付け、`custom` をオブジェクトまたはエンコードされた JSON として解析します。エージェントは特定した ID を使用します。コールバックの内容を無条件に信頼せず、セッションに基づいてその ID の使用を認可してください。

`Content-Type: text/event-stream` を返します。`data:` イベントで生成結果を JSON チャンクとして送り、イベントの間に空行を入れ、最後に `[DONE]` マーカーを送信します。

```text
data: {"id":"demo-1","object":"chat.completion.chunk","model":"qwen-flash","created":1704355200,"choices":[{"index":0,"delta":{"content":"The light is on."},"finish_reason":null}]}

data: {"id":"demo-1","object":"chat.completion.chunk","model":"qwen-flash","created":1704355200,"choices":[{"index":0,"delta":{},"finish_reason":"stop"}]}

data: [DONE]
```

これはアプリケーションとプロバイダー間のストリーミング仕様です。EMQX の MQTT 確認応答とは異なります。受信経路がストリームをバッファリングしないことを確認し、診断用にエラーとタイムアウトの情報を保存します。[CustomLLM の要件](https://www.volcengine.com/docs/6348/1399966)を参照してください。

<span id="rtc-token"></span><span id="rtcトークン"></span><span id="token-structure"></span><span id="トークン構造"></span><span id="token-privileges"></span><span id="トークン権限"></span><span id="validity"></span><span id="有効期限"></span><span id="example"></span><span id="例-1"></span>

## RTC トークン

指定バージョンのヘルパーは、バージョン `001`、24 文字の AppId、および Base64 エンコードされたバイナリペイロードをシリアライズします。ペイロードにはルームとユーザー、発行日時と有効期限、権限、HMAC-SHA256 署名が含まれます。この形式を手作業で組み立てず、ヘルパーまたはプロバイダーのライブラリを使用してください。

`PrivPublishStream` はヘルパーのパブリッシュ権限を、`PrivSubscribeStream` はサブスクライブ権限を付与します。デモでは権限とトークンの有効期限をどちらも発行から 24 時間後に設定します。期限切れのトークンは更新し、トークンの識別情報を参加先ルームとユーザーに一致させてください。[サーバー側のトークン生成例](installation-and-testing.md#generate-room-tokens-and-sign-calls)を参照してください。

<span id="error-codes"></span><span id="エラーコード"></span><span id="response-format-1"></span><span id="レスポンス形式-1"></span><span id="common-error-codes"></span><span id="よくあるエラーコード"></span><span id="business-error-codes"></span><span id="ビジネスエラーコード"></span><span id="related-resources"></span><span id="関連リソース"></span>

## プロバイダーエラーの診断

| 障害の種類 | エラーの例 | 次に確認する項目 |
| --- | --- | --- |
| リクエストの欠落や不備 | `MissingParameter`、`InvalidParameter`、`MissingRequestInfo` | 必須フィールド、大文字と小文字、モデルやリソース固有のボディ |
| 署名や識別情報 | `InvalidTimestamp`、`InvalidAuthorization`、`InvalidCredential`、`InvalidAccessKey`、`SignatureDoesNotMatch`、`InvalidSecretToken` | 時刻、AK/SK または STS 認証情報、署名入力の完全一致 |
| 権限 | `AccessDenied` | API ロールとサービス間の認可 |
| エンドポイントやバージョン | `ServiceNotFound`、`InvalidActionOrVersion` | ホスト、アクション、選択した API バージョン |
| スロットリング | `FlowLimitExceeded` | アカウントのレート制限と同時実行数の上限、上限付きの再試行ポリシー |
| プロバイダーの一時的な障害 | `InternalError`、`InternalServiceError`、`ServiceUnavailableTemp`、`InternalServiceTimeout` | リクエスト ID、プロバイダーの状態、再試行前に結果が不明なタスクの状態 |
| ルーム、タスク、トークンの不一致 | ルームまたはタスクが存在しない、タスクが開始済み、トークンが無効 | 現在の AppId、RoomId、TaskId、クライアントトークンの識別情報と有効期限 |

サービスごとに業務エラーの表記や HTTP ステータスとの対応が異なる場合があるため、実際のエラーコードとメッセージを保存してください。署名キー、RTC トークン、コールバックキーはログに記録しないでください。次の診断手順は[プロバイダーの共通エラーリファレンス](https://www.volcengine.com/docs/6369/68677)と[クライアントのトラブルシューティング](installation-and-testing.md#troubleshoot-by-checkpoint)を参照してください。

[Volcengine 音声 API ドキュメント](https://www.volcengine.com/docs/6348/1315560)
