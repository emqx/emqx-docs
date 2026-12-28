---
title: EMQX と Volcengine RTC によるリアルタイム音声エージェントの構築
---

<span id="build-a-real-time-voice-agent-with-emqx-volcano-engine-rtc"></span><span id="emqx-volcano-engine-rtcでリアルタイム音声エージェントを構築する"></span>

# Volcengine RTC を使用した音声エージェントの構築

EMQX のコンパニオンデモを実行し、ブラウザ上のデバイスに話しかけて、デバイスツールを 1 つ使い、画面上の状態が変わることを確認します。このデモは Volcengine RTC、ASR/TTS、CustomLLM エージェント、MCP over MQTT を組み合わせています。

このガイドは EMQX Enterprise 6.3.4 を対象とし、デモのコミット `58f15579ad0b7018383717d4c805e54de798f7ce` と Volcengine API `2024-12-01` を使用します。外部の有料サービスを利用する統合デモです。ローカルで起動に成功しただけでは音声対話やデバイス制御の動作は確認できません。

一連の動作は[デモ動画](https://www.bilibili.com/video/BV1P2WTzBEu4/)で確認できます。

<span id="prerequisites"></span><span id="前提条件"></span><span id="_1-docker-environment"></span><span id="_1-docker環境"></span><span id="_2-mqtt-broker"></span><span id="_2-mqttブローカー"></span><span id="_3-llm-api-key"></span><span id="_3-llm-apiキー"></span><span id="enable-alibaba-cloud-bailian"></span><span id="alibaba-cloud-bailianの有効化"></span><span id="create-an-api-key"></span><span id="apiキーの作成"></span><span id="_4-volcano-engine-credentials"></span><span id="_4-volcano-engine認証情報"></span><span id="permission-configuration"></span><span id="権限設定"></span><span id="quickly-retrieve-parameters"></span><span id="パラメータの迅速取得"></span><span id="_5-network-requirements"></span><span id="_5-ネットワーク要件"></span>

<span id="before-you-begin"></span>

## 事前準備

Compose が使える Docker、Git、マイクとスピーカーが使えるブラウザ、および以下のサービスを用意します。

| サービス | 必要な設定 |
| --- | --- |
| EMQX | アプリケーションコンテナから MQTT、ブラウザから WebSocket で接続できるブローカー。[EMQX をインストール](../../../../get-started/deploy/install-enterprise.md)するか、[EMQX Cloud](https://docs.emqx.com/en/cloud/latest/) を使用 |
| モデル推論 | デモの `qwen-flash` モデル用の Bailian/DashScope API キー、または OpenAI 互換のモデルエンドポイント、キー、モデルの組み合わせ |
| Volcengine RTC | RTC アプリケーション ID とキー、API 署名用の認証情報 |
| Volcengine 音声サービス | 有効化済みの ASR および TTS アプリケーション、TTS トークン、対応する音声リソース |
| プロバイダーの権限 | サービス間の認可、音声タスクの開始と停止の権限 |
| コールバックの受信経路 | 末尾が `/chat-stream` の公開 HTTPS URL。SSE のバッファリングを無効にして app サービスに転送 |

モデルの認証情報は [Bailian キーコンソール](https://bailian.console.aliyun.com/#/api-key)で取得します。Volcengine では [RTC](https://console.volcengine.com/rtc)、[音声サービス](https://console.volcengine.com/speech/app)、[サービス間の認可](https://console.volcengine.com/rtc/aigc/iam)を有効にし、[キー管理](https://console.volcengine.com/iam/keymanage/)で署名用の認証情報を取得します。サブアカウントには API 権限の委任も必要です。アカウント別の手順は[プロバイダーの前提条件](https://www.volcengine.com/docs/6348/1315561)を参照してください。

[RTC アプリケーション一覧](https://console.volcengine.com/rtc/aigc/listRTC)から RTC の AppId と AppKey をコピーします。音声サービスのコンソールでストリーミング音声認識と音声合成を有効にします。各アプリケーションの ID、TTS トークン、選択した声のリソース ID を控えます。[プロバイダーのデモ](https://console.volcengine.com/rtc/aigc/run)を実行して API 設定を自分の設定と比較することもできます。

テスト専用の ID とブローカーを使用します。デモのプロキシはプロバイダーへの呼び出しに署名し、RTC ルームトークンを返しますが、付属の HTTP ルートは呼び出し元を認証しません。プロキシを保護するため、このチュートリアルではローカルでのみ使用してください。共有環境ではこれらのルートの前段でアプリケーション認証とルームおよびデバイスの認可が必要です。

<span id="architecture-overview"></span><span id="アーキテクチャ概要"></span><span id="components"></span><span id="コンポーネント"></span><span id="communication-flow"></span><span id="通信フロー"></span><span id="quick-tutorial-voice-interaction-device-control-demo-in-10-minutes"></span><span id="クイックチュートリアル-10分で音声対話-デバイス制御デモを動かす"></span><span id="step-1-get-the-code"></span><span id="ステップ1-コードを取得"></span>

## 1. 指定バージョンのデモの取得

Docker ホスト上の新しいディレクトリで以下を実行します。

```bash
git clone --branch volcengine/rtc https://github.com/emqx/mcp-ai-companion-demo.git
cd mcp-ai-companion-demo
git checkout 58f15579ad0b7018383717d4c805e54de798f7ce
cp app/.env.example app/.env
cp volc-server/.env.example volc-server/.env
chmod 600 app/.env volc-server/.env
printf '%s\n' '.env' '.env.*' 'uploads/' >> app/.dockerignore
```

ビルド前に、認証情報や写真がイメージに含まれないよう、`app/.dockerignore` で環境変数ファイルとアップロードファイルが除外されていることを確認します。Compose は実行時に `app/.env` を `env_file` 経由で読み込みます。

Compose の 3 つのサービスはそれぞれ異なる役割を担います。

| サービス | ホストのエンドポイント | 役割 |
| --- | --- | --- |
| `web` | `http://localhost:8080` | ブラウザ上のデバイスと MCP サーバー。コンテナの HTTP ポートは **80** |
| `app` | `http://localhost:8081/chat-stream` | CustomLLM コールバック、モデル推論、MCP クライアント |
| `volc-server` | `http://localhost:3002` | RTC トークンの生成と署名付きのプロバイダー API 呼び出し |

音声はブラウザと Volcengine の間で伝送されます。Volcengine はエージェントのコールバックを呼び出し、エージェントは MQTT で EMQX を介してブラウザ上のデバイスツールを呼び出します。

Compose ファイルではコンテナ名を `mcp-web`、`mcp-app`、`mcp-volc-server` に固定しています。これらの名前とポートが未使用のホストを選んでください。ローカルデモでは、各公開ポートのマッピングをループバックへのバインド（`127.0.0.1:8080:80`、`127.0.0.1:8081:8081`、`127.0.0.1:3002:3002`）に変更します。変更対象のファイルは `docker/docker-compose.web-volc.yml` です。HTTPS の受信経路から、そのホストのアプリケーションのループバックポートにアクセスできるように設定します。

```mermaid
sequenceDiagram
    participant B as Browser
    participant P as volc-server
    participant R as Volcengine RTC
    participant A as app
    participant M as EMQX
    B->>P: POST /getScenes
    P-->>B: RTC Token
    B->>R: Join room and publish audio
    B->>P: StartVoiceChat
    P->>R: Signed StartVoiceChat
    R->>A: POST /chat-stream
    A->>M: MCP tool call
    M->>B: MCP tool call
    B-->>M: Tool result
    M-->>A: Tool result
    A-->>R: SSE
    R-->>B: TTS audio
```

<span id="use-other-model-services-optional"></span><span id="他のモデルサービスの利用-任意"></span><span id="step-2-configure-environment-variables"></span><span id="ステップ2-環境変数を設定"></span><span id="_2-1-configure-the-app-service-ai-agent-backend"></span><span id="_2-1-appサービス-aiエージェントバックエンド-の設定"></span>

## 2. エージェントとブローカーの設定

`app/.env` を編集し、以下のサンプル値を置き換えます。

```dotenv
DASHSCOPE_API_KEY=replace-with-model-service-key
LLM_MODEL=qwen-flash
CUSTOM_LLM_API_KEY=replace-with-a-random-callback-secret
MQTT_BROKER_HOST=emqx.example.com
MQTT_BROKER_PORT=1883
MQTT_USERNAME=voice-demo-agent
MQTT_PASSWORD=replace-with-agent-mqtt-password
PHOTO_UPLOAD_DIR=uploads
```

`openssl rand -hex 32` などを使用してコールバック用のシークレットをローカルで生成します。次の手順で同じ値を `VOLC_LLM_API_KEY` に設定します。これらのファイルはバージョン管理の対象外にしてください。

`MQTT_BROKER_HOST` は**アプリケーションコンテナ内**で名前解決されます。Docker Desktop では `host.docker.internal` でホスト上のブローカーに接続できます。Linux では到達可能なブローカーアドレスを使用するか、host-gateway のマッピングを明示的に設定します。このコンテナ内で `localhost` が指すのはアプリケーションコンテナ自身であり、EMQX ホストではありません。

別の互換モデルサービスを使用する場合は、`LLM_API_BASE`、`LLM_API_KEY`、`LLM_MODEL` を `app/.env` に設定します。`LLM_API_KEY` は `DASHSCOPE_API_KEY` より優先されます。選択したプロバイダーがモデルとツールのワークフローに対応していることを確認してください。これらのフィールドを変更しても Volcengine の音声サービスは設定されません。写真撮影や画像認識のツールには別のモデル要件があるため、まず音量や表情の制御を試してください。

<span id="_2-2-configure-the-volc-server-service-volcano-engine-proxy"></span><span id="_2-2-volc-serverサービス-volcano-engineプロキシ-の設定"></span><span id="_2-3-configure-the-web-service-frontend-ui"></span><span id="_2-3-webサービス-フロントエンドui-の設定"></span><span id="configuration-mapping-summary"></span><span id="設定マッピングまとめ"></span>

## 3. Volcengine とコールバックの設定

`volc-server/.env` を編集します。

```dotenv
VOLC_ACCESS_KEY_ID=replace-with-access-key-id
VOLC_SECRET_KEY=replace-with-signing-secret
VOLC_RTC_APP_ID=replace-with-rtc-app-id
VOLC_RTC_APP_KEY=replace-with-rtc-app-key
VOLC_ASR_APP_ID=replace-with-asr-app-id
VOLC_TTS_APP_ID=replace-with-tts-app-id
VOLC_TTS_APP_TOKEN=replace-with-tts-token
VOLC_TTS_RESOURCE_ID=replace-with-resource-for-selected-voice
VOLC_LLM_URL=https://voice-demo.example.com/chat-stream
VOLC_LLM_API_KEY=replace-with-the-same-random-callback-secret
```

`VOLC_LLM_URL` は **Volcengine のクラウドサービス**から呼び出されます。`http://app:8081/chat-stream` も `localhost` もクラウドからのコールバック先には使用できません。有効な証明書チェーン一式を備えた、外部からアクセス可能な HTTPS の受信経路を使用します。ストリーミング応答と最後の `data: [DONE]` イベントをそのまま転送します。

プロバイダー、モデル、署名の機密情報はサーバー側に保管します。`app` と `volc-server` の間で共有するのは CustomLLM コールバック用のシークレットだけです。このシークレットは受信したコールバックを認証し、モデルキーは外部への推論リクエストを認可します。

機密情報以外の設定は `volc-server/src/config.ts` にあります。`llmConfig.Mode` が `CustomLLM` であることを確認し、互換性のある ASR/TTS 設定を選択します。デモのデフォルトの声とプロバイダーのリソースは、アカウントで有効にしたサービスと一致する必要があります。[設定リファレンス](api.md#configure-asr-tts-and-the-model)を参照してください。

ブラウザが使用するプロキシ URL は**ビルド時**に設定します。ローカルデモでは `http://localhost:3002` のままにします。リモートにデプロイする場合は、ビルド前に `VITE_AIGC_PROXY_HOST` をブラウザから接続できる認証付き HTTPS プロキシの URL に設定します。HTTPS ページでは MQTT 接続にも WSS が必要です。

<span id="step-3-start-the-services"></span><span id="ステップ3-サービスを起動"></span><span id="_4-1-open-the-web-ui"></span><span id="_4-1-web-uiを開く"></span><span id="_4-2-configure-mqtt-connection-first-use"></span><span id="_4-2-mqtt接続の設定-初回のみ"></span>

## 4. サービスの起動

リポジトリのルートで以下を実行します。

```bash
docker compose -f docker/docker-compose.web-volc.yml up --build -d
docker compose -f docker/docker-compose.web-volc.yml ps
docker compose -f docker/docker-compose.web-volc.yml logs --tail=100 app volc-server
```

`http://localhost:8080` を開きます。ブラウザ上のデバイスの設定で、デバイス専用の EMQX WebSocket 接続を設定します。たとえばブラウザと同じホストで EMQX が動作している場合は `ws://localhost:8083/mqtt` を使用します。デバイスの MQTT 認証情報を入力し、**Save**、**Confirm** の順にクリックします。ページが再読み込みされ、自動的に接続されます。

ブラウザとアプリケーションコンテナではブローカーのアドレスが異なる場合があります。ブラウザは MQTT の TCP ポートを使用せず、WebSocket/WSS で接続します。生成されるデバイス ID は `web-ui-hardware-controller/` で始まります。エージェントは MCP over MQTT を介してこの同じデバイスを検出する必要があります。

<span id="step-4-validate-functionality"></span><span id="ステップ4-動作確認"></span><span id="_4-3-start-voice-interaction"></span><span id="_4-3-音声対話を開始"></span><span id="_4-4-success-criteria"></span><span id="_4-4-成功の目安"></span><span id="_4-5-partial-feature-test"></span><span id="_4-5-部分機能テスト"></span>

## 5. 音声とデバイス操作の検証

1. マイクボタンをクリックし、マイクへのアクセスを許可します。
2. 「こんにちは」と話しかけ、音声が認識され、応答が聞こえることを確認します。ルームへの参加だけでは確認は不十分です。
3. 「音量を 50 パーセントにして」と伝えます。変更がデバイスの UI に反映され、エージェントがツールの結果を受信することを確認します。
4. 表情を変更するツールが有効な場合は、表情の変更を依頼し、対象デバイスの表情が変わることを確認します。
5. （任意）カメラへのアクセスを許可し、機密情報を含まない被写体を撮影します。撮影の成功だけではアップロードや画像認識の成功は確認できません。

   デフォルトの Web サービスは写真に関するリクエストを `app` に転送しません。認識をテストするには、Web リバースプロキシで `/api/upload` と `/api/download/{file_id}` を `app:8081` に転送します。アップロード時に認証を行い、保護された有効期限付きのダウンロード URL をモデルに提供します。デモのエンドポイントを直接公開しないでください。`DASHSCOPE_API_KEY`（`app/.env` 内）に `qwen-vl-plus` へのアクセス権を持つ DashScope キーを設定し、`app` コンテナを再作成します。画像認識ツールは `LLM_API_KEY` を無視します。

外部からコールバックにアクセスできなくても、UI、MQTT 接続、ローカルのモデル API とツール API は確認できます。ただし、これは部分的なテストであり、RTC 音声対話の検証にはなりません。`/chat-stream` を直接テストすると有料モデルやデバイスツールが呼び出される場合があるため、音声テストと同じ一時的なデモ環境で内容を管理したリクエストを使用してください。

<span id="llm-configuration"></span><span id="llm設定"></span>

## CustomLLM エージェントを使わずに Ark を使用する

[Ark コンソール](https://console.volcengine.com/ark)で推論エンドポイントを作成し、ID をコピーします。

プロバイダーのみで音声テストを行うには、既存の `llmConfig` オブジェクト（`volc-server/src/config.ts` 内）を編集します。

```typescript
llmConfig: {
  Mode: 'ArkV3',
  EndpointId: 'replace-with-ark-endpoint-id',
  SystemMessage: 'You are a concise voice assistant.',
  HistoryLength: 5,
},
```

大文字と小文字は例のとおりに指定します。すべてのサービスが実行中の場合は、ブラウザでセッションを終了し、`StopVoiceChat` が成功したことを確認してから `app` を停止します。`volc-server` と `web` だけを起動しても、既存の `app` は実行されたままです。

```bash
docker compose -f docker/docker-compose.web-volc.yml stop app
docker compose -f docker/docker-compose.web-volc.yml up --build -d volc-server web
```

この経路では、適切な Ark エンドポイントでプロバイダーの対話機能を検証できます。CustomLLM エージェントとその MCP デバイスツールは経由しません。デバイス制御を再度テストする前に `CustomLLM` とすべての設定を元に戻してください。

<span id="faq-and-troubleshooting"></span><span id="faqおよびトラブルシューティング"></span><span id="common-issues"></span><span id="よくある問題"></span><span id="service-startup-issues"></span><span id="サービス起動問題"></span><span id="volcano-engine-service-issues"></span><span id="volcano-engineサービス問題"></span><span id="llm-request-issues"></span><span id="llmリクエスト問題"></span><span id="mcp-tool-invocation-issues"></span><span id="mcpツール呼び出し問題"></span><span id="mqtt-connection-issues"></span><span id="mqtt接続問題"></span><span id="viewing-logs"></span><span id="ログの確認"></span>

<span id="troubleshoot-by-checkpoint"></span>

## 確認箇所別のトラブルシューティング

| 症状 | 確認項目 | 復旧の目安 |
| --- | --- | --- |
| コンテナが起動しない | ポートやコンテナ名の競合、必要な `.env` ファイル | 対象の 3 サービスがすべて実行中 |
| ブラウザからプロキシに到達できない | `VITE_AIGC_PROXY_HOST`、公開ポート、HTTPS の混在コンテンツ | `/getScenes` が設定したシーンを返す |
| ブラウザから EMQX に接続できない | WS/WSS リスナー、`/mqtt` パス、デバイスの認証情報と認可 | デバイスが接続し、MCP プレゼンスをパブリッシュする |
| エージェントがツールを検出できない | アプリケーションコンテナからブローカーへの経路、認証情報、検出処理、デバイス ID の完全一致 | 対象デバイスのツールが一覧に表示される |
| 音声が準備中のまま進まない | プロバイダー API エラー、権限、有効なサービス、クォータ、モデルリソース | 対象のルームとタスクで StartVoiceChat が成功する |
| コールバックが拒否されるか到達しない | 両側のコールバック用シークレット、`/chat-stream` を含む公開 URL、証明書チェーン、SSE 転送 | アプリケーションが認可されたコールバックを受信し、応答をストリーミングする |
| 音声は認識されるが応答がない | モデルの認証情報とアクセス権、アプリケーションログ | モデルの応答がコールバックのストリームに届く |
| テキスト応答はあるが音が出ない | TTS リソースと声の対応、リモート音声のサブスクリプション、再生許可 | 選択したデバイスで応答が聞こえる |
| カメラツールが失敗する | ブラウザの権限、アップロード経路、画像認識モデル固有の要件 | 撮影が完了し、ツールが利用可能な結果を返す |

関連するログだけを確認し、共有前に認証情報、トークン、文字起こし、画像データを削除します。SDK レベルの確認については[インストールとテスト](installation-and-testing.md#troubleshoot-by-checkpoint)を参照してください。

<span id="configuration-adjustments"></span><span id="設定調整"></span><span id="port-conflicts"></span><span id="ポート競合"></span><span id="enable-https-production"></span><span id="https有効化-本番環境"></span><span id="build-images-separately"></span><span id="イメージを個別にビルド"></span><span id="performance-optimization"></span><span id="パフォーマンス最適化"></span>

## ポートの変更と TLS 終端

ホストとコンテナのポートを区別してください。たとえば Web のホストポートを `127.0.0.1:8888:80` に変更しても、コンテナは引き続きポート 80 で待ち受けます。プロキシのホストポートを変更した場合は `VITE_AIGC_PROXY_HOST` を更新して `web` を再ビルドします。

設定済みの受信経路で HTTPS を終端することを推奨します。アプリケーションで直接 TLS を使用する場合は、証明書ファイルをコンテナにマウントし、**Compose の変数展開**で使用する `APP_SSL_CERTFILE` と `APP_SSL_KEYFILE` にコンテナ内のパスを設定します。Compose の `environment` の設定は、変数展開のデフォルト値が空の場合も `app/.env` の値を上書きします。`.env` の設定だけでは直接 TLS は有効になりません。`/chat-stream` は `VOLC_LLM_URL` の末尾に残してください。

個別にビルドする場合は、リポジトリのビルドコンテキストと引数を統一するため `docker compose -f docker/docker-compose.web-volc.yml build app volc-server web` を使用します。VAD、声、モデルの設定を変更する前に、モデル、音声、MQTT の実際のレイテンシを測定してください。

<span id="step-5-stop-the-services"></span><span id="ステップ5-サービス停止"></span>

## 停止とクリーンアップ

まずブラウザの操作ボタンで音声セッションを停止します。実行中のルームとタスクで `StopVoiceChat` が完了したことを確認します。ページを閉じたり Docker を停止したりするだけでは、プロバイダー側のクリーンアップは確認できません。ブラウザがセッションを失った場合は、プロキシのログからタスク識別情報を取得し、[StopVoiceChat](api.md#stopvoicechat) を使用してください。

次に、同じチェックアウト先で以下を実行します。

```bash
docker compose -f docker/docker-compose.web-volc.yml down
```

一時的な HTTPS ルートとデモ用の認証情報を削除し、不要なアップロード写真とテスト設定を削除します。診断資料は機密情報をマスクしたものだけを保管します。続いて[独自の RTC クライアント](installation-and-testing.md)または[音声制御の設計](scenarios/voice-control-hardware.md)を参照してください。
