---
title: インストールとテスト
---

<span id="installation-and-testing"></span><span id="インストールとテスト"></span>

# Volcengine RTC クライアントのインストールとテスト

コンパニオンデモの RTC プロキシに Web クライアントを接続します。設定したルームに参加し、マイク音声をパブリッシュして音声タスクを開始します。応答が実際に聞こえることを確認してからデバイスツールを追加してください。

**対象範囲**：`@volcengine/rtc` 4.67.8 と[バージョンを固定したコンパニオンデモ](quick-start.md)です。以下のプロキシエンドポイントはこのアプリケーション固有のもので、EMQX Management API には含まれません。ネイティブ環境や組み込み環境については、後述の SDK 一覧を参照してください。

<span id="prerequisites"></span><span id="前提条件"></span><span id="install-the-sdk"></span><span id="sdkのインストール"></span>

## サーバーとブラウザの準備

[プロバイダーの認証情報とコールバックの設定](quick-start.md#before-you-begin)を完了します。デモでは単一の共有シーンに対してテストクライアントを 1 つ実行します。複数ユーザー対応のアプリケーションでは、セッションごとにルーム、ユーザー、タスクの識別情報を個別に割り当て、認可する必要があります。

| サーバー側の機密情報 | 用途 |
| --- | --- |
| RTC `AppKey` | 選択したアプリケーション、ルーム、ユーザーのルームトークンに署名 |
| `AccessKeyId` / `SecretKey` | プロバイダーへの開始、停止、更新リクエストに署名 |
| ASR/TTS のアプリケーション設定とトークン | 音声サービスの選択と利用の認可 |
| CustomLLM コールバックキー | プロバイダーからエージェントへのコールバックを認証 |

これらの機密情報をブラウザに送信しないでください。デモのプロキシは RTC トークンとルームのメタデータを返します。ローカルテスト以外で使用する前に、このエンドポイントを保護してください。

ブラウザからメディアにアクセスするには HTTPS または localhost を使用します。JavaScript バンドラーを使用する既存のブラウザアプリケーションに SDK をインストールします。

```bash
npm install @volcengine/rtc@4.67.8
```

<span id="authentication-proxy-service"></span><span id="認証プロキシサービス"></span><span id="example-api-design"></span><span id="api設計例"></span><span id="_1-get-scene-configuration"></span><span id="_1-シーン設定の取得"></span>

## プロキシに実装されたルートの使用

| リクエスト | ボディ | 結果 |
| --- | --- | --- |
| `POST /getScenes` | `{}` | `Result.scenes[]`。各要素に `scene` と `rtc` を含む |
| `POST /proxy?Action=StartVoiceChat&Version=2024-12-01` | `{"SceneID":"...","LLMCustom":{"device_id":"..."}}` | プロバイダーのレスポンス全体。HTTP ステータスと `ResponseMetadata.Error` を確認 |
| `POST /proxy?Action=StopVoiceChat&Version=2024-12-01` | `{"SceneID":"..."}` | プロバイダーのレスポンス全体 |

`rtc` には `AppId`、`RoomId`、`UserId`、`Token` が含まれます。`scene.id` はサーバー側のシーンを識別します。`LLMCustom` は任意で、JSON エンコードされてプロバイダーの `LLMConfig.Custom` に設定されます。デバイスツールを使う場合は、認可済みのアプリケーションセッションから実際の MCP デバイス ID を渡します。

デモには `/api/scenes`、`/api/voice/start`、`/api/voice/stop` が実装されていません。また、`UpdateVoiceChat` も転送しません。この API が必要な割り込みや音声通知には、アクセス制御を備えた処理をサーバー側に追加してください。

<span id="web-integration"></span><span id="web統合"></span><span id="basic-integration-flow"></span><span id="基本的な統合フロー"></span><span id="_2-create-the-rtc-engine"></span><span id="_2-rtcエンジンの作成"></span><span id="_3-register-event-listeners"></span><span id="_3-イベントリスナーの登録"></span><span id="_4-join-the-room"></span><span id="_4-ルームに参加"></span><span id="_5-start-the-microphone-and-publish-audio"></span><span id="_5-マイクを開始し音声をパブリッシュ"></span><span id="_6-start-voice-session"></span><span id="_6-音声セッションの開始"></span><span id="receiving-remote-audio-streams"></span><span id="リモート音声ストリームの受信"></span>

## 接続、パブリッシュ、音声タスクの開始

[呼び出しの流れ](https://lf3-static.bytednsdoc.com/obj/eden-cn/UJjvKJ%5BY/ljhwZthlaukjlkulzlp/1310560_plantuml_diagram2.png) · [Web 統合](https://www.volcengine.com/docs/6348/1310560)

以下の関数をブラウザアプリケーションに追加します。ユーザー操作を契機に、既存の `<audio controls autoplay>` 要素を渡して呼び出します。返されたクリーンアップ関数は停止ボタンで使うために保存します。

```javascript
import VERTC, { MediaType, RoomProfileType, StreamIndex } from '@volcengine/rtc';

export async function connectVoice(audioElement, deviceId) {
  const proxy = 'http://localhost:3002';
  let engine;
  let sceneId;
  let startAttempted = false;

  async function post(path, body = {}) {
    const response = await fetch(proxy + path, {
      method: 'POST',
      signal: AbortSignal.timeout(15000),
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(body),
    });
    const data = await response.json();
    if (!response.ok || data.ResponseMetadata?.Error) {
      throw new Error(data.ResponseMetadata?.Error?.Message || `HTTP ${response.status}`);
    }
    return data;
  }

  async function stop() {
    let providerError;
    if (startAttempted) {
      try {
        await post('/proxy?Action=StopVoiceChat&Version=2024-12-01', { SceneID: sceneId });
        startAttempted = false;
      } catch (error) {
        providerError = error;
      }
    }
    if (engine) {
      try { await engine.unpublishStream(MediaType.AUDIO); } catch {}
      try { await engine.stopAudioCapture(); } catch {}
      try { await engine.leaveRoom(); } catch {}
      VERTC.destroyEngine(engine);
      engine = undefined;
    }
    audioElement.srcObject = null;
    if (providerError) throw providerError;
  }

  try {
    const data = await post('/getScenes');
    const selected = data.Result?.scenes?.[0];
    if (!selected) throw new Error('No RTC scene is available');
    sceneId = selected.scene.id;
    const { AppId, RoomId, UserId, Token } = selected.rtc;
    engine = VERTC.createEngine(AppId);
    engine.on(VERTC.events.onError, event => console.error('RTC error', event.errorCode));
    engine.on(VERTC.events.onRoomBinaryMessageReceived, event => {
      // Decode event.message with the provider/demo TLV parser for subtitles/status.
      console.debug('RTC binary message received', event.message.byteLength);
    });
    engine.on(VERTC.events.onUserPublishStream, async event => {
      try {
        await engine.subscribeStream(event.userId, event.mediaType);
        const track = engine.getRemoteStreamTrack(
          event.userId, StreamIndex.STREAM_INDEX_MAIN, 'audio'
        );
        if (track) {
          audioElement.srcObject = new MediaStream([track]);
          await audioElement.play();
        }
      } catch (error) {
        console.error('Remote audio subscription/playback failed', error);
      }
    });
    await engine.joinRoom(Token, RoomId, { userId: UserId }, {
      isAutoPublish: false,
      isAutoSubscribeAudio: false,
      roomProfileType: RoomProfileType.chat,
    });
    await engine.startAudioCapture();
    await engine.publishStream(MediaType.AUDIO);
    const request = { SceneID: sceneId };
    if (deviceId) request.LLMCustom = { device_id: deviceId };
    startAttempted = true;
    await post('/proxy?Action=StartVoiceChat&Version=2024-12-01', request);
    return stop;
  } catch (error) {
    try { await stop(); } catch (cleanupError) {
      throw Object.assign(new Error('Start failed and cleanup needs retry', { cause: error }), {
        cleanupError, sceneId, retryStop: stop,
      });
    }
    throw error;
  }
}
```

HTTPS アプリケーションではプロキシのアドレスを認証付きの HTTPS アプリケーションエンドポイントに置き換えます。音声の `play()` が拒否された場合は再生ボタンを表示します。RTC のバイナリメッセージをそのまま JSON として扱わないでください。デモには字幕とステータス用の TLV パーサーが含まれています。

上記の例でログに記録するのはメッセージサイズだけです。字幕を表示するには、`event.message` を `parseAigcBinaryMessage`（`web/src/utils/aigcMessages.ts` 内）に渡します。型が `subv` のメッセージでは `text` フィールド（`payload.data` 内）を表示します。パーサーは `web/src/utils/tlv.ts` を使用します。

同時に複数の開始処理が走らないようにし、返されたクリーンアップ関数を保存します。この例では各プロキシリクエストが 15 秒でタイムアウトします。開始リクエストがタイムアウトしても、タスクが作成されている場合があります。自動クリーンアップも失敗した場合は、エラーに含まれる `sceneId` と `retryStop` を保存します。プロキシでシーンが元のルームとタスクに引き続き紐付いていることを確認し、次のセッションを開始する前に `await error.retryStop()` を呼び出します。

<span id="generating-an-rtc-token"></span><span id="rtcトークンの生成"></span><span id="calling-volcano-engine-openapi"></span><span id="volcano-engine-openapiの呼び出し"></span>

<span id="generate-room-tokens-and-sign-calls"></span>

## ルームトークンの生成と API 呼び出しへの署名

デモのサーバー側の `AccessToken` ヘルパーは次のように使用します。

```typescript
import { AccessToken } from './lib/token';

const token = new AccessToken(appId, appKey, roomId, userId);
const expiresAt = Math.floor(Date.now() / 1000) + 24 * 3600;
token.addPrivilege('PrivPublishStream', expiresAt);
token.addPrivilege('PrivSubscribeStream', expiresAt);
token.expireTime(expiresAt);
const serializedToken = token.serialize();
```

これはデモのサーバー用の統合コードの一部です。変数はアプリケーションセッションとサーバー設定から取得します。デモでは有効期間を 24 時間に設定し、シーンの準備時にトークンを更新します。この有効期間はプロバイダー共通のデフォルト値ではありません。トークンの AppId、RoomId、UserId を SDK の参加リクエストと一致させ、用途に合った有効期間を選んでください。

`@volcengine/openapi` の `Signer` を使用し、サービス `rtc`、リージョン `cn-north-1`、選択した API バージョンを指定してサーバー側でプロバイダーへのリクエストに署名します。デモの `handlers.ts` は実際に送信する JSON ボディに署名します。ブラウザの認証情報を使ってプロバイダーの署名処理を再現しないでください。[API 仕様](api.md)と[プロバイダーの署名方法](https://www.volcengine.com/docs/6369/67269)を参照してください。

<span id="ai-noise-reduction-optional"></span><span id="aiノイズリダクション-オプション"></span>

## ノイズ抑制の追加（任意）

Web SDK には `@volcengine/rtc/extension-ainr` が含まれます。クライアント側で拡張機能を登録し、対応状況をテストしてから有効にします。

```javascript
import RTCAIAnsExtension, { AnsMode } from '@volcengine/rtc/extension-ainr';

const extension = new RTCAIAnsExtension();
engine.registerExtension(extension);
if (await extension.isSupported()) {
  await extension.setAnsMode(AnsMode.MEDIUM);
  extension.enable();
}
```

ここで `engine` はアプリケーションが作成した RTC インスタンスです。クライアントの拡張機能とサーバー側の `AgentConfig.AnsMode` はメディア経路の異なる箇所で動作するため、実際の音声環境に合わせて調整してください。声紋処理とノイズ抑制を併用する場合は、プロバイダーの制限を確認します。

<span id="testing-and-validation"></span><span id="テストと検証"></span><span id="verify-rtc-connection"></span><span id="rtc接続の確認"></span><span id="verify-speech-recognition"></span><span id="音声認識の確認"></span><span id="verify-speech-synthesis"></span><span id="音声合成の確認"></span>

## 経路全体の検証

| 確認箇所 | 確認内容 |
| --- | --- |
| シーンの取得 | 想定したアプリケーション、ルーム、ユーザーが返り、レスポンスにアプリケーションや署名の機密情報が含まれない |
| RTC への入室 | 同じ識別情報でルームへの参加が完了する |
| マイク | ブラウザでアクセスが許可され、音声がパブリッシュされる |
| ASR | デコードした字幕に発話したフレーズが表示される |
| モデル | 認可されたコールバックがエージェントに届き、テキストがストリーミングで返る |
| TTS と再生 | リモート音声をサブスクライブし、想定した応答が聞こえる |
| デバイス制御（有効な場合） | 想定したツールの結果とデバイスの状態変化。[音声制御](scenarios/voice-control-hardware.md)を参照 |

マイクへのアクセスを拒否した場合と、無効または期限切れのトークンを使用した場合もテストします。UI が失敗箇所を示し、取得済みのリソースを解放することを確認します。どちらの場合もモデル障害として報告しないでください。

<span id="_7-leave-the-room"></span><span id="_7-ルームから退出"></span>

<span id="stop-and-release-resources"></span>

## 停止とリソースの解放

停止ボタンからクリーンアップ関数を呼び出します。この関数は StopVoiceChat を試み、プロバイダー側の停止が失敗した場合でもローカルでのパブリッシュと音声取得を停止し、ルームから退出してエンジンのリソースを解放します。停止の失敗を表示し、同じタスク識別情報で再試行してください。ローカルで音声が止まっただけでは、プロバイダーのタスクが終了したことは確認できません。

本番アプリケーションではプロバイダーのタスク ID をサーバー側で追跡し、切断されたクライアントのクリーンアップと状態の照合に上限を設けて実装します。ブラウザのアンロード時のコールバックだけに依存しないでください。

<span id="sdks-for-other-platforms"></span><span id="他プラットフォーム向けsdk"></span><span id="software-applications"></span><span id="ソフトウェアアプリケーション"></span><span id="hardware-devices"></span><span id="ハードウェアデバイス"></span><span id="related-resources"></span><span id="関連リソース"></span>

## その他のプラットフォームの選択

| プラットフォーム | プロバイダーの SDK |
| --- | --- |
| Web | [Web RTC SDK](https://www.volcengine.com/docs/6348/104398) |
| iOS | [iOS RTC SDK](https://www.volcengine.com/docs/6348/70080) |
| Android | [Android RTC SDK](https://www.volcengine.com/docs/6348/70082) |
| Windows | [Windows RTC SDK](https://www.volcengine.com/docs/6348/70084) |
| macOS | [macOS RTC SDK](https://www.volcengine.com/docs/6348/70086) |
| Linux | [Linux RTC SDK](https://www.volcengine.com/docs/6348/113623) |
| Flutter | [Flutter RTC SDK](https://www.volcengine.com/docs/6348/113661) |
| Electron | [Electron RTC SDK](https://www.volcengine.com/docs/6348/112063) |
| 組み込みハードウェア | [ハードウェア統合](https://www.volcengine.com/docs/6348/1438400)。適切なハードウェア SDK と要件をプロバイダーから入手 |

プラットフォーム固有のメディア API、SDK バージョン、サポート状況をプロバイダーに確認します。Web のメソッド名はネイティブ API にはそのまま使えません。

[RTC SDK のダウンロード](https://www.volcengine.com/docs/6348/75707) · [Volcengine デモ](https://github.com/volcengine/rtc-aigc-demo)

<span id="common-issues"></span><span id="よくある問題"></span><span id="connection-and-authentication"></span><span id="接続と認証"></span><span id="agent-startup"></span><span id="エージェント起動"></span><span id="devices-and-media"></span><span id="デバイスとメディア"></span><span id="model-configuration"></span><span id="モデル設定"></span>

<span id="troubleshoot-by-checkpoint"></span>

## 確認箇所別のトラブルシューティング

| 症状 | 次に確認する項目 |
| --- | --- |
| トークンが無効、またはルームへの参加に失敗する | 有効期限、AppId、RoomId、UserId の完全一致、ネットワーク経路、SDK エラー |
| 認可または署名が無効 | サーバーの AK/SK、システム時刻、署名対象のサービス、リージョン、バージョン、ボディ |
| サービス間連携に失敗する | RTC のサービス間連携ロールと ASR/TTS のアカウント権限 |
| タスクが開始済み | 既存タスクを特定し、必要に応じて停止してから 1 回だけ開始する。状態を確認せずに開始を繰り返さない |
| 準備中のまま進まない | プロバイダーのレスポンスエラー、クォータ、同時実行数、選択した声とリソース、コールバックへの到達性 |
| マイクやカメラが使えない | セキュアコンテキスト、ブラウザの権限、選択した入力デバイス。[プロバイダーのメディア関連トラブルシューティング](https://www.volcengine.com/docs/6348/1169947) |
| ASR 出力がない | 音声の取得とパブリッシュ、音声サービスの設定 |
| 音声応答がない | コールバックのストリーム、TTS 設定、サブスクリプション、リモートトラック、自動再生の許可 |
| アバターや特定モデルの障害 | 個別に有効化するサービス、リソース、クォータ。最小構成のクライアントにはアバターの設定がない |

プロバイダーのリクエスト ID、SDK エラーコード、タスク識別情報、失敗箇所を記録します。ログを共有する前に、ルームトークン、認証情報、文字起こし、メディアをマスクしてください。
