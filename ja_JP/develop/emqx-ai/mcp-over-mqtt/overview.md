---
title: MCP over MQTT
---

<span id="mcp-over-mqtt"></span>

# MCP over MQTT でツールを公開する

MQTT 上で [Model Context Protocol（MCP）](https://modelcontextprotocol.io/docs/getting-started/intro)を使用すると、AI アプリケーションがブローカーに接続したデバイスやサービスのツールを検出し、呼び出せます。双方が MQTT に対応した MCP 実装を使用し、EMQX がメッセージをルーティングして MQTT 認証とトピック認可を適用します。

<span id="choose-an-implementation-path"></span>

## 実装方法の選択

| 目的 | 参照先 |
| --- | --- |
| Python でクライアントとサーバーを構築する | [Python SDK](../sdks/mcp-sdk-python.md) |
| JavaScript または TypeScript アプリケーションを構築する | [TypeScript SDK](../sdks/mcp-sdk-typescript.md) |
| ESP32 デバイスでツールを公開する | [ESP32 C SDK](../sdks/mcp-sdk-esp32-c.md) |
| Paho を使ってネイティブ C アプリケーションからツールを公開する | [Paho C SDK](../sdks/mcp-sdk-paho-c.md) |
| Erlang でクライアントまたはサーバーを構築する | [Erlang SDK](../sdks/mcp-sdk-erlang.md) |
| Kotlin MCP サーバーを実行する | [Kotlin SDK](../sdks/mcp-sdk-kotlin.md) |
| 既存の HTTP MCP クライアントを MQTT デバイスに接続する | [MCP ブリッジのチュートリアル](../mcp-bridge/quick-start.md)。先に互換性を確認してください。MCP ブリッジ 1.0.15 は EMQX 6.3.4 では起動できません。 |
| 通信プロトコルを実装または診断する | [トランスポートリファレンス](./specification.md) |

SDK とブリッジのバージョンは EMQX のリリースとは独立しています。アプリケーションが使用する SDK のリリースまたはコミットを確認してください。標準の MCP パッケージをインストールしても、MQTT トランスポートが含まれているとは限りません。

<span id="why-use-mqtt-for-mcp"></span><span id="なぜmcpにmqttを使うのか"></span>

## MQTT が適しているかの判断

MQTT はオーバーヘッドが小さく、低帯域幅のネットワーク上のエッジデバイスに適しています。ツールが NAT の背後で動作する場合、既存の MQTT 接続を使用する場合、保持されたプレゼンスメッセージによる検出が必要な場合に、このトランスポートを選択します。MCP クライアントはアプリケーションホストが管理し、ツールとリソースは MCP サーバー上に保持されます。

このトランスポートでは、サーバーの検出、インスタンスの選択、RPC トピック、機能の変更、切断処理に関する規約が定められています。すべての SDK ですべての MCP 機能が利用できるとは限りません。選択した SDK がクライアントとサーバーのどちらの役割に対応し、どの機能をサポートするか確認してください。

<span id="key-features"></span><span id="主な特徴"></span>

## サービス名と権限の設計

同等のサーバーインスタンスには `devices/light` などの共通のサービス名を使用します。接続する各インスタンスには一意の MQTT クライアント ID を割り当てます。クライアントはインスタンス ID を検出し、1 つを選択してからセッションを初期化します。[スケーリング時の動作](./architecture.md#scale-server-instances)はアプリケーション側で管理します。

プレゼンス、制御、RPC、機能の各トピックに対して[認証](../../authentication/index.md)と[認可](../../authorization/index.md)を設定します。サービス名、通知されたロール、MQTT ユーザープロパティ、検出フィルターはルーティング情報やメタデータを表すもので、呼び出し元にツールの実行権限があることは証明できません。信頼できるアプリケーションの境界でもツールとデバイスの権限を適用してください。

<span id="know-the-completion-boundary"></span>

## 操作結果の確認

MQTT 接続によってトランスポートへのアクセスを確認でき、検出によってプレゼンスメッセージの存在を確認できます。互換性のある `initialize` 応答を受け取ったら、`notifications/initialized` を送信して初期化を完了します。要求した操作が完了したことを確かめるには、ツールの戻り値と、該当する場合はデバイスの状態を確認してください。

まず [Python クライアントとサーバーのチュートリアル](../sdks/mcp-sdk-python.md)を試し、デプロイと障害処理については[アーキテクチャリファレンス](./architecture.md)を参照してください。
