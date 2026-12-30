---
title: ESP32 C SDK
---

<span id="esp32-c-sdk"></span>

# ESP32 で MCP ツールを公開する

ESP-IDF アプリケーションに MCP ツール `get_temperature` を追加し、MQTT ブローカー経由で Python クライアントから呼び出します。この SDK はサーバーの役割のみをサポートします。ネットワークの設定とデバイス操作の実装はアプリケーション側で行います。

この例では [`mqtt-ai/esp-mcp-over-mqtt`](https://github.com/mqtt-ai/esp-mcp-over-mqtt/tree/67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca) のコミット `67a3a05` を使用します。使用するボード用に設定した既存の ESP-IDF アプリケーションにこの例を組み込んでください。

<span id="use-mcp-server-in-an-esp-idf-project"></span><span id="esp-idfプロジェクトでのmcpサーバーの使用"></span>

## ESP-IDF プロジェクトの準備

ESP32 ボードと、Wi-Fi または Ethernet 接続が動作する ESP-IDF プロジェクトを用意します。SDK は ESP-IDF の MQTT 5 API と `mqtt` および `json` コンポーネントを使用します。プロジェクトの MQTT 設定で MQTT 5 サポートを有効にしてください。

ESP-IDF プロジェクトのルートで次のコマンドを実行します。

```bash
mkdir -p components
git clone https://github.com/mqtt-ai/esp-mcp-over-mqtt.git components/mcp-over-mqtt
git -C components/mcp-over-mqtt checkout 67a3a0500a0f8d79ee8aaaf183ee06697a9c40ca
```

`mqtt://192.0.2.10:1883` など、ボードから到達できるブローカー URI を使用します。例の IP アドレスは使用するブローカーのアドレスに置き換えてください。ESP32 上の `localhost` は手元のコンピューターを指しません。認証情報はプロジェクトのプロビジョニング設定またはシークレット設定で管理してください。

このリビジョンでは MQTT の Session Expiry Interval は 10 秒です。[トランスポートプロファイル](../mcp-over-mqtt/specification.md#mqtt-connection-requirements)の規定値は 0 です。再接続のテスト時にセッションのクリーンアップを確認してください。

このリビジョンでは、初期化 API の最後の引数 `cert` は ESP-IDF の**クライアント証明書**フィールドに対応します。サーバー証明書の CA 検証には使用されず、この引数だけでは相互 TLS も設定されません。本番環境で TLS を使う場合は、統合時に MQTT クライアントの信頼設定とクライアント鍵を明示的に設定し、ブローカーの [TLS 要件](../../tls/index.md)を満たしていることを確認してください。

<span id="create-an-mcp-server"></span><span id="mcpサーバーの作成"></span>

## ツールと起動関数の追加

次のコードを `main/mcp_server_example.c` として保存します。

```c
#include <stddef.h>
#include "mcp_server_example.h"

static const char *get_temperature(int count, property_t *args) {
    (void)count; (void)args;
    return "{\"temperature\":25.5}";
}
static mcp_tool_t tools[] = {{
    .name = "get_temperature",
    .description = "Return a fixed sample temperature",
    .property_count = 0, .properties = NULL, .call = get_temperature
}};

/* Call once after your ESP-IDF application's network is ready. */
mcp_server_t *start_sensor_server(const char *broker_uri,
                                  const char *username,
                                  const char *password) {
    mcp_server_t *server = mcp_server_init(
        "docs/esp32-sensor", "ESP32 documentation sensor", broker_uri,
        "docs-esp32-server", username, password, NULL);
    if (!server) return NULL;
    if (mcp_server_register_tool(server, 1, tools) != 0 ||
        mcp_server_run(server) != 0) {
        mcp_server_close(server);
        return NULL;
    }
    return server;
}
```

このファイルを `SRCS` に追加します。既存の `main/CMakeLists.txt` でこの変更を行い、コンポーネントの依存関係に `mcp-over-mqtt` も追加します。既存のソースファイルと依存関係は保持してください。

`main/mcp_server_example.h` で関数を宣言します。

```c
#pragma once
#include "mcp_server.h"

mcp_server_t *start_sensor_server(const char *broker_uri,
                                  const char *username,
                                  const char *password);
```

アプリケーションでネットワークの準備ができたら、`start_sensor_server()` を 1 回呼び出します。プロジェクト設定からブローカー URI と認証情報を渡します。たとえば、次のコードをアプリケーションのソースファイルに追加し、既存のネットワーク設定コードから `on_network_ready()` を呼び出します。

```c
#include <stddef.h>
#include "mcp_server_example.h"

static mcp_server_t *sensor_server;

int on_network_ready(const char *uri, const char *username, const char *password) {
    if (!sensor_server) {
        sensor_server = start_sensor_server(uri, username, password);
    }
    return sensor_server ? 0 : -1;
}
```

戻り値 `-1` は起動失敗を示します。再接続時も既存のインスタンスを保持してください。シャットダウンまたは再初期化の前に、ポインターがヌルでなければ `mcp_server_close(sensor_server)` を呼び出し、ポインターを `NULL` に設定します。

ツールは固定のテストデータを返します。トランスポートのテストに成功したら、コールバックの本体を実際のセンサー読み取り処理に置き換えます。関数から戻った後も結果が有効であることを保証し、読み取り値が無効または取得不能な場合を明示的に処理してください。

## ビルド、書き込み、確認

プロジェクトの既存のターゲット、シリアルポート、ネットワーク設定を使用します。ESP-IDF 環境を有効にして、プロジェクトのルートで次のコマンドを実行します。

```bash
idf.py build
idf.py -p /dev/your-serial-port flash monitor
```

シリアルポートのプレースホルダーをボードの実際のポートに置き換えます。ボードがネットワークに参加し、クライアント ID `docs-esp32-server` で目的のブローカーに接続することを確認します。

ホストで [Python 環境と `probe.py`](./mcp-sdk-python.md#call-a-tool-on-another-sdk-server) を準備します。同じブローカーを使用して、次のコマンドを実行します。

```bash
MCP_SERVER_NAME=docs/esp32-sensor MCP_TOOL=get_temperature MCP_ARGUMENTS='{}' python probe.py
```

ツールの応答に `{"temperature":25.5}` が含まれ、MCP エラーがなければ成功です。ネットワーク接続だけでは確認できません。ボードごとに異なるクライアント ID を使用してください。

## 診断と拡張

| 症状 | 確認事項 |
|---|---|
| ESP-IDF のビルドで MQTT 5 シンボルが見つからない | ESP-IDF とコンポーネントの互換性、MQTT 5 の設定 |
| ボードからブローカーに到達できない | Wi-Fi または Ethernet の準備状況、到達可能なブローカーアドレス、ポート、ファイアウォール |
| 接続済みでもツールが検出されない | 正確なサーバー名、MQTT 5、MCP の検出と RPC のトピック権限 |
| 実際のセンサー出力が無効 | コールバックの実装、エンコーディング、結果バッファーの有効期間、入力検証 |

[ESP32 チュートリアルプロジェクト](https://github.com/mqtt-ai/esp32-mcp-mqtt-tutorial/tree/ec121cd0ae2592b4b5a3fb7e7e6d8b1316dba13f/samples/blog_3)には、ボードのネットワークとハードウェアの設定に合わせて検討できる、より包括的なアプリケーションがあります。付属のコンポーネントは上記で固定したスタンドアロン SDK のリビジョンとは異なる場合があります。使用する依存関係を明確に選択し、どちらかに統一してください。
