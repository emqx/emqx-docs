---
title: C SDK with Paho MQTT
---

<span id="c-sdk-with-paho-mqtt"></span>

# Paho C で MCP サーバーを構築する

C プロセスからサンプルツール `get_temperature` を公開し、Python MCP クライアントで呼び出します。この SDK はサーバー側を実装します。検出とツール呼び出しには別のクライアントを使用してください。

この例では [`mqtt-ai/paho-mcp-over-mqtt`](https://github.com/mqtt-ai/paho-mcp-over-mqtt/tree/2c71eeef716d60c52b8d46dd2d8e5355b3be83aa) のコミット `2c71eee` を使用します。

## ローカルテストの準備

この例は POSIX の `unistd.h` と `sleep()` を使用します。C99 コンパイラー、CMake 3.13 以降、非同期 MQTT 5 API を備えた Eclipse Paho MQTT C、cJSON、自分で管理する MQTT 5 ブローカーが必要です。CMake が依存関係を検出できるようにします。依存先の上流プロジェクトは [SDK のビルド手順](https://github.com/mqtt-ai/paho-mcp-over-mqtt/blob/2c71eeef716d60c52b8d46dd2d8e5355b3be83aa/README.md#installation-and-dependencies)で確認できます。

::: warning 隔離されたローカルテスト用リスナーのみを使用してください
この SDK は `paho-mqtt3a` をリンクします。初期化関数はユーザー名、パスワード、証明書を受け取りますが、このリビジョンでは Paho の接続オプションに反映されません。これらを渡しても認証や TLS は有効になりません。安全な接続には、これらの設定を適用して検証する実装を使用してください。ブローカーの設定は [MQTT over TLS](../../tls/index.md) を参照してください。
:::

<span id="create-an-mcp-server"></span><span id="mcpサーバーの作成"></span>

## サーバーの作成

新しいプロジェクトディレクトリで、指定した SDK のリビジョンを取得します。

```bash
git clone https://github.com/mqtt-ai/paho-mcp-over-mqtt.git
git -C paho-mcp-over-mqtt checkout 2c71eeef716d60c52b8d46dd2d8e5355b3be83aa
```

以下のプログラム全体を SDK ディレクトリと同じ階層に `demo_mcp_server.c` として保存します。ブローカーのポートが異なる場合は、ビルド前に `tcp://127.0.0.1:1883` を変更してください。

```c
#include <signal.h>
#include <stdio.h>
#include <unistd.h>
#include "mcp_server.h"

static volatile sig_atomic_t running = 1;
static void stop(int signal_number) { (void)signal_number; running = 0; }
static const char *get_temperature(int count, property_t *args) {
    (void)count; (void)args;
    return "{\"temperature\":25.5}";
}
static mcp_tool_t tools[] = {{
    .name = "get_temperature",
    .description = "Return a fixed sample temperature",
    .property_count = 0, .properties = NULL, .call = get_temperature
}};
int main(void) {
    signal(SIGINT, stop);
    signal(SIGTERM, stop);
    mcp_server_t *server = mcp_server_init(
        "docs/paho-sensor", "Documentation sensor",
        "tcp://127.0.0.1:1883", "docs-paho-server", NULL, NULL, NULL);
    if (!server) return 1;
    if (mcp_server_register_tool(server, 1, tools) != 0 ||
        mcp_server_run(server) != 0) {
        mcp_server_close(server);
        return 1;
    }
    while (running) sleep(1);
    mcp_server_close(server);
    return 0;
}
```

コールバックは固定のテスト値 `25.5` を返します。トランスポートとツール呼び出しを確認した後、センサーの実装に置き換えてください。静的な応答はコールバックから戻った後も有効です。`mcp_server_run()` が MQTT クライアントを起動した後もプロセスは実行を続けます。

<span id="build-and-compile-the-mcp-server-with-cmake"></span><span id="cmakeでmcpサーバーをビルド・コンパイル"></span>

## ビルドと実行

プロジェクトの `CMakeLists.txt` を `demo_mcp_server.c` と同じディレクトリに保存します。

```cmake
cmake_minimum_required(VERSION 3.13)
project(docs_mcp_server C)
set(CMAKE_C_STANDARD 99)
add_subdirectory(paho-mcp-over-mqtt)
add_executable(demo_mcp_server demo_mcp_server.c)
target_include_directories(demo_mcp_server PRIVATE paho-mcp-over-mqtt/include)
target_link_libraries(demo_mcp_server PRIVATE mcp-over-mqtt)
```

そのプロジェクトディレクトリで次のコマンドを実行します。

```bash
cmake -S . -B build
cmake --build build --target demo_mcp_server
./build/demo_mcp_server
```

サーバーが接続したら、クライアントからツール呼び出しを確認します。

<span id="create-and-run-an-mcp-client-with-python-sdk"></span><span id="python-sdkでmcpクライアントを作成・実行"></span>

## Python クライアントからの確認

指定されたバージョンの [Python 環境と `probe.py`](./mcp-sdk-python.md#call-a-tool-on-another-sdk-server) を準備します。別のターミナルで Python プロジェクトを開き、環境を有効にして、クライアントが同じブローカーを使用するように設定します。次のコマンドを実行します。

```bash
MCP_SERVER_NAME=docs/paho-sensor MCP_TOOL=get_temperature MCP_ARGUMENTS='{}' python probe.py
```

応答には `{"temperature":25.5}` を表すテキストが含まれ、`isError: true` が報告されていないことを確認します。タイムアウトした場合は、ブローカーのアドレス、クライアント ID `docs-paho-server` の一意性、検出と RPC のトピック権限を確認します。CMake が失敗した場合は、SDK のソースを変更する前に CMake が解決した Paho と cJSON のパッケージを調べてください。

Ctrl+C で C サーバーを停止すると、MCP サーバーも閉じます。サンプルの固定された結果で確認できるのは RPC の経路です。センサーや本番用の安全な接続は確認できません。
