---
title: Python SDK
---

<span id="python-sdk"></span>

# Python で MCP クライアントとサーバーを構築する

MQTT 経由で `add` ツールと挨拶リソースを公開します。サーバーを検出して MCP を初期化し、ツールを呼び出して戻り値を検証するクライアントを実行します。言語モデルの API は不要です。

この例では Python 3.12、[EMQX MCP Python SDK](https://github.com/emqx/mcp-python-sdk/tree/9088cc3a33b080e0afc7159a1728f921e0d68523) のコミット `9088cc3`、AnyIO 4.9.0 を使用します。SDK には Python 3.10 以降が必要です。MQTT 拡張機能を使用するには、以下で指定するフォークをインストールしてください。

<span id="create-a-demo-project"></span><span id="デモプロジェクトの作成"></span>

## 環境の準備

[EMQX](../../../get-started/quick-start.md) を起動し、両方のプロセスが同じ MQTT 5 リスナーに到達できることを確認します。例のデフォルトは Python を実行するマシンから見た `127.0.0.1:1883` です。コンテナ内のブローカーには、ホストに公開されたポートを使用します。リモートマシン上の `127.0.0.1` はそのマシンを指します。

Git をインストールし、サンプルを実行するホストで仮想環境を作成して有効にします。

```bash
mkdir mcp-python-demo
cd mcp-python-demo
python3 -m venv .venv
source .venv/bin/activate
python -m pip install 'mcp[cli] @ git+https://github.com/emqx/mcp-python-sdk@9088cc3a33b080e0afc7159a1728f921e0d68523' 'anyio==4.9.0'
```

[uv](https://docs.astral.sh/uv/) を使用する場合は、`uv venv` で環境を作成して有効にし、同じパッケージ指定で `uv pip install` を使用できます。

接続先が異なる場合は `MQTT_HOST` と `MQTT_PORT` を設定します。ブローカーが認証を要求する場合は、ローカルのシークレット管理手順に従って `MQTT_USERNAME` と `MQTT_PASSWORD` を指定します。MQTT の接続主体には、検出と RPC に必要な [MCP トピック権限](../mcp-over-mqtt/specification.md#topic-contract)を付与してください。

この平文 TCP の例では非公開のテストリスナーを使用します。TLS を使うには、`MqttOptions` に `tls_enabled=True` を設定し、`ca_certs` に信頼できる CA を指定して、サーバー証明書を検証し、適切なリスナーを使用します。証明書エラーを解消するために検証を無効にしないでください。

<span id="create-a-simple-mcp-server"></span><span id="シンプルな-mcp-サーバーの作成"></span>

## サーバーの作成

以下をプロジェクトに `server.py` として保存します。サーバー名 `docs/calculator` は検出用の名前で、`docs-python-server` は MQTT クライアント ID です。別のコピーも実行する場合は固定 ID を変更してください。

```python
import os
from mcp.server.fastmcp import FastMCP

mcp = FastMCP(
    "docs/calculator",
    mqtt_client_id="docs-python-server",
    mqtt_server_description="Documentation calculator",
    mqtt_options={
        "host": os.getenv("MQTT_HOST", "127.0.0.1"),
        "port": int(os.getenv("MQTT_PORT", "1883")),
        "username": os.getenv("MQTT_USERNAME"),
        "password": os.getenv("MQTT_PASSWORD"),
    },
)

@mcp.tool()
def add(a: int, b: int) -> int:
    """Add two integers."""
    return a + b

@mcp.resource("greeting://{name}")
def greeting(name: str) -> str:
    """Return a greeting."""
    return f"Hello, {name}!"

if __name__ == "__main__":
    mcp.run(transport="mqtt")
```

ツールの引数は整数型のアノテーションで定義されます。リソーステンプレートは `greeting://Alice` など、さまざまな名前のリソースを公開します。サーバーが実装する機能のみを通知してください。

<span id="create-a-simple-mcp-client"></span><span id="シンプルな-mcp-クライアントの作成"></span>

## クライアントの作成

次のコードを `client.py` として保存します。クライアントは検出対象を目的のサーバーに限定し、実際の初期化応答を使用します。接続だけで成功と判断せず、結果を検証します。

```python
import os
import anyio
from datetime import timedelta
from mcp.client.mqtt import MqttTransportClient, MqttOptions

SERVER_NAME = os.getenv("MCP_SERVER_NAME", "docs/calculator")

async def main():
    done = anyio.Event()
    failures = []

    async def connected(client, server_name, result):
        try:
            status, initialized = result
            if status == "error":
                raise RuntimeError(str(initialized))
            if not initialized.capabilities.tools:
                raise RuntimeError("Server did not advertise tools")
            tools = await client.list_tools(server_name)
            if not any(tool.name == "add" for tool in tools.tools):
                raise RuntimeError("The add tool is missing")
            response = await client.call_tool(server_name, "add", {"a": 1, "b": 2})
            texts = [item.text for item in response.content if item.type == "text"]
            if response.isError or texts != ["3"]:
                raise RuntimeError(f"Unexpected tool response: {response}")
            print("add(1, 2) = 3", flush=True)
            if not initialized.capabilities.resources:
                raise RuntimeError("Server did not advertise resources")
            await client.list_resources(server_name)
            await client.list_resource_templates(server_name)
            resource = await client.read_resource(server_name, "greeting://Alice")
            if not resource.contents or getattr(resource.contents[0], "text", None) != "Hello, Alice!":
                raise RuntimeError(f"Unexpected greeting: {resource}")
            print("greeting://Alice = Hello, Alice!", flush=True)
        except Exception as exc:
            failures.append(exc)
        finally:
            done.set()

    async with MqttTransportClient(
        "docs-python-client",
        client_id="docs-python-client",
        server_name_filter=SERVER_NAME,
        auto_connect_to_mcp_server=True,
        on_mcp_connect=connected,
        mqtt_options=MqttOptions(
            host=os.getenv("MQTT_HOST", "127.0.0.1"),
            port=int(os.getenv("MQTT_PORT", "1883")),
            username=os.getenv("MQTT_USERNAME"),
            password=os.getenv("MQTT_PASSWORD"),
        ),
    ) as client:
        status = await client.start(timeout=timedelta(seconds=10))
        if status is not True:
            raise RuntimeError(f"MQTT connection failed: {status}")
        with anyio.fail_after(30):
            await done.wait()
    if failures:
        raise failures[0]

if __name__ == "__main__":
    anyio.run(main)
```

`start()` は非同期のため、await で完了を待つ必要があります。自動接続が有効な場合は、検出コールバックから同じサーバーを重複して初期化しないでください。

<span id="run-the-demo"></span><span id="デモの実行"></span>

## 実行と確認

1 つ目のターミナルで仮想環境を有効にし、次のコマンドを実行します。

```bash
python server.py
```

同じプロジェクトで 2 つ目のターミナルを開いて `source .venv/bin/activate` を実行し、同じ MQTT 接続設定を指定してから、次のコマンドを実行します。

```bash
python client.py
```

以下の 2 行が出力され、終了ステータスが 0 であれば成功です。

```text
add(1, 2) = 3
greeting://Alice = Hello, Alice!
```

サーバーより先にクライアントを起動することもできます。クライアントはブローカーへの接続後、最大 30 秒待機します。ツールを呼び出す前に検出と初期化が完了している必要があります。別のサーバーでクライアントを使用する場合は、`MCP_SERVER_NAME` を変更し、想定するツール、引数、結果の検証を調整します。計算ツールのアサーションはこのサーバー専用です。

<span id="call-a-tool-on-another-sdk-server"></span>

## 別の SDK で構築したサーバーのツールの呼び出し

このプローブは MCP `2025-11-25` を要求します。[Erlang の例](./mcp-sdk-erlang.md#start-both-sides-and-verify)のサーバーは `2025-03-26` と `2024-11-05` のみを受け付けるため、テストにはその例の Erlang クライアントを使用してください。

同じ環境を準備したら、再利用可能な以下のクライアントを `probe.py` として保存します。サーバー名、ツール、JSON 引数を明示的に設定し、出力された MCP コンテンツをサーバーのガイドに記載された期待結果と照合します。

```python
import json
import os
import anyio
from datetime import timedelta
from mcp.client.mqtt import MqttOptions, MqttTransportClient

async def main():
    done = anyio.Event()
    failures = []
    async def connected(client, name, result):
        try:
            status, initialized = result
            if status == "error" or not initialized.capabilities.tools:
                raise RuntimeError(f"Initialization failed: {result}")
            tool_name = os.environ["MCP_TOOL"]
            tools = await client.list_tools(name)
            if not any(tool.name == tool_name for tool in tools.tools):
                raise RuntimeError(f"Tool not found: {tool_name}")
            response = await client.call_tool(
                name, tool_name, json.loads(os.getenv("MCP_ARGUMENTS", "{}"))
            )
            if response.isError:
                raise RuntimeError(str(response))
            print(response.model_dump_json(indent=2), flush=True)
        except Exception as exc:
            failures.append(exc)
        finally:
            done.set()
    async with MqttTransportClient(
        "docs-tool-probe", server_name_filter=os.environ["MCP_SERVER_NAME"],
        auto_connect_to_mcp_server=True, on_mcp_connect=connected,
        mqtt_options=MqttOptions(
            host=os.getenv("MQTT_HOST", "127.0.0.1"),
            port=int(os.getenv("MQTT_PORT", "1883")),
            username=os.getenv("MQTT_USERNAME"), password=os.getenv("MQTT_PASSWORD"),
        ),
    ) as client:
        status = await client.start(timeout=timedelta(seconds=10))
        if status is not True:
            raise RuntimeError(str(status))
        with anyio.fail_after(30):
            await done.wait()
    if failures:
        raise failures[0]

if __name__ == "__main__":
    anyio.run(main)
```

たとえば、計算サーバーを実行したまま次のコマンドを実行します。

```bash
MCP_SERVER_NAME=docs/calculator MCP_TOOL=add MCP_ARGUMENTS='{"a":1,"b":2}' python probe.py
```

返されたテキストコンテンツが `3`、`isError` が false であることを確認します。

## トラブルシューティングと停止

| 症状 | 確認事項 |
|---|---|
| `mcp.client.mqtt` をインポートできない | 有効な環境に指定したリビジョンの EMQX フォークをインストールします。後から上流の `mcp` をインストールすると置き換わる場合があります。 |
| MQTT は接続するが検出がタイムアウトする | ブローカーが同じか、サーバー名が正確か、クライアント ID が一意か、`$mcp-...` トピックへの権限があるかを確認します。 |
| Coroutine was never awaited | `await client.start(...)` を呼び出します。 |
| 新しい AnyIO でキャンセルスコープのエラーが発生する | サンプルで固定した AnyIO のバージョンで環境を作り直します。 |
| ツールが見つからない、または出力が正しくない | 合意した機能とツール一覧を調べ、実際のサーバー実装を確認します。 |

クライアントは終了時にトランスポートを閉じます。サーバーは Ctrl+C で停止します。実際のツールでは、認証済みの呼び出し元に応じてアクセス範囲を制限してください。自動検出だけでは権限は付与されません。
