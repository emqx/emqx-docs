---
title: EMQX MCP ブリッジを使用して IoT デバイスにアクセスする
---

<span id="access-iot-devices-using-the-emqx-mcp-bridge"></span><span id="emqx-mcp-ブリッジを使用して-iot-デバイスにアクセスする"></span>

# MCP ブリッジ経由で模擬照明を制御する

Python で作成した 2 台の照明シミュレーターを MCP ツールとして公開し、1 台に呼び出しを転送して両方の状態を読み取り、結果を確認します。HTTP MCP クライアントを使うと、LLM アカウントがなくても同じ結果を再現できるテストを実行できます。最後に、必要に応じて対話型クライアントも試せます。

::: warning EMQX 6.3.4 との互換性
MCP ブリッジ 1.0.15 は EMQX Enterprise 6.3.4 にインストールできますが、起動に失敗します。ツールレジストリが呼び出す `emqx_retainer_dispatcher:dispatch/2` が、このバージョンのブローカーではエクスポートされなくなったためです。[Python SDK](../sdks/mcp-sdk-python.md) を使って MQTT 経由で直接接続してください。HTTP を使う場合は、まず使用するブローカーでプラグインが起動することを確認してください。以下の設定とツール名は、互換性のあるブローカーで 1.0.15 を使用する場合のものです。
:::

<span id="prerequisites"></span><span id="前提条件"></span>

<span id="before-you-begin"></span>

## 事前準備

- 隔離された EMQX 環境と、そこでの使用が明示的にサポートされているプラグインパッケージを用意し、インストールと起動に必要な権限を取得してください。パッケージのメタデータ（`~> 5.7`）だけでは 6.3.4 との互換性を確認できません。
- クライアントコンピューターで Python 3.10 以降、Git、`uv` を使用します。デバイスの例では、上流の MCP パッケージを MQTT 向けにフォークしたものを使用します。
- サンプルのクライアントプロセスとブローカーを同じマシンで実行するか、ブローカーのアドレスを適切に変更してください。コンテナ内の `localhost` はそのコンテナ自体を指します。
- この認証なしのデモはループバックにのみバインドしてください。リモートからアクセスする場合は、ホスト型クライアントを接続する前に HTTPS と[ブリッジの認証および認可の適用範囲](./overview.md#http-endpoints-and-authentication)を設定してください。
- 各シミュレーターに、自身のプレゼンストピックへの保持メッセージのパブリッシュ、自身の制御トピックと MCP クライアントのプレゼンスおよび機能トピックのサブスクライブ、対応する RPC トピックへのパブリッシュとサブスクライブを許可します。[サーバーのサブスクリプションとパブリッシュ](../mcp-over-mqtt/specification.md#server-subscriptions-and-publications)を参照してください。MQTT 認証が有効な場合は環境変数で認証情報を指定します。

<span id="install-and-configure-the-mcp-bridge-plugin"></span><span id="mcp-ブリッジプラグインのインストールと設定"></span>

## プラグインのインストールと設定

互換性のあるブローカーで、[1.0.15 リリース](https://github.com/emqx/emqx_mcp_bridge/releases/tag/1.0.15)から `mcp_bridge-1.0.15.tar.gz` をダウンロードします。SHA-256 チェックサム（`362a36024351ffa1c424a97d514dd369cd92c31b8282cae8350df80019482235`）を確認します。必要なインストール許可の取得も含め、ブローカーのバージョンに対応する[プラグインのインストール手順](../../../guides/extensions/plugin-management.md)に従います。

EMQX ダッシュボードで **Management > Plugins** に移動し、MCP Bridge を選択します。デフォルトでは、プラグインは認証が無効な状態ですべてのインターフェース（`0.0.0.0`）で待ち受けます。初回起動前に以下のローカルテスト用設定を適用してください。プラグインの実行中にしか設定できないバージョンでは、起動前にネットワークレベルでポート `9909` への接続をローカルに限定してください。

| 設定 | 値 |
| --- | --- |
| Listening Address | `http://127.0.0.1:9909/mcp` |
| SSE Path | `/sse` |
| Method to Get Target MQTT Client ID | **Tool Parameters** (`tool_params`) |
| Method to Get Tool Types | **HTTP Headers** (`http_headers`) |
| Enable Authentication | 今回のループバックでの実験に限り無効にします。 |

このスクリーンショットは以前のバージョンのものです。今回のローカルテストでは表の設定を使用します。

<img src="./assets/mcp-bridge-config.png" width="2872" height="1662" alt="MCP ブリッジの設定" style="max-width: 100%; height: auto;" />

設定を保存し、必要に応じてプラグインを起動します。シミュレーターを起動する前に、プラグインが動作していることを確認します。プラグインは同じリスナーで Streamable HTTP 用に `/mcp`、従来の SSE 用に `/sse` を公開します。アドレスや証明書の変更で HTTP セッションが中断されることがあるため、変更後に HTTP クライアントを再接続してください。

Docker でブローカーを実行する場合、通常のポート公開ではコンテナ内のループバックリスナーにアクセスできません。デプロイ環境のネットワーク構成に従い、コンテナに適切なバインドアドレスを指定し、ホストのループバックインターフェースにのみポートを公開してください。

<span id="simulate-devices-using-the-mcp-over-mqtt-sdk"></span><span id="mcp-over-mqtt-sdk-を使ったデバイスのシミュレーション"></span>

## 照明シミュレーターの作成

クライアントコンピューターの新しいプロジェクトディレクトリで次のコマンドを実行します。

```bash
uv init smart-light
cd smart-light
uv add 'mcp[cli] @ git+https://github.com/emqx/mcp-python-sdk@9088cc3a33b080e0afc7159a1728f921e0d68523'
uv add 'anyio==4.9.0'
```

生成されたロックファイルを保存してください。この例では再現性を確保するために AnyIO のバージョンを固定しています。クライアントとサーバーの API については [Python SDK ガイド](../sdks/mcp-sdk-python.md)を参照してください。

以下のコードをプロジェクトディレクトリに `smart_light.py` として保存します。

```python
import os
from mcp.server.fastmcp import FastMCP

device_id = os.environ["MQTT_CLIENT_ID"]
state = {"on": False, "brightness": 0}
options = {
    "host": os.getenv("MQTT_HOST", "127.0.0.1"),
    "port": int(os.getenv("MQTT_PORT", "1883")),
}
if os.getenv("MQTT_USERNAME"):
    options["username"] = os.environ["MQTT_USERNAME"]
    options["password"] = os.environ["MQTT_PASSWORD"]

mcp = FastMCP(
    "devices/light",
    mqtt_client_id=device_id,
    server_version="1.0.0",
    mqtt_server_description="Read or change a simulated light.",
    mqtt_options=options,
)

@mcp.tool()
def get_state() -> dict:
    """Return this light's device ID, power and brightness."""
    return {"device_id": device_id, **state}

@mcp.tool()
def turn_on() -> dict:
    """Turn this light on and return its state."""
    state["on"] = True
    return get_state()

@mcp.tool()
def turn_off() -> dict:
    """Turn this light off and return its state."""
    state["on"] = False
    return get_state()

@mcp.tool()
def change_brightness(level: int) -> dict:
    """Set brightness from 0 to 100 and return this light's state."""
    if not 0 <= level <= 100:
        raise ValueError("level must be between 0 and 100")
    state["brightness"] = level
    return get_state()

if __name__ == "__main__":
    mcp.run(transport="mqtt")
```

このプログラムはメモリ上のシミュレーターの状態を変更します。実際のハードウェアは制御しません。プロセスを再起動すると状態がリセットされます。

## 2 台のデバイスの起動

プロジェクトディレクトリでターミナルを 2 つ開き、次のコマンドをそれぞれ 1 つずつ実行します。

```bash
MQTT_CLIENT_ID=abc123 uv run python smart_light.py
```

```bash
MQTT_CLIENT_ID=abc456 uv run python smart_light.py
```

両方のデバイスが `devices/light` を通知するため、同じツールスキーマを公開する必要があります。対象デバイスは MQTT クライアント ID で識別します。EMQX で両方の MQTT 接続を確認します。この段階ではツール呼び出しの成功までは確認できません。

## ツール呼び出しと対象の確認

HTTP MCP クライアントで `http://127.0.0.1:9909/mcp` への **Streamable HTTP** 接続を作成し、ヘッダー **`Tool-Types: devices/light`** を追加します。MCP の初期化を完了してツール一覧を取得します。モデルの動作に結果が左右されないように、クライアントからツールを明示的に呼び出せるインターフェースを使います。

1. ツール一覧に `devices/light|--|1.0.0|--|get_state`、`devices/light|--|1.0.0|--|turn_on`、`devices/light|--|1.0.0|--|turn_off`、`devices/light|--|1.0.0|--|change_brightness` が含まれ、Tool Parameters モードの要件どおり各ツールで `target-mqtt-client-id` が必須になっていることを確認します。
2. `devices/light|--|1.0.0|--|get_state` を引数 `{"target-mqtt-client-id":"abc123"}` で呼び出し、次に `abc456` を指定して呼び出します。起動直後の両プロセスが `on: false` と `brightness: 0` を返すことを確認します。
3. `devices/light|--|1.0.0|--|turn_on` を引数 `{"target-mqtt-client-id":"abc123"}` で呼び出します。
4. `devices/light|--|1.0.0|--|change_brightness` を引数 `{"target-mqtt-client-id":"abc456","level":75}` で呼び出します。
5. 両方の状態を再度読み取ります。`abc123` は点灯して明るさが 0、`abc456` は消灯して明るさが 75 になっているはずです。返された `device_id` が各対象と一致することを確認します。
6. `change_brightness` を `level: 101` で呼び出します。ツールエラーが返され、デバイスの明るさが変化していないことを確認します。

両方のデバイス ID と状態を調べることで、各コマンドが対象デバイスに届いて反映されたことを確認できます。ツールの検出、クライアントの接続、モデルの回答文だけでは確認できません。

<span id="test-with-the-cherry-studio-client"></span><span id="cherry-studio-クライアントでのテスト"></span>

## Cherry Studio で対話による制御を試す

[Cherry Studio](https://docs.cherry-ai.com/) をインストールし、ツール呼び出しに対応するモデルプロバイダーを設定して、クライアントのシークレット設定に認証情報を保存します。

**MCP > MCP Servers** でサーバーを追加します。**Type** を **Streamable HTTP** に設定し、**URL** に `http://127.0.0.1:9909/mcp`、**Headers** に `Tool-Types=devices/light` を入力します。サーバーを保存して有効にします。

<img src="./assets/cherry-studio-mcp-config-model-providers.png" width="2534" height="1722" alt="モデルプロバイダーの設定" style="max-width: 100%; height: auto;" />

スクリーンショットは 3 つのツールを使う以前の例です。このチュートリアルのシミュレーターは、デバイスの状態を確認する `get_state` を含む 4 つのツールを提供します。

<img src="./assets/cherry-studio-mcp-config-mcp-bridge.png" width="2534" height="1722" alt="MCP サーバーの設定" style="max-width: 100%; height: auto;" />

Device Assistant を作成し、デバイスへのアクセスと制御に関する質問にのみ回答するようにシステムプロンプトを設定します。MQTT Device Control の会話を開始し、MCP サーバーを有効にして、会話のプロンプトに次の対応関係を含めます。

```text
Living room light: abc123
Bedroom light: abc456
Ask before invoking a tool that changes a device.
After a change, read the device state and report the returned device ID and values.
```

<img src="./assets/cherry-studio-mcp-control-devices.png" width="2534" height="1722" alt="デバイスアシスタントの設定" style="max-width: 100%; height: auto;" />

「リビングの照明をつけて」または「寝室の照明の明るさを 75 にして」と依頼します。提案されたツール名と対象 ID を確認してから承認し、返された状態と照合します。この対応関係はアシスタントによる対象の選択に役立ちますが、プロンプトの外部で適用する認可は引き続き必要です。

<img src="./assets/cherry-studio-mcp-control-devices-chat.png" width="2534" height="1722" alt="対話中にツールを呼び出す例" style="max-width: 100%; height: auto;" />

ホスト型 MCP クライアントの場合、`127.0.0.1` はそのクライアントの環境を指し、ローカルのプラグインにはアクセスできません。この構成を試す前に、必要なアクセスポリシーを適用し、クライアントから到達可能な認証付き HTTPS エンドポイントを設定してください。

## 障害の診断

| 症状 | 確認事項 |
| --- | --- |
| プラグインが起動しない | パッケージの互換性、EMQX とプラグインのログ、バインドアドレスとポートの競合を確認します。 |
| 起動時に `emqx_retainer_dispatcher:dispatch/2` が未定義と報告される | 使用するブローカーで動作確認済みのプラグインリリースを使用します。1.0.15 を再インストールしたり、シミュレーターを変更したりしても、この API は復元されません。 |
| HTTP クライアントが接続できない | Streamable HTTP の `/mcp` または従来の `/sse` に対応するトランスポート、実際のクライアントからの到達性、プロキシと TLS の要件を確認します。 |
| 照明ツールが表示されない | デバイスが接続してプレゼンスをパブリッシュしたか、`Tool-Types` ヘッダーが正しいか、サーバー名が一致するか、プラグインが登録およびツール一覧の応答を受信したかを確認します。 |
| ツール呼び出しで対象が見つからない | 接続中の MQTT クライアント ID と必須の対象引数が正確か、クライアント ID の重複による接続の引き継ぎがないかを確認します。 |
| ツールスキーマが予期せず変わる | 同じツールタイプのデバイスでは互換性のある定義を使用します。共有タイプには最後に登録された一覧が使われます。 |
| モデルが成功を報告しても状態が変わらない | 実際の MCP 呼び出しと応答を調べ、`get_state` を直接実行します。 |

## クリーンアップ

Ctrl+C で両方のシミュレータープロセスを停止し、テストクライアントから MCP サーバーを削除します。デバイスの接続が消えたことを確認し、必要に応じて今回のテストデバイスの古い保持プレゼンスのみを削除します。テスト用プラグインが不要になったら、[プラグインの管理手順](../../../guides/extensions/plugin-management.md)に従って停止またはアンインストールします。一時的な認証情報を失効させ、テストプロジェクトのファイルのみを削除します。

本番環境を設計する場合は、[ツールのルーティングと HTTP アクセスの制限](./overview.md)を確認してください。
