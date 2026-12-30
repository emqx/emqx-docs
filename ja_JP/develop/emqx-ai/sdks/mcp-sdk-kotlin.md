---
title: Kotlin SDK
---

<span id="kotlin-sdk"></span>

# Kotlin で MCP サーバーを実行する

Kotlin のサンプルの計算ツールと照明制御ツールを MQTT 上で実行し、Python クライアントから呼び出します。照明ツールは応答をシミュレートするだけで、実際の照明は制御しません。

この例では [Kotlin MCP サーバーデモ](https://github.com/terry-xiaoyu/kotlin-mcp-server-demo/tree/48306588b5978b38272f5e3861afd85cfa694d63)のコミット `4830658` を使用します。MQTT 対応フォーク `com.github.terry-xiaoyu.kotlin-sdk:kotlin-sdk-jvm:0.8.1.3` に依存しています。MQTT を使用するには、この [Kotlin SDK フォーク](https://github.com/terry-xiaoyu/kotlin-sdk)を使用してください。

<span id="environment-setup"></span><span id="環境セットアップ"></span>

<span id="install-the-kotlin-toolchain"></span><span id="kotlin-ツールチェーンのインストール"></span>

<span id="install-and-run-emqx"></span><span id="emqx-のインストールと起動"></span>

## 環境の準備

プロジェクトに付属する Gradle ラッパーを使用します。Gradle 9.2.0、Kotlin プラグイン 2.2.21、JDK 17 のコンパイルツールチェーンを使用します。[SDKMAN!](https://sdkman.io/) などで JDK 17 をインストールするか、互換性のある JDK でラッパーを実行し、リゾルバーにコンパイルツールチェーンをダウンロードさせます。Gradle や Kotlin を別途インストールする必要はありません。JitPack を含む設定済みのリポジトリへのアクセスを許可してください。

[クイックスタート](../../../get-started/quick-start.md)に従い、`localhost:1883` に MQTT 5 リスナーを設けて EMQX をローカルで実行します。指定したリビジョンの例では、このアドレスと `tls = null` が `runMcpServerUsingMqttBroker()` 内にハードコードされています。コマンドライン引数で変更できるのは MQTT クライアント ID とサーバー名で、ブローカーアドレスは変更できません。別のアドレス、認証情報、TLS を使用する場合は、実行前に `MQTTClient` の生成処理を `src/main/kotlin/io/modelcontextprotocol/sample/server/server.kt` で環境に合わせて変更してください。

<span id="download-and-run-the-mcp-server-example"></span><span id="mcp-サーバーのサンプルをダウンロードして実行"></span>

## サーバーのダウンロードと実行

Kotlin ホストで次のコマンドを実行します。

```bash
git clone https://github.com/terry-xiaoyu/kotlin-mcp-server-demo.git
cd kotlin-mcp-server-demo
git checkout 48306588b5978b38272f5e3861afd85cfa694d63
./gradlew run --args="--mqtt docs-kotlin-server demo/kotlin-mcp-server"
```

このコマンドは次の引数を使用します。

| 引数 | 意味 |
|---|---|
| `--mqtt` | MQTT サーバートランスポートを選択 |
| `docs-kotlin-server` | MQTT クライアント ID。一意にする必要があります。 |
| `demo/kotlin-mcp-server` | クライアントが検出に使用する MCP の名前 |

プロジェクトには stdio と SSE の例も含まれます。これらのトランスポートには別のエントリーポイントがあり、MQTT 設定の確認には使用できません。

## ツールの仕様の確認

ツールは指定したリビジョンの [`server.kt`](https://github.com/terry-xiaoyu/kotlin-mcp-server-demo/blob/48306588b5978b38272f5e3861afd85cfa694d63/src/main/kotlin/io/modelcontextprotocol/sample/server/server.kt) で登録されています。

| ツール | 引数 | 動作 |
|---|---|---|
| `calculator` | 数値 `num1` と `num2`、および 1 文字の文字列 `op`（`+`、`-`、`*`、`/` のいずれか） | 結果をテキストで返します。ハンドラーは `op` の先頭文字のみを読み取ります。オペランドが無効な場合、`op` が未指定または空の場合、先頭文字がサポートされていない場合、ゼロ除算の場合はエラーを報告します。 |
| `set_light_brightness` | `value`。説明では 0～100 の数値または `last_value` を指定します。 | このデモは `Light brightness set to: ...%` を返します。範囲全体の検証、以前の値の復元、実際の照明の制御は行いません。 |

実際のアクチュエーターを接続する前に、ハンドラーに入力検証、状態処理、呼び出し元の認可を実装してください。スキーマに記述するだけではこれらの確認は行われません。

<span id="test-with-an-mcp-client"></span><span id="mcp-クライアントでのテスト"></span>

## Python からのツール呼び出し

[Python 環境と再利用可能な `probe.py`](./mcp-sdk-python.md#call-a-tool-on-another-sdk-server) を準備します。Kotlin サーバーは実行したままにします。別のターミナルで Python 環境を有効にし、クライアントが同じブローカーを使用するように設定します。

Python プロジェクトのディレクトリで次のコマンドを実行します。

```bash
MCP_SERVER_NAME=demo/kotlin-mcp-server MCP_TOOL=calculator MCP_ARGUMENTS='{"num1":1,"num2":2,"op":"+"}' python probe.py
```

MCP のテキストコンテンツが `The result is: 3.0` であり、結果がエラーでないことを確認します。次に、照明のデモを試します。

```bash
MCP_SERVER_NAME=demo/kotlin-mcp-server MCP_TOOL=set_light_brightness MCP_ARGUMENTS='{"value":50}' python probe.py
```

`Light brightness set to: 50%` が返されることを確認します。これで確認できるのは RPC の応答です。実際の照明の明るさは確認できません。クライアントは呼び出し前に実際の初期化結果とツールを確認します。

## トラブルシューティングと停止

| 症状 | 確認事項 |
|---|---|
| Gradle が SDK を解決できない | 固定した依存関係の識別情報、JitPack への到達性、ローカルリポジトリによる設定の上書き |
| Java またはツールチェーンのエラー | ラッパーのバージョン、インストール済みの起動用 JDK、設定済みの JDK 17 ツールチェーン |
| サーバーは起動するが Python から検出できない | ハードコードされたブローカーアドレス、実際のリスナーポート、サーバー名、MQTT の検出と RPC の権限 |
| ツールの応答が異なる | 実際に登録されたハンドラーと入力型を調べます。接続の受け入れだけで成功と判断せず、エラーを確認します。 |

テスト後に Ctrl+C で Gradle プロセスを停止します。デプロイ用に MQTT 接続を変更するときは、コミットするソースに認証情報を含めないでください。
