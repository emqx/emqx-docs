---
title: MCP over MQTT アーキテクチャ
---

<span id="mcp-over-mqtt-architecture"></span><span id="mcp-over-mqtt-アーキテクチャ"></span>

# MCP over MQTT トランスポートの仕組み

MCP over MQTT は、MQTT 5 ブローカーを介して検出用メッセージと JSON-RPC メッセージを転送します。ブローカーがクライアントとサーバーインスタンスを接続し、MCP アプリケーションが機能をネゴシエートしてリクエストを処理します。

標準の役割については [MCP の基本概念](https://modelcontextprotocol.io/docs/learn/architecture)、トピックとライフサイクルの規則については[トランスポートリファレンス](./specification.md)を参照してください。SDK のバージョンとネゴシエートした MCP プロトコルのバージョンは、ブローカーのバージョンとは独立しています。

<span id="core-components-of-the-mqtt-transport"></span><span id="mqttトランスポートのコアコンポーネント"></span>

<span id="role-of-the-mqtt-broker"></span><span id="mqttブローカーの役割"></span>

<span id="host-client-and-server"></span><span id="host、client、およびserver"></span>

## ホスト、クライアント、サーバー

| コンポーネント | 役割 |
| --- | --- |
| ホスト | AI アプリケーションのクライアント、権限、ユーザーとのやり取り、コンテキストを管理します。 |
| MCP クライアント | サーバーを検出し、インスタンスを選択して MCP セッションを初期化し、サポートされているメソッドを呼び出します。 |
| MCP サーバー | プレゼンスをパブリッシュし、合意した機能に応じてツール、リソース、プロンプトを提供します。 |
| EMQX | MQTT 接続の認証、トピックアクセスの認可、検出メッセージの保持、パブリッシュされたメッセージのルーティングを行います。 |

<div style="max-width: 747px; aspect-ratio: 747 / 326; margin-inline: auto;">

```mermaid
graph LR
    subgraph "Application Host Process"
        H[Host]
        C1[Client 1]
        C2[Client 2]
        C3[Client 3]
        H --> C1
        H --> C2
        H --> C3
    end

    subgraph "MQTT Broker"
        B[Broker]
        C1 --> B
        C2 --> B
        C3 --> B
    end

    subgraph "Servers"
        S1[Server A<br>External APIs]
        R1[("Remote<br>Resource A")]
        B --> S1
        S1 <--> R1
    end

    subgraph "Servers"
        S2[Server B<br>External APIs]
        R2[("Remote<br>Resource B")]
        B --> S2
        S2 <--> R2
    end
```

</div>

SDK が対応していれば、複数の MCP セッションで 1 つの MQTT 接続を共有できます。選択したサーバーインスタンス、RPC トピック、セキュリティコンテキストはセッションごとに管理されます。通信する双方はセッションごとに機能をネゴシエートします。

## 検出と初期化

1. サーバーは一意の `server-id` で接続した後、自身の制御トピックをサブスクライブし、`server-name` の下にオンライン通知を保持メッセージとしてパブリッシュします。
2. クライアントは許可されたプレゼンスフィルターを使ってサブスクライブし、利用可能なインスタンスを収集します。
3. クライアントはインスタンスを選択し、応答用の RPC トピックと機能トピックをサブスクライブしてから `initialize` を送信します。
4. サーバーは応答する前に、クライアントの RPC、機能、プレゼンスの各トピックをサブスクライブします。双方とも、共有 RPC トピックで自身のパブリッシュを受信しないように **No Local** を使用します。
5. 初期化応答を受け取ると、クライアントは `notifications/initialized` を送信します。これで通常の MCP 操作を開始できます。

保持されたプレゼンスは検出用のメタデータです。プロセスが停止したままの場合や接続断がまだ検出されていない場合に備えて、応答タイムアウトが必要です。このプロファイルではセッションの有効期限はゼロです。MCP アプリケーションセッションの復元を MQTT の永続セッションに依存しないでください。

<span id="server-scaling-and-load-balancing"></span><span id="serverのスケーリングとロードバランシング"></span>

<span id="scale-server-instances"></span>

## サーバーインスタンスのスケーリング

同等のインスタンスは `server-name`（例：`factory/diagnostics`）を共有し、それぞれ異なる `server-id` を使用します。クライアントはインスタンスを選択し、その RPC トピックで通信します。

[コミット 9088cc3 の Python クライアント](https://github.com/emqx/mcp-python-sdk/blob/9088cc3a33b080e0afc7159a1728f921e0d68523/src/mcp/client/mqtt.py#L467-L470)は、デフォルトで指定されたサービス名を持つオンラインのインスタンスをランダムに選択します。特定のデバイスを制御するには、インスタンスを明示的に選択できるクライアントを使うか、デバイスごとに異なるサービス名を割り当てます。

| 変更 | 考慮すべき影響 |
| --- | --- |
| インスタンスの追加 | 新しいインスタンスがプレゼンスをパブリッシュし、次の初期化時から選択できます。既存の通信関係は自動的には移行しません。 |
| インスタンスの削除 | 保持されたプレゼンスを消去します。影響を受けるクライアントは別のインスタンスを検出、選択し、再度初期化する必要があります。 |
| ツール呼び出し中のインスタンス障害 | 呼び出し元は操作が実行されたか判断できないことがあります。副作用のある操作を再試行する前に、アプリケーションのリクエスト ID、冪等性、状態の再読み取りを活用してください。 |
| インスタンスがローカルに状態を保持 | サービス名を共有しても状態は同期されません。外部で状態を管理するか、特定のインスタンスへの固定や復旧の方法を設計してください。 |

ブローカーは負荷分散、自動フェイルオーバー、状態の一貫性を保証しません。同じツール名を公開しているだけで物理デバイスを交換可能なレプリカとして扱わず、[MCP ブリッジのルーティング](../mcp-bridge/overview.md#select-a-device)のように対象の識別子を意図的に選択してください。

<div style="max-width: 702px; aspect-ratio: 702 / 368; margin-inline: auto;">

```mermaid
graph LR

    C1["MCP Client1"]
    C2["MCP Client2"]
    C3["MCP Client3"]
    C4["MCP Client4"]

    subgraph "MCP Server Instances (server-name-a)"
        S1[Server Instance 1]
        S2[Server Instance 2]
    end

    C1 <-- "RPC topic of client-1 and server instance 1" --> S1
    C2 <-- "RPC topic of client-2 and server instance 1" --> S1
    C3 <-- "RPC topic of client-3 and server instance 2" --> S2
    C4 <-- "RPC topic of client-4 and server instance 2" --> S2

```

</div>

## 検出権限と実行権限の整合性の確保

サブスクリプションを必要なサーバー名とインスタンス ID に限定します。想定する通信相手との間で必要な制御、RPC、通知の各トピックへのアクセスを許可します。サービスを検出できても呼び出し権限があるとは限りません。検出用のサブスクリプションが広すぎると、不要なメタデータが開示される可能性があります。

信頼できるコンポーネントが認証済みの接続との対応を検証しない限り、プロトコルのユーザープロパティと通知された RBAC メタデータは信頼できない入力として扱ってください。トピック ACL とサーバー側のツール認可はそれぞれ別の層で適用します。

次に、[MCP トランスポートの詳細](./specification.md)または [Python クライアントとサーバーの構築](../sdks/mcp-sdk-python.md)に進みます。
