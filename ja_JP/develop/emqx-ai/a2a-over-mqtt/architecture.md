---
title: A2A over MQTT の仕組み
---

<span id="how-a2a-over-mqtt-works"></span><span id="a2a-over-mqtt-の仕組み"></span>

# A2A over MQTT の通信の仕組み

リクエスターはレスポンダーのエージェントカードを検出し、自分の応答トピックをサブスクライブしてから、EMQX を介してタスクを送信します。レジストリは検出用のメタデータを管理し、タスクの実行、再試行、会話の状態管理は両エージェントが担います。

以下のレジストリの仕様は **EMQX Enterprise 6.3.4** に適用されます。リクエストと応答の規則は、A2A 1.0.0 に基づく [A2A over MQTT 0.1 プロファイル](https://www.emqx.com/mqtt-for-ai/a2a-over-mqtt/specification/0.1/basic/mqtt_transport.html)に準拠しています。

<span id="architecture"></span><span id="アーキテクチャ"></span>

## 構成要素と役割

| 構成要素 | 役割 |
| --- | --- |
| レスポンダー | 自分のカードをパブリッシュし、リクエストトピックをサブスクライブします。リクエストを検証して実行し、結果を返します。 |
| リクエスター | 適切なレスポンダーを検出し、リクエストのパブリッシュ前に応答トピックをサブスクライブします。応答を照合し、期限を管理します。1 つのエージェントが両方の役割を担うこともできます。 |
| EMQX | MQTT 接続の認証、トピックへのアクセスの認可、メッセージのルーティング、カードの保持を行い、検出メッセージの配信時に接続状態を付加します。 |

```mermaid
graph LR
    subgraph "Client Agents (Requesters)"
        CA1[Agent A]
        CA2[Agent B]
    end

    subgraph "EMQX Broker"
        B[A2A Registry + Message Router]
    end

    subgraph "Service Agents (Responders)"
        SA1[Agent X]
        SA2[Agent Y]
        SA3[Agent Z]
    end

    CA1 -- "discover / request" --> B
    CA2 -- "discover / request" --> B
    B -- "reply / event" --> CA1
    B -- "reply / event" --> CA2
    B -- "request" --> SA1
    B -- "request" --> SA2
    B -- "request" --> SA3
    SA1 -- "register / reply" --> B
    SA2 -- "register / reply" --> B
    SA3 -- "register / reply" --> B
```

<span id="agent-identity"></span><span id="エージェント識別"></span>

## エージェントの識別

`org_id` には `com.example` などの逆ドメイン名、`unit_id` にはチーム名やデプロイ環境名、`agent_id` にはそのユニット内で一意の ID を使用します。

エージェントの MQTT クライアント ID の形式は `{org_id}/{unit_id}/{agent_id}` です。例として `com.example/factory-a/iot-ops-agent-001` があります。3 つのセグメントはスラッシュで区切ります。各セグメントは `^[A-Za-z0-9_.-]+$` に一致する必要があり、ワイルドカードや空白文字は使用できません。

MQTT でカードをパブリッシュすると、EMQX 6.3.4 はパブリッシャーのクライアント ID が検出トピックの 3 つの識別子と一致するか確認します。別のクライアントが同じ識別子を使用できないよう、[認証済みの ID にクライアント ID を紐付けてください](../../../guides/access-control/authn/authn.md#override-client-ids-from-authentication-results)。

<span id="topic-model"></span><span id="トピックモデル"></span>

## トピックと検出範囲

| トピック | 用途 |
| --- | --- |
| `$a2a/v1/discovery/{org_id}/{unit_id}/{agent_id}` | リテインドメッセージとして保持されるエージェントカード。 |
| `$a2a/v1/request/{org_id}/{unit_id}/{agent_id}` | タスクの直接リクエスト。 |
| `$a2a/v1/reply/{org_id}/{unit_id}/{agent_id}/{suffix}` | 推奨する応答トピックの形式。実際の送信先はリクエストの **Response Topic** で決まります。 |
| `$a2a/v1/event/{org_id}/{unit_id}/{agent_id}` | リクエストによらず発生するイベント。 |
| `$a2a/v1/request/{org_id}/{unit_id}/pool/{pool_id}` | 共有サブスクリプションを使用したプールへのタスクの振り分け（オプション）。 |

ACL で許可された範囲で、組織全体を対象とする場合は `$a2a/v1/discovery/com.example/+/+`、特定のユニットを対象とする場合は `$a2a/v1/discovery/com.example/factory-a/+` をサブスクライブします。新しいサブスクリプションに一致する保持済みのカードが配信されます。カードを再パブリッシュすると、そのエージェントの検出情報が置き換わります。

<span id="agent-card"></span><span id="エージェントカード"></span>

<span id="agent-card-contract"></span>

## エージェントカードの仕様

[登録ガイドにある完全なカードの例](./manage-agents.md#prepare-an-agent-card)を使用します。EMQX 6.3.4 に同梱のスキーマでは、次のトップレベルフィールドが必須です。

| フィールド | 仕様 |
| --- | --- |
| `name`, `description`, `version` | エージェントの名前、説明、実装のバージョンを示す文字列。 |
| `supportedInterfaces` | インターフェースの配列。各要素に `url`、`protocolBinding`、`protocolVersion` が必要です。 |
| `capabilities` | `streaming` など、サポートするオプション機能を記述するオブジェクト。 |
| `defaultInputModes`, `defaultOutputModes` | メディアタイプを示す文字列の配列。 |
| `skills` | スキルの配列。各スキルに `id`、`name`、`description`、`tags` が必要です。 |

スキーマが検証するのはドキュメントの構造です。記載された URL への接続やスキルの動作確認は行いません。6.3.4 で検証が有効な場合、`name`、`description`、`version`、`url`、`skills` だけを含む旧形式のカードは要件を満たしません。オプションのセキュリティスキームや拡張については [A2A 仕様](https://a2a-protocol.org/latest/specification/)を参照してください。拡張フィールドは、インストール済みのスキーマと通信相手のプロトコルバージョンに合わせてください。

<span id="agent-liveness"></span><span id="エージェントのライブネス"></span>

<span id="connection-liveness"></span>

## 接続のライブネス

カードはリテインドメッセージとして保存されるため、エージェントが切断しても残ります。6.3.4 では、EMQX は一致する検出メッセージの配信時に、保存されたパブリッシャーのクライアント ID を確認し、次のプロパティを設定します。

| MQTT 5 ユーザープロパティ | 値 |
| --- | --- |
| `a2a-status` | 対応する MQTT 接続が確立されている場合は `online`、それ以外は `offline`。 |
| `a2a-status-source` | `emqx`。EMQX は配信時に受信したステータスプロパティを置き換えます。 |

接続状態はカードの配信時に判定されます。接続状態が変化しただけでは、既存のサブスクライバーに新しいメッセージが届く保証はありません。CLI からパブリッシュしたカードは、一致するクライアント ID の接続が確立されるまでオフラインです。オンラインでも、エージェントのアプリケーションが応答できるとは限りません。

オフラインへの移行を自発的に通知するため、トランスポートプロファイルでは、検出トピックに完全なエージェントカードを含む Will を設定し、Retain を有効にして QoS 1、`a2a-status=offline`、`a2a-status-source=lwt` を指定することを推奨しています。正常終了時は、切断前にステータスをオフラインにしてカードを再パブリッシュできます。このバージョンでは EMQX が配信時に付加する情報が優先されます。Will のペイロードは CONNECT 時に固定されます。カードの変更後に古いペイロードが誤解を招く場合は、Will を更新して再接続してください。

<span id="request-reply-and-task-state"></span>

## リクエスト、応答、タスクの状態

1. リクエスターは、リクエストを送信する前に自分の応答トピックをサブスクライブします。
2. MQTT 5 の **Response Topic** と **Correlation Data** を指定し、レスポンダーのリクエストトピックにパブリッシュします。プロファイルでは QoS 1 を推奨しています。
3. レスポンダーは指定された応答トピックにパブリッシュし、応答またはストリームの各要素に受信した Correlation Data をそのまま含めます。
4. リクエスターは一致する応答だけを受け入れ、タイムアウトやプロトコルエラーに対処します。PUBACK はタスクの結果を示すものではありません。

| 識別子 | 有効期間と用途 |
| --- | --- |
| MQTT Correlation Data | 1 回のリクエストと応答のやり取りに使用します。再試行も含め、パブリッシュするたびに新しい値を生成します。 |
| `Task.id` / `Message.task_id` | 論理タスク全体で使用します。基本の A2A ではレスポンダーがタスク ID を生成しますが、この MQTT プロファイルではリクエスターが最初のリクエストの前に UUIDv4 を生成する必要があります。以降のタスク操作でも同じ ID を使用します。 |
| `Task.context_id` / `Message.context_id` | 会話内の関連タスクをグループ化します。トランスポート層の確認応答には使用しません。 |

タスク作成の再試行による重複はレスポンダー側で排除してください。MQTT の QoS だけでは、デバイスの操作が厳密に 1 回だけ実行される保証はありません。復旧ポリシーに必要な状態を永続化してください。

<span id="interaction-patterns"></span><span id="インタラクションパターン"></span>

## 高度なインタラクションパターン

| パターン | 設計要件 |
| --- | --- |
| 結果のストリーミング | タスクが終了状態に達するまでステータスと成果物の更新をタスクに紐付けます。アイドル時間と全体の制限時間を設定します。 |
| 複数ターンの会話 | 関連タスク間でコンテキスト識別子を維持し、A2A の中断タスクのライフサイクルに従います。 |
| 共有プールへの振り分け | プールに共有サブスクリプションを使用します。タスクに対して返された `a2a-responder-agent-id` を記録し、後続の操作をそのレスポンダーに送信します。 |
| タスクの引き継ぎ | レスポンダーは `a2a-responder-agent-id` で別のエージェントを指定できます。タスク ID を維持し、最新のレスポンダーの識別子を使用します。 |
| OAuth Bearer トークン | リクエスト単位の `a2a-authorization` は必ず TLS 経由で送信します。レスポンダーはトークンを検証し、応答には含めないでください。 |
| エンドツーエンド暗号化 | エージェント間の相互運用のために `ubsp-v1` プロファイルを任意で選択できます。カードを登録してもエージェントの暗号化や鍵検証は実装されません。 |

ペイロード、再試行、プール、セキュリティに関する規則の詳細は、[バージョン別トランスポートプロファイル](https://www.emqx.com/mqtt-for-ai/a2a-over-mqtt/specification/0.1/basic/mqtt_transport.html)に従ってください。

<span id="mountpoints-and-namespaces"></span>

## マウントポイントとネームスペース

レジストリのパーサーが認識するのは、プレフィックスがないか、プレフィックスがちょうど 1 階層の検出トピックです。それ以外のマウントポイントでは、レジストリは通常の MQTT トラフィックとして扱います。ネームスペースのプレフィックスがある場合、CLI で `--namespace` を指定できます。管理者が登録する前に管理対象のネームスペースを作成してください。

MQTT クライアント ID は引き続き `{org_id}/{unit_id}/{agent_id}` に一致する必要があります。ネームスペースの設定で ID の先頭にテナント名を付加すると、レジストリでの識別子の検証に失敗する場合があります。ネームスペースの自動書き換えと A2A プロファイルを併用する前に、実際のクライアント ID とマウント後のトピックを確認してください。[ネームスペース設定](../../../guides/multi-tenancy/namespace-global-settings.md)を確認し、実際のポリシーで登録、検出、分離を検証してください。

<span id="example-workflow-factory-alert-response"></span><span id="例-工場アラート対応のワークフロー"></span>

## 例：工場で発生したアラートの原因を診断する

監視エージェントと修理エージェントがそれぞれカードを登録します。監視エージェントは `factory-a` で修理エージェントを検出し、一意の応答トピックをサブスクライブして、新しいタスク ID でモーター `line-7` の異常振動アラートを送信します。修理エージェントは、タスク識別子とトランスポートの相関データをそのまま含めて進捗状況を返し、最後にベアリングの摩耗という診断結果を返します。監視エージェントは、一致する終了応答を受け取って初めて完了を記録します。MQTT 接続や保持済みのカードだけでは完了を判断できません。

```mermaid
sequenceDiagram
    participant M as Monitor Agent
    participant E as EMQX Broker
    participant R as Repair Agent

    M->>E: Publish Agent Card (retained)
    R->>E: Publish Agent Card (retained)
    M->>E: Subscribe to $a2a/v1/discovery/com.example/factory-a/+
    E-->>M: Deliver Repair Agent's card (a2a-status=online)
    M->>E: Subscribe to reply topic
    M->>E: Publish task request (Response Topic + Correlation Data + Task.id)
    E->>R: Forward request
    R-->>E: Stream: "Analyzing vibration signature..."
    E-->>M: Forward update
    R-->>E: Stream: "completed — Bearing wear detected"
    E-->>M: Forward final update
```

[A2A エージェントの登録と管理](./manage-agents.md)に進みます。
