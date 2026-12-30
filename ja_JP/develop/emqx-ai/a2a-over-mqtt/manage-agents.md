---
title: エージェントの管理
---

<span id="manage-agents"></span>

# A2Aエージェントの登録と管理

エージェントカードを登録し、別のMQTTクライアントから検出し、EMQXがエージェントの接続状態を報告することを確認します。本ガイドではEMQX Enterprise 6.3.4を使用し、検出と管理をテストします。エージェントのタスク実行は対象外です。

<span id="before-you-begin"></span>

## 前提条件

A2AレジストリはEMQX 6.2.0以降で利用可能です。

- 管理者権限を持つプライベートなEMQXデプロイメントとMQTT 5クライアントを使用してください。例では`127.0.0.1:1883`の自分のブローカーを想定しています。リモートデプロイメントの場合はアドレスを置き換え、TLSおよび認証設定を適用してください。
- [保持メッセージ](../../../get-started/messaging/mqtt-retained-message.md)を有効にしておいてください。レジストリは保持されたエージェントカードを保存・一覧表示します。
- エージェントに検出トピックへのアクセス権を付与し、オブザーバーにサブスクライブ権限を付与してください。エージェントのMQTTクライアントIDを認証済みIDにバインドしてください。
- [マウントポイントとネームスペースのオーバーライド](./architecture.md#mountpoints-and-namespaces)を確認してください。未認識のマウントされたトピックへのパブリッシュが成功しても登録が証明されるわけではありません。
- 同じクライアントIDで2つのクライアントを実行しないでください。新しい接続が既存の接続を乗っ取る可能性があります。

<span id="enable-the-a2a-registry"></span>

<span id="via-the-dashboard"></span>

## レジストリの有効化

EMQXダッシュボードで、**A2A Registry** -> **Settings** に移動します。**Enable A2A Registry** をオンにし、**Validate Schema** は有効のままにして変更を保存してください。

<span id="via-configuration-file"></span>

設定管理されたデプロイメントの場合は、適切な[設定ソース](../../../guides/configuration/configuration.md)に以下を追加し、優先順位と再起動要件に従ってください。

```hocon
a2a_registry {
  enable = true
  validate_schema = true
}
```

| 設定項目 | デフォルト | 意味 |
| --- | --- | --- |
| `enable` | `false` | レジストリのフックと管理操作を有効にします。 |
| `validate_schema` | `true` | バンドルされたエージェントカードJSONスキーマに対してペイロードを検証します。無効にしてもペイロードはJSONオブジェクトである必要があります。 |

これらはレジストリの設定フィールドです。トランスポート、ペイロード制限、アクセス制御はそれぞれのEMQX機能で設定してください。登録レート制限やJWKS取得のためにサポートされていないレジストリフィールドを追加しないでください。

## エージェントカードの準備

パブリッシュクライアントが動作するコンピューターに以下を`agent-card.json`として保存してください。例ではローカルのテストエンドポイントを広告しています。実際のデプロイメントのエージェントトランスポートエンドポイントにインターフェースアドレスを置き換えてください。

```json
{
  "name": "IoT Operations Agent",
  "description": "Inspects factory alerts.",
  "supportedInterfaces": [
    {
      "url": "mqtt://127.0.0.1:1883",
      "protocolBinding": "MQTT",
      "protocolVersion": "1.0"
    }
  ],
  "version": "1.0.0",
  "capabilities": {"streaming": true},
  "defaultInputModes": ["text/plain"],
  "defaultOutputModes": ["text/plain"],
  "skills": [
    {
      "id": "inspect",
      "name": "Inspect alert",
      "description": "Inspects a factory alert.",
      "tags": ["diagnostics"]
    }
  ]
}
```

このカードはエージェントを記述するものであり、実装を作成するものではありません。機能やセキュリティメタデータを追加する際は[エージェントカードリファレンス](./architecture.md#agent-card-contract)を参照してください。

このカードの登録には以下の3つの方法のいずれかを選択してください。スクリーンショットは操作画面を示しています。IDと完全なJSONは本ガイドのものを使用してください。

<span id="register-an-agent"></span>

<span id="via-mqttx"></span>

## MQTTで登録する

[MQTTX Desktop](https://mqttx.app/downloads)を使用し、エージェント接続を開いたままオンライン状態を確認します。

1. MQTT 5でオブザーバー接続を作成し、`a2a-observer-001`などの異なるクライアントIDを使用します。
2. オブザーバーをQoS 1で`$a2a/v1/discovery/com.example/factory-a/+`にサブスクライブします。
3. クライアントID `com.example/factory-a/iot-ops-agent-001` でMQTT 5のエージェント接続を作成します。

   <img src="./assets/register_agent_mqttx_connection.png" alt="MQTTX接続設定" width="1370" height="904" style="max-width: 100%; height: auto;" />

4. 完全な`agent-card.json`ペイロードをQoS 1、Retain有効で`$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001`にパブリッシュします。

   <img src="./assets/register_agent_mqttx_send.png" alt="MQTTXパブリッシュ設定" width="1462" height="1284" style="max-width: 100%; height: auto;" />

5. オブザーバーが同じカードを受信し、**A2A Registry**にエージェントが一覧表示されることを確認します。接続が開いている間、配信された検出メッセージには`a2a-status=online`と`a2a-status-source=emqx`が含まれます。

各IDセグメントは英数字、ピリオド、アンダースコア、ハイフンのみを使用してください。EMQXはパブリッシュするクライアントIDが検出トピックの組織、ユニット、エージェントIDと一致することを検証します。

### MQTTX CLIによるワンショット登録

ブローカーに接続可能なコンピューターで[MQTTX CLI](https://mqttx.app/cli)を実行します。同じクライアントIDを使うDesktopのエージェント接続は先に停止してください。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'com.example/factory-a/iot-ops-agent-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001' \
  -m "$(cat agent-card.json)" -q 1 -r
```

ワンショットパブリッシャーはパブリッシュ後に切断できます。保持されたカードは登録されたままですが、レジストリはその後**offline**として表示することがあります。成功の指標としてレジストリのカード読み戻しを利用してください。

::: warning ストレージと配信の検証
無効なカード、パブリッシュクライアントIDの不一致、保持されていないカードは、パブリッシャーがエラーのないPUBACKを受け取ってもレジストリでブロックされることがあります。レジストリとサブスクライバーで期待されるカードを確認してください。カード更新時は内容を比較し、拒否された更新後に以前の有効なカードが残ることがあります。
:::

<span id="via-the-dashboard-1"></span>

## ダッシュボードから登録する

1. ダッシュボードで現在のネームスペースを確認します。ネームスペースが選択されていない場合、EMQXはグローバルネームスペースにエージェントを登録します。**A2A Registry**に移動し、**Register Agent**をクリックします。
2. **Organization ID**に`com.example`、**Unit ID**に`factory-a`、**Agent ID**に`iot-ops-agent-001`を設定します。
3. 完全なカードを**Agent Card JSON**に貼り付けます。**Help**をクリックすると必須フィールドと例を確認できます。
4. **Register Agent**をクリックします。

管理者による登録はカードを保存しますが、エージェントは起動しません。対応するMQTT接続が存在するまではオフライン状態が想定されます。

<span id="via-the-cli"></span>

## ノードCLIで登録する

`agent-card.json`をEMQXノード上に配置し、EMQXサービスユーザーが読み取れるようにします。EMQXインストール環境で以下を実行します。

```bash
emqx ctl a2a_registry register \
  com.example factory-a iot-ops-agent-001 /path/to/agent-card.json
```

3つの識別子をコマンド引数として渡します。ファイルには上記のエージェントカードが含まれています。Docker環境ではファイルをコンテナ内にコピーし、コンテナ内のファイルパスを使ってコマンドを実行してください。

<span id="view-registered-agents"></span>

## エージェントの表示と検出

<span id="via-the-dashboard-2"></span>

### ダッシュボードでカードを表示する

**A2A Registry**で**Organization ID**、**Unit ID**、**Agent ID**でエージェントをフィルターできます。3つすべてのフィルターは完全一致が必要です。リストにはエージェントの名前、バージョン、ネームスペース、説明、接続状態も表示されます。

エージェントの行の**Edit**をクリックすると**Agent Card JSON**の内容を表示またはコピーできます。変更せずに戻る場合は**Cancel**をクリックし、カードを編集した場合は**Save**をクリックします。

<img src="./assets/view_agent_via_dashboard.png" alt="登録済みエージェント" width="1585" height="419" style="max-width: 100%; height: auto;" />

<span id="via-the-cli-1"></span>

### EMQXノードでカードを照会する

```bash
emqx ctl a2a_registry list
emqx ctl a2a_registry list --org-id com.example --status online
emqx ctl a2a_registry get com.example factory-a iot-ops-agent-001
emqx ctl a2a_registry stats
```

`get`コマンドはカードレコードを返し、一致するカードがなければ`null`を返します。`stats`コマンドは指定ネームスペース内の登録カード数をカウントし、オフラインエージェントのカードも含みます。

これらのコマンドはデフォルトでグローバルネームスペースを照会します。`tenantA`などの管理ネームスペースを照会するには`--namespace`を指定してください。

```bash
emqx ctl a2a_registry list --namespace tenantA --org-id com.example
emqx ctl a2a_registry get --namespace tenantA com.example factory-a iot-ops-agent-001
emqx ctl a2a_registry stats --namespace tenantA
```

<span id="discover-agents-via-mqtt"></span>

### MQTTでエージェントを検出する

必要な範囲で最も狭いフィルターを選択してください。

| 範囲 | トピックフィルター |
| --- | --- |
| 組織 | `$a2a/v1/discovery/com.example/+/+` |
| ユニット | `$a2a/v1/discovery/com.example/factory-a/+` |
| 単一エージェント | `$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001` |

クライアントコンピューターでサブスクライバーを実行します。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'a2a-observer-cli-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/+' -v
```

既存の保持カードはサブスクライブ後に届きます。`-v`はトピックとペイロードを表示します。MQTT 5プロパティを表示できるクライアントでレイテンシを確認し、カードをヘルスチェックとして扱う前に[レイテンシ境界](./architecture.md#connection-liveness)を参照してください。

<span id="via-the-dashboard-3"></span>

<span id="via-mqtt"></span>

<span id="via-the-cli-2"></span>

## エージェントの削除

カードを削除すると検出状態が削除されます。エージェントの切断や再登録の防止は行いません。削除を持続させる場合は登録ループを停止してください。

| インターフェース | 操作 |
| --- | --- |
| ダッシュボード | エージェントの行の**Delete**をクリックします。確認ダイアログでネームスペース、組織ID、ユニットID、エージェントID、カード内容を確認し、**Delete**をクリックします。 |
| MQTT | 対応するエージェントのクライアントIDから、空ペイロードを保持有効かつQoS 1で検出トピックにパブリッシュします。 |
| ノードCLI | `emqx ctl a2a_registry delete com.example factory-a iot-ops-agent-001`を実行します。ネームスペース固有のカードの場合は識別子の前に`--namespace tenantA`を追加してください。 |

ワンショットMQTT削除の場合は、同じIDの既存クライアントを先に切断してください。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'com.example/factory-a/iot-ops-agent-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001' \
  -m '' -q 1 -r
```

CLIの`get`が`null`を返し、新規の検出サブスクリプションで保持カードが届かないことを確認してください。テストクライアントを閉じ、ローカルのカードファイルを削除して終了します。

## カードが見つからない・古い場合の診断

| 症状 | 確認事項 |
| --- | --- |
| レジストリが保持メッセージが無効と報告する。 | 対応する設定で保持メッセージを有効にし、再試行してください。 |
| パブリッシャーはPUBACKを受け取るが新しいカードがない。 | レジストリの有効化、カードスキーマ、Retainフラグ、正確なパブリッシュクライアントIDとトピック／マウントポイントを確認してください。レジストリの検証警告ログも調査してください。 |
| 更新後も古いカードが残る。 | ペイロード全体を比較し、更新が拒否されたか確認してください。 |
| 登録済みカードがオフライン。 | 保存されたクライアントIDでアクティブな接続があるか確認してください。CLI／ダッシュボードの登録だけでは接続は開始されません。 |
| 既存のサブスクライバーが状態変化を受け取らない。 | 接続状態は配信時に注釈されます。カードの再パブリッシュ／ウィル動作やリクエスト／リプライのヘルスチェックで積極的検出を行ってください。 |
| 削除したカードが再出現する。 | カードを再パブリッシュするエージェントプロセスを停止または再設定してください。 |

続けて[A2Aのリクエスト／リプライとタスク状態](./architecture.md#request-reply-and-task-state)をご覧ください。
