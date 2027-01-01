---
title: エージェントの管理
---

<span id="manage-agents"></span><span id="エージェントの管理"></span>

# A2A エージェントの登録と管理

エージェントカードを登録し、別の MQTT クライアントから検出して、EMQX がエージェントの接続状態を報告することを確認します。このガイドでは **EMQX Enterprise 6.3.4** で検出と管理をテストします。エージェントによるタスクの実行は対象外です。

<span id="prerequisites"></span>

<span id="before-you-begin"></span>

## 前提条件

A2A レジストリは EMQX 6.2.0 以降で使用できます。

- 管理者権限のあるプライベートな EMQX 環境と MQTT 5 クライアントを使用します。例では自身のブローカーが `127.0.0.1:1883` で動作していることを前提とします。リモート環境の場合はアドレスを置き換え、その環境の TLS と認証の設定を使用してください。
- [リテインドメッセージ](../../../get-started/messaging/mqtt-retained-message.md)を有効にしておきます。レジストリは保持されたエージェントカードを保存し、一覧表示します。
- エージェントには自身の検出トピックへのアクセス権限を、監視用クライアントにはサブスクライブ権限を付与します。エージェントの MQTT クライアント ID を認証済みの ID に紐付けます。
- [マウントポイントとネームスペースによる上書き](./architecture.md#mountpoints-and-namespaces)を確認します。マウント後のトピックをレジストリが認識しない場合、パブリッシュが成功しても登録を確認したことにはなりません。
- 同じクライアント ID のクライアントを 2 つ起動しないでください。新しい接続が既存の接続を引き継ぐ場合があります。

<span id="enable-the-a2a-registry"></span><span id="a2aレジストリの有効化"></span>

<span id="via-the-dashboard"></span><span id="ダッシュボードから"></span>

## レジストリを有効にする

EMQX ダッシュボードで **A2A Registry** → **Settings** に移動します。**Enable A2A Registry** をオンにし、**Validate Schema** を有効にしたまま変更を保存します。

<span id="via-configuration-file"></span><span id="設定ファイルから"></span>

設定ファイルなどで管理する環境では、適切な[設定元](../../../guides/configuration/configuration.md)に以下を追加します。設定の優先順位と再起動の要件に従ってください。

```hocon
a2a_registry {
  enable = true
  validate_schema = true
}
```

| 設定 | 6.3.4 のデフォルト値 | 説明 |
| --- | --- | --- |
| `enable` | `false` | レジストリのフックと管理操作を有効にします。 |
| `validate_schema` | `true` | 同梱のエージェントカード用 JSON スキーマでカードのペイロードを検証します。無効にした場合でも、ペイロードは JSON オブジェクトである必要があります。 |

6.3.4 のレジストリの設定項目は以上です。トランスポート、ペイロードの制限、アクセス制御は、それぞれに対応する EMQX の機能で設定します。登録レートの制限や JWKS の取得など、サポートされていない項目をレジストリの設定に追加しないでください。

<span id="prepare-an-agent-card"></span>

## エージェントカードを準備する

パブリッシュに使用するクライアントが動作するコンピューターに、以下の内容を `agent-card.json` として保存します。例ではローカルのテスト用エンドポイントを指定しています。インターフェースのアドレスは、使用する環境のエージェントの実際のトランスポートエンドポイントに置き換えてください。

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

カードはエージェントを記述するものであり、エージェント自体を実装するものではありません。機能やセキュリティメタデータを追加する際は、[エージェントカードの仕様](./architecture.md#agent-card-contract)を参照してください。

以下の 3 つの方法から 1 つを選んでカードを登録します。スクリーンショットは操作箇所を示しています。ID と JSON 全文はこのガイドの例を使用してください。

<span id="register-an-agent"></span><span id="エージェントの登録"></span>

<span id="via-mqttx"></span><span id="mqttxから"></span>

## MQTT で登録する

オンライン状態の確認中もエージェントの接続を維持するため、[MQTTX Desktop](https://mqttx.app/downloads) を使用します。

1. MQTT 5 を使用し、`a2a-observer-001` などの他と重複しないクライアント ID で監視用の接続を作成します。
2. 監視用クライアントで `$a2a/v1/discovery/com.example/factory-a/+` を QoS 1 でサブスクライブします。
3. MQTT 5 を使用し、クライアント ID `com.example/factory-a/iot-ops-agent-001` でエージェントの接続を作成します。

   <img src="./assets/register_agent_mqttx_connection.png" alt="MQTTX の接続設定" width="1370" height="904" style="max-width: 100%; height: auto;" />

4. **QoS** に `1` を指定し、**Retain** を有効にして、`agent-card.json` の内容全体をペイロードとして `$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001` にパブリッシュします。

   <img src="./assets/register_agent_mqttx_send.png" alt="MQTTX のパブリッシュ設定" width="1462" height="1284" style="max-width: 100%; height: auto;" />

5. 監視用クライアントが同じカードを受信し、**A2A Registry** にエージェントが表示されることを確認します。接続中に配信される検出メッセージには `a2a-status=online` と `a2a-status-source=emqx` が含まれます。

識別子の各セグメントに使用できるのは英数字、ピリオド、アンダースコア、ハイフンのみです。EMQX はパブリッシャーのクライアント ID が検出トピックの組織 ID、ユニット ID、エージェント ID と一致するか確認します。

### MQTTX CLI で一度だけ登録する

ブローカーに接続できるコンピューターで [MQTTX CLI](https://mqttx.app/cli) を実行します。同じクライアント ID を使用している場合は、先に MQTTX Desktop でエージェントの接続を切断します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'com.example/factory-a/iot-ops-agent-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001' \
  -m "$(cat agent-card.json)" -q 1 -r
```

一度だけパブリッシュするクライアントは、送信後に切断できます。保持されたカードは登録されたままですが、レジストリには **offline** と表示される場合があります。レジストリからカードを読み出して登録の成否を確認してください。

::: warning 保存と配信を確認してください
6.3.4 では、パブリッシャーがエラーを示さない理由コードの PUBACK を受信しても、カードが無効な場合、パブリッシャーのクライアント ID が一致しない場合、または Retain が無効な場合にレジストリが登録を拒否することがあります。レジストリとサブスクライバーの両方で目的のカードを確認してください。更新が拒否されても以前の有効なカードが残る場合があるため、更新時は内容を比較してください。
:::

<span id="via-the-dashboard-1"></span><span id="ダッシュボードから-1"></span>

## ダッシュボードから登録する

1. ダッシュボードで現在のネームスペースを確認します。未選択の場合、EMQX はグローバルネームスペースにエージェントを登録します。**A2A Registry** に移動し、**Register Agent** をクリックします。
2. **Organization ID** に `com.example`、**Unit ID** に `factory-a`、**Agent ID** に `iot-ops-agent-001` を設定します。
3. **Agent Card JSON** にカードの全文を貼り付けます。**Help** をクリックすると必須項目と例を確認できます。
4. **Register Agent** をクリックします。

管理者による登録ではカードが保存されるだけで、エージェントは起動しません。対応する MQTT 接続が確立されるまではオフラインと表示されるのが正常です。

<span id="via-the-cli"></span><span id="cliから"></span>

## ノードの CLI から登録する

EMQX 6.3.4 以降では、A2A レジストリが無効な場合、`emqx ctl a2a_registry` コマンドは `A2A Registry is not enabled` を含む JSON 形式のエラーメッセージを出力し、ゼロ以外の終了コードを返します。

EMQX ノードに `agent-card.json` を配置し、EMQX サービスの実行ユーザーが読み取れるようにします。EMQX のインストール環境で次のコマンドを実行します。

```bash
emqx ctl a2a_registry register \
  com.example factory-a iot-ops-agent-001 /path/to/agent-card.json
```

3 つの識別子をコマンド引数として渡します。ファイルには上記のエージェントカードを保存します。Docker の場合はファイルをコンテナにコピーし、コンテナ内のファイルパスを指定してコンテナ内でコマンドを実行します。

<span id="view-registered-agents"></span><span id="登録済みエージェントの表示"></span>

## エージェントの表示と検出

<span id="via-the-dashboard-2"></span><span id="ダッシュボードから-2"></span>

### ダッシュボードでカードを表示する

**A2A Registry** で **Organization ID**、**Unit ID**、**Agent ID** を使ってエージェントを絞り込みます。いずれのフィルターも完全一致が必要です。一覧にはエージェントの名前、バージョン、ネームスペース、説明、接続状態も表示されます。

エージェントの行で **Edit** をクリックすると、**Agent Card JSON** の内容を表示またはコピーできます。変更せずに一覧に戻るには **Cancel** をクリックします。変更する場合はカードを編集し、**Save** をクリックします。

<img src="./assets/view_agent_via_dashboard.png" alt="登録済みのエージェント一覧" width="1585" height="419" style="max-width: 100%; height: auto;" />

<span id="via-the-cli-1"></span><span id="cliから-1"></span>

### EMQX ノードでカードを照会する

```bash
emqx ctl a2a_registry list
emqx ctl a2a_registry list --org-id com.example --status online
emqx ctl a2a_registry get com.example factory-a iot-ops-agent-001
emqx ctl a2a_registry stats
```

`get` コマンドはカードのレコードを返します。一致するカードがない場合は `null` を返します。`stats` コマンドは、オフラインのエージェントも含め、指定したネームスペースに登録されたカードを集計します。

デフォルトでは、これらのコマンドはグローバルネームスペースを照会します。`tenantA` などの管理対象ネームスペースを照会するには `--namespace` を指定します。

```bash
emqx ctl a2a_registry list --namespace tenantA --org-id com.example
emqx ctl a2a_registry get --namespace tenantA com.example factory-a iot-ops-agent-001
emqx ctl a2a_registry stats --namespace tenantA
```

<span id="discover-agents-via-mqtt"></span><span id="mqtt経由でのエージェント検出"></span>

### MQTT でエージェントを検出する

必要な範囲を満たす最も限定的なフィルターを選択します。

| 範囲 | トピックフィルター |
| --- | --- |
| 組織 | `$a2a/v1/discovery/com.example/+/+` |
| ユニット | `$a2a/v1/discovery/com.example/factory-a/+` |
| 単一のエージェント | `$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001` |

クライアント側のコンピューターでサブスクライバーを起動します。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'a2a-observer-cli-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/+' -v
```

通常、サブスクライブすると、条件に一致する保持済みのカードが届きます。EMQX 6.3.4 以降では、リテインドメッセージの配信キューが満杯になると、ワイルドカードサブスクリプションではカードが一部しか届かないか、まったく届かないことがあります。EMQX のログで `retained_read_dropped` 警告を確認するか、`emqx ctl a2a_registry list` を実行して登録済みのエージェントを確認してください。

`-v` はペイロードとともにトピックを表示します。ライブネスを確認するには、MQTT 5 のプロパティを表示できるクライアントでプロパティを確認してください。カードをヘルスチェックに使用する前に、[接続のライブネスに関する制約](./architecture.md#connection-liveness)を確認してください。

<span id="via-the-dashboard-3"></span><span id="ダッシュボードから-3"></span>

<span id="via-mqtt"></span><span id="mqttから"></span>

<span id="via-the-cli-2"></span><span id="cliから-2"></span>

<span id="remove-an-agent"></span><span id="エージェントの削除"></span>

## エージェントを削除する

カードを削除すると検出情報が消去されます。エージェントの切断や再登録の防止は行われません。削除した状態を維持するには、先にエージェントの登録ループを停止してください。

| インターフェース | 操作 |
| --- | --- |
| ダッシュボード | エージェントの行で **Delete** をクリックします。確認ダイアログでネームスペース、組織 ID、ユニット ID、エージェント ID、カードの内容を確認し、**Delete** をクリックします。 |
| MQTT | 対象のエージェントと同じクライアント ID で、Retain を有効にし、QoS 1 で空のペイロードをその検出トピックにパブリッシュします。 |
| ノードの CLI | `emqx ctl a2a_registry delete com.example factory-a iot-ops-agent-001` を実行します。特定のネームスペースのカードの場合は、識別子の前に `--namespace tenantA` を追加します。 |

MQTT で削除を一度だけ実行するには、先に同じ ID の既存クライアントを切断します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'com.example/factory-a/iot-ops-agent-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001' \
  -m '' -q 1 -r
```

CLI の `get` が `null` を返し、検出トピックを新たにサブスクライブしても対象エージェントの保持済みカードが届かないことを確認します。終了後はテスト用クライアントを閉じ、ローカルのカードファイルを削除します。

## カードが見つからない場合や古い場合のトラブルシューティング

| 症状 | 確認事項 |
| --- | --- |
| レジストリでリテインドメッセージが無効と報告される | サポートされている設定方法でリテインドメッセージを有効にし、再試行します。 |
| パブリッシャーが PUBACK を受信しても新しいカードが表示されない | レジストリの有効化、カードのスキーマ、Retain フラグ、パブリッシャーのクライアント ID の完全一致、トピックとマウントポイントを確認します。ログでレジストリの検証に関する警告を確認します。 |
| 更新後も古いカードが残る | ペイロード全体を比較し、更新が拒否されたか確認します。 |
| 登録済みのカードがオフラインになる | 保存されたクライアント ID で接続中か確認します。CLI やダッシュボードで登録しただけでは接続されません。 |
| 既存のサブスクライバーに状態の変化が通知されない | 接続状態は配信時に付加されます。変化を能動的に検出するには、カードの再パブリッシュ、Will、またはリクエストと応答によるヘルスチェックを使用します。 |
| 削除したカードが再び表示される | カードを再パブリッシュするエージェントプロセスを停止するか、設定を変更します。 |

[A2A のリクエスト、応答、タスクの状態](./architecture.md#request-reply-and-task-state)に進みます。
