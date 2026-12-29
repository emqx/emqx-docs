---
description: "EMQX のコネクターと Sink を使用して MQTT メッセージを別のブローカーに転送し、リモートのサブスクライバーで配信を確認します。"
---

# MQTT メッセージを別の MQTT ブローカーに送信する

ローカルの `t/#` のメッセージに `pub/` トピックプレフィックスを付けて 2 台目のブローカーにパブリッシュします。2 台目のブローカーに接続したクライアントで配信を確認します。

**検証済みの環境:** macOS ARM64 ホスト上の Docker で動作する 2 台の EMQX Enterprise 6.3.1 ブローカーと MQTTX CLI 1.13.0。コネクター、Sink、ルールは Dashboard で作成しました。異なる 2 件のメッセージが QoS 1 で 2 台目のブローカー上のサブスクライバーに届きました。

[Redis にメッセージをキャッシュする](data-bridge-redis.md)から続けるか、以下のセットアップから始めてください。

<a id="before-you-begin"></a>

## 前提条件

- Docker を起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) をインストールします。
- 共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用します。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。
- コネクターとルールを作成できるアカウントでローカルの [Dashboard](http://127.0.0.1:18083) を開きます。

共有 Docker ネットワーク上で 2 台目のブローカーを起動します。手元のコンピューターで以下を実行します。

```bash
docker run -d --name docs-di-remote --network emqx-integration-network --network-alias mqtt-remote --hostname docs-remote.emqx.local -e EMQX_NODE_NAME=emqx@docs-remote.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1884:1883 emqx/emqx-enterprise:6.3.1
docker exec docs-di-remote emqx ctl status
```

**is started** が表示されるまで待ちます。受信チュートリアル用に `docs-di-remote` をすでに作成している場合は、作成コマンドを再実行せずに再利用してください。

| 接続 | アドレス |
| --- | --- |
| MQTT クライアント -> ローカル EMQX | `127.0.0.1:1883` |
| MQTT クライアント -> 2 台目のブローカー | `127.0.0.1:1884` |
| ローカル EMQX コネクター -> 2 台目のブローカー | `mqtt-remote:1883` |

この一時的なテスト環境では、両方のブローカーが匿名の MQTT 接続を受け入れます。2 台目のブローカーの Dashboard ポートは公開されません。独自のリモートサービスを使用する場合は、アクセス可能な TCP/TLS リスナーとテストトピックへのアクセスを認可された認証情報を指定します。このコネクターは WebSocket や QUIC を使用しません。

双方向の転送経路を分離します。ローカルの `t/#` はリモートの `pub/t/#` に送信され、リモートの `f/#` はローカルの `sub/f/#` として再パブリッシュされます。どちらの出力も反対方向の入力にマッチしないため、チュートリアルの 2 つのルール間で転送ループが発生することを防ぎます。

<a id="create-the-shared-connector"></a>

## 共有コネクターを作成する

受信チュートリアルで作成した `my-mqtt-bridge` がすでに存在し、この 2 台目のブローカーを指している場合は、そのコネクターを再利用し、[送信用ルールの作成](#create-the-sending-rule)に進んでください。

1. **Integration -> Connectors -> Create** を開き、**MQTT Broker** を選択して **Next** を選択します。コネクター一覧が空の場合は **MQTT Broker** カードを直接選択します。次のように設定します。

   | フィールド | 値 |
   | --- | --- |
   | Connector Name | `my-mqtt-bridge` |
   | Server Host | `mqtt-remote:1883` |
   | MQTT Version | `v5 (5.0)` |
   | Username / Password | このテスト環境では空欄のままにする |
   | Enable TLS | このテスト環境では無効 |
   | Clean start | 有効。デフォルトのままにする |
   | Advanced Settings -> Connection Pool Size | `1`。デフォルトの `8` を置き換える |

   クライアント ID のプレフィックスと静的クライアント ID は未設定のままにします。リモートの TLS リスナーを使用する場合は、明示的に TLS を有効にして証明書を設定してください。アドレスのプレフィックスを指定するだけでは TLS は有効になりません。

2. **Test Connectivity** を選択し、成功したことを確認してから **Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、コネクターが接続済みであることを確認します。固定クライアント ID が必要なリモートプラットフォームの場合は、[ノードごとの静的クライアント ID](data-bridge-mqtt-reference.md#configure-static-client-ids)を設定します。このコネクターは送信用の Sink と受信用の Source で共有できます。

<a id="create-the-sending-rule"></a>

## 送信用ルールを作成する

1. **Integration -> Rules -> Create** を開きます。**ID** を `mqtt-to-remote` に設定し、SQL を以下に置き換えます。

   ```sql
   SELECT * FROM "t/#"
   ```

2. **Add Action** を選択します。**Type of Action** を **MQTT Broker** に設定し、**Action** は **Create Action** のままにします。次のように設定します。

   | フィールド | 値 |
   | --- | --- |
   | Name | `mqtt-send` |
   | Connectors | `my-mqtt-bridge` |
   | Topic | `pub/${topic}` |
   | QoS | `1` |
   | Retain | `false` |
   | Payload | `${payload}` |

3. アクションフォームで **Create** を選択します。**Action Outputs** に `mqtt-send` が表示されることを確認し、ルールのメインページで **Save** を選択します。この設定によって `t/1` が `pub/t/1` にマッピングされます。受信した QoS や Retain フラグを維持する場合は、その動作が意図したものであり、リモートブローカーが対応している場合に限り `${qos}` と `${flags.retain}` を使用してください。

<a id="verify-delivery-at-the-remote-broker"></a>

## リモートブローカーで配信を確認する

まず手元のコンピューターのターミナルで **2 台目のブローカー**のトピックをサブスクライブし、サブスクライバーを実行したままにします。

```bash
mqttx sub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-sub -t 'pub/t/1' -q 1
```

サブスクリプションが成功してから、別のターミナルで **ローカル** EMQX リスナーにパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-001","temperature":25.6}'
```

サブスクライバーが `pub/t/1` で `mqtt-out-001` と `25.6` を受信することを確認します。2 件目のメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-002","temperature":25.6}'
```

`mqtt-out-002` が同じトピックに届くことを確認します。テストを繰り返す場合は新しいテスト ID を使用してください。コネクターの接続済み状態とルールのカウンターは中間段階の確認です。リモートのサブスクライバーで一致するペイロードを受信することによって、この経路を通じた配信を確認できます。

何も届かない場合は、ルールが有効であり、その SQL が `t/1` にマッチし、Sink が `${payload}` を使用していることを確認します。サブスクライバーの接続先がローカルブローカーのポート `1883` ではなく、ポート `1884` であることも確認してください。別のリモートサービスを使用する場合は、パブリッシュおよびサブスクライブの認可と TLS 設定も確認します。

<a id="clean-up"></a>

## クリーンアップ

Ctrl+C でサブスクライバーを停止します。[リモート MQTT メッセージを受信する](data-bridge-mqtt-receive.md)に進む場合は、両方のブローカーと `my-mqtt-bridge` を保持します。送信用ルールのトピックフィルターでは受信チュートリアルのローカル出力が対象外となるため、送信用ルールは有効のままでも構いません。

この方向のテストが終了したら、`mqtt-to-remote`、次に `mqtt-send` を削除します。`my-mqtt-bridge` は、Source や他のアクションが使用していない場合にのみ削除します。この例では Retain に `false` を使用しているため、意図的に保持されたテストデータは作成されません。

どちらのチュートリアルでも 2 台目のブローカーが不要になったら削除します。以下のコマンドはそのテストデータを削除します。

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

別のデータ統合を続ける場合は `emqx-integration` と `emqx-integration-network` を保持します。それ以外の場合は、すべての転送先コンテナを削除してから[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。

次のステップ：[リモート MQTT メッセージを受信する](data-bridge-mqtt-receive.md)、[別のデータ統合を選択する](data-bridges.md)、または [MQTT ブリッジの設定](data-bridge-mqtt-reference.md)を参照してください。
