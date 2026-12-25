---
description: "EMQXコネクターとシンクを使ってMQTTメッセージを別のブローカーに転送し、リモートサブスクライバーで配信を検証します。"
---

# MQTTメッセージを別のMQTTブローカーに送信する

ローカルの `t/#` メッセージを、トピックプレフィックス `pub/` を付けて2台目のブローカーにパブリッシュします。2台目のブローカーに接続されたクライアントで配信を確認します。

**動作確認環境:** Docker上のEMQX Enterprise 6.3.1を2台と、macOS ARM64ホスト上のMQTTX CLI 1.13.0。コネクター、シンク、ルールはダッシュボードで作成しました。QoS 1で2つの異なるメッセージが2台目のブローカーのサブスクライバーに届きました。

[Cache messages in Redis](data-bridge-redis.md) から続行するか、以下のセットアップから始めてください。

## はじめに

- Dockerを起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)をインストールしてください。
- 共有Dockerネットワーク `emqx-integration-network` が既に存在し、EMQXコンテナ `emqx-integration` が起動している場合は、この共有テスト環境を再利用してください。そうでなければ、HTTPチュートリアルの[共有テスト環境セットアップ](data-bridge-webhook.md#before-you-begin)に従い、その後ここに戻ってください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。
- ローカルの[ダッシュボード](http://127.0.0.1:18083)を開き、コネクターとルールを作成できるアカウントでログインしてください。

共有Dockerネットワーク上に2台目のブローカーを起動します。以下を実行してください。

```bash
docker run -d --name docs-di-remote --network emqx-integration-network --network-alias mqtt-remote --hostname docs-remote.emqx.local -e EMQX_NODE_NAME=emqx@docs-remote.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1884:1883 emqx/emqx-enterprise:6.3.1
docker exec docs-di-remote emqx ctl status
```

**is started** が表示されるまで待ちます。受信チュートリアル用に既に `docs-di-remote` を作成済みの場合は、再作成せずそのまま使用してください。

| 接続先 | アドレス |
| --- | --- |
| MQTTクライアント -> ローカルEMQX | `127.0.0.1:1883` |
| MQTTクライアント -> 2台目ブローカー | `127.0.0.1:1884` |
| ローカルEMQXコネクター -> 2台目ブローカー | `mqtt-remote:1883` |

この使い捨てテスト環境では両ブローカーとも匿名MQTT接続を受け入れます。2台目ブローカーはダッシュボードの公開ポートを持ちません。実際のリモートサービスでは、到達可能なTCP/TLSリスナーとテストトピックに対する認可済みの認証情報を使用してください。このコネクターはWebSocketやQUICを使用しません。

送信方向と受信方向は分離しています。ローカルの `t/#` はリモートの `pub/t/#` に送信され、リモートの `f/#` はローカルの `sub/f/#` として再パブリッシュされます。どちらの出力も反対方向の入力と一致しないため、2つのチュートリアルルール間でループが発生しません。

## 共有コネクターの作成

受信チュートリアルで作成済みの `my-mqtt-bridge` がこの2台目ブローカーを指している場合は再利用し、[送信ルールの作成](#create-the-sending-rule)に進んでください。

1. **Integration -> Connectors -> Create** を開き、**MQTT Broker** を選択して **Next** をクリックします。空のコネクターリストの場合は、直接 **MQTT Broker** カードを選択してください。以下を設定します。

   | 項目 | 値 |
   | --- | --- |
   | Connector Name | `my-mqtt-bridge` |
   | Server Host | `mqtt-remote:1883` |
   | MQTT Version | `v5 (5.0)` |
   | Username / Password | このテスト環境では空欄のまま |
   | Enable TLS | このテスト環境ではオフ |
   | Clean start | オン（デフォルトのまま） |
   | Advanced Settings -> Connection Pool Size | `1`（デフォルトの `8` から変更） |

   クライアントIDプレフィックスや静的クライアントIDは設定しません。リモートTLSリスナーの場合はTLSを有効にし、証明書設定を行ってください。アドレスプレフィックスだけではTLSは有効になりません。

2. **Test Connectivity** を選択し成功を確認したら、**Create** をクリックします。作成成功ダイアログで **Back to Connector List** を選択し、コネクターが接続済みであることを確認してください。リモートプラットフォームで固定クライアントIDが必要な場合は、[ノード固有の静的クライアントIDの設定](data-bridge-mqtt-reference.md#configure-static-client-ids)を行ってください。このコネクターは送信シンクと受信ソースで共有可能です。

## 送信ルールの作成

1. **Integration -> Rules -> Create** を開きます。**ID** に `mqtt-to-remote` を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT * FROM "t/#"
   ```

2. **Add Action** を選択します。**Type of Action** を **MQTT Broker** に設定し、**Action** は **Create Action** のままにします。以下を設定します。

   | 項目 | 値 |
   | --- | --- |
   | Name | `mqtt-send` |
   | Connectors | `my-mqtt-bridge` |
   | Topic | `pub/${topic}` |
   | QoS | `1` |
   | Retain | `false` |
   | Payload | `${payload}` |

3. アクションフォームで **Create** を選択し、`mqtt-send` が **Action Outputs** に表示されることを確認してから、ルールのメインページで **Save** をクリックします。これにより `t/1` が `pub/t/1` にマッピングされます。受信したQoSやリテインフラグを保持したい場合は、リモートブローカーが対応している場合に限り `${qos}` と `${flags.retain}` を使用してください。

## リモートブローカーでの配信確認

端末でまず**2台目ブローカー**にサブスクライブし、サブスクライバーを起動したままにします。

```bash
mqttx sub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-sub -t 'pub/t/1' -q 1
```

サブスクライブ成功後、別の端末で**ローカル**EMQXリスナーにパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-001","temperature":25.6}'
```

サブスクライバーが `mqtt-out-001` と `25.6` を `pub/t/1` で受信することを確認してください。続けて2つ目のメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-002","temperature":25.6}'
```

同じトピックで `mqtt-out-002` が届くことを確認してください。テストを繰り返す場合は新しいテストIDを使用してください。コネクターの接続状態やルールカウンターは中間チェックポイントであり、リモートサブスクライバーの一致するペイロードがこの経路での配信を証明します。

何も届かない場合は、ルールが有効であること、SQLが `t/1` に合致していること、シンクが `${payload}` を使用していることを確認してください。サブスクライバーがローカルブローカーのポート `1883` ではなく、ポート `1884` に接続していることも確認してください。別のリモートサービスの場合は、パブリッシュ/サブスクライブの認可やTLS設定も確認してください。

## クリーンアップ

サブスクライバーは Ctrl+C で停止してください。[リモートMQTTメッセージの受信](data-bridge-mqtt-receive.md)を続ける場合は、両方のブローカーと `my-mqtt-bridge` を維持してください。送信ルールは有効のままで問題ありません。トピックフィルターが受信チュートリアルのローカル出力を除外しています。

この方向の作業が完了したら、`mqtt-to-remote` と `mqtt-send` を削除してください。`my-mqtt-bridge` はソースや他のアクションで使用されていなければ削除して構いません。この例ではリテインを `false` にしているため、意図的にリテインされたテストデータは作成しません。

両チュートリアルで2台目ブローカーが不要になったら削除してください。以下のコマンドでテストデータも削除されます。

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

`emqx-integration` と `emqx-integration-network` は他のインテグレーションで使用する場合は残すか、すべての宛先コンテナを削除後に[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。

次は、[リモートMQTTメッセージの受信](data-bridge-mqtt-receive.md)、[別のインテグレーションの選択](data-bridges.md)、または[MQTTブリッジ設定のリファレンス](data-bridge-mqtt-reference.md)をご覧ください。
