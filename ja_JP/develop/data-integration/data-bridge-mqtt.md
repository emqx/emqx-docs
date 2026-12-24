---
description: "EMQXコネクターとシンクを使ってMQTTメッセージを別のブローカーに転送し、リモートサブスクライバーで配信を検証します。"
---

# MQTTメッセージを別のMQTTブローカーに送信する

ローカルの `t/#` メッセージを、トピックプレフィックス `pub/` を付けて2番目のブローカーにパブリッシュします。2番目のブローカーに接続されたクライアントで配信を確認します。

**テスト環境:** Docker上のEMQX Enterprise 6.3.1ブローカー2台とmacOS ARM64ホスト上のMQTTX CLI 1.13.0。コネクター、シンク、ルールはダッシュボードで作成しました。QoS 1で2つの異なるメッセージが2番目のブローカーのサブスクライバーに届きました。

[Cache messages in Redis](data-bridge-redis.md) から続けるか、以下のセットアップから始めてください。

## はじめに

- Dockerを起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)をインストールしてください。
- `docs-di-emqx` と `docs-di-lab` が起動していない場合は、[integration lab setup](data-bridge-webhook.md#before-you-begin) を完了してからここに戻ってください。HTTPインテグレーションの作成は不要です。
- コネクターとルールを作成できるアカウントでローカルの[ダッシュボード](http://127.0.0.1:18083)を開いてください。

共有Dockerネットワーク上に2番目のブローカーを起動します。以下のコマンドを実行してください。

```bash
docker run -d --name docs-di-remote --network docs-di-lab --network-alias mqtt-remote --hostname docs-remote.emqx.local -e EMQX_NODE_NAME=emqx@docs-remote.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1884:1883 emqx/emqx-enterprise:6.3.1
docker exec docs-di-remote emqx ctl status
```

**is started** が表示されるまで待ちます。受信チュートリアルで既に `docs-di-remote` を作成済みの場合は、再度作成せずそのまま使用してください。

| 接続先 | アドレス |
| --- | --- |
| MQTTクライアント -> ローカルEMQX | `127.0.0.1:1883` |
| MQTTクライアント -> 2番目のブローカー | `127.0.0.1:1884` |
| ローカルEMQXコネクター -> 2番目のブローカー | `mqtt-remote:1883` |

この使い捨てラボでは両方のブローカーが匿名MQTT接続を受け入れます。2番目のブローカーはダッシュボードの公開ポートを持ちません。実際のリモートサービスでは、到達可能なTCP/TLSリスナーとテストトピックに対する認可済みの認証情報を使用してください。このコネクターはWebSocketやQUICは使用しません。

送信方向と受信方向は分離してください：ローカルの `t/#` はリモートの `pub/t/#` に送信され、リモートの `f/#` はローカルの `sub/f/#` として再パブリッシュされます。どちらの出力も逆方向の入力と一致しないため、これら2つのチュートリアルルール間でループが発生しません。

## 共有コネクターの作成

受信チュートリアルで作成済みの `my-mqtt-bridge` がこの2番目のブローカーを指している場合は再利用し、[送信ルールの作成](#create-the-sending-rule)に進んでください。

1. **Integration -> Connectors -> Create** を開き、**MQTT Broker** を選択して **Next** をクリックします。空のコネクターリストの場合は直接 **MQTT Broker** カードを選択します。以下のように設定してください。

   | 項目 | 値 |
   | --- | --- |
   | Connector Name | `my-mqtt-bridge` |
   | Server Host | `mqtt-remote:1883` |
   | MQTT Version | `v5 (5.0)` |
   | Username / Password | このラボでは空欄のまま |
   | Enable TLS | このラボではオフ |
   | Clean start | オン（デフォルトのまま） |
   | Advanced Settings -> Connection Pool Size | `1`（デフォルトの `8` から変更） |

   クライアントIDプレフィックスや静的クライアントIDは設定しません。リモートTLSリスナーの場合はTLSを明示的に有効化し、証明書設定を行ってください。アドレスプレフィックスだけではTLSは有効になりません。

2. **Test Connectivity** を選択して成功を確認し、**Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** を選択し、コネクターが接続済みであることを確認してください。固定クライアントIDが必要なリモートプラットフォームの場合は、[ノード固有の静的クライアントIDの設定](data-bridge-mqtt-reference.md#configure-static-client-ids)を行ってください。このコネクターは送信シンクと受信ソースで共有可能です。

## 送信ルールの作成

1. **Integration -> Rules -> Create** を開きます。**ID** に `mqtt-to-remote` を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT * FROM "t/#"
   ```

2. **Add Action** を選択します。**Type of Action** を **MQTT Broker** に設定し、**Action** は **Create Action** のままにします。以下のように設定してください。

   | 項目 | 値 |
   | --- | --- |
   | Name | `mqtt-send` |
   | Connectors | `my-mqtt-bridge` |
   | Topic | `pub/${topic}` |
   | QoS | `1` |
   | Retain | `false` |
   | Payload | `${payload}` |

3. アクションフォームで **Create** を選択し、`mqtt-send` が **Action Outputs** に表示されていることを確認してから、メインのルールページで **Save** を選択します。これにより `t/1` が `pub/t/1` にマッピングされます。受信したQoSやRetainフラグを保持したい場合は、リモートブローカーが対応していることを確認した上で `${qos}` や `${flags.retain}` を使用してください。

## リモートブローカーでの配信確認

パソコンのターミナルで、まず**2番目のブローカー**にサブスクライブし、そのままサブスクライバーを起動し続けます。

```bash
mqttx sub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-sub -t 'pub/t/1' -q 1
```

サブスクライブ成功後、別のターミナルで**ローカル**EMQXリスナーにパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-001","temperature":25.6}'
```

サブスクライバーが `mqtt-out-001` と `25.6` を `pub/t/1` で受信することを確認してください。続けて2つ目のメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-002","temperature":25.6}'
```

同じトピックで `mqtt-out-002` が届くことを確認してください。テストを繰り返す場合は新しいテストIDを使用してください。コネクターの接続状態やルールカウンターは中間チェックポイントであり、リモートサブスクライバーが一致するペイロードを受信することでこのルートの配信が確認できます。

何も届かない場合は、ルールが有効であること、SQLが `t/1` にマッチしていること、シンクが `${payload}` を使用していることを確認してください。サブスクライバーはローカルブローカーのポート `1883` ではなく、ポート `1884` に接続していることを確認してください。別のリモートサービスの場合は、パブリッシュ／サブスクライブの認可やTLS設定も確認してください。

## クリーンアップ

サブスクライバーを Ctrl+C で停止します。[リモートMQTTメッセージの受信](data-bridge-mqtt-receive.md)に進む場合は、両方のブローカーと `my-mqtt-bridge` を維持してください。送信ルールは有効のままで問題ありません。トピックフィルターが受信チュートリアルのローカル出力を除外しているためです。

この方向の作業が終了したら、`mqtt-to-remote` と `mqtt-send` を削除してください。`my-mqtt-bridge` は他のソースやアクションで使用されていなければ削除して構いません。この例では Retain を `false` にしているため、意図的に保持されたテストデータは作成されません。

どちらのチュートリアルでも2番目のブローカーが不要になったら、以下のコマンドでラボデータを削除してください。

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

`docs-di-emqx` と `docs-di-lab` は他のインテグレーションで使用するか、すべての宛先コンテナを削除後に[共有ラボのクリーンアップ](data-bridge-webhook.md#clean-up)を実行してください。

次は、[リモートMQTTメッセージの受信](data-bridge-mqtt-receive.md)、[他のインテグレーションの選択](data-bridges.md)、または[MQTTブリッジ設定の確認](data-bridge-mqtt-reference.md)に進んでください。
