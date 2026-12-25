---
description: "EMQXのSourceを介して別のMQTTブローカーからメッセージを受信し、ローカルでの再パブリッシュを確認します。転送ループは発生しません。"
---

# 別のMQTTブローカーからメッセージを受信する

2台目のブローカーで`f/#`をサブスクライブし、そのメッセージをローカルで`sub/`配下に再パブリッシュします。ローカルのEMQXブローカーに接続したクライアントで配信を確認してください。

**検証環境:** Docker上のEMQX Enterprise 6.3.1を2台と、macOS ARM64ホスト上のMQTTX CLI 1.13.0を使用しました。コネクター、Source、ルールはダッシュボードで作成しました。2つの異なるメッセージを2台目のブローカーにパブリッシュし、QoS 1でローカルのサブスクライバーに届くことを確認しています。

[別のMQTTブローカーにメッセージを送信する](data-bridge-mqtt.md)から続けて実施するか、以下のセットアップから開始してください。

## はじめに

- Dockerを起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)をインストールしてください。
- 共有Dockerネットワーク`emqx-integration-network`が既に存在し、EMQXコンテナ`emqx-integration`がその上で稼働している場合は、この共有テスト環境を再利用してください。そうでない場合は、HTTPチュートリアルの[共有テスト環境セットアップ](data-bridge-webhook.md#before-you-begin)に従い、その後ここに戻ってください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。
- `docs-di-remote`が起動していない場合は、[2台目ブローカーのセットアップ](data-bridge-mqtt.md#before-you-begin)を完了し、ここに戻ってください。この方向では送信側のSinkやルールは不要です。
- ローカルの[ダッシュボード](http://127.0.0.1:18083)を開き、コネクターとルールを作成できるアカウントでログインしてください。ローカルのテスト環境は匿名クライアントを受け入れます。別のデプロイメントを使う場合は、ローカルサブスクライバーが`sub/f/1`をサブスクライブできるようにしてください。

クライアントはローカルブローカーに`127.0.0.1:1883`で接続し、2台目ブローカーには`127.0.0.1:1884`で接続します。コネクターはDocker内の2台目ブローカーに`mqtt-remote:1883`で接続します。ご自身のリモートサービスを使う場合は、接続可能なTCP/TLSリスナーと`f/#`のサブスクライブ権限を持つ認証情報を使用してください。コネクターはWebSocketやQUICを使用しません。

送信チュートリアルはローカル`t/#` -> リモート`pub/t/#`ですが、本チュートリアルはリモート`f/#` -> ローカル`sub/f/#`です。両方向を同時に実行する場合は、入力と出力を混同しないようにしてください。

## 共有コネクターの作成

送信チュートリアルで作成した`my-mqtt-bridge`を再利用します。存在しない場合は、[共有コネクターの作成](data-bridge-mqtt.md#create-the-shared-connector)に従い、ここに戻ってください。接続先は`mqtt-remote:1883`、MQTTバージョンは`5.0`、**Connection Pool Size**は`1`、TLSはオフで設定してください。Sourceを追加する前にコネクターが接続済みであることを確認してください。

## Sourceとルールの作成

1. ダッシュボードで **Integration -> Rules -> Create** を開き、**ID**に`remote-to-mqtt`を設定します。
2. **Data Inputs**でデフォルトの**Message**カードを選択し、**Delete**をクリックして削除します。これにより未保存のルールからMQTT入力が削除されます。
3. **Add Input**を選択し、**Input Type**を**MQTT Broker**に設定、**Source**は**Create Source**のままにします。
4. **Name**に`mqtt-in`、**Connectors**に`my-mqtt-bridge`を設定します。
5. **Topic**に`f/#`、**QoS**に`1`を設定します。**No Local**はオフ、**Retain As Published**はオンのままにしてください。別トピックパスにより、本チュートリアルのルールでの反射は防止されます。
6. **Create**を選択するとフォームが閉じ、Sourceが**Data Inputs**に追加されます。生成されたSQLが実際のSource名を参照していることを確認してください。

```sql
SELECT * FROM "$sources/mqtt:mqtt-in"
```

クラスターや複数コネクター接続の場合、リモートサービスが共有サブスクリプションをサポートしていれば`$share/emqx-docs/f/#`を使用してください。そうでなければ、各マッチングサブスクリプションが独自のコピーを受信します。単一接続のテスト環境を変更する前に、リモートサービスの共有サブスクリプションと認可の挙動を確認してください。

次に**Action Outputs**を選択し、**Add Action**をクリックします。**Type of Action**を**Republish**に設定し、以下を入力します。

| フィールド | 値 |
| --- | --- |
| Topic | `sub/${topic}` |
| QoS | `${qos}` |
| Retain | `false` |
| Payload | `${payload}` |
| Direct Dispatch | `false`（デフォルトのまま） |

**Add**を選択し、**Republish**が**Action Outputs**に表示されていることを確認したら、ルールのメインページで**Save**を選択します。SourceのデータはRepublishアクションが実行されるまでローカルMQTTサブスクライバーにパブリッシュされません。Sourceのretainフラグは`${retain}`ですが、`${flags.retain}`はローカルMQTTメッセージ入力に属します。本チュートリアルでは再パブリッシュしたテストメッセージを保持しないために明示的に`false`を指定しています。

## ローカルMQTTメッセージの確認

端末で、まず**ローカル**EMQXリスナーにサブスクライブし、サブスクライバーを起動したままにします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i local-check-sub -t 'sub/f/1' -q 1
```

サブスクライブ成功とSourceの接続を待ちます。別の端末で**2台目ブローカー**のポート`1884`にパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-pub -t 'f/1' -q 1 -m '{"test_id":"mqtt-in-001","temperature":25.6}'
```

ローカルサブスクライバーが`mqtt-in-001`と`25.6`を`sub/f/1`で受信することを確認してください。続けて2つ目のメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-pub -t 'f/1' -q 1 -m '{"test_id":"mqtt-in-002","temperature":25.6}'
```

同じローカルトピックで`mqtt-in-002`が届くことを確認してください。チュートリアルを繰り返す際は新しいテストIDを使用してください。Sourceが接続されているだけやルールカウンターが増加しているだけでは、ローカルサブスクライバーがメッセージを受信したことにはなりません。

メッセージが届かない場合は、パブリッシャーがポート`1884`、サブスクライバーが`1883`を使っているか、ルールが有効か、Republishのペイロードが`${payload}`かを確認してください。重複コピーが発生する場合は、コネクターのプールサイズやクラスターのサブスクリプションを確認してください。転送が繰り返される場合は該当ルールを無効化し、両方向の入力・出力トピックを比較してください。**No Local**は同一MQTT 5.0接続からのメッセージに限定され、すべてのブローカー間ループを防ぐものではありません。

## クリーンアップ

Ctrl+Cでサブスクライバーを停止します。ダッシュボードで`remote-to-mqtt`と`mqtt-in`を削除してください。

送信チュートリアルも完了していてリソースをまだ削除していない場合は、`mqtt-to-remote`と`mqtt-send`を削除してください。`my-mqtt-bridge`は両方向で使用されていないことを確認してから削除します。永続セッションを持つリモートサービスの場合は、Clean Startやセッション設定に応じてサブスクリプションやセッションの有効期限を確認してください。

両方向の作業が完了したら2台目ブローカーを削除します。以下のコマンドでテストデータも削除されます。

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

別のインテグレーションを続ける場合は`emqx-integration`と`emqx-integration-network`を保持してください。そうでなければ、すべての宛先コンテナを削除後に[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)を実施してください。

次へ: [別のインテグレーションを選択](data-bridges.md)、[別のMQTTブローカーにメッセージを送信する](data-bridge-mqtt.md)に戻る、または[MQTT Sourceのフィールドとretain動作](data-bridge-mqtt-reference.md)、[配信動作](delivery.md)を確認してください。
