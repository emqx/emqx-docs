---
description: "EMQX の Source を使用して別の MQTT ブローカーからメッセージを受信し、転送ループを発生させずにローカルで再パブリッシュされることを確認します。"
---

# 別の MQTT ブローカーからメッセージを受信する

2 台目のブローカーの `f/#` をサブスクライブし、受信したメッセージをローカルで `sub/` 配下に再パブリッシュします。ローカル EMQX ブローカーに接続したクライアントで配信を確認します。

**検証済みの環境:** macOS ARM64 ホスト上の Docker で実行する 2 台の EMQX Enterprise 6.3.1 ブローカーと MQTTX CLI 1.13.0。コネクター、Source、ルールは Dashboard で作成しました。2 台目のブローカーにパブリッシュした 2 つの異なるメッセージが QoS 1 でローカルのサブスクライバーに届くことを確認しました。

[別の MQTT ブローカーにメッセージを送信する](data-bridge-mqtt.md)から続けるか、以下のセットアップから始めてください。

<a id="before-you-begin"></a>

## 前提条件

- Docker を起動し、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) をインストールします。
- 共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用します。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。
- `docs-di-remote` を起動していない場合は、[2 台目のブローカーのセットアップ](data-bridge-mqtt.md#before-you-begin)を実施してから戻ってきてください。この方向の転送では送信用の Sink とルールは不要です。
- コネクターとルールを作成できるアカウントでローカルの [Dashboard](http://127.0.0.1:18083) を開きます。ローカルのテスト環境では匿名クライアントが許可されています。他の環境を使用する場合は、ローカルのサブスクライバーが `sub/f/1` をサブスクライブする権限を持つ必要があります。

クライアントは `127.0.0.1:1883` でローカルブローカーに、`127.0.0.1:1884` で 2 台目のブローカーに接続します。コネクターは Docker 内で `mqtt-remote:1883` を使用して 2 台目のブローカーに接続します。独自のリモートサービスを使用する場合は、そのサービスのアクセス可能な TCP/TLS リスナーと、`f/#` のサブスクライブを許可された認証情報を指定します。コネクターは WebSocket や QUIC を使用しません。

送信チュートリアルではローカルの `t/#` -> リモートの `pub/t/#` を使用します。このチュートリアルではリモートの `f/#` -> ローカルの `sub/f/#` を使用します。双方向の転送を実行する場合は、それぞれの入力と出力を分離してください。

<a id="create-the-shared-connector"></a>

## 共有コネクターを作成する

送信チュートリアルの `my-mqtt-bridge` を再利用します。存在しない場合は、[共有コネクターの作成](data-bridge-mqtt.md#create-the-shared-connector)を実施してから戻ってきてください。このテスト環境では `mqtt-remote:1883`、MQTT `5.0`、**Connection Pool Size** `1` を使用し、TLS を無効にします。Source を追加する前にコネクターが接続されていることを確認してください。

<a id="create-the-source-and-rule"></a>

## Source とルールを作成する

1. **Integration -> Rules -> Create** を開き、**ID** を `remote-to-mqtt` に設定します。
2. **Data Inputs** でデフォルトの **Message** カードを選択し、**Delete** を選択して確認します。これにより、保存前のルールから MQTT 入力が削除されます。
3. **Add Input** を選択します。**Input Type** を **MQTT Broker** に設定し、**Source** は **Create Source** のままにします。
4. **Name** を `mqtt-in`、**Connectors** を `my-mqtt-bridge` に設定します。
5. **Topic** を `f/#`、**QoS** を `1` に設定します。**No Local** は無効、**Retain As Published** は有効のままにします。このチュートリアルのルールでは異なるトピック経路によりメッセージの折り返し転送を防ぎます。
6. **Create** を選択します。フォームが閉じ、Source が **Data Inputs** に追加されます。生成された SQL が実際の Source 名を参照していることを確認します。

```sql
SELECT * FROM "$sources/mqtt:mqtt-in"
```

クラスターまたは複数のコネクター接続を使用する場合、リモートサービスが共有サブスクリプションに対応していれば `$share/emqx-docs/f/#` を使用します。そうでなければ、マッチする各サブスクリプションが同じメッセージのコピーを受信する可能性があります。単一接続のテスト環境の設定を変更する前に、リモートサービスの共有サブスクリプションと認可の動作を確認してください。

**Action Outputs**、**Add Action** の順に選択します。**Type of Action** を **Republish** に設定し、以下のように設定します。

| フィールド | 値 |
| --- | --- |
| Topic | `sub/${topic}` |
| QoS | `${qos}` |
| Retain | `false` |
| Payload | `${payload}` |
| Direct Dispatch | `false`（デフォルトのまま） |

**Add** を選択します。**Action Outputs** に **Republish** が表示されることを確認し、ルールのメインページで **Save** を選択します。Source のデータは再パブリッシュアクションが実行されるまでローカル MQTT サブスクライバーにはパブリッシュされません。Source の Retain フラグは `${retain}` です。`${flags.retain}` はローカルの MQTT メッセージ入力のフィールドです。このチュートリアルでは再パブリッシュするテストメッセージが保持されないように明示的に `false` を指定します。

<a id="verify-the-local-mqtt-message"></a>

## ローカルの MQTT メッセージを確認する

まず手元のコンピューターのターミナルで、**ローカル** EMQX リスナーのトピックをサブスクライブし、サブスクライバーを起動したままにします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i local-check-sub -t 'sub/f/1' -q 1
```

サブスクリプションが成功し、Source が接続されるまで待ちます。同じコンピューターの別のターミナルから、ポート `1884` の **2 台目のブローカー**にパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-pub -t 'f/1' -q 1 -m '{"test_id":"mqtt-in-001","temperature":25.6}'
```

ローカルのサブスクライバーで `sub/f/1` に `mqtt-in-001` と `25.6` を含むメッセージが届くことを確認します。続けて 2 つ目のメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-pub -t 'f/1' -q 1 -m '{"test_id":"mqtt-in-002","temperature":25.6}'
```

同じローカルトピックに `mqtt-in-002` が届くことを確認します。チュートリアルを繰り返す場合は新しいテスト ID を使用してください。Source が接続済みであることやルールのカウンターが増加することだけでは、ローカルのサブスクライバーがメッセージを受信したことを確認できません。

何も届かない場合は、パブリッシャーがポート `1884`、サブスクライバーが `1883` を使用しているか、ルールが有効か、再パブリッシュのペイロードが `${payload}` かを確認してください。重複するメッセージを受信する場合は、コネクターのプールサイズとクラスターのサブスクリプションを確認します。転送が繰り返される場合は、対象のルールを無効にし、双方向の入力トピックと出力トピックを比較します。**No Local** は同じ MQTT 5.0 接続からパブリッシュされたメッセージに限って適用されるため、ブローカー間のすべての転送ループを防げるわけではありません。

<a id="clean-up"></a>

## クリーンアップ

Ctrl+C でサブスクライバーを停止します。Dashboard で `remote-to-mqtt`、続いて `mqtt-in` を削除します。

送信チュートリアルも実施してリソースをまだ削除していない場合は、`mqtt-to-remote`、続いて `mqtt-send` を削除します。どちらの方向からも使用されなくなったことを確認してから `my-mqtt-bridge` を削除してください。永続セッションを持つリモートサービスを使用する場合は、Clean Start とセッションの設定に従ってサブスクリプションとセッションの有効期限を確認します。

双方向のテストを終えたら 2 台目のブローカーを削除します。以下のコマンドはテストデータを削除します。

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

別のデータ統合を続ける場合は `emqx-integration` と `emqx-integration-network` を保持します。それ以外の場合は、すべての転送先コンテナを削除した後に[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。

次のステップ：[別のデータ統合を選択する](data-bridges.md)、[別の MQTT ブローカーへメッセージを送信する](data-bridge-mqtt.md)に戻る、または [MQTT Source のフィールドと Retain の動作](data-bridge-mqtt-reference.md)、[配信動作](delivery.md)を参照してください。
