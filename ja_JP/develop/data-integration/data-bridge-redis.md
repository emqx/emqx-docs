---
description: "クライアントごとの最新 MQTT メッセージを Redis にキャッシュし、EMQX の Sink による順次更新を検証します。"
---

# MQTT メッセージを Redis にキャッシュする

各クライアントの最新 MQTT メッセージを Redis にキャッシュします。同じクライアントから異なる値を 2 回パブリッシュし、2 回目の値が最初の値を置き換えることを確認します。

**テスト環境:** macOS ARM64 の Docker ホスト上の EMQX Enterprise 6.3.1、Redis 7.4.2、MQTTX CLI 1.13.0。コネクター、Sink、ルールはダッシュボードで作成しました。同じ Redis キーから両方のメッセージを順に読み取って、2 回目のペイロードとタイムスタンプが最初の値を置き換えたことを確認しました。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、EMQX ダッシュボードへのアクセスが必要です。このチュートリアルは、一時的なローカルテスト環境で EMQX Enterprise 6.3.1 と Redis 7.4.2 を使用します。Redis はテスト環境のネットワーク内で認証なしで実行され、ホストへのポート公開は行いません。既存の環境では、**すべての EMQX ノードから**アクセス可能なアドレスと設定済みの認証情報を使用し、必要に応じて TLS を設定してください。

共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用し、[対象システムを準備する](#1-prepare-the-destination)に進んでください。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。[MySQL](data-bridge-mysql.md) のチュートリアルで使用した環境も再利用できます。

このテスト環境では[ダッシュボード](http://127.0.0.1:18083)を使用します。独立した EMQX ノードは認証情報なしの MQTT クライアントを受け入れ、クイックスタートの認証・認可設定を継承しません。ローカル環境でのみ使用してください。別のマシンからアクセス可能にする前に、[セキュリティガイド](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 対象システムを準備する

コンピューターで次を実行します。

```bash
docker run -d --name docs-di-redis --network emqx-integration-network --network-alias redis redis:7.4.2
docker exec docs-di-redis redis-cli PING
```

`PONG` が返るまで待ちます。テーブルの作成は不要です。`HSET` が初回の書き込み時にハッシュを作成します。このタスクでは **single** モードとデータベース `0` を使用します。

認証が必要な Redis 環境では、コネクターに `HSET` の実行権限が必要です。検証用クライアントには `HGETALL` の実行権限が必要です。`requirepass` でパスワードのみを設定した Redis では、設定済みまたはデフォルトのユーザーを使用します。ACL ユーザーとして `admin` を作成していない場合は、そのユーザー名を指定しないでください。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. ダッシュボードで **Integration -> Connectors** を開きます。一覧が空の場合は **Redis** カードを選択します。既存のコネクターがある場合は **Create -> Redis -> Next** を選択します。次の値を入力します。

   | 設定 | 値 |
   | --- | --- |
   | Connector Name | `docs_redis` |
   | Redis Mode | **Single** |
   | Server Host | `redis:6379` |
   | Username / Password | この隔離されたローカルテスト環境では両方とも空欄 |
   | Database Name | `0` |
   | Enable TLS | この隔離されたローカルテスト環境では無効 |

2. **Test Connectivity** をクリックして成功を確認し、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択します。続行する前に `docs_redis` が接続されていることを確認してください。

EMQX コンテナ内の `127.0.0.1` は、そのコンテナ自身を指します。このテスト環境ではネットワークエイリアス `redis` を使用してください。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開きます。**ID** に `docs_redis_send` を設定し、SQL を以下に置き換えます。

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/redis"
   ```

2. **Add Action** を選択します。**Type of Action** に **Redis** を設定し、**Action** は **Create Action** のままにします。**Name** に `docs_redis_sink` を設定し、**Connectors** で `docs_redis` を選択します。**Redis Command Template** を以下のように設定します。

   ```text
   HSET emqx_messages:${clientid} payload ${payload} timestamp ${timestamp}
   ```

   キーにはクライアント ID が含まれます。同じクライアントからの各メッセージは、そのキーの `payload` と `timestamp` フィールドを更新します。

3. アクションフォームで **Create** を選択します。**Action Outputs** に `docs_redis_sink` が表示されることを確認して、メインのルールページで **Save** を選択します。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

コンピューターで次を実行します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-001","temperature":21.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

`payload` に `redis-001` と温度 `21.5` が含まれ、`timestamp` に最近のミリ秒単位の Unix タイムスタンプが含まれることを確認します。デフォルトの非同期クエリモードでは、書き込みがすぐに反映されない場合があります。必要に応じて数秒待ってから再度読み取ります。

最初の値を確認した後、**同じクライアント ID** で 2 回目のイベントをパブリッシュし、同じキーを読み取ります。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-002","temperature":22.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

`payload` に `redis-002` と `22.5` が含まれ、タイムスタンプも更新されていることを確認します。以前の `redis-001` の値は置き換えられます。このテンプレートは最新値をキャッシュするためのものであり、メッセージ履歴は保持しません。

テストを繰り返すときは、新しいイベント ID を使用し、以前の値を新しい書き込みと誤認しないようにしてください。書き込みが失敗した場合は、ダッシュボードで `docs_redis_send` とその Sink の統計を確認します。コネクターの接続やマッチ件数の増加は中間段階の確認となり、Redis の値の変化によって結果を確認できます。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | Redis の起動状態、`redis:6379`、共有 Docker ネットワーク、モード、認証情報、TLS 設定。 |
| ルールがマッチしない | 正確なトピック `docs/redis`、ルールの有効状態、パブリッシュを受信する EMQX インスタンス。 |
| ルールがマッチするが書き込みが失敗する | Sink のエラー詳細、選択したフィールド、コマンド引数、Redis アカウントの権限。異なるデータ型のキーでは `WRONGTYPE` エラーが発生します。専用のハッシュキーを使用してください。 |
| 読み取り結果が空、または最初のイベントが表示されたままである | この Redis インスタンスのデータベース `0` とキー `emqx_messages:docs-redis-pub` を読み取ります。同じパブリッシュ用クライアント ID を使用し、非同期配信やバッチ処理による遅延を考慮します。 |

<a id="clean-up"></a>

## クリーンアップ

ダッシュボードでルール `docs_redis_send`、Sink `docs_redis_sink`、コネクター `docs_redis` の順に削除します。別の統合が使用しているコネクターを削除する前に、関連するリソースを確認してください。

この Redis コンテナを維持する場合は、ルールを停止してからチュートリアルで使用したキーのみを削除します。

```bash
docker exec docs-di-redis redis-cli -n 0 DEL emqx_messages:docs-redis-pub
```

一時的な Redis コンテナが不要になった場合は、代わりにコンテナとそのデータを削除します。

```bash
docker stop docs-di-redis
docker rm -v docs-di-redis
```

[MQTT ブリッジ](data-bridge-mqtt.md)や別の統合を続ける場合は、`emqx-integration` と `emqx-integration-network` を維持します。すべての統合チュートリアルが完了したら、[HTTP チュートリアルの共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していない HTTP 固有のリソースの手順はスキップします。

<a id="options-and-behavior"></a>

## 設定オプションと動作

キーはクライアント ID に基づき、そのクライアントからの各メッセージが同じハッシュを更新します。履歴が必要な場合は別のデータモデルを選択してください。このテンプレートでは有効期限を設定しません。アプリケーションで必要な場合は、明示的な有効期限ポリシーを追加してください。

トピックごとの破棄メッセージ数をカウントするには、`SELECT topic FROM "$events/message/dropped"` を使用して別のルールを作成します。新しい Sink で Redis コネクターを再利用し、**Redis Command Template** に `HINCRBY emqx_message_dropped_count ${topic} 1` を設定します。マッチしたイベントが Redis に到達すると、そのトピックのハッシュフィールドの値が増加します。この値はブローカーでのメッセージ破棄イベントを表します。カウンターを確認するには、`HGET emqx_message_dropped_count <topic>` を実行します。

確認応答の境界、再試行、重複、バッファ、フォールバック動作については、[配信と障害処理](delivery.md)を参照してください。キャッシュ更新の成功によって、障害や再起動時の配信が保証されるわけではありません。


<a id="next-steps"></a>

## 次のステップ

- [別の MQTT ブローカーにメッセージを転送する](data-bridge-mqtt.md)、続いて[そのブローカーからメッセージを受信する](data-bridge-mqtt-receive.md)。
- [MySQL にメッセージ履歴を保存する](data-bridge-mysql.md)。
- [ルール出力を変換またはフィルタリングする](rule-get-started.md)。
- [別の統合先を選択する](data-bridges.md)。
