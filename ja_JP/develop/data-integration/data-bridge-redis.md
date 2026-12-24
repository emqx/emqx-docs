---
description: "Redisに各クライアントの最新MQTTメッセージをキャッシュし、EMQX Sinkからの連続更新を検証します。"
---

# RedisにMQTTメッセージをキャッシュする

Redisに各クライアントからの最新MQTTメッセージをキャッシュします。同じクライアントから異なる2つの値をパブリッシュし、2回目の値が1回目を置き換えることを確認します。

**検証環境:** EMQX Enterprise 6.3.1、Redis 7.4.2、MQTTX CLI 1.13.0（macOS ARM64 Dockerホスト上）。Connector、Sink、およびルールはダッシュボードで作成しました。両方のメッセージは同じRedisキーから順に読み取り、2回目のペイロードとタイムスタンプが1回目を置き換えたことを確認しました。

## はじめに

Linuxコンテナを実行するDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。このチュートリアルでは、使い捨てのローカルラボ環境でEMQX Enterprise 6.3.1とRedis 7.4.2を使用します。Redisはラボネットワーク内で認証なしで動作し、ホストポートは公開していません。既存のデプロイメントの場合は、**すべてのEMQXノードから到達可能な**アドレス、設定済みの認証情報、および必要に応じてTLSを使用してください。

[MySQL](data-bridge-mysql.md)や他の統合チュートリアルから`docs-di-lab`と`docs-di-emqx`がすでに起動している場合は、それらを再利用し、以下の**宛先の準備**に進んでください。

新しいラボの場合は、[HTTPチュートリアルのはじめに](data-bridge-webhook.md#before-you-begin)だけを完了し、ここに戻ってきてください。HTTPレシーバーの起動やHTTP統合の作成は不要です。

このラボでは[ダッシュボード](http://127.0.0.1:18083)を使用します。別のEMQXノードは認証なしでMQTTクライアントを受け入れ、Quick Startの認証・認可設定を継承しません。ローカルに保ち、他のコンピューターに公開する前に[セキュリティガイド](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

以下をコンピューターで実行してください。

```bash
docker run -d --name docs-di-redis --network docs-di-lab --network-alias redis redis:7.4.2
docker exec docs-di-redis redis-cli PING
```

`PONG`が返るまで待ちます。テーブル作成は不要です：`HSET`は最初の書き込み時にハッシュを作成します。このタスクでは**single**モードとデータベース`0`を使用します。

認証が必要なRedisの場合、Connectorは`HSET`を実行できる必要があり、検証クライアントは`HGETALL`を実行できる必要があります。`requirepass`でパスワードのみ設定されたRedisの場合は、設定済みまたはデフォルトのユーザーを使用してください。`admin`ユーザーは、ACLユーザーとして作成していない限り指定しないでください。

<a id="2-create-the-connector"></a>

## Connectorの作成

1. ダッシュボードで **Integration -> Connectors** を開きます。空のリストの場合は **Redis** カードを選択します。すでにConnectorがある場合は **Create -> Redis -> Next** を選択し、以下を入力します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector名 | `docs_redis` |
   | Redisモード | **Single** |
   | サーバーホスト | `redis:6379` |
   | ユーザー名 / パスワード | このローカルラボ環境では空欄のまま |
   | データベース名 | `0` |
   | TLSを有効化 | このローカルラボ環境ではオフ |

2. **Test Connectivity** を選択し成功を確認後、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_redis`が接続されていることを確認して続行します。

EMQXコンテナ内の`127.0.0.1`はそのコンテナ自身を指し、Redisではありません。このラボではネットワークエイリアス`redis`を使用してください。

<a id="3-create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** を開きます。**ID**に`docs_redis_send`を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/redis"
   ```

2. **Add Action** を選択します。**Type of Action**を**Redis**にし、**Action**は**Create Action**のままにします。**Name**に`docs_redis_sink`を設定し、**Connectors**で`docs_redis`を選択します。**Redis Command Template**に以下を設定します。

   ```text
   HSET emqx_messages:${clientid} payload ${payload} timestamp ${timestamp}
   ```

   キーにはクライアントIDが含まれます。同じクライアントからの各メッセージは、そのキーの`payload`と`timestamp`フィールドを更新します。

3. アクションフォームで**Create**を選択し、`docs_redis_sink`が**Action Outputs**に表示されることを確認後、ルールのメインページで**Save**を選択します。基本的な書き込みが成功するまではオプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

以下をコンピューターで実行します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-001","temperature":21.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

`payload`に`redis-001`と温度`21.5`が含まれ、`timestamp`に最近のUnixミリ秒タイムスタンプが含まれていることを確認します。デフォルトの非同期クエリモードでは、書き込みがすぐに反映されない場合があります。数秒待ってから再度読み取りを行ってください。

1回目の値を確認後、**同じクライアントIDで**2回目のイベントをパブリッシュし、同じキーを読み取ります。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-002","temperature":22.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

`payload`は`redis-002`と`22.5`を含み、タイムスタンプも更新されているはずです。前の`redis-001`の値は置き換えられています。このテンプレートは最新値のキャッシュであり、メッセージ履歴ではありません。

テストを繰り返す際は、新しいイベントIDを使用してください。前の値が新しい書き込みと誤認されるのを防ぎます。書き込みが失敗した場合は、ダッシュボードで`docs_redis_send`とそのSinkの統計を確認してください。Connectorが接続されているか、マッチカウントが増えているかは中間チェックです。Redisの値が変わっていることが結果の確証となります。

## データが欠落している場合

| 症状 | 確認すべき事項 |
| --- | --- |
| Connectorが切断されている | Redisの準備状況、`redis:6379`、共有Dockerネットワーク、モード、認証情報、TLS設定。 |
| ルールがマッチしない | 正確なトピック`docs/redis`、ルールの有効状態、パブリッシュを受信しているEMQXインスタンス。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラー詳細、選択フィールド、コマンド引数、Redisアカウントの権限。異なるデータ型のキーは`WRONGTYPE`エラーを引き起こすため、専用のハッシュキーを使用してください。 |
| 読み取りが空、または最初のイベントのまま | Redisインスタンスのデータベース`0`とキー`emqx_messages:docs-redis-pub`を読み取っているか。パブリッシュクライアントIDが同じか。非同期配信やバッチ遅延を考慮してください。 |

## クリーンアップ

ダッシュボードでルール`docs_redis_send`、次にSink`docs_redis_sink`、最後にConnector`docs_redis`を削除します。別の統合で使用されているConnectorを削除する前に、関連リソースを確認してください。

このRedisコンテナを保持する場合は、ルール停止後にチュートリアル用のキーだけを削除します。

```bash
docker exec docs-di-redis redis-cli -n 0 DEL emqx_messages:docs-redis-pub
```

使い捨てRedisコンテナを終了する場合は、コンテナとデータを削除します。

```bash
docker stop docs-di-redis
docker rm -v docs-di-redis
```

[MQTTブリッジング](data-bridge-mqtt.md)や他の統合を続ける場合は`docs-di-emqx`と`docs-di-lab`を保持してください。すべての統合チュートリアルが終了したら、[HTTPチュートリアルの共有ラボクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## オプションと動作

キーはクライアントIDに基づいており、そのクライアントからのすべてのメッセージが同じハッシュを更新します。履歴が必要な場合は別のデータモデルを選択してください。このテンプレートは有効期限を設定しません。アプリケーションで必要な場合は明示的な有効期限ポリシーを追加してください。

トピックごとのドロップメッセージ数をカウントするには、`SELECT topic FROM "$events/message/dropped"`の別ルールを作成します。Redis Connectorを新しいSinkで再利用し、**Redis Command Template**を`HINCRBY emqx_message_dropped_count ${topic} 1`に設定します。このコマンドは、マッチしたイベントがRedisに到達した際にそのトピックのハッシュフィールドをインクリメントします。これらのカウントはブローカーのドロップイベントを追跡します。カウンターを確認するには`HGET emqx_message_dropped_count <topic>`を実行してください。

アック境界、リトライ、重複、バッファ、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。キャッシュの更新成功は、障害や再起動時の配信保証を意味しません。

## 次のステップ

- [メッセージを別のMQTTブローカーに転送する](data-bridge-mqtt.md)、続いて[そこからメッセージを受信する](data-bridge-mqtt-receive.md)。
- [メッセージ履歴をMySQLに保存する](data-bridge-mysql.md)。
- [ルール出力を変換またはフィルタリングする](rule-get-started.md)。
- [他の統合を選択する](data-bridges.md)。
