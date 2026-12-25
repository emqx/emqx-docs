---
description: "Redisに各クライアントの最新MQTTメッセージをキャッシュし、EMQX Sinkからの連続更新を検証します。"
---

# RedisにMQTTメッセージをキャッシュする

各クライアントからの最新のMQTTメッセージをRedisにキャッシュします。同じクライアントから異なる2つの値をパブリッシュし、2つ目の値が1つ目を置き換えることを確認します。

**検証環境:** EMQX Enterprise 6.3.1、Redis 7.4.2、macOS ARM64のDockerホスト上のMQTTX CLI 1.13.0。コネクター、Sink、およびルールはダッシュボードで作成しました。両方のメッセージは同じRedisキーから順に読み取り、2つ目のペイロードとタイムスタンプが1つ目を置き換えたことを確認しました。

## はじめに

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは、使い捨てのローカルテスト環境でEMQX Enterprise 6.3.1とRedis 7.4.2を使用します。Redisはテストネットワーク内で認証なしで動作し、ホストポートは公開していません。既存のデプロイメントの場合は、**すべてのEMQXノードから到達可能な**アドレス、設定済みの認証情報、およびTLSを適切に使用してください。

共有Dockerネットワーク `emqx-integration-network` が既に存在し、EMQXコンテナ `emqx-integration` が起動している場合は、この共有テスト環境を再利用し、以下の[宛先の準備](#1-prepare-the-destination)に進んでください。同じ環境を使って[MySQL](data-bridge-mysql.md)から続行することも可能です。そうでない場合は、HTTPチュートリアルの[共有テスト環境のセットアップ](data-bridge-webhook.md#before-you-begin)に従い、ここに戻ってください。HTTPレシーバーの起動やHTTPインテグレーションの作成は不要です。

このテスト環境では[ダッシュボード](http://127.0.0.1:18083)を使用します。別のEMQXノードは認証なしでMQTTクライアントを受け入れ、Quick Startからの認証や認可設定は継承しません。ローカルにとどめ、デプロイメントを他のコンピューターに公開する前に[セキュリティガイド](../../guides/security-guide.md)を確認してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ご自身のコンピューターで以下を実行してください。

```bash
docker run -d --name docs-di-redis --network emqx-integration-network --network-alias redis redis:7.4.2
docker exec docs-di-redis redis-cli PING
```

`PONG` が返るまで待ちます。テーブル作成は不要です。`HSET` は初回書き込み時にハッシュを作成します。このタスクでは**single**モードとデータベース `0` を使用します。

認証が必要なRedisデプロイメントの場合、コネクターは`HSET`を実行できる必要があり、検証クライアントは`HGETALL`が必要です。`requirepass`でパスワードのみ設定されたRedisの場合は、設定済みまたはデフォルトのユーザーを使用してください。ACLユーザーとして作成していない限り、`admin`ユーザー名は指定しないでください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. ダッシュボードで **Integration -> Connectors** を開きます。空リストの場合は **Redis** カードを選択します。既にコネクターがある場合は **Create -> Redis -> Next** を選択し、以下を入力します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_redis` |
   | Redis Mode | **Single** |
   | Server Host | `redis:6379` |
   | Username / Password | このローカルテスト環境では両方空欄のまま |
   | Database Name | `0` |
   | Enable TLS | このローカルテスト環境ではオフ |

2. **Test Connectivity** を選択し成功を確認後、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択し、`docs_redis` が接続済みであることを確認してから続行してください。

EMQXコンテナ内の `127.0.0.1` はそのコンテナ自身を指し、Redisではありません。このテスト環境ではネットワークエイリアス `redis` を使用してください。

<a id="3-create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** を開きます。**ID** に `docs_redis_send` を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/redis"
   ```

2. **Add Action** を選択します。**Type of Action** を **Redis** にし、**Action** は **Create Action** のままにします。**Name** に `docs_redis_sink` を設定し、**Connectors** で `docs_redis` を選択します。**Redis Command Template** に以下を設定します。

   ```text
   HSET emqx_messages:${clientid} payload ${payload} timestamp ${timestamp}
   ```

   キーにはクライアントIDが含まれます。同じクライアントからの各メッセージが、そのキーの `payload` と `timestamp` フィールドを更新します。

3. アクションフォームで **Create** を選択します。`docs_redis_sink` が **Action Outputs** に表示されていることを確認し、メインのルールページで **Save** を選択します。基本的な書き込みが成功するまでは、オプションのフォールバックやチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

ご自身のコンピューターで以下を実行してください。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-001","temperature":21.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

`payload` に `redis-001` と温度 `21.5` が含まれ、`timestamp` に最近のミリ秒単位Unixタイムスタンプが含まれていることを確認してください。デフォルトの非同期クエリモードでは、書き込みがすぐに反映されない場合があります。数秒待ってから再度読み取りを行ってください。

最初の値を確認後、**同じクライアントIDで**2つ目のイベントをパブリッシュし、同じキーを読み取ります。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-002","temperature":22.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

`payload` は `redis-002` と `22.5` を含み、タイムスタンプも更新されているはずです。前の `redis-001` の値は置き換えられています。このテンプレートは最新値キャッシュであり、メッセージ履歴ではありません。

テストを繰り返す際は、新しいイベントIDを使用してください。前の値が新しい書き込みと誤認されることを防げます。書き込みに失敗した場合は、ダッシュボードで `docs_redis_send` とそのSinkの統計情報を確認してください。コネクターが接続されているか、マッチ数が増えているかは中間確認であり、Redisの値が変わっていることが結果の確認になります。

## データが欠落している場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | Redisの稼働状況、`redis:6379`、共有Dockerネットワーク、モード、認証情報、TLS設定。 |
| ルールがマッチしない | 正確なトピック `docs/redis`、ルールの有効状態、パブリッシュを受信しているEMQXインスタンス。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラー詳細、選択フィールド、コマンド引数、Redisアカウントの権限。別のデータ型のキーがあると `WRONGTYPE` エラーになるため、専用のハッシュキーを使用してください。 |
| 読み取りが空、または最初のイベントのまま | Redisインスタンスのデータベース `0` とキー `emqx_messages:docs-redis-pub` を確認。パブリッシュクライアントIDは同じにし、非同期配信やバッチ遅延を考慮してください。 |

## クリーンアップ

ダッシュボードでルール `docs_redis_send`、次にSink `docs_redis_sink`、最後にコネクター `docs_redis` を削除します。別のインテグレーションで使用されているコネクターを削除する前に、関連リソースを確認してください。

このRedisコンテナを保持する場合は、ルール停止後にチュートリアル用のキーのみ削除します。

```bash
docker exec docs-di-redis redis-cli -n 0 DEL emqx_messages:docs-redis-pub
```

使い捨てのRedisコンテナを終了する場合は、コンテナとデータを削除します。

```bash
docker stop docs-di-redis
docker rm -v docs-di-redis
```

[MQTTブリッジング](data-bridge-mqtt.md)や他のインテグレーションを続ける場合は、`emqx-integration` と `emqx-integration-network` を保持してください。すべてのインテグレーションチュートリアルが終了したら、HTTPチュートリアルの[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)に従ってください。作成していないHTTP固有のリソースはスキップしてください。

## オプションと動作

キーはクライアントIDに基づいており、そのクライアントからのすべてのメッセージが同じハッシュを更新します。履歴が必要な場合は別のデータモデルを選択してください。このテンプレートは有効期限を設定しません。アプリケーションで必要な場合は明示的な有効期限ポリシーを追加してください。

トピックごとのドロップメッセージ数をカウントするには、`SELECT topic FROM "$events/message/dropped"` の別ルールを作成します。新しいSinkでRedisコネクターを再利用し、**Redis Command Template** を以下に設定します。

```
HINCRBY emqx_message_dropped_count ${topic} 1
```

このコマンドは、マッチしたイベントがRedisに到達するたびに、そのトピックのハッシュフィールドをインクリメントします。これらのカウンターはブローカーのドロップイベントを追跡します。カウンターを確認するには、`HGET emqx_message_dropped_count <topic>` を実行してください。

アック境界、リトライ、重複、バッファ、フォールバック動作については、[配信と障害処理](delivery.md)を参照してください。キャッシュの更新成功は、障害や再起動に対する配信保証を意味しません。

## 次のステップ

- [別のMQTTブローカーにメッセージを転送する](data-bridge-mqtt.md)、続いて[そこからメッセージを受信する](data-bridge-mqtt-receive.md)。
- [MySQLにメッセージ履歴を保存する](data-bridge-mysql.md)。
- [ルール出力を変換またはフィルターする](rule-get-started.md)。
- [他のインテグレーションを選択する](data-bridges.md)。
