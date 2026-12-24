---
description: "t/# から persistent://public/default/my-topic へメッセージを書き込み、その後 Pulsar からレコードを消費します。"
---

# MQTT メッセージを Apache Pulsar に送信する

`t/#` から `persistent://public/default/my-topic` へメッセージを書き込み、その後 Pulsar からレコードを消費します。

## はじめに

- 既存の EMQX Enterprise デプロイメントと、コネクター、ルール、およびアクション（シンク）を作成できるダッシュボードアカウントがあること。
- Pulsar サービス、その認証情報、および対象トピックへのパブリッシュ権限を準備してください。別のテスト用宛先とアクセス可能な認証情報を使用してください。
- この統合を実行するすべての EMQX ノードからの接続を許可してください。コネクター内の `127.0.0.1` はその EMQX ノードまたはコンテナを指し、あなたのパソコンではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールしてください。以下のコマンドは EMQX の MQTT リスナーが `127.0.0.1:1883` で到達可能であることを前提としています。異なる場合はリスナーのアドレス、TLS 設定、認証情報を指定してください。

## Apache Pulsar の準備

EMQX の設定前に Pulsar のデプロイメントを準備し、宛先トピックを作成してください。

### Pulsar のインストール

Docker で Pulsar を起動します。

```bash
docker run --rm -it -p 127.0.0.1:6650:6650 --name pulsar apachepulsar/pulsar:2.11.0 bin/pulsar standalone -nfw -nss
```

詳細な操作手順は [Pulsar ドキュメントのクイックスタート](https://pulsar.apache.org/docs/2.11.x/getting-started-home/) を参照してください。

### Pulsar トピックの作成

EMQX でデータ統合を作成する前に、対象の Pulsar トピックを作成してください。以下のコマンドで `public` テナント、`default` ネームスペースに 1 パーティションの `my-topic` トピックを作成します。

```bash
docker exec -it pulsar bin/pulsar-admin topics create-partitioned-topic persistent://public/default/my-topic -p 1
```

## コネクターの作成

以下の手順は EMQX と Pulsar をローカルマシンで実行していることを想定しています。リモートで実行している場合は設定を適宜調整してください。

1. EMQX ダッシュボードに入り、**Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで **Pulsar** を選択し、**Next** をクリックします。
4. **Configuration** ステップで以下を設定します：
   - コネクター名を入力します。英数字の組み合わせで、例：`my_pulsar`。
   - **Bridge Role** はデフォルトで `Producer` が選択されています。
   - Pulsar サーバーへの接続情報とメッセージ書き込み情報を設定します：
     - **Servers** に `pulsar://localhost:6650` を入力します。リモート環境の場合は適宜調整してください。
     - **Authentication** は `none`、`Basic auth`、または `token` を選択します。`Basic auth` の場合、EMQX は `Username` と `Password` を `:` で連結して認証文字列を作成します。
     - **Enable TLS**：暗号化接続を確立する場合はトグルスイッチをオンにします。TLS 接続の詳細は [TLS for External Resource Access](https://docs.emqx.com/en/emqx/latest/guides/network/overview.html#tls-for-external-resource-access) を参照してください。
5. 詳細設定（任意）：[Advanced Configurations](data-bridge-pulsar.md#producer-settings) を参照してください。
6. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターが Pulsar サーバーに接続できるかテストできます。
7. ページ下部の **Create** ボタンをクリックしてコネクターの作成を完了します。ポップアップダイアログで **Back to Connector List** または **Create Rule** をクリックしてルールとシンクの作成を続けられます。詳細は [Create a Rule with Pulsar Sink](#create-a-rule-with-pulsar-sink) を参照してください。

## Pulsar シンクを使ったルールの作成

1. EMQX ダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID を入力します。例：`my_rule`。

4. MQTT メッセージをトピック `t/#` から Pulsar に保存したい場合、**SQL Editor** に以下のステートメントを入力します。

   注意：独自の SQL 構文を指定する場合は、シンクで必要なすべてのフィールドを `SELECT` 部分に含めていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. **+ Add Action** ボタンをクリックして、ルールによってトリガーされるアクションを定義します。このアクションにより、EMQX はルールで処理したデータを Pulsar に送信します。

6. **Action Type** ドロップダウンリストから `Pulsar` を選択します。

7. **Action** ドロップダウンはデフォルトの `Create Action` のままにします。既に作成済みのシンクがあればそれを選択することも可能です。このデモでは新しいシンクを作成します。

8. シンクの名前を入力します。英数字の組み合わせで指定してください。

9. **Connector** ドロップダウンから先ほど作成した `my_pulsar` を選択します。隣のボタンをクリックして新しいコネクターを作成することも可能です。設定パラメータは [Create a Connector](#create-a-connector) を参照してください。

10. シンクの以下のオプションを設定します：

    - **Pulsar Topic Name**：先に作成した `persistent://public/default/my-topic` を入力します。変数はサポートされていません。
    - **Partition Strategy**：パブリッシャーが Pulsar のパーティションにメッセージを振り分ける方法を選択します。`random`、`roundrobin`、`key_dispatch` から選べます。
    - **Compression**：Pulsar メッセージのレコード圧縮・解凍に使用する圧縮アルゴリズムを指定します。選択肢は `no_compression`、`snappy`、`zlib` です。
    - **Retention Period**：Pulsar から切断中に EMQX がメッセージをバッファリングする期間です。6.3.1 のデフォルトは `infinity` です。これは Pulsar トピックの保持期間設定ではありません。
    - **Message Key**：Pulsar メッセージのキー。プレースホルダー（`${var}`）を含む文字列または単純な文字列を入力します。
    - **Message Value**：MQTT ペイロードを送信するには `${payload}` と入力します。

11. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリシンクがメッセージ処理に失敗した場合にこれらのアクションがトリガーされます。詳細は [Fallback Actions](delivery.md#fallback-actions) を参照してください。

12. 詳細設定（任意）：[Advanced Configurations](data-bridge-pulsar.md#producer-settings) を参照してください。

13. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターが Pulsar サーバーに接続できるかテストできます。

14. **Create** ボタンをクリックしてシンクの設定を完了します。新しいシンクが **Action Outputs** に追加されます。

15. **Create Rule** ページに戻り、設定内容を確認してから **Create** ボタンをクリックし、ルールを作成します。

## 配信の検証

1. Docker ホストのターミナルで、パブリッシュの前にコンシューマーを起動します。

   ```bash
   docker exec -it pulsar bin/pulsar-client consume -n 0 -s emqx-docs-check persistent://public/default/my-topic
   ```

2. MQTT クライアントのマシンの別のターミナルでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"pulsar-001","temperature":25.6}'
   ```

   コンシューマーがメッセージ内容に `pulsar-001` を表示することを確認してください。Ctrl+C でコンシューマーを停止します。

## パブリッシャー設定

EMQX 6.3.3 以降、Pulsar コネクターは内部のヘルスチェック呼び出しに `resource_opts.health_check_timeout` を使用します。デフォルトは 10 秒です。

以下のリソースオプションでチェックスケジュールと起動時の待機時間を制御します。

| 設定キー | 適用先 | 説明 | デフォルト |
| --- | --- | --- | --- |
| `resource_opts.health_check_interval` | コネクターおよびシンク | ヘルスチェック間隔 | `15s` |
| `resource_opts.start_timeout` | コネクター | 起動時にコネクターが正常になるまでの最大待機時間 | `5s` |

| パラメータ | 意味 | デフォルト |
| --- | --- | --- |
| `batch_size` | 1つの Pulsar メッセージにバッチングする最大リクエスト数 | `100` |
| `buffer` | プロデューサーメッセージバッファの設定。EMQX が送信すべきメッセージが多すぎる場合や Pulsar がダウンしている場合のバッファリング方法を指定 | `—` |
| `compression` | 圧縮方式 | `no_compression` |
| `max_batch_bytes` | Pulsar メッセージバッチで収集する最大バイト数。ブローカーのメッセージサイズ制限内で Pulsar エンコードオーバーヘッドの余裕を確保。単一メッセージが制限を超える場合は単一要素バッチとして送信される | `900KB` |
| `max_inflight` | プロデューサーが各パーティションに送信できる未受領バッチの最大数。大きいほどスループット向上 | `10` |
| `message` | Pulsar メッセージのテンプレート | `—` |
| `pulsar_topic` | Pulsar トピック名 | `—` |
| `retention_period` | Pulsar ブローカーとの接続がない間にメッセージをバッファリングする期間。長いほどメモリ/ディスク使用量増加 | `infinity` |
| `send_buffer` | ソケット送信バッファの微調整。デフォルトは高スループット向けに調整済み | `1MB` |
| `strategy` | パーティション戦略。プロデューサーがメッセージを Pulsar パーティションに振り分ける方法。`random`: ランダム、`roundrobin`: 順番に、`key_dispatch`: バッチ内最初のメッセージのキーをハッシュしてパーティション決定 | `random` |
| `resource_opts.query_mode` | 非同期リクエストは `async`、Pulsar の受領応答を待つ場合は `sync` を使用 | `async` |
| `sync_timeout` | 同期パブリッシュ時に Pulsar の受領応答を待つ最大時間 | `3s` |

| パラメータ | 意味 | デフォルト |
| --- | --- | --- |
| `memory_overload_protection` | バッファモードがメモリの場合に適用。高メモリ圧迫時に古いバッファメッセージを破棄。高メモリ閾値は設定 sysmon.os.sysmem_high_watermark で定義。Linux のみ有効 | `false` |
| `mode` | メッセージバッファモード。`memory`: メモリ上に全メッセージをバッファ（ノード再起動で消失）、`disk`: ディスク上に全メッセージをバッファ（再起動後も保持）、`hybrid`: メモリ上にバッファし上限到達後ディスクにオフロード（再起動で消失） | `memory` |
| `per_partition_limit` | 各 Pulsar パーティションごとにバッファ可能なバイト数。超過時は古いメッセージを破棄し新規メッセージのバッファ領域を確保 | `256MB` |
| `segment_bytes` | バッファモードが `disk` または `hybrid` の場合のオンディスクバッファファイルのサイズ指定 | `100MB` |

## レコードが届かない場合

ルールのマッチ数と失敗数、アクションのステータスおよびエラー詳細を確認してください。ルールにマッチしない場合は MQTT トピックが SQL フィルターと異なる可能性があります。マッチはあるが配信されない場合は宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正したら新しいテスト ID でパブリッシュし、Pulsar で確認してください。接続済みステータスだけでは配信成功を保証しません。

## クリーンアップ

まずテスト用ルールを無効化し、その後アクションとテスト専用のコネクターを削除してください。共有されている宛先や認証情報は他のアプリケーションで使用されている場合があるため削除しないでください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除するまで料金が発生し続ける可能性があります。

## 配信と失敗時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md) をご確認ください。MQTT のパブリッシュ成功は宛先での受け入れやアプリケーションでの消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をそれぞれの境界で考慮してください。
