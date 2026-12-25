---
description: "t/# から persistent://public/default/my-topic にメッセージを書き込み、その後 Pulsar からレコードを消費します。"
---

# MQTT メッセージを Apache Pulsar に送信する

`t/#` から `persistent://public/default/my-topic` にメッセージを書き込み、その後 Pulsar からレコードを消費します。

## はじめに

- 既存の EMQX Enterprise デプロイメントと、コネクター、ルール、およびアクション（シンク）を作成できるダッシュボードアカウントが必要です。
- Pulsar サービス、その認証情報、および対象トピックへのパブリッシュ権限を準備してください。別のテスト用宛先とアクセス可能な認証情報を使用してください。
- この統合を実行するすべての EMQX ノードからの接続を許可してください。コネクター内の `127.0.0.1` は、その EMQX ノードまたはコンテナを指し、あなたのPCではありません。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホストサービスの場合はコンテナから到達可能なアドレスを使用してください。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールしてください。以下のコマンドは EMQX MQTT リスナーが `127.0.0.1:1883` で到達可能であることを前提としています。異なる場合はリスナーアドレス、TLS 設定、認証情報を指定してください。

## Apache Pulsar の準備

EMQX の設定を行う前に、Pulsar デプロイメントを準備し、宛先トピックを作成してください。

### Pulsar のインストール

Docker で Pulsar を実行します。

```bash
docker run --rm -it -p 127.0.0.1:6650:6650 --name pulsar apachepulsar/pulsar:2.11.0 bin/pulsar standalone -nfw -nss
```

詳細な操作手順は [Pulsar ドキュメントのクイックスタートセクション](https://pulsar.apache.org/docs/2.11.x/getting-started-home/) を参照してください。

### Pulsar トピックの作成

EMQX でデータ統合を作成する前に、該当する Pulsar トピックを作成してください。以下のコマンドで `public` テナント、`default` ネームスペースの下にパーティション数1の `my-topic` トピックを作成します。

```bash
docker exec -it pulsar bin/pulsar-admin topics create-partitioned-topic persistent://public/default/my-topic -p 1
```

## コネクターの作成

以下の手順は EMQX と Pulsar をローカルマシンで実行していることを前提としています。リモート環境の場合は設定を適宜調整してください。

1. EMQX ダッシュボードに入り、**Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで **Pulsar** を選択し、**Next** をクリックします。
4. **Configuration** ステップで以下を設定します：
   - コネクター名を入力します。英数字の組み合わせで、例：`my_pulsar`
   - **Bridge Role** はデフォルトで `Producer` が選択されています。
   - Pulsar サーバーへの接続およびメッセージ書き込み情報を設定します：
     - **Servers** に `pulsar://localhost:6650` を入力します。リモート環境の場合は適宜調整してください。
     - **Authentication** で認証方式を選択します：`none`、`Basic auth`、または `token`。`Basic auth` の場合、EMQX は `Username` と `Password` を `:` で連結して認証文字列を作成します。
     - **Enable TLS**：暗号化接続を確立したい場合はトグルスイッチをオンにします。TLS 接続の詳細は [TLS for External Resource Access](https://docs.emqx.com/en/emqx/latest/guides/network/overview.html#tls-for-external-resource-access) を参照してください。
5. 詳細設定（任意）：[Advanced Configurations](data-bridge-pulsar.md#producer-settings) を参照してください。
6. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターが Pulsar サーバーに接続できるかテストできます。
7. **Create** をクリックします。作成成功ダイアログで **Back to Connector List** をクリックし、コネクターが **Connected** になっていることを確認してください。詳細は [Create a Rule with Pulsar Sink](#create-a-rule-with-pulsar-sink) を参照してください。

## Pulsar シンクを使ったルールの作成

1. EMQX ダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルールIDを入力します。例：`my_rule`

4. MQTT メッセージをトピック `t/#` から Pulsar に保存する場合、**SQL Editor** に以下のステートメントを入力します。

   注意：独自の SQL 文を指定する場合、シンクで必要なすべてのフィールドが `SELECT` 部分に含まれていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. ルールでトリガーされるアクションを定義するため、**+ Add Action** ボタンをクリックします。このアクションにより、EMQX はルールで処理したデータを Pulsar に送信します。

6. **Action Type** ドロップダウンリストから `Pulsar` を選択します。

7. **Action** ドロップダウンはデフォルトの `Create Action` のままにします。既に作成済みのシンクを選択することも可能です。この例では新しいシンクを作成します。

8. シンクの名前を入力します。英数字の組み合わせで指定してください。

9. **Connector** ドロップダウンから先ほど作成した `my_pulsar` を選択します。新しいコネクターを作成する場合は、ドロップダウン横のボタンをクリックしてください。設定パラメータは [Create a Connector](#create-a-connector) を参照してください。

10. シンクの以下のオプションを設定します：

    - **Pulsar Topic Name**：事前に作成した `persistent://public/default/my-topic` を入力します。変数はサポートされていません。
    - **Partition Strategy**：プロデューサーが Pulsar のパーティションにメッセージを振り分ける方法を選択します：`random`、`roundrobin`、または `key_dispatch`
    - **Compression**：圧縮アルゴリズムの使用有無と、Pulsar メッセージ内のレコードを圧縮/解凍するアルゴリズムを指定します。選択肢は `no_compression`、`snappy`、`zlib` です。
    - **Retention Period**：Pulsar から切断中に EMQX がメッセージをバッファリングする期間。6.3.1 のデフォルトは `infinity` です。これは Pulsar トピックの保持期間設定ではありません。
    - **Message Key**：Pulsar メッセージキー。プレーン文字列またはプレースホルダー（${var}）を含む文字列を入力します。
    - **Message Value**：MQTT ペイロードを送信するために `${payload}` を入力します。

11. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。プライマリシンクがメッセージ処理に失敗した場合にトリガーされます。詳細は [Fallback Actions](delivery.md#fallback-actions) を参照してください。

12. 詳細設定（任意）：[Advanced Configurations](data-bridge-pulsar.md#producer-settings) を参照してください。

13. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターが Pulsar サーバーに接続できるかテストできます。

14. **Create** ボタンをクリックしてシンク設定を完了します。新しいシンクが **Action Outputs** に追加されます。

15. **Create Rule** ページに戻り、設定内容を確認します。**Create** ボタンをクリックしてルールを生成します。

## 配信の検証

1. Docker ホストのターミナルで、パブリッシュ前にコンシューマーを起動します。

   ```bash
   docker exec -it pulsar bin/pulsar-client consume -n 0 -s emqx-docs-check persistent://public/default/my-topic
   ```

2. MQTT クライアントマシンの別ターミナルでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"pulsar-001","temperature":25.6}'
   ```

   コンシューマーがメッセージ内容に `pulsar-001` を表示することを確認してください。Ctrl+C でコンシューマーを停止します。

## プロデューサー設定

EMQX 6.3.3 以降、Pulsar コネクターは内部のヘルスチェック呼び出しに `resource_opts.health_check_timeout` を使用します。デフォルトは 10 秒です。

以下のリソースオプションはチェックスケジュールと起動時待機時間を制御します。

| 設定キー | 適用対象 | 説明 | デフォルト |
| --- | --- | --- | --- |
| `resource_opts.health_check_interval` | コネクターおよびシンク | ヘルスチェック間隔 | `15s` |
| `resource_opts.start_timeout` | コネクター | 起動時にコネクターが正常になるまでの最大待機時間 | `5s` |

| パラメータ | 意味 | デフォルト |
| --- | --- | --- |
| `batch_size` | Pulsar メッセージにバッチングする最大リクエスト数 | `100` |
| `buffer` | プロデューサーメッセージバッファの設定。EMQX が送信すべきメッセージ数が Pulsar の処理能力を超えた場合や Pulsar がダウンしている場合のバッファリング方法を指定 | `—` |
| `compression` | 圧縮方式 | `no_compression` |
| `max_batch_bytes` | Pulsar メッセージバッチで収集可能な最大バイト数。Pulsar エンコーディングのオーバーヘッドを考慮し、ブローカーのメッセージサイズ制限内に収める。単一メッセージが制限を超える場合でも単一要素バッチとして送信される | `900KB` |
| `max_inflight` | プロデューサーが各パーティションに送信できるメッセージバッチの最大数。これを超えると受領待ちとなる。値を大きくするとスループットが向上する可能性あり | `10` |
| `message` | Pulsar メッセージのレンダリングテンプレート | `—` |
| `pulsar_topic` | Pulsar トピック名 | `—` |
| `retention_period` | Pulsar ブローカーとの接続がない間にメッセージをバッファリングする期間。長いほどメモリやディスク使用量が増加 | `infinity` |
| `send_buffer` | ソケット送信バッファの微調整。デフォルトは高スループット向けに調整済み | `1MB` |
| `strategy` | パーティション戦略。プロデューサーがメッセージを Pulsar のパーティションに振り分ける方法。`random`：ランダムにパーティション選択、`roundrobin`：順番にパーティション選択、`key_dispatch`：バッチ内最初のメッセージの Pulsar メッセージキーのハッシュでパーティション決定 | `random` |
| `resource_opts.query_mode` | 非同期リクエストは `async`、Pulsar の受領確認を待つ場合は `sync` を使用 | `async` |
| `sync_timeout` | 同期パブリッシュ時に Pulsar の受領確認を待つ最大時間 | `3s` |

| パラメータ | 意味 | デフォルト |
| --- | --- | --- |
| `memory_overload_protection` | バッファモードがメモリの場合に適用。高メモリ圧迫時に古いバッファメッセージを削除する。高メモリ閾値は設定 sysmon.os.sysmem_high_watermark で定義。Linux のみ有効 | `false` |
| `mode` | メッセージバッファモード。`memory`：メモリに全メッセージをバッファ。EMQX ノード再起動でメッセージは失われる。`disk`：ディスクに全メッセージをバッファ。ノード再起動後もメッセージが保持される。`hybrid`：最初はメモリにバッファし、一定サイズ（segment_bytes 設定）を超えるとディスクにオフロード。メモリモード同様、ノード再起動でメッセージは失われる | `memory` |
| `per_partition_limit` | 各 Pulsar パーティションにバッファ可能なバイト数の上限。この制限を超えると古いメッセージが削除され、新しいメッセージのバッファリング用のクレジットが確保される | `256MB` |
| `segment_bytes` | バッファモードが `disk` または `hybrid` の場合に適用。ディスク上のバッファファイル1つのサイズを指定 | `100MB` |

## レコードが届かない場合

ルールのマッチ数と失敗数、アクションのステータスおよびエラー詳細を確認してください。マッチしない場合は MQTT トピックが SQL フィルターと異なっている可能性があります。マッチしているが配信されない場合は、宛先名、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認してください。原因を修正後、新しいテストIDでパブリッシュし、Pulsar で確認してください。Connected ステータスだけでは配信成功を保証しません。

## クリーンアップ

まずテストルールを無効化し、その後アクションとこのテストでのみ使用したコネクターを削除してください。共有の宛先や認証情報は他のアプリケーションで使用されている場合があるため削除しないでください。検証後はローカルのテストコンテナを停止してください。クラウドリソースは削除するまで課金が継続する可能性があります。

## 配信および失敗時の挙動

[配信、バッファリング、リトライ、フォールバックアクション](delivery.md) を確認してください。MQTT のパブリッシュ成功は、宛先による受理やアプリケーションによる消費とは異なるチェックポイントです。リトライ、重複、容量制限、復旧をこれらの境界で考慮してください。
