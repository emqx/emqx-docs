---
description: "t/# のメッセージを persistent://public/default/my-topic に書き込み、Pulsar からレコードを受信します。"
---

# MQTT メッセージを Apache Pulsar に送信する

`t/#` のメッセージを `persistent://public/default/my-topic` に書き込み、Pulsar からレコードを受信します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- Pulsar サービス、その認証情報、対象トピックへのプロデュース権限を用意します。専用のテスト送信先と、そのアクセス権を持つ認証情報を使用します。
- このデータ統合を実行するすべての EMQX ノードから接続できるようにします。コネクター内の `127.0.0.1` は、その EMQX ノードまたはコンテナを指します。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホスト上のサービスの場合はコンテナからアクセスできるアドレスを使用します。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドは、そのマシンから EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。異なる場合は、使用するリスナーのアドレス、TLS 設定、認証情報を指定してください。

<a id="prepare-apache-pulsar"></a>

## Apache Pulsar を準備する

EMQX を設定する前に、Pulsar のデプロイメントを用意し、送信先トピックを作成します。

<a id="install-pulsar"></a>

### Pulsar をインストールする

Docker で Pulsar を実行します。

```bash
docker run --rm -it -p 127.0.0.1:6650:6650 --name pulsar apachepulsar/pulsar:2.11.0 bin/pulsar standalone -nfw -nss
```

詳細な操作手順は [Pulsar ドキュメントのクイックスタート](https://pulsar.apache.org/docs/2.11.x/getting-started-home/)を参照してください。

<a id="create-pulsar-topic"></a>

### Pulsar トピックを作成する

EMQX でデータ統合を作成する前に、関連する Pulsar トピックを作成してください。以下のコマンドを使用して、Pulsar の `public` テナント、`default` 名前空間に 1 パーティションのトピック `my-topic` を作成します。

```bash
docker exec -it pulsar bin/pulsar-admin topics create-partitioned-topic persistent://public/default/my-topic -p 1
```

<a id="create-a-connector"></a>

## コネクターの作成

以下の手順は EMQX と Pulsar の両方がローカルマシンで実行されていることを前提としています。Pulsar と EMQX がリモートで動作している場合は、設定を適宜調整してください。

1. EMQX ダッシュボードに入り、**Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで **Pulsar** を選択し、**Next** をクリックします。
4. **Configuration** ステップで以下の情報を設定します。
   - コネクター名を入力します。大文字、小文字、数字の組み合わせを使用します。例: `my_pulsar`。
   - **Bridge Role**: デフォルトでは `Producer` が選択されています。
   - Pulsar サーバーへの接続とメッセージ書き込みに関する情報を設定します。
     - **Servers**: `pulsar://localhost:6650` を入力します。Pulsar と EMQX がリモートで動作している場合は、設定を適宜調整してください。
     - **Authentication**: 認証方法として `none`、`Basic auth`、`token` のいずれかを選択します。`Basic auth` の場合、EMQX は `Username` と `Password` を `:` で連結して認証文字列を作成します。
     - **Enable TLS**: 暗号化された接続を確立する場合はトグルスイッチをオンにします。TLS 接続に関する詳細は [外部リソースへのアクセス用 TLS](https://docs.emqx.com/en/emqx/latest/guides/network/overview.html#tls-for-external-resource-access)を参照してください。
5. 詳細設定 (任意): [詳細設定](data-bridge-pulsar.md#producer-settings)を参照してください。
6. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターが Pulsar サーバーに接続できるか確認できます。
7. 下部の **Create** ボタンをクリックしてコネクターの作成を完了します。ポップアップダイアログで **Back to Connector List** をクリックするか、**Create Rule** をクリックしてルールと Sink を作成し、Pulsar に転送するデータを指定します。詳細な手順は [Pulsar Sink を使用したルールの作成](#create-a-rule-with-pulsar-sink)を参照してください。

<a id="create-a-rule-with-pulsar-sink"></a>

## Pulsar Sink を使用したルールの作成

1. EMQX ダッシュボードに移動し、**Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID を入力します。例: `my_rule`。

4. トピック `t/#` の MQTT メッセージを Pulsar に保存する場合は、**SQL Editor** に以下の文を入力します。

   注: 独自の SQL 構文を指定する場合、Sink で必要なすべてのフィールドが `SELECT` 部分に含まれていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. **+ Add Action** ボタンをクリックして、ルールによってトリガーされるアクションを定義します。このアクションにより、EMQX はルールで処理されたデータを Pulsar に送信します。

6. **Action Type** のドロップダウンリストから `Pulsar` を選択します。

7. **Action** ドロップダウンはデフォルトの `Create Action` のままにします。既存の Sink を選択することもできます。この例では新しい Sink を作成します。

8. Sink の名前を入力します。名前は大文字、小文字、数字の組み合わせにします。

9. **Connector** ドロップダウンから先ほど作成した `my_pulsar` を選択します。ドロップダウンの隣のボタンをクリックして新しいコネクターを作成することもできます。設定パラメーターは[コネクターの作成](#create-a-connector)を参照してください。

10. Sink の以下のオプションを設定します。

    - **Pulsar Topic Name**: 先ほど作成した Pulsar トピック `persistent://public/default/my-topic` を入力します。変数はサポートされません。
    - **Partition Strategy**: プロデューサーが Pulsar パーティションにメッセージを振り分ける方法として `random`、`roundrobin`、`key_dispatch` のいずれかを選択します。
    - **Compression**: Pulsar メッセージ内のレコードの圧縮および展開に圧縮アルゴリズムを使用するか、どのアルゴリズムを使用するかを指定します。選択肢は `no_compression`、`snappy`、`zlib` です。
    - **Retention Period**: Pulsar との接続が切断されている間に EMQX がメッセージをバッファリングする期間。6.3.1 のデフォルトは `infinity` です。Pulsar トピックの保持期間とは別の設定です。

    - **Message Key**: Pulsar メッセージキー。固定文字列、またはプレースホルダー (${var}) を含む文字列を入力します。
    - **Message Value**: MQTT ペイロードを送信するには `${payload}` を入力します。

11. **Fallback Actions (任意)**: メッセージ配信の失敗時の信頼性を向上させるため、1 つ以上のフォールバックアクションを定義できます。メイン Sink がメッセージの処理に失敗すると、これらのアクションがトリガーされます。詳細は [フォールバックアクション](delivery.md#fallback-actions)を参照してください。

12. **詳細設定 (任意)**: [詳細設定](data-bridge-pulsar.md#producer-settings)を参照してください。

13. **Create** をクリックする前に **Test Connectivity** をクリックしてコネクターが Pulsar サーバーに接続できることを確認できます。

14. **Create** ボタンをクリックして Sink の設定を完了します。新しい Sink が **Action Outputs** に追加されます。

15. **Create Rule** ページに戻り、設定情報を確認します。**Create** ボタンをクリックしてルールを作成します。

<a id="verify-delivery"></a>

## 配信を確認する

1. Docker ホストのターミナルで、パブリッシュの**前に**コンシューマーを起動します。

   ```bash
   docker exec -it pulsar bin/pulsar-client consume -n 0 -s emqx-docs-check persistent://public/default/my-topic
   ```

2. MQTT クライアントマシンの別のターミナルでパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"pulsar-001","temperature":25.6}'
   ```

   コンシューマーがメッセージ内容に `pulsar-001` を出力することを確認します。Ctrl+C でコンシューマーを停止します。

<a id="producer-settings"></a>

## プロデューサーの設定

EMQX 6.3.3 以降、Pulsar コネクターは内部のヘルスチェック呼び出しに `resource_opts.health_check_timeout` を使用します。デフォルトは 10 秒です。

以下のリソースオプションはチェック間隔と起動時の待機時間を制御します。

| 設定キー | 適用対象 | 説明 | デフォルト |
| --- | --- | --- | --- |
| `resource_opts.health_check_interval` | コネクターと Sink | ヘルスチェックの間隔。 | `15s` |
| `resource_opts.start_timeout` | コネクター | 起動時にコネクターが正常になるまで待機する最大時間。 | `5s` |

| パラメーター | 意味 | デフォルト |
| --- | --- | --- |
| `batch_size` | 1 つの Pulsar メッセージにまとめる個別リクエストの最大数。 | `100` |
| `buffer` | プロデューサーのメッセージバッファを設定します。EMQX の送信メッセージ数が Pulsar の処理能力を超える場合、または Pulsar が停止している場合のバッファリング方法を指定します。 | `—` |
| `compression` | 圧縮方式。 | `no_compression` |
| `max_batch_bytes` | Pulsar メッセージのバッチにまとめる最大バイト数。ブローカーのメッセージサイズ制限内で Pulsar のエンコード用の余裕を確保してください。単一メッセージが制限を超えていても送信されます (1 要素のバッチとして)。 | `900KB` |
| `max_inflight` | プロデューサーが受信確認を待たずに各パーティションへ送信できるメッセージバッチの最大数。値を増やすとスループットを向上できる場合があります。 | `10` |
| `message` | Pulsar メッセージを生成するテンプレート。 | `—` |
| `pulsar_topic` | Pulsar トピック名。 | `—` |
| `retention_period` | Pulsar ブローカーと接続されていない間にメッセージをバッファリングする期間。長くするとメモリやディスクの使用量が増加します。 | `infinity` |
| `send_buffer` | ソケット送信バッファを調整します。デフォルト値は高スループット向けに調整されています。 | `1MB` |
| `strategy` | プロデューサーがメッセージを Pulsar パーティションに振り分ける方法。random: メッセージごとにランダムにパーティションを選択。roundrobin: メッセージごとに利用可能なプロデューサーを順番に選択。key_dispatch: バッチの最初のメッセージの Pulsar メッセージキーをパーティション番号にハッシュ化。 | `random` |
| `resource_opts.query_mode` | 非同期リクエストには `async`、Pulsar の受信確認を待つ場合は `sync` を使用します。 | `async` |
| `sync_timeout` | 同期パブリッシュ時に Pulsar の受信確認を待つ最大時間。 | `3s` |

| パラメーター | 意味 | デフォルト |
| --- | --- | --- |
| `memory_overload_protection` | メモリバッファモードに適用されます。メモリ負荷が高い場合、EMQX は古いバッファ済みメッセージを破棄します。高メモリのしきい値は sysmon.os.sysmem_high_watermark 設定で定義します。この設定は Linux でのみ機能します。 | `false` |
| `mode` | メッセージのバッファモード。memory: すべてのメッセージをメモリに保持し、EMQX ノードの再起動時に失われます。disk: すべてのメッセージをディスクに保持し、ノードの再起動後も保持されます。hybrid: 最初にメモリに保持し、一定の上限 (詳しくは segment_bytes 設定を参照) に達するとディスクへの書き出しを開始します。memory モードと同様、EMQX ノードの再起動時にメッセージが失われます。 | `memory` |
| `per_partition_limit` | Pulsar パーティションごとにバッファリングできるバイト数。この制限を超えると、新しいメッセージ用の空き容量を確保するため古いメッセージが破棄されます。 | `256MB` |
| `segment_bytes` | disk または hybrid バッファモードに適用されます。ディスク上の各バッファファイルのサイズを指定します。 | `100MB` |

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ数と失敗数のカウンターを確認し、次にアクションの状態とエラー詳細を確認します。マッチしない場合は通常、MQTT トピックと SQL のフィルターが一致していません。マッチしても配信されない場合は、送信先の名前、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認します。原因を修正してから**新しい**テスト ID をパブリッシュし、Pulsar で確認してください。Connected 状態だけでは配信を確認できません。

<a id="clean-up"></a>

## クリーンアップ

まずテストルールを無効にし、次にアクションと、このテスト専用のコネクターを削除します。作成したテストレコードやリソースのみを削除し、他のアプリケーションで使用する共有の送信先と認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除されるまで課金が続く場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と失敗時の動作

[配信、バッファリング、再試行、フォールバックアクション](delivery.md)を参照してください。MQTT のパブリッシュ成功、送信先による受け入れ、アプリケーションによる消費はそれぞれ別の確認ポイントです。これらの境界における再試行、重複、容量制限、復旧を考慮してください。
