# EMQX 5.8 の非互換変更点

## e5.8.12

- [#18973](https://github.com/emqx/emqx/pull/18973) `mqtt.max_connect_user_properties` を追加しました。これは MQTT v5 の CONNECT プロパティおよび Will プロパティで受け入れられるユーザープロパティペアの数を個別に制限します。デフォルトは 100 で、制限を無効にするには `infinity` に設定してください。

- [#19454](https://github.com/emqx/emqx/pull/19454) `rpc.insecure_fallback` のデフォルト値を `true` から `false` に変更しました。

  クラスターのノードはバックプレーン（RPC）接続をチャレンジレスポンスハンドシェイクで認証します。フォールバックはそのハンドシェイクが失敗した場合に Erlang cookie をピアに送信し、5.3.0 より前の EMQX リリースとクラスタリングするために存在していました。

  すべてのノードが 5.3.0 以降を実行しているクラスターには影響ありません。5.3.0 より古いノードとクラスタリングする場合は、すべてのノードで明示的に `rpc.insecure_fallback = true` を設定してください。フォールバックを使用するたびにノードは警告をログに記録するため、アップグレード前にノードログで `gen_rpc_insecure_fallback` を確認してください。

- [#20192](https://github.com/emqx/emqx/pull/20192) `plugins.install_dir` の変更にはノードの再起動が必要になりました。設定ファイルまたは `EMQX_PLUGINS__INSTALL_DIR` でディレクトリを設定し、ノードを再起動してください。クラスター設定の更新でこの設定を変更しようとすると、更新を開始したノードが拒否します。更新を受け取ったノードは現在のディレクトリを保持し、警告をログに記録して他のプラグイン設定を適用します。

## e5.8.9

- [#16062](https://github.com/emqx/emqx/pull/16062) RocketMQ アクションが指定されたペイロードテンプレートを無視し、ルール出力全体をレンダリングしていた問題を修正しました。

- [#16491](https://github.com/emqx/emqx/pull/16491) macOS 13 (Ventura) 向けパッケージのリリースを停止しました。

## e5.8.6

- [#14802](https://github.com/emqx/emqx/pull/14802) このバージョン以降、REST API またはダッシュボード経由でのプラグインインストールには明示的な許可が必要になりました。インストール前に以下の CLI コマンドで許可を取得してください。

  ```bash
  emqx ctl plugins allow NAME-VSN
  ```

  この変更は不正なプラグインインストールを防止し、セキュリティを強化します。API やダッシュボードでプラグインを管理するユーザーはワークフローを調整する必要があります。

## e5.8.5

- [#14703](https://github.com/emqx/emqx/pull/14703) `force_shutdown.max_heap_size` の最大許容値を `128GB` に変更しました。以前にこれを超える値に設定していた場合、アップグレード後の設定リロードや更新時に問題が発生する可能性があります。

## e5.8.4

- [#14360](https://github.com/emqx/emqx/pull/14360) Prometheus メトリクスの JSON フォーマット要求時に、`client` トップレベルキーが常に JSON オブジェクトの配列となるよう変更しました。単一の JSON オブジェクトではなくなります。この変更により監視ツールの処理に影響が出る可能性があります。

- [#14370](https://github.com/emqx/emqx/pull/14370) IoTDB データ統合の設定変更:

  - セルフディスクリビングテンプレートを廃止しました。EMQX は設定されたデータテンプレートのみを使用し、メッセージペイロードからテンプレートを抽出しなくなりました。

  - 各 MQTT メッセージは単一の `payload` のみを持つことが可能で、ペイロードの配列はサポートされなくなりました。そのため、MQTT メッセージは単一またはバッチ挿入の単一の原子的挿入操作として IoTDB に処理されます。1つの MQTT メッセージから複数の IoTDB 操作を生成することはできません。

  - `data type` はテンプレート値ではなくプレーンな値として扱われます。

  - REST API ドライバーは IoTDB 1.3.x 以降のみをサポートします。

  - Thrift ドライバーは「バッチ」モードをサポートします。

    **重要**: バッチモードでタイムスタンプの重複を防ぐため、MQTT メッセージのタイムスタンプ（`${timestamp}`）を使用するか、ペイロードに時間フィールド（例：`${payload.time}`）を含めることを推奨します。

## e5.8.3

- [#14305](https://github.com/emqx/emqx/pull/14305) 認証から `MD4`、`MD5`、`RIPEMD-160` のハッシュアルゴリズムサポートを削除しました。これらは [NIST Secure Hash Standard](https://www.nist.gov/publications/secure-hash-standard) に準拠していません。

## e5.8.2

- [#14004](https://github.com/emqx/emqx/pull/14004) クラスターリンクの `topics` 設定でトピックフィルターが重複している場合にクロスクラスターのメッセージルーティングが不整合かつ不完全になる問題を修正しました。各トピックフィルターは個別に処理されるため、`topics` 設定内で冗長なトピックフィルター（例：`t/1` と `t/+`）は無効とみなされます。このような設定が検出されるとリンクは起動に失敗します。

- [#14015](https://github.com/emqx/emqx/pull/14015) 動的トピック（プレースホルダーを含むトピック）を持つ Kafka/Confluent/Azure Event Hub プロデューサーはディスクバッファリングをサポートしなくなりました。現在はメモリおよびハイブリッドモードのみサポートしています。

- [#14106](https://github.com/emqx/emqx/pull/14106) 単一の Kafka コンシューマーコネクター内で同じ Kafka トピックを複数のソースで繰り返すことを禁止するバリデーションを追加しました。トピックを繰り返したい場合は、新しいコネクターとソースを作成してください。

## e5.8.1

- [#13792](https://github.com/emqx/emqx/pull/13792) `until` 値なしで作成された禁止アイテムのデフォルト有効期限を `infinity`（無期限）に変更しました（以前は最大 1 年でした）。

- [#13742](https://github.com/emqx/emqx/pull/13742) クライアントが `#` または `+` でサブスクライブした際に、`$` で始まるトピックの保持メッセージを受信してしまう問題を修正しました。

  この修正は [MQTT-4.7.2-1](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Toc3901246) の要件を満たします。

## e5.8.0

- [#13080](https://github.com/emqx/emqx/pull/13080) `mqtt.retry_interval` のデフォルト値を 30 秒から `infinity` に変更しました。

  これまでは EMQX はデフォルトで 30 秒ごとにメッセージ配信を自動リトライしていましたが、新しいデフォルトでは自動リトライを行いません。この変更は MQTT 仕様に準拠したもので、セッション内でのメッセージ配信リトライは一般的に推奨されていません。

  リトライ機能を利用しているユーザーのために、特定のリトライ間隔を設定する機能は引き続き利用可能です。

- [#13190](https://github.com/emqx/emqx/pull/13190) CentOS 7 および Ubuntu 18 向けリリースのサポートを終了しました。これらの OS はサポート終了のため、ビルド提供を停止します。

- [#13248](https://github.com/emqx/emqx/pull/13248) `builtin` 永続化ストレージバックエンドを廃止し、柔軟性とスケーラビリティを向上させるために以下の新しいバックエンドを導入しました：

  - **`builtin_local`**：レプリケーションをサポートしない永続化ストレージバックエンドで、シングルノード展開に適しています。オープンソース版とエンタープライズ版の両方で利用可能ですが、マルチノードクラスターには対応していません。
  - **`builtin_raft`**：Raft コンセンサスアルゴリズムを利用したデータレプリケーション対応の永続化ストレージバックエンドで、エンタープライズ版限定で提供されます。データ耐久性とフォールトトレランスが強化されています。

  また、以下の Prometheus メトリクス名が機能をより正確に反映するように変更されました：

  - `emqx_ds_egress_batches` → `emqx_ds_buffer_batches`
  - `emqx_ds_egress_batches_retry` → `emqx_ds_buffer_batches_retry`
  - `emqx_ds_egress_batches_failed` → `emqx_ds_buffer_batches_failed`
  - `emqx_ds_egress_messages` → `emqx_ds_buffer_messages`
  - `emqx_ds_egress_bytes` → `emqx_ds_buffer_bytes`
  - `emqx_ds_egress_flush_time` → `emqx_ds_buffer_flush_time`

- [#13526](https://github.com/emqx/emqx/pull/13526) オープンソース版から Core-replicant 機能を削除しました。5.8 以降、オープンソース版のすべてのノードは Core ロールで動作します。この変更はエンタープライズ版には影響ありません。不要になった `cluster.core_nodes` 設定パラメータも削除されました。

- [#13372](https://github.com/emqx/emqx/pull/13372) ゲートウェイが受け入れる接続数はライセンス条件により管理されるようになり、許可された接続数制限に準拠します。
