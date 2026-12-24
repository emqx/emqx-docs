# EMQX 5.8 における非互換変更点

## e5.8.12

- [#18973](https://github.com/emqx/emqx/pull/18973) `mqtt.max_connect_user_properties` を追加しました。これは、CONNECT プロパティおよび Will プロパティで個別に受け入れられる MQTT v5 のユーザープロパティペアの数を制限します。デフォルトは100で、制限を無効にするには `infinity` に設定してください。

- [#19454](https://github.com/emqx/emqx/pull/19454) `rpc.insecure_fallback` のデフォルト値を `true` から `false` に変更しました。

  クラスターのノードは、バックプレーン（RPC）接続をチャレンジレスポンスハンドシェイクで認証します。フォールバックはこのハンドシェイクが失敗した場合に Erlang クッキーをピアに送信し、5.3.0 より古い EMQX リリースとクラスタリングするために存在していました。

  すべてのノードが 5.3.0 以降を実行しているクラスターには影響ありません。5.3.0 より古いノードとクラスタリングする場合は、すべてのノードで明示的に `rpc.insecure_fallback = true` を設定してください。フォールバックを使用するたびにノードが警告をログに記録するため、アップグレード前にノードログで `gen_rpc_insecure_fallback` を確認してください。

- [#20192](https://github.com/emqx/emqx/pull/20192) `plugins.install_dir` の変更にはノードの再起動が必要になりました。設定ファイルまたは `EMQX_PLUGINS__INSTALL_DIR` でディレクトリを設定し、ノードを再起動してください。クラスター設定の更新でこの設定を変更しようとすると、更新を開始したノードが拒否します。複製された更新を受け取ったノードは現在のディレクトリを保持し、警告をログに記録して他のプラグイン設定を適用します。

## e5.8.9

- [#16062](https://github.com/emqx/emqx/pull/16062) RocketMQ アクションが指定されたペイロードテンプレートを無視し、ルール出力全体をレンダリングしてしまう問題を修正しました。

- [#16491](https://github.com/emqx/emqx/pull/16491) macOS 13 (Ventura) 向けパッケージのリリースを停止しました。

## e5.8.6

- [#14802](https://github.com/emqx/emqx/pull/14802) このバージョン以降、REST API またはダッシュボード経由でのプラグインインストールには明示的な許可が必要になりました。インストール前に以下の CLI コマンドで許可を取得してください。

  ```bash
  emqx ctl plugins allow NAME-VSN
  ```

  この変更により、不正なプラグインインストールを防ぎセキュリティが強化されます。API やダッシュボードでプラグインを管理するユーザーはワークフローを調整してください。

## e5.8.5

- [#14703](https://github.com/emqx/emqx/pull/14703) `force_shutdown.max_heap_size` の最大許容値を `128GB` に変更しました。以前に 128GB を超える値に設定していた場合、アップグレード後の設定リロードや更新時に問題が発生する可能性があります。

## e5.8.4

- [#14360](https://github.com/emqx/emqx/pull/14360) Prometheus メトリクスの JSON 形式リクエスト時、`client` トップレベルキーは単一の JSON オブジェクトではなく常に JSON オブジェクトの配列になります。この変更により監視ツールの処理に影響が出る可能性があります。

- [#14370](https://github.com/emqx/emqx/pull/14370) IoTDB データ統合の設定変更：

  - 自己記述型テンプレートを廃止しました。EMQX は設定されたデータテンプレートのみを処理し、メッセージペイロードからテンプレートを抽出しなくなりました。
  
  - 各 MQTT メッセージは単一の `payload` のみを持つことが可能で、ペイロードの配列はサポートされなくなりました。その結果、MQTT メッセージは単一またはバッチ挿入の単一の原子的な挿入操作として IoTDB に処理されます。1つの MQTT メッセージから複数の IoTDB 操作を生成することはできません。
  
  - `data type` はテンプレート値ではなくプレーンな値として扱われます。
  
  - REST API ドライバーは IoTDB 1.3.x 以降のみをサポートします。
  
  - Thrift ドライバーは「バッチ」モードをサポートします。
  
    **重要**: バッチモードでタイムスタンプの重複を防ぐため、MQTT メッセージのタイムスタンプ（`${timestamp}`）を使用するか、ペイロードに時間フィールド（例：`${payload.time}`）を含めることを推奨します。

## e5.8.3

- [#14305](https://github.com/emqx/emqx/pull/14305) 認証におけるハッシュアルゴリズム `MD4`、`MD5`、`RIPEMD-160` のサポートを廃止しました。これらは [NIST Secure Hash Standard](https://www.nist.gov/publications/secure-hash-standard) に準拠していません。

## e5.8.2

- [#14004](https://github.com/emqx/emqx/pull/14004) クラスターリンクにおいて、`topics` 設定内の重複するトピックフィルターが原因でクロスクラスターのメッセージルーティングが不整合かつ不完全になる問題を修正しました。各トピックフィルターは個別に処理されるため、`topics` 設定内で冗長なトピックフィルター（例：`t/1` と `t/+`）は無効とみなされます。このような設定が検出されるとリンクは起動に失敗します。

- [#14015](https://github.com/emqx/emqx/pull/14015) 動的トピック（プレースホルダーを含むトピック）を持つ Kafka/Confluent/Azure Event Hub のプロデューサーはディスクバッファリングをサポートしなくなりました。現在はメモリモードとハイブリッドモードのみがサポートされています。

- [#14106](https://github.com/emqx/emqx/pull/14106) 単一の Kafka コンシューマーコネクター内で同じ Kafka トピックを複数回含むソースを禁止するバリデーションを追加しました。トピックを繰り返したい場合は、新しいコネクターとソースを作成してください。

## e5.8.1

- [#13792](https://github.com/emqx/emqx/pull/13792) `until` 値なしで作成された禁止アイテムのデフォルト有効期限を `infinity` に変更しました（以前は最大1年に制限されていました）。

- [#13742](https://github.com/emqx/emqx/pull/13742) クライアントがトピック `#` または `+` をサブスクライブした際に、`$` で始まるトピックの保持メッセージを受信する問題を修正しました。

  この修正は [MQTT-4.7.2-1](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Toc3901246) の要件を満たしています。

## e5.8.0

- [#13080](https://github.com/emqx/emqx/pull/13080) `mqtt.retry_interval` のデフォルト値を 30秒から `infinity` に変更しました。

  これまでは EMQX がデフォルトで30秒ごとにメッセージ配信を自動再試行していましたが、新しいデフォルトでは自動再試行を行いません。この変更は MQTT 仕様に準拠しており、セッション内でのメッセージ配信再試行は一般的に推奨されていません。

  再試行機能に依存しているユーザーのために、特定の再試行間隔を設定するオプションは引き続き利用可能です。

- [#13190](https://github.com/emqx/emqx/pull/13190) CentOS 7 および Ubuntu 18 向けリリースのサポートを終了しました。これらの OS はサポート終了のため、EMQX はこれらのビルドを提供しません。

- [#13248](https://github.com/emqx/emqx/pull/13248) `builtin` 耐久ストレージバックエンドを廃止し、柔軟性とスケーラビリティを向上させるために以下の2つの新バックエンドに置き換えました：

  - **`builtin_local`**：レプリケーションをサポートしない耐久ストレージバックエンドで、シングルノード展開に適しています。オープンソース版とエンタープライズ版の両方で利用可能ですが、マルチノードクラスターには対応していません。
  - **`builtin_raft`**：Raft コンセンサスアルゴリズムを利用した耐久ストレージバックエンドで、複数ノード間のデータレプリケーションを提供します。エンタープライズ版限定で利用可能で、データ耐久性とフォールトトレランスを強化します。

  また、以下の Prometheus メトリクス名を機能をより正確に反映するように変更しました：

  - `emqx_ds_egress_batches` → `emqx_ds_buffer_batches`
  - `emqx_ds_egress_batches_retry` → `emqx_ds_buffer_batches_retry`
  - `emqx_ds_egress_batches_failed` → `emqx_ds_buffer_batches_failed`
  - `emqx_ds_egress_messages` → `emqx_ds_buffer_messages`
  - `emqx_ds_egress_bytes` → `emqx_ds_buffer_bytes`
  - `emqx_ds_egress_flush_time` → `emqx_ds_buffer_flush_time`

- [#13526](https://github.com/emqx/emqx/pull/13526) オープンソース版から Core-replicant 機能を削除しました。5.8 以降、オープンソース版のすべてのノードは Core ロールで動作します。この変更はエンタープライズ版には影響せず、Core-replicant 機能は引き続き利用可能です。また、不要となった `cluster.core_nodes` 設定パラメータも削除しました。

- [#13372](https://github.com/emqx/emqx/pull/13372) ゲートウェイで受け入れ可能な接続数がライセンス条件により制御されるようになり、許可された接続数の制限に準拠するようになりました。
