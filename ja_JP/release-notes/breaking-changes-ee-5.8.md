# EMQX 5.8 の互換性のない変更点

## e5.8.12

- [#18973](https://github.com/emqx/emqx/pull/18973) `mqtt.max_connect_user_properties` を追加しました。これは、CONNECT プロパティおよび Will プロパティで個別に受け入れられる MQTT v5 のユーザープロパティペアの数を制限します。デフォルトは 100 で、制限を無効にするには `infinity` に設定してください。

- [#19454](https://github.com/emqx/emqx/pull/19454) `rpc.insecure_fallback` のデフォルト値を `true` から `false` に変更しました。

  クラスターのノードは、バックプレーン（RPC）接続をチャレンジレスポンスハンドシェイクで認証します。フォールバックはそのハンドシェイクが失敗した場合に Erlang クッキーをピアに送信します。この機能は、チャレンジレスポンスハンドシェイクに対応していない EMQX 5.3.0 未満のリリースとのクラスタリングのために存在していました。

  すべてのノードが 5.3.0 以降を実行しているクラスターには影響ありません。5.3.0 未満のノードとクラスタリングする場合は、すべてのノードで明示的に `rpc.insecure_fallback = true` を設定してください。フォールバックを使用するたびにノードは警告をログに記録するため、アップグレード前にノードログで `gen_rpc_insecure_fallback` を確認してください。

- [#20192](https://github.com/emqx/emqx/pull/20192) `plugins.install_dir` の変更にはノードの再起動が必要です。設定ファイルまたは `EMQX_PLUGINS__INSTALL_DIR` でディレクトリを設定し、ノードを再起動してください。クラスター設定の更新でこの設定を変更しようとすると、更新を開始したノードが拒否します。複製された更新を受け取ったノードは現在のディレクトリを保持し、警告をログに記録した上で他のプラグイン設定を適用します。

## e5.8.9

- [#16062](https://github.com/emqx/emqx/pull/16062) RocketMQ アクションが指定されたペイロードテンプレートを無視し、ルールの出力全体をレンダリングしてしまう問題を修正しました。

- [#16491](https://github.com/emqx/emqx/pull/16491) macOS 13 (Ventura) 向けパッケージのリリースを終了しました。

## e5.8.6

- [#14802](https://github.com/emqx/emqx/pull/14802) このバージョン以降、REST API またはダッシュボード経由でのプラグインインストールには明示的な許可が必要になりました。インストール前に以下の CLI コマンドで許可を取得してください。

  ```bash
  emqx ctl plugins allow NAME-VSN
  ```

  この変更は、無許可のプラグインインストールを防ぐことでセキュリティを強化します。API やダッシュボードでプラグインを管理するユーザーはワークフローの調整が必要です。

## e5.8.5

- [#14703](https://github.com/emqx/emqx/pull/14703) `force_shutdown.max_heap_size` の最大許容値を `128GB` に変更しました。以前に 128GB を超える値に設定していた場合、アップグレード後の設定リロードや更新時に問題が発生する可能性があります。

## e5.8.4

- [#14360](https://github.com/emqx/emqx/pull/14360) Prometheus メトリクスの JSON 形式リクエスト時に、`client` トップレベルキーが常に JSON オブジェクトの配列となるよう変更しました。単一の JSON オブジェクトではなくなります。この変更により監視ツールの処理に影響が出る可能性があります。

- [#14370](https://github.com/emqx/emqx/pull/14370) IoTDB データ統合の設定変更：

  - セルフディスクリビングテンプレートを廃止しました。EMQX は今後、設定されたデータテンプレートのみを使用し、メッセージペイロードからテンプレートを抽出しません。
  
  - 各 MQTT メッセージは単一の `payload` のみを持つことが可能となり、ペイロードの配列はサポートされなくなりました。その結果、MQTT メッセージは単一またはバッチ挿入の単一原子操作として IoTDB に処理されます。1つの MQTT メッセージから複数の IoTDB 操作を生成することはできません。
  
  - `data type` はテンプレート値ではなくプレーンな値として扱われます。
  
  - REST API ドライバーは IoTDB 1.3.x 以降のみをサポートします。
  
  - Thrift ドライバーは「バッチ」モードをサポートします。
  
    **重要**：バッチモードでタイムスタンプの重複を防ぐために、MQTT メッセージのタイムスタンプ（`${timestamp}`）を使用するか、ペイロードに時間フィールド（例：`${payload.time}`）を含めることを推奨します。

## e5.8.3

- [#14305](https://github.com/emqx/emqx/pull/14305) 認証でのハッシュアルゴリズム `MD4`、`MD5`、`RIPEMD-160` のサポートを削除しました。これらは [NIST Secure Hash Standard](https://www.nist.gov/publications/secure-hash-standard) に準拠していません。

## e5.8.2

- [#14004](https://github.com/emqx/emqx/pull/14004) クラスターリンクの `topics` 設定で重複するトピックフィルターがあると、クロスクラスターのメッセージルーティングが不整合かつ不完全になる問題を修正しました。各トピックフィルターは個別に処理されるため、`topics` 設定内で冗長なトピックフィルター（例：`t/1` と `t/+`）は無効とみなされます。そのような設定が検出されるとリンクは起動に失敗します。

- [#14015](https://github.com/emqx/emqx/pull/14015) 動的トピック（プレースホルダーを含むトピック）を使用する Kafka/Confluent/Azure Event Hub のパブリッシャーはディスクバッファリングをサポートしなくなりました。現在はメモリモードとハイブリッドモードのみサポートしています。

- [#14106](https://github.com/emqx/emqx/pull/14106) 単一の Kafka コンシューマーコネクターに同じ Kafka トピックを持つソースが複数含まれることを禁止するバリデーションを追加しました。トピックを繰り返したい場合は、新しいコネクターとソースを作成してください。

## e5.8.1

- [#13792](https://github.com/emqx/emqx/pull/13792) `until` 値なしで作成された禁止アイテムのデフォルト有効期限を `infinity` に変更しました（以前は最大 1 年に制限されていました）。

- [#13742](https://github.com/emqx/emqx/pull/13742) クライアントが `#` または `+` でサブスクライブした際に、`$` で始まるトピックの保持メッセージを受信してしまう問題を修正しました。

  この修正は [MQTT-4.7.2-1](https://docs.oasis-open.org/mqtt/mqtt/v5.0/os/mqtt-v5.0-os.html#_Toc3901246) の要件を満たしています。

## e5.8.0

- [#13080](https://github.com/emqx/emqx/pull/13080) `mqtt.retry_interval` のデフォルト値を 30 秒から `infinity` に変更しました。

  これまでは EMQX がデフォルトで 30 秒ごとにメッセージ配信を自動リトライしていましたが、新しいデフォルトでは自動リトライを行いません。この変更は、MQTT 仕様がセッション内でのメッセージ配信リトライを一般的に推奨していないことに合わせたものです。

  リトライ機能に依存しているユーザーのために、特定のリトライ間隔を設定する機能は引き続き利用可能です。

- [#13190](https://github.com/emqx/emqx/pull/13190) CentOS 7 および Ubuntu 18 向けリリースのサポートを終了しました。これらの OS はサポート終了のため、EMQX はビルドを提供しません。

- [#13248](https://github.com/emqx/emqx/pull/13248) `builtin` の耐久ストレージバックエンドを廃止し、柔軟性とスケーラビリティを向上させるために以下の新しいバックエンドを導入しました：

  - **`builtin_local`**：レプリケーションをサポートしない耐久ストレージバックエンドで、単一ノード展開に適しています。オープンソース版とエンタープライズ版の両方で利用可能ですが、マルチノードクラスターには対応していません。
  - **`builtin_raft`**：Raft コンセンサスアルゴリズムを利用した耐久ストレージバックエンドで、複数ノード間でデータをレプリケートします。エンタープライズ版専用で、データの耐久性とフォールトトレランスを強化します。

  また、以下の Prometheus メトリクス名が機能をより正確に反映するように変更されました：

  - `emqx_ds_egress_batches` → `emqx_ds_buffer_batches`
  - `emqx_ds_egress_batches_retry` → `emqx_ds_buffer_batches_retry`
  - `emqx_ds_egress_batches_failed` → `emqx_ds_buffer_batches_failed`
  - `emqx_ds_egress_messages` → `emqx_ds_buffer_messages`
  - `emqx_ds_egress_bytes` → `emqx_ds_buffer_bytes`
  - `emqx_ds_egress_flush_time` → `emqx_ds_buffer_flush_time`

- [#13526](https://github.com/emqx/emqx/pull/13526) オープンソース版から Core-replicant 機能を削除しました。5.8 以降、オープンソース版のすべてのノードは Core ロールで動作します。この変更はエンタープライズ版には影響せず、Core-replicant 機能は引き続き利用可能です。また、不要となった `cluster.core_nodes` 設定パラメータも削除しました。

- [#13372](https://github.com/emqx/emqx/pull/13372) ゲートウェイが受け入れる接続数はライセンス条件に従うようになり、許可された接続数の制限を遵守します。
