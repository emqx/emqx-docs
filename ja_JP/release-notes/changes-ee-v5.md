# EMQX Enterprise Version 5

## 5.10.6

*リリース日: 2026-12-07*

### 概要

EMQX Enterprise 5.10.6では、アイドル状態のMQTT接続におけるメモリ使用量を削減し、クラスター分割後の共有サブスクリプションを復元し、プラグインおよびデータ統合のリカバリーを改善しました。Ubuntu 26.04用パッケージも追加されています。アップグレード前に、混在バージョンクラスター設定、CONNECTのUser Property制限、および遅延応答を受ける可能性のあるHTTPアクションを確認してください。

### アップグレードノート

- [#19454](https://github.com/emqx/emqx/pull/19454) クラスターに5.3.0未満のノードが含まれる場合、アップグレード前にログで `gen_rpc_insecure_fallback` を確認してください。`rpc.insecure_fallback` のデフォルトは現在 `false` です。古いピアを接続したままにする必要がある場合は、すべてのノードで明示的に `true` に設定してください。

- [#18983](https://github.com/emqx/emqx/pull/18983) MQTT 5クライアントはデフォルトでCONNECTプロパティに最大100組のUser Propertyペア、Willプロパティにさらに100組を送信できます。より多く必要な場合は、`mqtt.max_connect_user_properties` を調整するか `infinity` に設定してください。MQTTリスナーはCONNECTを最初のパケットとして要求するようになりました。

- [#19253](https://github.com/emqx/emqx/pull/19253) 長いリクエストタイムアウトを持つHTTPベースのコネクターでは、`max_inactive` を最長の期待応答時間以上に設定してください。HTTP接続に未処理のリクエストがある場合、EMQXは最後にリクエストを送信してから60秒と `max_inactive` の大きい方の時間が経過すると再接続を試みます。デフォルトのタイムアウト設定には影響しません。

- [#19716](https://github.com/emqx/emqx/pull/19716) [#20116](https://github.com/emqx/emqx/pull/20116) バンドルされたCA証明書を使用するアウトゴーイングHTTPSコネクターを確認してください。本リリースでは2026年10月20日版Mozilla CAセットに更新し、Hackneyの証明書パス検証も更新しました。特定の信頼アンカーが必要なコネクターでは `cacertfile` を明示的に設定してください。

- [#20156](https://github.com/emqx/emqx/pull/20156) 大きなHTTPヘッダーを送信するクライアントおよび統合を確認してください。ダッシュボード、REST API、WebSocketリスナーはデコード済みHTTP/2ヘッダーに32KBの制限を設け、HTTP/1.1リクエストで100行を超えるヘッダーにはHTTP 431を返します。この32KB制限はExHookおよびExProtoサーバーからのgRPC応答ヘッダーおよびトレーラーにも適用されます。

- [#20192](https://github.com/emqx/emqx/pull/20192) `plugins.install_dir` を変更するには、設定ファイルまたは `EMQX_PLUGINS__INSTALL_DIR` で設定し、ノードを再起動してください。

- [#19883](https://github.com/emqx/emqx/pull/19883) プロセス環境変数を読み取るルールSQLを `jq` に更新しました。`env` と `$ENV` は空のオブジェクトを返します。

- [#19030](https://github.com/emqx/emqx/pull/19030) [#19305](https://github.com/emqx/emqx/pull/19305) `GET /api/v5/configs` のプレーンテキストエクスポートにはグローバル管理者アカウントを使用し、バックアップファイルのダウンロードには管理者アカウントを使用します。ビューアーは編集済みJSON設定とバックアップファイルリストへのアクセスを維持します。

### 改善点

#### メモリとネットワーク

- [#19850](https://github.com/emqx/emqx/pull/19850) アイドル状態のMQTT接続は `mqtt.idle_timeout` の半分経過後にハイバネートし、3秒から15秒の範囲で制限されます。ハイバネート中の接続はキープアライブチェック間もスリープ状態を維持できます。キープアライブの有効期限タイミングは変更ありません。

- [#19750](https://github.com/emqx/emqx/pull/19750) [#19852](https://github.com/emqx/emqx/pull/19852) 定期的なグローバルガベージコレクションはデフォルトで15分ごとに実行されます。各スイープはCPUスパイクを抑えるため、間隔の前半に作業を分散します。`node.global_gc_interval` を `disabled` に設定すると無効化できます。

- [#19764](https://github.com/emqx/emqx/pull/19764) デフォルトのErlang分散およびクラスターRPCソケットバッファは1088KiBになりました。これにより、大きな読み込みの後に小さな読み込みが続く場合のメモリ保持が減少します。

#### プラグインとデプロイメント

- [#19106](https://github.com/emqx/emqx/pull/19106) [#19285](https://github.com/emqx/emqx/pull/19285) パブリッシュフックはプラグインがメッセージをパーシステンスしたことを報告可能になりました。HTTPパブリッシュAPIは、サブスクリプションが一致しなくてもHTTP 200とメッセージIDを返します。クラスターリンクはメッセージを保存したクラスター内でパーシステンス状態を保持します。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04用パッケージを追加しました。

### バグ修正

#### MQTTとクラスタリング

- [#20065](https://github.com/emqx/emqx/pull/20065) [#20142](https://github.com/emqx/emqx/pull/20142) ルーティングスキーマv3では、コアノード間のパーティションが解消された後に共有サブスクリプションが復元されます。EMQXはダウンまたはクラスターから離脱したノード上のメンバーへのメッセージ配信を停止し、クラスターを離脱したノードのメンバーおよび15分間ダウン状態のレプリカントノード上のメンバーを削除します。

- [#19147](https://github.com/emqx/emqx/pull/19147) [#20141](https://github.com/emqx/emqx/pull/20141) クライアントがスイープ中に切断してもセッションレジストリのクリーンアップは継続されます。ノード再起動直後に接続するクライアントも登録を保持し、同じクライアントIDの後続接続がセッションを引き継げます。

- [#19643](https://github.com/emqx/emqx/pull/19643) [#19730](https://github.com/emqx/emqx/pull/19730) [#20140](https://github.com/emqx/emqx/pull/20140) WebSocket接続は、完全なMQTTパケットに続く不完全または無効なパケットを含むフレームでパケット順序を保持します。EMQXは不正な可変長バイト整数とUser Propertiesを一貫して処理します。通常のセッション期限切れはエラーログを生成しなくなりました。

- [#20239](https://github.com/emqx/emqx/pull/20239) コアノードの参加・離脱やノードの正常シャットダウン時に発生する断続的なローカルルーティングシャードのクラッシュを修正しました。

- [#20029](https://github.com/emqx/emqx/pull/20029) [#20203](https://github.com/emqx/emqx/pull/20203) MQTT-SNはQoS -1のパブリッシュにゲートウェイ認証とパブリッシュ認可を適用します。クラスターリンクはルートレプリケーション操作を検証します。

- [#20124](https://github.com/emqx/emqx/pull/20124) [#20233](https://github.com/emqx/emqx/pull/20233) バンドルされたErlang/OTPを27.3.4.2-11に更新しました。JWT認証でJWKSを更新するような長時間実行プロセスに影響していたHTTPクライアントのメモリリークを修正し、Erlang外部形式デコードの信頼性を向上させました。

- [#19431](https://github.com/emqx/emqx/pull/19431) [#19989](https://github.com/emqx/emqx/pull/19989) [#20149](https://github.com/emqx/emqx/pull/20149) [#20194](https://github.com/emqx/emqx/pull/20194) QUICスタックを更新し、`gen_rpc` を3.5.4にアップグレードしてクラスターRPCのセキュリティを強化しました。

#### データ統合

- [#18976](https://github.com/emqx/emqx/pull/18976) [#19490](https://github.com/emqx/emqx/pull/19490) [#20111](https://github.com/emqx/emqx/pull/20111) GreptimeDBアクションは、恒久的に拒否された書き込みの再試行を停止します。バッチ内の一部メッセージがローカル変換に失敗した場合、EMQXは有効なポイントをGreptimeDBに送信し、変換に失敗した各メッセージのエラー理由を保持します。コネクターは引用符付き文字列、整数範囲、タグテンプレートを一貫して処理します。数値またはブールタグ列を文字列に変更する必要がある場合は、新しいメジャメントに書き込みます。GreptimeDBは既存タグ列の型変更をサポートしません。

- [#19534](https://github.com/emqx/emqx/pull/19534) [#19107](https://github.com/emqx/emqx/pull/19107) [#20061](https://github.com/emqx/emqx/pull/20061) [#19081](https://github.com/emqx/emqx/pull/19081) HTTPアクションは、回復可能なHTTP応答エラーをアクションバッファに返し、`resume_interval` と `request_ttl` で再試行を制御します。HTTPアクションとGCP Pub/Subプロデューサーは一時的な接続切断も再試行します。GCP Pub/Subコンシューマーの接続テストは実行中のソースを切断しなくなりました。

- [#19921](https://github.com/emqx/emqx/pull/19921) コネクターのヘルスチェックは、アクションまたはソースの追加に成功した後、保留中の再試行をキャンセルします。これにより、回復中に同じチャネルが再度追加されることを防ぎます。

- [#19369](https://github.com/emqx/emqx/pull/19369) [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQLアクションはヘルスチェックとSQL準備後にテーブルロックを解放します。接続はアプリケーション名 `emqx` でPostgreSQLに自己識別します。

- [#19994](https://github.com/emqx/emqx/pull/19994) [#20145](https://github.com/emqx/emqx/pull/20145) [#19844](https://github.com/emqx/emqx/pull/19844) KafkaおよびConfluentプロデューサーで `required_acks = none` の場合のメモリ使用増加を修正しました。RocketMQアクションの再作成時に古いプロデューサーオプションを破棄します。MongoDBアクションは接続チェックアウトタイムアウトを引き起こす冗長なヘルスチェックを回避します。

#### プラグイン、ダッシュボード、運用

- [#18957](https://github.com/emqx/emqx/pull/18957) [#19364](https://github.com/emqx/emqx/pull/19364) [#19406](https://github.com/emqx/emqx/pull/19406) [#20115](https://github.com/emqx/emqx/pull/20115) プラグインアップロードは不完全なインストールから回復可能で、拒否または失敗したアップロード時にインストール済みパッケージを保持します。EMQXが既に提供するアプリケーションをバンドルするプラグインは、EMQXがロードしたコピーを使用します。インストールエラーは競合するプラグインバージョンを特定し、対応方法を説明します。

- [#19368](https://github.com/emqx/emqx/pull/19368) [#19372](https://github.com/emqx/emqx/pull/19372) プラグインのクラスター同期は要求されたバージョンを稼働させ続けます。ノードローカルの `plugins.states` 設定はプラグインアプリケーション起動時にローカルのままです。

- [#18886](https://github.com/emqx/emqx/pull/18886) [#19617](https://github.com/emqx/emqx/pull/19617) バックアップ同期は間隔とタイムアウトを検証し、HTTP同期成功後の誤ったTLS証明書パスエラーを回避します。バックアップエクスポートはデータディレクトリ名で始まる設定値の警告を出さなくなりました。

- [#19003](https://github.com/emqx/emqx/pull/19003) [#18877](https://github.com/emqx/emqx/pull/18877) 部分的なAPIキー更新は省略されたフィールドを保持します。ロールベースアクセス制御で拒否されたリクエストの監査記録には認証済みIDとパスパラメーターが含まれます。

- [#20088](https://github.com/emqx/emqx/pull/20088) [#19056](https://github.com/emqx/emqx/pull/19056) [#20135](https://github.com/emqx/emqx/pull/20135) [#20189](https://github.com/emqx/emqx/pull/20189) ダッシュボードユーザーはユーザーメニューから自身のパスワードを変更可能です。OIDC設定更新はマスク済み値を含む場合に保存済みJWKSファイルを保持します。管理者はSAMLサービスプロバイダーメタデータをダウンロードでき、LDAPシングルサインオンは空パスワードを認証失敗として扱います。

- [#20165](https://github.com/emqx/emqx/pull/20165) ダッシュボードおよびREST APIの認証とCORS応答のHTTP/2レスポンスヘッダーを修正しました。

- [#19773](https://github.com/emqx/emqx/pull/19773) [#19802](https://github.com/emqx/emqx/pull/19802) [#19564](https://github.com/emqx/emqx/pull/19564) [#19896](https://github.com/emqx/emqx/pull/19896) 大きなTCP、TLS、WebSocket入力のデバッグログは短いプレフィックスを表示します。GCP Pub/Subのログとトレースはリクエストボディをマスクし、`payload_encode = hidden` 設定のログハンドラーはログフォーマッターをクラッシュさせずにペイロードをマスク可能です。ライセンス情報は非ASCII名を正しく表示します。

## 5.10.5

*リリース日: 2026-09-17*

EMQX 5.10.5へのアップグレード前に破壊的変更および既知の問題を必ず確認してください。

### 改善点

#### プラグイン

- [#17449](https://github.com/emqx/emqx/pull/17449) EMQX Backup Syncプラグインを追加しました。これはData Backup APIを通じてプライマリクラスターからセカンダリクラスターへ選択された設定およびサポートされるテーブルデータを定期的に同期します。プラグインはセカンダリクラスターでのみインストールおよび実行され、プライマリクラスターへのHTTPS接続に対するTLSオプションの設定をサポートします。ダッシュボードユーザーやAPIキーは同期しません。

- [#17887](https://github.com/emqx/emqx/pull/17887) EMQX REST APIを通じた同期MQTTリクエスト/レスポンスフロー用に `emqx_sync_request` プラグインを追加しました。ノードローカルのCLI診断でリクエストカウンターや現在の保留状態も提供します。

#### パフォーマンス

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証および認可リソース用のバッファワーカープールの生成を停止しました。これらのリソースは常に `simple_sync_query` を通じてクエリされ、バッファワーカーをバイパスするため、以前生成されたワーカーはアイドル状態でした。

- [#18138](https://github.com/emqx/emqx/pull/18138) [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプションHTTP APIのディープページクエリを改善しました。各ターゲットノードでメモリ内にサブスクリプション行を蓄積し、ページネーションバッチごとのRPC呼び出しを回避します。

#### アクセス制御

- [#17864](https://github.com/emqx/emqx/pull/17864) ダッシュボードのユーザーおよびAPIキーエンドポイントは、特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他のスコープを混在させたスコープリストを拒否するようになりました。これら4つの特権スコープは管理者相当の効果があるため、制限付きスコープリストと組み合わせても意味のある制限にはなりません。アカウントに管理者相当の権限を持たせるかどうかに応じて、特権のみのスコープリストか非特権のみのスコープリストを使用してください。既存の混在スコープセットは次回更新まで機能しますが、次回更新時にはリストを分割する必要があります。

#### データ統合

- [#17948](https://github.com/emqx/emqx/pull/17948) DynamoDBコネクターにAWS IAMロール認証情報サポートを追加しました。

  アクセスキーIDとシークレットアクセスキーの両方が省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#17472](https://github.com/emqx/emqx/pull/17472) IoTDB REST APIコネクターのヘルスチェックのオーバーヘッドを削減しました。各チェックで全データベースをリストする代わりにバウンデッドバージョンクエリを使用します。

- [#18917](https://github.com/emqx/emqx/pull/18917) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - `bootstrap_hosts` は角括弧付きIPv6アドレスを受け入れます。例: `[::1]:9092` または `[fd00::5]:9092,host2:9093`
  - コネクターはIPv6アドレスのみを解決するホスト名やIPv6アドレスを広告するブローカーに接続可能です。
  - 新しい `socket_opts.ip_family` オプションはIPアドレスファミリーを選択します。デフォルトの `auto` ではIPv4を優先し、次にIPv6を試します。`ipv6` に設定するとIPv6のみ、`ipv4` に設定するとIPv4のみで接続します。

  Kafkaクライアントライブラリのアップグレードにより、SASL再認証中に保留中の同期プロデュース要求がタイムアウトする問題も修正されました。

#### デプロイメント

- [#17593](https://github.com/emqx/emqx/pull/17593) `emqx ctl relup upgrade` に `--force` フラグを追加しました。デフォルトでは `data/patches/` に `*.beam` ホットパッチファイルがある場合、アップグレードは拒否されます（アップグレード対象のモジュールを上書きするため）。`--force` を指定するとパッチを保持してアップグレードを続行します。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、および互換ディストリビューション向けにEnterprise Linux 10 (EL10) パッケージを追加しました。

- [#18118](https://github.com/emqx/emqx/pull/18118) macOS 26 (Tahoe) パッケージのリリースを開始しました。

### バグ修正

#### コアMQTT機能

- [#17729](https://github.com/emqx/emqx/pull/17729) WSまたはWSSリスナーのオプション更新時に発生する一時的な「アドレスはすでに使用中」エラーを修正しました（例：TLS証明書のローテーション時）。リスナーのポート再バインド時にOSが古いソケットを解放していない場合、EMQXは短時間リトライします。

- [#17522](https://github.com/emqx/emqx/pull/17522) グローバルセッションレジストリからの古いエントリを削除するスロットル付きバックグラウンドスイープを追加しました。セッション所有者が正常に登録解除せずに終了した場合にエントリが残ることがあります。スイープはノードごとに毎秒最大500行をスキャンし、10分に1回以下の頻度で実行してクリーンアップのオーバーヘッドを制限します。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5のUser Property解析コストを二次関数的から線形に削減しました。

  以前は、多数のUser Propertyを含むCONNECT、PUBLISH、SUBSCRIBEパケットが接続プロセスのスケジューラー時間を超線形に増加させていました。解析はエントリ数に比例して線形にスケールし、ワイヤー順序を保持します。

- [#18356](https://github.com/emqx/emqx/pull/18356) MQTT接続はノード起動完了まで拒否されるようになり、認証、認可、プラグインのセキュリティフックが有効になる前にリスナーがトラフィックを処理しなくなりました。`GET /status` エンドポイントは起動中にHTTP 503を返し、ロードバランサーがノードを迂回できます。

- [#18538](https://github.com/emqx/emqx/pull/18538) マルチテナンシークライアントリストが、異なるネームスペースで再接続した永続セッションを追従しなかった問題を修正しました。

  以前は、クライアントが既存セッション（`clean_start=false`）をネームスペース変更後に再開すると、`GET /api/v5/mt/ns/{ns}/client_list` は古いネームスペースでクライアントをリストし続け、新しいネームスペースのリストには含まれませんでした。クライアントリストとネームスペースごとのクライアント数は常に接続時のネームスペースを反映します。

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。

  以前は、アプリケーションが停止済みでもリスナーはクライアントトラフィックを受け入れ処理し続けていました。パブリッシュクライアントはルールエンジンなどで `hook_callback_exception` エラーをログに大量発生させることがありました。リスナーを先に停止することで、アプリケーション停止中にクライアントトラフィックが処理されなくなりました。

  シャットダウン開始時点で `GET /status` はノードを非稼働として報告し、ロードバランサーは新規接続を停止します。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECTパケット前に受信した不正パケットは接続プロセスのクラッシュではなく接続閉鎖で処理されるようになりました。

#### セキュリティ強化

- [#18205](https://github.com/emqx/emqx/pull/18205) インポート時のデータバックアップアーカイブ検証を強化し、バックアップファイルの内容が対象テーブルにのみ復元されるようにしました。

- [#17451](https://github.com/emqx/emqx/pull/17451) [#17553](https://github.com/emqx/emqx/pull/17553) バックアップファイルのダウンロードを制限し、ダッシュボード管理者のみがダッシュボードアカウントやAPIキーを含むアーカイブをダウンロード可能にしました。APIキー呼び出しはこれらの機密レコードを含まないアーカイブのダウンロードを引き続き許可します。

- [#17531](https://github.com/emqx/emqx/pull/17531) JSON処理中にEMQXがセグメンテーションフォルトで終了する稀なメモリ安全性問題を修正するため、`jiffy` を1.1.4にアップグレードしました。

- [#17652](https://github.com/emqx/emqx/pull/17652) Prometheus設定APIがプッシュゲートウェイヘッダーに保存済みの `Authorization` ヘッダー値を返すセキュリティ問題を修正しました。APIはこれらの値を応答でマスクします。

- [#17857](https://github.com/emqx/emqx/pull/17857) 認証・認可バックエンドのクエリトレース、JWT署名鍵、機密HTTPコネクターリクエストヘッダー、Redis Sentinelパスワードなど、ログとトレースの機密データのマスキングを改善しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期のデバッグログに成功した設定変更の結果を含めなくなりました。

  結果にはHTTP認証ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、マスキングされていない秘密情報が含まれていました。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用RESTエンドポイントは秘密情報を平文で返さなくなりました：

  - `GET /listeners` および `GET /listeners/{id}` はリスナーの `ssl_options.password` を `******` と表示します。
  - `GET /exhooks` および `GET /exhooks/{name}` はgRPCクライアントの `ssl.password` を `******` と表示します。
  - `POST /license` の監査ログはリクエストボディを `******` と記録し、ライセンスキーが `GET /audit` 結果に表示されません。

  リスナーやexhookサーバーの更新で `******` プレースホルダーを含むボディを送信すると、保存済みの秘密は変更されません。

  HOCONを0.46.3にアップグレードしました。このリリースでは配列型設定フィールド内の機密値を `******` として表示し、設定検証エラーログに機密値を出力しなくなりました。

- [#18262](https://github.com/emqx/emqx/pull/18262) [#18867](https://github.com/emqx/emqx/pull/18867) QUICスタックをquicer 0.4.9（msquic 2.5.7）にアップグレードし、CVE-2026-32179のセキュリティ修正を含みます。

#### アクセス制御

- [#17645](https://github.com/emqx/emqx/pull/17645) PingFederateなどの厳格なIDプロバイダーでJWKS取得が失敗する問題を修正しました。Erlang/OTPのHTTPクライアントが送信する空の `TE` ヘッダーが503応答やTCPリセットを引き起こしていました。EMQXはユーザー設定の `TE` ヘッダーがない場合、JWKSリクエストに `TE: trailers` を送信します。

- [#17643](https://github.com/emqx/emqx/pull/17643) `plain` パスワードハッシュアルゴリズムが大文字小文字のみ異なるパスワードを認証で受け入れる問題を修正しました。

- [#17651](https://github.com/emqx/emqx/pull/17651) `POST /authentication` で認証器作成時にJWT HMAC秘密鍵やHTTP `Authorization` ヘッダー、リクエストボディのパスワードなどのプロバイダー秘密がマスクされずに返される問題を修正しました。作成レスポンスはリストおよび取得エンドポイントと同様にマスクされます。

- [#18147](https://github.com/emqx/emqx/pull/18147) ダッシュボードと管理APIのスコープベース認可を強化しました。HTTPルーターと同様にリクエストパスを正規化し、パーセントデコードや `.`、`..` セグメントの解決を行います。既知のAPIルートにマッピングされないリクエストは、明示的なスコープ制限があるダッシュボードユーザーに拒否されます。

- [#18200](https://github.com/emqx/emqx/pull/18200) スコープを明示的に設定せずに作成されたAPIキーの更新失敗を修正しました。APIキーの作成および更新リクエストは、`unset` またはロールのデフォルトスコープリストと一致する場合、明示的なスコープなしとみなします。これにより読み取り結果の再送信が可能になり、将来互換性のある暗黙的スコープを保持します。

  デフォルト管理者も明示的な固定リストではなく暗黙的なロールデフォルトスコープ（`unset`）を使用します。既存の明示的ロールデフォルトスコープリストを持つデフォルト管理者レコードは起動時に `unset` に変換されます。

- [#18997](https://github.com/emqx/emqx/pull/18997) ダッシュボードユーザーのスコープがロールのデフォルトセットと一致する場合の保存エラーを修正しました。

  以前はAPIが返すスコープリストを送信すると他のユーザー項目の変更が保存されないことがありました。ユーザーのロールを管理者とビューアー間で切り替えると「特権スコープは他のスコープと組み合わせられません」や「非管理者ユーザーは管理者専用スコープを持てません」エラーが発生することもありました。ユーザーAPIは `unset` または要求されたロールのデフォルトと一致するスコープリストを明示的なスコープなしとみなし、将来のロールデフォルト変更に従います。

- [#18963](https://github.com/emqx/emqx/pull/18963) `POST /api/v5/api_key` がリクエストボディから省略されたオプションの `desc` または `enable` フィールドでHTTP 500を返す問題を修正しました。キーは空のメモと有効状態で作成されます。不明なリクエストフィールドは無視され続けます（例: `description` は `desc` の別名として扱われません）。

#### データ統合

- [#17538](https://github.com/emqx/emqx/pull/17538) Redis Sentinelリソースが単一のグローバルSentinelマネージャーを共有していた問題を修正しました。同一ノード上の複数のRedis Sentinelリソースは独立したSentinelサーバーリストと認証情報を保持し、他のリソースのSentinel設定を経由して接続しません。

- [#17627](https://github.com/emqx/emqx/pull/17627) PostgreSQLコネクターのバッチ実行でプリペアドステートメントが無効の場合の問題を修正しました。

  以前は異なるSQLテンプレートを使用する同時バッチアクションが同一PostgreSQL接続でインターリーブし、`protocol_violation` または `invalid_sql_statement_name` エラーを引き起こしていました。

- [#17701](https://github.com/emqx/emqx/pull/17701) バッチSQLテンプレートが行を返す場合（例: `SELECT ...`）にPostgreSQLアクションが混乱する `badarith` エラーを修正しました。

  PostgreSQLアクションのバッチ処理は行返却SQLをサポートしません。EMQXはクラッシュせずに明確な非対応SQLエラーを返します。

- [#17954](https://github.com/emqx/emqx/pull/17954) 低書き込み率時にGreptimeDBの非同期バッチがヘルスチェック後にフラッシュされず残る問題を修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storageコネクターのヘルスチェックがストレージアカウント内のコンテナ数が多い場合にタイムアウトまたは大きな帯域コストを発生させる問題を修正しました。#16935の補完修正です。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafkaクライアントライブラリ `brod` を4.5.4から4.5.5にアップグレードしました。

  Kafka 2.2.0に対するコンシューマーグループ参加失敗を修正しました。ブローカーが `member_id_required` を返し、以前のbrodは割り当てられたメンバーIDを破棄してリトライに使用しませんでした。

- [#17597](https://github.com/emqx/emqx/pull/17597) 認証が必要なMongoDB 8.0+への接続失敗を修正しました。ドライバーは認証前に `buildInfo` を問い合わせて認証機構を選択していましたが、MongoDB 8.0は認証済み呼び出し元に制限しました。ドライバーはプローブをスキップし、すべてのサポート対象MongoDBバージョンが受け入れるSCRAM-SHA-1を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備/状態チェックを改善し、SQLを実行せずに解析し、サポートされないトップレベルのDDL/DCL/TCL文を拒否します。ペイロードプレースホルダーが最後のバインドパラメーターの場合、4000バイト超のテキストペイロードのサポートも改善しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) 必要なトピックサブスクリプション作成権限を持たないサービスアカウントで作成されたGCP PubSubコンシューマーソースが、後に権限付与されても `connected` 状態にならなかった問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) ConfluentプロデューサーコネクターにTLSピア検証を有効にするオプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSubプロデューサーおよびコンシューマーコネクターにTLSピア検証を有効にするオプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクターの更新後にアクションバッファワーカーがブロックされ、メッセージが次の再試行間隔までキューに残る問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) KafkaおよびPulsarコネクターがヘルスチェックタイムアウト時に `disconnected` 状態になる問題を修正しました。現在は `connecting` 状態になり、内部バッファメッセージの破棄を防ぎます。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafkaプロデューサーアクションの再試行メトリクスを修正しました。アクションの `retried`、`retried.success`、`retried.failed` カウンターはブローカー再接続後に内部バッファが再送したメッセージを反映し、オペレーターは再試行メッセージの最終結果を把握できます。以前はこれらのカウンターは内部再試行数に関係なく0のままでした。`success` と `failed` カウンターは影響を受けず二重計上されません。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafkaプロデューサーのメモリモードバッファで `max_linger_time` が再び有効になりました（Kafkaクライアントライブラリwolffを4.1.11にアップグレード）。バッチが満たない場合、プロデューサーは `max_linger_time` まで追加メッセージを待ち、プロデュース要求の頻度を減らします。バッチが満たされると即座に送信し、パブリッシュパスは遅延しません。デフォルトの `max_linger_time = 0` は従来の即時送信動作を維持します。

  Azure Event HubsおよびConfluentプロデューサーコネクターも同じクライアントライブラリを使用するため同様です。

- [#18251](https://github.com/emqx/emqx/pull/18251) GreptimeDBコネクターがワーカー強制停止後に残った古いgRPCチャネルで再起動に失敗する問題を修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷時に接続状態が切り替わるGreptimeDBコネクターを修正しました。ヘルスチェックは保留中の書き込み待ちを行わず、応答しない場合のみ失敗します。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearchアクションの `index` と `id` 値はリクエストパス作成時にURLエンコードされるようになりました。これにより、テンプレート値内の `#` や `/` などの文字がリクエストターゲットを変更せず単一パスセグメントのリテラルとして扱われます。JSONリクエストボディは影響を受けません。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSubプロデューサーおよびコンシューマーコネクターのAPI応答で `service_account_json` 値がマスクされずに返される問題を修正しました。コネクター作成・取得時は `******` として返されます。

- [#18328](https://github.com/emqx/emqx/pull/18328) SnowflakeコネクターはSnowflakeエンドポイント接続時に設定された `ssl` オプションを適用するようになりました。以前は無視され、サーバー証明書の検証が行われませんでした。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Serverアクションおよびバッチ挿入有効なMySQLアクションのテンプレート検証と安全なレンダリングを改善しました。EMQXはSQLコンテキストに応じて補間値をエスケープします。

  ClickHouse、TDengine、SQL Serverはアクション作成時に無効なテンプレートを拒否します。MySQLは解析エラーをログに記録しますがアクションは作成され、サポートされないテンプレートを使うバッチリクエストは実行時に失敗します。

  これは互換性を破壊する変更です。コメントやサポートされないSQL構文を含む既存テンプレートは新しいパーサーで使用する前に更新が必要です。サポートされる構文は定数、文字列と文字列補間、算術、関数、条件式、条件演算子です。MySQLは `ON DUPLICATE KEY UPDATE` を、ClickHouseは `FORMAT Values` と `FORMAT JSONCompactEachRow` を、TDengineは `INSERT ... USING ... TAGS` とテーブル識別子補間をサポートします。

  MySQLブリッジはすべての接続で `ANSI_QUOTES` と `NO_BACKSLASH_ESCAPES` を無効化します。ClickHouseブリッジはSQLテンプレートからバッチ値区切り文字を推測し、設定された `batch_value_separator` を無視します。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合のSQLテンプレートレンダリングを修正しました。Dorisのバッチ挿入はDoris互換の構文とエスケープを使用します。MySQLテンプレートはエスケープされたドル記号を正しく処理します。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengineアクションのエラーを修正しました。アクションが見つからない場合、エラーはアクションIDではなくコネクターIDを示していました。

#### プラグイン

- [#17875](https://github.com/emqx/emqx/pull/17875) クラスターのプラグイン設定に存在せずローカルで実行もされていない古い展開済みプラグインディレクトリを無視するようにプラグイン管理HTTP APIを修正しました。

  これらの古いパッケージはプラグイン一覧/詳細/設定/スキーマレスポンスに表示されず、プラグイン操作APIで操作できず、HTTPインストールAPIで同じパッケージの再インストールを妨げません。事前インストール済みプラグインは引き続き表示され、ドキュメント化された事前インストールワークフローに従います。

  EMQXは起動時およびHTTP APIアクセス時に、展開済みで `plugins.states` に有効・無効のいずれでもないプラグインパッケージがある場合にエラーをログに記録します。

- [#17710](https://github.com/emqx/emqx/pull/17710) CLI経由のプラグインインストール時に発生する `failed_to_get_plugin_config_from_cluster` 警告を修正しました。

  `emqx ctl plugins install` コマンドはHTTP APIと同様に新規インストール時にクラスター設定の検索をスキップする `fresh_install` モードでプラグインをインストールし、クラスター内のすべてのノードでの繰り返し警告を回避します。

  `emqx ctl plugins install` にクラスター全体インストール用の `--cluster` フラグを追加しました。指定すると単一コマンドでプラグインパッケージをすべての稼働ノードに配布しインストールします。

- [#17934](https://github.com/emqx/emqx/pull/17934) プラグインパッケージのインストール時に、コードをロードする前にアプリケーション宣言、設定スキーマ、デフォルト設定を検証するように修正しました。

- [#18334](https://github.com/emqx/emqx/pull/18334) ノード再起動後にプラグインが起動に失敗する問題を修正しました。

  `emqx_plugins` アプリケーションを依存として宣言するプラグインはノード起動を10秒遅延させ、再起動後に有効だが実行されていない状態になります。EMQXはこの依存宣言を無視し警告をログに記録します。バンドルプラグインは宣言しなくなりました。起動タイムアウト内にプラグインが起動しない場合、エラーログに起動していない宣言済みアプリケーションが列挙されます。

- [#18338](https://github.com/emqx/emqx/pull/18338) プラグインの起動順序を変更し、すべてのEMQXアプリケーション起動後にプラグインが起動するようにしました。プラグインは `applications` リストに任意のEMQXアプリケーションを宣言可能です。以前は起動シーケンス後半で起動するアプリケーション（例: `emqx_management`）を宣言するプラグインはノード再起動後に起動失敗していました。

- [#18469](https://github.com/emqx/emqx/pull/18469) ホットアップグレード（relup）プラグインはターゲットバージョン文字列の検証とアップグレードパス互換性のチェックを追加しました。互換性のないまたは不正なアップグレードパッケージはインストール済みリリースのファイルを削除・上書きせずに拒否されます。

#### ゲートウェイ

- [#17885](https://github.com/emqx/emqx/pull/17885) LwM2Mゲートウェイが登録/更新MQTTレポートに `password`、`secret`、`private_key`、`access_token` などの機密REGISTERクエリフィールドを含める問題を修正しました。

- [#18044](https://github.com/emqx/emqx/pull/18044) LwM2M登録クエリパラメーターを含む構造化CoAPパケットのデバッグログから機密フィールドをマスクしました。

- [#17395](https://github.com/emqx/emqx/pull/17395) CoAPゲートウェイのObserve通知が `gateway.coap.notify_type` 設定を尊重し、ACK待ち中の保留中確認可能Observe通知をキューイングするように修正しました。以前は静かに破棄していました。

- [#17427](https://github.com/emqx/emqx/pull/17427) JT/T 808ゲートウェイのスキーマ検証を修正し、`allow_anonymous` が `true` の場合に `registry` と `authentication` のURLが空または省略可能になりました。以前は `not_empty` バリデーターが両フィールドに適用され、匿名モードで使用しないにもかかわらず空文字列送信で400エラーになっていました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイは認証時に受け入れた電話番号を接続IDとして使用し、登録コード認証の不一致や異なる電話番号のアップリンクフレームを拒否します。

- [#18825](https://github.com/emqx/emqx/pull/18825) CoAP Observe通知がACK未受信後に再送されず、後続通知が保留キューでブロックされる問題を修正しました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SNはスリーピングクライアントのスリープ期間満了時に設定されたWillメッセージをパブリッシュし、クライアントが正常切断した場合はWillメッセージをパブリッシュしなくなりました。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) クラスターRPC層が予期しない理由で中断した場合（例: ノード起動やリカバリー中にクラスターRPCテーブルが未作成で `{no_exists, cluster_rpc_mfa}` が返る）、設定更新コマンド（REST APIおよびCLI）が `function_clause` クラッシュを起こす問題を修正しました。これらの失敗は構造化エラーとして呼び出し元に返されます。

- [#18000](https://github.com/emqx/emqx/pull/18000) コミュニティ（シングルノード）ライセンスのノードが、クラスター内のピアがクラスタリング対応ライセンスを保持する場合に起動クラッシュループする問題を修正しました。

  以前はピアのライセンス同期前にクラスター参加が確立すると、ノードは `SINGLE_NODE_LICENSE` エラーで起動を拒否し、自動再起動監督下でクラッシュループしました。現在はクラスタリングライセンスの同期を待つ猶予期間を設けています。猶予期間内にクラスタリングライセンスが同期されなければ起動を拒否します。

- [#18013](https://github.com/emqx/emqx/pull/18013) ノードがクラスターに参加する際、永続化された `mqtt.max_packet_size` がローカル設定と異なる場合にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQXアプリケーション起動時に同期済み設定からリスナーを作成します。

- [#18861](https://github.com/emqx/emqx/pull/18861) `emqx_router_tool:scan_missing_routes/1` と `emqx_router_tool:reconcile_missing_routes/1` に渡されるオプションの検証を追加しました。

  以前は無効な `chunk` または `sleep_ms` 値がスキャンスロットリングを無効化したり、低レベルのランタイムエラーを引き起こしていました。ツールは無効な値や未知のオプションキー（例: 誤字の `chunks`）を拒否し、問題のあるオプションを特定するエラーを発生させます。

#### オブザーバビリティ

- [#17709](https://github.com/emqx/emqx/pull/17709) JSONログフォーマッターのクラッシュを修正しました。タプル値を持つログフィールド（例: `authenticator_result` と `authentication_result` の `result` フィールド）で、アクティブなフォーマッター設定に `chars_limit` がない場合に発生していました。これにより接続を受け入れた認証器のイベントが出力から欠落していました。現在は正しくフォーマットされます。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクォータ超過パケットメトリクスをPrometheusで `emqx_packets_publish_quota_exceeded` として公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) ノードがクラスター参加中にダッシュボードメトリクスAPI（`GET /api/v5/monitor_current` と `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加中ノードのアプリケーション再起動時にメトリクスサンプリングが失敗していましたが、この失敗を許容し、残りの到達可能ノードの集計を返し警告をログに記録します。リクエスト全体は失敗しません。

  また、成功した `DELETE /api/v5/monitor` リクエストごとに記録されていた不要な `clear_monitor_metrics_rpc_errors` 警告も修正しました。

- [#18694](https://github.com/emqx/emqx/pull/18694) SSO認証ユーザーによる監査記録を含む結果ページで `GET /api/v5/audit` がHTTP 500を返す問題を修正しました。

#### API

- [#18067](https://github.com/emqx/emqx/pull/18067) 非ASCII文字（例: 中国語）を含むファイル名のファイルをリストできないファイル転送API（`GET /api/v5/file_transfer/files`）の問題を修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効なUnicodeエスケープシーケンスを含む設定を `PUT /configs` で送信した際に内部エラーを返す問題を修正しました。現在は無効なエスケープを特定する検証エラーを返します。

- [#18816](https://github.com/emqx/emqx/pull/18816) [#18820](https://github.com/emqx/emqx/pull/18820) リクエストボディに `enable` フィールドが含まれていない場合に、`PUT /api/v5/telemetry/status` が `500 INTERNAL_ERROR` と Erlang スタックトレースを返す問題を修正しました。

  このエンドポイントは現在、バリデーションメッセージ付きで `400 BAD_REQUEST` を返します。API ドキュメントでは `enable` を必須とし、デフォルト値は表示しなくなりました。これはエンドポイントがこれまでそのデフォルトを適用していなかったためです。

#### CLI

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners` の出力におけるフィールド名の誤字を修正しました。

  コマンドはリスナーの有効フラグを `enbale` と表示していましたが、現在は `enable` と表示します。この出力を解析するスクリプトは修正後の名前に合わせて更新してください。

## 5.10.4

*リリース日: 2026-06-01*

EMQX 5.10.4 へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化機能

#### セキュリティ強化

- [#17039](https://github.com/emqx/emqx/pull/17039) Dashboard のユーザーアカウント管理エンドポイントへの API キーアクセスを制限しました。

  以前は、`administrator` ロールを持つ API キーが HTTP Basic 認証経由で Dashboard のユーザー管理エンドポイント `POST/DELETE /users/:username/mfa` および `POST /users/:username/change_pwd` を呼び出せました。これにより、API キーで他の Dashboard ユーザーの MFA をリセットまたは無効化したり、パスワードを変更したりでき、人間の Dashboard セッションと機械の API キーの分離を回避できていました。

  これらのエンドポイントは現在、API キー経由のアクセス時に `401 API_KEY_NOT_ALLOW` を返し、既存の `/users`、`/users/:username`、`/logout`、`/api_key` への API キーアクセス制限と整合しています。Dashboard ユーザーは引き続き、Dashboard UI からベアラートークン（JWT）セッションを使って自身の MFA とパスワードを管理できます。

- [#17169](https://github.com/emqx/emqx/pull/17169) データバックアップエンドポイント経由での Dashboard アカウントおよび API キーのエクスポート・インポートを API キーから制限しました。

  API キーで呼び出された `POST /data/export` は、結果のアーカイブから `dashboard_users` と `api_keys` の mnesia テーブルセットを静かに除外します。API キーで呼び出された `POST /data/import` は、アップロードされたバックアップにこれらのテーブルセットが含まれている場合に `403 FORBIDDEN` を返します。

  Dashboard のベアラートークン（ログイン）呼び出しは影響を受けず、Dashboard ユーザーと API キーを含む完全なデータベースのバックアップと復元を継続して行えます。

  これにより特権昇格のギャップが解消されます。既存の `/users` と `/api_key` エンドポイントはすでに API キーによる Dashboard ログイン資格情報と API キー記録へのアクセスを拒否していますが、API キー保持者はデータバックアップエンドポイントを経由することでこれらの制限を回避できていました。

- [#17188](https://github.com/emqx/emqx/pull/17188) 認証されていない `GET /status?format=json` レスポンスから EMQX リリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報が未認証呼び出し元に漏れないようにしました。バージョン情報は認証済みのノード情報 API で引き続き取得可能です。

- [#17200](https://github.com/emqx/emqx/pull/17200) アップロードされた tarball のパストラバーサルに対してプラグインインストールエンドポイントを強化しました。インストールパスは、プラグインインストールディレクトリ外に解決されるエントリを含む tarball の展開を拒否します。

  これは多層防御の一環です。このエンドポイントはすでに Dashboard ログイン／API キー認証および明示的な `emqx ctl plugins allow <name-vsn>` 許可リストエントリによって保護されているため、未認証または未承認の呼び出し元がこのコードパスに到達することはありません。新しいチェックは、両方のゲートが意図的に開かれてプラグインをアップロードする場合でもインストールディレクトリを保護します。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびそれをラップする Dashboard のアップロード）によるプラグインインストール成功時に、クラスタ全体の `emqx ctl plugins allow <name-vsn>` エントリを即座に取り消すようにしました。これにより、同じ許可が後続の（異なる可能性のある）tarball に再利用されることを防ぎます。5分の TTL は引き続き適用されますが、この変更により一般的なパスでの許可期間が早期に終了します。

- [#17253](https://github.com/emqx/emqx/pull/17253) 公式ダウンロードサイトでプラグインパッケージに `.sha256` チェックサムサイドカーを公開し、ユーザーがダウンロードしたプラグインアーカイブの整合性を検証できるようにしました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式 EMQX Docker イメージを強化し、イメージスキャナーの指摘を解消しました：

  - ランタイムイメージビルド時に Debian のセキュリティアップグレードを適用し、最新のパッチ済み `libssl3t64` を取り込みました。
  - 未使用の `libgnutls30t64` パッケージを削除しました。EMQX は Erlang/OTP 経由で OpenSSL を使って TLS 通信を行い、GnuTLS はリンクしていません。`libgnutls30t64` は `curl` の推移的依存としてのみ存在し、スキャナーの報告に現れていました。
  - Debian の `curl` パッケージは `librtmp1` 経由で `libgnutls30t64` を再導入するため、OpenSSL、HTTP/2、HTTP/3 対応の静的リンク済み `curl` バイナリ（<https://github.com/stunnel/static-curl>）に置き換えました（RTMP、GnuTLS 非対応）。`curl` を呼ぶコンテナのヘルスチェックは変更なく動作します。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2 の SSL Common Name / Subject をクライアント識別情報に取り込む前にサニタイズしました。

  リスナーが `proxy_protocol = true` に設定されている場合、ブローカーは PROXY-Protocol SSL TLV バイト列に ASCII 制御文字が含まれている接続を拒否します（これは MQTT 経由で取り込まれる clientid/username/password で既に拒否されているバイトクラスと同じです）。これにより、攻撃者制御のバイトが `${cert_common_name}` や `${cert_subject}` テンプレートを介して HTTP 認証・認可・ルールエンジンのヘッダー値に密輸されるのを防ぎます。

  追加の防御層として、HTTP 認証および認可クライアントは、レンダリングされたヘッダー名や値に CR、LF、NUL バイトが含まれる場合、リクエストの送信を拒否します。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTT の clientid / username / password に適用されているバイトクラスチェックを、`ClientInfo` と HTTP リクエストテンプレートにフィードされる他のフィールドにも拡張しました：

  - `peersni`（TLS Server Name Indication；PROXY-Protocol v2 の `authority` TLV からも受け入れ）は接続取り込み境界で検証されます。制御文字があると接続拒否と警告ログ出力が行われます。
  - `mqtt.client_attrs_init` Variform 式で生成されるクライアント属性値は、制御文字を含む場合は破棄され（警告付き）、`${client_attrs.tns}` のようなテンプレートでのバイト注入を防ぎます。
  - HTTP アクション／ブリッジコネクターのヘッダー描画は、レンダリングされた名前または値に NUL、CR、LF が含まれるヘッダーを破棄します。

#### クラスタリング

- [#17076](https://github.com/emqx/emqx/pull/17076) 新しいルーティングテーブル同期機構を導入しました。ルーティングテーブルのスキーマバージョンは `v3` にステップアップし、`v2` との後方互換性を維持しています。

  スキーマ v3 では、各ノード（コアまたはレプリカント）が自身に向けられたルーティングテーブルエントリの完全な所有権を持ち、ピアノードはこれらのエントリに対して読み取り専用アクセスのみを持ちます。これにより、パーティション耐性が向上し、パーティション化されたクラスタ内のピアノードが他ノードの代理でルーティングテーブルを変更できなくなります。また、レプリカントノードの `SUBACK` レイテンシも改善されます。

  **後方互換性:** v3 対応ノードが v2 のみ対応クラスタに参加すると、互換性のため v2 を使い続けます。クラスタ内のいずれかのノードが互換モードの場合、新規ノードも互換モードを使います。クラスタを v3 に切り替えるには、アップグレード後にクラスタ全体を再起動してください。自動切り替えを防ぐには `broker.routing.storage_schema` を `v2` に設定します。

  **ダウングレード注意:** クラスタが v3 に切り替わった後はローリングダウングレードはできません。

  ノードで現在のルーティングスキーマバージョンを確認するには：

  ```bash
  emqx eval 'emqx_router:get_schema_vsn()'
  ```

- [#17156](https://github.com/emqx/emqx/pull/17156) Erlang inet ポートオプションの分散ポート設定対応を追加し、デフォルトの `buffer` サイズを 1 MB に設定しました。

  以前は Erlang 分散ポートのデフォルトバッファが非常に小さく（1460 バイト、プラットフォームによっては約9 KB）、分散ポートバッファ（`+zdbbl`）を大きく設定しても性能ボトルネックとなっていました。これによりクラスタ間通信の信頼性に影響し、`erpc timeout` エラーや Mnesia トランザクションの輻輳、多コアノードの性能低下が発生していました。

#### 可観測性

- [#17074](https://github.com/emqx/emqx/pull/17074) EMQX v4 の `emqx_routes_count` と同様に、ノードごとのルートテーブルエントリ数をエクスポートする Prometheus メトリクス `emqx_routes_count` と `emqx_routes_max` を追加しました。
- [#16746](https://github.com/emqx/emqx/pull/16746) `os_mon` のデフォルト設定をシステム全体のメモリ統計収集のみに変更し、プロセスごとのメモリスキャンのオーバーヘッドを削減しました。
- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheus メトリクス収集のオーバーヘッドを削減するため、Mria 統計の誤った重複クエリを回避しました。

- [#17161](https://github.com/emqx/emqx/pull/17161) ノードごとのライセンス情報を Prometheus ゲージ（`emqx_license_max_sessions`、`emqx_license_expiry_at`、`emqx_license_issued_at`）で公開し、クラスタ全体のライセンス整合性を CLI チェックなしで監視可能にしました。

  タイムスタンプはライセンス発行・有効期限日の UTC 深夜の Unix エポック秒です。ライセンスが利用不可の場合は全てのメトリクスが `0` を返し、アラートルールでは `emqx_license_expiry_at == 0` を「利用不可」シグナルとして使います（`max_sessions == 0` はトライアルライセンスの期限切れも示す可能性があります）。

#### アクセス制御

- [#16792](https://github.com/emqx/emqx/pull/16792) JSON データおよび JWT トークンからドット区切りのキー経路で値を抽出する Variform 式ヘルパー関数 `json_value` と `jwt_value` を追加しました。

  `json_value` は JSON バイナリ文字列からドット区切りパスでネスト構造を辿って値を抽出します。`jwt_value` は JWT トークンのペイロードをデコードし、同様のパス構文でクレーム値を抽出します。

  例：`username` が JSON オブジェクトの場合、`json_value(username, 'shop.floor')` でフィールドにアクセスできます。`password` がカスタムクレームを持つ JWT の場合、`jwt_value(password, 'client_attrs.unitid')` でネスト値にアクセスできます。

- [#16942](https://github.com/emqx/emqx/pull/16942) [#17235](https://github.com/emqx/emqx/pull/17235) API キーおよび Dashboard ログインユーザーに対するスコープベースの細粒度アクセス制御を導入しました。

  API キーは OpenAPI タグ由来のスコープで特定の API パスカテゴリに制限可能です。スコープなしのキーは従来通りフルアクセス可能で後方互換性を保ちます。空のスコープリストは全てのスコープ付きパスを拒否します。`publisher` API キーロールは `[publish]` のみの制約が付きました。

  Dashboard ログインユーザーは既存のロールチェックに加えてオプションの `scopes` フィールドを持ちます。4つの新スコープが Dashboard 専用エンドポイントをカバーし、`user_management`、`sso_management`、`api_key_management` は管理者専用、`mfa_management` は任意のロールが強制 MFA から自己除外するために利用可能です。API キーはこれらログイン専用スコープを持てません。

  2つのカタログエンドポイント `GET /api_key_scopes` と `GET /user_scopes` がスコープ語彙を公開し、いずれもベアラー認証された呼び出し元がアクセス可能です。`scopes` フィールドは `GET /users`、`POST /users`、`PUT /users/:username` のレスポンスにも表示され、明示的に設定されていない場合はロールデフォルトのスコープリストを返します。

  挙動変更：

  - `dashboard.default_username` ユーザーはブレークグラスアカウントとして保護されます。削除、管理者からの降格、`scopes` フィールドの設定はできず、`description` のみ変更可能です。これにより他の管理者がスコープを誤設定・喪失してもオペレーターが常に管理者アクセスを保持できます。
  - ユーザー自身のレコードに対するセルフサービスはスコープを尊重します。パスワード変更と MFA セルフエンドポイントのみスコープチェックをバイパスし、`PUT /users/:self` など他の操作はユーザーのスコープに従います。
  - `PUT /users/:username` と `PUT /api_key/:name` はリクエストボディに `scopes` フィールドがない場合、永続化されたスコープに基づいてロール変更を検証します。ユーザーの降格や API キーロール変更は、スコープと互換性がなければ拒否されます。

- [#16943](https://github.com/emqx/emqx/pull/16943) SSO（OIDC/SAML/LDAP）用のバックエンドごとの `force_mfa` オプションを追加しました。

  有効にすると、IDP 側の MFA 設定に関わらず、SSO ユーザーは Dashboard トークンを受け取る前に TOTP MFA のセットアップまたは検証を完了する必要があります。3つの MFA 状態をサポートします：`not_configured`（セットアップ強制）、`enabled`（検証必須）、`admin_disabled`（MFA スキップ）。新しい API エンドポイント `POST /sso/mfa/setup` と `POST /sso/mfa/verify` が MFA フローを処理します。

- [#17200](https://github.com/emqx/emqx/pull/17200) プラグインインストールの許可リストエントリ（`emqx ctl plugins allow <name-vsn>`）は発行後 5 分で期限切れとなり、パッケージの SHA-256 ハッシュにピン留め可能になりました。

  `emqx ctl plugins allow <name-vsn> sha256:<HEX>` は 64 文字の小文字16進ダイジェストを受け入れ、内容がそのハッシュと一致しないアップロードは `403 Forbidden` で拒否されます。`sha256:` 引数を省略した場合は、従来通り `<name-vsn>.tar.gz` という名前の任意のペイロードを受け入れます。

#### ゲートウェイ

- [#16655](https://github.com/emqx/emqx/pull/16655) JT/T 808 ゲートウェイのダウンリンクメッセージでカスタム `msg_sn` をサポートしました。

  ダウンリンク MQTT メッセージのペイロードヘッダーに `msg_sn` フィールドがある場合、ゲートウェイは自動生成のチャネルシーケンス番号の代わりにその値を使用します。これにより外部システムが特定のユースケース向けにメッセージのシーケンス制御を行えます。

  また、JT/T 808 ゲートウェイの `string_encoding` がダウンリンクメッセージのシリアライズに適用されていなかった問題を修正しました。以前は `string_encoding` 設定（例：`gbk`）はアップリンクメッセージの解析にのみ使われていましたが、現在は `string_encoding: gbk` 設定時にアップリンク解析（GBK→UTF-8）とダウンリンクシリアライズ（UTF-8→GBK）の両方が正しく動作します。

#### データ統合

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafka ソースのポーリング動作を改善し、レコードがない場合に空バッチを即座に返すのではなく、データが来るまで短時間待機するようにしました。これにより不要なポーリング遅延が減り、Kafka コンシューマーが新規レコードをより安定して受信できます。
- [#17098](https://github.com/emqx/emqx/pull/17098) influxdb-client-erl を 1.1.13 から 1.1.18 にアップグレードし、InfluxDB コネクターに `ping_with_auth` オプション（デフォルト false）を追加しました。これにより一部の InfluxDB 互換サービスで認証情報を含むヘルスチェックが可能になります。

#### デプロイメント

- [#16853](https://github.com/emqx/emqx/pull/16853) v5 ライセンスパーサーを v6 ライセンスキーに対して前方互換対応にしました。

### バグ修正

#### コア MQTT 機能

- [#17097](https://github.com/emqx/emqx/pull/17097) retainer サブシステムの実際のランタイムスイッチとして `retainer.enable` を復元しました。これにより、`mqtt.retain_available` に依存せずに MQTT のリテインドメッセージプロトコルサポートを有効にしたまま、リテインドメッセージの保存のみを無効化できます。

- [#16671](https://github.com/emqx/emqx/pull/16671) セッションテイクオーバーや破棄時に `disconnected_at` が `connected_at` より遅く記録されるタイムスタンプ順序の問題を修正しました。

  以前は `disconnected_at` が遅れて（`ensure_disconnected` 内で）記録され、新しいセッションの `connected_at` 設定後だったため、`disconnected_at > connected_at` となる競合状態が発生し、外部のクライアントプレゼンス状態追跡が困難でした。

  修正ではテイクオーバー開始時または破棄受信時に即座に `disconnected_at` を記録し、新しいセッションの `connected_at` より遅くならないようにしました。これにより外部のプレゼンス状態追跡システムで正しいタイムスタンプ順序が保証されます。

  注：これらのイベントが異なるクラスタノードから発せられる場合、観測される順序はノード間の時計同期にも依存します。

- [#16732](https://github.com/emqx/emqx/pull/16732) 共有サブスクリプションが存在する場合に `emqx ctl subscriptions list` がクラッシュする問題を修正しました。

  以前は一部クライアントのサブスクリプション一覧取得が失敗し、出力が返らないことがありました。現在は通常のサブスクリプションと共有サブスクリプションの両方で確実に動作します。

- [#17386](https://github.com/emqx/emqx/pull/17386) Dashboard と REST API に反映されるチャネル情報（`mqueue_len`、`inflight_cnt`）が、セッションテイクオーバーのリプレイ完了直後に即時更新されるよう修正しました。これまでは次の15秒ごとの統計更新まで待っていました。

#### ルールエンジン

- [#17210](https://github.com/emqx/emqx/pull/17210) `$events/client/connack` ルールイベントに欠落していた `connected_at` フィールドを追加しました。フィールドはドキュメントに記載されていましたが、実際のイベントデータに含まれていませんでした。

- [#17106](https://github.com/emqx/emqx/pull/17106) ルール作成・更新時に無効なメタデータのタイムスタンプを無視するようにしました。

  以前は、`metadata.created_at` や `metadata.last_modified_at` に日付文字列などの整数でない値が含まれていると、EMQX がその無効な値を保存し、API 経由でルールを一覧表示・取得する際に内部エラーを引き起こしていました。

  現在は無効なメタデータタイムスタンプ値を無視し、通常の生成タイムスタンプにフォールバックするため、破損したメタデータがあってもルール API レスポンスが利用可能です。

#### データ統合

- [#16724](https://github.com/emqx/emqx/pull/16724) RabbitMQ コネクター／アクション／ソースで、接続やチャネルプロセスが予期せず終了した場合に再接続せずに切断状態のままになる問題を修正しました。再起動なしで自己回復するようになりました。

- [#16854](https://github.com/emqx/emqx/pull/16854) ブリッジ設定のインポート時のクラッシュを修正しました。

  以前は一括インポート時に以下のようなクラッシュメッセージで失敗することがありました。

  `Failed to import the following config path: "actions", reason: {error, {config_update_crashed, {badarity, {#Fun<emqx_bridge_v2.16.79877859>, ['_computed',...`

- [#16935](https://github.com/emqx/emqx/pull/16935) Azure Blob Storage アクションの集約モードで、コンテナ内に多数の BLOB がある場合にヘルスチェックがタイムアウトする問題を修正しました。

- [#16971](https://github.com/emqx/emqx/pull/16971) HTTP および GCP PubSub アクションで、一時的な接続エラー（理由が `closing`）を回復可能として扱い、ログノイズを削減しました。

- [#17085](https://github.com/emqx/emqx/pull/17085) MQTT ソースで、コネクターが `clean_start = false` を使い、メッセージを含むセッションを持つブローカーに再接続した場合にメッセージがルールアクションをトリガーしなかった問題を修正しました。

- [#17105](https://github.com/emqx/emqx/pull/17105) InfluxDB コネクター／アクションで、`write_syntax` リテラルや MQTT ペイロードから書き込む値の Unicode テキストを保持するよう修正しました。

- [#17109](https://github.com/emqx/emqx/pull/17109) PostgreSQL コネクターでプリペアドステートメントが無効な場合のクエリ実行を修正しました。以前は並行クエリが干渉してエラーが発生していました。

- [#17112](https://github.com/emqx/emqx/pull/17112) RocketMQ コネクターの分離を修正しました。誤設定または到達不能な RocketMQ コネクターが同一ノード上の他の RocketMQ コネクターを不安定化させなくなりました。以前は到達不能なブローカーを持つコネクターが共有クライアントスーパーバイザーを最大60秒間停止させ、兄弟コネクターが `resource_health_check_timed_out` でフラップし、Dashboard 操作がハングしていました。

  デフォルトの TCP/TLS 接続タイムアウトも 60 秒から 10 秒に短縮され、誤設定サーバーの失敗検出が迅速になりました。

- [#17179](https://github.com/emqx/emqx/pull/17179) 高負荷時に MongoDB プロセスへのタイムアウトコールが回復不能エラーとして扱われ再試行されなかった問題を修正しました。該当イベントでメッセージは再試行されます。

  影響を受ける環境では以下のようなログが出力されていました：

  ```text
  {"stacktrace":["{emqx_mongodb,on_query,3,...}","{emqx_resource_buffer_worker,apply_query_fun,9,...}",...],"request":"...","name":"call_query","id":"action:mongodb:xxx:connector:mongodb:xxx","error":"{error,{case_clause,{error,{timeout,{gen_server,call,[...,{checkout,...},5000]}}}}}"}
  ```

- [#17256](https://github.com/emqx/emqx/pull/17256) Redis Sentinel コネクターで、Redis データノードと Sentinel ノードの認証設定を分離してサポートするよう修正しました。

- [#17292](https://github.com/emqx/emqx/pull/17292) Parquet ファイル書き込み時に、必須キーが `undefined` または `null` のオブジェクトがあると破損ファイルを生成していた問題を修正し、エラーを発生させるようにしました。

- [#17301](https://github.com/emqx/emqx/pull/17301) Kafka クライアントライブラリをアップグレードしました：`brod` を 4.5.2 から 4.5.4 に、`wolff` を 4.1.7 から 4.1.10 に。

  これにより Kafka プロデューサーとコンシューマー統合に以下の修正が含まれます：

  - SASL 再認証中の接続競合を修正し、キューイングされたプロデュース要求のドロップや `sync` プロデュース呼び出しのタイムアウトを防止。
  - リーダー接続の再接続改善により、アイドルタイムアウト切断直後に古い死んだ接続が返されなくなりました。

- [#17346](https://github.com/emqx/emqx/pull/17346) RocketMQ クライアント依存を `v0.7.2` にアップグレードし、非同期プロデューサー要求でのメモリ増加問題を修正しました。

- [#17298](https://github.com/emqx/emqx/pull/17298) `emqtt` MQTT クライアント依存を `1.14.6` から `1.15.1` にアップグレードしました。

  これにより MQTT ブリッジ、MQTT ソース、その他のアウトバウンド MQTT 接続を使うコネクターに以下のユーザー向け改善がもたらされます：

  - pingresp タイムアウトを別タイマーではなくキープアライブタイマーから追跡し、pingresp 処理が設定された `keepalive` 間隔と同期するようになりました。
  - QUIC：ピアの `recv` アボート後は送信方向のみをアボートし、両方向を切断しなくなりました。これにより半クローズド QUIC ストリームの保留送信が静かに破棄されなくなりました。

#### クラスタリング

- [#16729](https://github.com/emqx/emqx/pull/16729) 全ノード同時再起動後のクラスタ回復時間を改善しました。

  組み込み Mria データベース管理システムは、トランザクション同期イベント生成に使う内部テーブルの完全同期を待たなくなりました。

- [#17164](https://github.com/emqx/emqx/pull/17164) Erlang/OTP を 27.3.4.2-6 から 27.3.4.2-7 にアップグレードしました。

  これにより、ノードが起動中にネットワークパーティションが発生した場合の MQTT ルーティングテーブル不整合の競合状態が解消されます。

- [#17195](https://github.com/emqx/emqx/pull/17195) emqx-OTP を 27.3.4.2-8 にアップグレードしました。この修正がないと、ノードがクラスタに接続されていない場合に Mria アプリの起動が EMQX 起動時にハングすることがあります。

- [#17220](https://github.com/emqx/emqx/pull/17220) `bin/emqx` と `bin/emqx_ctl` の呼び出しが実行中ブローカーで `nodeup`/`nodedown` イベントをトリガーし、ブローカーログに誤解を招く `cm_registry_node_down` 警告が表示される問題を修正しました。これらスクリプトが起動する一時的なヘルパーノードは意図通り非表示の Erlang ノードとして登録されます。

- [#17257](https://github.com/emqx/emqx/pull/17257) ネットワークパーティション後のクラスタ回復を改善しました。

  以前はレプリカントノードに接続されたクライアントの一部がグローバルレジストリから失われ、セッションテイクオーバー時に不整合な動作や Dashboard に誤った情報が表示されていました。

  この修正では、ネットワークパーティションが解消された際に既存クライアントを再登録するバックグラウンドプロセスを追加しました。また、グローバルレジストリ再構築中に「Broker is recovering after a network partition」という新しいアラームを発報します。

- [#17270](https://github.com/emqx/emqx/pull/17270) 重複するネットワークパーティションを自動回復可能な新しいオートヒールアルゴリズムを導入し、クラスタ回復を改善しました。

- [#17306](https://github.com/emqx/emqx/pull/17306) エクスポートされた `cluster.hocon` に部分的な `node` セクションが含まれている場合にクラスタ設定インポートが `required_field: node.cookie` のスキーマチェックエラーで失敗する問題を修正しました。読み取り専用の設定ルート（`node`、`rpc`）はプリフライトスキーマチェック前に削除され、実行中ノードの値が検証に使われます。

- [#17313](https://github.com/emqx/emqx/pull/17313) クラスタノード間で同じ実効設定ながら生の設定表現が異なる場合に `emqx ctl conf cluster_sync status` が騒がしく誤解を招く警告を出す問題を修正しました。

  コマンドは実際の設定変更に対応しない生の表現差異を抑制しつつ、実効設定が不整合な場合は警告を出します。また、一方のノードにのみ存在する生設定キーがある場合のクラッシュも回避します。

- [#17382](https://github.com/emqx/emqx/pull/17382) クラスタがネットワークパーティションを経験した際に発生する可能性のあったグローバルチャネルレジストリの破損を修正しました。

- [#17387](https://github.com/emqx/emqx/pull/17387) 生成されたタイムスタンプメタデータによる誤解を招く `emqx ctl conf cluster_sync status` 警告を修正しました。

  以前はデータインポートや起動時設定読み込みで、同一のアクション、ソース、ブリッジ、ルールメタデータ間で `created_at` や `last_modified_at` がノード間で異なることがありました。コマンドはこれらのタイムスタンプのみの差異を無視し、実際の設定差異のみを報告します。

- [#17402](https://github.com/emqx/emqx/pull/17402) ルート複製が応答しないターゲットクラスタへの接続でスタックした際の Cluster Link の応答性を改善し、そのような Cluster Link の削除がより早く完了するようにしました。

- [#17424](https://github.com/emqx/emqx/pull/17424) ネットワークパーティション後の Mnesia 自動修復で重複または古いエントリが残るグローバルセッションレジストリリークを修正しました。

  廃棄およびテイクオーバーキック RPC ハンドラーは対象プロセスが生存しない場合にレジストリ行を削除し、接続パスの登録スロットルはトゥームストーン行（ローカルチャネル状態なし）を認識して新規接続を無期限にブロックせずに回収します。

#### アクセス制御

- [#16690](https://github.com/emqx/emqx/pull/16690) CRL キャッシュの回帰を修正しました。`emqx_crl_cache:evict/1` が内部の URL 状態を完全にクリアしていなかった問題により、同じ CRL URL が次回使用時に正しく再登録されず、リフレッシュタイマーが復元されず、接続ごとに繰り返し HTTP フェッチが発生していました。

- [#17012](https://github.com/emqx/emqx/pull/17012) パスワードなしの CONNECT パケットでパスワードベース認証バックエンドが接続を即時拒否せず、認証チェーンを継続するよう修正しました。

  以前はパスワードなしで接続すると、最初のパスワードベース認証器（組み込みデータベース、MySQL、PostgreSQL、MongoDB、Redis、LDAP）がエラーを返し、後続の認証器が試されませんでした。

- [#17101](https://github.com/emqx/emqx/pull/17101) OIDC SSO ログインで、ID プロバイダーが `+json` 構造化シンタックスサフィックスを持つ `Content-Type`（例：`application/jwk-set+json; charset=utf-8`）の JWKS レスポンスを返すと `provider_not_ready` で失敗する問題を修正しました。これらのレスポンスは有効な JWKS コンテンツとして受け入れられます。

- [#17122](https://github.com/emqx/emqx/pull/17122) URL エンコードされたユーザー名（メールアドレスなど）を持つ SSO ユーザーの Dashboard RBAC チェックを修正し、`force_mfa` 無効時のビューワーによるセルフサービス MFA 無効化リクエストが正しく動作するようにしました。

#### 可観測性

- [#16672](https://github.com/emqx/emqx/pull/16672) Erlang PID がログデータフィールドとして出力されるようにしました。

- [#16699](https://github.com/emqx/emqx/pull/16699) 以前は特定の競合状態で以下のような長く難解なログが出力されることがありました：

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

  EMQX は問題のデバッグに役立つより意味のある情報をログに出力するようになりました。

- [#16785](https://github.com/emqx/emqx/pull/16785) シングルノード環境でのプラグイン起動時の警告ノイズを削減しました。

  EMQX はクラスタ設定同期時にローカルノードからプラグイン設定を取得しようとせず、起動時の `config_not_found_on_node` 警告の繰り返しを回避します。

- [#16862](https://github.com/emqx/emqx/pull/16862) 既に期限切れのリクエストに対する非同期応答を受信した際に警告ログを追加しました。

- [#16954](https://github.com/emqx/emqx/pull/16954) 理由が `emsgsize`（受信パケットが `mqtt.max_packet_size` を超過）でクライアント接続が終了した場合、ログレベルを info から warning に引き上げました。

- [#17255](https://github.com/emqx/emqx/pull/17255) コンテナ内のメモリ使用報告を改善しました。

  ブローカーは cgroup v2、cgroup v1、ホストの `/proc/meminfo` の中で最も制約の厳しいメモリ値を選択します（最小の非ゼロ合計値を選び、使用率が大きい方が優先）。以前は、厳しい cgroup 制限のあるコンテナでホストビューが高使用率を示しつつ cgroup 制限がほぼ枯渇している、またはその逆の誤解を招く読み取りがありました。メモリ制限が設定されていないマウント済み cgroup では cgroup 読み取りが使用率を約0%に見せていました。過負荷保護の閾値や `Memory used` メトリクスは、実際にプロセスを制約する制限を反映します。

#### 管理

- [#17365](https://github.com/emqx/emqx/pull/17365) `emqx ctl trace` がトレースフィルタータイプとして `ruleid` を受け入れるよう修正しました。以前は `emqx ctl trace start <name> ruleid <rule-id> <log-level>`（および対応する `trace add ...`）が CLI 引数パーサーに `ruleid` フィルターがないため一般エラーとなっていました。他のフィルタータイプ（`client`、`topic`、`ip_address`）は影響を受けていません。

## 5.10.3

*リリース日: 2026-01-28*

EMQX 5.10.3 へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化機能

#### デプロイメント

- [#16491](https://github.com/emqx/emqx/pull/16491) macOS 15（Sequoia）向けパッケージのリリースを開始しました。

#### 可観測性

- [#16135](https://github.com/emqx/emqx/pull/16135) `GET /monitor_current` HTTP API に新たに 2 つのメトリクスと対応するレートを追加しました：`rules_matched` と `actions_executed`。それぞれ、マッチしたルール数とアクション実行率（成功＋失敗）を追跡します。
- [#16324](https://github.com/emqx/emqx/pull/16324) HTTP API 経由でパブリッシュされたメッセージのエンドツーエンドトレーシングをサポートしました。

#### セキュリティ

- [#16456](https://github.com/emqx/emqx/pull/16456) EMQX は TLS 1.3 のステートレスセッションチケットを使ったセッション再開をサポートし、サーバー側のセッション状態保存なしでクライアントが TLS セッションを再開できるようになりました。

  **設定**

  - **ノードレベル**：`node.tls_stateless_tickets_seed`

    TLS 1.3 ステートレスセッションチケット生成に使う秘密鍵シード。

  - **リスナーレベル**：`listeners.ssl.<name>.ssl_options.session_tickets`

    TLS 1.3 セッション再開を有効化。サポート値：

    - `disabled`（デフォルト）
    - `stateless`
    - `stateless_with_cert`（チケットに証明書情報を含む）

  **注意**

  - セッションチケットは `node.tls_stateless_tickets_seed` が設定され（空でない）、かつリスナーの `session_tickets` が有効な場合にのみ生成されます。
  - `session_tickets` が有効でも `node.tls_stateless_tickets_seed` が空の場合、セッションチケットは生成されず、リスナー起動時にエラーログが出力されます。

#### ゲートウェイ

- [#16220](https://github.com/emqx/emqx/pull/16220) JT808 ゲートウェイに `jt808.frame.parse_unknown_message` 設定オプションを追加し、不明なメッセージ ID のメッセージを解析して透過的に転送できるようにしました。
- [#16596](https://github.com/emqx/emqx/pull/16596) JT/T 808 プロトコル 2019 をサポートしました。

#### データ統合

- [#16511](https://github.com/emqx/emqx/pull/16511) データ統合で IoTDB テーブルモデルをサポートしました。

### バグ修正

#### コア MQTT 機能

- [#16349](https://github.com/emqx/emqx/pull/16349) MQTT v5 接続でリクエストレスポンス情報プロパティ処理時の型不一致によるクラッシュを修正しました。
- [#16514](https://github.com/emqx/emqx/pull/16514) ブローカーからクライアントの広告する `Maximum-Packet-Size` を超えるメッセージを受信した際に WebSocket 接続がクラッシュするバグを修正しました。

#### ルールエンジン

- [#16489](https://github.com/emqx/emqx/pull/16489) 以下のルール関数が常に `undefined` を返していた問題を修正しました：`msgid/0`、`qos/0`、`topic/0`、`topic/1`、`flags/0`、`flag/1`、`clientid/0`、`username/0`、`peerhost/0`、`payload/0`、`payload/1`。

  注：これは EMQX v4 の後方互換性修正です。これらの関数は EMQX v5 以降ではドキュメント化されていません。推奨される使い方はルール評価コンテキストのフィールドを直接参照することで、例えば `SELECT clientid ...` を使い、`SELECT clientid()` は使わないことです。

#### データ統合

- [#16263](https://github.com/emqx/emqx/pull/16263) ヘルスチェックで現在の EMQX ノードに割り当てられたパーティションのリーダー接続性のみを検証するようにし、不要なアイドル接続や誤警報を防止しました。

  以前は Kafka コンシューマーコネクターが全パーティションのリーダー接続性をチェックしていました。クラスタ環境では各ノードがパーティションのサブセットのみを所有し、未割り当てパーティションのリーダー接続はアイドル状態になります。Kafka はアイドル接続をタイムアウト（デフォルト10分）で切断するため、誤った接続性警報が発生していました。

- [#16618](https://github.com/emqx/emqx/pull/16618) Kafka リクエストタイムアウトをメタデータリクエストタイムアウトの少なくとも2倍（最低30秒）に自動設定するようにし、メタデータリクエストが長引いた際の不要な再接続やリトライを削減しました。特にメタデータリクエストタイムアウトを小さく設定している場合に有効です。

- [#16336](https://github.com/emqx/emqx/pull/16336) ダッシュボードからの接続テストやコネクター停止時に発生する可能性のあった競合状態によるタイムアウトを修正しました。

- [#16383](https://github.com/emqx/emqx/pull/16383) REST API ドライバー使用時の IoTDB コネクターのヘルスチェックを改善しました。

  以前はヘルスチェックでクライアント資格情報の検証が行われていませんでした。現在は軽量な no-op クエリを送信し、誤設定の資格情報を早期に検出可能にしました。

- [#16415](https://github.com/emqx/emqx/pull/16415) Apache Pulsar クライアントを 2.1.2 にアップグレードしました。

  Pulsar プロデューサーアクションの `batch_size` が `1` に設定されている場合、単一メッセージを単一要素バッチではなくエンコードするようになりました。これにより Key Share 戦略を使ったコンシューマーの負荷分散が可能になります。

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTT ソースで、コネクターが再接続した際にトピックの再サブスクライブが行われず、ソースがメッセージ受信を停止する問題を修正しました。現在は再接続時に自動的に再サブスクライブします。

- [#16585](https://github.com/emqx/emqx/pull/16585) GreptimeDB の TLS 接続失敗問題を修正しました。

- [#16622](https://github.com/emqx/emqx/pull/16622) 非同期クエリモードを使うアクションで、コネクターが複数回のヘルスチェック失敗後に切断されるとフォールバックアクションが2回トリガーされる問題を修正しました。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) Cluster Link のルート複製プロトコル回復シーケンスで、リモート側が再ブートストラップを必要としているにもかかわらず誤ってスキップしていた問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) Cluster Link のガベージコレクションロジックで、複数の独立した Cluster Link が設定され、一部が長期間ダウンしている場合に内部ルーティングテーブルから生きているルートを誤って削除していた問題を修正しました。

- [#16452](https://github.com/emqx/emqx/pull/16452) `gen_rpc` を `3.5.1` にアップグレードしました。

  `gen_rpc` アップグレード前は、ピアノードが到達不能な場合に接続タイムアウトによる長いクラッシュログの連鎖が発生していました。新バージョンは長いクラッシュログを出さず、より読みやすい `error` ログに変換し、頻発する `"failed_to_connect_server"` ログもスロットリングされログスパムを回避します。

- [#16543](https://github.com/emqx/emqx/pull/16543) クラスタの自動クリーン手順の堅牢性を改善しました。以前はノード起動時に自動クリーン機能が無効化されていると、設定変更後も有効化されませんでした。

#### セキュリティ

- [#16625](https://github.com/emqx/emqx/pull/16625) SAML SSO バックエンドに `idp_signs_envelopes` と `idp_signs_assertions` オプションを追加しました。これらは署名検証を制御し、以前は正しく機能していませんでした。両オプションは後方互換のためデフォルトで `false` で、IdP が SAML レスポンスに署名する場合は明示的に有効化する必要があります。

#### アクセス制御

- [#16304](https://github.com/emqx/emqx/pull/16304) EMQX 5.3.0 未満からアップグレード後に Multi-Factor Authentication (MFA) が有効化できなくなる問題を修正しました。これはログインユーザーデータベースの互換性の問題によるものです。
- [#16541](https://github.com/emqx/emqx/pull/16541) OIDC 発行者 URL が設定ファイル保存時に末尾スラッシュ付きに自動正規化され、OIDC プロバイダーのディスカバリードキュメントが末尾スラッシュなしを返す場合に発行者不一致エラーとなる問題を修正しました。

#### 可観測性

- [#16418](https://github.com/emqx/emqx/pull/16418) リソース例外発生時のログ量を削減しました。これらのログはスロットリングされ、一部の大きな項目はマスクされます。
- [#16535](https://github.com/emqx/emqx/pull/16535) `gen_rpc` エラーのログフォーマッタークラッシュを修正しました。以前は `gen_rpc` が特定のエラーメッセージ（例：送信タイムアウトエラー）をログ出力すると EMQX が「FORMATTER CRASH」でクラッシュしていました。フォーマッターはこれらのエラーメッセージを正しく処理するようになりました。

#### ゲートウェイ

- [#16609](https://github.com/emqx/emqx/pull/16609) JT/T 808 ゲートウェイのパラメーター設定（0x8103）およびクエリ応答（0x0104）メッセージで、CAN バス ID パラメーター（0x0110～0x01FF）が JSON で文字列型ではなく base64 エンコードされた BYTE[8] 型を使うべき問題を修正しました。

- [#16606](https://github.com/emqx/emqx/pull/16606) CoAP ゲートウェイの DTLS 接続モード動作を修正しました。

- [#16627](https://github.com/emqx/emqx/pull/16627) JT/T 808 ゲートウェイに GBK 文字エンコーディングサポートを追加しました。

  JT/T 808 プロトコルは STRING 型フィールドに GBK エンコーディングを指定しています。新しい `frame.string_encoding` 設定オプションを追加しました：

  - `utf8`（デフォルト）：文字列をそのまま通過（後方互換）。
  - `gbk`：デバイスからの GBK エンコード文字列を MQTT 用に UTF-8 に変換し、MQTT からデバイスへは UTF-8 から GBK に変換します。

  対象はナンバープレート、運転手名、テキストメッセージ、エリア名、クライアントパラメーターなどの文字列フィールドです。MQTT ペイロードはこの設定に関わらず常に UTF-8 エンコードです。

## 5.10.2

*リリース日: 2025-11-11*

EMQX 5.10.2 へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化機能

#### データ統合

- [#16183](https://github.com/emqx/emqx/pull/16183) EMQXは、期限切れで破棄されたメッセージ（`buffer_worker_dropped_expired_messages`）に関するログを警告レベルで記録し、リソースIDごとにそのようなメッセージのスロットリングを行うようになりました。これにより、特定の外部リソースが受信メッセージのレートに追いついておらず、メッセージの破棄が発生している可能性を特定しやすくなります。
- [#16206](https://github.com/emqx/emqx/pull/16206) Kafkaパブリッシャーコネクターに`allow_auto_topic_creation`設定オプションを追加しました。有効にすると、クライアントがメタデータ取得リクエストを送信した際にトピックが存在しない場合、Kafkaが自動的にトピックを作成することをEMQXが許可します。
- [#16209](https://github.com/emqx/emqx/pull/16209) GreptimeDBコネクターでカスタムのタイムスタンプ列名（`ts_column`）パラメータを指定できるようになりました。

#### パフォーマンス

- [#15949](https://github.com/emqx/emqx/pull/15949) リスナー設定の`parse_unit`オプションのデフォルト値を`chunk`から`frame`に変更しました。この変更により、ペイロードサイズがソケットバッファ（デフォルト4KB）を超える場合のCPU使用率を大幅に削減できます。

  **注意**：`parse_unit = frame`の場合、`PUBLISH`パケットが許容最大サイズを超えると、EMQXは`DISCONNECT`パケットを送信せずに接続を切断します。

- [#16165](https://github.com/emqx/emqx/pull/16165) `GET /clients_v2` APIのパフォーマンスを最適化しました。以前はクラスターに約5万クライアント以上が存在すると、クライアントリスト取得APIの呼び出しが非常に遅くなるかタイムアウトすることがありました。

### バグ修正

#### コアMQTT機能

- [#15884](https://github.com/emqx/emqx/pull/15884) 稀に、グローバルルーティングテーブルが長期間クラスターを離れたノードのルーティング情報を無期限に保持してしまう問題を解決しました。

- [#15518](https://github.com/emqx/emqx/pull/15518) 多数の共有サブスクライバーが同時に切断された際に、ルーティングテーブルや共有サブスクリプション状態に不整合が蓄積される可能性がある競合状態を解消しました。

#### アクセス制御

- [#16081](https://github.com/emqx/emqx/pull/16081) 拡張認証とメモリベースセッションを使用するクライアントで、`session_stepdown_request_exception`が`calling_self`エラーによりクラッシュする問題を修正しました。

    <details> <summary>エラー例ログ</summary>

    ```
    2025-09-24T07:13:08.973954+08:00 [error] clientid: someclientid, msg: session_stepdown_request_exception, peername: 127.0.0.1:41782, username: admin, error: exit, reason: calling_self, stacktrace: [{gen_server,call,3,[{file,"gen_server.erl"},{line,1222}]},{emqx_cm,request_stepdown,4,[{file,"emqx_cm.erl"},{line,427}]},{emqx_cm,do_takeover_begin,2,[{file,"emqx_cm.erl"},{line,398}]},{emqx_cm,takeover_session,2,[{file,"emqx_cm.erl"},{line,384}]},{emqx_cm,takeover_session_begin,2,[{file,"emqx_cm.erl"},{line,305}]},{emqx_session_mem,open,4,[{file,"emqx_session_mem.erl"},{line,210}]},{emqx_session,open,3,[{file,"emqx_session.erl"},{line,263}]},{emqx_cm,'-open_session/4-fun-1-',4,[{file,"emqx_cm.erl"},{line,290}]},{emqx_cm_locker,trans,2,[{file,"emqx_cm_locker.erl"},{line,32}]},{emqx_channel,post_process_connect,2,[{file,"emqx_channel.erl"},{line,575}]},{emqx_connection,with_channel,3,[{file,"emqx_connection.erl"},{line,852}]},{emqx_connection,process_msg,2,[{file,"emqx_connection.erl"},{line,470}]},{emqx_connection,process_msgs,2,[{file,"emqx_connection.erl"},{line,462}]},{emqx_connection,handle_recv,3,[{file,"emqx_connection.erl"},{line,406}]},{proc_lib,wake_up,3,[{file,"proc_lib.erl"},{line,340}]}], action: {takeover,'begin'}, ...
    ```

    </details>

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) ルールエンジンの`jq`関数でメモリリークが発生する問題を修正しました。

  具体的には、`jq`の組み込み関数`index`（例：`.key | index("name")`）を使用した場合にメモリリークが発生していました。

#### データ統合

- [#16010](https://github.com/emqx/emqx/pull/16010) 元のルールのSQLにルール環境の`metadata`フィールドが含まれていない場合、Republish Fallback Actionが`function_clause`エラーで失敗する問題を修正しました。

  エラー例ログ：

  ```
  [error] tag: RESOURCE, msg: failed_to_trigger_fallback_action, reason: {error,function_clause}, fallback_kind: republish, primary_action_resource_id: <<"action:type:name:connector:type:name">>, republish_topic: <<"republish/topic">>
  ```

- [#16043](https://github.com/emqx/emqx/pull/16043) Kafkaデータ統合で`not_all_kafka_partitions_connected`イベント発生時のログ詳細を改善しました。
- [#16046](https://github.com/emqx/emqx/pull/16046) 数百のアクションを含むコネクターの設定読み込みや再起動時に発生する可能性のあるメモリ不足（OOM）クラッシュを修正しました。
- [#16138](https://github.com/emqx/emqx/pull/16138) Redisクラスターのフェイルオーバー問題を修正し、コネクターが「接続中」状態で停止するのを防止しました。

  以前は、EMQXのRedisクラスタークライアントは通常のクエリ（例：`GET`）失敗時のみクラスターのトポロジーを更新していましたが、定期的な`PING`コマンドの失敗では更新されませんでした。そのため、フェイルオーバー後に他のコマンドが発行されない場合、古いトポロジーを使い続けて回復できないことがありました。

  この修正により、`PING`応答の失敗もトポロジー更新をトリガーし、コネクターがフェイルオーバーを検知して迅速に復旧できるようになりました。

- [#16212](https://github.com/emqx/emqx/pull/16212) バッファキューがメモリモードの場合、Kafkaパブリッシャーのlinger時間を削除しました。

#### 可観測性

- [#15963](https://github.com/emqx/emqx/pull/15963) リモートシェル（`remsh`）でのループ評価時に生成される過剰な監査ログエントリを削減しました。
- [#15967](https://github.com/emqx/emqx/pull/15967) 大量の監査ログのクリーンアップ中にMnesiaトランザクションがブロックされ、急激なメモリ増加を引き起こす問題を修正しました。

## 5.10.1

*リリース日: 2025-09-18*

EMQX 5.10.1へアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### パフォーマンス

- [#15899](https://github.com/emqx/emqx/pull/15899) クライアント切断時に認可（authz）キャッシュを即座にクリアするようにし、不要なメモリ消費を削減しました。

- [#15907](https://github.com/emqx/emqx/pull/15907) システムメモリ使用量を改善しました。クライアントID、ユーザー名、パスワード、トピックなどのフィールドが64バイトを超える場合、元のパケットのスライスではなく新しいバイナリにコピーすることで、Erlang VMの'binary'部分のメモリ使用を減らしています。

#### アクセス制御

- [#15294](https://github.com/emqx/emqx/pull/15294) LDAP認証と認可を強化しました。LDAP認可は、従来の単純なトピックリストに加えてJSON形式の拡張ACLルールをサポートします。クライアント情報に基づき認証時にLDAPからACLルールを取得し、クライアントのメタデータにキャッシュすることで認可時のLDAPクエリを削減します。

- [#15349](https://github.com/emqx/emqx/pull/15349) 認証および認可の外部リソース管理を最適化しました。以前は無効化された認証・認可プロバイダーに設定されたリソースに接続し続けることがありました。

#### データ統合

- [#15360](https://github.com/emqx/emqx/pull/15360) Amazon S3 TablesアクションでParquet形式のデータファイル書き込みをサポートしました。

- [#15387](https://github.com/emqx/emqx/pull/15387) Kinesisパブリッシャーコネクターおよびアクションのヘルスチェックにレート制限を追加し、AWS APIクォータに準拠しクラスターの動作を改善しました。

  - `ListStreams`と`DescribeStream`へのヘルスチェック呼び出しをそれぞれコネクター単位で5回/秒、10回/秒に制限し、AWSのレート制限に合わせました。
  - クラスター内のコアノードが分散リミッターを調整し、一貫した制限を実施します。
  - ヘルスチェックがスロットルまたはタイムアウトした場合、コネクターやアクションは切断状態にせず、前回の状態を維持します。

  また、`resource_opts.health_check_interval_jitter`を新設し、`resource_opts.health_check_interval`に一様ランダム遅延を加えることで、同一コネクター配下の複数アクションが同時にヘルスチェックを実行する可能性を減らします。

- [#15542](https://github.com/emqx/emqx/pull/15542) `erlcloud`ライブラリを3.8.3.0にアップグレードしました。これにより、EC2インスタンスが適切なIAM権限を持つ場合、アクセスキーIDやシークレットアクセスキーを指定せずにS3コネクターを設定可能になりました。

- [#15845](https://github.com/emqx/emqx/pull/15845) MQTTコネクターの`static_clientids`設定で、クライアントIDごとにユーザー名とパスワードを指定できるようになりました。これはAzure IoT Hubのように各デバイス（クライアントID）に固有の認証情報が必要なシナリオで有用です。クラスター環境で複数ノード間の接続成功率向上に寄与します。

- [#15911](https://github.com/emqx/emqx/pull/15911) HTTPアクションのHTTPリクエストタイムアウトを`resource_opts.request_ttl`設定で変更可能にしました。従来は30秒で固定されていました。

#### 可観測性

- [#15499](https://github.com/emqx/emqx/pull/15499) 管理者がアクティブなアラームを強制的に非アクティブ化できるAPIエンドポイントを追加しました。
- [#15364](https://github.com/emqx/emqx/pull/15364) OpenTelemetry連携でHTTP認証付きコレクターに対応するため、HTTPヘッダー設定項目を追加しました。
- [#15944](https://github.com/emqx/emqx/pull/15944) LDAP、Syskeeper、IoTDB、Snowflake（集約）、JWKS認証の各コネクターでリソースが`disconnected`とマークされた際に返される情報を改善しました。
- [#15371](https://github.com/emqx/emqx/pull/15371) `GET /actions_summary`、`GET /sources_summary`のレスポンスおよび`GET /actions/:id`のフォールバックアクションに`tags`フィールドを追加しました。

#### CLI

- [#15399](https://github.com/emqx/emqx/pull/15399) `node_dump`ツールが現在のシステム設定をHOCON形式でエクスポートする際、パスワードやシークレットなどの機密情報を自動的にマスクするようになりました。

### バグ修正

#### コアMQTT機能

- [#15361](https://github.com/emqx/emqx/pull/15361) 不正（長さ不足な）`User-Property`ペアの解析時に発生する`function_clause`エラーを修正しました。

- [#15396](https://github.com/emqx/emqx/pull/15396) 切断されたクライアントの共有サブスクリプションに対する冗長なクリーンアップ処理を削除しました。これらは切断数が多い場合にクラッシュを引き起こし、グローバルブローカー状態の不整合を招く可能性がありました。

- [#15416](https://github.com/emqx/emqx/pull/15416) WebSocket接続のセッション期限切れ時に発生する警告レベルのログイベントやクラッシュを修正しました。この問題は最近のWebSocketパフォーマンス改善で導入され、ブローカーの容量には影響しませんが、以下のようなログを生成していました：
  * `error: {function_clause,[{gen_tcp,send,[closed,[]],[{file,“gen_tcp.erl”},{line,966}]},{cowboy_websocket_linger,commands,3,[{file,“cowboy_websocket_linger.erl”},{line,665}]},...`
  * `message: {tcp,#Port<0.364>,<<136,130,...>>}, msg: emqx_session_mem_unknown_message`

- [#15872](https://github.com/emqx/emqx/pull/15872) CONNACK送信後に非ゼロの理由コードで切断された際に発生する警告ログ`unclean_terminate`を削除しました。

- [#15518](https://github.com/emqx/emqx/pull/15518) 多数の共有サブスクライバーが同時に切断された際にルーティングテーブルや共有サブスクリプション状態に不整合が蓄積される競合状態を解消しました。

#### アクセス制御

- [#15818](https://github.com/emqx/emqx/pull/15818) `{allow|deny, all}` ACLルールの処理を修正しました。

  これらのルールは内部的に`#`に変換されていましたが、MQTT仕様の制限により`$`で始まるトピック（例：`$testtopic/1`）にマッチしませんでした。現在は特別な内部値を使用し、`$`で始まるトピックも含めて正しくマッチするようにしています。

- [#15844](https://github.com/emqx/emqx/pull/15844) 組み込みデータベース認証器に空のユーザー名を追加することを禁止するバリデーションを追加しました。空ユーザーはHTTP API経由で削除できず、APIパスを破壊するためです。

  もし空ユーザーが存在し削除したい場合は、EMQXコンソールで以下を実行してください：

  ```erlang
  mria:transaction(emqx_authn_shard, fun() -> mnesia:delete(emqx_authn_mnesia, {'mqtt:global',<<>>}, write) end).
  ```

- [#15899](https://github.com/emqx/emqx/pull/15899) クライアント切断時に認可（authz）キャッシュを即座にクリアし、不要なメモリ消費を削減しました。

#### デプロイメント

- [#15553](https://github.com/emqx/emqx/pull/15553) Helmチャートの問題を修正しました。デフォルト値でEMQXをデプロイすると複数レプリカが起動し、1ノード以外がクラッシュしていました。クラスター展開はCommercial Licenseが必要なため、チャートのデフォルトを単一レプリカに変更しました。

- [#15712](https://github.com/emqx/emqx/pull/15712) 5.9未満からのローリングアップグレード時にノード起動に失敗する問題を修正しました。

  以前のEMQXバージョンではZIPタイムスタンプエンコーダのバグにより、DOS時間形式の30または31番目の2秒スロットに対応する無効な「秒」値がアーカイブエントリに保存されていました。

- [#15863](https://github.com/emqx/emqx/pull/15863) ライセンスクォータアラームのテキストを修正しました。

#### クラスター

- [#15788](https://github.com/emqx/emqx/pull/15788) etcdクラスター検出の問題を修正しました。共有etcdサーバーを使用した場合に異なるクラスターのEMQXノードが誤って相互に参加する問題は、etcdクライアントライブラリのバグによるものでした。

#### Smart Data Hub

- [#15810](https://github.com/emqx/emqx/pull/15810) `bytes_value`メトリクスの正しい処理のために`spb_{en,de}code`関数を導入しました。従来の`sparkplug_{en,de}code`関数は[Protobuf仕様](https://protobuf.dev/programming-guides/json/)に従い`bytes_value`をbase64エンコード/デコードしませんでした。新関数により正しい処理を行い、旧関数は後方互換性のため非推奨となりました。

#### データ統合

- [#15394](https://github.com/emqx/emqx/pull/15394) アクションのメトリクスが非同期応答の競合により不整合になる稀な競合状態を修正しました。

- [#15603](https://github.com/emqx/emqx/pull/15603) MQTTブリッジで古い接続が`Connected`と表示され、自動再接続しない問題を修正しました。

- [#15826](https://github.com/emqx/emqx/pull/15826) 制限付きACL環境でのKafkaコンシューマコネクターのヘルスチェック動作を改善しました。Kafkaブローカーが内部の`____emqx_consumer_probe`コンシューマグループへのアクセスを拒否した場合でも、EMQXは接続を正常とみなします。

- [#15827](https://github.com/emqx/emqx/pull/15827) GreptimeDBドライバーのアトムおよびプロセスリークを修正しました。

  また、GreptimeDBアクションで誤った書き込み構文を使用した場合に発生する`function_clause`エラーも修正しました。

- [#15836](https://github.com/emqx/emqx/pull/15836) Kafkaコンシューマソースの追加失敗時（例：トピックACL拒否）に返される情報を充実させました。

- [#15866](https://github.com/emqx/emqx/pull/15866) Kafkaパブリッシャーライブラリwollfを`4.0.12`にアップグレードし、Kafkaメタデータ応答で一時的にパーティションが欠落するケースの処理を改善しました。

  稀な競合状態でKafkaが不完全なパーティションリストを返すことがあります。以前はトピック再作成時にパーティション数が減った場合のみ対応していましたが、一時的な欠落には対応していませんでした。この問題によりパーティションプロデューサーが停止し、シャットダウンが無期限にブロックされることがありました。

- [#15906](https://github.com/emqx/emqx/pull/15906) KafkaパブリッシャーライブラリWolffを`4.0.12`から`4.0.13`にアップグレードし、`ProduceResponse`の`record_list_too_large`エラーを処理可能にしました。

- [#15902](https://github.com/emqx/emqx/pull/15902) MQTTクライアントライブラリを1.13.8にアップグレードしました。これによりMQTTブリッジの接続性が改善されます：

  - ピアブローカーがPINGRESPに応答しない場合、自動的に再接続します。
  - CONNACK待機中にTLS接続が切断された場合の処理が迅速になります。

- [#15910](https://github.com/emqx/emqx/pull/15910) コネクターのワーカープールで複数ワーカーが同時にクラッシュした場合に回復できない問題を修正しました。

  対象コネクター：

  - MySQL
  - PostgreSQL
  - Oracle
  - SQLServer
  - TDEngine
  - Cassandra
  - Dynamo
  - HTTP
  - Couchbase
  - GCP PubSub
  - Snowflake

  また、`gun`および関連依存関係を2.1.0にアップグレードしました。

#### API

- [#15547](https://github.com/emqx/emqx/pull/15547) REST APIで大きなボディ（例：10MB）を含むHTTPリクエストの処理失敗を修正しました。

- [#15797](https://github.com/emqx/emqx/pull/15797) EMQX 4.xとの互換性向上のため、バッチパブリッシュHTTP API（`/api/v5/publish/bulk`）において`encoding`パラメータを`payload_encoding`のエイリアスとして再導入しました。これにより、旧APIを利用するユーザーの移行問題を解消し、既存統合のソフトウェア変更を不要にします。

#### レートリミット

- [#15794](https://github.com/emqx/emqx/pull/15794) 接続レートリミットの更新動作を改善し、リスナー設定変更直後にバーストレートやレート閾値の変更が即座に反映されるようにしました。以前は内部リミッター状態の一部が正しく更新されず、設定より厳しい制限が適用されることがありました。

#### 可観測性

- [#15785](https://github.com/emqx/emqx/pull/15785) MQTTユーザー名に非ASCII文字が含まれる場合にネットワーク混雑アラームメッセージのフォーマットで発生するクラッシュを修正しました。

#### ゲートウェイ

- [#15342](https://github.com/emqx/emqx/pull/15342) NATSゲートウェイで、クライアント情報オーバーライドテンプレートが未定義のパケットフィールドを参照した際に発生するクラッシュを修正しました。未定義のアトムの代わりに空のバイナリを返すようにしました。

## 5.10.0

*リリース日: 2025-06-10*

EMQX 5.10.0へアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### コアMQTT機能

- [#15118](https://github.com/emqx/emqx/pull/15118) 新しい設定オプション`mqtt.subscription_max_qos_rules`を追加し、クライアントのサブスクライブごとに許可される最大QoSレベルを制御可能にしました。これにより、特定トピックに対するマッチングルールに基づきSUBSCRIBEパケットで要求されるQoSを制限できます。現状はSUBSCRIBEパケットのトピックに基づく限定的なマッチングルールのみサポートしています。
- [#15246](https://github.com/emqx/emqx/pull/15246) WebSocket接続のパフォーマンスとリソース消費を改善しました。
    * 合成ベンチマークで1対1のMQTTメッセージング性能を測定し、CPU使用率を約20%削減し、メモリ消費もわずかに低減しました。
    * リスナー全体の接続制限が有効な場合の接続セットアップ効率を改善し、多数の接続を管理するノードで特に効果があります。

#### デプロイメント

- [#14791](https://github.com/emqx/emqx/pull/14791) HelmチャートのEMQX StatefulSetにカスタムアノテーションをサポートし、ConfigMapやSecretの変更時に自動的にPodを再起動できるようにしました。これによりKubernetes上のEMQX管理の自動化と信頼性が向上します。

#### アクセス制御

- [#15250](https://github.com/emqx/emqx/pull/15250) LDAPバインド認証を改善し、LDAPエントリ属性から`is_superuser`フラグを正しく抽出するようにしました。以前はLDAPエントリに有効な`isSuperuser`属性があっても常に`false`に設定されていました。
- [#15249](https://github.com/emqx/emqx/pull/15249) LDAP認証と認可を改善しました。

  * LDAPの`filter`および`base_dn`設定のバリデーションを追加しました。
  * 変数展開の問題を修正しました。

#### ルールエンジン

- [#15001](https://github.com/emqx/emqx/pull/15001) ルールエンジンSQLにAIサービスを利用可能にする`ai_completion`関数を追加しました。

- [#15201](https://github.com/emqx/emqx/pull/15201) AI補完プロバイダー設定に`base_url`オプションを追加しました。

- [#15188](https://github.com/emqx/emqx/pull/15188) ルールイベントトピックにネームスペースを導入しました。

  | 旧イベントトピック                  | 新イベントトピック                   |
  | :--------------------------------- | :--------------------------------- |
  | `$events/client_connected`          | `$events/client/connected`          |
  | `$events/client_disconnected`       | `$events/client/disconnected`       |
  | `$events/client_connack`            | `$events/client/connack`            |
  | `$events/client_check_authz_complete` | `$events/auth/check_authz_complete` |
  | `$events/client_check_authn_complete` | `$events/auth/check_authn_complete` |
  | `$events/session_subscribed`        | `$events/session/subscribed`        |
  | `$events/session_unsubscribed`      | `$events/session/unsubscribed`      |
  | `$events/message_delivered`         | `$events/message/delivered`         |
  | `$events/message_acked`             | `$events/message/acked`             |
  | `$events/message_dropped`           | `$events/message/dropped`           |
  | `$events/delivery_dropped`          | `$events/message/delivery_dropped`  |
  | `$events/message_transformation_failed` | `$events/message_transformation/failed` |
  | `$events/schema_validation_failed`  | `$events/schema_validation/failed`  |

  旧イベントトピックは後方互換性のため残されています。

- [#15175](https://github.com/emqx/emqx/pull/15175) ルールエンジンでワイルドカードを使ったイベントトピックのマッチングをサポートしました。`$events/#`や`$events/sys/+`などで複数イベントを一括マッチ可能です。

#### Smart Data Hub

- [#15174](https://github.com/emqx/emqx/pull/15174) スキーマレジストリ向けにProtobufソースファイルバンドルのアップロードをサポートしました。

  例として、Protobufソースファイルバンドルが`/tmp/bundle.tar.gz`にあり、以下のファイル構成で`a.proto`がルートスキーマファイルの場合：

  ```
  .
  ├── a.proto
  ├── c.proto
  └── nested
      └── b.proto
  ```

  HTTP API経由でこのバンドルを使って新しいスキーマを作成するには：

  ```sh
  curl -v http://127.0.0.1:18083/api/v5/schema_registry_protobuf/bundle \
    -XPOST \
    -H "Authorization: Bearer xxxx" \
    -F bundle=@/tmp/bundle.tar.gz \
    -F name=my_cool_schema \
    -F root_proto_file=a.proto
  ```

#### データ統合

- [#15248](https://github.com/emqx/emqx/pull/15248) EMQXは[Doris](https://doris.apache.org/)とのデータ統合をサポートし、SQL文によるデータ書き込みが可能です。

- [#15218](https://github.com/emqx/emqx/pull/15218) Amazon MSK（Managed Streaming for Apache Kafka）接続時にKafkaパブリッシャーおよびコンシューマコネクターでIAM認証をサポートしました。EMQXがAWS EC2上で動作する場合、AWS SDKを使ってKafkaクライアント用のOAuthベアラートークンを生成します。

- [#15157](https://github.com/emqx/emqx/pull/15157) Snowflakeコネクターでパスワードの代わりに秘密鍵ファイルパスを指定できるようになりました。

  ユーザーはパスワード、秘密鍵、またはどちらも使わない（`/etc/odbc.ini`でパラメータ設定）を選択してください。

- [#14983](https://github.com/emqx/emqx/pull/14983) EMQXはS3Tablesとのデータ統合をサポートしました。

  **現状の制限事項**：
  - [S3Tables](https://docs.aws.amazon.com/AmazonS3/latest/userguide/s3-tables.html)カタログのみ対応（テーブルデータとメタデータはS3に存在する必要あり）。
  - [Icebergテーブルフォーマットバージョン2](https://iceberg.apache.org/spec/#version-2-row-level-deletes)のみ対応。
  - 以下のパーティショントランスフォーム関数のみ対応：
    - `identity`
    - `void`
    - `bucket[N]`
  - データファイルは[Avro](https://avro.apache.org/docs/1.12.0/specification/)形式のみ書き込み可能。

- [#15331](https://github.com/emqx/emqx/pull/15331) influxdbアクションで、`WriteSyntax`の`timestamp`が空欄かつルールにタイムスタンプフィールドがない場合にラインプロトコル変換が失敗する問題を修正しました。現在はシステムの現在ミリ秒値を使用し、ミリ秒精度を強制します。

- [#15348](https://github.com/emqx/emqx/pull/15348) SSLクライアント向けに`middlebox_comp_mode`を設定可能にしました。従来はTLS 1.3接続で常に有効（`true`）でしたが、デフォルトは互換性維持のため`true`のままです。

  TLSで`unexpected_message, TLS client: In state hello_retry_middlebox_assert ...`のようなエラーが発生する稀なケースでは、`middlebox_comp_mode`を`false`に設定してみてください。

#### マルチテナンシー

- [#15253](https://github.com/emqx/emqx/pull/15253) 新たに2つのマルチテナンシーAPIを追加しました：`GET /mt/ns_list_details`と`GET /mt/ns_list_managed_details`。既存の対応APIと似ていますが、ネームスペース名に加えて関連メタデータも返します。
- [#15160](https://github.com/emqx/emqx/pull/15160) マルチテナンシー管理用に`DELETE /mt/bulk_delete_ns` APIを追加し、ネームスペースを一括削除可能にしました。

#### CLI

- [#15158](https://github.com/emqx/emqx/pull/15158) 新しいコマンド`emqx ctl conf remove x.y.z`を追加し、既存設定からキー`x.y.z`を削除できるようにしました。

#### ゲートウェイ

- [#15138](https://github.com/emqx/emqx/pull/15138) TCP/TLS、WS/WSSトランスポートプロトコルでNATSクライアント接続を受け入れるNATSゲートウェイを導入しました。

  例として、NATSメッセージ：

  ```
  PUB sub.t 5
  hello
  ```

  はMQTTメッセージのトピック`sub/t`、ペイロード`hello`に変換され、ルールエンジンやデータ統合など既存のEMQX機能とシームレスに連携します。

#### Durable Storage

- [#15043](https://github.com/emqx/emqx/pull/15043) DS Raftバックエンドに基本的なメトリクスを計装し、クラスター状態、データベース概要、シャードレプリケーション、レプリカ遷移の洞察を提供するようにしました。

### バグ修正

#### アクセス制御

- [#15184](https://github.com/emqx/emqx/pull/15184) 新しい禁止リストレコード作成失敗時のエラーメッセージ形式が不正だった問題を修正しました。

#### クラスター

- [#15304](https://github.com/emqx/emqx/pull/15304) `static`ディスカバリ戦略使用時にレプリカノードがコアノード検出に失敗する問題を修正しました。

  以前は`static_seeds`リストに明示的に含まれないコアノードを無視しており、不整合なクラスター状態や負荷不均衡を招いていました。

- [#15180](https://github.com/emqx/emqx/pull/15180) `ekka_locker`でRPC（`badrpc`）エラーを正しく処理せず、誤検知でロック成功と判定される問題を修正しました。これによりクラスター展開でロック状態の不整合やデッドロックを防止します。

#### セキュリティ

- [#15159](https://github.com/emqx/emqx/pull/15159) CRL配布ポイント（CDP）処理を改善しました。CDP URLの連続更新失敗（デフォルトタイムアウト60秒）時に、該当URLを除外して以降の更新試行を停止し、エラーログの繰り返しを防止します。

#### ルールエンジン

- [#15247](https://github.com/emqx/emqx/pull/15247) `emqx ctl conf remove dashboard.sso.<BACKEND_NAME>`実行時に`function_clause`エラーログが出力される問題を修正しました。

#### Smart Data Hub

- [#15285](https://github.com/emqx/emqx/pull/15285) 外部HTTPスキーマリクエストに`content-type`ヘッダーを追加しました。
- [#15224](https://github.com/emqx/emqx/pull/15224) ダッシュボード経由で外部スキーマレジストリを更新するとパスワードが`******`に誤って変更される問題を修正しました。
- [#15190](https://github.com/emqx/emqx/pull/15190) メッセージ変換でハードコードされたQoSおよびトピックの設定をサポートしました。

#### データ統合

- [#15274](https://github.com/emqx/emqx/pull/15274) Postgres、Matrix、TimescaleDBコネクターのヘルスチェック失敗時に完全再接続をトリガーするようにしました。以前は接続が使えなくなってもハングし、OOM問題を引き起こす可能性がありました。

- [#15234](https://github.com/emqx/emqx/pull/15234) ルールテスト時にアクションが未インストールの場合やRepublish Fallbackアクションのトレースイベントを追加し、フロントエンドで表示可能にしました。

- [#15219](https://github.com/emqx/emqx/pull/15219) Clickhouseコネクターのヘルスチェックタイムアウト時のログ量を削減し、タイムアウト時は`disconnected`ではなく`connecting`状態にマークするようにしました。これにより完全な再接続試行が不要になります。

- [#15154](https://github.com/emqx/emqx/pull/15154) 集約モード（S3、Azure Blob Storage、Snowflake）で動作するアクションの稀な競合状態を修正し、以下のようなクラッシュログの発生を防止しました：

  ```
  ** Reason for termination ==
  ** {function_clause,[{emqx_connector_aggregator,handle_close_buffer,[...], ...
  ```

- [#15147](https://github.com/emqx/emqx/pull/15147) シミュレート入力データでルールテスト実行時、一部アクションがリクエストレンダリング後にトレースイベントを出力しない問題を修正しました。

  対象アクション：
  - Couchbase
  - Snowflake
  - IoTDB（Thriftドライバー）

- [#15306](https://github.com/emqx/emqx/pull/15306) コネクターのヘルスチェック応答が常に依存するすべてのアクションとソースのヘルスチェックをトリガーしていた問題を修正しました。

#### マルチテナンシー

- [#15242](https://github.com/emqx/emqx/pull/15242) マルチテナンシーのリミッター設定後にノード再起動すると、以下のようなログが初期化時に記録される問題を修正しました：

  ```
  2025-05-15T16:45:13.276895+08:00 [error] clientid: ns3mqttx_620053b2_100, msg: hook_callback_exception, peername: 127.0.0.1:39364, username: ns3, reason: {limiter_group_not_found,{mt_tenant,<<"ns3">>}}, stacktrace: [{emqx_limiter,connect,1,[{file,"emqx_limiter.erl"},{line,134}]}
  ```

#### 可観測性

- [#15299](https://github.com/emqx/emqx/pull/15299) OpenTelemetryメトリクスのエクスポート時に発生する`badarg`エラーを修正しました。

#### テレメトリー

- [#15216](https://github.com/emqx/emqx/pull/15216) プラグインが有効な状態で`emqx_telemetry`プロセスがクラッシュする問題を修正しました。

## 5.9.4

*リリース日: 2026-11-27*

EMQX 5.9.4へアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### プラットフォームサポートおよびライセンス

- [#16853](https://github.com/emqx/emqx/pull/16853) v5ライセンスパーサーをv6ライセンスキーに対しても前方互換性を持つようにしました。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、および互換ディストリビューション向けにEnterprise Linux 10（EL10）パッケージを追加しました。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04パッケージを追加しました。

#### 可観測性およびパフォーマンス

- [#16746](https://github.com/emqx/emqx/pull/16746) `os_mon`をデフォルトでシステム全体のメモリ統計のみ収集するように設定し、プロセスごとのメモリスキャンのオーバーヘッドを削減しました。

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheusメトリクス収集のオーバーヘッドを削減するため、Mria統計の重複クエリを回避しました。

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafkaソースのポーリング動作を改善し、レコードがない場合でも空バッチを即時返すのではなく短時間待機するようにしました。これにより不要なポーリング遅延を減らし、Kafkaコンシューマーが新規レコードをより一貫して受信できるようになります。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5のユーザープロパティ解析コストを二次関数的から線形に削減しました。

  以前は多くのユーザープロパティを含むCONNECT、PUBLISH、SUBSCRIBEパケットで、各プロパティをリスト末尾に追加するためスケジューラ時間が超線形に増加していました。解析はエントリ数に対して線形にスケールし、ワイヤ順序は保持されます。

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証および認可バックエンドのアイドルプロセスとメモリオーバーヘッドを削減するため、未使用のバッファワーカープールを作成しなくなりました。

- [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプションHTTP APIの深いページングクエリを改善し、各ターゲットノードでメモリ内にサブスクリプション行を蓄積し、ページネーションバッチごとにRPCを発行するのを回避しました。

#### セキュリティ強化

- [#17200](https://github.com/emqx/emqx/pull/17200) プラグインパッケージ内のファイルがプラグインインストールディレクトリ外に展開されるのを防止しました。`emqx ctl plugins allow <name-vsn>`による許可は5分で期限切れとなり、パッケージのSHA-256ダイジェストに紐付け可能です。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびそれをラップするダッシュボードのアップロード）成功時に、アップロードを許可したクラスタ全体の`emqx ctl plugins allow <name-vsn>`エントリを即座に取り消すようにしました。これにより、同じ許可を使って異なるtarballのアップロードを繰り返すことができなくなります。5分のTTLは引き続き適用されますが、一般的なパスでの許可期間が短縮されます。

- [#17039](https://github.com/emqx/emqx/pull/17039) ダッシュボードのユーザーアカウント管理エンドポイントへのAPIキーアクセスを制限しました。

  以前は`administrator`ロールのAPIキーがHTTP Basic認証で`POST/DELETE /users/:username/mfa`や`POST /users/:username/change_pwd`を呼び出せ、他ユーザーのMFAリセットやパスワード変更が可能でした。これにより人間のダッシュボードセッションと機械APIキーの分離が破られていました。

  現在はAPIキー経由でこれらのエンドポイントにアクセスすると`401 API_KEY_NOT_ALLOW`を返します。`/users`、`/users/:username`、`/logout`、`/api_key`へのAPIキーアクセス制限と整合しています。ダッシュボードユーザーは従来通りベアラートークン（JWT）セッションで自身のMFAやパスワードを管理可能です。

- [#17169](https://github.com/emqx/emqx/pull/17169) データバックアップエンドポイントでのAPIキーによるダッシュボードアカウントおよびAPIキーのエクスポート・インポートを制限しました。

  `POST /data/export`をAPIキーで呼び出すと、`dashboard_users`と`api_keys`のmnesiaテーブルセットが結果アーカイブから静かに除外されます。`POST /data/import`をAPIキーで呼び出し、アップロードされたバックアップにこれらのテーブルセットが含まれる場合は`403 FORBIDDEN`を返します。

  ダッシュボードのベアラートークン（ログイン）呼び出しは影響を受けず、ダッシュボードユーザーやAPIキーを含む完全なデータベースのバックアップ・復元が可能です。

  これにより、バックアップエンドポイントのAPIキーアクセスルールが`/users`および`/api_key`のルールと整合します。

- [#17188](https://github.com/emqx/emqx/pull/17188) 認証なしの`GET /status?format=json`レスポンスからEMQXリリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報が非認証者に漏れないようにしました。バージョン情報は認証済みのノード情報APIで引き続き取得可能です。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式EMQX Dockerイメージのセキュリティ強化を行い、イメージスキャナーの指摘を解消しました：

  - ランタイムイメージビルド時にDebianのセキュリティアップグレードを適用し、最新のパッチ済み`libssl3t64`を取り込みました。
  - 未使用の`libgnutls30t64`パッケージを削除しました。EMQXはErlang/OTP経由でOpenSSLを使用しGnuTLSはリンクしないため、`curl`の依存としてのみ存在していました。
  - Debianの`curl`パッケージをOpenSSL対応の静的リンク済み`curl`バイナリ（<https://github.com/stunnel/static-curl>）に置き換えました。これにより`librtmp1`経由で`libgnutls30t64`が再導入されるのを防ぎます。コンテナのヘルスチェックでの`curl`呼び出しは従来通り動作します。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXYプロトコルv2やHTTP認証・認可バックエンドで受け取る証明書の識別フィールドを検証するようにしました。

- [#17322](https://github.com/emqx/emqx/pull/17322) HTTPアクションでTLSサーバー名、クライアント属性、HTTPヘッダーの検証を強化しました。

- [#17539](https://github.com/emqx/emqx/pull/17539) `esaml`を1.1.5にアップデートし、SAMLレスポンスおよびメタデータ読み込み時のXMLエンティティ展開を無効化しました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイで、クライアントが提供した電話番号が認証時に確立された番号と一致するかチェックするようになりました。

- [#17857](https://github.com/emqx/emqx/pull/17857) ログ、トレース、APIレスポンスにおける機密情報のマスキングを改善しました。

  認証・認可バックエンドのクエリトレース、JWT署名鍵（`jose_jwk`レコード内）、HTTPコネクターのリクエストヘッダー、Prometheus設定APIレスポンス、認証器作成レスポンスなどで一貫してシークレットが隠されます。

- [#18205](https://github.com/emqx/emqx/pull/18205) データバックアップアーカイブのインポート時に、バックアップファイルの内容が意図したテーブルにのみ復元されるよう検証を強化しました。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSubパブリッシャーおよびコンシューマコネクターでJSONサービスアカウント認証を使用する場合、HTTP APIのレスポンスで`service_account_json`をマスクするようにしました。

- [#18328](https://github.com/emqx/emqx/pull/18328) SnowflakeコネクターがSnowflakeエンドポイント接続時に設定された`ssl`オプションを適用するようになりました。以前は`ssl`設定を無視し、サーバー証明書の検証を行っていませんでした。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用RESTエンドポイントでシークレットを平文で返さないようにしました：

  - `GET /listeners`および`GET /listeners/{id}`でリスナーの`ssl_options.password`を`******`と表示します。
  - `GET /exhooks`および`GET /exhooks/{name}`でgRPCクライアントの`ssl.password`を`******`と表示します。
  - `POST /license`の監査ログエントリでリクエストボディを`******`と記録し、ライセンスキーが`GET /audit`結果に表示されないようにします。

  リスナーやexhookサーバーの更新時に`******`プレースホルダーを含むボディを送信すると、保存済みのシークレットは変更されません。

  HOCONを0.46.3にアップグレードしました。このリリースでは配列型設定フィールド内の機密値を`******`で表示し、設定検証エラーログに機密値を出力しなくなりました。

- [#18356](https://github.com/emqx/emqx/pull/18356) ノード起動完了までMQTT接続を拒否するようにし、認証、認可、プラグインのセキュリティフックが有効になる前にリスナーがトラフィックを処理しないようにしました。`GET /status`はこの起動期間中HTTP 503を返し、ロードバランサーがノードを迂回可能にします。

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name`を強化し、リクエストボディに存在するフィールドのみを更新するようにしました。以前は部分更新時に指定されていないフィールドも書き換えられ、管理者がAPIキーの権限を誤って変更する可能性がありました。このエンドポイントは既に管理者権限が必要です。

- [#19030](https://github.com/emqx/emqx/pull/19030) 非管理者のダッシュボードユーザーおよびAPIキーは、`GET /api/v5/configs` でグローバル設定を `text/plain` として要求した場合に `403` レスポンスを受け取るようになりました。管理者のみがこのドキュメントをエクスポート可能であり、これは `GET /configs` -> `PUT /configs` ワークフローの平文側にあたります。同じエンドポイントの編集済み `application/json` バリアントは変更されておらず、すべての認証済みユーザーが利用可能です。

- [#17451](https://github.com/emqx/emqx/pull/17451), [#17553](https://github.com/emqx/emqx/pull/17553), [#19305](https://github.com/emqx/emqx/pull/19305) バックアップファイルのダウンロード（`GET /api/v5/data/files/:filename`）を管理者に制限しました。ビューアーAPIキーはダッシュボードビューアーと同様に403レスポンスを受け取ります。ビューアーは引き続き `GET /api/v5/data/files` でバックアップファイルの一覧を取得可能です。

- [#19716](https://github.com/emqx/emqx/pull/19716) バンドルされたCAトラストストアを2026-10-20時点のMozilla CAセットに更新しました。

  バンドルはcertifi 2.10.0（142証明書）から118証明書に移行しました。含まれなくなったルートには `emSign ECC Root CA - G3`、`AAA Certificate Services`、`emSign Root CA - C1`、`emSign ECC Root CA - C3`、`SecureSign Root CA12`、`Atos TrustedRoot 2011` などがあり、Mozillaが追加した `SECOM TLS RSA Root CA 2024`、`SECOM TLS ECC Root CA 2024`、`Telia RSA TLS Root CA v3`、`Telia EC TLS Root CA v3` などのルートが追加されています。

  HackneyはデフォルトでバンドルされたCA証明書を使ってHTTPSサーバー証明書を検証します。コネクターがこれらのリクエストに `cacertfile` をサポートしている場合、カスタムCAファイルを設定可能です。

- [#19802](https://github.com/emqx/emqx/pull/19802) GCP PubSub Producerのリクエストボディがログやトレースから適切に編集されていなかった問題を修正しました。大きなボディの場合、CPUおよびメモリ使用量の増加や、`ehttpc` プロセスがログメッセージをフォーマットする際の `long_schedule` や `large_heap` 警告が発生していました。

- [#19883](https://github.com/emqx/emqx/pull/19883) ルールエンジンSQLの `jq` 関数において、`env` と `$ENV` は空のオブジェクトとして評価されるようになりました。

- [#20029](https://github.com/emqx/emqx/pull/20029) MQTT-SNのQoS -1のパブリッシュは、他のパブリッシュと同様にゲートウェイ認証およびパブリッシュ認可を通過するようになりました。

- [#20116](https://github.com/emqx/emqx/pull/20116) Hackneyを更新し、バンドルされたCA証明書を用いた標準TLS証明書パス検証を使用するようにしました。

- [#16452](https://github.com/emqx/emqx/pull/16452), [#19989](https://github.com/emqx/emqx/pull/19989), [#20149](https://github.com/emqx/emqx/pull/20149), [#20194](https://github.com/emqx/emqx/pull/20194) クラスターRPCのセキュリティ向上のため `gen_rpc` を3.5.4に更新しました。認証パケット形式は変更ありません。到達不能なピアへの接続失敗時のログは短縮され、レート制限されるようになりました。

- [#20155](https://github.com/emqx/emqx/pull/20155) ダッシュボード、REST API、WebSocketリスナーのHTTPリクエスト解析を厳格化しました：

  - HTTP/2リクエストのデコード済みヘッダーは32KBに制限されます。超過時は `ENHANCE_YOUR_CALM` エラーコードでHTTP/2ストリームをリセットし、同一接続の他のリクエストには影響しません。
  - 38ビットを超える整数をエンコードしたHTTP/2ヘッダーブロックは接続エラーで拒否されます。
  - HTTP/1.1リクエストで100行を超えるヘッダーはステータス431で拒否されます。ヘッダー名の重複も含みます。
  - HTTP/1.1リクエストボディのチャンクサイズが16進数で16桁を超える場合は拒否されます。
  - マルチパートリクエストボディのパートヘッダーブロックが2048バイトを超える場合は拒否されます。

  EMQXは、ExHookやExProto gRPCサーバーなどから受信するHTTP/2レスポンスのヘッダーおよびトレーラーにも32KB制限を適用します。サーバーが大きなメタデータを返すとgRPC呼び出しは失敗します。

- [#20188](https://github.com/emqx/emqx/pull/20188) ダッシュボードのLDAPシングルサインオンおよび `bind` メソッドを使ったLDAP認証において、空のパスワードはLDAPサーバーにバインドリクエストを送信せずに不正として拒否されるようになりました。

- [#20203](https://github.com/emqx/emqx/pull/20203) クラスターリンクのルートレプリケーション操作タイプを検証するようになりました。

### バグ修正

#### Core MQTT機能

- [#16349](https://github.com/emqx/emqx/pull/16349) MQTT v5接続でのrequest-response-informationプロパティ処理時の型不一致によるクラッシュを修正しました。

- [#16671](https://github.com/emqx/emqx/pull/16671) セッションテイクオーバーや破棄時に `disconnected_at` が `connected_at` より後になるタイムスタンプ順序の問題を修正しました。

  従来は `disconnected_at` が遅れて記録され、新しいセッションの `connected_at` より後になることがあり、外部でクライアントのプレゼンス状態を追跡しづらくなっていました。

  修正後はテイクオーバー開始時または破棄受信時に即座に `disconnected_at` を記録し、新しいセッションの `connected_at` より遅くならないようにしました。これにより外部プレゼンス追跡のタイムスタンプ順序が正しくなります。

  ※異なるクラスターのノードからイベントが発行される場合、観測される順序はノード間の時計同期にも依存します。

- [#17097](https://github.com/emqx/emqx/pull/17097) `retainer.enable` を実際のランタイムスイッチとして復元しました。これにより、`mqtt.retain_available` に頼らずに、MQTTのリテインメッセージプロトコルサポートを有効にしたままリテインメッセージのストレージだけを無効化できます。

- [#17386](https://github.com/emqx/emqx/pull/17386) セッションテイクオーバー後、ダッシュボードやREST APIのチャネル情報（`mqueue_len`、`inflight_cnt`）がテイクオーバー再生完了直後に即時更新されるようになりました。従来は次の15秒ごとの統計更新まで待っていました。

- [#17424](https://github.com/emqx/emqx/pull/17424) クライアントIDの重複または古いエントリが残るグローバルセッションレジストリのリークを修正しました。

  破棄およびテイクオーバーキックRPCハンドラは、対象プロセスが生存していない場合にレジストリ行を削除するようになり、接続パスの登録スロットルはトゥームストーン行（ローカルチャネル状態なし）を認識して新規接続を無期限にブロックしなくなりました。

- [#18538](https://github.com/emqx/emqx/pull/18538) マルチテナンシークライアントリストが、異なるネームスペースで再接続した永続セッションを正しく追従しない問題を修正しました。

  従来はクライアントが既存セッションを再開（`clean_start=false`）した際にネームスペースが変更されると、古いネームスペースのリストにのみ表示され、新しいネームスペースのリストに含まれませんでした。現在はクライアントが接続したネームスペースを常に反映します。

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。

  従来はパブリッシュ経路のアプリケーションが停止してもリスナーはクライアントトラフィックを受け付け続け、パブリッシュクライアントがルールエンジンなどで多数の `hook_callback_exception` エラーを発生させていました。リスナーを先に停止することで、アプリケーション停止中のクライアントトラフィック処理を防止します。

  また、シャットダウン開始時点で `GET /status` がノードを非稼働として報告し、ロードバランサーが新規接続を停止するようにしました。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECTパケット前に受信した不正なパケットで接続プロセスがクラッシュする問題を修正し、接続を閉じるようにしました。

- [#19643](https://github.com/emqx/emqx/pull/19643) WebSocket上のMQTTパケット順序の問題を修正しました。完全なパケットに続いて不完全または不正なパケットが含まれる場合に接続プロセスがクラッシュするのを防止しました。

  ノードの退避やリバランス後にセッションが期限切れになる際の不要なエラーログも修正しました。

- [#19730](https://github.com/emqx/emqx/pull/19730), [#19809](https://github.com/emqx/emqx/pull/19809) MQTTパケットのゼロのRemaining Lengthの不整合な処理を修正し、MQTT 5.0のUser Propertiesの不完全な処理のエラーハンドリングを改善しました。

- [#20140](https://github.com/emqx/emqx/pull/20140) Remaining Lengthが4バイトを超えるMQTTパケットを不正として拒否するようにしました。MQTT仕様では最大4バイトです。

#### データ統合

- [#16263](https://github.com/emqx/emqx/pull/16263) Kafkaソースコネクターのヘルスチェックは、以前はすべてのパーティションのリーダー接続を検証していました。クラスター展開では各EMQXノードが割り当てられたパーティションのみを担当するため、割り当てられていないパーティションのリーダー接続がアイドル状態となり、Kafkaがタイムアウトで接続を切断することで誤検知が発生していました。

  現在は割り当てられたパーティションのリーダー接続のみを検証し、不要なアイドル接続と誤警報を防止します。

- [#16336](https://github.com/emqx/emqx/pull/16336) ダッシュボードからの接続テストやコネクター停止時にタイムアウトが発生する可能性のある競合状態を修正しました。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDBコネクターのRestAPIドライバー使用時、ヘルスチェックで資格情報が検証されなかった問題を修正しました。現在はヘルスチェック時にno-opクエリを送信し、クライアント資格情報の誤設定を早期に検出可能です。

- [#16415](https://github.com/emqx/emqx/pull/16415) Apache Pulsarクライアントを2.1.2にアップグレードしました。

  Pulsarプロデューサーアクションの `batch_size` が `1` に設定されている場合、単一メッセージを単一要素バッチとしてではなく単独でエンコードするようになりました。これによりKey Share戦略を使うコンシューマー間での負荷分散が改善されます。

- [#16508](https://github.com/emqx/emqx/pull/16508) MQTTソースのコネクターが接続を失って回復した際、トピックの再サブスクライブが行われず、コネクターの再起動までソースが動作しなかった問題を修正しました。現在は再接続時に再サブスクライブします。

- [#16618](https://github.com/emqx/emqx/pull/16618) Kafkaのリクエストタイムアウトはメタデータリクエストタイムアウトの少なくとも2倍（最小30秒）に自動設定されるようになりました。これによりメタデータリクエストが長引いた場合の不要な再接続やリトライが減少します。特にメタデータリクエストタイムアウトが小さい値に設定されている場合に有効です。

- [#16724](https://github.com/emqx/emqx/pull/16724) RabbitMQコネクター/アクション/ソースで、接続やチャネルプロセスが予期せず終了した場合に再起動なしで回復しなかった問題を修正しました。

- [#16935](https://github.com/emqx/emqx/pull/16935) Azure Blob Storageアクションの集約モードで、コンテナ内に多数のBlobがある場合にヘルスチェックがタイムアウトする問題を修正しました。

- [#16971](https://github.com/emqx/emqx/pull/16971) HTTPおよびGCP PubSubアクションで、理由が `closing` の一時的な接続エラーを回復可能なエラーとして扱うようにパッチを適用し、ログノイズを削減しました。

- [#17085](https://github.com/emqx/emqx/pull/17085) MQTTソースで、コネクターが `clean_start = false` を使用し、セッションにメッセージがあるブローカーに再接続した場合に、これらのメッセージがルールアクションをトリガーしなかった問題を修正しました。

- [#17109](https://github.com/emqx/emqx/pull/17109) PostgreSQLコネクターの無効化されたプリペアドステートメントモードでのクエリ実行を修正しました。従来は同時クエリが干渉しエラーを引き起こすことがありました。

- [#17112](https://github.com/emqx/emqx/pull/17112) RocketMQコネクターの分離を修正しました。誤設定または到達不能なRocketMQコネクターが同一ノードの他のRocketMQコネクターを不安定化させなくなりました。以前は到達不能なブローカーを持つ1つのコネクターが共有クライアントスーパーバイザーを最大60秒停止させ、兄弟コネクターが `resource_health_check_timed_out` でフラップし、ダッシュボード操作がハングしていました。

  デフォルトのTCP/TLS接続タイムアウトも60秒から10秒に短縮され、誤設定サーバーが速やかに失敗として検出されるようになりました。

- [#17184](https://github.com/emqx/emqx/pull/17184) 高負荷時にMongoDBプロセスへのタイムアウト呼び出しが回復不能エラーと解釈されリトライされなかった問題を修正しました。現在はこのようなイベントでメッセージがリトライされます。

  このようなイベントでは以下のようなログが出力されていました：

  ```text
  {"stacktrace":["{emqx_mongodb,on_query,3,[{file,\"emqx_mongodb.erl\"},{line,236}]}","{emqx_resource_buffer_worker,apply_query_fun,9,[{file,\"emqx_resource_buffer_worker.erl\"},{line,1514}]}","{emqx_resource_buffer_worker,call_query2,8,[{file,\"emqx_resource_buffer_worker.erl\"},{line,1355}]}","{emqx_resource_buffer_worker,do_flush,2,[{file,\"emqx_resource_buffer_worker.erl\"},{line,768}]}","{gen_statem,loop_state_callback,11,[{file,\"gen_statem.erl\"},{line,3735}]}","{proc_lib,init_p_do_apply,3,[{file,\"proc_lib.erl\"},{line,329}]}"],"request":"...","name":"call_query","id":"action:mongodb:xxx:connector:mongodb:xxx","error":"{error,{case_clause,{error,{timeout,{gen_server,call,[<0.215642180.3>,{checkout,#Ref<0.2539918795.141557761.165483>,true},5000]}}}}}"}...
  ```

- [#17210](https://github.com/emqx/emqx/pull/17210) ドキュメントには記載されていたが実際のデータに存在しなかった `$events/client/connack` ルールイベントの `connected_at` フィールドを追加しました。

- [#17302](https://github.com/emqx/emqx/pull/17302) Kafkaクライアントライブラリをアップグレードしました：`brod` 4.5.2 → 4.5.4、`wolff` 4.1.7 → 4.1.10。

  Kafkaプロデューサーおよびコンシューマー統合に関する以下のユーザーに見える修正が含まれます：

  - SASL再認証中の接続競合状態を修正し、キューイングされたproduceリクエストのドロップや同期produce呼び出しのタイムアウトを防止。
  - リーダー接続の再接続を改善し、アイドルタイムアウト切断直後に古い死んだ接続が返される問題を解消。

- [#17346](https://github.com/emqx/emqx/pull/17346) RocketMQクライアント依存を `v0.7.2` にアップグレードし、非同期プロデューサーリクエストのメモリ増加問題を修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storageコネクターのヘルスチェックが、ストレージアカウントに多数のコンテナがある場合にタイムアウトまたは大きな帯域幅コストを発生させる問題を修正しました。#16935 の補完修正です。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafkaクライアントライブラリ `brod` を4.5.4から4.5.5にアップグレードしました。

  Kafka 2.2.0に対するコンシューマーグループ参加失敗を修正しました。ブローカーが `member_id_required` を返す場合、以前はbrodが割り当てられたメンバーIDを破棄していましたが、現在はリトライに使用します。

- [#17597](https://github.com/emqx/emqx/pull/17597) 認証が必要なMongoDB 8.0+への接続失敗を修正しました。ドライバーは以前認証前に `buildInfo` を問い合わせて認証メカニズムを選択していましたが、MongoDB 8.0は認証済み呼び出し元に制限しました。ドライバーはプローブをスキップし、すべてのサポート対象MongoDBバージョンが受け入れるSCRAM-SHA-1を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備/ステータスチェックを修正し、SQLを実行せずに解析し、サポートされないトップレベルのDDL/DCL/TCL文を拒否するようにしました。ペイロードプレースホルダーが最後のバインドパラメータの場合、4000バイトを超えるテキストペイロードのサポートも改善しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) GCP PubSubコンシューマーソースで、サービスアカウントにトピックのサブスクリプション作成権限がない状態でソースを作成した場合、権限付与後も `connected` 状態にならなかった問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) ConfluentプロデューサーコネクターでTLSピア検証を許可するオプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSubプロデューサー/コンシューマーコネクターでTLSピア検証を許可するオプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクターの更新後にアクションバッファワーカーがブロックされ、次のリトライ間隔までメッセージがキューに残る問題を修正しました。

- [#17954](https://github.com/emqx/emqx/pull/17954) GreptimeDBの非同期バッチで、低書き込みレート時にヘルスチェック後にフラッシュされない問題を修正しました。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafkaプロデューサーアクションのリトライメトリクスを修正しました。アクションの `retried`、`retried.success`、`retried.failed` カウンターは、ブローカー再接続後に内部バッファが再送したメッセージを反映し、オペレーターがリトライメッセージの最終的な成功/失敗を判別可能になりました。以前は内部リトライ数に関わらずこれらのカウンターは常に `0` でした。`success` と `failed` カウンターは影響を受けず、二重計上されません。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafkaプロデューサーのメモリモードバッファで `max_linger_time` が再び有効になりました（Kafkaクライアントライブラリwolffを4.1.11にアップグレード）。バッチが満たない場合、プロデューサーは `max_linger_time` まで待機して追加メッセージを受け付け、パブリッシュリクエストの頻度を減らします。満バッチ分のデータが揃うと即時送信され、パブリッシュ経路は遅延しません。デフォルトの `max_linger_time = 0` は従来の即時送信動作を維持します。

  Azure Event HubsおよびConfluentプロデューサーコネクターにも同様に適用されます。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearchアクションの `index` と `id` 値をリクエストパス作成時にURLエンコードするようにしました。これにより、テンプレート値に含まれる `#` や `/` などの文字がパスセグメント内のリテラルテキストとして扱われ、リクエストターゲットが変わらなくなります。JSONリクエストボディは影響を受けません。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server、MySQLシンクでバッチ挿入有効時のテンプレート化INSERT SQL文の処理を修正しました。

  従来は手動入力テンプレートの構文エラーや補間問題により、SQL文が不正になることが多くありました。

  現在はアクション作成時にSQL文を完全に解析し、不正なSQLは拒否します。レンダリング時には正しいエスケープが強制されます。安定した動作のため、使用可能なSQL機能を制限しています。特にSQL文中のコメントは拒否しますが、定数値、文字列と文字列補間、算術、関数、条件式、条件演算子の大部分はサポートします。

  MySQLは `ON DUPLICATE KEY UPDATE` をサポートし、ClickHouseは `FORMAT Values` と `FORMAT JSONCompactEachRow` をサポート、TDengineは `INSERT ... USING ... TAGS` とテーブル識別子補間をサポートします。

  MySQLテンプレートの一貫したレンダリングのため、MySQLシンクはすべての接続で `ANSI_QUOTES` と `NO_BACKSLASH_ESCAPES` モードを無条件に無効化し、それに応じて文を処理します。

  ClickHouseシンクはSQLテンプレートからバッチ値区切り文字を推測し、設定された `batch_value_separator` の値を無視します。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengineアクションのエラーを修正しました。アクションが見つからない場合、エラーがコネクターIDではなくアクションIDを示すようにしました。以前は有効なコネクターIDが無効と誤認されていました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷時にGreptimeDBコネクターが接続と切断を繰り返す問題を修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDBが応答しない場合のみ失敗します。

- [#19107](https://github.com/emqx/emqx/pull/19107) 高負荷時にGCP PubSubプロデューサーおよびHTTPアクションが `{error,closed}` 理由の回復不能エラーを報告することがありました。これらのエラーはリモートサーバーが接続を閉じる際に発生するため、現在は回復可能と見なされます。

- [#19369](https://github.com/emqx/emqx/pull/19369) Postgresアクションおよび派生ファミリーのヘルスチェックで、テーブル存在確認のトランザクションが次のヘルスチェックまでアクティブでロックを保持していた問題を修正しました。現在はテーブル存在確認終了時にトランザクションを終了します。

- [#19534](https://github.com/emqx/emqx/pull/19534) HTTPアクションは非同期クエリ内で回復可能なHTTPレスポンスを即時リトライしなくなりました。両コネクターコールバックはこれらのエラーをアクションバッファに返し、リトライは `resume_interval` と `request_ttl` で制御されます。

- [#19844](https://github.com/emqx/emqx/pull/19844) MongoDBアクションの冗長なヘルスチェックを削除しました。以前は各アクションが追加のヘルスチェックを行い、アクション数に応じてチェック数が増加し、タイムアウトや接続プール競合（`mongodb_connector_pool_checkout_timeout` エラー）を引き起こしていました。

- [#19994](https://github.com/emqx/emqx/pull/19994) KafkaおよびConfluentプロデューサーアクションで、アックが無効（`required_acks = none`）の場合にメモリ使用量が増加する問題を修正しました。

- [#20061](https://github.com/emqx/emqx/pull/20061) 高負荷時にGCP PubSubプロデューサーおよびHTTPアクションが `{error,einval}` 理由の回復不能エラーを報告することがありました。これらのエラーはリモートサーバーが接続を閉じる際に発生するため、現在は回復可能と見なされます。

- [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQLアクションや派生アクション作成時のSQL解析が、ターゲットテーブルのロックを残しテーブル変更を妨げていた問題を修正しました。解析トランザクションは解析完了時に終了します。

  PostgreSQLクライアント接続にはアプリケーション名 `emqx` がタグ付けされます。

#### ゲートウェイ

- [#16606](https://github.com/emqx/emqx/pull/16606) DTLS上の接続モードで動作するCoAPゲートウェイを修正しました。

- [#17426](https://github.com/emqx/emqx/pull/17426) JT/T 808ゲートウェイスキーマ検証を修正し、`allow_anonymous` が `true` の場合に `registry` と `authentication` のURLが空または省略可能になりました。従来は `not_empty` バリデーターが両フィールドに常に適用され、匿名モードで空文字を送信すると400エラーになっていました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SNは、スリープクライアントがスリープ時間を超過した場合に設定されたWillメッセージをパブリッシュし、クライアントが正常に切断した場合はWillメッセージをパブリッシュしなくなりました。

#### アクセス制御

- [#16541](https://github.com/emqx/emqx/pull/16541) OIDCイシュアURLの保存時に末尾のスラッシュ設定を保持し、プロバイダーのディスカバリードキュメントと一致させるようにしました。

- [#16304](https://github.com/emqx/emqx/pull/16304) EMQXを5.3.0以前のバージョンからアップグレードした際に多要素認証（MFA）が有効化できなかった問題を修正しました。ログインユーザーデータベースの互換性の問題が原因でした。

- [#16690](https://github.com/emqx/emqx/pull/16690) CRLキャッシュの回帰を修正しました。`emqx_crl_cache:evict/1` が内部URL状態を完全にクリアしていませんでした。削除後、同じCRL URLは次回使用時に正しく再登録され、リフレッシュタイマーが復元され、接続ごとのHTTPフェッチの繰り返しを回避します。

- [#17012](https://github.com/emqx/emqx/pull/17012) パスワードなしのCONNECTパケット時にパスワードベース認証バックエンドが認証チェーンを継続するように修正しました。以前はパスワードなし接続で最初のパスワードベース認証器（組み込みDB、MySQL、PostgreSQL、MongoDB、Redis、LDAP）がエラーを返し、後続の認証器が試行されませんでした。

- [#17645](https://github.com/emqx/emqx/pull/17645) JWT認証で使用されるJWKS取得クライアントのHTTP/1.1プロトコル準拠問題を修正しました。以前のバージョンはErlang/OTPの `inets` HTTPクライアントの既定動作により空の `TE:` ヘッダーを送信していました（inets 9.4.2 / OTP 28.1で修正済み）。一部のIDプロバイダー（特にPingFederate）はこれを `503` やTCPリセットで拒否します。EMQXはJWKS取得時に明示的に有効な `TE: trailers` ヘッダーを送信します。

#### Erlangランタイム

- [#20124](https://github.com/emqx/emqx/pull/20124), [#20233](https://github.com/emqx/emqx/pull/20233) Erlang/OTPを27.3.4.2-11に更新しました。これによりJWKSリフレッシュ時のHTTPクライアントメモリリークと、不正なErlang外部タームデータのデコード時のノードクラッシュの可能性が修正されます。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのルートレプリケーションプロトコルのリカバリーシーケンスで、リモート側が再ブートストラップを必要としているにもかかわらず誤ってスキップしていた問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) クラスターリンクのガベージコレクションロジックで、複数の独立したクラスターリンクが設定され、一部のリンクが長期間ダウンした場合に、内部ルーティングテーブルから生存ルートが誤って削除される問題を修正しました。

- [#16543](https://github.com/emqx/emqx/pull/16543) クラスターの自動クリーン手順の堅牢性を向上しました。

  従来はノード起動時に自動クリーン機能が無効の場合、設定変更後も有効化されませんでした。この問題を解決しました。

- [#16729](https://github.com/emqx/emqx/pull/16729) すべてのノードが同時に再起動した後のクラスターの回復時間を改善しました。

  内部トランザクション同期イベント生成に使われる内部テーブルの完全同期を待たなくなりました。

- [#17770](https://github.com/emqx/emqx/pull/17770) クラスターRPC層が予期しない理由（例：`{no_exists, cluster_rpc_mfa}`）で中断した場合に、設定更新コマンド（REST APIおよびCLI）が `function_clause` クラッシュを起こしていた問題を修正しました。現在は構造化エラーとして呼び出し元に返されます。

- [#18000](https://github.com/emqx/emqx/pull/18000) コミュニティ（シングルノード）ライセンスを使うノードが、クラスター機能ライセンスを持つピアのクラスターに参加する際に発生する起動クラッシュループを修正しました。

  従来はノードがピアのライセンスを受信する前にクラスター会員権を確立すると、`SINGLE_NODE_LICENSE` エラーで起動に失敗し、自動再起動監督者がノードを繰り返し再起動していました。現在は限定的な猶予期間中にクラスタリングライセンスの同期を待機し、猶予期間終了時にクラスタリング対応ライセンスがない場合は `SINGLE_NODE_LICENSE` エラーで起動失敗します。

- [#18013](https://github.com/emqx/emqx/pull/18013) 永続化された `mqtt.max_packet_size` がローカル構成と異なるクラスターに参加する際にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナーの副作用をスキップし、EMQXアプリケーション起動時に同期された構成からリスナーを作成します。

- [#18385](https://github.com/emqx/emqx/pull/18385) `PUT /configs` で無効なUnicodeエスケープシーケンスを含む設定を送信した際に内部エラーが返っていた問題を修正しました。現在は無効なエスケープを特定する検証エラーが返されます。

#### オブザーバビリティ

- [#16535](https://github.com/emqx/emqx/pull/16535) 特定の `gen_rpc` エラー（例：送信タイムアウト）をログ記録する際にテキストログフォーマッターが `FORMATTER CRASH` で失敗する問題を修正しました。

- [#16672](https://github.com/emqx/emqx/pull/16672) Erlang pidがログデータフィールドとして正しく出力されるようにしました。

- [#16699](https://github.com/emqx/emqx/pull/16699) ルールアクションが再構成中にメトリクスを報告する際の診断ログを改善しました。

- [#17220](https://github.com/emqx/emqx/pull/17220) `bin/emqx` および `bin/emqx_ctl` の呼び出しが稼働中のブローカーで `nodeup`/`nodedown` イベントをトリガーし、誤解を招く `cm_registry_node_down` 警告がログに出る問題を修正しました。これらのスクリプトが起動する一時的なヘルパーノードは隠しErlangノードとして登録されるようになりました。

- [#17255](https://github.com/emqx/emqx/pull/17255) コンテナ内のメモリ使用量報告を改善しました。ブローカーはcgroup v2、cgroup v1、ホストの `/proc/meminfo` の中で最も制約の厳しいメモリ読み取り値を選択します（最小の非ゼロ合計値が勝ち、使用率が大きい方が同率の場合はそちらを選択）。従来はcgroup制限が厳しいコンテナでホストビューが70%以上を示す一方でcgroup制限は10%未満（またはその逆）になるなど誤解を招くことがありました。また、メモリ制限が設定されていないcgroupでは使用率が約0%に見えることもありました。オーバーロード保護閾値と `Memory used` メトリクスは実際にプロセスを制約する制限を反映します。

- [#17709](https://github.com/emqx/emqx/pull/17709) JSONログフォーマッターのクラッシュを修正しました。タプル値を持つログフィールド（例：`authenticator_result` や `authentication_result` 認証トレースイベントの `result` フィールド）で、アクティブなフォーマッター設定に `chars_limit` がない場合に発生していました。この問題により、接続を受け入れたまたは拒否した認証器のイベントが出力に欠落していました。現在は正しくフォーマットされます。

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheusにパブリッシュクオータ超過パケットメトリクス `emqx_packets_publish_quota_exceeded` を公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) クラスター参加中のノードでダッシュボードメトリクスAPI（`GET /api/v5/monitor_current` および `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加中ノードがアプリケーションを再起動している間はメトリクスのサンプリングに失敗しますが、この失敗は許容され、APIは残りの到達可能なノードの集計を返し、警告をログに記録します。リクエスト全体の失敗は回避されます。

  また、成功した `DELETE /api/v5/monitor` リクエストごとに記録されていた不要な `clear_monitor_metrics_rpc_errors` 警告も修正しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター構成同期のデバッグログに成功した設定変更の結果を含めなくしました。

  結果にはHTTP認証器のヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、秘密情報がログ編集で除外されていませんでした。

- [#18877](https://github.com/emqx/emqx/pull/18877) ロールベースアクセス制御で拒否されたリクエストの監査記録に、認証済みダッシュボードユーザーまたはAPIキーおよびリクエストのパスパラメーターを含めるようにしました。

  変更前は認証は通過したがアクセス制御で拒否されたリクエストは `source` が空で `http_request.bindings` がなく、`GET /api/v5/audit` で誰がどのリクエストを行ったかを表示できませんでした。未認証リクエストの記録は変更ありません。

- [#20253](https://github.com/emqx/emqx/pull/20253) `follow_traceparent` の説明を明確化しました。有効時、EMQXは受信したMQTTパケットのユーザープロパティ `traceparent` を使ってエンドツーエンドトレーシングを既存のトレースにリンクします。

#### 管理

- [#16732](https://github.com/emqx/emqx/pull/16732) 共有サブスクリプションが存在する場合に `emqx ctl subscriptions list` がクラッシュする問題を修正しました。

  修正前は一部のクライアントでサブスクリプション一覧取得が失敗し、出力がありませんでした。

  修正後は通常および共有サブスクリプションの両方で安定して動作します。

- [#17306](https://github.com/emqx/emqx/pull/17306) エクスポートされた `cluster.hocon` に部分的な `node` セクションが含まれている場合にクラスタ構成インポートが `"required_field: node.cookie"` のスキーマチェックエラーで失敗する問題を修正しました。読み取り専用ルート（`node`、`rpc`）はデータインポートの対象外であるため、インポート前にこれらを削除し、実行中ノードの値を検証に使用します。

- [#18067](https://github.com/emqx/emqx/pull/18067) ファイル転送ファイルAPI（`GET /api/v5/file_transfer/files`）が非ASCII文字（例：中国語）を含むファイル名のファイルを一覧表示できなかった問題を修正しました。

- [#18719](https://github.com/emqx/emqx/pull/18719) テレメトリーにノードで稼働中のエディションを報告する機能を追加しました。

- [#18820](https://github.com/emqx/emqx/pull/18820) `PUT /api/v5/telemetry/status` でリクエストボディに `enable` フィールドがない場合に `500 INTERNAL_ERROR` とErlangスタックトレースを返す問題を修正しました。

  現在は `400 BAD_REQUEST` と検証メッセージを返します。APIドキュメントでは `enable` を必須とし、デフォルト値は表示しません。エンドポイントはこれまでデフォルトを適用していませんでした。

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners` 出力のフィールド名の誤字を修正しました。

  コマンドはリスナーの有効フラグを `enbale` と表示していましたが、現在は `enable` と表示します。この出力を解析するスクリプトは修正が必要です。

- [#19617](https://github.com/emqx/emqx/pull/19617) バックアップエクスポート時に誤検知されていた `failed_to_read_data_file` 警告を修正しました。警告はデータディレクトリ名で始まる設定値（例：Tablestoreアクションの `data_source`）に対して誤ってログ出力されていました。エクスポートされたバックアップは常に正しく、ログのみ誤りでした。

- [#19896](https://github.com/emqx/emqx/pull/19896) `emqx ctl license info` で非ASCIIの顧客名が正しく表示されない問題を修正しました。

- [#20179](https://github.com/emqx/emqx/pull/20179) `mqtt.response_information` の説明を修正しました。EMQXはクライアントが要求した場合にCONNACKで設定値を返しますが、この設定はトピックアクセス権を付与したりACLルールを追加したりしません。

#### プラグイン

- [#16785](https://github.com/emqx/emqx/pull/16785) シングルノード展開でのプラグイン起動時のノイズの多い警告を削減しました。

  EMQXはクラスター構成同期時にローカルノードからプラグイン設定を取得しなくなり、起動時の `config_not_found_on_node` 警告の繰り返しを回避します。

- [#18957](https://github.com/emqx/emqx/pull/18957) プラグインアップロードが不完全なインストールから回復するようになりました。ダッシュボードはインストール許可リストを確認し、残留ファイルを置き換える前に既存パッケージを保持し、アップロード失敗時は既存パッケージを維持します。置換前に実行中のプラグインを停止する必要があります。

## 5.9.2

*リリース日: 2025-11-14*

EMQX 5.9.2にアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化

#### Core MQTT機能

- [#15773](https://github.com/emqx/emqx/pull/15773) 再接続時のクライアントID登録をスロットルするようにしました。
  - 以前のセッションクリーンアップが進行中の場合、同じクライアントIDを使った新規接続はスロットルされます。これによりクライアントが積極的に再接続する際の不安定性を防止します。
  - 対象クライアントは `CONNACK` のリースンコード `137`（Server Busy）とリースン文字列 `"THROTTLED"` を受け取り、クリーンアップ完了後に再試行すべきです。
  - 同じクライアントIDを登録する他の接続が返すリースンコードを修正し、正しく `137` を返すようにしました（従来は `133` でした）。

#### データ統合

- [#15542](https://github.com/emqx/emqx/pull/15542) `erlcloud` ライブラリを `3.8.3.0` にアップグレードしました。これにより、EC2インスタンスのEMQXが適切なIAM権限を持っていれば、アクセスキーIDやシークレットアクセスキーを指定せずにS3コネクターをセットアップ可能です。

- [#15585](https://github.com/emqx/emqx/pull/15585) brodクライアントをバージョン4.4.4に更新し、より広範なKafka APIをサポートしました。この更新は `JoinGroups` APIバージョン `v0` - `v1` の非推奨対応を含みます。

- [#15845](https://github.com/emqx/emqx/pull/15845) MQTTコネクターの `static_clientids` 設定で、クライアントIDごとにユーザー名とパスワードを指定可能になりました。これは、Azure IoT Hubのように各デバイス（クライアントID）が固有の認証情報を必要とするシナリオで特に有用です。クラスター環境の複数ノード間での接続成功を支援します。

- [#15911](https://github.com/emqx/emqx/pull/15911) HTTPアクションのHTTPリクエストタイムアウトを `resource_opts.request_ttl` 設定で調整可能にしました。従来は30秒に固定されていました。

#### オブザーバビリティ

- [#15499](https://github.com/emqx/emqx/pull/15499) 管理者がアクティブなアラームを強制的に非アクティブ化できるAPIエンドポイントを追加しました。

- [#15944](https://github.com/emqx/emqx/pull/15944) LDAP、Syskeeper、IoTDB、Snowflake（集約）、JWKS認証の各コネクターで、リソースが `disconnected` とマークされた際に返される情報を改善しました。

#### パフォーマンス

- [#15536](https://github.com/emqx/emqx/pull/15536) `node.global_gc_interval` 設定をデフォルトで無効化しました。

- [#15539](https://github.com/emqx/emqx/pull/15539) Erlang VMパラメーターを最適化し、パフォーマンスと安定性を向上しました：

  - 分散チャネルのバッファサイズを32MB（`+zdbbl 32768`）に増加し、Mnesiaの集中的な操作時の `busy_dist_port` アラームを防止。
  - スケジューラのビジーウェイティングを無効化（`+sbwt none +sbwtdcpu none +sbwtdio none`）し、OSが報告するCPU使用率を低減。
  - スケジューラのバインディングタイプをdbに設定（`+stbt db`）し、メッセージレイテンシを削減。

- [#15907](https://github.com/emqx/emqx/pull/15907) システムメモリ使用量を改善しました。

  - クライアント切断時に認可キャッシュを即時クリアし、不要なメモリ消費を削減。
  - クライアントID、ユーザー名、パスワード、トピックなどのフィールドは、64バイトを超える場合は生パケットからのスライスではなく新しいバイナリにコピーし、Erlang VMの 'binary' 部分のメモリ使用を削減。

- [#15949](https://github.com/emqx/emqx/pull/15949) リスナー設定の `parse_unit` オプションのデフォルト値を `chunk` から `frame` に変更しました。これにより、ペイロードサイズがソケットバッファ（デフォルト4KB）を超える場合のCPU使用率が大幅に低減されます。

  **注意:** `parse_unit = frame` の場合、`PUBLISH` パケットが最大許容サイズを超えると、EMQXは `DISCONNECT` パケットを送信せずに接続を閉じます。

- [#16165](https://github.com/emqx/emqx/pull/16165) `GET /clients_v2` APIのパフォーマンスを最適化しました。以前はクラスターに約50,000クライアント以上存在するとクライアントリスト取得が非常に遅延またはタイムアウトしていました。

- [#15884](https://github.com/emqx/emqx/pull/15884) ごくまれにグローバルルーティングテーブルが長期間クラスターを離れたノードのルーティング情報を無期限に保持する問題を解決しました。

- [#15518](https://github.com/emqx/emqx/pull/15518) 多数の共有サブスクライバーが同時に切断された際に、クラスターのルーティングテーブルおよび共有サブスクリプション状態に不整合が蓄積される競合状態を解消しました。

- [#15872](https://github.com/emqx/emqx/pull/15872) CONNACK送信後に非ゼロのリースンコードで切断された場合に発生する `unclean_terminate` 警告ログを削除しました。

#### デプロイメント

- [#15553](https://github.com/emqx/emqx/pull/15553) Helmチャートの問題を修正しました。デフォルト値でEMQXをデプロイすると複数のレプリカが起動し、1つを除くすべてのノードがクラッシュする問題がありました。クラスター展開にはCommercial Licenseが必要なため、チャートのデフォルトは単一レプリカに変更されました。

- [#15580](https://github.com/emqx/emqx/pull/15580) EMQX Enterprise Helmチャートに新しい`emqxLicenseSecretRef`変数を追加しました。これにより、ユーザーはEMQXライセンスキーを含むKubernetes Secretを指定でき、ライセンスが自動的に適用されます。

  これは、ライセンスをEMQXに渡さず、シークレットファイルを作成・マウントするだけだった機能しない`emqxLicenseSecretName`変数の代替です。

- [#15712](https://github.com/emqx/emqx/pull/15712) 古いバージョン（5.9未満）からのローリングアップグレード時にノードの起動失敗を修正しました。

  以前のEMQXバージョン（5.9未満）では、ZIPタイムスタンプエンコーダのバグにより、アーカイブエントリに無効な「秒」値（DOS時間形式の30番目または31番目の2秒スロットに対応する値）が保存されることがありました。

- [#15863](https://github.com/emqx/emqx/pull/15863) ライセンスのクォータアラームメッセージを修正し、ライブ接続数ではなくセッションのクォータを正しく反映するようにしました。

#### セキュリティ

- [#15581](https://github.com/emqx/emqx/pull/15581) Erlang/OTPのバージョンを26.2.5.2から26.2.5.14にアップグレードしました。このアップグレードにはEMQXに影響するTLS関連の2つの修正が含まれます：
  - 証明書更新時の競合状態によるTLS接続のクラッシュを修正。
  - RSASSA-PSSパラメータで署名されたRSA証明書のサポートを追加。以前はこれらの証明書が`bad_certificate` / `invalid_signature`エラーでTLSハンドシェイク失敗を引き起こすことがありました。
- [#16237](https://github.com/emqx/emqx/pull/16237) SSO無効化後もOIDC SSO関連のログが出力される問題を修正しました。
- [#16217](https://github.com/emqx/emqx/pull/16217) マルチノードクラスター環境でOIDCログインコールバックがユーザーセッションを見つけられない問題を修正しました。

#### アクセス制御

- [#15818](https://github.com/emqx/emqx/pull/15818) `{allow|deny, all}` ACLルールの処理を修正しました。

  これらのルールは以前、内部的に`#`に変換されていましたが、MQTT仕様の制限により`$`で始まるトピック（例：`$testtopic/1`）にマッチしませんでした。現在は特別な内部値を使用し、`$`で始まるトピックを含む任意のトピックに正しくマッチするようになりました。

- [#15844](https://github.com/emqx/emqx/pull/15844) 組み込みデータベース認証器に空のユーザー名を追加することを禁止するバリデーションを追加しました。空ユーザーは後でHTTP API経由で削除できず、APIパスが破損するためです。

  もし空ユーザーが存在し削除したい場合は、EMQXコンソールで以下を実行してください：

  ```erlang
  mria:transaction(emqx_authn_shard, fun() -> mnesia:delete(emqx_authn_mnesia, {'mqtt:global',<<>>}, write) end).
  ```

- [#15899](https://github.com/emqx/emqx/pull/15899) クライアント切断時に認可（authz）キャッシュを即座にクリアすることで、不要なメモリ消費を削減しメモリ管理を改善しました。

- [#16081](https://github.com/emqx/emqx/pull/16081) 拡張認証とメモリベースセッションを使用するクライアントが、`calling_self`エラーによる`session_stepdown_request_exception`でクラッシュする問題を修正しました。

  <details>
  <summary>エラーログ</summary>

  ```
  2025-09-24T07:13:08.973954+08:00 [error] clientid: someclientid, msg: session_stepdown_request_exception, peername: 127.0.0.1:41782, username: admin, error: exit, reason: calling_self, stacktrace: [{gen_server,call,3,[{file,"gen_server.erl"},{line,1222}]},{emqx_cm,request_stepdown,4,[{file,"emqx_cm.erl"},{line,427}]},{emqx_cm,do_takeover_begin,2,[{file,"emqx_cm.erl"},{line,398}]},{emqx_cm,takeover_session,2,[{file,"emqx_cm.erl"},{line,384}]},{emqx_cm,takeover_session_begin,2,[{file,"emqx_cm.erl"},{line,305}]},{emqx_session_mem,open,4,[{file,"emqx_session_mem.erl"},{line,210}]},{emqx_session,open,3,[{file,"emqx_session.erl"},{line,263}]},{emqx_cm,'-open_session/4-fun-1-',4,[{file,"emqx_cm.erl"},{line,290}]},{emqx_cm_locker,trans,2,[{file,"emqx_cm_locker.erl"},{line,32}]},{emqx_channel,post_process_connect,2,[{file,"emqx_channel.erl"},{line,575}]},{emqx_connection,with_channel,3,[{file,"emqx_connection.erl"},{line,852}]},{emqx_connection,process_msg,2,[{file,"emqx_connection.erl"},{line,470}]},{emqx_connection,process_msgs,2,[{file,"emqx_connection.erl"},{line,462}]},{emqx_connection,handle_recv,3,[{file,"emqx_connection.erl"},{line,406}]},{proc_lib,wake_up,3,[{file,"proc_lib.erl"},{line,340}]}], action: {takeover,'begin'}, ...
  ```

  </details>

#### データ統合

- [#15616](https://github.com/emqx/emqx/pull/15616) Kafka接続は、デフォルトのプロービングトピックに対して`topic_authorization_failed`エラーが返されても正常とみなすようになりました。

- [#15826](https://github.com/emqx/emqx/pull/15826) 制限付きACLのKafkaコンシューマコネクターのヘルスチェック動作を改善しました。以前は、Kafkaブローカーが内部の`____emqx_consumer_probe`コンシューマグループへのアクセス権限がない場合、ヘルスチェックが失敗していました。今回の修正で、Kafkaブローカーが「ACL denied」を返した場合でも接続は正常と判断されます。

- [#15827](https://github.com/emqx/emqx/pull/15827) GreptimeDBドライバーのアトムおよびプロセスリークを修正しました。

  また、GreptimeDB Actionsで誤った書き込み構文が使われた場合に発生する可能性のある`function_clause`エラーを修正しました。

- [#15836](https://github.com/emqx/emqx/pull/15836) Kafkaコンシューマソースの追加失敗時（例：トピックACL拒否）の返却情報を充実させました。

- [#15850](https://github.com/emqx/emqx/pull/15850) MQTTブリッジが古い接続を`Connected`と誤表示し、接続再確立に失敗する問題を修正しました。

- [#15866](https://github.com/emqx/emqx/pull/15866) Kafkaプロデューサーライブラリwollfを`4.0.12`にアップグレードし、Kafkaメタデータ応答で一時的にパーティションが欠落する場合の処理を改善しました。

  稀な競合状態でKafkaが不完全なパーティションリストを返すことがあります。以前はトピック再作成時のパーティション数減少時のみ対応していましたが、一時的なパーティション欠落時には対応していませんでした。このギャップによりパーティションプロデューサーが停止し、シャットダウンが無期限にブロックされる可能性がありました。

- [#15906](https://github.com/emqx/emqx/pull/15906) KafkaプロデューサーライブラリWolffを`4.0.12`から`4.0.13`にアップグレードしました。これにより`ProduceResponse`の`record_list_too_large`エラーの処理が追加されました。

- [#15902](https://github.com/emqx/emqx/pull/15902) MQTTクライアントライブラリを1.13.8にアップグレードしました。これによりMQTTブリッジの接続性が向上しました：

  - ピアブローカーがPINGRESPを返さない場合にコネクターが自動再接続します。
  - TLS接続が切断されてCONNACK待機中に失敗した場合の処理が迅速になりました。

- [#15910](https://github.com/emqx/emqx/pull/15910) 大規模なワーカープールで複数のワーカーが同時にクラッシュした場合に、ワーカープールが障害から回復できない問題を修正しました。

  修正対象のコネクター：

  - MySQL
  - PostgreSQL
  - Oracle
  - SQLServer
  - TDEngine
  - Cassandra
  - Dynamo
  - HTTP
  - Couchbase
  - GCP PubSub
  - Snowflake

  また、`gun`および関連依存関係を2.1.0にアップグレードしました。

- [#16010](https://github.com/emqx/emqx/pull/16010) ルール環境の`metadata`フィールドを含まないSQLを持つルールからのRepublish Fallback Actionが`function_clause`エラーで失敗する問題を修正しました。

  エラーログ例：

  ```
  [error] tag: RESOURCE, msg: failed_to_trigger_fallback_action, reason: {error,function_clause}, fallback_kind: republish, primary_action_resource_id: <<"action:type:name:connector:type:name">>, republish_topic: <<"republish/topic">>
  ```

- [#16043](https://github.com/emqx/emqx/pull/16043) Kafkaデータ統合で`not_all_kafka_partitions_connected`イベント発生時のログ詳細を改善しました。

- [#16046](https://github.com/emqx/emqx/pull/16046) 数百のActionsを含むConnectorの設定ロードや再起動時に発生する可能性のあるOOMクラッシュを修正しました。

- [#16138](https://github.com/emqx/emqx/pull/16138) Redisクラスターのフェイルオーバー問題を修正し、Connectorが「connecting」状態で停止し続ける問題を解決しました。

  以前はEMQXのRedisクラスタークライアントが定期クエリ（`GET`など）の失敗時のみクラスターのトポロジーを更新していましたが、定期的な`PING`コマンド失敗時は更新されませんでした。そのためフェイルオーバー後に他のコマンドが発行されないと古いトポロジーを使い続け、回復できませんでした。

  今回の修正で、失敗した`PING`応答もトポロジー更新をトリガーし、Connectorがフェイルオーバーを検知して迅速に回復できるようになりました。

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) ルールエンジンの`jq`関数のメモリリークを修正しました。

  以前は`jq`組み込み関数`index`（例：`.key | index("name")`）を使用するとメモリリークが発生していました。

#### Smart Data Hub

- [#15706](https://github.com/emqx/emqx/pull/15706) メッセージ変換およびスキーマ検証で不整合を引き起こす可能性のあるインデックス問題を修正しました。1つのアイテム削除でトピックインデックスが破損し、無効化後も次のアイテムがアクティブのままになることがありました。

- [#15708](https://github.com/emqx/emqx/pull/15708) ノード再起動後に外部スキーマレジストリがリロードされない問題を修正しました。

- [#15810](https://github.com/emqx/emqx/pull/15810) `bytes_value`メトリクスの処理を修正するために`spb_{en,de}code`関数を導入しました。元の`sparkplug_{en,de}code`関数は[Protobuf仕様](https://protobuf.dev/programming-guides/json/)に従い`bytes_value`をbase64エンコード/デコードすべきところを行っていませんでした。後方互換性のため旧関数は非推奨となります。

#### オブザーバビリティ

- [#15639](https://github.com/emqx/emqx/pull/15639) `packets.subscribe.auth_error`メトリクスの誤カウントを修正しました。

- [#15785](https://github.com/emqx/emqx/pull/15785) MQTTユーザー名に非ASCII文字が含まれる場合にネットワーク混雑アラームメッセージのフォーマットで発生するクラッシュを修正しました。

- [#15963](https://github.com/emqx/emqx/pull/15963) リモートシェル（`remsh`）のループ評価中に生成される過剰な監査ログエントリを削減しました。

- [#15967](https://github.com/emqx/emqx/pull/15967) 大量の監査ログのクリーンアップ中にMnesiaトランザクションがブロックされ、急激なメモリ増加を引き起こす問題を修正しました。

#### ゲートウェイ

- [#15679](https://github.com/emqx/emqx/pull/15679) ExProto、JT/T 808、GB/T 32960、OCPPゲートウェイのグローバルチェーン名の誤りを修正しました。これらのゲートウェイの組み込み認証データは以前`unknown:global`にまとめられ、ゲートウェイ間で競合が発生していました。

- [#15699](https://github.com/emqx/emqx/pull/15699) ノード停止や再起動時にゲートウェイ（例：CoAP）の組み込み認証データが誤って削除される問題を修正しました。

- [#15822](https://github.com/emqx/emqx/pull/15822) OCPP接続が一定数のメッセージ送信後にクラッシュする問題を修正しました。

#### レートリミット

- [#15794](https://github.com/emqx/emqx/pull/15794) 接続レートリミットの更新動作を改善し、リスナー設定変更後にバーストレートやレート閾値などの変更が即時反映されるようにしました。以前は内部リミッター状態の一部が正しく更新されず、設定より厳しいレート制限が適用されることがありました。

#### ExHook

- [#15683](https://github.com/emqx/emqx/pull/15683) ExHookのTLSオプションを修正し、gRPCクライアントがTLSハンドシェイク時にサーバーのホスト名を正しく検証できるようにしました。

## 5.9.1

*リリース日: 2025-07-02*

EMQX 5.9.1にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化

- [#15364](https://github.com/emqx/emqx/pull/15364) OpenTelemetry gRPC（HTTP/2経由）統合でカスタムHTTPヘッダーのサポートを追加しました。これによりHTTP認証が必要なコレクターとの互換性が向上します。

- [#15160](https://github.com/emqx/emqx/pull/15160) マルチテナンシ管理向けに、ネームスペースを一括削除できる`DELETE /mt/bulk_delete_ns` APIを追加しました。

- [#15158](https://github.com/emqx/emqx/pull/15158) 新しい`emqx ctl conf remove x.y.z`コマンドを追加し、既存設定からキー`x.y.z`のパスを削除できるようにしました。

- [#15157](https://github.com/emqx/emqx/pull/15157) Snowflakeコネクターでパスワードの代わりに秘密鍵ファイルパスを指定できるようにしました。

  ユーザーはパスワード、秘密鍵、またはどちらも使わない（`/etc/odbc.ini`で設定）いずれかを選択してください。

- [#15043](https://github.com/emqx/emqx/pull/15043) DS Raftバックエンドに基本的なメトリクスを計装し、クラスター状態、データベース概要、シャードレプリケーション、レプリカ遷移の洞察を提供します。

### バグ修正

#### データ統合

- [#15331](https://github.com/emqx/emqx/pull/15331) InfluxDBアクションで、`WriteSyntax`の`timestamp`が空欄かつルールにタイムスタンプフィールドがない場合にラインプロトコル変換が失敗する問題を修正しました。現在のミリ秒値を使用し、ミリ秒精度を強制します。

- [#15274](https://github.com/emqx/emqx/pull/15274) Postgres、Matrix、TimescaleDBコネクターのレジリエンスを改善し、ヘルスチェック失敗時に完全再接続をトリガーするようにしました。以前は失敗したヘルスチェックにより接続が壊れた状態で操作がハングし、OOM問題を引き起こす可能性がありました。

- [#15154](https://github.com/emqx/emqx/pull/15154) 集約モードで動作するActions（例：S3、Azure Blob Storage、Snowflake）で稀に発生するレースコンディションによるクラッシュを修正しました。

  ```
  ** Reason for termination ==
  ** {function_clause,[{emqx_connector_aggregator,handle_close_buffer,[...], ...
  ```

- [#15147](https://github.com/emqx/emqx/pull/15147) ルールテストでシミュレーション入力データを使った際、一部のActionsがリクエストレンダリング後にトレースイベントを発行しない問題を修正しました。

  対象Actions：

  - Couchbase
  - Snowflake
  - IoTDB（Thriftドライバー）

- [#15383](https://github.com/emqx/emqx/pull/15383) MQTTブリッジの潜在的なリソースリークを修正しました。ブリッジ起動失敗時にトピックインデックステーブルが正しくクリーンアップされていませんでしたが、今回の修正で適切に削除されます。

#### Smart Data Hub

- [#15224](https://github.com/emqx/emqx/pull/15224) ダッシュボードから外部スキーマレジストリを更新した際にパスワードが`******`に上書きされる問題を修正し、正しくパスワードを保持するようにしました。

- [#15190](https://github.com/emqx/emqx/pull/15190) メッセージ変換でQoSおよびトピックのハードコード値を許可するよう強化しました。

#### オブザーバビリティ

- [#15299](https://github.com/emqx/emqx/pull/15299) OpenTelemetryメトリクスのエクスポート時に発生する`badarg`エラーを修正しました。

#### テレメトリ

- [#15216](https://github.com/emqx/emqx/pull/15216) プラグイン有効化時に`emqx_telemetry`プロセスがクラッシュする問題を修正しました。

#### アクセス制御

- [#15184](https://github.com/emqx/emqx/pull/15184) ブラックリスト作成失敗時に返されるエラーメッセージのフォーマットを修正しました。

#### クラスタリング

- [#15180](https://github.com/emqx/emqx/pull/15180) `ekka_locker`モジュールの`badrpc`エラー処理を修正し、チャネル登録時のデッドロックリスクを低減しました。これらのエラーは誤検知を引き起こし、クラスタ状態の不整合やデッドロックを招く可能性がありました。

#### セキュリティ

- [#15159](https://github.com/emqx/emqx/pull/15159) 証明書失効リスト（CRL）配布ポイントURLの繰り返し失敗後のリフレッシュ停止機能を改善しました（デフォルト60秒）。これにより到達不能なURLによる過剰なエラーログを防ぎ、システムの安定性が向上します。

## 5.9.0

*リリース日: 2025-05-02*

EMQX 5.9.0にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化

#### コアMQTT機能

- [#14721](https://github.com/emqx/emqx/pull/14721) 遅延パブリッシュの間隔制限を4294967秒（約49.7日）から42949670秒（約497日）に変更しました。

- [#14595](https://github.com/emqx/emqx/pull/14595) `retainer.enable`フラグを非推奨化しました。Retainerはゾーン設定の`mqtt.retain_available`フラグに基づき自動的に起動・停止します。

#### インストールとデプロイ

- [#14930](https://github.com/emqx/emqx/pull/14930) macOS 15（Sequoia）パッケージのリリースを開始しました。

- [#14590](https://github.com/emqx/emqx/pull/14590) 評価ライセンス下のノードの最大アップタイムを1ヶ月に制限しました。アップタイム上限到達後は新規接続を拒否します。

#### ネームスペース

- [#14261](https://github.com/emqx/emqx/pull/14261) MQTTクライアント管理にネームスペース機能を強化しました。

  **新機能**：

  - ネームスペースクライアント認識：`tns`属性を持つMQTTクライアントをネームスペースクライアントとして扱います。
  - ネームスペースインデックス：クライアントIDインデックスにMQTTクライアントのネームスペース（`tns`）を追加し、マルチテナンシをサポートします。

  **API**：

  - ネームスペース一覧取得（ページネーション対応）：`/api/v5/mt/ns_list`
  - ネームスペース内クライアントセッション一覧取得（ページネーション対応）：`/api/v5/mt/:ns/client_list`
  - ネームスペース内ライブクライアントセッション数取得：`/api/v5/mt/:ns/client_count`

  **設定**：

  - ネームスペースごとのセッション制限：`multi_tenancy.default_max_sessions`設定を追加し、ネームスペースごとのクライアントセッション数制限を強制します。

  注：管理者ネームスペース（管理者ユーザーグループ）はこのプルリクエストに含まれておらず、開発中です。

- [#14884](https://github.com/emqx/emqx/pull/14884) ネームスペース設定管理用のHTTP APIを追加しました。

- [#14840](https://github.com/emqx/emqx/pull/14840) ネームスペース機能のクライアントおよびテナントレートリミッター設定用HTTP APIエンドポイントを追加しました。

#### 認証と認可

- [#14584](https://github.com/emqx/emqx/pull/14584) ダッシュボードの2要素認証（2FA）ログイン用の認証アプリ対応を追加しました。

- [#14979](https://github.com/emqx/emqx/pull/14979) 認証・認可テンプレートで`zone`および`listener`のサポートを追加し、ACLルールの`who`マッチ条件にも追加しました。

  これによりリスナーやゾーン単位のアクセス制御が可能になります。例：

  - HTTP認証器へのリクエストボディテンプレートで`{"username": "${username}", "zone": "${zone}"}`のように`zone`名を送信。
  - `acl.conf`でSSLリスナー経由のクライアントのみ`${username}/#`へのサブスクライブを許可：`{allow, {listener, "ssl:default"}, subscribe, ["${username}/#"]}.`

- [#14976](https://github.com/emqx/emqx/pull/14976) 認証器の事前条件設定を追加しました。

  これによりクライアント情報に基づき認証器の呼び出しを選択的に制御でき、不必要な認証要求を回避可能です。例として、`tcp:default`経由のクライアントのみHTTP認証器を呼び出し、`ssl:default`経由のクライアントはPostgre認証器を呼び出す設定が可能です。

- [#14966](https://github.com/emqx/emqx/pull/14966) デフォルトのダッシュボード管理者ユーザーを削除可能にしました。ただし、少なくとも1人の他の管理者ユーザーが存在する必要があります。

- [#14358](https://github.com/emqx/emqx/pull/14358) LDAP認証・認可テンプレートで使用可能な変数を他の認証・認可ソースと同様に制限し、サポートされない変数はレンダリングせずに保持するようにしました。

- [#14610](https://github.com/emqx/emqx/pull/14610) 外部ソースから取得または組み込みデータベースに保存された認可ルールの追加フィールドを処理するようにしました。

  新対応フィールド：

  - `username_re`：ユーザー名による正規表現フィルタリング。
  - `clientid_re`：クライアントIDによる正規表現フィルタリング。
  - `ipaddr`：IPアドレス/マスクによるフィルタリング。

  すべてのフィルタが一致した場合にのみルールが適用されます。

- [#14329](https://github.com/emqx/emqx/pull/14329) 認証・認可の外部リクエストテンプレートで`${peerport}`変数を使用可能にしました。

- [#14286](https://github.com/emqx/emqx/pull/14286) 認証・認可のノードレベルキャッシュを実装しました。

  一部の認証・認可方式は外部サービス呼び出しが必要で、クライアントの頻繁な再接続時にEMQXおよび外部サービスへの過負荷を招きます。

  この機能はHTTP、LDAP、MongoDB、MySQL、PostgreSQL、Redisの認証・認可バックエンドでノードレベルキャッシュを有効にできます。

#### REST API

- [#14254](https://github.com/emqx/emqx/pull/14254) `/status` HTTPエンドポイントでクラスター名を返すようにしました。

- [#14972](https://github.com/emqx/emqx/pull/14972) プラグイン設定の個別ダウンロード/アップロード用APIメソッドを実装しました。

- [#15013](https://github.com/emqx/emqx/pull/15013) ルールエンジンHTTP APIのルール情報に新しい`action_details`フィールドを追加しました。このフィールドには各ルールで参照されるアクションのタイプ、名前、状態が含まれます。

- [#14735](https://github.com/emqx/emqx/pull/14735) ルールエンジンHTTP APIのルール情報に`last_modified_at`フィールドを追加しました。

#### クラスタリング

- [#14766](https://github.com/emqx/emqx/pull/14766) Durable Storageデータレプリケーションを担当するノードがクラスタから離脱するのを防ぐため、`emqx ctl cluster leave`コマンドに保護機能を追加しました。

- [#14040](https://github.com/emqx/emqx/pull/14040) ノードリバランス中の内部RPC呼び出しにタイムアウトを追加しました。以前はノードが応答しない場合にリバランス処理がハングすることがありました。

- [#14892](https://github.com/emqx/emqx/pull/14892) クラスターの負荷リバランスを強化しました：

  - コア/レプリカントクラスターの負荷不均衡を修正。以前は特定条件下でレプリカントの全トランザクションが単一のコアノードに送信されていました。
  - コアノードに対するレプリカントノードのリバランス用CLIコマンドを追加：
    - `emqx_ctl cluster core rebalance plan`
    - `emqx_ctl cluster core rebalance status`
      - `emqx_ctl cluster core rebalance confirm`
      - `emqx_ctl cluster core rebalance abort`

- [#14907](https://github.com/emqx/emqx/pull/14907) ノード避難の安定性を改善しました。以前は避難処理がデッドループに陥り、手動介入が必要になることがありました。

#### データ統合

- [#14118](https://github.com/emqx/emqx/pull/14118) Mysqlアクションで`ON DUPLICATE KEY UPDATE`をサポートしました。

  例：

  ```
  INSERT INTO t1 (a,b,c) VALUES (${id},${clientid},${qos}) ON DUPLICATE KEY UPDATE a=a;
  ```

  ただし、`ON DUPLICATE KEY UPDATE`句内ではプレースホルダー（`${var}`）はサポートされません。

- [#14629](https://github.com/emqx/emqx/pull/14629) S3およびAzure Blob Storage Actionsで[JSON Lines](https://jsonlines.org/)コンテナタイプをサポートしました。

- [#14642](https://github.com/emqx/emqx/pull/14642) ローカルディスクにJSON Lines形式でイベントをログ出力する新しいコネクターおよびアクションタイプを追加しました。

- [#14996](https://github.com/emqx/emqx/pull/14996) RabbitMQアクションでデフォルトエクスチェンジの使用をサポートしました。

- [#14901](https://github.com/emqx/emqx/pull/14901) スキーマレジストリに新しいスキーマタイプ`external_http`を追加しました。このスキーマタイプでは外部HTTPサーバーがペイロードに任意の操作を行い、ルールで使用する結果を返す設定が可能です。

- [#14722](https://github.com/emqx/emqx/pull/14722) MQTTコネクターに新しい`connect_timeout`オプションを追加しました。接続確立待機が許される最大秒数を制御し、低い値に設定すると接続問題のフィードバック時間が短縮されます。

- [#14615](https://github.com/emqx/emqx/pull/14615) `ehttpc` HTTPドライバーを利用する複数の統合で`max_inactive`パラメータの設定をサポートしました。

- [#14459](https://github.com/emqx/emqx/pull/14459) Fallback Actionsをサポートしました。

  これは、メッセージがデータ統合アクションで正常に処理されなかった場合（バッファオーバーフローやTTL到達でドロップされた場合も含む）にトリガーされます。すべてのデータ統合アクションで設定可能です。

  Kafkaアクションの設定例：

  ```
  actions.kafka_producer.my_action {
    fallback_actions = [
      {kind = reference, type = mqtt, name = mqtt_fallback_publisher},
      {kind = republish, args = {topic = "fallback/action/republish"}}
    ]
    # ...
  }
  ```

- [#14582](https://github.com/emqx/emqx/pull/14582) 内部JSON表現のシリアライズ前後の不要な前処理・後処理を回避するようにしました。

#### 管理

- [#14845](https://github.com/emqx/emqx/pull/14845) ゲートウェイ設定やリスナー変更時に既存リスナーの不要な再起動を回避しました。

- [#14773](https://github.com/emqx/emqx/pull/14773) ゾーンやリスナーに設定されたレートリミット機能（`bytes_rate`、`messages_rate`、`max_conn_rate`）を改善しました。

  - レートリミットアルゴリズムを簡素化し、クライアントへのバックプレッシャーをかけずにメッセージをドロップします。QoS1/QoS2メッセージには適切な理由コードも返します。
  - レートリミットはランタイムで再設定可能です。
  - レートリミット設定でウィンドウサイズとウィンドウあたりの制限を明示的に指定可能です。例：`messages_rate = "300/5m"`は5分間に300メッセージ、`messages_rate = "10/10s"`は10秒間に10メッセージを意味します。後者は実際のレート変動に対してより厳密です。
  - バーストレートは`messages_burst`、`bytes_burst`、`max_conn_burst`ゾーンおよびリスナーオプションで指定可能です。例：`messages_burst = 1000/h`は1時間あたり1000メッセージの追加送信を許可します。

- [#14341](https://github.com/emqx/emqx/pull/14341) ネームスペース機能でネームスペースごとのセッション数制限をサポートしました。`client.authenticate`フックポイントの`quota_exceeded`エラー理由をサポートします。

- [#14679](https://github.com/emqx/emqx/pull/14679) OnMessagePublishコールバックで`User-Property`パラメータを渡すため、`exhook.proto`をv3に更新しました。

- [#14963](https://github.com/emqx/emqx/pull/14963) プラグインに新しい`on_health_check/1`コールバックを追加し、ヘルスステータスをHTTP APIおよびCLI経由でエクスポート可能にしました。

#### ダッシュボード

- [#14750](https://github.com/emqx/emqx/pull/14750) ダッシュボードの「共有サブスクリプション」値の表示を修正しました。以前は古い値が表示されることがありました。

- [#14638](https://github.com/emqx/emqx/pull/14638) ダッシュボードのデフォルトパスワード定義にファイルシークレット（例：`file://...`）の使用をサポートしました。

- [#14255](https://github.com/emqx/emqx/pull/14255) ダッシュボードユーザーのパスワード有効期限機能を導入しました。

- [#15014](https://github.com/emqx/emqx/pull/15014) ダッシュボードのセキュリティを強化し、複数回のログイン失敗後に一定期間ログインをブロックする機能を追加しました。試行回数とロック時間は設定可能です。

- [#15132](https://github.com/emqx/emqx/pull/15132) SAMLベースのSSO統合で、Assertion Consumer Service（ACS）からのレスポンスのContent-Typeが誤って`application/xml`となっていた問題を修正し、`application/x-www-form-urlencoded`に修正しました。これにより一部のIDプロバイダーとの互換性が向上しました。

#### オブザーバビリティ

- [#14794](https://github.com/emqx/emqx/pull/14794) ログトレースのHTTP APIインターフェースに`payload_limit`パラメータを追加しました。以前はペイロードサイズが1024バイトを超えると切り捨てられていましたが、この制限を設定可能にしました。

- [#14876](https://github.com/emqx/emqx/pull/14876) ルールエンジンのエンドツーエンドトレーシングを追加しました。対象は以下のエントリです：

  - クライアントがパブリッシュしたメッセージがトリガーするルール
  - クライアントイベントおよびアラートイベントがトリガーするルール
  - ソーストリガーされたルール
  - ルールによって実行されるアクション

  制限事項：Fallbackアクションのトレーシングは現在サポートされていません。

- [#14723](https://github.com/emqx/emqx/pull/14723) Prometheus Push Gateway設定に`method`オプションを追加しました。変更前はデフォルトが`post`でしたが、現在は`put`です。

  `put`メソッドはPushgateway内の同一ジョブのメトリクスを置き換え、EMQXクラスターから削除されたメトリクスがPushgatewayに残るのを防ぎます。

  詳細は[PUTメソッド](https://github.com/prometheus/pushgateway?tab=readme-ov-file#put-method)を参照してください。

- [#14636](https://github.com/emqx/emqx/pull/14636) `packets.publish.dropped`メトリクスを非推奨化し、より意味のある2つの新メトリクスに置き換えました：

  - `messages.dropped.quota_exceeded`：クライアントが設定されたレート制限（例：QoS 0メッセージ数）を超えた場合にトリガー。
  - `messages.dropped.receive_maximum`：セッションがQoS 2メッセージのReceive Maximum制限に達した場合にトリガー。

  これらにより、メッセージがドロップされる理由をより正確に把握できます。

- [#14540](https://github.com/emqx/emqx/pull/14540) 認証・認可のレイテンシ計測を設定可能にし、メトリクスをPrometheusヒストグラムとして公開しました。

- [#14264](https://github.com/emqx/emqx/pull/14264) crash_dumpファイルにタイムスタンプを追加し、次回クラッシュダンプで上書きされないようにしました。

- [#15119](https://github.com/emqx/emqx/pull/15119) セッションレジストリテーブルサイズのハイウォーターマークメトリクスを追加し、アクティブセッションのピーク数を表示します。ダッシュボードの概要ページでセッションリソース使用状況の監視に役立ちます。

- [#15117](https://github.com/emqx/emqx/pull/15117) cinfo認証式評価失敗の警告ログを簡潔化し、クラッシュと誤認されにくくしました。

  旧ログ例：

  ```
  2025-04-25T13:15:59.993395+00:00 [warning] tag: AUTHN, clientid: mqttx_a50058aa, msg: authenticator_error, peername: 127.0.0.1:60842,
  reason: {case_clause,{error,#{error => #{reason => var_unbound,var_name => <<"cert_common_name">>},
  cause => "clientinfo_auth_expression_evaluation_error"}}},
  stacktrace: [{emqx_authn_cinfo,do_check,2,[{file,"emqx_authn_cinfo.erl"},{line,94}]},{emqx_authn_cinfo,check,2,[{file,"emqx_authn_cinfo.erl"},{line,82}]},{emqx_authn_chains,authenticate_with_provider,2,...
  ```

  新ログ例：

  ```
  2025-04-25T15:46:50.748732+02:00 [warning] clientid: client1,
  msg: clientinfo_auth_expression_evaluation_error,
  peername: 127.0.0.1:53919,
  reason: #{reason => var_unbound,var_name => <<"cert_common_name">>}
  ```

#### CLI

- [#14691](https://github.com/emqx/emqx/pull/14691) CLIコマンド`emqx ctl data export`でエクスポートするデータのフィルタリング機能を追加しました。`cluster.hocon`のルートキーやテーブルセットを指定可能で、`POST /data/export`と同様の動作を実現します。

#### 設定ファイル

- [#14647](https://github.com/emqx/emqx/pull/14647) `cluster.hocon`のバックアップを設定可能な間隔で作成するようにしました。設定更新ごとにバックアップを作成するのではなく、複数の変更をまとめてバックアップすることでバックアップ数を削減します。

#### プラグインと拡張

- [#14957](https://github.com/emqx/emqx/pull/14957) プラグイン設定更新処理を強化しました：

  - プラグインの`on_config_changed`コールバックの結果を尊重するようにし、停止中のプラグインでも設定変更時に適切にコールバックが呼ばれます。
  - `on_config_changed`コールバックの結果を尊重する新しいプラグイン設定更新手法を導入しました。

#### ゲートウェイ

- [#14017](https://github.com/emqx/emqx/pull/14017) GB/T 32960ゲートウェイでカスタマイズされたInfoReportデータメッセージタイプの解析をサポートしました。

#### MQTT over QUIC

- [#14431](https://github.com/emqx/emqx/pull/14431) 新しいQUICスタックquicer 0.2.3に切り替えました：

  - msquic 2.3.8 + パッチ
  - リソース管理の強化
  - リスナーの動的設定変更対応準備

#### システムアップグレード

- [#14639](https://github.com/emqx/emqx/pull/14639) EMQXをErlang/OTP 27でリリースしました。

### バグ修正

#### コアMQTT機能

- [#14707](https://github.com/emqx/emqx/pull/14707) strict_modeでDUPフラグ付きQoS 2のPUBLISHパケットが誤って無効と判定される問題を修正しました。

- [#14192](https://github.com/emqx/emqx/pull/14192) 認証・認可期限切れで切断されたクライアントが遺言メッセージを送信できるようにしました。以前は認可期限切れ直後の送信で認可ルールを通過できず遺言メッセージが送信されませんでした。

- [#14122](https://github.com/emqx/emqx/pull/14122) QoS 2およびQoS 1のメッセージに対する`PUBACK`および`PUBREC`/`PUBCOMP`の処理を修正しました。

  修正前は、QoS 2メッセージに対する`PUBACK`やQoS 1メッセージに対する`PUBREC`/`PUBCOMP`をクライアントが送信してもブローカーが受け入れていましたが、現在はそのようなクライアントを切断します。

- [#15106](https://github.com/emqx/emqx/pull/15106) `GET api/v5/clients_v2` APIで重複した`clientid`が返されるバグを修正しました。`chaninfo`イベントの誤復活によりクライアントデータが重複して表示されていました。

- [#14906](https://github.com/emqx/emqx/pull/14906) Mriaを0.8.12.1に更新し、予期しない終了シグナルによる警告を削除しました。

  ```
  2025-01-10T20:00:00+00:00 [warning] clientid: C1, msg: emqx_session_mem_unknown_message, message: {'EXIT',<0.123456.0>,normal}
  ```

- [#15084](https://github.com/emqx/emqx/pull/15084) クライアント属性`zone`と`listener`を文字列関数の入力として使用可能にしました。

  以前は`regex_match`などの関数で`zone`や`listener`が内部的にアトムであるため例外が発生していました。

#### インストール

- [#14624](https://github.com/emqx/emqx/pull/14624) macOSリリースパッケージのOpenSSL動的リンク問題を修正しました。

  EMQXのzipパッケージはmacOSでquicerアプリケーションがシステムインストールのOpenSSLに動的リンクしており、EMQXビルドプロセスで署名されていないため起動失敗することがありました。

  現在は動的リンクを無効化し、macOS用に同梱するOTPもOpenSSLの動的リンクを無効化しています。

#### REST API

- [#14771](https://github.com/emqx/emqx/pull/14771) `GET /clients_v2` HTTP APIが要求された制限を超えて結果を返す問題を修正しました。

  注：ローリングアップグレード中はすべてのノードが移行完了するまでこのAPIで全クライアントがリストされない場合があります。旧コアノードにAPIリクエストを送ることで全クライアントを一覧可能です。

- [#14182](https://github.com/emqx/emqx/pull/14182) `POST /publish` HTTP API経由で遅延メッセージをパブリッシュした場合、以前は理由コード16（「マッチするサブスクライバーなし」）で202レスポンスが返っていましたが、現在はメッセージID付きの200レスポンスを返します。

#### MQTT Durable Sessions

- [#14674](https://github.com/emqx/emqx/pull/14674) EMQX Durable Storageが作成するRocksDBのinfoログファイル数とサイズを制限しました。

- [#14498](https://github.com/emqx/emqx/pull/14498) Durable Sessionsのパフォーマンスを改善しました：

  - アイドル状態のDurable SessionsはCPUを消費しなくなりました。
  - QoSアップグレード機能を修正し、有効時にサブスクライバーが購読QoSより高いQoSのメッセージを受信しなくなりました。

- [#14933](https://github.com/emqx/emqx/pull/14933) DS RaftでバックアップされたDurable Storageが、既にクラスタを離脱したストレージサイトに割り当てられる稀なエッジケースを修正しました。

#### 認証と認可

- [#14777](https://github.com/emqx/emqx/pull/14777) JWT認証の設定更新を修正しました。外部JWKSエンドポイントを持つ設定で一部フィールドが正しく更新されないことがありました。

- [#14556](https://github.com/emqx/emqx/pull/14556) ノード起動中またはシャットダウン中に誤検知される可能性のある偽陽性認証を修正しました。

- [#15059](https://github.com/emqx/emqx/pull/15059) Redis認証設定の無効値更新に対する反応を修正しました。

  以前は認証器がクラッシュし認証処理が停止することがありましたが、現在は適切なエラーをユーザーに返し、更新を拒否します。

- [#14303](https://github.com/emqx/emqx/pull/14303) `scram:http`認証の問題を修正しました。HTTPコネクターに送信されるリクエストが不正で認証失敗していました。

#### クラスタリング

- [#14778](https://github.com/emqx/emqx/pull/14778) 実行中ノードの`data/certs`または`data/authz`ディレクトリに壊れたシンボリックリンクがある場合に、別ノードが参加に失敗するバグを修正しました。

- [#14936](https://github.com/emqx/emqx/pull/14936) 稀にグローバルルーティングテーブルが長期間クラスタを離脱したノードのルーティング情報を保持し続ける問題を修正しました。

- [#14977](https://github.com/emqx/emqx/pull/14977) `emqx ctl conf cluster_sync status`コマンドのノード表示順序を修正しました。新旧設定のノード名が逆に表示されていました。

#### クラスターリンク

- [#15067](https://github.com/emqx/emqx/pull/15067) クラスターリンクのルートレプリケーションに関する複数の問題を修正しました。

  - ローカルまたはリモート側のクラスターリンク誤設定時に再接続ループに陥り、誤設定解消後もレプリケーションが妨げられる問題。
  - 存在しないMQTTクライアント接続を閉じようとしてクラッシュする問題。
  - 共有サブスクリプションがルーティングテーブルに存在する場合のレプリケーションブートストラップクラッシュ。

#### ルールエンジン

- [#14849](https://github.com/emqx/emqx/pull/14849) `POST /rule_test`レスポンスから不要なフィールド`event_type`を削除しました。これは内部フィールドで実際のイベントには存在せず、ルールテスト出力で混乱を招いていました。

- [#15056](https://github.com/emqx/emqx/pull/15056) ペイロードがJSONリストオブジェクトのMQTTメッセージに対し、`foreach`文で明示的にペイロードをデコードする必要がなくなりました。

#### Smart Data Hub

- [#14988](https://github.com/emqx/emqx/pull/14988) バックアップ復元時にスキーマレジストリより先にスキーマ検証やメッセージ変換設定がインポートされ、検証エラーが発生する問題を修正しました。

#### データ統合

- [#14716](https://github.com/emqx/emqx/pull/14716) Actions/Sources の追加および削除が設定変更の外で非同期的に行われるようになりました。これにより、タイムアウトによる設定とリソース状態の不整合が発生する可能性がなくなりました。

- [#14519](https://github.com/emqx/emqx/pull/14519) すでにいくつかの Sources が設定されているノードを（再）起動する際、Sources が早期にトラフィックを受信し始めるとメトリクスが欠落して一時的な警告ログが記録されることがありましたが、これを修正しました。

  ログ例:

  ```
  2025-01-08T07:48:36.421822+00:00 [warning] tag: RESOURCE, msg: handle_resource_metrics_failed, reason: {badkey,received}, stacktrace: ..., event: received, kind: error, hint: transient failures may occur when restarting a resource, resource_id: <<"source:mqtt:tset:connector:mqtt:test">>
  ```

- [#14992](https://github.com/emqx/emqx/pull/14992) コネクターの接続性テスト時に発生するまれな競合状態によるリソースリークの可能性を修正しました。

- [#15000](https://github.com/emqx/emqx/pull/15000) CLI または HTTP API 経由で設定を読み込む際に、コネクター、アクション、および/またはソースで不安定になる問題を修正しました。

- [#15010](https://github.com/emqx/emqx/pull/15010) 以前は、正常な状態のコネクターを無効化するのに約5〜10秒かかっていましたが、これを修正しました。ただし、アクションを持つコネクターや正常でないコネクターは無効化に時間がかかる場合があります。

- [#15051](https://github.com/emqx/emqx/pull/15051) TDengine コネクターを強化し、パラメータ検証を追加し、ドライバーのバージョンを更新してより明確なエラーメッセージを提供するようにしました。

- [#15012](https://github.com/emqx/emqx/pull/15012) RabbitMQ アクションの `publish_confirmation_timeout` パラメータが1000倍されていた問題を修正しました。

- [#14989](https://github.com/emqx/emqx/pull/14989) Kinesis コネクションおよびアクションが（再）起動時およびヘルスチェック時に行う API 呼び出しの回数を削減しました。

  以前は、コネクターの（再）起動時にコネクションプール内の各ワーカーごとに `ListStreams` リクエストを実行し、定期的なヘルスチェックでも同様にワーカーごとに `ListStreams` を行い、アクションのヘルスチェックではプール内の各コネクションワーカーに対して `DescribeStream` を実行していました。

  現在は、コネクターは（再）起動時に初期の `ListStreams` を実行しません。コネクターとアクションは、それぞれの API リクエストで少なくとも1つのワーカーが正常な応答を返すかをシリアルに試行し、最初の成功応答を受け取ると `connected` とみなします。これにより、最良の場合はプールサイズに関係なく、各コネクターとアクションがヘルスチェックごとに1回の API リクエストを行うだけになります。最悪の場合は、成功応答を受け取れなかった場合に各ワーカーが1回ずつリクエストを行う可能性があります。

- [#14767](https://github.com/emqx/emqx/pull/14767) Kafka プロデューサーがパーティション数の少ない Kafka トピックの再作成をスムーズに処理するようになりました。以前は、失われたパーティションのプロデューサーが残り続けてリトライし、大量のエラーログを出力していました。

- [#14121](https://github.com/emqx/emqx/pull/14121) Kafka コンシューマーコネクターの `health_check_topic` 設定を非推奨にし、混乱を避けるため削除しました。このパラメータは実際には使用されていませんでした。

- [#15116](https://github.com/emqx/emqx/pull/15116) Kafka コネクターのヘルスチェックプローブで `topic_authorization_failed` を有効な応答として許可するようになりました。これにより、ACL を強制する Kafka サービスとの互換性が向上し、デフォルトのヘルスチェックトピックへのアクセスが制限されている場合でも対応可能です。

#### 管理

- [#14931](https://github.com/emqx/emqx/pull/14931) 設定 `mqtt.max_qos_allowed` が、サブスクライブ時に許可される QoS として使用され、**SUBACK** パケットの `reason code` として返されるようになりました。以前は、**SUBACK** の `reason code` がサブスクライブ QoS に固定されていました。

- [#14975](https://github.com/emqx/emqx/pull/14975) 一部の TLS リスナーオプションのオンザフライ更新ができず、無効化・有効化のサイクルが必要だった問題を修正しました。

- [#15037](https://github.com/emqx/emqx/pull/15037) 動的に作成されたゾーンに対するレート制限が適用されていなかった問題を修正しました。以前は、EMQX ノード起動後に作成されたゾーンに対してレート制限が適用されていませんでした。

#### 設定ファイル

- [#15087](https://github.com/emqx/emqx/pull/15087) `hocon` ライブラリの問題を修正しました。文字列の1行フィールドが末尾に単独のバックスラッシュを含む場合に設定ファイルの解析に失敗していた問題です。

#### プラグインと拡張

- [#15073](https://github.com/emqx/emqx/pull/15073) `exhook` 設定のサーバー URL に対するバリデーターを追加しました。これにより、有効な URL のみが保存可能となり、無効な URL はエラーとなって保存が防止されます。これにより、以前は無効な URL がインポート時に受け入れられていた問題を防止します。

- [#14774](https://github.com/emqx/emqx/pull/14774) プラグイン関連の問題を修正しました。設定ファイルが存在しない状態でプラグインを起動した際に、クラスターのノードからプラグイン設定ファイルの取得に失敗する問題を修正しました。

- [#14826](https://github.com/emqx/emqx/pull/14826) Exhook サーバーの "IGNORE" 応答が機能していなかった問題を修正しました。

- [#15018](https://github.com/emqx/emqx/pull/15018) CLI 経由で無効な `exhook` 設定をインポートしようとした際に `badarg` エラーでクラッシュするバグを修正しました。

- [#15108](https://github.com/emqx/emqx/pull/15108) ExHook に組み込みの gRPC ヘルスチェック機構を追加しました。これにより、外部フックサーバーの実際の稼働状況が正確に反映されるようになりました。

  この修正により、サーバー停止後にステータスが古いままになる問題が解決されます。設定で有効にすると自動再接続もサポートされます。

#### MQTT over QUIC

- [#14775](https://github.com/emqx/emqx/pull/14775) QUIC リスナーにおいて、設定リロード後にゾーン設定が適用されない問題を修正しました。

## 5.8.12

*リリース日: 2026-11-26*

### 強化

#### プラットフォームサポート

- [#18031](https://github.com/emqx/emqx/pull/18031) Enterprise Linux 10 (EL10) パッケージを追加しました。Red Hat Enterprise Linux 10、Rocky Linux 10、および互換ディストリビューション向けです。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04 パッケージを追加しました。

#### 可観測性とパフォーマンス

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証および認可バックエンドのアイドルプロセスとメモリのオーバーヘッドを削減しました。未使用のバッファワーカープールを作成しなくなりました。

- [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプション HTTP API のディープページクエリを改善しました。各ターゲットノードでメモリ内にサブスクリプション行を蓄積し、ページネーションごとに RPC を1回だけ行うようにしました。

#### セキュリティ強化

- [#18205](https://github.com/emqx/emqx/pull/18205) インポート時のデータバックアップアーカイブの検証を強化し、バックアップファイルの内容が意図されたテーブルにのみ復元されるようにしました。

- [#17857](https://github.com/emqx/emqx/pull/17857) ログ、トレース、および API レスポンスにおける機密データのマスキングを改善しました。

  認証・認可バックエンドのクエリトレース、JWT 署名鍵情報（`jose_jwk` レコード内）、HTTP コネクターのリクエストヘッダー、Prometheus 設定 API レスポンス、認証器作成レスポンスなど、影響を受ける箇所で秘密情報が一貫して隠されるようになりました。

- [#18317](https://github.com/emqx/emqx/pull/18317) HTTP API が GCP PubSub パブリッシャーおよびコンシューマーコネクターの JSON サービスアカウント認証で使用される `service_account_json` をレスポンスでマスキングするようになりました。

- [#18328](https://github.com/emqx/emqx/pull/18328) Snowflake コネクターが Snowflake エンドポイント接続時に設定された `ssl` オプションを適用するようになりました。以前は `ssl` 設定を無視し、サーバー証明書の検証を行っていませんでした。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用の REST エンドポイントが秘密情報を平文で返さなくなりました。

  - `GET /listeners` および `GET /listeners/{id}` ではリスナーの `ssl_options.password` を `******` と表示します。
  - `GET /exhooks` および `GET /exhooks/{name}` では gRPC クライアントの `ssl.password` を `******` と表示します。
  - `POST /license` の監査ログエントリではリクエストボディを `******` と記録し、ライセンスキーが `GET /audit` 結果に表示されないようにしました。

  リスナーや exhook サーバーの更新時に `******` プレースホルダーを含むボディを送信すると、保存済みの秘密情報は変更されません。

  HOCON を 0.46.3 にアップグレードしました。このリリースでは配列型設定フィールド内の機密値を `******` として表示し、設定検証エラーログに機密値を出力しなくなりました。

- [#18356](https://github.com/emqx/emqx/pull/18356) ノードの起動完了まで MQTT 接続を拒否するようになりました。これにより、認証、認可、プラグインのセキュリティフックが有効になる前にリスナーがトラフィックを処理することがなくなります。`GET /status` エンドポイントは起動中は HTTP 503 を返し、ロードバランサーがノードを迂回できるようにします。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期のデバッグログから成功した設定変更の結果を除外しました。

  結果には HTTP 認証ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、機密情報のマスキングが適用されていませんでした。

- [#18958](https://github.com/emqx/emqx/pull/18958) MQTT リスナーは最初のパケットが CONNECT でない場合、パケット本体を読む前に接続を閉じるようになりました。

- [#19716](https://github.com/emqx/emqx/pull/19716) バンドルされた CA トラストストアを 2026-10-20 時点の Mozilla CA セットに更新しました。

  certifi 2.10.0（142証明書）から 118 証明書に減少しています。削除されたルートには `emSign ECC Root CA - G3`、`AAA Certificate Services`、`emSign Root CA - C1`、`emSign ECC Root CA - C3`、`SecureSign Root CA12`、`Atos TrustedRoot 2011` などが含まれます。追加されたルートには `SECOM TLS RSA Root CA 2024`、`SECOM TLS ECC Root CA 2024`、`Telia RSA TLS Root CA v3`、`Telia EC TLS Root CA v3` などがあります。

  このバンドルは HTTP リクエストを送信し `cacertfile` が設定されていないコネクターのトラストストアとして使用されます。`cacertfile` を設定して送信先のトラストアンカーを固定してください。

- [#19883](https://github.com/emqx/emqx/pull/19883) ルールエンジン SQL の `jq` 関数で `env` と `$ENV` が空のオブジェクトとして評価されるようになりました。

- [#20029](https://github.com/emqx/emqx/pull/20029) MQTT-SN の QoS -1 パブリッシュも他のパブリッシュと同様にゲートウェイ認証およびパブリッシュ認可を通過するようになりました。

- [#20116](https://github.com/emqx/emqx/pull/20116) Hackney をアップデートし、バンドルされた CA 証明書を用いた標準的な TLS 証明書パス検証を行うようにしました。

- [#20149](https://github.com/emqx/emqx/pull/20149), [#20194](https://github.com/emqx/emqx/pull/20194) `gen_rpc` を 3.5.4 にアップグレードしました。クラスター RPC 接続の認証ハンドシェイクで認証パケットのサイズ制限とチャレンジ交換の厳密な検証を追加しました。専用のデコーダーが認証パケットを解析します。パケット形式は変更ありません。

- [#20188](https://github.com/emqx/emqx/pull/20188) Dashboard の LDAP シングルサインオンおよび `bind` メソッドを使った LDAP 認証で、空のパスワードを誤りとして拒否し、LDAP サーバーにバインド要求を送信しないようにしました。

- [#20154](https://github.com/emqx/emqx/pull/20154) Dashboard、REST API、WebSocket リスナーの HTTP リクエスト解析を厳格化しました。

  - HTTP/2 リクエストのデコード済みヘッダーは最大32KBに制限。超過時は `ENHANCE_YOUR_CALM` エラーでストリームをリセット。他のリクエストは影響なし。
  - 複数フレームに分割された HTTP/2 ヘッダーブロックも32KBに制限。
  - 38ビットを超える整数をエンコードした HTTP/2 ヘッダーブロックは接続エラーで拒否。
  - HTTP/1.1 リクエストで100行を超えるヘッダーはステータス431で拒否。ヘッダー名の重複も含む。
  - HTTP/1.1 のチャンクサイズが16進数で16桁を超えるリクエストボディは拒否。
  - パートヘッダーブロックが2048バイトを超えるマルチパートリクエストボディは拒否。

  ExHook や ExProto gRPC サーバーから受信する HTTP/2 レスポンスのヘッダーおよびトレーラーにも32KB制限を適用。これを超えると gRPC 呼び出しが失敗します。

- [#20203](https://github.com/emqx/emqx/pull/20203) クラスターリンクのルートレプリケーション操作タイプを検証するようになりました。

- [#20209](https://github.com/emqx/emqx/pull/20209) REST API または Dashboard 経由でアップロードされるプラグインパッケージのファイル名を検証するようになりました。プラグイン命名規則に合わないファイル名は `BAD_PLUGIN_INFO` で拒否されます。

### バグ修正

#### コア MQTT 機能

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時にアプリケーション停止前に MQTT リスナーを停止するようにしました。

  以前は、アプリケーションが停止してもリスナーがクライアントトラフィックを受け入れ続け、パブリッシュクライアントがルールエンジンなどで `hook_callback_exception` エラーを大量に発生させることがありました。現在はリスナーが先に停止し、アプリケーション停止中にクライアントトラフィックが処理されることはありません。

  また、シャットダウン開始時点で `GET /status` がノードを非稼働として報告し、ロードバランサーが新規接続を停止します。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECT パケット前に受信した不正パケットで接続プロセスがクラッシュする代わりに接続を閉じるようにしました。

- [#19643](https://github.com/emqx/emqx/pull/19643) WebSocket 経由の MQTT パケット順序の問題を修正しました。完全なパケットの後に不完全または無効なパケットが続く場合の接続プロセスクラッシュを防止しました。

  ノードの退避やリバランス後にセッションが期限切れになる際の不要なエラーログも修正しました。

- [#19730](https://github.com/emqx/emqx/pull/19730) 3種類の不正 MQTT パケットの処理を修正しました。EMQX はこれらをプロトコルエラーとして拒否し接続を閉じるようになり、接続プロセスがエラーで終了しなくなりました。

  - 残り長がゼロで複数バイトでエンコードされたパケット（例: `10 80 00` の CONNECT）。DISCONNECT や PINGREQ は通常通り処理。
  - 継続ビットがセットされたまま終了する可変長バイト整数（例: Property Length）、または4バイトを超える整数。
  - MQTT 5.0 のユーザープロパティでキーの後に値の長さが完全でないもの。

- [#20140](https://github.com/emqx/emqx/pull/20140) 残り長が4バイトを超える MQTT パケットを不正として拒否するようにしました。MQTT 仕様では最大4バイトです。

#### データ統合

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracle アクションの準備およびステータスチェックを修正しました。SQL を実行せずに解析し、サポートされていないトップレベルの DDL/DCL/TCL ステートメントを拒否します。ペイロードプレースホルダーが最後のバインドパラメータの場合に4000バイトを超えるテキストペイロードのサポートも改善しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) Confluent プロデューサーコネクターで TLS ピア検証を許可するオプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSub プロデューサー/コンシューマーコネクターで TLS ピア検証を許可するオプションを追加しました。

- [#17954](https://github.com/emqx/emqx/pull/17954) GreptimeDB の非同期バッチが低書き込みレート時のヘルスチェック後にフラッシュされずに残る問題を修正しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTP コネクターの更新時にアクションバッファワーカーがブロックされ、メッセージが次のリトライ間隔までキューに残る問題を修正しました。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafka プロデューサーアクションのリトライメトリクスを修正しました。内部バッファがブローカー再接続後に再送したメッセージの成功・失敗をカウンターで正しく反映します。以前はこれらのカウンターが常に0でした。成功・失敗カウンターは影響を受けません。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafka プロデューサーのメモリモードバッファで `max_linger_time` を再び尊重するようにしました（Kafka クライアントライブラリ wolff を 4.1.11 にアップグレード）。バッチが満たない場合は `max_linger_time` まで待機してからリクエストを形成し、高メッセージレート時のリクエスト頻度を減らします。満杯のバッチができた場合は即送信します。デフォルトは `max_linger_time = 0` で即送信動作を維持します。

  同様の変更は Azure Event Hubs と Confluent プロデューサーコネクターにも適用されます。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearch アクションの `index` と `id` 値をリクエストパス作成時に URL エンコードするようにしました。これにより、テンプレート値内の `#` や `/` などの文字がリクエストターゲットを変更せずにリテラルとして扱われます。JSON リクエストボディは影響を受けません。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server、MySQL シンクのテンプレート化された INSERT SQL 文のバッチ挿入時の処理を修正しました。

  以前は、手動で入力されたテンプレートの構文エラーや補間の問題により、SQL 文が不正になることがありました。

  現在は、アクション作成時に SQL 文を完全に解析し、不正な SQL は拒否されます。レンダリング時には正しいエスケープを強制します。安定した動作のために使用可能な SQL 機能を制限しており、特にコメントは拒否します。ただし、定数値、文字列と文字列補間、算術、関数、条件、条件演算子の大部分はサポートします。

  MySQL は `ON DUPLICATE KEY UPDATE`、ClickHouse は `FORMAT Values` と `FORMAT JSONCompactEachRow`、TDengine は `INSERT ... USING ... TAGS` とテーブル識別子の補間をサポートします。

  MySQL テンプレートの一貫したレンダリングのために、MySQL シンクはすべての接続で `ANSI_QUOTES` と `NO_BACKSLASH_ESCAPES` モードを無条件に無効化し、それに応じて文を扱います。

  ClickHouse シンクは SQL テンプレートからバッチ値区切り文字を推測し、設定された `batch_value_separator` を無視します。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengine アクションのエラー報告を修正しました。アクションが見つからない場合に、コネクター ID ではなくアクション ID をエラーに表示するようにしました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷時に GreptimeDB コネクターが接続・切断を繰り返す問題を修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDB が応答しない場合のみ失敗します。

- [#19107](https://github.com/emqx/emqx/pull/19107) 高負荷時に GCP PubSub プロデューサーおよび HTTP アクションが `{error,closed}` の理由で回復不能エラーを報告することがありましたが、これを回復可能なエラーとして扱うようにしました。これはリモートサーバーが接続を閉じる際に発生します。

- [#19369](https://github.com/emqx/emqx/pull/19369) Postgres アクションおよび派生アクションのヘルスチェック中にテーブル存在確認のためのトランザクションが次のヘルスチェックまでロックを保持していた問題を修正しました。現在はテーブル存在確認終了時にトランザクションを閉じます。

- [#19534](https://github.com/emqx/emqx/pull/19534) HTTP アクションは非同期クエリ内で回復可能な HTTP レスポンスを即時リトライしなくなりました。両コネクターのコールバックはこれらのエラーをアクションバッファに返し、リトライは `resume_interval` と `request_ttl` で制御されます。

- [#19802](https://github.com/emqx/emqx/pull/19802) GCP PubSub プロデューサーのリクエストボディがログやトレースから適切にマスキングされていなかった問題を修正しました。大きなボディは CPU とメモリ使用量の増加や `long_schedule`、`large_heap` 警告を引き起こしていました。

- [#19844](https://github.com/emqx/emqx/pull/19844) MongoDB アクションの冗長なヘルスチェックを削除しました。以前はアクションごとに追加のヘルスチェックが行われ、タイムアウトやコネクションプール競合（`mongodb_connector_pool_checkout_timeout`）の原因となっていました。

- [#19994](https://github.com/emqx/emqx/pull/19994) Kafka および Confluent プロデューサーアクションでアック無効時（`required_acks = none`）のメモリ使用増加を修正しました。

- [#20061](https://github.com/emqx/emqx/pull/20061) 高負荷時に GCP PubSub プロデューサーおよび HTTP アクションが `{error,einval}` の理由で回復不能エラーを報告することがありましたが、これを回復可能なエラーとして扱うようにしました。これはリモートサーバーが接続を閉じる際に発生します。

- [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQL アクション作成時に設定された SQL の解析がテーブルのロックを保持し、テーブルの変更を妨げていた問題を修正しました。解析トランザクションは解析完了後すぐに終了します。

  PostgreSQL クライアント接続にはアプリケーション名 `emqx` がタグ付けされるようになりました。

#### ゲートウェイ

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SN はスリープクライアントがスリープ時間を超過した場合に設定された Will メッセージをパブリッシュし、正常切断時には Will メッセージをパブリッシュしなくなりました。

#### アクセス制御

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name` を強化し、リクエストボディに存在するフィールドのみを更新するようにしました。以前は部分更新時に言及されていないフィールドも上書きされることがあり、管理者が注意しないと API キーの権限を誤って変更する可能性がありました。このエンドポイントは管理者権限が必要です。

- [#19030](https://github.com/emqx/emqx/pull/19030) 非管理者のダッシュボードユーザーおよび API キーが `GET /api/v5/configs` でグローバル設定を `text/plain` 形式で要求した場合に `403` を返すようにしました。エクスポートは管理者のみ可能です。`application/json` 形式のマスキング版はすべての認証ユーザーが利用可能です。

- [#19305](https://github.com/emqx/emqx/pull/19305) バックアップファイルのダウンロード（`GET /api/v5/data/files/:filename`）を管理者のみに制限しました。ビューアー API キーは `403` を返しますが、ファイル一覧取得は可能です。

#### Erlang ランタイム

- [#20123](https://github.com/emqx/emqx/pull/20123), [#20231](https://github.com/emqx/emqx/pull/20231) Erlang/OTP を 26.2.5.14-3 に更新しました。JWKS 更新時の HTTP クライアントのメモリリークと、不正な Erlang 外部タームデータのデコード時のノードクラッシュの可能性を修正しています。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) 設定更新コマンド（REST API および CLI）が、基盤のクラスター RPC レイヤーが予期しない理由（例: ノード起動やリカバリー時にクラスター RPC テーブルが未準備のため `{no_exists, cluster_rpc_mfa}`）で中断された場合に `function_clause` クラッシュを起こしていた問題を修正しました。現在は構造化エラーとして呼び出し元に返されます。

- [#18385](https://github.com/emqx/emqx/pull/18385) `PUT /configs` で無効な Unicode エスケープシーケンスを含む設定を送信すると内部エラーになる問題を修正しました。現在は無効なエスケープを特定する検証エラーを返します。

#### 可観測性

- [#17709](https://github.com/emqx/emqx/pull/17709) JSON ログフォーマッターのクラッシュを修正しました。ログフィールドにタプル値が含まれ、アクティブなフォーマッター設定に `chars_limit` がない場合にデバッグレベルのログやトレースイベントが `FORMATTER CRASH` と表示されていました。現在は正しくフォーマットされます。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクォータ超過パケットのメトリクスを Prometheus に `emqx_packets_publish_quota_exceeded` として公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) ノードがクラスターに参加中にダッシュボードのメトリクス API（`GET /api/v5/monitor_current` と `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。参加中のノードのメトリクス取得失敗を許容し、残りのノードの集計を返すようにしました。`DELETE /api/v5/monitor` の成功時に不要な警告も修正しました。

- [#18877](https://github.com/emqx/emqx/pull/18877) ロールベースアクセス制御で拒否されたリクエストの監査記録に認証済みのダッシュボードユーザーまたは API キーとリクエストのパスパラメータを含めるようにしました。以前は認証は通るがアクセス制御で拒否されたリクエストの `source` が空で、`GET /api/v5/audit` で誰が何をしたかがわかりませんでした。未認証リクエストの記録は変更ありません。

#### 管理

- [#18067](https://github.com/emqx/emqx/pull/18067) ファイル転送 API（`GET /api/v5/file_transfer/files`）で、中国語など非 ASCII 文字を含むファイル名のファイルが一覧に表示されない問題を修正しました。

- [#18820](https://github.com/emqx/emqx/pull/18820) `PUT /api/v5/telemetry/status` でリクエストボディに `enable` フィールドがない場合に Erlang スタックトレース付きの `500 INTERNAL_ERROR` が返される問題を修正しました。現在は `400 BAD_REQUEST` と検証メッセージを返します。API ドキュメントも `enable` を必須に変更し、デフォルト値は表示しません。

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners` の出力に誤字がありました。リスナーの有効フラグが `enbale` と表示されていましたが、`enable` に修正しました。出力を解析するスクリプトは修正が必要です。

- [#19617](https://github.com/emqx/emqx/pull/19617) バックアップエクスポート時に誤って `failed_to_read_data_file` 警告が出る問題を修正しました。データディレクトリ名で始まる設定値（例: Tablestore アクションの `data_source`）に対して誤警告が出ていました。バックアップ自体は正しくエクスポートされていました。

- [#19896](https://github.com/emqx/emqx/pull/19896) `emqx ctl license info` で非 ASCII の顧客名が正しく表示されない問題を修正しました。

## 5.8.11

*リリース日: 2026-06-22*

### 強化

#### セキュリティ強化

- [#17188](https://github.com/emqx/emqx/pull/17188) 未認証の `GET /status?format=json` レスポンスから EMQX リリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報を未認証者に開示しないようにしました。バージョン情報は認証済みのノード情報 API で取得可能です。

- [#17200](https://github.com/emqx/emqx/pull/17200) [#17202](https://github.com/emqx/emqx/pull/17202) プラグインインストールエンドポイントのパス・トラバーサル対策を強化し、インストール許可リストを厳格化しました。

  - インストールパスは、エントリに `..` セグメントを含む、またはプラグインインストールディレクトリ外に解決される tarball の展開を拒否します。
  - `emqx ctl plugins allow <name-vsn>` エントリは発行から5分で期限切れとなり、`emqx ctl plugins allow <name-vsn> sha256:<HEX>` で SHA-256 ハッシュを固定できます。`sha256:<HEX>` は64文字の小文字16進ダイジェストで、内容が一致しないアップロードは `403 Forbidden` で拒否されます。省略時は従来通り `<name-vsn>.tar.gz` 名のペイロードを受け入れます。
  - `POST /api/v5/plugins/install`（および Dashboard アップロード）での成功時に許可エントリを即座にクラスター全体で取り消し、同じ許可を別の tarball に再利用できないようにしました。5分の TTL は維持されますが、共通経路での窓口を早めに閉じます。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2 の SSL Common Name と Subject フィールドに制御文字が混入するのを防ぐためサニタイズを行いました。

  `proxy_protocol = true` 設定のリスナーは、PROXY-Protocol SSL TLV バイトに ASCII 制御文字が含まれる接続を拒否します（MQTT の `clientid`、`username`、`password` で既に拒否されているバイトクラスと同様）。これにより、攻撃者制御のバイトが `${cert_common_name}` や `${cert_subject}` テンプレート経由で HTTP 認証・認可やルールエンジンのヘッダー値に混入するのを防ぎます。

  HTTP 認証・認可クライアントも、レンダリングされたヘッダー名や値に CR、LF、NUL バイトが含まれる場合はリクエスト送信を拒否します。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTT の `clientid`、`username`、`password` に適用されているバイトクラスチェックを、`ClientInfo` と HTTP リクエストテンプレートに供給される他のフィールドにも拡張しました。

  - `peersni`（TLS Server Name Indication、および PROXY-Protocol v2 の `authority` TLV）を接続取り込み境界で検証し、制御文字がある場合は接続拒否と警告ログ出力。
  - `mqtt.client_attrs_init` Variform 式で生成されるクライアント属性値は、制御文字を含む場合は破棄し警告を出力。`${client_attrs.tns}` のようなテンプレートで注入バイトが伝播しないようにします。
  - HTTP アクションおよびブリッジコネクターのヘッダーレンダリングは、レンダリング後のヘッダー名または値に NUL、CR、LF が含まれる場合、そのヘッダーを破棄します。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイで、認証時に受け入れた電話番号を接続識別子として使用し、登録コード認証の不一致や異なる電話番号のアップリンクフレームを拒否するように修正しました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式 EMQX Docker イメージのイメージスキャナー指摘を解消しました。

  - ランタイムイメージビルド時に Debian のセキュリティアップグレードを適用し、最新の `libssl3t64` を取得。
  - 未使用の `libgnutls30t64` パッケージを削除。EMQX は Erlang/OTP 経由で OpenSSL を使用し、GnuTLS はリンクしていません。`curl` の依存で存在していました。
  - Debian の `curl` パッケージを OpenSSL、HTTP/2、HTTP/3 対応の静的リンク済みバイナリ（[stunnel/static-curl](https://github.com/stunnel/static-curl)）に置換。Debian パッケージは `librtmp1` 経由で `libgnutls30t64` を再導入していましたが、静的バイナリはこれを回避しつつコンテナのヘルスチェックで `curl` 呼び出しを維持します。

### バグ修正

#### コア MQTT 機能

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5 のユーザープロパティ解析コストを二次関数から線形に削減しました。

  以前は多くのユーザープロパティを含む CONNECT、PUBLISH、SUBSCRIBE パケットで、解析済みプロパティをリスト末尾に追加するため接続プロセスのスケジューラ時間が超線形に増加していました。現在はエントリ数に対して線形にスケールし、ワイヤ順序を保持します。

#### ルールエンジン

- [#17210](https://github.com/emqx/emqx/pull/17210) ドキュメントに記載されていたが実際のデータに欠けていた `$events/client/connack` ルールイベントの `connected_at` フィールドを追加しました。

#### データ統合

- [#17085](https://github.com/emqx/emqx/pull/17085) MQTT ソースで、コネクターが `clean_start = false` を使用し、セッションにメッセージがあるブローカーに再接続した場合に、メッセージがルールアクションをトリガーしなかった問題を修正しました。

- [#17109](https://github.com/emqx/emqx/pull/17109) PostgreSQL コネクターでプリペアドステートメントが無効な場合のクエリ実行を修正しました。以前は同時クエリが干渉してエラーを起こしていました。

- [#17112](https://github.com/emqx/emqx/pull/17112) RocketMQ コネクターの分離を修正しました。誤設定または到達不能な RocketMQ コネクターが同一ノードの他の RocketMQ コネクターを不安定にしなくなりました。以前は到達不能なブローカーのコネクターが共有クライアントスーパーバイザーを最大60秒停止させ、他のコネクターが `resource_health_check_timed_out` でフラップし、Dashboard 操作がハングしていました。

  TCP/TLS 接続タイムアウトのデフォルトも60秒から10秒に短縮し、誤設定サーバーの失敗を早期に検出します。

- [#17179](https://github.com/emqx/emqx/pull/17179) 高負荷時に MongoDB プロセスへのタイムアウト呼び出しが回復不能エラーと誤判定されリトライされなかった問題を修正しました。現在はこの場合もリトライされます。

  発生時のログ例:

  ```
  {"stacktrace":["{emqx_mongodb,on_query,3,[{file,\"emqx_mongodb.erl\"},{line,236}]}","{emqx_resource_buffer_worker,apply_query_fun,9,[{file,\"emqx_resource_buffer_worker.erl\"},{line,1514}]}","{emqx_resource_buffer_worker,call_query2,8,[{file,\"emqx_resource_buffer_worker.erl\"},{line,1355}]}","{emqx_resource_buffer_worker,do_flush,2,[{file,\"emqx_resource_buffer_worker.erl\"},{line,768}]}","{gen_statem,loop_state_callback,11,[{file,\"gen_statem.erl\"},{line,3735}]}","{proc_lib,init_p_do_apply,3,[{file,\"proc_lib.erl\"},{line,329}]}"],"request":"...","name":"call_query","id":"action:mongodb:xxx:connector:mongodb:xxx","error":"{error,{case_clause,{error,{timeout,{gen_server,call,[<0.215642180.3>,{checkout,#Ref<0.2539918795.141557761.165483>,true},5000]}}}}}"}...
  ```

- [#17301](https://github.com/emqx/emqx/pull/17301) Kafka クライアントライブラリをアップグレードしました：`brod` 4.5.2 → 4.5.4、`wolff` 4.1.7 → 4.1.10。

  Kafka プロデューサーおよびコンシューマー統合に関する以下のユーザー向け修正を含みます：

  - SASL 再認証中の接続競合を修正し、キューに入ったプロデュースリクエストのドロップや同期プロデュース呼び出しのタイムアウトを防止。
  - リーダー接続の再接続を改善し、アイドルタイムアウト切断直後に古い死んだ接続が返される問題を解消。

- [#17346](https://github.com/emqx/emqx/pull/17346) RocketMQ クライアント依存を `v0.7.2` にアップグレードし、非同期プロデューサーリクエストのメモリ増加を修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storage コネクターのヘルスチェックがタイムアウトしたり、大量の帯域を消費する問題を修正しました。ストレージアカウントにコンテナが多すぎる場合に発生していました。#16935 の関連修正です。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafka クライアントライブラリ `brod` を 4.5.5 にアップグレードしました。

  Kafka 2.2.0 に対するコンシューマーグループ参加失敗を修正しました。ブローカーが `member_id_required` を返し、以前の brod は割り当てられたメンバー ID を破棄していましたが、現在はリトライに使用します。

- [#17597](https://github.com/emqx/emqx/pull/17597) 認証が必要な MongoDB 8.0+ への接続失敗を修正しました。ドライバーは認証前に `buildInfo` を問い合わせて認証方式を選択していましたが、MongoDB 8.0 は認証済み呼び出しに制限しています。現在はプローブをスキップし、すべてのサポート対象バージョンで受け入れられる SCRAM-SHA-1 を直接使用します。

- [#17624](https://github.com/emqx/emqx/pull/17624) GCP Pub/Sub コンシューマーソースで、サービスアカウントにトピックのサブスクリプション作成権限がない状態で作成された場合、権限付与後も `connected` 状態にならなかった問題を修正しました。

#### ゲートウェイ

- [#17426](https://github.com/emqx/emqx/pull/17426) JT/T 808 ゲートウェイのスキーマ検証を修正しました。`allow_anonymous` が `true` の場合、`registry` と `authentication` URL が空または省略可能になりました。以前は `not_empty` バリデーターが両フィールドに適用され、匿名モードでも空文字を送信すると 400 エラーになっていました。

#### アクセス制御

- [#17169](https://github.com/emqx/emqx/pull/17169) API キーによるダッシュボードアカウントおよび API キーのエクスポート・インポートをデータバックアップエンドポイントで制限しました。

  API キーで呼び出した `POST /data/export` は `dashboard_users` と `api_keys` の mnesia テーブルセットをアーカイブから除外し、`POST /data/import` はこれらを含むバックアップのアップロードを `403 FORBIDDEN` で拒否します。

  ダッシュボードのベアラートークン（ログイン）呼び出しは影響を受けず、完全なバックアップと復元が可能です。

  これにより権限昇格のギャップを解消します。既存の `/users` と `/api_key` エンドポイントは API キーによるダッシュボードログイン資格情報や API キー記録へのアクセスを拒否しますが、API キー保持者はデータバックアップ経由でこれらを回避できていました。

- [#17451](https://github.com/emqx/emqx/pull/17451) [#17553](https://github.com/emqx/emqx/pull/17553) バックアップファイルのダウンロードを制限し、ダッシュボードアカウントや API キー記録を含むアーカイブはダッシュボード管理者のみがダウンロード可能にしました。API キー呼び出しはこれらを含まないアーカイブのダウンロードは可能です。

- [#17539](https://github.com/emqx/emqx/pull/17539) `esaml` 依存を `v1.1.5` にアップグレードし、SAML レスポンスとメタデータの解析時に XML エンティティ展開を無効化しました。これにより、悪意ある SAML XML による外部またはカスタムエンティティの展開を防止します。

- [#17645](https://github.com/emqx/emqx/pull/17645) JWT 認証で使用する JWKS 取得クライアントの HTTP/1.1 プロトコル準拠問題を修正しました。以前の Erlang/OTP `inets` HTTP クライアントは空の `TE:` ヘッダーを送信しており、PingFederate など一部の ID プロバイダーが `503` または TCP リセットで拒否していました。EMQX は現在 JWKS 取得時に明示的な有効な `TE: trailers` ヘッダーを送信します。

#### クラスタリング

- [#17220](https://github.com/emqx/emqx/pull/17220) `bin/emqx` と `bin/emqx_ctl` の呼び出しが実行中ブローカーの `nodeup`/`nodedown` イベントをトリガーし、誤解を招く `cm_registry_node_down` 警告をログに出していた問題を修正しました。これらのスクリプトが起動する一時的なヘルパーノードは隠し Erlang ノードとして登録されるようになりました。

- [#17306](https://github.com/emqx/emqx/pull/17306) エクスポートされた `cluster.hocon` に部分的な `node` セクションが含まれている場合に、「required_field: node.cookie」のスキーマチェックエラーでクラスター設定のインポートが失敗する問題を修正しました。読み取り専用のルート（`node`、`rpc`）はデータインポートの対象外であるため、インポートされた設定からこれらを事前のスキーマチェック前に除外し、実行中のノード自身の値を検証に使用するようにしました。

- [#17424](https://github.com/emqx/emqx/pull/17424) 同じクライアントIDに対して重複または古いエントリーが残る可能性のあったグローバルセッションレジストリのリークを修正しました。

  Discard および takeover-kick の RPC ハンドラーは、対象プロセスが生存していない場合にレジストリ行を削除するようになり、接続パスの登録スロットルはトゥームストーン行（ローカルチャネル状態なし）を認識して、同じクライアントIDの新規接続を無期限にブロックするのではなくそれらを回収するようになりました。

#### オブザーバビリティ

- [#17255](https://github.com/emqx/emqx/pull/17255) コンテナ内のメモリ使用量報告を改善しました。

  ブローカーは cgroup v2、cgroup v1、およびホストの `/proc/meminfo` からのメモリ読み取り値を比較し、最も制約の厳しい値を使用します。最小の非ゼロ合計値が優先され、合計が同じ場合は使用率の高い方が選ばれます。

  これにより以下の誤解を招く読み取り値が修正されます：

  - コンテナに厳しい cgroup メモリ制限があるが、ホスト側のビューがはるかに高い使用率（例：cgroup 制限が <10% なのにホストは >70%）を報告する場合、またはその逆。
  - メモリ制限なしでマウントされた cgroup により、報告される使用率がほぼ 0% に落ち込む場合。

  オーバーロード保護の閾値と `Memory used` メトリクスは、実際にプロセスを制約する制限を反映するようになりました。

## 5.8.10

*リリース日: 2026-04-16*

### 強化点

#### オブザーバビリティとパフォーマンス

- [#16746](https://github.com/emqx/emqx/pull/16746) デフォルトで `os_mon` をシステム全体のメモリ統計のみ収集するように設定し、プロセスごとのメモリスキャンのオーバーヘッドを削減しました。
- [#16911](https://github.com/emqx/emqx/pull/16911) Mria 統計の誤った繰り返しクエリを回避し、Prometheus メトリクス収集のオーバーヘッドを削減しました。

#### データ統合

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafka ソースのポーリング動作を改善し、レコードがない場合にすぐに空のバッチを返すのではなく、データを短時間待つようにしました。これにより不要なポーリング遅延が減り、Kafka コンシューマーが新しいレコードをより安定して受信できるようになります。

#### ライセンス

- [#16853](https://github.com/emqx/emqx/pull/16853) v5 ライセンスパーサーを v6 ライセンスキーに対しても前方互換性を持つようにしました。

### バグ修正

#### クラスタリング

- [#16729](https://github.com/emqx/emqx/pull/16729) すべてのノードが同時に再起動した後のクラスターの回復時間を改善しました。

  内部のトランザクション同期イベント生成に使用される内部テーブルの完全同期を待たなくなりました。

#### データ統合

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTT ソースのコネクターが接続を失って回復した際に、トピックの再サブスクライブが行われず、コネクターの再起動までソースが動作を停止していた問題を修正しました。現在は再接続時に再サブスクライブします。

- [#16618](https://github.com/emqx/emqx/pull/16618) Kafka のリクエストタイムアウトをメタデータリクエストタイムアウトの少なくとも2倍、かつ最低30秒に自動設定するようにし、メタデータリクエストが長引いた場合の不要な再接続やリトライを減らしました。

  特にメタデータリクエストタイムアウトが小さい値に設定されている場合に有効です。

- [#16724](https://github.com/emqx/emqx/pull/16724) RabbitMQ コネクター／アクション／ソースで、接続やチャネルプロセスが予期せず終了した場合に再接続せずに切断状態のままになる問題を修正しました。

- [#16935](https://github.com/emqx/emqx/pull/16935) 集約モードの Azure Blob Storage アクションのヘルスチェックが、コンテナ内のブロブ数が多すぎるとタイムアウトする問題を修正しました。

- [#16971](https://github.com/emqx/emqx/pull/16971) HTTP および GCP PubSub アクションで、理由が `closing` の一時的な接続エラーを回復可能なエラーとして扱うように修正し、ログノイズを減らしました。

#### ゲートウェイ

- [#16606](https://github.com/emqx/emqx/pull/16606) DTLS 経由の接続モードでの CoAP ゲートウェイの問題を修正しました。

- [#17030](https://github.com/emqx/emqx/pull/17030), [#17042](https://github.com/emqx/emqx/pull/17042) UDP および DTLS 接続の CoAP クライアントテイクオーバー処理を修正しました。

  これらの変更により、再接続クライアントのテイクオーバールーティングとトークン検証が改善され、DTLS トークンテイクオーバー猶予期間が設定されたキープアライブウィンドウと整合します。

#### 運用

- [#16732](https://github.com/emqx/emqx/pull/16732) 共有サブスクリプションが存在する場合に `emqx ctl subscriptions list` がクラッシュする問題を修正しました。

  修正前は一部クライアントのサブスクリプション一覧表示が失敗し、出力が得られませんでした。

  修正後は通常のサブスクリプションと共有サブスクリプションの両方で安定して動作します。

#### セキュリティ

- [#16690](https://github.com/emqx/emqx/pull/16690) `emqx_crl_cache:evict/1` が内部の URL 状態を完全にクリアしなかった CRL キャッシュの回帰を修正しました。

  削除後、同じ CRL URL は次回使用時に正しく再登録され、リフレッシュタイマーが復元され、接続ごとの繰り返し HTTP フェッチが回避されます。

- [#17012](https://github.com/emqx/emqx/pull/17012) パスワードなしの CONNECT パケットの場合も認証チェーンを継続するように、パスワードベース認証バックエンドを修正しました。以前はパスワードなし接続で最初の認証器がエラーを返し、後続の認証器が試行されませんでした。

#### オブザーバビリティ

- [#16672](https://github.com/emqx/emqx/pull/16672) Erlang PID がログデータフィールドとして出力されるようにしました。

- [#16699](https://github.com/emqx/emqx/pull/16699) 競合状態により以下のような長く難解なログが出力される問題を修正し、より意味のある情報を出力してデバッグを支援します。

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

## 5.8.9

*リリース日: 2025-12-31*

### 強化点

- [#16491](https://github.com/emqx/emqx/pull/16491) macOS 15 (Sequoia) 向けパッケージのリリースを開始しました。

- [#15944](https://github.com/emqx/emqx/pull/15944) LDAP、Syskeeper、IoTDB、Snowflake（集約）、JWKS 認証の各コネクターで、リソースが `disconnected` とマークされた際に返される情報を改善しました。

- [#15911](https://github.com/emqx/emqx/pull/15911) HTTP アクションの HTTP リクエストタイムアウトを `resource_opts.request_ttl` と同じ値に設定するようにしました。以前は固定で30秒でした。

- [#15845](https://github.com/emqx/emqx/pull/15845) MQTT コネクターの `static_clientids` 設定を拡張し、各 clientid に関連付けるユーザー名とパスワードを指定可能にしました。

  ※この設定はまだダッシュボードから更新できません。ダッシュボード対応は 5.8.10 で追加予定です。

### バグ修正

#### コア MQTT 機能

- [#16349](https://github.com/emqx/emqx/pull/16349) MQTT v5 接続でリクエストレスポンス情報プロパティ処理時の型不一致によるクラッシュを修正しました。

- [#16081](https://github.com/emqx/emqx/pull/16081) 拡張認証機構とメモリセッションを使用したクライアントが `session_stepdown_request_exception` エラーでクラッシュする問題を修正しました。

  例：

  ```
  2025-09-24T07:13:08.973954+08:00 [error] clientid: someclientid, msg: session_stepdown_request_exception, peername: 127.0.0.1:41782, username: admin, error: exit, reason: calling_self, stacktrace: [{gen_server,call,3,[{file,"gen_server.erl"},{line,1222}]},{emqx_cm,request_stepdown,4,[{file,"emqx_cm.erl"},{line,427}]},{emqx_cm,do_takeover_begin,2,[{file,"emqx_cm.erl"},{line,398}]},{emqx_cm,takeover_session,2,[{file,"emqx_cm.erl"},{line,384}]},{emqx_cm,takeover_session_begin,2,[{file,"emqx_cm.erl"},{line,305}]},{emqx_session_mem,open,4,[{file,"emqx_session_mem.erl"},{line,210}]},{emqx_session,open,3,[{file,"emqx_session.erl"},{line,263}]},{emqx_cm,'-open_session/4-fun-1-',4,[{file,"emqx_cm.erl"},{line,290}]},{emqx_cm_locker,trans,2,[{file,"emqx_cm_locker.erl"},{line,32}]},{emqx_channel,post_process_connect,2,[{file,"emqx_channel.erl"},{line,575}]},{emqx_connection,with_channel,3,[{file,"emqx_connection.erl"},{line,852}]},{emqx_connection,process_msg,2,[{file,"emqx_connection.erl"},{line,470}]},{emqx_connection,process_msgs,2,[{file,"emqx_connection.erl"},{line,462}]},{emqx_connection,handle_recv,3,[{file,"emqx_connection.erl"},{line,406}]},{proc_lib,wake_up,3,[{file,"proc_lib.erl"},{line,340}]}], action: {takeover,'begin'}, ...
  ```

- [#15872](https://github.com/emqx/emqx/pull/15872) CONNACK 送信後に非ゼロの理由コードで切断された場合の `unclean_terminate` 警告ログを削除しました。

- [#15902](https://github.com/emqx/emqx/pull/15902) MQTT クライアントライブラリを 1.13.8 にアップグレードしました。

  これにより MQTT ブリッジの接続性が改善されます：

  - ピアブローカーが PINGRESP に応答しない場合、自動的に再接続されるようになりました。
  - TLS 上のブリッジで、CONNACK 待機中に接続が切れた場合の処理がより迅速になりました。

- [#15884](https://github.com/emqx/emqx/pull/15884) ごく稀にグローバルルーティングテーブルがクラスターから離脱したノードのルーティング情報を無期限に保持する問題を修正しました。

  また、大量の共有サブスクライバーが同時に切断された際にルーティングテーブルと共有サブスクリプション状態に不整合が蓄積する競合状態も修正しました。

#### クラスタリング

- [#16452](https://github.com/emqx/emqx/pull/16452) `gen_rpc` を `3.5.1` にアップグレードしました。

  これにより、ピアノードが到達不能な場合の接続タイムアウトによる長時間のクラッシュログがなくなり、クラッシュログはより読みやすい `error` ログに変わりました。

  また、頻発する `"failed_to_connect_server"` ログもスロットルされ、ログスパムを防止します。

#### クラスターリンク

- [#16317](https://github.com/emqx/emqx/pull/16317) 複数の独立したクラスターリンクが設定され、一部のリンクが長期間ダウンした場合に、内部ルーティングテーブルから生存中のルートが誤って削除される問題を修正しました。

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのルートレプリケーションプロトコルの回復シーケンスで、リモート側が再ブートストラップを必要としているにもかかわらずスキップされていた問題を修正しました。

#### データ統合

- [#16415](https://github.com/emqx/emqx/pull/16415) Apache Pulsar クライアントを 2.1.2 にアップグレードしました。

  Pulsar プロデューサーアクションの `batch_size` が `1` に設定されている場合、単一メッセージとしてエンコードされるようになり、Key Share 戦略を使用するコンシューマーの負荷分散が改善されます。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDB コネクターの REST API ドライバー使用時に、ヘルスチェックで認証情報が検証されていなかった問題を修正しました。現在は no-op クエリを発行し、無効または誤設定のクライアント認証情報を早期に検出します。

- [#16336](https://github.com/emqx/emqx/pull/16336) ダッシュボードからの接続性テストやコネクター停止時にタイムアウトを引き起こす競合状態を修正しました。

- [#16263](https://github.com/emqx/emqx/pull/16263) ヘルスチェックは現在、現在の EMQX ノードに割り当てられたパーティションのみのリーダー接続性を検証し、不要なアイドル接続や誤警報を防止します。

  以前は Kafka ソースコネクターがすべてのパーティションのリーダー接続性をチェックしていました。クラスター環境では各ノードがパーティションの一部のみを所有し、未割り当てパーティションのリーダーへの接続がアイドル状態となり、タイムアウト後に誤警報が発生していました。

- [#16138](https://github.com/emqx/emqx/pull/16138) Redis クラスターのフェイルオーバー問題を修正しました。失敗した `PING` 応答がクラスターのトポロジー更新をトリガーするようになり、フェイルオーバー後のコネクター管理が迅速に回復・更新されます。

  以前は通常のクエリ失敗時のみトポロジー更新が行われ、PING コマンド失敗時は更新されませんでした。これにより、フェイルオーバー後に新規クエリがない場合、コネクターが「接続中」状態のまま古いトポロジーを使い続けることがありました。

- [#16043](https://github.com/emqx/emqx/pull/16043) Kafka データ統合で "not_all_kafka_partitions_connected" 発生時のログ詳細を修正しました。

- [#15906](https://github.com/emqx/emqx/pull/15906) Kafka プロデューサーライブラリ Wolff を 4.0.12 から 4.0.13 にアップグレードし、ProduceResponse の `record_list_too_large` エラー処理を追加しました。

- [#15866](https://github.com/emqx/emqx/pull/15866) Kafka プロデューサーライブラリ wollf を 4.0.12 にアップグレードし、Kafka メタデータ応答で一時的にパーティションが欠落する場合の処理を改善しました。

  稀な競合状態で Kafka が不完全なパーティションリストを返すことがあります。以前はトピック再作成時にパーティション数が減った場合のみ対応していましたが、一時的にパーティションが欠落する場合は対応していませんでした。このギャップにより、パーティションプロデューサーが停止しシャットダウンが無期限にブロックされることがありました。

- [#15836](https://github.com/emqx/emqx/pull/15836) Kafka コンシューマーソース追加失敗時（例：トピック ACL 拒否）に返される情報を充実させました。

- [#15826](https://github.com/emqx/emqx/pull/15826) Kafka ブローカーが ACL 拒否応答を返しても接続を正常とみなすように修正しました。以前はヘルスチェック用の特殊グループ `____emqx_consumer_probe` に対する読み取り権限がない場合、ヘルスチェックが失敗していました。

- [#15827](https://github.com/emqx/emqx/pull/15827) GreptimeDB ドライバーのアトムおよびプロセスリークを修正し、誤った書き込み構文使用時の `function_clause` エラーも修正しました。

- [#15910](https://github.com/emqx/emqx/pull/15910) 大規模なワーカープールで複数のワーカーが同時にクラッシュした場合に、ワーカープールが回復できなくなる問題を修正しました。

  対象コネクター：

  - MySQL
  - PostgreSQL
  - Oracle
  - SQLServer
  - TDEngine
  - Cassandra
  - Dynamo
  - HTTP
  - Couchbase
  - GCP PubSub
  - Snowflake

  `gun` と関連依存関係を 2.1.0 にアップグレードしました。

#### セキュリティと認証

- [#16237](https://github.com/emqx/emqx/pull/16237) OIDC SSO 無効化後も関連ログが出力される問題を修正しました。

- [#16217](https://github.com/emqx/emqx/pull/16217) マルチノードクラスターでログイン時に OIDC コールバックがセッションを見つけられない問題を修正しました。

- [#15844](https://github.com/emqx/emqx/pull/15844) ビルトインデータベース認証器に空のユーザー名を追加することを禁止するバリデーションを追加しました。空ユーザーは HTTP API で削除できず API パスを破壊するためです。

  既に存在する場合は EMQX コンソールで以下を実行して削除してください：

  ```erlang
  mria:transaction(emqx_authn_shard, fun() -> mnesia:delete(emqx_authn_mnesia, {'mqtt:global',<<>>}, write) end).
  ```

- [#15818](https://github.com/emqx/emqx/pull/15818) `{allow|deny, all}` ACL ルールの処理を修正しました。

  以前は内部的に `#` に変換されており、MQTT 仕様の制限で `$` プレフィックスのトピック（例：`$testtopic/1`）にマッチしませんでした。現在は特別な内部値を使い、`{allow|deny, all}` ルールが `$` プレフィックスを含む任意のトピックに正しくマッチします。

- [#15899](https://github.com/emqx/emqx/pull/15899) クライアント切断時に認可（authz）キャッシュを即時クリアするようにし、不要なメモリ消費を削減しました。

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) ルールエンジンの `jq` 関数のメモリリークを修正しました。

  例えば `jq` の組み込み関数 `index`（例：`.key | index("name")`）使用時にメモリリークが発生していました。

#### オブザーバビリティ

- [#15967](https://github.com/emqx/emqx/pull/15967) 大量の監査ログをクリーンアップする際の Mnesia トランザクションブロックによる急激なメモリ増加を防止しました。

- [#15963](https://github.com/emqx/emqx/pull/15963) リモートコンソール操作による過剰な監査ログ生成を削減しました。

- [#15863](https://github.com/emqx/emqx/pull/15863) ライセンスクォータアラームのテキストを修正しました。

#### 永続ストレージ

- [#14674](https://github.com/emqx/emqx/pull/14674) EMQX 永続ストレージの RocksDB 情報ログファイルの数とサイズを制限しました。

## 5.8.8

*リリース日: 2025-09-04*

### 強化点

#### デプロイメント

- [#15813](https://github.com/emqx/emqx/pull/15813) Debian 13 (Trixie) 向けパッケージリリースを追加し、Docker イメージのベースを Debian 13 に更新しました。

#### コア MQTT 機能

- [#15773](https://github.com/emqx/emqx/pull/15773) 再接続時のクライアントID登録をスロットルしました。

  - 以前のセッションクリーンアップが進行中の場合、同じクライアントIDによる新規接続をスロットルし、クライアントの過剰な再接続による不安定化を防止します。
  - 対象クライアントには `CONNACK` の理由コード `137`（Server Busy）と理由文字列 `"THROTTLED"` が返され、クリーンアップ完了後に再試行するよう促します。
  - 同じクライアントIDを登録した別接続の理由コードを修正し、正しく `137` を返すようにしました（以前は `133`）。

#### データ統合

- [#15542](https://github.com/emqx/emqx/pull/15542) `erlcloud` ライブラリを 3.8.3.0 にアップグレードしました。これにより、EC2 インスタンスの IAM 権限が適切に設定されていれば、アクセスキーIDやシークレットキーを指定せずに S3 コネクターを設定可能になります。

- [#15585](https://github.com/emqx/emqx/pull/15585) brod クライアントを 4.4.4 にアップグレードし、Kafka のより広範な API をサポートしました。これにより `JoinGroups` API バージョン `v0` ～ `v1` の非推奨対応が含まれます。

#### オブザーバビリティ

- [#15499](https://github.com/emqx/emqx/pull/15499) 管理者がアクティブなアラームを強制的に非アクティブ化できる API エンドポイントを追加しました。

#### パフォーマンス

- [#15536](https://github.com/emqx/emqx/pull/15536) `node.global_gc_interval` 設定をデフォルトで無効化し、CPU の変動やメッセージレイテンシの増加を減らし、全体のパフォーマンス安定性を向上させました。

- [#15539](https://github.com/emqx/emqx/pull/15539) Erlang VM パラメータを最適化し、パフォーマンスと安定性を改善しました：

  - 分散チャネルのバッファサイズを 32 MB (`+zdbbl 32768`) に増加し、Mnesia 集中的操作時の `busy_dist_port alarms` を防止。
  - スケジューラのビジーウェイトを無効化 (`+sbwt none +sbwtdcpu none +sbwtdio none`) し、OS から報告される CPU 使用率を低減。
  - スケジューラバインディングタイプを db に設定 (`+stbt db`) し、メッセージレイテンシを削減。

### バグ修正

#### デプロイメント

- [#15580](https://github.com/emqx/emqx/pull/15580) EMQX Enterprise Helm チャートに新しい変数 `emqxLicenseSecretRef` を追加しました。これにより Kubernetes Secret に含まれる EMQX ライセンスキーを指定でき、ライセンスが自動適用されます。

  これにより、ライセンスを EMQX に渡さない非機能の `emqxLicenseSecretName` 変数を置き換えます。

#### クラスタリング

- [#14778](https://github.com/emqx/emqx/pull/14778) ノードの `data/certs` または `data/authz` ディレクトリに壊れたシンボリックリンクがある場合に、ノードが稼働中クラスターに参加できない問題を修正しました。

#### セキュリティ

- [#15581](https://github.com/emqx/emqx/pull/15581) Erlang/OTP バージョンを 26.2.5.2 から 26.2.5.14 にアップグレードしました。これには EMQX に影響する TLS 関連の2つの修正が含まれます：

  - 証明書更新時の競合状態による TLS 接続のクラッシュを修正。
  - RSASSA-PSS パラメータで署名された RSA 証明書のサポートを追加。以前はこれらの証明書で TLS ハンドシェイクが `bad_certificate` / `invalid_signature` エラーで失敗していました。

#### データ統合

- [#15616](https://github.com/emqx/emqx/pull/15616) Kafka 接続は、デフォルトのプローブトピックに対して `topic_authorization_failed` エラーが返されても正常とみなすようにしました。

#### ルールエンジン

- [#15706](https://github.com/emqx/emqx/pull/15706) メッセージ変換とスキーマ検証で不整合を引き起こす可能性のあったインデックス問題を修正しました。アイテム削除時にトピックインデックスが破損し、無効化後もアイテムがアクティブのままになることがありました。

- [#15708](https://github.com/emqx/emqx/pull/15708) ノード再起動後に外部スキーマレジストリがリロードされない問題を修正しました。

#### オブザーバビリティ

- [#15639](https://github.com/emqx/emqx/pull/15639) サブスクリプション認証失敗時に `packets.subscribe.auth_error` メトリクスが増加しなかった問題を修正しました。

#### ゲートウェイ

- [#15679](https://github.com/emqx/emqx/pull/15679) ExProto、JT/T 808、GB/T 32960、OCPP ゲートウェイのグローバルチェーン名が誤っていた問題を修正しました。これらのゲートウェイのビルトイン認証データは以前 `unknown:global` にまとめられており、ゲートウェイ間で競合が発生していました。

- [#15699](https://github.com/emqx/emqx/pull/15699) ノード停止や再起動時にゲートウェイ（例：CoAP）のビルトイン認証データが誤って削除される問題を修正しました。

- [#15822](https://github.com/emqx/emqx/pull/15822) OCPP 接続が一定数のメッセージ送信後にクラッシュする問題を修正しました。

#### ExHook

- [#15683](https://github.com/emqx/emqx/pull/15683) ExHook の TLS オプションを修正し、gRPC クライアントが TLS ハンドシェイク時にサーバーホスト名を正しく検証できるようにしました。

## 5.8.7

*リリース日: 2025-07-02*

### 強化点

- [#15364](https://github.com/emqx/emqx/pull/15364) OpenTelemetry gRPC（HTTP/2 経由）連携でカスタム HTTP ヘッダーをサポートしました。これにより HTTP 認証を必要とするコレクターとの互換性が向上します。

### バグ修正

- [#15383](https://github.com/emqx/emqx/pull/15383) MQTT ブリッジのリソースリークの可能性を修正しました。ブリッジ起動失敗時にトピックインデックステーブルが正しくクリーンアップされていませんでした。これによりリソースリークを防止します。

- [#15331](https://github.com/emqx/emqx/pull/15331) InfluxDB アクションで、`WriteSyntax` の `timestamp` が空欄でルールにタイムスタンプフィールドがない場合にラインプロトコル変換が失敗する問題を修正しました。現在はシステムの現在ミリ秒値を使用し、ミリ秒精度を強制します。

- [#15274](https://github.com/emqx/emqx/pull/15274) Postgres、Matrix、TimescaleDB コネクターのレジリエンスを改善し、ヘルスチェック失敗時に完全な再接続をトリガーするようにしました。これにより接続が壊れた状態で操作がハングし、メモリ不足になる問題を防止します。

- [#15224](https://github.com/emqx/emqx/pull/15224) ダッシュボード経由で外部スキーマレジストリを更新した際にパスワードが `******` に上書きされる問題を修正しました。更新時にパスワードが正しく保持されます。

- [#14989](https://github.com/emqx/emqx/pull/14989) Kinesis コネクターとアクションの起動およびヘルスチェック時の AWS API 呼び出し数を大幅に削減しました。これにより大規模な接続プールや複数コネクター使用時に発生していた AWS Kinesis API レート制限（例：`ListStreams`、`DescribeStream`）超過によるヘルスチェック失敗を防止します。

- [#15299](https://github.com/emqx/emqx/pull/15299) OpenTelemetry メトリクスエクスポート時の `badarg` エラーを修正しました。

## 5.8.6

*リリース日: 2025-03-25*

EMQX 5.8.6 へのアップグレード前に破壊的変更と既知の問題を必ずご確認ください。

### 強化点

- [#14869](https://github.com/emqx/emqx/pull/14869) `$events/client_disconnected` イベントペイロードに `connected_at` タイムスタンプフィールドを追加しました。これにより切断されたクライアントの元の接続セッション時間を追跡でき、古い切断イベントが新しい接続状態を上書きするのを防止します。

  以前は不安定なネットワークでクライアントが頻繁に再接続すると、遅延した切断イベントがセッション追跡を誤らせることがありました。今回の更新でこのフィールドがイベントペイロードに含まれ、システムトピックと同様の動作となり正確なセッション状態管理が可能になります。

- [#14855](https://github.com/emqx/emqx/pull/14855) JT/T 808 ゲートウェイに新しい設定オプション `ignore_unsupported_frames` を追加しました。これによりゲートウェイが解析できないメッセージ送信時にデバイスが切断されるのを防ぎます。

- [#14858](https://github.com/emqx/emqx/pull/14858) EMQX は TDengine Cloud とデータ統合をサポートしました。TDengine Cloud は認証に追加のトークンパラメータを必要とし、TDengine コネクターでこれをサポートします。

### バグ修正

#### コア MQTT 機能

- [#14815](https://github.com/emqx/emqx/pull/14815) QoS 2 メッセージのパケットID解放を修正しました。以前はクライアントが最大保留 QoS 2 メッセージ数の PUBREL 送信に失敗し切断すると、設定された Max Awaiting PUBREL Timeout を超えてもパケットIDが解放されませんでした。

#### インストールとデプロイメント

- [#14797](https://github.com/emqx/emqx/pull/14797) macOS の OpenSSL 動的リンクによる起動問題を修正しました（バックポート #14624）。

  以前は macOS の EMQX ZIP パッケージが `quicer` アプリケーションでシステムインストールの OpenSSL に動的リンクしており、EMQX ビルド時に署名されていなかったため起動に失敗していました。現在は OpenSSL の動的リンクを無効化し、macOS に同梱の OTP と整合させ、macOS 13 以降での安定起動を保証します。

#### 認証

- [#14847](https://github.com/emqx/emqx/pull/14847) ワイルドカード HTTPS エンドポイントでの JWKS 認証失敗を修正しました。以前はワイルドカードホスト名を使う HTTPS エンドポイントからキーを取得できず認証に失敗していました。

- [#14786](https://github.com/emqx/emqx/pull/14786) 外部 JWKS エンドポイント使用時の JWT 認証設定更新で、一部設定が正しく反映されない問題を修正しました。

#### REST API

- [#14834](https://github.com/emqx/emqx/pull/14834) データバックアップファイルダウンロード時の `Content-Type` ヘッダーが誤って `application/json` になっていた問題を修正し、正しく `application/octet-stream` を返すようにしました。

- [#14863](https://github.com/emqx/emqx/pull/14863) `cluster/:node/invite_async` REST API がダウンノードをコーディネーターとして使用しようとする問題を修正しました。

#### ルールエンジン

- [#14824](https://github.com/emqx/emqx/pull/14824) SQL ルールテスターでアラームイベントの `details` キーを処理する際の HTTP 500 エラーを修正しました。`alarm_activated` または `alarm_deactivated` イベントのテスト時に、ネストされたマップキーの不適切な処理でエラーが発生していました。

#### データ統合

- [#14796](https://github.com/emqx/emqx/pull/14796) Pulsar プロデューサーのインフライト状態リークを修正しました。以前は Pulsar クライアントのインフライト状態がリークし、コネクターのインフライトカウンターがゼロに戻らない問題がありました。x86 での Pulsar と Kafka プロデューサーのパフォーマンスも改善しました。

  また、Pulsar アクションの `buffer.memory_overload_protection` パラメータを正しくサポートしました。以前はこの設定が無効で、メモリ使用量が制御不能になることがありました。

- [#14902](https://github.com/emqx/emqx/pull/14902) SQL Server アクションの接続失敗時エラー処理を改善し、`IMC0x` SQLSTATE エラーを回復可能とみなすようにしました。これにより外部 MSSQL サービスが一時的に利用不可でもメッセージ損失を防ぎ、メッセージを適切にキャッシュして再試行します。

  また接続ヘルスチェックを強化し、切断された接続を正しく検出してコネクターの再接続を試みるようにしました。これにより不安定なネットワーク環境での信頼性が向上します。

- [#14833](https://github.com/emqx/emqx/pull/14833) Kafka プロデューサーがパーティション数の少ないトピック再作成をスムーズに処理するようにしました。以前は失われたパーティションのプロデューサーが残り、リトライと大量のエラーログを生成していました。

#### オブザーバビリティ

- [#14800](https://github.com/emqx/emqx/pull/14800) `dropped_qos0_msg` の `warning` レベルログをスロットルしました。

- [#14793](https://github.com/emqx/emqx/pull/14793) MQTT 接続の `protocol_error` に関するトレースログを追加しました。

  以前はクライアントが無効または予期しない MQTT パケットを送信して `protocol_error` が発生しても、詳細が不足し原因特定が困難でした。

  例えば、すでに接続済みの状態で2回目の `CONNECT` パケットを送信した場合、`socket_force_closed` と `protocol_error` がログに出るのみで正確な原因が示されませんでした。

  今回の更新で、`socket_force_closed` の前に `unexpected_connect_packet` と `conn_state=connected` がログに出力され、プロトコル違反のデバッグが容易になります。

- [#14813](https://github.com/emqx/emqx/pull/14813) WebSocket クライアントに送信されるアウトゴーイングメッセージがエンドツーエンドトレーシングで追跡されなかった問題を修正しました。

- [#14880](https://github.com/emqx/emqx/pull/14880) SQL Server コネクターのヘルスチェック失敗時のログを改善し、`timeout errors` や `unexpected_SELECT_1_result` などの詳細な失敗理由を含め、トラブルシューティングを支援します。

#### プラグイン

- [#14802](https://github.com/emqx/emqx/pull/14802) 新しい CLI コマンドを追加しました：

  ```bash
   emqx ctl plugins allow NAME-VSN
  ```

  HTTP API やダッシュボード経由でプラグインをインストールする前に、このコマンドを実行してパッケージを明示的に許可する必要があります。これによりセキュリティが向上し、不正なインストールを防止します。

#### ゲートウェイ

- [#14756](https://github.com/emqx/emqx/pull/14756) 匿名認証が有効な場合、JT/T 808 ゲートウェイの登録応答にデフォルトの認証コード `anonymous` を含めるように改善しました。これにより、一部クライアントが空の認証コードを解析できない問題を回避します。

## 5.8.5

*リリース日: 2025-02-25*

EMQX 5.8.5 へのアップグレード前に破壊的変更と既知の問題を必ずご確認ください。

### 強化点

#### コア MQTT 機能

- [#14454](https://github.com/emqx/emqx/pull/14454) リテーナーに `max_publish_rate` オプションを追加しました。このオプションは各ノードで許容されるリテインドメッセージの最大パブリッシュレートを制御します。この制限を超えたメッセージは配信されますがリテインドとして保存されません。

  このオプションはリテインドメッセージストレージへの負荷を制限するのに有用です。

- [#14456](https://github.com/emqx/emqx/pull/14456) Linux 向けに EMQX リスナーを SYN フラッド攻撃から保護する簡易ファイアウォールスクリプト `bin/emqx_fw` を追加しました。

- [#14496](https://github.com/emqx/emqx/pull/14496) `POST /data/export` API の `root_keys` パラメータに対する追加バリデーションを実装し、不正なルートキーはエラーとなるようにしました。以前は無視されていました。

#### アクセス制御

- [#14494](https://github.com/emqx/emqx/pull/14494) MongoDB 認可を強化し、複雑なクエリをサポートしました。

  - セレクタフィルター設定でトップレベルの `$orderby` 演算子をサポートし、認可チェックでのクエリ結果のソートが可能になりました。
  - MongoDB ベースの認可でクエリ結果のページネーションと制御を改善するため、`skip` と `limit` オプションを追加しました。

- [#14570](https://github.com/emqx/emqx/pull/14570) HTTP 認証・認可設定で HTTP ヘッダーにプレースホルダーを使用可能にしました。

- [#14665](https://github.com/emqx/emqx/pull/14665) クライアント属性を ACL ルールの前提条件として使用可能にしました。これによりより細かいアクセス制御が可能です。

  例：

  クライアント属性 `"type"` が `"internal"` の場合、すべてのトピックに対してパブリッシュとサブスクライブを許可：

  `{allow, {client_attr, "type", "internal"}, all, ["#"]}.`

  クライアント属性 `"type"` が `"external-"` で始まる場合、すべてのメッセージパブリッシュを拒否：

  `{deny, {client_attr, "type", {re, "external-.*"}}, publish, ["#"]}.`

#### ルールエンジン

- [#14627](https://github.com/emqx/emqx/pull/14627) 新しいルールエンジンイベント `$events/sys/alarm_activated` と `$events/sys/alarm_deactivated` を追加しました。これらはシステムアラームの発動・解除時にトリガーされます。

#### データ統合

- [#14404](https://github.com/emqx/emqx/pull/14404) MQTT コネクターで静的 clientid 指定をサポートしました。

- [#14450](https://github.com/emqx/emqx/pull/14450) MQTT ソースで `no-local` フラグを設定可能にしました。これによりクライアントが自身でパブリッシュしたメッセージを受信しないようにできます。

- [#14507](https://github.com/emqx/emqx/pull/14507) 軽量な HTTP API `GET /actions_summary` と `GET /sources_summary` を追加しました。これらは既存の `GET /actions` と `GET /sources` と似ていますが、エンティティの完全な設定を返さず、より高速かつリソース効率が良い概要情報を提供します。

- [#14524](https://github.com/emqx/emqx/pull/14524) Couchbase コネクターのヘルスチェック失敗時により詳細なエラーメッセージを返すようにしました。

- [#14572](https://github.com/emqx/emqx/pull/14572) Kafka、Azure Event Hub、Confluent プロデューサーの `parameters.buffer.memory_overload_protection` のデフォルトを `true` に変更しました。

  これにより、接続先 Kafka サービスが長時間ダウンした場合のメモリ過負荷と OOM エラーのリスクを軽減します。

- [#14626](https://github.com/emqx/emqx/pull/14626) Kafka と Pulsar アクションのパーティションごとのバッファサイズのデフォルトを 256 MB に変更しました。

#### オブザーバビリティ

- [#14437](https://github.com/emqx/emqx/pull/14437) Prometheus 出力に新しいゲージ `emqx_vm_mnesia_tm_mailbox_size` と `emqx_vm_broker_pool_max_mailbox_size` を追加しました。これらはシステム過負荷を示す内部 EMQX プロセスのメールボックスサイズを追跡し、高水準を超えた場合にアラームを発生させます。

- [#14645](https://github.com/emqx/emqx/pull/14645) 証明書失効リスト（CRL）を初回取得時にキャッシュおよび自動更新前にデバッグしやすいよう、成功と失敗をそれぞれ `debug` と `warning` レベルでログ出力するようにしました。

- [#14656](https://github.com/emqx/emqx/pull/14656) Prometheus プッシュ機能を強化し、より多くのメトリクスをサポートし、クラスター名をジョブラベルの変数名として使用可能にしました。

- [#14479](https://github.com/emqx/emqx/pull/14479) OpenTelemetry 統合のエンドツーエンドトレーシングで認証・認可バックエンドの詳細なトレース情報を追加しました。

- [#14644](https://github.com/emqx/emqx/pull/14644) OpenTelemetry 統合のエンドツーエンドトレーシングでクライアント提供の traceparent をサポートしました。

- [#14657](https://github.com/emqx/emqx/pull/14657) エンドツーエンドトレーシングのホワイトリストエントリを `broker.publish` スパン（メッセージ配信スパン）にも適用するようにしました。

  以前はサブスクライバーがメッセージを受信するトレースには、パブリッシャーやトピックをホワイトリストに追加する必要があり、他のサブスクライバーへの配信もトレースされていました。

  今回の更新でサブスクライバーのクライアントIDをホワイトリストに追加するだけで、特定サブスクライバーへのメッセージ配信がトレースされるようになりました。

- [#14589](https://github.com/emqx/emqx/pull/14589) および [#14689](https://github.com/emqx/emqx/pull/14689) メッセージ変換とメッセージ検証のすべてのログメッセージタイプをスロットルしました。

#### MQTT over QUIC

- [#14583](https://github.com/emqx/emqx/pull/14583) QUIC リスナーで TLS シークレットを `SSLKEYLOGFILE` 環境変数にダンプ可能にし、Wireshark などのツールでライブまたはキャプチャした QUIC トラフィックの復号を可能にしました。これにより QUIC トラフィック内の MQTT パケットを解析できます。

  設定例：
  `EMQX_LISTENERS__QUIC__DEFAULT__SSLKEYLOGFILE=/tmp/EMQX_SSLKEYLOGFILE`

  ※トラブルシューティング目的の隠し設定です。

- [#14597](https://github.com/emqx/emqx/pull/14597) 接続終了時の非同期ストリーム読み取り中断を実装しました。

  セッションが「テイクオーバー」「破棄」「キック」された際、従来は優雅なストリームシャットダウンを行い、応答しない旧クライアントで最大3秒のブロック遅延が発生していました。

  優雅なシャットダウンは MQTT.DISCONNECT パケットをピアに届けてからトランスポートを閉じる協調シグナリングに依存しますが、ピアが応答しない場合に遅延が生じていました。

  今回の改善で、終了時にストリームを半閉状態にし、読み取り（recv）操作を中断しつつ書き込み（send）は維持します。これにより MQTT.DISCONNECT パケットは正しく届きつつ、不要な遅延が削減されます。

  **メリット**：

  - ピアが到達不能または応答なしの場合のブロック時間を短縮。
  - 終了処理の通知を維持し、接続終了動作を改善。
  - セッションテイクオーバーやクリーンスタート（例：破棄）時のレイテンシを削減。

### バグ修正

#### コア MQTT 機能

- [#14405](https://github.com/emqx/emqx/pull/14405) `mqtt.max_packet_size` の設定で `256MB` を `268435455` バイトに変換しました。

  EMQX は以前、プロトコル仕様で許容される最大値より1バイト多い `256MB` の設定を許可していました。後方互換性のため設定は許可し続けますが、内部的に `268435455` に静かに変換します。

- [#14508](https://github.com/emqx/emqx/pull/14508) 大量のクライアントが再接続する際の EMQX パフォーマンスを改善しました。

- [#14608](https://github.com/emqx/emqx/pull/14608) MQTTセッションのメッセージキューにおいて、先入れ先出し（FIFO）セマンティクスを強制しました。MQTTセッションのメッセージキューは容量に達した際に厳密にFIFOの順序を守るようになり、キューが満杯の場合は最も古いメッセージから順に削除されます。

- [#14609](https://github.com/emqx/emqx/pull/14609) オーバーロード保護のための高メモリ閾値を `sysmon.os.sysmem_high_watermark` を使用するよう修正しました。高メモリ閾値は起動時や `sysmon.os.sysmem_high_watermark` が変更された際に適切に更新されるようになり、メモリのオーバーロード保護閾値が動的にシステムメモリ設定の変更を反映するようになりました。

- [#14654](https://github.com/emqx/emqx/pull/14654) 最大セッション数に達していても、前回のセッションがアクティブ（期限切れやクリーンアップされていない）であればクライアントは正常に再接続できるようになりました。

- [#14588](https://github.com/emqx/emqx/pull/14588) コンテナ環境でのメモリ使用量報告を改善しました。Amazon Elastic Kubernetes Service（AWS EKS）などのコンテナ環境では、ホストカーネルのバージョン、cgroupのバージョン、コンテナ管理サービスのcgroupfsのマウント方法などによりメモリ使用量の計測精度が影響を受けます。このアップデートにより、AWS EKSでEMQXが動作する際のメモリ使用量報告の精度が向上し、コンテナ環境特有のズレを解消しました。

#### ライセンス

- [#14568](https://github.com/emqx/emqx/pull/14568) 切断済みセッションもライセンス制限に含めるよう強化しました。従来は接続中のセッション数のみをカウントしていましたが、セッション保持が有効な接続済みおよび切断済みセッションの両方がライセンス制限の対象となります。ライセンス制限に達した場合、新規のオフライン保持セッションは拒否され、リソース管理とライセンス遵守が強化されます。

#### 認証

- [#14585](https://github.com/emqx/emqx/pull/14585) パスワードハッシュの比較が大文字小文字を区別していた問題を修正しました。特に外部システムと連携する際に、異なる大文字小文字の扱いにより認証失敗が発生することがありましたが、現在は大文字小文字を区別しない比較を行い、互換性と信頼性が向上しました。

#### ゲートウェイ

- [#14484](https://github.com/emqx/emqx/pull/14484) Exprotoゲートウェイでサーバーエンドポイントにホスト名を使用できない問題を修正しました。

- [#14489](https://github.com/emqx/emqx/pull/14489) クラスター内のノードでゲートウェイが有効化されていない場合に `api/v5/gateways` エンドポイントにアクセスすると500エラーになる問題を修正しました。現在は適切なレスポンスを返し、APIの安定性が向上しています。

- [#14501](https://github.com/emqx/emqx/pull/14501) ゲートウェイクライアントのクエリHTTP APIが常にキープアライブ値を `0` と返していた問題を修正しました。HTTP APIは正しいキープアライブ値を返し、ゲートウェイは設定されたアイドルタイムアウトを遵守し、クライアントのハートビート設定を正しく反映します。

- [#14503](https://github.com/emqx/emqx/pull/14503) ゲートウェイにリスナーが存在しない場合、404エラーではなく空のリストを返すようにしました。以前はLwM2MなどのゲートウェイのリスナーページにAPI経由でアクセスすると、リスナー未設定時に404エラーが返されていましたが、この修正によりリスナーが存在しない場合は空リストを返します。

- [#14511](https://github.com/emqx/emqx/pull/14511) クライアント認証失敗時にStompゲートウェイが不要なログを出力していた問題を解消しました。

- [#14653](https://github.com/emqx/emqx/pull/14653) Stompゲートウェイのキープアライブ動作を修正しました。従来、ハートビートパケットがチェックタイマーの直後に届くと接続が維持されないことがありましたが、今回の修正でわずかな遅延を許容し、接続が安定して維持されるようになりました。平均的に接続切断はハートビート間隔の約1.5倍のタイミングで行われ、より信頼性の高いキープアライブ機能を提供します。

#### ルールエンジン

- [#14622](https://github.com/emqx/emqx/pull/14622) 32件を超える変換やバリデーションがトピックにマッチした場合に、メッセージ変換とスキーマ検証の実行順序が任意になっていた問題を修正しました。

#### データ統合

- [#14518](https://github.com/emqx/emqx/pull/14518) コネクターの起動をCLIやHTTP API経由の設定読み込み時に非同期化しました。以前はコネクターの起動がハングすると設定インポート全体がタイムアウトする可能性がありました。また、ノードの（再）起動時にもコネクターを非同期で起動するようにし、起動時間を短縮しています。さらに、設定インポート時に対応するコネクターより先にソースが追加される可能性があった問題も修正し、初期化順序の整合性を確保しました。

- [#14545](https://github.com/emqx/emqx/pull/14545) RabbitMQが応答しなくなった際にRabbitMQアクションを削除できない問題を修正しました。

- [#14550](https://github.com/emqx/emqx/pull/14550) MQTTコネクターの接続プール内のMQTTクライアントが一部切断された場合に自動再接続に失敗する問題を修正しました。切断されたクライアントは自動的に再接続されるようになり、接続の信頼性が向上しました。

- [#14555](https://github.com/emqx/emqx/pull/14555) MQTTソースで共有トピックがソース削除や更新時に正しくサブスクライブ解除されない問題を修正しました。

- [#14650](https://github.com/emqx/emqx/pull/14650) RedisクラスタモードでRedisマスター・スレーブのフェイルオーバー後に `no_connection` エラーから復旧できない問題を修正するため、`eredis_cluster` ライブラリをバージョン `0.8.8` に更新しました。

- [#14671](https://github.com/emqx/emqx/pull/14671) MQTTアクションで、MQTTコネクターの接続が閉じられた際にまれに発生するレースコンディションによりメッセージ送信や再試行に失敗する問題を修正しました。TCP接続の切断（`tcp_closed`）やクライアント切断は回復可能なエラーとして扱われるようになりました。

- [#14695](https://github.com/emqx/emqx/pull/14695) コネクターの更新時にバリデーションエラーが発生した場合のHTTP APIのエラーメッセージを改善しました。

- [#14697](https://github.com/emqx/emqx/pull/14697) 同じ名前で同じコネクターを使用するソースとアクションが存在し、両者にルール依存関係がある場合に、アクションまたはソースの削除ができない問題を修正しました。

- [#14427](https://github.com/emqx/emqx/pull/14427) GCP PubSub Producerコネクターのヘルスチェック失敗時により詳細なエラーメッセージを提供するようにしました。

- [#14451](https://github.com/emqx/emqx/pull/14451) PostgreSQLアクションのタイムスタンプ列に無効な入力があった場合に大規模なクラッシュレポートが発生していた問題を修正し、エラーを適切に処理して簡潔かつ分かりやすいログを出力するようにしました。

- [#14552](https://github.com/emqx/emqx/pull/14552) Kafkaサービス停止時にバッファオーバーフローが発生するとKafkaプロデューサーで `unexpected_id` クラッシュが起きる問題を修正しました。このバグはEMQX Enterprise 5.8.1で導入されていました。

- [#14560](https://github.com/emqx/emqx/pull/14560) Oracleアクションで複雑なSQLテンプレートが原因でヘルスチェックに失敗する問題を修正しました。

- [#14563](https://github.com/emqx/emqx/pull/14563) KafkaおよびPulsarプロデューサーでメッセージがバッファオーバーフローやリクエスト期限切れによりドロップされた場合に、対応するルールの「失敗」カウンターが正しく増加しない問題を修正しました。これによりルールページの統計指標が正確に反映されるようになりました。

- [#14567](https://github.com/emqx/emqx/pull/14567) S3コネクターを無効化または削除した後にS3 HTTPプールが停止しない問題を修正しました。

- [#14631](https://github.com/emqx/emqx/pull/14631) Kafka、Azure Event Hub、Confluentプロデューサーアクションのメモリオーバーロード保護を強化しました。高メモリウォーターマークに達した際にバッファ内のデータをより積極的に破棄し、メモリ不足状態になるリスクを低減します。

- [#14705](https://github.com/emqx/emqx/pull/14705) Kafkaコネクターの接続性チェックを改善し、認証を正しく処理するようにしました。従来、認証が必要なKafkaで認証情報やヘルスチェック用トピックが設定されていない場合、接続性テストが誤って成功し、アクション作成に失敗する可能性がありました。この修正ではダミーヘルスチェックトピック `emqx-connector-connectivity-probe` を導入し、Kafkaが有効なメタデータまたは `unknown_topic_or_partition` 応答を返した場合のみコネクターを正常と判断します。

#### クラスター

- [#14536](https://github.com/emqx/emqx/pull/14536) クラスター管理操作におけるまれなレースコンディションを修正しました。修正前はこのレースコンディションにより一部のクラスター管理操作がハングし、ノード再起動までクラスター変更が不可能になる問題がありました。`mria:join/1` 操作を保護するグローバルロックを厳格化し、同時参加の干渉を防止しました。

- [#14548](https://github.com/emqx/emqx/pull/14548) ノードがダウン中に新しいノードがクラスターに参加すると再起動時に `** FATAL ** Failed to merge schema: {aborted,function_clause}` エラーでクラッシュする問題を修正しました。これによりノードは再参加なしにスムーズに再起動できるようになりました。

- [#14662](https://github.com/emqx/emqx/pull/14662) すべてのコアノードの内部データベースが消去されたクラスターに再参加した実行中のレプリカントノードが、一部のRPC呼び出し操作に参加できない問題を修正しました。

#### 管理

- [#14543](https://github.com/emqx/emqx/pull/14543) WS、WSS、ゲートウェイリスナー経由で接続されたクライアントに対して特定のExHooksがクラッシュする内部互換性問題を修正しました。

#### 可観測性

- [#14544](https://github.com/emqx/emqx/pull/14544) TCPまたはTLSリスナーを無効化するとPrometheusのメトリクス収集プロセスがクラッシュする問題を修正しました。

- [#14466](https://github.com/emqx/emqx/pull/14466) トレースイベントのスイッチがトレースサンプリング比率を `100%` に設定しても反映されない問題を修正しました。

- [#14666](https://github.com/emqx/emqx/pull/14666) 設定項目 `opentelemetry.traces.max_queue_size` をREST APIおよびダッシュボードから設定可能にしました。従来は設定ファイルまたはOS環境変数からのみ設定可能でした。

## 5.8.4

*リリース日: 2024-12-26*

EMQX 5.8.4へアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化

#### コアMQTT機能

- [#13739](https://github.com/emqx/emqx/pull/13739) クラスター全体のモニター（統計）データをクリアする機能を追加しました。`api/v5/monitor` エンドポイントに対して `DELETE` リクエストを送信することで、収集されたすべてのモニタリングメトリクスをクリアできます。

- [#14247](https://github.com/emqx/emqx/pull/14247) クライアントメタデータに `tns` 属性が存在する場合、その属性をログに記録するようにしました。ただし、クライアントIDがすでに `tns` の値でプレフィックスされている場合は重複を避けるためログに含めません。

- [#14353](https://github.com/emqx/emqx/pull/14353) セッションのリバランスおよびエバキュエーション処理の堅牢性を向上しました。以前は特定のクラスタリングエラー時にセッションエバキュエーション処理がデッドループに陥ることがありました。

#### ルールエンジン

- [#14369](https://github.com/emqx/emqx/pull/14369) ルールエンジンにサイズ関連の関数を2つ追加しました：
  - `is_empty` : マップまたは配列が空の場合に `true` を返します。
  - `map_size` : マップのサイズを返します。

#### データ統合

- [#14110](https://github.com/emqx/emqx/pull/14110) Pulsarドライバーでメトリクス報告をサポートし、可観測性を向上しました。報告されるメトリクスは以下の通りです：
  - キューイング中のメッセージ数
  - 処理中のメッセージ数
  - ドロップされたメッセージ数

- [#14410](https://github.com/emqx/emqx/pull/14410) EMQXは[Aliyun Tablestore](https://cn.aliyun.com/product/ots)とのデータ統合をサポートしました。

- [#14370](https://github.com/emqx/emqx/pull/14370) IoTDBデータ統合の実装をリファクタリングし、バッチ処理性能を向上しました。

#### 設定ファイル

- [#14269](https://github.com/emqx/emqx/pull/14269) 新しい設定ファイル `etc/base.hocon` を追加しました。本リリースでは設定管理と明確化を目的として `etc/base.hocon` を導入しました。

  従来は手動設定は `emqx.conf` のみでしたが、設定の上書き階層の最上位にあったため混乱を招いていました。`emqx.conf` で設定された可変（読み取り専用でない）設定はUI、API、CLIから変更可能で即時反映されますが、ノード再起動後には永続化されず一貫性がありませんでした。

  これを解決するため、`etc/base.hocon` を基盤となる設定レイヤーとして追加しました。設定の優先順位は上から順に以下の通りです：

  1. 環境変数
  2. `etc/emqx.conf`
  3. `data/configs/cluster.hocon`
  4. `etc/base.hocon`

  `etc/base.hocon` は基底レイヤーとして機能し、ノード起動後も設定変更は可能ですが、一貫した動作と適切な設定上書きを保証します。

#### 可観測性

- [#14360](https://github.com/emqx/emqx/pull/14360) リスナーのシャットダウン理由ごとのカウントをPrometheusメトリクスの `emqx_client_disconnected_reason` カウンターに追加しました。例：

  ```
  emqx_client_disconnected_reason{node="emqx@127.0.0.1",reason="takenover"} 1
  emqx_client_disconnected_reason{node="emqx@127.0.0.1",reason="kicked"} 1
  ```

  現時点ではTCPおよびTLSリスナーのみ対応しています。

### バグ修正

#### コアMQTT機能

- [#14248](https://github.com/emqx/emqx/pull/14248) クラスター内ノード間の断続的な接続問題を修正し、クラスター全体のルーティングテーブル状態の部分的な喪失を防止しました。これによりクラスターの整合性と信頼性が向上します。

- [#14272](https://github.com/emqx/emqx/pull/14272) CLI経由で読み込んだ `auto_subscribe` 設定が成功メッセージを表示するものの反映されない問題を修正しました。

- [#14424](https://github.com/emqx/emqx/pull/14424) 排他的サブスクリプションに関連するメンバーシップメッセージが誤って `unexpected_info` 警告としてログに記録されていた問題を修正しました。

#### REST API

- [#14317](https://github.com/emqx/emqx/pull/14317) ページネーション計算時にHTTP APIが空のページを返す問題を修正しました。

#### データ統合

- [#14318](https://github.com/emqx/emqx/pull/14318) HTTPコネクターの状態初期化に関する問題を修正しました。HTTPアクションがトラフィックを処理中にコネクターが再起動されると `function_clause` エラーでクラッシュする問題を解決しました。以前は以下のようなログが出力されていました：

  ```
  20:42:36.850 [error] msg: "resource_exception", info: #{error => {error, function_clause}, id => <<"action:http:a:connector:http:a">>, name => call_query, ...
  ```

- [#14319](https://github.com/emqx/emqx/pull/14319) リソース管理の内部状態機械をリファクタリングし、複数のレースコンディションバグを解消しました。例として、HTTPアクションがトラフィック処理中にヘルスチェックが不安定な場合に以下のようなエラーが発生していました：

  ```
  2024-11-29T14:58:17.994119+00:00 [error] msg: action_not_found, connector: <<"connector:http:a">>, action_id: <<"action:http:a:connector:http:a">
  ```

- [#14362](https://github.com/emqx/emqx/pull/14362) リソースマネージャの状態機械をリファクタリングし、状態不整合を引き起こすレースコンディションを防止しました。

- [#14429](https://github.com/emqx/emqx/pull/14429) 基盤となるコネクターが無効化された場合のルールアクションメトリクス処理を修正しました。以前は失敗カウンターが `unknown` と `out_of_service` の両方で二重に増加していましたが、修正後は `out_of_service` のみが増加し、メトリクスの正確性が向上しました。

- [#14291](https://github.com/emqx/emqx/pull/14291) Pulsarプロデューサードライバーをアップグレードし、Pulsarのトピック検索時に `Redirect` タイプの `LookupType` 応答を正しく処理するようにしました。修正前はプロデューサー起動時に誤って返されたブローカーに接続しようとしてメッセージのパブリッシュに失敗していました。例：

  ```
  2024-11-25T20:40:54.140659+00:00 [error] [pulsar-producer][persistent://public/default/p3-partition-0] Response error:'ServiceNotReady', msg:"Namespace bundle for topic (persistent://public/default/p3-partition-0) not served by this instance. Please redo the lookup. Request is denied: namespace=public/default"
  ```

- [#14345](https://github.com/emqx/emqx/pull/14345) 既存かつ有効なKafkaコンシューマソースがある状態でノードを起動または再起動するとクラッシュログが発生する問題を修正しました。これはKafkaコンシューマスーパーバイザーの起動失敗が原因で、現在は適切に処理されます。ログに以下のような警告が表示されなくなります：

  ```
  2024-12-03T17:11:31.861584+00:00 [warning] tag: CONNECTOR/KAFKA_CONSUMER, msg: add_channel_failed, reason: #{reason => {noproc,{gen_server,call,[emqx_bridge_sup,{start_child,#{id => emqx_bridge_kafka_consumer_sup,restart => permanent,shutdown => infinity,start => {emqx_bridge_kafka_consumer_sup,start_link,[]},type => supervisor,modules => [emqx_bridge_kafka_consumer_sup]}},infinity]}},stacktrace => [{gen_server,call,3,[{file,"gen_server.erl"},{line,419}]},{emqx_bridge_kafka_impl_consumer,ensure_consumer_supervisor_started,0,[{file,"src/emqx_bridge_kafka_impl_consumer.erl"},{line,395}]},{emqx_bridge_kafka_impl_consumer,start_consumer,5,[{file,"src/emqx_bridge_kafka_impl_consumer.erl"},{line,427}]},{emqx_bridge_kafka_impl_consumer,on_add_channel,4,[{file,"src/emqx_bridge_kafka_impl_consumer.erl"},{line,254}]},{emqx_resource,call_add_channel,5,[{file,"src/emqx_resource.erl"},{line,565}]},{emqx_resource_manager,add_channels_in_list,2,[{file,"src/emqx_resource_manager.erl"},{line,872}]},{emqx_resource_manager,channels_health_check,2,[{file,"src/emqx_resource_manager.erl"},{line,1304}]},{emqx_resource_manager,continue_resource_health_check_not_connected,2,[{file,"src/emqx_resource_manager.erl"},{line,1235}]},{gen_statem,loop_state_callback,11,[{file,"gen_statem.erl"},{line,1397}]},{proc_lib,init_p_do_apply,3,[{file,"proc_lib.erl"},{line,241}]}],exception => exit}, resource_id: <<"connector:kafka_consumer:a">>, channel_id: <<"source:kafka_consumer:b:connector:kafka_consumer:a">>
  ```

- [#14362](https://github.com/emqx/emqx/pull/14362) MySQLドライバーを更新し、クラッシュの修正とエラーからの復旧を改善しました。修正前は以下のようなログが出力され、復旧に失敗することがありました：

  ```
  crasher: initial call: mysql_conn:init/1, pid: <0.8940.0>, registered_name: [], exit: {timeout,[{gen_server,init_it,6,[{file,\"gen_server.erl\"},{line,961}]},{proc_lib,init_p_do_apply,3,[{file,\"proc_lib.erl\"},{line,241}]}]} Supervisor: {<0.8938.0>,ecpool_worker_sup}. Context: start_error. Reason: timeout. Offender: id={worker,1},pid=undefined. Generic server <0.23934.0> terminating. Reason: {{case_clause,{error,closed}},[{mysql_protocol,fetch_response,7,[{file,\"mysql_protocol.erl\"},{line,569}]},{mysql_conn,query,4,[{file,\"mysql_conn.erl\"},{line,648}]},{mysql_conn,handle_call,3,[{file,\"mysql_conn.erl\"},{line,316}]},{gen_server,try_handle_call,4,[{file,\"gen_server.erl\"},{line,1131}]},{gen_server,handle_msg,6,[{file,\"gen_server.erl\"},{line,1160}]},{proc_lib,init_p_do_apply,3,[{file,\"proc_lib.erl\"},{line,241}]}]} Supervisor: {<0.23913.0>,ecpool_worker_sup}. Context: shutdown. Reason: reached_max_restart_intensity. Offender: id={worker,8}
  ```

- [#14375](https://github.com/emqx/emqx/pull/14375) Kafkaコンシューマソースのドライラン結果に詳細なエラー情報を追加し、Kafkaブローカーの問題診断を支援します。

#### コマンドラインインターフェース

- [#14357](https://github.com/emqx/emqx/pull/14357) `bin/emqx help` コマンドの問題を修正し、正しい使用方法情報を表示するようにしました。

#### 設定ファイル

- [#14371](https://github.com/emqx/emqx/pull/14371) クライアントIDオーバーライド式で `undefined` や `null` が文字列 `"undefined"` や `"null"` として表示されていた問題を修正し、これらを空文字列として正しく表示するようにしました。

- [#14376](https://github.com/emqx/emqx/pull/14376) 存在しないログファイルディレクトリを指定した場合に、デフォルトのログディレクトリ `"${EMQX_LOG_DIR}"` にフォールバックするよう設定インポートを強化しました。

#### 可観測性

- [#14267](https://github.com/emqx/emqx/pull/14267) シークレット文字列がファイルパス（例：`file:///path/to/the/secret`）の場合にログやHTTPレスポンスでマスクしないようにログ出力動作を変更しました。

- 永続ライセンスの `emqx_license_expiry_at` Prometheus値取得時に発生する `function_clause` エラーを解決しました。

#### ゲートウェイ

- [#14445](https://github.com/emqx/emqx/pull/14445) JT/T 808クライアントで無効な下流制御メッセージを受信すると接続処理がクラッシュする問題を修正しました。

## 5.8.3

*リリース日: 2024-12-05*

EMQX 5.8.3へアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化

#### コアMQTT機能

- [#14219](https://github.com/emqx/emqx/pull/14219) 接続レートリミッターを強化し、システムのレジリエンスを向上しました。

  - **高接続レート時のシステム安定性と応答性の改善**：従来は接続レート制限を超えるとリスナーのアクセプターが新規接続を無視し、大量のクライアントが短時間に接続・再接続すると回復不能な状態になる可能性がありました。現在はリスナーは保留中の接続を受け入れますが、レート制限に達した場合は即座に接続を閉じます。これによりリソース負荷が軽減され、ピーク負荷時のシステムレジリエンスが向上します。

  - **新しいリスナーオプション `nolinger` を導入**：`true` に設定すると、ソケットクローズ時に即座にTCP-RSTを送信し、SYNフラッド攻撃の緩和や接続処理効率の向上に寄与します。

  - **MQTTリスナーの `max_connection` 設定がシステム制限で上限設定されるように**：OSの `ulimit` や `node.process_limit` によるシステム制限を超える値（`infinity` や大きな値）が設定された場合、自動的にシステム最大値に調整されます。

  - **SSLリスナーの `ssl_options` を変更前に検証**：従来は無効なSSLオプション（サポートされないTLSバージョンなど）を受け入れてしまい、リスナー再設定後にクライアント接続失敗が発生していました。今回の更新により：
    - 無効なSSLオプション設定があるとノード起動に失敗します。
    - ダッシュボードや設定API経由で無効なSSLオプションを適用しようとすると `400` ステータスコードで拒否されます。

#### 認証・認可

- [#14147](https://github.com/emqx/emqx/pull/14147) LDAPの拡張マッチフィルターで `memberOf` 構文をサポートしました。例：`(&(objectClass=class)(memberOf:1.2.840.113556.1.4.1941:=CN=GroupName,OU=emqx,DC=WL,DC=com))`

#### データ統合

- [#14166](https://github.com/emqx/emqx/pull/14166) RabbitMQプロデューサーで `exchange` と `routing_key` をテンプレート値として設定可能にしました。これによりメッセージペイロードに基づく動的ルーティングが可能です。例：ペイロードのフィールド `akey` に基づき `routing_key` を `${payload.akey}` と設定。

  ※バッチモードではバッチ内のすべてのメッセージで `exchange` と `routing_key` のテンプレート値は一定である必要があります。ルーティングの一貫性を保つためです。

- [#14176](https://github.com/emqx/emqx/pull/14176) ルールエンジンのRabbitMQソースアクションで `queue`、`exchange`、`routing_key` のメタデータを追加公開しました。これによりルール内でこれらのフィールドを直接利用可能です。

  例：

  ```sql
  select *,
     queue as payload.queue, exchange as payload.exchange, routing_key as payload.routing_key
  from
     "$bridges/rabbitmq:test"
  ```

- [#14218](https://github.com/emqx/emqx/pull/14218) S3互換ストレージプロバイダー向けにvhostスタイルのバケットアクセスとリダイレクト処理を改善しました。これらはS3ブリッジおよびファイル転送バックエンド設定で利用可能です。

#### 設定

- [#14195](https://github.com/emqx/emqx/pull/14195) クライアントIDオーバーライドをサポートしました。

  EMQXは `mqtt.clientid_override={Expression}` 設定でカスタムクライアントIDオーバーライドを可能にし、より動的なクライアントID管理を実現します。これに伴い、`use_userid_as_clientid` と `peer_cert_as_clientid` オプションは非推奨となりましたが、バージョン6.0までは互換性のため残ります。

#### MQTT over QUIC

- [#14283](https://github.com/emqx/emqx/pull/14283) QUICトランスポートを改善し、`quicer` をバージョン0.1.9にアップグレードしました。
  - 異常シナリオでのリモートストリームリソースの早期解放。
  - トラブルシューティング用APIを追加。詳細は https://github.com/emqx/quic/compare/0.1.6...0.1.9 を参照してください。

### バグ修正

#### コアMQTT機能

- [#14201](https://github.com/emqx/emqx/pull/14201) WebSocket接続がレートリミットに達した際に `check_gc` 警告が表示される問題を防止しました。

- [#14215](https://github.com/emqx/emqx/pull/14215) リテイナーが無効化されている場合にRESTやCLIから呼び出すと例外が発生する問題を修正しました。

- [#14223](https://github.com/emqx/emqx/pull/14223) WebSocketのクローズ理由がアトムとして返されるようにし、クラッシュを防止しました。

- [#14260](https://github.com/emqx/emqx/pull/14260) CONNECTパケットがアイドルタイムアウト（デフォルト15秒）前に完全に受信されなかった場合に接続処理がクラッシュするまれなレースコンディションを解決しました。

- [#14268](https://github.com/emqx/emqx/pull/14268) 同様に、CONNECTパケットが完全に受信される前にアイドルタイムアウトが発生した際のWebSocket接続処理のクラッシュを修正しました。

- [#14266](https://github.com/emqx/emqx/pull/14266) `emqtt` をバージョン1.13.0から1.13.5にアップデートしました。詳細は [emqtt changelog](https://github.com/emqx/emqtt/blob/1.13.5/changelog.md) を参照してください。

#### 耐久セッション

- [#14160](https://github.com/emqx/emqx/pull/14160) MQTT仕様に準拠し、耐久セッションのサブスクリプションにおける `$` で始まるトピックのマッチングルールを正しく適用するようにしました。

- [#14229](https://github.com/emqx/emqx/pull/14229) Raft/RocksDBバックエンドの耐久ストレージ実装で複数の問題を修正し、耐久共有サブスクリプションの内部データベースの正確性とレプリカ収束を改善しました。

- [#14298](https://github.com/emqx/emqx/pull/14298) DS Raft/RocksDBバックエンドで一時的なリモートシャード障害時のフォールトトレランスを改善し、シャードの更新ポーリング時に発生していた耐久セッションのクラッシュを防止しました。

#### REST API

- [#14117](https://github.com/emqx/emqx/pull/14117) REST APIドキュメントで `Users` エンドポイントが誤って `Basic` 認証対応と記載されていた問題を修正しました。

#### 認証

- [#14314](https://github.com/emqx/emqx/pull/14314) `scram:http` 認証が機能していなかった問題を修正しました。

- [#14305](https://github.com/emqx/emqx/pull/14305) NISTセキュアハッシュ標準に準拠しないハッシュアルゴリズム `MD4`、`MD5`、`RIPEMD-160` の認証サポートを削除しました。

#### ルールエンジン

- [#14217](https://github.com/emqx/emqx/pull/14217) スキーマレジストリエンドポイントの例示設定に誤りがあった問題を修正しました。

#### データ統合

- [#14172](https://github.com/emqx/emqx/pull/14172) HTTP APIでコネクターをテストする際、HTTPリクエストがタイムアウトするとリソースが残存する可能性があるレースコンディションを解消しました。

- [#14178](https://github.com/emqx/emqx/pull/14178) クラスター内の異なるノードで同時にルールを削除すると設定同期が特定ノードで停止する問題を修正しました。

- [#14226](https://github.com/emqx/emqx/pull/14226) 高負荷時にノードがリソースメトリクス（アクション/ソースなど）を見失い、再起動なしに復旧できなくなる問題を緩和しました。リソース再起動やメトリクスリセット時に失われたメトリクスを再作成するようにし、また「ホットパス」メトリクスの失敗に関する警告ログを抑制してログの過剰出力を防止します。

- [#14265](https://github.com/emqx/emqx/pull/14265) MQTTソースアクションが正常にサブスクライブできなかった場合にコネクター停止時に `badkey` エラーが発生する問題を修正しました。

- [#14296](https://github.com/emqx/emqx/pull/14296) 遅延起動する `ecpool_worker` により `ecpool_sup` がブロックされる問題を防止しました。

- [#14126](https://github.com/emqx/emqx/pull/14126) Oracle統合のプリペアドステートメントに関する問題を修正しました。無効なプリペアドステートメント（存在しないテーブル列を参照するなど）が古いバージョンのステートメントを適用する原因となっていました。

- [#14181](https://github.com/emqx/emqx/pull/14181) KafkaおよびPulsarプロデューサーで破損したCOMMITファイルに対する耐性を向上しました。ディスクモードバッファのCOMMITファイルが破損していても無視し、一部のメッセージが再送される可能性はありますがクラッシュしなくなります。

#### 設定

- [#14180](https://github.com/emqx/emqx/pull/14180) variform式で変数が `undefined` または `null` にバインドされた場合に `'undefined'` と返していた問題を修正し、空文字列を返すようにしました。

- [#14289](https://github.com/emqx/emqx/pull/14289) 異なる環境から設定をインポートする際のログファイルパス問題を修正しました。Docker環境では `EMQX_LOG_DIR` が `/opt/emqx/log` に設定され、RPM/DEBパッケージでは `/var/log/emqx/` に設定されます。以前はエクスポート時に環境変数展開されていたため、新環境に存在しないディレクトリを指定するとクラッシュしていました。修正後はエクスポート時に環境変数展開を行わず、古いバージョンの絶対パスは新環境に存在しない場合に環境変数に戻されます。

- [#14313](https://github.com/emqx/emqx/pull/14313) レプリカントノードでREST APIのブートストラップAPIキー読み込み時にEMQXが起動停止する問題を修正し、ブートストラップAPIキーはコアノードでのみ読み込むようにしました。

#### ゲートウェイ

- [#14276](https://github.com/emqx/emqx/pull/14276) JT/T808メッセージ解析失敗時のエラーログを強化し、トラブルシューティングを容易にしました。

#### 拡張機能

- [#14243](https://github.com/emqx/emqx/pull/14243) 一部ゲートウェイで `client.connect` フックがトリガーされない問題を修正しました。

#### MQTT over QUIC

- [#14258](https://github.com/emqx/emqx/pull/14258) QUIC接続のシャットダウンタイムアウトを短縮しました。従来は優雅なシャットダウンに5秒のタイムアウトがありましたが、クライアントが応答しない場合に以下のような警告がログに出力され、ダッシュボードで切断操作がタイムアウトすることがありました：

  ```
  [warning] msg: session_stepdown_request_timeout, action: discard,
  ```

  現在は「キック」操作で1秒、その他のシナリオで3秒に短縮されています。

## 5.8.2

*リリース日: 2024-11-12*

EMQX 5.8.2へアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化

#### コアMQTT機能

- [#14059](https://github.com/emqx/emqx/pull/14059) リテイナーに新たな設定オプションを追加し、保持メッセージの有効期限間隔を上限設定できるようにしました。これによりストレージ不足時により早期にガベージコレクションが実行されます。

- [#14072](https://github.com/emqx/emqx/pull/14072) 仮想マシンの印刷可能範囲をUnicodeに更新しました。これにより、例えば以前は `<<116,101,115,116,228,184,173,230,150,135>>` と表示されていたバイナリが `<<"test中文"/utf8>>` のようにより読みやすく表示されます。

#### MQTT耐久セッション

- [#14130](https://github.com/emqx/emqx/pull/14130) アイドル状態の耐久セッションのCPU使用率を削減しました。

  以前はアイドル耐久セッションが定期的にDSストリーム一覧を更新していましたが、イベント駆動に変更しCPU消費を大幅に削減しました。また、セッションへの新しいストリーム通知の遅延を減らし、エンドツーエンド処理の長尾レイテンシを解消しました。

#### REST API

- [#13889](https://github.com/emqx/emqx/pull/13889) `/api/v5/monitor_current` および `/api/v5/metrics` APIのパフォーマンスを向上しました。

  従来はクラスター内ノードを順次ループして問い合わせていましたが、現在は並列で問い合わせるため応答時間が短縮されます。レイテンシはクラスター内で最も遅いノードに依存します。

  また、`/api/v5/monitor_current` に `node` パラメータを追加し、クラスター全体ではなく単一ノードへの問い合わせが可能になりました。例：`?aggregate=false&node=emqx@node1.domain.name` は指定ノードのデータのみ返します。

#### EMQXクラスター

- [#13903](https://github.com/emqx/emqx/pull/13903) レプリカントノードが自身と同じリリースバージョンのコアノードを見つけられない場合にユーザーに通知するログを追加しました。

#### セキュリティ

- [#13923](https://github.com/emqx/emqx/pull/13923) 認証、認可、マウントポイントテンプレートで `zone` サポートを追加しました。

  従来はクライアントの `zone` を認証や認可ルールで参照するには `client_attrs` 経由でアクセスする必要がありましたが、現在は `${zone}` プレースホルダーを直接利用可能です。これによりルール作成が簡素化され、ゾーン別設定が可能になります。

  例：ACLルールで `${zone}` を使いクライアントのゾーンに基づく権限を動的に適用：`{allow, all, all, ["${zone}/${username}/#"]}`。

- [#14102](https://github.com/emqx/emqx/pull/14102) 秘密ファイルからのSSL秘密鍵パスフレーズのサポートを追加しました。

  `password` に `...ssl.password = "file://{path-to-secret-file}"` を設定すると、EMQXは秘密ファイルからパスフレーズを読み取ります。

#### データ統合

- [#14065](https://github.com/emqx/emqx/pull/14065) データ統合向けに新しいメトリクス `queuing_bytes` を追加しました。このメトリクスは特定アクションのバッファリングに使用されるRAMおよびディスクリソースを示します。現在、Pulsarプロデューサーアクションのみ未対応です。

- [#14044](https://github.com/emqx/emqx/pull/14044) IoTDB Thriftドライバーを強化し、`server` フィールドに複数アドレスを指定可能にしました。現在の接続が失敗した場合は次のアドレスに接続を試みます。

- [#14048](https://github.com/emqx/emqx/pull/14048) Kafka/Confluent/Azure Event Hubプロデューサーアクションのレジリエンスを向上しました。これらのアクションは正常に作成されヘルシー状態の場合、未知のトピック検出時に非ヘルシー状態に遷移せず、メッセージのキューイングを継続します。

- [#14079](https://github.com/emqx/emqx/pull/14079) Kafkaコンシューマソースの `max_wait_time` 設定オプションを追加し、Kafkaブローカーからのフェッチ応答を待つ最大時間を設定可能にしました。

#### 可観測性

- [#14096](https://github.com/emqx/emqx/pull/14096) `emqx_conf_sync_txid` をPrometheusメトリクスとして公開し、クラスター内各ノードの設定ファイル同期状況を監視可能にしました。

#### MQTT over QUIC

- [#13814](https://github.com/emqx/emqx/pull/13814) MQTT over QUICマルチストリーム向けに接続スコープのキープアライブを導入しました。

  従来は制御ストリームがアイドル状態の場合、クライアントは `MQTT.PINGREQ` を送信して接続を維持する必要がありましたが、現在は接続ごとにすべてのストリームの活動状態を共有し、接続が生存しているか判定します。これによりヘッドオブライン（HOL）ブロッキングによるキープアライブタイムアウトのリスクが低減されます。

- [#13984](https://github.com/emqx/emqx/pull/13984) Quicer NIFライブラリがシステムの `libcrypto` にリンクするようになり、セキュリティ、パフォーマンス、システムOpenSSLアップデートとの互換性が向上しました。

  **注記:** RHEL 7/CentOS 7はOpenSSL 1.0.xを使用し続けるため本変更の対象外です。

- [#14112](https://github.com/emqx/emqx/pull/14112) QUICリスナーで `ssl_options.hibernate_after` をサポートし、QUICトランスポートのメモリフットプリントを削減しました。

### バグ修正

#### コアMQTT機能

- [#13931](https://github.com/emqx/emqx/pull/13931) `gen_rpc` ライブラリをバージョン3.4.1に更新し、クライアントソケット初期化エラーがサーバーノードレベルの障害に発展する問題を修正しました。

- [#13969](https://github.com/emqx/emqx/pull/13969) 期限切れ保持メッセージの定期クリーンアップを最適化し、大量の期限切れメッセージがある場合のリソース使用効率を向上しました。

- [#14068](https://github.com/emqx/emqx/pull/14068) すべてのゲートウェイ実装モジュールに `handle_frame_error/2` コールバックを追加し、メッセージ解析エラーを適切に処理するようにしました。

- [#14037](https://github.com/emqx/emqx/pull/14037) 新しいノードが既存クラスターに参加する際のピアノード一時的未使用状態に対する内部データベースのブートストラップ処理を改善しました。

- [#14116](https://github.com/emqx/emqx/pull/14116) クラスター参加後にリテイナーのデフォルト設定が誤って生成される問題を修正しました。

#### MQTT耐久セッション

- [#14042](https://github.com/emqx/emqx/pull/14042) サブスクリプションパラメータ（QoS、`no_local`、`upgrade_qos`など）の更新後に発生する耐久セッションでのクラッシュを修正しました。
- [#14052](https://github.com/emqx/emqx/pull/14052) cgroups使用時のメモリ使用量報告の誤りを修正しました。
- [#14055](https://github.com/emqx/emqx/pull/14055) `/clients_v2` APIを更新し、耐久セッションを持つオフラインクライアントのクエリ時にすべてのフィルタ引数を正しく反映するようにしました。以前は`username`フィルタのみ適用され、他のフィルタ引数は無視されていました。
- [#14151](https://github.com/emqx/emqx/pull/14151) `/clients_v2` APIの`conn_state`フィルタ処理を修正し、耐久セッションを持つオフラインクライアントが誤って`conn_state=connected`で選択される問題を解決しました。
- [#14057](https://github.com/emqx/emqx/pull/14057) データベース構成スキーマのわずかな違いによりMessages DSデータベースが起動しなかった互換性問題を修正しました。この問題は、EMQX 5.7.xから耐久セッションを有効にしてアップグレードした際に発生しました。

#### REST API

- [#14023](https://github.com/emqx/emqx/pull/14023) `GET /monitor` HTTP APIにおいて、要求された時間ウィンドウにより返される値が実際よりも高く表示される問題を修正しました。1時間以内のデータポイントではダッシュボード上の視覚的な歪みのみですが、1時間を超えるデータポイントでは歪みが恒久的に発生します。

  対象メトリクスは以下の通りです：

  - `disconnected_durable_sessions`
  - `subscriptions_durable`
  - `subscriptions`
  - `topics`
  - `connections`
  - `live_connections`

#### EMQX クラスター

- [#13996](https://github.com/emqx/emqx/pull/13996) `emqx conf fix`コマンド使用時に、特にノードの設定キーが欠落している場合に発生する断続的なクラッシュを修正しました。

#### セキュリティ

- [#13922](https://github.com/emqx/emqx/pull/13922) CRL（証明書失効リスト）キャッシュを完全なDistribution Point（DP）URLをキャッシュキーとして使用するように更新しました。以前はURLのパス部分のみを使用しており、複数のDPが同じパスを共有する場合に競合が発生していました。
- [#13924](https://github.com/emqx/emqx/pull/13924) JWT認証失敗時にJWKキーがデバッグログに漏洩する問題を修正しました。
- [#13998](https://github.com/emqx/emqx/pull/13998) OIDCの設定が無効な場合にSSO機能がクラッシュする問題を修正しました。

#### データ統合

- [#13916](https://github.com/emqx/emqx/pull/13916) ルールの`failed.no_result`または`failed.exception`メトリクスが更新された際に親メトリクス`failed`がインクリメントされない問題を修正しました。
- [#14001](https://github.com/emqx/emqx/pull/14001) コネクター、アクション、ソース、認証、認可などのリソースが短時間の切断後に誤って接続済みかつ正常なチャネルと報告するレースコンディションを解決しました。この問題は発生時に過剰な`action_not_found`ログを引き起こす可能性がありました。
- [#13913](https://github.com/emqx/emqx/pull/13913) アクションおよびソースのHTTP APIで、リソースの更新または削除時にタイムアウトが発生すると500ステータスコードが返される問題を修正しました。
- [#14101](https://github.com/emqx/emqx/pull/14101) 同じ名前でソースとアクションが作成されている場合にリソース削除が失敗する問題を修正しました。
- [#13901](https://github.com/emqx/emqx/pull/13901) Postgres統合のプリペアドステートメントを修正しました。無効なプリペアドステートメント使用時に古いステートメントが適用される問題を解決しました。
- [#14005](https://github.com/emqx/emqx/pull/14005) SSL有効時にIoTDB Thriftドライバーが動作しない問題を修正しました。
- [#14125](https://github.com/emqx/emqx/pull/14125) IoTDBのThriftドライバーは`async`モードをサポートしていないため、設定で`async`モードが指定された場合にエラーログを出力するようにしました。
- [#14008](https://github.com/emqx/emqx/pull/14008) 集約モードのアクション（例：S3、Azure Blob Storage、Snowflake）でアップロード時に集約バッチがスキップされる可能性のあるレースコンディションを解決しました。
- [#14015](https://github.com/emqx/emqx/pull/14015) Kafka/Confluent/Azure Event Hub Producerアクションのディスクバッファリングで、再起動後に新しいメッセージが到着するまでキューイングされたメッセージが送信されない問題を修正しました。固定トピックのアクションに適用されます。また、EMQX 5.7.2以前ではディスクバッファメッセージが異なるディレクトリ構造に保存されていたため、古いディスクバッファディレクトリを検出した際に自動的に現在の構造にリネームし、データ損失を防止します。
- [#14069](https://github.com/emqx/emqx/pull/14069) Cassandra統合のプリペアドステートメントを修正しました。SQLテンプレート変更時に更新ステートメントが準備できず書き込み失敗が発生していました。
- [#14079](https://github.com/emqx/emqx/pull/14079) Kafkaで複数パーティションが同じパーティションリーダーを共有する場合のレイテンシ問題を解決しました。Kafkaは接続ごとに1つのフェッチリクエストのみ許可するため、ヘッドオブラインブロッキングが発生していました。この修正により、各パーティションコンシューマーがパーティションリーダーに対して独自のTCP接続を確立し、遅延を防止します。
- [#14106](https://github.com/emqx/emqx/pull/14106) 単一のKafka Consumerコネクター内で重複するKafkaトピックを持つソースを禁止するバリデーションを追加しました。
- [#14120](https://github.com/emqx/emqx/pull/14120) Pulsarコネクターのヘルスチェックにおけるタイムアウト処理を改善し、不必要なログノイズを削減しました。以前はタイムアウト時に繰り返しエラーログが生成されていました。

#### オブザーバビリティ

- [#13909](https://github.com/emqx/emqx/pull/13909) ペイロードが読みやすいUTF-8 Unicode文字として表示できない場合のログフォーマットを修正しました。
- [#14061](https://github.com/emqx/emqx/pull/14061) `emqx_cm:request_stepdown/3`失敗時のログ情報を改善しました。クライアントチャネルが同じClientIDの別チャネルを終了しようとした際、対象チャネルが既に閉じられている場合に発生するレースコンディションによる無意味なエラーログやスタックトレースの生成を防止します。
- [#14070](https://github.com/emqx/emqx/pull/14070) コネクターの`state`が非常に長くなる可能性があるため、エラーおよび警告ログから削除しました。問題解析には`emqx_resource:list_instances_verbose/0`で状態を確認できます。変更前のログ例は以下の通りです：

  ```
  pid: <0.43914.0>, connector: connector:sqlserver:connector-05a2e105, reason: [Microsoft][ODBC Driver 17 for SQL Server][SQL Server]Argument data type varchar is invalid for argument 2 of dateadd function. SQLSTATE IS: 42000, state: {"resource_opts":{"start_timeout":5000,"start_after_created":true,"health_check_interval":15000},"pool_name":"connector:sqlserver:connector-05a2e105","installed_channels":{"action:sqlserver:action-4b033621:connector:sqlserver:connector-05a2e105":{"sql_templates":{"batch_insert_temp":{"send_message":{"batch_insert_tks":["{str,<<\" ( \">>}","{var,[<<\"messageId\">>]}","{str,<<\", \">>}","{var,[<<\"measurement\">>]}","{str,<<\", \">>}","{var,[<<\"Analog_IN_Fault_1\">>]}","{str,<<\", \">>}","{var,[<<\"Analog_IN_Fault_2\">>]}","{str,<<\", \">>}","{var,[<<\"Analog_IN_Fault_3\">>]}","{str,<<\", \">>}","{var,[<<\"Analog_IN_Fault_4\">>]}","{str,<<\", \">>}","{var,[<<\"Analog_IN_PV_1\">>]}","{str,<<\", \">>}","{var,[<<\"Analog_IN_PV_2\">>]}","{str,<<\", \">>}","{var,[<<\"Analog_IN_PV_3\">>]}","{str,<<\", \">>}","{var,[<<\"Analog_IN_PV_4\">>]}","{str,<<\", DATEADD(MS, \">>}","{var,[<<\"ms_shift\">>]}","{str,<<\", DATEADD(S, \">>}","{var,[<<\"s_shift\">>]}","{str,<<\", '19700101 00:00:00:000') ))\">>}"],"batch_insert_part":"insert into TransactionLog(MessageId, Measurement, Fault1, Fault2, Fault3, Fault4, Value1, Value2, Value3, Value4, DateStamp) \r\n"}}}}}},msg: invalid_request
  ```

- [#14099](https://github.com/emqx/emqx/pull/14099) MQTTメッセージのUTF-8文字列検証失敗時に発生するエラーレベルのログを削除しました。
- [#14091](https://github.com/emqx/emqx/pull/14091) サポートされていない書き込み構文をユーザーが指定した場合に、ログメッセージから`function_clause`を除去する修正を実装しました。

  サポートされていない構文の例：

  ```bash
  weather,location=us-midwest,season=summer temperature=82 ${timestamp}u
  ```

  修正前は以下のように`function_clause`エラーがログに含まれていました：

  ```
  pid: <0.558392.0>, info: {"stacktrace":["{emqx_bridge_influxdb_connector,parse_timestamp,[[1719350482910000000,<<\"u\">>]],[{file,\"emqx_bridge_influxdb_connector.erl\"},{line,692}]}", ...], ..., "error":"{error,function_clause}"}, tag: ERROR, msg: resource_exception
  ```

  この変更により、構文エラー時のログがより明確になります。

#### 監査ログ

- [#14152](https://github.com/emqx/emqx/pull/14152) 監査ログの内容が過度に長くなるのを防ぐため、ログの切り詰めを実装しました。

#### クラスターリンク

- [#14004](https://github.com/emqx/emqx/pull/14004) クラスターリンクの`topics`設定で重複するトピックフィルターがある場合に、クロスクラスターのメッセージルーティングが不整合かつ不完全になる問題を修正しました。各トピックフィルターは個別に処理されますが、重複フィルターはクロスクラスターのルーティングに追加の複雑さをもたらす可能性があります。
- [#13929](https://github.com/emqx/emqx/pull/13929) クラスターリンクが時折停止し、アップストリームクラスターの手動再起動まで動作しなくなる問題を修正しました。

## 5.8.1

*リリース日: 2024-10-14*

EMQX 5.8.1にアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 重要な変更

- [#13956](https://github.com/emqx/emqx/pull/13956) `gen_rpc`ライブラリをバージョン3.4.1に更新しました。このバージョンではノードクラッシュ問題が含まれています。以前はRPCチャネル確立中にノードが強制シャットダウンされると、クラスターのピアノードがクラッシュする可能性がありました。

### 機能強化

#### コアMQTT機能

- [#13525](https://github.com/emqx/emqx/pull/13525) `shared_subscription_strategy`が`sticky`に設定されている場合の初期ピック戦略を指定する新しい設定項目`shared_subscription_initial_sticky_pick`を追加しました。
- [#13942](https://github.com/emqx/emqx/pull/13942) HTTPクライアントが最新のリクエストの有効期限切れ後10秒間アクティビティがない場合、自動的に再接続するようになりました。以前はサーバー応答を無期限に待機し、サーバーがリクエストを破棄するとタイムアウトが発生していました。

  この変更は以下のコンポーネントに影響します：

  - HTTP認証
  - HTTP認可
  - Webhook（HTTPコネクター）
  - GCP PubSubコネクター
  - S3コネクター
  - InfluxDBコネクター
  - Couchbaseコネクター
  - IoTDBコネクター
  - Snowflakeコネクター

#### 認証と認可

- [#13863](https://github.com/emqx/emqx/pull/13863) 生のACLルールのトピック名テンプレートで`${cert_common_name}`プレースホルダーをサポートしました。
- [#13864](https://github.com/emqx/emqx/pull/13864) LDAPクエリフィルターで`memberOf`構文の使用をサポートしました。
- [#13810](https://github.com/emqx/emqx/pull/13810) クライアント情報認証を追加しました。

  クライアント情報（タイプ`cinfo`）認証は、クライアントのプロパティや属性をユーザー定義ルールに基づいてチェックする軽量認証機構です。ルールはVariform式を用いてマッチ条件と認証結果を定義します。例えば、ユーザー名なしのクライアントを素早く遮断するには、マッチ条件`str_eq(username, '')`とチェック結果`deny`を設定します。

- [#13792](https://github.com/emqx/emqx/pull/13792) banned-clients APIの`GET /banned`がクエリ文字列のフィルターでルールを検索可能になりました。

  利用可能なフィルター：

  - clientid
  - username
  - peerhost
  - like_clientid
  - like_username
  - like_peerhost
  - like_peerhost_net

  新規禁止クライアントエントリ追加時、`until`パラメータ未指定のデフォルト有効期限を1年から`infinite`に変更しました。

#### ルールエンジン

- [#13773](https://github.com/emqx/emqx/pull/13773) 無効化されたルールアクションは`out_of_service`警告をトリガーしなくなりました。

  以前はアクションが無効の場合、`msg: out_of_service`の警告ログが出力され、`actions.failed`カウンターが増加していました。

  この強化後は、無効化アクションは`msg: discarded`の`debug`レベルログとなり、新設の`actions.discarded`カウンターが増加します。

- [#13804](https://github.com/emqx/emqx/pull/13804) Confluent Schema Registryを外部プロバイダーとしてスキーマレジストリに統合する機能を追加しました。

#### データ統合

- [#13716](https://github.com/emqx/emqx/pull/13716) IoTDBコネクター用のThriftドライバーを導入しました。
- [#13745](https://github.com/emqx/emqx/pull/13745) EMQXがSnowflakeとのデータ統合をサポートしました。
- [#13783](https://github.com/emqx/emqx/pull/13783) Kafkaプロデューサーの非同期モード時のバッファRAM使用量を削減しました。
- [#13861](https://github.com/emqx/emqx/pull/13861) 一部データ統合アクションに`undefined_vars_as_null`設定項目を追加し、SQLテンプレートの未定義変数をデータベース書き込み時に`NULL`として扱うようにしました。

  対象のSinkアクション：

  - MySQL
  - ClickHouse
  - SQLServer
  - TDengine
  - DynamoDB

#### MQTT over QUIC

- [#13814](https://github.com/emqx/emqx/pull/13814) MQTT over QUICマルチストリームの接続スコープキープアライブ機能を追加しました。

  これにより、制御ストリームがアイドル状態でも他のデータストリームがアクティブな場合、MQTT接続を維持できます。

  以前はクライアントがアイドル制御ストリームで`MQTT.PINGREQ`を送信する必要がありましたが、現在は接続ごとに全ストリームのアクティビティを監視する共有状態を保持し、キープアライブタイムアウトのリスクを低減し接続安定性を向上させます。

#### 耐久ストレージ

- [#13788](https://github.com/emqx/emqx/pull/13788) DS共有サブスクリプション機能が無効な場合、起動シーケンスの完全な実行を防止し、不要な内部データベースの初期化や大量のディスク使用を回避します。

#### クラスターリンク

- [#13835](https://github.com/emqx/emqx/pull/13835) 指定したクラスターリンクのメトリクスをリセットする`PUT /cluster/links/link/:name/metrics/reset` HTTP APIエンドポイントを追加しました。

#### ダッシュボード

- [#13873](https://github.com/emqx/emqx/pull/13873) `/api/v5/monitor`エンドポイントのパフォーマンスを改善しました。

  大規模ノード数のクラスターでタイムアウトが多発していた問題を解決します。

  主な改善点：

  - クラスター内のノードからメトリクスを並行RPC呼び出しで取得
  - クエリ時間範囲に応じたデータダウンサンプリングを導入
    - 過去1時間：10秒間隔
    - 過去1日：1分間隔
    - 過去3日：5分間隔
    - 過去7日：10分間隔
  - EMQX停止期間のダミーデータポイントを追加し、ダッシュボード上のタイムラインのギャップを可視化

#### エンタープライズライセンス

- [#13910](https://github.com/emqx/emqx/pull/13910) エンタープライズエディションのライセンスチェック性能を向上させました。

### バグ修正

#### コアMQTT機能

- [#13702](https://github.com/emqx/emqx/pull/13702) ノードダウン時に対応する排他サブスクリプションをクリーンアップするようにしました。
- [#13708](https://github.com/emqx/emqx/pull/13708) 共有サブスクリプションの`sticky`戦略が`random`に劣化する可能性のある問題を修正しました。
- [#13733](https://github.com/emqx/emqx/pull/13733) `emqx ctl conf load`コマンドでhttpsリスナー設定時に`cacertfile`をオプション化しました。
- [#13742](https://github.com/emqx/emqx/pull/13742) クライアントが`#`または`+`にサブスクライブした際に、`$`で始まるトピックの保持メッセージを受信する問題を修正しました。
- [#13754](https://github.com/emqx/emqx/pull/13754) WebSocket接続が自動的に切断される問題を修正しました。
- [#13756](https://github.com/emqx/emqx/pull/13756) ブローカー割り当てクライアントIDにさらなるランダム性を導入しました。
- [#13790](https://github.com/emqx/emqx/pull/13790) MQTTコネクターのデフォルトハートビート間隔を300秒から160秒に短縮しました。

  この変更により、クラウドプロバイダーによるロードバランサーやファイアウォールのアイドルタイムアウト（通常3〜5分）によるTCP接続切断を防止し、接続維持が向上します。

- [#13832](https://github.com/emqx/emqx/pull/13832) 永続セッション有効時に`/publish` REST API使用で発生する500エラーを修正しました。
- [#13842](https://github.com/emqx/emqx/pull/13842) UTF-8文字列検証例外を修正しました。
- [#13956](https://github.com/emqx/emqx/pull/13956) `gen_rpc`ライブラリを3.4.1に更新し、クライアントソケット初期化エラーがサーバー側でノードレベルにエスカレートする問題を防止しました。

#### アップグレードとマイグレーション

- [#13731](https://github.com/emqx/emqx/pull/13731) EMQX 5.4.0で動作するクラスターが5.8.0にアップグレードできない問題を修正しました。5.4.0で作成された内部データベーステーブルを新スキーマに合わせて更新するマイグレーション手順を導入しました。

#### 認証

- [#13726](https://github.com/emqx/emqx/pull/13726) Kerberos認証ライブラリをファイルキャッシュからメモリキャッシュに変更しました。これにより認証要求が同時に初期化される場合の失敗を防止します。

#### ルールエンジン

- [#13735](https://github.com/emqx/emqx/pull/13735) ペイロードのデコードが無効な場合のメッセージ変換エラーメッセージを改善しました。
- [#13769](https://github.com/emqx/emqx/pull/13769) JSONスキーマ検証（ドラフト3）で`extends`プロパティ使用時に常に検証失敗する問題を修正しました。

#### データ統合

- [#13851](https://github.com/emqx/emqx/pull/13851) IoTDB Thriftドライバーの`Test connectivity`例外を修正しました。
- [#13724](https://github.com/emqx/emqx/pull/13724) Azure Blob StorageおよびS3アクションの集約モードで、最大レコード数到達後に集約データ送信を早期にトリガーするようにしました。
- [#13734](https://github.com/emqx/emqx/pull/13734) Azure Blob Storageコネクターの設定エラーメッセージをより分かりやすくしました。
- [#13736](https://github.com/emqx/emqx/pull/13736) Kafkaプロデューサーをクライアント再認証対応にアップグレードしました（[kafka_protocol#122](https://github.com/kafka4beam/kafka_protocol/pull/122)参照）。

  また、以下のマイナー問題も修正しました：

  - [PR#13727](https://github.com/emqx/emqx/pull/13727)および[wolff#74](https://github.com/kafka4beam/wolff/pull/74)での`unexpected_info`エラーログ
  - [kafka_protocol#124](https://github.com/kafka4beam/kafka_protocol/pull/124)でのレースコンディションによるKafka接続の`einval`クラッシュレポート

- [#13896](https://github.com/emqx/emqx/pull/13896) Pulsarクライアントを`0.8.3`から`0.8.4`にアップグレードしました（[pulsar#61](https://github.com/emqx/pulsar-client-erl/pull/61)参照）。

  修正前は、プロデューサークライアントが「ソケットエラー」（正常な「ソケットクローズ」ではない）を経験すると、閉じられたソケットにエラーハンドリングなしでデータ送信を続ける可能性がありました。ダッシュボード上では`total`カウンターは増加し続ける一方で、`success`、`failed`、`dropped`カウンターは増加しませんでした。

- [#13897](https://github.com/emqx/emqx/pull/13897) Microsoft SQL ServerコネクターがMicrosoft ODBC 18に対応しました。
- [#13902](https://github.com/emqx/emqx/pull/13902) MySQL統合のプリペアドステートメント問題を修正しました。

  無効なプリペアドステートメント使用時（例：未知のテーブルカラム参照）に、最古のプリペアドステートメントに戻る問題を解決しました。

- [#13906](https://github.com/emqx/emqx/pull/13906) PostgreSQL統合のプリペアドステートメント問題を修正しました。

  無効なプリペアドステートメント使用時に、最古のプリペアドステートメントが適用される問題を解決しました。

- [#13921](https://github.com/emqx/emqx/pull/13921) Pulsarプロデューサーアクションの`sync_timeout`パラメータ変更がリクエストタイムアウトに反映されない問題を修正しました。

  また、`resource_opts.request_ttl`設定は期待通りにリクエストTTLに影響しないため非推奨とし、混乱防止のため廃止しました（TTLは`retention_period`で管理）。

- [#13959](https://github.com/emqx/emqx/pull/13959) Pulsarクライアントを`0.8.4`から`0.8.5`にアップグレードしました（[pulsar#62](https://github.com/emqx/pulsar-client-erl/pull/62)参照）。特定のレースコンディション下でプロデューサーがクライアントプロセスとの通信に失敗し、クライアントプロセスが予期せず停止して自動再起動しない問題を修正しました。修正前は手動再起動が唯一の対処法でした。
- [#13965](https://github.com/emqx/emqx/pull/13965) IoTDB Sinkのバッチモード使用時に発生する関数節エラーを修正しました。
- [#13971](https://github.com/emqx/emqx/pull/13971) EMQX Enterprise 5.8.0で導入されたKafkaプロデューサーの初期化段階でメタデータ取得失敗時にクラッシュするバグを修正しました。
- [#13973](https://github.com/emqx/emqx/pull/13973) Microsoft SQL Server統合で、サーバー接続停止時に複数のエラーおよび警告がログに記録される問題を修正しました。

#### 管理と運用

- [#13963](https://github.com/emqx/emqx/pull/13963) 監査ログ機能の以下の問題を修正しました：
  - 監査ログ機能がSSO機能と非互換で、SSOイベントごとに例外が発生していた問題
  - 不正アクセス試行（例：POST専用エンドポイントへのGETリクエスト）がログに記録されていなかった問題

#### クラスターリンク

- [#13888](https://github.com/emqx/emqx/pull/13888) クラスターリンクのHTTP APIでclientidなしのリンク更新ができない問題を修正しました。
- [#13927](https://github.com/emqx/emqx/pull/13927) ローカルクラスターに非常に混雑したトピックがある場合にクラスターリンクのブートストラップ処理がクラッシュする問題を修正しました。

## 5.8.0

*リリース日: 2024-08-28*

アップグレード前に[5.8の既知の問題](./known-issues-5.8.md)を必ずお読みください。

### 機能強化

#### クラスターリンク

- [#13126](https://github.com/emqx/emqx/pull/13126) 複数の独立したEMQXクラスターを接続・通信可能にするクラスターリンク機能を導入しました。この機能により、地理的に分散したクラスター間でもクライアント間の効率的なメッセージ交換が可能となり、MQTT展開の柔軟性と範囲が向上します。

#### コアMQTT機能

- [#13009](https://github.com/emqx/emqx/pull/13009) レート制限によるメッセージ受信一時停止のログレベルを`debug`から`warning`に変更しました。`socket_receive_paused_by_rate_limit`ログは過剰出力を防ぐためスロットリングされます。

#### 認証と認可

- [#13350](https://github.com/emqx/emqx/pull/13350) 接続中クライアントのサーバー名を取得し、クライアント情報の`peersni`として保存する機能を追加しました。
- [#12418](https://github.com/emqx/emqx/pull/12418) JWT認証で、オブジェクトのリストを用いたクレーム検証をサポートしました：

  ```
  [
    {
      name = "claim_name",
      value = "${username}"
    },
    ...
  ]
  ```

  期待値は他の認証方式と同様にテンプレートとして扱われ、`${username}`や`${clientid}`など任意の式が使用可能です。従来は固定の`${username}`や`${clientid}`のみ対応していました。

  `verify_claims`パラメータのドキュメントも改善しました。

- [#13229](https://github.com/emqx/emqx/pull/13229) 認証テンプレートで`${cert_pem}`プレースホルダーをサポートしました。
- [#13324](https://github.com/emqx/emqx/pull/13324) EMQXダッシュボードがOIDCプロトコル対応のIDサービス（例：Okta）と連携し、OIDCベースのSSOを実現できるようになりました。
- [#13534](https://github.com/emqx/emqx/pull/13534) スーパーユーザーが認可チェックをバイパスした際のトレースログを追加しました。
- [#13601](https://github.com/emqx/emqx/pull/13601) GSSAPI機構（SASL-GSSAPI with Kerberos V5）を用いたKerberos認証をEMQXに追加しました。これによりMQTTクライアントとサーバーが非セキュアネットワーク上で`GSSAPI-KERBEROS`方式による安全な認証が可能になります。

#### データ統合

- [#13144](https://github.com/emqx/emqx/pull/13144) ブリッジバッファオーバーフロー時のログメッセージ`data_bridge_buffer_overflow`のログレベルを`info`から`warning`に変更しスロットリングを追加しました。これによりデフォルトログ設定での視認性が向上します。
- [#13492](https://github.com/emqx/emqx/pull/13492) `GET /connectors`および`GET /connectors/:id` APIに、特定コネクターに依存するアクションおよびソースのリストを含めるようにしました。また、`GET /actions`、`GET /sources`、`GET /actions/:id`、`GET /sources/:id` APIで特定アクションやソースに関連付けられたルールのリストを返すようにしました。
- [#13505](https://github.com/emqx/emqx/pull/13505) HTTP APIでデータ統合アクションまたはソースのIDによるルールフィルタリング機能を追加しました。
- [#13506](https://github.com/emqx/emqx/pull/13506) すべてのルールエンジンイベントに`peerhost`フィールドに加え`peername`フィールド（`IP:PORT`形式の文字列）を追加しました。
- [#13516](https://github.com/emqx/emqx/pull/13516) `republish`アクションに`direct_dispatch`引数を追加しました。

  `direct_dispatch`が`true`（またはテンプレートで`true`と評価）に設定されている場合、メッセージはサブスクライバーに直接ディスパッチされます。これにより追加のルールトリガーや同一ルールの再帰的発動を防止します。

- [#13573](https://github.com/emqx/emqx/pull/13573) ルールSQLコンテキストにクライアント属性`client_attrs`を追加しました。これにより、クライアント接続イベントやメッセージ`publish`イベント内でクライアント属性を参照可能になり、例：`SELECT client_attrs.attr1 AS attribute1`やデータ統合アクションで`${attribute1}`として利用できます。
- [#13640](https://github.com/emqx/emqx/pull/13640) ルール用SQL関数`coalesce/2`および`coalesce_ne/2`を追加しました。

  これにより、null値処理が簡素化されます。例えば以下のような冗長な記述：

  ```
  SELECT
    CASE
      WHEN is_null(payload.path.to.value) THEN
        0
      ELSE
        payload.path.to.value
    END AS my_value
  ```

  は、`SELECT coalesce(payload.path.to.value, 0) AS my_value`のように簡潔に書けます。

- [#12959](https://github.com/emqx/emqx/pull/12959) Kafka Producerコネクターにヘルスチェック用専用トピック設定オプションを追加しました。これにより、パーティションリーダーとの接続問題（認証情報誤りや欠落など）をより正確に検出可能になります。
- [#12961](https://github.com/emqx/emqx/pull/12961) Kafka ConsumerソースのグループIDを事前にカスタマイズする設定オプションを追加しました。
- [#13069](https://github.com/emqx/emqx/pull/13069) EMQXがAzure Blob Storageとのデータ統合をサポートしました。
- [#13199](https://github.com/emqx/emqx/pull/13199) メッセージ変換機能を実装しました。シンプルなvariform構文のみで受信メッセージを変換・拡張でき、ルールエンジンでSQLルールを定義する必要がありません。

  **利用例：**
  Avro形式のメッセージをJSONにデコードし、パブリッシュクライアントのクライアント属性から取得した`tenant`属性をトピックに付加してルールエンジンで処理する場合、以下のように設定します：

  ```hocon
  message_transformation {
    transformations = [
      {
        name = mytransformation
        failure_action = drop
        payload_decoder = {type = avro, schema = myschema}
        payload_encoder = {type = json}
        operations = [
          {key = "topic", value = "concat([client_attrs.tenant, '/', topic])"}
        ]
      }
    ]
  }
  ```

- [#13415](https://github.com/emqx/emqx/pull/13415) EMQXがCouchbaseとのデータ統合をサポートしました。
- [#13463](https://github.com/emqx/emqx/pull/13463) GCP PubSub Producerアクションで、HTTPステータス502（Bad Gateway）または503（Service Unavailable）受信時に自動リトライする機能を追加しました。リトライは成功またはメッセージTTL到達まで継続されます。
- [#13546](https://github.com/emqx/emqx/pull/13546) Pulsar Producerアクションにクエリモードの設定オプションを追加し、Pulsarサービスへの送信前のデータクエリ方法をカスタマイズ可能にしました。
- [#13650](https://github.com/emqx/emqx/pull/13650) EMQXがDataLayersとのデータ統合をサポートしました。

#### 運用

- [#13202](https://github.com/emqx/emqx/pull/13202) クラスター設定不整合を解決する`emqx ctl conf cluster_sync fix`コマンドを追加しました。このコマンドは、`tnx_id`が最も高いノードの設定に全ノードを同期します。
- [#13250](https://github.com/emqx/emqx/pull/13250) `cluster.discovery_strategy`に`singleton`を追加しました。これを選択するとクラスタリングが実質的に無効となり、他ノードとの接続試行を拒否します。
- [#13370](https://github.com/emqx/emqx/pull/13370) 耐久ストレージに新しい`wildcard_optimized`ストレージレイアウトを追加しました。主な改善点は以下の通りです：
  - レイテンシが本質的に発生しません。
  - MQTTメッセージがより省スペースな形式でシリアライズされます。
- [#13524](https://github.com/emqx/emqx/pull/13524) 排他トピック管理のためのCLIインターフェース`emqx ctl exclusive`を追加しました。管理者が排他トピックのサブスクリプション状態を正確に管理・トラブルシュートでき、予期せぬ失敗を防止します。
- [#13597](https://github.com/emqx/emqx/pull/13597) プラグインが自身で使用する証明書ファイルを保存・管理する薄いラッパー関数を追加しました。これにより、証明書のガベージコレクションによる誤削除を防止します。
- [#13626](https://github.com/emqx/emqx/pull/13626) リスナーの有効/無効を切り替える新コマンド`emqx ctl listeners enable <Identifier> <Bool>`を追加しました。
- [#13493](https://github.com/emqx/emqx/pull/13493) RPCライブラリ`gen_rpc`を3.4.0にアップグレードしました。RPCサーバーのソケットオプションのデフォルトを`true`から`active-100`に変更し、RPCサーバーが高負荷時にピアノードへバックプレッシャーをかけるようにしました。
- [#13665](https://github.com/emqx/emqx/pull/13665) Prometheusエンドポイントに新メトリクス`emqx_actions_count`を追加しました。これはすべてのルールで追加されたアクション数（RepublishアクションやConsole Outputアクション含む）をカウントします。
- [#13434](https://github.com/emqx/emqx/pull/13434) `rpc`設定を簡素化しました。新設定`rpc.server_port`を追加し、`rpc.tcp_server_port`と`rpc.ssl_server_port`を置き換えました。

  また、`rpc.tcp_client_num`はTCPおよびSSLの両方に対応するため`rpc.client_num`に名称変更しました。旧設定名は後方互換のためエイリアスとして残しています。

### バグ修正

#### コアMQTT機能

- [#12944](https://github.com/emqx/emqx/pull/12944) `strict_mode=false`で非UTF8クライアントIDのクライアントが接続しようとした際に発生するクラッシュを修正しました。
- [#13006](https://github.com/emqx/emqx/pull/13006) 保持、遅延、引き継ぎセッションメッセージの検証を強化し、正規表現によるクライアントID禁止ルールに準拠するようにしました。以前はネットワーク遅延やセッション引き継ぎによるメッセージが禁止ルールを回避する場合がありました。

#### 認証と認可

- [#13024](https://github.com/emqx/emqx/pull/13024) デフォルトACL拒否ルールを追加し、`+/#`トピックパターンへのサブスクライブを拒否するようにしました。EMQXはデフォルトで`#`トピックへのサブスクライブを拒否しているため、整合性を保つための対応です。
- [#13040](https://github.com/emqx/emqx/pull/13040) HTTP認証を改善しました：
  - HTTP `Content-Type`ヘッダーが欠落または不明な場合のエラーログを詳細化
  - 認証HTTPリクエストのクエリパラメータの二重エンコード問題を修正
  - POSTメソッドでJSONコンテンツタイプ設定時にJSONテンプレートが有効なJSONにレンダリングされない場合のエラーメッセージを改善。例えば`${password}`プレースホルダーに非UTF8パスワードが入力された場合などのデバッグが容易になります。
- [#13196](https://github.com/emqx/emqx/pull/13196) 組み込み認可データベースでクライアントまたはユーザーごとのACLルール数をデフォルト100に制限しました。
- [#13584](https://github.com/emqx/emqx/pull/13584) HTTP認可作成時にHTTPヘッダーリストが空の場合に発生するエラーを修正しました。
- [#13618](https://github.com/emqx/emqx/pull/13618) `authorization/sources`エンドポイントの型定義を改善し、より明確で簡潔なエラーメッセージを提供するようにしました。
- [#13624](https://github.com/emqx/emqx/pull/13624) 組み込み認可機能でクライアントまたはユーザーのルール更新時に`max_rules`制限を超える問題を修正しました。
- [#13678](https://github.com/emqx/emqx/pull/13678) チェーン内の認証器削除を冪等操作にし、存在しない認証器の削除でも常に成功するようにしました。

#### データ統合

- [#13207](https://github.com/emqx/emqx/pull/13207) `republish`ルールエンジンアクションで、メッセージ配信成功・失敗のメトリクスを正確に反映するように改善しました。以前は配信失敗しても成功メトリクスが増加していました。
- [#13425](https://github.com/emqx/emqx/pull/13425) MQTTコネクターのエラーログメッセージをより明確かつ詳細に改善しました。
- [#13589](https://github.com/emqx/emqx/pull/13589) HTTP API経由でIDに文字列`"null"`を指定したルール作成を許可していた問題を修正し、不整合な設定を防止しました。
- [#13414](https://github.com/emqx/emqx/pull/13414) RabbitMQコネクターのエラーログメッセージをより明確かつ詳細に改善しました。

#### ファイル転送

- [#12514](https://github.com/emqx/emqx/pull/12514) ファイル転送コマンド結果の`$file-response/${clientid}`チャネルへの報告問題を修正しました。以前は`assemble`コマンド実行後にチャネルが切断されるとステータスメッセージが失われていましたが、専用プロセスで監視し、切断後も確実にステータスを送信します。

#### 運用

- [#13078](https://github.com/emqx/emqx/pull/13078) EMQX管理APIでJSONボディを含むリクエストに`Content-Type: application/json`ヘッダーが必須であることを検証し、欠落時に`400 Bad Request`ではなく`415 Unsupported Media Type`を返すように改善しました。
- [#13225](https://github.com/emqx/emqx/pull/13225) 認証・認可APIでパスワードなどの機密情報をマスクし、`******`に置換することで誤って情報が漏洩するのを防止しました。

#### ゲートウェイ

- [#13607](https://github.com/emqx/emqx/pull/13607) API経由で表示されるCoAPサブスクリプションのQoSレベルが実際のQoSレベルと一致しない問題を修正しました。この不一致により、成功したサブスクリプションがダッシュボードに正しく反映されないことがありました。

## 5.7.2

*リリース日: 2024-08-07*

### 機能強化

- [#13317](https://github.com/emqx/emqx/pull/13317) 新しい認可ソースメトリクスタイプ`ignore`を追加しました。このメトリクスは認可ソースが認可を試みたが適用不可またはエラーにより判定不能となった場合にインクリメントされます。
- [#13336](https://github.com/emqx/emqx/pull/13336) 空のEMQXノードまたはクラスターの組み込みデータベースにCSVまたはJSON形式のブートストラップファイルを用いて認証データを初期化する機能を追加しました。新設定`bootstrap_file`および`bootstrap_type`が導入されました。
- [#13348](https://github.com/emqx/emqx/pull/13348) ログ設定に`payload_encode`フィールドを追加し、ログデータ内のペイロードのフォーマットを指定可能にしました。
- [#13436](https://github.com/emqx/emqx/pull/13436) JWKSリクエストにカスタムリクエストヘッダーを追加するオプションを追加しました。
- [#13507](https://github.com/emqx/emqx/pull/13507) ルールエンジンおよびvariform式に組み込み関数`getenv`を追加しました。OS環境変数へのアクセスを容易にします。

  - OS環境変数名の前に`EMQXVAR_`プレフィックスを付加して読み取ります。例：`getenv('FOO_BAR')`は`EMQXVAR_FOO_BAR`を読み取ります。
  - これらの値はOS環境から読み込まれた後は不変です。

- [#13521](https://github.com/emqx/emqx/pull/13521) LDAPクエリのタイムアウトが原因で基盤となる接続が使用不能になり、その後のクエリが古い結果を返す可能性がある問題を解決しました。この修正により、タイムアウト発生時にシステムが自動的に再接続するようになりました。

- [#13528](https://github.com/emqx/emqx/pull/13528) データ統合における回復不能なエラー発生時のログスロットリングを適用しました。

- [#13548](https://github.com/emqx/emqx/pull/13548) EMQXはREST API経由でプラグイン設定が更新された際に、オプションで`on_config_changed/2`コールバック関数を呼び出せるようになりました。このコールバック関数は`<PluginName>_app`モジュールでエクスポートされていることが前提です。\
  例えば、プラグイン名とバージョンが`my_plugin-1.0.0`の場合、コールバック関数は`my_plugin_app:on_config_changed/2`となります。

- [#13386](https://github.com/emqx/emqx/pull/13386) 空のEMQXノードまたはクラスターに対して、CSV形式のブートストラップファイルで禁止クライアントリストを初期化するサポートを追加しました。ファイルパスを指定する対応する設定項目は`banned.bootstrap_file`です。このファイルは`,`区切りのCSVファイルで、1行目はヘッダー行である必要があります。許容されるヘッダーは以下の通りです：

  - as :: 必須
  - who :: 必須
  - by  :: 任意
  - reason :: 任意
  - at :: 任意
  - until :: 任意

  各フィールドの詳細は[設定マニュアル](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)をご参照ください。

  2行目以降はヘッダー行と同じ列数でなければならず、省略された列は`undefined`として扱われます。

- [#13452](https://github.com/emqx/emqx/pull/13518) Kafkaパブリッシャーアクションの`topic`設定でテンプレートがサポートされるようになりました。

  Kafkaでトピックの自動作成が無効の場合、存在しないトピック宛のメッセージは回復不能なエラーで失敗します。また、テンプレートにマッチする情報がメッセージコンテキストに不足している場合も同様に失敗します。例えば、テンプレートが`t-${t}`でメッセージコンテキストに`t`が定義されていない場合です。詳細は[Kafka動的トピックの設定](../develop/data-integration/data-bridge-kafka-reference.md#configure-kafka-dynamic-topics)をご覧ください。

  この機能はAzure Event HubsおよびConfluent Platformのパブリッシャー統合でもサポートされています。

- [#13504](https://github.com/emqx/emqx/pull/13504) `scram`認証メカニズム向けにHTTPバックエンドを導入しました。

  このバックエンドは外部Webリソースを利用して、クライアントの保存キー、サーバーキー、ソルトなどのSCRAM認証データを提供します。また、`is_superuser`、`client_attrs`、`expire_at`、`acl`などの追加認証・認可拡張フィールドもサポートします。

  注意：これはRFC 7804（Salted Challenge Response HTTP Authentication Mechanism）の実装ではありません。

- [#13441](https://github.com/emqx/emqx/pull/13441) CoAPゲートウェイの接続モードを強化しました。UDP接続は常に対応するゲートウェイ接続と`clientid`を通じてバインドされます。

### バグ修正

- [#13222](https://github.com/emqx/emqx/pull/13222) `CONNECT`パケットのWillメッセージに関連するフラグチェックおよびエラー処理の問題を解決しました。詳細な仕様は以下を参照してください：

  - MQTT-v3.1.1-[MQTT-3.1.2-13], MQTT-v5.0-[MQTT-3.1.2-11]
  - MQTT-v3.1.1-[MQTT-3.1.2-14], MQTT-v5.0-[MQTT-3.1.2-12]
  - MQTT-v3.1.1-[MQTT-3.1.2-15], MQTT-v5.0-[MQTT-3.1.2-13]

- [#13307](https://github.com/emqx/emqx/pull/13307) `ekka`ライブラリをバージョン0.19.5に更新しました。このバージョンは`mria` 0.8.8を利用し、オートヒール機能を強化しています。以前は全てのコアノードが到達可能な場合のみオートヒールが機能していましたが、今回の更新によりコアノードの過半数が生存していればオートヒールが適用されます。詳細は[Mria PR](https://github.com/emqx/mria/pull/180)をご覧ください。

- [#13334](https://github.com/emqx/emqx/pull/13334) MQTT v3.1.1のCONNECTパケットにおける`PasswordFlag`の厳格モードチェックを実装し、プロトコル仕様に準拠しました。

  注意：バグ互換性のため、このチェックは厳格モード時のみ実施されます。

- [#13344](https://github.com/emqx/emqx/pull/13344) `POST /clients/:clientid/subscribe/bulk` APIが、APIリクエストを受けたノードが指定された`clientid`への接続を保持していない場合に正しく動作しない問題を修正しました。

- [#13358](https://github.com/emqx/emqx/pull/13358) `authn_complete_event`イベントの`reason`表示が誤っていた問題を修正しました。

- [#13375](https://github.com/emqx/emqx/pull/13375) リスナー設定フィールド`max_conn_rate`、`messages_rate`、`bytes_rate`のデフォルト値として`infinity`を追加しました。

- [#13382](https://github.com/emqx/emqx/pull/13382) `emqtt`ライブラリをバージョン0.4.14に更新し、不整合状態の`emqtt_pool`の再利用を妨げていた問題を解決しました。

- [#13389](https://github.com/emqx/emqx/pull/13389) `pbkdf2`の`Derived Key Length`が負の整数に設定される問題を修正しました。

- [#13389](https://github.com/emqx/emqx/pull/13389) 認可ルール内のトピックが誤って解析される問題を修正しました。

- [#13393](https://github.com/emqx/emqx/pull/13393) ノードがクラスターに参加した後にプラグインアプリケーションが再起動に失敗し、フックが正しくインストールされず状態が不整合になる問題を修正しました。

- [#13398](https://github.com/emqx/emqx/pull/13398) コマンドラインで組み込みデータベースをリロードした際にACLルールが誤ってクリアされる問題を修正しました。

- [#13403](https://github.com/emqx/emqx/pull/13403) 環境変数による設定上書き時にパスワードがログに出力されてしまうセキュリティ問題を修正し、パスワードがログに記録されないようにしました。

- [#13408](https://github.com/emqx/emqx/pull/13408) 不正なソルトやパスワードタイプによる認証試行で発生する`function_clause`クラッシュを修正し、エラー処理を強化しました。

- [#13419](https://github.com/emqx/emqx/pull/13419) `/configs` APIのクラッシュログメッセージに文字化けしたヒントが表示される問題を修正し、ログメッセージの可読性を向上させました。

- [#13422](https://github.com/emqx/emqx/pull/13422) オプション`force_shutdown.max_heap_size`を0に設定してチューニングを無効化できない問題を修正しました。

- [#13442](https://github.com/emqx/emqx/pull/13442) アクション/ソースのヘルスチェック間隔設定が反映されない問題を修正しました。以前はEMQXがコネクターの間隔を使用していましたが、今回の修正でアクション/ソースごとに設定されたヘルスチェック間隔が正しく適用されます。

- [#13503](https://github.com/emqx/emqx/pull/13503) コネクター起動時に設定されたヘルスチェック間隔が適用されず、更新や再起動が必要だった問題を修正しました。

- [#13515](https://github.com/emqx/emqx/pull/13515) ノードがダウンした場合に同一クライアントが同じ排他トピックをサブスクライブできない問題を修正しました。

- [#13527](https://github.com/emqx/emqx/pull/13527) ルールエンジンのMessage Publishイベントに対するSQLテストで、`FROM`句に`$bridges/...`ソースが含まれる場合に常に結果が返らない問題を修正しました。

- [#13541](https://github.com/emqx/emqx/pull/13541) リスナーのCRLチェック無効化が反映されるためにリスナー再起動が必要だった問題を修正しました。

- [#13305](https://github.com/emqx/emqx/pull/13305) Redisコネクターのエラー処理を改善しました。`single`または`sentinel`モードでユーザー名やパスワードが未設定の場合、Dashboardのコネクターテストで常にタイムアウトエラーが発生していましたが、今回の修正でユーザーに分かりやすいエラーメッセージが表示されます。また、全てのRedisコネクタータイプで詳細なエラー情報を追加しました。

- [#13327](https://github.com/emqx/emqx/pull/13327) Kafka、Confluent、Azure Event Hubs統合で、同じコネクターを共有し同じトピックを設定した複数のアクションが、一方のアクションが削除または無効化された際に相互に干渉し、他のアクションのデータ書き込みに影響を及ぼす問題を修正しました。

- [#13345](https://github.com/emqx/emqx/pull/13345) スキーマレジストリで、名前が長すぎるか不正なフォーマットのスキーマ作成時により明確なエラーメッセージを表示するよう改善しました。

- [#13420](https://github.com/emqx/emqx/pull/13420) スキーマ検証設定で空のトピックフィルターリストを許容しないバリデーションルールを追加しました。空リストを許すと特定トピックに適用されない意味のないメッセージ変換が作成されてしまうためです。

- [#13543](https://github.com/emqx/emqx/pull/13543) スキーマレジストリのProtobufスキーマ内部キャッシュがスキーマ削除や更新後に適切にクリアされない問題を修正しました。

- [#13332](https://github.com/emqx/emqx/pull/13332) Amazon S3コネクターの設定不備時により分かりやすく詳細なエラーメッセージを表示するよう改善しました。

- [#13552](https://github.com/emqx/emqx/pull/13552) EMQXプラグインの起動タイムアウト制限を追加し、デフォルトで10秒に設定しました。これにより問題のあるプラグインが起動時にランタイムエラーを引き起こし、EMQXの停止・再起動時にメイン起動処理がハングする可能性を軽減します。

## 5.7.1

*リリース日: 2024-06-26*

### 強化

- [#12983](https://github.com/emqx/emqx/pull/12983) 認証完了イベント用の新しいルールエンジンイベント`$events/client_check_authn_complete`を追加しました。

- [#13175](https://github.com/emqx/emqx/pull/13175) Postgresベースのコネクター向けに`disable_prepared_statements`オプションを追加しました。

  これはPGBouncerやSupabaseのトランザクションモードなど、プリペアドステートメントセッション機能をサポートしないエンドポイントで使用します。

- [#13180](https://github.com/emqx/emqx/pull/13180) Erlang/OTP 26上でEMQXを実行した際のクライアントメッセージ処理性能を改善し、ファンインモードでのメッセージスループットを10%向上させました。

- [#13191](https://github.com/emqx/emqx/pull/13191) EMQXのDockerイメージをErlang/OTP 26で動作するようにアップグレードしました。

  EMQXはv5.5以降Erlang/OTP 26で動作していましたが、DockerイメージはErlang/OTP 25のままでした。今回のアップグレードにより全てのリリースがErlang/OTP 26となります。このアップグレードにより以下の既知問題が修正されました：

  古いバージョンのEMQXが新しいバージョンのノードとクラスターを形成すると、古いバージョンのノードのスキーマレジストリで以下のようなログが出力される場合があります：

  ```
  Error loading module '$schema_parser___CiYAWBja87PleCyKZ58h__SparkPlug_B_BUILT-IN':,
  This BEAM file was compiled for a later version of the runtime system than the current (Erlang/OTP 25).
  ```

  この問題は新しいバージョンで修正されていますが、古いバージョンでは手動対応が必要です。古いバージョンのEMQXがクラスターに参加する前に、クラスター内のノードのいずれかで以下のコマンドを実行してください：

  ```shell
  emqx eval 'lists:foreach(fun(Key) -> mnesia:dirty_delete(emqx_ee_schema_registry_protobuf_cache_tab, Key) end, mnesia:dirty_all_keys(emqx_ee_schema_registry_protobuf_cache_tab)).'
  ```

  既に古いバージョンがクラスターに参加している場合は、上記コマンドを実行し、該当ノードを再起動してください。

- [#13242](https://github.com/emqx/emqx/pull/13242) EMQXダッシュボードのリスナー起動速度を大幅に向上させました。

- [#13172](https://github.com/emqx/emqx/pull/13172) RedisのHSET（またはHMSET）マルチフィールド値を準備するためのルール関数`map_to_redis_hset_args`を追加しました。

  例えば、`payload.value`が複数のデータフィールドを持つマップの場合、以下のようなルールで`hset_fields`を準備できます：

  ```
  SELECT  map_to_redis_hset_args(payload.value) as hset_fields FROM  "t/#"
  ```

  これによりRedisアクションで`HMSET name1 ${hset_fields}`のようなコマンドテンプレートをレンダリングできます。

- [#13210](https://github.com/emqx/emqx/pull/13210) スキーマ検証の挿入・更新時に、参照されるスキーマやメッセージタイプがスキーマレジストリに存在するかをEMQXが検証するようになりました。

- [#13211](https://github.com/emqx/emqx/pull/13211) TLSリスナーを強化し、より柔軟なTLS検証をサポートしました。

  - `partial_chain`サポート：`partial_chain`オプションを`true`に設定すると、不完全な証明書チェーンでも接続を許可します。詳細は[設定マニュアル](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)をご覧ください。

  - 証明書のキー使用法検証：RFC 5280に定義された拡張キー使用法の検証を追加しました。TLSハンドシェイク時にピア証明書の特定のキー使用（例："serverAuth"）を強制する`verify_peer_ext_key_usage`オプションを導入し、証明書が意図した用途で使用されていることを保証します。詳細は[設定マニュアル](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)をご参照ください。

- [#13274](https://github.com/emqx/emqx/pull/13274) RocketMQコネクターでSSL設定の構成をサポートしました。

### バグ修正

- [#13156](https://github.com/emqx/emqx/pull/13156) EMQX v5.7.0へのアップデート後にダッシュボードのモニタリングページがクラッシュする問題を修正しました。

- [#13164](https://github.com/emqx/emqx/pull/13164) HTTP認可リクエストのボディエンコーディングを修正しました。

  以前は`accept`ヘッダーからエンコーディング形式を取得していましたが、`content-type`ヘッダーを尊重するように修正しました。また、v4互換のために`access`テンプレート変数を追加しました。SUBSCRIBEアクションのアクセスコードは`1`、PUBLISHアクションは`2`です。

- [#13238](https://github.com/emqx/emqx/pull/13238) サポートされていない`content-type`ヘッダーのHTTP認可リクエストで返された際のエラーメッセージを改善しました。

- [#13258](https://github.com/emqx/emqx/pull/13258) MQTT-SNゲートウェイが依存関係の起動順序不正により正しく再起動しない問題を修正しました。

- [#13273](https://github.com/emqx/emqx/pull/13273) 複数の設定におけるURIの取り扱いを修正・改善しました。詳細は以下の通りです：

  * 認証・認可設定：`https://example.com?q=x`のようなパスなしURIが誤って拒否されていた問題を修正し、正しく有効と認識されるようにしました。

  * コネクター設定：ユーザー情報やフラグメントを含むURIが誤って許容されていた問題を修正しました。

- [#13276](https://github.com/emqx/emqx/pull/13276) 耐久メッセージストレージ機構で、新しいストレージ世代のセットアップ時に内部状態の一部が正しく永続化されない問題を修正しました。世代管理はメッセージの有効期限やクリーンアップに重要であり、この問題によりEMQX再起動後にメッセージが失われる可能性がありました。

- [#13291](https://github.com/emqx/emqx/pull/13291) ダウンしている耐久ストレージサイトが稼働中と誤って報告される問題を修正しました。

- [#13290](https://github.com/emqx/emqx/pull/13290) データ統合アクションが付与されたルールを`$ bin/emqx ctl rules show rule_0hyd`で表示すると出力が得られない問題を修正しました。

- [#13293](https://github.com/emqx/emqx/pull/13293) データバックアップからの復元処理を改善し、インポート後の保持メッセージの再インデックス作業を自動化しました。以前は`emqx ctl retainer reindex start`コマンドを手動で実行する必要がありました。

  また、`retainer.backend.storage_type`が`ram`の場合でも保持メッセージのバックアップファイルへのエクスポートが可能になりました。以前は`disc`のみ対応していました。

- [#13147](https://github.com/emqx/emqx/pull/13147) ルールエンジンのprotobufデコード関数でデコード失敗時に何が問題か明確に示すエラーメッセージを追加しました。

- [#13140](https://github.com/emqx/emqx/pull/13140) 再パブリッシュアクションのテキストトレースがクラッシュし正しく表示されない問題を修正しました。

- [#13148](https://github.com/emqx/emqx/pull/13148) `/connectors/:connector-id/start`でリソース接続待ちタイムアウト時に500 HTTPステータスコードを返す問題を修正しました。

- [#13181](https://github.com/emqx/emqx/pull/13181) コネクター停止時にタイムアウトした場合、コネクタープロセスを強制終了するようにしました。また、アクションやソースの無効化失敗時に、応答しないコネクターに起因するエラーメッセージの明確化を行いました。

- [#13216](https://github.com/emqx/emqx/pull/13216) MQTTブリッジの`clientid_prefix`設定を尊重するように修正しました。EMQX v5.4.1以降、クライアントIDは最大23バイトに制限されています。修正内容は以下の通りです：

  - プレフィックスなし：動作は従来通り。23バイト超のクライアントIDはハッシュ化されます。

  - プレフィックスあり：

    - プレフィックスが19バイト以下：プレフィックスは保持され、残りの部分が4バイトのハッシュに置き換えられ、合計23バイト以内に収まります。

    - プレフィックスが20バイト以上：クライアントIDは短縮されず、設定されたプレフィックスが完全に保持されます。

- [#13189](https://github.com/emqx/emqx/pull/13189) Microsoft SQL ServerやMySQLのデータ統合で、テーブル名やカラム名に`values`を含むSQLテンプレートが使用できない問題を修正しました。

- [#13070](https://github.com/emqx/emqx/pull/13070) Kafkaコネクターのエラーログを改善し、到達不能なadvertised listenersなどの詳細な診断情報を取得可能にしました。ログの冗長性を抑えるため、同一エラーの最初の1回のみログ出力し、総発生回数を併記します。

- [#13093](https://github.com/emqx/emqx/pull/13093) Kafkaコンシューマーグループの安定性を改善しました。以前はKafkaグループコーディネーター再起動後にリバランスが2回必要になることがありました。

- [#13277](https://github.com/emqx/emqx/pull/13277) Kafkaプロデューサーの`message_too_large`エラー処理を改善しました。以前はサイズ超過のメッセージバッチを繰り返し再送し、サーバー側の`max.message.bytes`調整を待っていましたが、現在は自動的に単一メッセージバッチに分割して再試行します。なお、サイズ制限を超えるメッセージはデータフロー維持のため破棄されます。

- [#13130](https://github.com/emqx/emqx/pull/13130) Redisアクションのバッチリクエストのトレースメッセージフォーマットを改善し、コマンド間にスペースやセミコロンを追加して読みやすくしました。

- [#13136](https://github.com/emqx/emqx/pull/13136) Oracleアクションのテンプレートレンダリングトレースを読みやすく改善しました。

- [#13197](https://github.com/emqx/emqx/pull/13197) AWS S3データ統合で、Dashboard UIやコネクターAPI経由で提供されたTLS証明書およびキーの自動保存が行われない問題を修正しました。

- [#13227](https://github.com/emqx/emqx/pull/13227) 集約モードで動作するAWS S3 Sinkにおいて、設定の無効なキー・テンプレートがセットアップ時にエラーとして報告されず、後に回復困難なクラッシュを引き起こす問題を修正しました。

## 5.7.0

*リリース日: 2024-05-27*

### 強化

#### MQTT

耐久セッション機能を実装しました。これはMQTTの永続セッションおよびそのメッセージをディスクに永続化し、EMQXクラスター内の複数ノード間でセッションメタデータとMQTTメッセージを継続的にレプリケートします。これにより効果的なフェイルオーバーとリカバリーが実現され、サービス継続性と高可用性が向上し、システムの信頼性が強化されます。

EMQX耐久ストレージに関連するPrometheusメトリクスを追加しました：

- `emqx_ds_egress_batches`
- `emqx_ds_egress_batches_retry`
- `emqx_ds_egress_batches_failed`
- `emqx_ds_egress_messages`
- `emqx_ds_egress_bytes`
- `emqx_ds_egress_flush_time`
- `emqx_ds_store_batch_time`
- `emqx_ds_builtin_next_time`
- `emqx_ds_storage_bitfield_lts_counter_seek`
- `emqx_ds_storage_bitfield_lts_counter_next`
- `emqx_ds_storage_bitfield_lts_counter_collision`

注：これらのメトリクスはセッション永続化が有効な場合のみ表示されます。\
永続化されたメッセージ数もダッシュボードに追加されました。

耐久セッション機能の詳細は[MQTT耐久セッション](../guides/durability/durability_introduction.md)をご覧ください。

#### セキュリティ

- [#12947](https://github.com/emqx/emqx/pull/12947) JWT認証に新しい`disconnect_after_expire`オプションを追加しました。有効にすると、JWTトークンの有効期限切れ後にクライアントが切断されます。

  注意：これは破壊的変更です。このオプションはデフォルトで有効になっており、従来の動作（JWT有効期限切れ後も接続を維持）が変更されました。従来の動作を維持したい場合は、`disconnect_after_expire`を`false`に設定してください。

#### データ処理および統合

- [#12711](https://github.com/emqx/emqx/pull/12711) スキーマ検証機能を追加しました。この機能により、特定のトピックフィルターに対して検証が設定されると、パブリッシュされたメッセージに対して設定されたチェックが実行されます。検証に合格しない場合、メッセージは破棄され、設定に応じてクライアントが切断されることがあります。詳細は[スキーマ検証](../develop/data-integration/schema-validation.md)をご覧ください。

- [#12899](https://github.com/emqx/emqx/pull/12899) RocketMQデータ統合に名前空間およびキー配信戦略のサポートを追加しました。

- [#12671](https://github.com/emqx/emqx/pull/12671) ルールエンジンSQL言語に`unescape`関数を追加し、文字列内のエスケープシーケンス展開をサポートしました。SQL言語の文字列リテラルは従来`\n`や`\t`などのエスケープコードをサポートしていなかったため、より柔軟な文字列操作が可能になります。

- [#12898](https://github.com/emqx/emqx/pull/12898) IoTDBブリッジでiotdb 1.3.0およびバッチ挿入（batch_size/batch_time）オプションをサポートしました。

- [#12934](https://github.com/emqx/emqx/pull/12934) AWS S3アクションにCSV形式ファイル集約機能を追加しました。

#### 可観測性

- [#12827](https://github.com/emqx/emqx/pull/12827) ルールIDトレースフィルターを追加し、クライアントIDフィルターと併せてルールのトレースが可能になりました。テスト目的で、新しいHTTP APIエンドポイント（rules/:id/test）を使い、ルールを人工的に適用し、レンダリング後にアクションを停止することも可能です。

- [#12863](https://github.com/emqx/emqx/pull/12863) トレースログエントリをJSONオブジェクト形式でフォーマットできるようになりました。トレースパターン作成時にフォーマッターを`json`に設定してください。

- [#12844](https://github.com/emqx/emqx/pull/12844) CPU使用率およびアイドル統計値の精度が保持されない問題を修正し、PrometheusおよびOpenTelemetryのメトリクスで常に小数点以下2桁で保存されるようにしました。

#### 拡張性

- [#12872](https://github.com/emqx/emqx/pull/12872) クライアント属性機能を実装しました。これは各クライアントに対してキー・バリュー形式の追加プロパティを設定可能にするもので、MQTTクライアント接続情報（ユーザー名、クライアントID、TLS証明書など）や認証成功時のデータから生成・設定できます。これらのプロパティは認証、認可、データ統合、MQTT拡張機能で利用可能です。静的なクライアントIDより柔軟にビジネスシナリオに対応でき、開発効率と適応性を向上させます。

  **`client_attrs`の初期化**

  `client_attrs`フィールドは以下の`clientinfo`フィールドのいずれかから初期化できます：

  - `cn`：TLSクライアント証明書の共通名
  - `dn`：TLSクライアント証明書の識別名（Subject）
  - `clientid`：クライアントが提供するMQTTクライアントID
  - `username`：クライアントが提供するユーザー名
  - `user_property`：MQTT CONNECTパケットのUser-Propertyからプロパティ値を抽出

  **認証レスポンスによる拡張**

  認証レスポンスから`client_attrs`に属性をマージ可能です。対応する認証バックエンドは：

  - **HTTP**：HTTPレスポンスボディのJSONオブジェクト内の`client_attrs`フィールド
  - **JWT**：JWT内の`client_attrs`クレーム

  **認証・認可での利用**

  認証前に`client_attrs`が初期化されていれば、外部認証リクエストで利用可能です。例えば、HTTPサーバー向けリクエストテンプレート内で`${client_attrs.property1}`を使用できます。

  - 認可設定やリクエストテンプレート内で`client_attrs`を利用し、柔軟な制御が可能です。例：`acl.conf`で`{allow, all, all, ["${client_attrs.namespace}/#"]}`と記述し、`namespace`属性に基づく権限付与ができます。

  - 他の認可バックエンドでも`${client_attrs.namespace}`をリクエストテンプレート内で使用可能です。

  詳細は[クライアント属性](../develop/client-attributes/client-attributes.md)をご覧ください。

- [#12910](https://github.com/emqx/emqx/pull/12910) プラグイン設定管理とスキーマ検証を追加しました。スキーマにメタデータを注釈付けし、ダッシュボードのUIレンダリングを支援することも可能です。詳細は[プラグインテンプレート](https://github.com/emqx/emqx-plugin-template/pull/126)および[プラグインドキュメント](../guides/extensions/plugins.md)をご覧ください。

#### 運用・管理

<!-- 5.7ではGA準備中
- [#12798](https://github.com/emqx/emqx/pull/12798) ページネーションにページ番号ではなくカーソルを使う新しい`GET /api/v5/clients_v2` APIを追加しました。旧APIより効率的です。
-->

- [#12923](https://github.com/emqx/emqx/pull/12923) 組み込み認証データベースに誤ったフォーマットをインポートした際により具体的なエラーを返すようにしました。

- [#12940](https://github.com/emqx/emqx/pull/12940) `PUT /configs` APIに`ignore_readonly`引数を追加しました。

  これまでは、読み取り専用のルートキー（`cluster`、`rpc`、`node`）を含む生設定を送信すると400（BAD_REQUEST）が返されていました。

  今回の改善により、`PUT /configs?ignore_readonly=true`と呼び出すと、読み取り専用のルート設定キーは無視され、それ以外が適用されます。無視されたキーがある場合は情報レベルのログが記録されます。

  また、設定のHOCON構文エラー時に500を返していた問題を修正し、400（BAD_REQUEST）を返すようにしました。

- [#12957](https://github.com/emqx/emqx/pull/12957) macOS 14（Apple Silicon）およびUbuntu 24.04 Noble Numbat（LTS）向けパッケージのビルドを開始しました。

- [#12883](https://github.com/emqx/emqx/pull/12883) 耐久ストレージ管理のREST APIエンドポイントとCLIコマンドを追加しました。

  新RESTエンドポイント：

  - `/ds/sites`
  - `/ds/sites/:site`
  - `/ds/storages`
  - `/ds/storages/:ds`
  - `/ds/storages/:ds/replicas`
  - `/ds/storages/:ds/replicas/:site`

  新CLIコマンド：

  - `ds set_replicas`
  - `ds join`
  - `ds leave`

### バグ修正

#### セキュリティ

- [#12887](https://github.com/emqx/emqx/pull/12887) SASL SCRAMを用いたMQTT拡張認証を修正しました。

- [#12962](https://github.com/emqx/emqx/pull/12962) TLSクライアントがワイルドカード証明書に対してサーバーホスト名を検証できるようになりました。例えば、`*.example.com`証明書で`srv1.example.com`を検証可能です。

#### MQTT

- [#12996](https://github.com/emqx/emqx/pull/12996) `emqx_retainer`アプリケーションのプロセスリークを修正しました。保持メッセージ受信中のクライアント切断で発生していました。

- [#12855](https://github.com/emqx/emqx/pull/12855) クライアントの共有トピックのサブスクライブ/解除通知のシステムトピックメッセージが正しくシリアライズされない問題を修正しました。また、`/topics`エンドポイントの`$queue`共有トピックのフォーマットエラーも修正しました。

- [#12976](https://github.com/emqx/emqx/pull/12976) ソケット切断済みのセッションを引き継ぐ際に`client.disconnected`イベントが誤って発生する問題を修正しました。

#### データ処理および統合

- [#12653](https://github.com/emqx/emqx/pull/12653) ルールエンジン関数`bin2hexstr`が8で割り切れないビットサイズのビットストリングをサポートしました。これは`subbits`関数の戻り値として得られます。

- [#12657](https://github.com/emqx/emqx/pull/12657) ルールエンジンSQL言語で、配列リテラル内に定数や変数参照以外の任意の式を要素として指定可能に修正しました。

  例：

  ```bash
  select
  [21 + 21, abs(-abs(-2)), [1 + 1], 4] as my_array
  from "t/#"
  ```

<!-- これは新機能ではなく修正です

- [#12707](https://github.com/emqx/emqx/pull/12707) データベースに耐久クライアントセッションのIPとポートを保持するようにしました。
-->

- [#12932](https://github.com/emqx/emqx/pull/12932) HTTPアクションリクエストが503（Service Unavailable）を受け取った場合に失敗とマークされリトライされなかった問題を修正し、設定可能な回数リトライされるようにしました。

- [#12948](https://github.com/emqx/emqx/pull/12948) コネクター更新後に`Authorization`などの機密HTTPヘッダー値が`******`に置換される問題を修正しました。

- [#12895](https://github.com/emqx/emqx/pull/12895) DynamoDBコネクターおよびアクションの設定キーの不足を追加しました。

<!-- これは新機能ではなく修正です

- [#12950](https://github.com/emqx/emqx/pull/12950) スキーマ検証設定時に重複トピックを防止するバリデーションを追加しました。
-->

- [#13018](https://github.com/emqx/emqx/pull/13018) Postgres/Timescale/Matrixコネクターで接続切断時のログスパムを軽減しました。

- [#13118](https://github.com/emqx/emqx/pull/13118) ルールエンジンのテンプレートレンダリング性能を改善しました。

- [#12880](https://github.com/emqx/emqx/pull/12880) InfluxDBアクション設定で、タグセット値にリテラルの整数や浮動小数点数が含まれる場合にシリアライズが失敗する問題を修正し、タグセット値を正しく文字列として扱うようにしました。タグセットの詳細は[Line Protocol - Tag Set](https://docs.influxdata.com/influxdb/v2/reference/syntax/line-protocol/#tag-set)を参照してください。

#### 可観測性

- [#12765](https://github.com/emqx/emqx/pull/12765) 統計メトリクス`subscribers.count`および`subscribers.max`に共有サブスクライバーを含めるよう修正しました。以前は非共有サブスクライバーのみをカウントしていました。

#### 運用・管理

- [#12812](https://github.com/emqx/emqx/pull/12812) リソースのヘルスチェックをノンブロッキングにしました。これにより、リソースの更新や削除操作が長時間のヘルスチェックでブロックされなくなります。

- [#12830](https://github.com/emqx/emqx/pull/12830) チャンネル（アクション/ソース）のヘルスチェックをノンブロッキングにしました。これにより、アクション/ソースの更新や削除操作が長時間のヘルスチェックでブロックされなくなります。

<!-- これは新機能ではなく修正です

- [#12874](https://github.com/emqx/emqx/pull/12874) セッション再接続前にサブスクリプションが変更された場合の耐久メッセージ再生の整合性を確保：
  - 永続セッションは受信済みQoS2メッセージのinflightパケットIDを保存
  - 永続セッションと非永続セッション間の重複サブスクリプションの一貫性を保証
  - REST APIで永続サブスクリプションを一覧表示
-->

- [#12993](https://github.com/emqx/emqx/pull/12993) 不明なゾーンを含むリスナー設定更新APIの問題を修正しました。

  修正前は`{"zone": "unknown"}`のような不明ゾーンで更新を受け入れ、接続中の全クライアントがクラッシュしていました。修正後は不明ゾーン名で更新すると「Bad request」応答が返されます。

- [#13012](https://github.com/emqx/emqx/pull/13012) MQTTリスナーの`access_rules`設定を改善しました：

  * 無効なアクセスルール設定時にリスナーが不明瞭なエラーでクラッシュする問題を修正し、設定エラーとして処理します。

  * 複数ルールをカンマ区切りで1つの文字列にまとめて記述可能にしました（例："allow 10.0.1.0/24, deny all"）。

- [#13041](https://github.com/emqx/emqx/pull/13041) HTTP認証でPOSTメソッドの`content-type`ヘッダーが欠落している場合に、スタックトレース付きの読みにくい例外ではなく意味のあるエラーメッセージを出力するようにしました。

- [#13077](https://github.com/emqx/emqx/pull/13077) EMQXはコネクター起動・再起動時のみグローバル設定からアクション設定を読み込み、コネクター内に最新設定を保持するようにしました。以前はアクション設定の更新が反映されず、アクションを無効化・有効化しなければ旧設定で動作することがありました。

- [#13090](https://github.com/emqx/emqx/pull/13090) コネクターが無効化されている場合、アクションやソースの起動時にコネクター自体を起動しようとしないようにしました。

- [#12871](https://github.com/emqx/emqx/pull/12871) 避難中のノードの起動処理を修正しました。以前は避難停止せずに停止したノードが再起動できませんでした。

- [#12888](https://github.com/emqx/emqx/pull/12888) バックアップデータインポート後にライセンス関連設定が失われる問題を修正しました。

#### ゲートウェイ

- [#12902](https://github.com/emqx/emqx/pull/12902) MQTTメッセージのContent-typeをStompメッセージに渡すようにしました。

- [#12892](https://github.com/emqx/emqx/pull/12892) OCPPゲートウェイの下流BootNotification処理のエラーを修正しました。また、`gateways/ocpp/listeners`エンドポイントが現在の接続数を正しく返すように修正しました。

- [#12909](https://github.com/emqx/emqx/pull/12909) UDPリスナープロセスのエラーやクローズ時の処理を修正し、必要に応じてUDPリスナーが正常に停止・再起動されるようにしました。

- [#13001](https://github.com/emqx/emqx/pull/13001) syskeeperフォワーダーが接続喪失時に再接続しない問題を修正しました。

- [#13010](https://github.com/emqx/emqx/pull/13010) JT/T 808ゲートウェイで認証要求が失敗した際にREGISTER_ACKメッセージに正しく応答できない問題を修正しました。

## 5.6.1

*リリース日: 2024-04-18*

### バグ修正

- [#12759](https://github.com/emqx/emqx/pull/12759) スキーマ検証エラーでアップロードに失敗した無効なバックアップファイルをEMQXが自動的に削除するようになりました。これにより有効な設定ファイルのみが表示・保存され、システムの信頼性が向上します。

- [#12766](https://github.com/emqx/emqx/pull/12766) エラー理由`message_queue_too_long`を`mailbox_overflow`に名称変更しました。後者は対応する設定パラメータ`force_shutdown.max_mailbox_size`と整合しています。

- [#12773](https://github.com/emqx/emqx/pull/12773) HTTPクライアントライブラリをアップグレードしました。

  HTTPクライアントライブラリ（`gun-1.3`）が標準ポート（HTTP:80、HTTPS:443）に対して`Host`ヘッダーに`:portnumber`を誤って付加していたため、AWS LambdaやAlibaba Cloud HTTPゲートウェイなどの厳密な`Host`ヘッダーチェックで`InvalidCustomDomain.NotFound`や「指定されたCustomDomainが存在しない」エラーが発生していました。

- [#12802](https://github.com/emqx/emqx/pull/12802) `emqx ctl cluster leave`コマンドによるクラスターからのノード削除処理を改善しました。以前は`discovery_strategy`が`manual`以外の場合、ノードが停止していなければ誤って同じクラスターに再参加することがありました。今回の更新で`cluster leave`実行時にノードのクラスターディスカバリーが自動的に無効化され、再参加を防止します。再度有効化するには`emqx ctl discovery enable`を実行するかノードを再起動してください。

- [#12814](https://github.com/emqx/emqx/pull/12814) EMQXの`/clients/{clientid}/mqueue_messages`および`/clients/{clientid}/inflight_messages` APIのエラー処理を改善しました：

  - **内部タイムアウト**：重負荷時にInflightまたはMqueueメッセージの取得がデフォルト5秒タイムアウト内に完了しない場合、APIは500エラーと`{"code":"INTERNAL_ERROR","message":"timeout"}`を返し、追加のログを記録します。

  - **クライアントシャットダウン**：API呼び出し中にクライアント接続が切断された場合、APIは404エラーと`{"code": "CLIENT_SHUTDOWN", "message": "Client connection has been shutdown"}`を返します。これによりクライアント接続中断時のフィードバックが明確になります。

- [#12824](https://github.com/emqx/emqx/pull/12824) 統計メトリクス`subscribers.count`および`subscribers.max`に共有サブスクライバーを含めるよう修正しました。以前は非共有サブスクライバーのみをカウントしていました。

- [#12826](https://github.com/emqx/emqx/pull/12826) EMQXのソースデータ統合および保持メッセージのインポート機能の問題を修正しました。修正前は：

  - バックアップファイルに指定されたデータ統合ソース（`sources.mqtt`カテゴリの特定コネクターやQoS、トピック設定など）がインポートされていませんでした。

  - 保持メッセージの`mnesia`テーブルのインポートがサポートされていませんでした。

- [#12843](https://github.com/emqx/emqx/pull/12843) `emqx ctl cluster leave` コマンド実行後のレプリケータノードにおける `cluster_rpc_commit` トランザクションIDのクリーンアップ処理を修正しました。以前はこれらのトランザクションIDが適切にクリアされず、コアノードでの設定更新が妨げられていました。

- [#12882](https://github.com/emqx/emqx/pull/12882) EMQXデータ統合のRocketMQアクションにおいて、メッセージが正しく設定されたトピックにルーティングされるよう修正しました。以前は複数のアクションが単一のRocketMQコネクターを共有している場合、すべてのメッセージが最初のアクションで設定されたトピックに誤って送信されていました。この修正により、各トピックごとに異なるRocketMQワーカーセットを起動し、トピック間のメッセージ配送エラーを防止します。

- [#12885](https://github.com/emqx/emqx/pull/12885) EMQXのダッシュボード「モニタリング」メニュー内の「保持メッセージ」が表示されない問題を修正しました。

  「保持メッセージ」バックエンドAPIは `qlc` ライブラリを使用しています。この問題は、Dockerデプロイにおけるディレクトリ所有権の変更により、`qlc` ライブラリの `file_sorter` 関数が一時ファイル保存に書き込み不可の `/opt/emqx` ディレクトリを使用しようとしたために発生していました。

  本アップデートでは `/opt/emqx` ディレクトリの所有権を `emqx:emqx` に変更し、保持メッセージ取得を含むすべての必要な操作がアクセスエラーなく実行できるようにしました。

## 5.6.0

*リリース日: 2024-03-28*

### 強化点

- [#12326](https://github.com/emqx/emqx/pull/12326) セッション追跡機能を拡張し、登録履歴の監視が可能になりました。EMQXは、期限切れとなったセッションも含めてセッション登録の履歴を監視できます。`broker.session_history_retain` を設定することで、期限切れセッションの記録を指定期間保持します。

  - **セッション数API**: API `GET /api/v5/sessions_count?since=1705682238` を使用すると、指定したUNIXエポック秒以降にクラスター内でアクティブだったセッション数を取得できます。この機能はセッション活動の時間的分析に役立ちます。

  - **クラスターセッションゲージによるメトリクス拡張**: 新たに `cluster_sessions` ゲージメトリクスを追加し、クラスター内のセッション数をより正確に追跡可能にしました。このメトリクスはPrometheusにも統合されています。

    ```
    # TYPE emqx_cluster_sessions_count gauge
    emqx_cluster_sessions_count 1234
    ```

    注意：このメトリクスは概算値として扱ってください。データ収集と計算が非同期で行われるため、正確な値とは異なる場合があります。

- [#12398](https://github.com/emqx/emqx/pull/12398) ダッシュボード設定に `swagger_support` オプションを公開し、Swagger APIドキュメントの有効化・無効化が可能になりました。

- [#12467](https://github.com/emqx/emqx/pull/12467) クラスター検出にAAAA DNSレコードタイプのサポートを開始しました。

- [#12483](https://github.com/emqx/emqx/pull/12483) `emqx ctl conf cluster_sync tnxid ID` コマンドを `emqx ctl conf cluster_sync inspect ID` に名称変更しました。後方互換性のため `tnxid` は残していますが非推奨であり、5.7で削除予定です。

- [#12495](https://github.com/emqx/emqx/pull/12495) 新しいAWS S3コネクターとアクションを導入しました。

- [#12499](https://github.com/emqx/emqx/pull/12499) クライアントのバン機能を強化し、以下の拡張ルールを追加しました。

  * `clientid` を指定した正規表現にマッチさせるルール
  * クライアントの `username` を指定した正規表現にマッチさせるルール
  * クライアントのピアアドレスをCIDR範囲にマッチさせるルール

  **重要**: 個別の `clientid`、`username`、ホストに特化しない広範囲のマッチングルールを大量に適用すると、システム性能に影響を及ぼす可能性があります。最適なシステム効率を維持するため、これらの拡張バンルールは慎重に使用してください。

- [#12509](https://github.com/emqx/emqx/pull/12509) すべての認証器／認可ソースの順序を再設定するAPIを実装しました。

- [#12517](https://github.com/emqx/emqx/pull/12517) 設定ファイルで複数行文字列値をサポートするようにアップグレードしました。インデントを保持しつつ、`"""~` と `~"""` マーカーで囲むことで複雑な設定を構造的かつ明確に記述できます。例：

  ```
  rule_xlu4 {
    sql = """~
      SELECT
        *
      FROM
        "t/#"
    ~"""
  }
  ```
  詳細は [HOCON 0.42.0](https://github.com/emqx/hocon/releases/tag/0.42.0) のリリースノートを参照してください。

- [#12520](https://github.com/emqx/emqx/pull/12520) ログスロットリングを実装しました。この機能は、設定された時間ウィンドウ内でイベントの最初の発生のみを記録し、それ以降の同一イベントを抑制することで、システムへのログ過多を防ぎます。

  ログスロットリングは以下の重要かつ繰り返し発生しやすいログイベントに適用されます。

  - `authentication_failure`
  - `authorization_permission_denied`
  - `cannot_publish_to_topic_due_to_not_authorized`
  - `cannot_publish_to_topic_due_to_quota_exceeded`
  - `connection_rejected_due_to_license_limit_reached`
  - `dropped_msg_due_to_mqueue_is_full`

- [#12561](https://github.com/emqx/emqx/pull/12561) クライアントのインフライトおよびメッセージキュー（mqueue）メッセージ一覧を取得するHTTP APIを実装しました。これにより、メッセージキューやインフライトメッセージの詳細な監視と制御が可能になります。

  最初のデータチャンク取得例:
  - `GET /clients/{clientid}/mqueue_messages?limit=100`
  - `GET /clients/{clientid}/inflight_messages?limit=100`

  開始位置指定なしの最初のチャンク取得例:
  - `GET /clients/{clientid}/mqueue_messages?limit=100&position=none`
  - `GET /clients/{clientid}/inflight_messages?limit=100&position=none`

  次のチャンク取得例:
  - `GET /clients/{clientid}/mqueue_messages?limit=100&position={position}`
  - `GET /clients/{clientid}/inflight_messages?limit=100&position={position}`

  ここで `{position}` は前回レスポンスの `meta.position` フィールドの不透明な文字列トークンです。

  順序付けと優先度:

  - **メッセージキュー（mqueue）メッセージ**: キュー順（FIFO）かつ優先度の高い順に優先付けされます。デフォルトの優先度はすべて0です。
  - **インフライトメッセージ**: インフライトストレージへの挿入時刻の古い順に並びます。

- [#12590](https://github.com/emqx/emqx/pull/12590) ログメッセージから `mfa` メタデータを削除し、ログの明瞭性を向上させました。

- [#12641](https://github.com/emqx/emqx/pull/12641) テキストログフォーマッタのフィールド順序を改善しました。新しい順序は以下の通りです。

  `tag` > `clientid` > `msg` > `peername` > `username` > `topic` > [その他のフィールド]

- [#12670](https://github.com/emqx/emqx/pull/12670) エンドポイント `/monitor_current` および `/monitor_current/nodes/:node` に `shared_subscriptions` フィールドを追加しました。

- [#12679](https://github.com/emqx/emqx/pull/12679) DockerイメージのベースをDebian 11からDebian 12にアップグレードしました。

- [#12700](https://github.com/emqx/emqx/pull/12700) bytesizeのhoconフィールドで "b" と "B" 単位のサポートを開始しました。

  例えば、以下の3つのフィールドはいずれも1024バイトの値を持ちます。

  ```
  bytesize_field = "1024b"
  bytesize_field2 = "1024B"
  bytesize_field2 = 1024
  ```

- [#12719](https://github.com/emqx/emqx/pull/12719) `/clients` APIが複数の `clientid` および `username` の同時クエリに対応し、より柔軟で強力なクライアント接続監視が可能になりました。さらに、APIレスポンスに含めるクライアント情報フィールドのカスタマイズ機能も追加されました。

  複数クライアント/ユーザー名クエリ例:

  - 複数クライアントIDのクエリ: `/clients?clientid=client1&clientid=client2`
  - 複数ユーザー名のクエリ: `/clients?username=user11&username=user2`
  - 複数クライアントIDとユーザー名の組み合わせ: `/clients?clientid=client1&clientid=client2&username=user1&username=user2`

  レスポンスフィールド選択例:

  - すべてのフィールドを含める: `/clients?fields=all` （`fields` パラメータ省略時も全フィールドが返されます）
  - 特定のフィールドのみ指定: `/clients?fields=clientid,username`

- [#12330](https://github.com/emqx/emqx/pull/12330) Cassandraブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12353](https://github.com/emqx/emqx/pull/12353) OpenTSDBブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12376](https://github.com/emqx/emqx/pull/12376) Kinesisブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12386](https://github.com/emqx/emqx/pull/12386) GreptimeDBブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12423](https://github.com/emqx/emqx/pull/12423) RabbitMQブリッジをコネクター、アクション、ソースに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12425](https://github.com/emqx/emqx/pull/12425) ClickHouseブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12439](https://github.com/emqx/emqx/pull/12439) Oracleブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12449](https://github.com/emqx/emqx/pull/12449) TDEngineブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12488](https://github.com/emqx/emqx/pull/12488) RocketMQブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12512](https://github.com/emqx/emqx/pull/12512) HStreamDBブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされますが、設定に新しいフィールドが追加されているため手動アップグレードを推奨します。

- [#12543](https://github.com/emqx/emqx/pull/12543) DynamoDBブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12595](https://github.com/emqx/emqx/pull/12595) Kafka Consumerブリッジをコネクターとソースに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12619](https://github.com/emqx/emqx/pull/12619) Microsoft SQL Serverブリッジをコネクターとアクションに分割しました。ブリッジHTTP APIとの後方互換性を維持し、設定は自動でアップグレードされます。

- [#12381](https://github.com/emqx/emqx/pull/12381) 新しいSQL関数を追加しました：`map_keys()`, `map_values()`, `map_to_entries()`, `join_to_string()`, `join_to_sql_values_string()`, `is_null_var()`, `is_not_null_var()`。

  詳細と使用方法は [組み込みSQL関数](../develop/data-integration/rule-sql-builtin-functions.md) のドキュメントを参照してください。

- [#12427](https://github.com/emqx/emqx/pull/12427) Kafkaデータ統合で使用可能なKafkaパーティション数の上限を指定できる機能を導入しました。

- [#12577](https://github.com/emqx/emqx/pull/12577) GCP PubSub ProducerおよびConsumerコネクターの `service_account_json` フィールドをJSONエンコード文字列として設定可能に更新しました。従来のHOCONマップ形式も引き続きサポートされていますが推奨されません。

- [#12581](https://github.com/emqx/emqx/pull/12581) スキーマレジストリにJSONスキーマを追加しました。

  JSONスキーマは [Draft 03](http://tools.ietf.org/html/draft-zyp-json-schema-03)、[Draft 04](http://tools.ietf.org/html/draft-zyp-json-schema-04)、[Draft 05](https://datatracker.ietf.org/doc/html/draft-wright-json-schema-00) をサポートします。

- [#12602](https://github.com/emqx/emqx/pull/12602) IoTDBコネクターのヘルスチェックを強化し、単なるソケット接続確認ではなく `ping` APIを使用するようにしました。

- [#12336](https://github.com/emqx/emqx/pull/12336) 非同期タスク管理を改善し、チャネルのクリーンアップ処理を専用プールに分離しました。これにより高レイテンシ環境でのチャネルクリーンアップが他の非同期処理（例：ルートクリーンアップ）の効率を阻害しないようになりました。

- [#12725](https://github.com/emqx/emqx/pull/12725) 利用可能なソースタイプ一覧を取得するREST APIを実装しました。

- [#12746](https://github.com/emqx/emqx/pull/12746) `username` ログフィールドを追加しました。MQTTクライアントが空でないユーザー名で接続している場合、ログやトレースに `username` フィールドが含まれます。

- [#12785](https://github.com/emqx/emqx/pull/12785) ログハンドラに `timestamp_format` 設定オプションを追加しました。設定可能な値は以下の通りです。

  - `auto`: 使用中のログフォーマッタに応じて自動判別。テキストフォーマッタは `rfc3339`、JSONフォーマッタは `epoch` を使用。
  - `epoch`: マイクロ秒精度のUnixエポック形式。
  - `rfc3339`: RFC3339準拠の日時文字列形式（例：`2024-03-26T11:52:19.777087+00:00`）。

- [#12417](https://github.com/emqx/emqx/pull/12417) MQTTメッセージの有効期限を設定ファイルで指定可能にしました。詳細は `mqtt.conf.example` の `message_expiry_interval` 設定説明を参照してください。

### バグ修正

- [#11868](https://github.com/emqx/emqx/pull/11868) セッションテイクオーバー後に遺言メッセージがパブリッシュされない問題を修正しました。

- [#12347](https://github.com/emqx/emqx/pull/12347) MQTTイグレスデータブリッジのRule SQL処理で、データが不完全またはブリッジ設定のプレースホルダーが欠落している場合でも、メッセージが常に有効な形式でレンダリングされるように修正しました。これにより、以前は無効と判断され破棄されていたメッセージの誤判定を防止します。

  `payload` と `topic` テンプレート内の未定義変数は、文字列 `undefined` の代わりに空文字列としてレンダリングされます。

- [#12472](https://github.com/emqx/emqx/pull/12472) ローリングアップグレード中に `/api/v5/actions/` および `/api/v5/sources/` エンドポイントの一部読み取り操作で `500` エラーが発生する問題を修正しました。

- [#12492](https://github.com/emqx/emqx/pull/12492) MQTT v5クライアント向けの `CONNACK` メッセージに `Receive-Maximum` プロパティを返すようにしました。クライアントの `Receive-Maximum` 設定とサーバーの `max_inflight` 設定の最小値を、許可される未アックメッセージ数の上限として考慮します。以前は決定値が `CONNACK` に返されていませんでした。

  注意：この強化APIレスポンスでは、切断済みセッションを含むため、クライアント総数が実際より多く報告される既知の問題があります。

- [#12505](https://github.com/emqx/emqx/pull/12505) Kafkaプロデューサークライアント `wolff` をバージョン1.10.1から1.10.2にアップグレードしました。最新バージョンは各コネクターで長時間持続するメタデータ接続を維持し、アクションおよびコネクターのヘルスチェック時の接続確立頻度を削減し、EMQXの性能を向上させます。

- [#12513](https://github.com/emqx/emqx/pull/12513) 複数のログ洪水イベントのログレベルを `warning` から `info` に変更しました。

- [#12530](https://github.com/emqx/emqx/pull/12530) `frame_too_large` イベントおよび不正な `CONNECT` パケット解析失敗時のエラー報告を改善し、トラブルシューティングに役立つ追加情報を提供するようにしました。

- [#12541](https://github.com/emqx/emqx/pull/12541) DNSレコードによるautoclusterの設定検証を追加し、`node.name` と `cluster.discover_strategy` の互換性を保証しました。特に `dns` 戦略で `a` または `aaaa` レコードタイプを使用する場合、すべてのノードは（静的な）IPアドレスをホスト名として使用する必要があります。

- [#12566](https://github.com/emqx/emqx/pull/12566) REST APIキーのブートストラップファイルを改善しました。

  - ファイル内の空行をスキップし、以前のエラー発生を解消。
  - ブートストラップファイルで指定されたAPIキーは最高優先度を持ち、既存キーと競合する場合は古いキーを自動削除し、ブートストラップキーが確実に有効になるようにしました。

- [#12646](https://github.com/emqx/emqx/pull/12646) ルールエンジンの日時文字列パーサーの問題を修正しました。以前は秒単位精度の日時文字列のみタイムゾーン調整が有効でしたが、今回の修正で正しく動作します。

- [#12652](https://github.com/emqx/emqx/pull/12652) ドキュメントには記載されていたが実装されていなかった4および5パラメータの `subbits` 関数を追加しました。

- [#12663](https://github.com/emqx/emqx/pull/12663) Prometheusエンドポイント `/prometheus/stats` で取得可能な `emqx_vm_cpu_use` と `emqx_vm_cpu_idle` メトリクスが、OS起動以来の平均CPU使用率を誤って示していた問題を修正しました。現在のCPU使用率とアイドル率を正確に反映します。

- [#12668](https://github.com/emqx/emqx/pull/12668) SQL関数 `date_to_unix_ts()` を `calendar:datetime_to_gregorian_seconds/1` を用いてリファクタリングし、入力日時フォーマットの検証も追加しました。

- [#12672](https://github.com/emqx/emqx/pull/12672) ノード起動時のブート構成生成処理を改良し、`{data_dir}/configs/cluster.hocon` と `etc/emqx.conf` を同時に読み込み、`emqx.conf` の設定を優先するようにしました。これによりダッシュボードでのログ設定変更が遅れて適用される問題を解消し、一部ログセグメントファイルの消失を防ぎます。

- [#12696](https://github.com/emqx/emqx/pull/12696) アクションまたはソースの再接続試行時に誤ったエラーメッセージがHTTP APIで返される問題を修正しました。

- [#12714](https://github.com/emqx/emqx/pull/12714) Prometheus APIの `/prometheus/stats` エンドポイントで報告される複数のメトリクスの不正確さを修正しました。対象メトリクスは以下の通りです。

  - `emqx_cluster_sessions_count`
  - `emqx_cluster_sessions_max`
  - `emqx_cluster_nodes_running`
  - `emqx_cluster_nodes_stopped`
  - `emqx_subscriptions_shared_count`
  - `emqx_subscriptions_shared_max`

  また、`/stats` エンドポイントの `subscriptions.shared.count` と `subscriptions.shared.max` フィールドが、クライアントの切断やShared-Subscriptionの解除後に即時更新されない問題も修正しました。

- [#12390](https://github.com/emqx/emqx/pull/12390) クラスター参加処理中に `/license` APIリクエストがクラッシュする問題を修正しました。

- [#12411](https://github.com/emqx/emqx/pull/12411) Cassandraデータ統合で `int` カラムに `null` 値が `1853189228` として挿入されるバグを修正しました。

- [#12522](https://github.com/emqx/emqx/pull/12522) Kafkaブートストラップホストの解析処理を改善し、カンマ後のスペースを除外するようにしました。これにより接続タイムアウトやDNS解決失敗の原因となる不正なホストエントリを防ぎます。

- [#12656](https://github.com/emqx/emqx/pull/12656) GCP PubSub Producerアクション作成時にトピックの存在確認を行い、トピックが存在しないか権限不足の場合に失敗通知を返すようにしました。

- [#12678](https://github.com/emqx/emqx/pull/12678) DynamoDBコネクターの接続失敗時に原因を明確に報告するよう改善しました。

- [#12681](https://github.com/emqx/emqx/pull/12681) RocketMQブリッジ／アクションへのメッセージ送信時に秘密情報がデバッグレベルのログに記録されるセキュリティ問題を修正しました。

- [#12715](https://github.com/emqx/emqx/pull/12715) イングレスデータ統合ソースのコネクターにアクティブなチャネルがある場合、設定更新時に発生するクラッシュを修正しました。

- [#12767](https://github.com/emqx/emqx/pull/12767) 5.0.1から5.5.1へのアップグレード時にKafka Producer設定が原因で失敗する問題を修正しました。Kafka Producer設定をEMQX 5.5.1以降の新しいアクションおよびコネクター設定形式に正しく変換します。

- [#12768](https://github.com/emqx/emqx/pull/12768) EMQX 5.4.0以降で、特に5.4.0未満からのローリングアップグレード時に発生する起動失敗問題を修正しました。これはv1およびv2ルーティングテーブルが空の場合のルーティングスキーマ初期化に関連します。

  起動時にローカルのルーティングテーブルが空の場合、ノードはデフォルトでv2テーブルを使う代わりにクラスター全体で使用中のルーティングスキーマバージョンを取得しようとします。これにより混在バージョンのクラスターでの競合やルーティングストレージスキーマの乖離を軽減します。

  もし実行中のクラスターで競合が検出された場合、EMQXはログにクリティカルレベルのエラーメッセージとして手動解決手順を記録します。同様のエラーメッセージと手順は標準エラーにも出力され、ログハンドラ未設定時でも見逃されません。

- [#12786](https://github.com/emqx/emqx/pull/12786) レプリカントノードが異なるEMQXアプリケーションバージョンのコアノードに接続することを防ぐ厳格なチェックを追加しました。このチェックにより、ローリングアップグレード中は少なくとも1つのコアノードが同一リリースバージョンで稼働している場合にのみレプリカントノードが動作可能になります。

## 5.5.1

*リリース日: 2024-03-06*

### 強化点

- [#12497](https://github.com/emqx/emqx/pull/12497) MongoDBコネクターの性能を改善し、データベースとのやり取りを効率化しました。この改善はMongoDB Erlangドライバーのアップデート（[mongodb-erlang PR](https://github.com/emqx/mongodb-erlang/pull/41)）にも支えられています。

### バグ修正

- [#12471](https://github.com/emqx/emqx/pull/12471) EMQX 5.0.2からのアップグレード時にデータ統合設定が正しく読み込まれない問題を修正しました。

- [#12598](https://github.com/emqx/emqx/pull/12598) HTTP API経由で共有トピックフィルターのサブスクライブおよびアンサブスクライブができない問題を修正しました。

  対象API:

  - `/clients/:clientid/subscribe`
  - `/clients/:clientid/subscribe/bulk`
  - `/clients/:clientid/unsubscribe`
  - `/clients/:clientid/unsubscribe/bulk`

- [#12601](https://github.com/emqx/emqx/pull/12601) LDAPドライバーのログが記録されない問題を修正し、すべてのログを `info` レベルで記録するようにしました。

- [#12606](https://github.com/emqx/emqx/pull/12606) 指定されたSSL証明書ファイルが存在しない場合にPrometheus APIがクラッシュする問題を修正しました。証明書ファイルが存在しない場合、`emqx_cert_expiry_at` メトリクスは0を返します。

- [#12608](https://github.com/emqx/emqx/pull/12608) IoTDBアクションでクエリデータに `payload` フィールドがない場合に発生する `function_clause` エラーを修正しました。

- [#12610](https://github.com/emqx/emqx/pull/12610) LDAPコネクターへの接続が一定時間後に予期せず切断される問題を修正しました。

- [#12620](https://github.com/emqx/emqx/pull/12620) HTTPサーバーコネクターの `debug` レベルログから認証・認可情報を含むHTTPヘッダーの機密情報をマスクし、セキュリティリスクを軽減しました。

- [#12632](https://github.com/emqx/emqx/pull/12632) ルールエンジンのSQL組み込み関数 `date_to_unix_ts` がうるう年の3月1日以降の日付で誤った結果を返す問題を修正しました。

## 5.5.0

*リリース日: 2024-02-01*

### 強化点

- [#12085](https://github.com/emqx/emqx/pull/12085) EMQXをOTPバージョン26.1.2-2に対応させました。注意：Dockerイメージは引き続きOTP 25.3.2でビルドされています。

- [#12189](https://github.com/emqx/emqx/pull/12189) EMQX JWT認証のACLクレーム形式を拡張し、ファイルベースのACLルールに近い配列構造をサポートしました。

  例:

  ```json
  [
  {
    "permission": "allow",
    "action": "pub",
    "topic": "${username}/#",
    "qos": [0, 1],
    "retain": true
  },
  {
    "permission": "allow",
    "action": "sub",
    "topic": "eq ${username}/#",
    "qos": [0, 1]
  },
  {
    "permission": "deny",
    "action": "all",
    "topics": ["#"]
  }
  ]
  ```

  新形式ではマッチしない場合に自動的に拒否されず、認可チェーン内の他の認可器に処理が進みます。チェーン全体でマッチしない場合は `authorization.no_match` のデフォルト許可設定が適用されます。

- [#12267](https://github.com/emqx/emqx/pull/12267) `cluster/:node/invite` インターフェースに新たに `timeout` パラメータを追加し、デフォルトの5秒タイムアウトによるHTTP API呼び出しタイムアウト問題を解決しました。

  また、非同期でノード招待を行う `/cluster/:node/invite_async` APIと、参加状況を確認する `cluster/invitation` APIを追加しました。

- [#12272](https://github.com/emqx/emqx/pull/12272) EMQXの `retain` APIを更新しました。

  - すべての保持メッセージを削除する新API `DELETE /retainer/messages` を追加。
  - API `GET /retainer/messages` にオプションのトピックフィルターパラメータ `topic` を追加。例：`topic=t/1` により特定トピックの保持メッセージ取得が効率化。

- [#12277](https://github.com/emqx/emqx/pull/12277) トピック名による遅延メッセージ削除API `mqtt/delayed/messages/:topic` を追加しました。

- [#12278](https://github.com/emqx/emqx/pull/12278) REST APIのページネーション最大サイズを `3000` から `10000` に引き上げました。

- [#12289](https://github.com/emqx/emqx/pull/12289) 認可キャッシュで特定トピックを除外可能にしました。指定したトピックやトピックフィルターでは認可キャッシュを生成せず、常にリアルタイムで権限チェックを行います。設定は `authorization.cache.excludes` またはダッシュボードから行えます。

- [#12329](https://github.com/emqx/emqx/pull/12329) `broker.routing.batch_sync` 設定を追加し、グローバルルーティングテーブルへのサブスクリプション同期をバッチ処理専用プールで行うことで、ネットワークレイテンシによる遅延を軽減し、クラスター内のレプリカノードとコアノード間の同期高速化とブローカープール負荷軽減を実現しました。

- [#12333](https://github.com/emqx/emqx/pull/12333) アクションとコネクターに `tags` フィールドを追加しました。`description` フィールド同様、フィルタリングやグルーピングのための注釈として利用可能です。

- [#12072](https://github.com/emqx/emqx/pull/12072) GreptimeDBデータ統合で非同期データ書き込みをサポートし、性能を向上させました。

- [#12194](https://github.com/emqx/emqx/pull/12194) Kafkaプロデューサーの性能を改善しました。

- [#12247](https://github.com/emqx/emqx/pull/12247) InfluxDBブリッジをコネクターとアクションAPIで利用可能に分割しました。旧ブリッジAPIとの後方互換性を維持しています。

- [#12299](https://github.com/emqx/emqx/pull/12299) 観測性向上のためメトリクスを拡充しました。

  モニターAPI:
  - `/api/v5/monitor_current` に `retained_msg_count` フィールドを追加。
  - `/api/v5/monitor_current` に `license_quota` フィールドを追加。
  - `/api/v5/monitor_current/nodes/{node}` に `retained_msg_count`、`license_quota`、`node_uptime` フィールドを追加。

  Prometheus API:
  - `/api/v5/prometheus/stats` にTLSリスナー証明書期限とライセンス期限を示す `emqx_cert_expiry_at` と `emqx_license_expiry_at` を追加。
  - `/api/v5/prometheus/auth` エンドポイントを追加し、すべての認証器・認可器の実行回数と稼働状況を提供。
  - `/api/v5/prometheus/data_integration` エンドポイントを追加し、すべてのルール、アクション、コネクターの実行回数と状態を提供。

  制限:
  Prometheusプッシュゲートウェイは `/api/v5/prometheus/stats?mode=node` の内容のみサポート。

  詳細はSwagger APIドキュメントを参照してください。

- [#12196](https://github.com/emqx/emqx/pull/12196) ルートクリーンアップ時のネットワーク効率を改善しました。

  以前はノードダウン時に他のすべてのノード間で対象ノードへのルート削除操作が個別に交換されていましたが、変更後は1回の「マッチして削除」操作のみを交換し、ネットワークパケット数とクラスター間ネットワーク負荷を大幅に削減します。

  特にレイテンシが高い地理分散型EMQX環境で効果的です。

- [#12354](https://github.com/emqx/emqx/pull/12354) データ統合の同時作成・更新をサポートし、バックアップファイルのインポートなどの操作速度を大幅に向上させました。

- [#12396](https://github.com/emqx/emqx/pull/12396) `authentication/:id/import_users` インターフェースのユーザーインポート機能を強化しました。

  - 平文パスワードユーザーの簡易インポート用に新パラメータ `?type=plain` を追加。
  - HTTP BodyのJSON形式送信をサポートし、従来のCSVファイルの `multipart/form-data` のみ対応から拡張。

- [#11902](https://github.com/emqx/emqx/pull/11902) 一方向Nari SysKeeper 2000ネットワーク分離ゲートウェイを通じたMQTTメッセージブリッジング機能を強化しました。

- [#12388](https://github.com/emqx/emqx/pull/12388) QUICリスナーでグローバル接続数ではなくリスナーごとの接続数を表示するようにしました。

- [#12325](https://github.com/emqx/emqx/pull/12325) QUICリスナーが既存接続を切断せずにリスナーのバインディングをリロード可能になりました。

- [#12274](https://github.com/emqx/emqx/pull/12274) QUIC MQTTリスナーのTLS設定を動的に更新可能にし、更新失敗時は前のTLS設定にロールバックするフェイルセーフ機構を実装しました。

- [#12348](https://github.com/emqx/emqx/pull/12348) Elasticsearchとのデータ統合をサポートしました。

### バグ修正

- [#12232](https://github.com/emqx/emqx/pull/12232) ノード強制クラスタ離脱後にクラスタコミットログテーブルが削除されない問題を修正しました。

- [#12243](https://github.com/emqx/emqx/pull/12243) グローバルルーティング状態の不整合を引き起こす微妙な競合状態を修正しました。

- [#12269](https://github.com/emqx/emqx/pull/12269) `/clients` インターフェースのクエリ文字列検証失敗時に、より詳細なエラーメッセージと400ステータスを返すよう改善し、従来の500エラーを回避しました。

- [#12285](https://github.com/emqx/emqx/pull/12285) CoAPゲートウェイでパラメータ名の短縮をサポートし、データグラムサイズをわずかに削減しました。例：`clientid=bar` を `c=bar` と記述可能。

- [#12303](https://github.com/emqx/emqx/pull/12303) リテーナーのメッセージインデックスを修正し、ワイルドカードサブスクリプションのクライアントが関連しない保持メッセージを受け取る問題を解消しました。

- [#12305](https://github.com/emqx/emqx/pull/12305) `emqx_cm` に不完全なクライアント／接続情報が渡される問題を修正し、内部不整合やメモリ使用量、ノード避難操作への影響を防止しました。

- [#12306](https://github.com/emqx/emqx/pull/12306) HTTP API経由でパスワードパラメータを更新後にコネクターの接続テストが正常に動作しない問題を修正しました。

- [#12359](https://github.com/emqx/emqx/pull/12359) 特定のデータブリッジ設定ノード再起動時にエラーメッセージが発生し、ブリッジが失敗状態になる問題を修正しました。手動再起動が不要になります。

- [#12404](https://github.com/emqx/emqx/pull/12404) 大量メッセージフローのデータ統合再起動時にデータ統合メトリクス収集が停止する問題を修正しました。

- [#12282](https://github.com/emqx/emqx/pull/12282) MySQLブリッジ作成失敗時のHTTP APIエラー応答を改善し、未定義カラムを含むMySQL Sink削除問題も修正しました。

- [#12291](https://github.com/emqx/emqx/pull/12291) 機密パラメータを含む設定更新時にクラスタ設定ファイルに `"******"` の文字列が残る不整合を修正しました。

- [#12301](https://github.com/emqx/emqx/pull/12301) InfluxDBのラインプロトコルで数値リテラルが文字列型として保存される問題を修正しました。

- [#12317](https://github.com/emqx/emqx/pull/12317) MongoDBアクションスキーマから未対応の `resource_opts.batch_size` フィールドを削除しました。

## 5.4.1

*リリース日: 2024-01-09*

### 強化点

- [#12261](https://github.com/emqx/emqx/pull/12261) IoTDBブリッジをコネクターとアクションAPIで利用可能に分割しました。旧ブリッジAPIとの後方互換性を維持しています。

### バグ修正

- [#12234](https://github.com/emqx/emqx/pull/12234) EMQX 5.4.0以前の `emqx.conf` に定義されたOpen Telemetry設定の互換性問題を解消し、最新EMQXリリースとの統合を円滑にしました。

- [#12236](https://github.com/emqx/emqx/pull/12236) MQTTブローカーデータ統合のクライアントID生成をMQTT 3.1仕様の23バイト制限に準拠させました。クライアントIDはユーザー指定のコネクター名を接頭辞とし、ノード名SHAハッシュの最初の8バイトとプールメンバーIDを続けます。23バイトを超える場合は追加のSHAハッシュと23文字への切り詰めを行います。

- [#12238](https://github.com/emqx/emqx/pull/12238) EMQX 5.3.2のHTTPアクション機能で導入されたエラーフォーマット設定との互換性問題を解決しました。

- [#12240](https://github.com/emqx/emqx/pull/12240) `/file_transfer` APIの応答で時間単位の変換（例：`1h` → 秒）を行わず、元の生の設定値を返すように変更しました。他の取得APIとの整合性を保ちます。

- [#12241](https://github.com/emqx/emqx/pull/12241) S3 APIの追加HTTPヘッダー設定がS3ストレージバックエンドのファイル転送を妨げるバグを修正しました。

- [#12246](https://github.com/emqx/emqx/pull/12246) Dockerでデフォルト公開されていたポート11883を廃止し、Helmチャートからも削除しました。

- [#12249](https://github.com/emqx/emqx/pull/12249) `/configs` APIで読み取り専用設定値の変更を試みた際に応答メッセージが文字化けする問題を修正しました。

- [#12250](https://github.com/emqx/emqx/pull/12250) `file_transfer` 設定の `secret_access_key` がマスク文字列（`*****`）に誤って更新される問題を修正し、元のキー値を保持します。

- [#12256](https://github.com/emqx/emqx/pull/12256) パスワードなしのMySQLリソース接続確立を妨げる問題を修正しました。

- [#12264](https://github.com/emqx/emqx/pull/12264) EMQX 5.4レプリカノードが5.4未満のコアノードとクラスター結合できない問題をローリングアップグレード時に修正しました。

## 5.4.0

*リリース日: 2023-12-23*

### 強化点

- [#12114](https://github.com/emqx/emqx/pull/12114) ClientInfoに `peerport` フィールドを追加しました。ExHookのメッセージ `ClientInfo` と `ConnInfo` にも `peerport` フィールドを追加しました。

- [#11884](https://github.com/emqx/emqx/pull/11884) Prometheus APIと設定を改良しました。

  - 関連設定をグループ化して可読性と保守性を向上。
  - スクレイプAPIエンドポイントのベーシック認証用に `enable_basic_auth` 設定を追加しセキュリティを強化。
  - 後方互換性を維持しつつコードをリファクタリング。

- [#11896](https://github.com/emqx/emqx/pull/11896) ブリッジのパスワード、トークン、シークレットキーなどの機密認証フィールドをファイルシステムのファイルとして安全に参照可能にする機能を追加しました。設定ファイル内で特別な `file://` プレフィックスを使って参照できます。

- [#11921](https://github.com/emqx/emqx/pull/11921) Open Telemetryログハンドラーを導入しました。これにより、ログイベントをOpen Telemetryログデータモデルに合わせてフォーマットできるようになりました。このハンドラーは、フォーマット済みのログイベントを設定されたOpen Telemetryコレクターやバックエンドにエクスポートすることを可能にし、ログ管理および統合機能を強化します。

- [#11935](https://github.com/emqx/emqx/pull/11935) デフォルトで新しい`v2`ルーティングストアスキーマに切り替えました。新スキーマは、特に共通のワイルドカードプレフィックスを共有するトピックフィルターへの同時サブスクライブがあるシナリオで、サブスクリプションとルーティングのパフォーマンスを向上させます。ただし、メモリ使用量が若干増加します。このスキーマは別のインデックスを不要にし、以前のバージョンでまれに発生していたルーティング状態の不整合が起こらなくなります。

  クラスターを旧バージョンからローリングアップグレードする場合、完全なクラスター（非ローリング）再起動が行われるまで`v1`ストアが継続して使用されます。

  ユーザーは`broker.routing.storage_schema`オプションを`v1`に設定することで以前のスキーマを選択可能ですが、これもクラスターの完全な非ローリング再起動が必要です。

- [#11984](https://github.com/emqx/emqx/pull/11984) Open Telemetry分散トレーシング機能を実装しました。

- [#12017](https://github.com/emqx/emqx/pull/12017) 設定およびユーザーデータのインポート・エクスポート専用のREST APIを実装しました。

- [#12040](https://github.com/emqx/emqx/pull/12040) QUICプロトコルスタックをアップグレードしました。

- [#12201](https://github.com/emqx/emqx/pull/12201) TCP/SSL/WS/WSS MQTTリスナー構成のホットアップデートをサポートしました。この機能により、リスナーの再起動やクライアントの切断なしにほとんどの構成パラメータを変更可能です。ただし、以下の制限があります：

  - TCP/SSLリスナーでは、以下のパラメータ変更にはリスナーの再起動とクライアントの再接続が必要です：

    - `bind`
    - `tcp_options.backlog`

  - WS/WSS（WebSocket）リスナーでは、以下のトランスポート関連パラメータを変更するとリスニングソケットが再オープンされますが、確立済みの接続は切断されません。
    - `bind`
    - `tcp_options.*`
    - `ssl_options.*`

- [#11608](https://github.com/emqx/emqx/pull/11608) LDAPバインド操作を新しい認証方式として統合し、より柔軟かつ安全なユーザー認証を提供しました。

- [#11766](https://github.com/emqx/emqx/pull/11766) REST APIの予備的なロールベースアクセス制御（RBAC）を実装しました。このバージョンでは3つの事前定義ロールがあります：

  - 管理者（Administrator）：すべてのリソースにアクセス可能。

  - ビューアー（Viewer）：リソースおよびデータの閲覧のみ可能で、REST APIのすべてのGETリクエストに対応。

  - パブリッシャー（Publisher）：MQTTメッセージのパブリッシュに特化し、メッセージパブリッシュ関連のエンドポイントのみアクセス可能。

- [#11773](https://github.com/emqx/emqx/pull/11773) 監査ログ管理のためのダッシュボードサポートを実装しました。ユーザーはこのページで、デバイスのキックアウト、ルールの作成・削除などEMQXデバイスやデータに対するすべての変更操作を確認できます。

- [#11778](https://github.com/emqx/emqx/pull/11778) Microsoft Entra Identity（旧Azure Active Directory）をSAMLシングルサインオン（SSO）プロセスに統合しました。

- [#11811](https://github.com/emqx/emqx/pull/11811) REST APIキーのブートストラップファイルのフォーマットを改善し、ロール付きのキー初期化をサポートしました。

  新しい形式は`api_key:api_secret:role`です。

  `role`は省略可能で、デフォルトは`administrator`です。

- [#11852](https://github.com/emqx/emqx/pull/11852) GB/T 32960ゲートウェイを導入し、車両がGBT32960車載ネットワークプロトコルを介してEMQXに接続可能になりました。

- [#11883](https://github.com/emqx/emqx/pull/11883) JT/T808ゲートウェイを導入し、車両がJT/T 808車載ネットワークプロトコルを介してEMQXに接続可能になりました。

- [#11885](https://github.com/emqx/emqx/pull/11885) 電気自動車（EV）充電ステーション向けのOCPPゲートウェイを導入し、OCPP（Open Charge Point Protocol）を通じてEMQXにアクセス可能になりました。

- [#11971](https://github.com/emqx/emqx/pull/11971) `/api/v5/load_rebalance/availability_check`をパブリック化し、認証不要にしました。これによりロードバランサーの設定が簡素化されます。

  また、待機ヘルスチェックフェーズ中のリバランス／避難プロセスの優雅性を向上させました。このフェーズ中は、退避対象ノードへの接続が禁止されなくなりました。
  このフェーズでは、ロードバランサーがすべてのノードを不健康とマークしているか不明なため、接続禁止は複数回の再接続失敗を引き起こす可能性がありました。

- [#12013](https://github.com/emqx/emqx/pull/12013) データブリッジ設計をコネクターとアクション（シンク）に分割しました。コネクターは外部システムとの統合管理に使用され、複数のアクションで再利用可能です。アクションはデータ処理方法の設定に用いられます。この設計により柔軟性とスケーラビリティが向上し、データ統合の設定と管理が明確になります。

  調整されたデータブリッジにはPostgreSQL、Timescale、Matrixが含まれ、コネクターとアクションAPIに分割されましたが、旧データブリッジAPIとの互換性は維持されています。

- [#12016](https://github.com/emqx/emqx/pull/12016) ライセンスキー管理を強化しました。

  EMQXは指定ファイルからライセンスキーを読み込めるようになりました。`license.key`設定に`"file://"`で始まるファイルパスを指定します。
  また、`license.key = default`を設定することでデフォルトのトライアルライセンスに戻す機能を追加しました。これによりトライアルライセンスへの復帰が簡単になります。

- [#12129](https://github.com/emqx/emqx/pull/12129) デフォルトライセンスを更新し、2023年1月発行の旧ライセンスを置き換えました。同時にライセンス容量を100同時接続から25同時接続に調整しました。

### バグ修正

- [#10976](https://github.com/emqx/emqx/pull/10976) 共有サブスクリプションにおけるトピックフィルターの重複処理を修正しました。以前の実装ではサブスクリプションオプションのストレージ方法が共有サブスクリプションを十分にサポートしておらず、特定の順序とトピックでの「サブスクライブ-アンサブスクライブ」処理時にメッセージルーティングの失敗やノード間のルーティングテーブル漏洩が発生していました。

- [#12048](https://github.com/emqx/emqx/pull/12048) COAPゲートウェイのサブスクリプションオプション無視バグを修正しました。

- [#12078](https://github.com/emqx/emqx/pull/12078) grpc-erlを0.6.12にアップグレードしました。この更新はgrpcクライアントが依存アプリを遅延起動する際のデッドロック問題を解決します。

- [#12081](https://github.com/emqx/emqx/pull/12081) `gen_rpc`ライブラリを3.3.1に更新しました。新バージョンでは以下のパフォーマンス改善が含まれます：

  - パケット送信前の余分なメモリ割り当てを回避。

  - ローカル呼び出し時のネットワーク回避。

  - デバッグログでの機密データ漏洩防止 [#12202](https://github.com/emqx/emqx/pull/12202)

- [#12111](https://github.com/emqx/emqx/pull/12111) ログイン直後にAPIトークンが利用できないことがあるレースコンディションを修正しました。

- [#12121](https://github.com/emqx/emqx/pull/12121) クラスター内で異なるノードが同時に設定を更新した際に古いビューを返す問題を修正しました。

- [#12158](https://github.com/emqx/emqx/pull/12158) ルールエンジンがUpstashホストのRedisに接続できない問題を修正しました。

  修正前は、RedisサービスとのTCP接続確立後、EMQXのRedisドライバーがAUTHおよびSELECTコマンドを[Inline Commands](https://redis.io/docs/reference/protocol-spec/#inline-commands)で送信していましたが、`upstash` RedisサービスはInline Commandsをサポートしていませんでした。
  修正後は、AUTHおよびSELECTコマンドをRESP（REdis Serialization Protocol）で送信するようにしました。

- [#12176](https://github.com/emqx/emqx/pull/12176) MQTT-SNクライアントからの`DISCONNECT`パケットは、接続確立の成否に関わらず常にアック（ACK）を返すようにしました。

- [#12180](https://github.com/emqx/emqx/pull/12180) DTLS有効のMQTT-SNゲートウェイが起動できない問題を修正しました。これはデフォルトリスナー設定とDTLS実装の非互換が原因でした。

- [#12219](https://github.com/emqx/emqx/pull/12219) ダッシュボードからの設定更新時に発生するファイル転送S3設定のシークレット復号化問題を修正しました。

- [#12141](https://github.com/emqx/emqx/pull/12141) APIエンドポイント`/v5/topics`で無効なトピックフィルターに対しHTTPステータス500の`InternalError`を返す問題を修正しました。

- [#12059](https://github.com/emqx/emqx/pull/12059) デフォルトのタイムワープモードを`multi-time-warp`に変更しました。詳細は[time_correction_#multi-time-warp-mode](https://www.erlang.org/doc/apps/erts/time_correction#multi-time-warp-mode)を参照してください。

## 5.3.2

*リリース日: 2023-12-01*

### 強化機能

- [#11752](https://github.com/emqx/emqx/pull/11752) コア-レプリカ間のデータベース同期におけるRPCドライバーのデフォルトを`gen_rpc`から`rpc`に変更しました。

  これによりコア-レプリカ間のデータレプリケーションのレイテンシが改善されます。

- [#11785](https://github.com/emqx/emqx/pull/11785) 「Viewer」ロールのユーザーが自身のパスワードを変更可能にしました。ただし、他ユーザーのパスワード変更権限はありません。

- [#11787](https://github.com/emqx/emqx/pull/11787) `emqx`コマンドのパフォーマンスを改善しました。

- [#11790](https://github.com/emqx/emqx/pull/11790) Redis認可ソースのRedisコマンドに対するバリデーションを追加しました。
  また、認証・認可処理中のRedisコマンド解析を改善し、`redis-cli`互換のクオート付き引数をサポートしました。

- [#11541](https://github.com/emqx/emqx/pull/11541) ファイル転送機能を強化し、クライアントが`$file-async/...`トピックにコマンドを送信し、`$file-response/{clientId}`トピックで実行結果をサブスクライブする非同期方式をサポートしました。この改善により、特にMQTT v3.1/v3.1.1やMQTTブリッジを使用するクライアントでのファイル転送利用が容易になります。詳細は[EIP-0021](https://github.com/emqx/eip)を参照してください。

### バグ修正

- [#11757](https://github.com/emqx/emqx/pull/11757) 存在しないトレースファイルのダウンロード時のエラー応答コードを修正し、`500`ではなく`404`を返すようにしました。

- [#11762](https://github.com/emqx/emqx/pull/11762) EMQXの`built_in_database`認可ソースにおいて、認可ソース削除時にすべてのACLレコードが完全に削除されるよう修正しました。これにより認可ソース再作成時の残存レコード問題を解決しました。

- [#11771](https://github.com/emqx/emqx/pull/11771) API/Dashboard経由の認証管理におけるBcryptソルトラウンドのバリデーションを修正しました。

- [#11780](https://github.com/emqx/emqx/pull/11780) `pbkdf2`パスワードハッシュアルゴリズムの`iterations`フィールドのバリデーションを修正し、`iterations`は正の整数でなければならないようにしました。以前は0も設定可能で認証器が機能しませんでした。

- [#11791](https://github.com/emqx/emqx/pull/11791) EMQX CoAPゲートウェイでハートビートが接続のアクティブ状態を維持できていなかった問題を修正しました。

- [#11797](https://github.com/emqx/emqx/pull/11797) `built_in_database`認可ソース管理APIのHTTPレスポンス動作を修正し、`built_in_database`が設定されていない場合は`404`を返すように変更しました。

- [#11965](https://github.com/emqx/emqx/pull/11965) MongoDBリソースが利用不可の場合でもEMQXサービスを優雅に停止できるよう終了処理を改善しました。

- [#11975](https://github.com/emqx/emqx/pull/11975) ピアとサーバーの同時ソケットクローズによるレースコンディションで冗長なエラーログが発生する問題を修正しました。OSとEMQXによる同時イベント処理を改善し不要なエラーメッセージを排除しました。

- [#11987](https://github.com/emqx/emqx/pull/11987) TCP/SSLソケットの`active_n`オプション設定時に接続がクラッシュするバグを修正しました。

  ソケットが既に閉じられている場合に`active_n`設定処理で`case_clause`クラッシュが発生していました。

- [#11731](https://github.com/emqx/emqx/pull/11731) ファイル転送機能のホット設定変更を追加しました。

- [#11754](https://github.com/emqx/emqx/pull/11754) EMQXのPostgresブリッジのログフォーマットを改善し、ドライバーから返されるエラーメッセージのUnicode文字に関する問題を修正しました。

## 5.3.1

*リリース日: 2023-11-14*

### 強化機能

- [#11637](https://github.com/emqx/emqx/pull/11637) mnesiaがテーブル待機でスタックする問題のデバッグ支援のため、追加の診断チェックを実装しました。ライブラリ更新：`ekka`を0.15.15に、`mria`を0.6.4にアップグレード。

- [#11581](https://github.com/emqx/emqx/pull/11581) 機能プレビュー：EMQX v5.4.0で予定されているデータブリッジの*コネクター*と*アクション*の概念を導入しました。既存のデータブリッジは段階的にコネクターとアクションに移行されます。コネクターは外部システムとの統合管理用、アクションはデータ処理方法の設定用で、コネクターは複数のアクションで再利用可能です。現在、KafkaプロデューサーとAzure Event Hubプロデューサーの移行が完了しています。

- ダッシュボードはルールエンジンのメッセージ再パブリッシュアクションに対し、MQTT 5.0のパブリッシュ属性設定をサポートし、メッセージパブリッシュの柔軟性を向上させました。

### バグ修正

- [#11565](https://github.com/emqx/emqx/pull/11565) jqライブラリをv0.3.10からv0.3.11にアップグレード。jq_portプログラムはオンデマンド起動となり、EMQXでjq関数を使用しない限りユーザープロセスに現れません。アイドル状態のjq_portは一定期間後に自動終了します。注：ほとんどのEMQXユーザーはNIFモードでjqを使用しており影響はありません。

- [#11676](https://github.com/emqx/emqx/pull/11676) デバッグレベルログから一部の機密情報を非表示にしました。

- [#11697](https://github.com/emqx/emqx/pull/11697) EMQXバックプレーンネットワーク（`gen_rpc`）で古いTLSバージョンと暗号スイートを無効化し、tlsv1.3をサポートしました。新しい設定パラメータ`EMQX_RPC__TLS_VERSIONS`と`EMQX_RPC__CIPHERS`を追加。

  対応する`gen_rpc` PR：https://github.com/emqx/gen_rpc/pull/36

- [#11734](https://github.com/emqx/emqx/pull/11734) IPv6ネットワークでのクラスタリングを修正し、`rpc.listen_address`と`rpc.ipv6_only`設定を追加してEMQXクラスタRPCサーバーとクライアントのIPv6対応を可能にしました。

- [#11747](https://github.com/emqx/emqx/pull/11747) QUICスタックをmsquic 2.2.3にアップデートしました。

- [#11796](https://github.com/emqx/emqx/pull/11796) RPCスキーマを修正し、クライアントとサーバーが同じトランスポートドライバーを使用するようにしました。

- [#11798](https://github.com/emqx/emqx/pull/11798) `./bin/emqx data import [FILE]`実行後にノードが起動できない問題を修正しました。

  `apikey_key`と`apikey_name`の連携も強化し、一貫性と一意性を向上させました。
  - `apikey_key`：ダッシュボードでAPIキー生成時に、指定された人間可読の`apikey_name`から一意の値を生成。
  - `apikey_name`：ブートストラップファイルでAPIキー生成時に、関連する`apikey_key`から一意の値を生成。

- [#11813](https://github.com/emqx/emqx/pull/11813) RPCクライアントのSSLポートが設定されたサーバーポートと一致するようスキーマを修正し、HelmチャートでRPCポートが正しく開放されることを保証しました。

- [#11819](https://github.com/emqx/emqx/pull/11819) opentelemetryライブラリをv1.3.1-emqxにアップグレードしました。このリリースはエクスポートされるメトリクスの無効なタイムスタンプを修正しています。

- [#11861](https://github.com/emqx/emqx/pull/11861) リモートコンソールシェルでの過剰な警告メッセージを修正しました。

- [#11722](https://github.com/emqx/emqx/pull/11722) `sync`クエリモードのKafkaプロデューサーブリッジが`connecting`状態でメッセージをバッファしなかった問題を修正しました。

- [#11724](https://github.com/emqx/emqx/pull/11724) Kafkaに送信されたメッセージが内部バッファリングにより成功しても失敗としてカウントされていたメトリクス関連の問題を修正しました。

- [#11728](https://github.com/emqx/emqx/pull/11728) LDAPフィルター文字列パーサーを強化しました：

  - フィルター文字列内の特殊文字の自動エスケープ。

  - 以前は`dn`をフィルター値として使用できなかったバグを修正。

- [#11733](https://github.com/emqx/emqx/pull/11733) セッションテイクオーバーやチャネル強制退避時に、セッションがEMQX v5.2.x以前のリモートノードにある場合に発生していたクラッシュの非互換問題を解決しました。

- [#11750](https://github.com/emqx/emqx/pull/11750) HTTP認証およびHTTPブリッジでのHTTPリクエストボディのログ記録とトレースを廃止しました。

- [#11760](https://github.com/emqx/emqx/pull/11760) CassandraブリッジのヘルスチェックでCassandraサーバーログに警告を生成していたCQLクエリを簡素化しました。

- [#11886](https://github.com/emqx/emqx/pull/11886) 旧プラグインとの互換性を修正しました。

  現在EMQXはフックポイント名を検証し、無効なフックポイントは登録不可ですが、旧バージョンのプラグインテンプレートや実際に使用されているプラグインに誤記されたフックポイントが存在します。これら旧フックポイントの使用を許可しつつ、非推奨警告を発行します。これらのフックは呼び出されません。

- [#11897](https://github.com/emqx/emqx/pull/11897) クラスターのノードがほぼ同時に起動した際の設定同期中のループレースコンディション問題を修正しました。

## 5.3.0

*リリース日: 2023-09-29*

### 強化機能

- [#11597](https://github.com/emqx/emqx/pull/11597) ekkaを0.15.13にアップグレードし、以下を含みます：
  - Mriaを0.6.2にアップグレード。
  - ブートストラップデータ同期のバッチサイズ設定機能を追加（詳細は[Mria PR](https://github.com/emqx/mria/pull/159)）。
  - mria_membershipプロセスの信頼性向上（詳細は[Mria PR](https://github.com/emqx/mria/pull/156)）。
  - ログメッセージフォーマットエラー修正。
  - EMQX設定に`node.default_bootstrap_batch_size`オプション追加。
  この値を増やすと、特にクラスタ間ネットワークレイテンシが高く、EMQX組み込みデータベースに大量データ（例：サブスクリプション数が多い）がある場合にレプリカノードの起動時間が大幅に短縮されます。

- [#11620](https://github.com/emqx/emqx/pull/11620) ルールエンジンSQL関数`bytesize`を追加し、バイト列のサイズを取得可能にしました。例：`SELECT * FROM "t/#" WHERE bytesize(payload) > 10`。

- [#11642](https://github.com/emqx/emqx/pull/11642) QUICトランスポートのopenssl3サポート準備としてquicerを0.0.200に更新。

- [#11610](https://github.com/emqx/emqx/pull/11610) ダッシュボードの予備的ロールベースアクセス制御を実装しました。

  このバージョンでは2つの事前定義ロールがあります：
  - 管理者（Administrator）：すべてのリソースにアクセス可能。
  - ビューアー（Viewer）：リソースおよびデータの閲覧のみ可能で、REST APIのすべてのGETリクエストに対応。

- [#11631](https://github.com/emqx/emqx/pull/11631) シングルサインオン（SSO）機能を追加し、LDAPと統合しました。

- [#11656](https://github.com/emqx/emqx/pull/11656) SAML 2.0サポートをSSOに統合しました。

- [#11599](https://github.com/emqx/emqx/pull/11599) CLI、REST API、ダッシュボードからの操作を別ログファイルに記録する監査ログをサポートしました。

### バグ修正

- [#11682](https://github.com/emqx/emqx/pull/11682) ファイルログハンドラーで「ローテーションサイズ」を`infinity`に設定するとログ記録が停止する問題を修正しました。

- [#11567](https://github.com/emqx/emqx/pull/11567) EMQXの優雅なシャットダウン（`emqx stop`コマンド）を改善しました：
  - タイムアウトを1分から2分に延長。
  - 設定タイムアウト内に停止できない場合にエラーメッセージを表示。
  - シャットダウン中に定期的にステータスメッセージを表示。

- [#11584](https://github.com/emqx/emqx/pull/11584) Windowsでos_monモジュールが利用不可の場合のテレメトリ報告エラーを修正。

- [#11605](https://github.com/emqx/emqx/pull/11605) CMD_overriddenログの重大度を警告から情報に下げました。

- [#11622](https://github.com/emqx/emqx/pull/11622) rpcライブラリgen_rpcを2.8.1から3.1.0にアップグレード。

- [#11623](https://github.com/emqx/emqx/pull/11623) ライブラリ`esockd`を5.9.6から5.9.7にアップグレード。以下を含みます：
  * プロキシプロトコルのエラーとタイムアウトに関する改善。[esockd pr#178](https://github.com/emqx/esockd/pull/178)
  * `ssl_error`例外のログレベルを情報に下げる。[esockd pr#180](https://github.com/emqx/esockd/pull/180)
  * 不正なMQTTパケット解析例外のログレベルをエラーから情報に下げる。
  * `emqx ctl listeners`コマンド出力でTLSハンドシェイク失敗（`ssl_error`）や不正パケット（`frame_error`）発生時に`shutdown_count`カウンターを増加。

- [#11661](https://github.com/emqx/emqx/pull/11661) ログフォーマッターのバグを修正しました。`log.HANDLER.formatter`が`json`設定時に、v5.0.4でログ行が有効なJSONでなくなっていた問題を修正。

- [#11627](https://github.com/emqx/emqx/pull/11627) HStreamDBブリッジのリソースクリーンアップを修正しました。修正前はhstreamdbクライアント/プロデューサーが適切に停止されず、ブリッジ設定更新時にエラーが発生していました。

## 5.2.1

*リリース日: 2023-09-20*

### 強化機能

- [#11487](https://github.com/emqx/emqx/pull/11487) bcryptのワークファクターを5〜10に制限しました。高い値はCPUリソースを過剰消費するためです。bcryptライブラリは並列ハッシュ評価を許可するよう更新されました。

- [#11568](https://github.com/emqx/emqx/pull/11568) ルールアクションの再パブリッシュでMQTT 5.0のパブリッシュプロパティおよびユーザープロパティのテンプレート定義をサポートしました。

- [#11612](https://github.com/emqx/emqx/pull/11612) ノード避難時に`clean_start`が`false`のセッションだけでなく、切断済みのすべてのセッションを避難対象にしました。

- [#11532](https://github.com/emqx/emqx/pull/11532) 無効なパケット解析時のエラーメッセージを改善しました。

### バグ修正

- [#11493](https://github.com/emqx/emqx/pull/11493) `/api/v5/publish`の不正リクエストに対するRESP APIドキュメントのレスポンス例を修正しました。以前の例はボディにリストを返すと誤記されていましたが実際はそうではありません。

- [#11499](https://github.com/emqx/emqx/pull/11499) Erlang/OTPを25.3.2-2にアップグレードし、mnesia_hookログメッセージから機密データを除外しました。

- [#11506](https://github.com/emqx/emqx/pull/11506) 存在しないトレースログファイルのダウンロード時に空ファイルがダウンロードされていた問題を修正し、`/api/v5/trace/clientempty/download`のGETリクエストでトレース条件に合致するイベントがない場合は`404`ステータスと`{"code":"NOT_FOUND","message":"Trace is empty"}`を返すようにしました。

- [#11522](https://github.com/emqx/emqx/pull/11522) スキーマ名が許容長を超えた場合のルールエンジンスキーマレジストリエラーメッセージを改善しました。

- [#11531](https://github.com/emqx/emqx/pull/11531) 特定クライアントIDの認可キャッシュクリーニングCLIが正しく動作しなかった問題を修正しました。

- [#11564](https://github.com/emqx/emqx/pull/11564) クラスター分割時の自動修復機能を修正し、複数パーティションに分割されたクラスターの自動修復を実装しました。

- [#11568](https://github.com/emqx/emqx/pull/11568) 不適切に定義された組み込みルールアクション設定がカスタムユーザーファンクションと誤認される問題を修正しました。

- [#11394](https://github.com/emqx/emqx/pull/11394) Kafkaプロデューサークライアント`wolff`を1.7.6から1.7.7にアップグレードし、初期化失敗時にすべてのKafkaプロデューサーがクラッシュする可能性のあるレースコンディションを修正しました。

- [#11401](https://github.com/emqx/emqx/pull/11401) EMQXダッシュボードのルールSQLの`mongo_date`関数の動作を修正し、テストモードでISO日付文字列を含む`ISODate(*)`形式の文字列を返すようにしました。これはMongoDBの日付保存形式に合わせています。

- [#11547](https://github.com/emqx/emqx/pull/11547) 複数のemqx_bridgeの問題を修正しました：
  - Cassandraブリッジで`authenticator: AllowAllAuthenticator`設定時にユーザー名/パスワードなしで接続エラーが発生していた問題。
  - SQL Serverブリッジで空パスワードによる接続エラーを修正。
  - Oracleブリッジで`username`を必須フィールドに設定。
  - IoTDBブリッジでスキームなしのベースURL（例：`<host>:<port>`）設定によるエラーを修正。

- [#11630](https://github.com/emqx/emqx/pull/11630) コアノードが`mria_schema:bootstrap/0`状態でスタックし、新規ノードがクラスターに参加できなくなる問題を修正しました。

## 5.2.0

*リリース日: 2023-09-07*

### 強化機能

- [#10697](https://github.com/emqx/emqx/pull/10697) StatefulSetの`minReadySeconds`設定を可能にし、アップグレードや再起動コマンドで個別Podの再起動間に時間差を設けられるようにしました。

- [#11124](https://github.com/emqx/emqx/pull/11124) Amazon Linux 2023向けパッケージをリリースしました。

- [#11289](https://github.com/emqx/emqx/pull/11289) Debian 12向けパッケージをリリースしました。

- [#11290](https://github.com/emqx/emqx/pull/11290) `jq`依存関係を0.3.10に更新し、`oniguruma`ライブラリを6.9.8にアップデート（軽微なセキュリティ修正含む）。

- [#11291](https://github.com/emqx/emqx/pull/11291) RocksDBを1.8.0-emqx-1に更新（ekka 0.15.6経由）。

- [#11390](https://github.com/emqx/emqx/pull/11390) EMQX設定に`node.broker_pool_size`、`node.generic_pool_size`、`node.channel_cleanup_batch_size`オプションを追加。これらの調整でクラスタ間ネットワークレイテンシが高い場合のパフォーマンスが大幅に向上。

- [#11429](https://github.com/emqx/emqx/pull/11429) MongoDBコネクターおよびブリッジでレガシープロトコル検出設定を追加。

- [#11436](https://github.com/emqx/emqx/pull/11436) すべての`banned`データをクリアする`DELETE/banned`新APIエンドポイントを追加。

- [#11438](https://github.com/emqx/emqx/pull/11438) `mqtt.max_packet_size`の型を文字列からbyteSizeに変更し、有効な数値範囲をより適切に表現。互換性のため文字列も引き続き受け入れ。

- [#11469](https://github.com/emqx/emqx/pull/11469) Redis認証でユーザー名指定をサポート。

- [#11496](https://github.com/emqx/emqx/pull/11496) Erlang VMのPrometheusエクスポーターをデフォルトで無効化し、パフォーマンスとセキュリティを向上。

- [#11497](https://github.com/emqx/emqx/pull/11497) ブローカーのメトリクス収集とエクスポートを強化し、メッセージ、過負荷保護、認可、認証の新メトリクスを追加。OpenTelemetryの命名一貫性も改善。

- [#10647](https://github.com/emqx/emqx/pull/10647) [GreptimeDB](https://github.com/GreptimeTeam/greptimedb)データ統合を実装。

- [#11261](https://github.com/emqx/emqx/pull/11261) Amazon Kinesis Data Streamsプロデューサーデータ統合を実装。

- [#11329](https://github.com/emqx/emqx/pull/11329) Azure Event Hubプロデューサーデータ統合を実装。

- [#11363](https://github.com/emqx/emqx/pull/11363) RabbitMQブリッジにTLS接続サポートを追加。

- [#11367](https://github.com/emqx/emqx/pull/11367) EMQX 4.4からGCP IoT Hub認証サポートを移植。

- [#11386](https://github.com/emqx/emqx/pull/11386) LDAPを新しい認証方式として統合。

- [#11392](https://github.com/emqx/emqx/pull/11392) LDAPを認可ソースとして統合。

- [#11402](https://github.com/emqx/emqx/pull/11402) KafkaコンシューマーブリッジのトピックマッピングでMQTTトピックをプレースホルダーで定義可能にし、動的設定を可能にしました。

- [#11403](https://github.com/emqx/emqx/pull/11403) GCP PubSubプロデューサーブリッジでメッセージ属性およびオーダーキーのテンプレート定義をサポート。

  また、HOCONライブラリを更新し、配列内のオブジェクトが異なる行にあっても連結される問題を修正。

- [#11459](https://github.com/emqx/emqx/pull/11459) Kafkaブリッジのヘルスチェック間隔設定オプションを追加。

- [#11478](https://github.com/emqx/emqx/pull/11478) HStreamDBブリッジ（TCPおよびTLS接続対応）を追加し、HStreamDB `v0.16.1`に対応。

  ドライバーは[PR#11530](https://github.com/emqx/emqx/pull/11530)で`0.4.5+v0.16.1`に更新。

- [#11389](https://github.com/emqx/emqx/pull/11389) 保持メッセージのパブリッシュレイテンシを改善。複数のインデックス更新操作を単一のMnesiaアクティビティに統合し、Mria 0.6.0で導入された新APIを活用。

- [#11396](https://github.com/emqx/emqx/pull/11396) ルールエンジンのランタイムにトピックインデックスを導入し、ルール定義のトピックフィルターとのマッチングを高速化。ルールセットの全走査を回避し、大量ルール処理時のEMQX性能を大幅に向上。

- [#11399](https://github.com/emqx/emqx/pull/11399) ルールエンジンのプレースホルダー構文を改善。再パブリッシュアクションはペイロード変数内の文字列を動的に埋めるために`\${key}`形式のプレースホルダー構文をサポート。以前は`key`に英数字とアンダースコアのみ許可されていましたが、UTF8文字全般をサポートするようになりました。

- [#11405](https://github.com/emqx/emqx/pull/11405) `date_to_unix_ts`関数のエラーメッセージをより理解しやすく改善。

- [#11490](https://github.com/emqx/emqx/pull/11490) 各種認証バックエンドでパスワード未定義時の高速エラーハンドリングを追加し、認証処理の一貫性とユーザーフレンドリーさを向上。

### バグ修正

- [#11065](https://github.com/emqx/emqx/pull/11065) EMQXシャットダウン時の不要なエラーメッセージを抑制。

- [#11279](https://github.com/emqx/emqx/pull/11279) EMQXでデバッグ／トレースログ有効時に大きなペイロードのメッセージ送信ができなかった問題を修正。

- [#11296](https://github.com/emqx/emqx/pull/11296) `emqx ctl import`コマンドでEMQXバックアップファイルから追加設定をインポート可能にしました：

  - rule_engine（以前はバグによりインポートされていませんでした）
  - topic_metrics（以前は未実装）
  - slow_subs（以前は未実装）

- [#11327](https://github.com/emqx/emqx/pull/11327) ekkaを0.15.8、mriaを0.15.8、optvarを1.0.5に更新し、断続的なアサーション失敗を修正。

- [#11346](https://github.com/emqx/emqx/pull/11346) ekkaを0.15.9に更新し、ロック取得失敗時のタイムアウトによるetcDロックのデッドロック問題を修正。

- [#11347](https://github.com/emqx/emqx/pull/11347) OCSPリクエストパスのURLエンコードを正しく行うよう修正。

- [#11352](https://github.com/emqx/emqx/pull/11352) RocksDB非対応環境（Windows等）での起動時クラッシュ問題を修正。

- [#11388](https://github.com/emqx/emqx/pull/11388) `emqx_router_sup`の再起動強度を上げ、通常条件下での断続的なクラッシュに対する耐性を向上。これにより、コアノードの停止・再起動・未準備状態時にレプリカノードからの書き込み・削除呼び出し失敗による全EMQXアプリケーション停止を防止。

  これは5.1.3からのアップグレード時に設定ファイルやEMQX Operator設定に残存していたオプションの問題を修正。

- [#11424](https://github.com/emqx/emqx/pull/11424) APIでのタイムスタンプ最大値チェックを追加し、有効なUnixタイムスタンプか検証。

- [#11445](https://github.com/emqx/emqx/pull/11445) Windowsプラットフォームでのos_monアプリケーション監視を廃止し、VMクラッシュを防止。非Windowsプラットフォームでは機能継続。

- [#11454](https://github.com/emqx/emqx/pull/11454) 大きなペイロードでのデバッグ／トレース時のクラッシュを修正（[#11279](https://github.com/emqx/emqx/pull/11279)で導入された問題）。

- [#11456](https://github.com/emqx/emqx/pull/11456) CA証明書ファイルのPEMが空でも許容するよう検証を削除。

- [#11466](https://github.com/emqx/emqx/pull/11466) `ssl_options.ciphers`設定を空文字列にした際のクラッシュを修正。

- [#11480](https://github.com/emqx/emqx/pull/11480) ルールエンジンのSQL関数で不正な引数を受け取った場合のエラーハンドリングとテストを改善。

- [#11520](https://github.com/emqx/emqx/pull/11520) CONNACKパケット送信時に`ack_flag`が非ゼロでも`packets_connack_sent`メトリクスが増加しなかった問題を修正。

- [#11523](https://github.com/emqx/emqx/pull/11523) `/configs` APIで無効な証明書／キーを指定した際の誤解を招くプロンプトを修正。

- [#11534](https://github.com/emqx/emqx/pull/11534) ブリッジが非正常時にデータブリッジ統計の増分が正しくなかった問題を修正。非正常ブリッジに送信されたメッセージはドロップとしてカウントされます。

- [#11540](https://github.com/emqx/emqx/pull/11540) 無効な名前でブリッジ作成を試みた際のHTTPレスポンスを改善。

- [#11548](https://github.com/emqx/emqx/pull/11548) クラスター全体でプラグインの順序が更新されない問題を修正。

- [#11366](https://github.com/emqx/emqx/pull/11366) EMQX Operatorの`bootstrapConfig`で一部ブリッジ設定が指定されている場合にPodが起動しない問題を修正。

- [#11453](https://github.com/emqx/emqx/pull/11453) InfluxDBブリッジの接続テストで誤検知が発生する問題を修正。

- [#11461](https://github.com/emqx/emqx/pull/11461) ブリッジ接続テストのタイムアウトを設定されたヘルスチェックタイムアウトにより近づけるよう調整。

- [#11492](https://github.com/emqx/emqx/pull/11492) GreptimeDBブリッジの接続テストで誤検知が発生する問題を修正。

- [#11508](https://github.com/emqx/emqx/pull/11508) Kafkaブリッジでヘッダーが無効な値に変換された際のエラーハンドリングを修正。

- [#11513](https://github.com/emqx/emqx/pull/11513) Kafkaプロデューサーブリッジが`timestamp`フィールドに正しいテンプレートを使用しなかったバグを修正。

- [#11527](https://github.com/emqx/emqx/pull/11527) Kafkaヘッダーテンプレート処理に関する問題を修正。プレースホルダーがキー・バリューの配列（例：`[{"key": "foo", "value": "bar"}]`）に解決される場合に発生。

## 5.1.1

*リリース日: 2023-07-27*

### 強化機能

- [#10667](https://github.com/emqx/emqx/pull/10667) MongoDBコネクターおよびブリッジを別アプリにリファクタリングし、コード構造を改善。

- [#11115](https://github.com/emqx/emqx/pull/11115) TTL期限切れでバッファからメッセージが破棄された際に情報ログを追加。

- [#11133](https://github.com/emqx/emqx/pull/11133) `retainer`設定の`deliver_rate`を`delivery_rate`に名称変更し、旧`deliver_rate`との互換性を保持。

- [#11137](https://github.com/emqx/emqx/pull/11137) ダッシュボードのリスナー設定をSSL設定用のネストされた`ssl_options`フィールドにリファクタリング。

- [#11138](https://github.com/emqx/emqx/pull/11138) k8sの`api_server`のデフォルト値を`http://127.0.0.1:9091`から`https://kubernetes.default.svc:443`に変更。

  - `emqx_ctl conf show cluster`は`discovery_strategy=static`時に関連しない設定項目（`etcd/k8s/dns`関連）を表示しなくなりました。
  - `emqx_ctl conf show_keys`から非推奨の`zones`キーを削除。

- [#11165](https://github.com/emqx/emqx/pull/11165) `swagger.json`から`/configs/limiter` APIドキュメントを削除。API機能自体は変更なし。

- [#11166](https://github.com/emqx/emqx/pull/11166) ルールエンジンに3つのランダムSQL関数を追加：

  - `random()`：0以上1未満の乱数を生成。

  - `uuid_v4()`：ランダムUUID（バージョン4）文字列を生成。

  - `uuid_v4_no_hyphen()`：ハイフンなしのランダムUUID（バージョン4）文字列を生成。

- [#11180](https://github.com/emqx/emqx/pull/11180) HOCON形式設定ファイルのリロードをサポートする新設定API`/configs`（GET/PUT）を追加。

- [#11226](https://github.com/emqx/emqx/pull/11226) リスナースイッチを`enable`に統一し、旧`enabled`との互換性を保持。

- [#11249](https://github.com/emqx/emqx/pull/11249) ライセンス接続使用量アラームの閾値を読み書きするREST APIエンドポイント`/license/setting`を追加。

- [#11251](https://github.com/emqx/emqx/pull/11251) クラスターのトポロジーを返すREST APIエンドポイント`/cluster/topology`を追加。

  このエンドポイントへの`GET`リクエストは、RLOGコアノードとレプリカノード間の接続を示すクラスターのトポロジーを返します。

- [#11253](https://github.com/emqx/emqx/pull/11253) Webhook/HTTPブリッジを独立したErlangアプリケーションにリファクタリングし、将来的な柔軟性と単独実行を可能に。

- [#11079](https://github.com/emqx/emqx/pull/11079) Kafkaブリッジのプロデューサーモードでカスタムヘッダーをサポート。

- [#11132](https://github.com/emqx/emqx/pull/11132) QoSレベルおよびRetainフラグ値に基づくMQTTアクション認可をサポート。これにより、クライアントが特定のQoSレベルでパブリッシュ／サブスクライブする権限や保持メッセージのパブリッシュ権限を検証可能に。

- [#11207](https://github.com/emqx/emqx/pull/11207) セキュリティ強化と機密データ漏洩防止のため、複数データブリッジのドライバーを更新：

  - TDengine

  - MongoDB

  - MySQL

  - Clickhouse

- [#11241](https://github.com/emqx/emqx/pull/11241) スキーマレジストリが独立したErlangアプリケーションとしてリファクタリングされました。これにより将来的な柔軟性が向上します。

- [#11020](https://github.com/emqx/emqx/pull/11020) emqtt依存関係をアップグレードし、デバッグログにおける機密データの漏洩を防止しました。

- [#11135](https://github.com/emqx/emqx/pull/11135) ルールエンジンの時間オフセットパーサーを改善し、統一されたエラーコードを返すようにしました。

- [#11236](https://github.com/emqx/emqx/pull/11236) REST APIの`/clients`エンドポイントにおけるデフォルトパラメータでのクライアントクエリ速度を改善しました。

### バグ修正

- [#11004](https://github.com/emqx/emqx/pull/11004) トピックリライトの宛先トピックでワイルドカードの使用を禁止しました。

- [#11026](https://github.com/emqx/emqx/pull/11026) ルールエンジン内の`div`および`mod`演算の使用における不整合を修正しました。以前は`div`は中置演算子としてのみ使用可能で、`mod`は関数呼び出しでのみ使用可能でしたが、現在は両方とも関数呼び出し構文と中置構文の両方で使用可能です。

- [#11037](https://github.com/emqx/emqx/pull/11037) HTTPコネクター起動時に、リモートターゲットシステムへの接続ができない場合に詳細なエラーを返すようにしました。

- [#11039](https://github.com/emqx/emqx/pull/11039) Redisコネクターのデータベース番号の検証を修正しました。以前は負の数も有効なデータベース番号として受け入れていました。

- [#11074](https://github.com/emqx/emqx/pull/11074) MQTT-5.0のプロトコル仕様[MQTT-3.8.3-4]に準拠するようバグを修正しました。

- [#11077](https://github.com/emqx/emqx/pull/11077) 非整数ポートでリスナーのバインディングを更新した際のクラッシュを修正しました。

- [#11094](https://github.com/emqx/emqx/pull/11094) Kafkaパブリッシャーブリッジの再接続時に接続エラーが報告されない問題を修正しました。

- [#11103](https://github.com/emqx/emqx/pull/11103) `erlcloud`依存関係を更新しました。

- [#11106](https://github.com/emqx/emqx/pull/11106) ブリッジリソースの`worker_pool_size`の最大値検証を追加しました。

  不合理な数のワーカーによる大きなメモリ消費を避けるため、最大値は1024に制限されています。

- [#11118](https://github.com/emqx/emqx/pull/11118) REST APIレスポンスの検証エラーをわかりやすくしました。範囲外エラーは`{"value": 42, "reason": {"expected": "1..10"}, ...}`の形式で表示され、以前の`expected_type`は`expected`に置き換えられました。

- [#11126](https://github.com/emqx/emqx/pull/11126) 非同期モードのブリッジにおけるルールメトリクスの失敗カウンターが正しく設定されるようになりました。

- [#11134](https://github.com/emqx/emqx/pull/11134) ログ内で大文字の`authorization`ヘッダーの値がマスクされていなかった問題を修正しました。

- [#11139](https://github.com/emqx/emqx/pull/11139) Redisコネクターが独立したErlangアプリケーションとしてリファクタリングされ、コード構造が改善されました。

- [#11145](https://github.com/emqx/emqx/pull/11145) EkkaおよびMriaに複数の修正と改善を追加しました。

  Ekka:
  - クラスター検出ログメッセージを実際のイベントに即して一貫して記述するよう改善。
  [Ekka PR](https://github.com/emqx/ekka/pull/204)
  - 廃止予定のクラスター自動クリーン設定パラメータを削除（Mriaに移動）。
  [Ekka PR](https://github.com/emqx/ekka/pull/203)

  Mria:
  - Pingはレプリカントノードのみで実行されるように変更。以前は停止中と稼働中の両方のレプリカントノードにPingを試みており、タイムアウトエラーが発生する可能性がありました。
  [Mria PR](https://github.com/emqx/mria/pull/146)
  - `$mria_rlog_sync`テーブルのコピー時に`null_copies`ストレージを使用。この修正は現時点でEMQXには影響しません。`$mria_rlog_sync`は`mria:sync_transaction/2,3,4`でのみ使用されており、EMQXでは利用されていません。
  [Mria PR](https://github.com/emqx/mria/pull/144)

- [#11148](https://github.com/emqx/emqx/pull/11148) クラスターから離脱済みのノードに設定更新操作の同期を試みる問題を修正しました。

- [#11150](https://github.com/emqx/emqx/pull/11150) emqx_pskアプリ起動時にMriaテーブルの準備を待機し、初期PSKファイルがなくてもPSKデータがレプリカントノードに同期されるようにしました。

- [#11151](https://github.com/emqx/emqx/pull/11151) MySQLコネクターが独立したErlangアプリケーションとしてリファクタリングされ、コード構造が改善されました。

- [#11158](https://github.com/emqx/emqx/pull/11158) リテイナーのmnesiaバックエンド起動時にMriaテーブルの準備を待機し、クラスター参加時のリテイナーのエラーを回避しました。

- [#11162](https://github.com/emqx/emqx/pull/11162) Webhookブリッジの非同期クエリモードで、HTTPステータスコード4XXや5XXがブリッジメトリクスで成功として扱われる問題を修正しました。

- [#11164](https://github.com/emqx/emqx/pull/11164) ルールアクションメッセージからのデータ抽出において、`json_decode(payload)`を呼び出さずにネストされたプレースホルダー（例：`${payload.a.b.c}`）をサポートする機能を再導入しました。

- [#11172](https://github.com/emqx/emqx/pull/11172) ルールエンジンSQLにおける`payload`フィールドの重複を以下の状況で修正しました：

  - `foreach`文で`as`サブ式なしかつすべてのフィールドを選択（`*`または`do`サブ式省略）した場合。

  例：

  `FOREACH payload.sensors FROM "t/#"`

  - `payload`フィールドとすべてのフィールドを同時に選択した場合。

  例：

  `SELECT payload.sensors, * FROM "t/#"`

- [#11174](https://github.com/emqx/emqx/pull/11174) Ingress MQTTブリッジからの`server`キーのエンコードを修正しました。

  修正前は、サーバー文字列のASCIIコードの整数リストとしてエンコードされていました。

- [#11184](https://github.com/emqx/emqx/pull/11184) `mqtt.max_packet_size`の設定値の最大値をプロトコル定義に従い256MBに変更しました。

- [#11192](https://github.com/emqx/emqx/pull/11192) atom型使用時に無効なHOCONファイルが生成される問題を修正し、HOCONファイル内のキーやlatin1文字列の不要な`"`を削除しました。

- [#11195](https://github.com/emqx/emqx/pull/11195) REST APIでStompゲートウェイの指定クライアントに対して重複したサブスクリプションが作成される問題を修正しました。

- [#11206](https://github.com/emqx/emqx/pull/11206) CoAPクライアントの接続モードにおける`username`および`password`パラメータをオプション化しました。

- [#11208](https://github.com/emqx/emqx/pull/11208) LwM2Mクライアントの異常なデータ統計問題を修正しました。

- [#11211](https://github.com/emqx/emqx/pull/11211) 存在しないリソースに対するHTTP APIの`DELETE`操作が一貫して`404`を返すようにしました。

- [#11214](https://github.com/emqx/emqx/pull/11214) ノードがクラスターに参加する際にノード設定の同期が正しく行われないバグを修正しました。

- [#11229](https://github.com/emqx/emqx/pull/11229) `emqx ctl conf load`による設定変更後にプラグインの起動/停止ができなくなる問題を修正しました。

- [#11237](https://github.com/emqx/emqx/pull/11237) `/prometheus` APIの`headers`のデフォルト値をリストからマップに修正しました。

- [#11250](https://github.com/emqx/emqx/pull/11250) WebSocketパケット内のMQTTパケットの順序が逆転するバグを修正しました。

- [#11271](https://github.com/emqx/emqx/pull/11271) REST APIおよび設定におけるパーセンテージ型設定の範囲を0%から100%に統一しました。例：`sysom.os.sysmem_high_watermark=101%`は無効です。

- [#11272](https://github.com/emqx/emqx/pull/11272) ログ内で異常な`PUBREL`パケットが誤って`pubrec`と記載されていた誤字を修正しました。

- [#11281](https://github.com/emqx/emqx/pull/11281) 特殊な共有サブスクリプショントピックプレフィックス`$queue/`のサポートを復元しました。

- [#11294](https://github.com/emqx/emqx/pull/11294) `emqx ctl cluster join`、`leave`、`status`コマンドを修正しました。

- [#11306](https://github.com/emqx/emqx/pull/11306) ルールアクションメトリクスでドロップされたリクエストがカウントされない不整合を修正しました。

- [#11309](https://github.com/emqx/emqx/pull/11309) EMQXアプリケーションの起動順序を改善し、ビルドスクリプトを簡素化、コードの再利用性を向上させました。

- [#11322](https://github.com/emqx/emqx/pull/11322) EMQXバックアップファイルからの追加設定インポートをサポートしました（`emqx ctl import`コマンド）：

  - rule_engine（以前はバグによりインポートされていませんでした）
  - topic_metrics（以前は未実装）
  - slow_subs（以前は未実装）

- [#10645](https://github.com/emqx/emqx/pull/10645) Oracle Database、PostgreSQL、MySQL、Kafka Producerデータブリッジのヘルスチェックを変更し、対象テーブル/トピックの存在を確認するようにしました。

- [#11107](https://github.com/emqx/emqx/pull/11107) MongoDBブリッジのヘルスチェックで失敗理由を返すようにしました。

- [#11139](https://github.com/emqx/emqx/pull/11139) Redisブリッジが独立したErlangアプリケーションとしてリファクタリングされ、コード構造が改善され、保守が容易になりました。

- [#11151](https://github.com/emqx/emqx/pull/11151) MySQLブリッジが独立したErlangアプリケーションとしてリファクタリングされ、コード構造が改善され、保守が容易になりました。

- [#11163](https://github.com/emqx/emqx/pull/11163) MongoDBブリッジの`topology.pool_size`を非表示にし、混乱を避けるために1に固定しました。

- [#11175](https://github.com/emqx/emqx/pull/11175) MySQL接続時に存在しないホスト名を使用した場合、REST APIで503ではなく400エラーを返すようにしました。

- [#11198](https://github.com/emqx/emqx/pull/11198) レプリカントノードでのグローバルリバランス状態評価を修正しました。以前はレプリカントノードが処理すると`/api/v5/load_rebalance/global_status` APIが不完全な結果を返すことがありました。

- [#11223](https://github.com/emqx/emqx/pull/11223) InfluxDBブリッジでフィールドに小数と整数を混在させるとInflux Line Protocolのシリアライズに失敗し、書き込みできなくなる問題を修正しました（小数点以下が0の場合、InfluxDBが誤って整数と解釈するため）。

  参照：[InfluxDB v2.7 Line-Protocol](https://docs.influxdata.com/influxdb/v2.7/reference/syntax/line-protocol/#float)

- [#11225](https://github.com/emqx/emqx/pull/11225) PostgreSQL/Timescale/MatrixDBブリッジ設定の`username`フィールドを必須にしました。

- [#11242](https://github.com/emqx/emqx/pull/11242) ノードがクラスターに参加した際にemqx_ee_schema_registryを再起動するようにしました。emqx_ee_schema_registryはMriaテーブルを使用しているため、関連するMriaシャードプロセスを起動し、Core/Replicantモードで正しく動作させるために必要です。

- [#11266](https://github.com/emqx/emqx/pull/11266) TDengineの`insert`構文のサポートを修正・改善しました：

  1. テンプレートで複数テーブルへの挿入をサポート。

     例：

     `insert into table_1 values (${ts}, '${id}', '${topic}')
     table_2 values (${ts}, '${id}', '${topic}')`

  2. テンプレート内でプレフィックス/サフィックスとプレースホルダーの混在をサポート。

     例：

     `insert into table_${topic} values (${ts}, '${id}', '${topic}')`

     注意：これは破壊的変更です。以前は文字列型の値は自動的に引用符で囲まれていましたが、現在は明示的に引用符で囲む必要があります。

     例：

     `insert into table values (${ts}, '${a_string}')`

- [#11307](https://github.com/emqx/emqx/pull/11307) Oracleブリッジのテーブル存在チェックでよりわかりやすいメッセージを返すように修正しました。

- [#11316](https://github.com/emqx/emqx/pull/11316) OracleブリッジでPool Size値が考慮されない問題を修正しました。

- [#11326](https://github.com/emqx/emqx/pull/11326) Oracleブリッジのテーブル検証時のエラー返却チェックを修正しました。


## 5.1.0

*リリース日: 2023-06-21*

### 強化

- [#11035](https://github.com/emqx/emqx/pull/11035) Cassandraドライバーをアップグレードし、データブリッジログでのユーザー名とパスワードの漏洩を防止しました。
- [#10584](https://github.com/emqx/emqx/pull/10584) SSL通信のログレベル設定を追加しました。
- [#10678](https://github.com/emqx/emqx/pull/10678) カウンターインクリメント呼び出しを最適化し、インクリメントがゼロの場合は処理を回避するようにしました。
- [#10690](https://github.com/emqx/emqx/pull/10690) Webhookブリッジにリトライ機構を追加し、スループットの向上を試みました。リトライはバッファリング層をブロックせずに失敗リクエストを再試行するため、高メッセージレート時のスループット改善が期待できます。
- [#10702](https://github.com/emqx/emqx/pull/10702) より直感的な設定オプション`keepalive_multiplier`を導入し、旧設定`keepalive_backoff`を非推奨にしました。これにより、EMQXはクライアント要求のキープアライブ間隔に`keepalive_multiplier`を乗じた期間でタイムアウト状態をチェックします。
- [#10698](https://github.com/emqx/emqx/pull/10698) ランタイム中の設定アクセス時のメモリ使用を最適化しました。
- [#10778](https://github.com/emqx/emqx/pull/10778) Pulsarパブリッシャーブリッジをリファクタリングし、初期化フェーズでのクラッシュ時のリソースリークを防止しました。
- [#10813](https://github.com/emqx/emqx/pull/10813) Kafkaパブリッシャーおよびコンシューマーブリッジをリファクタリングし、初期化フェーズでのクラッシュ時のリソースリークを防止しました。
- [#10858](https://github.com/emqx/emqx/pull/10858) ルールエンジンSQL言語に新しいユーティリティ関数`timezone_to_offset_seconds/1`を追加しました。この関数はタイムゾーン文字列（例："+02:00"、"Z"、"local"）を対応する秒数のオフセットに変換します。
- [#10841](https://github.com/emqx/emqx/pull/10841) KafkaおよびPulsarパブリッシャーブリッジで"key_dispatch"戦略選択時にメッセージキーが空でないことを検証するスキーマバリデーションを追加しました。
- [#10754](https://github.com/emqx/emqx/pull/10754) MQTTブリッジを強化し、接続プーリングと並列処理を活用してスループットを大幅に向上させました。これにより、単一のMQTTブリッジはリモートブローカーへの接続に複数の`clientid`プールを使用します。
- [#10782](https://github.com/emqx/emqx/pull/10782) リテイナー設定に新しい`deliver_rate`オプションを追加し、セッションごとの最大配信レートを制限可能にしました。
- [#10877](https://github.com/emqx/emqx/pull/10877) RocketMQドライバーをアップグレードし、機密データのセキュリティを強化しました。
- [#10598](https://github.com/emqx/emqx/pull/10598) ExProtoにUnary型のコールバックメソッドを追加し、メッセージの順序乱れ問題を回避しました。
- [#10895](https://github.com/emqx/emqx/pull/10895) 多くのブリッジをリファクタリングし、初期化フェーズでのクラッシュ時のリソースリークを防止しました。
- [#10790](https://github.com/emqx/emqx/pull/10790) ゾーンごとの設定読み取りのオーバーヘッドを削減し、ランタイムでの設定アクセスを最適化しました。
- [#10892](https://github.com/emqx/emqx/pull/10892) Oracle Databaseブリッジ作成時にSIDまたはサービス名の設定を必須化しました。
- [#10910](https://github.com/emqx/emqx/pull/10910) データブリッジリソースオプション`auto_restart_interval`を非推奨にし、代わりに`health_check_interval`を使用するように変更しました。また、`request_timeout`を`request_ttl`に名称変更し、デフォルト値を15秒から45秒に延長しました。これにより、障害時のデータブリッジ回復に関する設定の混乱を解消しました。
- [#10929](https://github.com/emqx/emqx/pull/10929) Erlang/OTPを25.3.2-1にアップグレードしました。
- [#10909](https://github.com/emqx/emqx/pull/10909) ゲートウェイ向けの廃止予定HTTP APIを削除しました。
- [#10908](https://github.com/emqx/emqx/pull/10908) RocketMQブリッジをリファクタリングし、初期化フェーズでのクラッシュ時のリソースリークを防止しました。
- [#10924](https://github.com/emqx/emqx/pull/10924) InfluxDBブリッジコネクターをリファクタリングし、初期化フェーズでのクラッシュ時のリソースリークを防止しました。
- [#10944](https://github.com/emqx/emqx/pull/10944) GCP PubSubブリッジを改善し、ノード再起動後にメッセージ送信に失敗する可能性を回避しました。
- [#10933](https://github.com/emqx/emqx/pull/10933) MQTT/TCPおよびMQTT/SSLリスナーでTCPキープアライブの設定をサポートしました。
- [#10948](https://github.com/emqx/emqx/pull/10948) 一部HTTP APIに`live_connections`フィールドを追加しました。対象API例：
    - `/monitor_current`、`/monitor_current/nodes/{node}`
    - `/monitor/nodes/{node}`、`/monitor`
    - `/node/{node}`、`/nodes`
- [#10941](https://github.com/emqx/emqx/pull/10941) `prometheus.vm_dist_collector=disabled`設定時のPrometheusメトリクス収集速度を改善し、メトリクス`erlang_vm_statistics_run_queues_length_total`を`erlang_vm_statistics_run_queues_length`に名称変更しました。
- [#10985](https://github.com/emqx/emqx/pull/10985) `emqx ctl`コマンドの`cluster_call`を`conf cluster_sync`に改名しました。旧コマンドは引き続き有効ですが、使用情報には含まれません。
- [#10988](https://github.com/emqx/emqx/pull/10988) データブリッジ作成失敗時のログセキュリティを改善し、機密データを常にマスクするようにしました。
- [#10926](https://github.com/emqx/emqx/pull/10926) リスナーの状態フラグに`enable`を追加し、`enabled`と同様に扱えるようにしました。以前は`enabled`に`true`/`false`を設定して有効/無効を切り替えていましたが、他の状態フラグと命名が異なっていました。
- [#10970](https://github.com/emqx/emqx/pull/10970) Kafkaパブリッシャーブリッジに`query_mode`パラメータを追加しました。これにより、非同期モードまたは同期モードを選択可能です。デフォルトは非同期モードです。
- [#10676](https://github.com/emqx/emqx/pull/10676) CLIコマンド`emqx ctl export`および`emqx ctl import`を追加し、設定およびユーザーデータのインポート/エクスポートを可能にしました。これにより、稼働中のEMQXクラスターから設定や組み込みデータベースのデータをエクスポートし、同一または別の稼働中クラスターにインポートできます。
- [#11003](https://github.com/emqx/emqx/pull/11003) KafkaブリッジでTCPキープアライブの設定オプションを追加しました。
- [#10961](https://github.com/emqx/emqx/pull/10961) ゲートウェイリスナーで`max_connections`に無制限（infinity）を設定可能にし、無制限の最大接続数をサポートしました。
- [#11019](https://github.com/emqx/emqx/pull/11019) JWTのログセキュリティを改善し、ログ出力前にマスクするようにしました。
- [#11024](https://github.com/emqx/emqx/pull/11024) Pulsarパブリッシャーブリッジ作成/更新時に`connecting`状態が表示される可能性を減らす小さな改善を追加しました。
- [#11034](https://github.com/emqx/emqx/pull/11034) ブローカー設定を非表示にし、`broker.shared_subscription_strategy`を`mqtt.shared_subscription_strategy`に変更しました。これは`mqtt`に属するためです。
- [#11045](https://github.com/emqx/emqx/pull/11045) リスナーの認証およびゾーン関連APIをバージョン`5.1.0`で正式に削除しました。
- [#11062](https://github.com/emqx/emqx/pull/11062) 設定`log.file.to`を`log.file.path`に改名しました。

### バグ修正

- [#11018](https://github.com/emqx/emqx/pull/11018) Stompゲートウェイの複数の問題を修正しました：
    - `is_superuser`が正しく動作しない問題を修正。
    - メッセージ配信時にマウントポイントが削除されない問題を修正。
    - メッセージまたはサブスクリプション要求が失敗した場合、ERRORメッセージ返信後にStompクライアントを即時切断するように修正。
- [#11051](https://github.com/emqx/emqx/pull/11051) 証明書`depth`（リスナーSSLオプション）が非負整数であることを検証するバリデーションを追加しました。
- [#10563](https://github.com/emqx/emqx/pull/10563) サブスクリプションの`no_local`フラグが正しく機能しない問題を修正しました。
- [#10653](https://github.com/emqx/emqx/pull/10653) ゲートウェイ認証TLS証明書およびキーをデータディレクトリに保存し、メモリリーク問題を修正しました。
- [#10682](https://github.com/emqx/emqx/pull/10682) セッション作成時に遺言メッセージのタイムスタンプが誤って割り当てられていた問題を修正し、現在はセッション切断時刻を使用します。
- [#10701](https://github.com/emqx/emqx/pull/10701) Amazon Linux 2向けRPMパッケージがOpenSSL 1.0でビルドされたErlang/OTPを使用していたためTLS v1.3をサポートしていなかった問題を修正しました。
- [#10677](https://github.com/emqx/emqx/pull/10677) ルールAPIで存在しないルール削除時に404 HTTPエラーコードを返す問題を修正しました。
- [#10715](https://github.com/emqx/emqx/pull/10715) `client.connected`フックでクライアント証明書を取得できるようにサポートしました。以前は接続確立後にメモリ削減のため削除されていました。
- [#10737](https://github.com/emqx/emqx/pull/10737) ゲートウェイのHTTP APIインターフェースで、`!@#$%^&*()_+{}:"<>?/`などの特殊文字を含むClientIDを処理できない問題を修正しました。
- [#10809](https://github.com/emqx/emqx/pull/10809) ノードシャットダウンや再起動時に発生する`** ERROR ** Mnesia post_commit hook failed: error:badarg`エラーを修正しました。関連Mria PR: [https://github.com/emqx/mria/pull/142](https://github.com/emqx/mria/pull/142)
- [#10807](https://github.com/emqx/emqx/pull/10807) ライセンスチェックに関連するデバッグレベルのログが頻繁に出力される問題を修正し、ログ記録の妨げにならないようにしました。
- [#10818](https://github.com/emqx/emqx/pull/10818) `emqx_ctl traces`コマンドの`traces start`が一部フィルターで正しく動作しない問題を修正しました。
- [#10600](https://github.com/emqx/emqx/pull/10600) emqx_statsdアプリケーションを削除しました。
- [#10820](https://github.com/emqx/emqx/pull/10820) クラスターライセンス更新後に新規追加ノードが古いライセンスを使用し続ける問題を修正しました。新ノードはAPI/CLIで更新済みのライセンスを使用するようになります。
- [#10851](https://github.com/emqx/emqx/pull/10851) 不正なAPIログにおける機密データをマスクしました。
- [#10884](https://github.com/emqx/emqx/pull/10884) ノードがクラスター参加中にルール情報やメトリクス取得でクラッシュする問題を修正しました。
- [#10887](https://github.com/emqx/emqx/pull/10887) ブリッジへのリクエストが長時間リトライされない可能性がある問題を修正しました。これは低スループット環境でバッファリング層が接続やドライバー問題を検知するのに時間がかかっていたためです。
- [#10878](https://github.com/emqx/emqx/pull/10878) RabbitMQブリッジの脆弱性を修正し、パスワードがログファイルに露出する問題を防止しました。
- [#10871](https://github.com/emqx/emqx/pull/10871) CoAP接続切断後もダッシュボードに接続が残って表示され、削除やメッセージ投稿が反映されない問題を修正しました。
- [#10880](https://github.com/emqx/emqx/pull/10880) 複数クライアントを一括でキックアウトするREST API `POST /clients/kickout/bulk`を追加しました。
- [#10913](https://github.com/emqx/emqx/pull/10913) ノードがクラスターから離脱後もプラグインステータスREST APIにクラスターのノードステータスが含まれる問題を修正しました。
- [#10923](https://github.com/emqx/emqx/pull/10923) チャンネル情報登録のレースコンディションを修正しました。これにより高負荷時にダッシュボードのクライアントページに切断済みクライアントが表示される問題を解消しました。
- [#10930](https://github.com/emqx/emqx/pull/10930) 継続時間データ型のスキーマバリデーションを追加し、不正な値の使用によるクラッシュを防止しました。
- [#10952](https://github.com/emqx/emqx/pull/10952) リスナーSSLオプションで`verify = verify_none`設定時に`fail_if_no_peer_cert`を有効化できないようにしました。これらのオプションの組み合わせは接続エラーを引き起こしていました。既存の該当設定は修正が必要です。
- [#10951](https://github.com/emqx/emqx/pull/10951) MQTT-SNゲートウェイで`mountpoint`がメッセージパブリッシュに反映されない問題を修正しました。
- [#10943](https://github.com/emqx/emqx/pull/10943) クラスター検出のUDPマルチキャスト機能を非推奨にしました。5.0以降廃止予定であり、実運用での利用がほとんどないためです。コードはまだ削除されていませんが、ドキュメント上のインターフェースは格下げされました。
- [#10902](https://github.com/emqx/emqx/pull/10902) クラスターのローリングアップグレード時に、自己ノードより新しいバージョンのノードから`cluster.hocon`を同期しないようにしました。これにより古いバージョンのノードが起動失敗する問題を回避します。
- [#10967](https://github.com/emqx/emqx/pull/10967) リバランスAPIのエラーメッセージフォーマットを改善し、内部Erlang構造の不明瞭なダンプ表示を修正しました。ノード退避CLIおよびAPIに`wait_health_check`オプションを追加し、ノードが実際の退避を開始せずに「非正常状態」を報告する時間間隔を設定可能にしました。これによりロードバランサーが退避ノードへの接続を停止できます。
- [#10911](https://github.com/emqx/emqx/pull/10911) ブリッジ名が255バイトを超える場合のエラーメッセージとログをわかりやすくしました。
- [#10983](https://github.com/emqx/emqx/pull/10983) リスナーがTLS v1.3のみを使用する設定の場合にMQTTクライアントが接続できない問題を修正しました。TLS接続でTLS v1.3と互換性のないオプションが使用されていました。
- [#10977](https://github.com/emqx/emqx/pull/10977) サブスクリプション数メトリクスの更新遅延とStompゲートウェイの設定問題を修正しました。
- [#10950](https://github.com/emqx/emqx/pull/10950) MQTT-SNゲートウェイで`enable_qos`オプションが反映されない問題を修正しました。
- [#10999](https://github.com/emqx/emqx/pull/10999) Kafkaの`Partition Count Refresh Interval`および`Offset Commit Interval`フィールドのスキーマバリデーションを修正し、許容最大値を超える値を受け付けないようにしました。
- [#10997](https://github.com/emqx/emqx/pull/10997) ClickHouseブリッジで、ClickHouseサーバーが閉じられた際にメッセージがドロップされる問題を修正しました。`request_ttl`が無限の場合でも、閉じられた接続によるエラーを回復可能なエラーとして扱うようにしました。
- [#10994](https://github.com/emqx/emqx/pull/10994) HTTPコネクターで使用される`proxy-authorization`ヘッダーをマスクし、秘密情報のログ漏洩を防止しました。
- [#10996](https://github.com/emqx/emqx/pull/10996) 不明なHTTP/APIリクエストに対しては、ダッシュボードのindex.htmlではなく404エラーを返すようにしました。
- [#11005](https://github.com/emqx/emqx/pull/11005) AuthN HTTPのトレースログで`method`フィールドが正しく出力されない問題を修正しました。
- [#11006](https://github.com/emqx/emqx/pull/11006) QUICリスナーのデフォルト証明書ファイルパスを修正しました。以前は環境変数`${EMQX_ETC_DIR}`が展開されずに使用されていました。
- [#10998](https://github.com/emqx/emqx/pull/10998) MongoDBブリッジリソースで`batch_size`オプションを禁止しました。MongoDBコネクターは現在バッチ処理をサポートしておらず、`batch_size`が指定された場合は強制的に1に設定されます。
- [#10955](https://github.com/emqx/emqx/pull/10955) MQTT-SNゲートウェイで事前定義トピック設定の削除が機能しない問題を修正しました。
- [#11025](https://github.com/emqx/emqx/pull/11025) Pulsarパブリッシャーブリッジでレースコンディションにより発生する`case_clause`エラーを修正しました。
- [#11030](https://github.com/emqx/emqx/pull/11030) リスナーHTTP API利用時の検証エラーのエラーメッセージを改善しました。
- [#11033](https://github.com/emqx/emqx/pull/11033) ExProtoゲートウェイの`AuthenticateRequest`内の`mountpoint`フィールドを非推奨にしました。e4.xで導入されましたが、e5.0では`gateway.exproto.mountpoint`設定があるため、Authenticateリクエストでの上書きは不要です。また、`subscriptions_max`、`inflight_max`、`mqueue_max`のデフォルト値を`infinity`に更新しました。
- [#11040](https://github.com/emqx/emqx/pull/11040) Kafkaパブリッシャーのヘルスチェック問題を修正し、Kafkaブローカー接続ダウン時のメッセージ損失を防止しました。
- [#11038](https://github.com/emqx/emqx/pull/11038) Pulsarパブリッシャーのヘルスチェック問題を修正し、Pulsarブローカー接続ダウン時のメッセージ損失を防止しました。
- [#11042](https://github.com/emqx/emqx/pull/11042) リスナーの`max_connections`が文字列設定の場合にREST APIの`GET /listeners`がクラッシュする問題を修正しました。
- [#11028](https://github.com/emqx/emqx/pull/11028) TLS v1.3を含みTLS v1.2を除外する複数TLSバージョンのリスナー設定を禁止しました。このようなバージョンギャップは接続エラーを引き起こしていました。また、選択されたTLSバージョンと互換性のないTLSオプションは破棄しログに記録します。既存の該当設定は修正が必要です。
- [#11031](https://github.com/emqx/emqx/pull/11031) InfluxDBブリッジのブリッジ作成時および状態確認時の認証情報検証を修正しました。
- [#11056](https://github.com/emqx/emqx/pull/11056) 新規作成リスナーが正しく起動しない問題を修正しました。システムデフォルトリスナーを削除し、名前が'default'の新規リスナーを追加した場合に起動しない問題も修正しました。また、特定ノードでの設定失敗がダッシュボードの利用不可を引き起こすバグも修正しました。
- [#11070](https://github.com/emqx/emqx/pull/11070) `cluster.autoclean`設定が反映されない問題を修正しました。
- [#11092](https://github.com/emqx/emqx/pull/11092) および [#11100](https://github.com/emqx/emqx/pull/11100) レプリカントノードが`mria_lb:core_nodes()`呼び出しのタイムアウトによりコアノードに接続できない問題を修正しました。関連Mria PR: [https://github.com/emqx/mria/pull/143](https://github.com/emqx/mria/pull/143)


## 5.0.4

_リリース日: 2023-05-26_

### 強化

- [#10389](https://github.com/emqx/emqx/pull/10389) `cluster.core_nodes`と`cluster.statics.seeds`の設定フォーマットを統一しました。両方とも配列形式`["emqx1@127.0.0.1", "emqx2@127.0.0.1"]`とカンマ区切り文字列`"emqx1@127.0.0.1,emqx2@127.0.0.1"`の両方をサポートします。

- [#10392](https://github.com/emqx/emqx/pull/10392) フォーマット済み日付を整数タイムスタンプに変換する新関数`date_to_unix_ts/3`を追加しました。

  `date_to_unix_ts(TimeUnit, FormatString, InputDateTimeString)`

- [#10426](https://github.com/emqx/emqx/pull/10426) 設定優先度機構を最適化し、`etc/emqx.conf`の設定変更がEMQX再起動後に反映されない問題を修正しました。

  詳細は[Configure Override Rules](https://docs.emqx.com/en/enterprise/v5.0/configuration/configuration.html#configure-override-rules)を参照してください。

- [#10457](https://github.com/emqx/emqx/pull/10457) StatsDとの統合を非推奨にしました。

- [#10458](https://github.com/emqx/emqx/pull/10458) プラグイン設定オプションのレベルを低く設定しました。ユーザーは通常ダッシュボードでプラグインを管理し、手動での変更は稀なためです。

- [#10491](https://github.com/emqx/emqx/pull/10491) 設定ファイル内の`etcd.ssl`を`etcd.ssl_options`に改名し、SSLオプションの命名を統一しました。

- [#10512](https://github.com/emqx/emqx/pull/10512) データファイル内のUnicode文字の格納形式を改善し、Unicode文字を保存可能にしました。例：`SELECT * FROM "t/1" WHERE clientid = "-测试专用-"`。

- [#10568](https://github.com/emqx/emqx/pull/10568) `emqx ctl listeners`コマンドに`shutdown_count`の表示を追加しました。

- [#10588](https://github.com/emqx/emqx/pull/10588) トレースログの時間精度を秒からマイクロ秒に向上しました。例：`2023-05-02T08:43:50+00:00`から`2023-05-02T08:43:50.237945+00:00`へ。

- [#10623](https://github.com/emqx/emqx/pull/10623) `force_shutdown`設定の`max_message_queue_len`を`max_mailbox_size`に改名しました。旧名はエイリアスとして残し後方互換性を維持しています。

- [#10713](https://github.com/emqx/emqx/pull/10713) Webhookの`resource_option.request_timeout`を非表示にし、`http`の`request_timeout`値を使用するようにしました。

- [#10075](https://github.com/emqx/emqx/pull/10075) ノードリバランス/ノード退避機能を追加しました。詳細は[EIP doc](https://github.com/emqx/eip/blob/main/implemented/0020-node-rebalance.md)を参照してください。

- [#10378](https://github.com/emqx/emqx/pull/10378) Pulsarパブリッシャーブリッジを実装し、現在はパブリッシャーのみサポートしています。

- [#10408](https://github.com/emqx/emqx/pull/10408) ルールエンジンSQLライク言語にMongoDB日付型値作成用の組み込み関数3つを追加しました。

- [#10409](https://github.com/emqx/emqx/pull/10409) [#10337](https://github.com/emqx/emqx/pull/10337) スキーマレジストリで[Protocol Buffers](https://protobuf.dev/)および[Apache Avro](https://avro.apache.org/)スキーマをサポートしました。

- [#10425](https://github.com/emqx/emqx/pull/10425) OpenTSDBデータブリッジを実装しました。

- [#10498](https://github.com/emqx/emqx/pull/10498) Oracle Databaseブリッジを実装しました。

- [#10560](https://github.com/emqx/emqx/pull/10560) Apache IoTDB向けエンタープライズデータブリッジを追加しました。

- [#10417](https://github.com/emqx/emqx/pull/10417) 一時参照を排除し、設定取得性能を改善しました。

- [#10430](https://github.com/emqx/emqx/pull/10430) `retainer`機能の設定を簡素化し、`flow_control`を重要度の低いフィールドに指定しました。

- [#10511](https://github.com/emqx/emqx/pull/10511) 一部リソースログの機密情報をマスクし、セキュリティとプライバシーを向上しました。

- [#10525](https://github.com/emqx/emqx/pull/10525) MQTTパケット処理ごとのリソース使用量を削減しました。

- [#10528](https://github.com/emqx/emqx/pull/10528) ホットコードパスのメモリフットプリントを削減しました。ホットパスとはメッセージ処理、接続管理、認証、認可など頻繁に実行されるコア機能のコードです。

- [#10591](https://github.com/emqx/emqx/pull/10591) [#10625](https://github.com/emqx/emqx/pull/10625) リミッター設定を改善しました。

  - リミッター設定の複雑さを削減。

  - `configs/limiter` APIをリファクタリングに合わせて更新。

  - リミッター設定のメモリ使用量を削減。

- [#10487](https://github.com/emqx/emqx/pull/10487) レートが`infinity`のリミッターインスタンスを最適化し、メモリとCPU使用量を削減しました。

- [#10490](https://github.com/emqx/emqx/pull/10490) 以前のデフォルト接続レート制限`1000/s`を削除しました。

- [#10077](https://github.com/emqx/emqx/pull/10077) QUIC TLSのパスワード保護証明書ファイルをサポートしました。

### バグ修正

- [#10340](https://github.com/emqx/emqx/pull/10340) `systemd`経由でEMQXを停止した際にクラッシュログが出力される問題を修正しました。

- [#10369](https://github.com/emqx/emqx/pull/10369) 一部EMQXノードがダウンしている場合に`/api/v5/monitor_current` APIで発生するエラーを修正しました。

  修正前はHTTPコード500と以下のメッセージが返されることがありました：

  `{"code":"INTERNAL_ERROR","message":"error, badarg, [{erlang,'++',[{error,nodedown},[{node,'emqx@10.42.0.150'}]], ...`

- [#10407](https://github.com/emqx/emqx/pull/10407) アラームシステムのクラッシュ問題を修正しました。

  - Mnesiaのダーティ操作を活用し、余計な呼び出しを回避して`emqx_alarm`の性能を向上。

  - 既にトリガーされたアラームの再活性化に`emqx_resource_manager`を使用。

  - 新規のフェイルセーフな`emqx_alarm` APIを実装し、アラームの有効化/無効化を制御。これによりアラームタイムアウトによる`emqx_resource_manager`のクラッシュを防止。

  - アラームシステムは以下の同時発生条件でクラッシュしやすい：

    - ブリッジが繰り返しエラーでアラームを連続トリガーするなど、多数のリソースが失敗。

    - システムが非常に高負荷。

- [#10420](https://github.com/emqx/emqx/pull/10420) 認証・認可モジュールのHTTPリクエストURL作成時のパス処理を修正しました。

  - 外部サーバーが元のURLと正規化URLを同等に扱うとは限らないため、不必要なURL正規化を回避。これにより[#10411](https://github.com/emqx/emqx/issues/10411)のようなバグを防止。

  - パスセグメントが二重にHTTPエンコードされる問題を修正。

- [#10422](https://github.com/emqx/emqx/pull/10422) 単一ノードクラスターで外部プラグインが環境変数経由で設定できない問題を修正しました。

- [#10448](https://github.com/emqx/emqx/pull/10448) e5.0.3で導入されたリミッター設定の互換性問題を修正し、`capacity = infinity`設定を自動的に`burst = 0`に変換するようにしました。

- [#10462](https://github.com/emqx/emqx/pull/10462) 設定`broker.shared_dispatch_ack_enabled`を非推奨にしました。この設定はクライアント切断済みの共有サブスクリプションセッションへのメッセージ配送を防ぐ目的でしたが、e5.0.0以降は期限切れセッションの共有サブスクリプションメッセージがグループ内の他セッションに再配送されるため無効となりました。詳細は<https://github.com/emqx/emqx/pull/9104>を参照。

- [#10463](https://github.com/emqx/emqx/pull/10463) ブリッジAPIのエラーハンドリングを改善し、WebhookブリッジのURLが無効な場合は`400`エラーを返すようにしました（以前は`500`）。

- [#10484](https://github.com/emqx/emqx/pull/10484) ローリングアップグレード時に設定の優先度が反映されない問題を修正しました。例：e5.0.2で認可を変更し、e5.0.3にアップグレードすると認可がデフォルトに戻ってしまう問題。

- [#10495](https://github.com/emqx/emqx/pull/10495) 誤って削除されたリミッターAPI `/configs/limiter`を復活させました。

- [#10500](https://github.com/emqx/emqx/pull/10500) Mriaにおける複数の修正、強化、機能追加を行いました。

- `mria:join/1,2` をグローバルロックで保護し、2つのノードが同時に互いにジョインしようとする際の競合を防止しました [Mria PR](https://github.com/emqx/mria/pull/137)

- 新しい関数 `mria:sync_transaction/4,3,2` を実装しました。これは、トランザクションがローカルノードにインポートされるまで呼び出し元をブロックします（ローカルノードがレプリカントの場合）。それ以外の場合は `mria:transaction/3,2` と同様に動作します [Mria PR](https://github.com/emqx/mria/pull/136)

- `mria:running_nodes/0` を最適化しました [Mria PR](https://github.com/emqx/mria/pull/135)

- レプリカントノードで呼び出された際の `mria:ro_transaction/2` を最適化しました [Mria PR](https://github.com/emqx/mria/pull/134)

- [#10518](https://github.com/emqx/emqx/pull/10518) Mria に以下の修正と機能追加を行いました：

  - mria_membership 内で `mria_rlog:role/1` を安全に呼び出すようにし、他ノードへのRPCが失敗しても mria_membership の gen_server がクラッシュしないようにしました [Mria PR](https://github.com/emqx/mria/pull/139)

  - 将来的な機能拡張を容易にするため、`?rlog_sync` テーブルに追加フィールドを加えました [Mria PR](https://github.com/emqx/mria/pull/138)

- [#10556](https://github.com/emqx/emqx/pull/10556) `emqx_connector_http` において、初期化時に `Authorization` ヘッダーが渡されている場合、潜在的に機微なデータをラップするようにしました。

- [#10571](https://github.com/emqx/emqx/pull/10571) EMQX 停止時に不要なクラッシュレポートが出力されるのを停止しました。

- [#10659](https://github.com/emqx/emqx/pull/10659) `sysmon.os.mem_check_interval` が無効化されている場合に EMQX が起動できない問題を修正しました。

- [#10717](https://github.com/emqx/emqx/pull/10717) インフライトウィンドウが満杯の際にバッファリングレイヤープロセスが大量のCPUを使用する問題を修正しました。

- [#10724](https://github.com/emqx/emqx/pull/10724) HTTP API ドキュメントの全エンドポイントにサマリーを追加しました（`http://<emqx_host_name>:18083/api-docs` でアクセス可能）。

- [#10726](https://github.com/emqx/emqx/pull/10726) ヘルスチェック間隔および自動再起動間隔の設定が1msから1時間までの範囲をサポートするようになりました。

- [#10728](https://github.com/emqx/emqx/pull/10728) ルールエンジンで `FOREACH` - `DO` 節によりエクスポートされた変数にアクセスできない問題を修正しました。

  例として、ペイロード：`{"date": "2023-05-06", "array": ["a"]}` と以下のSQL文：

  `FOREACH   payload.date as date, payload.array as elem DO   date, elem FROM "t/#"  -- {"date": "2023-05-06", "array": ["a"]}`

  修正前は `FOREACH` によってエクスポートされた `date` 変数が `DO` 節で参照できず、SQLの出力は `[{"elem": "a","date": "undefined"}]` となっていました。

- [#10742](https://github.com/emqx/emqx/pull/10742) 認可ファイルのソース保存前にルールの正当性チェックを強制するようにしました。誤ったルールの保存により EMQX の再起動が失敗する問題を防止します。

- [#10743](https://github.com/emqx/emqx/pull/10743) ノードがクラスターに参加中にブリッジ情報やメトリクスを取得しようとするとクラッシュする問題を修正しました。

- [#10755](https://github.com/emqx/emqx/pull/10755) データブリッジのリソース更新における競合状態を修正しました。

  EMQX リソースの「削除＋作成」処理において、ブリッジ作成に時間がかかるとダッシュボードのリクエストがタイムアウトすることがありました。作成完了前にリソース更新が開始されると、設定ファイルに存在しているにもかかわらずランタイムから誤って削除されてしまう問題がありました。

  本修正により、ブリッジリソース更新時の競合状態を解消し、新規リソースの正確な識別と追加を保証、ランタイムと設定ファイルの状態の整合性を維持します。

- [#10761](https://github.com/emqx/emqx/pull/10761) ダッシュボードリスナーの SSL 証明書のデフォルト値が正しく補間されず、`verify_peer` と `cacertfile` がデフォルト設定の場合に HTTPS にアクセスできない問題を修正しました。

- [#10672](https://github.com/emqx/emqx/pull/10672) リスナーの `ssl_options` にデフォルト値がない場合に起動失敗する問題を修正しました。例として、`EMQX_LISTENERS__WSS__DEFAULT__BIND='0.0.0.0:8089' ./bin/emqx console` のようなコマンドでクラッシュしていました。

- [#10738](https://github.com/emqx/emqx/pull/10738) TDengine データブリッジで「スーパーテーブル」と「テーブルの自動作成」をサポートしました。修正前はスーパーテーブルをテンプレートに含む挿入が失敗していました。

  例：`insert into ${clientid} using msg TAGS (${clientid}) values (${ts},${msg})`

- [#10746](https://github.com/emqx/emqx/pull/10746) ルールエンジンのテストAPI `rule_test` にイベント `$events/delivery_dropped` のサポートを追加しました。

- [#10747](https://github.com/emqx/emqx/pull/10747) ルールエンジン関数の時刻フォーマットに関する修正をバージョン4.4から移植しました。

- [#10760](https://github.com/emqx/emqx/pull/10760) ノードがクラスターに参加中にブリッジ統計ページを取得すると発生する「internal error 500」を修正しました。

- [#10801](https://github.com/emqx/emqx/pull/10801) API `/topics/{topic}` および `/topics` におけるトピック名の二重パーセントデコードを回避しました。

- [#10817](https://github.com/emqx/emqx/pull/10817) ブリッジリソースオプション `auto_restart_interval` の設定値処理を修正し、`infinity` の設定を可能にしました。

## 5.0.3

_リリース日: 2023-05-08_

### 機能強化

- [#10128](https://github.com/emqx/emqx/pull/10128) SSL MQTT リスナー向けに OCSP ステープリングをサポートしました。

- [#10156](https://github.com/emqx/emqx/pull/10156) 設定のオーバーレイ順序を変更しました：

  新規インストールの場合、`emqx.conf` と環境変数が API 更新済み設定（`cluster.hocon`）の上にオーバーレイされます。

  旧バージョンからアップグレードした場合（`data` ディレクトリに `cluster-override.conf` が存在する場合）は従来通り、`cluster-override.conf` が `emqx.conf` と環境変数の上にオーバーレイされます。

  `data/configs/cluster-override.conf` は非推奨とみなされます。アップグレード後は、`emqx.conf` を更新して `cluster-override.conf` で上書きされている設定を削除し、`cluster-override.conf` の設定を `cluster.hocon` に移行することを推奨します。

  アップグレード後も `local-override.conf`（存在する場合）は従来通り読み込まれますが、設定を `emqx.conf` に統合することを推奨します。

- [#10164](https://github.com/emqx/emqx/pull/10164) TLS MQTT リスナー向けに CRL チェックをサポートしました。

- [#10207](https://github.com/emqx/emqx/pull/10207) OpenAPI（swagger）ドキュメントの可読性を向上しました。以前は長文かつ翻訳されていない `summary` ドキュメントがありましたが、スキーマの i18n データベースの簡潔な `label` フィールドを利用するようにしました。

- [#10210](https://github.com/emqx/emqx/pull/10210) 無害なエラーレベルログを削減しました。以前は Mria の停止・再起動時に Mnesia コールバック（フック）失敗が時折発生していましたが、停止前にコールバックを解除するようにしました。[Mria PR](https://github.com/emqx/mria/pull/133) も参照してください。

- [#10224](https://github.com/emqx/emqx/pull/10224) Helm チャートに `clusterIP` をカスタマイズするオプションを追加し、固定IPを設定可能にしました。

- [#10263](https://github.com/emqx/emqx/pull/10263) Elixir 式評価用のコマンド `eval-ex` を追加しました。

- [#10278](https://github.com/emqx/emqx/pull/10278) すべてのゲートウェイのディレクトリ構造をリファクタリングしました。

- [#10206](https://github.com/emqx/emqx/pull/10206) すべてのデータブリッジで非同期クエリモードをサポートしました。

  以前はリソース（ブリッジなど）のクエリモードを同期に設定すると、非同期呼び出しをサポートしていてもバッファが同期的にコネクターを呼び出していました。

- [#10306](https://github.com/emqx/emqx/pull/10306) ほとんどのブリッジで非同期クエリモードをサポートしました。

  これは [#10206](https://github.com/emqx/emqx/pull/10206) の追従変更です。以前は一部のブリッジ（Cassandra、MongoDB、MySQL、Postgres、Redis、RocketMQ、TDengine）が同期クエリモードのみ作成可能でしたが、非同期モードも対応しました。

- [#10318](https://github.com/emqx/emqx/pull/10318) ルールエンジンのSQL言語のFROM句で、これまでダブルクォート（"）のみ許可されていたものを、シングルクォート（'）もサポートしました。

- [#10336](https://github.com/emqx/emqx/pull/10336) ルールエンジンの設定管理用に `/rule_engine` API エンドポイントを追加しました。

- [#10354](https://github.com/emqx/emqx/pull/10354) `bad max_heap_size` 設定時のエラーメッセージをより具体的にし、`message_queue_too_long` エラー発生時に現在値と最大値をログに記録するようにしました。

- [#10358](https://github.com/emqx/emqx/pull/10358) `flapping_detect/conn_congestion/stats` 設定を非表示にし、`flapping_detect.enable` を非推奨にしました。

- [#10359](https://github.com/emqx/emqx/pull/10359) API ハンドラーで使用されない場所でのメトリクスの暗黙的収集を停止し、代わりにクラスタ全体のメトリクスを収集する別のバックプレーンRPCを導入しました。

- [#10373](https://github.com/emqx/emqx/pull/10373) トレース作成時に HTTP API で `payload_encode=[text,hidden,hex]` オプションを追加し、`trace.payload_encode` 設定を非推奨にしました。

- [#10381](https://github.com/emqx/emqx/pull/10381) `auto_subscribe` 設定項目を非表示にし、HTTP API 経由でのみ変更可能にしました。

- [#10391](https://github.com/emqx/emqx/pull/10391) 設定ファイルを簡素化するため、多数の高度なオプションを非表示にしました。

  対象には `rewrite`、`topic_metric`、`persistent_session_store`、`overload_protection`、`flapping_detect`、`conn_congestion`、`stats`、`auto_subscribe`、`broker_perf`、`shared_subscription_group`、`slow_subs`、`ssl_options.user_lookup_fun`、および `node` と `dashboard` セクションの一部高度項目が含まれます。[#10358](https://github.com/emqx/emqx/pull/10358)、[#10381](https://github.com/emqx/emqx/pull/10381)、[#10385](https://github.com/emqx/emqx/pull/10385) も参照してください。

- [#10404](https://github.com/emqx/emqx/pull/10404) バッファワーカーのデフォルトキューモードを `memory_only` に変更しました。以前は `volatile_offload` でしたが、高負荷時にディスク操作が頻発しパフォーマンスが大幅に低下していました。

- [#10140](https://github.com/emqx/emqx/pull/10140) Cassandra を新バックエンドとしてブリッジに統合しました。現時点では Cassandra 3.x のみサポートし、4.x は未対応です。

- [#10143](https://github.com/emqx/emqx/pull/10143) RocketMQ データ統合ブリッジを追加しました。

- [#10165](https://github.com/emqx/emqx/pull/10165) InfluxDB データブリッジの `write_syntax` でエスケープされた特殊文字をサポートしました。InfluxDB ラインプロトコルに準拠した文字列要素の使用が可能です。

- [#10211](https://github.com/emqx/emqx/pull/10211) `broker.broker_perf` 設定およびAPIドキュメントを非表示にしました。`route_lock_type` と `trie_compaction` は使用頻度が低く、クラスタ全体の再起動が必要なためユーザー公開に適しません。詳細は <https://gist.github.com/zmstone/01ad5754b9beaeaf3f5b86d14d49a0b7/revisions> を参照してください。

- [#10294](https://github.com/emqx/emqx/pull/10294) MongoDB ブリッジ設定で `${field}` 構文を使い、メッセージ内のフィールドを参照して挿入先コレクションを動的に選択可能にしました。

- [#10363](https://github.com/emqx/emqx/pull/10363) Microsoft SQL Server ブリッジを実装しました。

- [#10573](https://github.com/emqx/emqx/pull/10573) 同期クエリモード使用時の Webhook ブリッジのパフォーマンスを改善しました。バッチなし設定の他ブリッジでもパフォーマンス向上が期待されます。

### バグ修正

- [#10145](https://github.com/emqx/emqx/pull/10145) 内部ヘルスチェックでエラーが報告された場合、`GET /bridges/:id` のレスポンスに `status_reason` フィールドを追加し、ブリッジが `disconnected` 状態の場合にエラー理由を含めるようにしました。障害ブリッジのアラーム作成時にも同様のエラー情報を含めます。

- [#10172](https://github.com/emqx/emqx/pull/10172) デフォルトACLルールの正規表現を修正し、ユーザー名（dashboard）で `$SYS/#` のサブスクライブが可能になりました。

- [#10174](https://github.com/emqx/emqx/pull/10174) ライブラリ `esockd` を 5.9.4 から 5.9.6 にアップグレードし、プロキシプロトコルヘッダー送信前の接続切断時の不要なエラーログを修正しました。

- [#10195](https://github.com/emqx/emqx/pull/10195) API スキーマの説明に生のHTMLが含まれていた箇所にラベルを追加し、生成ドキュメントのフォーマット崩れを防止しました。

- [#10196](https://github.com/emqx/emqx/pull/10196) 生成されるオンラインドキュメントのメニュー用にスキーマのサマリーと説明を小文字化しました。

- [#10209](https://github.com/emqx/emqx/pull/10209) バンされたクライアントをキックアウトする際に遺言メッセージ（LWT）がパブリッシュされるバグを修正しました。

- [#10225](https://github.com/emqx/emqx/pull/10225) プラグイン名が既存のプラグイン名の先頭と一致してもインストール可能にしました。例：`emqx_plugin_template_a` がインストール済みでも `emqx_plugin_template` のインストールを妨げません。

- [#10226](https://github.com/emqx/emqx/pull/10226) `/bridges` API のバリデーションエラー時に `400` を返すようにし、`500` を返す問題を修正しました。

- [#10242](https://github.com/emqx/emqx/pull/10242) ログデータのフィールド名衝突を修正し、一部デバッグログで誤った Erlang PID が報告される問題を解消しました。これによりセッションテイクオーバーのトラブルシューティングが改善されます。

- [#10257](https://github.com/emqx/emqx/pull/10257) LwM2M ゲートウェイで `auto_observe` が機能しない問題を修正しました。

  修正前は `OBSERVE` リクエストがトークンなしで送信され、LwM2M クライアントが対応できず失敗していました。

  修正後はクライアントが保持するリソースリストを正しくオブザーブでき、未知のリソースは無視され、以下の警告ログが出力されます：

  ```
  2023-03-28T18:50:27.771123+08:00 [warning] msg: ignore_observer_resource, mfa: emqx_lwm2m_session:observe_object_list/3, line: 522, peername: 127.0.0.1:56830, clientid: testlwm2mclient, object_id: 31024, reason: no_xml_definition
  ```

- [#10286](https://github.com/emqx/emqx/pull/10286) 起動失敗時のログ動作を改善しました。設定ファイル破損による起動失敗時に過剰なログ出力を抑制し、クラッシュダンプファイルの生成を防止します。

- [#10297](https://github.com/emqx/emqx/pull/10297) `eval` コマンドを Erlang 式のみ評価することで v4 との後方互換性を維持しました。Elixir 式は `eval-ex` コマンドを使用してください。

- [#10300](https://github.com/emqx/emqx/pull/10300) Elixir ビルドで環境変数経由のプラグイン設定ができない問題を修正しました。

- [#10315](https://github.com/emqx/emqx/pull/10315) `/mqtt/delayed/messages` API 呼び出し時の `limit` と `page` パラメータチェックでのクラッシュを修正しました。

- [#10317](https://github.com/emqx/emqx/pull/10317) 十分な検証前にリスナー単位の認証情報を公開しないようにしました。

- [#10323](https://github.com/emqx/emqx/pull/10323) セキュリティ上の理由から、API例のパスワードフィールドの値を `******` に置き換えました。

- [#10410](https://github.com/emqx/emqx/pull/10410) emqx.conf にゲートウェイを設定した際の設定チェック失敗を修正しました。この問題は v5.0.22 の [#10278](https://github.com/emqx/emqx/pull/10278) で導入されました。

- [#10533](https://github.com/emqx/emqx/pull/10533) ログに無害なノイズが発生する問題を修正しました。

  特に同期呼び出しが遅いブリッジで、返信を期待していない接続プロセスに遅延返信が送られ、以下のようなエラーログが出力されていました：

  ```
  2023-04-19T18:24:35.350233+00:00 [error] msg: unexpected_info, mfa: emqx_channel:handle_info/2, line: 1278, peername: 172.22.0.1:36384, clientid: caribdis_bench_sub_1137967633_4788, info: {#Ref<0.408802983.1941504010.189402>,{ok,200,[{<<"cache-control">>,<<"max-age=0, ...">>}}
  ```

  これらのログは無害ですが、ユーザーに不必要な不安を与える可能性がありました。

- [#10449](https://github.com/emqx/emqx/pull/10449) 認証 HTTP (`authn_http`) 作成時に `ssl_options` と `header` 設定の検証を追加しました。以前は誤った SSL 設定でも作成に成功し、認証全体が使用不能になる問題がありました。

- [#10548](https://github.com/emqx/emqx/pull/10548) HTTP ドライバーの競合状態を修正し、リクエストの再試行ではなくエラーとなっていた問題を解消しました。

  関連修正：[emqx/ehttpc#45](https://github.com/emqx/ehttpc/pull/45)

- [#10201](https://github.com/emqx/emqx/pull/10201) TDengine データブリッジの SQL テンプレートから冗長なデータベース名を削除しました。

- [#10270](https://github.com/emqx/emqx/pull/10270) ClickHouse データブリッジの設定ダイアログのテストボタン押下時のエラーメッセージを改善しました。

- [#10324](https://github.com/emqx/emqx/pull/10324) ダッシュボード経由で誤設定された ClickHouse ブリッジに再接続しようとした際にエラーメッセージが表示されなかった問題を修正しました。

- [#10438](https://github.com/emqx/emqx/pull/10438) DynamoDB データブリッジの設定用語の誤りを修正しました：

  - `database` を `table` に変更
  - `username` を `aws_access_key_id` に変更
  - `password` を `aws_secret_access_key` に変更

## 5.0.2

_リリース日: 2023-04-12_

### 機能強化

- [#10022](https://github.com/emqx/emqx/pull/10022) Rocky Linux 9（Red Hat Enterprise Linux 9 互換）および Intel プラットフォーム向け macOS 12 のインストールパッケージをリリースしました。

- [#10139](https://github.com/emqx/emqx/pull/10139) EMQX Helm チャートに `extraVolumeMounts` を追加し、ユーザー独自のファイル（例：ACLルールファイル）を EMQX インスタンスにマウント可能にしました。[#9052](https://github.com/emqx/emqx/issues/9052) も参照。

- [#9893](https://github.com/emqx/emqx/pull/9893) `clean_start=false` で接続した場合、ブラックリスト機能で禁止されたクライアントがパブリッシュしたメッセージをセッション内でフィルタリングするようにしました。以前は禁止クライアントのメッセージがサブスクライバーに配信されていました。

- [#9986](https://github.com/emqx/emqx/pull/9986) Helm チャートに MQTT イングレスを追加し、古い mgmt 参照を削除しました。

- [#9564](https://github.com/emqx/emqx/pull/9564) Kafka コンシューマーブリッジを実装し、Kafka からメッセージを消費して MQTT トピックにパブリッシュ可能にしました。

- [#9881](https://github.com/emqx/emqx/pull/9881) InfluxDB 接続のヘルスチェックに関するエラーログを改善しました。

- [#9985](https://github.com/emqx/emqx/pull/9985) ClickHouse データブリッジを実装しました。

- [#10123](https://github.com/emqx/emqx/pull/10123) `/bridges` API のパフォーマンスを改善しました。クラスターのノード数が多いかノードが多忙な場合にリクエストタイムアウトが発生することがありました。

- [#9998](https://github.com/emqx/emqx/pull/9998) クライアント認証用 HTTP サービス利用時のエラーログでリクエストボディを秘匿化しました。

- [#10026](https://github.com/emqx/emqx/pull/10026) メトリクスは `/bridges/:id/metrics` エンドポイントでのみ公開し、他の API 操作では返さないようにしました。

- [#10052](https://github.com/emqx/emqx/pull/10052) デーモンモードの起動失敗ログを改善しました。

### バグ修正

- [#10013](https://github.com/emqx/emqx/pull/10013) `/gateways/:name/clients` API のエラーケースの戻り値構造を修正しました。

- [#10014](https://github.com/emqx/emqx/pull/10014) Monitor API `/monitor(_current)/nodes/:node` でノードが存在しない場合に `400` ではなく `404` を返すようにしました。

- [#10027](https://github.com/emqx/emqx/pull/10027) Docker 環境で環境変数 `EMQX_NODE__NAME` によるノード名設定を可能にしました。

- [#10050](https://github.com/emqx/emqx/pull/10050) Bridge API で存在しないリソースに対して一貫して `404` ステータスコードを返すようにしました。

- [#10055](https://github.com/emqx/emqx/pull/10055) 設定パラメータ `mqtt.max_awaiting_rel` が機能していなかった問題を修正しました。

- [#10056](https://github.com/emqx/emqx/pull/10056) `/bridges` API のステータスコードを修正しました。

  依存中のルールがあるデータブリッジ削除時は `403` ではなく `400` を返します。

  データブリッジが有効でない状態での操作（開始・停止・再起動）呼び出し時も `403` ではなく `400` を返します。

- [#10066](https://github.com/emqx/emqx/pull/10066) `/bridges_probe` および `[/node/:node]/bridges/:id/:operation` API 呼び出しのエラーメッセージを読みやすく改善し、HTTP ステータスコードを `500` から `400` に変更しました。

- [#10074](https://github.com/emqx/emqx/pull/10074) `PUT /authorization/sources/:type` でリクエストボディの `type` と URL の `type` が一致するかチェックするようにしました。

- [#10079](https://github.com/emqx/emqx/pull/10079) `shared_subscription_strategy` の説明誤りを修正しました。

- [#10085](https://github.com/emqx/emqx/pull/10085) `/authorization/sources/:source[/*]` で存在しないソースへのリクエストに一貫して `404` を返すようにしました。

- [#10098](https://github.com/emqx/emqx/pull/10098) MongoDB 認可設定時に MongoDB コネクターがクラッシュする問題を修正しました。

- [#10100](https://github.com/emqx/emqx/pull/10100) 強化認証利用時にクライアントが遅延または失われた Auth メッセージによりクラッシュする問題を修正しました。

- [#10107](https://github.com/emqx/emqx/pull/10107) ブリッジ API の操作で未知の `bridge-id` に対し `400` ではなく `404` を返すようにしました。

- [#10117](https://github.com/emqx/emqx/pull/10117) クラスター参加中のノードに他ノードでインストール済みのプラグインがない場合のエラーを修正しました。参加ノードが必要なプラグインを他ノードからコピーします。

- [#10118](https://github.com/emqx/emqx/pull/10118) EMQX レプリカントノードの手動クラスター参加に関する問題を修正しました。

- [#10119](https://github.com/emqx/emqx/pull/10119) `statsd.server` が空文字列設定時のクラッシュを修正しました。

- [#10124](https://github.com/emqx/emqx/pull/10124) MongoDB のデフォルトハートビート間隔を延長し、MongoDB ログファイルへの過剰なログ記録リスクを低減しました。

- [#10130](https://github.com/emqx/emqx/pull/10130) ダッシュボードで環境変数由来の値が文字化け表示される問題を修正しました。

- [#10132](https://github.com/emqx/emqx/pull/10132) `systemctl stop emqx` 実行時に発生する一部エラーログを修正しました。以前は `jq` と `os_mon` アプリケーションが適切に停止されていませんでした。

- [#10144](https://github.com/emqx/emqx/pull/10144) emqx CLI が emqx ディレクトリが読み取り専用の場合に Erlang cookie を設定できない問題を修正しました。

- [#10154](https://github.com/emqx/emqx/pull/10154) ブリッジおよびコネクターのデフォルト `resume_interval` を `health_check_interval` と `request_timeout / 3` の最小値に変更し、リクエストタイムアウト問題を解決しました。

- [#10157](https://github.com/emqx/emqx/pull/10157) 新規リスナー作成時にデフォルトレート制限設定が正しく適用されない問題を修正しました。

- [#10237](https://github.com/emqx/emqx/pull/10237) `/nodes/:node[/metrics|/stats]` API で未知のノード名に対し `404` を返すようにしました。

- [#10251](https://github.com/emqx/emqx/pull/10251) 使用中のイングレス型ブリッジ削除時にルール依存関係の警告が表示されない問題を修正しました。

- [#10313](https://github.com/emqx/emqx/pull/10313) コアまたはレプリカントノード起動時に `cluster-override.conf` ファイルをコアノードからのみコピーするようにしました。

- [#10327](https://github.com/emqx/emqx/pull/10327) 回復不能なデータブリッジエラー受信時に「actions.failed.unknown」ルールメトリクスカウンターを増加させないようにしました。

- [#10095](https://github.com/emqx/emqx/pull/10095) MySQL コネクターのバッチモードで、クライアントが不要な `PREPARE` ステートメントを繰り返し送信しサーバーリソースを枯渇させる問題を修正しました。

## 5.0.1

_リリース日: 2023-03-10_

### 機能強化

- [#10019](https://github.com/emqx/emqx/pull/10019) QUICリスナーの低レベルチューニング設定を追加しました。
- [#10059](https://github.com/emqx/emqx/pull/10059) ルールエンジンAPIから返されるエラーを、スタックトレースを含む生のエラーをダンプするのではなく、より人間に読みやすい形式に整形しました。
- [#9213](https://github.com/emqx/emqx/pull/9213) HelmチャートにPod Disruption Budgetを追加しました。
- [#9949](https://github.com/emqx/emqx/pull/9949) QUICトランスポートのマルチストリーム対応およびQUIC TLSのca-cert対応を追加しました。
- [#9932](https://github.com/emqx/emqx/pull/9932) `bridges`に新しいバックエンドとして`TDengine`を統合しました。
- [#9967](https://github.com/emqx/emqx/pull/9967) 新しい共通TLSオプション 'hibernate_after' を追加し、アイドル接続ごとのメモリフットプリントを削減します。デフォルトは5秒です。

### バグ修正

- [#10009](https://github.com/emqx/emqx/pull/10009) `GET /trace/:name/log` の `bytes` パラメータが符号付き32ビット整数を超えないように検証を追加しました。

- [#10015](https://github.com/emqx/emqx/pull/10015) 環境変数から提供された誤ったEMQXノードクッキーによるエラーを防止するため、フェイルファスト機構を実装しました。\
  以前は誤ったクッキーが提供されてもコマンドはノードへのpingを試み、「Node xxx not responding to pings」というエラーメッセージが表示されていました。\
  新しい実装では、クッキーの不一致が検出されると、クッキーが誤っている旨のメッセージをログに記録し、pingを試みずにエラーコード1でコマンドを終了します。

- [#10020](https://github.com/emqx/emqx/pull/10020) バッチ処理有効時（`batch_size` > 1）の非同期モードでのブリッジメトリクスの問題を修正しました。

- [#10021](https://github.com/emqx/emqx/pull/10021) `emqx_ctl cluster join` コマンドのターゲットノードが起動していない場合のエラーメッセージを修正しました。

- [#10032](https://github.com/emqx/emqx/pull/10032) クラスター内の一部ノードのリソースがまだ「initializing/connecting」状態の場合、`bridges/` APIがリソースのメトリクス情報欠如によりクラッシュする問題を修正しました。メトリクス情報のないリソースは無視されます。

- [#10041](https://github.com/emqx/emqx/pull/10041) InfluxDBブリッジにおいて、`write_syntax` ドキュメントに整数値プレースホルダー注釈を追加し、`timestamp` フィールドに定数値を設定可能にしました。

- [#10042](https://github.com/emqx/emqx/pull/10042) `core` クラスターがパーティション化された際（例：coreノードがクラスターを離脱した場合）の `replicant` ノードの挙動を改善しました。\
  以前はcoreクラスターが完全に復旧するまでreplicantノードがcoreノードへの接続をリバランスできず、`[error] line: 182, mfa: mria_lb:list_core_nodes/1, msg: mria_lb_core_discovery divergent cluster` というエラーメッセージが表示されていました。

- [#10054](https://github.com/emqx/emqx/pull/10054) Data-Bridgeの `/bridges_probe` APIで接続テスト時にパスワードが難読化されたまま使用される問題を修正しました。

- [#10058](https://github.com/emqx/emqx/pull/10058) 未使用のQUIC TLSオプションを非推奨化しました。QUICリスナーで使用されるTLSオプションは以下のみです：

  - cacertfile
  - certfile
  - keyfile
  - verify

- [#10076](https://github.com/emqx/emqx/pull/10076) Webhookブリッジのエラー処理を修正し、接続タイムアウトを再試行可能なエラーとして扱うようにしました。\
  修正前は接続タイムアウトが回復不能なエラーとして扱われ、リクエストが破棄されていました。

- [#10078](https://github.com/emqx/emqx/pull/10078) 無効なQUICリスナー設定がセグメンテーションフォルトを引き起こす問題を修正しました。

- [#10084](https://github.com/emqx/emqx/pull/10084) 異なるEMQXバージョンのcoreノードをクラスターに参加させる際の問題を修正しました。

  [Mria PR](https://github.com/emqx/mria/pull/127)

- [#10086](https://github.com/emqx/emqx/pull/10086) HTTPクライアントehttpcを `0.4.7` にアップグレードしました。\
  これ以前のバージョンでは、認証・認可・WebhookのHTTPクライアントが、`body`が空であってもContent-Typeヘッダーが設定されている場合にクラッシュする可能性がありました。\
  詳細は [ehttpc PR#44](https://github.com/emqx/ehttpc/pull/44) をご参照ください。

- [#9939](https://github.com/emqx/emqx/pull/9939) Mnesia起動前でも `emqx ctl cluster` コマンドを実行可能にしました。\
  これにより、EMQXの `replicant` ノードで `manual` ディスカバリーストラテジーが利用可能になりました。

- [#9958](https://github.com/emqx/emqx/pull/9958) Client IDが存在しない場合に `clients` APIが返すエラーコードとエラーメッセージを修正しました。

- [#9961](https://github.com/emqx/emqx/pull/9961) `bin/emqx` で非ブートコマンド実行時にノード名やクッキーの設定ファイル解析を回避するようにしました。

- [#9974](https://github.com/emqx/emqx/pull/9974) メモリ使用量をダッシュボードと同じデータソースからstatsdおよびPrometheusに報告するように修正しました。\
  修正前はコンテナ環境で適切に動作しない古いデータソースを使用していました。

- [#9997](https://github.com/emqx/emqx/pull/9997) Swagger APIスキーマ生成を修正しました。`deprecated` メタデータフィールドはSwagger仕様に従い常にboolean型となります。

- [#10007](https://github.com/emqx/emqx/pull/10007) Kafkaブリッジの設定 `memory_overload_protection` のデフォルト値を `true` から `false` に変更しました。\
  EMQXは過負荷保護によりメッセージがドロップされた場合にログとカウンターで記録しますが、デフォルトではこれらに基づくアラートがなく、`true` のままだと通知なしにメッセージが失われる可能性があります。\
  現状では管理者がリスクと利点を理解した上で明示的に設定することを推奨します。

- [#10087](https://github.com/emqx/emqx/pull/10087) InfluxDBへのデータ挿入時に `timestamp` 設定が空（未定義）の場合、デフォルトテンプレート `${timestamp}` を使用するようにしました。\
  これ以前はテンプレート未指定時に誤ったタイムスタンプが挿入されていました。

## 5.0.0

_リリース日: 2023-02-03_

EMQX Enterprise 5.0は完全に新しいリリースです。本バージョンでは新しいクラスターアーキテクチャを実装し、主要機能を洗練させ、多数の新機能を導入しました。

### **新しいCore + Replicaクラスタリングアーキテクチャ**

EMQX Enterprise 5.0は全く新しいCore + Replicaクラスタリングアーキテクチャを採用し、より優れたスケーラビリティとレジリエンスを提供します。

- 単一クラスターで最大23ノード、1億以上のMQTT接続をサポート可能となり、EMQX Enterprise 4.xと比べて[10倍の増加](https://www.emqx.com/en/blog/how-emqx-5-0-achieves-100-million-mqtt-connections)を実現しました。
- Replicantノードはステートレスであるため、動的スケーリング時もクラスターのパフォーマンスが安定します。
- 大規模展開時のスプリットブレインのリスクを低減し、ビジネスへの影響を最小化します。

[EMQX Kubernetes Operator](https://www.emqx.com/en/emqx-kubernetes-operator)はこの新しいクラスタリングアーキテクチャに対応しており、EMQXでスケーラブルかつステートレスなMQTTサービスを簡単にデプロイ可能です。

### MQTT over QUICのサポート

トランスポート層にQUICを採用することで、EMQX Enterprise 5.0はMQTT over QUIC伝送プロトコルをサポートします。

MQTT over QUIC（Quick UDP Internet Connections）は、IoTネットワークにおいて低レイテンシで信頼性が高く安全なデータ通信を提供することを目的とした新しいトランスポートプロトコルです。性能テストの結果から、MQTT over QUICは従来のネットワークプロトコルが抱える遅延や信頼性の問題、高レイテンシやセキュリティの脆弱性を克服できることが示されています。そのため、MQTT over QUICはIoV（Internet of Vehicles）やモバイルデータ収集シナリオにおけるデータ収集方法を革新する可能性があると言われています。

EMQX Enterprise 5.0では、MQTT over QUICリスナーを作成し、EMQ SDKを使ってIoTデバイスと接続できます。EMQはOASISのメンバーとしてMQTTプロトコルのドラフトを提出しています。

詳細は[MQTT over QUIC: Next-Generation IoT Standard Protocol](https://www.emqx.com/en/blog/getting-started-with-mqtt-over-quic-from-scratch)をご参照ください。

### 視覚化された**ルールオーケストレーションと双方向データ統合**

EMQX Enterprise 5.0はIoTデータのリアルタイム処理機能を提供し、より柔軟でローコードな方法でサードパーティデータシステムとの統合をサポートします。

**Flowデザイナーによる視覚的オーケストレーションルール**

EMQX Enterprise 5.0はEMQXダッシュボードに視覚的なFlowsページを追加し、ルール管理を容易にしました。Flowsエディターでは、データのフィルタリング、処理、ブリッジのフローを簡単に閲覧・監視できます。IoTハードウェアとデータフローの接続を視覚化することで、開発者はビジネスに意味のある作業に集中できます。

将来的にはドラッグ＆ドロップによるルールオーケストレーションとデータブリッジ作成をサポートする予定です。

**より柔軟な双方向データ統合**

デバイスから外部システムへのデータブリッジに加え、EMQX Enterprise 5.0はルール処理後に外部データシステムから特定クライアントへのデータブリッジもサポートします。例えば他のMQTTサービスやKafkaなどです。

双方向データ統合はクラウドからデバイスへのメッセージ送信に適しており、大規模メッセージのリアルタイム処理と配信をサポートするEMQX 5.0はIoTサービスの応用シナリオに多くの可能性を提供します。

**ディスクベースのバッファキュー**

EMQX Enterprise 5.0はデータブリッジサービスをより良くサポートするためにバッファキュー機能を提供します。この機能により、異常接続時に生成されたメッセージを一時的にキャッシュし、接続復旧後に送信を継続できます。

このバッファキュー機能はデータ統合の信頼性を確保し、ビジネスの可用性を大幅に向上させます。

**対応データ統合**

EMQX Enterprise 5.0は現在、以下のデータシステムとの統合をサポートしています：

1. Webhook
2. MQTT
3. Kafka
4. InfluxDB
5. MySQL
6. Redis
7. GCP Pub/Sub
8. MongoDB

今後さらに多くのデータシステムをサポート予定です。ご期待ください。

### **強化されたセキュリティ管理**

**より柔軟なアクセス制御**

EMQX Enterprise 5.0はパスワード認証、LDAP、JWT、PSK、X.509証明書などの認証オプションを提供し、メッセージのパブリッシュおよびサブスクライブに対する認可チェックも行います。

設定ファイルに加え、EMQXダッシュボードからもアクセス制御を設定可能で、より柔軟かつユーザーフレンドリーな方法です。このダッシュボード設定により、EMQXクラスターのアクセス制御を再起動なしで有効化できます。

また、クラスターおよびノードレベルでの統計メトリクスを提供し、アクセス制御の稼働状況を監視しやすくしています。主な指標は以下の通りです：

- Allow: 認証／認可成功数
- Deny: 認証／認可失敗数
- No match: クライアント認証／認可データ未検出数
- Rate: リクエスト率

**Limiterによる過負荷保護**

EMQXは過負荷保護機構と新しいLimiter機能を導入しました。Limiterはより正確かつ階層的なレート制御を提供し、クライアント、リスナー、ノードレベルでのクライアント動作制限をサポートします。

これら2つの機能の組み合わせにより、クライアントの過負荷や過剰なリクエストトラフィックを防ぎ、システムの安定稼働を保証します。

### 使いやすく観測性が向上したEMQXダッシュボード

EMQX Enterprise 5.0ではEMQXダッシュボードを新しいUIデザインスタイルで再設計し、視覚的な体験を向上させ、より強力で使いやすい機能をサポートします。ユーザーはクライアント接続の管理、各種サブスクライブ／パブリッシュリクエストの認証・認可、データブリッジやルールエンジンを通じた異なるデータシステムとの統合を新しいEMQXダッシュボードで行えます。

**主な改善点は以下の通りです：**

- アクセス制御管理
- Flowsエディターによるデータ統合の視覚化
- より強力なホットコンフィグレーション
- スロウサブスクリプションやログトレースなどの診断ツールの充実
- 保持メッセージ管理やパブリッシュスケジュールの延期など強力なデータ管理機能

### より柔軟な拡張性

EMQX Enterprise 5.0では、スタンドアロンのプラグインパッケージで拡張プラグインをコンパイル、配布、インストールできるようになりました。これらのパッケージはダッシュボード経由でアップロードし、EMQXクラスターを再起動せずに設定を完了できます。

標準プラグインには完全なドキュメントとウェブサイトURLが付属し、ユーザーは簡単に利用方法を理解し、開発者とコミュニケーションを取れます。

**使いやすいExHook/gRPC**

ユーザーは複数のExHookを同時に作成可能です。関連メトリクスにより、各ExHookに登録されたフック（およびその引数）の詳細な使用統計を確認でき、ExHook拡張の負荷を把握しやすくなっています。

**より“ネイティブ”なマルチプロトコル接続**

ゲートウェイは統一設計レイヤーで再実装されました。EMQX Enterprise 5.0は各プロトコル機能ごとに独自のクライアント管理ページとセキュリティ認証設定を提供し、よりプロトコルネイティブなアクセス管理を可能にします。

各ゲートウェイは独自の認証方式を設定できるため、異なるゲートウェイデバイスの認証情報を相互に分離し、高度なセキュリティ要件に対応できます。
