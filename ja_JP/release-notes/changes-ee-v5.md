# EMQX Enterprise Version 5

## 5.10.6

*リリース日: 2026-12-07*

### 概要

EMQX Enterprise 5.10.6では、アイドル状態のMQTT接続のメモリ使用量を削減し、クラスター分断後の共有サブスクリプションを復元、プラグインおよびデータ統合の回復性を向上させました。また、Ubuntu 26.04パッケージを追加しています。アップグレード前に、混在バージョンクラスターの設定、CONNECTのUser Property制限、および遅延応答を受ける可能性のあるHTTPアクションを確認してください。

### アップグレードノート

- [#19454](https://github.com/emqx/emqx/pull/19454) クラスターに5.3.0未満のノードが含まれる場合、アップグレード前に`gen_rpc_insecure_fallback`のログを確認してください。`rpc.insecure_fallback`のデフォルトは`false`に変更されました。古いピアを接続したままにする場合は、すべてのノードで明示的に`true`に設定してください。

- [#18983](https://github.com/emqx/emqx/pull/18983) MQTT 5クライアントは、デフォルトでCONNECTプロパティに最大100組、Willプロパティにさらに100組のUser Propertyペアを送信できます。必要に応じて`mqtt.max_connect_user_properties`を調整するか、`infinity`に設定してください。MQTTリスナーはCONNECTを最初のパケットとして要求するようになりました。

- [#19253](https://github.com/emqx/emqx/pull/19253) 長いリクエストタイムアウトを持つHTTPベースのコネクターでは、`max_inactive`を最長予想応答時間以上に設定してください。HTTP接続に未処理のリクエストがある場合、EMQXは最後にリクエストを送信してからの時間が60秒と`max_inactive`の大きい方に達すると再接続を行います。デフォルトのタイムアウト設定は変更ありません。

- [#19716](https://github.com/emqx/emqx/pull/19716) [#20116](https://github.com/emqx/emqx/pull/20116) バンドルされたCA証明書を使用するHTTPSコネクターを確認してください。本リリースでは2026年10月20日付のMozilla CAセットに更新し、Hackneyの証明書パス検証も更新しました。特定の信頼アンカーが必要な場合は`cacertfile`を明示的に設定してください。

- [#20156](https://github.com/emqx/emqx/pull/20156) 大きなHTTPヘッダーを送信するクライアントおよび統合を確認してください。ダッシュボード、REST API、WebSocketリスナーはデコード済みHTTP/2ヘッダーに32 KBの制限を設け、HTTP/1.1リクエストで100行を超えるヘッダーにはHTTP 431を返します。この32 KB制限はExHookおよびExProtoサーバーからのgRPCレスポンスヘッダーおよびトレーラーにも適用されます。

- [#20192](https://github.com/emqx/emqx/pull/20192) `plugins.install_dir`を変更する場合は設定ファイルまたは`EMQX_PLUGINS__INSTALL_DIR`で設定し、ノードを再起動してください。

- [#19883](https://github.com/emqx/emqx/pull/19883) プロセス環境変数を読み取るルールSQLを`jq`に更新しました。`env`および`$ENV`は空のオブジェクトを返します。

- [#19030](https://github.com/emqx/emqx/pull/19030) [#19305](https://github.com/emqx/emqx/pull/19305) `GET /api/v5/configs`のプレーンテキストエクスポートはグローバル管理者アカウントを使用し、バックアップファイルのダウンロードは管理者アカウントを使用します。ビューアは編集済みJSON構成とバックアップファイルリストへのアクセスを維持します。

### 改善点

#### メモリとネットワーク

- [#19850](https://github.com/emqx/emqx/pull/19850) アイドルMQTT接続は`mqtt.idle_timeout`の半分経過後に休止状態になり、3秒から15秒の範囲で制限されます。休止中の接続はキープアライブチェック間も休止可能です。キープアライブの期限タイミングは変更ありません。

- [#19750](https://github.com/emqx/emqx/pull/19750) [#19852](https://github.com/emqx/emqx/pull/19852) 定期的なグローバルガベージコレクションはデフォルトで15分毎に実行されます。各スイープはCPUスパイクを減らすため、間隔の前半に作業を分散します。`node.global_gc_interval`を`disabled`に設定すると無効化されます。

- [#19764](https://github.com/emqx/emqx/pull/19764) Erlang分散およびクラスターRPCソケットバッファのデフォルトは1088 KiBに変更されました。これにより、大きな読み込みの後に小さな読み込みが続く場合のメモリ保持が削減されます。

#### プラグインとデプロイ

- [#19106](https://github.com/emqx/emqx/pull/19106) [#19285](https://github.com/emqx/emqx/pull/19285) パブリッシュフックはプラグインがメッセージをパーシステンスしたことを報告可能になりました。HTTPパブリッシュAPIは、サブスクリプションがマッチしなくてもHTTP 200とメッセージIDを返します。クラスターリンクはメッセージを保存したクラスター内でパーシステンス状態を保持します。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04パッケージを追加しました。

### バグ修正

#### MQTTとクラスタリング

- [#20065](https://github.com/emqx/emqx/pull/20065) [#20142](https://github.com/emqx/emqx/pull/20142) ルーティングスキーマv3を使用すると、コアノード間の分断が解消された後に共有サブスクリプションが復元されます。EMQXはダウンまたはクラスターから離脱したノード上のメンバーへのメッセージ配信を停止し、クラスターから離脱したノードのメンバーや15分間ダウン状態の複製ノード上のメンバーを削除します。

- [#19147](https://github.com/emqx/emqx/pull/19147) [#20141](https://github.com/emqx/emqx/pull/20141) クライアントがスイープ中に切断してもセッションレジストリのクリーンアップは継続されます。ノード再起動直後に接続するクライアントは登録を保持し、同じクライアントIDの後続接続がセッションを引き継げます。

- [#19643](https://github.com/emqx/emqx/pull/19643) [#19730](https://github.com/emqx/emqx/pull/19730) [#20140](https://github.com/emqx/emqx/pull/20140) WebSocket接続は、完全なMQTTパケットに続く不完全または無効なパケットを含むフレームでパケット順序を保持します。EMQXは不正な可変長バイト整数とUser Propertiesを一貫して処理します。避難やリバランス後の通常のセッション期限切れはエラーログを生成しません。

- [#20239](https://github.com/emqx/emqx/pull/20239) コアノードの参加・離脱やノードの正常シャットダウン時に発生する局所ルーティングシャードの断続的なクラッシュを修正しました。

- [#20029](https://github.com/emqx/emqx/pull/20029) [#20203](https://github.com/emqx/emqx/pull/20203) MQTT-SNはQoS -1のパブリッシュに対してゲートウェイ認証とパブリッシュ認可を適用します。クラスターリンクはルート複製操作を検証します。

- [#20124](https://github.com/emqx/emqx/pull/20124) [#20233](https://github.com/emqx/emqx/pull/20233) Erlang/OTPを27.3.4.2-11に更新しました。JWT認証でJWKSを更新する長時間プロセスに影響したHTTPクライアントのメモリリークを修正し、Erlang外部タームのデコードの信頼性を向上させました。

- [#19431](https://github.com/emqx/emqx/pull/19431) [#19989](https://github.com/emqx/emqx/pull/19989) [#20149](https://github.com/emqx/emqx/pull/20149) [#20194](https://github.com/emqx/emqx/pull/20194) QUICスタックを更新し、`gen_rpc`を3.5.4にアップグレードしてクラスターRPCのセキュリティを強化しました。

#### データ統合

- [#18976](https://github.com/emqx/emqx/pull/18976) [#19490](https://github.com/emqx/emqx/pull/19490) [#20111](https://github.com/emqx/emqx/pull/20111) GreptimeDBアクションは、恒久的に拒否された書き込みの再試行を停止します。バッチ内の一部メッセージがローカル変換に失敗した場合、EMQXは有効なポイントをGreptimeDBに送信し、変換に失敗した各メッセージのエラー理由を保持します。コネクターは引用符付き文字列、整数範囲、タグテンプレートを一貫して処理します。数値またはブールタグ列を文字列に変更する必要がある場合は、新しい測定値に書き込みます。GreptimeDBは既存のタグ列の型変更をサポートしません。

- [#19534](https://github.com/emqx/emqx/pull/19534) [#19107](https://github.com/emqx/emqx/pull/19107) [#20061](https://github.com/emqx/emqx/pull/20061) [#19081](https://github.com/emqx/emqx/pull/19081) HTTPアクションは、再試行可能なHTTPレスポンスエラーをアクションバッファに返し、`resume_interval`と`request_ttl`で再試行を制御します。HTTPアクションとGCP Pub/Subプロデューサーは一時的な接続切断も再試行します。GCP Pub/Subコンシューマーの接続テストは実行中のソースを切断しなくなりました。

- [#19921](https://github.com/emqx/emqx/pull/19921) コネクターのヘルスチェックは、アクションやソースの追加に成功した後、保留中の再試行をキャンセルします。これにより、回復中に同じチャネルが再度追加されるのを防ぎます。

- [#19369](https://github.com/emqx/emqx/pull/19369) [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQLアクションはヘルスチェックとSQL準備後にテーブルロックを解放します。接続は`emqx`というアプリケーション名でPostgreSQLに識別されます。

- [#19994](https://github.com/emqx/emqx/pull/19994) [#20145](https://github.com/emqx/emqx/pull/20145) [#19844](https://github.com/emqx/emqx/pull/19844) KafkaおよびConfluentプロデューサーで`required_acks = none`の場合のメモリ増加を修正しました。RocketMQアクションの再作成は古いプロデューサーオプションを破棄します。MongoDBアクションは接続チェックアウトタイムアウトを引き起こす冗長なヘルスチェックを回避します。

#### プラグイン、ダッシュボード、運用

- [#18957](https://github.com/emqx/emqx/pull/18957) [#19364](https://github.com/emqx/emqx/pull/19364) [#19406](https://github.com/emqx/emqx/pull/19406) [#20115](https://github.com/emqx/emqx/pull/20115) プラグインアップロードは不完全なインストールから回復可能で、拒否または失敗したアップロード時にインストール済みパッケージを保持します。EMQXが既に提供するアプリケーションをバンドルするプラグインは、EMQXがロードしたコピーを使用します。インストールエラーは競合するプラグインバージョンを特定し、対処方法を説明します。

- [#19368](https://github.com/emqx/emqx/pull/19368) [#19372](https://github.com/emqx/emqx/pull/19372) プラグインのクラスター同期は要求されたバージョンの実行を維持します。ノードローカルの`plugins.states`設定はプラグインアプリケーション起動時にローカルのままです。

- [#18886](https://github.com/emqx/emqx/pull/18886) [#19617](https://github.com/emqx/emqx/pull/19617) バックアップ同期は間隔とタイムアウトを検証し、正常なHTTP同期後の誤ったTLS証明書パスエラーを回避します。バックアップエクスポートはデータディレクトリ名で始まる設定値の警告を出さなくなりました。

- [#19003](https://github.com/emqx/emqx/pull/19003) [#18877](https://github.com/emqx/emqx/pull/18877) 部分的なAPIキー更新は省略されたフィールドを保持します。ロールベースアクセス制御で拒否されたリクエストの監査記録には認証済みIDとパスパラメータが含まれます。

- [#20088](https://github.com/emqx/emqx/pull/20088) [#19056](https://github.com/emqx/emqx/pull/19056) [#20135](https://github.com/emqx/emqx/pull/20135) [#20189](https://github.com/emqx/emqx/pull/20189) ダッシュボードユーザーはユーザーメニューから自身のパスワードを変更可能です。OIDC設定更新はマスク済みJWKSファイルを保持します。管理者はSAMLサービスプロバイダーメタデータをダウンロード可能で、LDAPシングルサインオンは空パスワードを認証失敗として扱います。

- [#20165](https://github.com/emqx/emqx/pull/20165) ダッシュボードとREST APIの認証およびCORSレスポンスのHTTP/2レスポンスヘッダーを修正しました。

- [#19773](https://github.com/emqx/emqx/pull/19773) [#19802](https://github.com/emqx/emqx/pull/19802) [#19564](https://github.com/emqx/emqx/pull/19564) [#19896](https://github.com/emqx/emqx/pull/19896) 大きなTCP、TLS、WebSocket入力のデバッグログは短いプレフィックスを表示します。GCP Pub/Subのログとトレースはリクエストボディをマスクし、`payload_encode = hidden`設定のログハンドラはペイロードをマスクしてもログフォーマッタがクラッシュしません。ライセンス情報は非ASCII名を正しく表示します。

## 5.10.5

*リリース日: 2026-09-17*

EMQX 5.10.5へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 改善点

#### プラグイン

- [#17449](https://github.com/emqx/emqx/pull/17449) EMQX Backup Syncプラグインを追加しました。これはプライマリクラスターからセカンダリクラスターへData Backup APIを通じて選択された設定とサポートされるテーブルデータを定期的に同期します。プラグインはセカンダリクラスターにのみインストール・実行され、プライマリクラスターへのHTTPS接続にTLSオプションの設定をサポートします。ダッシュボードユーザーやAPIキーは同期されません。

- [#17887](https://github.com/emqx/emqx/pull/17887) EMQX REST API経由の同期MQTTリクエスト/レスポンスフロー用に`emqx_sync_request`プラグインを追加しました。リクエストカウンターと現在の保留状態のノードローカルCLI診断も提供します。

#### パフォーマンス

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証および認可リソースのバッファワーカープールの生成を停止しました。これらのリソースは常に`simple_sync_query`を通じてクエリされ、バッファワーカーをバイパスするため、以前生成されたワーカーはアイドル状態でした。

- [#18138](https://github.com/emqx/emqx/pull/18138) [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプションHTTP APIのディープページクエリを改善しました。各ターゲットノードでメモリ内のサブスクリプション行を蓄積し、ページネーションバッチごとに1回のRPCを回避します。

#### アクセス制御

- [#17864](https://github.com/emqx/emqx/pull/17864) ダッシュボードユーザーおよびAPIキーのエンドポイントは、特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）と他のスコープを混在させたスコープリストを拒否します。4つの特権スコープは管理者相当の効果を持つため、制限付きスコープリストと組み合わせることは意味がありません。管理者相当のスコープのみ、または非特権スコープのみを使用してください。既存の混在スコープは次回更新まで機能しますが、次回更新時に分割が必要です。

#### データ統合

- [#17948](https://github.com/emqx/emqx/pull/17948) DynamoDBコネクターにAWS IAMロール認証を追加しました。アクセスキーIDとシークレットアクセスキーが省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#17472](https://github.com/emqx/emqx/pull/17472) IoTDB REST APIコネクターのヘルスチェックのオーバーヘッドを、すべてのデータベースをリストする代わりにバージョンクエリで制限しました。

- [#18917](https://github.com/emqx/emqx/pull/18917) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - `bootstrap_hosts`は`[::1]:9092`や`[fd00::5]:9092,host2:9093`のような角括弧付きIPv6アドレスを受け入れます。
  - コネクターはIPv6のみ解決されるホスト名やIPv6アドレスを広告するブローカーに接続可能です。
  - 新しい`socket_opts.ip_family`オプションでIPアドレスファミリーを選択可能です。デフォルトの`auto`はIPv4を優先し、次にIPv6を試行します。`ipv6`はIPv6のみ、`ipv4`はIPv4のみ接続します。

  Kafkaクライアントライブラリのアップグレードにより、SASL再認証中に保留中の同期プロデュース要求がタイムアウトする問題も修正されました。

#### デプロイメント

- [#17593](https://github.com/emqx/emqx/pull/17593) `emqx ctl relup upgrade`に`--force`フラグを追加しました。デフォルトでは`data/patches/`に`*.beam`ホットパッチファイルがある場合、アップグレードを拒否します。`--force`を指定するとパッチを保持して強制的に進行します。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、互換ディストリビューション向けにEnterprise Linux 10 (EL10)パッケージを追加しました。

- [#18118](https://github.com/emqx/emqx/pull/18118) macOS 26 (Tahoe)パッケージのリリースを開始しました。

### バグ修正

#### コアMQTT機能

- [#17729](https://github.com/emqx/emqx/pull/17729) WS/WSSリスナーのオプション更新時に発生する「address already in use」一時エラーを修正しました。TLS証明書ローテーションなどでポートを再バインドする際、OSが古いソケットを解放していない場合に再試行を行います。

- [#17522](https://github.com/emqx/emqx/pull/17522) グローバルセッションレジストリからの古いエントリを削除するスロットル付きバックグラウンドスイープを追加しました。セッション所有者が正常に登録解除せず終了した場合にエントリが残る問題を解決します。スイープはノードごとに毎秒最大500行を走査し、10分に1回以下に制限します。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5のユーザープロパティ解析コストを二次から線形に削減しました。以前は多くのプロパティを含むCONNECT、PUBLISH、SUBSCRIBEパケットでスケジューラ時間が超線形に増加していました。解析はエントリ数に線形スケールし、ワイヤ順序を保持します。

- [#18356](https://github.com/emqx/emqx/pull/18356) MQTT接続はノード起動完了まで拒否されるようになり、認証、認可、プラグインセキュリティフックが有効になる前にリスナーがトラフィックを処理しなくなりました。`GET /status`は起動中にHTTP 503を返し、ロードバランサーがノードを迂回可能です。

- [#18538](https://github.com/emqx/emqx/pull/18538) マルチテナンシークライアントリストが名前空間変更後の永続セッションを追従しない問題を修正しました。`clean_start=false`で名前空間が変わった場合、旧名前空間にクライアントが残り、新名前空間に含まれませんでした。クライアントリストと名前空間ごとのクライアント数は常に接続時の名前空間を反映します。

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。以前はリスナーがトラフィックを受け入れ続け、パブリッシュクライアントがルールエンジンなどで`hook_callback_exception`エラーを引き起こしました。リスナーを先に停止し、アプリケーション停止中はトラフィックを処理しません。シャットダウン開始時点で`GET /status`はノードを非稼働と報告し、ロードバランサーは新接続を停止します。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECTパケット前に受信した不正パケットは接続を閉じ、接続プロセスのクラッシュを防止します。

#### セキュリティ強化

- [#18205](https://github.com/emqx/emqx/pull/18205) データバックアップアーカイブのインポート時に、バックアップファイルの内容が対象テーブルにのみ復元されるよう検証を強化しました。

- [#17451](https://github.com/emqx/emqx/pull/17451) [#17553](https://github.com/emqx/emqx/pull/17553) バックアップファイルのダウンロードをダッシュボード管理者のみに制限しました。APIキー呼び出しは機密レコードを含まないアーカイブのダウンロードは可能です。

- [#17531](https://github.com/emqx/emqx/pull/17531) JSON処理中のまれなメモリ安全問題を修正するため`jiffy`を1.1.4にアップグレードしました。

- [#17652](https://github.com/emqx/emqx/pull/17652) Prometheus設定APIがプッシュゲートウェイヘッダーに保存された`Authorization`ヘッダー値を返す問題を修正し、APIレスポンスでこれらの値をマスクします。

- [#17857](https://github.com/emqx/emqx/pull/17857) 認証・認可バックエンドクエリトレース、JWT署名鍵、HTTPコネクターリクエストヘッダー、Prometheus設定APIレスポンス、認証作成レスポンスなどの機密データのマスキングを強化しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期のデバッグログに成功した設定変更の結果を含めなくなりました。結果にはHTTP認証ヘッダーテンプレートなどの秘密情報が含まれることがあります。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用RESTエンドポイントは秘密情報を平文で返さなくなりました。

  - `GET /listeners`および`GET /listeners/{id}`はリスナーの`ssl_options.password`を`******`と表示します。
  - `GET /exhooks`および`GET /exhooks/{name}`はgRPCクライアントの`ssl.password`を`******`と表示します。
  - `POST /license`の監査ログはリクエストボディを`******`で記録し、ライセンスキーが`GET /audit`に表示されません。

  `******`を含むボディでリスナーやexhookサーバーを更新しても秘密は変更されません。

  HOCONを0.46.3にアップグレードし、配列型設定内の機密値を`******`で表示し、設定検証エラーログに機密値を表示しなくなりました。

- [#18262](https://github.com/emqx/emqx/pull/18262) [#18867](https://github.com/emqx/emqx/pull/18867) QUICスタックをquicer 0.4.9 (msquic 2.5.7)にアップグレードし、CVE-2026-32179のセキュリティ修正を含みます。

#### アクセス制御

- [#17645](https://github.com/emqx/emqx/pull/17645) JWT認証で使用するJWKS取得クライアントのHTTP/1.1プロトコル準拠を強化しました。Erlang/OTPの`inets` HTTPクライアントの長年のデフォルトである空の`TE:`ヘッダーを送信しないようにし、`TE: trailers`を明示的に送信します。PingFederateなどのIDプロバイダーが空の`TE`ヘッダーを拒否する問題を解決します。

- [#17643](https://github.com/emqx/emqx/pull/17643) `plain`パスワードハッシュアルゴリズムが大文字小文字違いのパスワードを認証時に受け入れる問題を修正しました。

- [#17651](https://github.com/emqx/emqx/pull/17651) `POST /authentication`で認証プロバイダーの秘密情報がマスクされずに返される問題を修正しました。作成レスポンスはリスト・取得エンドポイントと同様にマスクします。

- [#18147](https://github.com/emqx/emqx/pull/18147) ダッシュボードと管理APIのスコープベース認可を強化し、HTTPルーターと同様にリクエストパスを正規化（パーセントデコード、`.`および`..`の解決）します。既知のAPIルートにマッピングされないリクエストは、スコープ制限付きダッシュボードユーザーで拒否されます。

- [#18200](https://github.com/emqx/emqx/pull/18200) 明示的なスコープなしで作成されたAPIキーの更新失敗を修正しました。APIキー作成・更新リクエストは`unset`またはロールデフォルトと一致するスコープリストを明示的なスコープなしとして扱い、読み取り結果の再送信を許可し、将来互換の暗黙スコープを保持します。デフォルト管理者も明示的リストではなく暗黙のロールデフォルトスコープを使用します。既存の明示的ロールデフォルトスコープは起動時に`unset`に変換されます。

- [#18997](https://github.com/emqx/emqx/pull/18997) ダッシュボードユーザーのスコープがロールのデフォルトセットと一致する場合の保存エラーを修正しました。APIは`unset`またはロールデフォルトと一致するスコープリストを明示的なスコープなしとして扱い、将来のロールデフォルト変更に追従します。

- [#18963](https://github.com/emqx/emqx/pull/18963) `POST /api/v5/api_key`で`desc`または`enable`フィールドが省略された場合のHTTP 500エラーを修正しました。キーは空のメモで作成され、デフォルトで有効になります。未知のリクエストフィールドは無視されます（例：`description`は`desc`のエイリアスではありません）。

#### データ統合

- [#17538](https://github.com/emqx/emqx/pull/17538) Redis Sentinelリソースが単一のグローバルSentinelマネージャーを共有していた問題を修正しました。同一ノードの複数Sentinelリソースは独立したSentinelサーバーリストと認証情報を保持し、他リソースのSentinel設定を経由して接続しません。

- [#17627](https://github.com/emqx/emqx/pull/17627) PostgreSQLコネクターのプリペアドステートメント無効時のバッチ実行を修正しました。異なるSQLテンプレートの同時バッチアクションが同一接続で交錯し、`protocol_violation`や`invalid_sql_statement_name`エラーを引き起こしていました。

- [#17701](https://github.com/emqx/emqx/pull/17701) PostgreSQLアクションで、バッチSQLテンプレートが行を返す場合（例：`SELECT ...`）の`badarith`エラーを修正しました。バッチは行返却SQLをサポートしません。クラッシュではなく明確な非対応エラーを返します。

- [#17954](https://github.com/emqx/emqx/pull/17954) 低書き込み率時のGreptimeDB非同期バッチのフラッシュ漏れを修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storageコネクターのヘルスチェックがコンテナ数過多でタイムアウトまたは大きな帯域コストを発生させる問題を修正しました。#16935の補完修正です。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafkaクライアントライブラリ`brod`を4.5.4から4.5.5にアップグレードしました。Kafka 2.2.0に対するコンシューマーグループ参加失敗（`member_id_required`）を修正し、割り当てられたメンバーIDを再試行に使用します。

- [#17597](https://github.com/emqx/emqx/pull/17597) 認証が必要なMongoDB 8.0+への接続失敗を修正しました。ドライバーは認証前に`buildInfo`を問い合わせて認証方式を選択していましたが、MongoDB 8.0は認証済み呼び出し元のみ許可します。ドライバーはプローブをスキップし、全対応バージョンが受け入れるSCRAM-SHA-1を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備・状態チェックを修正し、SQLを実行せずに解析し、トップレベルのDDL/DCL/TCL文を拒否します。ペイロードプレースホルダーが最後のバインドパラメータの場合、4000バイト超のテキストペイロードのサポートも改善しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) GCP PubSubコンシューマーソースで、サービスアカウントにトピックのサブスクリプション作成権限がない場合、後に権限が付与されても`connected`にならない問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) ConfluentプロデューサーコネクターのTLSピア検証を有効にするオプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSubプロデューサー・コンシューマーコネクターのTLSピア検証を有効にするオプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクター更新後にアクションバッファワーカーがブロックされ、メッセージが次の再試行間隔までキューに残る問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) KafkaおよびPulsarコネクターがヘルスチェックタイムアウト時に`disconnected`状態になる問題を修正し、`connecting`状態に遷移して内部バッファメッセージの破棄を防止します。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafkaプロデューサーアクションの再試行メトリクスを修正しました。`retried`、`retried.success`、`retried.failed`カウンターはブローカー再接続後に内部バッファが再送したメッセージを反映し、最終的な成功・失敗を判別可能にしました。これまでは内部再試行回数に関わらず0のままでした。`success`と`failed`カウンターは影響を受けず重複カウントされません。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafkaプロデューサーで`max_linger_time`がメモリモードバッファに再適用されるようになりました（Kafkaクライアントライブラリwolffを4.1.11にアップグレード）。フルバッチ未満のバッファ時、`max_linger_time`までメッセージを待ち、プロデュース要求の頻度を減らします。フルバッチ分のデータが揃うと即送信し、パブリッシュパスは遅延しません。デフォルト`max_linger_time=0`は即送信動作を維持します。

  Azure Event HubsおよびConfluentプロデューサーコネクターも同じクライアントライブラリを使用し、同様に適用されます。

- [#18251](https://github.com/emqx/emqx/pull/18251) 強制停止されたワーカー後に残った古いgRPCチャネルが原因で再起動に失敗するGreptimeDBコネクターを修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷時に接続・切断を繰り返すGreptimeDBコネクターを修正しました。ヘルスチェックは保留中の書き込み待ちを行わず、GreptimeDBが応答しない場合のみ失敗します。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearchアクションの`index`および`id`値をリクエストパス作成時にURLエンコードするようにしました。`#`や`/`などの文字がテンプレート値に含まれても、リクエストターゲットを変更せず単一パスセグメント内のリテラルテキストとして扱います。JSONリクエストボディは影響を受けません。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSubプロデューサー・コンシューマーコネクターのAPIレスポンスで`service_account_json`値がマスクされずに返される問題を修正しました。コネクター作成・取得時は`******`で返します。

- [#18328](https://github.com/emqx/emqx/pull/18328) SnowflakeコネクターがSnowflakeエンドポイント接続時に設定された`ssl`オプションを適用するようになりました。以前は`ssl`設定を無視し、サーバー証明書を検証していませんでした。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Serverアクションおよびバッチ挿入有効時のMySQLアクションのテンプレート`INSERT`文の検証と安全なレンダリングを改善しました。EMQXはSQL文を作成時に解析し、無効なSQLを拒否し、レンダリング時にSQLコンテキストに応じたエスケープを行います。

  コメントやサポートされないSQL構文を含む既存テンプレートは更新が必要です。サポートされる構文は定数、文字列と文字列補間、算術、関数、条件、条件演算子です。MySQLは`ON DUPLICATE KEY UPDATE`をサポートし、ClickHouseは`FORMAT Values`と`FORMAT JSONCompactEachRow`、TDengineは`INSERT ... USING ... TAGS`とテーブル識別子補間をサポートします。

  MySQLブリッジはすべての接続で`ANSI_QUOTES`と`NO_BACKSLASH_ESCAPES`を無効化します。ClickHouseブリッジはSQLテンプレートからバッチ値区切り文字を推測し、設定された`batch_value_separator`を無視します。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合のSQLテンプレートレンダリングを修正しました。Dorisバッチ挿入はDoris互換の構文とエスケープを使用し、MySQLテンプレートはエスケープされたドル記号を正しく処理します。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengineアクションのエラーを修正しました。アクションが見つからない場合、エラーはアクションIDではなくコネクターIDを示していました。

#### プラグイン

- [#17875](https://github.com/emqx/emqx/pull/17875) クラスターのプラグイン設定に存在せずローカルで動作していない古い展開済みプラグインディレクトリを無視するようプラグイン管理HTTP APIを修正しました。これらの古いパッケージはプラグイン一覧・詳細・設定・スキーマレスポンスに表示されず、操作APIで操作不能になり、HTTPインストールAPIで同じパッケージの再インストールを妨げません。プリインストール済みプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。起動時およびHTTP APIアクセス時に、`plugins.states`で有効化・無効化されていない展開済みパッケージがある場合はエラーログを出力します。

- [#17710](https://github.com/emqx/emqx/pull/17710) CLI経由のプラグインインストール時の`failed_to_get_plugin_config_from_cluster`警告を修正しました。`emqx ctl plugins install`は`fresh_install`モードでプラグインをインストールし、新規インストールプラグインのクラスタ設定検索をスキップし、クラスター内の各ノードでの`config_not_found_on_node`警告を回避します。`--cluster`フラグを追加し、指定すると単一コマンドで全稼働ノードにパッケージを配布・インストールします。

- [#17934](https://github.com/emqx/emqx/pull/17934) プラグインパッケージのインストール時に、コードをロードする前にアプリケーション宣言、設定スキーマ、デフォルト設定を検証するよう修正しました。

- [#18334](https://github.com/emqx/emqx/pull/18334) ノード再起動後にプラグインが起動に失敗する問題を修正しました。`emqx_plugins`アプリケーションを依存に宣言するプラグインはノード起動を10秒遅延させ、再起動後に有効だが起動していない状態になります。EMQXはこの依存宣言を無視し警告をログに出します。バンドルプラグインは宣言しません。起動タイムアウト時のエラーログに起動していない宣言済みアプリケーションを列挙します。

- [#18338](https://github.com/emqx/emqx/pull/18338) プラグインの起動順序を変更し、すべてのEMQXアプリケーション起動後にプラグインが起動するようにしました。プラグインは`applications`リストに任意のEMQXアプリケーションを宣言可能です。以前は`emqx_management`など起動が遅いアプリケーションを宣言すると再起動後にプラグインが起動しませんでした。

- [#18469](https://github.com/emqx/emqx/pull/18469) ホットアップグレード（relup）プラグインはターゲットバージョン文字列の検証とアップグレードパス互換性をチェックし、不適合または不正なアップグレードパッケージはインストール済みリリースを削除・上書きせずに拒否します。

#### ゲートウェイ

- [#17885](https://github.com/emqx/emqx/pull/17885) LwM2Mゲートウェイが`password`、`secret`、`private_key`、`access_token`などの機密REGISTERクエリフィールドを登録/更新MQTTレポートに含める問題を修正しました。

- [#18044](https://github.com/emqx/emqx/pull/18044) LwM2M登録クエリパラメータを含む構造化CoAPパケットのデバッグログから機密フィールドをマスクしました。

- [#17395](https://github.com/emqx/emqx/pull/17395) CoAPゲートウェイのObserve通知は`gateway.coap.notify_type`設定を尊重し、ACK待ち中の確認可能Observe通知をキューに保留し、静かに破棄しません。

- [#17427](https://github.com/emqx/emqx/pull/17427) JT/T 808ゲートウェイスキーマ検証を修正し、`allow_anonymous`が`true`の場合に`registry`および`authentication`の空または省略を許可しました。以前は`not_empty`バリデータが両フィールドに適用され、匿名モードで使用しないにもかかわらず空文字列送信時に400エラーを返していました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイは認証時に受け入れた電話番号を接続IDとして使用し、不一致の登録コード認証試行や異なる電話番号のアップリンクフレームを拒否します。

- [#18825](https://github.com/emqx/emqx/pull/18825) CoAP Observe通知がACK欠落後に再送されず、後続通知が保留キューでブロックされる問題を修正しました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SNはスリープクライアントのスリープ期間満了時に設定されたWillメッセージをパブリッシュし、正常切断時にはWillメッセージをパブリッシュしなくなりました。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) クラスターRPC層が予期しない理由（例：`{no_exists, cluster_rpc_mfa}`）で中断した際、REST APIおよびCLIの設定更新コマンドが`function_clause`クラッシュレポートでクラッシュする問題を修正しました。これらの失敗は構造化エラーとして呼び出し元に返されます。

- [#18000](https://github.com/emqx/emqx/pull/18000) コミュニティ（シングルノード）ライセンスのノードがクラスタリング対応ライセンスを持つクラスターに参加する際の起動クラッシュループを修正しました。以前はピアのライセンス同期前にクラスターメンバーシップが確立すると`SINGLE_NODE_LICENSE`エラーで起動拒否され、自動再起動監督下でクラッシュループしました。ノードはクラスタリングライセンスの同期を一定猶予期間待機し、猶予期間終了後もライセンスがない場合は起動失敗します。

- [#18013](https://github.com/emqx/emqx/pull/18013) 永続化された`mqtt.max_packet_size`がローカル設定と異なるクラスター参加時にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQXアプリケーション起動時に同期済み設定からリスナーを作成します。

- [#18861](https://github.com/emqx/emqx/pull/18861) `emqx_router_tool:scan_missing_routes/1`および`emqx_router_tool:reconcile_missing_routes/1`に渡されるオプションの検証を追加しました。無効な`chunk`や`sleep_ms`値はスキャンスロットリングを無効化したり低レベルのランタイムエラーを引き起こしました。ツールは無効値や未知のオプションキー（例：誤字`chunks`）を拒否し、問題のあるオプションを特定するエラーを発生させます。

#### 可観測性

- [#17709](https://github.com/emqx/emqx/pull/17709) JSONログフォーマッタのクラッシュを修正しました。ログフィールドにタプル値（例：`authenticator_result`や`authentication_result`認証トレースイベントの`result`フィールド）が含まれ、アクティブなフォーマッタ設定に`chars_limit`がない場合、デバッグレベルのログやトレースイベントが`FORMATTER CRASH`行に置き換わっていました。これらのイベントは正しくフォーマットされるようになりました。

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheusでパブリッシュクオータ超過パケットメトリクスを`emqx_packets_publish_quota_exceeded`として公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) クラスター参加中のノードでダッシュボードメトリクスAPI（`GET /api/v5/monitor_current`および`GET /api/v5/monitor`）が`500 INTERNAL_ERROR`を返す問題を修正しました。参加中ノードのアプリケーション再起動時にメトリクスサンプリングが失敗しても許容し、残りの到達可能ノードの集計を返し警告ログを出し、リクエスト全体の失敗を防ぎます。また、`DELETE /api/v5/monitor`の成功時に毎回ログされていた誤警告`clear_monitor_metrics_rpc_errors`を修正しました。

- [#18694](https://github.com/emqx/emqx/pull/18694) SSO認証ユーザーが作成した監査レコードを含む結果ページで`GET /api/v5/audit`がHTTP 500を返す問題を修正しました。

#### API

- [#18067](https://github.com/emqx/emqx/pull/18067) 非ASCII文字（例：中国語）を含むファイル名のファイルをリストできないファイル転送API（`GET /api/v5/file_transfer/files`）の問題を修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効なUnicodeエスケープシーケンスを含む設定を`PUT /configs`で送信すると内部エラーになる問題を修正し、無効なエスケープを特定する検証エラーを返すようにしました。

- [#18816](https://github.com/emqx/emqx/pull/18816) [#18820](https://github.com/emqx/emqx/pull/18820) `PUT /api/v5/telemetry/status`でリクエストボディに`enable`フィールドがない場合に`500 INTERNAL_ERROR`とErlangスタックトレースを返す問題を修正しました。エンドポイントは`400 BAD_REQUEST`と検証メッセージを返します。APIドキュメントは`enable`を必須とし、デフォルト値を表示しません。これはエンドポイントがデフォルトを適用したことがないためです。

#### CLI

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners`出力のフィールド名誤字を修正しました。`enbale`が`enable`に変更されました。出力を解析するスクリプトは修正が必要です。

## 5.10.4

*リリース日: 2026-06-01*

EMQX 5.10.4へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 改善点

#### セキュリティ強化

- [#17039](https://github.com/emqx/emqx/pull/17039) ダッシュボードユーザー管理エンドポイントへのAPIキーアクセスを制限しました。以前は`administrator`ロールのAPIキーがHTTP Basic認証で`POST/DELETE /users/:username/mfa`や`POST /users/:username/change_pwd`を呼び出せ、他ユーザーのMFAリセットやパスワード変更が可能でした。これらのエンドポイントはAPIキーアクセス時に`401 API_KEY_NOT_ALLOW`を返します。ダッシュボードユーザーは従来通りBearerトークン（JWT）セッションで自身のMFA・パスワードを管理可能です。

- [#17169](https://github.com/emqx/emqx/pull/17169) データバックアップエンドポイント経由でのダッシュボードアカウントおよびAPIキーのエクスポート・インポートをAPIキーから制限しました。`POST /data/export`はAPIキー呼び出し時に`dashboard_users`と`api_keys`のmnesiaテーブルセットを結果アーカイブから静かに除外し、`POST /data/import`はこれらのテーブルセットを含むアップロード時に`403 FORBIDDEN`を返します。ダッシュボードのBearerトークン呼び出しは影響を受けず、完全なバックアップ・復元が可能です。これにより、APIキーがバックアップ経由でダッシュボード認証情報やAPIキーを取得する特権昇格経路を閉じます。

- [#17188](https://github.com/emqx/emqx/pull/17188) 未認証の`GET /status?format=json`レスポンスからEMQXリリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報漏洩を防止しました。バージョンは認証済みノード情報APIで取得可能です。

- [#17200](https://github.com/emqx/emqx/pull/17200) アップロードされたtarballのパス・トラバーサルを防止するためプラグインインストールエンドポイントを強化しました。インストールパスは`..`を含むかプラグインインストールディレクトリ外に解決されるtarballの展開を拒否します。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびそれをラップするダッシュボードアップロード）での成功したプラグインインストールは、アップロードを許可したクラスター全体の`emqx ctl plugins allow <name-vsn>`エントリを即時に取り消します。同一許可が異なるtarballで再利用されるのを防ぎます。5分のTTLは維持され、一般的なパスでの窓を早期に閉じます。

- [#17253](https://github.com/emqx/emqx/pull/17253) 公式ダウンロードサイトでプラグインパッケージの`.sha256`チェックサムサイドカーを公開し、ユーザーがダウンロードしたプラグインアーカイブの整合性を検証可能にしました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式EMQX Dockerイメージを強化し、イメージスキャナーの指摘を解消しました。

  - ランタイムイメージビルド時にDebianのセキュリティアップグレードを適用し、最新のパッチ済み`libssl3t64`を取得します。
  - 未使用の`libgnutls30t64`パッケージを削除しました。EMQXはErlang/OTP経由でOpenSSLを使用し、GnuTLSはリンクしません。`curl`の依存として存在していました。
  - Debianの`curl`パッケージを、OpenSSL、HTTP/2、HTTP/3対応のスタティックリンク済み`curl`バイナリ（<https://github.com/stunnel/static-curl>）に置き換えました。これにより`librtmp1`経由で`libgnutls30t64`が再導入されるのを防ぎます。`curl`を呼ぶコンテナのヘルスチェックは変更なしで動作します。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXYプロトコルv2経由で受信したSSLのCommon NameおよびSubjectをサニタイズし、制御文字がクライアントIDやユーザー名、パスワードなどに混入するのを防止しました。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTTの`clientid`、`username`、`password`に適用されるバイトクラスチェックを、`ClientInfo`やHTTPリクエストテンプレートの他のフィールドにも拡張しました。

  - `peersni`（TLS Server Name Indication、PROXYプロトコルv2の`authority` TLV由来も含む）を接続受け入れ境界で検証し、制御文字があれば接続拒否し警告ログを出します。
  - `mqtt.client_attrs_init`のVariform式で生成されるクライアント属性値は制御文字を含む場合破棄し警告を出します。`${client_attrs.tns}`などのテンプレートが制御文字を下流に伝播させません。
  - HTTPアクション・ブリッジコネクターのヘッダー描画は、名前または値にNUL、CR、LFが含まれるヘッダーを破棄します。

#### クラスタリング

- [#17076](https://github.com/emqx/emqx/pull/17076) 新しいルーティングテーブル同期機構を導入しました。ルーティングテーブルスキーマバージョンは`v3`に更新され、`v2`との後方互換性を保持します。

  スキーマv3では、各ノード（コアまたはレプリカント）が自身を指すルーティングテーブルエントリの完全所有権を持ち、ピアノードは読み取り専用アクセスのみを持ちます。これにより、分断耐性が向上し、ピアノードが他ノードの代理でルーティングテーブルを変更できなくなります。レプリカントノードの`SUBACK`レイテンシも改善されます。

  **後方互換性:** v3対応ノードがv2のみ対応ノードのクラスターに参加すると、互換モードでv2を使用します。既存ノードが互換モードの場合も同様です。クラスターをv3に切り替えるにはアップグレード後に全ノードを再起動してください。自動切り替えを防ぐには`broker.routing.storage_schema`を`v2`に設定します。

  **ダウングレード注意:** クラスターがv3に切り替わるとローリングダウングレードは不可能です。

  ノードの現在のルーティングスキーマバージョンを確認するには:

  ```bash
  emqx eval 'emqx_router:get_schema_vsn()'
  ```

- [#17156](https://github.com/emqx/emqx/pull/17156) Erlang inetポートオプションの設定を追加し、分散ポートのデフォルトバッファサイズを1 MBに設定しました。

  以前は非常に小さいバッファ（1460バイト、プラットフォームによっては約9 KB）を使用しており、分散ポートバッファ（`+zdbbl`）を大きく設定してもパフォーマンスボトルネックが発生していました。これによりクラスター通信の信頼性が向上し、`erpc timeout`エラーやMnesiaトランザクションの混雑、多コアノード対応の劣化が改善されます。

#### デプロイメント

- [#17593](https://github.com/emqx/emqx/pull/17593) `emqx ctl relup upgrade`に`--force`フラグを追加しました。デフォルトでは`data/patches/`に`*.beam`ホットパッチファイルがある場合、アップグレードを拒否します。`--force`を指定するとパッチを保持して強制的に進行します。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、互換ディストリビューション向けにEnterprise Linux 10 (EL10)パッケージを追加しました。

- [#18118](https://github.com/emqx/emqx/pull/18118) macOS 26 (Tahoe)パッケージのリリースを開始しました。

---

以降のバージョンについても同様の形式で翻訳可能です。必要に応じてお知らせください。
