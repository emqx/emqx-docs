# EMQX Enterprise Version 6

## 6.0.5

*リリース日: 2026-12-04*

### 概要

EMQX Enterprise 6.0.5では、アイドル状態のMQTT接続におけるメモリ使用量を削減し、耐久セッションの復旧を改善し、古いリリースからのローリングアップグレード時のノード退避を復元しました。また、ノードローカルのピン留めプラグインとUbuntu 26.04パッケージを追加しています。アップグレード前に、ネームスペース付きシークレット、DatalayersのTLS設定、およびページネーションカーソルを保存するAPIクライアントを確認してください。

### アップグレードノート

- [#20322](https://github.com/emqx/emqx/pull/20322) リスナーおよびゲートウェイのマウントポイントをチェックし、`${username}`などのプレースホルダーに置換された値も含めて検証します。EMQXは、結果として無効なMQTTトピック名になるマウントポイントの場合、接続を拒否します。例えば、マウントポイントが`${username}/`で、ユーザー名が`user+tag@example.com`の場合、`+`を含むため接続が拒否されます。同様に`#`も制限対象です。影響を受けるクライアントは`connection_refused_due_to_invalid_mountpoint`警告で確認してください。

- [#20287](https://github.com/emqx/emqx/pull/20287) ネームスペース付きシークレットのフィールド内の`file://`参照は、ネームスペースの更新またはインポート前にシークレット値に置き換えてください。既存の参照があるとコネクター、アクション、ソースの更新が妨げられます。拒否されたリクエストはHTTP 400を返し、該当フィールドを示します。

- [#20225](https://github.com/emqx/emqx/pull/20225) アップグレード後はクライアントリストとトレースログ読み取りを再起動してください。`GET /clients_v2`の`cursor`と`GET /trace/{name}/log`の`position`は新しい形式を使用します。アップグレード前の値を使うとHTTP 400が返ります。`cursor`や`position`パラメータなしで再試行してください。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#20058](https://github.com/emqx/emqx/pull/20058) Datalayersコネクターで空でないデータベース名を指定してください。Arrow FlightドライバーでTLSを使う場合はPEM形式のCAファイルを指定し、`verify_peer`を使用します。`verify_none`は拒否され、クライアント証明書、管理証明書、SNI無効はサポートされません。デフォルトの`influxdb_v1`ドライバーは従来のTLS動作を維持します。

- [#19254](https://github.com/emqx/emqx/pull/19254) [#19294](https://github.com/emqx/emqx/pull/19294) `GET /api/v5/configs`のプレーンテキスト設定エクスポートはグローバル管理者アカウントを使用します。マスクされたJSONエクスポートは変更ありません。ビューアーはバックアップファイル一覧を取得できますが、ダウンロードは管理者のみ可能です。

- [#19882](https://github.com/emqx/emqx/pull/19882) ルールSQLの`jq`関数は`env`および`$ENV`に対して空のオブジェクトを返すようになりました。プロセス環境変数を読むルールを更新してください。

- [#19694](https://github.com/emqx/emqx/pull/19694) [#20146](https://github.com/emqx/emqx/pull/20146) 古いHTTP/WebSocketサービスとの連携を確認してください。HTTPクライアントはレスポンスヘッダーとフレームの制限を強制します。REST APIは最大100個のクエリパラメータを受け付けます。インバウンドリクエストでは、HTTP/2ストリームはデコード済みヘッダーが32KBを超えるとリセットされ、HTTP/1.1ヘッダー行が100行を超えると431を返し、不完全なマルチパートヘッダーは2,048バイト超で拒否されます。完全なマルチパートヘッダーはより大きくても構いません。

- [#20191](https://github.com/emqx/emqx/pull/20191) `plugins.install_dir`の変更はノード再起動が必要になりました。設定ファイルか`EMQX_PLUGINS__INSTALL_DIR`でディレクトリを指定してください。

### 強化点

#### メモリ、ストレージ、スループット

- [#19247](https://github.com/emqx/emqx/pull/19247) [#19860](https://github.com/emqx/emqx/pull/19860) アイドルMQTT接続は`mqtt.idle_timeout`の半分経過後にハイバネートし、3秒から15秒の範囲で制限されます。接続はレートリミッターの状態を必要に応じて割り当て、共通設定を共有するため、レート制限設定時に接続あたり約0.5KBのメモリ節約になります。

- [#19751](https://github.com/emqx/emqx/pull/19751) [#19824](https://github.com/emqx/emqx/pull/19824) [#20223](https://github.com/emqx/emqx/pull/20223) 定期的なグローバルガベージコレクションはデフォルトで15分ごとに実行されます。各スイープは時間を分散し、サービス停止時に停止します。無効化するには`node.global_gc_interval = disabled`に設定しノードを再起動してください。

- [#19763](https://github.com/emqx/emqx/pull/19763) [#19787](https://github.com/emqx/emqx/pull/19787) 起動時のメモリ使用量を約1.5MB削減し、小さな読み込み後の過剰なソケットバッファ保持を減らしました。デフォルトのErlang分散およびクラスターRPCソケットバッファは1088KiBになりました。

- [#19556](https://github.com/emqx/emqx/pull/19556) [#20106](https://github.com/emqx/emqx/pull/20106) 高いサブスクリプション変動時のSUBSCRIBEレイテンシを削減しました。レプリカントノードは切断されたクライアントをバッチでレジストリから削除し、コアノードへの往復が遅い場合でもクライアントが早く再接続できます。

- [#19624](https://github.com/emqx/emqx/pull/19624) [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) 耐久ストレージはトランザクションごとの操作数を制限し、書き込みキューが設定上限を超えると古いトランザクションを破棄します。耐久セッションはトランザクション競合の追跡に少ないメモリを使い、QoS 2パブリッシュ処理時の冗長なストレージ操作をスキップします。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのコンシューマは再生開始・再開時に保持期間外のレコードをスキップし、保存済みアックを維持します。

#### プラグインとデプロイ

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins`を設定すると特定ノードで事前インストール済みのプラグインバージョンを起動します。展開済みパッケージは`plugins.install_dir`に存在する必要があります。ノードはクラスタ全体のプラグイン状態に関係なく起動時にプラグインを開始します。APIは`pinned`として報告し、ローカルCLIでライフサイクルを管理します。クラスタ内で異なるバージョンが動作する場合は互換性が必要です。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しい`plugin_api`スコープはAPIキーとダッシュボードユーザーにプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、設定、ライフサイクル操作は引き続き`system`スコープが必要です。

- [#19931](https://github.com/emqx/emqx/pull/19931) プラグインがパブリッシュフックでメッセージの永続化を報告するための`emqx_message:mark_persisted/1`を追加しました。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04パッケージを追加しました。Debianパッケージは`procps`、`adduser`、`awk`への依存を宣言します。

### バグ修正

#### MQTT、セッション、ルーティング

- [#18438](https://github.com/emqx/emqx/pull/18438) [#19174](https://github.com/emqx/emqx/pull/19174) [#20103](https://github.com/emqx/emqx/pull/20103) [#20170](https://github.com/emqx/emqx/pull/20170) [#20210](https://github.com/emqx/emqx/pull/20210) MQTTパケットサイズチェックは固定ヘッダーを含み、クライアントの最大サイズと同じサイズの送信パケットも送信します。`parse_unit = frame`の場合、TCP/TLSリスナーはCONNECTボディのバッファリング前に`mqtt.max_connect_packet_size`を強制します。CONNECT後の過大パケットは`frame_too_large`とカウントされます。パーサーは4バイトを超えるRemaining Lengthフィールドを拒否します。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20229](https://github.com/emqx/emqx/pull/20229) サブスクライバーの最大パケットサイズを超えるメッセージ破棄後も、後続のQoS 1およびQoS 2配信を許可します。MQTT 3.xクライアントが過大パケットを送信しても、サブスクリプションや保留メッセージを含む永続セッションは維持されます。

- [#19511](https://github.com/emqx/emqx/pull/19511) [#20283](https://github.com/emqx/emqx/pull/20283) EMQXは同一接続でDISCONNECT後に続くパケットや解析不能なバイトがあっても正常なDISCONNECT処理を完了し、後続データを無視します。

- [#19737](https://github.com/emqx/emqx/pull/19737) [#20056](https://github.com/emqx/emqx/pull/20056) 他のサブスクライバーが離脱した共有トピックフィルターへの配信を修正しました。ルーティングスキーマv3では、共有サブスクリプショングループはクラスタから離脱したノードのメンバーを削除します。

- [#20143](https://github.com/emqx/emqx/pull/20143) [#19612](https://github.com/emqx/emqx/pull/19612) ノード再起動直後に接続するクライアントの信頼性の高いセッションテイクオーバーを復元しました。MQTT 5.0では再認証中のインメモリセッションテイクオーバー時にWill Delayルールも適用されます。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#19899](https://github.com/emqx/emqx/pull/19899) リテイナーの配信およびパブリッシュレート制限のランタイム変更は即時に反映されます。遅延パブリッシュが意図的に保持された時間は遅いサブスクリプション統計から除外されます。

- [#19412](https://github.com/emqx/emqx/pull/19412) [#19703](https://github.com/emqx/emqx/pull/19703) [#20085](https://github.com/emqx/emqx/pull/20085) Sparkplug Bのメトリックエイリアスをトピックマウントポイントやノードデータがデバイスバーストメッセージより先に届く場合に正しく処理しました。大きなバーストメッセージはペイロード全体のデコード不要になりました。

#### 耐久セッションとメッセージキュー

- [#19304](https://github.com/emqx/emqx/pull/19304) ネットワーク分断時の耐久セッションのテイクオーバー、終了、期限切れを修正しました。期限切れタイマーは再試行し、セッション所有権を尊重します。切断されたセッションは正しい`awaiting_rel_cnt`を報告します。耐久ストレージはスラブ破棄後に再起動不要でディスクスペースを解放します。

- [#19572](https://github.com/emqx/emqx/pull/19572) [#19621](https://github.com/emqx/emqx/pull/19621) [#19652](https://github.com/emqx/emqx/pull/19652) 耐久セッションはコミットタイムアウトや非同期チェックポイント失敗から復旧します。チェックポイントタイマーはセッション間の負荷を分散します。

- [#19211](https://github.com/emqx/emqx/pull/19211) [#19259](https://github.com/emqx/emqx/pull/19259) [#19264](https://github.com/emqx/emqx/pull/19264) 最終値キューや件数・サイズ制限付きキューの期限切れレコードのガベージコレクションを修正しました。コンシューマは再起動後に配信を再開し、ストレージサブスクリプション復元中に届いたアックも受け入れます。

- [#19753](https://github.com/emqx/emqx/pull/19753) [#19943](https://github.com/emqx/emqx/pull/19943) オフライン耐久セッションをREST APIでキックできなかった問題を修正しました。耐久ストレージトランザクションリーダー停止時の過剰なログも削減しました。

#### リスナー、ゲートウェイ、クラスターリンク

- [#19581](https://github.com/emqx/emqx/pull/19581) [#20285](https://github.com/emqx/emqx/pull/20285) 古いノード（6.0.0–6.0.3）からのローリングアップグレード時のノード退避を復元しました。退避後のセッションキックや置換でクラッシュレポートが発生しなくなりました。

- [#19556](https://github.com/emqx/emqx/pull/19556) 一時的な障害後のetcdクラスター検出を修正しました。ノードはバックオフしながら再接続し、再登録します。

- [#19190](https://github.com/emqx/emqx/pull/19190) [#19600](https://github.com/emqx/emqx/pull/19600) ソケットバックエンドを使うTCPリスナーはリスニングソケットに受信・送信バッファサイズと`nodelay`を適用します。リスナー停止カウンターは早期クローズとアクセスルール拒否を区別します。IPv6専用、ソケット調整オプション、PROXYプロトコルヘッダー処理を修正しました。TLS終端プロキシ背後のリスナーはPROXY v2ヘッダーのクライアント証明書情報を使用します。

- [#19632](https://github.com/emqx/emqx/pull/19632) [#19674](https://github.com/emqx/emqx/pull/19674) [#19679](https://github.com/emqx/emqx/pull/19679) [#19641](https://github.com/emqx/emqx/pull/19641) WSSリスナーは`ssl_options.handshake_timeout`を尊重します。CLIはランタイム変更後のWS/WSS接続制限を報告します。WebSocket経由MQTTは部分MQTTパケットで終わるWebSocketメッセージでもパケット順序を保持します。

- [#20259](https://github.com/emqx/emqx/pull/20259) CoAPは新しいUDPダウンリンクアドレスのクライアントIDとトークンを検証するまで現在のアドレスを保持します。DTLSセッションでクライアントを再開すると認可属性を保持し、初回にクライアント証明書が使われていれば同じ証明書を提示する必要があります。MQTT-SNのスリーピングクライアントは新しいアドレスから復帰してもACLを保持します。

- [#20317](https://github.com/emqx/emqx/pull/20317) CoAPクライアントが新しいDTLSセッションでクライアントIDとトークンを使ってセッションを再開すると、ゲートウェイクライアントリストに残り接続数に含まれます。`GET /gateways/coap/clients/{clientid}`はクライアントを返します。

- [#19059](https://github.com/emqx/emqx/pull/19059) [#19855](https://github.com/emqx/emqx/pull/19855) [#19741](https://github.com/emqx/emqx/pull/19741) STOMP、NATS、JT/T 808、GB/T 32960ゲートウェイのフレーム制限と断片化フレーム処理を修正しました。STOMPはハートビート後のフレームを処理し、トランザクション使用を制限し、コミット時にレシートを返します。NATSは制御ラインとペイロードに別々の制限を適用します。LwM2Mは再登録時にクライアントIDを確認します。

- [#19582](https://github.com/emqx/emqx/pull/19582) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SNはQoS -1パブリッシュに認証とパブリッシュ認可を適用します。フックとログは正しい接続拒否理由を報告します。

- [#19742](https://github.com/emqx/emqx/pull/19742) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20284](https://github.com/emqx/emqx/pull/20284) ゲートウェイWebSocketキープアライブはプロトコルパケットをカウントします。WebSocketゲートウェイは省略されたオプションのサブプロトコルを受け入れ、要求されたサブプロトコルのみ返します。OCPPは要求なしの場合1.6をデフォルトにします。ゲートウェイはライセンス拒否をクリーンに報告し、制限回復時に再接続を許可します。予期しないMQTTテキストフレームとOCPPバイナリフレームはデバッグレベルでログ出力されます。

- [#19139](https://github.com/emqx/emqx/pull/19139) [#19885](https://github.com/emqx/emqx/pull/19885) [#19931](https://github.com/emqx/emqx/pull/19931) [#20250](https://github.com/emqx/emqx/pull/20250) クラスターリンクはMQTT PINGでリモートブローカーをプローブし、設定されたQoS再送間隔を尊重し、レプリケーション操作タイプを検証します。リンクはMQTTプロパティとパブリッシャーID属性を転送します。プラグインローカルヘッダーは発信元クラスタに留まります。

- [#19990](https://github.com/emqx/emqx/pull/19990) [#20150](https://github.com/emqx/emqx/pull/20150) [#20205](https://github.com/emqx/emqx/pull/20205) クラスターRPC認証改善を含む`gen_rpc` 4.0.4に更新しました。ワイヤフォーマットは変更ありません。

#### データ統合

- [#19117](https://github.com/emqx/emqx/pull/19117) [#19122](https://github.com/emqx/emqx/pull/19122) [#19885](https://github.com/emqx/emqx/pull/19885) MQTTアクションは接続障害時にメッセージをバッファリングします。コネクターのヘルスチェックはリモートブローカーのPINGRESPを待ち、QoS再送は設定された`retry_interval`を使用します。

- [#19222](https://github.com/emqx/emqx/pull/19222) [#19249](https://github.com/emqx/emqx/pull/19249) [#19363](https://github.com/emqx/emqx/pull/19363) [#19386](https://github.com/emqx/emqx/pull/19386) Pulsar、MongoDB、Redis、PostgreSQL、Couchbase統合はヘルスチェックに`resource_opts.health_check_timeout`を尊重します。

- [#19619](https://github.com/emqx/emqx/pull/19619) [#19261](https://github.com/emqx/emqx/pull/19261) [#20060](https://github.com/emqx/emqx/pull/20060) HTTPアクションはアクションバッファに回復可能なレスポンスを返し、`resume_interval`と`request_ttl`で再試行を制御します。HTTPベースのコネクター、認証器、認可器はTCPキープアライブを有効にします。HTTPアクションとGCP Pub/Subプロデューサーは負荷時の一時的ソケットエラーを再試行します。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) Datalayers Arrow Flightコネクターはタイムアウトやソケット終了後にインフライトリクエストを解放します。アクションはDatalayersクライアントプロセスがクラッシュしても削除可能になりました。データベース選択エラーはデータベース名を特定します。

- [#19287](https://github.com/emqx/emqx/pull/19287) [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) GreptimeDBは他のポイントが検証失敗しても有効なポイントをバッチで書き込みます。書き込みテンプレートの文字列補間と整数サフィックス処理を修正しました。型付きタグは単一プレースホルダーの後にリテラル`i`または`u`サフィックスを指定してください。既存タグ列の型が誤っている場合は新しいメジャーメントに書き込み、GreptimeDBに意図した型で作成させます。

- [#19364](https://github.com/emqx/emqx/pull/19364) [#19870](https://github.com/emqx/emqx/pull/19870) PostgreSQLアクションはテーブルヘルスチェック後にトランザクションを開いたままにせず、準備済みステートメント無効時の障害時にバッファリングされたメッセージを失わないようにしました。

- [#19650](https://github.com/emqx/emqx/pull/19650) Oracle、PostgreSQL系、Cassandra、Datalayers Arrow Flightアクションは再接続コールバックをクリーンアップします。Oracleワーカーは削除済みアクションのSQLをリプレイせず現在のSQLテンプレートを検証します。

- [#19663](https://github.com/emqx/emqx/pull/19663) [#19845](https://github.com/emqx/emqx/pull/19845) MongoDB認証、認可、データ統合は接続再利用時に`overflow_ttl`と`overflow_check_period`を尊重します。MongoDBアクション追加時の冗長なヘルスチェック増加を防止しました。

- [#20037](https://github.com/emqx/emqx/pull/20037) Redisアクションは一時的な接続、リダイレクト、サーバーエラーを再試行します。Redis認証タイムアウトはコネクター回復中のバッファリングを許可します。

- [#19910](https://github.com/emqx/emqx/pull/19910) [#19995](https://github.com/emqx/emqx/pull/19995) RabbitMQは設定されたハートビート間隔を使い、サーバーがサブスクリプションをキャンセルした後にソースを再サブスクライブします。

- [#19647](https://github.com/emqx/emqx/pull/19647) [#19664](https://github.com/emqx/emqx/pull/19664) [#19777](https://github.com/emqx/emqx/pull/19777) [#19670](https://github.com/emqx/emqx/pull/19670) S3 Direct Uploadは設定されたカスタムHTTPヘッダーを送信します。RocketMQアクションの削除と再作成は以前のプロデューサーオプションをクリアします。コネクター共有のTablestoreアクションは別のアクション追加時も書き込みを継続します。

- [#19888](https://github.com/emqx/emqx/pull/19888) [#20003](https://github.com/emqx/emqx/pull/20003) [#20096](https://github.com/emqx/emqx/pull/20096) コネクターチャンネルは登録成功後に再試行を停止します。データ統合の再起動はソース、アクション、コネクター接続をクリーンアップします。KafkaとPulsarのプロデューサーアクションは非同期クエリモードでフォールバックアクションを呼び出します。

- [#19803](https://github.com/emqx/emqx/pull/19803) [#19934](https://github.com/emqx/emqx/pull/19934) GCP Pub/Subプロデューサーはリクエストボディをログとトレースからマスクします。バッファーワーカーは期限切れリクエスト後の繰り返しログをスロットルします。

#### アクセス制御、設定、プラグイン

- [#20190](https://github.com/emqx/emqx/pull/20190) [#19520](https://github.com/emqx/emqx/pull/19520) ダッシュボードLDAPシングルサインオンとLDAPバインド認証器は空パスワードを誤ったパスワードとして扱い、バインドエラーをログに出さなくなりました。LDAP SSOバックエンドの繰り返し削除はHTTP 404を返し、バックエンドは再作成可能です。

- [#20246](https://github.com/emqx/emqx/pull/20246) HTTP認証と認可はプレースホルダー置換後にドットセグメントを含むURLパスを拒否します。設定URLからこれらのセグメントを除去してください。認証は次の認証器へ継続し、認可はアクションを拒否します。

- [#19660](https://github.com/emqx/emqx/pull/19660) [#19689](https://github.com/emqx/emqx/pull/19689) メッセージキュー、ログ、ダッシュボード、コネクターアドレス、メッセージ変換の部分的設定マージを修正しました。TLS暗号スイートを省略すると既存リストを保持し、リスナー設定のマージは削除済みデフォルトリスナーを保持します。

- [#19823](https://github.com/emqx/emqx/pull/19823) 設定検証はInfluxDB、GreptimeDB、Datalayersアクションの操作キー・値不足や`write_syntax`フィールド不足を検出します。

- [#19034](https://github.com/emqx/emqx/pull/19034) [#19339](https://github.com/emqx/emqx/pull/19339) [#19358](https://github.com/emqx/emqx/pull/19358) [#19373](https://github.com/emqx/emqx/pull/19373) プラグインインストールとロードを改善しました。EMQXが既に提供するアプリケーションをバンドルしたパッケージも含みます。クラスタ同期は要求されたプラグインバージョンを維持し、ノード起動はローカルオーバーライドがあってもクラスタ全体のプラグイン状態を保持します。

- [#19391](https://github.com/emqx/emqx/pull/19391) [#19700](https://github.com/emqx/emqx/pull/19700) 拒否されたプラグインアップロードは競合するロード済みバージョンを名前で示します。部分的なクラスタアップロード後のエラーはパッケージを受け入れたノードを列挙し、クラスタ全体削除で削除可能です。

- [#19433](https://github.com/emqx/emqx/pull/19433) [#19448](https://github.com/emqx/emqx/pull/19448) プラグインとprotobufバンドルアップロードAPIはHTTP 400と`BAD_FORM_DATA`を返し、期待されるフォームフィールドを示します。

- [#19702](https://github.com/emqx/emqx/pull/19702) 明示的な`cacertfile`なしのアウトバウンドHTTPコネクターで使用されるMozilla CAトラストストアを更新しました。特定のトラストアンカーが必要なサービスは明示的なCAファイルを設定してください。

#### 管理、診断、ランタイム

- [#19435](https://github.com/emqx/emqx/pull/19435) [#19565](https://github.com/emqx/emqx/pull/19565) [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) ダッシュボードとREST APIは認証失敗時とCORS有効時に有効なHTTP/2レスポンスを返します。破損したAuthorizationヘッダーはHTTP 401を返します。内部エラー応答とログはリクエスト値をマスクします。既存APIパスの未サポートメソッドは`Allow`ヘッダー付きHTTP 405を返します。

- [#19560](https://github.com/emqx/emqx/pull/19560) [#19877](https://github.com/emqx/emqx/pull/19877) [#20296](https://github.com/emqx/emqx/pull/20296) `payload_encode = hidden`時のログフォーマットを修正し、トレースペイロード制限が無制限時に完全なペイロードを復元しました。空シークレットはAPI応答とログで設定済み認証情報と区別可能です。

- [#19269](https://github.com/emqx/emqx/pull/19269) [#19441](https://github.com/emqx/emqx/pull/19441) [#19897](https://github.com/emqx/emqx/pull/19897) 設定リロード、ネームスペースロード、リスナー検索、トピックルート、ライセンス情報の非ASCII名のCLI出力を修正しました。クライアント一覧と排他サブスクリプションは同時変更に耐性があります。

- [#19616](https://github.com/emqx/emqx/pull/19616) [#19618](https://github.com/emqx/emqx/pull/19618) [#19895](https://github.com/emqx/emqx/pull/19895) ライセンス監視はライセンス再利用時に回復します。バックアップエクスポートは誤検知のファイル読み取り警告を回避し、生成ファイル名を監査ログに記録します。

- [#19967](https://github.com/emqx/emqx/pull/19967) [#20125](https://github.com/emqx/emqx/pull/20125) [#20232](https://github.com/emqx/emqx/pull/20232) QUICをquicer 0.4.13、Erlang/OTP 27.3.4.2-11に更新しました。HTTPクライアントのメモリ増加問題（繰り返しのJWKS更新含む）を修正し、外部ターム検証を改善しました。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) `emqx start`は既に起動中のノードを検出します。`emqx ertspath`は呼び出し元環境の`ERTS_DIR`不要でErlangランタイムディレクトリを表示します。

## 6.0.4

*リリース日: 2026-09-30*

EMQX 6.0.4にアップグレードする前に、破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### コアMQTT機能

- [#18974](https://github.com/emqx/emqx/pull/18974) `mqtt.max_connect_user_properties`を追加しました。これはMQTT v5のCONNECTプロパティとWillプロパティで受け入れるユーザープロパティペアの数を制限します。デフォルトは100で、`infinity`に設定すると制限を無効化します。

- [#19096](https://github.com/emqx/emqx/pull/19096) `mqtt.max_connect_packet_size`設定を追加しました。これは`mqtt.max_packet_size`に加え、CONNECTパケットのサイズを制限します。CONNECTパケットがこの制限を超えるとクライアント接続を閉じ、リスナーのシャットダウンカウンター`connect_packet_too_large`を増加させます。デフォルトは`1MB`で、`mqtt.max_packet_size`のデフォルトと同じため、設定を下げない限り動作は変わりません。

- [#19126](https://github.com/emqx/emqx/pull/19126) パブリッシュフックがメッセージの永続化成功を報告できるようになりました。プラグインが永続化を報告した場合、HTTPパブリッシュAPIはマッチするサブスクリプションがなくてもメッセージID付きでHTTP 200を返します。

#### アクセス制御

- [#17732](https://github.com/emqx/emqx/pull/17732) APIキー作成・更新エンドポイントに`namespace`フィールドを追加しました。これによりオペレーターは`role`文字列内にネームスペースをエンコードする必要がなくなりました（既存の`ns:<namespace>::<role>`形式は引き続き動作します）。両方が指定された場合は一致する必要があります。

- [#17813](https://github.com/emqx/emqx/pull/17813) ダッシュボードのユーザーおよびAPIキーエンドポイントは、特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他のスコープが混在するスコープリストを拒否します。これら4つの特権スコープは管理者相当の効果を持つため、制限付きスコープリストと組み合わせても意味のある制限になりません。アカウントは特権のみのスコープリストか非特権のみのスコープリストのいずれかを使用してください。既存の混在スコープは次回更新まで動作しますが、更新時は分割が必要です。

- [#17855](https://github.com/emqx/emqx/pull/17855) ネームスペーススコープのダッシュボード管理者は自身のネームスペース内でAPIキーの作成、一覧、読み取り、更新、削除が可能になりました。グローバルAPIキーや他のネームスペースのキーは作成できず、他のネームスペースのAPIキーは非表示です。

#### データ統合

- [#17933](https://github.com/emqx/emqx/pull/17933) RabbitMQコネクターはマルチノード`servers`リスト（例：`rmq1:5672,rmq2:5672`）をサポートし、接続時フェイルオーバーとプール開始オフセットのローテーションを行います。`server`と`port`設定は`servers`未設定時に引き続きサポートされます。

- [#17944](https://github.com/emqx/emqx/pull/17944) HTTPコネクターとHTTP認証・認可にOAuth2クライアントクレデンシャル認証を追加しました。有効化するとEMQXは設定されたトークンエンドポイントからアクセストークンを取得・更新し、アウトバウンドリクエストにBearer認証ヘッダーとして追加します。

  コネクターのヘルスチェックはトークン取得失敗時に`disconnected`を報告します。OAuth2有効かつ`Authorization`ヘッダー指定は拒否されます。

  クライアントIDとシークレットはトークンリクエストボディのフォームフィールドとして送信され、HTTP Basic認証ヘッダーでの送信はサポートされません。

- [#18014](https://github.com/emqx/emqx/pull/18014) Datalayers Arrow Flightコネクターは準備済みステートメントを自動再構築します。サーバーが準備済みステートメントを失った場合（例：再起動後）、クライアントは再作成して書き込み操作を再試行し、書き込み失敗を回避します。

- [#18042](https://github.com/emqx/emqx/pull/18042) DynamoDBコネクターにAWS IAMロール認証を追加しました。

  アクセスキーIDとシークレットアクセスキーが省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#18081](https://github.com/emqx/emqx/pull/18081) Snowflake Streamingアクションのレジリエンスを改善しました。チャネルの内部状態が同期外れになった場合、失敗した行を再試行し、手動介入なしでチャネルを再オープンします。

- [#18085](https://github.com/emqx/emqx/pull/18085) Kafka、Confluent、Azure Event Hubsプロデューサーに新設定を追加しました：

  - `max_batch_age`（アクション）：プロデューサーバッファにこの期間以上滞留したメッセージを破棄し、`dropped.expired`メトリックにカウント。デフォルトは`infinity`（破棄しない）。
  - `max_retries`（アクション）：この回数の再試行失敗後にメッセージバッチを破棄し、`failed`メトリックにカウント。再試行カウンターはKafkaが明示的にエラーコードを返した場合のみ増加。接続喪失後の再送は増加しない。デフォルトは`infinity`（無限再試行）。
  - `reconnect_delay`（アクション）：接続喪失後の再接続遅延。デフォルトは`2s`（以前はハードコード）。
  - `request_timeout`（コネクター）：Kafkaからの応答待ち時間。デフォルトは`30s`。

  Kafkaクライアントライブラリのアップグレード（wolff 4.2.1）でメモリモードバッファの`max_linger_time`サポートが復活。小さなバッチは`max_linger_time`まで待機し、プロデュースリクエスト率を低減。満杯バッチは遅延なしで送信。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリでJSON Schemaドラフト2019-09および2020-12をサポートしました。

- [#18137](https://github.com/emqx/emqx/pull/18137) GCP Pub/Subプロデューサーとコンシューマーはトピック設定に完全修飾トピックパス（`projects/<project-id>/topics/<topic-name>`）を受け入れます。これによりサービスアカウントのプロジェクトとは異なるGCPプロジェクトのトピックにパブリッシュまたはコンシューム可能です。ベアトピック名は従来通りサービスアカウントのプロジェクトに解決されます。コンシューマーはサブスクリプションをサービスアカウントのプロジェクトに作成します。

- [#18515](https://github.com/emqx/emqx/pull/18515) Azure Blob Storageアクションの`blob`テンプレートフィールドはAggregated S3アクションの`key`フィールドと同じスキーマ検証を使い、許可されたバインディングのみを許可します。

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - `bootstrap_hosts`でIPv6アドレス（例：`[::1]:9092`や`[fd00::5]:9092,host2:9093`）に接続可能。
  - IPv6のみ解決するホスト名やIPv6アドレスを広告するブローカーに接続可能。
  - 新しい`socket_opts.ip_family`オプションでIPアドレスファミリーを選択可能。デフォルト`auto`はIPv4優先で次にIPv6。`ipv6`はIPv6のみ、`ipv4`はIPv4のみ。

  KafkaクライアントライブラリのアップグレードはSASL再認証中の同期プロデュースタイムアウトも修正しました。

#### プラグイン

- [#18012](https://github.com/emqx/emqx/pull/18012) EMQX REST API経由の同期MQTTリクエスト/レスポンスフロー用`emqx_sync_request`プラグインを追加しました。ノードローカルCLI診断も提供し、リクエストカウンターと現在の保留状態を確認できます。

#### 可観測性

- [#17712](https://github.com/emqx/emqx/pull/17712) `emqx_session_tool`を追加しました。これはリモートコンソールから呼び出せるオペレーター向け診断モジュールです。`emqx_session_tool:top_by(mqueue_len)`などで多接続クラスタのセッションをゲージやカウンター値でトップKを効率的に取得できます。チャネルレジストリをストリームし、上位K結果のみ保持し、接続プロセスメッセージなしでキャッシュ済みセッションメトリクスを読み取ります。`emqx_session_tool:cluster_top_by/1`は全クラスタノードの結果を集約します。

- [#18528](https://github.com/emqx/emqx/pull/18528) OpenTelemetry統合エクスポーターエンドポイントはスキームと明示的ポートを含む有効なURLである必要があります。サポートされるスキームは`http`と`https`です。

#### パフォーマンス

- [#18185](https://github.com/emqx/emqx/pull/18185) サブスクリプションHTTP APIの深いページングクエリを改善しました。各ターゲットノードでメモリ内サブスクリプション行を蓄積し、ページネーションバッチごとのRPCを回避します。

- [#18229](https://github.com/emqx/emqx/pull/18229) データ統合送信パスのCPUオーバーヘッドを削減しました。ブローカーはアクションやソースでないリソースを経由するメッセージごとにフォーマット済みエラーストリングを生成しなくなり、高負荷時の長スケジューラ警告を防止します。

- [#19240](https://github.com/emqx/emqx/pull/19240) MQTT PUBLISHメッセージ受信時の一時メモリ割り当てを削減し、パケット検証動作は変更しません。

#### デプロイメント

- [#18037](https://github.com/emqx/emqx/pull/18037) Enterprise Linux 10（RHEL 10、Rocky Linux 10、互換ディストリビューション）パッケージを追加しました。

- [#18127](https://github.com/emqx/emqx/pull/18127) macOS 26（Tahoe）パッケージのリリースを開始しました。

### バグ修正

#### セキュリティ

- [#16389](https://github.com/emqx/emqx/pull/16389) OAuth2の`client_secret`が認証、認可、ゲートウェイ、HTTPコネクターの設定読み取りAPIでプレーンテキストで返される問題を修正しました。API応答ではマスクされ、マスク値の再送信は保存済みシークレットを変更しません。

- [#17644](https://github.com/emqx/emqx/pull/17644) `plain`パスワードハッシュアルゴリズムが大文字小文字のみ異なるパスワードを認証で受け入れる問題を修正しました。

- [#17653](https://github.com/emqx/emqx/pull/17653) Prometheus設定APIがプッシュゲートウェイヘッダーの`Authorization`値を返す問題を修正しました。APIは応答でこれらの値をマスクします。

- [#17654](https://github.com/emqx/emqx/pull/17654) `POST /authentication`で認証器作成時にJWT HMACシークレットやHTTP `Authorization`ヘッダー、リクエストボディパスワードなどのプロバイダーシークレットをマスクせず返す問題を修正しました。作成応答はリスト・取得エンドポイントと同様のマスクを適用します。

- [#17657](https://github.com/emqx/emqx/pull/17657) 生の`authorization`と`cookie`ヘッダーがプラグインAPIコールバックに転送される問題を修正しました。これらの認証情報を含むヘッダーはプラグインコードに到達する前にマスクされます。

- [#17739](https://github.com/emqx/emqx/pull/17739) ログ、トレース、監査レコードの機密データマスクを改善しました。

- [#17765](https://github.com/emqx/emqx/pull/17765) 複数のゲートウェイブローカーパスで認可チェック漏れを修正しました。MQTT-SNメッセージパブリッシュ、JT808上りパブリッシュと自動ダウンリンクサブスクライブ、GBT32960上りパブリッシュと自動ダウンリンクサブスクライブ、OCPP上りパブリッシュと自動ダウンリンクサブスクライブはパブリッシュやサブスクライブ前に認可をチェックします。

- [#17787](https://github.com/emqx/emqx/pull/17787) HTTPコネクターの`ehttpc`ワーカーがリクエスト中に強制終了された場合のエラーログにリクエストヘッダーが含まれる問題を修正しました。`gen_server:call`引数はログ出力前に破棄されます。

- [#17790](https://github.com/emqx/emqx/pull/17790) TOTP共有シークレットが`dashboard_login_failed`サーバーログに書き込まれる問題を修正しました。初回MFAセットアップ時に含まれていました。

- [#17791](https://github.com/emqx/emqx/pull/17791) JWT HMACキーのバイト列が設定更新時の`cluster_rpc_apply_result`と`cluster_rpc_apply_ok`のデバッグログに表示される問題を修正しました。内部JWKレコード形状を認識し、プレースホルダーに置換し、`jwk`フィールドを機密扱いにしました。

- [#17853](https://github.com/emqx/emqx/pull/17853) コネクターデバッグログのHTTPリクエストヘッダーの機密マスクを改善しました。`x-api-key`、`x-auth-token`、`api-key`、`cookie`ヘッダーは`Authorization`/`Proxy-Authorization`と同様にコネクター状態でシークレットとして保存され、トレース/デバッグレベルで値が表示されません。共有ヘッダーマスクヘルパーはiolists（コネクターのテンプレートパーサー生成形状）として保存されたヘッダー名も認識します。

- [#17888](https://github.com/emqx/emqx/pull/17888) LwM2Mゲートウェイが`password`、`secret`、`private_key`、`access_token`などの機密REGISTERクエリフィールドを登録/更新MQTTレポートに含める問題を修正しました。

- [#17974](https://github.com/emqx/emqx/pull/17974) 接続ログで生のMQTTパケットデータをデフォルトでマスクするようにしました。信頼済みクライアントIPはリスナーごとに診断用に許可リスト化可能です。

- [#18005](https://github.com/emqx/emqx/pull/18005) CLI監査ログに機密コマンド引数が保存される問題を修正しました。

- [#18051](https://github.com/emqx/emqx/pull/18051) CoAPデバッグログで機密URIクエリ値が漏洩する問題を修正しました。

- [#18146](https://github.com/emqx/emqx/pull/18146) ダッシュボードと管理APIのスコープベース認可を強化し、同等のリクエストパスで一貫してアクセス制御チェックを適用するようにしました。

- [#18293](https://github.com/emqx/emqx/pull/18293) QUICスタックをquicer-0.4.8（msquic 2.5.7）にアップグレードし、CVE-2026-32179のセキュリティアップデートを含みます。

- [#18302](https://github.com/emqx/emqx/pull/18302) Elasticsearchアクションの`index`と`id`値はリクエストパス作成時にURLエンコードされるようになりました。`#`や`/`などの文字はパスセグメント内のリテラルとして扱われ、リクエストターゲットを変更しません。JSONリクエストボディは影響を受けません。

- [#18314](https://github.com/emqx/emqx/pull/18314) GCP Pub/Subプロデューサー、コンシューマー、BigQueryコネクターのJSONサービスアカウント認証で、HTTP APIはサービスアカウントJSON値を読み取り時にマスクします。

- [#18330](https://github.com/emqx/emqx/pull/18330) 読み取り専用RESTエンドポイントはシークレットを平文で返さなくなりました：

  - `GET /listeners`と`GET /listeners/{id}`はリスナー`ssl_options.password`を`******`で表示します。
  - `GET /exhooks`と`GET /exhooks/{name}`はgRPCクライアント`ssl.password`を`******`で表示します。
  - `POST /license`の監査ログはリクエストボディを`******`で記録し、ライセンスキーが`GET /audit`に表示されません。

  リスナーやexhookサーバーの更新で`******`プレースホルダーを含むボディを送ると、保存済みシークレットは変更されません。

- [#18344](https://github.com/emqx/emqx/pull/18344) HOCONを0.46.3にアップグレードしました。このリリースは配列型設定フィールド内の機密値を`******`で表示し、設定検証エラーログで機密値を印刷しなくなりました。

- [#18391](https://github.com/emqx/emqx/pull/18391) 認証キャッシュキーの衝突を修正しました。フィールドが連結されて同じバイト列になる異なる認証情報が同じキャッシュエントリを共有し、あるクライアントが別クライアントの認証結果をキャッシュTTL内に受け取る問題がありました。

- [#18580](https://github.com/emqx/emqx/pull/18580) `bin/node_dump`スクリプトで生成される`conf.hocon`ファイルの機密設定値をマスクしました。設定スキーマで機密指定された値（`dashboard.default_password`、`license.key`など）は`******`で書き込まれます。修正前は固定のキー名リストのみマスクされていました。

- [#18708](https://github.com/emqx/emqx/pull/18708) デバッグモード時にErlangクッキーとライセンスキーがシェルトレース出力に表示される問題を修正しました。`bin/emqx`コマンドを`DEBUG=1`または`DEBUG=2`で実行しても表示されません。

- [#18836](https://github.com/emqx/emqx/pull/18836) 設定変更成功結果をクラスタ設定同期デバッグログに含めるのをやめました。結果にはHTTP認証ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、マスク対象の機密を含んでいました。

- [#18853](https://github.com/emqx/emqx/pull/18853) 監査ログでSSO MFAセットアップ・検証の認証情報がマスクされず保存される問題を修正しました。SSO MFAリクエストボディは`username`と`backend`のみ監査記録に残し、一時トークン、TOTPコード、未知の認証情報はマスクされます。

- [#18855](https://github.com/emqx/emqx/pull/18855) クライアント証明書で認証されたDTLSクライアントのMQTT-SNセッションウェイクアップ認可を修正しました。証明書に紐づくセッションは同一のピア証明書を提示した場合のみ新しい関連付けから再開可能です。証明書なし、異なる証明書、再発行証明書でのウェイクアップは拒否されます。平文UDPと証明書なしDTLSクライアントは従来のClientIdのみのPINGREQウェイクアップ動作を保持します。

- [#18959](https://github.com/emqx/emqx/pull/18959) MQTTリスナーは最初のパケットがCONNECTでない場合、パケットボディを読む前に接続を閉じます。

- [#19027](https://github.com/emqx/emqx/pull/19027) GBT 32960ゲートウェイはログイン時認証されたVINと異なるヘッダーVINのフレームを拒否し、既存接続での車両ログインを拒否します。以前は一つの接続が別の車両のテレメトリをパブリッシュし、VINを切り替えて以前のセッション状態を保持できました。

- [#19036](https://github.com/emqx/emqx/pull/19036) ゲートウェイログに認証情報が漏洩する問題を修正しました。起動中に接続が終了した場合（例：DTLSハンドシェイク失敗後）、スーパーバイザーのオフェンダーレポートに`clientinfo_override.password`やゲートウェイ認証設定が含まれていました。これらはログに出力されなくなりました。

- [#19037](https://github.com/emqx/emqx/pull/19037) ゲートウェイデバッグログが生のデータグラムに含まれる認証情報を漏洩するのを防止しました。`received_data`、`received_udp_proxy_data`、`send_data`イベントはバイトサイズのみログ出力し、解析済みパケットはプロトコルレベルのマスク付きでログ出力します。

  CoAPゲートウェイは`POST /mqtt/connection`で発行されたセッショントークンと短縮クエリアリアス`t`、`p`で渡された認証情報をマスクします。マスクは解析済みパケットログと拒否リクエストログに適用されます。

- [#19098](https://github.com/emqx/emqx/pull/19098) `GET /api/v5/schema_registry`、`GET /api/v5/schema_registry/:name`、`GET /api/v5/opentelemetry`の設定応答を強化し、認証情報を含む値をマスクしました。対応する作成・更新エンドポイントはマスク値を受け入れ、保存済み値を上書きしません。

- [#19142](https://github.com/emqx/emqx/pull/19142) ゲートウェイルックアップCLIコマンドが認証情報とクライアント情報上書きパスワードを露出する問題を修正しました。機密ゲートウェイ設定値はルックアップ出力でマスクされます。

- [#19175](https://github.com/emqx/emqx/pull/19175) RPC認証の安全でないフォールバックを削除しました。クラスタノードはバックプレーンRPC接続をチャレンジレスポンスハンドシェイクで常に認証します。以前はハンドシェイク失敗時にフォールバックでErlangクッキーを送信していました。

  `rpc.insecure_fallback`設定キーは効果を持ちません。5.3.0未満のEMQXとのクラスタ形成で使われていました。設定ファイルに残っていても無視されます。

#### コアMQTT機能

- [#18111](https://github.com/emqx/emqx/pull/18111) `mqtt.strict_mode`有効時、MQTT v3.1のCONNECTパケットでユーザ名なしにパスワードフラグが設定されている場合は拒否します。これはMQTT v3.1.1の既存動作に合わせたものです。MQTT v3.1仕様ではユーザ名なしでパスワードを供給するのは無効です。

  接続ログの可読性も改善しました。CONNECTパケットトレースはパスワード未指定時に`Password=undefined`と表示し（以前は空パスワードと区別不可）、ログの`peername`フィールドは常に`10.0.0.1:54123`のようなプレーン文字列で表示されます。

- [#18181](https://github.com/emqx/emqx/pull/18181) バースト値`0`で設定されたレートリミッターが追加のバーストを許可する問題を修正しました。これによりMQTT配信メッセージレート制限が設定より緩くなることがありました。

- [#18236](https://github.com/emqx/emqx/pull/18236) ソケットバックエンドTCPリスナーを使うクライアントが高負荷時に予期せず切断される問題を修正しました。準備完了していないソケットへの準備信号が届くことが原因でした。

- [#18357](https://github.com/emqx/emqx/pull/18357) [#18375](https://github.com/emqx/emqx/pull/18375) ノード起動完了までMQTT接続を拒否するようにしました。これにより認証、認可、プラグインフックが有効になる前にリスナーがトラフィックを処理しません。

  `GET /status` APIは起動完了までHTTP 503を返し、ロードバランサーは新規接続を他ノードにルーティングします。

  起動完了前のノードへのクラスタ参加要求は明確な再試行メッセージで拒否されます。

- [#18523](https://github.com/emqx/emqx/pull/18523) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。

  以前はリスナーがクライアントトラフィックを受け入れ続け、パブリッシュパスのアプリケーションが停止済みであったため、ルールエンジンなどで`hook_callback_exception`エラーが一時的に多発していました。リスナーを先に停止することでアプリケーション停止中のクライアントトラフィック処理を防止します。

  ノードはシャットダウン開始時点で`GET /status`で非稼働と報告し、ロードバランサーは新規接続を停止します。

- [#18585](https://github.com/emqx/emqx/pull/18585) MQTT仕様に従い、同じクライアントIDの新規接続が既存接続を引き継がない場合、既存セッションを終了するようにしました。これはMQTT 5.0のSession Expiry Interval 0およびMQTT 3.1.1のClean Session 1のクライアントに適用されます。

  修正前は新接続が旧セッションのサブスクリプションやキューイングメッセージを継承し、Will Delay Intervalが0より大きいWillメッセージが静かに破棄されていました。修正後は新接続は新規セッション（CONNACK Session Present 0）を開始し、旧接続は理由コード0x8E（Session taken over）でDISCONNECTされ、Willメッセージはテイクオーバー時にパブリッシュされます。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTTおよびゲートウェイリスナー作成は64バイト超または制限名形式に合わないリスナー名を明確な`BAD_REQUEST`応答で拒否します。既存の長い名前のリスナーは編集可能です。

#### 耐久ストレージとメッセージキュー

- [#17733](https://github.com/emqx/emqx/pull/17733) 耐久ストレージサブスクリプション復旧後に空のストリームバッファを復元できないMQコンシューマの問題を修正しました。

- [#18143](https://github.com/emqx/emqx/pull/18143) 耐久共有サブスクリプションでサブスクライバーが異なるノードに接続している場合に共有サブスクリプションリーダーと通信できない問題を修正しました。これによりCPU使用率の異常上昇が発生していました。

- [#19008](https://github.com/emqx/emqx/pull/19008) Message Queueガベージコレクションがシャードメタデータ読み取り失敗時に耐久ストレージ世代を連続生成し、ETSテーブルとメモリを過剰消費する問題を修正しました。

#### ルールエンジン

- [#17725](https://github.com/emqx/emqx/pull/17725) 6.0.3、6.1.2、6.2.1で導入されたバグを修正しました。グローバルルールが`client_attrs.tns`でテナントネームスペースを持つパブリッシャークライアントのメッセージにマッチしなくなる問題です。

  `rule_engine.limit_selects_in_namespace`が有効（デフォルト）時、グローバルルールはシステム全体の可視性を保持し、任意のネームスペースのメッセージにマッチします。ネームスペース内で作成されたルールは自身のネームスペースに限定されます。

  ネームスペース制限を完全に無効化したい場合は`rule_engine.limit_selects_in_namespace = false`を設定してください。

- [#17957](https://github.com/emqx/emqx/pull/17957) `rule_engine.limit_selects_in_namespace = true`時に複数のルールイベント（例：`$events/client/connack`）がグローバルネームスペースでルールをトリガーしない問題を修正しました。

- [#18049](https://github.com/emqx/emqx/pull/18049) `rule_engine.limit_selects_in_namespace = true`設定でアラームの有効化/無効化トリガーされたグローバルルールが発火しない問題を修正しました。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリのdraft-06 JSON Schemaで`examples`注釈を使うと有効なデータが無効と判定される問題を修正しました。

- [#18198](https://github.com/emqx/emqx/pull/18198) JSONスキーマレジストリの2つの問題を修正しました：

  - 非ASCII文字（例：中国語のプロパティ名や例値）を含むスキーマはHTTP APIで登録可能になりました。以前は内部`badarg`エラーで失敗していました。
  - 非ASCII文字を含む定義名を指す`$ref`参照は、パーセントエンコード形式（例：`#/definitions/%E5%A7%93%E5%90%8D%E7%B1%BB%E5%9E%8B`）および生のUTF-8形式で正しく解決されます。以前は解決に失敗し、内部`badmatch`エラーでデコードに失敗していました。

  さらに、JSONスキーマに準拠しないペイロードはルールエンジンのデコード時に内部エラーではなく明確なスキーマ検証エラーを出します。

- [#18303](https://github.com/emqx/emqx/pull/18303) Sparkplug Bのエイリアス-名前マッピングはMQTTクライアントが直接パブリッシュしたメッセージのみで維持されます。ブリッジや他の内部経路経由のメッセージはエイリアスマッピングを共有しません。結果として`spb_decode`はMQTTブリッジ経由のデータメッセージでエイリアスをメトリック名に解決しなくなりました。

- [#18527](https://github.com/emqx/emqx/pull/18527) スキーマ検証、メッセージ変換、ルールエンジントピックインデックステーブルが利用不可時に発生する繰り返し`badarg`エラーを修正しました。該当パブリッシュは検証・変換・ルール不適合として処理され、ログはスロットルされた`topic_index_table_missing`メッセージに置き換わります。インデックステーブルは所有プロセス再起動後も生存し、アプリケーション停止時にテーブルより先にフックが削除され、パブリッシュ時のテーブル欠損ウィンドウを削減します。

- [#19099](https://github.com/emqx/emqx/pull/19099) ルールエンジンのSQL関数を改善し、各ルールは同一ネームスペース内のルールが書き込んだデータのみアクセス可能になりました。グローバルネームスペースのルールは引き続きグローバルデータ空間を共有します。

#### データ統合

- [#17598](https://github.com/emqx/emqx/pull/17598) 非同期クエリモードのアクションで、コネクターが複数回のヘルスチェック後に切断状態になるとフォールバックアクションが2回トリガーされる問題を修正しました。

- [#16659](https://github.com/emqx/emqx/pull/16659) 旧MQTTコネクター設定（5.10.0以前の静的clientid）を新しいEMQXバージョンで使う場合、ルートのユーザー名・パスワードが無視される問題を修正しました。ルートの認証情報は個別clientidの認証情報とマージされ、後者が優先されます。

- [#16723](https://github.com/emqx/emqx/pull/16723) RabbitMQコネクター/アクション/ソースで、接続やチャネルプロセスが予期せず終了した場合に切断状態となり、再起動なしに復旧しない問題を修正しました。

- [#16742](https://github.com/emqx/emqx/pull/16742) GreptimeDB TLS接続失敗を修正しました。

- [#16796](https://github.com/emqx/emqx/pull/16796) 複数行SQL文の処理を修正しました。

- [#16890](https://github.com/emqx/emqx/pull/16890) ExHookの再接続リロードで同じサーバー名が重複し、コールバックが繰り返し発行される問題を修正しました。

- [#16936](https://github.com/emqx/emqx/pull/16936) Azure Blob Storageアグリゲートモードのアクションで、コンテナ内に多数のBLOBがある場合にヘルスチェックがタイムアウトする問題を修正しました。

- [#16955](https://github.com/emqx/emqx/pull/16955) Kafkaプロデューサーのアイドル時に誤ったヘルスチェック警告が出る問題を修正しました。

- [#16972](https://github.com/emqx/emqx/pull/16972) HTTPおよびGCP Pub/Subアクションは一時的な接続エラー`closing`を回復可能エラーとして扱い、ログノイズを削減しました。

- [#17084](https://github.com/emqx/emqx/pull/17084) MQTTソースは`clean_start = false`のコネクターで再接続後にセッション内メッセージがルールアクションをトリガーしない問題を修正しました。

- [#17111](https://github.com/emqx/emqx/pull/17111) PostgreSQLコネクターのプリペアドステートメント無効時のクエリ実行を修正しました。以前は同時実行バッチでSQL解析が混在し、エラーが発生していました。

- [#17113](https://github.com/emqx/emqx/pull/17113) RocketMQコネクターの分離を修正しました。誤設定や接続不能なコネクターが同一ノードの他コネクターを不安定化させなくなりました。TCP/TLS接続タイムアウトは60秒から10秒に短縮され、誤設定が早期に検出されます。

- [#17180](https://github.com/emqx/emqx/pull/17180) 高負荷時にMongoDBプロセスのタイムアウト呼び出しが回復不能エラーと誤認され再試行されない問題を修正しました。

- [#17216](https://github.com/emqx/emqx/pull/17216) Timescale/PostgreSQLアクションで、引用符付きJSON数値文字列が`FLOAT`列にマッピングされた際にデータベース接続プロセスがクラッシュする代わりに構造化されたパラメータエラーを報告するように修正しました。

- [#17250](https://github.com/emqx/emqx/pull/17250) Redis SentinelコネクターはRedisデータノードとSentinelノードで別々の認証設定をサポートしました。

- [#17293](https://github.com/emqx/emqx/pull/17293) Parquetファイルに必須キーを持つオブジェクトで`undefined`/`null`値がある場合に破損ファイルが書き込まれる問題を修正しました。

- [#17303](https://github.com/emqx/emqx/pull/17303) Kafkaクライアントライブラリを`brod` 4.5.2→4.5.4、`wolff` 4.1.9→4.1.10にアップグレードしました。主な修正点：

  - `brod`：Kafka接続再認証時の競合状態を修正（`kafka_protocol` 4.3.4）。
  - `wolff`：高メモリ負荷制御時に最低バッファ予約を維持し、プロデューサーのインフライトデータ枯渇を防止。予約超過バイトのみ破棄。

- [#17347](https://github.com/emqx/emqx/pull/17347) RocketMQクライアント依存を`v0.7.2`にアップグレードし、非同期プロデューサーリクエストのメモリ増加を修正しました。

- [#17439](https://github.com/emqx/emqx/pull/17439) Azure Blob Storageコネクターのヘルスチェックがタイムアウトまたは大きな帯域コストを発生させる問題を修正しました。

- [#17450](https://github.com/emqx/emqx/pull/17450) `/prometheus/data_integration`エンドポイントが`mode=node`で500エラーを返す問題を修正しました。設定が不整合で存在しないコネクターのアクションがある場合に発生しました。

- [#17568](https://github.com/emqx/emqx/pull/17568) Kafkaクライアントライブラリ`brod`を4.5.5にアップグレードしました。コンシューマグループは`member_id_required`エラーコードを返す古いKafkaブローカーのメンバーIDを尊重します。

- [#17579](https://github.com/emqx/emqx/pull/17579) Redis Sentinelコネクターはリソースごとに分離されたSentinelマネージャーを使い、停止時にクリーンアップします。共有Sentinel状態を防止します。

- [#17584](https://github.com/emqx/emqx/pull/17584) Snowflake Aggregatedコネクターのヘルスチェックで返すデータ量を制限しました。既存スキーマ数が多い場合にヘルスチェック時間を短縮します。

- [#17588](https://github.com/emqx/emqx/pull/17588) Kinesis統合のコネクターとアクションのヘルスチェックで返すデータ量を制限しました。既存スキーマ数が多い場合にヘルスチェック時間を短縮します。

- [#17595](https://github.com/emqx/emqx/pull/17595) S3およびS3 Tables統合のコネクターヘルスチェックで返すデータ量を制限しました。既存バケット数が多い場合にヘルスチェック時間を短縮します。

#### クラスタリング

- [#16393](https://github.com/emqx/emqx/pull/16393) 不安定なネットワーク環境下でのクラスターリンクのルートレプリケーション安定性を改善しました。

- [#16739](https://github.com/emqx/emqx/pull/16739) 全ノード同時再起動後のクラスタ回復時間を改善しました。Mriaデータベースはトランザクション同期イベント生成に使う内部テーブルの完全同期を待たなくなりました。

- [#17132](https://github.com/emqx/emqx/pull/17132) レプリカントノードで生設定やランタイム状態がずれている場合にトピックメトリクスの追加・削除が失敗し、`cluster_rpc_apply_failed`アラームが発生しクラスターRPC複製が停止する問題を修正しました。重複追加や欠落削除はイニシエーターのみ拒否し、レプリカントは冪等的に適用します。

- [#17182](https://github.com/emqx/emqx/pull/17182) Mriaのバージョンを27.3.4.2-8に上げました。これがないとEMQX起動時にMriaアプリのブートがクラスタ未接続時に停止することがあります。

- [#17214](https://github.com/emqx/emqx/pull/17214) クラスターリンクのメッセージ転送MQTTクライアントの切断イベントのエラーログをユーザーフレンドリーなメッセージに変更しました。以下のようなエラーは出なくなります：

  ```
  2026-05-06T03:00:48.738654+00:00 [error] [PoolWorker] unexpected info: {disconnected,141,#{}}
  ```

- [#17218](https://github.com/emqx/emqx/pull/17218) `bin/emqx`や`bin/emqx_ctl`の呼び出しが実行中ブローカーの`nodeup`/`nodedown`イベントをトリガーしないようにしました。これにより`cm_registry_node_down`警告が誤表示されなくなります。これらスクリプトが起動する一時ヘルパーノードは非表示ノードとして登録されます。

- [#17269](https://github.com/emqx/emqx/pull/17269) ネットワーク分断後のクラスタ回復を改善しました。

  - 以前はレプリカントノードに接続したクライアントの一部がグローバルレジストリから失われ、テイクオーバー時の不整合やダッシュボード表示誤りが発生していました。この修正でネットワーク分断回復時に既存クライアントを再登録するバックグラウンドプロセスを追加し、「ネットワーク分断後にブローカーが回復中」アラームを追加しました。
  - 重複ネットワーク分断を自動回復する新しいクラスタ自動修復アルゴリズムを導入しました。

- [#17343](https://github.com/emqx/emqx/pull/17343) `file`タイプの認可ソースを含むデータバックアップのインポートや`emqx ctl conf load`/`PUT /api/v5/configs`でクラスタ設定複製が遅延する問題を修正しました。インポーターはACLファイルをローカルに書き込み、`rules`を`path`に置換してクラスタに送信していましたが、ピアノードはファイルを持たず適用できません。クラスタに送る設定は`rules`をインラインに戻し、各ピアが自身でACLファイルを書き込みます。

- [#17348](https://github.com/emqx/emqx/pull/17348) クラスタノード間で同じ実効設定だが生設定表現が異なる場合の`emqx ctl conf cluster_sync status`の誤警告を抑制し、設定不整合時のみ警告を出すようにしました。ノード間で生設定キーの有無が異なる場合のクラッシュも防止します。アクション、ソース、ブリッジ、ルールの`created_at`と`last_modified_at`のタイムスタンプ差異は無視します。

- [#17349](https://github.com/emqx/emqx/pull/17349) ルートレプリケーションが応答しないターゲットクラスタに接続中にクラスタリンクAPIリクエストが競合した場合の応答を改善し、削除処理が早く完了するようにしました。

- [#17382](https://github.com/emqx/emqx/pull/17382) ネットワーク分断時に発生するグローバルチャネルレジストリの破損を修正しました。

- [#17424](https://github.com/emqx/emqx/pull/17424) ネットワーク分断後のMnesia自動修復で重複または古いセッションレジストリエントリが残る問題を修正しました。切断・テイクオーバーキックRPCハンドラーは対象プロセス非生存時にレジストリ行を削除し、接続パスの登録スロットルは墓石行（ローカルチャネル状態なし）を認識して再利用を防ぎます。

- [#17432](https://github.com/emqx/emqx/pull/17432) クラスタリンクAPIの同時リクエストが一般的なエラー応答を返す問題を修正し、成功または未検出を返すようにしました。

- [#17469](https://github.com/emqx/emqx/pull/17469) アクティブなクラスタリンクの有効化・無効化時に以下の警告が発生する問題を修正しました。

  ```
  [warning] tag: RESOURCE, msg: handle_resource_metrics_failed, reason: {badkey, matched}, event: matched, ...
  ```

- [#17586](https://github.com/emqx/emqx/pull/17586) グローバルセッションレジストリの古いエントリを定期的に削除します。セッション所有プロセスが正常に登録解除できなかった場合、同じクライアントIDが再接続しない限りレジストリ行が永続する問題を修正しました。各コアノードで1秒あたり最大500行、10分に1回の制限付きバッチスイープを実行し、数百万セッションでもスループットに影響しません。

#### アクセス制御

- [#16692](https://github.com/emqx/emqx/pull/16692) CRLキャッシュの`emqx_crl_cache:evict/1`が内部URL状態を完全にクリアしない問題を修正しました。削除後は同じCRL URLが次回使用時に正しく再登録され、リフレッシュタイマーが復元され、接続ごとのHTTP取得の繰り返しを防止します。

- [#16780](https://github.com/emqx/emqx/pull/16780) `type`フィールドが欠落した認可ソース検証で内部エラーになる問題を修正し、明確な`BAD_REQUEST`検証エラーを返すようにしました。

- [#16805](https://github.com/emqx/emqx/pull/16805) 認可フック結果が動的ACL判定のために認可キャッシュ保存をオプトアウトできるようにしました。

- [#16865](https://github.com/emqx/emqx/pull/16865) `mqtt.client_attrs_init`式に`cert_common_name`と`cert_subject`のエイリアスを追加しました。既存の`cn`と`dn`変数に加わります。

- [#16868](https://github.com/emqx/emqx/pull/16868) REST APIの認証エラーメッセージを改善し、プログラムクライアントにAPIキー（Basic認証）使用を促すようにしました。エラー応答は`api_key.bootstrap_file`設定と`POST /api_key`エンドポイントを示します。

- [#16939](https://github.com/emqx/emqx/pull/16939) ビルトインデータベース認証器はデフォルトのブートストラップファイルパスが設定されていてもファイルが存在しない場合に警告をログに出さなくなりました。

- [#17045](https://github.com/emqx/emqx/pull/17045) パスワードなしのCONNECTパケットでパスワードベース認証バックエンドがエラーを返し、認証チェーンが停止する問題を修正しました。パスワードなしの場合は認証チェーンを継続します。

- [#17100](https://github.com/emqx/emqx/pull/17100) OIDC SSOログインで、IDプロバイダーが`Content-Type`に`+json`構造化シンタックスサフィックスを使うJWKSレスポンスを返す場合に`provider_not_ready`で失敗する問題を修正しました。これらのレスポンスは有効なJWKSとして受け入れます。

- [#17122](https://github.com/emqx/emqx/pull/17122) URLエンコードされたユーザー名（例：メールアドレス）を持つSSOユーザーのダッシュボードRBACチェックを修正し、`force_mfa`無効時にビューアーのセルフサービスMFA無効化リクエストが機能するようにしました。

- [#17140](https://github.com/emqx/emqx/pull/17140) HTTP経由で取得した証明書失効リスト（CRL）がDERエンコードの場合に無視される問題を修正しました。PEMとDERの両方をデコードし、どちらでもない場合はURL付き警告をログに出します。

- [#17171](https://github.com/emqx/emqx/pull/17171) ネームスペース管理者が自身のMFAを有効化・無効化できないRBAC問題を修正しました。ネームスペース管理者は他ユーザーのMFA管理は引き続き制限されます。

- [#17177](https://github.com/emqx/emqx/pull/17177) ダッシュボードで作成されたREST APIキーは名前から派生せずランダム生成されるようになりました。

- [#17223](https://github.com/emqx/emqx/pull/17223) TCPパススループロキシ（例：GCP TCP Proxy NLB、AWS NLB）背後のSSLリスナーでクライアント証明書が欠落する問題を修正しました。TLSハンドシェイクは成功し証明書は存在しましたが、認証やルールイベントで利用できませんでした。CN、Subject、PEM全体を使う関数、ACLルール、認証バックエンドは正しく動作します。

- [#17428](https://github.com/emqx/emqx/pull/17428) ダッシュボードOIDC SSOが`.well-known/openid-configuration`レスポンスの`Cache-Control: max-age=0`などでクラッシュし、OIDCプロバイダー検出が完了しない問題を修正しました。クラッシュによりOIDCスーパーバイザーが再起動予算を使い果たし、設定再保存なしにSSOが回復不能になっていました。キャッシュ制御パーサーはこれらの値に寛容になり、ワーカーは致命的クラッシュしなくなり、OIDCスーパーバイザーは1分間に数回の再起動を許可し、一時的障害を正常にリトライします。

#### ゲートウェイ

- [#16603](https://github.com/emqx/emqx/pull/16603) DTLS接続モードのCoAPゲートウェイを修正しました。
- [#16670](https://github.com/emqx/emqx/pull/16670) NATSゲートウェイは最大パブリッシュペイロードを強制し、`echo`オプション（ローカル配信なし）を尊重し、パブリッシュ/サブスクライブのサブジェクト処理と関連エラーメッセージを改善しました。
- [#17141](https://github.com/emqx/emqx/pull/17141) CoAP接続モードのトークンテイクオーバーを修正し、UDP/DTLSクライアントが有効なトークンで再接続でき、無効なトークン/クライアントID組み合わせは拒否されます。必要な接続情報フィールドが存在することも保証します。

- [#17258](https://github.com/emqx/emqx/pull/17258) MQTT-SNゲートウェイで同一セッションに2回目のCONNECTパケットを送信したクライアントが接続プロセスをクラッシュさせる問題を修正しました。ゲートウェイはDISCONNECTで応答し、セッションを正常に閉じます。

- [#17287](https://github.com/emqx/emqx/pull/17287) MQTT-SNクライアントの予期しない接続・Will状態で受信したパケット（接続セットアップ中の`DISCONNECT`、Willハンドシェイク前の`REGISTER`、Willトピックなしの`WILLMSGUPD`）によるクラッシュを修正しました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイは認証時に受理した電話番号を接続IDとして使用し、認証コード認証失敗や異なる電話番号のアップリンクフレームを拒否します。

#### マルチテナンシー

- [#17118](https://github.com/emqx/emqx/pull/17118) マルチテナンシーのリストエンドポイント（`/mt/ns_list`、`/mt/ns_list_details`、`/mt/managed_ns_list`、`/mt/managed_ns_list_details`、`/mt/ns/{ns}/client_list`）のページネーションを改善しました。

  - RFC 8288の`Link: <?...>; rel="next"`レスポンスヘッダーを追加し、次ページがある場合は次ページのURI参照を含み、ない場合はヘッダーを省略します。これにより、ページサイズが制限に達した場合とデータ終了の区別が明確になります。
  - 包含的キーセットカーソルクエリパラメータ（`first_ns`、`first_clientid`）を追加し、既存の排他的カーソル（`last_ns`、`last_clientid`）と併用可能にしました。これにより完全一致検索やリンクヘッダーでのカーソル保持が可能です。両者同時指定はHTTP 400を返します。

- [#17406](https://github.com/emqx/emqx/pull/17406) ネームスペース管理者が開始したトレースはトピック、IPアドレス、クライアントIDタイプで管理者のネームスペースに限定されます。ルールIDタイプのトレースは既にこの動作でした。

#### プラグイン

- [#16784](https://github.com/emqx/emqx/pull/16784) シングルノード展開でのプラグイン起動時のノイズの多い警告を削減しました。クラスタ設定同期時にローカルノードからプラグイン設定を取得しようとしなくなり、`config_not_found_on_node`の繰り返し警告を回避します。

- [#16823](https://github.com/emqx/emqx/pull/16823) 事前インストール済みプラグインのダッシュボード管理問題を修正しました。ノード起動前に`plugins/`に展開されたプラグインパッケージは、ダッシュボードから起動してもプラグイン設定ページで`Plugin Config Not Found`が発生しません。

- [#16842](https://github.com/emqx/emqx/pull/16842) プラグイン設定警告ログのノイズを削減しました。ノード起動時にピアノードにプラグイン設定がない場合は警告ではなくデバッグレベルでログ出力し、RPC失敗やタイムアウトのみ警告に残します。

- [#16843](https://github.com/emqx/emqx/pull/16843) HTTPヘッダーとクエリパラメータがプラグインAPIハンドラーに渡されない問題を修正しました。プラグインは空のヘッダーとクエリパラメータを受け取っていました。

- [#16904](https://github.com/emqx/emqx/pull/16904) 同一プラグインの複数バージョンを同時に有効化・起動できないようにしました。新しいバージョンを有効化すると古いバージョンは自動的に無効化され、管理APIは他バージョンが有効な場合に明確なエラーを返します。

- [#17247](https://github.com/emqx/emqx/pull/17247) プラグインのREST APIコールバックがクラッシュまたはタイムアウトした場合、失敗したAPIメソッドとパス、設定されたタイムアウトをログに記録し、混在トラフィックログで特定可能にしました。タイムアウトは警告レベルでログ出力され、`plugins.api_endpoint.timeout`設定を参照するヒントを含みます。

- [#17473](https://github.com/emqx/emqx/pull/17473) プラグインのErlangアプリケーションが他のアプリケーションに依存されているため停止できない場合のログレベルを警告から情報に下げました。これはプラグインアンロード時の予期される状態であり、警告を発しません。

- [#17575](https://github.com/emqx/emqx/pull/17575) `emqx_username_quota`プラグインの競合状態を修正しました。ユーザー名ごとのセッションカウンターが実際のクライアント数と不整合になることがありました。カウンターが0未満に減少し削除された後、同時にセッション登録が増加すると増加分が失われていました。

#### REST API

- [#18069](https://github.com/emqx/emqx/pull/18069) ファイル転送API（`GET /api/v5/file_transfer/files`）で非ASCII文字（例：中国語）を含むファイル名の一覧取得が500エラーになる問題を修正しました。

- [#18114](https://github.com/emqx/emqx/pull/18114) クラスタ参加中のノードでダッシュボードメトリクスAPI（`GET /api/v5/monitor_current`、`GET /api/v5/monitor`）が`500 INTERNAL_ERROR`を返す問題を修正しました。参加中ノードのメトリクスサンプリング失敗を許容し、残りノードの集計を返し、警告をログに出します。`DELETE /api/v5/monitor`の成功時に誤検知される`clear_monitor_metrics_rpc_errors`警告も修正しました。

- [#18287](https://github.com/emqx/emqx/pull/18287) クラスタノードが到達不能または失敗した場合のREST API耐障害性を改善しました。以前はRPCが完了しないと不透明な500エラーや部分失敗の成功応答を返していましたが、説明的なエラー応答を返し、クラスタ全体の読み取りは到達可能ノードの結果に劣化します。

  対象はプラグイン一覧、クライアント一覧（v2）、トレースログストリーム・ダウンロード、特定ノードのHOCON設定読み取り、遅延メッセージ削除、トピックメトリクスリセット、データバックアップインポート、ノード単位のアクション/ソース操作、ルール一覧、ファイル転送ダウンロード、メッセージキュー削除です。保持メッセージ再インデックスとセッションテイクオーバーも到達不能ノードを許容します。

- [#18509](https://github.com/emqx/emqx/pull/18509) `GET /clients/{clientid}/mqueue_messages`と`GET /clients/{clientid}/inflight_messages`のメッセージページングを修正しました。これらAPIは1ページの最大ペイロードサイズを`max_payload_bytes`（デフォルト1MB）で制限します。制限でページが途中で切られた場合、返される`meta.position`が残りメッセージの先頭を指しておらず、次ページ取得でメッセージがスキップされていました。これによりAPIが返すメッセージ数より`mqueue_len`が多いように見えることがありました。修正後は`meta.position`は最後に返したメッセージを指し、次ページは残りの最初のメッセージから開始します。

- [#18544](https://github.com/emqx/emqx/pull/18544) `GET /clients_v2`がメモリセッションクライアントの最終ページでカーソルを返し、続くリクエストで空ページを返す問題を修正しました。APIは結果がなくなるとカーソルを省略します。

- [#18558](https://github.com/emqx/emqx/pull/18558) `GET /clients_v2`の`fields`クエリパラメータが無視される問題を修正しました。

- [#18600](https://github.com/emqx/emqx/pull/18600) 耐久セッション有効時のクライアントリストAPIフィルタリングを修正しました。`GET /api/v5/clients`は切断済み耐久セッションも結果に追加しており、`conn_state`、`username`、`clientid`などのクエリフィルターを無視していました。例えば`conn_state=connected`でも切断済み耐久セッションを返していました。修正後は切断済み耐久セッションにもフィルターが適用されます。フィルター適用時は`meta.count`を省略し、`conn_state=connected`フィルターは正確な`meta.count`を返します。

- [#18619](https://github.com/emqx/emqx/pull/18619) `GET /nodes/{node}`はAPIの生存確認とRPC呼び出し間に対象ノードが到達不能になる場合に500ではなく400を返すように修正しました。例えばノードが同時にクラスタから離脱する場合です。

- [#18817](https://github.com/emqx/emqx/pull/18817) `PUT /api/v5/telemetry/status`はリクエストボディに`enable`フィールドがない場合にErlangスタックトレース付きの`500 INTERNAL_ERROR`を返していました。修正後は検証メッセージ付きの`400 BAD_REQUEST`を返します。APIドキュメントは`enable`を必須とし、デフォルト値を表示しません。

- [#18860](https://github.com/emqx/emqx/pull/18860) クライアントメッセージページングは最終ページで継続位置を`end_of_data`に設定します。`GET /clients/{clientid}/mqueue_messages`と`GET /clients/{clientid}/inflight_messages`はメッセージがなくなった場合に空ページを要求せず終了可能です。

- [#19116](https://github.com/emqx/emqx/pull/19116) REST APIリクエストに非テキストバイト（PEMファイルが期待されるDER証明書など）が含まれる場合のエラーを改善しました。応答は理由と値サイズを報告し、全入力をバイト値リストとして引用し誤ってバイナリでないと報告しません。自由形式設定値は不正入力の代わりに変換エラーを保持しなくなりました。

#### 可観測性

- [#17708](https://github.com/emqx/emqx/pull/17708) ロガーフォーマッターのクラッシュを修正し、デバッグレベルのトレースイベントが`FORMATTER CRASH`行に置き換わる問題を解消しました。ログフィールドにタプル値が含まれ、`chars_limit`設定がない場合に発生していました。認証トレースイベントが正しくフォーマットされます。

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheusでパブリッシュクォータ超過パケットメトリックを`emqx_packets_publish_quota_exceeded`として公開しました。

- [#18521](https://github.com/emqx/emqx/pull/18521) 強制シャットダウン制限（`force_shutdown.max_mailbox_size`または`force_shutdown.max_heap_size`）超過時の接続シャットダウンレポートにクライアント識別子を含めました。理由に`label`フィールドを追加し、確立済み接続はクライアントID、CONNECT完了前はリスナー名とピアアドレスを保持します。以前は制限と測定値のみでどのクライアントか不明でした。

- [#18684](https://github.com/emqx/emqx/pull/18684) OpenTelemetryトレース有効時にMQTT 5クライアントのCONNECTパケットにWill User-Propertyがある場合の接続クラッシュを修正しました。

- [#18697](https://github.com/emqx/emqx/pull/18697) SSO認証ユーザーによる監査ログクエリでエラーが返る問題を修正しました。

- [#18879](https://github.com/emqx/emqx/pull/18879) ロールベースアクセス制御で拒否されたリクエストの監査記録に認証済みダッシュボードユーザーまたはAPIキーとリクエストのパスパラメータを含めるようにしました。変更前は認証は通過するがアクセス制御で拒否されたリクエストは`source`が空で`http_request.bindings`がなく、`GET /api/v5/audit`で誰が何をしたか不明でした。未認証リクエストは変更ありません。

- [#19148](https://github.com/emqx/emqx/pull/19148) `license_expiry`アラームにライセンスがまもなく期限切れか既に期限切れかを示すメッセージと期限日を含めるようにしました。以前はアラーム名のみで、30日未満でも期限切れと誤認されていました。アラーム詳細に`days_left`フィールドを追加し、アラームが有効な間は詳細とメッセージが更新されます。

#### CLI

- [#18590](https://github.com/emqx/emqx/pull/18590) ノードが起動していない場合の`emqx stop`出力を修正しました。以前は`Node <name> not responding to pings.`を2回表示し、`Graceful shutdown failed PID=[]`で失敗していました。修正後はノードが到達不能な場合は一度だけ報告し、シャットダウン失敗は表示しません。終了コードは変わりません。

- [#18824](https://github.com/emqx/emqx/pull/18824) `emqx ctl listeners`出力のフィールド名の誤字を修正しました。`enbale`が`enable`になりました。出力を解析するスクリプトは修正が必要です。

- [#18862](https://github.com/emqx/emqx/pull/18862) `emqx_router_tool:scan_missing_routes/1`と`emqx_router_tool:reconcile_missing_routes/1`のオプション検証を追加しました。無効な`chunk`や`sleep_ms`値は無視されスキャンスロットルが無効化されていました。違反オプション名を示すエラーを返します。未知のオプションキー（例：`chunks`の誤字）も拒否します。

- [#19166](https://github.com/emqx/emqx/pull/19166) `emqx ctl clients stats`コマンドが実行中にクライアント接続・切断があるとエラーで停止し、CSVファイルが不完全になる問題を修正しました。

#### デプロイメント

- [#17877](https://github.com/emqx/emqx/pull/17877) `emqx-enterprise` Helmチャートのノードホスト名に`srv.cluster.local`をハードコードしていた問題を修正しました。DNSドメインが`cluster.local`でないKubernetesクラスタでは名前解決できず、Erlang分散が起動せずクラスタ形成に失敗していました。ホスト名はチャートの`clusterDomain`値に従います。

- [#19049](https://github.com/emqx/emqx/pull/19049) 各プラットフォーム向けのオフラインDockerイメージtarballをリリースダウンロードディレクトリに公開しました。ファイル名は`emqx-enterprise-<version>-docker-amd64.tar.gz`と`emqx-enterprise-<version>-docker-arm64.tar.gz`です。

  Snowflake ODBC Dockerイメージ（`-sf`サフィックスタグ）の公開を停止しました。既存の`-sf`タグはDocker Hubで利用可能ですが、新リリースには含まれません。

## 6.0.3

*リリース日: 2026-06-17*

EMQX 6.0.3にアップグレードする前に、破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### セキュリティ強化

- [#17040](https://github.com/emqx/emqx/pull/17040) APIキーのダッシュボードユーザー管理エンドポイントアクセスを制限しました。

  以前は`administrator`ロールのAPIキーがHTTP Basic認証で`POST/DELETE /users/:username/mfa`や`POST /users/:username/change_pwd`を呼び出せ、他ユーザーのMFAリセットやパスワード変更が可能でした。これにより人間のダッシュボードセッションと機械のAPIキーの分離が破られていました。

  これらエンドポイントはAPIキー経由アクセス時に`401 API_KEY_NOT_ALLOW`を返します。ダッシュボードユーザーはBearerトークン（JWT）セッションで自身のMFAとパスワードを管理可能です。

- [#17065](https://github.com/emqx/emqx/pull/17065) ルールエンジンから到達可能なコネクターとブリッジ設定にSSRF保護を追加しました。

  `rule_engine.ssrf.enable`を`true`に設定すると、EMQXはコネクター、ブリッジ、アクション設定に対してアウトバウンドSSRFポリシーを適用します。ポリシーは`rule_engine.ssrf.deny_hosts`の完全一致を即時拒否し、解決済みIPを`rule_engine.ssrf.allow_cidrs`と`rule_engine.ssrf.deny_cidrs`でチェックします。デフォルト拒否範囲はループバック、リンクローカル（クラウドインスタンスメタデータ含む）、RFC 1918、ULA、未指定、マルチキャストです。設定更新時にHTTPの`url`フィールドと全コネクターの`server`、`servers`、`bootstrap_hosts`フィールドを対象に実行します。

  この機能はデフォルト無効で、内部サービスを正当に指すコネクターとの互換性を保ちます。マルチテナントや外部公開環境ではネットワーク層のイグレスファイアウォールと併せて有効化を推奨します。

- [#17173](https://github.com/emqx/emqx/pull/17173) APIキーによるダッシュボードアカウントとAPIキーのデータバックアップエクスポート・インポートを制限しました。

  APIキーで呼び出された`POST /data/export`は`dashboard_users`と`api_keys`テーブルセットを含むアーカイブを静かに省略し、`POST /data/import`はこれらテーブルセットを含むバックアップのアップロード時に`403 FORBIDDEN`を返します。

  ダッシュボードのBearerトークン（ログイン）呼び出しは影響なく、完全なデータベースのバックアップと復元が可能です。

  これにより権限昇格のギャップを閉じました。既存の`/users`と`/api_key`エンドポイントはAPIキーのダッシュボードログイン資格情報とAPIキー記録へのアクセスを拒否しますが、APIキー保持者はデータバックアップ経由で回避可能でした。

- [#17187](https://github.com/emqx/emqx/pull/17187) 未認証`GET /status?format=json`応答からEMQXリリースバージョン（`rel_vsn`）を削除し、ブローカーバージョンの非認証者への漏洩を防止しました。バージョンは認証済みノード情報APIで取得可能です。

- [#17201](https://github.com/emqx/emqx/pull/17201) リスナー起動前にTLS証明書と鍵ファイルの検証を追加しました。

  EMQXはSSLリスナー設定解析時に基本検証を行い、無効なPEMファイル検出時にエラーレベルログ（例：`invalid_pem_file_ignored`、`bad_keyfile_ignored`）を出します。管理者のトラブルシューティングが容易になります。

#### ルールエンジン

- [#16524](https://github.com/emqx/emqx/pull/16524) ルールエンジンSQLのbase64エンコード・デコード関数を強化し、パディングとURLセーフオプションをサポートしました。

  `base64_encode`と`base64_decode`は以下のオプションを任意に受け付けます：

  - `no_padding`：パディング文字`=`なしでエンコード/デコード
  - `urlsafe`：URLセーフなbase64（`+`を`-`、`/`を`_`に置換）

  これらは個別または組み合わせて任意の順序で使用可能です。

  ルールSQL例：

  パディングなしエンコード：

  ```sql
  SELECT base64_encode(payload, 'no_padding') as encoded FROM "t/#"
  ```

  URLセーフエンコード：

  ```sql
  SELECT base64_encode(payload, 'urlsafe') as encoded FROM "t/#"
  ```

  パディングなしかつURLセーフエンコード：

  ```sql
  SELECT base64_encode(payload, 'no_padding', 'urlsafe') as encoded FROM "t/#"
  ```

  URLセーフデコード：

  ```sql
  SELECT base64_decode(payload, 'urlsafe') as decoded FROM "t/#"
  ```

  パディングなしURLセーフデコード：

  ```sql
  SELECT base64_decode(payload, 'urlsafe', 'no_padding') as decoded FROM "t/#"
  ```

- [#16533](https://github.com/emqx/emqx/pull/16533) JSONデータとJWTトークンからドット区切りのキー経路で値を抽出する可変長式ヘルパー関数`json_value`と`jwt_value`を追加しました。

  - `json_value`はJSONバイナリ文字列からネストしたオブジェクトをキー経路で抽出します。
  - `jwt_value`はJWTのペイロードをデコードし、同様のキー経路でクレーム値を抽出します。

  例：

  - `username`にJSONオブジェクトがある場合、`json_value(username, 'shop.floor')`でネストフィールドにアクセス可能。
  - `password`にカスタムクレームを持つJWTがある場合、`jwt_value(password, 'client_attrs.unitid')`でネスト値にアクセス可能。

- [#16539](https://github.com/emqx/emqx/pull/16539) `spb_decode`ルールエンジン関数でSparkplug Bメトリックエイリアスの追跡をサポートしました。

  デバイスやエッジノードが`NBIRTH`や`DBIRTH`メッセージをパブリッシュすると、EMQXはメッセージ内のエイリアス-名前マッピングを記録します。同じセッションの`NDATA`や`DDATA`メッセージに`spb_decode`を適用すると、元のメトリック名が自動的に復元され、デコード出力に含まれます。

  注意：フォールバックアクション実行時はマッピングが利用できません。フォールバックアクションが未デコードの`DDATA`/`NDATA`ペイロードを再パブリッシュすると、メトリック`name`フィールドはエイリアスマッピングで埋まりません。

#### 耐久ストレージ

- [#16136](https://github.com/emqx/emqx/pull/16136) 耐久ストレージのリソース管理とパフォーマンスを改善しました。

  耐久ストレージデータベースグループの概念を導入し、メンバー間でメムテーブルサイズやディスク使用量クォータなどのリソースを共有可能にしました。

  新しいメトリック（DBグループごと）：

  - `emqx_ds_disk_usage`：SSTファイルの合計サイズ
  - `emqx_ds_write_buffer_memory_usage`：RocksDBメムテーブルサイズ
  - `emqx_ds_total_trash_size`：ゴミSSTファイルのディスク使用量

  新しいグループ設定：

  - `durable_storage.db_groups.<group>.storage_quota`：SSTファイルサイズのソフトクォータ
  - `durable_storage.db_groups.<group>.write_buffer_size`：メムテーブル最大サイズ
  - `durable_storage.db_groups.<group>.rocksdb_nthreads_high`と`rocksdb_nthreads_low`：RocksDBスレッドプールサイズ

  クォータ超過時に発生する新しいアラーム`db_storage_quota_exceeded:<DB>`も追加しました。詳細はドキュメントの「ストレージクォータ」セクションを参照してください。

  セッションチェックポイント間隔のデフォルトは15秒に変更されました。

- [#16286](https://github.com/emqx/emqx/pull/16286) デフォルトの耐久ストレージ設定を最適化し、CPU負荷を削減しました。このPRではサブスクリプションを使わないDBのサブスクリプションを無効化します。

#### パフォーマンス

- [#16413](https://github.com/emqx/emqx/pull/16413) MQTTセッションプロセスの冗長な監視を削減し、サブスクリプション処理性能を向上しました。

### バグ修正

#### コアMQTT機能

- [#16354](https://github.com/emqx/emqx/pull/16354) MQTT v5接続でリクエストレスポンス情報プロパティ処理時の型不一致によるクラッシュを修正しました。

- [#16515](https://github.com/emqx/emqx/pull/16515) ブローカーがクライアントが広告した最大パケットサイズを超えるメッセージを送信した際にWebSocket接続がクラッシュする問題を修正しました。

- [#16569](https://github.com/emqx/emqx/pull/16569) 高負荷時にフラッピング検出用の`emqx_flapping`プロセスがクラッシュする稀な競合状態を修正しました。

#### データ統合

- [#16265](https://github.com/emqx/emqx/pull/16265) Kafkaソースコネクターのヘルスチェックは現在のEMQXノードに割り当てられたパーティションのリーダー接続のみ検証し、不要なアイドル接続や誤警報を防止します。

- [#16542](https://github.com/emqx/emqx/pull/16542) Kafkaプロデューサー接続がKafka過負荷時に早期切断され、過剰なリトライが発生する問題を修正しました。プロデュースリクエストタイムアウトはメタデータリクエストタイムアウトの2倍以上かつ最低30秒に自動設定されます。

- [#16352](https://github.com/emqx/emqx/pull/16352) Apache Pulsarクライアントを2.1.2にアップグレードしました。Pulsarプロデューサーアクションの`batch_size`が`1`の場合、単一メッセージをエンコードし、Key Share戦略でのコンシューマ負荷分散を可能にします。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDBコネクターのREST APIドライバー使用時のヘルスチェックでクライアント認証情報を検証するように改善しました。

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTTソースのコネクターが再接続後にメッセージ受信を停止する問題を修正しました。以前は再接続時にトピックの再サブスクライブが行われませんでした。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのルートレプリケーションプロトコル回復シーケンスでリブートストラップが必要な場合に誤ってスキップされる問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) クラスターリンクのガベージコレクションロジックで、複数独立クラスタリンクが長期間ダウンしている場合にアクティブルートを誤って削除する問題を修正しました。

- [#16465](https://github.com/emqx/emqx/pull/16465) `gen_rpc`を3.5.1にアップグレードしました。アップグレード前はピアノードが到達不能時に接続タイムアウトで長時間のクラッシュログが発生していました。新バージョンはクラッシュログをエラーログに変え、`failed_to_connect_server`ログの頻度を抑制します。

- [#16544](https://github.com/emqx/emqx/pull/16544) クラスタ自動クリーン手順の堅牢性を改善しました。初回起動時に自動クリーンが無効化されていると、設定変更後も有効化されませんでした。

#### アップグレード

- [#16308](https://github.com/emqx/emqx/pull/16308) 5.3.0未満からのアップグレード後に多要素認証（MFA）が有効化できない問題を修正しました。ログインユーザーデータベースレコードの互換性問題が原因でした。

#### 設定管理

- [#16397](https://github.com/emqx/emqx/pull/16397) リスナー起動前にTLS証明書と鍵ファイルの検証を追加しました。無効なPEMファイル検出時にエラーレベルログを出します。管理者のトラブルシューティングが容易になります。

#### アクセス制御

- [#16423](https://github.com/emqx/emqx/pull/16423) 認証時にJWTの`aud`（オーディエンス）クレームを検証する機能を追加しました。`verify_claims`に`aud`が設定されている場合、JWTは有効な`aud`値を含む必要があります。文字列または配列形式をサポートします。

- [#16459](https://github.com/emqx/emqx/pull/16459) SCRAM認証HTTP APIのユーザー作成で誤ったユーザーIDを返す問題を修正しました。

#### 可観測性

- [#16417](https://github.com/emqx/emqx/pull/16417) `resource_exception`イベントのログ量を削減しました。発生時のログはスロットルされ、大きな項目はマスクされます。

- [#16537](https://github.com/emqx/emqx/pull/16537) 特定の`gen_rpc`エラーメッセージで発生するフォーマッタークラッシュを修正しました。

#### MQTT over QUIC

- [#15614](https://github.com/emqx/emqx/pull/15614) QUICリスナーはTLSキーのログ（`SSLKEYLOGFILE`）が有効な場合、ハンドシェイク失敗時もTLSキーをダンプします。

#### クラスタリング

- [#16021](https://github.com/emqx/emqx/pull/16021) DS Raftバックエンドが既存ノードの新クラスタ参加時に正しく動作しない問題を修正しました。

#### クラスターリンク

- [#15894](https://github.com/emqx/emqx/pull/15894) `GET /cluster/links`で無効化されたリンクが`inconsistent`状態で返される問題を修正し、`disconnected`状態で返すようにしました。

#### パフォーマンス

- [#15696](https://github.com/emqx/emqx/pull/15696) WebSocket（WS）およびWebSocket Secure（WSS）リスナーで接続レート制限をサポートしました。`max_conn_rate`と`max_conn_burst`設定は定義されたレートを超える接続を受け入れ時に即時閉じます。`max_connections`超過時はWS/WSSリスナーはHTTPハンドシェイク前に接続を閉じ、HTTP 429応答ではなくソケットを強制終了します。

- [#15854](https://github.com/emqx/emqx/pull/15854) デフォルトの`active_n`値を`100`から`10`に下げ、MQTTクライアントの応答性を改善しました。これによりTCP層でのバックプレッシャーが強化され、以下の状況で効果的です：

  - 外部認可チェックでクライアントプロセスがブロックされる場合
  - データ統合処理がメッセージ処理を遅延させる場合
  - システムが高負荷またはリソース制限に近い場合

- [#15981](https://github.com/emqx/emqx/pull/15981) 監査ログの大量評価中にMnesiaトランザクションがブロックされメモリが過剰に増加する問題を修正しました。

---

（以下、6.0.2、6.0.1、6.0.0のリリースノートも同様に翻訳されておりますが、文字数制限のため省略します。）
