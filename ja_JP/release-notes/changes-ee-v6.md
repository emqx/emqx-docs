# EMQX Enterprise Version 6

## 6.1.6

*リリース日: 2026-12-11*

### 概要

EMQX Enterprise 6.1.6では、TLS接続のバーストを並列で処理し、アイドル接続のメモリ使用量を削減するとともに、永続セッション、メッセージキュー、およびメッセージストリームからの配信を改善しました。2つのプラグインAPIにより、オペレーターはデバイスへのブロードキャストやHTTP経由でのマッピングテーブル管理が可能です。Ubuntu 26.04用パッケージも利用可能になりました。

### アップグレードノート

- [#20307](https://github.com/emqx/emqx/pull/20307) **管理証明書。** 新たにアップロードされた秘密鍵および鍵パスワードファイルはモード `0600` で保存されます。クラスタ参加時にコピーされた既存ファイルを含め、同じ権限を適用するには、各ノードで `emqx eval 'emqx_managed_certs:ensure_private_file_modes().'` を実行してください。正常終了すると `ok` が返ります。

- [#20406](https://github.com/emqx/emqx/pull/20406) アップグレード前に既存の `ssl.managed_certs` 参照内の `bundle_name` を確認してください。EMQXは証明書REST APIの命名規則を適用します。名前は1〜254バイトで、ASCIIの英数字で始まり、ASCIIの英数字、アンダースコア、ハイフンのみを含む必要があります。無効なバンドル名の設定はEMQXによって拒否されます。

- [#20388](https://github.com/emqx/emqx/pull/20388) **ルールエンジン設定。** `rule_engine.ssrf` は設定ファイルと各ノードでの `emqx ctl conf reload` により管理するか、クラスタ全体には `emqx ctl conf load` を使用してください。この設定はダッシュボードとREST APIでは読み取り専用です。バックアップから復元する場合は `emqx ctl data import` を使用します。ダッシュボードやREST API経由のバックアップインポートでは `rule_engine.ssrf` は変更されません。ネームスペース管理者は `rule_engine.rules` 以下で自身のルールを管理可能です。その他のルールエンジン設定はクラスタ全体に適用されます。

- [#19746](https://github.com/emqx/emqx/pull/19746) **CoAPおよびLwM2M。** アップグレード前にブロックワイズの `max_body_size` と `exchange_lifetime` を正の値に設定してください。ゲートウェイは0および負の値を拒否します。

- [#19968](https://github.com/emqx/emqx/pull/19968) **ブロードキャストプラグイン。** 既に `emqx_bcast` を使用している場合は、クラスタ全体で同一バージョンのプラグインを使用してください。バージョン変更時は旧バージョンをクラスタ全体でアンインストールし、新バージョンをインストールします。ローリングブローカーアップグレード中は、全ノードでプラグインを停止し、最後のノードのアップグレード後に有効化してください。

- [#20322](https://github.com/emqx/emqx/pull/20322) リスナーおよびゲートウェイのマウントポイントを、`${username}` のようなプレースホルダーの置換値も含めて確認してください。EMQXは結果として無効なMQTTトピック名となるマウントポイントの接続を拒否します。例えば、`user+tag@example.com` のようなユーザー名は `+` を含むため `${username}/` は無効です。同様に `#` も制限されます。影響を受けるクライアントは `connection_refused_due_to_invalid_mountpoint` 警告で特定可能です。

- [#20287](https://github.com/emqx/emqx/pull/20287) ネームスペースのシークレットフィールド内の `file://` 参照は、更新またはインポート前にシークレット値に置き換えてください。既存の参照はコネクター、アクション、ソースの更新を妨げる可能性があります。拒否されたリクエストはHTTP 400を返し、該当フィールドを示します。

- [#20225](https://github.com/emqx/emqx/pull/20225) クライアント一覧およびトレースログの読み取りはアップグレード後に再起動してください。`GET /clients_v2` の `cursor` と `GET /trace/{name}/log` の `position` は新フォーマットに変更されました。アップグレード前の値を使用するとHTTP 400が返ります。パラメータなしで再リクエストしてください。Username Quota 1.2.3では、`GET /quota/usernames` のページネーションも古いカーソルなしで再起動が必要です。

- [#20048](https://github.com/emqx/emqx/pull/20048) **GreptimeDB。** ネイティブアクションは書き込み結果不明のタイムアウトなど一時的な書き込み失敗をリトライします。リトライにより失敗書き込みが回復する場合や、元の書き込み成功時にポイントが重複または上書きされる場合があります。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#20058](https://github.com/emqx/emqx/pull/20058) Datalayersコネクターでは空でないデータベース名を指定してください。Arrow Flight over TLSではPEM CAファイルを指定し、`verify_peer` を使用します。ドライバーは `verify_none` を拒否し、クライアント証明書、管理証明書、SNI無効はサポートしません。デフォルトの `influxdb_v1` ドライバーはTLS動作を維持します。

- [#19254](https://github.com/emqx/emqx/pull/19254) [#19294](https://github.com/emqx/emqx/pull/19294) `GET /api/v5/configs` の平文設定エクスポートはグローバル管理者アカウントで行います。編集済みJSONエクスポートは変更ありません。ビューアーはバックアップファイルの一覧を取得可能ですが、ダウンロードは管理者のみ可能です。

- [#19882](https://github.com/emqx/emqx/pull/19882) ルールSQLの `jq` 関数は `env` と `$ENV` に対して空オブジェクトを返します。プロセス環境変数を読むルールは更新してください。

- [#19694](https://github.com/emqx/emqx/pull/19694) [#20146](https://github.com/emqx/emqx/pull/20146) 古いHTTPまたはWebSocketサービスとの統合を確認してください。HTTPクライアントはレスポンスヘッダーとフレームの制限を強制します。REST APIは最大100個のクエリパラメータを受け入れます。インバウンドリクエストでは、HTTP/2ストリームはデコードヘッダーが32KB超でリセットされ、HTTP/1.1ヘッダー行が100超で431を返し、1パートのマルチパートヘッダーが2048バイト超の不完全ヘッダーは拒否されます。完全なマルチパートヘッダーはより大きくても構いません。

- [#20191](https://github.com/emqx/emqx/pull/20191) `plugins.install_dir` の変更はノード再起動が必要です。設定ファイルまたは `EMQX_PLUGINS__INSTALL_DIR` でディレクトリを指定してください。

- [#19885](https://github.com/emqx/emqx/pull/19885) [#19910](https://github.com/emqx/emqx/pull/19910) MQTTコネクターとクラスタリンクの `retry_interval`、RabbitMQコネクターの `heartbeat` を見直してください。EMQXは設定された期間を秒単位でクライアントに渡します。`15s` や `30s` のような期間構文は有効です。以前の動作回避のために選択した値は再確認してください。

- [#20395](https://github.com/emqx/emqx/pull/20395) **SCRAMおよびKerberos認証。** 組み込みSCRAM、HTTP SCRAM、Kerberosを使用するクライアントは、CONNECT時および再認証時に非空のMQTTセッションユーザー名と一致するIDで認証する必要があります。デフォルトではCONNECTに一致するユーザー名を送信します。`peer_cert_as_username` がセッションユーザー名を提供する場合は証明書由来の名前で認証します。この場合、CONNECTユーザー名は省略または異なっていても構いません。

### 強化点

#### 接続、ストレージおよびスループット

- [#19947](https://github.com/emqx/emqx/pull/19947) [#19420](https://github.com/emqx/emqx/pull/19420) [#19256](https://github.com/emqx/emqx/pull/19256) TLSリスナーはクライアントのバースト再接続時に接続を並列開始します。ハンドシェイクはCA証明書パスの繰り返しファイル参照を回避します。アイドル状態のTLS 1.3接続は暗号状態を解放し、TLS接続は共有ソケットオプションのメモリ使用量を削減します。

- [#19247](https://github.com/emqx/emqx/pull/19247) [#19860](https://github.com/emqx/emqx/pull/19860) [#19278](https://github.com/emqx/emqx/pull/19278) `gen_tcp` バックエンドのアイドルMQTT接続は `mqtt.idle_timeout` の半分経過後にハイバネートし、3秒から15秒の範囲に制限されます。接続はレートリミッター状態をオンデマンドで割り当て、共通設定を共有するため、レート制限設定時に接続あたり約0.5KBのメモリを節約します。外部サブスクリプションも接続あたりのメモリ使用量を削減します。

- [#19751](https://github.com/emqx/emqx/pull/19751) [#19901](https://github.com/emqx/emqx/pull/19901) [#20223](https://github.com/emqx/emqx/pull/20223) 定期的なグローバルガベージコレクションはデフォルトで15分毎に実行されます。各スイープはプロセステーブルを段階的に走査し、処理を時間的に分散し、サービス停止時に停止します。無効化するには `node.global_gc_interval = disabled` を設定しノードを再起動してください。

- [#19763](https://github.com/emqx/emqx/pull/19763) [#19787](https://github.com/emqx/emqx/pull/19787) 起動時のメモリ使用量を約1.5MB削減し、小さな読み込み後に過剰なソケットバッファが保持するメモリも削減しました。デフォルトのErlang分散およびクラスタRPCソケットバッファは1088KiBになりました。

- [#19556](https://github.com/emqx/emqx/pull/19556) [#20106](https://github.com/emqx/emqx/pull/20106) 高いサブスクリプション変動時のSUBSCRIBEレイテンシを削減しました。レプリカントノードは切断されたクライアントをバッチでレジストリから削除し、コアノードへの往復が遅い場合でもクライアントがより早く再接続可能です。

- [#19624](https://github.com/emqx/emqx/pull/19624) [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) 永続ストレージはトランザクションあたりの操作数を制限し、書き込みキューが設定上限を超えると古いトランザクションを破棄できます。永続セッションはトランザクション競合の追跡に少ないメモリを使用し、QoS 2パブリッシュ処理時に冗長なストレージ操作をスキップします。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのコンシューマーは再生開始または再開時に保持期間外のレコードをスキップし、保存済みアックを保持します。

- [#19217](https://github.com/emqx/emqx/pull/19217) メッセージキューとメッセージストリームは49.71日を超える通常メッセージの保持期間を受け入れます。

#### プラグインとデプロイメント

- [#17917](https://github.com/emqx/emqx/pull/17917) [#19608](https://github.com/emqx/emqx/pull/19608) [#19968](https://github.com/emqx/emqx/pull/19968) 新しい `emqx_bcast` プラグインは製品のオンラインデバイスへのブロードキャスト、選択デバイスへのバッチ配信、メッセージの事前登録（重複排除と有効期限付き）をサポートします。`POST /api/v5/plugin_api/emqx_bcast/pub` でパブリッシュし、`GET /api/v5/plugin_api/emqx_bcast/metrics` でPrometheusメトリクスを取得します。バージョン0.4.5は再接続や所有権変更時にデバイスごとのQoS 1アック進捗を保持します。

- [#19948](https://github.com/emqx/emqx/pull/19948) マッピングテーブル0.2.0は `/api/v5/plugin_api/emqx_maptabs/` 以下にRESTエンドポイントを追加し、テーブルのアップロード、置換、読み取り、一覧、削除、リロードを可能にします。`plugin_api` スコープのAPIキーを使用してください。ノードがアップロードまたは削除を確認できない場合、APIはHTTP 503を返し該当ノードを示します。リクエストを繰り返すことで変更適用を完了します。

- [#19801](https://github.com/emqx/emqx/pull/19801) プラグイン開発者は外部サブスクリプションハンドラーでタグ付きプロセスモニターを使用可能です。各ハンドラーは自身のモニター通知を受け取ります。

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` を設定すると特定ノードで事前インストール済みプラグインバージョンを起動します。展開済みパッケージは `plugins.install_dir` に存在する必要があります。ノードはクラスタ全体のプラグイン状態に関係なく起動時にプラグインを開始します。APIは状態を `pinned` と報告し、ローカルCLIでライフサイクルを制御可能です。クラスタ内で異なるバージョンを動作させる場合は互換性が必要です。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しい `plugin_api` スコープはAPIキーとダッシュボードユーザーにプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、設定、ライフサイクル操作は引き続き `system` スコープが必要です。

- [#19931](https://github.com/emqx/emqx/pull/19931) プラグインがパブリッシュフックでメッセージの永続化を報告するための `emqx_message:mark_persisted/1` を追加しました。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04用パッケージを追加しました。Debianパッケージは `procps`、`adduser`、`awk` への依存関係を宣言します。

#### データ統合

- [#19544](https://github.com/emqx/emqx/pull/19544) S3コネクターとファイル転送S3エクスポーターは明示的な署名用 `region` を受け入れます。省略時はEMQXがエンドポイントからリージョンを推測し、AWS PrivateLinkホスト名も含みます。プリサインドURLにも同じリージョンが適用されます。

### バグ修正

#### MQTT、セッションおよびルーティング

- [#18438](https://github.com/emqx/emqx/pull/18438) [#19174](https://github.com/emqx/emqx/pull/19174) [#20103](https://github.com/emqx/emqx/pull/20103) [#20170](https://github.com/emqx/emqx/pull/20170) [#20210](https://github.com/emqx/emqx/pull/20210) MQTTパケットサイズチェックは固定ヘッダーを含み、クライアントの最大サイズと同じサイズの送信パケットを配信します。`parse_unit = frame` 設定時、TCPおよびTLSリスナーはCONNECTボディのバッファリング前に `mqtt.max_connect_packet_size` を強制します。確立済み接続では、`mqtt.max_packet_size` を超える受信パケットは `frame_too_large` エラーとして報告されます。ストリーミングパーサーは4バイトを超えるRemaining Lengthフィールドを拒否します。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20229](https://github.com/emqx/emqx/pull/20229) サブスクライバーの最大パケットサイズを超えるメッセージ破棄後も、後続のQoS 1およびQoS 2配信は継続されます。MQTT 3.1または3.1.1の永続セッションクライアントが過大パケットを送信した場合、EMQXは接続を切断しセッション（サブスクリプションや保留メッセージを含む）を保持します。

- [#19511](https://github.com/emqx/emqx/pull/19511) [#20283](https://github.com/emqx/emqx/pull/20283) EMQXは同一接続上でDISCONNECT後に続くパケットや解析不能なバイトを無視し、正常なDISCONNECT処理を完了します。

- [#19737](https://github.com/emqx/emqx/pull/19737) 同じトピックフィルターの他のサブスクライバーがサブスクライブ解除または切断した後にサブスクライバーがメッセージ受信を停止する問題を修正しました。

- [#20056](https://github.com/emqx/emqx/pull/20056) ルーティングスキーマv3では、クラスタを離脱またはダウンしているノードの共有サブスクリプションメンバーをスキップします。定期的なクリーンアップでこれらの古いメンバーを削除します。

- [#20143](https://github.com/emqx/emqx/pull/20143) [#19612](https://github.com/emqx/emqx/pull/19612) ノード再起動直後に接続するクライアントの信頼性の高いセッションテイクオーバーを復元しました。MQTT 5.0は再認証時のインメモリセッションテイクオーバーでもWill Delayルールを適用します。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#19899](https://github.com/emqx/emqx/pull/19899) レテイナーの配信およびパブリッシュレート制限のランタイム変更は即座に反映されます。遅延パブリッシュ保持時間は遅延時間を含めません。

- [#19412](https://github.com/emqx/emqx/pull/19412) [#19703](https://github.com/emqx/emqx/pull/19703) [#20085](https://github.com/emqx/emqx/pull/20085) Sparkplug Bのメトリックエイリアスに関するトピックマウントポイントや、ノードデータがデバイス誕生メッセージより先に到着する場合の問題を修正しました。大きな誕生メッセージはペイロード全体のデコード不要になりました。

- [#19925](https://github.com/emqx/emqx/pull/19925) 再パブリッシュは遅延メッセージをキューに入った時点で成功としてカウントし、`messages.received` と対応するQoSカウンターを増加させます。拒否またはキュー満杯は失敗とカウントします。HTTPパブリッシュAPIは拒否された遅延パブリッシュに406を返します。`retainer.stop_publish_clear_msg = true` 設定時は新しい遅延保持クリアは拒否され、以前のキューイング済みクリアは予定通り実行されます。

#### 永続セッション、メッセージキューおよびストリーム

- [#19668](https://github.com/emqx/emqx/pull/19668) メッセージストリームや保持メッセージを消費するクライアントが接続プロセスクラッシュでメッセージ受信停止または切断される稀なケースを修正しました。これはセッションテイクオーバー後、`No Local` やメッセージ有効期限切れ、配信レート制限到達時に発生しました。配信レート制限到達時はメッセージキューとメッセージストリームはソースでメッセージを保持します。レート制限されたQoS 0ドロップは `delivery.dropped` メトリクスを増加させ対応イベントを発行します。

- [#19216](https://github.com/emqx/emqx/pull/19216) [#19551](https://github.com/emqx/emqx/pull/19551) 有効期限切れレコードは最終値ストリームおよびカウント・バイト制限付き通常ストリームから削除されます。永続ストレージシャードはRaftリーダー変更時の遅延トランザクション通知も許容します。

- [#19304](https://github.com/emqx/emqx/pull/19304) ネットワーク分断時の永続セッションテイクオーバー、終了、期限切れを修正しました。期限切れタイマーはリトライしセッション所有権を尊重します。切断済みセッションは正しい `awaiting_rel_cnt` を報告します。永続ストレージはスラブ破棄後にディスク空間を解放し、再起動不要です。

- [#19572](https://github.com/emqx/emqx/pull/19572) [#19621](https://github.com/emqx/emqx/pull/19621) [#19652](https://github.com/emqx/emqx/pull/19652) 永続セッションはコミットタイムアウトや非同期チェックポイント失敗から回復します。チェックポイントタイマーはセッション間で負荷を分散します。

- [#19211](https://github.com/emqx/emqx/pull/19211) [#19259](https://github.com/emqx/emqx/pull/19259) [#19264](https://github.com/emqx/emqx/pull/19264) 最終値キューおよびカウント・サイズ制限付きキューの有効期限切れレコードのガベージコレクションを修正しました。コンシューマーは再起動後に配信を再開し、ストレージサブスクリプション復元中に到着したアックも受け入れます。

- [#19753](https://github.com/emqx/emqx/pull/19753) [#19943](https://github.com/emqx/emqx/pull/19943) REST API経由でオフライン永続セッションをキックできない問題を修正しました。永続ストレージトランザクションリーダー停止時の過剰ログも削減しました。

#### リスナー、ゲートウェイおよびクラスタリンク

- [#19581](https://github.com/emqx/emqx/pull/19581) [#20285](https://github.com/emqx/emqx/pull/20285) 6.1.0〜6.1.4を含む古いノードからのローリングアップグレード中のノード避難を復元しました。避難後にエビクションエージェントが保持するセッションのキックや置換はクラッシュレポートを生成しません。

- [#19556](https://github.com/emqx/emqx/pull/19556) 一時的な障害後のetcdクラスタディスカバリを修正しました。ノードはバックオフ付きで再接続し再登録します。

- [#19190](https://github.com/emqx/emqx/pull/19190) [#19600](https://github.com/emqx/emqx/pull/19600) ソケットバックエンドを使うTCPリスナーはリスニングソケットに受信・送信バッファサイズと `nodelay` を適用します。リスナーシャットダウンカウンターは早期クローズとアクセスルール拒否を区別します。IPv6専用、ソケットチューニングオプション、PROXYプロトコルヘッダー処理を修正しました。TLS終端プロキシ背後のリスナーはPROXY v2ヘッダーで提供されたクライアント証明書情報を使用します。

- [#19999](https://github.com/emqx/emqx/pull/19999) [#20126](https://github.com/emqx/emqx/pull/20126) [#20093](https://github.com/emqx/emqx/pull/20093) TLSリスナーはOTP 28で `ssl_options.gc_after_handshake` 有効時にハンドシェイク後のメモリを解放します。ビジーな送信者を持つTLS接続のクローズは迅速に完了します。リスナーが既に拒否した接続のクローズは誤ったアクセプター警告をログに記録しません。

- [#19632](https://github.com/emqx/emqx/pull/19632) [#19674](https://github.com/emqx/emqx/pull/19674) [#19679](https://github.com/emqx/emqx/pull/19679) [#19641](https://github.com/emqx/emqx/pull/19641) WSSリスナーは `ssl_options.handshake_timeout` を尊重します。CLIはランタイム変更後のWSおよびWSS接続制限を報告します。WebSocket経由MQTTはWebSocketメッセージが部分的MQTTパケットで終わってもパケット順序を保持します。

- [#20259](https://github.com/emqx/emqx/pull/20259) CoAPは新しいUDPダウンリンクアドレスのクライアントIDとトークン検証まで現在のアドレスを保持します。DTLSセッションがクライアントを再開すると認可属性を保持し、初回に証明書を使った場合は同じ証明書を提示する必要があります。MQTT-SNのスリーピングクライアントは新しいアドレスからの復帰時にACLを保持します。

- [#20317](https://github.com/emqx/emqx/pull/20317) CoAPクライアントがクライアントIDとトークンで新しいDTLSセッションを再開すると、ゲートウェイクライアントリストと接続数に残ります。`GET /gateways/coap/clients/{clientid}` でクライアントが返されます。

- [#19676](https://github.com/emqx/emqx/pull/19676) [#20366](https://github.com/emqx/emqx/pull/20366) CoAP Observeクライアントは各Block2リクエストで新しいトークンを使用可能です。観測の再登録はトークンとサブスクリプションオプションを更新します。DTLSセッション再開後も通知配信を継続し、REST API経由で追加されたサブスクリプションはゲートウェイマウントポイントを尊重します。

- [#20410](https://github.com/emqx/emqx/pull/20410) UDP上のCoAP接続モードで再送検出を修正しました。ゲートウェイは送信元アドレスとメッセージIDで再送接続要求を識別します。クライアントIDとトークンが有効なリクエストは、クライアントの送信元アドレス変更後も同じメッセージIDの再送を認識可能です。

- [#19393](https://github.com/emqx/emqx/pull/19393) 再開されたゲートウェイセッションはキューまたはストリームが有効でもフックエラーをログせずにQoS 1およびQoS 2メッセージを受信します。

- [#19059](https://github.com/emqx/emqx/pull/19059) [#19855](https://github.com/emqx/emqx/pull/19855) [#19741](https://github.com/emqx/emqx/pull/19741) STOMP、NATS、JT/T 808、GB/T 32960ゲートウェイのフレーム制限と断片化フレーム処理を修正しました。STOMPはハートビート後のフレームを処理し、トランザクション使用を制限し、コミット時に要求されたレシートを返します。NATSは制御ラインとペイロードに別々の制限を適用します。LwM2Mは再登録時にクライアントIDを検証します。

- [#19582](https://github.com/emqx/emqx/pull/19582) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SNはQoS -1パブリッシュに認証とパブリッシュ認可を適用します。フックとログは正しい接続拒否理由を報告します。

- [#19742](https://github.com/emqx/emqx/pull/19742) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20284](https://github.com/emqx/emqx/pull/20284) ゲートウェイWebSocketキープアライブはプロトコルパケットをカウントします。WebSocketゲートウェイは省略されたオプションサブプロトコルを受け入れ、要求されたサブプロトコルのみ返します。クライアントがオプションのWebSocketサブプロトコルを省略した場合、OCPPはバージョン1.6を使用します。ゲートウェイはライセンス拒否をクリーンに報告し、制限回復時に再接続を許可します。予期しないMQTTテキストフレームとOCPPバイナリフレームはデバッグレベルでログ出力されます。

- [#19139](https://github.com/emqx/emqx/pull/19139) [#19885](https://github.com/emqx/emqx/pull/19885) [#19931](https://github.com/emqx/emqx/pull/19931) [#20250](https://github.com/emqx/emqx/pull/20250) [#20339](https://github.com/emqx/emqx/pull/20339) クラスタリンクはリモートブローカーをMQTT PINGでプローブし、設定されたQoS再送間隔を尊重し、レプリケーション操作タイプを検証します。リンクはMQTTプロパティとパブリッシャーID属性を転送します。プラグインローカルヘッダーは発信クラスタ内に留まります。デコード前に、受信クラスタは受信サイズが約512MiBの制限を超える転送ペイロードを拒否します。圧縮ペイロードは宣言された非圧縮サイズも同制限を超える場合拒否されます。

- [#19990](https://github.com/emqx/emqx/pull/19990) [#20150](https://github.com/emqx/emqx/pull/20150) [#20205](https://github.com/emqx/emqx/pull/20205) `gen_rpc` を4.0.4に更新し、クラスタRPC認証を改善しました。

#### データ統合

- [#20406](https://github.com/emqx/emqx/pull/20406) MQTTコネクターとクラスタリンクは `ssl.managed_certs` で参照される管理証明書バンドルのTLSファイルを使用します。これにより `ssl.versions` がTLS 1.2のみ設定時の接続失敗も修正されます。

- [#19117](https://github.com/emqx/emqx/pull/19117) [#19122](https://github.com/emqx/emqx/pull/19122) [#19885](https://github.com/emqx/emqx/pull/19885) MQTTアクションは接続障害を跨いでメッセージをバッファリングします。コネクターのヘルスチェックはリモートブローカーのPINGRESPを待ち、QoS再送は設定された `retry_interval` を使用します。

- [#19222](https://github.com/emqx/emqx/pull/19222) [#19249](https://github.com/emqx/emqx/pull/19249) [#19363](https://github.com/emqx/emqx/pull/19363) [#19386](https://github.com/emqx/emqx/pull/19386) Pulsar、MongoDB、Redis、PostgreSQL、Couchbase統合はヘルスチェックに `resource_opts.health_check_timeout` を尊重します。

- [#19619](https://github.com/emqx/emqx/pull/19619) [#19261](https://github.com/emqx/emqx/pull/19261) [#20060](https://github.com/emqx/emqx/pull/20060) HTTPアクションは非同期クエリ内で回復可能なHTTPレスポンスを即時リトライしません。アクションバッファは `resume_interval` と `request_ttl` に従いリトライを処理します。HTTPベースのコネクター、認証器、認可器はTCPキープアライブを有効にします。高負荷時、HTTPアクションとGCP Pub/Subプロデューサーは接続クローズ時の一時的な `einval` ソケットエラーを回復可能と扱います。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) Datalayers Arrow Flightコネクターはタイムアウトやソケット終了後に進行中のリクエストを解放します。アクションはDatalayersクライアントプロセスクラッシュ時も削除可能です。データベース選択エラーはデータベース名を特定します。

- [#19287](https://github.com/emqx/emqx/pull/19287) [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) GreptimeDBは他のポイントが検証失敗しても有効なポイントをバッチで書き込みます。書き込みテンプレートの文字列補間と整数サフィックス処理を修正しました。型付きタグは単一プレースホルダー後にリテラル `i` または `u` サフィックスを指定します。既存タグ列の型が誤っている場合は新しいメジャメントに書き込み、GreptimeDBが意図した型で作成します。

- [#19690](https://github.com/emqx/emqx/pull/19690) [#18892](https://github.com/emqx/emqx/pull/18892) EMQX Tablesは既存テーブルに欠落列を追加し値を保存します。応答しないTablesバックエンドはノードのファイル・ログ操作を停止させません。

- [#19364](https://github.com/emqx/emqx/pull/19364) [#19870](https://github.com/emqx/emqx/pull/19870) PostgreSQLアクションはテーブルヘルスチェック後にトランザクションを開いたままにせず、プリペアドステートメント無効時の障害中にバッファリングメッセージを失わないようにしました。

- [#19650](https://github.com/emqx/emqx/pull/19650) Oracle、PostgreSQL系、Cassandra、Datalayers Arrow Flightアクションは再接続コールバックをクリーンアップします。Oracleワーカーは再接続し、削除済みアクションのSQLをリプレイせずに現在のSQLテンプレートを検証します。

- [#19663](https://github.com/emqx/emqx/pull/19663) [#19845](https://github.com/emqx/emqx/pull/19845) MongoDB認証、認可、データ統合は接続再利用時に `overflow_ttl` と `overflow_check_period` を尊重します。MongoDBアクション追加は冗長なヘルスチェックの増加を防止します。

- [#20037](https://github.com/emqx/emqx/pull/20037) Redisアクションは一時的な接続、リダイレクト、サーバーエラーをリトライします。Redis認証タイムアウトはコネクター回復中のバッファリングを許可します。

- [#19910](https://github.com/emqx/emqx/pull/19910) [#19995](https://github.com/emqx/emqx/pull/19995) RabbitMQは設定されたハートビート間隔を使用し、サーバーがサブスクリプションをキャンセルした後にソースを再サブスクライブします。

- [#19647](https://github.com/emqx/emqx/pull/19647) [#19664](https://github.com/emqx/emqx/pull/19664) [#19777](https://github.com/emqx/emqx/pull/19777) [#19670](https://github.com/emqx/emqx/pull/19670) S3 Direct Uploadは設定されたカスタムHTTPヘッダーを送信します。RocketMQアクションの削除・再作成は以前のプロデューサーオプションをクリアします。コネクター共有のTablestoreアクションは他のアクション追加後も書き込みを継続します。

- [#19888](https://github.com/emqx/emqx/pull/19888) [#20003](https://github.com/emqx/emqx/pull/20003) [#20096](https://github.com/emqx/emqx/pull/20096) コネクターチャンネルは登録成功後にリトライを停止します。データ統合の再起動はソース、アクション、コネクター接続をクリーンアップします。KafkaおよびPulsarプロデューサーアクションは非同期クエリモードでフォールバックアクションを呼び出します。

- [#19803](https://github.com/emqx/emqx/pull/19803) [#19934](https://github.com/emqx/emqx/pull/19934) GCP Pub/Subプロデューサーはログとトレースからリクエストボディをマスクします。バッファワーカーは期限切れ後に到着した返信の重複ログを抑制します。

#### アクセス制御、設定およびプラグイン

- [#20379](https://github.com/emqx/emqx/pull/20379) 管理証明書アップロードはPEM証明書、秘密鍵、鍵パスワードを検証してからバンドルを適用します。無効なアップロードはHTTP 400を返し既存ファイルを保持します。

- [#20378](https://github.com/emqx/emqx/pull/20378) [#20375](https://github.com/emqx/emqx/pull/20375) ダッシュボードのOIDCシングルサインオンは設定更新や再起動時にファイルバックのクライアントシークレットを保持します。ACMEプラグインはバージョン0.2.1で証明書クライアントを2.0.6に更新しました。

- [#20190](https://github.com/emqx/emqx/pull/20190) [#19520](https://github.com/emqx/emqx/pull/19520) ダッシュボードLDAPシングルサインオンとLDAPバインド認証器は空パスワードを誤りとしてLDAPサーバーにバインドリクエストを送らず拒否します。認証器はバインドエラーをログしません。LDAP SSOバックエンドの繰り返し削除はHTTP 404を返し、バックエンドは再作成可能です。

- [#20246](https://github.com/emqx/emqx/pull/20246) [#20394](https://github.com/emqx/emqx/pull/20394) HTTP認証と認可はプレースホルダー置換後にドットセグメントを含むURLパスを拒否します。検証はエンコードされたパス区切りも認識します。設定URLからドットセグメントを除去してください。認証は次の認証器に継続し、認可はアクションを拒否します。

- [#19660](https://github.com/emqx/emqx/pull/19660) [#19689](https://github.com/emqx/emqx/pull/19689) メッセージキュー、ログ、ダッシュボード、コネクターアドレス、メッセージ変換の部分的設定マージを修正しました。TLS暗号スイート省略時は設定済みリストを保持し、リスナー設定のマージは削除済みデフォルトリスナーを保持します。

- [#19823](https://github.com/emqx/emqx/pull/19823) 設定検証はInfluxDB、GreptimeDB、Datalayersアクションの操作キー・値の欠落および `write_syntax` フィールドの欠落を特定します。

- [#19034](https://github.com/emqx/emqx/pull/19034) [#19339](https://github.com/emqx/emqx/pull/19339) [#19358](https://github.com/emqx/emqx/pull/19358) [#19373](https://github.com/emqx/emqx/pull/19373) プラグインのインストールとロードを改善しました。EMQXが既に提供するアプリケーションをバンドルするパッケージも含みます。クラスタ同期は要求されたプラグインバージョンを維持します。ノード起動はローカルオーバーライドがあってもクラスタ全体のプラグイン状態を保持します。

- [#19391](https://github.com/emqx/emqx/pull/19391) [#19700](https://github.com/emqx/emqx/pull/19700) 拒否されたプラグインアップロードは競合するロード済みバージョンを示します。部分的クラスタアップロード後のエラーは受け入れたノードを列挙し、クラスタ全体削除で削除可能です。

- [#19433](https://github.com/emqx/emqx/pull/19433) [#19448](https://github.com/emqx/emqx/pull/19448) プラグインおよびprotobufバンドルアップロードAPIはHTTP 400を返し、`BAD_FORM_DATA` と期待されるフォームフィールドを示します。

- [#19702](https://github.com/emqx/emqx/pull/19702) [#20341](https://github.com/emqx/emqx/pull/20341) 明示的な `cacertfile` を指定しないアウトバウンドHTTPコネクターが使用するバンドル済みMozilla CAトラストストアを更新しました。特定のトラストアンカーが必要なサービスは明示的なCAファイルを設定してください。アウトバウンドHTTP統合およびetcd、Kubernetesクラスタディスカバリは国際化ドメイン名と証明書検証用のライブラリも更新しました。

#### 管理、診断およびランタイム

- [#19435](https://github.com/emqx/emqx/pull/19435) [#19565](https://github.com/emqx/emqx/pull/19565) [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) ダッシュボードとREST APIは認証失敗およびCORS有効時に有効なHTTP/2レスポンスを返します。不正なAuthorizationヘッダーはHTTP 401を返します。内部エラー応答とログはリクエスト値をマスクします。既存APIパスの未対応メソッドはHTTP 405と `Allow` ヘッダーを返します。

- [#20326](https://github.com/emqx/emqx/pull/20326) エビクションエージェントが保持するMQTT接続とセッションのクラッシュレポートはタイプとサイズ別にデータを要約します。プロセスクラッシュレポートは最大16件のメールボックスエントリと16件のプロセス辞書エントリを要約し、省略数を示します。

- [#19560](https://github.com/emqx/emqx/pull/19560) [#19877](https://github.com/emqx/emqx/pull/19877) [#20296](https://github.com/emqx/emqx/pull/20296) `payload_encode = hidden` のログフォーマットを修正し、トレースペイロード制限無制限時に完全なペイロードを復元しました。空のシークレットはAPI応答とログで設定済み認証情報と区別可能です。

- [#19269](https://github.com/emqx/emqx/pull/19269) [#19441](https://github.com/emqx/emqx/pull/19441) [#19897](https://github.com/emqx/emqx/pull/19897) 設定リロード、ネームスペースロード、リスナー検索、トピックルート、ライセンス情報の非ASCII名のCLI出力を修正しました。クライアント一覧と排他サブスクリプションは同時変更を許容します。

- [#19616](https://github.com/emqx/emqx/pull/19616) [#19618](https://github.com/emqx/emqx/pull/19618) [#19895](https://github.com/emqx/emqx/pull/19895) ライセンス監視はライセンス再取得時に回復します。バックアップエクスポートは誤検知のファイル読み取り警告を回避し、生成ファイル名を監査ログに記録します。

- [#19967](https://github.com/emqx/emqx/pull/19967) [#20126](https://github.com/emqx/emqx/pull/20126) [#20232](https://github.com/emqx/emqx/pull/20232) [#20234](https://github.com/emqx/emqx/pull/20234) QUICをquicer 0.4.13、Erlang/OTPを28.4.1-13に更新しました。ランタイムはHTTPクライアントのメモリ増加（繰り返しのJWKSリフレッシュ含む）を修正し、外部ターム検証を改善しました。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) `emqx start` は既に起動中のノードを検出します。`emqx ertspath` は呼び出し元環境の `ERTS_DIR` を必要とせずErlangランタイムディレクトリを表示します。

## 6.1.5

*リリース日: 2026-09-30*

EMQX 6.1.5へのアップグレード前に破壊的変更および既知の問題を必ず確認してください。

### 強化点

#### コアMQTT機能

- [#18974](https://github.com/emqx/emqx/pull/18974) `mqtt.max_connect_user_properties` を追加しました。CONNECTプロパティおよびWillプロパティで個別に受け入れるMQTT v5ユーザープロパティペア数の上限を制限します。デフォルトは100で、制限無効化には `infinity` を設定します。

- [#19096](https://github.com/emqx/emqx/pull/19096) `mqtt.max_connect_packet_size` 設定を追加しました。CONNECTパケットのサイズを `mqtt.max_packet_size` に加えて制限します。CONNECTパケットが上限を超えるとEMQXはクライアント接続を切断し、リスナーシャットダウンカウンター `connect_packet_too_large` を増加させます。デフォルトは `1MB` で、`mqtt.max_packet_size` のデフォルトと同じため、設定を下げない限り動作は変わりません。

#### データ統合

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - コネクターは `bootstrap_hosts` で角括弧付きIPv6アドレス（例: `[::1]:9092`、`[fd00::5]:9092,host2:9093`）のブローカーに接続可能です。
  - IPv6アドレスのみを解決するホスト名やIPv6アドレスを広告するブローカーに接続可能です。
  - 新しい `socket_opts.ip_family` オプションでIPアドレスファミリーを選択可能です。デフォルトの `auto` はIPv4を優先し次にIPv6を試します。`ipv6` はIPv6のみ、`ipv4` はIPv4のみ接続します。

  アップグレードされたKafkaクライアントライブラリは同期プロデュースタイムアウトも修正しました。SASL再認証中にリクエストが保留中の場合に発生する可能性がありました。

- [#18515](https://github.com/emqx/emqx/pull/18515) Azure Blob Storageアクションの `blob` テンプレートフィールドは集約S3アクションの `key` フィールドと同じスキーマ検証を使用し、許可されたバインディングのみを保証します。

#### プラグイン

- [#18353](https://github.com/emqx/emqx/pull/18353) ルールSQL用の名前付きマッピングテーブルを提供する新プラグイン `emqx_maptabs` を追加しました。

  テーブルはJSONファイルから初期化され、ルールエンジンのホットパスから高速に検索できるようメモリに保持されます。新しいルールSQL関数 `maptab_lookup(Table, Key)`, `maptab_lookup(Table, Key, Field)`, `maptab_lookup(Table, Key, Field, Default)` は長い `CASE ... WHEN ... THEN` ラダーを単一のテーブル検索に置き換え、検索したフィールドは組み込みの `subbits` 関数を直接駆動してバイナリペイロードをデコードできます。

  テーブルは `emqx ctl maptabs` CLIで管理します。1ノードでのテーブルロードや削除はクラスタ内の全ノードに複製され、更新時にダウンしていたノードは再参加時に追いつきます。

  プラグイン設定は安全上限を提供します：`max_tables`（デフォルト100）、`max_rows_per_table`（デフォルト10,000）、`max_table_file_bytes`（デフォルト10,000,000）。

- [#19126](https://github.com/emqx/emqx/pull/19126) 永続化成功を報告するパブリッシュフックをサポートしました。プラグインが永続化を報告するとHTTPパブリッシュAPIはメッセージID付きでHTTP 200を返します。サブスクリプションがなくても返します。

#### 可観測性

- [#18528](https://github.com/emqx/emqx/pull/18528) OpenTelemetry統合エクスポーターのエンドポイントはスキームと明示的なポートを含む有効なURLである必要があります。サポートされるスキームは `http` と `https` です。

#### パフォーマンス

- [#18229](https://github.com/emqx/emqx/pull/18229) データ統合送信パスのCPUオーバーヘッドを削減しました。ブローカーはアクションやソースでないリソース経由のメッセージごとにフォーマット済みエラーストリングを生成しなくなり、高負荷時の長スケジューラー警告を回避します。

- [#19240](https://github.com/emqx/emqx/pull/19240) MQTT PUBLISHパケット処理時の一時的メモリ割り当てを削減し、パケット検証動作は変更しません。

### バグ修正

#### コアMQTT機能

- [#18181](https://github.com/emqx/emqx/pull/18181) バースト値0で設定されたレートリミッターが余分なバーストを許可する問題を修正しました。これによりMQTT配信メッセージレート制限が設定より緩くなることがありました。

- [#18236](https://github.com/emqx/emqx/pull/18236) ソケットバックエンドのTCPリスナーで高負荷時に未準備ソケットへの準備完了シグナルが届くことでクライアントが予期せず切断される問題を修正しました。

  ```
  [error] crasher: initial call: emqx_socket_connection:init/4, ..., error: {{case_clause,{select,{select_info,recv,#Ref<...>}}},[{emqx_socket_connection,handle_msg,2,[{file,"emqx_socket_connection.erl"},{line,827}]}, ...
  ```

- [#18357](https://github.com/emqx/emqx/pull/18357) MQTT接続はノード起動完了まで拒否されるようになり、認証、認可、プラグインフックが有効になる前にリスナーがトラフィックを処理しなくなりました。

  `GET /status` APIは起動完了までHTTP 503を返し、ロードバランサーは新規接続を他ノードにルーティング可能です。

  起動完了前のノードへのクラスタ参加要求は後で再試行するよう拒否されます。

- [#18585](https://github.com/emqx/emqx/pull/18585) MQTT仕様に従い、同じクライアントIDで新しい接続が確立された場合、接続を超えないセッションは終了されます。これはSession Expiry Interval 0のMQTT 5.0クライアントとClean Session 1のMQTT 3.1.1クライアントに適用されます。

  修正前は新接続が旧セッションのサブスクリプションやキューイングメッセージを継承し、Will Delay Intervalが0超のウィルメッセージが静かに破棄されていました。修正後は新接続は新規セッション（CONNACK Session Present 0）を開始し、旧接続は理由コード0x8E（Session taken over）でDISCONNECTされ、ウィルメッセージがテイクオーバー時にパブリッシュされます。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTTおよびゲートウェイリスナーの作成時に、64バイトを超える名前や制限付き名前形式に一致しない名前は、明確な`BAD_REQUEST`レスポンスで拒否されるようになりました。既存の長い名前のリスナーは引き続き編集可能です。

- [#18959](https://github.com/emqx/emqx/pull/18959) MQTTリスナーは、最初のパケットがCONNECTでない場合、パケット本体を読む前に接続を即座に閉じるようになりました。

- [#19144](https://github.com/emqx/emqx/pull/19144) クライアントが切断された際にセッションレジストリのクリーンアップ処理が停止してしまう問題を修正しました。現在は切断されたクライアントをスキップし、古い登録の削除を継続します。

#### ルールエンジン

- [#18303](https://github.com/emqx/emqx/pull/18303) Sparkplug Bのエイリアスから名前へのマッピングは、MQTTクライアントから直接パブリッシュされたメッセージのみで維持されるようになりました。ブリッジやその他の内部経路を経由するメッセージはエイリアスマッピングを共有しなくなり、あるパブリッシャーのマッピングが別のパブリッシャーのデコード済みメトリクスに適用されることを防止します。その結果、`spb_decode`はMQTTブリッジ経由で取り込まれたデータメッセージのエイリアスをメトリクス名に解決しなくなりました。

- [#18388](https://github.com/emqx/emqx/pull/18388) ネームスペースに属するルールの`republish`アクションを修正しました。`rule_engine.limit_selects_in_namespace`が有効（デフォルト）な場合、再パブリッシュされたメッセージはルールのネームスペース（`<namespace>/<topic>`）でパブリッシュされ、ルールの`SELECT`側に既に適用されているネームスペース制限と一致します。すでに`<namespace>/`で始まるレンダリング済みトピックは変更されず、プレフィックスを自分で追加する再パブリッシュテンプレートはそのまま動作します。以前はネームスペースプレフィックスなしでレンダリング済みトピックにパブリッシュされていました。`rule_engine.limit_selects_in_namespace = false`に設定すると以前の動作を維持します。

- [#18527](https://github.com/emqx/emqx/pull/18527) スキーマ検証、メッセージ変換、ルールエンジントピックインデックステーブルが利用できない状態でメッセージがパブリッシュされた際にログに繰り返し`badarg`エラーが出る問題を修正しました。現在は検証・変換・ルールマッチがなかったかのように処理を続行し、パブリッシャーごとに1つのスロットルされた`topic_index_table_missing`メッセージをログに記録します。インデックステーブルはオーナープロセスの再起動にも耐え、アプリケーション終了時にはテーブルより先にフックが削除されるため、パブリッシュ時にテーブルが見つからない既知のウィンドウがなくなりました。

#### データ統合

- [#18174](https://github.com/emqx/emqx/pull/18174) MQTTコネクターは、サーバーアドレスのスキームがSSL設定と矛盾している場合（例：SSL無効で`mqtts://`（TLS）アドレス）に明確なエラーメッセージを報告するようになりました。

  以前は、コネクターがTLSポートに対してプレーンTCP接続を試みてサーバーの応答を解釈できず、内部エラーと騒々しいログが発生していました。サーバーから非MQTTデータを受け取った接続試行（例：TLSを期待するポート）も、内部エラーではなく明確な説明を出力します。

- [#18242](https://github.com/emqx/emqx/pull/18242) データレイヤーコネクターで、データベースや認証情報が空白のままだと`function_clause`エラーで失敗する問題を修正し、明確な設定エラーを報告するようにしました。

- [#18270](https://github.com/emqx/emqx/pull/18270) GreptimeDBコネクターで、ワーカーを強制停止した後に古いgRPCチャネルが残り再起動に失敗する問題を修正しました。

- [#18274](https://github.com/emqx/emqx/pull/18274) Tablestoreコネクターのヘルスチェックが毎回すべての時系列テーブルをリストアップしていた問題を修正しました。ヘルスチェックは設定された`probe_table_name`に対する`DescribeTimeseriesTable`プローブを使用し、未設定時のみすべての時系列テーブルをリストアップします。

- [#18299](https://github.com/emqx/emqx/pull/18299) SnowflakeコネクターのTLS（`ssl`）設定がアウトバウンドHTTPS接続（ストリーミングおよび集約モード両方）に適用されていなかった問題を修正しました。`verify`、`cacertfile`、クライアント証明書、`server_name_indication`などの設定は受け入れられ表示されていましたが、実際の接続には反映されていませんでした。現在は設定値が正しく反映されます。`ssl`設定をカスタマイズしていないコネクターは従来の動作を維持します。

- [#18302](https://github.com/emqx/emqx/pull/18302) Elasticsearchアクションの`index`および`id`値をリクエストパス作成時にURLエンコードするようにしました。`#`や`/`などの文字がテンプレート値内でリテラルとして扱われ、リクエストターゲットを変更しなくなります。JSONリクエストボディには影響しません。

- [#18449](https://github.com/emqx/emqx/pull/18449) PostgreSQLアクションで稀に発生していた、データ書き込み中の`sock_closed`エラーを回復不能と誤認する競合状態を修正しました。現在は回復可能なエラーとして扱います。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server、MySQLブリッジのテンプレート化されたINSERT SQL文の処理を修正しました（バッチ挿入有効時）。

  以前は、手動入力のテンプレートの構文エラーや補間問題により、SQL文が不正になることが多々ありました。

  現在はアクション作成時にSQL文を完全に解析し、不正なSQLは拒否します。レンダリング時には正しいエスケープを強制します。EMQXは一貫性と予測可能な動作のために使用可能なSQL機能を制限しています。特にSQL文中のコメントは拒否されますが、定数値、文字列と文字列補間、算術、関数、条件式、条件演算子の大部分はサポートします。

  MySQLは`ON DUPLICATE KEY UPDATE`をサポートし、ClickHouseは`FORMAT Values`と`FORMAT JSONCompactEachRow`をサポートし、TDengineは`INSERT ... USING ... TAGS`およびテーブル識別子補間をサポートします。

  MySQLテンプレートの一貫したレンダリングのため、MySQLブリッジはすべての接続で`ANSI_QUOTES`と`NO_BACKSLASH_ESCAPES`モードを無条件に無効化し、それに応じて文を扱います。

  ClickHouseブリッジはSQLテンプレートからバッチ値区切り文字を推測し、設定された`batch_value_separator`値を無視します。

- [#18763](https://github.com/emqx/emqx/pull/18763) TDengineアクションのエラー報告を修正しました。アクションが見つからない場合、エラーにコネクターIDではなくアクションIDが表示されるべきところ、誤ってコネクターIDが表示されていました。

- [#18767](https://github.com/emqx/emqx/pull/18767) RocketMQコネクターが所属しないネームスペースに属すると誤って報告される問題を修正しました。

  RocketMQコネクターは自身の`namespace`設定フィールドを持ち、RocketMQインスタンスのネームスペースを保持しています。コネクターAPIレスポンスはEMQXネームスペースと同じJSONキーでこの値を返していたため、ダッシュボードはコネクターをその名前のネームスペースに属すると誤認しました。結果、`Only the administrator of namespace <name> can perform operations on the connector`と表示され、「Managed namespace not found」で開けませんでした。

  コネクターAPIレスポンスの`namespace`フィールドは常にEMQXネームスペースを保持するようになりました。

- [#18775](https://github.com/emqx/emqx/pull/18775) RocketMQコネクターの`namespace`設定フィールドを`rocketmq_namespace`に改名しました。

  旧名も引き続き受け入れられるため、既存の設定、API呼び出し、インポート済みバックアップは変更なしで動作します。名前の衝突によりダッシュボードがRocketMQインスタンス名のネームスペースに属すると誤認したため改名しました。

  APIレスポンスおよびダッシュボードでは`rocketmq_namespace`として表示されます。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合のSQLテンプレートレンダリングを修正しました。Dorisのバッチ挿入はDoris互換の構文とテキスト・バイナリ値のエスケープを使用します。MySQLテンプレートはエスケープされたドル記号を正しく扱います。

- [#18941](https://github.com/emqx/emqx/pull/18941) 負荷の高い書き込み時にGreptimeDBコネクターが接続・切断を繰り返す問題を修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDBが応答しない場合のみ失敗します。

- [#18945](https://github.com/emqx/emqx/pull/18945) RocketMQアクションがブローカーに存在しないトピックを扱う際の問題を修正しました。

  名前サーバーにルートがなく、ブローカーがトピックを自動作成しない場合（例：Alibaba Cloudの名前空間ごとにコンソールで作成するケース）、すべてのメッセージが`case_clause`エラーで破棄され、毎回メッセージ全体がログに書き込まれていました。現在は以下のように動作します：

  - プレースホルダーを含まないトピックのアクションは毎回のヘルスチェックで確認され、存在しない場合はトピック名とネームスペースを含むメッセージで`disconnected`を報告し、メッセージはバッファに保持され再試行されます。トピック作成後の最初のヘルスチェックで回復します。
  - テンプレート化トピックのメッセージは存在しない場合、読みやすい`topic_not_found`エラーで破棄され、ログにペイロードは含まれません。
  - ネームスペースが設定されている場合、デフォルトの自動作成トピック`TBW102`は`<namespace>%TBW102`として要求され、存在しないため自動作成できませんでした。現在はJavaクライアントと同様にベア名で要求されます。

  また、プロデューサーが動作していない間に2分ごとに発生・解除されていたコネクターアラームも修正しました。名前サーバーは120秒後にアイドル接続を閉じ、クライアントは`connecting`を報告する代わりに即座に再接続します。

- [#18987](https://github.com/emqx/emqx/pull/18987) 一部のコネクター、アクション、ソースで`resource_opts.health_check_timeout`をヘルスチェックのタイムアウトに使用していなかった問題を修正しました。

  対象の統合は以下の通りです：

  - Cassandraコネクター
  - DynamoDBコネクター
  - GCP Pub/Subコンシューマーソース
  - IoTDBコネクター（Thriftドライバー）
  - Snowflake集約コネクター
  - SQL Serverコネクター
  - TDengineコネクター
  - MySQLコネクター
  - Dorisコネクター
  - PostgreSQLコネクター

- [#19108](https://github.com/emqx/emqx/pull/19108) 高負荷時にGCP Pub/SubパブリッシャーおよびHTTPアクションが、リモートサーバーが接続を閉じた際に稀に`{error,closed}`を回復不能と報告する問題を修正しました。現在は回復可能なエラーとして扱います。

- [#19313](https://github.com/emqx/emqx/pull/19313) HTTPベースのコネクター（HTTPサーバー、GCP Pub/Subパブリッシャー、Couchbase、Snowflake）における応答待ち接続の検出を改善しました。

  以前は、応答待ちのリクエストがある接続は、リクエストの最大タイムアウト（`resource_opts.request_ttl`）＋`max_inactive`経過後にのみ再接続されていました。大きな`request_ttl`は再接続を遅延させ、`request_ttl = infinity`は再接続を妨げました。

  現在は、応答待ちリクエストがあり、接続を通じてリクエストが60秒間送信されていない場合、または`max_inactive`がそれより長い場合は`max_inactive`経過後に再接続します。デフォルト設定（`request_ttl`45秒、`max_inactive`10秒）は影響を受けません。

  この変更は約50秒以上の`request_ttl`設定のコネクターに影響します。60秒を超える応答時間が予想される場合は、`max_inactive`を最長応答時間以上に設定してください。

#### メッセージキューとストリーム

- [#19008](https://github.com/emqx/emqx/pull/19008) シャードメタデータ読み取り失敗時にメッセージキューのガベージコレクションが耐えず耐久ストレージ世代を作成し続け、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

- [#19010](https://github.com/emqx/emqx/pull/19010) ストリームのガベージコレクションがシャードメタデータ読み取り失敗時に耐久ストレージ世代を作成し続け、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

#### クラスターリンク

- [#18537](https://github.com/emqx/emqx/pull/18537) クラスターリンクで一時的なメッセージ転送接続エラーを回復可能と分類するよう修正しました。ネットワークの一時的な障害で影響を受けたメッセージは失敗としてカウントされず、バッファリングされて再試行されます。

- [#19136](https://github.com/emqx/emqx/pull/19136) クラスターリンクでピアクラスターへの接続が失われた際にフライト中のメッセージが破棄される問題を修正しました。接続が失われた、または確立されなかったことを示す接続失敗（例：接続タイムアウト、DNS解決失敗、トランスポートエラー）は回復可能と扱い、影響を受けたメッセージはリクエスト期限まで再試行され、失敗としてカウントされません。

#### クラスタリング

- [#18277](https://github.com/emqx/emqx/pull/18277) `cluster.hocon`への設定変更の永続化信頼性を改善しました。更新はファイルを原子置換する前に書き込みと同期が完了し、バックアップ用に前のファイルを読み取れなくても新しい設定の保存が妨げられなくなりました。

- [#18347](https://github.com/emqx/emqx/pull/18347) Mnesia RocksDBバックエンドで、コアノードがダウン中にキーが削除されるとテーブル不整合が発生する問題を修正しました。

  EMQXではこの問題により、ダッシュボードのログインロック解放遅延やスキーマレジストリのディスクスペース浪費が起きていました。

- [#18826](https://github.com/emqx/emqx/pull/18826) バックアップインポート開始前にクラスター内のすべてのノードが同じバージョンを実行していることを確認するようになりました。

  ローリングアップグレード中のインポートは、まだアップグレードされていないノードが異なる解釈をする呼び出しでバックアップを適用する可能性がありました。現在は開始前に停止し、未アップグレードのノードを列挙してクラスターを元の状態に保ちます。

- [#18836](https://github.com/emqx/emqx/pull/18836) クラスター設定同期のデバッグログに成功した設定変更の結果を含めるのをやめました。

  結果にはHTTP認証ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、ログの秘匿処理でカバーされない秘密情報が含まれていました。

- [#19160](https://github.com/emqx/emqx/pull/19160) コアノードがクラスターに参加または離脱した際に発生する可能性のあった`mria`アプリケーションクラッシュを修正しました。

  ```text
  Reason: {badarg,[{ets,select,[gproc,[{{{{n,l,{mria_rlog_replica,route_shard_m,'$1'}},n},'$2','_'},[],[{{'$1','$2'}}]}]],[{error_info,#{cause => id...
  ```

  修正では、クラスター参加変更時に再起動されるアプリケーションリストから`mria`の依存である`gproc`を除外しました。

#### MQTT over QUIC

- [#18293](https://github.com/emqx/emqx/pull/18293) QUICスタックをquicer-0.4.8（msquic 2.5.7）にアップグレードしました。CVE-2026-32179のセキュリティアップデートが含まれています。

#### アクセス制御

- [#18225](https://github.com/emqx/emqx/pull/18225) APIキーのブートストラップファイルエントリに含まれるスコープがロード時に破棄される場合の警告を改善しました。破棄理由ごとに破棄されたスコープ名をグループ化して表示します：不明なスコープ名、パブリッシャーロールで許可されていないスコープ、他のスコープと併用できない特権スコープ。以前はすべて不明なスコープ名として報告されていました。

- [#18391](https://github.com/emqx/emqx/pull/18391) 認証キャッシュキーの衝突を修正しました。異なる認証情報が同じバイト列に連結される場合、キャッシュエントリを共有し、あるクライアントが別のクライアントのキャッシュ済み認証結果を受け取る可能性がありました。

- [#18458](https://github.com/emqx/emqx/pull/18458) `oidcc`を`3.2.3`にアップグレードし、ダッシュボードSSO（OIDC）ログインタイムアウト（`INTERNAL_ERROR: exit,{timeout,{gen_server,call,[...]}}`）を修正しました。プロバイダー設定ワーカーがキャッシュ設定を更新中に発生していました。

- [#18576](https://github.com/emqx/emqx/pull/18576) OIDC SSO設定API（`GET /api/v5/sso/oidc`）は、クライアントJWKSが未設定の場合`client_jwks`をCLI出力と一致する`none`で返すようになりました。以前は何も設定されていなくても`******`でマスクされていました。設定済みのクライアントJWKSは引き続きマスクされます。

- [#18724](https://github.com/emqx/emqx/pull/18724) ダッシュボードSSO OIDCは、発行者のURLスキームとTLSオプションが矛盾する設定（TLS無効で`https`、TLS有効で`http`）を設定時に拒否するようになりました。以前は実行時に不明瞭なTLSエラーで繰り返し失敗するか、TLSオプションを無視していました。

- [#18737](https://github.com/emqx/emqx/pull/18737) 認証および認可リクエストテンプレートで`${peerport}`が空文字列になる問題を修正しました。

  また、`${peername}`をクライアント情報として追加しました。例：`192.168.0.1:51544`のようにクライアントのアドレスとポートをレンダリングします。

- [#18904](https://github.com/emqx/emqx/pull/18904) 有効なダッシュボードSSOバックエンドの作成または更新時に、リソースが開始タイムアウトまで`connecting`状態のままだと内部エラーで失敗する問題を修正しました。

  バックエンドはリソースIDで追跡され、開始タイムアウト後にクリーンアップされます。

- [#18964](https://github.com/emqx/emqx/pull/18964) SCRAM HTTP認証バックエンドがダッシュボードから送信されたOAuth2設定を拒否する問題を修正しました。OAuth2有効の`SCRAM` + `HTTP Server`認証器の作成が成功し、アクセストークンはユーザー検索リクエストの`Bearer`認可ヘッダーとして送信されます。

#### マルチテナンシー

- [#18222](https://github.com/emqx/emqx/pull/18222) ネームスペース管理者APIキーは、ネームスペースダッシュボードユーザーと同じデフォルトスコープリストを取得するようになりました。特に、`publish`スコープは含まれなくなりました。`publish`はグローバル専用APIであり、ネームスペースAPIキーでは使用できないため誤解を招いていました。`publish`を含む明示的なスコープリストで新規作成または既存APIキーのスコープ変更を行うと検証エラーになります。既存のAPIキーは影響を受けず、以前のスコープリストはそのまま機能します。

- [#18227](https://github.com/emqx/emqx/pull/18227) 削除された管理ネームスペースのクライアントが、非同期クライアントキック中に一時的にネームスペースレート制限なしでパブリッシュできる問題を修正しました。

- [#18339](https://github.com/emqx/emqx/pull/18339) データバックアップインポートの分離問題を修正しました。アップロードされたアーカイブが他のネームスペースのバックアップファイルを削除または書き込む可能性がありました。インポートは呼び出し元のネームスペースディレクトリ内で展開・クリーンアップされます。シンボリックリンクやハードリンクを含むバックアップアーカイブは拒否されます。

- [#18372](https://github.com/emqx/emqx/pull/18372) ネームスペースのバックアップファイル操作は常にそのネームスペースのバックアップディレクトリ内に限定されるようにしました。`.`、`..`、パス区切り文字を含む名前など、ディレクトリ名として使えないネームスペースはバックアップ操作不可です。

- [#18378](https://github.com/emqx/emqx/pull/18378) ネームスペースの管理証明書バンドル操作は常にそのネームスペースのディレクトリ内に限定されるようにしました。`.`、`..`、空文字などディレクトリ名として使えないネームスペースは証明書操作不可です。

- [#18392](https://github.com/emqx/emqx/pull/18392) 同名で異なるネームスペースにある集約アクション（S3、S3Tables、Azure Blob Storage、Snowflake）が同じ作業ディレクトリを共有していた問題を修正しました。

- [#18423](https://github.com/emqx/emqx/pull/18423) ネームスペース管理者によるデータバックアップインポートは、そのネームスペースの設定のみを適用するようになりました。認証、認可、ExHook、リスナーなどのクラスター全体設定はスキップされ、警告が出てグローバル設定に書き込まれません。

- [#18466](https://github.com/emqx/emqx/pull/18466) 特殊文字を含むネームスペースのバックアップファイル一覧表示を修正しました。

  以前は`*`、`?`、`{`、`}`、`[`、`]`などを含むネームスペースでバックアップファイルが存在しても空リストが返されていました。現在はネームスペース名をリテラルのディレクトリ名として扱います。

- [#18539](https://github.com/emqx/emqx/pull/18539) マルチテナンシークライアントリストが、セッション再接続時に以前のネームスペースと関連付けを続ける問題を修正しました。

  以前は、`clean_start=false`で既存セッションを再開しネームスペースが変わった場合、`GET /api/v5/mt/ns/{ns}/client_list`は古いネームスペースにクライアントをリストし、新しいネームスペースには含まれませんでした。現在はクライアントリストとネームスペースごとのクライアント数が常に接続時のネームスペースを反映し、耐久セッション再開後のクライアント消失も修正されます。

- [#18630](https://github.com/emqx/emqx/pull/18630) ネームスペース管理者APIキーは、ネームスペースロールが許可しないスコープ（例：`gateways`や`audit`）で作成・更新・ブートストラップできなくなりました。既存の該当スコープを持つAPIキーはローテーションまで動作し続けます。

- [#18774](https://github.com/emqx/emqx/pull/18774) クライアントがリソースのクリーンアップ中に削除されたマルチテナンシーネームスペースに接続できる問題を修正しました。

- [#18883](https://github.com/emqx/emqx/pull/18883) 監査ログをグローバルユーザーに制限しました。監査ログはすべてのネームスペースの操作を記録するため、グローバル管理者およびグローバルビューアのみが`GET /api/v5/audit`で閲覧可能です。ネームスペースに属するダッシュボードユーザーやAPIキーは閲覧できません。

- [#19099](https://github.com/emqx/emqx/pull/19099) ルールエンジンの一部SQL関数を改善し、各ルールが同じネームスペース内のルールによって書き込まれたデータのみアクセスできるようにしました。グローバルネームスペースのルールは引き続きグローバルデータ空間を共有します。

- [#19125](https://github.com/emqx/emqx/pull/19125) ネームスペースダッシュボードユーザーとAPIキーのデフォルトスコープの不整合を修正しました。

  - 明示的なスコープリストがないネームスペース管理者はグローバル管理者のスコープを取得していました。これは`"scopes": "unset"`で作成・更新された場合や、更新時にデフォルトスコープリストが変更されなかった場合に発生しました。現在はネームスペース管理者のデフォルトが適用されます。
  - スコープなしで作成されたネームスペースビューアはネームスペース管理者より多くのスコープ（`gateways`、`publish`、`audit`）を持っていました。現在、ネームスペースビューアと対応するAPIキーはログイン専用スコープを除きネームスペース管理者と同じ管理スコープを持ち、`gateways`、`publish`、`audit`、`mfa_management`は付与できません。
  - 起動時にEMQXは既存のネームスペースビューアの保存済みスコープリストから`gateways`、`publish`、`audit`、`mfa_management`を削除します。このビューアはゲートウェイエンドポイントの読み取り権限を失います。`publish`と`audit`エンドポイントは既にネームスペースユーザーに拒否されていました。既存APIキーの保存済みスコープリストは変更されません。

- [#19163](https://github.com/emqx/emqx/pull/19163) `emqx ctl conf load --namespace <ns> --merge`が、読み込んだ設定をネームスペースの保存済み設定にマージするよう修正しました。以前はグローバル設定にマージしていたため、ネームスペースマージでグローバル値がコピーされることがありました。

#### セキュリティ強化

- [#16389](https://github.com/emqx/emqx/pull/16389) OAuth2の`client_secret`が認証、認可、ゲートウェイ、HTTPコネクターの設定読み取りAPIで平文で返される問題を修正しました。APIレスポンスではマスクされ、マスクされた値を再送信しても保存済み秘密は変更されません。

- [#18177](https://github.com/emqx/emqx/pull/18177) クライアントが`allow_log_packet_data_from`で許可されていない場合に`frame_parse_error`ログでパケットデータの`received_prefix`が露出する問題を修正しました。

- [#18314](https://github.com/emqx/emqx/pull/18314) HTTP APIは、GCP Pub/Subパブリッシャー、GCP Pub/Subコンシューマー、BigQueryコネクターのJSONサービスアカウント認証設定読み取り時にサービスアカウントJSON値を秘匿するようになりました。

- [#18330](https://github.com/emqx/emqx/pull/18330) 読み取り専用RESTエンドポイントで秘密情報を平文で返さなくなりました：

  - `GET /listeners`および`GET /listeners/{id}`はリスナーの`ssl_options.password`を`******`で表示します。
  - `GET /exhooks`および`GET /exhooks/{name}`はgRPCクライアントの`ssl.password`を`******`で表示します。
  - `POST /license`の監査ログエントリはリクエストボディを`******`で記録し、`GET /audit`にライセンスキーが表示されません。

  リスナーやexhookサーバーの更新時に`******`プレースホルダーを含むボディを送信すると、保存済み秘密は変更されません。

- [#18344](https://github.com/emqx/emqx/pull/18344) HOCONを0.46.3にアップグレードしました。このリリースでは配列型設定フィールド内の機密値を`******`で表示し、設定検証エラーログに機密値を出力しなくなりました。

- [#18580](https://github.com/emqx/emqx/pull/18580) `bin/node_dump`スクリプトで生成される`conf.hocon`ファイルの機密設定値を秘匿しました。

  設定スキーマで機密とマークされた値（例：`dashboard.default_password`、`license.key`）は`******`として書き込まれます。修正前は固定のキー名リストのみ秘匿されており、これらは平文で書き込まれていました。

- [#18708](https://github.com/emqx/emqx/pull/18708) デバッグモード有効時にErlangクッキーとライセンスキーがシェルトレース出力に表示されるのを防止しました。

  `bin/emqx`コマンドを`DEBUG=1`または`DEBUG=2`で実行しても、Erlangクッキーやライセンスキーはシェルトレースに表示されません。

- [#18853](https://github.com/emqx/emqx/pull/18853) 監査ログ有効時にSSO MFAセットアップおよび検証の認証情報が秘匿されずに保存される問題を修正しました。

  SSO MFAリクエストボディは`username`と`backend`のみ監査記録に残し、一時トークン、TOTPコード、不明な認証情報フィールドは監査ファイルや監査データベースに書き込む前に秘匿されます。

- [#18859](https://github.com/emqx/emqx/pull/18859) 設定更新時に機密HTTPヘッダー名の大文字・小文字のみ変更すると保存済み値が削除される問題を修正しました。

- [#19036](https://github.com/emqx/emqx/pull/19036) ゲートウェイログの認証情報漏洩を修正しました。ゲートウェイ接続が起動中に終了した場合（例：DTLSハンドシェイク失敗後）、スーパーバイザーのオフェンダーレポートに`clientinfo_override.password`やゲートウェイ認証設定が含まれていました。これらはログに記録されなくなりました。

- [#19037](https://github.com/emqx/emqx/pull/19037) ゲートウェイのデバッグログに生のデータグラムを含めなくなりました。`received_data`、`received_udp_proxy_data`、`send_data`イベントはバイトサイズのみログに記録します。パケットは資格情報を含む可能性があるためです。解析済みパケットはプロトコルレベルの秘匿処理を施した上でログに記録されます。

  CoAPゲートウェイはさらに、`POST /mqtt/connection`で発行されるセッショントークンと短縮クエリアリアス（`t`、`p`）で送信される認証情報を、解析済みパケットログおよび拒否リクエストログの両方で秘匿します。

- [#19098](https://github.com/emqx/emqx/pull/19098) `GET /api/v5/schema_registry`、`GET /api/v5/schema_registry/:name`、`GET /api/v5/opentelemetry`の設定レスポンスを強化し、認証情報を含む値をマスクしました。対応する作成・更新エンドポイントはマスク値を受け入れ、保存済み値を上書きしません。

- [#19115](https://github.com/emqx/emqx/pull/19115) プラグイン設定読み取りエンドポイント（`GET /api/v5/plugins/:name/config`および`GET /api/v5/plugins/:name/config/download`）をグローバル管理者に制限しました。

- [#19142](https://github.com/emqx/emqx/pull/19142) ゲートウェイのルックアップCLIコマンドが認証情報や`clientinfo_override.password`を露出する問題を修正しました。機密ゲートウェイ設定値はコマンド出力から秘匿されます。

- [#19175](https://github.com/emqx/emqx/pull/19175) 安全でないRPC認証フォールバックを削除しました。

  クラスターのノードは常にチャレンジレスポンスハンドシェイクでバックプレーン（RPC）接続を認証します。ハンドシェイク失敗時にErlangクッキーを送信する旧フォールバックは削除されました。

  `rpc.insecure_fallback`設定キーは無効化されました。EMQX 5.3.0未満のクラスタリング用でした。設定ファイルに残っていても無視されます。

- [#19195](https://github.com/emqx/emqx/pull/19195) プラグインパッケージ名の検証を強化しました。

#### ゲートウェイ

- [#18504](https://github.com/emqx/emqx/pull/18504) エスケープされたヘッダー文字とCRLF行末のSTOMPフレーム解析を修正しました。

  STOMPゲートウェイはSTOMP 1.2で要求されるヘッダー名・値のエスケープシーケンス`\c`、`\r`、`\n`、`\\`をデコードします。CONNECTおよびCONNECTEDフレームはSTOMP 1.0との互換性のためエスケープ対象外で、コロンやバックスラッシュを含むパスワードも変更されません。その他のフレームでは未定義のエスケープシーケンスはフレームエラーで拒否されます。

  ゲートウェイはフレームおよびハートビートでCRLF（`\r\n`）行末も受け入れます。修正前はCRLF行末を使うクライアントは接続できませんでした。

- [#18776](https://github.com/emqx/emqx/pull/18776) MQTT-SNは、スリープ中のクライアントがスリープ時間を超過した場合に設定されたWillメッセージをパブリッシュし、クライアントが正常切断した場合はWillメッセージをパブリッシュしなくなりました。

- [#18842](https://github.com/emqx/emqx/pull/18842) ゲートウェイ接続は認証バックエンドから返される`clientid_override`値を無視するようになりました。ゲートウェイプロトコルはこれをサポートしていないためです。発生時に警告ログを出力します。

  ゲートウェイ接続のマウントポイントテンプレートは、認証結果がマージされた後の共有ゲートウェイ認証フローで評価されます。

- [#18855](https://github.com/emqx/emqx/pull/18855) 検証済みクライアント証明書で認証されたDTLSクライアントのMQTT-SNセッションウェイクアップ認可を修正しました。証明書に紐づくセッションは、同一のピア証明書を提示した場合のみ新しい関連付けから再開できます。証明書なし、異なる証明書、再発行証明書でのウェイクアップは拒否されます。

  プレーンテキストUDPおよび証明書なしDTLSクライアントは従来のClientIdのみのPINGREQウェイクアップ動作を維持します。

- [#19027](https://github.com/emqx/emqx/pull/19027) GB/T 32960ゲートウェイで、ログイン時に認証されたVINと異なるヘッダーVINのフレームを拒否し、既に確立された接続での車両ログインを拒否するようにしました。以前は、ある車両として認証された接続が別の車両のテレメトリをパブリッシュでき、VINを切り替えても前の車両のセッション状態を保持できました。

#### プラグイン

- [#18304](https://github.com/emqx/emqx/pull/18304) UNS Governanceプラグインは、管理対象トピックへのすべてのパブリッシュでメッセージペイロードの検証を行うようになりました。以前は認可キャッシュがウォーム状態の間、同じトピックへの繰り返しパブリッシュで検証がスキップされることがありました。

- [#18333](https://github.com/emqx/emqx/pull/18333) ノード再起動後に`emqx_plugins`をアプリケーション依存リストに宣言するプラグインの起動を修正しました。

  プラグインはプラグインサブシステムの起動中に開始されます。`emqx_plugins`を依存に宣言するとプラグイン自身の起動がプラグインサブシステムの起動待ちとなり、タイムアウトしてプラグインは有効だが実行されない状態になります。EMQXはこの依存宣言を無視し、プラグイン作者に削除を促す警告をログに出します。

  タイムアウトでプラグイン起動に失敗した場合、エラーログにその時点で起動していなかった宣言済み依存アプリケーションが一覧表示されます。

- [#18337](https://github.com/emqx/emqx/pull/18337) すべてのEMQXアプリケーションが起動した後にプラグインを開始するようにしました。プラグインは`applications`リストに任意のEMQXアプリケーションを宣言可能です。以前は起動シーケンス後半で起動するアプリケーション（例：`emqx_management`）を宣言するとノード再起動後にプラグイン起動が失敗していました。

- [#18468](https://github.com/emqx/emqx/pull/18468) ホットアップグレード（relup）プラグインは、ターゲットバージョン文字列の検証とアップグレードパス互換性のチェックを、ファイル修正前に行うようになりました。互換性がないか不正なアップグレードパッケージはインストール済みリリースを削除・上書きせずに拒否されます。

- [#18540](https://github.com/emqx/emqx/pull/18540) `emqx_relup`プラグインパッケージにデフォルト設定ファイル（`priv/config.hocon`）を同梱しました。プラグインインストール時の`failed_to_copy_plugin_default_hocon_config`警告が繰り返し出なくなりました。

- [#18891](https://github.com/emqx/emqx/pull/18891) EMQX 6.xでSync Requestプラグインのインストール・起動時に`missing_i18n_ref`エラーで失敗する問題を修正しました。プラグインは正常に起動し、APIエンドポイントが利用可能になります。

- [#18957](https://github.com/emqx/emqx/pull/18957) ダッシュボードからのプラグインパッケージアップロードで、パッケージtarballがプラグインインストールディレクトリに存在するが展開されていない場合に`ALREADY_INSTALLED`を返してインストールを拒否するバグを修正しました。アップロードはまずインストール許可リストを通過し、許可されない場合は`403 FORBIDDEN`と`emqx ctl plugins allow`指示を返します。中断または失敗したインストールの残骸（読み取り可能な`release.json`がないディレクトリや展開されていない宣言済みアプリケーションのマニフェスト）はインストール済みと誤認されず削除され、アップロードパッケージはクリーンなディレクトリに展開されます。アプリケーションがまだロードされているインストールは削除されず、`plugin_is_in_use`で拒否されプラグインを停止する必要があります。拒否または失敗したアップロードは置換対象のパッケージファイルを削除しなくなり、拒否されたアップロード後もローカルのインストール済みパッケージが残り修復に使えます。置換対象のパッケージファイルが読み取れない場合はアップロードを拒否し、プラグインが完全にインストール済みのノードはファイルを保持します。

#### オブザーバビリティ

- [#18183](https://github.com/emqx/emqx/pull/18183) マルチテナンシー機能が有効でない場合にPrometheusメトリクス収集が繰り返し失敗（スクレイプごとにエラーをログ）する問題を修正しました。ネームスペースのセッション、認証、認可メトリクスは対応機能が無効時に単純に省略されます。

- [#18292](https://github.com/emqx/emqx/pull/18292) `/prometheus/namespaced_stats`エンドポイントが存在しないネームスペースのメトリクスをゼロ値で返す問題を修正しました。要求されたネームスペースが不明な場合は出力から省略され、すべてのネームスペースのメトリクス収集と一貫性が保たれます。

- [#18521](https://github.com/emqx/emqx/pull/18521) 強制シャットダウン制限（`force_shutdown.max_mailbox_size`または`force_shutdown.max_heap_size`）を超えた接続のシャットダウンレポートにクライアント識別情報を追加しました。

  シャットダウン理由に`label`フィールドを含め、確立済み接続はクライアントID、CONNECT完了前の接続はリスナー名とピアアドレスを保持します。以前は制限値と測定値のみで、どのクライアントがシャットダウンされたか分かりませんでした。

- [#18677](https://github.com/emqx/emqx/pull/18677) データバックアップリクエストの監査記録に対象ネームスペースを識別情報として含めるようにしました。以前は異なるネームスペースのエクスポート、インポート、アップロード、削除が同一の監査記録に見え、どのネームスペースのバックアップか判別できませんでした。監査ログはリクエストに含まれるクエリパラメーターも記録します。

- [#18684](https://github.com/emqx/emqx/pull/18684) OpenTelemetryトレーシング有効時に、MQTT 5クライアントのCONNECTパケットのWill PropertiesフィールドにUser Propertyが含まれると接続時にクラッシュする問題を修正しました。

- [#18686](https://github.com/emqx/emqx/pull/18686) 認可、認証、コネクター、ブリッジ、ルールエンジン、トレースリクエストの監査記録に対象ネームスペースを識別情報として含めるようにしました。以前はネームスペース間で同一に見え、どのネームスペースのリソースか判別できませんでした。監査ログはリクエストのクエリパラメーターも記録します。

- [#18697](https://github.com/emqx/emqx/pull/18697) SSO認証ユーザーによる監査ログクエリでエラーが返される問題を修正しました。

- [#18879](https://github.com/emqx/emqx/pull/18879) ロールベースアクセス制御で拒否されたリクエストの監査記録に、認証済みダッシュボードユーザーまたはAPIキーとリクエストのパスパラメーターを含めるようにしました。

  変更前は認証は通るがアクセス制御で拒否されたリクエストは`source`が空で`http_request.bindings`がなく、`GET /api/v5/audit`で誰が何を対象にしたか表示できませんでした。未認証リクエストの記録は変更ありません。

- [#19148](https://github.com/emqx/emqx/pull/19148) `license_expiry`アラームに、ライセンスがまもなく期限切れか既に期限切れかを示すメッセージと期限日を含めるようにしました。以前はアラーム名のみで、30日前警告でも期限切れと誤解されていました。アラーム詳細に`days_left`フィールドを追加し、アラームがアクティブな間は詳細とメッセージを最新に保ちます。

#### REST API

- [#18287](https://github.com/emqx/emqx/pull/18287) クラスターノードが到達不能またはリクエスト処理中に失敗した場合のREST APIの耐障害性を改善しました。以前はRPCが完了しないと不透明な500エラーを返すか、一部の作業が失敗しても成功を返すことがありました。現在は説明的なエラー応答を返し、クラスター全体の読み取りは到達可能なノードの結果にグレースフルに劣化します。

  影響を受ける領域は、プラグイン一覧・詳細、クライアント一覧（v2）、トレースログのストリーミング・ダウンロード、特定ノードからのHOCON設定読み取り、特定ノードの遅延メッセージ削除、トピックメトリクスリセット、データバックアップインポート、ノード単位のアクション/ソース操作、ルール一覧、ファイル転送ダウンロード、メッセージキュー削除などです。保持メッセージの再インデックスやセッションテイクオーバーも到達不能ノードを許容するようになりました。

- [#18383](https://github.com/emqx/emqx/pull/18383) `PUT /configs`で無効なUnicodeエスケープシーケンスを含む設定を送信すると内部エラーになる問題を修正しました。現在は無効なエスケープを特定した検証エラーを返します。

- [#18509](https://github.com/emqx/emqx/pull/18509) `GET /clients/{clientid}/mqueue_messages`および`GET /clients/{clientid}/inflight_messages`のメッセージページングを修正しました。

これらのAPIは、`max_payload_bytes`パラメータ（デフォルト1MB）によって1ページあたりのレスポンスのペイロードサイズを制限しています。この制限によりページが途中で切られた場合、返される`meta.position`は除外されたメッセージの先を指していたため、その位置から次のページを要求すると除外されたメッセージがスキップされてしまいました。これにより、例えば`mqueue_len`のカウントがAPIが返すメッセージ数より多いといった、メッセージが失われたように見える現象が発生していました。現在は`meta.position`が最後に返されたメッセージを指し、次のページは除外された最初のメッセージから続きます。

- [#18544](https://github.com/emqx/emqx/pull/18544) メモリセッションを使用するすべてのクライアントが返された後にカーソルを返していた`GET /clients_v2`の問題を修正しました。そのカーソルを追うと空のページが返されていました。結果がもうない場合、APIはカーソルを返さなくなりました。

- [#18558](https://github.com/emqx/emqx/pull/18558) `GET /clients_v2`が`fields`クエリパラメータを無視していた問題を修正しました。

- [#18600](https://github.com/emqx/emqx/pull/18600) 永続セッションが有効な場合のクライアントリストAPIのフィルタリングを修正しました。

  `GET /api/v5/clients`は切断された永続セッションをすべて結果に追加しており、`conn_state`、`username`、`clientid`などのクエリ文字列フィルタを無視していました。例えば`conn_state=connected`でも切断された永続セッションが返されていました。現在は切断された永続セッションにもフィルタが適用されます。

  フィルタが適用されて切断された永続セッションが存在する場合、レスポンスは誤った数を報告する代わりに`meta.count`フィールドを省略します。`conn_state=connected`でフィルタリングしたクエリは正確な`meta.count`を保持します。

- [#18619](https://github.com/emqx/emqx/pull/18619) ターゲットノードがAPIの生存確認と情報取得のRPCの間に到達不能になった場合（例えばノードが同時にクラスターから離脱した場合）、`GET /nodes/{node}`が400 Bad Requestではなく500 Internal Server Errorを返していた問題を修正しました。

- [#18681](https://github.com/emqx/emqx/pull/18681) REST APIの認証エラーメッセージを対象エンドポイントの受け入れに合わせて修正しました。APIキーを拒否するエンドポイント（例：`POST /api/v5/logout`）でベアラートークンが拒否されたり認可ヘッダーが欠落している場合にAPIキーの使用を示唆しなくなりました。また、メッセージに`api_key.bootstrap_file`設定キーの名前も含まれなくなりました。

- [#18817](https://github.com/emqx/emqx/pull/18817) リクエストボディに`enable`フィールドが欠落している場合に`PUT /api/v5/telemetry/status`がErlangスタックトレース付きで`500 INTERNAL_ERROR`を返していた問題を修正しました。

  現在は`400 BAD_REQUEST`とバリデーションメッセージを返します。APIドキュメントでは`enable`を必須としてマークし、デフォルト値は表示しません。これはエンドポイントがこれまでデフォルトを適用していなかったためです。

- [#18860](https://github.com/emqx/emqx/pull/18860) クライアントメッセージのページネーションで最終ページに継続位置を返していた問題を修正しました。

  `GET /clients/{clientid}/mqueue_messages`と`GET /clients/{clientid}/inflight_messages`は、メッセージがもうない場合に`meta.position`を`end_of_data`として返します。APIクライアントは追加の空ページを要求せずに停止できます。

- [#18963](https://github.com/emqx/emqx/pull/18963) リクエストボディからオプションの`desc`または`enable`フィールドが欠落している場合に`POST /api/v5/api_key`がHTTP 500を返していた問題を修正しました。キーは空のメモとデフォルトで有効な状態で作成されます。APIキーのスキーマに含まれないリクエストボディフィールド（例：`description`ではなく`desc`）は引き続きバリデーションで無視されます。

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name`を強化し、リクエストボディに存在するフィールドのみを更新するようにしました。以前は部分更新で言及されていないフィールドも上書きされることがあり、管理者がすべてのフィールドを注意深く確認していないとAPIキーの権限を意図せず変更する恐れがありました。このエンドポイントの呼び出しにはすでに管理者権限が必要です。

- [#19116](https://github.com/emqx/emqx/pull/19116) REST APIリクエストにPEMファイルが期待される場所にDER証明書などの非テキストバイトが含まれている場合のエラーを改善しました。レスポンスは理由と値のサイズを報告し、入力全体をバイト値のリストとして引用したり、バイナリ値がバイナリでないと誤って報告したりしません。

  フリーフォームの設定値は無効な入力の代わりに変換エラーを保持しなくなりました。

#### ファイル転送

- [#18315](https://github.com/emqx/emqx/pull/18315) MQTTファイル転送のファイル一覧およびダウンロードRESTエンドポイントは、グローバル（ネームスペースなし）ダッシュボードユーザーとAPIキーのみが利用可能になりました。ネームスペース付きユーザーとAPIキーは、自分のネームスペース外でクライアントがアップロードしたファイルを読み取れなくなりました。

#### デプロイメント

- [#18523](https://github.com/emqx/emqx/pull/18523) ノードシャットダウン時にアプリケーションを停止する前にMQTTリスナーを停止するようにしました。

  以前は、パブリッシュパスの背後にあるアプリケーションが停止している間もリスナーはクライアントトラフィックを受け入れて処理していました。そのため、パブリッシュするクライアントがルールエンジンなどからの`hook_callback_exception`エラーのバーストを引き起こし、数秒後にリスナーが停止するまで続いていました。現在はリスナーが先に停止するため、アプリケーション停止中にクライアントトラフィックは処理されません。

  また、シャットダウン開始時点で`GET /status`がノードを稼働していないと報告するため、ロードバランサーは新規接続のルーティングを停止します。

- [#18590](https://github.com/emqx/emqx/pull/18590) ノードが稼働していない場合の`emqx stop`の出力を修正しました。

  コマンドは以前、`Node <name> not responding to pings.`を2回報告し、その後`Graceful shutdown failed PID=[]`で失敗していました。現在は到達不能なノードを1回だけ報告し、見つからないノードに対してシャットダウン失敗を表示しません。終了コードは変更ありません。

- [#18886](https://github.com/emqx/emqx/pull/18886) 無効なバックアップ同期間隔およびタイムアウト値を拒否し、成功したHTTP同期での誤検知されたTLS証明書パスエラーを抑制するようにしました。

#### パッケージング

- [#19049](https://github.com/emqx/emqx/pull/19049) リリースダウンロードディレクトリに各プラットフォーム向けのオフラインDockerイメージtarballを公開しました。ファイル名は`emqx-enterprise-<version>-docker-amd64.tar.gz`および`emqx-enterprise-<version>-docker-arm64.tar.gz`です。

  Snowflake ODBC Dockerイメージ（`-sf`サフィックス付きタグ）の公開を停止しました。既存のDocker Hub上の`-sf`タグは利用可能ですが、新しいリリースには含まれません。

#### その他

- [#18444](https://github.com/emqx/emqx/pull/18444) 設定ファイルでバイトサイズ単位の`b`と`B`が引用符で囲まれている必要があった問題を修正しました。

  `max_packet_size = 1MB`は受け入れられていましたが、`max_packet_size = 1B`は解析に失敗し`"1B"`と記述する必要がありました。現在はすべてのバイトサイズ単位が引用符なしで受け入れられます。

- [#18464](https://github.com/emqx/emqx/pull/18464) 設定更新中にExHookサーバーが非正常状態になった際にExHookマネージャーがまれにクラッシュする問題を修正しました。マネージャーは設定されたサーバー順序を保持し、サーバーが再接続する間も設定変更の提供を継続します。

- [#18824](https://github.com/emqx/emqx/pull/18824) `emqx ctl listeners`出力のフィールド名の誤字を修正しました。

  コマンドはリスナーの有効フラグを`enbale`と表示していました。現在は`enable`と表示します。この出力を解析するスクリプトは修正が必要です。

- [#18862](https://github.com/emqx/emqx/pull/18862) `emqx_router_tool:scan_missing_routes/1`および`emqx_router_tool:reconcile_missing_routes/1`に渡されるオプションの検証を追加しました。

  無効な`chunk`や`sleep_ms`値は黙って受け入れられスキャンのスロットリングが無効になっていました。現在は不正なオプション名を含めてエラーを発生させ、問題のあるオプション名を明示します。

- [#19120](https://github.com/emqx/emqx/pull/19120) `emqx ctl conf load --merge`および`PUT /api/v5/configs?mode=merge`が省略されたフィールドをデフォルトにリセットしなくなりました。以前は設定構造の1つのフィールドを読み込むと他のすべてのフィールドがリセットされていました。例えば`listeners.tcp.default.tcp_options.active_n`だけを読み込むと`parse_unit`、`bind`、`acceptors`、`max_connections`がリセットされ、`mqtt.max_packet_size`だけを読み込むと`mqtt.idle_timeout`や`mqtt.max_inflight`がリセットされていました。マージモードは省略されたフィールドの保存値を保持します。マージモードでは、すでに保存されている必須フィールド（コネクターの`bootstrap_hosts`やスキーマレジストリの`type`など）を繰り返す必要がなくなりました。ロードファイルに`authorization.sources`が含まれていない場合も保存済みの認可ソースを保持します。リプレイスモードは変更ありません。

- [#19166](https://github.com/emqx/emqx/pull/19166) `emqx ctl clients stats`コマンドが実行中にクライアントが接続または切断されるとエラーで停止し、部分的なCSVファイルを残す問題を修正しました。

## 6.1.4

*リリース日: 2026-08-03*

EMQX 6.1.4にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 機能強化

#### マルチテナンシー

- [#17732](https://github.com/emqx/emqx/pull/17732) APIキー作成および更新エンドポイントに`namespace`フィールドを追加しました。オペレーターはもはや`role`文字列にネームスペースをエンコードする必要がありません。`ns:<namespace>::<role>`形式は引き続きサポートされます。両方が指定された場合はネームスペースの値が一致している必要があります。
- [#17855](https://github.com/emqx/emqx/pull/17855) ネームスペーススコープ付きのEMQXダッシュボード管理者が自分のネームスペース内でAPIキーの作成、一覧表示、読み取り、更新、削除を行えるようになりました。グローバルAPIキーや他のネームスペースのキーは作成できません。自分のネームスペース外のAPIキーは見えません。

#### アクセス制御

- [#17813](https://github.com/emqx/emqx/pull/17813) ダッシュボードユーザーおよびAPIキーエンドポイントに、管理者相当のスコープ（EMQXのバリデーションメッセージで`privilege scopes`と呼ばれる）である`system`、`user_management`、`api_key_management`、`sso_management`と他のスコープを組み合わせたスコープリストを拒否するバリデーションを追加しました。これらのスコープは管理者相当の権限を付与するため、他のスコープを追加してもアカウントの権限は制限されません。必要な権限に応じて管理者相当のスコープのみか、その他のスコープのみを使用してください。

  既存のレコードは混合スコープでも引き続き動作します。更新時に明示的なスコープリストが送信された場合は、管理者相当のスコープのみかその他のスコープのみを含む必要があります。ネームスペーススコープ付きダッシュボード管理者はこの相互排除ルールの対象外で、ネームスペースRBACに従います。

#### データ統合

- [#17933](https://github.com/emqx/emqx/pull/17933) RabbitMQコネクターで複数ノードの`servers`リスト（例：`rmq1:5672,rmq2:5672`）をサポートしました。コネクターは接続時のフェイルオーバーとコネクションプールの開始オフセットのローテーションを提供します。`servers`が設定されていない場合は`server`と`port`設定が引き続きサポートされます。

- [#17944](https://github.com/emqx/emqx/pull/17944) HTTPコネクターおよびHTTPベースの認証・認可にOAuth2クライアントクレデンシャル認証を追加しました。有効にすると、EMQXは設定されたトークンエンドポイントからアクセストークンを取得・更新し、ベアラー認可ヘッダーとして送信します。

  トークンを取得できない場合、コネクターのヘルスチェックは`disconnected`を報告します。OAuth2を有効にしつつ`Authorization`ヘッダーを提供する設定は拒否されます。

  EMQXはクライアントIDとクライアントシークレットをトークンリクエストボディのフォームフィールドとして送信します。HTTP Basicの`Authorization`ヘッダーでの送信はサポートしません。

- [#18014](https://github.com/emqx/emqx/pull/18014) Datalayers Arrow Flightコネクターに自動プリペアドステートメント再構築を追加しました。サーバーが再起動などでプリペアドステートメントを失った場合、クライアントは自動的にステートメントを再作成して書き込み操作を再試行し、書き込み失敗を回避します。

- [#18042](https://github.com/emqx/emqx/pull/18042) DynamoDBコネクターにAWS IAMロールクレデンシャルサポートを追加しました。

  アクセスキーIDとシークレットアクセスキーの両方が省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的なクレデンシャルを取得し、有効期限前に更新します。

- [#18081](https://github.com/emqx/emqx/pull/18081) Snowflakeストリーミングアクションのレジリエンスを改善しました。チャネルの内部状態が同期外になった場合でも、エラーを回復可能とみなし失敗した行を再試行し、手動介入なしでチャネルを再オープンしようとします。

- [#18085](https://github.com/emqx/emqx/pull/18085) Kafka、Confluent、Azure Event Hubsプロデューサーに以下の設定オプションを追加しました：

  - `max_batch_age`（アクション）：メッセージがプロデューサーバッファに留まる最大時間。超過したメッセージは破棄され、`dropped`および`dropped.expired`メトリクスが増加します。期限切れメッセージは`failed`や`success`にはカウントされません。デフォルトは`infinity`（バッファ内でメッセージは期限切れになりません）。
  - `max_retries`（アクション）：メッセージバッチのKafka再試行許容回数。設定回数を超えるとバッチは破棄され、影響を受けたメッセージは`failed`にカウントされます。再試行カウンターはKafkaがエラーコードを返した場合のみ増加し、接続喪失後の再送は増加しません。デフォルトは`infinity`（無制限再試行）。
  - `reconnect_delay`（アクション）：接続喪失後の再接続遅延。デフォルトは以前ハードコードされていた`2s`。
  - `request_timeout`（コネクター）：Kafka応答待機時間。タイムアウトすると接続が古くなったとみなし再確立します。デフォルトは`30s`。

  Kafkaクライアントライブラリを`wolff` 4.2.1にアップグレードし、メモリモードバッファの`max_linger_time`サポートを復活させました。小さいバッチは`max_linger_time`まで追加メッセージを待ち、プロデュースリクエストの頻度を減らします。満杯のバッチは遅延なく送信されます。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリでJSON Schemaドラフト2019-09および2020-12をサポートしました。

- [#18137](https://github.com/emqx/emqx/pull/18137) GCP Pub/Subプロデューサーおよびコンシューマーがトピック設定に完全修飾トピックパス（`projects/<project-id>/topics/<topic-name>`）を受け入れるようになりました。これにより、サービスアカウントのプロジェクトとは異なるGCPプロジェクトのトピックにパブリッシュまたはサブスクライブできます。トピック名のみの場合は従来通りサービスアカウントのプロジェクトに解決されます。コンシューマーはサブスクリプションをサービスアカウントのプロジェクトに作成し、トピック参照のみ別プロジェクトを指すことが可能です。

#### プラグイン

- [#18012](https://github.com/emqx/emqx/pull/18012) EMQX REST APIを介した同期MQTTリクエスト/レスポンスフロー用の`emqx_sync_request`プラグインを追加しました。ノードローカルCLI診断でリクエストカウンターおよび現在の保留状態を確認できます。

#### パッケージング

- [#18037](https://github.com/emqx/emqx/pull/18037) Red Hat Enterprise Linux 10、Rocky Linux 10、および互換ディストリビューション向けのEnterprise Linux 10（EL10）パッケージを追加しました。
- [#18127](https://github.com/emqx/emqx/pull/18127) macOS 26（Tahoe）向けパッケージのリリースを開始しました。

### バグ修正

#### コアMQTT機能

- [#17895](https://github.com/emqx/emqx/pull/17895) TLSリスナーを管理証明書バンドルからファイルベース証明書に切り替える際、参照していたバンドルがすでに削除されていても成功するようにしました。

- [#17911](https://github.com/emqx/emqx/pull/17911) Erlang/OTPの`ssl`アプリケーションがサポートする場合、DTLSリスナーで`ECDHE-PSK-CHACHA20-POLY1305`暗号スイートの検証をサポートしました。

- [#18062](https://github.com/emqx/emqx/pull/18062) TLS/WSSリスナーを管理証明書バンドルからファイルベース証明書に切り替える際、Dashboardが送信する`managed_certs`を`null`にクリアするリクエストでも成功するようにしました。バンドルが削除済みでも動作します。

- [#18102](https://github.com/emqx/emqx/pull/18102) EMQX 6.1.2および6.2.0で導入された問題を修正しました。配信レート制限が設定されている場合にMQTTクライアントがQoS 1およびQoS 2メッセージを順不同で受信することがありました。EMQXはレート制限されたメッセージが送信可能になるまで後続メッセージをキューに保持します。

- [#18108](https://github.com/emqx/emqx/pull/18108) まだ参照されている管理証明書バンドル（またはその単一ファイル）を削除しようとすると、参照している設定を明示的に列挙するエラーで常に失敗するようにしました。`force_delete`クエリパラメータはこのチェックをバイパスしなくなり、APIスキーマから削除されました。

  さらに、リスナーがディスク上に存在しない証明書バンドルを参照している場合でも、Prometheus統計エンドポイントが完全に失敗しなくなりました。影響を受けるリスナーは証明書有効期限メトリクスから除外され、警告がログに記録されます。

- [#18111](https://github.com/emqx/emqx/pull/18111) `mqtt.strict_mode`のバリデーションをMQTT v3.1のCONNECTパケットにも拡張しました。EMQXはユーザー名フラグなしでパスワードフラグが設定されたパケットを拒否します。これはMQTT v3.1.1の動作と一致します。MQTT v3.1仕様ではユーザー名なしのパスワードは許可されていません。

  接続ログの可読性を改善しました。CONNECTパケットのトレースはパスワードがない場合を`Password=undefined`で区別します。ログは`peername`フィールドを`10.0.0.1:54123`のようなプレーン文字列として表示します。

#### ルールエンジン

- [#17957](https://github.com/emqx/emqx/pull/17957) `rule_engine.limit_selects_in_namespace = true`の場合に複数のルールイベント（例：`$events/client/connack`）がグローバルネームスペースでルールをトリガーしなかった問題を修正しました。
- [#18049](https://github.com/emqx/emqx/pull/18049) `rule_engine.limit_selects_in_namespace = true`が設定されていると、アラームの有効化・無効化イベントでトリガーされるグローバルルールが発火しなかった問題を修正しました。

#### データ統合

- [#17859](https://github.com/emqx/emqx/pull/17859) MQTTコネクターがIPv6ブローカーに接続できるように修正しました。

  以前はIPv6リテラル（例：`[::1]:1883`）が保存時に`bad_host_port`バリデーションエラーで拒否され、IPv6のみのホスト名はIPv4にフォールバックして接続失敗していました。

  サーバーアドレスパーサーは括弧付きIPv6リテラル（例：`[::1]`、`[::1]:1883`、`mqtt://[::1]:1883`）を受け入れ、MQTTコネクターは接続時にIPv6プロービングを有効にしてIPv6専用ブローカーに接続可能にしました。

  MQTTコネクターおよびクラスターリンクの`server`アドレスは公式のMQTT URIスキーム`mqtt`（プレーンTCP）と`mqtts`（TLS）を受け入れます（例：`mqtt://broker:1883`、`mqtts://broker:8883`）。スキームなしの`host:port`も引き続き受け入れます。その他のスキームは`unsupported_scheme`バリデーションエラーで拒否されます。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクターの更新後にアクションバッファワーカーがブロックされ、メッセージが次のリトライ間隔までキューに残る問題を修正しました。

- [#17955](https://github.com/emqx/emqx/pull/17955) GreptimeDBの非同期バッチが低書き込みレート時のヘルスチェック後にフラッシュされないことがある問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) KafkaまたはPulsarコネクターがヘルスチェックタイムアウト後に`disconnected`に遷移し、内部キューが再作成されることがある問題を修正しました。KafkaおよびPulsarコネクターはタイムアウト後に`connecting`に遷移します。

- [#17970](https://github.com/emqx/emqx/pull/17970) SSRF保護が有効な場合に、ポリシーでブロックされたアドレスを持つ既存のコネクターが原因でコネクター管理が妨げられる問題を修正しました。

  以前はSSRF保護を有効化または拒否リストを拡張した後に、関連しないコネクター操作が内部エラーで失敗し、影響を受けたコネクターを削除してもアクションやルールが削除済みのまま残ることがありました。

  SSRF保護はHTTPおよびMQTTコネクターに適用され、作成・更新時にブロックされたアドレスは拒否されます。コネクターの有効化・無効化・削除はブロックされず、他のコネクタータイプはポリシーの対象外です。

- [#17973](https://github.com/emqx/emqx/pull/17973) Kafkaプロデューサーアクションのリトライメトリクスを修正しました。アクションの`retried`、`retried.success`、`retried.failed`カウンターは、ブローカー再接続後に内部バッファが再送したメッセージを反映し、オペレーターが再試行メッセージの最終結果を把握できます。以前はこれらのカウンターは内部再試行回数に関わらず常に`0`でした。`success`および`failed`カウンターは影響を受けず二重計上されません。

- [#17982](https://github.com/emqx/emqx/pull/17982) GCP Pub/SubコンシューマーをHTTP/2対応にし、タイムアウト時にアクティブなプルリクエストをキャンセルするようにしました。HTTP/2ストリームのキャンセルはGCPサーバーにリクエスト終了を明確に伝え、メッセージが次のプルリクエストにリースされる可能性を高め、テールレイテンシを削減します。

- [#18055](https://github.com/emqx/emqx/pull/18055) Snowflakeストリーミングアクションが異なるクラスターのノードで以下のエラーで失敗する問題を修正しました：

  ```text
  {unrecoverable_error,#{body => <<"{\"code\":\"STALE_CONTINUATION_TOKEN_SEQUENCER\",\"message\":\"Channel sequencer in the continuation token is stale. Please reopen the channel\"}">>,...
  ```

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリのドラフト-06 JSON Schemaで`examples`注釈を使用すると有効なデータが無効と判定される問題を修正しました。

#### クラスタリング

- [#17995](https://github.com/emqx/emqx/pull/17995) 永続化された`mqtt.max_packet_size`がローカル設定と異なるクラスターにノードが参加する際にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナー更新の副作用をスキップし、EMQXアプリケーション起動時に同期済み設定からリスナーを作成します。

- [#17999](https://github.com/emqx/emqx/pull/17999) コミュニティ（シングルノード）ライセンスを使用するノードがクラスタリング対応ライセンスを持つクラスターに参加する際に起動クラッシュループする問題を修正しました。

  以前は参加前にピアのライセンスが同期されていないと`SINGLE_NODE_LICENSE`エラーで起動を拒否し、自動再起動監督下でクラッシュループしていました。現在は起動前にクラスタリングライセンスの同期を一定期間待機します。同期されない場合は待機期間経過後に拒否します。

- [#18077](https://github.com/emqx/emqx/pull/18077) ノードが完全に起動する前に`cluster join`リクエスト（CLIまたはAPI）を受け取った際にクラッシュする問題を修正しました。参加処理はアプリケーション起動中に内部データベースを再起動し、ノード全体を停止させていました。現在は明確なエラーメッセージで拒否し、ノード起動後に再試行するよう促します。

#### アクセス制御

- [#17806](https://github.com/emqx/emqx/pull/17806) データバックアップのインポート・エクスポートエンドポイントを最小権限の原則に合わせました。`user_management`と`api_key_management`の両方を含まないスコープセットのダッシュボードユーザーは`dashboard_users`や`api_keys`テーブルセットを含むアーカイブのインポート・エクスポートができなくなりました。グローバル管理者および必要なスコープを持つAPIキー呼び出しは影響を受けません。

- [#17853](https://github.com/emqx/emqx/pull/17853) コネクターのデバッグログにおける機密HTTPリクエストヘッダーのマスキングを改善しました。EMQXは`x-api-key`、`x-auth-token`、`api-key`、`cookie`ヘッダーを`Authorization`や`Proxy-Authorization`と同様にシークレットとして保存し、トレースまたはデバッグレベルのログで値を省略します。

  共有のヘッダーマスキングヘルパーはiolists形式のヘッダー名（コネクターのテンプレートパーサーが生成する名前を含む）も認識します。

- [#17871](https://github.com/emqx/emqx/pull/17871) ネームスペース外でスーパーユーザーを作成しようとすると拒否されるようにしました。これはバルクインポートやブートストラップファイル経由の組み込みデータベースユーザーにも適用され、ユーザー管理APIと一致します。該当行は失敗として報告され保存されません。

- [#17974](https://github.com/emqx/emqx/pull/17974) 接続ログでの生のMQTTパケットデータをデフォルトでマスクし、診断用に信頼されたクライアントIPアドレスをリスナーごとに許可リスト化できるようにしました。

- [#18005](https://github.com/emqx/emqx/pull/18005) CLI監査ログに機密コマンド引数が保存される問題を修正しました。

- [#18009](https://github.com/emqx/emqx/pull/18009) 管理者およびAPIキーのロールの暗黙的なデフォルトスコープ（`unset`として表示）を使用するレコードのスコープ処理を一貫化しました。読み書き操作は`unset`相当のスコープリストを受け入れます。これらのレコードは明示的なリストではなく将来互換の暗黙的スコープを保持し、新しいリリースで追加されたスコープも自動的に有効になります。

  - `PUT /api/v5/users/{username}`がデフォルト管理者のメモ（説明）のみを更新するリクエストを拒否していた問題を修正しました。EMQXはそのようなリクエストに含まれるデフォルトスコープリストを明示的な割当てとみなしません。送信値が`unset`または管理者ロールの完全なデフォルトスコープセットと一致するリストの場合、EMQXは「明示的スコープなし」とみなしメモ更新を許可します。
  - [#18196](https://github.com/emqx/emqx/pull/18196) APIキー作成・更新時に`unset`またはロールのデフォルトスコープと一致するリストを「明示的スコープなし」とみなすようにしました。その結果、APIキー取得時に返される`scopes`値は変更せずに送信してもリクエストが失敗しません。
  - [#18221](https://github.com/emqx/emqx/pull/18221) EMQXは起動時に明示的スコープリストを持つデフォルト管理者レコードを暗黙的形式に更新し、明示的スコープリストを持つデフォルト管理者を作成しなくなりました。

#### マルチテナンシー

- [#17807](https://github.com/emqx/emqx/pull/17807) ネームスペーススコープ付き管理者のために分離されたバックアップ領域を追加しました。これらの管理者はデータバックアップエンドポイント（`/data/export`、`/data/import`、`/data/files`、`/data/files/:filename`）を通じて自分のネームスペース内のバックアップのみをエクスポート、アップロード、一覧表示、ダウンロード、インポート、削除できます。グローバルバックアップや他のネームスペースのバックアップは閲覧・ダウンロード・削除できません。

  グローバル管理者は引き続きデフォルトでグローバルバックアップを管理でき、変更前に作成されたバックアップも含みます。`GET /data/files`、`DELETE /data/files`、`GET /data/files/:filename`に`namespace`クエリパラメータを渡して特定のネームスペースのバックアップを調査または削除できます。

- [#17975](https://github.com/emqx/emqx/pull/17975) ネームスペーススコープ付き呼び出し元が`PUT /api/v5/tracing`を通じてグローバルトレーシング設定を更新できないようにしました。ネームスペーススコープ付きダッシュボードユーザーおよびAPIキーはHTTPステータスコード`403`を受け取ります。グローバルダッシュボード管理者は引き続きアクセス可能です。

- [#18008](https://github.com/emqx/emqx/pull/18008) グローバル管理者がバックアップのインポートやアップロード時に特定のネームスペースを指定するためのオプション`namespace`クエリパラメータを`POST /api/v5/data/import`および`POST /api/v5/data/files`に追加しました。パラメータが省略された場合はグローバルバックアップスコープを使用します。

  ネームスペーススコープ付き管理者の場合、`namespace`クエリパラメータは無視され、呼び出し元のネームスペースに操作が制限されます。これはバックアップの一覧表示やダウンロード操作と一貫しています。

- [#18117](https://github.com/emqx/emqx/pull/18117) ネームスペース削除時に、そのネームスペースの組み込みデータベース認証ユーザー（パスワードベースおよびSCRAM両方）と認可ルールも削除するようにしました。以前はこれらのレコードがネームスペース削除後も残存し、同名のネームスペースを後で作成すると再出現していました。

  さらに、新しいCLIコマンド`emqx ctl mt purge_ns <namespace>`はネームスペースを削除し、そのネームスペースに属するすべてのデータを完全に消去します。このコマンドは冪等で、ネームスペースが存在しなくても実行可能であり、以前のネームスペース削除が中断された場合の残留データの最終手段として使用できます。

#### ゲートウェイ

- [#17796](https://github.com/emqx/emqx/pull/17796) UDPソースポートが最近切断されたデバイスで使用されていた場合に新しいデバイスが接続するとMQTT-SNゲートウェイクラッシュが発生する問題を修正しました（ループバックやNAT背後でOSまたはNAT機器が同じポートを再割り当てする場合に一般的）。古いチャネルは正常に廃止され、新しい接続は新規セッションとして処理されます。

- [#17805](https://github.com/emqx/emqx/pull/17805) ゲートウェイの再ロードが途中で中断された前回のロード試行（例：無効な設定やリスナーポートの競合）後に`already_started`エラーで失敗する問題を修正しました。失敗した試行のロッカープロセスは自動的に回収され、次の`load`やオペレーターの再試行はクリーンな状態から開始されます。

- [#17815](https://github.com/emqx/emqx/pull/17815) UDPソースタプルが変更または再利用された場合のMQTT-SN UDPセッションルーティングを修正しました。

  MQTT-SN UDPリスナーは`esockd_udp_proxy`を介してパケットから解析したClientIdでルーティングし、スリープ中のセッションが異なるUDPソースタプルから再開できるようにし、再利用されたUDPソースタプルが別のClientIdのパケットを古いセッションに届けるのを防ぎます。

- [#17888](https://github.com/emqx/emqx/pull/17888) LwM2Mゲートウェイが`password`、`secret`、`private_key`、`access_token`などの機密REGISTERクエリフィールドを登録および更新MQTTレポートに含める問題を修正しました。

- [#18051](https://github.com/emqx/emqx/pull/18051) CoAPのデバッグログが機密URIクエリ値を露出する問題を修正しました。

#### プラグイン

- [#17861](https://github.com/emqx/emqx/pull/17861) ノード起動時やクラスター再参加時にクラスタープラグイン設定に存在しないローカルプラグインパッケージを削除しないようにし、以前のプラグイン起動動作を復元しました。

- [#17884](https://github.com/emqx/emqx/pull/17884) プラグイン管理HTTP APIがクラスタープラグイン設定に存在せずローカルで実行されていない古い解凍済みプラグインディレクトリを無視するように修正しました。

  これらの古いパッケージはプラグイン一覧、詳細、設定、スキーマのレスポンスに表示されず、操作APIも作用せず、HTTPインストールAPIによる再インストールを妨げません。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。

  ノード起動時やHTTP APIアクセス時に、プラグインパッケージが解凍済みで`plugins.states`で有効化も無効化もされていない場合にエラーをログに記録します。

- [#17932](https://github.com/emqx/emqx/pull/17932) CLI経由でプラグインをインストールする際の`failed_to_get_plugin_config_from_cluster`警告のノイズを減らしました。

  `emqx ctl plugins install`コマンドはHTTP APIと同様に`fresh_install`モードを使用し、新規インストールプラグインのクラスタ設定検索をスキップして、すべてのクラスターのノードでの`config_not_found_on_node`警告の繰り返しを防止します。

  クラスター全体インストール用に`emqx ctl plugins install`に`--cluster`フラグを追加しました。このフラグ指定時は、コマンドがすべての稼働ノードにプラグインパッケージを配布・インストールします。

- [#18018](https://github.com/emqx/emqx/pull/18018) プラグインインストール時にパッケージのアプリケーション宣言、設定スキーマ、デフォルト設定の検証前にコードをロードしていた問題を修正しました。

#### オブザーバビリティ

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheusでパブリッシュクォータ超過パケットメトリクスを`emqx_packets_publish_quota_exceeded`として公開しました。

- [#18114](https://github.com/emqx/emqx/pull/18114) ノードがクラスターに参加中にダッシュボードのメトリクスAPI（`GET /api/v5/monitor_current`および`GET /api/v5/monitor`）が`500 INTERNAL_ERROR`を返す問題を修正しました。

  メトリクスが取得できない場合は、残りの到達可能なノードの集計メトリクスを返し、警告をログに記録してリクエスト全体の失敗を防ぎます。

  また、`DELETE /api/v5/monitor`の成功後に記録されていた不要な`clear_monitor_metrics_rpc_errors`警告も修正しました。

#### ファイル転送

- [#18069](https://github.com/emqx/emqx/pull/18069) ファイル名に非ASCII文字（例：中国語）が含まれるファイルを一覧表示する際にファイル転送ファイルAPI（`GET /api/v5/file_transfer/files`）が500エラーになる問題を修正しました。

#### デプロイメント

- [#17877](https://github.com/emqx/emqx/pull/17877) `emqx-enterprise` Helmチャートがノードのホスト名に`svc.cluster.local`をハードコードしていた問題を修正しました。DNSドメインが`cluster.local`でないKubernetesクラスターでは、ノードが解決不能なFQDNで自分自身を命名し、Erlang分散が起動できずノードがクラスターを形成できませんでした。ホスト名はチャートの`clusterDomain`値に従うようになりました。これはDNSおよびKubernetesディスカバリー設定で既に使用されている値です。

## 6.1.3

*リリース日: 2026-07-01*

EMQX 6.1.3にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 機能強化

#### クラスタリング

- [#17530](https://github.com/emqx/emqx/pull/17530) クラスターリンクは非コミュニティライセンスが必要になりました。デフォルトのコミュニティライセンス下では、設定されたリンクは非アクティブ（メッセージ転送やルート複製なし）で、REST APIはリンク有効化の試みを拒否し、非コミュニティライセンスのロードを明確に案内します。リンクの無効化および削除は引き続き可能で、レガシー設定の整理に使えます。ライセンスアップグレード後はダッシュボードまたはREST APIからノード再起動なしにリンクを有効化できます。
- [#17549](https://github.com/emqx/emqx/pull/17549) EMQX Backup Syncプラグインを追加し、データバックアップAPIを使ってプライマリクラスターからセカンダリクラスターへ選択した設定を定期的に同期できるようにしました。プラグインはHTTPS呼び出しのTLSオプションを設定可能です。

- [#17620](https://github.com/emqx/emqx/pull/17620) オペレーター向け診断モジュール`emqx_router_tool`を追加しました。`emqx ctl eval`で実行し、以下の3つのヘルパーを提供します：

  - `cluster_schema_view/0`：各クラスターのノードが実行しているルートストレージスキーマを報告。
  - `scan_missing_routes/0,1`：ローカルのサブスクリプションテーブルをストリームし、このノードにルートエントリがないトピックを報告。スキャンは2パスで実行され、スロットリングされ、同時のサブスクライブ・アンサブスクライブを許容。
  - `reconcile_missing_routes/0,1`：既存の`emqx_router:add_route/2` APIを使って欠落ルートを再追加。

  モジュールはスキーマに依存せず、ライブクラスターで安全に実行可能です。

#### マルチテナンシー

- [#17711](https://github.com/emqx/emqx/pull/17711) 組み込みデータベース認証ユーザーHTTP APIでネームスペース選択を一貫化し、削除されたネームスペースに残ったレコードのクリーンアップを可能にしました。

  以前はユーザー作成のみリクエストボディに`namespace`フィールドを受け入れ、更新と削除は`ns`クエリパラメータのみでネームスペースを指定していました。更新と削除エンドポイントもリクエストボディの`namespace`を受け入れ、両方指定された場合は`ns`クエリパラメータが優先されます。ユーザー一覧は引き続き`ns`クエリパラメータを使用します。

- [#17665](https://github.com/emqx/emqx/pull/17665) マルチテナンシーアプリにテナントごとのドロップメッセージおよびドロップ配信のカウンターを追加しました。これらは既存のテナントごとのメトリクスファミリーとともに`/api/v5/prometheus/namespaced_stats`で`namespace`ラベル付きで公開されます。オペレーターはPrometheusからテナントごとのドロップ率をログ調査なしに診断可能です。

  既知の制限：QoS 2 PUBRELの待機タイムアウトによるドロップはまだテナントごとの帰属がありません。このドロップ経路はグローバルカウンターのみを増加させ、`message.dropped`フックは発火しません。

#### データ統合

- [#17481](https://github.com/emqx/emqx/pull/17481) MQTTブリッジのイングレス（ソース）サブスクリプションに`retain_as_published`オプションを追加しました。ブリッジがMQTT 5.0で接続し、`retain_as_published = true`の場合、転送メッセージの元の`retain`フラグをクリアせず保持し、上流の保持メッセージを忠実に再パブリッシュします。デフォルトは`false`で既存動作を維持します。`proto_ver`が`v3`または`v4`の場合は効果がありません。

  また、`bridge_mode = true`と`proto_ver = v5`を同時に設定するとレガシーブリッジモードフラグがMQTT 5.0で無効であるため、警告ログを出すようにしました。個別サブスクリプションで`retain_as_published`を設定してください。

- [#17508](https://github.com/emqx/emqx/pull/17508) PostgreSQLおよびTimescaleDBコネクターの接続でPostgreSQLの`application_name`起動パラメータを`emqx`に設定しました。

  これにより、PostgreSQLのログや`pg_stat_activity`ビューでEMQXのデータベースセッションを識別しやすくなります。

- [#17576](https://github.com/emqx/emqx/pull/17576) GreptimeDBコネクターにTLS暗号スイート設定を追加しました。`ssl.ciphers`フィールドで指定された暗号リストに限定してTLS交渉を行います。サポートされない暗号はコネクター起動時に拒否されます。

- [#17594](https://github.com/emqx/emqx/pull/17594) Google Cloud Pub/SubおよびBigQueryコネクターの`service_account_json`値を`file://`シークレットファイルで設定できるようにしました。サービスアカウント認証情報を外部ファイルから注入可能です。

- [#17717](https://github.com/emqx/emqx/pull/17717) ConfluentプロデューサーコネクターにTLSピア検証を有効にするオプションを追加しました。

- [#17718](https://github.com/emqx/emqx/pull/17718) GCP PubSubプロデューサー/コンシューマーおよびBigQueryコネクターにTLSピア検証を有効にするオプションを追加しました。

#### オブザーバビリティ

- [#17712](https://github.com/emqx/emqx/pull/17712) オペレーターがリモートコンソールから呼び出せる診断モジュール`emqx_session_tool`を追加しました。`emqx_session_tool:top_by(mqueue_len)`で多数の接続があるクラスターでゲージやカウンター値の上位Kセッションを見つけられます。`mqueue_dropped`や`inflight_cnt`など他のセッションメトリクスもサポートします。手動でクライアントリストをページングせずに最も負荷の高いセッションを特定できます。

  スキャンはチャネルレジストリをストリームし、上位K結果のみ保持し、接続プロセスにメッセージを送らずにキャッシュ済みのセッションメトリクスを読み取ります。`emqx_session_tool:cluster_top_by/1`はクラスター全ノードで集計します。

- [#17558](https://github.com/emqx/emqx/pull/17558) `GET /monitor_current` HTTP APIに新しいメトリクス`rules_matched`と`actions_executed`および対応するレートを追加しました。これらはそれぞれマッチしたルール数とアクション実行率（成功＋失敗）を追跡します。

  また、`batch_size = 1`の非バッチモードで`actions.executed`がアクション呼び出し回数を過小計上していた問題を修正しました。カウンターはアクションコールバック呼び出しごとに1回増加します。

### バグ修正

#### コアMQTT機能

- [#17529](https://github.com/emqx/emqx/pull/17529) QoS 0 メッセージが Message Queue サブスクリプション経由で配信された際に、内部でアックされずに残ることがあり、ローカルのインフライト制限に達した後にキューサブスクライバーがメッセージの受信を停止してしまう問題を修正しました。
- [#17540](https://github.com/emqx/emqx/pull/17540) SSL リスナーで `password = "file://..."` を設定した場合に、キー ファイルが暗号化されていると設定検証が `bad_password_or_invalid_keyfile` エラーで失敗するバグを修正しました。`file://` 参照はこれまで実行時のみ解決されていましたが、検証時にも解決されるようになりました。
- [#17569](https://github.com/emqx/emqx/pull/17569) MQTT v5 のユーザープロパティ解析コストを二次関数的から線形に削減しました。

  以前は、CONNECT、PUBLISH、SUBSCRIBE パケットに多数のユーザープロパティが含まれると、各プロパティをリストの末尾に追加するため、所有する接続プロセスのスケジューラ時間が超線形に増加していました。現在はエントリ数に対して線形にスケールし、ワイヤ順序も保持されます。

- [#17731](https://github.com/emqx/emqx/pull/17731) WS または WSS リスナーのオプション更新時（例えば TLS 証明書のローテーション時）に発生する可能性があった一時的な「アドレスはすでに使用中」エラーを修正しました。リスナーの更新はポートの再バインドを伴い、OS が古いソケットをまだ解放していない場合があります。EMQX は更新失敗の代わりに短時間リトライするようになりました。

- [#17798](https://github.com/emqx/emqx/pull/17798) 保持メッセージがワイルドカードサブスクリプションの QoS 制限ではなく、元のパブリッシュ QoS で配信される問題を修正しました。

- [#17801](https://github.com/emqx/emqx/pull/17801) `ssl_opts.ciphers` バリデーターが OpenSSL 形式または IANA/RFC 形式のいずれの暗号名も受け入れるようになりました。以前は OpenSSL 形式のみ認識していたため、TLS 1.2 の IANA 名（例: `TLS_ECDHE_ECDSA_WITH_AES_256_GCM_SHA384`）は Erlang の `ssl` モジュールで受け入れられても `bad_ciphers` として拒否されていました。TLS 1.3 の暗号は IANA 名と OpenSSL 名が同一のため影響ありません。

#### キューとストリーム

- [#17515](https://github.com/emqx/emqx/pull/17515) QoS 0 を使用する Message Queue サブスクリプションで、キューサブスクライバーのローカルインフライトウィンドウが満杯になるとメッセージ受信が停止する問題を修正しました。
- [#17733](https://github.com/emqx/emqx/pull/17733) Durable ストレージサブスクリプションの復旧後に、Message Queue コンシューマーが空のストリームバッファを復元できない問題を修正しました。

#### ルールエンジン

- [#17725](https://github.com/emqx/emqx/pull/17725) 6.0.3、6.1.2、6.2.1 で導入されたバグを修正しました。グローバルルールが、パブリッシュクライアントがテナントネームスペース (`client_attrs.tns`) を持つ場合に `FROM` トピックでメッセージのマッチングを停止していました。

  `rule_engine.limit_selects_in_namespace` が有効（デフォルト）な場合、グローバルルールはシステム全体の可視性を保持し、任意のネームスペースのメッセージにマッチします。ネームスペース内で作成されたルールは自身のネームスペースに限定されます。ネームスペース制限を完全に無効化したい場合は、`rule_engine.limit_selects_in_namespace = false` を設定してください。

#### データ統合

- [#17568](https://github.com/emqx/emqx/pull/17568) Kafka クライアントライブラリ `brod` を 4.5.5 にアップグレードしました。

  コンシューマーグループ：`member_id_required` エラーコードを返す古い Kafka ブローカー（例: 2.2.0）で、ジョイン応答のメンバーIDを尊重するようになりました。以前はエラー時にメンバーIDが破棄され、リトライが成功しませんでした。

- [#17579](https://github.com/emqx/emqx/pull/17579) Redis Sentinel コネクターを修正し、リソースごとに分離された Sentinel マネージャーを使用し、リソース停止時にクリーンアップするようにしました。これによりコネクター間で Sentinel 状態が共有される問題を回避します。

- [#17584](https://github.com/emqx/emqx/pull/17584) Snowflake 集約コネクターのヘルスチェック時に返されるデータ量を制限しました。既存スキーマのリストが非常に大きい場合にのみ影響し、ヘルスチェックの実行時間が大幅に短縮されます。

- [#17588](https://github.com/emqx/emqx/pull/17588) Kinesis 統合のコネクターおよびアクションのヘルスチェック時に返されるデータ量を制限しました。既存スキーマのリストが非常に大きい場合にのみ影響し、ヘルスチェックの実行時間が大幅に短縮されます。

- [#17595](https://github.com/emqx/emqx/pull/17595) S3 および S3 Tables 統合のコネクターのヘルスチェック時に返されるデータ量を制限しました。既存バケットのリストが非常に大きい場合にのみ影響し、ヘルスチェックの実行時間が大幅に短縮されます。

- [#17598](https://github.com/emqx/emqx/pull/17598) 認証が必要な MongoDB 8.0+ への接続失敗を修正しました。ドライバーは認証前に `buildInfo` を問い合わせて認証方式を選択していましたが、MongoDB 8.0 ではこのコマンドが認証済み呼び出し元に制限されています。ドライバーはプローブをスキップし、すべてのサポート対象バージョンで受け入れられる SCRAM-SHA-1 を直接使用するようになりました。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracle アクションの準備およびステータスチェックを修正し、SQL を実行せずに解析し、サポートされていないトップレベルの DDL/DCL/TCL ステートメントを拒否するようにしました。また、ペイロードプレースホルダーが最後のバインドパラメーターの場合に 4000 バイト超のテキストペイロードをより良くサポートします。

- [#17625](https://github.com/emqx/emqx/pull/17625) GCP PubSub コンシューマーソースで、サービスアカウントにトピックのサブスクリプション作成権限がない状態で初期作成された場合、権限付与後もソースが `connected` 状態にならない問題を修正しました。

- [#17633](https://github.com/emqx/emqx/pull/17633) 6.1.2 および 6.2.1 で導入された問題を修正しました。TLS 経由の MQTT ブリッジおよび Cluster Link 接続が短時間のトラフィック後に停止することがありました。影響を受けたノードは `unexpected_event ... ssl_passive ...` のエラーメッセージを繰り返しログに記録していました。EMQX は `emqtt` 1.15.3 をバンドルし、この問題の報告後に正常なトラフィックフローを回復しています。

- [#17649](https://github.com/emqx/emqx/pull/17649) GCP PubSub コンシューマーコネクターの起動および停止の応答性を改善しました。接続が遅いまたは多忙な場合にタイムアウトが発生し、コネクターが設定と不整合な状態で動作し続ける問題を解消しました。

- [#17681](https://github.com/emqx/emqx/pull/17681) PostgreSQL コネクターのバッチ書き込みで準備済みステートメントが無効な場合の問題を修正しました。

  同一接続での並行バッチが生の SQL 解析を混在させ、PostgreSQL プロトコルエラーを引き起こしていました。テーブル存在チェックもコネクターのワーカーを通じて直列化され、バッチ実行との混在を防止します。

- [#17701](https://github.com/emqx/emqx/pull/17701) PostgreSQL アクションで、バッチ SQL テンプレートが行を返す（例: `SELECT ...`）ときに発生する混乱を招く `badarith` エラーを修正しました。

  PostgreSQL アクションのバッチ処理は行を返す SQL をサポートしていません。EMQX はクラッシュする代わりに明確な未サポート SQL エラーを返すようになりました。

#### クラスター

- [#17586](https://github.com/emqx/emqx/pull/17586) グローバルセッションレジストリから古いエントリーを定期的にパージするようにしました。

  以前は、セッションの所有プロセスが正常に登録解除されずに終了すると、同じクライアントIDが再接続しない限りレジストリの行が永続的に残ることがありました。これは、短時間のネットワーク分断で登録解除のレプリケーションが阻害された場合や、コアノードのコンセンサスチェックがダウンイベントのクリーンアップ中にタイムアウトした場合などに発生しました。

  新たに導入されたスロットル付きのバックグラウンドスイープが各コアノードでこれらの行を削除します。スイープはノードあたり秒間最大500行までに制限され、10分に1回以下の頻度で実行されるため、数百万セッションを保持するレジストリでもブローカーのスループットにほとんど影響しません。

- [#17773](https://github.com/emqx/emqx/pull/17773) クラスター RPC レイヤーが予期せず中断された場合に、設定更新コマンド（REST API および CLI）が `function_clause` クラッシュを起こしていた問題を修正しました。例えば、ノード起動やリカバリー時にクラスター RPC テーブルがまだ利用できない場合に `{no_exists, cluster_rpc_mfa}` が発生していました。これらの失敗は呼び出し元に構造化エラーとして返されるようになりました。

- [#17764](https://github.com/emqx/emqx/pull/17764) ノードがオフライン中にプラグインをアンインストールした場合、ノードがクラスターに再参加しても古いプラグインエントリーが残る問題を修正しました。プラグイン起動時に、クラスターのプラグイン設定に存在しないローカルプラグインパッケージは削除されます。

#### アクセス制御

- [#17575](https://github.com/emqx/emqx/pull/17575) `emqx_username_quota` プラグインの競合状態を修正しました。ユーザー名ごとのセッションカウンターが実際のクライアントレコード数と不整合になることがありました。カウンターがゼロを下回って削除された後に、同時にセッション登録でインクリメントされると、そのインクリメントが永久に失われていました。

- [#17644](https://github.com/emqx/emqx/pull/17644) `plain` パスワードハッシュアルゴリズムが認証時に大文字小文字のみ異なるパスワードを受け入れていた問題を修正しました。

- [#17646](https://github.com/emqx/emqx/pull/17646) JWT 認証で使用される JWKS 取得クライアントの HTTP/1.1 プロトコル準拠問題を修正しました。以前のバージョンは Erlang/OTP の `inets` HTTP クライアントの既定動作により空の `TE:` ヘッダーを送信していました（upstream で inets 9.4.2 / OTP 28.1 で修正済み）。一部の ID プロバイダー（特に PingFederate）はこれを拒否します。EMQX は JWKS 取得時に明示的な有効な `TE: trailers` ヘッダーを送信するようになりました。

- [#17653](https://github.com/emqx/emqx/pull/17653) Prometheus 設定 API がプッシュゲートウェイヘッダー内の保存された `Authorization` ヘッダー値を返すセキュリティ問題を修正しました。API はレスポンスでこれらの値をマスクします。

- [#17654](https://github.com/emqx/emqx/pull/17654) `POST /authentication` で認証器を作成した際に、JWT HMAC シークレット、HTTP `Authorization` ヘッダー、リクエストボディパスワードなどのプロバイダーシークレットがマスクされずに返される問題を修正しました。作成レスポンスはリストおよび取得エンドポイントと同様にマスクされます。

- [#17657](https://github.com/emqx/emqx/pull/17657) 生の `authorization` および `cookie` ヘッダーがプラグイン API コールバックに転送されていたセキュリティ問題を修正しました。これらの認証情報を含むヘッダーはプラグインコードに到達する前にマスクされます。

- [#17711](https://github.com/emqx/emqx/pull/17711) 組み込みデータベースユーザーの作成または更新時に、対象ネームスペースが既知の管理ネームスペースでない場合に「Managed namespace not found」エラーで失敗するようになりました。以前はリクエストボディに存在しないネームスペースを指定してユーザーを作成できていました。

  さらに、グローバル管理者は既に削除されたネームスペースに属する組み込みデータベースユーザーを「Managed namespace not found」エラーなしで削除できるようになりました。

- [#17736](https://github.com/emqx/emqx/pull/17736) JWT 認証器がトークンの検証に使用する JWS アルゴリズムを、設定された鍵タイプに一致するもののみに制限しました。HMAC ベースの認証器は `HS256`、`HS384`、`HS512` のみを受け入れます。公開鍵および JWKS 認証器は `RS*`、`PS*`、`ES*`、`EdDSA` を受け入れます。`alg` ヘッダーが設定された鍵タイプと一致しないトークン（`alg=none` を含む）は拒否されます。

- [#17739](https://github.com/emqx/emqx/pull/17739) ログ、トレース、および監査レコードにおける機密データのマスキングを改善しました。

- [#17787](https://github.com/emqx/emqx/pull/17787) HTTP コネクターのエラーログにリクエストヘッダーが含まれないようにしました。`ehttpc` ワーカーがリクエスト完了前に終了した場合に発生していた問題です。

  以前は、HTTP コネクターの `ehttpc` ワーカーがリクエスト処理中に終了（例: ソース削除による）すると、EXIT 理由に元の `gen_server:call` 引数が含まれ、リクエストヘッダーがそのままエラーログに記録されていました。EMQX はログ出力前に呼び出し引数を削除します。

- [#17790](https://github.com/emqx/emqx/pull/17790) TOTP 共有シークレットが初回 MFA 設定時に `dashboard_login_failed` サーバーログに書き込まれないようにしました。

- [#17791](https://github.com/emqx/emqx/pull/17791) JWT HMAC キーのバイト列が設定更新時の `cluster_rpc_apply_result` および `cluster_rpc_apply_ok` のデバッグログに表示されないようにマスキングを改善しました。

  マスカーは内部の JWK レコード形状を認識し、ログ出力前にプレースホルダーに置換します。また `jwk` フィールドを機密情報として扱います。

#### マルチテナンシー

- [#17715](https://github.com/emqx/emqx/pull/17715) マルチテナンシーのゲーティングの抜け穴を修正しました。`multi_tenancy.post_auth_tns_expression` が設定され、空文字列またはエラーを返した場合、ネームスペースゲート（`allow_only_managed_namespaces` の適用、セッションクォータなど）がスキップされ、クライアントが通過していました。

  空文字列およびエラーは「ネームスペース未割当」と見なされ、認証前にネームスペースを指定しなかったクライアントと同様にゲートを通過します。`allow_only_managed_namespaces = true` の場合は拒否され、`false` の場合はネームスペースなしで受け入れられます。この場合、認証前の `client_attrs.tns` に含まれていたネームスペース値もクリアされ、式が割り当てを拒否した場合に保持されません。

- [#17757](https://github.com/emqx/emqx/pull/17757) `/prometheus/namespaced_stats` を修正し、ネームスペース管理者および API キーが自身のネームスペースのデータのみ参照できるようにしました。グローバル管理者および API キーは引き続き全ネームスペースのデータを参照可能です。

#### ゲートウェイ

- [#17556](https://github.com/emqx/emqx/pull/17556) OCPP ゲートウェイで、リスナーの `enable_authn` オプションが共有認証フローに渡されない問題を修正しました。オプションが誤ったクライアント情報キーに保存されていました。
- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイで、認証時に受け入れた電話番号を接続識別子として使用し、一致しない登録コード認証試行や異なる電話番号のアップリンクフレームを拒否するように修正しました。
- [#17604](https://github.com/emqx/emqx/pull/17604) GBT32960 ゲートウェイルーティングを修正し、車両の下流コマンド（パラメーター照会、設定、端末制御）への応答が正しく `upstream/response` にパブリッシュされるようにしました。以前は `upstream/transparent` に送信されていました。
- [#17765](https://github.com/emqx/emqx/pull/17765) 複数のゲートウェイのパブリッシュおよびサブスクリプションフローで認可チェックが抜けていた問題を修正しました。以下の操作前に認可がチェックされます：MQTT-SN Will メッセージのパブリッシュ、JT808 のアップストリームパブリッシュおよび自動ダウンリンクサブスクライブ、GBT32960 のアップストリームパブリッシュおよび自動ダウンリンクサブスクライブ、OCPP のアップストリームパブリッシュおよび自動ダウンリンクサブスクライブ。

#### オブザーバビリティ

- [#17497](https://github.com/emqx/emqx/pull/17497) バッチモードでないアクション（`batch_size = 1`）の `actions.executed` メトリクスが `actions.messages` を過小カウントしていた問題を修正しました。

  以前の実装では、バッファワーカーのテレメトリフラッシュごとに `actions.executed` をインクリメントしており、多数の個別完了を1イベントに集約していたため、バッチ処理なしでも `actions.executed` が `actions.messages` に追いついていませんでした。

  現在は両メトリクスが独立した呼び出し箇所でインクリメントされます：`actions.executed` はアクションコールバック呼び出しごと（バッチモードならバッチごと、単一モードならメッセージごと）、`actions.messages` は処理したメッセージごとに。

- [#17513](https://github.com/emqx/emqx/pull/17513) Prometheus の認可マッチング許可／拒否メトリクスを実際の認可判定を反映するよう修正しました。

- [#17536](https://github.com/emqx/emqx/pull/17536) ダッシュボードの SSL リスナー `password` およびその他のシークレット型設定フィールド（MQTT ブリッジパスワード、クラスターリンクパスワード、ダッシュボード OIDC クライアントシークレット、S3 シークレットアクセスキー、AI 補完 API キー、Pulsar/RocketMQ 認証情報など）のツールチップに `file://` オプションをドキュメント化しました。ジェネリックなシークレット型説明には既に記載がありましたが、フィールド固有の説明がダッシュボードで上書きしていたため、ユーザーはリテラル値のみ受け入れると誤解していました。

- [#17708](https://github.com/emqx/emqx/pull/17708) ロガーの JSON フォーマッターのクラッシュを修正し、一部のデバッグレベルのトレースイベントが `FORMATTER CRASH` 行に置き換わる問題を解消しました。

## 6.1.2

*リリース日: 2026-06-09*

EMQX 6.1.2 へアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### セキュリティ強化

- [#17040](https://github.com/emqx/emqx/pull/17040) API キーによるダッシュボードのユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は、`administrator` ロールの API キーが HTTP Basic 認証でダッシュボードのユーザー管理エンドポイント `POST/DELETE /users/:username/mfa` および `POST /users/:username/change_pwd` を呼び出せました。これにより、API キーが他のユーザーの MFA をリセットまたは無効化したり、パスワードを変更したりでき、人間のダッシュボードセッションと機械の API キーの分離が回避されていました。

  これらのエンドポイントは API キー経由のアクセス時に `401 API_KEY_NOT_ALLOW` を返すようになり、既存の `/users`、`/users/:username`、`/logout`、`/api_key` への API キーアクセス制限と整合します。ダッシュボードユーザーは引き続きダッシュボード UI からベアラートークン（JWT）セッションで自身の MFA とパスワードを管理できます。

- [#17065](https://github.com/emqx/emqx/pull/17065) ルールエンジンからアクセス可能なコネクターおよびブリッジ設定に対する SSRF 保護を追加しました。

  `rule_engine.ssrf.enable` を `true` に設定すると、EMQX はコネクター、ブリッジ、アクション設定に対してアウトバウンド SSRF ポリシーを適用します。ポリシーは各ターゲットを評価し、`rule_engine.ssrf.deny_hosts` の完全一致は即座に拒否し、解決済み IP は `rule_engine.ssrf.allow_cidrs` と `rule_engine.ssrf.deny_cidrs` でチェックされます。デフォルトの拒否範囲はループバック、リンクローカル（クラウドインスタンスメタデータエンドポイント含む）、RFC 1918、ULA、未指定、マルチキャスト範囲をカバーします。チェックは設定更新時に実行され、HTTP の `url` フィールドだけでなく、すべてのコネクターファミリーの `server`、`servers`、`bootstrap_hosts` フィールドも対象です。

  この機能はデフォルトで無効化されており、正当な内部サービスを指すコネクターとの互換性を保ちます。マルチテナントや外部公開環境の運用者は、ネットワーク層の出口ファイアウォールと併せて有効化を推奨します。

- [#17173](https://github.com/emqx/emqx/pull/17173) API キーによるダッシュボードアカウントおよび API キーのエクスポート／インポートをデータバックアップエンドポイントで制限しました。

  API キーで呼び出された `POST /data/export` は、結果アーカイブから `dashboard_users` と `api_keys` の mnesia テーブルセットを静かに除外します。API キーで呼び出された `POST /data/import` は、アップロードされたバックアップにこれらのテーブルセットが含まれる場合に `403 FORBIDDEN` を返します。

  ダッシュボードのベアラートークン（ログイン）呼び出しは影響を受けず、ダッシュボードユーザーと API キーを含む完全なデータベースのバックアップと復元が可能です。

  これは特権昇格の抜け穴を閉じるもので、既存の `/users` および `/api_key` エンドポイントは API キーによるダッシュボードログイン資格情報と API キー記録へのアクセスを拒否していますが、API キー保持者がデータバックアップ経由でこれらの制限を回避できていました。

- [#17187](https://github.com/emqx/emqx/pull/17187) 認証なしの `GET /status?format=json` レスポンスから EMQX リリースバージョン (`rel_vsn`) を削除し、ブローカーのバージョン情報を非認証呼び出し元に漏らさないようにしました。バージョン情報は認証済みのノード情報 API で引き続き利用可能です。

- [#17201](https://github.com/emqx/emqx/pull/17201) プラグインインストールエンドポイントをパス・トラバーサル攻撃から強化し、インストール許可リストを厳格化しました。

  - インストールパスは、プラグインインストールディレクトリ外に展開されるエントリーを含む tarball を拒否します。
  - `emqx ctl plugins allow <name-vsn>` エントリーは発行後5分で期限切れとなり、`emqx ctl plugins allow <name-vsn> sha256:<HEX>` でパッケージの SHA-256 ハッシュに固定できます。内容が固定ハッシュと一致しないアップロードは `403 Forbidden` で拒否されます。`sha256:` 引数を省略すると従来通り `<name-vsn>.tar.gz` 名のペイロードを受け入れます。
  - HTTP プラグインインストールエンドポイント（およびそれをラップするダッシュボードのアップロード）での成功時に、許可エントリーはクラスター全体で即座に取り消され、異なる tarball での再利用を防止します。

- [#17252](https://github.com/emqx/emqx/pull/17252) 公式ダウンロードサイトでプラグインパッケージに `.sha256` チェックサムサイドカーを公開し、ユーザーがダウンロードしたプラグインアーカイブの整合性を検証できるようにしました。

- [#17271](https://github.com/emqx/emqx/pull/17271) 公式 EMQX Docker イメージを強化し、イメージスキャナーの指摘を解消しました。

  - ランタイムイメージビルド時に Debian セキュリティアップグレードを適用し、最新のパッチ済み `libssl3t64` を含めました。
  - 未使用の `libgnutls30t64` パッケージを削除しました。EMQX は Erlang/OTP を介して OpenSSL で TLS 通信し、GnuTLS はリンクしません。`curl` の推移的依存として存在していました。
  - Debian の `curl` パッケージを [stunnel/static-curl](https://github.com/stunnel/static-curl) の静的リンク済みバイナリ（OpenSSL、HTTP/2、HTTP/3 対応、RTMP・GnuTLS 非対応）に置き換えました。Debian パッケージは `librtmp1` 経由で `libgnutls30t64` を再導入していましたが、静的バイナリはこれを回避しつつ、`curl` を呼ぶコンテナのヘルスチェックは変更なしに動作します。

- [#17309](https://github.com/emqx/emqx/pull/17309) PROXY-Protocol v2 の SSL Common Name および Subject フィールドをサニタイズし、制御文字がクライアント識別子に混入するのを防止しました。

  リスナーで `proxy_protocol = true` が設定されている場合、ブローカーは PROXY-Protocol SSL TLV バイト列に ASCII 制御文字が含まれる接続を拒否します（このバイトクラスは MQTT で受け入れられる `clientid`、`username`、`password` に対しても既に拒否されています）。これにより攻撃者制御のバイトが `${cert_common_name}` や `${cert_subject}` テンプレートを介して HTTP 認証、認可、ルールエンジンのヘッダー値に到達するのを防ぎます。

  HTTP 認証・認可クライアントも、レンダリングされたヘッダー名または値に CR、LF、NUL バイトが含まれる場合はリクエスト送信を拒否します。

- [#17315](https://github.com/emqx/emqx/pull/17315) MQTT の `clientid`、`username`、`password` に適用されているバイトクラスチェックを、`ClientInfo` および HTTP リクエストテンプレートに供給される他のフィールドにも拡張しました。

  - `peersni`（TLS サーバー名インジケーション、PROXY-Protocol v2 の `authority` TLV からも受け入れ）は接続受信境界で検証され、制御文字があると接続拒否および警告ログを出します。
  - `mqtt.client_attrs_init` の Variform 式で生成されるクライアント属性値は制御文字を含む場合に破棄され（警告付き）、`${client_attrs.tns}` のようなテンプレートが注入バイトを下流に運ぶことを防ぎます。
  - HTTP アクション／ブリッジコネクターのヘッダー描画は、レンダリングされた名前または値に NUL、CR、LF が含まれるヘッダーを破棄します。

- [#17440](https://github.com/emqx/emqx/pull/17440) `GET /api/v5/data/files/<filename>`（バックアップファイルダウンロード）をグローバルダッシュボード管理者に制限しました。バックアップアーカイブにはダッシュボードアカウント（パスワードハッシュ、MFA/TOTP 状態含む）および API キー記録が含まれるため、API キー呼び出し元、ダッシュボード閲覧者、ネームスペース管理者はダウンロードできなくなりました。バックアップディレクトリの一覧取得（`GET /api/v5/data/files`）は以前アクセス可能だったロールに引き続き許可されます。

- [#17491](https://github.com/emqx/emqx/pull/17491) ゲートウェイ認証 API、エラーパス、デバッグログでパスワードやシークレットが露出する問題を修正しました。ゲートウェイ認証 API レスポンスはシークレットをマスクしつつ、生の設定構造は保持します。以下のログパスは生のパスワードやシークレットを出力しなくなりました：ゲートウェイ認証失敗、リスナー起動エラー、ExProto 認証ログ、CoAP トークン必須ログ、LwM2M 無効登録ログ。

- [#17501](https://github.com/emqx/emqx/pull/17501) ネームスペース管理ダッシュボードユーザーがネームスペース境界を越えて MQTT メッセージ内容を読み取れないようにしました。

  - 以下のエンドポイントは非グローバル呼び出し元に対して `403 FORBIDDEN` を返します。これらは呼び出し元のネームスペース外の MQTT ペイロードを露出する可能性があるためです。以前はネームスペースユーザーが他ネームスペースのメッセージを読み取りまたは削除できていました。

    - `GET /clients/:clientid/mqueue_messages`
    - `GET /clients/:clientid/inflight_messages`
    - `GET|DELETE /mqtt/retainer/messages`
    - `GET|DELETE /mqtt/retainer/message/:topic`
    - `GET /mqtt/delayed/messages`
    - `GET|DELETE /mqtt/delayed/messages/:node/:msgid`
    - `DELETE /mqtt/delayed/messages/:topic`

  - トレース API はネームスペーススコープ化されました。`GET /trace` は呼び出し元のネームスペースが作成したトレースのみを一覧表示し、個別トレースエンドポイント（`/trace/:name`、`/trace/:name/download`、`/trace/:name/log`、`/trace/:name/log_detail`、`/trace/:name/stop`）は異なるネームスペースのトレースに対して `404` を返し、他ネームスペースのトレース存在を発見できないようにします。バルク削除 `DELETE /trace` はグローバル管理者専用で、ネームスペース呼び出し元は `403` を受けます。ネームスペース管理者は自身のトレースに対して作成、一覧、ダウンロード、ストリーミング、停止、削除の完全なアクセスを保持します。

#### クラスター

- [#17076](https://github.com/emqx/emqx/pull/17076) 新しいルーティングテーブル同期メカニズムを導入しました。ルーティングテーブルスキーマバージョンは `v3` に更新され、`v2` との後方互換性が提供されます。

  スキーマ v3 では、各ノード（コアまたはレプリカント）が自身に向けたルーティングテーブルエントリーの完全所有権を持ち、ピアノードはこれらのエントリーに対して読み取り専用アクセスのみを持ちます。これにより、パーティション耐性が向上し、パーティション化されたクラスターのピアノードが他ノードの代理でルーティングテーブルを変更できなくなります。また、レプリカントノードの `SUBACK` レイテンシも改善されます。

  **後方互換性:** v3 対応ノードが v2 のみ対応クラスターに参加すると、互換のため v2 を使用し続けます。クラスターを v3 に切り替えるにはアップグレード後にクラスター全体を再起動してください。自動切り替えを防ぐには `broker.routing.storage_schema` を `v2` に設定します。

  **ダウングレード注意:** クラスターが v3 に切り替わるとローリングダウングレードは不可能です。

  ノードの現在のルーティングスキーマバージョンを確認するには:

  ```
  emqx eval 'emqx_router:get_schema_vsn()'
  ```

- [#17152](https://github.com/emqx/emqx/pull/17152) Erlang inet ポートオプションを分散ポートに設定可能にし、デフォルトのバッファサイズを 1 MB にしました。

  以前は Erlang 分散ポートのデフォルトバッファが非常に小さく（1460 バイト、プラットフォームによっては約9 KB）、分散ポートバッファ（`+zdbbl`）を大きく設定しても性能ボトルネックが発生していました。これによりクラスター通信の信頼性が低下し、`erpc timeout` エラー、Mnesia トランザクションの輻輳、マルチコアノードサポートの劣化が見られました。

#### オブザーバビリティ

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheus メトリクス収集のオーバーヘッドを削減するため、Mria 統計の重複クエリを回避しました。

- [#16916](https://github.com/emqx/emqx/pull/16916) `emqx_cert_expiry_at` Prometheus メトリクスが、MQTT リスナーで使用される管理証明書バンドルに属する証明書の有効期限を考慮するようになりました。

- [#16958](https://github.com/emqx/emqx/pull/16958) EMQX HTTP API ドキュメントの閲覧を容易にするため、フォーカスされた `/api-spec` エンドポイントとダッシュボードの API スペックエクスプローラーを追加しました。

  ダッシュボードはタグスコープおよびドリルダウン可能な OpenAPI スライスを提供し、`dashboard.swagger_support` を `false` に設定すると Swagger と共にこれらのエンドポイントも無効化されます。CLI に `emqx ctl api_keys` コマンドを追加し、API キーの一覧表示、詳細表示、追加、削除、有効化、無効化が可能になりました。

- [#17018](https://github.com/emqx/emqx/pull/17018) Prometheus スクレイピング API 呼び出し時の他ノードへの呼び出し回数を削減し、API 呼び出しの応答速度を向上させ、クラスター負荷時のタイムアウト発生率を下げました。

  特に、レプリカントノードが関心を持つ `emqx_mria_lag` メトリクスは、API 呼び出しごとにオンデマンドで更新するのではなく、定期的（デフォルト 10 秒毎）に更新されるようになりました。

- [#17162](https://github.com/emqx/emqx/pull/17162) ノードごとのライセンス情報を Prometheus ゲージ（`emqx_license_max_sessions`、`emqx_license_expiry_at`、`emqx_license_issued_at`）として公開し、クラスター全体のライセンス整合性をノード単位の CLI チェックなしでアラート可能にしました。

  オペレーターはこれらのゲージを比較してクラスター内のライセンス不整合を検知できます。実装は単一の `emqx_license_checker:dump/0` gen_server 呼び出しで3つの値を取得し、各 Prometheus スクレイプでの冗長な往復を排除しています。

- [#17176](https://github.com/emqx/emqx/pull/17176) ノードごとのルートテーブルエントリー数をエクスポートする Prometheus メトリクス `emqx_routes_count` と `emqx_routes_max` を追加しました。

- [#17329](https://github.com/emqx/emqx/pull/17329) `/api/v5/prometheus/stats` エンドポイントにノード全体のゲージメトリクスを2つ追加しました。

  - `emqx_vm_uptime_ms`: EMQX ノードのアップタイム（ミリ秒）
  - `emqx_vm_max_fds`: ノードが利用可能な最大ファイルディスクリプタ数

- [#17031](https://github.com/emqx/emqx/pull/17031) ライセンス使用監査のためのセッションハイウォーターマーク履歴を追加しました。

  EMQX は日次ピークセッション数を記録し、少なくとも24ヶ月分の履歴を保持します。オペレーターは `emqx ctl license history` コマンドで `--period daily|monthly` および `--json` オプションを指定してクエリ可能です。新しい `license.high_watermark_timezone` 設定で日付境界を制御できます。

#### アクセス制御

- [#16849](https://github.com/emqx/emqx/pull/16849) プラグイン API エンドポイントでのクッキー認証フォールバックを追加しました。

  ダッシュボードが提供するプラグイン UI iframe は、`Authorization` ヘッダーが存在しない場合に `emqx_auth` クッキーで認証可能になりました。対象は `/api/v5/plugin_api/...` パスのみです。

- [#16942](https://github.com/emqx/emqx/pull/16942) [#17235](https://github.com/emqx/emqx/pull/17235) API キーおよびダッシュボードログインユーザーの細粒度スコープベースアクセス制御を導入しました。

  API キーは OpenAPI タグ由来のスコープで特定の API パスカテゴリに制限可能です。スコープなしのキーは従来通り全アクセス可能です。空のスコープリストはすべてのスコープ付き API パスを拒否します。`publisher` ロールの API キーは `[publish]` のみ許可されます。

  ダッシュボードログインユーザーもオプションの `scopes` フィールドを持ち、設定されている場合は API キーと同じパス・スコープカタログに対して認可されます。4つの新スコープ（`user_management`、`mfa_management`、`sso_management`、`api_key_management`）はダッシュボード専用エンドポイントをカバーし、`mfa_management` を除き管理者のみが保持可能です。API キーはこれら4つのログイン専用スコープを持てません。両チェックは HTTP API とブートストラップファイル読み込みに適用され、互換性のないスコープは警告付きで破棄されます。

  UI 用にスコープ語彙を公開する新しいカタログエンドポイント `GET /api_key_scopes` と `GET /user_scopes` を追加し、いずれもベアラー認証済み呼び出し元がアクセス可能です。`scopes` フィールドは `GET /users`、`POST /users`、`PUT /users/:username` のレスポンスにも表示され、明示的に設定されていない場合はロールのデフォルトスコープリストを返します。

  新スコープモデルに伴う追加の動作変更:

  - `dashboard.default_username` ユーザーはブレークグラスアカウントとして保護され、削除、管理者降格、`scopes` フィールド設定ができず、説明のみ変更可能です。これにより他の管理者がスコープを失った場合でも管理者アクセスが保証されます。
  - ユーザー自身のレコードに対するセルフサービスはスコープを尊重します。パスワード変更と MFA セルフエンドポイントのみスコープチェックをバイパスし、`PUT /users/:self` など他の操作はスコープの対象です。
  - `PUT /users/:username` と `PUT /api_key/:name` はリクエストボディに `scopes` フィールドがない場合、永続化されたスコープに対してロール変更を検証します。スコープと互換性のないユーザー降格や API キーロール変更は拒否されます。
  - API キーブートストラップファイルはスコープのための4列目（`key:secret:role:scopes`）をオプションで受け入れます。未知またはロール非互換のスコープ名は警告付きで破棄され、既存の3列ファイルは引き続き読み込み可能です。
  - SAML SP メタデータエンドポイント（`GET /sso/saml/metadata`）は認証不要でアクセス可能になり、`/sso/saml/acs` と整合します。

- [#16943](https://github.com/emqx/emqx/pull/16943) SSO（OIDC/SAML/LDAP）に対してバックエンドごとの `force_mfa` オプションを追加しました。

  有効化すると、SSO ユーザーは IDP 側 MFA 設定に関わらず、ダッシュボードトークン取得前に TOTP MFA のセットアップまたは検証を完了する必要があります。3つの MFA 状態をサポートします：`not_configured`（セットアップ強制）、`enabled`（検証必須）、`admin_disabled`（MFA スキップ）。新しい API エンドポイント `POST /sso/mfa/setup` と `POST /sso/mfa/verify` が MFA フローを処理します。

  既存ユーザーは管理者が `/users/:username/mfa` の DELETE/POST で個別に免除または必須化でき、その設定はライブバックエンドポリシーより優先されます。`force_mfa = true` のバックエンドの SSO ユーザーが自身で MFA を無効化すると、次回ログイン時に再セットアップが必要です。管理者による無効化のみが免除となります。

- [#17178](https://github.com/emqx/emqx/pull/17178) `emqx ctl api_keys add` CLI コマンドが REST API で既にサポートされているスコープベースの権限制御のために `--scopes <scope1,scope2,...>` オプションを受け入れるようになりました。

- [#17218](https://github.com/emqx/emqx/pull/17218) ACME クライアントプラグイン (`emqx_acme`) を追加しました。RFC 8555 ACME CA（例: Let's Encrypt）から TLS 証明書を発行・更新し、EMQX 管理証明書バンドルに格納し、設定済みの SSL/WSS およびダッシュボード HTTPS リスナーをそのバンドルを使用するよう書き換えます。

#### マルチテナンシー

- [#17053](https://github.com/emqx/emqx/pull/17053) 新しいマルチテナンシー設定オプション `multi_tenancy.post_auth_tns_expression` を追加しました。

  設定されると、認証チェーン完了後に評価される [Variform](https://docs.emqx.com/en/emqx/latest/configuration/configuration.html#variform-expressions) 式です。レンダリングされた値は `client_attrs.tns` に書き込まれ、マルチテナンシーのクォータやルーティング決定に使用されるテナントネームスペースキーとなります。

  これにより、認証応答属性（例: HTTP 認証バックエンドが返す `tag` フィールド）からテナントネームスペースを導出でき、認証前の `mqtt.client_attrs_init` のみを頼る必要がなくなります。例: `client_attrs.tag`、またはフォールバック付き `coalesce(client_attrs.tag, username)`。

  式が空文字列（デフォルト）の場合は動作に変更ありません。

- [#17078](https://github.com/emqx/emqx/pull/17078) `GET /api/v5/mt/managed_ns_list_details` のレスポンスに各管理ネームスペースの設定（セッションおよびリミッター）をインライン化し、管理 UI がネームスペースごとに追加呼び出しをせずに一覧と設定を一括で取得できるようにしました。

#### ゲートウェイ

- [#17013](https://github.com/emqx/emqx/pull/17013) GBT32960-2025 プロトコルサポートを GBT32960 ゲートウェイに追加しました。

  ゲートウェイはフレームヘッダー（2016 は `##`、2025 は `$$`）でプロトコルバージョンを自動検出し、バージョン固有の解析およびシリアライズを処理します。内容は以下の通りです。

  - 新しい 2025 情報タイプ：車両、駆動モーター、燃料電池、エンジン、位置情報、アラーム、パワーバッテリ電圧／温度、燃料電池スタック、スーパーキャパシタ、スーパーキャパシタエクストリーム、デジタル署名。
  - 新コマンド：Activation (0x09/0x0A)。
  - パラメーター照会／設定のバージョン依存サイズ（0x02/0x03：2025 は BYTE、2016 は WORD）。
  - 2025 車両ログインで BMS バッテリーパックエンコードフィールドをサポート。

#### データ統合

- [#16929](https://github.com/emqx/emqx/pull/16929) 新しいリミッタータイプ `delivery_messages` と `delivery_bytes` を追加しました。既存の `messages` と `bytes` リミッターは「単一クライアントがパブリッシュするメッセージ数」を制限しますが、新リミッターは「単一クライアントが任意のソースから受信するメッセージ数」を制限します。制限に達すると、QoS 0 メッセージは破棄され、QoS > 0 は内部キューに入れられリトライがスケジュールされます。リトライ時間はリミッター設定から導出されます。

  新リミッターはメモリーセッション（`durable_sessions.enable = false`）のみサポートします。

  未指定の場合は無制限で、後方互換性を保ちます。

- [#16962](https://github.com/emqx/emqx/pull/16962) Kafka ソースのポーリング動作を改善し、レコードがない場合に空バッチを即時返すのではなく、データを待つために短時間待機するようにしました。これにより不要なポーリング遅延が減り、Kafka コンシューマーが新規レコードをより安定して受信できます。

- [#17011](https://github.com/emqx/emqx/pull/17011) EMQX Tables（Rust NIF ドライバー）コネクターに `ts_column` と `ttl` 設定フィールドを追加しました。

  - `ts_column`: 自動作成テーブルのタイムスタンプカラム名（未設定時は `ts` がデフォルト）。
  - `ttl`: 自動作成テーブルの有効期限ヒント（例: `3 days`）。

  これらは基盤の `greptimedb-ingester-erlnif` ドライバー（0.1.8 以降）で既にサポートされており、EMQX Tables コネクター設定で公開されました。

- [#17025](https://github.com/emqx/emqx/pull/17025) InfluxDB データベースのヘルスチェックおよび認証情報検証方法を変更しました。

  もはや `SHOW DATABASES` を実行してチェックしません。これは一部の監査システムで誤検知される可能性がありました。

  詳細は [emqx/influxdb-client-erl#54](https://github.com/emqx/influxdb-client-erl/pull/54) を参照してください。

- [#17046](https://github.com/emqx/emqx/pull/17046) ルールエンジンアクション実行で処理したメッセージ総数をカウントする新しいメトリクス `actions.messages`（およびダッシュボードモニター API の対応する `actions_messages_rate`）を追加しました。

  単一アクション実行が複数メッセージのバッチを処理するため、`actions.messages` は `actions.executed` 以上となり、`actions_messages_rate` はアクションの真のメッセージスループットを反映します。

- [#17089](https://github.com/emqx/emqx/pull/17089) MQTT イングレスブリッジが、リモートブローカーが MQTT 5 サブスクリプション識別子をサポートする場合に、リモートメッセージキュー（`$queue/{name}/{bind-filter}`）からの消費をサポートするようになりました。サブスクリプション識別子が利用できない場合はキューサブスクリプションが拒否され、リモートブローカーが受け入れない場合は通常のトピックサブスクリプションが識別子なしで自動リトライされます。

- [#17104](https://github.com/emqx/emqx/pull/17104) 集約アップロードアクション（Azure Blob Storage、Amazon S3、GCS、Snowflake、S3 Tables）におけるブロブ名テンプレートに日付パートのプレースホルダーを追加しました。プレースホルダーは集約開始時刻に対してレンダリングされ、デフォルトはUTCです。これにより、Spark、Databricks、Synapseで直接利用可能なHiveパーティション形式（例：`year=2025/month=04/day=22/hour=07/...`）のオブジェクトレイアウトが可能になります。

  対応プレースホルダー：

  - `${datetime.YYYY}`
  - `${datetime.MM}`
  - `${datetime.DD}`
  - `${datetime.hh}`
  - `${datetime.mm}`
  - `${datetime.ss}`
  - `${datetime.DOY}`（年内の日数）

  各プレースホルダーは明示的なタイムゾーンをプレフィックスとして付与可能です：

  - `utc`（デフォルト）：例 `${datetime.utc.YYYY}`
  - `local`（EMQXノードのシステムタイムゾーン）：例 `${datetime.local.YYYY}`

- [#17120](https://github.com/emqx/emqx/pull/17120) `GET /clients_v2` に新しいクエリ文字列フィルターオプション `node` を追加しました。指定すると、指定されたノード名に接続中のオンラインクライアントと、最後にそのノードに接続していた切断済みクライアントが返されます。

- [#17136](https://github.com/emqx/emqx/pull/17136) InfluxDBコネクターに `ping_with_auth` オプションを追加しました。有効にすると、認証が必要なInfluxDB互換サービスのヘルスチェックに設定された認証情報が含まれます。また、InfluxDBコネクター／アクションで `write_syntax` リテラルやMQTTペイロードからの値を書き込む際にUnicodeテキストを保持する問題を修正しました。

- [#17165](https://github.com/emqx/emqx/pull/17165) アクションに対して `resource_opts.dispatch_strategy` オプションを追加しました。

  新しいオプションのデフォルトは `per_clientid` で、従来のバッファワーカーディスパッチ動作を維持します。`random` に設定すると、明示的な `pick_key` がないクエリはランダムなディスパッチキーを使用し、少数のクライアントが大量のメッセージをパブリッシュする際に複数のバッファワーカー間でトラフィックを分散できます。

- [#17170](https://github.com/emqx/emqx/pull/17170) [#17282](https://github.com/emqx/emqx/pull/17282) [#17297](https://github.com/emqx/emqx/pull/17297) MQTTブリッジコネクターおよびCluster Link設定に `tcp_opts`（`nodelay`、`sndbuf`、`recbuf`、`buffer`、`keepalive`、`delay_send`、`active_n`）を追加し、アウトバウンドMQTTクライアントのTCPソケットを接続ごとに調整可能にしました。未設定のフィールドはOS／`gen_tcp`のデフォルトを維持します。`delay_send`（デフォルトはオフ）は小さな書き込みをまとめてスループットを向上させる代わりに、わずかなレイテンシ増加を伴います。

- [#17245](https://github.com/emqx/emqx/pull/17245) MQTT Disk-Queueブリッジプラグインの設定UIに中国語と英語の翻訳をダッシュボードに追加しました。

#### クラスターリンク

- [#17221](https://github.com/emqx/emqx/pull/17221) MQTTメッセージ転送のクラスターリンク診断を改善しました。

  メッセージ転送接続に接続問題が発生した場合、リンクリソースのステータスおよび対応するアラームに切断理由が含まれるようになり、設定問題の特定が容易になりました。

#### デプロイメント

- [#17079](https://github.com/emqx/emqx/pull/17079) Helmチャートに `service.wsEnabled` オプションを追加しました。MQTT WebSocketリスナーが無効の場合にws/wssサービスポートのエントリを抑制します。既存の動作を維持するためデフォルトは `true` です。

### バグ修正

#### コアMQTT機能

- [#16779](https://github.com/emqx/emqx/pull/16779) 不正な最初のパケットの処理を改善し、無効なCONNECTパケットとして分類し、ログにより良いプロトコルヒントを追加しました。

- [#16781](https://github.com/emqx/emqx/pull/16781) 保持メッセージが利用不可の場合のCONNECT検証を修正しました。

  `mqtt.retain_available` が `false` の場合、Will Retainが設定されたCONNECTパケットは正しく拒否され、CONNACK理由は `Retain not supported (0x9A)` となります。

- [#16783](https://github.com/emqx/emqx/pull/16783) MQTT v5のSUBSCRIBE検証における `Subscription-Identifier` の上限を修正しました。

  EMQXはMQTT仕様で定義された最大有効値 `268435455`（0x0FFFFFFF）を受け入れます。

- [#16847](https://github.com/emqx/emqx/pull/16847) メッセージ変換式で非ASCIIのUnicode文字列を使用した際のクラッシュを修正しました。

- [#16874](https://github.com/emqx/emqx/pull/16874) DS Raftに基づくDurable Storageが、クラスターリーダーシップの急激な変更後に新しいメッセージを受け付けなくなる稀な問題を修正しました。復旧にはノード再起動が必要でした。

- [#16876](https://github.com/emqx/emqx/pull/16876) ログメッセージ `msg_publish_not_allowed` を `msg_not_routed_to_subscribers` に変更しました。

- [#16974](https://github.com/emqx/emqx/pull/16974) EMQX 6.1.1で、保持メッセージを含むトピックフィルターにサブスクライブしたセッションが、再開や引き継ぎ時に再サブスクライブなしで受信済みメッセージを再度受け取っていた問題を修正しました。現在は明示的な再サブスクライブなしでは保持メッセージの反復が停止します。

- [#17139](https://github.com/emqx/emqx/pull/17139) 保持メッセージサブシステムの実行時スイッチとして `retainer.enable` を復元しました。

  これにより、保持メッセージのストレージを無効にしつつ、MQTT保持メッセージプロトコルサポートを有効に維持可能になり、`mqtt.retain_available` によるプロトコルレイヤでの保持パブリッシュ拒否に依存しなくなります。

- [#17172](https://github.com/emqx/emqx/pull/17172) クライアントが切断直前に送信したPUBACKなどのMQTTパケットが、接続プロセスの送信待ちメッセージが残っている場合に失われる問題を修正しました。接続プロセスはシャットダウン前に正しくメールボックスを排出し、ソケットクローズ後も受信パケットを処理します。

- [#17175](https://github.com/emqx/emqx/pull/17175) Streamsから配信されるメッセージに、ストリームサブスクリプションのSubscription Identifierなどのサブスクリプションオプションが適用されていなかった問題を修正しました。

- [#17353](https://github.com/emqx/emqx/pull/17353) `socket` TCPバックエンドで、クライアント接続が繰り返し送信輻輳した際にアウトバウンドMQTTパケットが誤った順序で送信される可能性があった問題を修正しました。このシナリオは実際には非常に稀です。

- [#17383](https://github.com/emqx/emqx/pull/17383) セッション引き継ぎ後、ダッシュボードおよびREST APIで表示されるチャネル情報（`mqueue_len`、`inflight_cnt`）が、引き継ぎリプレイ完了直後に即時更新されるようになりました。以前は15秒ごとの統計更新まで待っていました。

#### ルールエンジン

- [#16699](https://github.com/emqx/emqx/pull/16699) 以前は特定の競合状態で以下のような長く難解なログが出力されることがありました：

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

  現在はデバッグに役立つより意味のある情報を出力します。

- [#16780](https://github.com/emqx/emqx/pull/16780) `type` フィールドが欠落した認可ソース検証で内部エラーが発生する問題を修正しました。

  今後はこのケースで明確な `BAD_REQUEST` バリデーションエラーを返します。

- [#16796](https://github.com/emqx/emqx/pull/16796) コネクターアクションにおける複数行SQL文の処理を修正しました。

- [#17211](https://github.com/emqx/emqx/pull/17211) ドキュメントに記載されていたが実際のデータに含まれていなかった `$events/client/connack` ルールイベントに `connected_at` フィールドを追加しました。

#### データ統合

- [#16936](https://github.com/emqx/emqx/pull/16936) 集約モードのAzure Blob Storageアクションのヘルスチェックが、コンテナ内のブロブ数が多すぎる場合にタイムアウトする問題を修正しました。

- [#16955](https://github.com/emqx/emqx/pull/16955) Kafkaプロデューサーアクションの誤検知ヘルスチェック警告ログを排除しました。

  Kafkaプロデューサーが長時間アイドルするとKafkaが接続を切断することがあり（通常10分）、そのタイミングでヘルスチェックが行われると「not_all_kafka_partitions_connected」の誤警告が発生していました。

- [#16972](https://github.com/emqx/emqx/pull/16972) HTTPおよびGCP PubSubアクションで、理由が `closing` の一時的接続エラーを回復可能なエラーとして扱うように修正し、ログのノイズを削減しました。

- [#17001](https://github.com/emqx/emqx/pull/17001) リモートブローカーがMessage Queue（mq）機能を有効にしている場合に、MQTTソースが `$queue/` サブスクリプションからメッセージを受信できない問題を修正しました。

  原因はMQTTブリッジのイングレスがキューサブスクリプションのメッセージをルーティングするために必要なMQTT v5 Subscription-IdentifierプロパティがPUBLISHパケットに含まれていなかったことです。

- [#17068](https://github.com/emqx/emqx/pull/17068) `ssl.verify` が `verify_none` で証明書ファイルパスが空の場合のEMQX Tables TLSコネクター起動問題を修正し、Rust NIF TLS検証の伝播をコネクター設定に合わせました。

- [#17084](https://github.com/emqx/emqx/pull/17084) MQTTソースの問題を修正しました。コネクターが `clean_start = false` を使用し、メッセージを含むセッションで再接続した場合、これらのメッセージがルールアクションをトリガーしませんでした。

- [#17111](https://github.com/emqx/emqx/pull/17111) PostgreSQLコネクターのプリペアドステートメント無効モードでのクエリ実行を修正しました。以前は同時クエリが混在しエラーを引き起こしていました。

- [#17113](https://github.com/emqx/emqx/pull/17113) RocketMQコネクターの分離を修正しました。設定ミスや到達不能なRocketMQコネクターが同一ノード上の他のコネクターを不安定化させなくなりました。以前は到達不能なブローカーのコネクターが共有クライアントスーパーバイザーを最大60秒停止させ、他のコネクターが `resource_health_check_timed_out` でフラップし、ダッシュボード操作がハングしていました。

  デフォルトのTCP/TLS接続タイムアウトも60秒から10秒に短縮され、設定ミスのサーバーが迅速に失敗として検出されるようになりました。

- [#17180](https://github.com/emqx/emqx/pull/17180) 高負荷時にMongoDBプロセスへのタイムアウト呼び出しが回復不能エラーと解釈され再試行されなかった問題を修正しました。現在はこのようなイベントでもメッセージは再試行されます。

- [#17216](https://github.com/emqx/emqx/pull/17216) Timescale/PostgreSQLアクションで、引用符付きJSON数値文字列が `FLOAT` カラムにマッピングされた場合にデータベース接続プロセスがクラッシュする問題を修正し、構造化された不正パラメーターエラーを報告するようにしました。

- [#17250](https://github.com/emqx/emqx/pull/17250) Redis SentinelコネクターでRedisデータノードとSentinelノードの認証設定を分離してサポートするように修正しました。

- [#17293](https://github.com/emqx/emqx/pull/17293) Parquetファイル書き込み時に、必須キーを含むオブジェクトの値が `undefined` または `null` の場合にエラーを発生させず破損ファイルを書き込んでいた問題を修正しました。

- [#17303](https://github.com/emqx/emqx/pull/17303) Kafkaクライアントライブラリをアップグレードしました：`brod` を4.5.2から4.5.4、`wolff` を4.1.9から4.1.10へ。

  主な修正点：

  - `brod`：Kafka接続の再認証時の競合状態を修正（`kafka_protocol` 4.3.4経由）。
  - `wolff`：高メモリ負荷制御（`drop_if_highmem`）下で、プロデューサーがインフライトデータに枯渇しないよう最小バッファ予約を維持し、予約超過分のみをドロップ。

- [#17343](https://github.com/emqx/emqx/pull/17343) クラスター設定のレプリケーションバグを修正しました。`file` タイプの認可ソースを含むデータバックアップのインポートや `emqx ctl conf load` / `PUT /api/v5/configs` によるHOCON設定の読み込みで、ピアノードが `cluster_rpc_apply_failed` / `failed_to_read_acl_file` エラーで遅延する問題です。

  インポーターはACLファイルをローカルに書き込み、インラインの `rules` を `path` に置き換えてクラスターに配布していました。ピアノードはそのファイルを持たず適用できませんでした。現在は `rules` をインラインのままにし、各ピアが複製された内容からACLファイルを独自に書き込みます。

- [#17347](https://github.com/emqx/emqx/pull/17347) RocketMQクライアント依存関係を `v0.7.2` にアップグレードし、非同期プロデューサーリクエストのメモリ増加問題を修正しました。

- [#17439](https://github.com/emqx/emqx/pull/17439) ストレージアカウントにコンテナが多すぎる場合にAzure Blob Storageコネクターのヘルスチェックがタイムアウトまたは大きな帯域幅コストを発生させる問題を修正しました。#16935の補完修正です。

- [#17450](https://github.com/emqx/emqx/pull/17450) `mode=node` で `/prometheus/data_integration` Prometheusエンドポイントが500エラーを返す問題を修正しました。この問題は、ActionsとConnectorsの設定が手動で編集され不整合があり、存在しないコネクターを持つアクションがある場合にのみ発生しました。

#### クラスター

- [#17132](https://github.com/emqx/emqx/pull/17132) 複製ノードでトピックメトリクスの追加・削除が失敗し、`cluster_rpc_apply_failed` アラームが発生しクラスターRPCレプリケーションが停止する問題を修正しました。重複追加や欠落削除はイニシエーター側で拒否され、複製側は冪等的に適用されます。

- [#17182](https://github.com/emqx/emqx/pull/17182) emqx-OTPを27.3.4.2-8に更新しました。これがないとEMQX起動時にMriaアプリの起動がクラスター未接続で停止する可能性があります。

- [#17214](https://github.com/emqx/emqx/pull/17214) Cluster Linkのメッセージ転送MQTTクライアントの切断イベントに関する難解なエラーログを削除し、トラブルシューティングに十分な文脈を持つユーザーフレンドリーなメッセージに置き換えました。以下のようなエラーは今後表示されません：

  ```
  2026-05-06T03:00:48.738654+00:00 [error] [PoolWorker] unexpected info: {disconnected,141,#{}}
  ```

- [#17218](https://github.com/emqx/emqx/pull/17218) `bin/emqx` および `bin/emqx_ctl` の呼び出しが稼働中ブローカーで `nodeup`/`nodedown` イベントをトリガーし、誤解を招く `cm_registry_node_down` 警告をログに出していた問題を修正しました。これらスクリプトが起動する一時的なヘルパーノードは隠しErlangノードとして登録されます。

- [#17269](https://github.com/emqx/emqx/pull/17269) ネットワークパーティション後のクラスター回復を改善しました。

  - 以前は複製ノードに接続されたクライアントの一部がグローバルレジストリから失われ、引き継ぎ時の不整合やダッシュボードの誤情報を引き起こしていました。

    この修正でネットワークパーティション回復時に既存クライアントを再登録するバックグラウンドプロセスを追加し、「Broker is recovering after a network partition」アラームを追加しました。

  - 重複するネットワークパーティションを自動回復する新しいクラスター自動修復アルゴリズムを導入しました。

- [#17342](https://github.com/emqx/emqx/pull/17342) エクスポートされた `cluster.hocon` に部分的な `node` セクションが含まれている場合に、クラスター設定インポートが「required_field: node.cookie」スキーマチェックエラーで失敗する問題を修正しました。読み取り専用ルート（`node`、`rpc`）はデータインポートに含まれないため、インポート前に削除し、実行中ノードの値を検証に使用します。

- [#17348](https://github.com/emqx/emqx/pull/17348) クラスター内のノード間で同じ実効設定にもかかわらず生の設定表現が異なる場合に、`emqx ctl conf cluster_sync status` の診断が騒がしく誤解を招く問題を修正しました。

  コマンドは実効設定の変更に対応しない生の表現差分を抑制し、実効設定が不整合な場合のみ警告します。また、一方のノードにのみ存在する生設定キーでクラッシュしないようにしました。

  また、アクション、ソース、ブリッジ、ルールメタデータの `created_at` と `last_modified_at` のタイムスタンプのみの差分を無視します。データインポートや起動時設定読み込みで一部ノードのみ生成日時が更新される場合があります。

- [#17349](https://github.com/emqx/emqx/pull/17349) 応答がないターゲットクラスターへのルートレプリケーションが詰まった場合のCluster Linkの応答性を改善しました。該当するCluster Linkの削除がやや早く完了します。

- [#17382](https://github.com/emqx/emqx/pull/17382) クラスターがネットワークパーティションを経験した際に発生する可能性のあるグローバルチャネルレジストリの破損を修正しました。

- [#17424](https://github.com/emqx/emqx/pull/17424) ネットワークパーティション後のMnesia自動修復で、同一クライアントIDの重複または古いグローバルセッションレジストリエントリが残るリークを修正しました。

  廃棄および引き継ぎキックRPCハンドラーは、対象プロセスが存在しない場合にレジストリ行を削除し、接続パスの登録スロットルはトゥームストーン行（ローカルチャネル状態なし）を認識して再利用可能にします。

- [#17432](https://github.com/emqx/emqx/pull/17432) 同時のCluster Link APIリクエストが成功または未検出ではなく一般的なエラー応答を返す問題を修正しました。

- [#17469](https://github.com/emqx/emqx/pull/17469) アクティブなCluster Linkの有効化・無効化時に以下のような警告が出る問題を修正しました。

  ```
  [warning] tag: RESOURCE, msg: handle_resource_metrics_failed, reason: {badkey, matched}, event: matched, ...
  ```

#### アクセス制御

- [#16805](https://github.com/emqx/emqx/pull/16805) 動的ACL判定のための認可フック結果が認可キャッシュ保存をオプトアウトできるように対応しました。

- [#17045](https://github.com/emqx/emqx/pull/17045) パスワードなしのCONNECTパケットでパスワードベース認証バックエンドが接続を即拒否せず、認証チェーンを継続するよう修正しました。

  以前はパスワードなしで接続すると、最初のパスワードベース認証器（組み込みDB、MySQL、PostgreSQL、MongoDB、Redis、LDAP）がエラーを返し、後続の認証器が試行されませんでした。

- [#17064](https://github.com/emqx/emqx/pull/17064) `/authentication/:id/users` RESTエンドポイントの認可ギャップを修正し、名前空間管理者が `ns` クエリパラメーターや `namespace` ボディフィールドを省略してグローバルまたは他テナントの名前空間のユーザーを一覧・作成できないようにしました。非グローバル名前空間の認証ユーザーは `is_superuser` に設定できず、そのようなユーザーの作成・更新リクエストは拒否され、テナントMQTTクライアントに対して明示的なACLルールが常に適用されます。

- [#17100](https://github.com/emqx/emqx/pull/17100) OIDC SSOログインで、IDプロバイダーが `+json` 構造化シンタックスサフィックスを持つ `Content-Type`（例：`application/jwk-set+json; charset=utf-8`）のJWKSレスポンスを返した場合に `provider_not_ready` で失敗する問題を修正しました。これらのレスポンスは有効なJWKSコンテンツとして受け入れられます。

- [#17122](https://github.com/emqx/emqx/pull/17122) ダッシュボードのRBACチェックを修正し、URLエンコードされたユーザー名（メールアドレスなど）を持つSSOユーザーのビューワーセルフサービスMFA無効化リクエストが、`force_mfa` 無効時に正しく動作するようにしました。

- [#17140](https://github.com/emqx/emqx/pull/17140) EMQXがHTTP経由でDERエンコードされた証明書失効リスト（CRL）（`Content-Type: application/pkix-crl`、RFC 5280 §5準拠）を取得した際に無音で失敗する問題を修正しました。

  以前はPEMエンコードのみをデコードし、DERはゼロ件のCRLとして扱いキャッシュされ、`enable_crl_check = true` リスナーのTLSハンドシェイクが `bad_crls, no_relevant_crls` で失敗し、原因を示すログがありませんでした。

  現在はPEMとDERの両方をデコードし、どちらでもない場合はURL付きの警告ログを出力します。

- [#17171](https://github.com/emqx/emqx/pull/17171) 名前空間管理者が自身のアカウントのMFAを有効化・無効化できないRBAC問題を修正しました。

  名前空間管理者は他のダッシュボードユーザーのMFA設定管理は引き続き制限されます。

- [#17177](https://github.com/emqx/emqx/pull/17177) ダッシュボードで作成されたREST APIキーを、APIキー名から派生させるのではなくランダムに生成するように変更しました。

- [#17223](https://github.com/emqx/emqx/pull/17223) TCPパススループロキシ（例：GCP TCP Proxy NLB、AWS NLB）をSSLリスナーの前に配置し、`proxy_protocol = true` の場合にクライアント証明書が認証やルールイベントに渡らない問題を修正しました。TLSハンドシェイクは成功し証明書は存在していましたが、認証バックエンドやACLルール、関数で正しく利用できるようになりました。

- [#17330](https://github.com/emqx/emqx/pull/17330) `proxy_protocol` 有効なTCPおよびSSLリスナーのPROXY Protocol v2 TLVパーサーを強化しました。以前は宣言長がバッファを超過するTLVがストリームを途中で切り捨て、後続フィールドを破棄していました。現在は不正なTLVストリームは警告ログ付きで接続拒否され、部分的に解析されたPROXYヘッダーを受け入れません。

- [#17428](https://github.com/emqx/emqx/pull/17428) プロバイダーの `.well-known/openid-configuration` レスポンスに `Cache-Control` ヘッダー（例：`max-age=0`、Kanidmで観測）を含む場合にダッシュボードのOIDC SSOがクラッシュし、OpenIDプロバイダー検出が完了しない問題を修正しました。クラッシュによりOIDCスーパーバイザーが再起動予算を使い果たし、設定再保存なしにSSOが復旧不能になっていました。キャッシュコントロールパーサーを寛容にし、ワーカーが致命的クラッシュしないようにし、スーパーバイザーは1分間に複数回の再起動を許可し、一時的な失敗をクリーンにリトライします。

#### ゲートウェイ

- [#17141](https://github.com/emqx/emqx/pull/17141) CoAP接続モードのトークン引き継ぎを修正し、再接続するUDP/DTLSクライアントが有効なトークンで再開できるようにし、不正なトークン／クライアントID組み合わせは拒否されます。また、CoAP引き継ぎ接続フック実行前に必要な接続情報フィールドが存在することを保証しました。

- [#17258](https://github.com/emqx/emqx/pull/17258) MQTT-SNゲートウェイで、同一セッションに対して2回目のCONNECTパケットを送信したクライアントが接続プロセスクラッシュする問題を修正しました。ゲートウェイはDISCONNECTで応答しセッションを正常に閉じます。

- [#17287](https://github.com/emqx/emqx/pull/17287) MQTT-SNクライアントが接続やWill状態で予期しないパケットを受信した際のクラッシュを修正しました。接続セットアップ中の `DISCONNECT`、Willハンドシェイク完了前の `REGISTER`、Willトピック存在前の `WILLMSGUPD` が含まれます。

- [#17419](https://github.com/emqx/emqx/pull/17419) CoAPゲートウェイのオブザーブ通知が `gateway.coap.notify_type` 設定を尊重するよう修正しました。

  オブザーブ通知は現在、セッションごとに確認応答可能なインフライトウィンドウを1、全オブザーブトークンで共有される固定長の保留キュー100件を持ちます。確認応答可能通知がインフライトの場合、後続の通知はキューに蓄積され、キューが満杯になると最も古い通知が破棄され、`delivery.dropped.queue_full` がインクリメントされ、抑制された警告がログに記録されます。

  オブザーブ関係のキャンセル時には、該当トピック／フィルターおよびトークンの保留通知も削除され、ワイルドカードオブザーブフィルターを含め、クライアントがオブザーブをキャンセルした後に通知が配信されません。

#### オブザーバビリティ

- [#16842](https://github.com/emqx/emqx/pull/16842) プラグイン設定がまだピアノードに存在しない場合の騒がしい警告ログを削減しました。

  以前はノード起動時にピアからプラグイン設定を取得しようとして、全ピアが単に設定を持っていない場合でも警告をログに出していました。現在はこの無害なケースはデバッグレベルで記録され、本当のエラー（RPC失敗、タイムアウト）のみ警告として残ります。

- [#16843](https://github.com/emqx/emqx/pull/16843) HTTPヘッダーとクエリ文字列パラメーターがプラグインAPIハンドラーに渡されず、空のヘッダーや欠落したクエリパラメーターとなっていた問題を修正しました。

- [#16863](https://github.com/emqx/emqx/pull/16863) 既に期限切れのリクエストに対する非同期応答を受信した際に警告ログを追加しました。

- [#16868](https://github.com/emqx/emqx/pull/16868) REST API認証エラーメッセージを改善し、プログラムクライアントがベアラートークンの繰り返しログインではなくAPIキー（Basic認証）を使用するよう誘導します。エラー応答に `api_key.bootstrap_file` 設定オプションと永続APIキー作成用の `POST /api_key` エンドポイントを記載しています。

- [#16879](https://github.com/emqx/emqx/pull/16879) 監査ログDBキャッシュサイズの主要設定キーとして `log.audit.cache_size` を追加し、後方互換のために `log.audit.max_filter_size` を維持しました。

- [#16890](https://github.com/emqx/emqx/pull/16890) ExHookの問題を修正し、再接続リロード成功時に同じサーバー名が重複して実行中リストに追加され、コールバックが繰り返しディスパッチされる問題を解消しました。

- [#16939](https://github.com/emqx/emqx/pull/16939) 組み込みデータベース認証器で、デフォルトのブートストラップファイルパスが設定されているがファイルが存在しない場合に警告ログを出さないよう修正しました。

- [#16956](https://github.com/emqx/emqx/pull/16956) クライアント接続終了時のログレベルを、理由が `emsgsize`（受信パケットが `mqtt.max_packet_size` を超過）であれば情報レベルから警告レベルに引き上げました。

- [#17002](https://github.com/emqx/emqx/pull/17002) `minirest` ライブラリをバージョン1.4.12に更新しました。このバージョンは、EMQX APIが `204 No Content` ステータスラインで不正な `content-length` ヘッダーを出力しAPIレスポンスが不正になるバグを修正しています。

- [#17024](https://github.com/emqx/emqx/pull/17024) ダッシュボードHTTPリスナーがバインドアドレスがIPv6の場合に自動的にIPv6を使用するようになり、明示的に `inet6 = true` を設定する必要がなくなりました。

- [#17054](https://github.com/emqx/emqx/pull/17054) `GET /api/v5/configs?key=...` が `Accept: application/json` で不完全なデータを返す問題を修正しました。

  以前はJSONレスポンスが `key` クエリパラメーターを無視し、常に固定のルート設定サブセットを返していました（`multi_tenancy` などのキーを含まない）。現在はJSONレスポンスでもhocon（text/plain）レスポンスと一貫して `key` パラメーターを尊重します。

- [#17118](https://github.com/emqx/emqx/pull/17118) マルチテナンシーリストエンドポイント（`/mt/ns_list`、`/mt/ns_list_details`、`/mt/managed_ns_list`、`/mt/managed_ns_list_details`、`/mt/ns/{ns}/client_list`）のページネーションを改善しました：

  - RFC 8288準拠の `Link: <?...>; rel="next"` レスポンスヘッダーを追加。次ページがある場合はクエリのみのURI参照を含み、無ければ現在のレスポンスが最終ページと判別可能です。これにより、ページが完全（`len(results) == limit`）であっても追加リクエストなしに「データなし」と区別できます。
  - 既存の排他的カーソル（`last_ns`、`last_clientid`）に加え、包括的なキーセットカーソル（`first_ns`、`first_clientid`）を追加しました。包括的カーソルは正確な一致検索（例：`?first_ns=foo&limit=1`）をサポートし、ページネーション中のLinkヘッダーで維持可能です。両者は同時指定不可で、両方指定時はHTTP 400を返します。

- [#17134](https://github.com/emqx/emqx/pull/17134) 6.2.0以前に作成されたクライアントIDおよびユーザー名の正規表現禁止クライアント一覧APIで `invalid json term` エラーが返される問題を修正しました。古いリリースからデータベースに保持されていたコンパイル済み正規表現を、レスポンスシリアライズ時に元のパターン文字列に戻すようにしました。

- [#17227](https://github.com/emqx/emqx/pull/17227) クラスター設定ファイル保存エラーでファイル名と根本原因を明示するようにしました。

  `cluster.hocon`（またはそのディレクトリ）が読み取り専用、変更不可、または書き込み不可（例：コンテナに読み取り専用マウント）で、ダッシュボードやREST APIから設定変更すると、以前は不透明なHTTP 400（`{config_update_crashed,{badmatch,{error,ebusy}}}`）を返し、ファイル名を示さないクラッシュログのみが出ていました。

  現在は：

  - 実際のファイルパスと理由（`eacces`、`eperm`、`ebusy`など）を含む `failed_to_save_conf_file` ログを出力し、運用者向けの原因ヒントも記載。
  - ダッシュボードで原因が分かるようにファイル名と理由を含む構造化HTTP 400レスポンスを返します。

  一時ファイル書き込み失敗時（例：読み取り専用ディレクトリ）も、以前はHTTP 200を返していましたが、現在は正しく失敗を報告します。

- [#17246](https://github.com/emqx/emqx/pull/17246) `jose` ライブラリを1.11.10から1.11.12にアップグレードし、最新OTPリリース向けのECおよびEdDSA鍵修正を取り込みました。

- [#17247](https://github.com/emqx/emqx/pull/17247) プラグインのREST APIコールバックがクラッシュまたはタイムアウトした際に、失敗したAPIメソッドとパス、設定されたタイムアウトをログに記録し、混在トラフィックログで問題の呼び出しを特定可能にしました。タイムアウトは警告ログ（エラーではなく）で、正当な長時間処理が必要な場合に設定を上げるべき `plugins.api_endpoint.timeout` キーへのヒントを含みます。

- [#17254](https://github.com/emqx/emqx/pull/17254) コンテナ内のメモリ使用量報告を改善しました。ブローカーはcgroup v2、cgroup v1、ホストの `/proc/meminfo` から最も制約の厳しいメモリ値を選択します（非ゼロの最小合計値を優先、使用率が大きい方が優先）。以前はcgroup制限の厳しいコンテナでホストビューが70%以上を示したり、その逆が起きたり、cgroupにメモリ制限が設定されていない場合に使用率が約0%になる誤解を招く値がありました。過負荷保護閾値と `Memory used` メトリクスは実際にプロセスを制約する制限を反映します。

- [#17319](https://github.com/emqx/emqx/pull/17319) `GET /api/v5/schemas/{hotconf,actions,connectors}` が `Content-Type: application/json` でレスポンスを返すようになりました。以前はレスポンスボディは有効なJSONでしたがヘッダーが `text/plain; charset=utf-8` で、コンテンツタイプでディスパッチするクライアントが動作しませんでした。

- [#17406](https://github.com/emqx/emqx/pull/17406) 名前空間管理者が開始したトレースでキャプチャされるイベントは、その管理者の名前空間に限定されるようになりました。対象はトピック、IPアドレス、クライアントIDタイプのトレースです。ルールIDタイプは既にこの動作でした。

- [#17473](https://github.com/emqx/emqx/pull/17473) プラグインのErlangアプリケーションが他の実行中アプリケーションに依存しているため停止できない場合のログレベルを警告から情報に引き下げました。これはプラグインアンロード時の予期される非アクション状態であり、警告を発生させません。

#### プラグイン

- [#16904](https://github.com/emqx/emqx/pull/16904) 同一プラグインの複数バージョンを同時に有効化または起動できないようにしました。新しいバージョンが有効化されると、古いバージョンは自動的に無効化され、管理APIアクションは別バージョンがアクティブな場合に成功ではなく明確なエラーを返します。

#### デプロイメント

- [#16901](https://github.com/emqx/emqx/pull/16901) RHEL 9.6 LTS向けRPMパッケージのOpenSSL依存関係を修正しました。RHEL 9.7以降は `openssl >= 3.5.1`、それ以前のRHEL 9は `openssl >= 3.0.7` に固定しました。

- [#17311](https://github.com/emqx/emqx/pull/17311) コンテナのホスト名が解決できない場合のDocker起動を修正しました。エントリポイントはノード名自動生成前にインターフェイスのIPアドレスにフォールバックし、ノードホストが判別できない場合は明確なエラーで失敗します。

- [#17369](https://github.com/emqx/emqx/pull/17369) ダッシュボードリスナーのデフォルト設定（`http.bind` とプレースホルダーのHTTPS `ssl_options`）をユーザー編集可能な `etc/emqx.conf` から配布済みの `etc/base.hocon` に移動しました。以前はハードコードされた `emqx.conf` ブロックが再起動時にデフォルトの自己署名証明書へのランタイム更新を静かに元に戻していました。ダッシュボード、REST API、`emqx_acme` プラグインの自動HTTPS設定によるランタイム更新は再起動後も正しく保持されます。

- [#17504](https://github.com/emqx/emqx/pull/17504) コマンドラインが端末幅より長い場合に `bin/emqx` が稼働中ノードを検出できない問題を修正しました。プロセス検出呼び出しを `ps -ef` から `ps -efww` に変更し、長い `-root <path>` 引数の切り捨てを防止し、稼働中のEMQXプロセスを確実に検出します。

## 6.1.1

*リリース日: 2026-02-27*

EMQX 6.1.1にアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化

#### コアMQTT機能

- [#16637](https://github.com/emqx/emqx/pull/16637) セッション引き継ぎ時の保持メッセージ配信を改善しました。以前はワイルドカードサブスクリプションの保持メッセージ配信中にセッションが引き継がれるとプロセスが再起動し、メッセージが重複していました。EMQXは前セッションの最後に確認済みメッセージから配信を再開し、重複を大幅に削減します。

#### Durable Storage

- [#16704](https://github.com/emqx/emqx/pull/16704) RocksDBストレージシャードのディスク空間事前割り当てを最適化しました。以前は各Durable Storageシャードが大量のディスク空間を事前割り当てており、特に16シャードのデフォルト設定でストレージ消費が大きかったです。EMQXは積極的な事前割り当てを抑制し、Durable Storageデータベースの初期ディスクフットプリントを削減します。

#### メッセージキューおよびストリーム

- [#16551](https://github.com/emqx/emqx/pull/16551), [#16714](https://github.com/emqx/emqx/pull/16714) メッセージストリームとメッセージキューのサブスクリプションインターフェースを改良しました。

  - **名前付きストリーム：** ユーザーは `$stream` プレフィックスを使用し、名前を指定してサブスクライブする必要があります。構文は `SUBSCRIBE $stream/<name>/<topic_filter>` または既存ストリームの場合は `SUBSCRIBE $stream/<name>` です。消費開始位置はユーザーサブスクリプションプロパティ `stream-offset` で定義します。
  - **名前付きキュー：** 同様にメッセージキューは `$queue` プレフィックスを使用します。サブスクリプションは名前を指定し、構文は `SUBSCRIBE $queue/<name>/<topic_filter>` または既存キューの場合は `SUBSCRIBE $queue/<name>` です。
  - **命名規則：** 名前は英数字、アンダースコア、ハイフン、ドットに制限されます。既存の名前なしエンティティは自動的にトピックフィルターを名前として採用し（先頭に `/` を付加）、名前付きに移行します。
  - **互換性：** 旧インターフェースの `$q`（v6.0.0）および `$s`（v6.1.0）は非推奨ですが互換性のため残ります。メッセージキュー有効時は `$queue` プレフィックスを標準共有サブスクリプションに使用できません。

- [#16820](https://github.com/emqx/emqx/pull/16820) メッセージキューおよびメッセージストリーム管理APIの短縮APIパスエイリアス `/queues/*` と `/streams/*` を追加しました。

  以前の `/message_queues/*` と `/message_streams/*` パスは後方互換のため残りますが、APIドキュメントには表示されません。

#### ゲートウェイ

- [#16719](https://github.com/emqx/emqx/pull/16719) CoAPおよびLwM2MゲートウェイにBlock-Wise Transferサポートを追加しました。

  - `enable`、`max_block_size`、`max_body_size`、`exchange_lifetime` のブロックワイズ設定を追加。
  - 大きなブロックワイズメッセージ向けに `POST /gateways/coap/clients/:clientid/request` とLwM2Mダウンリンク処理を改善。

- [#16736](https://github.com/emqx/emqx/pull/16736) <!-- PR #16220, #16596, #16609, #16619, #16627, #16655 から移植 --> JT/T 808ゲートウェイの機能とプロトコルサポートを強化しました。

  - 不明メッセージを透過的に転送する `jt808.frame.parse_unknown_message` オプションを追加。
  - JT/T 808プロトコル2019年版をサポート。
  - JT/T 808ゲートウェイのGBK文字エンコーディングをサポート。

    JT/T 808プロトコルはSTRING型フィールドにGBKエンコーディングを指定しています。新しい `frame.string_encoding` 設定オプションを追加：

    - `utf8`（デフォルト）：文字列をそのまま通過（後方互換）
    - `gbk`：デバイスからのGBK文字列をMQTT用にUTF-8に変換、MQTTからデバイスへUTF-8をGBKに変換

    これにはナンバープレート、運転手名、テキストメッセージ、地域名、クライアントパラメーターなどの文字列フィールドが含まれます。

    MQTTペイロードは常にUTF-8エンコーディングを使用します。

  - JT/T 808ゲートウェイのダウンリンクメッセージでカスタム `msg_sn` をサポート。

    ダウンリンクMQTTメッセージペイロードのヘッダーに `msg_sn` フィールドがある場合、ゲートウェイは自動生成のチャネルシーケンス番号の代わりにその値を使用します。これにより外部システムが特定用途のメッセージシーケンス制御を可能にします。

  - CANバスIDパラメーター（0x0110〜0x01FF）に対するJT/T 808ゲートウェイのパラメーター設定（0x8103）およびクエリ応答（0x0104）メッセージ処理を修正。JSONで文字列型ではなくBYTE[8]のbase64エンコードを使用します。

  - JT/T 808 0x0702 運転手識別報告メッセージの解析を修正。

#### セキュリティ

- [#16447](https://github.com/emqx/emqx/pull/16447) 証明書管理APIに `force_delete` パラメーターを追加しました。グローバルおよび名前空間固有の証明書エンドポイントの `DELETE` メソッドでサポート：

  - `DELETE /certs/global/name/:name`
  - `DELETE /certs/ns/:ns/name/:name`

  `force_delete` が `false`（デフォルト）の場合、すべての名前空間を横断してリスナーや設定で参照されている証明書の削除を安全に防止します。`true` に設定するとこれらのチェックをスキップして即時削除します。

- [#16461](https://github.com/emqx/emqx/pull/16461) TLS 1.3のステートレスセッション再開をサポートしました。EMQXはサーバー側の状態保存なしでクライアントが安全なセッションを再開できるステートレスセッションチケットをサポートし、高頻度のクライアント再接続時のパフォーマンスとメモリオーバーヘッドを改善します。

  **設定：**

  - **グローバルシークレット：** ノード全体でセッションチケットを暗号化するための秘密鍵シードとして `node.tls_stateless_tickets_seed` を設定します。
  - **リスナー設定：** `listeners.ssl.<name>.ssl_options.session_tickets` に以下のいずれかを設定：
    - `disabled`（デフォルト）：再開無効
    - `stateless`：ステートレスチケットによる再開有効
    - `stateless_with_cert`：再開有効かつチケットにクライアント証明書情報を含む

  **重要な注意点：** チケットを発行するには、非空のグローバルシードとリスナーレベルでの有効化が両方必要です。リスナーが有効でグローバルシードがない場合、EMQXはエラーをログに出しチケットは発行されません。

#### アクセス制御

- [#16504](https://github.com/emqx/emqx/pull/16504) シングルサインオン（SSO）ユーザー作成時に、EMQXダッシュボードのユーザー名を生成するために使用されるOIDCデータソースフィールド（クレーム）を指定する新しい設定オプションを追加しました。
- [#16741](https://github.com/emqx/emqx/pull/16741) <!-- ported from PRs #16625, #16639 -->SAML SSOバックエンドにおいて、署名検証の挙動を正確に制御するための `idp_signs_envelopes` および `idp_signs_assertions` オプションを導入しました。
  - IdP証明書のフィンガープリントがメタデータから正しく抽出されず、SAML署名検証が失敗する問題を解決しました。
  - これらのオプションは後方互換性を維持するためデフォルトで `false` に設定されています。SAMLレスポンスに署名するIdPを使用している場合は、明示的に `true` に設定してください。
- [#16684](https://github.com/emqx/emqx/pull/16684) `mqtt.client_attrs_init` 式でクライアントパスワードの使用をサポートしました。これにより、接続フェーズでカスタムクライアント属性を初期化するために、パスワードを関数（例：`jwt_value`）で処理できます。
- [#16730](https://github.com/emqx/emqx/pull/16730) Redis認可に対して、EMQX v4のレガシーデータスキーマをサポートする `compatibility_mode` 設定を導入しました。
  - **有効化方法:** `compatibility_mode = v4` に設定します。
  - **レガシーマッピング:** `%u/%c` プレースホルダーを自動変換し、レガシーACLアクセス値（`1`, `2`, `3`）を `subscribe`, `publish`, `all` にマッピングします。
  - **注意:** 既存のv5設定に影響を与えないよう、デフォルトでは無効になっています。

#### データ統合

- [#16511](https://github.com/emqx/emqx/pull/16511) IoTDBデータ統合でテーブルモデルをサポートし、Apache IoTDBへのより構造化されたデータ取り込みが可能になりました。
- [#16516](https://github.com/emqx/emqx/pull/16516) 集約アップロードアクション（S3、Azure Blob Storage、Snowflake、S3 Tables対応）のパフォーマンスを追跡するための2つのメトリクスを追加しました：
  - `aggregated_upload.success`: 集約配信成功時にインクリメントされます。
  - `aggregated_upload.failure`: 集約配信失敗時にインクリメントされます。
- [#16658](https://github.com/emqx/emqx/pull/16658) EMQX Tablesコネクターのデフォルト設定とエラーハンドリングを更新しました。
  - EMQX Tablesコネクターのデフォルトサーバーポートを `80` から `4001` に変更しました。
  - SSL有効化時に `cacertfile`、`certfile`、`keyfile` が設定にない場合、より詳細なエラーメッセージを返すように改善し、トラブルシューティングを支援します。

#### ルールエンジン

- [#16524](https://github.com/emqx/emqx/pull/16524) ルールエンジンSQLのbase64エンコード・デコード関数を強化し、パディングおよびURLセーフオプションをサポートしました。

  `base64_encode` と `base64_decode` 関数は、エンコード動作を制御するオプションパラメータをサポートします：

  - **`no_padding`**: パディング文字（`=`）なしでエンコード・デコードします。パディングを除去したい場合やパディングなしの文字列をデコードする際に有効です。
  - **`urlsafe`**: URLセーフなbase64エンコード/デコードを行います。`+` を `-` に、`/` を `_` に置換し、URLで安全に使用可能にします。

  これらのオプションは単独または組み合わせて使用でき、組み合わせ時の順序は問いません。

  **ルールSQLの例:**

  パディングなしでエンコード:

  ```sql
  SELECT base64_encode(payload, 'no_padding') as encoded FROM "t/#"
  ```

  URLセーフでエンコード:

  ```sql
  SELECT base64_encode(payload, 'urlsafe') as encoded FROM "t/#"
  ```

  両方のオプションでエンコード（パディングなし＋URLセーフ）:

  ```sql
  SELECT base64_encode(payload, 'no_padding', 'urlsafe') as encoded FROM "t/#"
  ```

  URLセーフbase64をデコード:

  ```sql
  SELECT base64_decode(payload, 'urlsafe') as decoded FROM "t/#"
  ```

  パディングなしURLセーフbase64をデコード:

  ```sql
  SELECT base64_decode(payload, 'urlsafe', 'no_padding') as decoded FROM "t/#"
  ```

- [#16533](https://github.com/emqx/emqx/pull/16533) Variform式に `json_value` と `jwt_value` ヘルパー関数を追加し、ドット区切りのキー経路を使ってJSONデータやJWTトークンから値を抽出できるようにしました。

  - **`json_value(json_string, path)`**: JSONエンコードされたバイナリ文字列を解析し、ネストされた構造を辿って特定の値を抽出します。
    - *例:* `json_value(username, 'shop.floor')` は、username文字列内のネストされた `shop` オブジェクトの `floor` フィールドを抽出します。
  - **`jwt_value(jwt_string, path)`**: JWTトークンをデコードし、ペイロード内の特定のクレーム値を取得します。
    - *例:* `jwt_value(password, 'client_attrs.unitid')` は、パスワードフィールドにあるJWTからカスタムクレーム `unitid` を抽出します。

- [#16539](https://github.com/emqx/emqx/pull/16539) `spb_decode` にSparkplug Bメトリックエイリアス追跡を追加しました。ルールエンジンの `spb_decode` 関数は、Sparkplug BのBirth証明書に基づいてメトリックエイリアスを自動的に追跡・解決します。

  - **動的マッピング:** デバイスまたはエッジノード（EoN）が `DBIRTH` または `NBIRTH` メッセージをパブリッシュすると、EMQXはエイリアスと名前のマッピングを保存します。
  - **自動解決:** その後の `DDATA` または `NDATA` メッセージは、保存されたマッピングを使って元のメトリック名をペイロードに反映します。
  - **制限:** フォールバックアクションの実行環境内ではメトリックマッピングは利用できません。フォールバックアクションで未デコードのペイロードを再パブリッシュすると、メトリック名フィールドは空のままになります。

- [#16581](https://github.com/emqx/emqx/pull/16581) Sparkplug Bデータ正規化のための `spb_zip_kvs` ルールSQL関数を導入しました。

  新しいルールエンジン関数 `spb_zip_kvs` は、デコード済みSparkplug Bメッセージの構造を簡素化します。この関数は、分離された `keys` と `values` 配列を統合したキー・バリュー形式のマップに変換し、下流の統合処理を大幅に容易にします。

  **主な変換内容:**

  - `PropertySets`: `keys` と `values` フィールドを再帰的に「ジップ」し、元の配列を削除して統合マップに置換します。
  - `PropertySetLists`: `propertyset` ラッパーを除去し、変換済みPropertySetsの配列にフラット化します。
  - `DataSets`: `columns` と `rows` を単一オブジェクトに統合し、`types` や `num_of_columns` といったメタデータフィールドは削除してクリーンな出力にします。
  - その他のフィールドや値は変更しません。

  例として、以下の入力Sparkplug Bメッセージを

  ```json
  {
    "metrics": [
      {
        "properties": {
          "values": [
            {"int_value": 99},
            {
              "propertyset_value": {
                "values": [{"int_value": 999}],
                "keys": ["inner"]
              }
            },
            {
              "propertysets_value": {
                "propertyset": [
                  {
                    "values": [{"int_value": 1}],
                    "keys": ["inner1"]
                  },
                  {
                    "values": [{"int_value": 2}],
                    "keys": ["inner2"]
                  }
                ]
              }
            }
          ],
          "keys": [
            "leaf",
            "nested_prop",
            "nested_prop_list"
          ]
        }
      },
      {
        "dataset_value": {
          "num_of_columns": 2,
          "types": [7, 12],
          "rows": [
            {
              "elements": [
                {"int_value": 3},
                {"string_value": "3"}
              ]
            },
            {
              "elements": [
                {"int_value": 4},
                {"string_value": "4"}
              ]
            }
          ],
          "columns": ["col1", "col2"]
        }
      }
    ]
  }
  ```

  `spb_zip_kvs` に通すと以下のように変換されます：

  ```json
  {
    "metrics": [
      {
        "properties": {
          "nested_prop_list": {
            "propertysets_value": [
              {"inner1": {"int_value": 1}},
              {"inner2": {"int_value": 2}}
            ]
          },
          "nested_prop": {
            "propertyset_value": {"inner": {"int_value": 999}}
          },
          "leaf": {"int_value": 99}
        }
      },
      {
        "dataset_value": {
          "col2": {"elements": [{"int_value": 4}, {"string_value": "4"}]},
          "col1": {"elements": [{"int_value": 3}, {"string_value": "3"}]}
        }
      }
    ]
  }
  ```

#### REST API

- [#16718](https://github.com/emqx/emqx/pull/16718) Swagger UIでの仕様書の明確化と読みやすさ向上のため、REST API仕様を改善しました。

  これまで要約と説明が混在していましたが、要約は簡潔かつ句読点なしにし、説明に詳細を記載する形式に変更しました。

- [#16735](https://github.com/emqx/emqx/pull/16735) EMQXはプラグイン定義のHTTP APIコールバックを `/api/v5/plugin_api/{plugin}/...` パスでサポートするようになりました。

  これにより、プラグイン開発者はダッシュボードAPIサービスを通じてプラグイン固有のAPIエンドポイントを公開でき、一貫した認証およびHTTPエラー処理が可能になります。

#### オブザーバビリティ

- [#16656](https://github.com/emqx/emqx/pull/16656) `busy_port` や `long_schedule` といったシステムモニターのレポートにプロセスラベルを追加し、トラブルシューティングを容易にしました。

- [#16744](https://github.com/emqx/emqx/pull/16744) <!-- ported from PR #16324 -->HTTP API経由でパブリッシュされたメッセージのエンドツーエンドトレーシングをサポートしました。

#### パフォーマンス

- [#16413](https://github.com/emqx/emqx/pull/16413) サブスクリプション処理のパフォーマンスを改善しました。

- [#16492](https://github.com/emqx/emqx/pull/16492) アイドル時のシステムメモリ使用量をわずかに改善しました。

- [#16757](https://github.com/emqx/emqx/pull/16757) `os_mon` をデフォルトでシステム全体のメモリ統計のみ収集するように設定し、プロセスごとのメモリスキャンのオーバーヘッドを削減しました。

### バグ修正

#### コアMQTT機能

- [#16480](https://github.com/emqx/emqx/pull/16480) ピアが接続を閉じた後にWebSocket接続がクラッシュする問題を修正しました。これは中程度の負荷時に発生していました。

  ```
  crasher: initial call: cowboy_tls:connection_process/4,
  error: {{case_clause,{error,closed}},[
  {cowboy_websocket_linger,websocket_send_close,2,[{file,"cowboy_websocket_linger.erl"},{line,752}]},
  {cowboy_websocket_linger,websocket_close,3,[{file,"cowboy_websocket_linger.erl"},{line,743}]},
  {proc_lib,wake_up,3,[{file,"proc_lib.erl"},{line,340}]}
  ]}
  messages: [
  {ssl,{sslsocket,{gen_tcp,#Port<...>,...},[...]},<<130,130,27,93,145,101,251,93>>},
  {ssl_closed,{sslsocket,{gen_tcp,#Port<...>,...},[...]}}
  ], ...
  ```

- [#16515](https://github.com/emqx/emqx/pull/16515) クライアントが広告した `Maximum-Packet-Size` より大きいブローカーのメッセージを受信した際にWebSocket接続がクラッシュするバグを修正しました。

- [#16553](https://github.com/emqx/emqx/pull/16553) ディスパッチレート制限に達した際、一部の保持メッセージが配信されずスキップされる問題を修正しました。現在は、クライアントが保持トピックを巡回中にレート制限に達しても配信処理を終了せず、指数的バックオフ（最小300ms、最大10秒）で再試行し、すべてのメッセージを送信します。

  さらに、レテイナーのフロー制御に関する設定変更も導入しました：

  - `retainer.flow_control.batch_deliver_number` 設定は非推奨となりました。
  - `retainer.flow_control.batch_read_number` は `0` （無制限バッチサイズを意味していた）をサポートしなくなりました。`0` に設定された場合はデフォルトで1000メッセージに設定され、大量バッチ読み込みによるシステム不安定化を防止します。

- [#16569](https://github.com/emqx/emqx/pull/16569) 高負荷時にフラッピング検出用の `emqx_flapping` プロセスがクラッシュする稀な競合状態を修正しました。

- [#16651](https://github.com/emqx/emqx/pull/16651) シャットダウン時に既に閉じられたソケットを操作して接続プロセスクラッシュが発生する稀な問題を修正しました。高負荷時に発生し、以前は `{badmatch,{ok,{sock_error,closed}...` のエラーログが記録されていました。

- [#16675](https://github.com/emqx/emqx/pull/16675) セッションテイクオーバーや破棄時に `disconnected_at` が `connected_at` より遅く記録されるタイムスタンプ順序の問題を修正しました。

  以前は `disconnected_at` が遅れて記録され、新しいセッションの `connected_at` より後になるため、外部でのクライアントプレゼンス状態追跡が困難でした。

  現在はテイクオーバー開始時または破棄要求受信時に即座に `disconnected_at` を記録し、切断イベントが新セッションの接続時刻より常に前に来るようにしました。これにより外部状態追跡や分析の信頼性が向上します。

- [#16715](https://github.com/emqx/emqx/pull/16715) 保持された `$SYS` メッセージ（例：ブローカー/ノード識別トピック）が有効期限なしで保存され、StatefulSetのローテーション後にダッシュボードに古いノードIDが残る問題を修正しました。

  新規にパブリッシュされる保持 `$SYS` メッセージには `Message-Expiry-Interval = 3600`（1時間）が設定されます。

  既存の古い保持 `$SYS` エントリは、空の保持メッセージを該当トピックにパブリッシュすることで手動でクリア可能です：

  ```bash
  emqx eval 'emqx:publish(emqx_message:set_flag(retain, true, emqx_message:make(emqx_sys, <<"$SYS/brokers/emqx@127.0.0.1/sysdescr">>, <<>>))).'
  ```

  コマンド内のトピックは削除したい古い `$SYS/...` トピックに置き換えてください。

- [#16731](https://github.com/emqx/emqx/pull/16731) 共有サブスクリプションが存在する場合に `emqx ctl subscriptions list` コマンドがクラッシュする問題を修正しました。以前は特定クライアントのサブスクリプション一覧取得に失敗し、出力が得られないことがありました。現在は標準および共有サブスクリプションの両方で安定して動作します。

- [#16782](https://github.com/emqx/emqx/pull/16782) MQTT v5プロトコルのPUBLISHプロパティに無効な `Subscription-Identifier` が含まれている場合、プロトコルエラーとしてクライアントを切断するよう修正しました。

#### ゲートウェイ

- [#16603](https://github.com/emqx/emqx/pull/16603) DTLS接続モードでのCoAPゲートウェイの問題を修正しました。

- [#16670](https://github.com/emqx/emqx/pull/16670) NATSゲートウェイでパブリッシュペイロードの最大サイズ制限を強制し、ローカルメッセージ配信（ループバック）を防ぐ `echo` オプションを正しく処理するようにしました。さらに、パブリッシュおよびサブスクライブトピックの検証を改善し、より詳細なエラーメッセージを提供します。

#### アクセス制御

- [#16423](https://github.com/emqx/emqx/pull/16423) JWT認証における `aud`（オーディエンス）クレームの検証をサポートしました。

  `verify_claims` に `aud` が設定されている場合、JWTトークンは有効な `aud` クレームを含む必要があります。検証は文字列と配列の両方に対応しています：

  - `aud` が文字列の場合は完全一致が必要です。
  - `aud` が配列の場合は、配列内の少なくとも1つの要素が期待値と一致する必要があります。
  - 空文字列や空配列は検証失敗となります。
  - `aud` クレームが存在しない場合も、`verify_claims` に設定があると検証失敗となります。

- [#16459](https://github.com/emqx/emqx/pull/16459) SCRAM認証のHTTP APIにおいて、ユーザー作成API呼び出しで誤ったユーザーIDが返される問題を修正しました。

#### データ統合

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTTソースがコネクター再接続後にメッセージ受信を停止する問題を修正しました。

  以前はコネクターが接続回復してもトピックの再サブスクライブが行われず、ソースはコネクター再起動まで動作しませんでした。現在は再接続時に自動的に再サブスクライブします。

- [#16542](https://github.com/emqx/emqx/pull/16542) Kafkaプロデューサー接続がKafka過負荷時に早期切断され、過剰なリトライが発生する問題を修正しました。

  プロデュースリクエストのタイムアウトはメタデータリクエストタイムアウトの少なくとも2倍（最低30秒）に自動設定され、メタデータリクエストが遅延しても不必要な再接続やリトライを減らします。

- [#16622](https://github.com/emqx/emqx/pull/16622) 非同期クエリモードを使用するアクションで、コネクターが複数回ヘルスチェック後に切断された場合にフォールバックアクションが2回トリガーされる問題を修正しました。

- [#16657](https://github.com/emqx/emqx/pull/16657) 古いEMQXバージョンからの設定インポート時に、互換性のためのスキーマ変換が適用されない問題を修正しました。

  例として、v5.10.0からv6.0.0へのMQTTコネクターの静的ClientIDの認証情報内部表現が変わりましたが、マイグレーションロジックが変換を適用していませんでした。この修正により、すべてのインポート設定が適切に変換され、機能が維持されます。

- [#16659](https://github.com/emqx/emqx/pull/16659) v5.10.0以前からマイグレーションされたMQTTコネクターで、静的ClientID使用時にルートレベルの認証情報が無視される問題を修正しました。

  以前はルートのユーザー名・パスワードが個別ClientIDに渡されず、アップグレード後にリモートブローカー接続が失敗していました。

  現在はルートの認証情報が個別ClientIDの認証情報とマージされ、後者が優先されます。

- [#16723](https://github.com/emqx/emqx/pull/16723) RabbitMQコネクター、アクション、ソースの自己修復問題を解決しました。基盤となる接続やチャネルプロセスが予期せず終了した場合、コンポーネントが「Disconnected」状態のままになり、手動再起動が必要でしたが、これを修正しました。

- [#16742](https://github.com/emqx/emqx/pull/16742) <!-- ported from PR #16585 -->GreptimeDBのTLS接続失敗問題を修正しました。

#### 永続ストレージ

- [#16512](https://github.com/emqx/emqx/pull/16512) 永続セッションの回復可能エラー処理を改善しました。ネットワーク障害などで永続ストレージイテレータの作成に失敗した場合、以前はセッション全体が切断されていましたが、現在は再試行します。

  `emqx_ds_client` コンポーネントのリトライ回数制限の問題も修正しました。

  共有サブスクリプションに関する複数の問題も修正：

  - ノード再起動後に共有サブスクリプションリーダーが起動しない問題を修正。
  - 共有サブスクリプションリーダーはリプレイ終了したストリームをクライアントに広告しなくなりました。
  - 共有サブスクリプションリーダーの状態チェックポイントトランザクションオプションの設定をサポート。

- [#16614](https://github.com/emqx/emqx/pull/16614) 永続ストレージ機能の改善とバグ修正：

  - ノード間の設定不整合を改善。以前は初期永続ストレージ設定が不一致だとレプリカ収束が阻害されていましたが、シャードリーダーの設定をすべてのレプリカに複製するように変更しました。

    ::: warning 注意

    この変更は**後方互換性がありません**。ローリングアップグレード中はシャードが多数のレプリカがアップグレードされるまで停止し、多数のレプリカがアップグレードされた後は以前のEMQXバージョンにダウングレードできなくなります。

    :::

  - 新しいイテレータで作成された永続ストレージサブスクリプションが、イテレータのタイムスタンプと完全一致するメッセージをスキップする問題を修正しました。

- [#16770](https://github.com/emqx/emqx/pull/16770) テイクオーバーおよびガベージコレクション時の永続セッションの安定性を向上しました。

#### クラスター

- [#16393](https://github.com/emqx/emqx/pull/16393) 不安定なネットワーク環境下でのクラスターリンクのルート複製の安定性を向上しました。

- [#16465](https://github.com/emqx/emqx/pull/16465) `gen_rpc` を `3.5.1` にアップグレードしました。

  以前のバージョンでは、ピアノードが到達不能の場合に接続タイムアウトによる長いクラッシュログが発生していましたが、新バージョンでは長いログがなくなり、クラッシュログが読みやすいエラーログに変わりました。さらに、頻発する `"failed_to_connect_server"` ログはスロットリングされ、スパムを防止します。

- [#16544](https://github.com/emqx/emqx/pull/16544) クラスターの自動クリーン処理の堅牢性を向上しました。以前はノード起動時に自動クリーンが無効化されていると、その後の設定変更で有効化されませんでした。

- [#16739](https://github.com/emqx/emqx/pull/16739) 全ノード同時再起動後のクラスター復旧時間を改善しました。内蔵のMriaデータベース管理システムがトランザクション同期イベント生成に使う内部テーブルの完全同期を待たなくなりました。

#### オブザーバビリティ

- [#16537](https://github.com/emqx/emqx/pull/16537) 特定の `gen_rpc` エラーメッセージで発生していたフォーマッタークラッシュを修正しました。

  以前は `gen_rpc` が特定のエラー（例：送信タイムアウト）をログ出力すると、フォーマッターがクラッシュしていましたが、現在は安全に処理します。

- [#16661](https://github.com/emqx/emqx/pull/16661) 無効なトピックリクエスト処理時の `topic_metrics` と `cluster_rpc` のログを改善しました。

- [#16674](https://github.com/emqx/emqx/pull/16674) ログ出力にErlangプロセス識別子（PID）を明示的に構造化データフィールドとして含めるように更新しました。

- [#16699](https://github.com/emqx/emqx/pull/16699) ルールエンジンメトリクスワーカーのエラーハンドリングとログを改善しました。以前は特定の競合状態で長く難解なログが出力されていましたが、現在はより有益な情報を出力します。

#### セキュリティ

- [#16545](https://github.com/emqx/emqx/pull/16545) `node.cookie` の `#` 文字処理を修正しました。以前は `#` を含む場合、`#` 以降が無視されていました（例：`abc#d` は `abc` として扱われていました）。

  バックスラッシュ、シングルクォート、ダブルクォート、スペースなどの問題文字を拒否するバリデーションを追加しました。

- [#16664](https://github.com/emqx/emqx/pull/16664) 存在しない管理ネームスペースに関連付けられた管理証明書ファイルのアップロードを防止するため、アップロード前にネームスペースの存在をチェックするようにしました。

- [#16692](https://github.com/emqx/emqx/pull/16692) CRLキャッシュの回帰問題を修正しました。`emqx_crl_cache:evict/1` が内部URL状態を完全にクリアしていませんでした。

  これにより、同じCRL URLは次回使用時に正しく再登録され、リフレッシュタイマーが復元され、接続ごとのHTTPフェッチの繰り返しを防止します。

#### プラグイン

- [#16784](https://github.com/emqx/emqx/pull/16784) シングルノード展開時のプラグイン起動時のノイズの多い警告を削減しました。

  EMQXはクラスタ設定同期時にローカルノードからプラグイン設定を取得しなくなり、起動時の `config_not_found_on_node` 警告の繰り返しを回避します。

- [#16823](https://github.com/emqx/emqx/pull/16823) 事前インストール済みプラグインのダッシュボードによる管理問題を修正しました。

  プラグインパッケージをノード起動前に `plugins/` に展開した場合でも、ダッシュボードから起動するとプラグイン設定ページで `Plugin Config Not Found` が発生しなくなりました。

#### その他

- [#16620](https://github.com/emqx/emqx/pull/16620) aarch64環境でのCRC32C動的ライブラリ読み込み問題を修正しました。

## 6.1.0

*リリース日: 2025-12-30*

EMQX 6.1.0へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 主要機能

EMQX 6.1.0では、MQTT Streams、強化されたネームスペース機能、新しいデータ統合、集中証明書管理を導入しています。

**MQTT Streams**

MQTT Streamsは、トピックフィルターで識別されるメッセージの耐久的コレクションで、明示的なライフサイクル管理を持ちます。ストリームのトピックフィルターにマッチするメッセージは自動的にストリームに追加され、順序保証付きで複数回消費可能です。クライアントは特殊なトピック形式 `$s/<timestamp>/topic/filter` でサブスクライブし、特定の時点からメッセージを消費できます。

**強化されたネームスペース機能**

- ネームスペースおよびアイソレーション設定がダッシュボードでまとめて管理可能に。
- ネームスペース対応のメトリクス、認証、認可機能を拡張。
- メッセージ、セッション、データ統合操作に対するネームスペース別メトリクスをPrometheusエンドポイントで公開。
- 組み込み認証・認可バックエンドがネームスペース固有のユーザーとルールをサポートし、マルチテナント分離を強化。
- クライアントネームスペースをマウントポイントとして自動トピックアイソレーションを追加。

**新しいデータ統合**

- AWS Timestream for InfluxDBコネクター
- EMQX Tablesコネクター
- InfluxDBおよびAWS Timestreamコネクター向けInfluxDB API v3サポート
- KafkaおよびConfluent ProducerコネクターのOAuth認証対応
- Azure Blob StorageおよびS3アクションの集約モードでParquetファイル対応

**証明書管理**

HTTP APIによる集中証明書管理を追加し、リスナーやコネクターのSSLオプションで証明書を独立管理・参照可能にしました。

### 強化点

#### メッセージキューとMQTTストリーム

- [#16326](https://github.com/emqx/emqx/pull/16326) MQTT Streamsを実装しました。

  MQTT Streamsはトピックフィルターで識別される耐久的メッセージコレクションです。明示的なライフサイクルを持ち、ストリームのトピックフィルターにマッチするメッセージは自動的にストリームに追加されます。ストリームは順序保証付きで複数回消費可能です。メッセージを消費するには、クライアントは `$s/<timestamp>/topic/filter` 形式の特殊トピックにサブスクライブします。`timestamp` はUnixマイクロ秒タイムスタンプか、`earliest` または `latest` のいずれかの特別な値です。

- [#16454](https://github.com/emqx/emqx/pull/16454) メッセージキューとMQTT Streamsのガベージコレクション間隔の再設定が即時適用されるようになりました。以前は次回のGCサイクルまで新間隔が適用されませんでした。

#### コアMQTT機能

- [#16099](https://github.com/emqx/emqx/pull/16099) 新しいルールエンジンイベント `$events/client/ping` を追加しました。クライアントが `PINGREQ` パケットを送信した際にトリガーされます。

#### アクセス制御

- [#16132](https://github.com/emqx/emqx/pull/16132) 証明書を集中管理するHTTP APIを追加しました。

- [#16154](https://github.com/emqx/emqx/pull/16154) リスナーおよびクライアントのSSLオプションで管理証明書ファイルを参照する機能を追加しました。

- [#16266](https://github.com/emqx/emqx/pull/16266) 新しい設定 `authorization.include_mountpoint` を追加しました。有効化すると、トピックは認可バックエンドで評価される前にリスナーのマウントポイントでプレフィックスされます。

- [#16272](https://github.com/emqx/emqx/pull/16272) 組み込み認可バックエンドでネームスペース指定ルールのサポートを追加しました。ネームスペースに属するMQTTクライアントは、自身のネームスペースルールのみを認可時に考慮します。

- [#16345](https://github.com/emqx/emqx/pull/16345) 組み込み認証バックエンドでネームスペース指定ユーザーのサポートを追加しました。ネームスペースに属するMQTTクライアントは、自身のネームスペースデータのみを認証時に考慮します。

#### データ統合

- [#15905](https://github.com/emqx/emqx/pull/15905) HTTPアクションで、HTTPリクエストタイムアウトを `resource_opts.request_ttl` と同じ値にしました。以前は固定で30秒でした。

- [#16169](https://github.com/emqx/emqx/pull/16169) `parquer` 依存を更新し、Icebergの `timestamp` 型をParquetファイルにエンコードできるようにしました。

- [#16179](https://github.com/emqx/emqx/pull/16179) Azure Blob StorageおよびS3アクションの集約モードでParquetファイル書き込みをサポートしました。

- [#16267](https://github.com/emqx/emqx/pull/16267) AWS Timestream for InfluxDBとのデータ統合をサポートしました。

- [#16290](https://github.com/emqx/emqx/pull/16290) KafkaおよびConfluent ProducerコネクターでOAuth認証をサポートしました。

- [#16316](https://github.com/emqx/emqx/pull/16316) 複数アクションのデフォルトバッチサイズと時間を変更しました。以前バッチ操作をサポートしていたアクションは、現在デフォルトでバッチ処理が有効です。

- [#16372](https://github.com/emqx/emqx/pull/16372) InfluxDBおよびAWS TimestreamコネクターでInfluxDB API v3をサポートしました。

- [#16396](https://github.com/emqx/emqx/pull/16396) EMQX Tablesとのデータ統合をサポートしました。

#### 永続ストレージ

- [#16136](https://github.com/emqx/emqx/pull/16136) 永続ストレージのリソース管理とパフォーマンスを改善しました。

  永続ストレージデータベースグループの概念を導入し、メンバー間でメモリサイズやディスク使用量クォータなどのリソースを共有可能にしました。

  新しいメトリクス（DBグループ単位）を追加：

  - `emqx_ds_disk_usage`: SSTファイルの合計サイズ
  - `emqx_ds_write_buffer_memory_usage`: RocksDBメムテーブルサイズ
  - `emqx_ds_total_trash_size`: ゴミSSTファイルのディスク使用量

  新しいグループ設定：

  - `durable_storage.db_groups.<group>.storage_quota`: SSTファイルサイズのソフトクォータ
  - `durable_storage.db_groups.<group>.write_buffer_size`: 最大メムテーブルサイズ
  - `durable_storage.db_groups.<group>.rocksdb_nthreads_high` および `rocksdb_nthreads_low`: RocksDBスレッドプールサイズ

  クォータ超過時に発生する新しいアラーム `db_storage_quota_exceeded:<DB>` を追加しました。詳細はドキュメントの「ストレージクォータ」セクションを参照してください。

  セッションチェックポイントのデフォルト間隔は15秒に変更されました。

- [#16286](https://github.com/emqx/emqx/pull/16286) CPU負荷軽減のため永続ストレージのデフォルト設定を最適化しました。サブスクリプションを使用しないDBのサブスクリプションを無効化します。

#### ネームスペース

- [#16211](https://github.com/emqx/emqx/pull/16211) ネームスペース別メトリクスの初期サポートを追加しました。

  - 受信メッセージ数・バイト数
  - 送信メッセージ数・バイト数
  - セッション数
  - データ統合
  - トリガーされたアクション数
  - DBレコード数
  - 認証レコード数
  - 認可レコード数

  管理されたネームスペースのクライアントは上記ネームスペースメトリクスを増加させるとともに、従来のグローバルメトリクスも増加させます。

  これらはPrometheus形式で `GET /prometheus/ns/stats` エンドポイントから取得可能です。`ns=NAMESPACE` クエリパラメータを指定すると指定ネームスペースのみを返し、省略すると全ネームスペースのデータを取得します。ネームスペースはメトリクスのラベルとして付加されます。

- [#16314](https://github.com/emqx/emqx/pull/16314) グローバル管理者ユーザーはデフォルトで全ネームスペースのリソース（コネクター、ソース、アクション、ルール）を一覧表示できます。CRUD操作時は `ns=NS` クエリパラメータで特定ネームスペースに絞り込み可能です。グローバルネームスペースのみを一覧表示したい場合は `ns` を省略し、`only_global=true` を指定します。ネームスペースリソースは `namespace` フィールドを返し、グローバルリソースは `null` となり、`"global"` という名前のネームスペースと区別されます。

- [#16360](https://github.com/emqx/emqx/pull/16360) `GET /mt/ns/:ns/metrics` エンドポイントを追加し、ネームスペース固有のメトリクスをJSON形式で返します。

- [#16472](https://github.com/emqx/emqx/pull/16472) 新しい設定 `namespace_as_mountpoint` を追加し、クライアントネームスペースを使った自動トピックアイソレーションを有効化しました。

  有効化すると、リスナーにマウントポイントが設定されていない場合、EMQXはクライアントのネームスペース（`client_attrs.tns`）をトピックのマウントポイントとして使用します。

  PUBLISH、SUBSCRIBE、UNSUBSCRIBE、Willメッセージは自動的にネームスペースでプレフィックスされ、配信時にプレフィックスは除去されます。

  リスナーに既にマウントポイントが設定されている場合はこの設定は無視され、既存設定が優先されます。

#### オブザーバビリティ

- [#16135](https://github.com/emqx/emqx/pull/16135) `GET /monitor_current` HTTP APIに新しいメトリクス `rules_matched` と `actions_executed` およびそれらのレートを追加しました。ルールのマッチ数とアクション実行率（成功＋失敗）を追跡します。

- [#16213](https://github.com/emqx/emqx/pull/16213) MQTTクライアントIDをプロセスラベルに追加し、クラッシュログ（最大ヒープや強制シャットダウンエラー含む）にクライアントIDが含まれるようにしてトラブルシューティングを容易にしました。

#### パフォーマンス

- [#16368](https://github.com/emqx/emqx/pull/16368) ランタイムシステムをErlang/OTP 27からErlang/OTP 28にアップグレードしました。

- [#16377](https://github.com/emqx/emqx/pull/16377) 事前割り当てメトリクスカウンター数を削減し、特に多数のネームスペースを使用するクラスターでのメモリ使用量削減に寄与します。

#### MQTT over QUIC

- [#16133](https://github.com/emqx/emqx/pull/16133) MQTT over QUICでデータグラムによる接続プロービングをサポートしました。

  EMQXはクライアントから送信されるゼロ長データグラムパケットを接続テストとして受け入れます。非ゼロ長データグラムも送信可能ですが、EMQXは無視します。

### バグ修正

#### コアMQTT機能

- [#16344](https://github.com/emqx/emqx/pull/16344) MQTT v5接続で `request-response-information` プロパティ処理時の型不一致によるクラッシュを修正しました。

- [#16354](https://github.com/emqx/emqx/pull/16354) MQTT v5の `request-response-information` スキーマタイプ修正を6.0.xリリースラインにバックポートしました。

#### アクセス制御

- [#16308](https://github.com/emqx/emqx/pull/16308) 5.3.0未満からのアップグレード後に多要素認証（MFA）が有効化できない問題を修正しました。ログインユーザーデータベースレコードの互換性問題が原因でした。

- [#16446](https://github.com/emqx/emqx/pull/16446) SCRAM使用時の認証メトリクスで、`Total` カウントが2回インクリメントされ、`Success` カウントが増加しない問題を修正しました。

#### データ統合

- [#16265](https://github.com/emqx/emqx/pull/16265) ヘルスチェックで、現在のEMQXノードに割り当てられたパーティションのみリーダー接続を検証するようにしました。これにより不要なアイドル接続と誤アラームを防止します。

  以前はKafkaソースコネクターが全パーティションのリーダー接続を検証していました。クラスタ展開では各ノードが一部のパーティションのみ所有し、未割当パーティションリーダーへの接続がアイドル状態となり、Kafkaのタイムアウト（デフォルト10分）で切断され誤アラームが発生していました。

- [#16352](https://github.com/emqx/emqx/pull/16352) Apache Pulsarクライアントを2.1.2にアップグレードしました。Pulsarプロデューサーアクションの `batch_size` が `1` に設定された場合、単一メッセージを単一要素バッチとしてではなくエンコードします。これによりKey Share戦略での負荷分散が可能になります。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDBコネクターのRestAPIドライバー使用時に、ヘルスチェックで認証情報が検証されない問題を修正しました。現在はノーオペレーションクエリを送信し、誤設定の早期検出を可能にしています。

#### メッセージキュー

- [#16270](https://github.com/emqx/emqx/pull/16270) EMQXメッセージキューコンシューマのシャットダウン処理問題を修正しました。

#### クラスター

- [#16453](https://github.com/emqx/emqx/pull/16453) `gen_rpc` を `3.5.1` にアップグレードしました。

  以前はピアノードが到達不能の場合に接続タイムアウトによる長いクラッシュログが発生していました。新バージョンでは長いログがなくなり、クラッシュログは読みやすいエラーログに変わり、頻発する `"failed_to_connect_server"` ログはスロットリングされます。

#### クラスターリンク

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのルート複製プロトコル回復シーケンスで、リモート側が再ブートストラップを必要としているにもかかわらずスキップしていた問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) クラスターリンクのガベージコレクションロジックで、複数の独立したクラスターリンクが長期間ダウンした場合に内部ルーティングテーブルから生きているルートを誤って削除する問題を修正しました。

#### オブザーバビリティ

- [#16417](https://github.com/emqx/emqx/pull/16417) リソース例外発生時のログ量を削減しました。ログはスロットリングされ、一部の大きな項目はマスクされます。

- [#16434](https://github.com/emqx/emqx/pull/16434) アラーム名のクリアが全ノードで反映されるように修正しました。以前はHTTP APIで強制的にアラームを非アクティブ化しても全ノードでクリアされませんでした。

#### ゲートウェイ

- [#16425](https://github.com/emqx/emqx/pull/16425) HTTP API経由でゲートウェイ作成・更新時の返却エラーを改善しました。

#### その他

- [#16397](https://github.com/emqx/emqx/pull/16397) リスナー起動前にTLS証明書の検証を追加し、無効な証明書設定時に早期に失敗するようにしました。

- [#16311](https://github.com/emqx/emqx/pull/16311) エラーコードの誤記 `REST_FAILED` を正しい `RESET_FAILED` に修正しました。

## 6.0.5

*リリース日: 2026-12-04*

### 概要

EMQX Enterprise 6.0.5は、アイドルMQTT接続のメモリ使用量を削減し、永続セッションの回復を改善し、古いリリースからのローリングアップグレード時のノード退避を復元します。また、ノードローカルのピン留めプラグインとUbuntu 26.04パッケージを追加しました。アップグレード前にネームスペース対応シークレット、データレイヤーTLS設定、およびページネーションカーソルを保存するAPIクライアントを確認してください。

### アップグレード注意点

- [#20322](https://github.com/emqx/emqx/pull/20322) リスナーおよびゲートウェイのマウントポイントをチェックし、`${username}` などのプレースホルダー置換後の値も検証します。EMQXは結果として無効なMQTTトピック名となるマウントポイントの場合、接続を拒否します。

  例として、マウントポイントが `${username}/` の場合、ユーザー名 `user+tag@example.com` は `+` を含むため無効と判定され、接続が拒否されます。同様に `#` も制限されます。影響を受けるクライアントは `connection_refused_due_to_invalid_mountpoint` 警告で識別可能です。

- [#20287](https://github.com/emqx/emqx/pull/20287) ネームスペース付きシークレットフィールド内の `file://` 参照を、そのネームスペースの更新またはインポート前にシークレット値に置き換えます。既存の参照があると、そのコネクター、アクション、またはソースの更新が妨げられる可能性があります。リクエストが拒否された場合は HTTP 400 を返し、該当フィールド名を示します。

- [#20225](https://github.com/emqx/emqx/pull/20225) アップグレード後にクライアント一覧とトレースログの読み取りを再起動します。`GET /clients_v2` の `cursor` と `GET /trace/{name}/log` の `position` は新しいフォーマットを使用します。アップグレード前の値を使うと HTTP 400 が返されます。`cursor` または `position` パラメータなしでリクエストを再試行してください。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#20058](https://github.com/emqx/emqx/pull/20058) Datalayers コネクターで空でないデータベース名を指定します。Arrow Flight ドライバーで TLS を使用する場合は PEM CA ファイルを指定し、`verify_peer` を使用してください。ドライバーは `verify_none` を拒否し、クライアント証明書、管理証明書、または SNI 無効化をサポートしません。デフォルトの `influxdb_v1` ドライバーは従来の TLS 動作を維持します。

- [#19254](https://github.com/emqx/emqx/pull/19254) [#19294](https://github.com/emqx/emqx/pull/19294) `GET /api/v5/configs` からのプレーンテキスト設定エクスポートにはグローバル管理者アカウントを使用します。マスク済み JSON エクスポートは変更ありません。ビューアーはバックアップファイルの一覧を表示できますが、ダウンロードには管理者権限が必要です。

- [#19882](https://github.com/emqx/emqx/pull/19882) ルール SQL の `jq` 関数は `env` と `$ENV` に対して空のオブジェクトを返すようになりました。プロセス環境変数を読み取るルールを更新してください。

- [#19694](https://github.com/emqx/emqx/pull/19694) [#20146](https://github.com/emqx/emqx/pull/20146) 古い HTTP または WebSocket サービスとの統合をチェックします。HTTP クライアントはレスポンスヘッダーとフレームの制限を強制します。REST API は最大 100 個のクエリパラメータを受け入れます。インバウンドリクエストでは、HTTP サーバーはデコード済みヘッダーが 32 KB を超えると HTTP/2 ストリームをリセットし、HTTP/1.1 ヘッダー行が 100 行を超えると 431 を返し、1 パートあたり 2,048 バイトを超える未完のマルチパートヘッダーを拒否します。完全なマルチパートヘッダーはより大きくても構いません。

- [#20191](https://github.com/emqx/emqx/pull/20191) `plugins.install_dir` の変更にはノードの再起動が必要になりました。設定ファイルまたは `EMQX_PLUGINS__INSTALL_DIR` でディレクトリを設定してください。

### 機能強化

#### メモリ、ストレージ、スループット

- [#19247](https://github.com/emqx/emqx/pull/19247) [#19860](https://github.com/emqx/emqx/pull/19860) アイドル状態の MQTT 接続は `mqtt.idle_timeout` の半分経過後にハイバネートし、3 秒から 15 秒の間で制限されます。接続はレートリミッターの状態をオンデマンドで割り当て、共通設定を共有するため、レート制限が設定されている場合は接続ごとに約 0.5 KB のメモリ節約になります。

- [#19751](https://github.com/emqx/emqx/pull/19751) [#19824](https://github.com/emqx/emqx/pull/19824) [#20223](https://github.com/emqx/emqx/pull/20223) 定期的なグローバルガベージコレクションはデフォルトで 15 分ごとに実行されます。各スイープは作業を時間的に分散し、サービス停止時に停止します。無効化するには `node.global_gc_interval = disabled` を設定してノードを再起動してください。

- [#19763](https://github.com/emqx/emqx/pull/19763) [#19787](https://github.com/emqx/emqx/pull/19787) 起動時のメモリ使用量を約 1.5 MB 削減し、小さな読み取り後の過剰なソケットバッファによるメモリ保持を減らしました。デフォルトの Erlang 分散およびクラスター RPC ソケットバッファは現在 1088 KiB です。

- [#19556](https://github.com/emqx/emqx/pull/19556) [#20106](https://github.com/emqx/emqx/pull/20106) 高頻度のサブスクライブ変動時の SUBSCRIBE レイテンシを削減しました。レプリカントノードは切断されたクライアントをバッチでレジストリから削除し、コアノードへの往復が遅い場合でもクライアントがより早く再接続できるようにします。

- [#19624](https://github.com/emqx/emqx/pull/19624) [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) パーシステントストレージはトランザクションごとの操作数を制限し、書き込みキューが設定上限を超えた場合に古いトランザクションを破棄できます。パーシステントセッションはトランザクション競合の追跡に少ないメモリを使い、QoS 2 パブリッシュ処理時に冗長なストレージ操作をスキップします。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのコンシューマーはリプレイ開始または再開時に保持期間外のレコードをスキップし、保存されたアック（ACK）を保持します。

#### プラグインとデプロイメント

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` を設定して特定のノードで事前インストール済みプラグインの特定バージョンを実行できます。展開済みパッケージはすでに `plugins.install_dir` に存在している必要があります。ノードはクラスタ全体のプラグイン状態に関係なく起動時にそれを開始します。API は `pinned` と報告し、ローカル CLI でライフサイクルを制御します。クラスター内で異なるバージョンを実行する場合は互換性が必要です。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しい `plugin_api` スコープを追加し、API キーおよびダッシュボードユーザーがプラグインが公開するエンドポイントにアクセスできるようにしました。プラグインのインストール、設定、ライフサイクル操作は引き続き `system` スコープが必要です。

- [#19931](https://github.com/emqx/emqx/pull/19931) プラグインがパブリッシュフックでメッセージの永続化を報告するための `emqx_message:mark_persisted/1` を追加しました。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04 パッケージを追加しました。Debian パッケージは `procps`、`adduser`、`awk` への依存関係を宣言するようになりました。

### バグ修正

#### MQTT、セッション、ルーティング

- [#18438](https://github.com/emqx/emqx/pull/18438) [#19174](https://github.com/emqx/emqx/pull/19174) [#20103](https://github.com/emqx/emqx/pull/20103) [#20170](https://github.com/emqx/emqx/pull/20170) [#20210](https://github.com/emqx/emqx/pull/20210) MQTT パケットサイズチェックに固定ヘッダーを含め、クライアントの最大サイズと同じ大きさの送信パケットを許可するようになりました。`parse_unit = frame` の場合、TCP および TLS リスナーは CONNECT 本体をバッファリングする前に `mqtt.max_connect_packet_size` を強制します。CONNECT 後の過大パケットは `frame_too_large` とカウントされます。パーサーは 4 バイトを超える Remaining Length フィールドを拒否します。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20229](https://github.com/emqx/emqx/pull/20229) サブスクライバーの最大パケットサイズを超えるメッセージの破棄は、その後の QoS 1 および QoS 2 配信を許可します。MQTT 3.x クライアントが過大パケットを送信しても、サブスクリプションや保留メッセージを含む永続セッションは維持されます。

- [#19511](https://github.com/emqx/emqx/pull/19511) [#20283](https://github.com/emqx/emqx/pull/20283) EMQX は同一接続上で DISCONNECT 後に続くパケットや解析不能なバイトがあっても正常に DISCONNECT を完了し、末尾のデータは無視します。

- [#19737](https://github.com/emqx/emqx/pull/19737) [#20056](https://github.com/emqx/emqx/pull/20056) 他のサブスクライバーが離脱した場合の共有トピックフィルター宛の配信を修正しました。ルーティングスキーマ v3 では、共有サブスクリプショングループがクラスタを離れたノードのメンバーを削除します。

- [#20143](https://github.com/emqx/emqx/pull/20143) [#19612](https://github.com/emqx/emqx/pull/19612) ノード再起動直後に接続するクライアントの信頼性の高いセッションテイクオーバーを復元しました。MQTT 5.0 では再認証中のインメモリセッションテイクオーバー時に Will Delay ルールも適用されます。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#19899](https://github.com/emqx/emqx/pull/19899) レテイナーの配信およびパブリッシュレート制限のランタイム変更は即時に反映されます。遅延パブリッシュが意図的に保留された時間は遅いサブスクリプション統計から除外されます。

- [#19412](https://github.com/emqx/emqx/pull/19412) [#19703](https://github.com/emqx/emqx/pull/19703) [#20085](https://github.com/emqx/emqx/pull/20085) Sparkplug B メトリックエイリアスのトピックマウントポイントや、ノードデータがデバイス誕生メッセージより先に到着する場合の問題を修正しました。大きな誕生メッセージはペイロード全体をデコードせずにエイリアスを追跡できます。

#### パーシステントセッションとメッセージキュー

- [#19304](https://github.com/emqx/emqx/pull/19304) ネットワーク分断時のパーシステントセッションのテイクオーバー、終了、期限切れを修正しました。期限切れタイマーはリトライし、セッション所有権を尊重します。切断済みセッションは正しい `awaiting_rel_cnt` を報告します。パーシステントストレージはスラブ破棄後に再起動不要でディスク空間を解放します。

- [#19572](https://github.com/emqx/emqx/pull/19572) [#19621](https://github.com/emqx/emqx/pull/19621) [#19652](https://github.com/emqx/emqx/pull/19652) パーシステントセッションはコミットタイムアウトや非同期チェックポイント失敗から回復します。チェックポイントタイマーはセッション間で負荷を分散します。

- [#19211](https://github.com/emqx/emqx/pull/19211) [#19259](https://github.com/emqx/emqx/pull/19259) [#19264](https://github.com/emqx/emqx/pull/19264) 最終値キューやカウント・サイズ制限付きキューの期限切れレコードのガベージコレクションを修正しました。コンシューマーは再起動後に配信を再開し、ストレージサブスクリプション復元中に届いたアック（ACK）を受け入れます。

- [#19753](https://github.com/emqx/emqx/pull/19753) [#19943](https://github.com/emqx/emqx/pull/19943) REST API 経由でオフラインのパーシステントセッションをキックできなかった問題を修正しました。パーシステントストレージのトランザクションリーダー停止時の過剰なログも削減しました。

#### リスナー、ゲートウェイ、クラスターリンク

- [#19581](https://github.com/emqx/emqx/pull/19581) [#20285](https://github.com/emqx/emqx/pull/20285) 古いノード（6.0.0–6.0.3 を含む）からのローリングアップグレード時のノード避難を復元しました。避難後にエビクションエージェントが保持するセッションをキックまたは置換してもクラッシュレポートは生成されません。

- [#19556](https://github.com/emqx/emqx/pull/19556) 一時的な障害後の etcd クラスター検出を修正しました。ノードはバックオフを伴って再接続し、再登録します。

- [#19190](https://github.com/emqx/emqx/pull/19190) [#19600](https://github.com/emqx/emqx/pull/19600) ソケットバックエンドを使用する TCP リスナーはリスニングソケットに対して受信・送信バッファサイズと `nodelay` を適用します。リスナーシャットダウンカウンターは早期クローズとアクセスルール拒否を区別します。IPv6 専用およびソケットチューニングオプション、PROXY プロトコルヘッダー処理を修正しました。TLS 終端プロキシ背後のリスナーは PROXY v2 ヘッダーが提供するクライアント証明書情報を使用します。

- [#19632](https://github.com/emqx/emqx/pull/19632) [#19674](https://github.com/emqx/emqx/pull/19674) [#19679](https://github.com/emqx/emqx/pull/19679) [#19641](https://github.com/emqx/emqx/pull/19641) WSS リスナーは `ssl_options.handshake_timeout` を尊重します。CLI はランタイム変更後の WS および WSS 接続制限を報告します。WebSocket 経由 MQTT は WebSocket メッセージが部分的な MQTT パケットで終わってもパケット順序を保持します。

- [#20259](https://github.com/emqx/emqx/pull/20259) CoAP はクライアント ID とトークンの新しいアドレス検証が完了するまで現在の UDP ダウンリンクアドレスを保持します。DTLS セッションがクライアントを再開すると認可属性を保持し、最初に使用されたクライアント証明書がある場合は同じ証明書を提示する必要があります。MQTT-SN のスリーピングクライアントは新しいアドレスからの復帰時に ACL を保持します。

- [#20317](https://github.com/emqx/emqx/pull/20317) CoAP クライアントがクライアント ID とトークンで新しい DTLS セッションを通じてセッションを再開すると、ゲートウェイクライアントリストに残り接続数に含まれます。`GET /gateways/coap/clients/{clientid}` はクライアントを返します。

- [#19059](https://github.com/emqx/emqx/pull/19059) [#19855](https://github.com/emqx/emqx/pull/19855) [#19741](https://github.com/emqx/emqx/pull/19741) STOMP、NATS、JT/T 808、GB/T 32960 ゲートウェイのフレーム制限と断片化フレーム処理を修正しました。STOMP はハートビート後のフレームを処理し、トランザクション使用を制限し、コミット時に要求されたレシートを返します。NATS は制御ラインとペイロードに別々の制限を適用します。LwM2M は再登録時にクライアント識別をチェックします。

- [#19582](https://github.com/emqx/emqx/pull/19582) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SN は QoS -1 のパブリッシュに認証とパブリッシュ認可を適用します。フックとログは正しい接続拒否理由を報告します。

- [#19742](https://github.com/emqx/emqx/pull/19742) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20284](https://github.com/emqx/emqx/pull/20284) ゲートウェイ WebSocket キープアライブはプロトコルパケットをカウントします。WebSocket ゲートウェイは省略されたオプションのサブプロトコルを受け入れ、要求されたサブプロトコルのみを返します。OCPP は要求がない場合に 1.6 をデフォルトにします。ゲートウェイはライセンス拒否を明確に報告し、制限回復時に再接続を許可します。予期しない MQTT テキストフレームと OCPP バイナリフレームはデバッグレベルでログ出力されます。

- [#19139](https://github.com/emqx/emqx/pull/19139) [#19885](https://github.com/emqx/emqx/pull/19885) [#19931](https://github.com/emqx/emqx/pull/19931) [#20250](https://github.com/emqx/emqx/pull/20250) クラスターリンクは MQTT PING でリモートブローカーをプローブし、設定された QoS 再送間隔を尊重し、レプリケーション操作タイプを検証します。リンクは MQTT プロパティとパブリッシャー識別属性を転送します。プラグインローカルヘッダーは発信元クラスターに留まります。

- [#19990](https://github.com/emqx/emqx/pull/19990) [#20150](https://github.com/emqx/emqx/pull/20150) [#20205](https://github.com/emqx/emqx/pull/20205) クラスター RPC 認証改善を含む `gen_rpc` 4.0.4 に更新しました。ワイヤフォーマットは変更ありません。

#### データ統合

- [#19117](https://github.com/emqx/emqx/pull/19117) [#19122](https://github.com/emqx/emqx/pull/19122) [#19885](https://github.com/emqx/emqx/pull/19885) MQTT アクションは接続障害時にメッセージをバッファリングします。コネクターのヘルスチェックはリモートブローカーの PINGRESP を待ち、QoS 再送は設定された `retry_interval` を使用します。

- [#19222](https://github.com/emqx/emqx/pull/19222) [#19249](https://github.com/emqx/emqx/pull/19249) [#19363](https://github.com/emqx/emqx/pull/19363) [#19386](https://github.com/emqx/emqx/pull/19386) Pulsar、MongoDB、Redis、PostgreSQL、Couchbase 統合はヘルスチェックに `resource_opts.health_check_timeout` を尊重します。

- [#19619](https://github.com/emqx/emqx/pull/19619) [#19261](https://github.com/emqx/emqx/pull/19261) [#20060](https://github.com/emqx/emqx/pull/20060) HTTP アクションはアクションバッファに回復可能なレスポンスを返し、`resume_interval` と `request_ttl` がリトライを制御します。HTTP ベースのコネクター、認証機能、認可機能は TCP キープアライブを有効にします。HTTP アクションと GCP Pub/Sub プロデューサーは負荷時の一時的なソケットエラーをリトライします。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) Datalayers Arrow Flight コネクターはタイムアウトやソケット終了後にインフライトリクエストを解放します。アクションは Datalayers クライアントプロセスがクラッシュしても削除可能です。データベース選択エラーはデータベース名を特定します。

- [#19287](https://github.com/emqx/emqx/pull/19287) [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) GreptimeDB はバッチ内の有効なポイントを書き込み、他のポイントの検証失敗に影響されません。書き込みテンプレートの文字列補間と整数サフィックス処理を修正しました。型付きタグの場合は単一プレースホルダーの後にリテラルの `i` または `u` サフィックスを指定してください。既存タグ列の型が異なる場合は新しいメジャメントに書き込み、GreptimeDB が意図した型で作成します。

- [#19364](https://github.com/emqx/emqx/pull/19364) [#19870](https://github.com/emqx/emqx/pull/19870) PostgreSQL アクションはテーブルヘルスチェック後にトランザクションを開いたままにする問題と、プリペアドステートメント無効時の障害中のバッファメッセージ喪失を修正しました。

- [#19650](https://github.com/emqx/emqx/pull/19650) Oracle、PostgreSQL 系、Cassandra、Datalayers Arrow Flight アクションは再接続コールバックをクリーンアップします。Oracle ワーカーは再接続し、削除済みアクションの SQL をリプレイせずに現在の SQL テンプレートを検証します。

- [#19663](https://github.com/emqx/emqx/pull/19663) [#19845](https://github.com/emqx/emqx/pull/19845) MongoDB 認証、認可、データ統合は接続再利用時に `overflow_ttl` と `overflow_check_period` を尊重します。MongoDB アクション追加時の冗長なヘルスチェック増加を防止しました。

- [#20037](https://github.com/emqx/emqx/pull/20037) Redis アクションは一時的な接続、リダイレクト、サーバーエラーをリトライします。Redis 認証タイムアウトはコネクター回復中のバッファリングを許可します。

- [#19910](https://github.com/emqx/emqx/pull/19910) [#19995](https://github.com/emqx/emqx/pull/19995) RabbitMQ は設定されたハートビート間隔を使用し、サーバーがサブスクリプションをキャンセルした後にソースを再サブスクライブします。

- [#19647](https://github.com/emqx/emqx/pull/19647) [#19664](https://github.com/emqx/emqx/pull/19664) [#19777](https://github.com/emqx/emqx/pull/19777) [#19670](https://github.com/emqx/emqx/pull/19670) S3 Direct Upload は設定されたカスタム HTTP ヘッダーを送信します。RocketMQ アクションの削除と再作成は以前のプロデューサーオプションをクリアします。コネクターを共有する Tablestore アクションは他のアクション追加時も書き込みを継続できます。

- [#19888](https://github.com/emqx/emqx/pull/19888) [#20003](https://github.com/emqx/emqx/pull/20003) [#20096](https://github.com/emqx/emqx/pull/20096) コネクターチャンネルは登録成功後にリトライを停止します。データ統合の再起動はソース、アクション、コネクター接続をクリーンアップします。Kafka と Pulsar のプロデューサーアクションは非同期クエリモードでフォールバックアクションを呼び出します。

- [#19803](https://github.com/emqx/emqx/pull/19803) [#19934](https://github.com/emqx/emqx/pull/19934) GCP Pub/Sub プロデューサーはログとトレースからリクエストボディをマスクします。バッファワーカーは期限切れ後に到着した返信の繰り返しログを抑制します。

#### アクセス制御、設定、プラグイン

- [#20190](https://github.com/emqx/emqx/pull/20190) [#19520](https://github.com/emqx/emqx/pull/19520) ダッシュボードの LDAP シングルサインオンと LDAP バインド認証は空パスワードを誤ったパスワードとして扱います。認証はバインドエラーをログに記録しません。LDAP SSO バックエンドの繰り返し削除は HTTP 404 を返し、バックエンドは再作成可能です。

- [#20246](https://github.com/emqx/emqx/pull/20246) HTTP 認証と認可はプレースホルダー置換後にドットセグメントを含む URL パスを拒否します。設定済み URL からこれらのセグメントを削除してください。認証は次の認証器に進み、認可はアクションを拒否します。

- [#19660](https://github.com/emqx/emqx/pull/19660) [#19689](https://github.com/emqx/emqx/pull/19689) メッセージキュー、ログ、ダッシュボード、コネクターアドレス、メッセージ変換の部分的設定マージを修正しました。TLS 暗号スイートを省略すると設定済みリストを保持し、リスナー設定のマージは削除済みデフォルトリスナーを保持します。

- [#19823](https://github.com/emqx/emqx/pull/19823) 設定検証は InfluxDB、GreptimeDB、Datalayers アクションの操作キー・値不足および `write_syntax` フィールド不足を特定します。

- [#19034](https://github.com/emqx/emqx/pull/19034) [#19339](https://github.com/emqx/emqx/pull/19339) [#19358](https://github.com/emqx/emqx/pull/19358) [#19373](https://github.com/emqx/emqx/pull/19373) プラグインインストールとロードを改善しました。EMQX が既に提供するアプリケーションをバンドルするパッケージも含みます。クラスター同期は要求されたプラグインバージョンを維持します。ノード起動はローカルオーバーライドがあってもクラスター全体のプラグイン状態を保持します。

- [#19391](https://github.com/emqx/emqx/pull/19391) [#19700](https://github.com/emqx/emqx/pull/19700) 拒否されたプラグインアップロードは競合するロード済みバージョンを示します。部分的なクラスターアップロード後のエラーは受け入れたノードをリストし、クラスター全体削除で削除可能です。

- [#19433](https://github.com/emqx/emqx/pull/19433) [#19448](https://github.com/emqx/emqx/pull/19448) プラグインと protobuf バンドルアップロード API は HTTP 400 と `BAD_FORM_DATA` を返し、期待されるフォームフィールドを示します。

- [#19702](https://github.com/emqx/emqx/pull/19702) 明示的な `cacertfile` を指定しないアウトバウンド HTTP コネクターで使用されるバンドル済み Mozilla CA トラストストアを更新しました。特定のトラストアンカーが必要なサービスでは明示的な CA ファイルを設定してください。

#### 管理、診断、ランタイム

- [#19435](https://github.com/emqx/emqx/pull/19435) [#19565](https://github.com/emqx/emqx/pull/19565) [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) ダッシュボードと REST API は認証失敗時および CORS 有効時に有効な HTTP/2 レスポンスを返します。不正な Authorization ヘッダーは HTTP 401 を返します。内部エラーのレスポンスとログはリクエスト値をマスクします。既存 API パスで未対応のメソッドは `Allow` ヘッダー付きで HTTP 405 を返します。

- [#19560](https://github.com/emqx/emqx/pull/19560) [#19877](https://github.com/emqx/emqx/pull/19877) [#20296](https://github.com/emqx/emqx/pull/20296) `payload_encode = hidden` のログフォーマットを修正し、トレースペイロード制限が無制限の場合に完全なペイロードを復元しました。空のシークレットは API レスポンスとログで設定済み資格情報と区別可能です。

- [#19269](https://github.com/emqx/emqx/pull/19269) [#19441](https://github.com/emqx/emqx/pull/19441) [#19897](https://github.com/emqx/emqx/pull/19897) 設定リロード、ネームスペースロード、リスナー検索、トピックルート、非 ASCII 名の CLI 出力を修正しました。クライアント一覧と排他サブスクリプションは同時変更を許容します。

- [#19616](https://github.com/emqx/emqx/pull/19616) [#19618](https://github.com/emqx/emqx/pull/19618) [#19895](https://github.com/emqx/emqx/pull/19895) ライセンス監視はライセンス再取得時に復旧します。バックアップエクスポートは誤警告を回避し、生成ファイル名を監査ログに記録します。

- [#19967](https://github.com/emqx/emqx/pull/19967) [#20125](https://github.com/emqx/emqx/pull/20125) [#20232](https://github.com/emqx/emqx/pull/20232) QUIC を quicer 0.4.13、Erlang/OTP を 27.3.4.2-11 に更新しました。ランタイムは HTTP クライアントのメモリ増加問題（JWKS リフレッシュ繰り返し含む）を修正し、外部ターム検証を改善します。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) `emqx start` は既に起動中のノードを検出します。`emqx ertspath` は呼び出し元環境の `ERTS_DIR` を必要とせず Erlang ランタイムディレクトリを表示します。

## 6.0.4

*リリース日: 2026-09-30*

EMQX 6.0.4 にアップグレードする前に破壊的変更と既知の問題を必ずご確認ください。

### 機能強化

#### コア MQTT 機能

- [#18974](https://github.com/emqx/emqx/pull/18974) `mqtt.max_connect_user_properties` を追加しました。CONNECT プロパティと Will プロパティで個別に受け入れる MQTT v5 ユーザープロパティペアの数を制限します。デフォルトは 100 で、制限を無効にするには `infinity` に設定します。

- [#19096](https://github.com/emqx/emqx/pull/19096) `mqtt.max_connect_packet_size` 設定を追加しました。CONNECT パケットのサイズを `mqtt.max_packet_size` に加えて制限します。CONNECT パケットがこの制限を超えると EMQX はクライアント接続を切断し、リスナーシャットダウンカウンター `connect_packet_too_large` をインクリメントします。デフォルトは `1MB` で、既定の `mqtt.max_packet_size` と同じため、設定を下げるまでは動作に変更はありません。

- [#19126](https://github.com/emqx/emqx/pull/19126) パブリッシュフックがメッセージの永続化成功を報告できるようになりました。プラグインが永続化を報告した場合、HTTP パブリッシュ API はサブスクリプションがなくてもメッセージ ID と共に HTTP 200 を返します。

#### アクセス制御

- [#17732](https://github.com/emqx/emqx/pull/17732) API キー作成・更新エンドポイントに `namespace` フィールドを追加しました。これによりオペレーターは `role` 文字列内にネームスペースをエンコードする必要がなくなりました（既存の `ns:<namespace>::<role>` 形式は引き続き有効です）。両方が指定された場合は一致している必要があります。

- [#17813](https://github.com/emqx/emqx/pull/17813) ダッシュボードのユーザーおよび API キーエンドポイントは、特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他のスコープを混在させたスコープリストを拒否します。これら 4 つの特権スコープは管理者相当の権限を持つため、制限付きスコープと組み合わせても意味のある制限はできません。アカウントに管理者相当の権限を持たせる場合は特権のみのスコープリストを、そうでない場合は特権を含まないスコープリストを使用してください。既存の混在スコープは次回更新まで機能しますが、更新時には分割が必要です。

- [#17855](https://github.com/emqx/emqx/pull/17855) ネームスペーススコープのダッシュボード管理者は自身のネームスペース内で API キーの作成、一覧、読み取り、更新、削除が可能になりました。グローバル API キーや他のネームスペースのキーは作成できず、他のネームスペースの API キーは非表示になります。

#### データ統合

- [#17933](https://github.com/emqx/emqx/pull/17933) RabbitMQ コネクターはマルチノードの `servers` リスト（例: `rmq1:5672,rmq2:5672`）をサポートし、接続時フェイルオーバーとプール開始オフセットのローテーションを行います。`servers` 未設定時は既存の `server` と `port` 設定が引き続き有効です。

- [#17944](https://github.com/emqx/emqx/pull/17944) HTTP コネクターおよび HTTP 認証・認可に OAuth2 クライアントクレデンシャル認証を追加しました。有効化すると EMQX は設定されたトークンエンドポイントからアクセストークンを取得・更新し、アウトバウンドリクエストに Bearer 認可ヘッダーとして追加します。

  コネクターのヘルスチェックはトークン取得失敗時に `disconnected` を報告します。OAuth2 を有効にしつつ `Authorization` ヘッダーを指定した設定は拒否されます。

  EMQX はトークンリクエストボディにクライアント ID とクライアントシークレットをフォームフィールドとして送信します。HTTP Basic 認証ヘッダーでの資格情報送信はサポートしません。

- [#18014](https://github.com/emqx/emqx/pull/18014) Datalayers Arrow Flight コネクターはプリペアドステートメントを自動再構築するようになりました。サーバーがプリペアドステートメントを失った場合（例: 再起動後）、クライアントは再作成して書き込み操作を再試行し、書き込み失敗を回避します。

- [#18042](https://github.com/emqx/emqx/pull/18042) DynamoDB コネクターに AWS IAM ロール認証情報サポートを追加しました。

  アクセスキー ID とシークレットアクセスキーが両方省略された場合、EMQX は ECS タスクロールまたは EC2 インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#18081](https://github.com/emqx/emqx/pull/18081) Snowflake Streaming アクションのレジリエンスを改善しました。チャネルの内部状態が同期外れになった場合、失敗した行をリトライし、手動介入なしにチャネルを再オープンしようとします。

- [#18085](https://github.com/emqx/emqx/pull/18085) Kafka、Confluent、Azure Event Hubs プロデューサーに新しい設定オプションを追加しました：

  - `max_batch_age`（アクション）：プロデューサーバッファにこの期間以上滞留したメッセージを送信せず破棄します。`dropped.expired` メトリクスにカウントされます。デフォルトは `infinity`（破棄しない）。
  - `max_retries`（アクション）：この回数のリトライ失敗後にメッセージバッチを破棄します。`failed` メトリクスにカウントされます。リトライカウンターは Kafka が明示的にエラーコードを返した場合のみ増加し、接続喪失後の再送はカウントしません。デフォルトは `infinity`（無限リトライ）。
  - `reconnect_delay`（アクション）：接続喪失後の再接続遅延時間。デフォルトは `2s`（従来はハードコード）。
  - `request_timeout`（コネクター）：Kafka からの応答を待つ最大時間。超過すると接続を再確立します。デフォルトは `30s`。

  また、Kafka クライアントライブラリ（wolff 4.2.1）アップグレードによりメモリモードバッファの `max_linger_time` サポートが復活しました。小さいバッチは最大 `max_linger_time` まで待機してメッセージを集め、プロデュースリクエスト率を低減します。満杯バッチは遅延なく送信されます。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリで JSON Schema draft 2019-09 および 2020-12 のサポートを追加しました。

- [#18137](https://github.com/emqx/emqx/pull/18137) GCP Pub/Sub プロデューサーとコンシューマーはトピック設定に完全修飾トピックパス（`projects/<project-id>/topics/<topic-name>`）を受け入れるようになりました。これによりサービスアカウントのプロジェクトとは異なる GCP プロジェクトのトピックにパブリッシュまたはサブスクライブできます。トピック名のみの場合は従来通りサービスアカウントのプロジェクトに解決されます。コンシューマーはサブスクリプションをサービスアカウントのプロジェクトに作成します。

- [#18515](https://github.com/emqx/emqx/pull/18515) Azure Blob Storage アクションの `blob` テンプレートフィールドは Aggregated S3 アクションの `key` フィールドと同じスキーマ検証を使用し、許可されたバインディングのみを許可します。

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event Hubs コネクターに IPv6 サポートを追加しました。

  - `bootstrap_hosts` で括弧付き IPv6 アドレス（例: `[::1]:9092`、`[fd00::5]:9092,host2:9093`）に接続可能です。
  - IPv6 のみを解決するホスト名や IPv6 アドレスを広告するブローカーに接続可能です。
  - 新しい `socket_opts.ip_family` オプションで IP アドレスファミリーを選択できます。デフォルトの `auto` は IPv4 を優先し、次に IPv6 を試します。`ipv6` に設定すると IPv6 のみ、`ipv4` に設定すると IPv4 のみを使用します。

  アップグレードされた Kafka クライアントライブラリは SASL 再認証中に保留中のリクエストがある場合の同期プロデュースタイムアウトも修正しています。

#### プラグイン

- [#18012](https://github.com/emqx/emqx/pull/18012) EMQX REST API を通じた同期 MQTT リクエスト/レスポンスフロー用の `emqx_sync_request` プラグインを追加しました。ノードローカル CLI 診断でリクエストカウンターや現在の保留状態を確認できます。

#### オブザーバビリティ

- [#17712](https://github.com/emqx/emqx/pull/17712) オペレーター向け診断モジュール `emqx_session_tool` を追加しました。リモートコンソールから呼び出せます。`emqx_session_tool:top_by(mqueue_len)`（または `mqueue_dropped`、`inflight_cnt` など）を使い、多数接続のクラスターでクライアントリストをページングせずにセッションのトップ K を見つけられます。スキャンはチャネルレジストリをストリームし、結果を限定してキャッシュ済みセッションメトリクスを読み取ります。`emqx_session_tool:cluster_top_by/1` は全クラスター ノードの結果を集約します。

- [#18528](https://github.com/emqx/emqx/pull/18528) OpenTelemetry 統合エクスポーターのエンドポイントはスキームと明示的なポートを含む有効な URL である必要があります。サポートされるスキームは `http` と `https` です。

#### パフォーマンス

- [#18185](https://github.com/emqx/emqx/pull/18185) サブスクリプション HTTP API の深いページクエリを改善しました。各ターゲットノードでメモリ内にサブスクリプション行を蓄積し、ページネーションバッチごとの RPC を回避します。

- [#18229](https://github.com/emqx/emqx/pull/18229) データ統合送信パスの CPU オーバーヘッドを削減しました。ブローカーはアクションやソースでないリソース経由のメッセージごとにフォーマット済みエラーストリングを生成しなくなり、高負荷時の長スケジューラー警告を防止します。

- [#19240](https://github.com/emqx/emqx/pull/19240) MQTT PUBLISH メッセージ受信時の一時メモリ割り当てを削減し、パケット検証動作は変更しません。

#### デプロイメント

- [#18037](https://github.com/emqx/emqx/pull/18037) Enterprise Linux 10（EL10）パッケージを追加しました。Red Hat Enterprise Linux 10、Rocky Linux 10、互換ディストリビューション向けです。

- [#18127](https://github.com/emqx/emqx/pull/18127) macOS 26（Tahoe）パッケージのリリースを開始しました。

### バグ修正

#### セキュリティ

- [#16389](https://github.com/emqx/emqx/pull/16389) OAuth2 の `client_secret` が認証、認可、ゲートウェイ、HTTP コネクターの設定読み取り API でプレーンテキストで返される問題を修正しました。API レスポンスではマスクされ、マスク済み値を再送信すると保存済みシークレットは変更されません。

- [#17644](https://github.com/emqx/emqx/pull/17644) `plain` パスワードハッシュアルゴリズムが大文字小文字のみ異なるパスワードを認証で受け入れる問題を修正しました。

- [#17653](https://github.com/emqx/emqx/pull/17653) Prometheus 設定 API がプッシュゲートウェイヘッダーの `Authorization` ヘッダー値を返すセキュリティ問題を修正しました。API はこれらの値をマスクします。

- [#17654](https://github.com/emqx/emqx/pull/17654) `POST /authentication` で認証器を作成した際に JWT HMAC シークレット、HTTP `Authorization` ヘッダー、リクエストボディのパスワードなどのプロバイダーシークレットがマスクされず返される問題を修正しました。作成レスポンスは一覧・取得エンドポイントと同様にマスクします。

- [#17657](https://github.com/emqx/emqx/pull/17657) 生の `authorization` と `cookie` ヘッダーがプラグイン API コールバックに転送されるセキュリティ問題を修正しました。これらの資格情報を含むヘッダーはプラグインコードに届く前にマスクされます。

- [#17739](https://github.com/emqx/emqx/pull/17739) ログ、トレース、監査レコードの機密データマスクを改善しました。

- [#17765](https://github.com/emqx/emqx/pull/17765) 複数のゲートウェイブローカー経路で認可チェック漏れを修正しました。

  MQTT-SN のメッセージパブリッシュ、JT808 上流パブリッシュと自動ダウンリンクサブスクライブ、GBT32960 上流パブリッシュと自動ダウンリンクサブスクライブ、OCPP 上流パブリッシュと自動ダウンリンクサブスクライブはパブリッシュやサブスクライブ前に認可をチェックします。

- [#17787](https://github.com/emqx/emqx/pull/17787) HTTP コネクターの `ehttpc` ワーカーがリクエスト中に強制終了された際のエラーログにリクエストヘッダーが含まれる問題を修正しました。

  リクエスト中に `ehttpc` ワーカーが削除された場合、EXIT 理由に元の `gen_server:call` 引数（リクエストヘッダー含む）が含まれていました。これらの引数はログ出力前に削除されます。

- [#17790](https://github.com/emqx/emqx/pull/17790) TOTP 共有シークレットが初回 MFA 設定時の `dashboard_login_failed` サーバーログに書き込まれる問題を修正しました。

- [#17791](https://github.com/emqx/emqx/pull/17791) 設定更新時に出力される `cluster_rpc_apply_result` と `cluster_rpc_apply_ok` のデバッグログに JWT HMAC キーのバイト列が表示される問題を修正しました。

  マスク処理は内部 JWK レコード形状を認識し、ログ出力前にプレースホルダーに置換します。`jwk` フィールドも機密情報として扱います。

- [#17853](https://github.com/emqx/emqx/pull/17853) コネクターのデバッグログにおける機密 HTTP リクエストヘッダーのマスクを改善しました。`x-api-key`、`x-auth-token`、`api-key`、`cookie` ヘッダーはコネクター状態でシークレットとして保存され、トレース・デバッグレベルでの出力時に値が表示されません。共有ヘッダーマスクヘルパーはコネクターのテンプレートパーサーが生成する iolist 形式のヘッダー名も認識し、感度チェック漏れを防止します。

- [#17888](https://github.com/emqx/emqx/pull/17888) LwM2M ゲートウェイが登録・更新 MQTT レポートに `password`、`secret`、`private_key`、`access_token` などの機密 REGISTER クエリフィールドを含める問題を修正しました。

- [#17974](https://github.com/emqx/emqx/pull/17974) 接続ログで生の MQTT パケットデータをデフォルトでマスクするようにしました。信頼済みクライアント IP アドレスはリスナーごとに許可リスト化できます。

- [#18005](https://github.com/emqx/emqx/pull/18005) CLI 監査ログに機密コマンド引数が記録される問題を修正しました。

- [#18051](https://github.com/emqx/emqx/pull/18051) CoAP デバッグログで機密 URI クエリ値が漏洩する問題を修正しました。

- [#18146](https://github.com/emqx/emqx/pull/18146) ダッシュボードと管理 API のスコープベース認可を強化し、同等のリクエストパス間でアクセス制御チェックが一貫して適用されるようにしました。

- [#18293](https://github.com/emqx/emqx/pull/18293) QUIC スタックを quicer-0.4.8（msquic 2.5.7）にアップグレードしました。CVE-2026-32179 のセキュリティ更新を含みます。

- [#18302](https://github.com/emqx/emqx/pull/18302) Elasticsearch アクションの `index` と `id` 値はリクエストパス作成時に URL エンコードされるようになりました。これにより `#` や `/` などの文字が単一パスセグメント内のリテラルとして扱われ、リクエストターゲットを変更しません。JSON リクエストボディは影響を受けません。

- [#18314](https://github.com/emqx/emqx/pull/18314) HTTP API は GCP Pub/Sub プロデューサー、コンシューマー、BigQuery コネクターの JSON サービスアカウント認証設定読み取り時にサービスアカウント JSON 値をマスクします。

- [#18330](https://github.com/emqx/emqx/pull/18330) 読み取り専用 REST エンドポイントはクリアテキストのシークレットを返さなくなりました：

  - `GET /listeners` と `GET /listeners/{id}` はリスナーの `ssl_options.password` を `******` と表示します。
  - `GET /exhooks` と `GET /exhooks/{name}` は gRPC クライアントの `ssl.password` を `******` と表示します。
  - `POST /license` の監査ログエントリはリクエストボディを `******` と記録し、ライセンスキーが `GET /audit` 結果に表示されません。

  リスナーや exhook サーバーを `******` プレースホルダーを含むボディで更新しても保存済みシークレットは変更されません。

- [#18344](https://github.com/emqx/emqx/pull/18344) HOCON を 0.46.3 にアップグレードしました。このリリースは配列型設定フィールド内の機密値を `******` と表示し、設定検証エラーログで機密フィールド値を出力しなくなりました。

- [#18391](https://github.com/emqx/emqx/pull/18391) 認証キャッシュキーの衝突を修正しました。異なる資格情報が同一バイト列に連結される場合、キャッシュエントリを共有し、キャッシュ TTL 内で別クライアントの認証結果を受け取る問題がありました。

- [#18580](https://github.com/emqx/emqx/pull/18580) `bin/node_dump` スクリプトで生成される `conf.hocon` ファイルの機密設定値をマスクしました。

  設定スキーマで機密とマークされた `dashboard.default_password` や `license.key` などの値は `******` と書き込まれます。修正前は固定リストのキー名のみマスクされていたため、これらの値はプレーンテキストで書き込まれていました。

- [#18708](https://github.com/emqx/emqx/pull/18708) デバッグモード有効時に Erlang クッキーとライセンスキーがシェルトレース出力に表示される問題を防止しました。

  `bin/emqx` コマンドを `DEBUG=1` または `DEBUG=2` で実行しても Erlang クッキーやライセンスキーはシェルトレースに表示されません。

- [#18836](https://github.com/emqx/emqx/pull/18836) クラスター設定同期のデバッグログに成功した設定変更結果を含めなくなりました。

  結果には HTTP 認証器ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、マスク処理が適用されていませんでした。

- [#18853](https://github.com/emqx/emqx/pull/18853) 監査ログ有効時に SSO MFA 設定および検証資格情報がマスクされず保存される問題を修正しました。

  SSO MFA リクエストボディは監査記録に `username` と `backend` のみを保持し、一時トークン、TOTP コード、未知の資格情報フィールドは監査ファイルや監査データベースに書き込む前にマスクされます。

- [#18855](https://github.com/emqx/emqx/pull/18855) クライアント証明書で認証されたDTLSクライアントのMQTT-SNセッションのウェイクアップ認可を修正しました。証明書に紐づくセッションは、同一のピア証明書を提示した場合にのみ新しいアソシエーションから再開できます。クライアント証明書なし、または異なる・再発行された証明書でのウェイクアップは拒否されます。

  平文UDPおよび証明書なしのDTLSクライアントは、従来のClientIdのみのPINGREQウェイクアップ動作を維持します。

- [#18959](https://github.com/emqx/emqx/pull/18959) MQTTリスナーは、最初のパケットがCONNECTでない場合、パケット本体を読み込む前に接続を即座に閉じるようになりました。

- [#19027](https://github.com/emqx/emqx/pull/19027) GB/T 32960ゲートウェイの修正：ログイン時に認証されたVINと異なるヘッダーVINのフレームを拒否し、既に確立された接続での車両ログインを拒否します。以前は、ある車両として認証された接続が別の車両のテレメトリをパブリッシュでき、VINを切り替えても前の車両のセッション状態を保持して再ログインできました。

- [#19036](https://github.com/emqx/emqx/pull/19036) ゲートウェイログの資格情報漏洩を修正しました。起動中にゲートウェイ接続が終了した場合（例：DTLSハンドシェイク失敗後）、スーパーバイザーの違反レポートに接続引数全体が含まれ、`clientinfo_override.password`やゲートウェイ認証設定が露出していました。これらの値はログに記録されなくなりました。

- [#19037](https://github.com/emqx/emqx/pull/19037) ゲートウェイのデバッグログで生のデータグラムに含まれる資格情報が露出しないようにしました。`received_data`、`received_udp_proxy_data`、`send_data`イベントはバイトサイズのみをログに記録し、解析済みパケットはプロトコルレベルでマスクされた状態でログに残ります。

  CoAPゲートウェイは`POST /mqtt/connection`経由で発行されたセッショントークンや、短縮クエリアイリアス`t`および`p`で渡された資格情報もマスクします。マスクは解析済みパケットログと拒否リクエストログに適用されます。

- [#19098](https://github.com/emqx/emqx/pull/19098) `GET /api/v5/schema_registry`、`GET /api/v5/schema_registry/:name`、`GET /api/v5/opentelemetry`の設定応答を強化し、返される設定内の資格情報を含む値をマスクしました。対応する作成・更新エンドポイントはマスクされた値を受け入れ、保存済みの値を上書きしません。

- [#19142](https://github.com/emqx/emqx/pull/19142) Gatewayのlookup CLIコマンドが認証資格情報やクライアント情報オーバーライドのパスワードを露出していた問題を修正しました。機密性の高いGateway設定値はlookup出力からマスクされます。

- [#19175](https://github.com/emqx/emqx/pull/19175) RPC認証の安全でないフォールバックを削除しました。クラスターのノードは常にチャレンジレスポンスハンドシェイクでバックプレーンRPC接続を認証します。以前はハンドシェイク失敗時にErlangクッキーをピアに送信していました。

  `rpc.insecure_fallback`設定キーは無効化されました。これはEMQX 5.3.0未満のバージョンとのクラスター形成に使われていました。設定ファイルに残っていても無視されます。

#### Core MQTT 機能

- [#18111](https://github.com/emqx/emqx/pull/18111) `mqtt.strict_mode`有効時、MQTT v3.1のCONNECTパケットでユーザー名フラグなしにパスワードフラグが設定されている場合は拒否されるようになりました。これはMQTT v3.1.1の既存動作に合わせたもので、MQTT v3.1仕様ではユーザー名なしでパスワードを提供するのは無効とされています。

  さらに接続ログの可読性を向上し、パスワード未指定時はCONNECTパケットトレースに`Password=undefined`と表示されるようになりました（以前は空パスワードと区別不可）。ログの`peername`フィールドは常に`10.0.0.1:54123`のようなプレーン文字列で表示されます。

- [#18181](https://github.com/emqx/emqx/pull/18181) バースト値が`0`に設定されたレートリミッターが追加のバーストを許可していた問題を修正しました。これによりMQTT配信メッセージレート制限などが設定より緩くなる場合がありました。

- [#18236](https://github.com/emqx/emqx/pull/18236) ソケットベースのTCPリスナーを使うクライアントが高負荷時に予期せず切断される問題を修正しました。準備完了信号が未準備ソケットに届くことが原因でした。

  ```
  [error] crasher: initial call: emqx_socket_connection:init/4, ..., error: {{case_clause,{select,{select_info,recv,#Ref<...>}}},[{emqx_socket_connection,handle_msg,2,[{file,"emqx_socket_connection.erl"},{line,827}]}, ...
  ```

- [#18357](https://github.com/emqx/emqx/pull/18357) [#18375](https://github.com/emqx/emqx/pull/18375) ノード起動完了までMQTT接続を拒否するようになり、認証・認可・プラグインフックが有効になる前にリスナーがトラフィックを処理しなくなりました。

  `GET /status` APIは起動完了までHTTP 503を返すため、ロードバランサーは新規接続をクラスター内の他ノードへルーティングできます。

  起動完了前のノードへのクラスター参加要求は「後で再試行してください」というメッセージで拒否されます。

- [#18523](https://github.com/emqx/emqx/pull/18523) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。

  以前はリスナーがクライアントトラフィックを受け続け、パブリッシュ経路のアプリケーションが停止している間にルールエンジンなどで`hook_callback_exception`エラーがログに多発していました。リスナーを先に停止することで、アプリケーション停止中にクライアントトラフィックが処理されなくなりました。

  またシャットダウン開始時点で`GET /status`がノード非稼働を報告し、ロードバランサーが新規接続を停止します。

- [#18585](https://github.com/emqx/emqx/pull/18585) MQTT仕様に従い、同じクライアントIDで新規接続が確立された場合、接続を超えて存続しないセッションを終了するようにしました。MQTT 5.0のSession Expiry Interval 0やMQTT 3.1.1のClean Session 1接続が対象です。

  修正前は新接続が旧セッションのサブスクリプションやキューイングメッセージを引き継ぎ、Will Delay Intervalが0より大きい遺言メッセージは黙って破棄されていました。修正後は新接続が新規セッション（CONNACK Session Present 0）を開始し、旧接続は理由コード0x8E（Session taken over）でDISCONNECTされ、遺言メッセージは引き継ぎ時にパブリッシュされます。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTTおよびGatewayリスナー作成時に、64バイトを超える名前や制限付き名前形式に合致しない名前は明確な`BAD_REQUEST`応答で拒否されるようになりました。既存の長い名前のリスナーは編集可能なままです。

#### Durable Storage とメッセージキュー

- [#17733](https://github.com/emqx/emqx/pull/17733) Durable Storageサブスクリプション復旧後に空のストリームバッファが復元できないMQコンシューマの問題を修正しました。

- [#18143](https://github.com/emqx/emqx/pull/18143) Durable共有サブスクリプションで、サブスクライバーが別ノードに接続している場合に共有サブスクリプションリーダーと通信できない問題を修正しました。これによりCPU使用率の異常なスパイクが発生していました。

- [#19008](https://github.com/emqx/emqx/pull/19008) メッセージキューのガベージコレクションで、シャードメタデータ読み込み失敗時に耐久ストレージ世代が継続的に作成され、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

#### ルールエンジン

- [#17725](https://github.com/emqx/emqx/pull/17725) 6.0.3、6.1.2、6.2.1で導入されたバグを修正しました。テナントネームスペース（`client_attrs.tns`）を持つパブリッシャークライアントのメッセージに対し、グローバルルールが`FROM`トピックのマッチを停止していました。

  `rule_engine.limit_selects_in_namespace`が有効（デフォルト）時、グローバルルールはシステム全体の可視性を維持し、任意のネームスペースのメッセージにマッチします。ネームスペース内で作成されたルールは自身のネームスペースに限定されます。

  ネームスペース制限を完全に無効化したい場合は`rule_engine.limit_selects_in_namespace = false`を設定してください。

- [#17957](https://github.com/emqx/emqx/pull/17957) `rule_engine.limit_selects_in_namespace = true`時に複数のルールイベント（例：`$events/client/connack`）がグローバルネームスペースでトリガーされない問題を修正しました。

- [#18049](https://github.com/emqx/emqx/pull/18049) `rule_engine.limit_selects_in_namespace = true`設定時にアラームの有効化/無効化トリガーのグローバルルールが発火しない問題を修正しました。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリのdraft-06 JSON Schemaで`examples`注釈を使用すると、正しいデータが無効と判定される問題を修正しました。

- [#18198](https://github.com/emqx/emqx/pull/18198) JSONスキーマレジストリの2つの問題を修正しました：

  - 非ASCII文字（例：中国語のプロパティ名や例値）を含むスキーマをHTTP API経由で登録可能になりました。以前は内部`badarg`エラーで失敗していました。
  - 定義名に非ASCII文字を含む`$ref`参照が、パーセントエンコード形式（例：`#/definitions/%E5%A7%93%E5%90%8D%E7%B1%BB%E5%9E%8B`）および生のUTF-8形式で正しく解決されるようになりました。以前は解決失敗し、内部`badmatch`エラーでデコードに失敗していました。

  さらに、JSONスキーマに準拠しないペイロードはルールエンジンのデコード時に明確なスキーマ検証エラーを出力し、内部エラーにならなくなりました。

- [#18303](https://github.com/emqx/emqx/pull/18303) Sparkplug Bのエイリアスから名前へのマッピングは、MQTTクライアントが直接パブリッシュしたメッセージのみに限定されるようになりました。ブリッジや他の内部経路経由のメッセージはマッピングを共有しなくなり、パブリッシャー間での誤ったメトリック名適用を防止します。その結果、`spb_decode`はMQTTブリッジ経由のデータメッセージでエイリアスをメトリック名に解決しなくなりました。

- [#18527](https://github.com/emqx/emqx/pull/18527) スキーマ検証、メッセージ変換、ルールエンジントピックインデックステーブルが利用不可時にメッセージをパブリッシュすると、ログに繰り返し`badarg`エラーが出る問題を修正しました。現在は検証・変換・ルールマッチなしとして処理され、ブローカーはスロットルされた`topic_index_table_missing`メッセージをログに記録します。インデックステーブルは所有プロセスの再起動に耐え、アプリケーションシャットダウン時にフックより先にテーブルが削除されることで、パブリッシュ時にテーブルが見つからない既知のウィンドウが解消されました。

- [#19099](https://github.com/emqx/emqx/pull/19099) ルールエンジンの一部SQL関数を改善し、各ルールが同じネームスペース内のルールで書き込まれたデータのみアクセスできるようにしました。グローバルネームスペースのルールは引き続きグローバルデータ空間を共有します。

#### データ統合

- [#17598](https://github.com/emqx/emqx/pull/17598) 認証が必要なMongoDB 8.0+への接続失敗を修正しました。ドライバーは認証前に`buildInfo`を問い合わせて認証方式を選択していましたが、MongoDB 8.0は認証済み呼び出し元に制限しています。ドライバーはプローブをスキップし、すべての対応MongoDBバージョンで受け入れられるSCRAM-SHA-1を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備・状態チェックを修正し、SQLを実行せずに解析し、サポートされないトップレベルのDDL/DCL/TCL文を拒否するようにしました。ペイロードプレースホルダーが最後のバインドパラメーターの場合の4000バイト超のテキストペイロードも改善しました。

- [#17625](https://github.com/emqx/emqx/pull/17625) GCP PubSub Consumer Sourceで、サービスアカウントにトピックのサブスクリプション作成権限がない場合に初期作成されると、権限付与後も`connected`にならない問題を修正しました。

- [#17649](https://github.com/emqx/emqx/pull/17649) GCP Pub/Sub Consumerコネクターの起動・停止の応答性を改善しました。遅延や過負荷の接続がタイムアウトを引き起こし、設定と不整合な状態でコネクターが動作することがありました。

- [#17681](https://github.com/emqx/emqx/pull/17681) PostgreSQLコネクターのバッチ書き込みで、プリペアドステートメント無効時に発生していた問題を修正しました。

  同一接続での同時バッチが生のSQL解析を混在させ、PostgreSQLプロトコルエラーで失敗していました。テーブル存在チェックはコネクターのワーカー経由で直列化され、バッチ実行と混在しません。

- [#17717](https://github.com/emqx/emqx/pull/17717) Confluent ProducerコネクターでTLSピア検証を有効化するオプションを追加しました。

- [#17718](https://github.com/emqx/emqx/pull/17718) GCP Pub/Sub Producer、GCP Pub/Sub Consumer、BigQueryコネクターでTLSピア検証を有効化するオプションを追加しました。

- [#17859](https://github.com/emqx/emqx/pull/17859) MQTTコネクターのIPv6ブローカー接続対応を修正しました。

  以前はIPv6リテラル（例：`[::1]:1883`）が保存時に`bad_host_port`検証エラーで拒否され、IPv6のみ解決するホスト名はIPv4接続を試みて「ホスト解決不可」エラーになっていました。

  サーバーアドレスパーサーは角括弧付きIPv6リテラル（例：`[::1]`、`[::1]:1883`、`mqtt://[::1]:1883`）を受け入れ、MQTTコネクターは接続時にIPv6プローブを有効化し、IPv6のみのブローカーにも接続可能になりました。

  MQTTコネクターとクラスターリンクの`server`アドレスは公式MQTT URIスキームの`mqtt`（プレーンTCP）と`mqtts`（TLS）を受け入れます。例：`mqtt://broker:1883`、`mqtts://broker:8883`。スキームなしの`host:port`も引き続き受け入れます。その他のスキームは`unsupported_scheme`検証エラーで拒否されます。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクター更新後にアクションバッファワーカーがブロックされ、メッセージが次のリトライまでキューに残る問題を修正しました。

- [#17955](https://github.com/emqx/emqx/pull/17955) GreptimeDBの非同期バッチが低書き込みレート時のヘルスチェック後にフラッシュされず残る問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) KafkaやPulsarコネクターがヘルスチェックタイムアウト時に`disconnected`に遷移し、内部キューを再作成する問題を修正しました。現在は`connecting`に遷移します。

- [#17970](https://github.com/emqx/emqx/pull/17970) SSRF保護有効時に、ポリシーでブロックされた既存コネクターのアドレスが原因でコネクター管理操作が妨げられる問題を修正しました。

  以前はSSRF保護有効化や拒否リスト拡張後に関連しないコネクター操作が内部エラーで失敗し、影響を受けたコネクター削除時にアクションやルールは削除済みでもコネクターが残ることがありました。

  SSRF保護はHTTPおよびMQTTコネクターに適用され、作成・更新時にブロックされたアドレスは拒否されます。有効化・無効化・削除はブロックされず、他のコネクタータイプはポリシー対象外です。

- [#17973](https://github.com/emqx/emqx/pull/17973) Kafkaプロデューサーアクションのリトライメトリクスを修正しました。`retried`、`retried.success`、`retried.failed`カウンターはブローカー再接続後に内部バッファが再送したメッセージを反映し、オペレーターがリトライメッセージの最終結果を把握可能になりました。以前は内部リトライ数に関わらずこれらカウンターは常に`0`でした。`success`と`failed`カウンターは影響を受けず重複カウントされません。

- [#17982](https://github.com/emqx/emqx/pull/17982) GCP Pub/Sub ConsumerはHTTP/2を使用し、プルリクエストがタイムアウトするとキャンセルします。これによりGCPサーバーにメッセージを新規プルリクエストにリース可能と明確に通知し、テールレイテンシを削減します。

- [#18055](https://github.com/emqx/emqx/pull/18055) クラスター内の異なるノードでSnowflake Streaming Actionsが以下のエラーで失敗し始める問題を修正しました：

  ```
  {unrecoverable_error,#{body => <<"{\"code\":\"STALE_CONTINUATION_TOKEN_SEQUENCER\",\"message\":\"Channel sequencer in the continuation token is stale. Please reopen the channel\"}">>,...
  ```

- [#18174](https://github.com/emqx/emqx/pull/18174) MQTTコネクターはサーバーアドレスのスキームとSSL設定が不整合な場合（例：TLS無効で`mqtts://`指定）に明確なエラーメッセージを報告します。

  以前は内部エラーと騒がしいログを出し、TLSポートにプレーンTCP接続を試みてサーバー応答を解釈できませんでした。非MQTTデータ受信時も明確な説明を出力します。

- [#18270](https://github.com/emqx/emqx/pull/18270) GreptimeDBコネクターがワーカー強制停止後に残った古いgRPCチャネルで再起動に失敗する問題を修正しました。

- [#18274](https://github.com/emqx/emqx/pull/18274) Tablestoreコネクターのヘルスチェックが毎回すべての時系列テーブルを列挙していた問題を修正しました。ヘルスチェックは設定された`probe_table_name`に対する`DescribeTimeseriesTable`プローブを使い、未設定時のみ全時系列テーブルの列挙にフォールバックします。

- [#18299](https://github.com/emqx/emqx/pull/18299) SnowflakeコネクターのTLS（`ssl`）設定がアウトバウンドHTTPS接続（StreamingおよびAggregatedモード）に適用されていなかった問題を修正しました。`verify`、`cacertfile`、クライアント証明書、`server_name_indication`などの設定は受け入れられ表示されていましたが、実際の接続には反映されていませんでした。設定値は正しく反映されます。`ssl`設定をカスタマイズしていないコネクターは従来の動作を維持します。

- [#18392](https://github.com/emqx/emqx/pull/18392) 同名だが異なるネームスペースの集約アクション（S3、S3Tables、Azure Blob Storage、Snowflake Aggregated）が一時ファイルの作業ディレクトリを共有していた問題を修正しました。

- [#18449](https://github.com/emqx/emqx/pull/18449) PostgreSQLアクションでデータ書き込み中に`sock_closed`エラーを受け取るまれな競合状態を修正しました。このエラーは回復不能ではなく回復可能として扱われます。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server、MySQLブリッジ（バッチ挿入有効時）でテンプレート化されたINSERT SQL文の処理を修正しました。

  以前は手動入力のテンプレートの構文エラーや補間問題でSQLが不正になることが多々ありました。

  現在はアクション作成時にSQL文を完全に解析し、不正なSQLは拒否されます。レンダリング時には正しいエスケープが強制されます。EMQXは一貫性のためSQL機能を制限し、コメントは拒否しますが、定数値、文字列と文字列補間、算術、関数、条件式、条件演算子の大部分をサポートします。

  MySQLは`ON DUPLICATE KEY UPDATE`をサポートし、ClickHouseは`FORMAT Values`と`FORMAT JSONCompactEachRow`、TDengineは`INSERT ... USING ... TAGS`とテーブル識別子補間をサポートします。

  MySQLテンプレートの一貫したレンダリングのため、MySQLブリッジはすべての接続で`ANSI_QUOTES`と`NO_BACKSLASH_ESCAPES`モードを無条件に無効化し、それに応じて文を扱います。

  ClickHouseブリッジはSQLテンプレートからバッチ値区切り文字を推測し、設定の`batch_value_separator`を無視します。

- [#18763](https://github.com/emqx/emqx/pull/18763) TDengineアクションのエラー報告を修正しました。アクションが見つからない場合、エラーにコネクターIDではなくアクションIDを表示するようにしました。以前は有効なコネクターIDが無効と誤認されていました。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合のSQLテンプレートレンダリングを修正しました。Dorisのバッチ挿入はDoris互換の構文とエスケープを使用し、MySQLテンプレートはエスケープされたドル記号を正しく処理します。

- [#18859](https://github.com/emqx/emqx/pull/18859) 設定更新時にHTTPヘッダー名の大文字・小文字のみ変更すると保存値が消失する問題を修正しました。

- [#18941](https://github.com/emqx/emqx/pull/18941) 高負荷書き込み時にGreptimeDBコネクターが接続・切断を繰り返す問題を修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDBが応答しない場合のみ失敗します。

- [#18945](https://github.com/emqx/emqx/pull/18945) RocketMQアクションでブローカーに存在しないトピックを扱う際の問題を修正しました。

  トピックが名前サーバーにルートを持たず、ブローカーがトピックを自動作成しない場合（例：Alibaba Cloudの名前空間単位トピック作成）、すべてのメッセージが`case_clause`エラーで破棄され、ログにメッセージ全体が毎回書き込まれていました。現在は：

  - プレースホルダーを含まないトピックは毎回のヘルスチェックで存在確認され、存在しない場合はトピック名とネームスペースを含むメッセージと共に`disconnected`を報告し、メッセージはバッファに保持されリトライされ、トピック作成後の最初のヘルスチェックで回復します。
  - プレースホルダーを含むトピックが存在しないメッセージは読みやすい`topic_not_found`エラーで破棄され、ログにペイロードは含まれません。
  - ネームスペース設定時、デフォルトの自動作成トピック`TBW102`は`<namespace>%TBW102`としてリクエストされ存在しなかったため、ネームスペース内で自動作成できませんでした。デフォルトトピックはJavaクライアントと同様に素の名前でリクエストされます。

  また、プロデューサー不稼働時に2分ごとに発生・解除されていたコネクターアラームを修正しました。名前サーバーは120秒後にアイドル接続を閉じ、クライアントはすぐに再接続し、1回のヘルスチェックで`connecting`を報告しなくなりました。

- [#18987](https://github.com/emqx/emqx/pull/18987) ヘルスチェックのタイムアウト時に`resource_opts.health_check_timeout`が適用されない統合を修正しました。

  対象統合：

  - Cassandra Connector
  - DynamoDB Connector
  - GCP PubSub Consumer Source
  - IoTDB Connector（Thriftドライバー）
  - Snowflake Aggregated Connector
  - SQLServer Connector
  - TDEngine Connector
  - MySQL Connector
  - Doris Connector
  - Postgres Connector

- [#19108](https://github.com/emqx/emqx/pull/19108) 高負荷時にGCP Pub/Sub ProducerおよびHTTPアクションがリモートサーバーの接続切断で稀に`{error,closed}`を回復不能エラーとして報告する問題を修正しました。これらのエラーは回復可能として扱われます。

- [#19313](https://github.com/emqx/emqx/pull/19313) HTTPベースのコネクター（HTTP Server、GCP Pub/Sub Producer、Couchbase、Snowflake）で応答なし接続検出を改善しました。

  以前はリクエスト応答待ちの接続は`resource_opts.request_ttl`＋`max_inactive`の全タイムアウト後に再接続されていました。大きな`request_ttl`は再接続を遅延させ、`request_ttl = infinity`は再接続を阻止していました。

  現在はリクエスト応答待ちかつ接続経由で60秒以上リクエスト送信がない場合、または`max_inactive`がそれより長い場合は`max_inactive`時間で再接続します。デフォルト設定（`request_ttl`45秒、`max_inactive`10秒）は影響を受けません。

  この変更は約50秒以上の`request_ttl`設定のコネクターに影響します。60秒以上応答にかかる可能性がある場合は`max_inactive`を最長応答時間以上に設定してください。

#### クラスタリング

- [#17995](https://github.com/emqx/emqx/pull/17995) 永続化された`mqtt.max_packet_size`がローカル設定と異なるクラスター参加時にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナー更新の副作用をスキップし、EMQXアプリケーション起動時に同期された設定からリスナーを作成します。

- [#17999](https://github.com/emqx/emqx/pull/17999) コミュニティ（シングルノード）ライセンスのノードがクラスタリング対応ライセンスを持つピアのクラスターに参加すると、ピアのライセンス同期前に`SINGLE_NODE_LICENSE`エラーで起動拒否し、再起動監視下でクラッシュループする問題を修正しました。ノードはクラスタリングライセンスの同期を有界の猶予期間待機してから起動します。猶予期間経過後にクラスタリングライセンスを持つノードがないクラスターは拒否されます。

- [#18077](https://github.com/emqx/emqx/pull/18077) ノードが完全起動前に`cluster join`要求（CLIまたはAPI）を受けるとクラッシュする問題を修正しました。参加処理が内部データベースを再起動し、アプリケーション起動中にノード全体が停止していました。要求は明確なエラーメッセージで拒否され、ノード完全起動後に再試行してください。

- [#18347](https://github.com/emqx/emqx/pull/18347) Mnesia RocksDBバックエンドの問題を修正しました。コアノードがオフライン中にキー削除が発生するとテーブル不整合が起き、Dashboardログインロックの解放遅延やEMQXスキーマレジストリの古いスキーマ削除漏れによるディスク容量浪費が発生していました。

- [#18537](https://github.com/emqx/emqx/pull/18537) クラスターリンクの一時的なメッセージ転送接続エラーを回復可能として分類しました。ネットワーク断による影響メッセージはバッファリングされリトライされ、失敗としてカウントされません。

- [#19136](https://github.com/emqx/emqx/pull/19136) クラスターリンクでピアクラスタ接続が失われた際にフライト中のメッセージが破棄される問題を修正しました。接続タイムアウト、DNS解決失敗、トランスポートエラーなど接続が失われた・未確立と判定される失敗は回復可能として扱い、影響メッセージはリクエスト期限までリトライされます。

- [#19144](https://github.com/emqx/emqx/pull/19144) セッションレジストリのクリーンアップ処理が、クライアント切断時に停止していた問題を修正しました。切断クライアント検出後も古い登録削除を継続します。

- [#19160](https://github.com/emqx/emqx/pull/19160) コアノードのクラスター参加・離脱時に発生する可能性があった`mria`クラッシュを修正しました。

#### 設定管理

- [#17773](https://github.com/emqx/emqx/pull/17773) 設定更新コマンド（REST APIおよびCLI）が、クラスタRPC層が予期しない理由で中断した際に`function_clause`クラッシュレポートを出していた問題を修正しました。例：ノード起動や復旧中にクラスタRPCテーブルが未準備の`{no_exists, cluster_rpc_mfa}`。このような失敗は構造化エラーとして呼び出し元に返されます。

- [#18277](https://github.com/emqx/emqx/pull/18277) `cluster.hocon`への設定変更永続化の信頼性を改善しました。更新はファイル置換前に書き込み・同期され、バックアップ用の前ファイル読み込み失敗が新設定保存を妨げなくなりました。

- [#18383](https://github.com/emqx/emqx/pull/18383) `PUT /configs`で無効なUnicodeエスケープシーケンスを含む設定を送信すると内部エラーになっていた問題を修正しました。現在は無効なエスケープを特定する検証エラーを返します。

- [#18444](https://github.com/emqx/emqx/pull/18444) 設定ファイルでバイトサイズ単位`b`と`B`が引用符必須だった問題を修正しました。

  `max_packet_size = 1MB`は受け入れられましたが、`max_packet_size = 1B`は解析失敗し`"1B"`と書く必要がありました。すべてのバイトサイズ単位は引用符なしで受け入れられます。

- [#18464](https://github.com/emqx/emqx/pull/18464) 設定更新中にExHookサーバーが不健康になるまれなクラッシュを修正しました。マネージャーは設定されたサーバー順序を維持し、サーバー再接続中も設定変更を処理し続けます。

- [#19120](https://github.com/emqx/emqx/pull/19120) `emqx ctl conf load --merge`および`PUT /api/v5/configs?mode=merge`で、読み込んだ設定に含まれないフィールドの保存値をデフォルトにリセットせず保持するようにしました。マージは既存設定に対して行われ、`authorization.sources`が省略されても保存済み値を保持します。置換モードは変更ありません。

- [#19163](https://github.com/emqx/emqx/pull/19163) `emqx ctl conf load --namespace <ns> --merge`が読み込んだ設定をネームスペースの保存済み設定にマージするように修正しました。以前はグローバル設定にマージされ、グローバル値がネームスペースにコピーされていました。

#### アクセス制御

- [#17646](https://github.com/emqx/emqx/pull/17646) JWT認証で使用するJWKS取得クライアントのHTTP/1.1準拠問題を修正しました。以前のバージョンはErlang/OTPの`inets` HTTPクライアントの長年のデフォルトにより空の`TE:`ヘッダーを送信していました（`inets` 9.4.2 / OTP 28.1で修正済み）。PingFederateなど一部IDプロバイダーはこのリクエストを拒否します。EMQXはJWKS取得時に明示的かつ有効な`TE: trailers`ヘッダーを送信します。

- [#17975](https://github.com/emqx/emqx/pull/17975) `/tracing`設定エンドポイント（`PUT /api/v5/tracing`）はグローバル管理者に制限されました。ネームスペース付きダッシュボード管理者やAPIキーはグローバルの`[trace]`設定を変更できず、HTTP 403で拒否されます。

- [#18009](https://github.com/emqx/emqx/pull/18009) ダッシュボードユーザーAPIでデフォルト管理者の説明（ノート）だけを編集するとエラーになる問題を修正しました。

  ユーザーAPIはロールの暗黙的な完全スコープセット（および`unset`値）と一致するスコープリストを「明示的なスコープなし」として扱い、管理者の読み取り-修正-書き込みが失敗しなくなりました。該当ユーザーは将来互換の暗黙的スコープを保持します。

- [#18196](https://github.com/emqx/emqx/pull/18196) スコープが空欄のAPIキー更新時にエラーになる問題を修正しました。

  APIキー作成・更新リクエストはロールの暗黙的デフォルト（および`unset`値）と一致するスコープリストを「明示的なスコープなし」として扱い、読み取り値を再送信しても失敗しません。該当キーはダッシュボードユーザーと同様に将来互換の暗黙的スコープを保持します。

- [#18221](https://github.com/emqx/emqx/pull/18221) デフォルト管理者ユーザーが起動時に明示的スコープリストで作成されていた問題を修正しました。

  デフォルト管理者はロールの暗黙的デフォルトスコープ（`unset`表示）に従い、将来リリースで追加されるスコープを自動的に取得します。既存の明示的スコープリストを持つデフォルト管理者レコードは起動時に暗黙的形式に更新されます。

- [#18222](https://github.com/emqx/emqx/pull/18222) ネームスペース付き管理者APIキーはネームスペース付きダッシュボードユーザーと同じデフォルトスコープリストを取得します。特に、`publish`スコープはデフォルトに含まれなくなりました。`publish`はグローバルAPIのみでネームスペース付きAPIキーでは使用できません。`publish`を含む明示的スコープリストで新規作成や既存APIキーの変更は検証エラーになります。既存APIキーは影響を受けず、以前のスコープリストを保持し従来通り動作します。

- [#18225](https://github.com/emqx/emqx/pull/18225) APIキーのブートストラップファイルに含まれるスコープがロード時に削除される場合の警告ログを改善しました。削除理由ごとにスコープ名をグループ化し、未知スコープ名、パブリッシャーロールに許可されないスコープ、他スコープと併用不可の特権スコープに分類して報告します。

- [#18315](https://github.com/emqx/emqx/pull/18315) MQTTファイル転送のファイル一覧取得およびダウンロードRESTエンドポイントはグローバル（ネームスペースなし）ダッシュボードユーザーとAPIキーのみ利用可能になりました。ネームスペース付きユーザーとAPIキーは自身のネームスペース外のクライアントがアップロードしたファイルを読み取れなくなりました。

- [#18576](https://github.com/emqx/emqx/pull/18576) OIDC SSO設定API（`GET /api/v5/sso/oidc`）はクライアントJWKS未設定時に`client_jwks`を`none`で返すようになりました。CLI出力と一致します。以前は未設定でも`******`とマスクされていました。設定済みクライアントJWKSは引き続きマスクされます。

- [#18630](https://github.com/emqx/emqx/pull/18630) ネームスペース付き管理者APIキーは、ネームスペース付きロールが保持できないスコープ（例：`gateways`や`audit`）で作成・更新・ブートストラップできなくなりました。既存の該当スコープを持つAPIキーはローテーションするまで動作し続けます。

- [#18681](https://github.com/emqx/emqx/pull/18681) REST API認証エラーメッセージを対象エンドポイントの受け入れ内容に合わせて修正しました。APIキーを拒否するエンドポイント（例：`POST /api/v5/logout`）で拒否されたベアラートークンや認可ヘッダー欠如はAPIキー使用を示唆しません。メッセージは`api_key.bootstrap_file`設定キーも名前を出しません。

- [#18724](https://github.com/emqx/emqx/pull/18724) ダッシュボードSSO OIDCは、発行者URLのスキームとTLSオプションが不整合（`https`でTLS無効、または`http`でTLS有効）な設定を設定時に拒否します。以前は不明瞭なTLSエラーでランタイムに繰り返し失敗したりTLSオプションを無視していました。

- [#18737](https://github.com/emqx/emqx/pull/18737) 認証・認可リクエストテンプレートで`${peerport}`が空文字列になる問題を修正しました。

  さらに`${peername}`をクライアント情報に追加しました。`${peername}`はクライアントのアドレスとポート（例：`192.168.0.1:51544`）としてレンダリングされます。

- [#18883](https://github.com/emqx/emqx/pull/18883) 監査ログをグローバルユーザーに制限しました。監査ログはすべてのネームスペースの操作を記録するため、グローバル管理者とグローバルビューアのみが`GET /api/v5/audit`で読み取れます。ネームスペース付きダッシュボードユーザーとAPIキーは読み取れません。

- [#18904](https://github.com/emqx/emqx/pull/18904) 有効なダッシュボードSSOバックエンドの作成・更新時に、リソースが開始タイムアウトまで`connecting`状態のままの場合に内部エラーで失敗する問題を修正しました。

  バックエンドはリソースIDで追跡され、開始タイムアウト後にクリーンアップ可能になりました。

- [#18963](https://github.com/emqx/emqx/pull/18963) `POST /api/v5/api_key`でリクエストボディのオプション`desc`または`enable`フィールドが省略された場合にHTTP 500を返していた問題を修正しました。キーは空のノートで作成され、デフォルトで有効になります。APIキーのスキーマに含まれないフィールド（例：`description`）は引き続きリクエスト検証で無視されます。

- [#18964](https://github.com/emqx/emqx/pull/18964) SCRAM HTTP認証バックエンドがダッシュボードから送信されるOAuth2設定を拒否する問題を修正しました。OAuth2有効の`SCRAM`＋`HTTP Server`認証器作成が成功し、アクセストークンはユーザー検索リクエストの`Bearer`認可ヘッダーとして送信されます。

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name`を強化し、リクエストボディに存在するフィールドのみ更新するようにしました。以前は部分更新時に言及されていないフィールドも上書きされ、管理者がAPIキーの権限を意図せず変更する可能性がありました。このエンドポイントは管理者権限が必要です。

- [#19115](https://github.com/emqx/emqx/pull/19115) プラグイン設定読み取りエンドポイント（`GET /api/v5/plugins/:name/config`および`GET /api/v5/plugins/:name/config/download`）をグローバル管理者に制限しました。

- [#19125](https://github.com/emqx/emqx/pull/19125) ネームスペース付きダッシュボードユーザーとAPIキーのデフォルトスコープ不整合を修正しました。

  - 明示的スコープリストなしのネームスペース付き管理者はグローバル管理者のスコープを取得していました。これはユーザー作成・更新時に`"scopes": "unset"`やデフォルトスコープリストを変更なしで返した場合に発生しました。現在はネームスペース付き管理者のデフォルトを取得します。
  - ネームスペース付きビューアは`scopes`なしで作成すると管理者より多い`gateways`、`publish`、`audit`を持っていました。ネームスペース付きビューアと同ロールのAPIキーは管理者と同じ管理スコープを持ち、ログイン専用スコープは含みません。ビューアは`gateways`、`publish`、`audit`、`mfa_management`を持てなくなりました。
  - 起動時にEMQXは既存のネームスペース付きビューアの保存済みスコープリストから`gateways`、`publish`、`audit`、`mfa_management`を削除します。これによりビューアはゲートウェイエンドポイントの読み取り権限を失います。`publish`と`audit`エンドポイントは既にネームスペース付きユーザーに拒否されていました。既存APIキーの保存済みスコープリストは変更されません。

#### データバックアップ

- [#17806](https://github.com/emqx/emqx/pull/17806) データバックアップのインポート・エクスポートエンドポイントを最小権限の原則に合わせました。`user_management`と`api_key_management`の両方を含まないスコープセットのダッシュボードユーザーは`dashboard_users`や`api_keys`テーブルセットを含むアーカイブをインポート・エクスポートできなくなりました。グローバル管理者と必要なスコープを持つAPIキー呼び出しは影響を受けません。

- [#17807](https://github.com/emqx/emqx/pull/17807) ネームスペース付き管理者は分離されたデータバックアップ領域を持ちます。エクスポート、アップロード、一覧表示、ダウンロード、インポート、削除は自身のネームスペースのバックアップにのみ作用し、グローバルや他ネームスペースのバックアップを閲覧・削除できなくなりました。

  グローバル管理者は引き続きグローバルバックアップを管理でき（本変更前に作成されたものも含む）、`GET`/`DELETE /data/files`および`GET /data/files/:filename`に`namespace`クエリパラメーターを渡して特定ネームスペースのバックアップを操作できます。

- [#18008](https://github.com/emqx/emqx/pull/18008) データバックアップ：グローバル管理者は`namespace`クエリパラメーターを渡すことでネームスペース付きバックアップをインポートまたはアップロードできるようになりました。以前は直接インポートは失敗し、アップロードはグローバルスコープに移動して成功していました。現在は両者が同じ動作です。ネームスペース付き管理者はすべての操作で自身のネームスペースに制限されます。

- [#18164](https://github.com/emqx/emqx/pull/18164) ネームスペース内での作業時にバックアップインポートのフィードバックを改善しました。ターゲットのネームスペースに属さないアーカイブ（例えば、別のネームスペースからエクスポートされたものやグローバルバックアップ）をインポートしようとした場合、何もインポートされずに成功したように見えるのではなく、明確なエラーを返すようになりました。グローバル管理者は、`namespace` クエリパラメータを使用して特定のネームスペースのバックアップを復元できます。

  グローバルバックアップは完全なクラスターのスナップショットとなりました。グローバルエクスポートはすべてのネームスペースの設定を含み、グローバルインポートは各ネームスペースの設定をそれぞれのネームスペースに復元します。ネームスペースを持たないクラスターは、以前と同じアーカイブを生成および読み込みます。

- [#18204](https://github.com/emqx/emqx/pull/18204) インポート時のデータバックアップアーカイブの検証を強化し、バックアップファイルの内容が意図されたテーブルにのみ復元されるようにしました。

- [#18372](https://github.com/emqx/emqx/pull/18372) ネームスペースのバックアップファイル操作が常にそのネームスペース固有のバックアップディレクトリ内に留まるようにしました。`.`、`..`、またはパス区切り文字を含む名前など、ディレクトリ名として使用できないネームスペースのバックアップ操作は利用できません。

- [#18423](https://github.com/emqx/emqx/pull/18423) ネームスペース管理者によるデータバックアップのインポートは、そのネームスペースの設定のみに適用されるようになりました。認証、認可、ExHook、リスナーなどのネームスペース設定内のクラスター全体の設定は、グローバル設定に書き込まれる代わりに警告とともにスキップされます。

- [#18466](https://github.com/emqx/emqx/pull/18466) ネームスペース名に特殊文字を含む場合のバックアップファイル一覧表示の問題を修正しました。

  以前は、`*`、`?`、`{`、`}`、`[`、`]` などの文字を含むネームスペース名の場合、バックアップファイルはディスク上に存在していても一覧が空でした。現在はネームスペース名をリテラルなディレクトリ名として扱います。

- [#18677](https://github.com/emqx/emqx/pull/18677) データバックアップリクエストの監査記録に、対象となったネームスペースを識別する情報を追加しました。以前は異なるネームスペースのバックアップのエクスポート、インポート、アップロード、削除が同一の監査記録として記録され、どのネームスペースのバックアップが影響を受けたか判別できませんでした。監査ログはリクエストに含まれるクエリパラメータも記録します。

- [#18826](https://github.com/emqx/emqx/pull/18826) バックアップインポート開始前にクラスター内のすべてのノードが同じバージョンを実行していることを確認するようにしました。

  ローリングアップグレード中のインポートは、まだアップグレードされていないノードが異なる解釈をする呼び出しを通じてバックアップを適用する可能性がありました。インポートは開始前に停止し、まだアップグレードが必要なノードを名前で示すため、クラスターは元の状態のまま維持されます。

- [#18886](https://github.com/emqx/emqx/pull/18886) EMQX Backup Sync の間隔とタイムアウト値の検証を追加し、HTTP同期が成功した場合の誤検知されるTLS証明書パスエラーを抑制しました。

#### マルチテナンシー

- [#18227](https://github.com/emqx/emqx/pull/18227) 削除された管理ネームスペースのクライアントが、非同期クライアントキック処理中に一時的にネームスペースのレート制限なしでパブリッシュできてしまう問題を修正しました。

- [#18539](https://github.com/emqx/emqx/pull/18539) マルチテナンシークライアントリストが、異なるネームスペースで再接続した永続セッションを正しく追跡しない問題を修正しました。

  以前は、クライアントが既存のセッション（`clean_start=false`）をネームスペース変更後に再開すると、`GET /api/v5/mt/ns/{ns}/client_list` は古いネームスペースにクライアントをリストし続け、新しいネームスペースのリストには含まれませんでした。現在はクライアントリストとネームスペースごとのクライアント数が常にクライアントが接続したネームスペースを反映します。これにより、永続セッション再開後にクライアントがリストから消える問題も解決されます。

- [#18774](https://github.com/emqx/emqx/pull/18774) リソースのクリーンアップ中に削除されたマルチテナンシーネームスペースにクライアントが接続できてしまう問題を修正しました。

#### ゲートウェイ

- [#17556](https://github.com/emqx/emqx/pull/17556) OCPPゲートウェイがリスナーの `enable_authn` オプションを共有認証フローに渡さなかった問題を修正しました。これはオプションが誤ったクライアント情報キーに保存されていたためです。

- [#17796](https://github.com/emqx/emqx/pull/17796) MQTT-SNゲートウェイで、新しいデバイスが最近切断されたデバイスと同じUDP送信元ポートから接続した際に発生するクラッシュを修正しました。古いチャネルは正常に退役され、新しい接続は新規セッションとして処理されます。

- [#17805](https://github.com/emqx/emqx/pull/17805) ゲートウェイの再読み込みが、前回のロード試行が途中で中断された場合（無効な設定やリスナーポートの競合など）に `already_started` エラーで失敗する問題を修正しました。失敗した試行のロッカープロセスは自動的に回収され、次の `load` コマンドやオペレータの再試行はクリーンな状態から開始されます。

- [#17815](https://github.com/emqx/emqx/pull/17815) UDP送信元タプルが変更または再利用された場合のMQTT-SN UDPセッションルーティングを修正しました。

  MQTT-SN UDPリスナーは、`esockd_udp_proxy` を通じてパケット内のClientIdでパケットをルーティングします。これにより、スリープ中のセッションが異なるUDP送信元タプルから再開可能になり、再利用されたUDP送信元タプルが別のClientIdのパケットを古いセッションに届けることを防ぎます。

- [#18504](https://github.com/emqx/emqx/pull/18504) STOMPゲートウェイのエスケープされたヘッダー文字とCRLF行末の解析を修正しました。

  STOMP 1.2の仕様に従い、ヘッダー名と値内のエスケープシーケンス `\c`、`\r`、`\n`、`\\` をデコードします。CONNECTおよびCONNECTEDフレームはSTOMP 1.0との互換性のためエスケープ対象外で、パスワードにコロンやバックスラッシュが含まれていても変更されません。未定義のエスケープシーケンスはフレームエラーとして拒否されます。

  また、フレームおよびハートビートでCRLF（`\r\n`）の行末を受け入れるようになりました。これ以前はCRLF行末を使うクライアントは接続できませんでした。

- [#18776](https://github.com/emqx/emqx/pull/18776) MQTT-SNは、スリープ中のクライアントがスリープ時間を超過した場合に設定されたWillメッセージをパブリッシュし、クライアントが正常に切断した場合はWillメッセージをパブリッシュしないようにしました。

- [#18842](https://github.com/emqx/emqx/pull/18842) ゲートウェイ接続は、認証バックエンドから返される `clientid_override` 値を無視するようになりました。これはゲートウェイプロトコルでサポートされていません。発生時には警告がログに記録されます。

  ゲートウェイ接続のマウントポイントテンプレートは、認証結果がマージされた後の共有ゲートウェイ認証フロー内で評価されます。

#### プラグイン

- [#17861](https://github.com/emqx/emqx/pull/17861) ノード起動またはクラスター再参加時に、クラスタープラグイン設定に存在しないローカルプラグインパッケージを削除しないようにし、以前のプラグイン起動動作を復元しました。

- [#17884](https://github.com/emqx/emqx/pull/17884) クラスタープラグイン設定に存在せずローカルで実行されていない古い展開済みプラグインディレクトリをプラグイン管理HTTP APIが無視するように修正しました。

  これらの古いパッケージはプラグイン一覧、詳細、設定、スキーマのレスポンスに表示されず、プラグイン操作APIで操作できず、HTTPインストールAPIで同じパッケージの再インストールをブロックしなくなりました。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。

  EMQXは、プラグインパッケージが展開されているが `plugins.states` で有効化も無効化もされていない場合、起動時およびHTTP APIアクセス時にエラーをログに記録します。

- [#17932](https://github.com/emqx/emqx/pull/17932) CLI経由でプラグインをインストールする際の `failed_to_get_plugin_config_from_cluster` 警告のノイズを削減しました。

  `emqx ctl plugins install` コマンドはHTTP APIの動作に合わせて `fresh_install` モードでプラグインをインストールし、新規インストールプラグインのクラスタ設定検索をスキップするため、クラスタ内のすべてのノードで繰り返される `config_not_found_on_node` 警告を回避します。

  また、クラスタ全体インストール用の `--cluster` フラグを追加しました。指定すると、プラグインパッケージがすべての稼働中ノードに配布され、一括インストールされます。

- [#18018](https://github.com/emqx/emqx/pull/18018) プラグインパッケージのインストール時に、パッケージのアプリケーション宣言、設定スキーマ、デフォルト設定の検証前に読み込みコードが実行される問題を修正しました。

- [#18153](https://github.com/emqx/emqx/pull/18153) ルートJSON値の型が誤っている場合に、プラグイン設定APIが `500 INTERNAL_ERROR` を返すのではなく、読みやすい検証エラーを返すように修正しました。

- [#18333](https://github.com/emqx/emqx/pull/18333) `emqx_plugins` をアプリケーション依存リストに宣言するプラグインのノード再起動後の起動問題を修正しました。

  プラグインサブシステム起動中にプラグインが起動され、`emqx_plugins` を依存として宣言したプラグインはサブシステムの起動完了を待つためタイムアウトし、ノード再起動後に有効だが実行されていない状態になっていました。EMQXはこの依存宣言を無視し、プラグイン作者に削除を促す警告をログに記録します。

  タイムアウトでプラグイン起動に失敗した場合、エラーログにその時点で実行されていなかった依存アプリケーションが一覧表示されます。

- [#18337](https://github.com/emqx/emqx/pull/18337) すべてのEMQXアプリケーションが起動した後にプラグインを起動するようにしました。これにより、プラグインは `applications` リストに任意のEMQXアプリケーションを宣言可能になりました。以前は、起動シーケンスの遅いアプリケーション（例：`emqx_management`）を宣言するプラグインはノード再起動後に起動に失敗していました。

- [#18468](https://github.com/emqx/emqx/pull/18468) ホットアップグレード（relup）プラグインがターゲットバージョン文字列を検証し、ファイルを変更する前にアップグレードパスの互換性をチェックするようにしました。互換性のないまたは不正なアップグレードパッケージは、インストール済みリリースを削除または上書きせずに拒否されます。

- [#18540](https://github.com/emqx/emqx/pull/18540) `emqx_relup` プラグインパッケージにデフォルト設定ファイル（`priv/config.hocon`）を同梱しました。プラグインインストール時の `failed_to_copy_plugin_default_hocon_config` 警告の繰り返しログを解消しました。

- [#18891](https://github.com/emqx/emqx/pull/18891) EMQX 6.xでSync Requestプラグインのインストールと起動が `missing_i18n_ref` エラーで失敗する問題を修正しました。プラグインは正常に起動し、APIエンドポイントが利用可能になりました。

- [#18957](https://github.com/emqx/emqx/pull/18957) ダッシュボードからプラグインパッケージをアップロードした際、パッケージのtarballがプラグインインストールディレクトリに既に存在するが展開されていない場合に `ALREADY_INSTALLED` と応答してインストールを拒否するバグを修正しました。アップロードはまずインストール許可リストを通過し、許可されていないパッケージは `403 FORBIDDEN` と `emqx ctl plugins allow` の指示を返します。中断または失敗したインストールの残骸（`release.json` が読み取れないディレクトリや展開されていないマニフェスト）は誤ってインストール済みとみなされず削除され、アップロードされたパッケージはクリーンなディレクトリに展開されます。アプリケーションがまだロードされているインストールは削除されず、その場合は `plugin_is_in_use` で拒否され、プラグインを停止する必要があります。拒否または失敗したインストールは置き換えたパッケージファイルを削除しないため、ローカルのコピーは残り修復に利用可能です。読み取れないパッケージファイルを置き換えようとした場合はアップロードが拒否されます。プラグインが完全にインストール済みのノードはファイルを保持します。

- [#19195](https://github.com/emqx/emqx/pull/19195) プラグインパッケージ名の検証を強化しました。

#### REST API

- [#18069](https://github.com/emqx/emqx/pull/18069) ファイル転送API（`GET /api/v5/file_transfer/files`）で、ファイル名に非ASCII文字（例えば中国語）が含まれる場合に500エラーになる問題を修正しました。

- [#18114](https://github.com/emqx/emqx/pull/18114) ノードがクラスターに参加中にダッシュボードのメトリクスAPI（`GET /api/v5/monitor_current` と `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加中のノードがアプリケーションを再起動している間はメトリクスのサンプリングに失敗しますが、この失敗を許容し、残りの到達可能なノードの集計結果を返し、警告をログに記録するようにしました。リクエスト全体の失敗は回避されます。

  また、`DELETE /api/v5/monitor` の成功時に毎回ログされていた不要な `clear_monitor_metrics_rpc_errors` 警告も修正しました。

- [#18287](https://github.com/emqx/emqx/pull/18287) クラスター内のノードがリクエスト処理中に到達不能または失敗した場合のREST APIのレジリエンスを改善しました。以前はRPCが完了しないと不透明な500エラーを返すか、一部の処理失敗を成功として報告していましたが、現在は説明的なエラー応答を返し、クラスター全体の読み取りは到達可能なノードの結果にグレースフルにフォールバックします。

  影響を受けるAPIは、プラグイン一覧・詳細・説明、クライアント一覧（v2）、トレースログのストリーミング・ダウンロード、特定ノードからのHOCON設定読み取り、特定ノードの遅延メッセージ削除、トピックメトリクスリセット、データバックアップインポート、ノード単位のアクション・ソース操作、ルール一覧、ファイル転送ダウンロード、メッセージキュー削除などです。保持メッセージの再インデックス作成やセッションテイクオーバーも到達不能ノードを許容するようになりました。

- [#18509](https://github.com/emqx/emqx/pull/18509) `GET /clients/{clientid}/mqueue_messages` と `GET /clients/{clientid}/inflight_messages` のメッセージページングを修正しました。

  これらのAPIは1レスポンスページのペイロードサイズを `max_payload_bytes` パラメータ（デフォルト1MB）で制限します。制限でページが途中で切られた場合、返される `meta.position` が省略されたメッセージの先を指していたため、次ページのリクエストでメッセージがスキップされることがありました。これにより、例えば `mqueue_len` カウントがAPIが返すメッセージ数より多いように見えることがありました。現在は `meta.position` が最後に返されたメッセージを指し、次ページは省略された最初のメッセージから開始します。

- [#18544](https://github.com/emqx/emqx/pull/18544) メモリセッションクライアントの最終ページで `GET /clients_v2` がカーソルを返し、そのカーソルで次を取得すると空ページになる問題を修正しました。結果がもうない場合はカーソルを省略します。

- [#18558](https://github.com/emqx/emqx/pull/18558) `GET /clients_v2` の `fields` クエリパラメータが無視される問題を修正しました。

- [#18600](https://github.com/emqx/emqx/pull/18600) 永続セッション有効時のクライアントリストAPIのフィルタリングを修正しました。

  `GET /api/v5/clients` は切断済み永続セッションをすべて結果に追加し、`conn_state`、`username`、`clientid` などのクエリフィルタを無視していました。例えば `conn_state=connected` でも切断済み永続セッションが返されていました。現在は切断済み永続セッションにもフィルタが適用されます。

  フィルタ適用時に切断済み永続セッションが存在すると、誤った数を報告する代わりに `meta.count` フィールドを省略します。`conn_state=connected` フィルタは正確な `meta.count` を維持します。

- [#18619](https://github.com/emqx/emqx/pull/18619) `GET /nodes/{node}` がAPIの生存確認とRPC呼び出しの間に対象ノードが到達不能になると500エラーを返す問題を修正し、400 Bad Requestを返すようにしました。例えばノードが同時にクラスターを離脱した場合などです。

- [#18817](https://github.com/emqx/emqx/pull/18817) `PUT /api/v5/telemetry/status` がリクエストボディに `enable` フィールドがない場合にErlangスタックトレース付きの `500 INTERNAL_ERROR` を返す問題を修正しました。

  現在は検証メッセージ付きの `400 BAD_REQUEST` を返します。APIドキュメントでは `enable` を必須とし、デフォルト値は表示しません。エンドポイントはこれまでデフォルト値を適用していませんでした。

- [#18860](https://github.com/emqx/emqx/pull/18860) クライアントメッセージのページングで最終ページに継続位置を返す問題を修正しました。

  `GET /clients/{clientid}/mqueue_messages` と `GET /clients/{clientid}/inflight_messages` は、メッセージがもうない場合に `meta.position` を `end_of_data` と返します。APIクライアントは追加の空ページをリクエストせずに停止できます。

- [#19116](https://github.com/emqx/emqx/pull/19116) REST APIリクエストに非テキストバイト（例えばPEMファイルが期待されるところにDER証明書がある場合）が含まれる際のエラー応答を改善しました。応答は理由と値のサイズを報告し、入力全体をバイト値のリストとして引用し誤ってバイナリでないと報告することはありません。

  フリーフォーム設定値は無効な入力の代わりに変換エラーを保持しなくなりました。

#### オブザーバビリティ

- [#17708](https://github.com/emqx/emqx/pull/17708) ロガーフォーマッターのクラッシュを修正し、一部のデバッグレベルトレースイベントが `FORMATTER CRASH` 行に置き換わる問題を解消しました。

  クラッシュはログフィールドがタプル値（例：`authenticator_result` と `authentication_result` の `result` フィールド）を持ち、アクティブなフォーマッター設定に `chars_limit` がない場合に発生していました。そのため接続を受け入れた認証器を示すイベントがトレース出力に欠落していました。現在は正しくフォーマットされます。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクォータ超過パケットのメトリクスをPrometheusで `emqx_packets_publish_quota_exceeded` として公開しました。

- [#18521](https://github.com/emqx/emqx/pull/18521) 強制シャットダウン制限（`force_shutdown.max_mailbox_size` または `force_shutdown.max_heap_size`）を超えた接続のシャットダウンレポートにクライアント識別情報を追加しました。

  シャットダウン理由に `label` フィールドを含めます。確立済み接続の場合はクライアントID、CONNECT完了前にシャットダウンされた場合はリスナー名とピアアドレスを保持します。以前は制限値と測定値のみで、どのクライアントがシャットダウンされたか判別できませんでした。

- [#18684](https://github.com/emqx/emqx/pull/18684) OpenTelemetryトレースが有効でMQTT 5クライアントのCONNECTパケットにwill User-Propertyが含まれる場合の接続クラッシュを修正しました。

- [#18697](https://github.com/emqx/emqx/pull/18697) SSO認証ユーザーによる監査ログクエリでエラーが返る問題を修正しました。

- [#18879](https://github.com/emqx/emqx/pull/18879) ロールベースアクセス制御で拒否されたリクエストの監査記録に、認証済みダッシュボードユーザーまたはAPIキーとリクエストのパスパラメータを含めるようにしました。

  これ以前は認証は通るがロールベースアクセス制御で拒否されたリクエストは `source` が空で `http_request.bindings` がなく、`GET /api/v5/audit` で誰がどの対象にリクエストしたか表示できませんでした。未認証リクエストの記録は変更ありません。

- [#19148](https://github.com/emqx/emqx/pull/19148) `license_expiry` アラームに、ライセンスがまもなく期限切れになるか既に期限切れであるかを示すメッセージと有効期限日を含めるようにしました。以前はアラーム名のみで、期限切れまで30日未満でも期限切れと誤解されることがありました。アラーム詳細に `days_left` フィールドを追加し、アラームがアクティブな間は詳細とメッセージが更新され続けます。

#### CLI

- [#18590](https://github.com/emqx/emqx/pull/18590) ノードが起動していない場合の `emqx stop` の出力を修正しました。

  コマンドは `Node <name> not responding to pings.` を2回報告し、その後 `Graceful shutdown failed PID=[]` で失敗していました。現在は到達不能ノードを1回だけ報告し、見つからないノードに対してシャットダウン失敗を表示しません。終了コードは変更ありません。

- [#18824](https://github.com/emqx/emqx/pull/18824) `emqx ctl listeners` の出力で誤ったフィールド名 `enbale` を修正し、`enable` にしました。出力を解析するスクリプトは修正が必要です。

- [#18862](https://github.com/emqx/emqx/pull/18862) `emqx_router_tool:scan_missing_routes/1` と `emqx_router_tool:reconcile_missing_routes/1` に渡されるオプションの検証を追加しました。

  無効な `chunk` または `sleep_ms` 値は無視されスキャンのスロットリングが無効化されていました。現在は不正なオプション名を指定するとエラーを発生させます。誤字の `chunks` のような不明なオプションキーも拒否されます。

- [#19166](https://github.com/emqx/emqx/pull/19166) `emqx ctl clients stats` コマンド実行中にクライアントが接続または切断するとエラーで停止し、部分的なCSVファイルが残る問題を修正しました。

#### デプロイメント

- [#17877](https://github.com/emqx/emqx/pull/17877) `emqx-enterprise` Helmチャートがノードのホスト名に `svc.cluster.local` をハードコードしていた問題を修正しました。DNSドメインが `cluster.local` でないKubernetesクラスターでは、ノードが解決不能なFQDNを名前に使い、Erlang分散が起動できずクラスター形成に失敗していました。ホスト名はチャートの `clusterDomain` 値に従うようになり、DNSおよびKubernetesディスカバリ設定と整合します。

- [#19049](https://github.com/emqx/emqx/pull/19049) リリースダウンロードディレクトリに各プラットフォーム用のオフラインDockerイメージtarballを公開しました。ファイル名は `emqx-enterprise-<version>-docker-amd64.tar.gz` と `emqx-enterprise-<version>-docker-arm64.tar.gz` です。

  Snowflake ODBC Dockerイメージ（`-sf` サフィックス付きタグ）の公開を停止しました。既存の `-sf` タグはDocker Hubで利用可能ですが、新しいリリースには付与されません。

## 6.0.3

*リリース日: 2026-06-17*

EMQX 6.0.3 へのアップグレード前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化点

#### セキュリティ強化

- [#17040](https://github.com/emqx/emqx/pull/17040) APIキーによるダッシュボードのユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は、`administrator` ロールを持つAPIキーがHTTP Basic認証でダッシュボードのユーザー管理エンドポイント `POST/DELETE /users/:username/mfa` および `POST /users/:username/change_pwd` を呼び出せました。これにより、APIキーが他のダッシュボードユーザーのMFAをリセットまたは無効化したり、パスワードを変更したりでき、人間のダッシュボードセッションと機械のAPIキーの分離を回避できていました。

  これらのエンドポイントはAPIキー経由のアクセス時に `401 API_KEY_NOT_ALLOW` を返すようになり、既存の `/users`、`/users/:username`、`/logout`、`/api_key` へのAPIキーアクセス拒否ポリシーと整合します。ダッシュボードユーザーは引き続きベアラートークン（JWT）セッションでダッシュボードUIから自身のMFAとパスワードを管理できます。

- [#17065](https://github.com/emqx/emqx/pull/17065) ルールエンジンから到達可能なコネクターおよびブリッジ設定に対するSSRF保護を追加しました。

  `rule_engine.ssrf.enable` を `true` に設定すると、EMQXはコネクター、ブリッジ、アクション設定に対してアウトバウンドSSRFポリシーを適用します。ポリシーはターゲットを評価し、`rule_engine.ssrf.deny_hosts` の完全一致は即座に拒否し、解決されたIPは `rule_engine.ssrf.allow_cidrs` と `rule_engine.ssrf.deny_cidrs` でチェックします。デフォルトの拒否範囲はループバック、リンクローカル（クラウドインスタンスメタデータエンドポイント含む）、RFC 1918、ULA、未指定、マルチキャスト範囲をカバーします。チェックは設定更新時に実行され、HTTPの `url` フィールドおよびすべてのコネクターでの `server`、`servers`、`bootstrap_hosts` フィールドに適用されます。

  この機能はデフォルトで無効化されており、内部サービスを正当に指すコネクターとの互換性を維持します。マルチテナントや外部公開環境の運用者はネットワーク層のイグレスファイアウォールと併せて有効化を推奨します。

- [#17173](https://github.com/emqx/emqx/pull/17173) APIキーによるダッシュボードアカウントおよびAPIキーのデータバックアップエンドポイントからのエクスポート・インポートを制限しました。

  APIキーで呼び出された `POST /data/export` は、結果のアーカイブから `dashboard_users` と `api_keys` のmnesiaテーブルセットを静かに除外します。APIキーで呼び出された `POST /data/import` は、アップロードされたバックアップにこれらのテーブルセットが含まれる場合に `403 FORBIDDEN` を返します。

  ダッシュボードのベアラートークン（ログイン）呼び出しは影響を受けず、ダッシュボードユーザーとAPIキーを含む完全なデータベースのバックアップと復元を継続して実行できます。

  これは権限昇格のギャップを解消します。既存の `/users` と `/api_key` エンドポイントはAPIキーによるダッシュボードログイン資格情報とAPIキー記録へのアクセスを拒否していますが、APIキー保持者はデータバックアップエンドポイントを経由してこれらの制限を回避できていました。

- [#17187](https://github.com/emqx/emqx/pull/17187) 認証されていない `GET /status?format=json` レスポンスからEMQXリリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報を非認証呼び出し者に開示しないようにしました。バージョン情報は認証済みのノード情報APIで利用可能です。

- [#17201](https://github.com/emqx/emqx/pull/17201) アップロードされたtarballのパス・トラバーサルに対するプラグインインストールエンドポイントの強化とインストール許可リストの厳格化を行いました。

  - インストールパスは、プラグインインストールディレクトリ外に解決されるtarballのエントリを抽出拒否します。
  - `emqx ctl plugins allow <name-vsn>` エントリは発行から5分後に期限切れとなり、`emqx ctl plugins allow <name-vsn> sha256:<HEX>` でパッケージのSHA-256ハッシュに固定可能です。内容が固定ハッシュと一致しないアップロードは `403 Forbidden` で拒否されます。`sha256:` 引数が省略された場合は従来通り `<name-vsn>.tar.gz` の名前のみで受け入れます。
  - HTTPプラグインインストールエンドポイント（およびそれをラップするダッシュボードアップロード）での成功したインストールは、即座にクラスタ全体で許可エントリを取り消し、同じ許可を異なるtarballに再利用できないようにします。

- [#17309](https://github.com/emqx/emqx/pull/17309) PROXY-Protocol v2のSSL共通名およびSubjectフィールドに制御文字が混入するのを防ぐためにサニタイズを行いました。

  リスナーが `proxy_protocol = true` に設定されている場合、PROXY-Protocol SSL TLVバイト列にASCII制御文字が含まれる接続は拒否されます（MQTTの `clientid`、`username`、`password` に既に適用されているバイトクラスと同じ）。これにより、攻撃者制御のバイトが `${cert_common_name}` や `${cert_subject}` テンプレートを通じてHTTP認証・認可やルールエンジンヘッダー値に注入されるのを防ぎます。

  HTTP認証・認可クライアントも、レンダリングされたヘッダー名または値にCR、LF、NULバイトが含まれる場合はリクエスト送信を拒否します。

- [#17315](https://github.com/emqx/emqx/pull/17315) MQTTの `clientid`、`username`、`password` に適用されているバイトクラスチェックを、`ClientInfo` とHTTPリクエストテンプレートに供給される他のフィールドにも拡張しました。

  - `peersni`（TLSサーバーネームインジケーション、PROXY-Protocol v2の `authority` TLVからも受け取る）は接続取り込み境界で検証され、制御文字があると接続拒否と警告ログを出します。
  - `mqtt.client_attrs_init` のVariform式で生成されるクライアント属性値は制御文字を含む場合は破棄され（警告付き）、`${client_attrs.tns}` のようなテンプレートが注入バイトを下流に渡さないようにします。
  - HTTPアクション・ブリッジコネクタのヘッダー生成は、レンダリングされた名前または値にNUL、CR、LFが含まれるヘッダーを破棄します。

- [#17330](https://github.com/emqx/emqx/pull/17330) `proxy_protocol` 有効なTCPおよびSSLリスナーのPROXY Protocol v2 TLVパーサーを強化しました。以前は宣言長がバッファを超過するTLVでストリームが黙って切り詰められていましたが、現在は厳格に解析し、不正なTLVストリームは警告ログを出して接続拒否します。

- [#17440](https://github.com/emqx/emqx/pull/17440) `GET /api/v5/data/files/<filename>`（バックアップファイルダウンロード）をグローバルダッシュボード管理者のみに制限しました。バックアップアーカイブにはダッシュボードアカウント（パスワードハッシュやMFA/TOTP状態含む）やAPIキー記録が含まれるため、APIキー呼び出し者、ダッシュボードビューアー、ネームスペース管理者はダウンロードできません。バックアップディレクトリの一覧表示（`GET /api/v5/data/files`）は以前アクセス可能だったすべてのロールで利用可能です。

- [#17491](https://github.com/emqx/emqx/pull/17491) ゲートウェイ認証API、エラーパス、デバッグログでパスワードやシークレットが露出する問題を修正しました。ゲートウェイ認証APIのレスポンスはシークレットをマスクしつつ生の設定構造を保持します。以下のログパスは生パスワードやシークレットを出力しなくなりました：ゲートウェイ認証失敗、リスナー起動エラー、ExProto認証ログ、CoAPトークン必須ログ、LwM2M無効登録ログ。

- [#17501](https://github.com/emqx/emqx/pull/17501) ネームスペース管理者がネームスペース境界を越えてMQTTメッセージ内容を読み取れないようにしました。

  - 以下のエンドポイントは非グローバル呼び出し者に対して `403 FORBIDDEN` を返します。これらは呼び出し者のネームスペース外のMQTTペイロードを露出する可能性があるためです。以前はネームスペースユーザーが他のネームスペースのメッセージを読み取ったり削除したりできました。
    - `GET /clients/:clientid/mqueue_messages`
    - `GET /clients/:clientid/inflight_messages`
    - `GET|DELETE /mqtt/retainer/messages`
    - `GET|DELETE /mqtt/retainer/message/:topic`
    - `GET /mqtt/delayed/messages`
    - `GET|DELETE /mqtt/delayed/messages/:node/:msgid`
    - `DELETE /mqtt/delayed/messages/:topic`
  - トレースAPIはネームスペーススコープになりました。`GET /trace` は呼び出し者のネームスペースで作成されたトレースのみを一覧表示します。個別トレースエンドポイント（`/trace/:name`、`/trace/:name/download`、`/trace/:name/log`、`/trace/:name/log_detail`、`/trace/:name/stop`）は異なるネームスペースのトレースに対して `404` を返し、他ネームスペースのトレース存在を発見できないようにします。バルク削除 `DELETE /trace` はグローバル管理者専用で、ネームスペース呼び出し者は `403` を受けます。ネームスペース管理者は自身のトレースの作成、一覧、ダウンロード、ストリーミング、停止、削除は引き続き可能です。

#### クラスタリング

- [#17076](https://github.com/emqx/emqx/pull/17076) 新しいルーティングテーブル同期メカニズムを導入しました。ルーティングテーブルのスキーマバージョンは `v3` に進み、`v2` との後方互換性を提供します。

  スキーマv3では、各ノード（コアまたはレプリカント）が自身に向かうルーティングテーブルエントリを完全に所有し、ピアノードはこれらのエントリに対して読み取り専用アクセスのみを持ちます。これにより、パーティション耐性が向上し、パーティション化されたクラスター内のピアノードが他ノードのルーティングテーブルを変更できなくなります。また、レプリカントノードの `SUBACK` レイテンシが改善されます。

  **後方互換性:** v3対応ノードがv2のみ対応ノードのクラスターに参加すると、互換性のためv2を使い続けます。クラスターをv3に切り替えるにはアップグレード後にクラスター全体を再起動してください。自動切り替えを防ぐには `broker.routing.storage_schema` を `v2` に設定します。

  **ダウングレード注意:** クラスターがv3に切り替わるとローリングダウングレードはできません。

  ノードの現在のルーティングスキーマバージョンを確認するには:

  ```
  emqx eval 'emqx_router:get_schema_vsn()'
  ```

- [#17152](https://github.com/emqx/emqx/pull/17152), [#17181](https://github.com/emqx/emqx/pull/17181) Erlangのinetポートオプション（接続およびリッスン両方）を分散ポートに設定可能にし、デフォルトのバッファサイズを1MBにしました。

  以前は分散ポートのデフォルトバッファが非常に小さく（1460バイト、一部プラットフォームで約9KB）設定されており、分散ポートバッファ（`+zdbbl`）を大きく設定してもパフォーマンスボトルネックが発生していました。これによりクラスター通信の信頼性が低下し、`erpc timeout` エラー、Mnesiaトランザクションの混雑、多コアノードサポートの劣化が生じていました。

- [#17221](https://github.com/emqx/emqx/pull/17221) MQTTメッセージ転送のクラスタリンク診断を改善しました。

  メッセージ転送接続に接続問題が発生した場合、リンクリソースの状態と関連アラームに切断理由を含め、設定問題の特定を容易にしました。

- [#17530](https://github.com/emqx/emqx/pull/17530) クラスタリンクは非コミュニティライセンスが必要になりました。デフォルトのコミュニティライセンスでは、設定済みリンクは非アクティブ（メッセージ転送やルート複製なし）となり、REST APIはリンク有効化を拒否し、非コミュニティライセンスのロードを明示的に促します。リンクの無効化と削除は可能で、レガシー設定の整理ができます。ライセンスアップグレード後はダッシュボードやREST APIからリンクを再有効化でき、ノード再起動は不要です。

#### オブザーバビリティ

- [#16656](https://github.com/emqx/emqx/pull/16656) `busy_port` や `long_schedule` などのシステムモニター報告にプロセスラベルを含め、トラブルシューティングを容易にしました。

- [#16744](https://github.com/emqx/emqx/pull/16744) HTTP API経由でパブリッシュされたメッセージのエンドツーエンドトレースをサポートしました。

- [#16757](https://github.com/emqx/emqx/pull/16757) `os_mon` をデフォルトでシステム全体のメモリ統計のみ収集するようにし、プロセスごとのメモリスキャンのオーバーヘッドを削減しました。

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheusメトリクス収集のオーバーヘッドを削減し、Mria統計の重複クエリを回避しました。

- [#17018](https://github.com/emqx/emqx/pull/17018) PrometheusスクレイピングAPI呼び出し時の他ノードへの呼び出し回数を削減し、API呼び出しの高速化とクラスター負荷時のタイムアウト減少を実現しました。

  特に、レプリカントノードが関心を持つ `emqx_mria_lag` メトリクスは、API呼び出しごとに更新するのではなく、デフォルトで10秒ごとに定期更新されます。

- [#17031](https://github.com/emqx/emqx/pull/17031) ライセンス使用監査のためのセッションハイウォーターマーク履歴を追加しました。

  EMQXは日次ピークセッション数を記録し、少なくとも24ヶ月分の履歴を保持します。運用者は `emqx ctl license history` で `--period daily|monthly` と `--json` オプションを使ってクエリ可能です。新設定 `license.high_watermark_timezone` は日境界のタイムゾーンを制御します。

- [#17162](https://github.com/emqx/emqx/pull/17162) ノード単位のライセンス情報をPrometheusゲージ（`emqx_license_max_sessions`、`emqx_license_expiry_at`、`emqx_license_issued_at`）として公開し、ノード単位のCLIチェックなしにクラスター全体のライセンス整合性を監視可能にしました。

  これらのゲージは単一の `emqx_license_checker:dump/0` gen_server呼び出しで取得し、Prometheusスクレイプごとの冗長な往復を排除します。

- [#17176](https://github.com/emqx/emqx/pull/17176) ノードごとのルートテーブルエントリ数をエクスポートするPrometheusメトリクス `emqx_routes_count` と `emqx_routes_max` を追加しました。

- [#17329](https://github.com/emqx/emqx/pull/17329) `/api/v5/prometheus/stats` エンドポイントに2つのノード全体ゲージメトリクスを追加しました。

  - `emqx_vm_uptime_ms` はEMQXノードのアップタイムをミリ秒単位で報告します。
  - `emqx_vm_max_fds` はノードで利用可能な最大ファイルディスクリプタ数を報告します。

- [#17558](https://github.com/emqx/emqx/pull/17558) `GET /monitor_current` HTTP APIに新たに2つのメトリクスと対応するレートを追加しました：`rules_matched`（マッチしたルール数）と `actions_executed`（アクション実行率：成功＋失敗）。

  また、バッチモードでない場合（`batch_size = 1`）に `actions.executed` がアクション呼び出し回数を過小計上していた問題を修正し、アクションコールバック呼び出しごとにカウンターをインクリメントするようにしました。

#### アクセス制御

- [#16741](https://github.com/emqx/emqx/pull/16741) SAML SSOバックエンドに署名検証動作を制御する設定オプション `idp_signs_envelopes` と `idp_signs_assertions` を追加しました。

  以前はIdP証明書のフィンガープリントがメタデータから抽出されず、esamlへの検証に渡されなかったため、SAML署名検証が正しく動作していませんでした。

  両オプションは既存設定との互換性のためデフォルトで `false` です。署名検証を有効にしたい場合は、IdPがSAMLレスポンスに署名する設定の場合に明示的に `true` に設定してください。

- [#16942](https://github.com/emqx/emqx/pull/16942), [#17235](https://github.com/emqx/emqx/pull/17235) APIキーとダッシュボードログインユーザーの両方に対して、細粒度のスコープベースアクセス制御を導入しました。

  APIキーはオプションの `scopes` フィールドをサポートします。設定されると、リクエストはロールチェックに加えて管理スコープの固定カタログに対して認可されます。`publisher` APIキーのロールは `publish` スコープのみに制限されます。

  ダッシュボードログインユーザーもロールベースチェックに加えて `scopes` をサポートします。4つのログイン専用スコープ（`user_management`、`mfa_management`、`sso_management`、`api_key_management`）はダッシュボード専用エンドポイントをカバーします。`user_management`、`sso_management`、`api_key_management` は管理者のみで、`mfa_management` は強制MFAからの自己除外のため任意のロールが持てます。APIキーはこれらのログイン専用スコープを使用できません。

  新しいカタログエンドポイント `GET /api_key_scopes` と `GET /user_scopes` はベアラー認証呼び出し者にスコープ語彙を公開します。`GET /users`、`POST /users`、`PUT /users/:username` はレスポンスに `scopes` を含み、明示的に設定されていない場合はロールのデフォルトスコープを表示します。

  新しいスコープモデルに伴う動作変更:

  - `dashboard.default_username` ユーザーは保護されたブレークグラスアカウントになりました。削除、管理者からの降格、スコープ割当はできず、`description` のみ変更可能です。既存の最後の管理者チェックは他の管理者に適用され続けます。
  - セルフサービス更新はスコープを尊重しますが、パスワード変更とMFAセルフエンドポイントは例外です。例えば、`user_management` を持たないビューアは自身のパスワード変更とMFA管理は可能ですが、他のプロフィール編集はできません。
  - `PUT /users/:username` と `PUT /api_key/:name` は、リクエストに `scopes` がない場合に永続化されたスコープと照合し、互換性のない降格やロール変更を拒否します。
  - APIキーのブートストラップファイルはオプションのスコープ列（`key:secret:role:scopes`）を受け入れます。未知またはロール非互換のスコープは警告付きで破棄され、既存の3列ファイルは引き続き読み込み可能です。
  - SAML SPメタデータエンドポイント（`GET /sso/saml/metadata`）は認証不要でアクセス可能になり、`/sso/saml/acs` と一致します。

- [#16943](https://github.com/emqx/emqx/pull/16943), [#17361](https://github.com/emqx/emqx/pull/17361) SSO（LDAP、OIDC、SAML）バックエンドごとの `force_mfa` 強制を追加しました。

  有効化すると、SSOユーザーはIDP側のMFA設定に関わらず、ダッシュボードトークンを取得する前にTOTP MFAのセットアップまたは検証を完了する必要があります。新しいAPIエンドポイント `POST /sso/mfa/setup` と `POST /sso/mfa/verify` がMFAフローを処理します。

管理者は、`POST` および `DELETE` メソッドで `/users/:username/mfa` に対して既存ユーザーを個別に免除または必須化でき、その決定は管理者が変更するまでライブバックエンドポリシーを上書きします。`force_mfa = true` のバックエンド上のSSOユーザーが自身でMFAを無効化した場合、次回ログイン時に再設定が必要です。管理者による無効化のみがユーザーをライブポリシーから免除します。

- [#17178](https://github.com/emqx/emqx/pull/17178) `emqx ctl api_keys add` CLIコマンドが `--scopes <scope1,scope2,...>` オプションを受け入れるようになり、REST APIで既にサポートされているスコープベースの権限管理と一致しました。

#### ゲートウェイ

- [#16736](https://github.com/emqx/emqx/pull/16736) JT/T 808ゲートウェイをプロトコル更新、エンコーディング対応、メッセージ処理修正により改善しました。

  - JT/T 808プロトコル2019年版のサポートを追加。
  - 不明メッセージを透過的に転送する `jt808.frame.parse_unknown_message` オプションを追加。
  - 新しい `frame.string_encoding` オプションでGBK文字エンコーディングをサポート。デフォルトの `utf8` モードは既存のパススルー動作を維持し、`gbk` はデバイスからのGBKエンコード文字列をMQTT用にUTF-8に変換し、MQTTからデバイスへはUTF-8文字列をGBKに変換します。対象フィールドはナンバープレート、運転手名、テキストメッセージ、エリア名、クライアントパラメータなどです。MQTTペイロードはこの設定に関わらず常にUTF-8を使用します。
  - ダウンリンクメッセージでカスタム `msg_sn` 値をサポート。ダウンリンクMQTTペイロードのヘッダーに `msg_sn` が含まれる場合、ゲートウェイは自動生成のチャネルシーケンス番号の代わりにそれを使用します。
  - CANバスIDパラメータ（0x0110〜0x01FF）に対するJT/T 808ゲートウェイのパラメータ設定（0x8103）およびクエリ応答（0x0104）メッセージ処理を修正。これらはJSONで文字列型ではなく、BYTE[8]のデータ型をbase64エンコードで使用すべきです。
  - JT/T 808 0x0702運転手識別報告メッセージの解析を修正。

- [#17013](https://github.com/emqx/emqx/pull/17013) GBT32960ゲートウェイにGBT32960-2025プロトコルのサポートを追加。

  ゲートウェイはフレームヘッダー（2016年版は`##`、2025年版は`$$`）でプロトコルバージョンを自動検出し、バージョン固有の解析およびシリアライズを処理します。内容は以下の通りです。

  - 新しい2025年版の情報タイプ：Vehicle、DriveMotor、FuelCell、Engine、Location、Alarm、PowerBatteryVoltage/Temp、FuelCellStack、SuperCapacitor、SuperCapacitorExtreme、Digital Signature。
  - 新コマンド：Activation（0x09/0x0A）。
  - パラメータクエリ/設定（0x02/0x03）のバージョン依存パラメータサイズ（2025年版はBYTE、2016年版はWORD）。
  - 2025年版の車両ログインでBMSバッテリーパックのエンコードフィールドをサポート。

#### データ統合

- [#16511](https://github.com/emqx/emqx/pull/16511) データ統合にIoTDBテーブルモデルのサポートを追加。

- [#16962](https://github.com/emqx/emqx/pull/16962) Kafkaソースのポーリング動作を改善。データがない場合に空のバッチを即座に返すのではなく、フェッチリクエストが短時間待機してデータを待つようにしました。これにより不要なポーリング遅延が減り、Kafkaコンシューマーが新しいレコードをより安定して受信できます。

- [#17025](https://github.com/emqx/emqx/pull/17025) InfluxDBデータベースのヘルスチェックおよび認証情報検証方法を変更。

  これまでの `SHOW DATABASES` 実行によるチェックは、一部の監査システムで誤ってシステム侵入と判定される可能性がありました。

  詳細は [emqx/influxdb-client-erl#54](https://github.com/emqx/influxdb-client-erl/pull/54) を参照してください。

- [#17089](https://github.com/emqx/emqx/pull/17089) MQTTイングレスブリッジが、リモートブローカーがMQTT 5のSubscription Identifiersをサポートしている場合、`$queue/{name}/{bind-filter}` で公開されているリモートメッセージキューからの消費をサポート。Subscription Identifiersが利用できない場合はキューサブスクリプションを拒否し、リモートブローカーが受け入れない場合は通常のトピックサブスクリプションが自動的にSubscription Identifiersなしで再試行されます。

- [#17104](https://github.com/emqx/emqx/pull/17104) 集約アップロードアクション（Azure Blob Storage、Amazon S3、GCS、Snowflake、S3 Tables）でのBlob名テンプレートに日付パーツのプレースホルダーを追加。プレースホルダーは集約開始時刻に基づいてUTCでレンダリングされます。これによりSpark、Databricks、Synapseで直接利用可能なHiveパーティション形式（例：`year=2025/month=04/day=22/hour=07/...`）のオブジェクトレイアウトが可能です。

  対応プレースホルダー：

  - `${datetime.YYYY}`
  - `${datetime.MM}`
  - `${datetime.DD}`
  - `${datetime.hh}`
  - `${datetime.mm}`
  - `${datetime.ss}`
  - `${datetime.DOY}`（年内日数）

  各プレースホルダーは明示的なタイムゾーンを指定可能：

  - `utc`（デフォルト）：例 `${datetime.utc.YYYY}`
  - `local`（EMQXノードのシステムタイムゾーン）：例 `${datetime.local.YYYY}`

- [#17136](https://github.com/emqx/emqx/pull/17136) InfluxDBコネクターに `ping_with_auth` オプションを追加。有効時は認証が必要なInfluxDB互換サービスのヘルスチェックに設定済み認証情報を含めます。また、InfluxDBコネクター/アクションで `write_syntax` リテラルやMQTTペイロードから書き込む際にUnicodeテキストを保持する不具合を修正。

- [#17165](https://github.com/emqx/emqx/pull/17165) アクションに `resource_opts.dispatch_strategy` オプションを追加。

  デフォルトは `per_clientid` で、従来のバッファワーカーのディスパッチ動作を維持。`random` に設定すると、明示的な `pick_key` がないクエリはランダムなディスパッチキーを使い、少数のクライアントが大量のメッセージをパブリッシュする際に複数のバッファワーカーへトラフィックを分散します。

- [#17170](https://github.com/emqx/emqx/pull/17170) [#17282](https://github.com/emqx/emqx/pull/17282) [#17297](https://github.com/emqx/emqx/pull/17297) MQTTブリッジコネクターおよびクラスターリンク設定に `tcp_opts`（`nodelay`、`sndbuf`、`recbuf`、`buffer`、`keepalive`、`delay_send`、`active_n`）を追加。これによりアウトバウンドMQTTクライアントのTCPソケットを接続ごとに調整可能。未設定項目はOS/`gen_tcp`のデフォルトを使用。`delay_send`（デフォルトオフ）は小さな書き込みをまとめてスループットを改善しますが、わずかなレイテンシ増加を伴います。

- [#17474](https://github.com/emqx/emqx/pull/17474) IoTDB REST APIコネクターのヘルスチェックのオーバーヘッドを、すべてのデータベース列挙の代わりにバウンデッドなバージョンクエリを使うことで削減。

- [#17481](https://github.com/emqx/emqx/pull/17481) MQTTブリッジイングレス（ソース）サブスクリプションに `retain_as_published` オプションを追加。ブリッジがMQTT 5.0でリモートブローカーに接続し、`retain_as_published = true` の場合、転送メッセージの元の `retain` フラグをクリアせずに保持し、上流の保持メッセージを忠実に再パブリッシュ可能。デフォルトで有効。`proto_ver` が `v3` または `v4` の場合は効果なし。

  また、`bridge_mode = true` と `proto_ver = v5` の同時設定時に警告ログを出力。MQTT 5.0では従来のブリッジモードフラグは無効であり、個別サブスクリプションで `retain_as_published` を設定すべきです。

- [#17508](https://github.com/emqx/emqx/pull/17508) PostgreSQLおよびTimescaleDBコネクター接続の起動パラメータ `application_name` を `emqx` に設定。

  これによりPostgreSQLログや `pg_stat_activity` などのビューでEMQXのデータベースセッションを識別しやすくなります。

- [#17594](https://github.com/emqx/emqx/pull/17594) Google Cloud Pub/SubおよびBigQueryコネクターの `service_account_json` 値を `file://` 形式のシークレットファイルで設定可能に。外部ファイルからサービスアカウント認証情報を注入できます。

#### プラグイン

- [#16735](https://github.com/emqx/emqx/pull/16735) EMQXは `/api/v5/plugin_api/{plugin}/...` 以下でプラグイン定義のHTTP APIコールバックをサポート。

  これによりプラグイン開発者はダッシュボードAPIサービスを通じてプラグイン固有のAPIエンドポイントを認証付きかつHTTPエラー処理付きで公開可能になります。

- [#16849](https://github.com/emqx/emqx/pull/16849) プラグインAPIエンドポイントにクッキー認証のフォールバックを追加。

  ダッシュボードが提供するプラグインUIのiframeは、`Authorization` ヘッダーがない場合に `emqx_auth` クッキーで認証可能。対象は `/api/v5/plugin_api/...` パスのみ。

- [#17549](https://github.com/emqx/emqx/pull/17549) EMQX Backup Syncプラグインを追加。Data Backup APIを使い、プライマリクラスターからセカンダリクラスターへ選択した設定を定期的に同期可能。HTTPS呼び出しに対するTLSオプションを設定可能。

#### REST API

- [#16718](https://github.com/emqx/emqx/pull/16718) REST APIのSwagger仕様を改善。

  以前はフィールドのサマリーと説明が混在していましたが、現在はサマリーは簡潔で句読点なし、説明は詳細を提供する形に分離。

- [#16958](https://github.com/emqx/emqx/pull/16958) EMQX HTTP APIドキュメントの閲覧を容易にするため、フォーカスされた `/api-spec` エンドポイントとダッシュボードAPI仕様エクスプローラーを追加。

  ダッシュボードはタグスコープおよびドリルダウン可能なOpenAPIスライスを提供し、`dashboard.swagger_support` を `false` に設定するとこれらのエンドポイントはSwaggerとともに無効化されます。CLIコマンド `emqx ctl api_keys` でAPIキーの一覧表示、詳細表示、追加、削除、有効化、無効化が可能。

#### デプロイメント

- [#17079](https://github.com/emqx/emqx/pull/17079) Helmチャートに `service.wsEnabled` オプションを追加。MQTT WebSocketリスナーが無効の場合にws/wssサービスポートのエントリを抑制可能。既存動作を維持するためデフォルトは `true`。

### バグ修正

#### コアMQTT機能

- [#16651](https://github.com/emqx/emqx/pull/16651) 高負荷時に既に閉じられたソケットを操作して接続プロセスクラッシュが発生する稀な問題を修正。修正前は `{badmatch,{ok,{sock_error,closed}...` の `error` レベルログが典型的でした。

- [#16675](https://github.com/emqx/emqx/pull/16675) セッション引き継ぎや破棄時に `disconnected_at` が `connected_at` より後になるタイムスタンプ順序の問題を修正。

  以前は `disconnected_at` が遅れて記録され（`ensure_disconnected` 内）、新セッションの `connected_at` 設定後だったため、`disconnected_at > connected_at` となり外部クライアントプレゼンス追跡が困難でした。

  修正後は引き継ぎ開始時または破棄受信時に即座に `disconnected_at` を記録し、新セッションの `connected_at` より常に早くなるようにしました。

- [#16684](https://github.com/emqx/emqx/pull/16684) `mqtt.client_attrs_init` 式でパスワードを使用可能に。例えば `jwt_value` にパスワードを渡せます。

  以前は `client_attrs_init` がパスワードをレンダリングコンテキストに追加する前に実行されていたため、パスワード依存の式は解決できませんでした。

- [#16715](https://github.com/emqx/emqx/pull/16715) 保持された `$SYS` メッセージ（例：ブローカー/ノード識別トピック）が有効期限なしで保存され、StatefulSetのローテーション後にダッシュボードに古いノード識別子が残る問題を修正。

  新規保持 `$SYS` メッセージには `Message-Expiry-Interval = 3600`（1時間）を付加。

  既存の古い保持 `$SYS` エントリは、空の保持メッセージを該当トピックにパブリッシュして手動でクリア可能：

  ```
  emqx eval 'emqx:publish(emqx_message:set_flag(retain, true, emqx_message:make(emqx_sys, <<"$SYS/brokers/emqx@127.0.0.1/sysdescr">>, <<>>))).'
  ```

  コマンド内のトピックは削除したい古い `$SYS/...` トピックに置き換えてください。

- [#16731](https://github.com/emqx/emqx/pull/16731) 共有サブスクリプションが存在する場合に `emqx ctl subscriptions list` がクラッシュする問題を修正。

  修正前は一部クライアントのサブスクリプション一覧取得が失敗し、出力が得られませんでした。

  修正後は通常および共有サブスクリプションの両方で確実に動作します。

- [#16779](https://github.com/emqx/emqx/pull/16779) 不正な最初のパケットをCONNECTパケットとして分類し、ログにより良いプロトコルヒントを追加することで処理を改善。

- [#16781](https://github.com/emqx/emqx/pull/16781) 保持メッセージが利用不可の場合のCONNECT検証を修正。

  `mqtt.retain_available` が `false` の場合、Will RetainがセットされたCONNECTパケットは正しく拒否され、CONNACK理由は `Retain not supported (0x9A)` となります。

- [#16782](https://github.com/emqx/emqx/pull/16782) MQTT v5のPUBLISHプロパティに無効な `Subscription-Identifier` が含まれる場合、プロトコルエラーとしてクライアントを切断するよう修正。

- [#16783](https://github.com/emqx/emqx/pull/16783) MQTT v5のSUBSCRIBEでの `Subscription-Identifier` 上限検証を修正。

  MQTT仕様で定義された最大有効値 `268435455`（0x0FFFFFFF）を受け入れます。

- [#16956](https://github.com/emqx/emqx/pull/16956) クライアント接続終了を理由が `emsgsize`（受信パケットが `mqtt.max_packet_size` を超過）であれば情報レベルではなく警告レベルでログ出力。

- [#17139](https://github.com/emqx/emqx/pull/17139) 保持サブシステムの実行時スイッチとして `retainer.enable` を復活。

  これにより、MQTT保持メッセージプロトコルサポートは有効のまま保持メッセージの保存のみ無効化可能。`mqtt.retain_available` はプロトコル層で保持パブリッシュを拒否するためのものです。

- [#17172](https://github.com/emqx/emqx/pull/17172) クライアントが切断直前に送信したMQTTパケット（例：PUBACK）が、接続プロセスのメールボックスに未処理の送信メッセージがある場合に失われる問題を修正。接続プロセスはシャットダウン前にメールボックスを正しくドレインし、ソケットクローズ後も受信パケットを処理します。

- [#17353](https://github.com/emqx/emqx/pull/17353) `socket` TCPバックエンドで、クライアント接続が繰り返し送信輻輳を経験した際にMQTTパケットの送信順序が誤る可能性があった問題を修正。実際には非常に稀なケースです。

- [#17383](https://github.com/emqx/emqx/pull/17383) セッション引き継ぎ後、ダッシュボードおよびREST APIのチャネル情報（`mqueue_len`、`inflight_cnt`）が引き継ぎリプレイ完了直後に即時更新されるよう修正。以前は15秒ごとの統計更新まで遅延していました。

- [#17515](https://github.com/emqx/emqx/pull/17515) QoS 0を使用するメッセージキューサブスクリプションで、キューサブスクライバーのローカルインフライトウィンドウが満杯になるとメッセージ受信が停止する問題を修正。

- [#17569](https://github.com/emqx/emqx/pull/17569) MQTT v5のユーザープロパティ解析コストを二次関数的から線形に削減。

  以前は大量のユーザープロパティを含むCONNECT、PUBLISH、SUBSCRIBEパケットが所有接続プロセスのスケジューラ時間を超線形に増加させていました。解析はエントリ数に線形スケールし、ワイヤ順序も保持します。

#### ルールエンジン

- [#16699](https://github.com/emqx/emqx/pull/16699) 特定の競合条件下で以下のような長く難解なログが出力される問題を修正。

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

  現在は問題のデバッグに役立つより意味のある情報を出力します。

- [#16847](https://github.com/emqx/emqx/pull/16847) メッセージ変換式に非ASCIIユニコード文字列を使用した際のクラッシュを修正。

- [#17211](https://github.com/emqx/emqx/pull/17211) ドキュメントに記載されていたが実際のデータに存在しなかった `$events/client/connack` ルールイベントに `connected_at` フィールドを追加。

#### データ統合

- [#16622](https://github.com/emqx/emqx/pull/16622) アクションが非同期クエリモードを使用し、複数回のヘルスチェック後にコネクターが切断された場合にフォールバックアクションが2回トリガーされる問題を修正。

- [#16659](https://github.com/emqx/emqx/pull/16659) 5.10.0以前の静的clientidを持つ古いMQTTコネクター設定を新しいEMQXバージョンで使用した際、設定ルートのusernameおよびpasswordが無視される問題を修正。

  現在はルートの認証情報がclientidごとの認証情報とマージされ、後者が優先されます。

- [#16685](https://github.com/emqx/emqx/pull/16685) EMQXノードを5.10.xから6.0.yにアップグレードした際、Sparkplug Bのメトリクスエイリアスマッピングが失敗する問題を修正。

  6.0.0以前のProtobufコード生成方法の違いにより、古いバージョンで起動したノードのキャッシュされたProtobufコードが新バージョンの期待と不整合となっていました。

- [#16723](https://github.com/emqx/emqx/pull/16723) RabbitMQコネクター/アクション/ソースで、接続やチャネルプロセスが予期せず終了した場合に再起動なしで回復しない問題を修正。

- [#16742](https://github.com/emqx/emqx/pull/16742) GreptimeDBのTLS接続失敗を修正。

- [#16796](https://github.com/emqx/emqx/pull/16796) コネクターアクションでの複数行SQL文の処理を修正。

- [#16863](https://github.com/emqx/emqx/pull/16863) 既に期限切れのリクエストに対する非同期応答を受信した場合に警告ログを追加。

- [#16890](https://github.com/emqx/emqx/pull/16890) ExHookで再接続リロード成功時に同じサーバー名が重複し、コールバックが繰り返し発行される問題を修正。

- [#16936](https://github.com/emqx/emqx/pull/16936) Azure Blob Storageアクションの集約モードで、コンテナ内に多数のBlobがある場合にヘルスチェックがタイムアウトする問題を修正。

- [#16955](https://github.com/emqx/emqx/pull/16955) Kafkaプロデューサーアクションの誤警告ログを排除。

  Kafkaプロデューサーが長時間アイドル状態になると接続が切断されることがあり、ヘルスチェックと同時に「not_all_kafka_partitions_connected」警告が誤って出る場合がありました。

- [#16972](https://github.com/emqx/emqx/pull/16972) HTTPおよびGCP PubSubアクションで、理由が `closing` の一時的接続エラーを回復可能なエラーとして扱い、ログノイズを削減。

- [#17084](https://github.com/emqx/emqx/pull/17084) MQTTソースで、`clean_start = false` のコネクターがセッション内にメッセージがあるブローカーに再接続した場合に、これらのメッセージがルールアクションをトリガーしない問題を修正。

- [#17111](https://github.com/emqx/emqx/pull/17111) PostgreSQLコネクターのプリペアドステートメント無効モードでのクエリ実行を修正。以前は同時クエリが干渉してエラーを発生させていました。

- [#17113](https://github.com/emqx/emqx/pull/17113) RocketMQコネクターの分離を修正。設定ミスや到達不能なRocketMQコネクターが同一ノード上の他のコネクターを不安定化させなくなりました。

  以前は到達不能なブローカーが共有クライアントスーパーバイザーを最大60秒停止させ、兄弟コネクターが `resource_health_check_timed_out` でフラップし、ダッシュボード操作がハングしていました。

  TCP/TLS接続タイムアウトのデフォルトも60秒から10秒に短縮され、設定ミスが速やかに失敗として検出されます。

- [#17180](https://github.com/emqx/emqx/pull/17180) 高負荷時にMongoDBプロセスへのタイムアウト呼び出しが回復不能エラーと誤認されリトライされない問題を修正。現在はリトライされます。

- [#17216](https://github.com/emqx/emqx/pull/17216) Timescale/PostgreSQLアクションで、JSONの数値文字列を `FLOAT` カラムにマッピングした際にデータベース接続プロセスがクラッシュするのを修正し、構造化された不正パラメータエラーを報告。

- [#17250](https://github.com/emqx/emqx/pull/17250) Redis Sentinelコネクターで、RedisデータノードとSentinelノードの認証設定を分離してサポート。

- [#17293](https://github.com/emqx/emqx/pull/17293) Parquetファイル書き込み時に、必須キーがあるオブジェクトの値が `undefined` または `null` の場合にファイル破損が発生していた問題を修正。エラーを発生させるように変更。

- [#17303](https://github.com/emqx/emqx/pull/17303) Kafkaクライアントライブラリをアップグレード：`brod` を4.5.2から4.5.4へ、`wolff` を4.1.9から4.1.10へ。

  主な修正点：

  - `brod`：Kafka接続再認証時の競合状態を修正（`kafka_protocol` 4.3.4経由）。
  - `wolff`：高メモリ負荷制御（`drop_if_highmem`）下でプロデューサーのインフライトデータの最低バッファ予約を維持し、予約超過分のみ破棄。

- [#17347](https://github.com/emqx/emqx/pull/17347) RocketMQクライアント依存関係を `v0.7.2` にアップグレードし、非同期プロデューサーリクエストのメモリ増加問題を修正。

- [#17439](https://github.com/emqx/emqx/pull/17439) Azure Blob Storageコネクターのヘルスチェックが、ストレージアカウントに多数のコンテナがある場合にタイムアウトや大きな帯域コストを発生させる問題を修正。#16935の関連修正。

- [#17450](https://github.com/emqx/emqx/pull/17450) `/prometheus/data_integration` Prometheusエンドポイントが `mode=node` 使用時に500エラーを返す問題を修正。原因は存在しないコネクターを持つアクションが手動で不整合な設定となっていたため。

- [#17568](https://github.com/emqx/emqx/pull/17568) Kafkaクライアントライブラリ `brod` を4.5.5にアップグレード。

  コンシューマーグループ：古いKafkaブローカー（例：2.2.0）が返す `member_id_required` エラーコード付きのジョイン応答でブローカー割当メンバーIDを尊重。以前はエラー時にメンバーIDが破棄され、リトライが成功しませんでした。

- [#17579](https://github.com/emqx/emqx/pull/17579) Redis Sentinelコネクターでリソースごとに分離されたSentinelマネージャーを使用し、リソース停止時にクリーンアップ。コネクター間でSentinel状態が共有される問題を回避。

- [#17584](https://github.com/emqx/emqx/pull/17584) Snowflake集約コネクターのヘルスチェックで返されるデータ量を制限。スキーマ数が非常に多い場合にヘルスチェック実行時間を大幅に短縮。

- [#17588](https://github.com/emqx/emqx/pull/17588) Kinesis統合のコネクターおよびアクションのヘルスチェックで返されるデータ量を制限。スキーマ数が非常に多い場合にヘルスチェック実行時間を大幅に短縮。

- [#17595](https://github.com/emqx/emqx/pull/17595) S3およびS3 Tables統合のコネクターのヘルスチェックで返されるデータ量を制限。バケット数が非常に多い場合にヘルスチェック実行時間を大幅に短縮。

#### クラスター

- [#16393](https://github.com/emqx/emqx/pull/16393) 不安定なネットワーク環境下でのクラスターリンク経路複製の安定性を改善。

- [#16739](https://github.com/emqx/emqx/pull/16739) 全ノード同時再起動後のクラスター回復時間を改善。

  内部トランザクション同期イベント生成に使われる内部テーブルの完全同期を待たなくなりました。

- [#17132](https://github.com/emqx/emqx/pull/17132) レプリカノードの生設定またはランタイム状態がずれている場合にトピックメトリクスの追加・削除が失敗し、`cluster_rpc_apply_failed` アラームが発生してクラスターRPC複製が停止する問題を修正。

  重複追加や欠落削除はイニシエーター側で拒否し、レプリカは冪等的に適用します。

- [#17182](https://github.com/emqx/emqx/pull/17182) Mria用にemqx-OTPを27.3.4.2-8に更新。

  これがないとEMQX起動時にMriaアプリの起動がクラスター接続なしで停止する可能性があります。

- [#17214](https://github.com/emqx/emqx/pull/17214) クラスターリンクのメッセージ転送MQTTクライアントの切断イベントに関する難解なエラーログを削除し、トラブルシューティングに十分な文脈を持つユーザーフレンドリーなメッセージに置換。

  以下のようなエラーは今後表示されません：

  ```
  2026-05-06T03:00:48.738654+00:00 [error] [PoolWorker] unexpected info: {disconnected,141,#{}}
  ```

- [#17218](https://github.com/emqx/emqx/pull/17218) `bin/emqx` と `bin/emqx_ctl` の呼び出しが実行中ブローカーで `nodeup`/`nodedown` イベントをトリガーしないように修正。これにより以前はブローカーログに誤解を招く `cm_registry_node_down` 警告が出ていました。これらのスクリプトが起動する一時的なヘルパーノードは隠しErlangノードとして登録されます。

- [#17269](https://github.com/emqx/emqx/pull/17269) ネットワーク分断後のクラスター回復を改善。

  - 以前はレプリカノードに接続されたクライアントの一部がグローバルレジストリから失われ、引き継ぎ時の不整合やダッシュボードの誤表示を招いていました。

    修正ではネットワーク分断回復時に既存クライアントを再登録するバックグラウンドプロセスを追加し、「ネットワーク分断後のブローカー回復中」アラームを追加。

  - 重複するネットワーク分断を自動回復する新しいクラスター自動修復アルゴリズムを導入。

- [#17343](https://github.com/emqx/emqx/pull/17343) クラスター設定複製のバグを修正。`file` タイプの認可ソースを含むデータバックアップのインポートやHOCON設定のロード（`emqx ctl conf load` / `PUT /api/v5/configs`）で、ピアノードが `cluster_rpc_apply_failed` / `failed_to_read_acl_file` エラーで遅延する問題。

  インポーターはACLファイルをローカルに書き込み、インラインの `rules` を `path` に置き換えてクラスターに送信していましたが、ピアノードはそのファイルを持たず適用できませんでした。現在は `rules` をインラインのまま保持し、各ピアが複製された内容からACLファイルを生成します。

- [#17348](https://github.com/emqx/emqx/pull/17348) クラスター化ノードで生設定が異なるが実効設定が同じ場合に `emqx ctl conf cluster_sync status` の診断が騒がしく誤解を招く問題を修正。

  コマンドは生設定のみの差異を抑制し、実効設定が不整合な場合のみ警告。片方のノードにしか存在しない生設定キーがあってもクラッシュしません。

  また、アクション、ソース、ブリッジ、ルールメタデータの `created_at` と `last_modified_at` のタイムスタンプ差異を無視。データインポートや起動時設定ロードで一部ノードのみタイムスタンプが更新される場合がありますが、実効設定が同じなら問題ありません。

- [#17349](https://github.com/emqx/emqx/pull/17349) 応答しないターゲットクラスターへの接続でルート複製が停滞した場合のクラスターリンクの応答性を改善。該当クラスターリンクの削除が若干早く完了します。

- [#17382](https://github.com/emqx/emqx/pull/17382) ネットワーク分断時に発生する可能性があったグローバルチャネルレジストリの破損を修正。

- [#17424](https://github.com/emqx/emqx/pull/17424) ネットワーク分断後のMnesia自動修復で、同一クライアントIDの重複または古いグローバルセッションレジストリエントリが残るリークを修正。

  破棄および引き継ぎキックRPCハンドラーは対象プロセスが生存しない場合にレジストリ行を削除し、接続パスの登録スロットルは墓石行（ローカルチャネル状態なし）を認識して再利用可能にします。

- [#17432](https://github.com/emqx/emqx/pull/17432) 同時発生するクラスターリンクAPIリクエストが成功または未検出ではなく一般エラーを返す問題を修正。

- [#17469](https://github.com/emqx/emqx/pull/17469) アクティブなクラスターリンクの有効化/無効化時に以下のような警告が出る問題を修正。

  ```
  [warning] tag: RESOURCE, msg: handle_resource_metrics_failed, reason: {badkey, matched}, event: matched, ...
  ```

- [#17586](https://github.com/emqx/emqx/pull/17586) グローバルセッションレジストリから古いエントリを定期的に削除。

  セッションの所有プロセスが正常に登録解除せずに終了した場合（例：短時間のネットワーク分断で登録解除が複製されなかった、またはコアのコンセンサスチェックがタイムアウトした場合）、同じクライアントIDが再接続しなければレジストリ行が永続的に残ることがありました。

  新しいスロットル付きバックグラウンドスイープが各コアノードで最大毎秒500行を10分に1回以下の頻度で削除し、数百万セッションを保持するレジストリでもスループットに影響を与えません。

#### アクセス制御

- [#16692](https://github.com/emqx/emqx/pull/16692) `emqx_crl_cache:evict/1` が内部のURL状態を完全にクリアしないCRLキャッシュの回帰を修正。削除後、同じCRL URLは次回使用時に正しく再登録され、リフレッシュタイマーが復元され、接続ごとのHTTP取得の繰り返しを防止。

- [#16780](https://github.com/emqx/emqx/pull/16780) 認可ソース検証で `type` フィールドが欠落したリクエストが内部エラーを引き起こす問題を修正。

  現在はこの場合に明確な `BAD_REQUEST` バリデーションエラーを返します。

- [#16805](https://github.com/emqx/emqx/pull/16805) 動的ACL判定のため認可キャッシュ保存をオプトアウトできるauthzフック結果をサポート。

- [#16865](https://github.com/emqx/emqx/pull/16865) `mqtt.client_attrs_init` 式に `cert_common_name` と `cert_subject` のエイリアスを追加。既存の `cn` と `dn` 変数と併用可能。

- [#16868](https://github.com/emqx/emqx/pull/16868) REST API認証エラーメッセージを改善し、プログラムクライアントに対してベアラートークンの繰り返しログインではなくAPIキー（Basic認証）を使うよう案内。エラー応答に `api_key.bootstrap_file` 設定オプションと永続APIキー作成用の `POST /api_key` エンドポイントを記載。

- [#16939](https://github.com/emqx/emqx/pull/16939) 組み込みデータベース認証器が、デフォルトのブートストラップファイルパスが設定されているがファイルが存在しない場合に警告を出さないよう修正。

- [#17045](https://github.com/emqx/emqx/pull/17045) パスワードなしのCONNECTパケットでパスワードベース認証バックエンドが接続を即時拒否せず、認証チェーンを継続するよう修正。

  以前はパスワードなし接続時に最初のパスワードベース認証器（組み込みデータベース、MySQL、PostgreSQL、MongoDB、Redis、LDAP）がエラーを返し、後続認証器が試行されませんでした。

- [#17100](https://github.com/emqx/emqx/pull/17100) OIDC SSOログインで、IDプロバイダーが `+json` 構造化シンタックスサフィックス付きの `Content-Type`（例：`application/jwk-set+json; charset=utf-8`）を返すJWKSレスポンスを受け入れられず `provider_not_ready` エラーになる問題を修正。現在は有効なJWKSコンテンツとして受け入れます。

- [#17122](https://github.com/emqx/emqx/pull/17122) URLエンコードされたユーザー名（例：メールアドレス）を持つSSOユーザーのダッシュボードRBACチェックを修正。`force_mfa` 無効時にビューアーの自己サービスMFA無効リクエストが正しく動作します。

- [#17140](https://github.com/emqx/emqx/pull/17140) HTTP経由でDERエンコードされたCRLボディ（`Content-Type: application/pkix-crl`、RFC 5280 §5準拠）を取得した際にEMQXがサイレントに失敗し、`enable_crl_check = true` リスナーのTLSハンドシェイクがすべて `bad_crls, no_relevant_crls` で失敗し、原因のログが出ない問題を修正。

  現在はPEMおよびDERの両方のCRLボディをデコード可能。どちらでもない場合はURLを含む警告ログを出力し、誤設定を可視化。

- [#17171](https://github.com/emqx/emqx/pull/17171) 名前空間管理者が自身のアカウントのMFAを有効化または無効化できないRBAC問題を修正。

  名前空間管理者は引き続き他のダッシュボードユーザーのMFA管理は制限されます。

- [#17177](https://github.com/emqx/emqx/pull/17177) ダッシュボード作成のREST APIキーは名前から派生せずランダムに生成されるように変更。

- [#17223](https://github.com/emqx/emqx/pull/17223) TCPパススループロキシ（例：GCP TCP Proxy NLB、AWS NLB）をSSLリスナーの前に配置し `proxy_protocol = true` にした場合にクライアント証明書が欠落する問題を修正。

  TLSハンドシェイクは成功しクライアント証明書は存在していたが、認証やルールイベントに露出されていませんでした。クライアント証明書（CN、subject、完全なPEM）依存の関数、ACLルール、認証バックエンドはこの構成で正しく動作します。

- [#17428](https://github.com/emqx/emqx/pull/17428) プロバイダーの `.well-known/openid-configuration` レスポンスに `Cache-Control: max-age=0`（Kanidmで観測）などが含まれる場合にOIDC SSOがクラッシュし、OpenIDプロバイダー検出が完了しない問題を修正。

  クラッシュによりOIDCスーパーバイザーが単一失敗後に再起動予算を使い果たし、設定の再保存なしにSSOが回復不能でした。キャッシュ制御パーサーを寛容にし、ワーカーは不正な有効期限でハードクラッシュしなくなり、スーパーバイザーは1分間に複数回の再起動を許容し、一時的な失敗をクリーンにリトライします。

#### ゲートウェイ

- [#16603](https://github.com/emqx/emqx/pull/16603) DTLS接続モードでのCoAPゲートウェイを修正。

- [#16670](https://github.com/emqx/emqx/pull/16670) NATSゲートウェイが最大パブリッシュペイロードを強制し、`echo` オプション（ローカル配信なし）を尊重し、パブリッシュ/サブスクライブのサブジェクト処理と関連エラーメッセージを改善。

- [#17141](https://github.com/emqx/emqx/pull/17141) CoAP接続モードのトークン引き継ぎを修正。UDP/DTLSクライアントの再接続時に有効なトークンで再開可能にし、無効なトークン/クライアントID組み合わせは拒否。CoAP引き継ぎ接続フック実行前に必要な接続情報フィールドが存在することを保証。

- [#17258](https://github.com/emqx/emqx/pull/17258) MQTT-SNゲートウェイで、同一セッションに対して2回目のCONNECTパケットを送信したクライアントの接続プロセスがクラッシュする問題を修正。ゲートウェイはDISCONNECTで応答し、セッションを正常に閉じます。

- [#17287](https://github.com/emqx/emqx/pull/17287) MQTT-SNクライアントが接続またはWill状態で予期しないパケット（接続設定中のDISCONNECT、Willハンドシェイク完了前のREGISTER、Willトピック未設定時のWILLMSGUPD）を受信してクラッシュする問題を修正。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイで認証時に受け入れた電話番号を接続識別子として使用し、認証コード認証試行と異なる電話番号を持つ後続のアップリンクフレームを拒否。

#### マルチテナンシー

- [#17118](https://github.com/emqx/emqx/pull/17118) マルチテナンシーのリストエンドポイント（`/mt/ns_list`、`/mt/ns_list_details`、`/mt/managed_ns_list`、`/mt/managed_ns_list_details`、`/mt/ns/{ns}/client_list`）のページネーションを改善：

  - RFC 8288準拠の `Link: <?...>; rel="next"` レスポンスヘッダーを追加。次ページが存在する場合はクエリのみのURI参照を含み、存在しない場合は最終ページと判別可能。これにより、ページが完全（`len(results) == limit`）であっても追加リクエストなしに「データなし」と区別可能に。

  - 既存の排他的カーソル（`last_ns`、`last_clientid`）に加え、包括的キーセットカーソル（`first_ns`、`first_clientid`）を追加。包括的カーソルは完全一致検索（例：`?first_ns=foo&limit=1`）をサポートし、ページネーションのLinkヘッダーで維持可能。両者は同時使用不可で、両方指定時はHTTP 400を返します。

- [#17406](https://github.com/emqx/emqx/pull/17406) 名前空間管理者によるトレースでキャプチャされるイベントを、トピック、IPアドレス、クライアントIDタイプのトレースに対してその管理者の名前空間に限定。ルールIDタイプのトレースは既にこの動作でした。

#### プラグイン

- [#16784](https://github.com/emqx/emqx/pull/16784) シングルノード展開時のプラグイン起動時のノイズを削減。

  クラスター設定同期中にローカルノードからプラグイン設定取得を試みなくなり、起動時の `config_not_found_on_node` 警告が繰り返し出るのを防止。

- [#16823](https://github.com/emqx/emqx/pull/16823) 事前インストール済みプラグインのダッシュボード管理問題を修正。

  ノード起動前に `plugins/` にパッケージを展開した場合、ダッシュボードから起動してもプラグイン設定ページで `Plugin Config Not Found` が発生しなくなりました。

- [#16842](https://github.com/emqx/emqx/pull/16842) ピアノードにプラグイン設定がまだ存在しない場合の警告ログを減らす。

  以前は起動時にピアからプラグイン設定取得を試み、全ピアが設定を持たない場合でも警告をログ出力していました。現在はこの正常なケースはデバッグレベルでログ出力し、RPC失敗やタイムアウトなどの実際のエラーのみ警告に残します。

- [#16843](https://github.com/emqx/emqx/pull/16843) HTTPヘッダーおよびクエリ文字列パラメータがプラグインAPIハンドラーに正しく渡されない問題を修正。これによりプラグインは空のヘッダーや欠落したクエリパラメータを受け取ることがなくなりました。

- [#16904](https://github.com/emqx/emqx/pull/16904) 同時に複数バージョンの同一プラグインを有効化または起動できないように制限。新しいバージョンが有効化されると古いバージョンは自動的に無効化され、管理APIアクションは成功ではなく明確なエラーを返します。

- [#17247](https://github.com/emqx/emqx/pull/17247) プラグインのREST APIコールバックがクラッシュまたはタイムアウトした場合、ブローカーは失敗したAPIメソッドとパス、設定されたタイムアウトをログに記録し、混在トラフィックのログから問題の呼び出しを特定可能に。タイムアウトは警告（エラーではなく）としてログ出力され、プラグインコールバックが正当な理由でより多くの時間を必要とする場合に上げる設定キー `plugins.api_endpoint.timeout` へのヒントを含みます。

- [#17473](https://github.com/emqx/emqx/pull/17473) プラグインのErlangアプリケーションが他の実行中のアプリケーションに依存しているため停止できない場合の `unabled_to_stop_plugin_apps` のログレベルを警告から情報に引き下げました。これはプラグインのアンロード時に予期される非対応の状態であり、警告を発生させなくなりました。

- [#17575](https://github.com/emqx/emqx/pull/17575) emqx_username_quotaプラグインにおける競合状態を修正しました。これにより、ユーザー名ごとのセッションカウンターが実際の追跡されているクライアントレコード数と不整合になる問題が解消されました。カウンターがゼロを下回って減算され、その後同時にセッション登録で増加された際に増加分が永久に失われる可能性がありました。

#### REST API

- [#17002](https://github.com/emqx/emqx/pull/17002) `minirest` ライブラリをバージョン1.4.12に更新しました。このバージョンでは、EMQX APIが `204 No Content` ステータスラインで不正な `content-length` ヘッダーを出力し、APIレスポンスが不正になるバグを修正しています。

- [#17054](https://github.com/emqx/emqx/pull/17054) `GET /api/v5/configs?key=...` において、`Accept: application/json` が設定されている場合に不完全なデータを返す問題を修正しました。

  以前はJSONレスポンスが `key` クエリパラメータを無視し、常に固定のルート設定のサブセットを返していました。これには `multi_tenancy` のようなキーが含まれていませんでした。現在はJSONレスポンスでもhocon（text/plain）レスポンスと同様に `key` パラメータを正しく反映します。

- [#17319](https://github.com/emqx/emqx/pull/17319) `GET /api/v5/schemas/{hotconf,actions,connectors}` が `Content-Type: application/json` ヘッダーでレスポンスを返すようになりました。以前はレスポンスボディは有効なJSONでしたが、ヘッダーが `text/plain; charset=utf-8` であり、コンテンツタイプで振り分けるクライアントが動作しませんでした。

#### オブザーバビリティ

- [#16661](https://github.com/emqx/emqx/pull/16661) 無効なトピックが要求された際の `topic_metrics` と `cluster_rpc` のログを改善しました。
- [#16674](https://github.com/emqx/emqx/pull/16674) Erlang PIDがログデータフィールドとして出力されるようにしました。
- [#16876](https://github.com/emqx/emqx/pull/16876) ログメッセージ `msg_publish_not_allowed` を `msg_not_routed_to_subscribers` に変更しました。
- [#16879](https://github.com/emqx/emqx/pull/16879) 監査ログDBキャッシュサイズの主要設定キーとして `log.audit.cache_size` を追加し、後方互換のために `log.audit.max_filter_size` は維持しました。
- [#17513](https://github.com/emqx/emqx/pull/17513) Prometheusのマッチした認可の許可/拒否メトリクスを修正し、実際の認可判定を正しく反映するようにしました。

#### デプロイメント

- [#16545](https://github.com/emqx/emqx/pull/16545) `node.cookie` の `#` 文字の取り扱いを修正しました。以前はクッキーに `#` が含まれる場合、 `#` より前の部分のみが有効でした（例：`abc#d` の場合は `abc` のみ使用されていました）。

  バックスラッシュ、シングルクォート、ダブルクォート、スペースなどの問題のある文字を拒否するバリデーションを追加しました。

- [#16620](https://github.com/emqx/emqx/pull/16620) aarch64環境でのCRC32C動的ライブラリの読み込み問題を修正しました。

- [#16657](https://github.com/emqx/emqx/pull/16657) 古いノードバージョンから新しいノードバージョンに設定をインポートする際に、値が新しいコードに従ってアップグレードされず、異常動作を引き起こす問題を修正しました。

  例として、5.10.0から6.0.0に静的clientidを持つMQTTコネクターをインポートする場合があります。5.10.0ではユーザー名とパスワードは特定の静的clientidに関連付けられず、内部的に特定の表現がされていました。後のバージョンではこれらの関連付けが可能になり、異なる内部表現が使われています。以前のEMQXバージョンではこの内部表現の変換が欠落していました。

- [#17024](https://github.com/emqx/emqx/pull/17024) ダッシュボードのHTTPリスナーがIPv6アドレスの場合、自動的にIPv6を使用するようになり、明示的に `inet6 = true` を設定する必要がなくなりました。

- [#17227](https://github.com/emqx/emqx/pull/17227) クラスター設定ファイル保存エラーでファイル名と原因を明示するようにしました。

  `cluster.hocon`（またはそのディレクトリ）が読み取り専用、イミュータブル、または書き込み不可の場合（例：コンテナに読み取り専用でマウントされている）、ダッシュボードやREST APIでの設定変更は以前は不透明なHTTP 400エラー `{config_update_crashed,{badmatch,{error,ebusy}}}` を返し、ファイル名がログに出ませんでした。

  現在は以下の対応を行います：

  - 実際のファイルパスと原因（`eacces`、`eperm`、`ebusy` など）を含む `failed_to_save_conf_file` ログを出力し、オペレーター側の一般的な原因のヒントも表示します。
  - HTTP 400のレスポンスボディにファイル名と原因を構造化して返し、ダッシュボード上で原因が確認可能です。

  以前は一時ファイルの書き込み失敗時（例：読み取り専用ディレクトリ）にAPIがHTTP 200を返していましたが、現在は正しく失敗を報告します。

- [#17246](https://github.com/emqx/emqx/pull/17246) `jose` ライブラリを1.11.10から1.11.12にアップグレードし、新しいOTPリリース向けのECおよびEdDSA鍵の修正を取り込みました。

- [#17252](https://github.com/emqx/emqx/pull/17252) 公式ダウンロードサイトのプラグインパッケージに `.sha256` チェックサムのサイドカーを公開し、ダウンロードしたプラグインアーカイブの整合性検証が可能になりました。

- [#17254](https://github.com/emqx/emqx/pull/17254) コンテナ内のメモリ使用量報告を改善しました。ブローカーはcgroup v2、cgroup v1、ホストの `/proc/meminfo` の中で最も制約の厳しいメモリ値を選択します（0でない最小の合計値が優先、使用率が高い方が同率の場合はそちらを選択）。以前はcgroup制限の厳しいコンテナでホスト側の値が70%以上を示したり、cgroupにメモリ制限がない場合に使用率が0%近くに見えたりする誤解を招くことがありました。過負荷保護の閾値や `Memory used` メトリクスは実際にプロセスを制約する制限値を反映します。

- [#17271](https://github.com/emqx/emqx/pull/17271) 公式EMQX Dockerイメージのセキュリティ強化を行い、イメージスキャナーの指摘を解消しました：

  - ランタイムイメージビルド時にDebianのセキュリティアップグレードを適用し、最新のパッチ済み `libssl3t64` を取り込みました。
  - 未使用の `libgnutls30t64` パッケージを削除しました。EMQXはErlang/OTP経由でOpenSSLを利用し、GnuTLSはリンクしません。`curl` の依存としてのみ存在していました。
  - Debianの `curl` パッケージを [stunnel/static-curl](https://github.com/stunnel/static-curl) の静的リンク済みバイナリに置き換えました（OpenSSL、HTTP/2、HTTP/3対応、RTMPやGnuTLSなし）。Debianのcurlは `librtmp1` 経由で `libgnutls30t64` を再導入するため、静的バイナリに置き換えることでこれを回避しつつ、コンテナのヘルスチェックで `curl` を呼ぶ機能は維持しています。

- [#17311](https://github.com/emqx/emqx/pull/17311) コンテナのホスト名が解決できない場合のDocker起動を修正しました。エントリポイントはノード名自動生成前にインターフェースのIPアドレスにフォールバックし、ノードホストが特定できない場合は明確なエラーで失敗します。

- [#17342](https://github.com/emqx/emqx/pull/17342) エクスポートされた `cluster.hocon` に部分的な `node` セクションが含まれている場合に、クラスター設定のインポートが「required_field: node.cookie」スキーマチェックエラーで失敗する問題を修正しました。読み取り専用のルート（`node`、`rpc`）はデータインポートの対象外のため、インポート前のスキーマチェック前にこれらを削除し、実行中ノードの値を検証に使用します。

- [#17369](https://github.com/emqx/emqx/pull/17369) ダッシュボードのリスナーのデフォルト設定（`http.bind` とプレースホルダーのHTTPS `ssl_options`）をユーザー編集可能な `etc/emqx.conf` から配布済みの `etc/base.hocon` に移動しました。以前はハードコードされた `emqx.conf` ブロックが再起動時にデフォルトの自己署名証明書へのランタイム更新を静かに上書きしていました。ダッシュボード、REST API、`emqx_acme` プラグインの自動HTTPS設定によるランタイム更新は再起動後も正しく保持されます。

- [#17536](https://github.com/emqx/emqx/pull/17536) ダッシュボードのSSLリスナー `password` やその他のシークレット型設定フィールド（MQTTブリッジパスワード、クラスターリンクパスワード、ダッシュボードOIDCクライアントシークレット、S3シークレットアクセスキー、AI補完APIキー、Pulsar/RocketMQ認証情報など）において、`file://` オプションをツールチップで文書化しました。一般的なシークレット型の説明ではこの慣習が記載されていましたが、フィールド固有の説明がそれを隠しており、ユーザーがリテラル値のみを受け付けると誤解していました。

- [#17540](https://github.com/emqx/emqx/pull/17540) SSLリスナーで `password = "file://..."` を設定し、かつキーファイルが暗号化されている場合に設定検証が `bad_password_or_invalid_keyfile` で失敗するバグを修正しました。`file://` 参照はランタイムだけでなく検証時にも解決されるようになりました。

## 6.0.2

*リリース日: 2026-01-16*

EMQX 6.0.2 にアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### セキュリティ

- [#16461](https://github.com/emqx/emqx/pull/16461) EMQXはTLS 1.3のステートレスセッションチケットを用いたセッション再開をサポートしました。これにより、サーバー側のセッション状態を保持せずにクライアントがTLS接続を再開できます。

  **設定**

  - **ノードレベル**: `node.tls_stateless_tickets_seed`

    TLS 1.3ステートレスセッションチケット生成に使用する秘密鍵シード。

  - **リスナーレベル**: `listeners.ssl.<name>.ssl_options.session_tickets`

    TLS 1.3セッション再開を有効化。サポートされる値：

    - `disabled`（デフォルト）
    - `stateless`
    - `stateless_with_cert`（チケットに証明書情報を含む）

  **注意**

  - セッションチケットは `node.tls_stateless_tickets_seed` が設定されており（空でない）、かつリスナーの `session_tickets` が有効な場合にのみ生成されます。
  - `session_tickets` が有効でも `node.tls_stateless_tickets_seed` が空の場合、セッションチケットは生成されず、リスナー起動時にエラーログが出力されます。

  また、このPRではTLS 1.2のセッション再開設定の修正も含まれています。以前はSSLリスナーの `reuse_sessions` オプションが無効化できず、常にTLS 1.2セッション再開が有効でした。現在は無効化可能です。なおTLS 1.2セッション再開は6.2.0以降デフォルトで無効になります。

#### ルールエンジン

- [#16524](https://github.com/emqx/emqx/pull/16524) ルールエンジンSQLのbase64エンコード/デコード関数を拡張し、パディングやURLセーフオプションをサポートしました。

  `base64_encode` と `base64_decode` は以下のオプションを任意で指定可能です：

  - **`no_padding`**：パディング文字 `=` を付けずにエンコード/デコードします。パディングのない文字列の処理に便利です。
  - **`urlsafe`**：URLセーフなbase64エンコード/デコードを行います。`+` を `-` に、`/` を `_` に置換します。

  これらのオプションは単独または任意の順序で組み合わせて使用できます。

  **ルールSQLの例：**

  パディングなしでエンコード：

  ```sql
  SELECT base64_encode(payload, 'no_padding') as encoded FROM "t/#"
  ```

  URLセーフでエンコード：

  ```sql
  SELECT base64_encode(payload, 'urlsafe') as encoded FROM "t/#"
  ```

  パディングなしかつURLセーフでエンコード：

  ```sql
  SELECT base64_encode(payload, 'no_padding', 'urlsafe') as encoded FROM "t/#"
  ```

  URLセーフbase64をデコード：

  ```sql
  SELECT base64_decode(payload, 'urlsafe') as decoded FROM "t/#"
  ```

  パディングなしURLセーフbase64をデコード：

  ```sql
  SELECT base64_decode(payload, 'urlsafe', 'no_padding') as decoded FROM "t/#"
  ```

- [#16533](https://github.com/emqx/emqx/pull/16533) JSONデータやJWTトークンからドット区切りのキーで値を抽出する可変長式ヘルパー関数 `json_value` と `jwt_value` を追加しました。

  - `json_value` はJSONバイナリ文字列からネストしたオブジェクトをドット区切りキーで辿って値を取得します。
  - `jwt_value` はJWTのペイロードをデコードし、同様のドット区切りパスでクレーム値を抽出します。

  **例**：

  - `username` がJSONオブジェクトの場合、`json_value(username, 'shop.floor')` でネストフィールドにアクセス可能。
  - `password` がカスタムクレームを含むJWTの場合、`jwt_value(password, 'client_attrs.unitid')` でネスト値にアクセス可能。

- [#16539](https://github.com/emqx/emqx/pull/16539) ルールエンジンの `spb_decode` 関数使用時にSparkplug Bのメトリックエイリアスを追跡する機能を追加しました。

  デバイスやエッジノードが `NBIRTH` または `DBIRTH` メッセージをパブリッシュすると、EMQXはそれらのメッセージで定義されたエイリアスと名前のマッピングを記録します。後に同じセッションの `NDATA` または `DDATA` メッセージに対して `spb_decode` を適用すると、元のメトリック名が自動的に復元され、デコード出力に含まれます。

  注意：フォールバックアクション実行時はこのマッピングが利用できません。つまり、フォールバックアクションが未デコードの `DDATA`/`NDATA` ペイロードをSparkplug Bの `DDATA`/`NDATA` トピックに再パブリッシュすると、メトリックの `name` フィールドはエイリアスマッピングで埋まりません。

#### Durable Storage

- [#16136](https://github.com/emqx/emqx/pull/16136) Durable Storageのリソース管理とパフォーマンスを改善しました。

  Durable Storageデータベースグループの概念を導入し、メンバー間でmemtableサイズやディスク使用量クォータなどのリソースを共有可能にしました。

  以下の新しいメトリクスを追加しました（DBグループ単位）：

  - `emqx_ds_disk_usage`: SSTファイルの合計サイズ
  - `emqx_ds_write_buffer_memory_usage`: RocksDBのmemtableサイズ
  - `emqx_ds_total_trash_size`: ゴミSSTファイルによるディスク使用量

  以下のグループ設定を追加しました：

  - `durable_storage.db_groups.<group>.storage_quota`: SSTファイルサイズのソフトクォータ
  - `durable_storage.db_groups.<group>.write_buffer_size`: 最大memtableサイズ
  - `durable_storage.db_groups.<group>.rocksdb_nthreads_high` と `durable_storage.db_groups.<group>.rocksdb_nthreads_low`: RocksDBスレッドプールサイズ

  クォータ超過時に発生する新しいアラーム `db_storage_quota_exceeded:<DB>` も追加しました。詳細はドキュメントの「Storage Quota」セクションを参照してください。

  デフォルトのセッションチェックポイント間隔は15秒に変更されました。

- [#16286](https://github.com/emqx/emqx/pull/16286) デフォルトのDurable Storage設定を最適化し、CPU負荷を軽減しました。このPRではDBでサブスクリプションを使用しない場合に無効化します。

#### パフォーマンス

- [#16413](https://github.com/emqx/emqx/pull/16413) MQTTセッションプロセスの重複監視を減らし、サブスクリプション処理のパフォーマンスを改善しました。

### バグ修正

#### Core MQTT機能

- [#16354](https://github.com/emqx/emqx/pull/16354) MQTT v5接続でのrequest-response-informationプロパティ処理時の型不一致によるクラッシュを修正しました。

- [#16515](https://github.com/emqx/emqx/pull/16515) ブローカーがクライアントが通知した `Maximum-Packet-Size` を超えるメッセージを送信した際にWebSocket接続がクラッシュする問題を修正しました。

- [#16569](https://github.com/emqx/emqx/pull/16569) 高負荷時にフラッピング検出用の `emqx_flapping` プロセスがクラッシュする稀な競合状態を修正しました。

#### データ統合

- [#16265](https://github.com/emqx/emqx/pull/16265) Kafkaソースコネクターのヘルスチェックが、現在のEMQXノードに割り当てられたパーティションのみのリーダー接続を検証するようにし、不必要なアイドル接続や誤警報を防止しました。

  以前はすべてのパーティションのリーダー接続をチェックしており、クラスター環境ではノードごとに所有パーティションが異なり、未割り当てパーティションの接続がアイドル状態になっていました。Kafkaはアイドル接続をタイムアウトで切断するため、誤った接続障害警報が発生していました。

- [#16542](https://github.com/emqx/emqx/pull/16542) Kafkaプロデューサー接続がKafka過負荷時に早期切断され、過剰な再試行が発生する問題を修正しました。

  プロデュースリクエストのタイムアウトはメタデータリクエストタイムアウトの最低2倍、かつ30秒以上に自動設定されます。これにより、メタデータリクエストが遅延した場合の不必要な再接続や再試行を減らします。

- [#16352](https://github.com/emqx/emqx/pull/16352) Apache Pulsarクライアントを2.1.2にアップグレードしました。Pulsarプロデューサーアクションの `batch_size` が `1` の場合、単一メッセージとしてエンコードされ、Key Share戦略での負荷分散が可能になります。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDBコネクターのREST APIドライバー使用時のヘルスチェックを改善しました。

  以前はクライアント認証情報がヘルスチェックで検証されていませんでした。現在は軽量のno-opクエリを送信し、誤設定を早期検出可能にしました。

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTTソースがコネクターの再接続後にメッセージ受信を停止する問題を修正しました。

  以前はコネクターが接続回復してもトピックの再サブスクライブが行われず、ソースが動作停止していました。現在は再接続時に自動的に再サブスクライブします。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのルート複製プロトコル回復シーケンスで、リモート側が再ブートストラップを必要としているにもかかわらず誤ってスキップしていた問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) クラスターリンクのガベージコレクションロジックで、古いルート複製状態のクリーンアップ中にアクティブルートを誤って内部ルーティングテーブルから削除する問題を修正しました。

  この問題は複数の独立したクラスターリンクがあり、一部のリンクが長期間ダウンしている環境でのみ発生しました。

- [#16465](https://github.com/emqx/emqx/pull/16465) `gen_rpc` を3.5.1にアップグレードしました。

  以前のバージョンでは、ピアノードが到達不能な場合に接続タイムアウトのクラッシュログが長時間続く問題がありました。新バージョンでは長時間のクラッシュログがなくなり、クラッシュログが読みやすいエラーログに変わりました。また、頻発する `"failed_to_connect_server"` ログも抑制されます。

- [#16544](https://github.com/emqx/emqx/pull/16544) クラスターの自動クリーン処理の堅牢性を改善しました。以前はノード起動時に自動クリーン機能が無効化されていると、その後の設定変更で有効化されませんでした。

#### アップグレード

- [#16308](https://github.com/emqx/emqx/pull/16308) EMQXを5.3.0未満のバージョンからアップグレードした際に、多要素認証（MFA）が有効化できない問題を修正しました。これはログインユーザーデータベースの互換性が原因でした。

#### 設定管理

- [#16397](https://github.com/emqx/emqx/pull/16397) リスナー起動前にTLS証明書と鍵ファイルの検証を追加しました。

  EMQXはSSLリスナー設定のパース時に基本的な検証を行い、不正なPEMファイルが検出された場合はエラーレベルのログ（例：`invalid_pem_file_ignored`、`bad_keyfile_ignored`）を出力します。これによりTLSハンドシェイク失敗のトラブルシューティングが容易になります。

#### アクセス制御

- [#16423](https://github.com/emqx/emqx/pull/16423) 認証時にJWTの `aud`（オーディエンス）クレーム検証をサポートしました。

  `verify_claims` に `aud` が設定されている場合、JWTは有効な `aud` 値を含む必要があります。文字列と配列形式の両方をサポートします：

  - `aud` が文字列の場合、設定値と完全一致する必要があります。
  - `aud` が配列の場合、少なくとも1つの要素が設定値と一致する必要があります。
  - 空文字列または空配列は検証失敗となります。
  - `verify_claims` に設定されているのに `aud` クレームが欠落している場合も検証失敗となります。

- [#16459](https://github.com/emqx/emqx/pull/16459) SCRAM認証のHTTP APIで、ユーザー作成API呼び出し時に誤ったユーザーIDが返される問題を修正しました。

#### オブザーバビリティ

- [#16417](https://github.com/emqx/emqx/pull/16417) `resource_exception` イベントのログ量を削減しました。リソース例外発生時のログはスロットリングされ、大きなタームはマスクされて過剰なログ出力を防止します。

- [#16537](https://github.com/emqx/emqx/pull/16537) 特定の `gen_rpc` エラーメッセージによるフォーマッタークラッシュを修正しました。

  以前は `gen_rpc` が特定のエラー（例：送信タイムアウト）をログ出力するとEMQXが「FORMATTER CRASH」エラーでクラッシュすることがありました。現在はフォーマッターが安全に処理します。

## 6.0.1

*リリース日: 2025-11-11*

EMQX 6.0.1 にアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### メッセージキュー

- [#16080](https://github.com/emqx/emqx/pull/16080) メッセージキュー機能を無効化する設定オプションを追加しました。メッセージキューを無効にするとクラスターのリソース使用量がわずかに減少します。Durable Sessionsも無効にするとDurable Storageの維持を回避でき、管理負荷軽減とパフォーマンス向上につながります。
- [#16096](https://github.com/emqx/emqx/pull/16096) クライアントが存在しない `$q/` トピックにサブスクライブした際にメッセージキューを自動作成する機能を追加しました。通常キューとラストバリューセマンティクスキューの両方で自動作成を有効化する設定オプションがあります。
- [#16097](https://github.com/emqx/emqx/pull/16097) 通常メッセージキューへのメッセージ書き込みを最適化し、トランザクション付き追加をダーティ追加関数に置き換えました。QoS 0メッセージは非同期追加操作を使用します。これにより通常キューへのメッセージ挿入性能が大幅に向上します。
- [#16098](https://github.com/emqx/emqx/pull/16098) システム内のメッセージキュー総数を制限する最大キュー数設定オプションを追加しました。
- [#16152](https://github.com/emqx/emqx/pull/16152) キューごとの最大メッセージ数および合計メッセージサイズの制限を導入しました。メッセージ追加遅延の監視やパフォーマンス・キュー制限問題の診断に役立つ新しいメトリクスも追加しました。

#### データ統合

- [#16121](https://github.com/emqx/emqx/pull/16121) GreptimeDBインジェスタークライアントを[v0.2.3](https://github.com/GreptimeTeam/greptimedb-ingester-erl/releases/tag/v0.2.3)にアップグレードしました。複数のバグ修正と行ベースgRPCプロトコルのサポートが含まれています（列ベースプロトコルは非推奨）。
  
  また、CIイメージを最新の安定版GreptimeDBに更新しました。

- [#16127](https://github.com/emqx/emqx/pull/16127) [#16121](https://github.com/emqx/emqx/pull/16121) の変更に伴うGreptimeDBコネクターの不正な文字列値問題を修正しました。

#### パフォーマンス

- [#15949](https://github.com/emqx/emqx/pull/15949) リスナー設定の `parse_unit` オプションのデフォルト値を `chunk` から `frame` に変更しました。ペイロードサイズがソケットバッファ（デフォルト4KB）を超える場合のCPU使用率が大幅に低減します。

  **注意**：`parse_unit = frame` の場合、`PUBLISH` パケットが最大許容サイズを超えると、EMQXは `DISCONNECT` パケットを送信せずに接続を切断します。

- [#16165](https://github.com/emqx/emqx/pull/16165) `GET /clients_v2` APIのパフォーマンスを最適化しました。以前はクラスターに約5万クライアント以上が存在すると、クライアントリスト取得APIが非常に遅くなるかタイムアウトすることがありました。

### バグ修正

#### Core MQTT機能

- [#15884](https://github.com/emqx/emqx/pull/15884) 稀にグローバルルーティングテーブルが長期間クラスタを離脱したノードのルーティング情報を保持し続ける問題を解決しました。
- [#15518](https://github.com/emqx/emqx/pull/15518) 大量の共有サブスクライバーが同時に切断された際にクラスタ内のルーティングテーブルや共有サブスクリプション状態に不整合が蓄積される競合状態を解決しました。

#### アップグレード

- [#16047](https://github.com/emqx/emqx/pull/16047) EMQX Enterpriseベースバージョン5.8.0以降から6.0へのローリングアップグレードをサポートしました。アップグレード中に旧設定が6.0でサポートされる新フォーマットに自動変換されます。具体的には廃止された `bridges` 設定ルートが新しい `connectors`、`sources`、`actions` ルートに変換されます。

  ただし、GCP PubSub ConsumerおよびKafka Consumerソースは手動変更が必要です。もしソース設定に廃止された `topic_mapping` フィールドが含まれている場合は削除し、以前の `topic_mapping` の各エントリに対して個別の「Source + Rule」ペアを手動で作成してください。

#### セキュリティ

- [#16156](https://github.com/emqx/emqx/pull/16156) EMQX 5.10と比較して一部依存関係のデフォルト設定が欠落していた問題を修正しました。これによりRSA署名検証失敗が発生する可能性がありました。以下のようなログメッセージが例です：

  ```
  {sign_unsupported,[[{rsa_padding,rsa_pkcs1_padding}]]}, [{jose_jwa_unsupported,verify,5,[{file,"src/jwa/jose_jwa_unsupported.erl"},{line,55}]}
  ```

- [#16175](https://github.com/emqx/emqx/pull/16175) TLS証明書の定期的なガベージコレクションで、管理されたネームスペースの設定で使用中の証明書ファイルが誤って削除される問題を修正しました。

#### アクセス制御

- [#16081](https://github.com/emqx/emqx/pull/16081) 拡張認証とメモリベースセッションを使用するクライアントが `session_stepdown_request_exception` と `calling_self` エラーでクラッシュする問題を修正しました。

  <details> <summary>エラーログ例</summary>

  ```
  2025-09-24T07:13:08.973954+08:00 [error] clientid: someclientid, msg: session_stepdown_request_exception, peername: 127.0.0.1:41782, username: admin, error: exit, reason: calling_self, stacktrace: [{gen_server,call,3,[{file,"gen_server.erl"},{line,1222}]},{emqx_cm,request_stepdown,4,[{file,"emqx_cm.erl"},{line,427}]},{emqx_cm,do_takeover_begin,2,[{file,"emqx_cm.erl"},{line,398}]},{emqx_cm,takeover_session,2,[{file,"emqx_cm.erl"},{line,384}]},{emqx_cm,takeover_session_begin,2,[{file,"emqx_cm.erl"},{line,305}]},{emqx_session_mem,open,4,[{file,"emqx_session_mem.erl"},{line,210}]},{emqx_session,open,3,[{file,"emqx_session.erl"},{line,263}]},{emqx_cm,'-open_session/4-fun-1-',4,[{file,"emqx_cm.erl"},{line,290}]},{emqx_cm_locker,trans,2,[{file,"emqx_cm_locker.erl"},{line,32}]},{emqx_channel,post_process_connect,2,[{file,"emqx_channel.erl"},{line,575}]},{emqx_connection,with_channel,3,[{file,"emqx_connection.erl"},{line,852}]},{emqx_connection,process_msg,2,[{file,"emqx_connection.erl"},{line,470}]},{emqx_connection,process_msgs,2,[{file,"emqx_connection.erl"},{line,462}]},{emqx_connection,handle_recv,3,[{file,"emqx_connection.erl"},{line,406}]},{proc_lib,wake_up,3,[{file,"proc_lib.erl"},{line,340}]}], action: {takeover,'begin'}, ...
  ```

  </details>

#### クラスタリング

- [#16123](https://github.com/emqx/emqx/pull/16123) Mriaレプリケーション管理コンポーネントのバグを修正し、コアレプリカントクラスタでクラスター参加がハングまたは未完了になる問題を解決しました。

  コアノード追加を伴うクラスタ変更時に、新しいコアノードがレプリカントに必要なレプリケーション関連プロセスの起動に失敗することがありました。その結果、アップグレード済みまたは新規追加のレプリカントが起動時にハングしました。

  Kubernetes環境ではこれによりレディネスプローブが失敗し、コントローラーが対象のレプリカントPodを繰り返し再起動することがありました。

  この問題は通常、コアおよびレプリカントノードを複数追加するアップグレードロールアウトで発生しました。

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) ルールエンジンの `jq` 関数のメモリリークを修正しました。

  以前は `jq` の組み込み関数 `index`（例：`.key | index("name")`）使用時にメモリリークが発生していました。

#### データ統合

- [#16010](https://github.com/emqx/emqx/pull/16010) フォールバックアクションのRepublishが、元のルールのSQLにルール環境の `metadata` フィールドが含まれていない場合に `function_clause` エラーで失敗する問題を修正しました。

  エラーログ例：

  ```
  [error] tag: RESOURCE, msg: failed_to_trigger_fallback_action, reason: {error,function_clause}, fallback_kind: republish, primary_action_resource_id: <<"action:type:name:connector:type:name">>, republish_topic: <<"republish/topic">>
  ```

- [#16046](https://github.com/emqx/emqx/pull/16046) 数百のアクションを含むコネクター設定のロードや再起動時に発生する可能性のあるOOMクラッシュを修正しました。

- [#16140](https://github.com/emqx/emqx/pull/16140) Redisクラスタのフェイルオーバー問題を修正し、コネクターが「接続中」状態に固まる問題を解決しました。

  以前はEMQXのRedisクラスタクライアントが通常のクエリ失敗時のみクラスタトポロジーを更新し、定期的な `PING` コマンド失敗では更新しませんでした。これによりフェイルオーバー後に古いトポロジーを使い続けることがありました。

  修正により、失敗した `PING` 応答もトポロジー更新をトリガーし、迅速な復旧を可能にしました。

#### MQTT Durable Sessions

- [#16105](https://github.com/emqx/emqx/pull/16105) Durable Storageのパフォーマンス最適化を行い、Durable Sessionを使用するクライアントの `CONNACK` レイテンシを低減しました。
- [#16129](https://github.com/emqx/emqx/pull/16129) Durable Storageのトランザクション設定をランタイムで変更可能にしました。以前はノード再起動が必要でした。

#### オブザーバビリティ

- [#15963](https://github.com/emqx/emqx/pull/15963) リモートシェル（`remsh`）のループ評価中に生成される過剰な監査ログエントリを削減しました。

- [#15967](https://github.com/emqx/emqx/pull/15967) 大量の監査ログのクリーンアップ中にMnesiaトランザクションがブロックされ、急激なメモリ増加を引き起こす問題を修正しました。

- [#16060](https://github.com/emqx/emqx/pull/16060) 非ASCII文字を含む深いネストの用語を持つ一部のデバッグレベルログメッセージで発生するロガーフォーマッターのクラッシュを修正しました。

  <details> <summary>エラーログ例</summary>

  ```
  2025-09-29T06:55:34.120640+00:00 debug: FORMATTER CRASH: {report,#{request => #{messages => [#{role => <<"user">>,content => <<"{\"msg\": \"hello\"}">>}],system => <<"将输入的 JSON 数据中，值为数字的 value 相加起来，并输出，只需返回输出结果。"/utf8>>,model => <<"claude-3-haiku-20240307">>,max_tokens => 100},msg => emqx_ai_completion_request}}
  2025-09-29T06:55:34.120780+00:00 [debug] formatter_crashed: emqx_logger_textfmt, config: #{time_offset => [],chars_limit => unlimited,depth => 100,single_line => true,template => ["[",level,"] ",msg,"\n"],with_mfa => false,timestamp_format => auto,payload_encode => text}, log_event: #{meta => #{line => 44,pid => <0.281254.0>,time => 1759128934120640,file => "emqx_ai_completion_anthropic.erl",gl => <0.4317.0>,mfa => {emqx_ai_completion_anthropic,call_completion,3},report_cb => fun logger:format_otp_report/1,matched => <<"t/1">>,namespace => global,clientid => <<"c_emqx">>,trigger => <<"t/1">>,rule_id => <<"r1sczoo0">>,rule_trigger_ts => [1759128934120]},msg => {report,#{request => #{messages => [#{role => <<"user">>,content => <<"{\"msg\": \"hello\"}">>}],system => <<"将输入的 JSON 数据中，值为数字的 value 相加起来，并输出，只需返回输出结果。"/utf8>>,model => <<"claude-3-haiku-20240307">>,max_tokens => 100},msg => emqx_ai_completion_request}},level => debug}, reason: {error,badarg,[{erlang,iolist_to_binary,[["[",[["messages",": ",[[91,[[#...
  ```

  </details>

- [#16134](https://github.com/emqx/emqx/pull/16134) 新しいログトレース作成が一部ケースでできなくなる後方互換性問題を修正しました。

#### レートリミット

- [#16160](https://github.com/emqx/emqx/pull/16160) 個別クライアント接続のレート制限アルゴリズムを改善しました。以前は接続直後や非アクティブ期間後に一時的にパブリッシュレート制限を超過することがありました。

  この更新により、接続開始時からレート制限が正しく一貫して適用されるようになりました。

## 6.0.0

*リリース日: 2025-09-30*

EMQX 6.0.0 にアップグレードする前に、破壊的変更および既知の問題を必ずご確認ください。

### 主な新機能

EMQX Enterprise 6.0.0はEMQX Enterpriseバージョン6シリーズの最初のリリースであり、大幅なアーキテクチャ改善と新機能をもたらします。

#### メッセージキュー

ネイティブのメッセージキュー機能はリアルタイムのMQTTパブリッシュ/サブスクライブと永続的な非同期キューイングを統合します。サーバーはトピックフィルターにマッチするメッセージをバッファリングし、サブスクライバーがオフラインでも保持します。クライアントは特別な `$q/{topic}` トピックを通じてこれらのメッセージを消費でき、信頼性の高いメッセージ配信を実現します。

メッセージキューはオフラインメッセージ保存、ラストバリュー保持、柔軟なディスパッチ戦略をサポートし、MQTTにリアルタイムと耐久性のあるメッセージング機能を付加します。

#### ネームスペース

ネームスペース機能はダッシュボードのネームスペースレベルのロールによってマルチテナンシーとオブザーバビリティを向上させます。ユーザーは自身のリソース（ルール、アクション、コネクターなど）に制限され、管理者やビューアなどの細かい権限を持ちます。ロールはダッシュボード、API、CLIで管理可能で、マルチテナント運用を簡素化します。

セッション数の追跡も最適化され、1,000未満の接続時はオンデマンドでカウントを更新し、それ以上は5秒ごとに更新します。古いバージョンからのローリングアップグレード中は一時的にカウントが不整合に見えることがありますが、全ノードが更新されると安定します。

#### MQTT Durable Sessions

Durable Storageはセッションデータをブローカーの他のメタデータから分離し、RAM使用量を大幅に削減しストレージ効率を改善しました。

新しい設定オプションによりRocksDBのメモリ使用量とパフォーマンスを細かく制御可能です。さらに、保存メッセージのデフォルトシリアライズスキーマをASN.1に更新し、効率をさらに向上させています。

#### 新しいデータ統合

- Google BigQuery
- AWS AlloyDB
- CockroachDB
- AWS Redshift

#### 強化された統合

- **AWS**：
  - S3やS3Tablesのデータ統合でEC2インスタンスのインスタンスメタデータサービスv2 APIをサポート。これによりIAMロールを活用し、AWS認証情報の手動設定なしにS3バケットにシームレスにアクセス可能。
  - S3 TablesアクションでParquetフォーマットをサポート。

- **RabbitMQ**：RabbitMQシンクでカスタムヘッダーおよびプロパティテンプレートを定義可能にし、メッセージルーティングとRabbitMQ内互換性を強化。
- **Snowflake**：SnowflakeアクションのSnowpipeストリーミングアップロードモード（プレビュー機能）。
- **RocketMQ**：アクションに新しい `key` と `tag` テンプレートフィールドを追加し、Produce Strategyに `key_dispatch` オプションを追加。メッセージメタデータのカスタマイズ性を向上。

#### Elixirサポート

すべてのパッケージがMixビルドシステムを通じてElixirサポートを提供し、EMQXをElixirコミュニティに開放し、IExコンソールなどの優れたツールを利用可能にしました。

#### 強化されたLDAPサポート

LDAP認可はJSON形式の拡張ACLルールをサポートし、LDAP認証はLDAPから直接ACLルールを取得可能に。クライアント側でキャッシュされるため追加LDAPクエリなしに認可が実行されます。

#### 改善されたトレーシング

最大トレース数（`trace.max_traces`）とトレースファイルサイズ（`trace.max_file_size`）の設定可能な制限を追加。`max_file_size` に達するとトレースログは停止せず新ファイルにローテートされます。

#### クラスター管理

新しい設定オプション `cluster.description` により、ユーザーはEMQXクラスターにカスタム説明ラベルを設定・表示可能です。ダッシュボードで表示され、`PUT /cluster` で更新、`GET /cluster` で取得できます。

### 強化点

#### メッセージキュー

- [#15789](https://github.com/emqx/emqx/pull/15789) メッセージキューを実装しました。メッセージキューは `topic_filter` で識別されるメッセージの集合で、明示的なライフサイクルを持ちます。キューの存続期間中にパブリッシュされたメッセージがキューのトピックフィルターにマッチすると自動的に補充されます。クライアントは `$q/{topic}` 形式の特別なトピックをサブスクライブしてキューから協調的にメッセージを消費できます。

#### Core MQTT機能

- [#15805](https://github.com/emqx/emqx/pull/15805) シャーディングされたファンアウトメッセージ配信処理の専用ワーカープールを導入しました。

  以前はブローカープールがサブスクリプション管理とメッセージ配信の両方を担当しており、スケジューリング競合が発生していました。今回の変更でファンアウト配信処理を専用プールに分離し、pub/sub処理の負荷分散と効率化を図りました。

#### アクセス制御

- [#15349](https://github.com/emqx/emqx/pull/15349) 認証・認可の外部リソース管理を最適化しました。以前は無効化された認証器や認可器に設定されたリソースへの接続が維持されることがありました。

- [#15294](https://github.com/emqx/emqx/pull/15294) LDAP認証と認可を強化しました。LDAP認可はJSON形式の拡張ACLルールをサポートし、LDAP認証はLDAPからACLルールを取得可能です。これらはクライアントのメタデータにキャッシュされ、追加LDAPクエリなしに認可が実行されます。

- [#15730](https://github.com/emqx/emqx/pull/15730) 認証結果に基づくクライアントIDの上書きをサポートしました。認証バックエンドが成功時に `clientid_override` 属性を返すと、元のクライアントIDが置き換えられます。

  以下のバックエンドが `clientid_override` をサポートします：

  - HTTP
  - JWT
  - LDAP
  - MongoDB
  - MySQL
  - Postgres
  - Redis

- [#15820](https://github.com/emqx/emqx/pull/15820) 設定 `authorization.no_match` のデフォルト値を `allow` から `deny` に変更し、より安全なデフォルトにしました。

#### クラスタリング

- [#15600](https://github.com/emqx/emqx/pull/15600) EMQXクラスターに説明ラベルを追加できる新設定 `cluster.description` を導入しました。この説明は `PUT /cluster` で更新可能で、`GET /cluster` APIで取得できます。

#### LLMベースのMQTTデータ処理

（以降の内容は省略）

- [#15467](https://github.com/emqx/emqx/pull/15467) AI Completion Providers向けのトランスポート設定オプションを公開しました。ユーザーは接続タイムアウトやAI Completion Providersへの最大接続数を設定できるようになりました。これにより、メッセージスループットが高くプロバイダーに負荷がかかっている場合の`checkout_timeout`エラーを防止できます。
- Flowデザイナーは[Google Geminiモデル](https://docs.mqttce.com/en/emqx/v6.0/flow-designer/gemini-node-quick-start.html)との統合をサポートしています。

- [#15631](https://github.com/emqx/emqx/pull/15631) AIプロバイダーで利用可能なすべてのモデルを一覧表示する新しいAPIエンドポイントを追加しました。
- [#15467](https://github.com/emqx/emqx/pull/15467) AI Completion Providers向けのトランスポートオプションを公開しました。これらのオプションにより、AI Completion Providerへの接続タイムアウトや最大接続数を設定できます。
- [#15724](https://github.com/emqx/emqx/pull/15724) AI Completion ProvidersおよびcompletionプロファイルでOpenAIの`response` APIを使用するための`openai_response`タイプを導入しました。

#### データ統合

- [#15418](https://github.com/emqx/emqx/pull/15418) EMQXはBigQueryとのデータ統合をサポートしました。

- [#15401](https://github.com/emqx/emqx/pull/15401) SnowflakeアクションにSnowpipe Streamingアップロードモードのサポートを追加しました。  
  *注：Snowpipe Streamingは現在* [*プレビュー機能*](https://docs.snowflake.com/en/release-notes/preview-features) *であり、AWS上にホストされたSnowflakeアカウントのみ利用可能です。*

- [#15387](https://github.com/emqx/emqx/pull/15387) Kinesis Producerコネクターとアクションのヘルスチェックにレート制限を追加し、AWS APIのクォータに準拠しクラスターの動作を改善しました。

  - `ListStreams`および`DescribeStream`へのヘルスチェック呼び出しは、それぞれコネクター単位で5回/秒および10回/秒に制限され、AWSのレート制限に合わせています。
  - 分散リミッターはクラスター内のコアノードによって調整され、これらの制限を一貫して適用します。
  - ヘルスチェックがスロットリングされたりタイムアウトした場合、コネクターやアクションは切断状態とせず、前回の状態を保持します。

  また、`resource_opts.health_check_interval_jitter`を新たに導入し、`resource_opts.health_check_interval`に一様ランダム遅延を加えることで、同一コネクター配下の複数アクションが同時にヘルスチェックを実行する確率を減らします。

- [#15176](https://github.com/emqx/emqx/pull/15176) GreptimeDBコネクタークライアントをアップグレードし、自動作成テーブルのデフォルトTTLを設定するオプションパラメータ`ttl`をサポートしました。

- [#15649](https://github.com/emqx/emqx/pull/15649) EMQXはAWS AlloyDB、CockroachDB、AWS Redshiftとのデータ統合をサポートしました。

- [#15635](https://github.com/emqx/emqx/pull/15635) RocketMQアクションに新しいテンプレートフィールド`key`と`tag`を追加し、メッセージのキーとタグのカスタマイズを可能にしました。また、`Produce Strategy`フィールドに新たな`key_dispatch`オプションを導入しました。

- [#15621](https://github.com/emqx/emqx/pull/15621) S3 Tablesコネクターの`access_key_id`および`secret_access_key`をオプション化しました。省略した場合、EMQXがデプロイされたEC2インスタンスのInstance Metadata Service v2 APIから取得します。

- [#15628](https://github.com/emqx/emqx/pull/15628) HStreamDBのデータ統合を削除しました。

- [#15544](https://github.com/emqx/emqx/pull/15544) Datalayers統合向けにArrow Flight SQL NIFドライバーのサポートを追加しました。

- [#15637](https://github.com/emqx/emqx/pull/15637) RabbitMQアクションでメッセージヘッダーおよびプロパティのテンプレート化をサポートしました。

- [#15864](https://github.com/emqx/emqx/pull/15864) 廃止された「Bridges V1」APIおよび設定スキーマを削除しました。`/bridges/*`以下のすべてのエンドポイントと`bridges`ルートキーの設定は利用できなくなりました。データ統合は完全に「Connectors/Actions/Sources」モデルへ移行しています。

- [#15583](https://github.com/emqx/emqx/pull/15583) `brod`クライアントをバージョン4.4.4に更新し、より広範なKafka APIをサポートしました。この更新は`JoinGroups` APIの`v0`～`v1`バージョンの非推奨対応を含みます。

#### Smart Data Hub

- [#15525](https://github.com/emqx/emqx/pull/15525) 使用中の内部スキーマの削除を防止しました。スキーマ検証やメッセージ変換で参照されているスキーマは、ランタイムエラーや設定不整合を避けるため削除できなくなりました。

#### Durable Storage

- [#15463](https://github.com/emqx/emqx/pull/15463) Durable StorageのRAM使用量とストレージ効率を改善しました。
  - RocksDBのメモリ使用量とストレージ性能を制御するため、以下の設定パラメータを導入しました：
    - `durable_storage.messages.rocksdb.write_buffer_size`：シャードごとのRocksDBメモリーテーブルサイズ
    - `durable_storage.messages.rocksdb.cache_size`：シャードごとのRocksDBブロックサイズ
    - `durable_storage.messages.rocksdb.max_open_files`：シャードごとのRocksDBが使用するファイルディスクリプタ数の上限
    - `durable_storage.messages.layout.wildcard_thresholds`：`wildcard_optimized_v2`ストレージレイアウトのワイルドカード閾値調整
  - さらに、保存メッセージのデフォルト`serialization_schema`を`asn1`に変更しました。

- [#16044](https://github.com/emqx/emqx/pull/16044) Durableセッションの設定項目の一部を削除または名称変更し、旧設定値は非推奨としました：

  - `durable_sessions.heartbeat_interval`は`durable_sessions.checkpoint_interval`に名称変更されました。
  - `durable_sessions.idle_poll_interval`および`durable_sessions.renew_streams_interval`は削除されました。セッションは完全にイベント駆動となっています。
  - `durable_sessions.session_gc_interval`および`durable_sessions.session_gc_batch_size`は廃止され削除されました。

#### CLI

- [#15399](https://github.com/emqx/emqx/pull/15399) `node_dump`ツールが現在のシステム設定をHOCON形式でエクスポートするようになりました。パスワードやシークレットなどの機密情報は自動的にマスクされます。

#### Namespace

- [#15841](https://github.com/emqx/emqx/pull/15841) ネームスペースセッションのセッション数更新頻度を改善しました。

  - 接続数が1000未満のネームスペースはオンデマンドでセッション数を更新します。
  - 1000以上のネームスペースは5秒ごとに更新します。

  バージョン6.0未満からのローリングアップグレード中は、内部トラッキングテーブルの変更によりセッション数が不整合に見える場合があります。これは想定内であり、クライアントがアップグレード済みノードに再接続するにつれてセッション数は徐々に安定し、全ノードが6.0以降になると正確になります。

#### Observability

- [#15594](https://github.com/emqx/emqx/pull/15594) クラスター全体のアクティブトレース数の最大値を制御する新設定`trace.max_traces`を導入しました。この制限は`emqx ctl trace`で管理されるノードローカルトレースには適用されません。

  また、トレース作成ごとの潜在的なatomリークを排除するためトレース実装を最適化しました。

- [#15556](https://github.com/emqx/emqx/pull/15556) 個々のトレースファイルの最大サイズを制限する新設定`trace.max_file_size`を導入しました。

- [#15650](https://github.com/emqx/emqx/pull/15650) トレースログの自動ローテーションを実装しました。

  トレースファイルサイズが`trace.max_file_size`を超えた場合、EMQXは以降のイベントをすべて破棄して`stderr`に意味不明な警告を出すのではなく、古いイベントの一部を破棄しつつ最新のイベントを保持します。

  これにより以下が含まれます：

  * EMQXはアクティブなトレースごとに複数のトレースログファイルを保持するようになりました。トレースディレクトリの構成も変更されています。
  * トレースAPIもこの挙動を反映するよう更新されました。ログストリームAPIは、遅いコンシューマによるストリームの陳腐化などの新たなエラーを返す場合があります。

- [#15904](https://github.com/emqx/emqx/pull/15904) トレースAPIを通じてトレース設定の閲覧および更新をサポートしました。

#### パフォーマンス

- [#15451](https://github.com/emqx/emqx/pull/15451) TCPリスナー向けの実験的な`socket`バックエンドを導入しました。これはメッセージ処理のレイテンシ削減と計算リソース使用量の低減を目的としています。`tcp_backend`リスナーオプションで有効化可能です。

#### ビルドとツール

- [#15484](https://github.com/emqx/emqx/pull/15484) ビルドシステムを[Elixir](https://elixir-lang.org/)の[Mix](https://hexdocs.pm/elixir/introduction-to-mix.html)に切り替え、すべてのパッケージでネイティブなElixirサポートを可能にしました。この変更により開発者ツールが向上し、必要に応じてElixir依存関係と統合でき、より強力なEMQXコンソールとして[IEx](https://hexdocs.pm/iex/IEx.html)シェルを利用可能になりました。

#### ライセンス

- [#15921](https://github.com/emqx/emqx/pull/15921) クラスター全体の最大トランザクション毎秒（TPS）に対するライセンスアラームを導入しました。
  - 各ノードは過去10秒間の送受信したMQTTメッセージ数の平均をTPSとして計算します。
  - クラスター全体のTPSは5秒ごとに集計されます。
  - 観測されたTPSがライセンス制限を超えるとアラームが発生します。
  - アラームはより高いTPS許容量のライセンスが適用されるまで継続します。

#### MQTT over QUIC

- [#15997](https://github.com/emqx/emqx/pull/15997) 環境変数`QUICER_SKIP_NIF_LOAD=1`を設定することでQUICスタックのロードを無効化する機能を追加しました。

### バグ修正

#### Core MQTT機能

- [#15396](https://github.com/emqx/emqx/pull/15396) 切断されたクライアントの共有サブスクライブに対する冗長なクリーンアップ処理を削除しました。これらの処理は切断数が多い場合にクラッシュしやすく、グローバルブローカー状態の不整合を引き起こす可能性がありました。

- [#15361](https://github.com/emqx/emqx/pull/15361) 不正（長さ不足）な`User-Property`ペアの解析時に発生していた`function_clause`エラーを修正しました。

- [#15783](https://github.com/emqx/emqx/pull/15783) 接続レート制限の変更がリスナー更新完了直後に即時反映されるようにしました。以前は内部リミッターの一部状態が設定変更の影響を直接受けず、バーストレートを増やした後でも実効レート制限が厳しく見えることがありました。

#### アクセス制御

- [#15489](https://github.com/emqx/emqx/pull/15489) シングルサインオン（SSO）設定におけるOIDC発行者URLの検証を修正しました。ポート番号を含む発行者URL（例：`https://xxxxxxxx:8443/webman/sso/.well-known/openid-configuration`）が`bad_port_number`エラーで拒否されていた問題を解消し、これらのURLをサポートしました。

#### ルールエンジン

- [#15569](https://github.com/emqx/emqx/pull/15569) Republishルールアクションで`direct_dispatch`テンプレートが空または非ブール値に解決された場合に失敗する問題を修正しました。この場合はデフォルト値`false`を使用します。

#### データ統合

- [#15522](https://github.com/emqx/emqx/pull/15522) Snowflakeコネクターで`username`未指定時に正常に起動しない問題を修正しました。
- [#15476](https://github.com/emqx/emqx/pull/15476) `emqx_connector_aggreg_delivery`のコールバック不足によるクラッシュを修正しました。これは集約モードアクション（例：Azure Blob Storage、Snowflake、S3 Tables）の配信プロセス状態を`gen_server:format_status/1`でフォーマットする際に発生していました。問題を解消し、より詳細な配信状態情報がログに記録されます。
- [#15394](https://github.com/emqx/emqx/pull/15394) アクションのメトリクスが予期しない非同期応答により不整合になる稀な競合状態を修正しました。
- [#15647](https://github.com/emqx/emqx/pull/15647) MongoDBコネクターで、設定されたMongoDBアカウントに`foo`コレクションの`find`権限がない場合に`Disconnected`とマークされる問題を修正しました。
- [#15603](https://github.com/emqx/emqx/pull/15603) MQTTブリッジで古い接続が`Connected`と表示され、自動再接続されない問題を修正しました。
- [#15383](https://github.com/emqx/emqx/pull/15383) MQTTブリッジの起動失敗時にトピックインデックステーブルが適切にクリーンアップされない可能性のあるリソースリークを修正しました。
- [#15786](https://github.com/emqx/emqx/pull/15786) RocketMQコネクターのプローブ時に発生する可能性のあるatomリークを修正しました。
- [#15806](https://github.com/emqx/emqx/pull/15806) Oracleアクション作成時のバリデーションを強化しました。まれに無効なSQL文を含むアクションが正常に追加されてしまう問題を修正しました。
- [#15848](https://github.com/emqx/emqx/pull/15848) Oracleコネクターのエラー報告を改善しました。コネクターが切断状態になる際、より具体的な理由をステータスに含め、診断を容易にしました。
- [#15693](https://github.com/emqx/emqx/pull/15693) Postgresベースのブリッジでリソースリークを修正しました。プール初期化時の競合条件により、コネクター削除時に接続プールが残る問題を解消し、適切にクリーンアップされるようにしました。
- [#15543](https://github.com/emqx/emqx/pull/15543) HTTPサーバーデータ統合で10MB以上の大きなペイロード送信時にHTTPリクエストが失敗する問題を修正しました。

#### Smart Data Hub

- [#15839](https://github.com/emqx/emqx/pull/15839) `map<_, _>`フィールドを含むProtobufスキーマのエンコード問題を修正しました。  
  以前は`map<string, string>`フィールドを含むスキーマで有効なペイロードのエンコードに失敗し、難解なランタイムエラーが発生していました。

  例スキーマ：

  ```protobuf
  syntax = "proto3";
  
  message test {
  map<string, string> args = 1;
  }
  ```

  例ルール：

  ```sql
  SELECT
  schema_encode('xxx', json_decode(payload), 'test') as protobuf_test
  FROM
  "t/#"
  ```

  エンコード失敗した例ペイロード：

  ```json
  {
  "args": {
  "env": "stag"
  }
  }
  ```

  以前の類似エラー：

  ```
  2025-06-17T06:59:22.725785+00:00 [warning] tag: RULE_SQL_EXEC, clientid: c_emqx, msg: SELECT_clause_exception, reason: {error,{gpb_type_error,{bad_unicode_string,[{value,env},{path,"test.args.key"}]}},[{'$schema_parser_xxx',mk_type_error,3,[{file,"$schema_parser_xxx.erl"},{line,437}]},{'$schema_parser_xxx','-v_map<string,string>/3-lc$^0/1-0-',3,[{file,"$schema_parser_xxx.erl"},{line,429}]},{'$schema_parser_xxx','v_map<string,string>',3,[{file,"$schema_parser_xxx.erl"},{line,429}]},{'$schema_parser_xxx',v_msg_test,3,[{file,"$schema_parser_xxx.erl"},{line,404}]},{'$schema_parser_xxx',encode_msg,3,[{file,"$schema_parser_xxx.erl"},{line,73}]},{emqx_schema_registry_serde,with_serde,2,[{file,"emqx_schema_registry_serde.erl"},{line,212}]}...
  ```

#### Observability

- [#15931](https://github.com/emqx/emqx/pull/15931) ノード起動時に発生することがある無害なエラーログの誤検知を修正しました：
    ```
    [error] Generic event handler emqx_alarm_handler crashed ...
    Reason: {aborted,{no_exists,[emqx_activated_alarm,runq_overload]}}
    ```

- [#15973](https://github.com/emqx/emqx/pull/15973) アラーム有効化のタイムアウトが特定条件下で接続プロセスをクラッシュさせるバグを修正しました。

#### MQTT over QUIC

- [#15614](https://github.com/emqx/emqx/pull/15614) QUICリスナーでTLSキーのログ出力（`SSLKEYLOGFILE`）が有効な場合、ハンドシェイク失敗時でもTLSキーをダンプするようにしました。

#### クラスター

- [#16021](https://github.com/emqx/emqx/pull/16021) 既存ノードが新しいクラスターに参加し、その後DSレプリカセットのメンバーとなる際にDS Raftバックエンドが正常に動作しないことがある問題を修正しました。

#### クラスターリンク

- [#15894](https://github.com/emqx/emqx/pull/15894) `GET /cluster/links`で無効化されたリンクが`inconsistent`ステータスで返されていた問題を修正し、現在は`disconnected`として返されます。

#### パフォーマンス

- [#15696](https://github.com/emqx/emqx/pull/15696) WebSocket（WS）およびWebSocket Secure（WSS）リスナーに接続レート制限を追加しました。  
  `max_conn_rate`および`max_conn_burst`設定が適用され、定義されたレートを超える接続は受け入れ時に即座に切断されます。これは既存のTCPリスナーの挙動と一致します。

  さらに、`max_connections`の挙動も更新されました。接続数が上限を超えた場合、WS/WSSリスナーはHTTPハンドシェイク前に接続を即座に閉じ、HTTP 429レスポンスを返す代わりにソケットを強制的に閉じます。

- [#15854](https://github.com/emqx/emqx/pull/15854) デフォルトの`active_n`値を`100`から`10`に下げ、特に小さなペイロードで高メッセージレート時のMQTTクライアントの応答性を改善しました。

  低い`active_n`はTCPレイヤーでより強いバックプレッシャーをかけ、デフォルトの`Receive-Maximum` 32よりも厳しくなります。これにより以下のような状況で効果があります：

  - クライアントプロセスが外部認可チェックでブロックされている場合
  - データ統合処理がメッセージ処理を遅延させている場合
  - システムが高負荷またはリソース制限に近い場合

- [#15981](https://github.com/emqx/emqx/pull/15981) 大量の監査ログクリーンアップ時にMnesiaトランザクションのブロッキングによる過剰なメモリ増加を防止しました。これにより監査ログのメンテナンス中のシステム安定性とメモリ効率が向上します。
