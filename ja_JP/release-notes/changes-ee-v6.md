# EMQX Enterprise Version 6

## 6.0.5

*リリース日: 2026-12-04*

### 概要

EMQX Enterprise 6.0.5 では、アイドル状態の MQTT 接続のメモリ使用量を削減し、耐久セッションの復旧を改善し、古いリリースからのローリングアップグレード時のノード退避を復元しました。また、ノードローカルのピン留めプラグインと Ubuntu 26.04 パッケージを追加しています。アップグレード前に、ネームスペース付きシークレット、Datalayers の TLS 設定、およびページネーションカーソルを保存する API クライアントを確認してください。

### アップグレードノート

- [#20287](https://github.com/emqx/emqx/pull/20287) ネームスペース付きシークレットフィールド内の `file://` 参照を、ネームスペースの更新またはインポート前にシークレット値に置き換えます。既存の参照があると、コネクター、アクション、ソースの更新が妨げられます。拒否されたリクエストは HTTP 400 を返し、該当フィールドを示します。

- [#20225](https://github.com/emqx/emqx/pull/20225) アップグレード後にクライアントリストとトレースログの読み取りを再起動します。`GET /clients_v2` の `cursor` と `GET /trace/{name}/log` の `position` は新しい形式を使用します。アップグレード前の値を使うと HTTP 400 が返されます。`cursor` または `position` パラメータなしでリクエストを再試行してください。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#20058](https://github.com/emqx/emqx/pull/20058) Datalayers コネクターで空でないデータベース名を指定してください。Arrow Flight ドライバーで TLS を使用する場合は、PEM CA ファイルを提供し `verify_peer` を使用します。ドライバーは `verify_none` を拒否し、クライアント証明書、管理証明書、SNI 無効化をサポートしません。デフォルトの `influxdb_v1` ドライバーは従来の TLS 動作を維持します。

- [#19254](https://github.com/emqx/emqx/pull/19254) [#19294](https://github.com/emqx/emqx/pull/19294) `GET /api/v5/configs` からのプレーンテキスト設定エクスポートにグローバル管理者アカウントを使用します。マスクされた JSON エクスポートは変更ありません。ビューアはバックアップファイルを一覧表示できますが、ダウンロードには管理者権限が必要です。

- [#19882](https://github.com/emqx/emqx/pull/19882) ルール SQL の `jq` 関数は `env` と `$ENV` に対して空のオブジェクトを返すようになりました。プロセス環境変数を読むルールを更新してください。

- [#19694](https://github.com/emqx/emqx/pull/19694) [#20146](https://github.com/emqx/emqx/pull/20146) 古い HTTP または WebSocket サービスとの統合を確認してください。HTTP クライアントはレスポンスヘッダーとフレームの制限を強制します。REST API は最大 100 個のクエリパラメータを受け入れます。インバウンドリクエストでは、HTTP/2 ストリームはデコード済みヘッダーが 32 KB を超えるとリセットされ、HTTP/1.1 ヘッダーラインが 100 行を超えると 431 を返し、1 パートで 2,048 バイトを超える不完全なマルチパートヘッダーは拒否されます。完全なマルチパートヘッダーはより大きくても構いません。

- [#20191](https://github.com/emqx/emqx/pull/20191) `plugins.install_dir` の変更にはノードの再起動が必要になりました。設定ファイルか `EMQX_PLUGINS__INSTALL_DIR` でディレクトリを設定してください。

### 強化点

#### メモリ、ストレージ、スループット

- [#19247](https://github.com/emqx/emqx/pull/19247) [#19860](https://github.com/emqx/emqx/pull/19860) アイドル MQTT 接続は `mqtt.idle_timeout` の半分経過後にハイバネートし、3～15秒の範囲に制限されます。接続はレートリミッター状態をオンデマンドで割り当て、共通設定を共有するため、レート制限設定時に接続ごとに約 0.5 KB を節約します。

- [#19751](https://github.com/emqx/emqx/pull/19751) [#19824](https://github.com/emqx/emqx/pull/19824) [#20223](https://github.com/emqx/emqx/pull/20223) 定期的なグローバルガベージコレクションはデフォルトで 15 分ごとに実行されます。各スイープは作業を分散し、サービス停止時に停止します。無効化するには `node.global_gc_interval = disabled` を設定してノードを再起動してください。

- [#19763](https://github.com/emqx/emqx/pull/19763) [#19787](https://github.com/emqx/emqx/pull/19787) 起動時のメモリ使用量を約 1.5 MB 削減し、小さな読み取り後に過大なソケットバッファが保持するメモリを減らしました。デフォルトの Erlang 分散およびクラスター RPC ソケットバッファは 1088 KiB になりました。

- [#19556](https://github.com/emqx/emqx/pull/19556) [#20106](https://github.com/emqx/emqx/pull/20106) 高頻度のサブスクリプション変更時の SUBSCRIBE レイテンシを削減しました。レプリカントノードは切断されたクライアントをバッチでレジストリから削除し、コアノードへの往復が遅い場合にクライアントがより早く再接続できるようにします。

- [#19624](https://github.com/emqx/emqx/pull/19624) [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) 耐久ストレージはトランザクションごとの操作数を制限し、書き込みキューが設定上限を超えると古いトランザクションを破棄します。耐久セッションはトランザクション競合の追跡に使うメモリを削減し、QoS 2 パブリッシュ処理時に冗長なストレージ操作をスキップします。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのコンシューマは再生開始や再開時に保持期間外のレコードをスキップし、保存済みのアックを保持します。

#### プラグインとデプロイメント

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` を設定して特定ノードで事前インストール済みプラグインのバージョンを実行できます。展開済みパッケージは `plugins.install_dir` に存在する必要があります。ノードはクラスタ全体のプラグイン状態に関係なく起動時に開始します。API は `pinned` と報告し、ローカル CLI でライフサイクルを制御します。クラスタ内で異なるバージョンを実行する場合は互換性が必要です。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しい `plugin_api` スコープは API キーとダッシュボードユーザーにプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、設定、ライフサイクル操作は引き続き `system` スコープが必要です。

- [#19931](https://github.com/emqx/emqx/pull/19931) プラグインがパブリッシュフックでメッセージの永続化を報告するための `emqx_message:mark_persisted/1` を追加しました。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04 パッケージを追加しました。Debian パッケージは `procps`、`adduser`、`awk` への依存関係を宣言します。

### バグ修正

#### MQTT、セッション、ルーティング

- [#18438](https://github.com/emqx/emqx/pull/18438) [#19174](https://github.com/emqx/emqx/pull/19174) [#20103](https://github.com/emqx/emqx/pull/20103) [#20170](https://github.com/emqx/emqx/pull/20170) [#20210](https://github.com/emqx/emqx/pull/20210) MQTT パケットサイズチェックに固定ヘッダーを含め、クライアントの最大サイズと同じサイズの送信パケットを許可します。`parse_unit = frame` の場合、TCP/TLS リスナーは CONNECT ボディのバッファリング前に `mqtt.max_connect_packet_size` を強制します。CONNECT 後の過大パケットは `frame_too_large` とカウントされます。パーサは 4 バイト超の Remaining Length を拒否します。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20229](https://github.com/emqx/emqx/pull/20229) サブスクライバーの最大パケットサイズを超えるメッセージ破棄後も、後続の QoS 1 と QoS 2 配信を許可します。MQTT 3.x クライアントが過大パケットを送信しても、サブスクリプションや保留メッセージを含む永続セッションは維持されます。

- [#19511](https://github.com/emqx/emqx/pull/19511) [#20283](https://github.com/emqx/emqx/pull/20283) EMQX は同一接続上に DISCONNECT 後の追加パケットや解析不能バイトがあっても正常に DISCONNECT を完了し、後続データを無視します。

- [#19737](https://github.com/emqx/emqx/pull/19737) [#20056](https://github.com/emqx/emqx/pull/20056) トピックフィルターを共有するサブスクライバーへの配信問題を修正しました。ルーティングスキーマ v3 では、共有サブスクリプショングループはクラスタを離れたノードのメンバーを削除します。

- [#20143](https://github.com/emqx/emqx/pull/20143) [#19612](https://github.com/emqx/emqx/pull/19612) ノード再起動直後に接続するクライアントの信頼性の高いセッションテイクオーバーを復元しました。MQTT 5.0 は再認証中のインメモリセッションテイクオーバー時に Will Delay ルールも適用します。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#19899](https://github.com/emqx/emqx/pull/19899) リテイナーの配信およびパブリッシュレート制限のランタイム変更は即時反映されます。遅延パブリッシュが意図的に保持された時間は遅いサブスクリプション統計から除外されます。

- [#19412](https://github.com/emqx/emqx/pull/19412) [#19703](https://github.com/emqx/emqx/pull/19703) [#20085](https://github.com/emqx/emqx/pull/20085) Sparkplug B メトリックエイリアスのトピックマウントポイントと、ノードデータがデバイスバーストメッセージ前に到着する場合の修正。大きなバーストメッセージはペイロード全体のデコード不要になりました。

#### 耐久セッションとメッセージキュー

- [#19304](https://github.com/emqx/emqx/pull/19304) ネットワーク分断時の耐久セッションのテイクオーバー、終了、期限切れを修正。期限切れタイマーはリトライし、セッション所有権を尊重します。切断済みセッションは正しい `awaiting_rel_cnt` を報告します。耐久ストレージはスラブ破棄後にディスクスペースを解放し、再起動不要になりました。

- [#19572](https://github.com/emqx/emqx/pull/19572) [#19621](https://github.com/emqx/emqx/pull/19621) [#19652](https://github.com/emqx/emqx/pull/19652) 耐久セッションはコミットタイムアウトや非同期チェックポイント失敗から復旧します。チェックポイントタイマーはセッション間の負荷を分散します。

- [#19211](https://github.com/emqx/emqx/pull/19211) [#19259](https://github.com/emqx/emqx/pull/19259) [#19264](https://github.com/emqx/emqx/pull/19264) 最終値キューや件数・サイズ制限付きキューの期限切れレコードのガベージコレクションを修正。コンシューマは再起動後に配信を再開し、ストレージサブスクリプション復元中に到着したアックを受け入れます。

- [#19753](https://github.com/emqx/emqx/pull/19753) [#19943](https://github.com/emqx/emqx/pull/19943) REST API からオフライン耐久セッションをキックできなかった問題を修正。耐久ストレージトランザクションリーダー停止時の過剰ログも削減。

#### リスナー、ゲートウェイ、クラスターリンク

- [#19581](https://github.com/emqx/emqx/pull/19581) [#20285](https://github.com/emqx/emqx/pull/20285) 古いノードからのローリングアップグレード時のノード退避を復元（6.0.0～6.0.3 含む）。退避後のセッションキックや置換時のクラッシュレポートは発生しません。

- [#19556](https://github.com/emqx/emqx/pull/19556) 一時的な障害後の etcd クラスター検出を修正。ノードはバックオフ付きで再接続し、再登録します。

- [#19190](https://github.com/emqx/emqx/pull/19190) [#19600](https://github.com/emqx/emqx/pull/19600) ソケットバックエンドを使う TCP リスナーはリスニングソケットに受信・送信バッファサイズと `nodelay` を適用。リスナーシャットダウンカウンターは早期クローズとアクセスルール拒否を区別。IPv6 専用、ソケットチューニング、PROXY プロトコルヘッダー処理を修正。TLS 終端プロキシ背後のリスナーは PROXY v2 ヘッダーのクライアント証明書情報を使用。

- [#19632](https://github.com/emqx/emqx/pull/19632) [#19674](https://github.com/emqx/emqx/pull/19674) [#19679](https://github.com/emqx/emqx/pull/19679) [#19641](https://github.com/emqx/emqx/pull/19641) WSS リスナーは `ssl_options.handshake_timeout` を尊重。CLI はランタイム変更後の WS/WSS 接続制限を報告。WebSocket 終端が部分 MQTT パケットで終わる場合でも MQTT over WebSocket はパケット順序を保持。

- [#20259](https://github.com/emqx/emqx/pull/20259) CoAP は新しい UDP ダウンリンクアドレスのクライアント ID とトークン検証まで現在のアドレスを保持。DTLS セッションがクライアントを再開すると認可属性を保持し、初回に証明書を使った場合は同じ証明書を提示する必要あり。MQTT-SN スリーピングクライアントは新しいアドレスから起床時に ACL を保持。

- [#20317](https://github.com/emqx/emqx/pull/20317) CoAP クライアントがクライアント ID とトークンで新しい DTLS セッション上でセッションを再開すると、ゲートウェイクライアントリストに残り接続数に含まれます。`GET /gateways/coap/clients/{clientid}` はクライアントを返します。

- [#19059](https://github.com/emqx/emqx/pull/19059) [#19855](https://github.com/emqx/emqx/pull/19855) [#19741](https://github.com/emqx/emqx/pull/19741) STOMP、NATS、JT/T 808、GB/T 32960 ゲートウェイのフレーム制限と断片化フレーム処理を修正。STOMP はハートビート後のフレームを処理し、トランザクション使用を制限し、コミット時にリクエストされたレシートを返します。NATS は制御ラインとペイロードに別々の制限を適用。LwM2M は再登録時にクライアント識別をチェック。

- [#19582](https://github.com/emqx/emqx/pull/19582) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SN は QoS -1 パブリッシュに認証とパブリッシュ認可を適用。フックとログは正しい接続拒否理由を報告。

- [#19742](https://github.com/emqx/emqx/pull/19742) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20284](https://github.com/emqx/emqx/pull/20284) ゲートウェイ WebSocket キープアライブはプロトコルパケットをカウント。WebSocket ゲートウェイは省略されたオプションのサブプロトコルを受け入れ、要求されたサブプロトコルのみ返します。OCPP は要求なしで 1.6 をデフォルト。ゲートウェイはライセンス拒否をクリーンに報告し、制限回復時に再接続を許可。予期しない MQTT テキストフレームと OCPP バイナリフレームはデバッグレベルでログ。

- [#19139](https://github.com/emqx/emqx/pull/19139) [#19885](https://github.com/emqx/emqx/pull/19885) [#19931](https://github.com/emqx/emqx/pull/19931) [#20250](https://github.com/emqx/emqx/pull/20250) クラスターリンクは MQTT PING でリモートブローカーをプローブし、設定された QoS 再送間隔を尊重し、レプリケーション操作タイプを検証。リンクは MQTT プロパティとパブリッシャー識別属性を転送。プラグインローカルヘッダーは発生元クラスターに留まる。

- [#19990](https://github.com/emqx/emqx/pull/19990) [#20150](https://github.com/emqx/emqx/pull/20150) [#20205](https://github.com/emqx/emqx/pull/20205) クラスター RPC 認証改善を含む `gen_rpc` 4.0.4 に更新。ワイヤフォーマットは変更なし。

#### データ統合

- [#19117](https://github.com/emqx/emqx/pull/19117) [#19122](https://github.com/emqx/emqx/pull/19122) [#19885](https://github.com/emqx/emqx/pull/19885) MQTT アクションは接続障害時にメッセージをバッファリング。コネクターのヘルスチェックはリモートブローカーの PINGRESP を待ち、QoS 再送は設定された `retry_interval` を使用。

- [#19222](https://github.com/emqx/emqx/pull/19222) [#19249](https://github.com/emqx/emqx/pull/19249) [#19363](https://github.com/emqx/emqx/pull/19363) [#19386](https://github.com/emqx/emqx/pull/19386) Pulsar、MongoDB、Redis、PostgreSQL、Couchbase 統合はヘルスチェックに `resource_opts.health_check_timeout` を尊重。

- [#19619](https://github.com/emqx/emqx/pull/19619) [#19261](https://github.com/emqx/emqx/pull/19261) [#20060](https://github.com/emqx/emqx/pull/20060) HTTP アクションはアクションバッファに回復可能なレスポンスを返し、`resume_interval` と `request_ttl` でリトライを制御。HTTP ベースのコネクター、認証器、認可器は TCP キープアライブを有効化。HTTP アクションと GCP Pub/Sub プロデューサーは負荷下で一時的なソケットエラーをリトライ。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) Datalayers Arrow Flight コネクターはタイムアウトやソケット終了後にインフライトリクエストを解放。アクションは Datalayers クライアントプロセスクラッシュ時も削除可能。データベース選択エラーはデータベース名を特定。

- [#19287](https://github.com/emqx/emqx/pull/19287) [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) GreptimeDB は他のポイント検証失敗時も有効なポイントをバッチで書き込み。書き込みテンプレートの文字列補間と整数サフィックス処理を修正。型付きタグは単一プレースホルダー後にリテラル `i` または `u` サフィックスを指定。既存タグ列の型が誤っている場合は新しいメジャーメントに書き込み、GreptimeDB が意図した型で作成。

- [#19364](https://github.com/emqx/emqx/pull/19364) [#19870](https://github.com/emqx/emqx/pull/19870) PostgreSQL アクションはテーブルヘルスチェック後にトランザクションを開いたままにする問題を修正。プリペアドステートメント無効時の障害時にバッファリングメッセージを失わないように。

- [#19650](https://github.com/emqx/emqx/pull/19650) Oracle、PostgreSQL 系、Cassandra、Datalayers Arrow Flight アクションは再接続コールバックをクリーンアップ。Oracle ワーカーは削除済みアクションの SQL を再生せずに現在の SQL テンプレートを検証。

- [#19663](https://github.com/emqx/emqx/pull/19663) [#19845](https://github.com/emqx/emqx/pull/19845) MongoDB 認証、認可、データ統合は接続再利用時に `overflow_ttl` と `overflow_check_period` を尊重。MongoDB アクション追加時の冗長ヘルスチェック増加を防止。

- [#20037](https://github.com/emqx/emqx/pull/20037) Redis アクションは一時的な接続、リダイレクト、サーバーエラーをリトライ。Redis 認証タイムアウトはコネクター回復中のバッファリングを許可。

- [#19910](https://github.com/emqx/emqx/pull/19910) [#19995](https://github.com/emqx/emqx/pull/19995) RabbitMQ は設定されたハートビート間隔を使用し、サーバーがサブスクリプションをキャンセルした後にソースを再サブスクライブ。

- [#19647](https://github.com/emqx/emqx/pull/19647) [#19664](https://github.com/emqx/emqx/pull/19664) [#19777](https://github.com/emqx/emqx/pull/19777) [#19670](https://github.com/emqx/emqx/pull/19670) S3 Direct Upload は設定されたカスタム HTTP ヘッダーを送信。RocketMQ アクションの削除と再作成は以前のプロデューサーオプションをクリア。コネクター共有の Tablestore アクションは他のアクション追加時も書き込み継続。

- [#19888](https://github.com/emqx/emqx/pull/19888) [#20003](https://github.com/emqx/emqx/pull/20003) [#20096](https://github.com/emqx/emqx/pull/20096) コネクターチャンネルは登録成功後に再試行を停止。データ統合の再起動はソース、アクション、コネクター接続をクリーンアップ。Kafka と Pulsar のプロデューサーアクションは非同期クエリモードでフォールバックアクションを呼び出し。

- [#19803](https://github.com/emqx/emqx/pull/19803) [#19934](https://github.com/emqx/emqx/pull/19934) GCP Pub/Sub プロデューサーはログとトレースからリクエストボディをマスク。バッファーワーカーはリクエスト期限切れ後に到着した返信の繰り返しログをスロットル。

#### アクセス制御、設定、プラグイン

- [#20190](https://github.com/emqx/emqx/pull/20190) [#19520](https://github.com/emqx/emqx/pull/19520) ダッシュボード LDAP シングルサインオンと LDAP バインド認証器は空パスワードを誤ったパスワードとして扱います。認証器はバインドエラーをログに記録しません。LDAP SSO バックエンドの繰り返し削除は HTTP 404 を返し、バックエンドは再作成可能。

- [#20246](https://github.com/emqx/emqx/pull/20246) HTTP 認証と認可はプレースホルダー置換後にドットセグメントを含む URL パスを拒否します。設定済み URL からこれらのセグメントを削除してください。認証は次の認証器に進み、認可はアクションを拒否します。

- [#19660](https://github.com/emqx/emqx/pull/19660) [#19689](https://github.com/emqx/emqx/pull/19689) Message Queues、ログ、ダッシュボード、コネクターアドレス、メッセージ変換の部分的設定マージを修正。TLS 暗号スイート省略は設定済みリストを保持し、リスナー設定のマージは削除済みデフォルトリスナーを保持。

- [#19823](https://github.com/emqx/emqx/pull/19823) 設定検証は InfluxDB、GreptimeDB、Datalayers アクションの操作キー・値の欠落と `write_syntax` 欠落を特定。

- [#19034](https://github.com/emqx/emqx/pull/19034) [#19339](https://github.com/emqx/emqx/pull/19339) [#19358](https://github.com/emqx/emqx/pull/19358) [#19373](https://github.com/emqx/emqx/pull/19373) プラグインのインストールとロードを改善。EMQX が既に提供するアプリケーションをバンドルするパッケージも含む。クラスター同期は要求されたプラグインバージョンを維持。ノード起動はローカルオーバーライドがあってもクラスタ全体のプラグイン状態を保持。

- [#19391](https://github.com/emqx/emqx/pull/19391) [#19700](https://github.com/emqx/emqx/pull/19700) アップロード拒否時は競合する読み込み済みバージョンを表示。部分的クラスターアップロード後のエラーは受け入れたノードを列挙。クラスター全体削除で削除可能。

- [#19433](https://github.com/emqx/emqx/pull/19433) [#19448](https://github.com/emqx/emqx/pull/19448) プラグインと protobuf バンドルアップロード API は HTTP 400 と `BAD_FORM_DATA` を返し、期待されるフォームフィールドを示す。

- [#19702](https://github.com/emqx/emqx/pull/19702) 明示的な `cacertfile` がないアウトバウンド HTTP コネクターで使用されるバンドル済み Mozilla CA トラストストアを更新。特定のトラストアンカーが必要なサービスは明示的な CA ファイルを設定。

#### 管理、診断、ランタイム

- [#19435](https://github.com/emqx/emqx/pull/19435) [#19565](https://github.com/emqx/emqx/pull/19565) [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) ダッシュボードと REST API は認証失敗時と CORS 有効時に有効な HTTP/2 レスポンスを返します。破損した Authorization ヘッダーは HTTP 401。内部エラー応答とログはリクエスト値をマスク。既存 API パスの未対応メソッドは HTTP 405 と `Allow` ヘッダーを返します。

- [#19560](https://github.com/emqx/emqx/pull/19560) [#19877](https://github.com/emqx/emqx/pull/19877) [#20296](https://github.com/emqx/emqx/pull/20296) `payload_encode = hidden` のログフォーマットを修正し、トレースペイロード制限が無制限の場合に完全なペイロードを復元。空のシークレットは API 応答とログで設定済み認証情報と区別可能。

- [#19269](https://github.com/emqx/emqx/pull/19269) [#19441](https://github.com/emqx/emqx/pull/19441) [#19897](https://github.com/emqx/emqx/pull/19897) 設定リロード、ネームスペースロード、リスナー検索、トピックルート、ライセンス情報の非 ASCII 名の CLI 出力を修正。クライアント一覧と排他サブスクリプションは同時変更に耐性。

- [#19616](https://github.com/emqx/emqx/pull/19616) [#19618](https://github.com/emqx/emqx/pull/19618) [#19895](https://github.com/emqx/emqx/pull/19895) ライセンス監視はライセンス再取得時に回復。バックアップエクスポートは誤警告を回避し、生成ファイル名を監査ログに記録。

- [#19967](https://github.com/emqx/emqx/pull/19967) [#20125](https://github.com/emqx/emqx/pull/20125) [#20232](https://github.com/emqx/emqx/pull/20232) QUIC を quicer 0.4.13、Erlang/OTP を 27.3.4.2-11 に更新。HTTP クライアントのメモリ増加問題を修正し、外部ターム検証を改善。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) `emqx start` は既に起動中のノードを検出。`emqx ertspath` は呼び出し元環境の `ERTS_DIR` 不要で Erlang ランタイムディレクトリを表示。

## 6.0.4

*リリース日: 2026-09-30*

EMQX 6.0.4 へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### コア MQTT 機能

- [#18974](https://github.com/emqx/emqx/pull/18974) `mqtt.max_connect_user_properties` を追加。CONNECT プロパティと Will プロパティで受け入れる MQTT v5 ユーザープロパティペアの数を制限。デフォルトは 100。制限無効化は `infinity`。

- [#19096](https://github.com/emqx/emqx/pull/19096) `mqtt.max_connect_packet_size` 設定を追加。CONNECT パケットサイズを制限し、`mqtt.max_packet_size` に加えて適用。超過時はクライアント接続を切断し、リスナーシャットダウンカウンター `connect_packet_too_large` を増加。デフォルトは `1MB`。

- [#19126](https://github.com/emqx/emqx/pull/19126) パブリッシュフックがメッセージ永続化成功を報告可能に。プラグインが永続化を報告すると、HTTP パブリッシュ API はマッチするサブスクリプションがなくてもメッセージ ID と共に HTTP 200 を返す。

#### アクセス制御

- [#17732](https://github.com/emqx/emqx/pull/17732) API キー作成・更新エンドポイントに `namespace` フィールドを追加。オペレーターは `role` 文字列内にネームスペースをエンコードする必要がなくなった（既存の `ns:<namespace>::<role>` 形式は引き続き有効）。両方指定時は一致が必要。

- [#17813](https://github.com/emqx/emqx/pull/17813) ダッシュボードユーザーと API キーのスコープリストは、特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他スコープの混在を拒否。特権スコープは管理者相当の権限を持つため、制限付きスコープと混在させる意味がない。特権専用か非特権専用のいずれかを使用。既存の混在レコードは次回更新まで動作し、更新時は分割が必要。

- [#17855](https://github.com/emqx/emqx/pull/17855) ネームスペーススコープのダッシュボード管理者は自ネームスペース内の API キーを作成、一覧、読み取り、更新、削除可能。グローバル API キーや他ネームスペースのキーは作成不可で、他ネームスペースの API キーは非表示。

#### データ統合

- [#17933](https://github.com/emqx/emqx/pull/17933) RabbitMQ コネクターはマルチノード `servers` リスト（例: `rmq1:5672,rmq2:5672`）をサポート。接続時フェイルオーバーとプール開始オフセット回転を実装。未設定時は既存の `server` と `port` 設定もサポート。

- [#17944](https://github.com/emqx/emqx/pull/17944) HTTP コネクターと HTTP 認証・認可に OAuth2 クライアントクレデンシャル認証を追加。トークンエンドポイントからアクセストークンを取得・更新し、アウトバウンドリクエストに Bearer 認証ヘッダーとして追加。トークン取得失敗時はコネクターのヘルスチェックが `disconnected` を報告。OAuth2 と `Authorization` ヘッダーの両方指定は拒否。クライアント ID とシークレットはトークンリクエストボディのフォームフィールドで送信。HTTP Basic 認証ヘッダーは非対応。

- [#18014](https://github.com/emqx/emqx/pull/18014) Datalayers Arrow Flight コネクターはプリペアドステートメントを自動再構築。サーバーがプリペアドステートメントを失った場合、クライアントは再作成し書き込みを再試行。

- [#18042](https://github.com/emqx/emqx/pull/18042) DynamoDB コネクターに AWS IAM ロール認証を追加。アクセスキー ID とシークレットアクセスキーが省略されると、ECS タスクロールや EC2 インスタンスメタデータから一時認証情報を取得し、有効期限前に更新。

- [#18081](https://github.com/emqx/emqx/pull/18081) Snowflake Streaming アクションのレジリエンスを改善。チャネル内部状態が同期外れになった場合、失敗した行をリトライし、手動介入なしでチャネル再オープンを試行。

- [#18085](https://github.com/emqx/emqx/pull/18085) Kafka、Confluent、Azure Event Hubs プロデューサーに新設定追加：

  - `max_batch_age`（アクション）：バッファ内のメッセージがこの期間を超えると破棄。`dropped.expired` メトリックにカウント。デフォルトは `infinity`。
  - `max_retries`（アクション）：リトライ失敗回数がこれを超えるとバッチ破棄。`failed` メトリックにカウント。リトライカウンターは明示的なエラー応答時のみ増加。デフォルトは `infinity`。
  - `reconnect_delay`（アクション）：接続喪失後の再接続遅延。デフォルトは `2s`。
  - `request_timeout`（コネクター）：Kafka からの応答待ち時間。デフォルトは `30s`。

  Kafka クライアントライブラリアップグレード（wolff 4.2.1）でメモリモードバッファの `max_linger_time` サポートを復活。小バッチは最大 `max_linger_time` 待機し、リクエスト率を低減。満杯バッチは遅延なしで送信。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリで JSON Schema draft 2019-09 と 2020-12 をサポート。

- [#18137](https://github.com/emqx/emqx/pull/18137) GCP Pub/Sub プロデューサーとコンシューマーは完全修飾トピックパス（`projects/<project-id>/topics/<topic-name>`）をトピック設定で受け入れ可能に。サービスアカウントのプロジェクト外のトピックにパブリッシュやコンシュームが可能。ベアトピック名は従来通りサービスアカウントのプロジェクトに解決。コンシューマーはサブスクリプションをサービスアカウントのプロジェクトに作成。

- [#18515](https://github.com/emqx/emqx/pull/18515) Azure Blob Storage アクションの `blob` テンプレートフィールドは Aggregated S3 アクションの `key` フィールドと同じスキーマ検証を使用し、許可されたバインディングのみを許可。

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event Hubs コネクターに IPv6 サポートを追加。

  - `bootstrap_hosts` で角括弧付き IPv6 アドレス（例 `[::1]:9092`）に接続可能。
  - IPv6 のみ解決するホスト名や IPv6 アドレスを広告するブローカーに接続可能。
  - 新しい `socket_opts.ip_family` オプションで IP アドレスファミリを選択。デフォルト `auto` は IPv4 優先後 IPv6。`ipv6` は IPv6 のみ、`ipv4` は IPv4 のみ。

  Kafka クライアントライブラリのアップグレードで SASL 再認証中の同期プロデュースタイムアウトを修正。

#### プラグイン

- [#18012](https://github.com/emqx/emqx/pull/18012) EMQX REST API 経由の同期 MQTT リクエスト/レスポンスフロー用プラグイン `emqx_sync_request` を追加。ノードローカル CLI 診断も提供。

#### 可観測性

- [#17712](https://github.com/emqx/emqx/pull/17712) オペレーター向け診断モジュール `emqx_session_tool` を追加。リモートコンソールから呼び出し可能。`emqx_session_tool:top_by(mqueue_len)` などで多接続クラスタのトップ K セッションを効率的に取得。チャネルレジストリをストリームし、バウンデッドトップ K 結果を保持し、接続プロセスメッセージングなしでセッションメトリックを読み取る。`emqx_session_tool:cluster_top_by/1` は全ノード集計。

- [#18528](https://github.com/emqx/emqx/pull/18528) OpenTelemetry 統合エクスポーターエンドポイントはスキームと明示的ポートを含む有効な URL である必要あり。サポートされるスキームは `http` と `https`。

#### パフォーマンス

- [#18185](https://github.com/emqx/emqx/pull/18185) サブスクリプション HTTP API の深いページクエリを改善。各ターゲットノードでメモリ内サブスクリプション行を集約し、ページネーションごとに RPC を呼ばない。

- [#18229](https://github.com/emqx/emqx/pull/18229) データ統合送信パスの CPU オーバーヘッドを削減。アクションやソースでないリソース経由のメッセージでエラーストリングを生成しなくなり、高負荷時の長スケジューラ警告を回避。

- [#19240](https://github.com/emqx/emqx/pull/19240) MQTT PUBLISH 受信時の一時メモリ割り当てを削減。パケット検証動作は変更なし。

#### デプロイメント

- [#18037](https://github.com/emqx/emqx/pull/18037) Enterprise Linux 10（RHEL 10、Rocky Linux 10 など互換ディストリビューション）パッケージを追加。

- [#18127](https://github.com/emqx/emqx/pull/18127) macOS 26（Tahoe）パッケージのリリースを開始。

### バグ修正

#### セキュリティ

- [#16389](https://github.com/emqx/emqx/pull/16389) OAuth2 `client_secret` が認証、認可、ゲートウェイ、HTTP コネクターの設定読み取り API で平文で返される問題を修正。API 応答でマスクされ、マスク済み値の再送信は既存シークレットを保持。

- [#17644](https://github.com/emqx/emqx/pull/17644) `plain` パスワードハッシュアルゴリズムが大文字小文字違いのみのパスワードを認証時に受け入れる問題を修正。

- [#17653](https://github.com/emqx/emqx/pull/17653) Prometheus 設定 API がプッシュゲートウェイヘッダーの `Authorization` 値を返す問題を修正。API はこれらの値をマスク。

- [#17654](https://github.com/emqx/emqx/pull/17654) `POST /authentication` で作成した認証器の設定応答が JWT HMAC シークレット、HTTP `Authorization` ヘッダー、リクエストボディパスワードなどのプロバイダーシークレットをマスクせず返す問題を修正。作成応答は一覧・取得エンドポイントと同様にマスク。

- [#17657](https://github.com/emqx/emqx/pull/17657) 生の `authorization` と `cookie` ヘッダーがプラグイン API コールバックに転送される問題を修正。これらの認証情報ヘッダーはプラグインコードに届く前にマスク。

- [#17739](https://github.com/emqx/emqx/pull/17739) ログ、トレース、監査記録の機微データマスキングを改善。

- [#17765](https://github.com/emqx/emqx/pull/17765) 複数のゲートウェイブローカーパスで認可チェック漏れを修正。

  MQTT-SN メッセージパブリッシュ、JT808 上流パブリッシュと自動ダウンリンクサブスクライブ、GBT32960 上流パブリッシュと自動ダウンリンクサブスクライブ、OCPP 上流パブリッシュと自動ダウンリンクサブスクライブはパブリッシュやサブスクライブ前に認可をチェック。

- [#17787](https://github.com/emqx/emqx/pull/17787) HTTP コネクターの `ehttpc` ワーカーがリクエスト中に殺された際のエラーログにリクエストヘッダーが含まれる問題を修正。呼び出し引数はログ前に破棄。

- [#17790](https://github.com/emqx/emqx/pull/17790) TOTP 共有シークレットを `dashboard_login_failed` サーバーログに書き込まないように修正。初回 MFA 設定時に含まれていた。

- [#17791](https://github.com/emqx/emqx/pull/17791) JWT HMAC キーバイトが設定更新時の `cluster_rpc_apply_result` と `cluster_rpc_apply_ok` のデバッグログに表示される問題を修正。内部 JWK レコード形状を認識し、ログ前にプレースホルダーに置換。`jwk` フィールドも機微扱い。

- [#17853](https://github.com/emqx/emqx/pull/17853) コネクターのデバッグログで機微 HTTP リクエストヘッダーをマスク。`x-api-key`、`x-auth-token`、`api-key`、`cookie` はコネクター状態でシークレットとして保存され、トレース/デバッグレベルで出力されない。共有ヘッダーマスキングヘルパーは iolist 形式のヘッダー名も認識。

- [#17888](https://github.com/emqx/emqx/pull/17888) LwM2M ゲートウェイが `password`、`secret`、`private_key`、`access_token` などの機微 REGISTER クエリフィールドを MQTT レポートに含める問題を修正。

- [#17974](https://github.com/emqx/emqx/pull/17974) 接続ログで生の MQTT パケットデータをデフォルトでマスク。信頼済みクライアント IP はリスナーごとに許可リスト可能。

- [#18005](https://github.com/emqx/emqx/pull/18005) CLI 監査ログに機微コマンド引数が保存される問題を修正。

- [#18051](https://github.com/emqx/emqx/pull/18051) CoAP デバッグログで機微 URI クエリ値が漏れる問題を修正。

- [#18146](https://github.com/emqx/emqx/pull/18146) ダッシュボードと管理 API のスコープベース認可を強化し、同等リクエストパスに一貫してアクセス制御チェックを適用。

- [#18293](https://github.com/emqx/emqx/pull/18293) QUIC スタックを quicer-0.4.8（msquic 2.5.7）にアップグレード。CVE-2026-32179 のセキュリティアップデートを含む。

- [#18302](https://github.com/emqx/emqx/pull/18302) Elasticsearch アクションの `index` と `id` 値を URL エンコードするよう修正。`#` や `/` などの文字がリクエストパスの単一セグメント内のリテラルとして扱われる。JSON ボディは影響なし。

- [#18314](https://github.com/emqx/emqx/pull/18314) GCP Pub/Sub Producer、GCP Pub/Sub Consumer、BigQuery コネクターの JSON サービスアカウント認証設定読み取り時にサービスアカウント JSON 値をマスク。

- [#18330](https://github.com/emqx/emqx/pull/18330) 読み取り専用 REST エンドポイントはシークレットを平文で返さない：

  - `GET /listeners` と `GET /listeners/{id}` はリスナーの `ssl_options.password` を `******` と表示。
  - `GET /exhooks` と `GET /exhooks/{name}` は gRPC クライアントの `ssl.password` を `******` と表示。
  - `POST /license` の監査ログはリクエストボディを `******` と記録し、ライセンスキーが `GET /audit` に表示されない。

  `******` プレースホルダーを含むボディでリスナーや exhook サーバーを更新しても保存済みシークレットは変更されません。

- [#18344](https://github.com/emqx/emqx/pull/18344) HOCON を 0.46.3 にアップグレード。配列型設定フィールド内の機微値を `******` と表示し、設定検証エラーログに機微値を出力しなくなった。

- [#18391](https://github.com/emqx/emqx/pull/18391) 認証キャッシュキーの衝突を修正。フィールド結合で同じバイト列になる異なる認証情報がキャッシュエントリを共有し、キャッシュ TTL 内で別クライアントの認証結果を受け取る問題。

- [#18580](https://github.com/emqx/emqx/pull/18580) `bin/node_dump` スクリプトが生成する `conf.hocon` ファイルの機微設定値をマスク。`dashboard.default_password` や `license.key` など設定スキーマで機微指定された値は `******` として書き込まれる。修正前は固定リストのキー名のみマスクされていた。

- [#18708](https://github.com/emqx/emqx/pull/18708) デバッグモード有効時に Erlang クッキーとライセンスキーがシェルトレース出力に表示される問題を修正。`bin/emqx` コマンドを `DEBUG=1` または `DEBUG=2` で実行しても表示されない。

- [#18836](https://github.com/emqx/emqx/pull/18836) 設定変更成功結果をクラスタ設定同期デバッグログに含めないよう修正。HTTP 認証ヘッダーテンプレートなどのコンパイル済みランタイム状態に機微値が含まれていた。

- [#18853](https://github.com/emqx/emqx/pull/18853) 監査ログで SSO MFA 設定・検証資格情報がマスクされずに保存される問題を修正。SSO MFA リクエストボディは `username` と `backend` のみ監査記録に保持し、一時トークン、TOTP コード、不明資格情報は監査ファイル・DB に書き込む前にマスク。

- [#18855](https://github.com/emqx/emqx/pull/18855) クライアント証明書で認証された DTLS クライアントの MQTT-SN セッション起床認可を修正。証明書バインドセッションは同一ピア証明書提示時のみ新しい関連付けから再開可能。証明書なしや異なる証明書、再発行証明書は拒否。平文 UDP と証明書なし DTLS クライアントは従来の ClientId のみの PINGREQ 起床動作を保持。

- [#18959](https://github.com/emqx/emqx/pull/18959) MQTT リスナーは最初のパケットが CONNECT でない場合、パケットボディ読み取り前に接続を閉じる。

- [#19027](https://github.com/emqx/emqx/pull/19027) GB/T 32960 ゲートウェイはログイン時の認証 VIN と異なるヘッダー VIN のフレームを拒否し、既存接続での車両ログインを拒否。以前は異なる車両のテレメトリを送信したり、VIN を切り替え可能だった。

- [#19036](https://github.com/emqx/emqx/pull/19036) ゲートウェイログの資格情報漏洩を修正。DTLS ハンドシェイク失敗など起動中の接続終了時にスーパーバイザのオフェンダーレポートが `clientinfo_override.password` と認証設定を含んでいた。これらはログに出力されない。

- [#19037](https://github.com/emqx/emqx/pull/19037) ゲートウェイデバッグログが生のデータグラム内の資格情報を漏らす問題を修正。`received_data`、`received_udp_proxy_data`、`send_data` イベントはバイトサイズのみログ。解析済みパケットはプロトコルレベルでマスクしてログ。CoAP ゲートウェイは `POST /mqtt/connection` 発行のセッショントークンと短縮クエリアリアス `t`、`p` の資格情報をマスク。解析済みパケットログと拒否リクエストログに適用。

- [#19098](https://github.com/emqx/emqx/pull/19098) `GET /api/v5/schema_registry`、`GET /api/v5/schema_registry/:name`、`GET /api/v5/opentelemetry` の設定応答で資格情報をマスク。対応する作成・更新エンドポイントはマスク済み値を受け入れ、保存済み値を上書きしない。

- [#19142](https://github.com/emqx/emqx/pull/19142) ゲートウェイ検索 CLI コマンドが認証資格情報とクライアント情報オーバーライドパスワードを露出する問題を修正。機微ゲートウェイ設定値は検索出力でマスク。

- [#19175](https://github.com/emqx/emqx/pull/19175) RPC 認証の安全でないフォールバックを削除。クラスター内 RPC 接続は常にチャレンジレスポンスハンドシェイクで認証。以前は失敗時に Erlang クッキーを送信していた。`rpc.insecure_fallback` 設定は無効化。5.3.0 未満とのクラスター形成時に使用されていたが、現在は無視される。

#### コア MQTT 機能

- [#18111](https://github.com/emqx/emqx/pull/18111) `mqtt.strict_mode` 有効時、MQTT v3.1 の CONNECT パケットでユーザ名フラグなしにパスワードフラグが設定されている場合は拒否。MQTT v3.1.1 と同様の動作。MQTT v3.1 仕様でパスワードのみの供給は無効。

  さらに接続ログの可読性を改善。パスワード未指定時は CONNECT パケットトレースで `Password=undefined` と表示（以前は空パスワードと区別不可）。ログの `peername` フィールドは常に `10.0.0.1:54123` のようなプレーン文字列で表示。

- [#18181](https://github.com/emqx/emqx/pull/18181) バースト値 0 のレートリミッターが追加のバーストを許可する問題を修正。MQTT 配信メッセージレート制限などが設定より緩くなる問題。

- [#18236](https://github.com/emqx/emqx/pull/18236) ソケットバックド TCP リスナーを使うクライアントが高負荷時に予期せず切断される問題を修正。未準備ソケットに対して準備完了シグナルが届くことが原因。

- [#18357](https://github.com/emqx/emqx/pull/18357) [#18375](https://github.com/emqx/emqx/pull/18375) ノード起動完了まで MQTT 接続を拒否。認証、認可、プラグインフックが有効になる前にリスナーがトラフィックを処理しなくなった。

  `GET /status` API は起動完了まで HTTP 503 を返し、ロードバランサーは他ノードへルーティング可能。

  起動完了前のノードへのクラスター参加要求は明確なエラーメッセージで拒否。後で再試行を促す。

- [#18523](https://github.com/emqx/emqx/pull/18523) ノードシャットダウン時にアプリケーション停止前に MQTT リスナーを停止。

  以前はリスナーはクライアントトラフィックを受け入れ続け、パブリッシュパス背後のアプリケーションが停止済みで、ルールエンジンなどで `hook_callback_exception` エラーが多発。リスナーを先に停止し、シャットダウン中のトラフィック処理を防止。

  シャットダウン開始時点で `GET /status` はノードを非稼働と報告し、ロードバランサーが新規接続を停止。

- [#18585](https://github.com/emqx/emqx/pull/18585) MQTT 仕様に従い、同一クライアント ID の新接続が既存セッションを終了。MQTT 5.0 で Session Expiry Interval 0、MQTT 3.1.1 で Clean Session 1 の場合をカバー。

  修正前は新接続が旧セッションのサブスクリプションやキューイングメッセージを継承し、Will Delay Interval > 0 の遺言メッセージが破棄されていた。修正後は新接続は新規セッション（CONNACK Session Present 0）を開始し、旧接続は理由コード 0x8E（Session taken over）で DISCONNECT を受け、遺言メッセージはテイクオーバー時にパブリッシュ。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTT とゲートウェイのリスナー作成は、64 バイト超または制限付き名前形式に合致しないリスナー名を明確な `BAD_REQUEST` 応答で拒否。既存の長い名前のリスナーは編集可能。

#### 耐久ストレージとメッセージキュー

- [#17733](https://github.com/emqx/emqx/pull/17733) 耐久ストレージサブスクリプション復旧時に空のストリームバッファを復元できなかった MQ コンシューマの問題を修正。

- [#18143](https://github.com/emqx/emqx/pull/18143) 耐久共有サブスクリプションが異なるノードのサブスクライバーと通信できなかった問題を修正。CPU 使用率の異常上昇を防止。

- [#19008](https://github.com/emqx/emqx/pull/19008) メッセージキューのガベージコレクションがシャードメタデータ読み取り失敗時に耐久ストレージ世代を連続生成し、ETS テーブルとメモリを過剰消費する問題を修正。

#### ルールエンジン

- [#17725](https://github.com/emqx/emqx/pull/17725) 6.0.3、6.1.2、6.2.1 で導入されたバグを修正。グローバルルールがテナントネームスペースを持つパブリッシャークライアントのメッセージにマッチしなくなる問題。

  `rule_engine.limit_selects_in_namespace` が有効（デフォルト）の場合、グローバルルールはシステム全体の可視性を保持し、任意のネームスペースのメッセージにマッチ。ネームスペース内作成ルールは自身のネームスペースに限定。

  ネームスペース制限を無効化したい場合は `rule_engine.limit_selects_in_namespace = false` を設定。

- [#17957](https://github.com/emqx/emqx/pull/17957) `rule_engine.limit_selects_in_namespace = true` 時に複数のルールイベント（例 `$events/client/connack`）がグローバルネームスペースでルールをトリガーしない問題を修正。

- [#18049](https://github.com/emqx/emqx/pull/18049) `rule_engine.limit_selects_in_namespace = true` 設定時にアラームの有効化/無効化トリガーグローバルルールが発火しない問題を修正。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリの draft-06 JSON Schema で `examples` アノテーション使用時に有効なデータが無効と判定される問題を修正。

- [#18198](https://github.com/emqx/emqx/pull/18198) JSON スキーマレジストリの以下の問題を修正：

  - 非 ASCII 文字（例：中国語のプロパティ名や例値）を含むスキーマが HTTP API 経由で登録可能に。以前は内部 `badarg` エラーで失敗。
  - 非 ASCII 文字を含む定義名への `$ref` 参照が検証・デコード時に正しく解決されるように。パーセントエンコード形式と UTF-8 生形式の両方をサポート。以前は解決失敗し、内部 `badmatch` エラー。

  さらに、JSON スキーマに準拠しないペイロードはルールエンジンのデコード時に明確なスキーマ検証エラーを出し、内部エラーにならない。

- [#18303](https://github.com/emqx/emqx/pull/18303) Sparkplug B のエイリアス→名前マッピングは MQTT クライアントが直接パブリッシュしたメッセージのみ維持。ブリッジ経由などの内部経路経由メッセージは共有せず、他パブリッシャーのマッピング適用を防止。結果として `spb_decode` は MQTT ブリッジ経由のデータメッセージでエイリアスを名前に解決しなくなった。

- [#18527](https://github.com/emqx/emqx/pull/18527) スキーマ検証、メッセージ変換、ルールエンジントピックインデックステーブルが利用不可時にメッセージパブリッシュで繰り返し `badarg` エラーが発生する問題を修正。該当パブリッシュは検証・変換・ルール不適合として処理し、ログはスロットルされた `topic_index_table_missing` メッセージに置換。インデックステーブルは所有プロセス再起動後も維持され、アプリケーション停止時はテーブルより先にフックを削除し、テーブル欠落の既知ウィンドウを排除。

- [#19099](https://github.com/emqx/emqx/pull/19099) ルールエンジンの一部 SQL 関数を改善し、各ルールが同一ネームスペース内のルールが書き込んだデータのみアクセス可能に。グローバルネームスペースのルールはグローバルデータ空間を共有。

#### データ統合

- [#17598](https://github.com/emqx/emqx/pull/17598) 非同期クエリモードのアクションで、コネクターが複数回のヘルスチェック後に切断されるとフォールバックアクションが二重にトリガーされる問題を修正。

- [#16659](https://github.com/emqx/emqx/pull/16659) 古い MQTT コネクター設定（5.10.0 以前の静的 clientid）を新バージョンで使う場合、ルートのユーザ名・パスワードが無視される問題を修正。ルートの認証情報は clientid ごとの認証情報とマージされ、後者が優先。

- [#16723](https://github.com/emqx/emqx/pull/16723) RabbitMQ コネクター/アクション/ソースで接続やチャネルプロセスが予期せず終了すると切断状態になり、再起動なしに復旧しない問題を修正。

- [#16742](https://github.com/emqx/emqx/pull/16742) GreptimeDB TLS 接続失敗を修正。

- [#16863](https://github.com/emqx/emqx/pull/16863) 期限切れリクエストに非同期応答が届いた場合に警告ログを出すように。

- [#16936](https://github.com/emqx/emqx/pull/16936) Azure Blob Storage アクションのヘルスチェックがコンテナ内の Blob 数が多いとタイムアウトする問題を修正。

- [#16955](https://github.com/emqx/emqx/pull/16955) Kafka プロデューサーアクションの誤警告を排除。アイドル時に Kafka が接続を切断しても誤警告が出なくなった。

- [#16972](https://github.com/emqx/emqx/pull/16972) HTTP と GCP PubSub アクションは一時的な接続エラー（reason=`closing`）を回復可能エラーとして扱い、ログノイズを削減。

- [#17084](https://github.com/emqx/emqx/pull/17084) MQTT ソースは `clean_start = false` のコネクターが再接続し、セッションにメッセージがある場合にルールアクションがトリガーされない問題を修正。

- [#17111](https://github.com/emqx/emqx/pull/17111) PostgreSQL コネクターのプリペアドステートメント無効時のクエリ実行を修正。以前は同時実行クエリが混在しエラー。

- [#17113](https://github.com/emqx/emqx/pull/17113) RocketMQ コネクターの分離を修正。誤設定や到達不能なコネクターが同一ノードの他コネクターを不安定化させない。TCP/TLS 接続タイムアウトは 60 秒から 10 秒に短縮。

- [#17180](https://github.com/emqx/emqx/pull/17180) 高負荷時に MongoDB プロセスのタイムアウト呼び出しが回復不能エラーと誤認されリトライされない問題を修正。リトライされるように。

- [#17216](https://github.com/emqx/emqx/pull/17216) Timescale/PostgreSQL アクションは引用符付き JSON 数値文字列が `FLOAT` 列にマップされる際にクラッシュする代わりに構造化された不正パラメータエラーを報告。

- [#17250](https://github.com/emqx/emqx/pull/17250) Redis Sentinel コネクターはデータノードと Sentinel ノードの認証設定を分離してサポート。

- [#17293](https://github.com/emqx/emqx/pull/17293) Parquet ファイル書き込み時に必須キーが `undefined`/`null` の場合に破損ファイルが生成される問題を修正。

- [#17303](https://github.com/emqx/emqx/pull/17303) Kafka クライアントライブラリを `brod` 4.5.2→4.5.4、`wolff` 4.1.9→4.1.10 にアップグレード。Kafka 接続再認証の競合状態修正や高メモリ負荷制御の改善を含む。

- [#17347](https://github.com/emqx/emqx/pull/17347) RocketMQ クライアント依存を `v0.7.2` に更新し、非同期プロデューサーリクエストのメモリ増加を修正。

- [#17439](https://github.com/emqx/emqx/pull/17439) Azure Blob Storage コネクターのヘルスチェックがストレージアカウント内のコンテナ数が多いとタイムアウトまたは大きな帯域コストが発生する問題を修正。

- [#17450](https://github.com/emqx/emqx/pull/17450) `/prometheus/data_integration` Prometheus エンドポイントが `mode=node` で 500 エラーを返す問題を修正。アクションのコネクターが存在しない不整合設定時に発生。

- [#17568](https://github.com/emqx/emqx/pull/17568) Kafka クライアントライブラリ `brod` を 4.5.5 にアップグレード。コンシューマーグループは古い Kafka ブローカーの `member_id_required` エラー時にブローカー割当メンバー ID を尊重。

- [#17579](https://github.com/emqx/emqx/pull/17579) Redis Sentinel コネクターはリソースごとに分離された Sentinel マネージャーを使用し、リソース停止時にクリーンアップ。共有 Sentinel 状態を回避。

- [#17584](https://github.com/emqx/emqx/pull/17584) Snowflake Aggregated コネクターのヘルスチェックで返されるデータ量を制限。既存スキーマ数が多い場合にヘルスチェック時間を短縮。

- [#17588](https://github.com/emqx/emqx/pull/17588) Kinesis 統合のコネクターとアクションヘルスチェックで返されるデータ量を制限。既存スキーマ数が多い場合にヘルスチェック時間を短縮。

- [#17595](https://github.com/emqx/emqx/pull/17595) S3 と S3 Tables 統合のコネクターのヘルスチェックで返されるデータ量を制限。既存バケット数が多い場合にヘルスチェック時間を短縮。

#### クラスター

- [#16393](https://github.com/emqx/emqx/pull/16393) 不安定なネットワーク条件下でのクラスターリンクのルートレプリケーション安定性を改善。

- [#16739](https://github.com/emqx/emqx/pull/16739) 全ノード同時再起動後のクラスター復旧時間を改善。Mria はトランザクション同期イベント生成に使う内部テーブルの完全同期を待たなくなった。

- [#17132](https://github.com/emqx/emqx/pull/17132) クラスターリンクのトピックメトリック追加・削除がレプリカントノードで失敗し、`cluster_rpc_apply_failed` アラームを発生させる問題を修正。重複追加と欠落削除は発信側で拒否し、レプリカントは冪等的に適用。

- [#17182](https://github.com/emqx/emqx/pull/17182) Mria 用 emqx-OTP を 27.3.4.2-8 に更新。これがないと EMQX 起動時に Mria アプリの起動がクラスタ接続なしで停止する可能性。

- [#17214](https://github.com/emqx/emqx/pull/17214) クラスターリンクの MQTT メッセージ転送クライアントの切断イベントのエラーログをユーザーフレンドリーに改善。以下のようなエラーは出なくなった：

  ```
  2026-05-06T03:00:48.738654+00:00 [error] [PoolWorker] unexpected info: {disconnected,141,#{}}
  ```

- [#17218](https://github.com/emqx/emqx/pull/17218) `bin/emqx` と `bin/emqx_ctl` の呼び出しが実行中ブローカーで `nodeup`/`nodedown` イベントをトリガーしないように。これらのスクリプトが起動する一時ヘルパーノードは隠し Erlang ノードとして登録。

- [#17269](https://github.com/emqx/emqx/pull/17269) ネットワーク分断後のクラスター復旧を改善。分断回復時に既存クライアントを再登録するバックグラウンドプロセスを追加。グローバルレジストリ再構築中は「Broker is recovering after a network partition」アラームを発生。重複ネットワーク分断を自動回復する新アルゴリズムを導入。

- [#17343](https://github.com/emqx/emqx/pull/17343) `file` タイプの認可ソースを含むデータバックアップのインポートや HOCON 設定ロード時にクラスター内のピアノードが `cluster_rpc_apply_failed` / `failed_to_read_acl_file` エラーで遅延する問題を修正。ACL ファイルはローカルに書き込み、インライン `rules` を `path` に置換してクラスターに送信していたが、ピアはファイルを持たず適用不可。クラスター送信設定は `rules` をインラインのままにし、各ピアが自身で ACL ファイルを生成。

- [#17348](https://github.com/emqx/emqx/pull/17348) クラスター内で同じ実効設定だが生の設定表現が異なるノード間で `emqx ctl conf cluster_sync status` の誤警告を抑制。生の差異でクラッシュしないようにし、タイムスタンプのみの差異を無視。

- [#17349](https://github.com/emqx/emqx/pull/17349) 応答しないターゲットクラスターへの接続でルートレプリケーションが停止した状況でクラスターリンクの応答性を改善。削除処理が速くなる。

- [#17382](https://github.com/emqx/emqx/pull/17382) ネットワーク分断時に発生するグローバルチャネルレジストリ破損を修正。

- [#17424](https://github.com/emqx/emqx/pull/17424) ネットワーク分断後の Mnesia 自動修復で重複・古いグローバルセッションレジストリエントリが残る問題を修正。接続解除・テイクオーバーキック RPC ハンドラは対象プロセス非生存時にレジストリ行を削除。接続パスの登録スロットルはトゥームストーン行（ローカルチャネル状態なし）を認識し、同一クライアント ID の新接続をブロックしない。

- [#17432](https://github.com/emqx/emqx/pull/17432) クラスターリンク API の同時リクエストが一般的なエラー応答を返す問題を修正。成功か未検出のいずれかを返す。

- [#17469](https://github.com/emqx/emqx/pull/17469) アクティブなクラスターリンクの有効化・無効化時に以下の警告が発生する問題を修正。

  ```
  [warning] tag: RESOURCE, msg: handle_resource_metrics_failed, reason: {badkey, matched}, event: matched, ...
  ```

- [#17586](https://github.com/emqx/emqx/pull/17586) グローバルセッションレジストリの古いエントリを定期的に削除。セッション所有プロセスがクリーンに登録解除しなかった場合、同一クライアント ID の接続がない限りレジストリ行が永続する問題を修正。各コアノードで 1 秒あたり最大 500 行、10 分に 1 回の制限付きバックグラウンドスイープを実行し、スループットに影響を与えない。

#### アクセス制御

- [#16692](https://github.com/emqx/emqx/pull/16692) CRL キャッシュの不具合を修正。`emqx_crl_cache:evict/1` が内部 URL 状態を完全にクリアしなかったため、同一 CRL URL が再登録時に正しくタイマーを復元せず、接続ごとに HTTP フェッチが繰り返されていた。修正後は正しく再登録される。

- [#16780](https://github.com/emqx/emqx/pull/16780) `type` 欠落リクエストが内部エラーを引き起こす認可ソース検証の問題を修正。`BAD_REQUEST` バリデーションエラーを返す。

- [#16805](https://github.com/emqx/emqx/pull/16805) 認可フック結果で動的 ACL 決定のキャッシュ保存を回避可能に。

- [#16865](https://github.com/emqx/emqx/pull/16865) `mqtt.client_attrs_init` 式に `cert_common_name` と `cert_subject` のエイリアスを追加。既存の `cn` と `dn` も併用可能。

- [#16868](https://github.com/emqx/emqx/pull/16868) REST API 認証エラーメッセージを改善。プログラムクライアントに API キー（Basic 認証）利用を促し、ベアラートークンの繰り返しログインを防止。エラー応答に `api_key.bootstrap_file` 設定と `POST /api_key` エンドポイントを明示。

- [#16939](https://github.com/emqx/emqx/pull/16939) ビルトインデータベース認証器がデフォルトのブートストラップファイルパスが存在しない場合に警告を出す問題を修正。

- [#17045](https://github.com/emqx/emqx/pull/17045) パスワードなしの CONNECT パケットでパスワードベース認証バックエンドがエラーを返し、認証チェーンが停止する問題を修正。パスワードなしの場合は認証チェーンを継続。

- [#17100](https://github.com/emqx/emqx/pull/17100) OIDC SSO ログインで ID プロバイダーが `+json` 構造化シンタックスサフィックスを含む JWKS レスポンスを返すと `provider_not_ready` になる問題を修正。これらのレスポンスを有効な JWKS として受け入れ。

- [#17122](https://github.com/emqx/emqx/pull/17122) URL エンコードされたユーザー名（例：メールアドレス）を持つ SSO ユーザーのダッシュボード RBAC チェックを修正。ビューアの自己サービス MFA 無効化リクエストが正しく動作。

- [#17140](https://github.com/emqx/emqx/pull/17140) HTTP 経由で取得した証明書失効リスト（CRL）が DER エンコードの場合に PEM としてデコードできず TLS ハンドシェイクが失敗する問題を修正。PEM と DER の両方をデコードし、不正な場合は警告ログを出力。

- [#17171](https://github.com/emqx/emqx/pull/17171) ネームスペース管理者が自身の MFA 有効化・無効化をできない RBAC 問題を修正。他ユーザーの MFA 管理は制限継続。

- [#17177](https://github.com/emqx/emqx/pull/17177) ダッシュボード作成の REST API キーは名前由来ではなくランダム生成に変更。

- [#17223](https://github.com/emqx/emqx/pull/17223) TCP パススループロキシ（例：GCP TCP Proxy NLB、AWS NLB）背後の SSL リスナーでクライアント証明書が欠落する問題を修正。TLS ハンドシェイクは成功し証明書は存在したが認証やルールイベントに露出していなかった。CN、Subject、PEM 全体を使う機能や ACL ルール、認証バックエンドは正しく動作。

- [#17428](https://github.com/emqx/emqx/pull/17428) ダッシュボード OIDC SSO で OpenID プロバイダーの `.well-known/openid-configuration` が `Cache-Control: max-age=0` を含む場合にクラッシュし、SSO が復旧不能になる問題を修正。キャッシュ制御パーサーを寛容にし、ワーカーのクラッシュを防止。OIDC スーパーバイザーは短時間内の複数回再起動を許可。

#### ゲートウェイ

- [#16603](https://github.com/emqx/emqx/pull/16603) DTLS 接続モードの CoAP ゲートウェイを修正。
- [#16670](https://github.com/emqx/emqx/pull/16670) NATS ゲートウェイは最大パブリッシュペイロードを強制し、`echo` オプション（ローカル配信なし）を尊重し、パブリッシュ/サブスクライブのサブジェクト処理と関連エラーメッセージを改善。
- [#17141](https://github.com/emqx/emqx/pull/17141) CoAP 接続モードのトークンテイクオーバーを修正。UDP/DTLS クライアントの再接続は有効なトークンで再開し、不正なトークン・クライアント ID 組み合わせは拒否。CoAP テイクオーバーフック実行前に必須接続情報フィールドを確認。

- [#17258](https://github.com/emqx/emqx/pull/17258) MQTT-SN ゲートウェイで同一セッションに対する 2 回目の CONNECT パケット送信が接続プロセスのクラッシュを引き起こす問題を修正。DISCONNECT 応答でセッションを正常終了。

- [#17287](https://github.com/emqx/emqx/pull/17287) MQTT-SN クライアントが予期しない接続・Will 状態でパケットを受信しクラッシュする問題を修正。接続セットアップ中の `DISCONNECT`、Will ハンドシェイク完了前の `REGISTER`、Will トピック存在前の `WILLMSGUPD` を含む。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイは認証時に受け入れた電話番号を接続識別子として使用し、認証コード認証失敗や異なる電話番号のアップリンクフレームを拒否。

#### マルチテナンシー

- [#17118](https://github.com/emqx/emqx/pull/17118) マルチテナンシーのリストエンドポイント（`/mt/ns_list`、`/mt/ns_list_details`、`/mt/managed_ns_list`、`/mt/managed_ns_list_details`、`/mt/ns/{ns}/client_list`）のページネーションを改善。

  - RFC 8288 の `Link: <?...>; rel="next"` レスポンスヘッダーを追加。次ページがある場合は次ページの URI 参照を含み、ない場合は省略。これによりページが完全な場合とデータ終了の区別が可能。
  - 包含的キーセットカーソルクエリパラメータ（`first_ns`、`first_clientid`）を追加。既存の排他的カーソル（`last_ns`、`last_clientid`）と併用不可。両方指定時は HTTP 400。

- [#17406](https://github.com/emqx/emqx/pull/17406) ネームスペース管理者が開始したトレースでキャプチャされるイベントは、トピック、IP アドレス、クライアント ID タイプのトレースで管理者のネームスペースに限定。ルール ID タイプのトレースは既にこの動作。

#### プラグイン

- [#16784](https://github.com/emqx/emqx/pull/16784) シングルノード展開でのプラグイン起動警告を削減。クラスター設定同期時にローカルノードからプラグイン設定を取得しようとしなくなり、起動時の `config_not_found_on_node` 警告を回避。

- [#16823](https://github.com/emqx/emqx/pull/16823) 事前インストール済みプラグインのダッシュボード管理問題を修正。ノード起動前に `plugins/` に展開済みのプラグインはダッシュボードから起動しても設定ページで `Plugin Config Not Found` とならない。

- [#16842](https://github.com/emqx/emqx/pull/16842) ピアノードにプラグイン設定がない場合の警告ログを削減。すべてのピアが設定を持たない場合はデバッグレベルにし、RPC 失敗やタイムアウトなど実際のエラーのみ警告。

- [#16843](https://github.com/emqx/emqx/pull/16843) HTTP ヘッダーとクエリパラメータがプラグイン API ハンドラーに渡らず、空のヘッダーと欠落パラメータになる問題を修正。

- [#16904](https://github.com/emqx/emqx/pull/16904) 同一プラグインの複数バージョンを同時に有効化・起動できないように。新しいバージョンを有効化すると古いバージョンは自動的に無効化され、管理 API は明確なエラーを返す。

- [#17247](https://github.com/emqx/emqx/pull/17247) プラグインの REST API コールバックがクラッシュまたはタイムアウト超過時に、失敗した API メソッドとパス、設定されたタイムアウトをログに記録。タイムアウトは警告レベルでログ出力し、`plugins.api_endpoint.timeout` 設定を参照するヒントを含む。

- [#17473](https://github.com/emqx/emqx/pull/17473) プラグインの Erlang アプリケーションを停止できない場合のログレベルを警告から情報に引き下げ。依存する他のアプリケーションが動作中の場合は想定内で警告不要。

- [#17575](https://github.com/emqx/emqx/pull/17575) `emqx_username_quota` プラグインのレースコンディションを修正。ユーザー名ごとのセッションカウンターが実際のクライアント数と不整合になる問題。カウンターが 0 未満に減算され、削除されてから同時に増加すると増加が失われる。

#### REST API

- [#18069](https://github.com/emqx/emqx/pull/18069) ファイル転送ファイル API（`GET /api/v5/file_transfer/files`）でファイル名に非 ASCII 文字（例：中国語）が含まれる場合に 500 エラーになる問題を修正。

- [#18114](https://github.com/emqx/emqx/pull/18114) クラスター参加中のノードでダッシュボードメトリクス API（`GET /api/v5/monitor_current`、`GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正。参加中ノードのメトリクス取得失敗を許容し、残りノードの集計を返す。成功時の不要な `clear_monitor_metrics_rpc_errors` 警告も修正。

- [#18287](https://github.com/emqx/emqx/pull/18287) クラスター内ノードが応答不能または失敗時の REST API の耐障害性を改善。多くのエンドポイントが不透明な 500 エラーを返していたのを、説明的なエラー応答にし、到達可能ノードの結果で段階的に劣化。影響範囲はプラグイン一覧、クライアント一覧（v2）、トレースログストリーミング・ダウンロード、HOCON 設定読み取り、遅延メッセージ削除、トピックメトリックリセット、データバックアップインポート、ノード単位アクション/ソース操作、ルール一覧、ファイル転送ダウンロード、メッセージキュー再インデックス、セッションテイクオーバーなど。

- [#18509](https://github.com/emqx/emqx/pull/18509) `GET /clients/{clientid}/mqueue_messages` と `GET /clients/{clientid}/inflight_messages` のメッセージページングを修正。`max_payload_bytes` パラメータでレスポンスページのペイロードサイズを制限。制限でページが途中で切られた場合、返される `meta.position` が残りメッセージの先を指していたため、次ページ取得時にメッセージがスキップされていた。修正後は `meta.position` は最後に返したメッセージを指し、次ページは残りの最初のメッセージから開始。

- [#18544](https://github.com/emqx/emqx/pull/18544) `GET /clients_v2` がメモリセッションクライアントの最終ページでカーソルを返し、続けてそのカーソルで空ページを返す問題を修正。結果がなくなるとカーソルを省略。

- [#18558](https://github.com/emqx/emqx/pull/18558) `GET /clients_v2` の `fields` クエリパラメータが無視される問題を修正。

- [#18600](https://github.com/emqx/emqx/pull/18600) 耐久セッション有効時のクライアントリスト API フィルタリングを修正。`GET /api/v5/clients` は切断済み耐久セッションを結果に追加し、`conn_state`、`username`、`clientid` などのクエリフィルターを無視。例えば `conn_state=connected` で切断済み耐久セッションも返していた。修正後は切断済み耐久セッションにもフィルターが適用される。フィルター適用時は正確な `meta.count` を返さず省略。`conn_state=connected` フィルターは正確な `meta.count` を維持。

- [#18619](https://github.com/emqx/emqx/pull/18619) `GET /nodes/{node}` が API の生存確認と情報取得 RPC の間に対象ノードが到達不能になると 400 ではなく 500 エラーを返す問題を修正。

- [#18817](https://github.com/emqx/emqx/pull/18817) `PUT /api/v5/telemetry/status` がリクエストボディに `enable` フィールドがない場合に Erlang スタックトレース付きで `500 INTERNAL_ERROR` を返す問題を修正。`400 BAD_REQUEST` とバリデーションメッセージを返す。API ドキュメントは `enable` を必須に変更し、デフォルト値を削除。

- [#18860](https://github.com/emqx/emqx/pull/18860) クライアントメッセージページングで最終ページに継続位置を返す問題を修正。`GET /clients/{clientid}/mqueue_messages` と `GET /clients/{clientid}/inflight_messages` はメッセージがなくなると `meta.position` を `end_of_data` に設定。API クライアントは追加の空ページをリクエストせず停止可能。

- [#19116](https://github.com/emqx/emqx/pull/19116) REST API リクエストに非テキストバイト（PEM ファイル期待箇所に DER 証明書など）が含まれる場合のエラーを改善。理由と値サイズを報告し、入力全体をバイト値リストとして引用し「バイナリ値でない」と誤報告するのを防止。自由形式設定値は無効入力の代わりに変換エラーを保持しない。

#### 可観測性

- [#17708](https://github.com/emqx/emqx/pull/17708) タプル値を持つログフィールドでロガーフォーマッタがクラッシュし、デバッグレベルのトレースイベントが `FORMATTER CRASH` 行に置き換わる問題を修正。認証成功・拒否イベントがトレース出力に正しく表示されるように。

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheus にパブリッシュクォータ超過パケットメトリック `emqx_packets_publish_quota_exceeded` を公開。

- [#18521](https://github.com/emqx/emqx/pull/18521) 強制シャットダウン制限超過時の接続シャットダウンレポートにクライアント識別子を追加。理由に `label` フィールドを含め、確立済み接続はクライアント ID、CONNECT 完了前はリスナー名とピアアドレスを保持。以前は制限と測定値のみでクライアント特定不可。

- [#18684](https://github.com/emqx/emqx/pull/18684) OpenTelemetry トレース有効時に MQTT 5 クライアントの CONNECT パケットが Will User-Property を含む場合の接続クラッシュを修正。

- [#18697](https://github.com/emqx/emqx/pull/18697) 監査ログクエリで SSO 認証ユーザーによるレコードでエラーが発生する問題を修正。

- [#18879](https://github.com/emqx/emqx/pull/18879) 役割ベースアクセス制御で拒否されたリクエストの監査記録に認証済みダッシュボードユーザーまたは API キーとリクエストのパスパラメータを含めるように。変更前は認証成功後の拒否リクエストが空の `source` と `http_request.bindings` なしで記録され、誰が何を要求したか不明。未認証リクエストは変更なし。

- [#19148](https://github.com/emqx/emqx/pull/19148) ライセンス期限切れアラームに、期限切れ直前か既に期限切れかを示すメッセージと期限日を追加。以前はアラーム名のみで、期限切れ前 30 日以内も期限切れと誤解されていた。アラーム詳細に `days_left` フィールドを含み、アラーム継続中は詳細とメッセージを更新。

#### CLI

- [#18590](https://github.com/emqx/emqx/pull/18590) ノードが起動していない場合の `emqx stop` 出力を修正。ノードが応答しない旨を 1 回だけ報告し、シャットダウン失敗メッセージを出さず、終了コードは変更なし。

- [#18824](https://github.com/emqx/emqx/pull/18824) `emqx ctl listeners` 出力のフィールド名誤字を修正。`enbale` を `enable` に。出力解析スクリプトは修正が必要。

- [#18862](https://github.com/emqx/emqx/pull/18862) `emqx_router_tool:scan_missing_routes/1` と `emqx_router_tool:reconcile_missing_routes/1` のオプション検証を追加。無効な `chunk` や `sleep_ms` はエラーを発生し、スキャンスロットルを無効化しなくなった。未知のオプションキーも拒否。

- [#19166](https://github.com/emqx/emqx/pull/19166) `emqx ctl clients stats` コマンドが実行中にクライアント接続・切断があるとエラーで停止し、部分的な CSV ファイルを残す問題を修正。

#### デプロイメント

- [#17877](https://github.com/emqx/emqx/pull/17877) `emqx-enterprise` Helm チャートのノードホスト名に `svc.cluster.local` をハードコードしていた問題を修正。DNS ドメインが `cluster.local` でない Kubernetes クラスターで名前解決不能になり、Erlang 分散が起動せずクラスター形成に失敗。ホスト名はチャートの `clusterDomain` 設定に従う。

- [#19049](https://github.com/emqx/emqx/pull/19049) 各プラットフォーム向けオフライン Docker イメージ tarball をリリースダウンロードディレクトリに公開。ファイル名は `emqx-enterprise-<version>-docker-amd64.tar.gz` と `emqx-enterprise-<version>-docker-arm64.tar.gz`。

  Snowflake ODBC Docker イメージ（`-sf` サフィックスタグ）の公開を停止。既存の `-sf` タグは Docker Hub に残るが、新リリースには付与されない。

## 6.0.3

*リリース日: 2026-06-17*

EMQX 6.0.3 へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### セキュリティ強化

- [#17040](https://github.com/emqx/emqx/pull/17040) API キーのダッシュボードユーザー管理エンドポイントアクセスを制限。

  以前は `administrator` ロールの API キーが HTTP Basic 認証で `POST/DELETE /users/:username/mfa` と `POST /users/:username/change_pwd` を呼び出せ、他ユーザーの MFA リセットやパスワード変更が可能だった。これにより人間のダッシュボードセッションと機械の API キーの分離が破られていた。

  現在は API キー経由のアクセスは `401 API_KEY_NOT_ALLOW` を返す。ダッシュボードユーザーはベアラートークン（JWT）セッションで自身の MFA とパスワードを管理可能。

- [#17065](https://github.com/emqx/emqx/pull/17065) ルールエンジンで到達可能なコネクターとブリッジ設定に SSRF 保護を追加。

  `rule_engine.ssrf.enable` を `true` にすると、`rule_engine.ssrf.deny_hosts` の完全一致は即拒否し、解決済み IP は `rule_engine.ssrf.allow_cidrs` と `rule_engine.ssrf.deny_cidrs` でチェック。デフォルト拒否範囲はループバック、リンクローカル（クラウドインスタンスメタデータ含む）、RFC 1918、ULA、未指定、マルチキャスト。設定更新時に HTTP の `url` フィールドや全コネクターの `server`、`servers`、`bootstrap_hosts` を対象。

  デフォルトは無効で、内部サービスを指す正当なコネクターとの互換性を維持。マルチテナントや外部公開環境ではネットワーク層のイグレスファイアウォールと併用推奨。

- [#17173](https://github.com/emqx/emqx/pull/17173) データバックアップエンドポイントで API キーによるダッシュボードアカウントと API キーのエクスポート・インポートを制限。

  `POST /data/export` は API キー呼び出し時に `dashboard_users` と `api_keys` テーブルセットをアーカイブから除外。`POST /data/import` はこれらを含むバックアップのアップロードを拒否し `403 FORBIDDEN` を返す。

  ダッシュボードのベアラートークン呼び出しは影響なしで完全バックアップと復元が可能。

  これにより特権昇格のギャップを解消。既存の `/users` と `/api_key` エンドポイントは API キーのダッシュボードログイン資格情報と API キーレコードへのアクセスを拒否していたが、データバックアップ経由で回避可能だった。

- [#17187](https://github.com/emqx/emqx/pull/17187) 認証不要の `GET /status?format=json` 応答から EMQX リリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報漏洩を防止。バージョンは認証済みノード情報 API で利用可能。

- [#17201](https://github.com/emqx/emqx/pull/17201) リスナー起動前に TLS 証明書と鍵ファイルの検証を追加。

  SSL リスナー設定解析時に基本検証を行い、無効な PEM ファイル検出時はエラーレベルログ（例：`invalid_pem_file_ignored`、`bad_keyfile_ignored`）を出力。管理者が起動・再設定時にエラーを確認しやすく。

#### 省略

（以降のバージョン 6.0.2、6.0.1、6.0.0 の詳細は省略しますが、同様に正式な日本語での翻訳が必要な場合はお知らせください。）
