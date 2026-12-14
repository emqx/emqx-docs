# EMQX Enterprise Version 6

## 6.2.4

*リリース日: 2026-12-11*

### 概要

EMQX Enterprise 6.2.4では、TLS接続のバーストを並列処理し、アイドル接続のメモリ使用量を削減、耐久ストレージおよびクラスターリンクの回復時の配信を改善しました。Kafka系コネクターはIPv6をサポートします。アップグレード前にMQTT CONNECTの制限、ネームスペース付きAPIキーのスコープ、SQLアクションテンプレートを確認してください。

### アップグレードノート

- [#18974](https://github.com/emqx/emqx/pull/18974) [#19096](https://github.com/emqx/emqx/pull/19096) **MQTT CONNECT制限。** 新しい設定 `mqtt.max_connect_packet_size` はデフォルトで `1MB` で、`mqtt.max_packet_size` と併用されます。クライアントがより大きなCONNECTパケットを使用する場合は両方の制限を確認してください。MQTT 5クライアントはデフォルトでCONNECTのUser Propertyに最大100ペア、Willプロパティにさらに100ペア送信できます。クライアントがより多く必要な場合は `mqtt.max_connect_user_properties` を調整するか、`infinity` に設定してカウント制限を無効にしてください。

- [#18630](https://github.com/emqx/emqx/pull/18630) [#19125](https://github.com/emqx/emqx/pull/19125) [#18883](https://github.com/emqx/emqx/pull/18883) **ネームスペース付きアクセス。** 既存のネームスペース付きAPIキーを確認し、役割外のスコープを持つものはローテーションしてください。EMQXは新規キーとユーザーのデフォルトを修正し、起動時に保存されたネームスペース付きビューアアカウントからサポートされないスコープを削除します。既存のAPIキーは保存されたスコープを保持します。監査ログの閲覧はグローバル管理者とグローバルビューアのみ可能です。

- [#18826](https://github.com/emqx/emqx/pull/18826) **バックアップインポート。** ローリングアップグレードを完了してからバックアップをインポートしてください。EMQXはインポート開始前に全ノードのバージョンをチェックし、異なるバージョンのノードをリストアップします。

- [#18465](https://github.com/emqx/emqx/pull/18465) [#18515](https://github.com/emqx/emqx/pull/18515) **アクションテンプレート。** ClickHouse、TDengine、SQL Server、MySQLのバッチアクションのINSERTテンプレートを確認してください。EMQXはアクション作成時にSQLを検証し、コメントを拒否します。MySQL接続は `ANSI_QUOTES` と `NO_BACKSLASH_ESCAPES` を無効化します。ClickHouseはテンプレートからバッチ区切り文字を推測します。Azure Blob Storageでは、`blob` テンプレートを集約S3オブジェクトキーに許可されたバインディングと照合してください。

- [#18528](https://github.com/emqx/emqx/pull/18528) **OpenTelemetry。** エクスポーターのエンドポイントは明示的なポートを含む `http://` または `https://` のURLに設定してください。

- [#19313](https://github.com/emqx/emqx/pull/19313) **遅いHTTPバックエンド。** サービスの応答が60秒を超える可能性がある場合は、`max_inactive` を最長応答時間以上に設定してください。HTTPベースのコネクターは、リクエストが保留中で新規リクエストが60秒間送信されなかった場合、または `max_inactive` がそれより長い場合に再接続できます。

- [#19049](https://github.com/emqx/emqx/pull/19049) **Dockerパッケージ。** リリースダウンロードディレクトリにamd64とarm64のオフラインイメージアーカイブを分けて提供します。Snowflake ODBCイメージの `-sf` タグを使う場合はイメージアップグレードを別途計画してください。新リリースではこれらのタグは公開されません。

- [#20395](https://github.com/emqx/emqx/pull/20395) **SCRAMおよびKerberos認証。** クライアントは、空でないMQTTセッションユーザー名と一致するIDで認証する必要があります。通常はCONNECTでユーザー名を送信します。`peer_cert_as_username` がセッションユーザー名を供給する場合は、証明書由来のユーザー名で認証します。この場合、CONNECTのユーザー名は省略可能で異なっていても構いません。

- [#20307](https://github.com/emqx/emqx/pull/20307) **管理対象証明書。** 新規アップロードされた秘密鍵とパスワードファイルはモード `0600` で保存されます。既存ファイルにも同様の権限を適用するには、各ノードで `emqx eval 'emqx_managed_certs:ensure_private_file_modes().'` を実行してください。成功すると `ok` が返ります。

- [#20406](https://github.com/emqx/emqx/pull/20406) アップグレード前に既存の `ssl.managed_certs` 参照の `bundle_name` を確認してください。EMQXは証明書REST APIの命名規則に違反する名前の設定を拒否します。名前は1〜254バイトで、ASCIIの英数字で始まり、残りは英数字、アンダースコア、ハイフンのみ許可されます。

- [#20388](https://github.com/emqx/emqx/pull/20388) **ルールエンジン設定。** `rule_engine.ssrf` は設定ファイルと各ノードの `emqx ctl conf reload` で管理するか、クラスター全体では `emqx ctl conf load` を使います。DashboardとREST APIでは読み取り専用です。バックアップから復元するには `emqx ctl data import` を使います。DashboardやREST API経由のインポートでは `rule_engine.ssrf` は変更されません。ネームスペース管理者は `rule_engine.rules` 以下の自分のルールを管理可能です。その他のルールエンジン設定はクラスター全体に適用されます。

- [#19746](https://github.com/emqx/emqx/pull/19746) **CoAPとLwM2M。** ブロック単位の `max_body_size` と `exchange_lifetime` をアップグレード前に正の値に設定してください。ゲートウェイは0または負の値を拒否します。

- [#19968](https://github.com/emqx/emqx/pull/19968) **Broadcastプラグイン。** すでに `emqx_bcast` を使用している場合は、クラスター全体で同一バージョンのプラグインを使ってください。バージョンを変更する場合は、古いバージョンをクラスター全体でアンインストールしてから新しいバージョンをインストールします。ローリングアップグレード中は、全ノードでプラグインを停止し、最後のノードのアップグレード後に有効化してください。

- [#20322](https://github.com/emqx/emqx/pull/20322) リスナーとゲートウェイのマウントポイントを、`${username}` のようなプレースホルダー置換後の値も含めて確認してください。EMQXは結果のマウントポイントが無効なMQTTトピック名の場合、接続を拒否します。例えば、`user+tag@example.com` のようなユーザー名は `+` を含むため `${username}/` は無効です。`#` も同様です。影響を受けるクライアントは `connection_refused_due_to_invalid_mountpoint` 警告で特定できます。

- [#20287](https://github.com/emqx/emqx/pull/20287) ネームスペース付きのシークレットフィールドにある `file://` 参照は、更新またはインポート前にシークレット値に置き換えてください。既存の参照があるとコネクター、アクション、ソースの更新を妨げます。拒否されたリクエストはHTTP 400でフィールド名を返します。

- [#20225](https://github.com/emqx/emqx/pull/20225) アップグレード後はクライアント一覧とトレースログの読み取りを再起動してください。`GET /clients_v2` の `cursor` と `GET /trace/{name}/log` の `position` は新フォーマットを使用します。アップグレード前の値を使うとHTTP 400が返ります。`cursor` または `position` パラメータなしで再試行してください。Username Quota 1.2.3では、`GET /quota/usernames` のページネーションも古いカーソルなしで再起動してください。

- [#20048](https://github.com/emqx/emqx/pull/20048) **GreptimeDB。** ネイティブアクションは書き込み結果不明のタイムアウトなど一時的な書き込み失敗を再試行します。再試行は失敗した書き込みの回復や、成功した書き込みの重複・上書きを引き起こす可能性があります。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#20058](https://github.com/emqx/emqx/pull/20058) Datalayersコネクターは空でないデータベース名を指定してください。Arrow Flight over TLSではPEM CAファイルを指定し `verify_peer` を使用します。ドライバーは `verify_none` を拒否し、クライアント証明書、管理対象証明書、SNI無効化をサポートしません。デフォルトの `influxdb_v1` ドライバーは従来のTLS動作を維持します。

- [#19254](https://github.com/emqx/emqx/pull/19254) [#19294](https://github.com/emqx/emqx/pull/19294) `GET /api/v5/configs` の平文設定エクスポートはグローバル管理者アカウントで行ってください。マスク済みJSONエクスポートは変更ありません。ビューアはバックアップファイルの一覧は見られますが、ダウンロードは管理者のみ可能です。

- [#19882](https://github.com/emqx/emqx/pull/19882) ルールSQLの `jq` 関数は `env` と `$ENV` に空オブジェクトを返します。プロセス環境変数を読むルールを更新してください。

- [#19694](https://github.com/emqx/emqx/pull/19694) [#20146](https://github.com/emqx/emqx/pull/20146) 古いHTTPまたはWebSocketサービスとの連携を確認してください。HTTPクライアントはレスポンスヘッダーとフレーム制限を強制します。REST APIは最大100個のクエリパラメータを受け入れます。インバウンドリクエストでは、HTTP/2ストリームはヘッダーが32KBを超えるとリセットされ、HTTP/1.1ヘッダー行が100を超えると431を返し、1パートのマルチパートヘッダーが2048バイトを超え不完全な場合は拒否します。完全なマルチパートヘッダーはより大きくても構いません。

- [#20191](https://github.com/emqx/emqx/pull/20191) `plugins.install_dir` の変更はノード再起動が必要です。設定ファイルか `EMQX_PLUGINS__INSTALL_DIR` で設定してください。

- [#19885](https://github.com/emqx/emqx/pull/19885) [#19910](https://github.com/emqx/emqx/pull/19910) MQTTコネクターとクラスターリンクの `retry_interval`、RabbitMQコネクターの `heartbeat` を見直してください。EMQXは設定された期間を秒単位でクライアントに渡します。`15s` や `30s` のような期間構文は引き続き有効です。以前の挙動回避のために選択した値は再確認してください。

### 改善点

#### 接続、ストレージ、スループット

- [#19947](https://github.com/emqx/emqx/pull/19947) [#19420](https://github.com/emqx/emqx/pull/19420) [#19256](https://github.com/emqx/emqx/pull/19256) TLSリスナーはクライアントのバースト再接続時に接続を並列開始します。ハンドシェイクはCA証明書パスの繰り返しファイルアクセスを回避します。アイドル状態のTLS 1.3接続は暗号状態を解放し、TLS接続は共有ソケットオプションのメモリ使用を削減します。

- [#19247](https://github.com/emqx/emqx/pull/19247) [#19860](https://github.com/emqx/emqx/pull/19860) [#19278](https://github.com/emqx/emqx/pull/19278) `gen_tcp` バックエンドのアイドルMQTT接続は `mqtt.idle_timeout` の半分経過後にハイバネートし、3〜15秒の範囲に制限されます。接続はレートリミッター状態をオンデマンドで割り当て、共通設定を共有し、レート制限設定時に接続あたり約0.5KBのメモリを節約します。外部サブスクリプションも接続ごとのメモリ使用を削減します。

- [#19751](https://github.com/emqx/emqx/pull/19751) [#19901](https://github.com/emqx/emqx/pull/19901) [#20223](https://github.com/emqx/emqx/pull/20223) 定期的なグローバルガベージコレクションはデフォルトで15分ごとに実行されます。各スイープはプロセステーブルを段階的に走査し、作業を時間に分散し、サービス停止時に停止します。無効化するには `node.global_gc_interval = disabled` を設定しノードを再起動してください。

- [#19763](https://github.com/emqx/emqx/pull/19763) [#19787](https://github.com/emqx/emqx/pull/19787) 起動時のメモリ使用量を約1.5MB削減し、小さな読み込み後の過大なソケットバッファのメモリ保持を減らしました。Erlang分散とクラスターRPCソケットバッファのデフォルトは1088 KiBになりました。

- [#19556](https://github.com/emqx/emqx/pull/19556) [#20106](https://github.com/emqx/emqx/pull/20106) 高いサブスクリプション変動時のSUBSCRIBEレイテンシを削減しました。レプリカノードは切断されたクライアントをバッチでレジストリから削除し、コアノードへの往復が遅い場合でもクライアントが早く再接続できます。

- [#19624](https://github.com/emqx/emqx/pull/19624) [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) 耐久ストレージはトランザクションあたりの操作を制限し、書き込みキューが設定値を超えると古いトランザクションを破棄します。耐久セッションはトランザクション競合の追跡に使うメモリを削減し、QoS 2パブリッシュ処理時に冗長なストレージ操作をスキップします。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのコンシューマはリプレイ開始・再開時に保持期間外のレコードをスキップし、保存済みアックを保持します。

- [#19217](https://github.com/emqx/emqx/pull/19217) メッセージキューとメッセージストリームは通常メッセージの保持期間が49.71日を超えても受け入れます。

#### プラグインとデプロイ

- [#17917](https://github.com/emqx/emqx/pull/17917) [#19608](https://github.com/emqx/emqx/pull/19608) [#19968](https://github.com/emqx/emqx/pull/19968) 新しい `emqx_bcast` プラグインは製品のオンラインデバイスへのブロードキャスト、選択デバイスへのバッチ配信、重複排除と有効期限付きのメッセージ事前登録をサポートします。`POST /api/v5/plugin_api/emqx_bcast/pub` でパブリッシュし、`GET /api/v5/plugin_api/emqx_bcast/metrics` でPrometheusメトリクスを取得します。バージョン0.4.5は再接続や所有権変更時にデバイスごとのQoS 1アック進捗を保持します。

- [#19948](https://github.com/emqx/emqx/pull/19948) Mapping Tables 0.2.0は `/api/v5/plugin_api/emqx_maptabs/` 以下にRESTエンドポイントを追加し、テーブルのアップロード、置換、読み取り、一覧、削除、再読み込みを可能にします。`plugin_api` スコープ付きAPIキーを使用します。ノードがアップロードや削除を確認できない場合、APIはHTTP 503を返しノード名を示します。再リクエストで変更適用を完了します。

- [#19801](https://github.com/emqx/emqx/pull/19801) プラグイン開発者は外部サブスクリプションハンドラでタグ付きプロセスモニターを使用可能です。各ハンドラは自身のモニター通知を受け取ります。

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` を設定すると特定ノードで事前インストール済みプラグインバージョンを起動します。パッケージは `plugins.install_dir` に展開済みでなければなりません。ノードはクラスター全体のプラグイン状態に関係なく起動時にプラグインを開始します。APIは `pinned` と報告し、ローカルCLIでライフサイクルを制御します。クラスター内で異なるバージョンを動かす場合は互換性が必要です。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しい `plugin_api` スコープはAPIキーとDashboardユーザーにプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、設定、ライフサイクル操作は引き続き `system` スコープが必要です。

- [#19931](https://github.com/emqx/emqx/pull/19931) プラグインがパブリッシュフックでメッセージの永続化を報告するための `emqx_message:mark_persisted/1` を追加しました。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04パッケージを追加しました。Debianパッケージは依存関係に `procps`、`adduser`、`awk` を宣言します。

#### データ統合

- [#19544](https://github.com/emqx/emqx/pull/19544) S3コネクターとファイル転送S3エクスポーターは明示的な署名用 `region` を受け入れます。省略時はエンドポイントからリージョンを推測し、AWS PrivateLinkホスト名も含みます。署名付きURLにも同じリージョンが適用されます。

### バグ修正

#### MQTT、セッション、ルーティング

- [#18438](https://github.com/emqx/emqx/pull/18438) [#19174](https://github.com/emqx/emqx/pull/19174) [#20103](https://github.com/emqx/emqx/pull/20103) [#20170](https://github.com/emqx/emqx/pull/20170) [#20210](https://github.com/emqx/emqx/pull/20210) MQTTパケットサイズチェックは固定ヘッダーを含みます。クライアント最大サイズと同じサイズの送信パケットも配信されます。`parse_unit = frame` の場合、TCP/TLSリスナーはCONNECTボディのバッファリング前に `mqtt.max_connect_packet_size` を強制します。確立済み接続では、`mqtt.max_packet_size` を超えるパケットは `frame_too_large` エラーになります。ストリーミングパーサは4バイト超のRemaining Lengthを拒否します。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20229](https://github.com/emqx/emqx/pull/20229) サブスクライバーの最大パケットサイズを超えるメッセージ破棄後もQoS 1/2の配信は継続されます。MQTT 3.xクライアントが過大パケットを送ると接続を閉じ、サブスクリプションや保留メッセージを含むセッションを保持します。

- [#19511](https://github.com/emqx/emqx/pull/19511) [#20283](https://github.com/emqx/emqx/pull/20283) EMQXは同一接続でDISCONNECT後に続くパケットや解析不能バイトを無視し、正常にDISCONNECTを完了します。

- [#19737](https://github.com/emqx/emqx/pull/19737) 同じトピックフィルターの他のサブスクライバーが解除または切断後にメッセージ受信が停止する問題を修正しました。

- [#20056](https://github.com/emqx/emqx/pull/20056) ルーティングスキーマv3では、クラスターから離脱またはダウン中のノードの共有サブスクライバーをスキップします。定期的に古いメンバーをクリーンアップします。

- [#20143](https://github.com/emqx/emqx/pull/20143) [#19612](https://github.com/emqx/emqx/pull/19612) ノード再起動直後に接続するクライアントの信頼性の高いセッションテイクオーバーを復元しました。MQTT 5.0は再認証時のメモリ内セッションテイクオーバーにWill Delayルールを適用します。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#19899](https://github.com/emqx/emqx/pull/19899) レテイナーの配信・パブリッシュレート制限のランタイム変更は即時反映されます。遅延パブリッシュ保持時間は遅延サブスクリプション統計から除外されます。

- [#19412](https://github.com/emqx/emqx/pull/19412) [#19703](https://github.com/emqx/emqx/pull/19703) [#20085](https://github.com/emqx/emqx/pull/20085) Sparkplug Bのメトリックエイリアスをトピックマウントポイントやデバイス誕生メッセージ前のノードデータ到着時に修正しました。大きな誕生メッセージはペイロード全体のデコードを必要としなくなりました。

- [#19925](https://github.com/emqx/emqx/pull/19925) 再パブリッシュは遅延メッセージをキュー入り時に成功としてカウントし、`messages.received` と対応するQoSカウンターを増加させます。拒否またはキュー満杯は失敗としてカウントされます。HTTPパブリッシュAPIは拒否された遅延パブリッシュに406を返します。`retainer.stop_publish_clear_msg = true` では新規遅延保持クリアは拒否され、既存のキュー入りクリアは予定通り残ります。

#### 耐久セッション、メッセージキュー、ストリーム

- [#20427](https://github.com/emqx/emqx/pull/20427) 耐久セッションの接続済みサブスクライバーは、耐久ストレージが学習したワイルドカードにマッチするトピックのメッセージをストレージ世代変更後も受信し続けます。以前はクライアント再接続後に配信再開していました。

- [#19668](https://github.com/emqx/emqx/pull/19668) メッセージストリームや保持メッセージを消費するクライアントの接続プロセスクラッシュによるメッセージ受信停止や切断の稀なケースを修正しました。これはセッションテイクオーバー後、`No Local` やメッセージ期限切れ、配信レート制限到達時に起こり得ました。配信レート制限到達時、メッセージキューとストリームはソースにメッセージを保持します。レート制限されたQoS 0ドロップは `delivery.dropped` メトリクスを増加させ、対応イベントを発行します。

- [#19216](https://github.com/emqx/emqx/pull/19216) [#19551](https://github.com/emqx/emqx/pull/19551) 期限切れレコードはラストバリューストリームとカウント・バイト制限付き通常ストリームから削除されます。耐久ストレージシャードはRaftリーダーシップ変更時の遅延トランザクション通知も許容します。

- [#19304](https://github.com/emqx/emqx/pull/19304) ネットワーク分断時の耐久セッションテイクオーバー、終了、期限切れを修正しました。期限切れタイマーはリトライし、セッション所有権を尊重します。切断セッションは正しい `awaiting_rel_cnt` を報告します。耐久ストレージはスラブ破棄後に再起動不要でディスクスペースを解放します。

- [#19572](https://github.com/emqx/emqx/pull/19572) [#19621](https://github.com/emqx/emqx/pull/19621) [#19652](https://github.com/emqx/emqx/pull/19652) 耐久セッションはコミットタイムアウトや非同期チェックポイント失敗から復旧します。チェックポイントタイマーはセッション間で負荷を分散します。

- [#19211](https://github.com/emqx/emqx/pull/19211) [#19259](https://github.com/emqx/emqx/pull/19259) [#19264](https://github.com/emqx/emqx/pull/19264) ラストバリューキューやカウント・サイズ制限付きキューの期限切れレコードのガベージコレクションを修正しました。コンシューマは再起動後に配信を再開し、ストレージサブスクリプション復元中に到着したアックを受け入れます。

- [#19753](https://github.com/emqx/emqx/pull/19753) [#19943](https://github.com/emqx/emqx/pull/19943) オフライン耐久セッションをREST API経由でキックできなかった問題を修正しました。耐久ストレージトランザクションリーダー停止時の過剰ログも削減しました。

#### リスナー、ゲートウェイ、クラスターリンク

- [#19581](https://github.com/emqx/emqx/pull/19581) [#20285](https://github.com/emqx/emqx/pull/20285) 6.1.0〜6.1.4を含む旧ノードからのローリングアップグレード時のノード退避を復元しました。退避後にエビクションエージェントが保持するセッションのキックや置換はクラッシュレポートを生成しません。

- [#19556](https://github.com/emqx/emqx/pull/19556) 一時的な障害後のetcdクラスター検出を修正しました。ノードはバックオフ付きで再接続し再登録します。

- [#19190](https://github.com/emqx/emqx/pull/19190) [#19600](https://github.com/emqx/emqx/pull/19600) ソケットバックエンドを使うTCPリスナーはリスニングソケットに受信・送信バッファサイズと `nodelay` を適用します。リスナーシャットダウンカウンターは早期クローズとアクセスルール拒否を区別します。IPv6専用やソケットチューニングオプション、PROXYプロトコルヘッダー処理を修正しました。TLS終端プロキシ背後のリスナーはPROXY v2ヘッダーが提供するクライアント証明書情報を利用します。

- [#19999](https://github.com/emqx/emqx/pull/19999) [#20126](https://github.com/emqx/emqx/pull/20126) [#20093](https://github.com/emqx/emqx/pull/20093) TLSリスナーはOTP 28で `ssl_options.gc_after_handshake` 有効時にポストハンドシェイクメモリを解放します。送信中のTLS接続のクローズは速やかに完了します。リスナーが拒否済みの接続クローズは不要なアクセプター警告をログしません。

- [#19632](https://github.com/emqx/emqx/pull/19632) [#19674](https://github.com/emqx/emqx/pull/19674) [#19679](https://github.com/emqx/emqx/pull/19679) [#19641](https://github.com/emqx/emqx/pull/19641) WSSリスナーは `ssl_options.handshake_timeout` を尊重します。CLIはランタイム変更後のWS/WSS接続制限を報告します。WebSocket上のMQTTは部分MQTTパケットで終わるメッセージのパケット順序を保持します。

- [#20259](https://github.com/emqx/emqx/pull/20259) CoAPは新しいアドレスのクライアントIDとトークン検証まで現在のUDPダウンリンクアドレスを保持します。DTLSセッションがクライアントを再開すると認可属性を保持し、最初にクライアント証明書を使った場合は同じ証明書を提示する必要があります。MQTT-SNのスリーピングクライアントは新しいアドレスで起床時にACLを保持します。

- [#20317](https://github.com/emqx/emqx/pull/20317) CoAPクライアントがクライアントIDとトークンで新しいDTLSセッションを再開すると、ゲートウェイクライアントリストと接続数に残ります。`GET /gateways/coap/clients/{clientid}` でクライアントを取得可能です。

- [#20410](https://github.com/emqx/emqx/pull/20410) UDP接続モードのCoAPは、メッセージIDが一致しても送信元アドレスが異なる接続要求を区別します。確立済みクライアントはアドレス変更後もクライアントIDとトークンが一致する再送を認識します。

- [#19676](https://github.com/emqx/emqx/pull/19676) [#20366](https://github.com/emqx/emqx/pull/20366) CoAP Observeクライアントは各Block2リクエストで新しいトークンを使えます。再登録はトークンとサブスクリプションオプションを更新します。DTLSセッション再開後も通知配信を継続し、REST API経由で追加されたサブスクリプションはゲートウェイマウントポイントを尊重します。

- [#19393](https://github.com/emqx/emqx/pull/19393) 再開したゲートウェイセッションはキューやストリーム有効時にフックエラーをログせずQoS 1/2メッセージを受信します。

- [#19059](https://github.com/emqx/emqx/pull/19059) [#19855](https://github.com/emqx/emqx/pull/19855) [#19741](https://github.com/emqx/emqx/pull/19741) STOMP、NATS、JT/T 808、GB/T 32960ゲートウェイのフレーム制限と断片化フレーム処理を修正しました。STOMPはハートビート後のフレームを処理し、トランザクション使用を制限し、コミット時に要求されたレシートを返します。NATSは制御ラインとペイロードに別々の制限を適用します。LwM2Mは再登録時にクライアントIDを検証します。

- [#19582](https://github.com/emqx/emqx/pull/19582) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SNはQoS -1パブリッシュに認証とパブリッシュ認可を適用します。フックとログは正しい接続拒否理由を報告します。

- [#19742](https://github.com/emqx/emqx/pull/19742) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20284](https://github.com/emqx/emqx/pull/20284) ゲートウェイWebSocketのキープアライブはプロトコルパケットをカウントします。WebSocketゲートウェイは省略可能なサブプロトコルの省略を受け入れ、要求されたサブプロトコルのみ返します。クライアントが省略した場合、OCPPはバージョン1.6を使います。ゲートウェイはライセンス拒否をクリーンに報告し、制限回復時に再接続を許可します。予期しないMQTTテキストフレームやOCPPバイナリフレームはデバッグレベルでログされます。

- [#19139](https://github.com/emqx/emqx/pull/19139) [#19885](https://github.com/emqx/emqx/pull/19885) [#19931](https://github.com/emqx/emqx/pull/19931) [#20250](https://github.com/emqx/emqx/pull/20250) [#20339](https://github.com/emqx/emqx/pull/20339) クラスターリンクはMQTT PINGでリモートブローカーをプローブし、設定されたQoS再送間隔を尊重し、レプリケーション操作タイプを検証します。リンクはMQTTプロパティとパブリッシャーID属性を転送し、プラグインローカルヘッダーは発信クラスターに留まります。デコード前に受信クラスターは約512MiBを超える転送ペイロードを拒否します。圧縮ペイロードは宣言された非圧縮サイズが同じ制限を超える場合も拒否します。

- [#19990](https://github.com/emqx/emqx/pull/19990) [#20150](https://github.com/emqx/emqx/pull/20150) [#20205](https://github.com/emqx/emqx/pull/20205) [#20438](https://github.com/emqx/emqx/pull/20438) `gen_rpc` を4.0.5に更新し、クラスターRPC認証を改善しました。着信クラスターRPC接続はTLSハンドシェイクを独立して完了します。

#### データ統合

- [#20406](https://github.com/emqx/emqx/pull/20406) MQTTコネクターとクラスターリンクは `ssl.managed_certs` で参照される管理対象証明書バンドルのTLSファイルを使用します。`ssl.versions` がTLS 1.2のみ許可する場合の接続失敗も修正しました。

- [#19117](https://github.com/emqx/emqx/pull/19117) [#19122](https://github.com/emqx/emqx/pull/19122) [#19885](https://github.com/emqx/emqx/pull/19885) MQTTアクションは接続障害時にメッセージをバッファリングします。コネクターのヘルスチェックはリモートブローカーのPINGRESPを待ち、QoS再送は設定された `retry_interval` を使います。

- [#19222](https://github.com/emqx/emqx/pull/19222) [#19249](https://github.com/emqx/emqx/pull/19249) [#19363](https://github.com/emqx/emqx/pull/19363) [#19386](https://github.com/emqx/emqx/pull/19386) Pulsar、MongoDB、Redis、PostgreSQL、Couchbaseの統合は `resource_opts.health_check_timeout` を尊重します。

- [#19619](https://github.com/emqx/emqx/pull/19619) [#19261](https://github.com/emqx/emqx/pull/19261) [#20060](https://github.com/emqx/emqx/pull/20060) HTTPアクションは非同期クエリ内で回復可能なHTTPレスポンスを即時再試行しません。アクションバッファは `resume_interval` と `request_ttl` に従い再試行します。HTTPベースのコネクター、認証者、認可者はTCPキープアライブを有効にします。高負荷時、HTTPアクションとGCP Pub/Subプロデューサーはリモートサーバーが接続を閉じた際の一時的な `einval` ソケットエラーを回復可能と扱います。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) Datalayers Arrow Flightコネクターはタイムアウトやソケット終了後に進行中のリクエストを解放します。アクションはDatalayersクライアントプロセスがクラッシュしても削除可能です。データベース選択エラーはデータベース名を示します。

- [#19287](https://github.com/emqx/emqx/pull/19287) [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) GreptimeDBは一部のポイントが検証失敗しても有効なポイントをバッチで書き込みます。書き込みテンプレートの文字列補間と整数サフィックス処理を修正しました。型付きタグは単一プレースホルダーの後にリテラル `i` または `u` サフィックスを指定します。既存タグ列の型が異なる場合は新しいメジャーメントに書き込み、GreptimeDBが意図した型で作成します。

- [#19690](https://github.com/emqx/emqx/pull/19690) [#18892](https://github.com/emqx/emqx/pull/18892) EMQX Tablesは既存テーブルに欠落列を追加し値を保存します。応答しないTablesバックエンドはノードのファイル・ログ操作を停止させません。

- [#19364](https://github.com/emqx/emqx/pull/19364) [#19870](https://github.com/emqx/emqx/pull/19870) PostgreSQLアクションはテーブルヘルスチェック後にトランザクションを開いたままにせず、プリペアドステートメント無効時の障害でバッファリング済みメッセージを失わないよう修正しました。

- [#19650](https://github.com/emqx/emqx/pull/19650) Oracle、PostgreSQL系、Cassandra、Datalayers Arrow Flightアクションは再接続コールバックをクリーンアップします。Oracleワーカーは削除済みアクションのSQLをリプレイせず現在のSQLテンプレートを検証し再接続します。

- [#19663](https://github.com/emqx/emqx/pull/19663) [#19845](https://github.com/emqx/emqx/pull/19845) MongoDB認証、認可、データ統合は接続再利用時に `overflow_ttl` と `overflow_check_period` を尊重します。MongoDBアクション追加は冗長なヘルスチェックの増加を防止します。

- [#20037](https://github.com/emqx/emqx/pull/20037) Redisアクションは一時的な接続、リダイレクト、サーバーエラーを再試行します。Redis認証タイムアウトはコネクター復旧中のバッファリングを許容します。

- [#19910](https://github.com/emqx/emqx/pull/19910) [#19995](https://github.com/emqx/emqx/pull/19995) RabbitMQは設定されたハートビート間隔を使用し、サーバーがサブスクリプションをキャンセルした後にソースを再サブスクライブします。

- [#19647](https://github.com/emqx/emqx/pull/19647) [#19664](https://github.com/emqx/emqx/pull/19664) [#19777](https://github.com/emqx/emqx/pull/19777) [#19670](https://github.com/emqx/emqx/pull/19670) S3 Direct Uploadは設定されたカスタムHTTPヘッダーを送信します。RocketMQアクションの削除はプロデューサーオプションとキャッシュ状態をクリアし、再作成時に再利用されません。Tablestoreアクションはコネクター共有時に別のアクション追加後も書き込みを継続します。

- [#19888](https://github.com/emqx/emqx/pull/19888) [#20003](https://github.com/emqx/emqx/pull/20003) [#20096](https://github.com/emqx/emqx/pull/20096) コネクターチャンネルは登録成功後に再試行を停止します。データ統合の再起動はソース、アクション、コネクター接続をクリーンアップします。KafkaとPulsarのプロデューサーアクションは非同期クエリモードでフォールバックアクションを呼び出します。

- [#19803](https://github.com/emqx/emqx/pull/19803) [#19934](https://github.com/emqx/emqx/pull/19934) GCP Pub/Subプロデューサーはログとトレースからリクエストボディをマスクします。バッファーワーカーは期限切れリクエスト後の繰り返しログを抑制します。

#### アクセス制御、設定、プラグイン

- [#20379](https://github.com/emqx/emqx/pull/20379) 管理対象証明書アップロードはPEM証明書、秘密鍵、パスワードを検証してから適用します。無効なアップロードはHTTP 400を返し既存ファイルを保持します。

- [#20378](https://github.com/emqx/emqx/pull/20378) [#20375](https://github.com/emqx/emqx/pull/20375) Dashboard OIDCシングルサインオンは設定更新と再起動時にファイルバックのクライアントシークレットを保持します。ACMEプラグインはバージョン0.2.1で証明書クライアントを2.0.6に更新しました。

- [#20190](https://github.com/emqx/emqx/pull/20190) [#19520](https://github.com/emqx/emqx/pull/19520) Dashboard LDAPシングルサインオンとLDAPバインド認証は空パスワードを不正としてLDAPサーバーにバインド要求を送らず拒否します。認証は空パスワードのバインドエラーをログしません。LDAP SSOバックエンドの繰り返し削除はHTTP 404を返し、バックエンドは再作成可能です。

- [#20246](https://github.com/emqx/emqx/pull/20246) [#20394](https://github.com/emqx/emqx/pull/20394) HTTP認証と認可はプレースホルダー置換後にドットセグメントを含むURLパスを拒否します。設定済みURLからドットセグメントを除去してください。認証は次の認証者へ継続し、認可はアクションを拒否します。

- [#19660](https://github.com/emqx/emqx/pull/19660) [#19689](https://github.com/emqx/emqx/pull/19689) Message Queue、ログ、Dashboard、コネクターアドレス、メッセージ変換の部分的設定マージを修正しました。TLS暗号スイート省略時は設定済みリストを保持し、リスナー設定のマージは削除済みデフォルトリスナーを保持します。

- [#19823](https://github.com/emqx/emqx/pull/19823) InfluxDB、GreptimeDB、Datalayersアクションの設定検証で操作キー・値や `write_syntax` 欠落を検出します。

- [#19034](https://github.com/emqx/emqx/pull/19034) [#19339](https://github.com/emqx/emqx/pull/19339) [#19358](https://github.com/emqx/emqx/pull/19358) [#19373](https://github.com/emqx/emqx/pull/19373) プラグインのインストールとロードを改善しました。EMQXが既に提供するアプリケーションをバンドルするパッケージも含みます。クラスター同期は要求されたプラグインバージョンの実行を維持します。ノード起動はローカルオーバーライドがあってもクラスター全体のプラグイン状態を保持します。

- [#19391](https://github.com/emqx/emqx/pull/19391) [#19700](https://github.com/emqx/emqx/pull/19700) 拒否されたプラグインアップロードは競合するロード済みバージョンを示します。部分的クラスターアップロード後のエラーは受け入れたノードをリストし、クラスター全体削除で除去可能です。

- [#19433](https://github.com/emqx/emqx/pull/19433) [#19448](https://github.com/emqx/emqx/pull/19448) プラグインとprotobufバンドルのアップロードAPIはHTTP 400で `BAD_FORM_DATA` を返し、期待されるフォームフィールドを示します。

- [#19702](https://github.com/emqx/emqx/pull/19702) [#20341](https://github.com/emqx/emqx/pull/20341) 明示的な `cacertfile` なしのアウトバウンドHTTPコネクターで使用するMozilla CAトラストストアを更新しました。特定の信頼アンカーが必要なサービスは明示的なCAファイルを設定してください。アウトバウンドHTTP統合やetcd、Kubernetesクラスター検出は国際化ドメイン名と証明書検証のライブラリも更新しています。

#### 管理、診断、ランタイム

- [#19435](https://github.com/emqx/emqx/pull/19435) [#19565](https://github.com/emqx/emqx/pull/19565) [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) DashboardとREST APIは認証失敗時やCORS有効時に有効なHTTP/2レスポンスを返します。MalformedなAuthorizationヘッダーはHTTP 401を返します。内部エラー応答とログはリクエスト値をマスクします。既存APIパスの未対応メソッドは `Allow` ヘッダー付きHTTP 405を返します。

- [#20326](https://github.com/emqx/emqx/pull/20326) エビクションエージェントが保持するMQTT接続・セッションのクラッシュレポートはタイプとサイズでデータを要約します。プロセスクラッシュレポートは最大16個のメールボックスエントリと16個のプロセス辞書エントリを要約し、省略数も示します。

- [#19560](https://github.com/emqx/emqx/pull/19560) [#19877](https://github.com/emqx/emqx/pull/19877) [#20296](https://github.com/emqx/emqx/pull/20296) `payload_encode = hidden` でのログフォーマットを修正し、トレースペイロード制限が無制限時に完全なペイロードを復元しました。空のシークレットはAPI応答とログで設定済み認証情報と区別可能です。

- [#19269](https://github.com/emqx/emqx/pull/19269) [#19441](https://github.com/emqx/emqx/pull/19441) [#19897](https://github.com/emqx/emqx/pull/19897) [#19166](https://github.com/emqx/emqx/pull/19166) 設定リロード、ネームスペースロード、リスナー検索、トピックルート、非ASCII名のライセンス情報のCLI出力を修正しました。クライアント一覧と排他サブスクリプションは同時変更に耐性があります。

- [#19616](https://github.com/emqx/emqx/pull/19616) [#19618](https://github.com/emqx/emqx/pull/19618) [#19895](https://github.com/emqx/emqx/pull/19895) [#18466](https://github.com/emqx/emqx/pull/18466) ライセンス監視はライセンス復活時に回復します。バックアップエクスポートは偽陽性のファイル読み込み警告を回避し、生成されたファイル名を監査ログに記録します。特殊文字を含むネームスペースはバックアップファイル一覧を取得可能です。

- [#19967](https://github.com/emqx/emqx/pull/19967) [#20126](https://github.com/emqx/emqx/pull/20126) [#20232](https://github.com/emqx/emqx/pull/20232) [#20234](https://github.com/emqx/emqx/pull/20234) QUICをquicer 0.4.13、Erlang/OTPを28.4.1-13に更新しました。ランタイムはHTTPクライアントのメモリ増加問題（JWKSリフレッシュ繰り返し含む）を修正し、外部ターム検証を改善しました。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) `emqx start` は既に起動中のノードを検出します。`emqx ertspath` は呼び出し元環境の `ERTS_DIR` を必要とせずErlangランタイムディレクトリを表示します。

## 6.2.3

*リリース日: 2026-08-21*

EMQX 6.2.3へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 改善点

#### アクセス制御

- [#17813](https://github.com/emqx/emqx/pull/17813) DashboardユーザーとAPIキーのエンドポイントは、権限スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他のスコープを混在させたスコープリストを拒否します。これら4つの権限スコープは管理者相当の権限を持つため、制限されたスコープリストと組み合わせても意味のある制限になりません。アカウントに管理者相当の権限を持たせる場合は権限スコープのみ、そうでなければ非権限スコープのみを使用してください。既存の混在スコープは次回更新まで動作しますが、更新時は分割が必要です。

- [#17980](https://github.com/emqx/emqx/pull/17980) 強化されたセキュリティプロファイルでは、サーバー発行のサブスクライブにトピック検証、認可、MQTT機能チェック、クライアントサブスクライブフックを適用します。

- [#18002](https://github.com/emqx/emqx/pull/18002) 強化されたセキュリティプロファイルでSAML応答とアサーションの署名検証をデフォルトで有効にしました。

- [#18296](https://github.com/emqx/emqx/pull/18296) 認証器の `precondition` 式（およびVariform式全般）で使える新関数 `is_jwt(value)` を追加しました。構造的にJWT（JWSコンパクト形式）であればtrueを返し、署名検証はしません。JWT認証器を非JWTパスワードのクライアントでスキップするのに便利です。特に強化セキュリティプロファイルで非JWT認証情報がJWT認証器により拒否される場合に有効です。

#### マルチテナンシー

- [#17732](https://github.com/emqx/emqx/pull/17732) APIキー作成・更新エンドポイントに `namespace` フィールドを追加しました。オペレーターは `role` 文字列内にネームスペースをエンコードする必要がなくなりました（既存の `ns:<namespace>::<role>` 形式は引き続き有効）。両方指定する場合は一致が必要です。

- [#17855](https://github.com/emqx/emqx/pull/17855) ネームスペーススコープ付きDashboard管理者は自分のネームスペース内のAPIキーを作成、一覧、読み取り、更新、削除できます。グローバルAPIキーや他ネームスペースのキーは作成できず、他ネームスペースのAPIキーは非表示です。

#### データ統合

- [#17933](https://github.com/emqx/emqx/pull/17933) RabbitMQコネクターは複数ノードの `servers` リスト（例：`rmq1:5672,rmq2:5672`）をサポートし、接続時フェイルオーバーとプール開始オフセットの回転を提供します。`servers` 未設定時は従来の `server`/`port` が有効です。

- [#17944](https://github.com/emqx/emqx/pull/17944) HTTPコネクターとHTTP認証・認可にOAuth2クライアントクレデンシャル認証を追加しました。有効時は設定済みトークンエンドポイントからアクセストークンを取得・更新し、アウトバウンドリクエストにBearer認証ヘッダーとして追加します。

  トークン取得不可時はコネクターのヘルスチェックが `disconnected` を報告します。OAuth2有効かつ `Authorization` ヘッダーを提供する設定は拒否されます。

  クライアントIDとシークレットはトークンリクエストボディのフォームフィールドとして送信します。HTTP Basic認証ヘッダーでの送信はサポートしません。

- [#18014](https://github.com/emqx/emqx/pull/18014) Datalayers Arrow Flightコネクターは自動的にプリペアドステートメントを再構築します。サーバーがプリペアドステートメントを失った場合（例：再起動後）、クライアントは自動的に再作成し書き込み操作を再試行し、書き込み失敗を回避します。

- [#18042](https://github.com/emqx/emqx/pull/18042) DynamoDBコネクターにAWS IAMロール認証を追加しました。

  アクセスキーIDとシークレットアクセスキーが両方省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時認証情報を取得し、有効期限前に更新します。

- [#18081](https://github.com/emqx/emqx/pull/18081) Snowflake Streamingアクションのレジリエンスを改善しました。チャネルの内部状態が同期外になるエラーが発生した場合、失敗した行を再試行し、手動介入なしにチャネルの再オープンを試みます。

- [#18085](https://github.com/emqx/emqx/pull/18085) Kafka、Confluent、Azure Event Hubsプロデューサーに以下の設定オプションを追加しました：

  - `max_batch_age`（アクション）：プロデューサーバッファに指定期間以上滞留したメッセージを破棄し、`dropped.expired` メトリクスを増加させます。デフォルトは `infinity`（破棄しない）。
  - `max_retries`（アクション）：失敗した再試行回数がこの値を超えたバッチを破棄し、`failed` メトリクスを増加させます。再試行カウンターはKafkaが明示的にエラーコードを返した場合のみ増加し、接続喪失後の再送は増加しません。デフォルトは `infinity`（無限再試行）。
  - `reconnect_delay`（アクション）：接続喪失後の再接続遅延。デフォルトは `2s`（従来はハードコード）。
  - `request_timeout`（コネクター）：Kafkaからの応答待ち時間。超過すると接続を再確立します。デフォルトは `30s`。

  Kafkaクライアントライブラリ（wolff 4.2.1）をアップグレードし、メモリモードバッファの `max_linger_time` サポートを復元しました。小さなバッチは `max_linger_time` まで待機してメッセージを集約し、プロデュース要求率を低減します。満杯バッチは遅延なしで送信されます。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリでJSON Schemaドラフト2019-09と2020-12をサポートしました。

- [#18137](https://github.com/emqx/emqx/pull/18137) GCP Pub/Subプロデューサーとコンシューマーは完全修飾トピックパス（`projects/<project-id>/topics/<topic-name>`）を受け入れます。これによりサービスアカウントのプロジェクト外のトピックにパブリッシュ・コンシューム可能です。ベアトピック名は従来通りサービスアカウントのプロジェクトに解決されます。コンシューマーのサブスクリプションはサービスアカウントのプロジェクトに作成され、トピック参照のみ別プロジェクトを指せます。

#### ルールエンジン

- [#18253](https://github.com/emqx/emqx/pull/18253) ルールエンジンSQL関数 `map_to_range(value, min, max)` と `hash_to_range(value, min, max)` を追加しました。値またはそのハッシュを指定範囲の整数にマップします。シャーディングやバケット分割に有用です。例：`hash_to_range(nth(2, tokens(topic, '/')), 0, 3)` でデバイス群を4つのルールに分散可能。

- [#18306](https://github.com/emqx/emqx/pull/18306) LZ4フレーム圧縮・解凍のルール関数 `lz4_compress` と `lz4_uncompress` を追加しました。

#### プラグイン

- [#18012](https://github.com/emqx/emqx/pull/18012) EMQX REST API経由の同期MQTTリクエスト/レスポンスフローを提供する `emqx_sync_request` プラグインを追加しました。ノードローカルCLI診断でリクエストカウンターと現在の保留状態を確認可能です。

- [#18353](https://github.com/emqx/emqx/pull/18353) ルールSQL用の名前付きマッピングテーブルを提供する新プラグイン `emqx_maptabs` を追加しました。

  JSONファイルからテーブルを初期化し、ルールエンジンのホットパスから高速に参照可能です。新関数 `maptab_lookup(Table, Key)`、`maptab_lookup(Table, Key, Field)`、`maptab_lookup(Table, Key, Field, Default)` は長い `CASE ... WHEN ... THEN` を単一のテーブル参照に置き換え、取得したフィールドは組み込みの `subbits` 関数でバイナリペイロードのデコードに直接利用できます。

  `emqx ctl maptabs` CLIでテーブルのロードや削除を行うとクラスター全体に変更が複製され、更新時にダウンしていたノードは再参加時に自動追従します。

  プラグイン設定で安全制限を提供します：`max_tables`（デフォルト100）、`max_rows_per_table`（デフォルト10,000）、`max_table_file_bytes`（デフォルト10,000,000）。

#### パッケージング

- [#18037](https://github.com/emqx/emqx/pull/18037) Enterprise Linux 10（RHEL 10、Rocky Linux 10、互換ディストリビューション）用パッケージを追加しました。

- [#18127](https://github.com/emqx/emqx/pull/18127) macOS 26（Tahoe）パッケージのリリースを開始しました。

#### パフォーマンス

- [#18185](https://github.com/emqx/emqx/pull/18185) サブスクリプションHTTP APIの深いページクエリを改善しました。ターゲットノードごとにメモリ内サブスクリプション行を集約し、ページネーションバッチごとのRPCを回避します。

- [#18229](https://github.com/emqx/emqx/pull/18229) データ統合送信パスのCPUオーバーヘッドを削減しました。アクションやソースでないリソースを経由するメッセージごとにフォーマット済みエラーストリングを構築しなくなり、高負荷時の長スケジューラ警告を防止します。

### バグ修正

#### コアMQTT機能

- [#17895](https://github.com/emqx/emqx/pull/17895) 管理対象証明書バンドルからファイルベース証明書へのTLSリスナー切り替えは、参照バンドルが既に削除されていても成功するようになりました。

- [#17911](https://github.com/emqx/emqx/pull/17911) Erlang/OTP `ssl` アプリケーションがサポートする場合、DTLSリスナーで `ECDHE-PSK-CHACHA20-POLY1305` 暗号スイートの検証を許可しました。

- [#18102](https://github.com/emqx/emqx/pull/18102) 配信レート制限が設定されたセッションでQoS 1/2メッセージが順序通りに届かない問題を修正しました。後続メッセージはブロックされたメッセージが送信可能になるまでキューに保持されます。

- [#18108](https://github.com/emqx/emqx/pull/18108) 参照中の管理対象証明書バンドル（またはそのファイル）の削除は、参照設定を明示的に列挙したエラーで常に失敗します。`force_delete` クエリパラメータはチェックをバイパスしなくなり、APIスキーマから削除されました。

  さらに、証明書バンドルがディスクにないリスナーを参照している場合、Prometheus統計エンドポイントは完全に失敗せず、該当リスナーは証明書有効期限メトリクスから除外され警告をログします。

- [#18111](https://github.com/emqx/emqx/pull/18111) `mqtt.strict_mode` 有効時、MQTT v3.1のCONNECTパケットでユーザー名フラグなしにパスワードフラグが立っている場合は拒否します。これはMQTT v3.1.1の既存動作と一致します。MQTT v3.1仕様ではユーザー名なしでパスワードを送るのは無効です。

  接続ログの可読性も向上しました。CONNECTパケットトレースはパスワード未指定時に `Password=undefined` と表示し、空パスワードと区別します。ログの `peername` フィールドは常に `10.0.0.1:54123` のようなプレーン文字列で表示されます。

- [#18181](https://github.com/emqx/emqx/pull/18181) バースト値0のレートリミッターが追加のバーストを許可していた問題を修正しました。これによりMQTT配信メッセージレート制限などが設定より緩くなっていました。

- [#18236](https://github.com/emqx/emqx/pull/18236) ソケットバックエンドのTCPリスナーで、準備完了していないソケットに対する準備信号が届くことがあり、高負荷時にクライアントが予期せず切断される問題を修正しました。

- [#18357](https://github.com/emqx/emqx/pull/18357) [#18375](https://github.com/emqx/emqx/pull/18375) ノード起動完了までMQTT接続を拒否し、認証・認可・プラグインフックが有効になる前にリスナーがトラフィックを処理しないようにしました。

  `GET /status` APIは起動完了までHTTP 503を返し、ロードバランサーが新規接続を他ノードにルーティング可能にします。

  起動完了前にノードへのクラスター参加要求は再試行を促すメッセージで拒否されます。

- [#18585](https://github.com/emqx/emqx/pull/18585) 新しい接続が同じクライアントIDを引き継ぐ場合、接続が存続しないセッションは終了します。これはMQTT仕様に準拠し、Session Expiry Interval 0のMQTT 5クライアントやClean Session 1のMQTT 3.1.1クライアントを含みます。

  修正前は新接続が旧セッションのサブスクリプションやキューを引き継ぎ、Will Delay Intervalが0より大きいWillメッセージが黙って破棄されていました。修正後は新接続は新規セッション（CONNACK Session Present 0）を開始し、旧接続はDISCONNECT（理由コード0x8E）を受け取り、Willメッセージがあればテイクオーバー時にパブリッシュされます。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTTおよびゲートウェイリスナーの名前は64バイト以内でサポートされる形式でなければならず、違反すると明確な `BAD_REQUEST` 応答で拒否されます。既存の長い名前は編集可能です。

- [#18959](https://github.com/emqx/emqx/pull/18959) MQTTリスナーは最初のパケットがCONNECTでない場合、パケットボディを読む前に即座に接続を閉じます。

- [#19144](https://github.com/emqx/emqx/pull/19144) セッションレジストリのクリーンアップ中にクライアントが切断されても処理を継続するよう修正しました。

#### ルールエンジン

- [#18303](https://github.com/emqx/emqx/pull/18303) Sparkplug Bのエイリアス名マッピングはMQTTクライアントが直接パブリッシュしたメッセージのみで維持されます。ブリッジや内部経路経由のメッセージは共有しません。これにより、あるパブリッシャーのマッピングが他のパブリッシャーのメトリックに適用されることを防ぎます。結果として、`spb_decode` はMQTTブリッジ経由のデータメッセージでエイリアスをメトリック名に解決しなくなりました。

- [#18388](https://github.com/emqx/emqx/pull/18388) ネームスペースに属するルールの `republish` アクションを修正しました。`rule_engine.limit_selects_in_namespace` が有効（デフォルト）の場合、再パブリッシュメッセージはルールのネームスペース（`<namespace>/<topic>`）でパブリッシュされ、ルールの `SELECT` 側と同じネームスペース境界を遵守します。既に `<namespace>/` で始まるレンダリング済みトピックは変更されません。`rule_engine.limit_selects_in_namespace = false` で従来動作に戻せます。

- [#18527](https://github.com/emqx/emqx/pull/18527) スキーマ検証、メッセージ変換、ルールエンジントピックインデックステーブルが利用不可時に発生する繰り返しの `badarg` エラーを修正しました。該当パブリッシュは検証・変換・ルール不適用として処理され、スロットルされた `topic_index_table_missing` メッセージをログに出します。インデックステーブルは所有プロセス再起動後も生存し、アプリケーション終了時にフックより先に削除されるため、パブリッシュ時にテーブルが欠落する既知のウィンドウを除去します。

- [#19099](https://github.com/emqx/emqx/pull/19099) ルールエンジンの一部SQL関数を改善し、各ルールが同じネームスペース内のルールで書き込まれたデータのみアクセス可能にしました。グローバルネームスペースのルールは引き続きグローバルデータ空間を共有します。

#### データ統合

- [#17598](https://github.com/emqx/emqx/pull/17598) MongoDB 8.0以降で認証が必要な場合の接続失敗を修正しました。ドライバーは認証前に `buildInfo` を問い合わせて認証方式を選択していましたが、MongoDB 8.0は認証済み呼び出し元のみ許可します。ドライバーはプローブをスキップし、全サポートMongoDBで受け入れられるSCRAM-SHA-1を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備・状態チェックでSQLを実行せず解析し、サポートされないトップレベルDDL/DCL/TCL文を拒否します。ペイロードプレースホルダーが最後のバインドパラメータの場合の4000バイト超のテキストペイロード対応も改善しました。

- [#17625](https://github.com/emqx/emqx/pull/17625) GCP PubSub Consumerソースで、サービスアカウントにトピックのサブスクリプション作成権限がない場合、権限付与後も `connected` にならない問題を修正しました。

- [#17633](https://github.com/emqx/emqx/pull/17633) 6.1.2および6.2.1で導入された問題を修正しました。TLS経由のMQTTブリッジとクラスターリンク接続が短時間のトラフィック後にスタックすることがありました。影響ノードは `unexpected_event ... ssl_passive ...` エラーを繰り返しログしていました。EMQXは `emqtt` 1.15.3をバンドルし、報告済みバグを修正しました。

- [#17649](https://github.com/emqx/emqx/pull/17649) GCP PubSub Consumerコネクターの開始・停止応答性を改善しました。接続が遅いか多忙な場合、タイムアウトで設定と不整合な状態になることがありました。

- [#17681](https://github.com/emqx/emqx/pull/17681) プリペアドステートメント無効時のPostgreSQLコネクターのバッチ書き込みを修正しました。以前は同一接続の並行バッチが生SQL解析を混在させ、PostgreSQLプロトコルエラーを起こしていました。テーブル存在チェックもコネクター作業者で直列化し、バッチ実行との混在を防止します。

- [#17701](https://github.com/emqx/emqx/pull/17701) バッチSQLテンプレートが行を返す場合（例：`SELECT ...`）の混乱を招く `badarith` エラーを修正しました。PostgreSQLアクションのバッチ処理は行返却SQLをサポートしません。EMQXはクラッシュせず明確な非対応SQLエラーを返します。

- [#17717](https://github.com/emqx/emqx/pull/17717) Confluent ProducerコネクターでTLSピア検証を有効にするオプションを追加しました。

- [#17718](https://github.com/emqx/emqx/pull/17718) GCP PubSub Producer/ConsumerおよびBigQueryコネクターでTLSピア検証を有効にするオプションを追加しました。

#### クラスター

- [#17995](https://github.com/emqx/emqx/pull/17995) 永続化された `mqtt.max_packet_size` がローカル設定と異なるクラスターにノードが参加する際のノード終了問題を修正しました。EMQXはリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQXアプリケーション起動時に同期済み設定からリスナーを作成します。

- [#17999](https://github.com/emqx/emqx/pull/17999) コミュニティ（シングルノード）ライセンスのノードがクラスター機能ライセンスを持つノードのクラスターに参加する際の起動クラッシュループを修正しました。参加ノードはクラスタライセンス同期を一定期間待機し、同期後に起動します。期間内にクラスタライセンスが得られない場合は拒否されます。

- [#18077](https://github.com/emqx/emqx/pull/18077) ノードが完全起動前に `cluster join` リクエストを受けた場合のクラッシュを修正しました。リクエストは明確なエラーメッセージで拒否され、ノード起動後に再試行してください。

#### アクセス制御

- [#17806](https://github.com/emqx/emqx/pull/17806) データバックアップのインポート・エクスポートは最小権限の原則に合わせて調整されました。`user_management` と `api_key_management` の両方を含まないスコープセットのDashboardユーザーは `dashboard_users` と `api_keys` テーブルセットを含むアーカイブのインポート・エクスポートができなくなりました。グローバル管理者と必要なスコープを持つAPIキー呼び出しは影響を受けません。

- [#17853](https://github.com/emqx/emqx/pull/17853) コネクターデバッグログのHTTPリクエストヘッダーの機微情報マスキングを改善しました。`x-api-key`、`x-auth-token`、`api-key`、`cookie` ヘッダーはコネクターステートでシークレットとして保存され、トレース・デバッグレベルのログ出力時に値が表示されません。共有ヘッダーマスキングヘルパーはテンプレートパーサーが生成するiolist形式のヘッダー名も認識します。

- [#17871](https://github.com/emqx/emqx/pull/17871) ネームスペース外のスーパーユーザー作成はビルトインデータベースユーザーの一括インポートやブートストラップファイルで拒否されるようになりました。該当行は失敗扱いで保存されません。

- [#17974](https://github.com/emqx/emqx/pull/17974) 接続ログでMQTTパケットの生データはデフォルトでマスクされます。信頼済みクライアントIPはリスナーごとに許可リスト化可能です。

- [#18005](https://github.com/emqx/emqx/pull/18005) CLI監査ログに機微なコマンド引数が保存される問題を修正しました。

- [#18009](https://github.com/emqx/emqx/pull/18009) 管理者とAPIキーのロールが暗黙的に持つデフォルトスコープ（`unset` 表示）を一貫して扱うようにしました。読み書きは同等のスコープリストを受け入れ、将来のスコープ追加を自動的に反映します。

  - DashboardユーザーAPIでデフォルト管理者のメモ（説明）だけを編集しても失敗しなくなりました。スコープリストがロールの暗黙的完全セット（`unset`）に一致する場合は「明示的スコープなし」と扱います。
  - [#18196](https://github.com/emqx/emqx/pull/18196) APIキー作成・更新リクエストは同様に扱います。読み取りで返された値を再送信しても失敗しません。
  - [#18221](https://github.com/emqx/emqx/pull/18221) デフォルト管理者は起動時に明示的スコープリストで作成されなくなり、既存の明示的リストは起動時に暗黙的形式に更新されます。

- [#18146](https://github.com/emqx/emqx/pull/18146) Dashboardと管理APIのスコープベース認可を強化し、同等のリクエストパスで一貫してアクセス制御チェックを適用するようにしました。

- [#18177](https://github.com/emqx/emqx/pull/18177) `frame_parse_error` ログで、`allow_log_packet_data_from` に含まれないクライアントのパケットデータが `received_prefix` に露出する問題を修正しました。

- [#18204](https://github.com/emqx/emqx/pull/18204) データバックアップアーカイブのインポート検証を強化し、バックアップファイルの内容が対象テーブルにのみ復元されるようにしました。

- [#18225](https://github.com/emqx/emqx/pull/18225) APIキーのブートストラップファイルで読み込み時にドロップされたスコープ名の警告を改善しました。理由別（不明スコープ名、パブリッシャーロールに許可されないスコープ、他スコープと併用不可の権限スコープ）にグループ化して報告します。以前はすべて不明スコープ名として報告されていました。

- [#18314](https://github.com/emqx/emqx/pull/18314) GCPコネクター（GCP PubSub Producer/Consumer、BigQuery）でJSONサービスアカウント認証を使う場合、サービスアカウントJSON値をマスクします。

- [#18330](https://github.com/emqx/emqx/pull/18330) 読み取り専用RESTエンドポイントでのシークレットマスキングを強化しました。対象はリスナー、ExHook、監査ログエンドポイントです。

- [#18344](https://github.com/emqx/emqx/pull/18344) HOCONを0.46.3にアップグレードしました。このリリースは配列型設定フィールド内の機微値を `******` と表示し、設定検証エラーログで機微値を表示しなくなりました。

- [#18386](https://github.com/emqx/emqx/pull/18386) クエリ文字列認証を使うInfluxDB v1コネクター（Datalayers含む）でパスワードがログに平文で出力される問題を修正しました。

- [#18391](https://github.com/emqx/emqx/pull/18391) 認証キャッシュキーの衝突を修正しました。フィールド値の連結が同じバイト列になる異なる認証情報が同じキャッシュエントリを共有し、あるクライアントが他のクライアントの認証結果をキャッシュTTL内に受け取る問題がありました。

#### マルチテナンシー

- [#17807](https://github.com/emqx/emqx/pull/17807) ネームスペース管理者は独立したデータバックアップ領域を持ちます。エクスポート、アップロード、一覧、ダウンロード、インポート、削除は自身のネームスペースのバックアップに限定されます。グローバルバックアップや他ネームスペースのバックアップは見えず操作できません。

  グローバル管理者は引き続きグローバルバックアップを管理可能で、`namespace` クエリパラメータで特定ネームスペースのバックアップを操作可能です。

- [#17975](https://github.com/emqx/emqx/pull/17975) `/tracing` 設定エンドポイント（`PUT /api/v5/tracing`）はグローバル管理者に制限されました。ネームスペーススコープのDashboard管理者とAPIキーはグローバル `[trace]` 設定を変更できず、HTTP 403が返ります。

- [#18008](https://github.com/emqx/emqx/pull/18008) グローバル管理者は `namespace` クエリパラメータを渡してネームスペースバックアップをインポート・アップロード可能になりました。ネームスペース管理者はパラメータを無視し自身のネームスペースに限定されます。これは一覧・ダウンロードと一貫しています。

- [#18117](https://github.com/emqx/emqx/pull/18117) ネームスペース削除時にビルトインデータベース認証ユーザー（パスワード・SCRAM）と認可ルールも削除されるようになりました。以前は削除後も残存し、同名ネームスペース作成時に復活していました。

  さらに `emqx ctl mt purge_ns <namespace>` CLIコマンドを追加し、ネームスペースとその全データを削除可能にしました。冪等でネームスペースの存在を問わず実行可能です。削除中断時の残存データの最終手段として使えます。

#### ゲートウェイ

- [#17796](https://github.com/emqx/emqx/pull/17796) UDPソースポートが最近切断されたデバイスで使用されていた場合に新デバイス接続でMQTT-SNゲートウェイクラッシュが起きる問題を修正しました。古いチャネルは正常に退避され、新接続は新規セッションとして処理されます。

- [#17805](https://github.com/emqx/emqx/pull/17805) ゲートウェイの再ロードが途中中断後に `already_started` エラーで失敗する問題を修正しました。失敗時のロックプロセスは自動回収され、次のロードはクリーンな状態から開始されます。

- [#17815](https://github.com/emqx/emqx/pull/17815) MQTT-SN UDPセッションルーティングを修正しました。UDPソースタプルが変わるか再利用される場合、パケットはパケット内のClientIdでルーティングされ、スリーピングセッションは異なるUDPソースタプルから再開可能で、再利用されたUDPソースタプルが別のClientIdのパケットを古いセッションに届けることを防止します。

- [#17888](https://github.com/emqx/emqx/pull/17888) LwM2Mゲートウェイが登録・更新MQTTレポートに `password`、`secret`、`private_key`、`access_token` といった機微なREGISTERクエリフィールドを含める問題を修正しました。

- [#18051](https://github.com/emqx/emqx/pull/18051) CoAPデバッグログで機微なURIクエリ値が漏洩する問題を修正しました。

#### プラグイン

- [#17861](https://github.com/emqx/emqx/pull/17861) ノード起動または再参加時にクラスターのプラグイン設定に存在しないローカルプラグインパッケージを削除しないようにし、以前のプラグイン起動動作を復元しました。

- [#17884](https://github.com/emqx/emqx/pull/17884) クラスターのプラグイン設定に存在せずローカルで起動していない古いアンパック済みプラグインディレクトリを無視するようプラグイン管理HTTP APIを修正しました。

  これらの古いパッケージはプラグイン一覧・詳細・設定・スキーマレスポンスに表示されず、操作APIで操作できず、HTTPインストールAPIでの再インストールを妨げません。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。

  プラグインパッケージがアンパック済みで `plugins.states` に有効・無効のいずれでもない場合、起動時とHTTP APIアクセス時にエラーをログに出します。

- [#17932](https://github.com/emqx/emqx/pull/17932) CLI経由のプラグインインストール時の `failed_to_get_plugin_config_from_cluster` 警告を修正しました。`emqx ctl plugins install` は `fresh_install` モードでプラグインをインストールし、新規プラグインのクラスター設定検索をスキップしてクラスター内の全ノードでの警告を回避します。

  `emqx ctl plugins install` にクラスター全体インストール用の `--cluster` フラグを追加しました。指定時は実行中全ノードにパッケージを配布・インストールします。

- [#18018](https://github.com/emqx/emqx/pull/18018) プラグインパッケージのインストール時にアプリケーション宣言、設定スキーマ、デフォルト設定の検証前にコードをロードしていた問題を修正しました。

- [#18153](https://github.com/emqx/emqx/pull/18153) ルートJSON値の型が誤っている場合にプラグイン設定APIが `500 INTERNAL_ERROR` ではなく読みやすい検証エラーを返すよう修正しました。

- [#18333](https://github.com/emqx/emqx/pull/18333) `emqx_plugins` をアプリケーション依存リストに宣言するプラグインのノード再起動後の起動失敗を修正しました。

  プラグインはプラグインサブシステム起動中に起動されます。`emqx_plugins` を依存に宣言するとプラグイン自身の起動がプラグインサブシステムの起動待ちとなり、タイムアウトしてプラグインが有効だが動作しない状態になります。EMQXはこの依存宣言を無視し、プラグイン開発者に削除を促す警告をログに出します。

  タイムアウトでプラグイン起動に失敗した場合、エラーログに起動時に動作していなかった依存アプリケーションを列挙します。

- [#18337](https://github.com/emqx/emqx/pull/18337) 全EMQXアプリケーション起動後にプラグインを起動するようにしました。プラグインは任意のEMQXアプリケーションを `applications` リストに宣言可能です。以前は起動遅延アプリケーション（例：`emqx_management`）を宣言したプラグインはノード再起動後に起動失敗していました。

#### 可観測性

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクオータ超過パケットメトリクスをPrometheusで `emqx_packets_publish_quota_exceeded` として公開しました。

- [#18114](https://github.com/emqx/emqx/pull/18114) クラスター参加中のノードでDashboardメトリクスAPI（`GET /api/v5/monitor_current` と `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加中ノードのアプリケーション再起動中にメトリクスサンプリングが失敗しても、残りの到達可能ノードの集計結果を返し、警告をログに出してリクエスト全体の失敗を防止します。

  また、`DELETE /api/v5/monitor` の成功時に毎回ログされていた不要な `clear_monitor_metrics_rpc_errors` 警告を修正しました。

- [#18183](https://github.com/emqx/emqx/pull/18183) マルチテナンシー機能が有効でない場合にPrometheusメトリクス収集が繰り返し失敗し（スクレイプごとにエラーをログ）、名前空間セッション、認証、認可メトリクスが省略される問題を修正しました。

- [#18292](https://github.com/emqx/emqx/pull/18292) 存在しないネームスペースの `/prometheus/namespaced_stats` エンドポイントがゼロ値メトリクスを返す問題を修正しました。要求されたネームスペースが不明な場合、そのメトリクスは出力から省略され、全ネームスペースのメトリクス収集と一貫します。

#### ファイル転送

- [#18069](https://github.com/emqx/emqx/pull/18069) ファイル転送ファイルAPI（`GET /api/v5/file_transfer/files`）で非ASCII文字（例：漢字）を含むファイル名の一覧取得が500エラーになる問題を修正しました。

#### デプロイメント

- [#17877](https://github.com/emqx/emqx/pull/17877) `emqx-enterprise` Helmチャートでノードのホスト名に `svc.cluster.local` をハードコードしていた問題を修正しました。DNSドメインが `cluster.local` でないKubernetesクラスターでは、名前解決不能なFQDNをノードが自己名付けし、Erlang分散が起動せずクラスター形成に失敗していました。ホスト名はチャートの `clusterDomain` 値に従うようになりました。

---

（以下、6.2.2以降のリリースノートも同様の形式で翻訳されます）
