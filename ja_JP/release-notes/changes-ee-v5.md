# EMQX Enterprise Version 5

## 5.10.6

*リリース日: 2026-12-07*

### 概要

EMQX Enterprise 5.10.6では、アイドル状態のMQTT接続のメモリ使用量を削減し、クラスター分断後の共有サブスクリプションを復元し、プラグインおよびデータ統合のリカバリを改善しました。Ubuntu 26.04パッケージを追加しています。アップグレード前に、混在バージョンクラスターの設定、CONNECTのUser Property制限、および遅延応答を受ける可能性のあるHTTPアクションを確認してください。

### アップグレードノート

- [#19454](https://github.com/emqx/emqx/pull/19454) クラスターに5.3.0より古いノードが含まれる場合、アップグレード前にログで`gen_rpc_insecure_fallback`を確認してください。`rpc.insecure_fallback`のデフォルトは`false`に変更されました。古いピアを接続したままにする必要がある場合は、すべてのノードで明示的に`true`に設定してください。

- [#18983](https://github.com/emqx/emqx/pull/18983) MQTT 5クライアントは、デフォルトでCONNECTプロパティに最大100ペア、Willプロパティにさらに100ペアのUser Propertyを送信できます。必要に応じて`mqtt.max_connect_user_properties`を調整するか、`infinity`に設定してください。MQTTリスナーはCONNECTを最初のパケットとして要求するようになりました。

- [#19253](https://github.com/emqx/emqx/pull/19253) 長いリクエストタイムアウトを持つHTTPベースのコネクターでは、`max_inactive`を最長の予想応答時間以上に設定してください。HTTP接続に未処理のリクエストがある場合、EMQXは最後にリクエストを送信してから60秒と`max_inactive`の大きい方の時間が経過すると再接続を試みます。デフォルトのタイムアウト設定は変更されていません。

- [#19716](https://github.com/emqx/emqx/pull/19716) [#20116](https://github.com/emqx/emqx/pull/20116) バンドルされたCA証明書を使用する送信HTTPSコネクターを確認してください。本リリースでは2026年10月20日付のMozilla CAセットに更新し、Hackneyの証明書パス検証も更新しました。特定の信頼アンカーが必要な場合は`cacertfile`を明示的に設定してください。

- [#20156](https://github.com/emqx/emqx/pull/20156) 大きなHTTPヘッダーを送信するクライアントおよび統合を確認してください。ダッシュボード、REST API、WebSocketリスナーはデコード済みHTTP/2ヘッダーに32 KBの制限を設け、HTTP/1.1リクエストで100行を超えるヘッダーはHTTP 431を返します。32 KB制限はExHookおよびExProtoサーバーからのgRPC応答ヘッダーおよびトレーラーにも適用されます。

- [#20192](https://github.com/emqx/emqx/pull/20192) `plugins.install_dir`を変更するには、設定ファイルまたは`EMQX_PLUGINS__INSTALL_DIR`で設定し、ノードを再起動してください。

- [#19883](https://github.com/emqx/emqx/pull/19883) プロセス環境変数を読み取るルールSQLを`jq`に更新しました。`env`および`$ENV`は空のオブジェクトを返します。

- [#19030](https://github.com/emqx/emqx/pull/19030) [#19305](https://github.com/emqx/emqx/pull/19305) `GET /api/v5/configs`のプレーンテキストエクスポートにはグローバル管理者アカウントを使用し、バックアップファイルのダウンロードには管理者アカウントを使用します。ビューアは編集済みJSON構成とバックアップファイル一覧へのアクセスを維持します。

### 強化点

#### メモリとネットワーク

- [#19850](https://github.com/emqx/emqx/pull/19850) アイドルMQTT接続は`mqtt.idle_timeout`の半分経過後に休止状態になり、3秒から15秒の範囲で制限されます。休止中の接続はキープアライブチェック間も休止状態を維持できます。キープアライブの期限タイミングは変更ありません。

- [#19750](https://github.com/emqx/emqx/pull/19750) [#19852](https://github.com/emqx/emqx/pull/19852) 定期的なグローバルガベージコレクションはデフォルトで15分ごとに実行されます。各スイープはCPUスパイクを減らすため、間隔の前半に分散して作業を行います。`node.global_gc_interval`を`disabled`に設定すると無効化できます。

- [#19764](https://github.com/emqx/emqx/pull/19764) Erlang分散およびクラスターRPCソケットバッファのデフォルトは1088 KiBに設定されました。これにより、大きな読み込みの後に小さな読み込みが続いた場合のメモリ保持が削減されます。

#### プラグインとデプロイ

- [#19106](https://github.com/emqx/emqx/pull/19106) [#19285](https://github.com/emqx/emqx/pull/19285) パブリッシュフックはプラグインがメッセージをパーシステンスしたことを報告可能になりました。HTTPパブリッシュAPIはサブスクリプションが一致しなくてもHTTP 200とメッセージIDを返します。クラスターリンクはメッセージを保存したクラスター内でパーシステンス状態を保持します。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04パッケージを追加しました。

### バグ修正

#### MQTTとクラスタリング

- [#20065](https://github.com/emqx/emqx/pull/20065) [#20142](https://github.com/emqx/emqx/pull/20142) ルーティングスキーマv3では、コアノード間の分断が修復された後に共有サブスクリプションが復元されます。EMQXはダウンまたはクラスターを離脱したノード上のメンバーへのメッセージ配送を停止します。クラスターを離脱したノードのメンバーや15分間ダウン状態のレプリカノード上のメンバーは削除されます。

- [#19147](https://github.com/emqx/emqx/pull/19147) [#20141](https://github.com/emqx/emqx/pull/20141) クライアントがスイープ中に切断してもセッションレジストリのクリーンアップは継続されます。ノード再起動直後に接続したクライアントも登録を保持し、同じクライアントIDでの後続接続がセッションを引き継げます。

- [#19643](https://github.com/emqx/emqx/pull/19643) [#19730](https://github.com/emqx/emqx/pull/19730) [#20140](https://github.com/emqx/emqx/pull/20140) WebSocket接続は、完全なMQTTパケットに続いて不完全または無効なパケットが含まれるフレームでパケット順序を保持します。EMQXは不正な可変バイト整数とUser Propertiesを一貫して処理します。避難やリバランス後の通常のセッション期限切れはエラーログを生成しません。

- [#20239](https://github.com/emqx/emqx/pull/20239) コアノードの参加・離脱やノードの正常シャットダウン時に発生する断続的なローカルルーティングシャードのクラッシュを修正しました。

- [#20029](https://github.com/emqx/emqx/pull/20029) [#20203](https://github.com/emqx/emqx/pull/20203) MQTT-SNはQoS -1のパブリッシュにゲートウェイ認証とパブリッシュ認可を適用します。クラスターリンクはルートレプリケーション操作を検証します。

- [#20124](https://github.com/emqx/emqx/pull/20124) [#20233](https://github.com/emqx/emqx/pull/20233) Erlang/OTPを27.3.4.2-11に更新しました。JWT認証者のJWKS更新など長時間動作プロセスに影響したHTTPクライアントのメモリリークを修正し、Erlang外部形式デコードの信頼性を向上させました。

- [#19431](https://github.com/emqx/emqx/pull/19431) [#19989](https://github.com/emqx/emqx/pull/19989) [#20149](https://github.com/emqx/emqx/pull/20149) [#20194](https://github.com/emqx/emqx/pull/20194) QUICスタックを更新し、`gen_rpc`を3.5.4にアップグレードしてクラスターRPCのセキュリティを強化しました。

#### データ統合

- [#18976](https://github.com/emqx/emqx/pull/18976) [#19490](https://github.com/emqx/emqx/pull/19490) [#20111](https://github.com/emqx/emqx/pull/20111) GreptimeDBアクションは恒久的に拒否された書き込みの再試行を停止します。バッチ内の一部メッセージがローカル変換に失敗した場合、EMQXは有効なポイントをGreptimeDBに送信し、変換失敗した各メッセージのエラー理由を保持します。コネクターは引用符付き文字列、整数範囲、タグテンプレートを一貫して処理します。数値またはブールタグ列を文字列に変更する必要がある場合は新しい測定値に書き込みます。GreptimeDBは既存タグ列の型変更をサポートしません。

- [#19534](https://github.com/emqx/emqx/pull/19534) [#19107](https://github.com/emqx/emqx/pull/19107) [#20061](https://github.com/emqx/emqx/pull/20061) [#19081](https://github.com/emqx/emqx/pull/19081) HTTPアクションは回復可能なHTTP応答エラーをアクションバッファに返し、`resume_interval`と`request_ttl`で再試行を制御します。HTTPアクションとGCP Pub/Subプロデューサーは一時的な接続切断も再試行します。GCP Pub/Subコンシューマーの接続テストは実行中のソースを切断しません。

- [#19921](https://github.com/emqx/emqx/pull/19921) コネクターのヘルスチェックはアクションやソースの追加に成功した後、保留中の再試行をキャンセルします。これにより回復中に同じチャネルが再度追加されるのを防ぎます。

- [#19369](https://github.com/emqx/emqx/pull/19369) [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQLアクションはヘルスチェックとSQL準備後にテーブルロックを解放します。接続は`emqx`というアプリケーション名をPostgreSQLに通知します。

- [#19994](https://github.com/emqx/emqx/pull/19994) [#20145](https://github.com/emqx/emqx/pull/20145) [#19844](https://github.com/emqx/emqx/pull/19844) KafkaおよびConfluentプロデューサーで`required_acks = none`時のメモリ使用増加を修正しました。RocketMQアクションの再作成は古いプロデューサーオプションを破棄します。MongoDBアクションは接続チェックアウトタイムアウトを引き起こす冗長なヘルスチェックを回避します。

#### プラグイン、ダッシュボード、運用

- [#18957](https://github.com/emqx/emqx/pull/18957) [#19364](https://github.com/emqx/emqx/pull/19364) [#19406](https://github.com/emqx/emqx/pull/19406) [#20115](https://github.com/emqx/emqx/pull/20115) プラグインアップロードは不完全なインストールから回復し、拒否または失敗したアップロード時にインストール済みパッケージを保持します。プラグインがEMQX提供のアプリケーションをバンドルする場合、EMQXがロードしたコピーを使用します。インストールエラーは競合するプラグインバージョンを特定し、対処方法を説明します。

- [#19368](https://github.com/emqx/emqx/pull/19368) [#19372](https://github.com/emqx/emqx/pull/19372) プラグインのクラスター同期は要求されたバージョンを維持します。ノードローカルの`plugins.states`設定はプラグインアプリケーション起動時にローカルに留まります。

- [#18886](https://github.com/emqx/emqx/pull/18886) [#19617](https://github.com/emqx/emqx/pull/19617) バックアップ同期は間隔とタイムアウトを検証し、成功したHTTP同期後の誤ったTLS証明書パスエラーを回避します。バックアップエクスポートはデータディレクトリ名で始まる設定値に関する警告を出しません。

- [#19003](https://github.com/emqx/emqx/pull/19003) [#18877](https://github.com/emqx/emqx/pull/18877) 部分的なAPIキー更新は省略されたフィールドを保持します。ロールベースアクセス制御で拒否されたリクエストの監査記録には認証済みIDとパスパラメータが含まれます。

- [#20088](https://github.com/emqx/emqx/pull/20088) [#19056](https://github.com/emqx/emqx/pull/19056) [#20135](https://github.com/emqx/emqx/pull/20135) [#20189](https://github.com/emqx/emqx/pull/20189) ダッシュボードユーザーはユーザーメニューから自身のパスワードを変更可能です。OIDC設定更新はマスクされたJWKSファイルを保持します。管理者はSAMLサービスプロバイダーメタデータをダウンロード可能で、LDAPシングルサインオンは空パスワードを認証失敗として扱います。

- [#20165](https://github.com/emqx/emqx/pull/20165) ダッシュボードおよびREST APIの認証とCORS応答に対するHTTP/2レスポンスヘッダーを修正しました。

- [#19773](https://github.com/emqx/emqx/pull/19773) [#19802](https://github.com/emqx/emqx/pull/19802) [#19564](https://github.com/emqx/emqx/pull/19564) [#19896](https://github.com/emqx/emqx/pull/19896) 大きなTCP、TLS、WebSocket入力のデバッグログは短いプレフィックスを表示します。GCP Pub/Subのログとトレースはリクエストボディをマスクし、`payload_encode = hidden`設定のログハンドラーはログフォーマッターをクラッシュさせずにペイロードをマスク可能です。ライセンス情報は非ASCII名を正しく表示します。

## 5.10.5

*リリース日: 2026-09-17*

EMQX 5.10.5へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### プラグイン

- [#17449](https://github.com/emqx/emqx/pull/17449) EMQX Backup Syncプラグインを追加しました。これはData Backup APIを通じてプライマリクラスターからセカンダリクラスターへ選択した設定とサポートされるテーブルデータを定期的に同期します。プラグインはセカンダリクラスターにのみインストール・実行され、プライマリクラスターへのHTTPS接続にTLSオプションの設定をサポートします。ダッシュボードユーザーやAPIキーは同期しません。

- [#17887](https://github.com/emqx/emqx/pull/17887) EMQX REST APIを通じた同期MQTTリクエスト/レスポンスフロー用に`emqx_sync_request`プラグインを追加しました。ノードローカルCLI診断でリクエストカウンターと現在の保留状態を提供します。

#### パフォーマンス

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証・認可リソース用のバッファワーカープールの生成を停止しました。これらのリソースは常に`simple_sync_query`を通じてクエリされ、バッファワーカーをバイパスするため、生成されたワーカーはアイドル状態でした。

- [#18138](https://github.com/emqx/emqx/pull/18138) [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプションHTTP APIの深いページングクエリを改善しました。各ターゲットノードでメモリ内サブスクリプション行を蓄積し、ページネーションバッチごとに1回のRPCを回避します。

#### アクセス制御

- [#17864](https://github.com/emqx/emqx/pull/17864) ダッシュボードのユーザーおよびAPIキーエンドポイントは、特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）と他のスコープを混在させたスコープリストを拒否します。これら4つの特権スコープは管理者相当の効果を持つため、制限付きスコープリストと組み合わせても意味のある制限にはなりません。アカウントが管理者相当の権限を持つかどうかに応じて、特権のみまたは非特権のみのスコープリストを使用してください。混在した既存レコードは次回更新まで機能しますが、次回更新時に分割が必要です。

#### データ統合

- [#17948](https://github.com/emqx/emqx/pull/17948) DynamoDBコネクターにAWS IAMロール認証を追加しました。アクセスキーIDとシークレットアクセスキーが省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#17472](https://github.com/emqx/emqx/pull/17472) IoTDB REST APIコネクターのヘルスチェックのオーバーヘッドを削減しました。各チェックで全データベースをリストする代わりに制限付きバージョンクエリを使用します。

- [#18917](https://github.com/emqx/emqx/pull/18917) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - `bootstrap_hosts`は`[::1]:9092`や`[fd00::5]:9092,host2:9093`のような括弧付きIPv6アドレスを受け入れます。
  - コネクターはIPv6のみ解決されるホスト名やIPv6アドレスを広告するブローカーに接続可能です。
  - 新しい`socket_opts.ip_family`オプションはIPアドレスファミリーを選択します。デフォルトの`auto`はIPv4を優先し、次にIPv6を試します。`ipv6`はIPv6のみ、`ipv4`はIPv4のみ接続します。

  Kafkaクライアントライブラリのアップグレードは、SASL再認証中に保留中のリクエストがタイムアウトする問題も修正します。

#### デプロイメント

- [#17593](https://github.com/emqx/emqx/pull/17593) `emqx ctl relup upgrade`に`--force`フラグを追加しました。デフォルトでは`data/patches/`に`*.beam`ホットパッチファイルがある場合、アップグレードは拒否されます。`--force`を指定するとパッチを保持してアップグレードを続行します。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、互換ディストリビューション向けにEnterprise Linux 10（EL10）パッケージを追加しました。

- [#18118](https://github.com/emqx/emqx/pull/18118) macOS 26（Tahoe）パッケージのリリースを開始しました。

### バグ修正

#### コアMQTT機能

- [#17729](https://github.com/emqx/emqx/pull/17729) WSまたはWSSリスナーのオプション更新時に発生する一時的な「address already in use」エラーを修正しました。リスナーのポート再バインド時にOSが古いソケットを解放していない場合、EMQXは短時間再試行して更新失敗を回避します。

- [#17522](https://github.com/emqx/emqx/pull/17522) グローバルセッションレジストリの古いエントリを削除するスロットル付きバックグラウンドスイープを追加しました。セッションオーナーがクリーンに登録解除せず終了した場合にエントリが残る問題を解決します。スイープはノードごとに1秒あたり最大500行をスキャンし、10分に1回以下に制限されます。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5ユーザープロパティの解析コストを二次から線形に削減しました。以前は多数のユーザープロパティを含むCONNECT、PUBLISH、SUBSCRIBEパケットで、各プロパティがリスト末尾に追加されるためスケジューラ時間が超線形に増加していました。解析はエントリ数に線形スケールし、ワイヤ順序を保持します。

- [#18356](https://github.com/emqx/emqx/pull/18356) MQTT接続はノード起動完了まで拒否されるようになり、認証・認可・プラグインのセキュリティフックが有効になる前にリスナーがトラフィックを処理しません。`GET /status`は起動ウィンドウ中HTTP 503を返し、ロードバランサーはノードを迂回できます。

- [#18538](https://github.com/emqx/emqx/pull/18538) マルチテナンシークライアントリストが異なるネームスペースで再接続した永続セッションに追従しない問題を修正しました。以前は`clean_start=false`でネームスペースが変わった場合、古いネームスペースにクライアントが残り、新しいネームスペースには含まれませんでした。クライアントリストとネームスペースごとのクライアント数は常に接続時のネームスペースを反映します。

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。以前はアプリケーション停止後もリスナーがトラフィックを受け付け、ルールエンジンなどで`hook_callback_exception`エラーが大量発生していました。リスナーを先に停止し、アプリケーション停止中はトラフィックを処理しません。ノードはシャットダウン開始時点で`GET /status`で非稼働と報告し、ロードバランサーは新規接続を停止します。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECTパケット前に受信した不正パケットは接続を閉じ、接続プロセスのクラッシュを防止します。

#### セキュリティ強化

- [#18205](https://github.com/emqx/emqx/pull/18205) インポート時のデータバックアップアーカイブの検証を強化し、バックアップファイルの内容が意図したテーブルにのみ復元されるようにしました。

- [#17451](https://github.com/emqx/emqx/pull/17451) [#17553](https://github.com/emqx/emqx/pull/17553) バックアップファイルのダウンロードを制限し、ダッシュボード管理者のみがダッシュボードアカウントやAPIキーを含むアーカイブをダウンロード可能にしました。APIキー呼び出しはこれらの機密レコードを含まないアーカイブのダウンロードは引き続き可能です。

- [#17531](https://github.com/emqx/emqx/pull/17531) JSON処理中のまれなメモリ安全性問題を修正するため`jiffy`を1.1.4にアップグレードしました。

- [#17652](https://github.com/emqx/emqx/pull/17652) Prometheus設定APIがプッシュゲートウェイヘッダーに保存された`Authorization`ヘッダー値を返す問題を修正しました。APIはこれらの値を応答でマスクします。

- [#17857](https://github.com/emqx/emqx/pull/17857) 認証・認可バックエンドのクエリトレース、JWT署名鍵、HTTPコネクターのリクエストヘッダー、Prometheus設定API応答、認証者作成応答などのログ・トレース・API応答における機密データのマスクを改善しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) 成功した設定変更の結果をクラスター設定同期のデバッグログに含めるのを停止しました。結果にはHTTP認証ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、ログマスクでカバーされていない秘密情報が含まれていました。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用RESTエンドポイントは機密情報を平文で返しません：

  - `GET /listeners`および`GET /listeners/{id}`はリスナーの`ssl_options.password`を`******`で表示します。
  - `GET /exhooks`および`GET /exhooks/{name}`はgRPCクライアントの`ssl.password`を`******`で表示します。
  - `POST /license`の監査ログはリクエストボディを`******`で記録し、ライセンスキーが`GET /audit`に表示されないようにします。

  `******`プレースホルダーを含むボディでリスナーやexhookサーバーを更新すると、保存済みの秘密は変更されません。

  HOCONを0.46.3にアップグレードし、配列型設定フィールド内の機密値を`******`で表示し、設定検証エラーログに機密値を印刷しなくなりました。

- [#18262](https://github.com/emqx/emqx/pull/18262) [#18867](https://github.com/emqx/emqx/pull/18867) QUICスタックをquicer 0.4.9 (msquic 2.5.7)にアップグレードし、CVE-2026-32179のセキュリティ修正を含みます。

#### アクセス制御

- [#17645](https://github.com/emqx/emqx/pull/17645) JWT認証で使用するJWKS取得クライアントのHTTP/1.1プロトコル準拠問題を修正しました。Erlang/OTPの`inets` HTTPクライアントの長年のデフォルトにより空の`TE:`ヘッダーが送信されていました。PingFederateなどのIDプロバイダーはこれを`503`応答やTCPリセットで拒否します。EMQXはJWKS取得時にユーザー設定の`TE`ヘッダーがない場合、明示的に`TE: trailers`を送信します。

- [#17643](https://github.com/emqx/emqx/pull/17643) `plain`パスワードハッシュアルゴリズムが大文字小文字のみ異なるパスワードを認証時に受け入れる問題を修正しました。

- [#17651](https://github.com/emqx/emqx/pull/17651) `POST /authentication`で認証者作成時にJWT HMAC秘密鍵、HTTP `Authorization`ヘッダー、リクエストボディパスワードなどのプロバイダー秘密をマスクせずに返す問題を修正しました。作成応答はリスト・取得エンドポイントと同様のマスクを適用します。

- [#18147](https://github.com/emqx/emqx/pull/18147) ダッシュボードおよび管理APIのスコープベース認可を強化しました。HTTPルーターと同様にリクエストパスを正規化し、パーセントデコードや`.`、`..`セグメント解決を行います。既知のAPIルートにマッピングされないリクエストは、明示的なスコープ制限があるダッシュボードユーザーに拒否されます。

- [#18200](https://github.com/emqx/emqx/pull/18200) スコープが明示的に設定されていないAPIキー更新が失敗する問題を修正しました。スコープ未設定またはロールデフォルトと一致するリストは明示的スコープなしとみなされ、読み取り結果の再送信を許可し、将来互換性のある暗黙スコープを保持します。デフォルト管理者も明示的リストではなく暗黙的ロールデフォルトスコープを使用します。既存の明示的ロールデフォルトスコープを持つレコードは起動時に`unset`に変換されます。

- [#18997](https://github.com/emqx/emqx/pull/18997) ダッシュボードユーザーのスコープがロールのデフォルトセットと一致する場合の保存エラーを修正しました。APIが返すスコープリストを送信すると他のユーザー項目の変更が保存されない問題や、管理者とビューア間のロール切替時に`Privilege scopes cannot be combined with other scopes`や`Non-administrator users cannot hold admin-only scopes`エラーが発生する問題を修正しました。ユーザーAPIは`unset`またはロールデフォルトスコープリストと一致する場合を明示的スコープなしとみなし、将来のロールデフォルト変更に追従します。

- [#18963](https://github.com/emqx/emqx/pull/18963) リクエストボディのオプション`desc`または`enable`フィールドが省略された場合に`POST /api/v5/api_key`がHTTP 500を返す問題を修正しました。キーは空のメモで作成され、デフォルトで有効になります。未知のリクエストフィールドは無視されます（例：`description`は`desc`のエイリアスではありません）。

#### データ統合

- [#17538](https://github.com/emqx/emqx/pull/17538) Redis Sentinelリソースが単一のグローバルSentinelマネージャーを共有していた問題を修正しました。同一ノード上の複数Redis Sentinelリソースは独立したSentinelサーバーリストと認証情報を保持し、他のリソースのSentinel構成を経由して接続することを防ぎます。

- [#17627](https://github.com/emqx/emqx/pull/17627) PostgreSQLコネクターのプリペアドステートメント無効時のバッチ実行を修正しました。異なるSQLテンプレートを使用する同時バッチアクションが同一接続でインターリーブし、`protocol_violation`や`invalid_sql_statement_name`エラーを引き起こしていました。

- [#17701](https://github.com/emqx/emqx/pull/17701) PostgreSQLアクションでバッチSQLテンプレートが行を返す場合の`badarith`エラーを修正しました。バッチは行返却SQLをサポートしません。クラッシュする代わりに明確な非対応SQLエラーを返します。

- [#17954](https://github.com/emqx/emqx/pull/17954) 低書き込みレート時にGreptimeDB非同期バッチがヘルスチェック後にフラッシュされない問題を修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storageコネクターのヘルスチェックがコンテナ数過多でタイムアウトまたは大きな帯域コストを発生させる問題を修正しました。#16935の補完修正です。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafkaクライアントライブラリ`brod`を4.5.4から4.5.5にアップグレードしました。Kafka 2.2.0に対するコンシューマーグループ参加失敗を修正しました。ブローカーが`member_id_required`を返した際、以前は割り当てられたメンバーIDを破棄して再試行に使用していませんでした。

- [#17597](https://github.com/emqx/emqx/pull/17597) 認証が必要なMongoDB 8.0+への接続失敗を修正しました。ドライバーは認証前に`buildInfo`を問い合わせて認証方式を選択していましたが、MongoDB 8.0は認証済み呼び出し元に制限しています。ドライバーはプローブをスキップし、すべてのサポート対象MongoDBで受け入れられるSCRAM-SHA-1を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備・状態チェックをSQLを実行せずに解析し、サポートされないトップレベルDDL/DCL/TCL文を拒否するよう修正しました。ペイロードプレースホルダーが最後のバインドパラメータの場合、4000バイト超のテキストペイロードのサポートも改善しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) GCP PubSubコンシューマーソースで、サービスアカウントに必要なトピックのサブスクリプション作成権限がない場合に`connected`になれない問題を修正しました。権限付与後も接続できませんでした。

- [#17716](https://github.com/emqx/emqx/pull/17716) ConfluentプロデューサーコネクターのTLSピア検証を有効にするオプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSubプロデューサーおよびコンシューマーコネクターのTLSピア検証を有効にするオプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクター更新時にアクションバッファワーカーがブロックされ、メッセージが次の再試行間隔までキューに残る問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) KafkaおよびPulsarコネクターがヘルスチェックタイムアウト時に`disconnected`状態になる問題を修正しました。`connecting`状態に入り、内部バッファメッセージの破棄を防ぎます。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafkaプロデューサーアクションの再試行メトリクスを修正しました。`retried`、`retried.success`、`retried.failed`カウンターはブローカー再接続後に内部バッファが再送したメッセージを反映し、再試行メッセージの最終成功・失敗を判別可能にしました。以前は内部再試行回数に関わらず0のままでした。`success`と`failed`カウンターは影響を受けず重複カウントされません。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafkaプロデューサーはメモリモードバッファで`max_linger_time`を再度尊重します（Kafkaクライアントライブラリwolffを4.1.11にアップグレード）。バッチ未満のメッセージがバッファされている場合、`max_linger_time`まで待機して追加メッセージを受け付け、バッチ生成頻度を減らします。フルバッチのデータが揃うと即座に送信し、パブリッシュパスは遅延しません。デフォルト`max_linger_time=0`は従来の即送信動作を維持します。

  Azure Event HubsおよびConfluentプロデューサーコネクターも同じクライアントライブラリを使用し、同様に適用されます。

- [#18251](https://github.com/emqx/emqx/pull/18251) 強制停止されたワーカー後に古いgRPCチャネルが残ると再起動に失敗するGreptimeDBコネクターを修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷時に接続・切断を繰り返すGreptimeDBコネクターを修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDBが応答しない場合のみ失敗します。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearchアクションの`index`および`id`値はリクエストパス作成時にURLエンコードされるようになりました。`#`や`/`などの文字は単一パスセグメント内のリテラルテキストとして扱われ、リクエストターゲットを変更しません。JSONリクエストボディは影響を受けません。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSubプロデューサーおよびコンシューマーコネクターのAPI応答で`service_account_json`値がマスクされず返される問題を修正しました。コネクター作成・取得時に`******`で返されます。

- [#18328](https://github.com/emqx/emqx/pull/18328) SnowflakeコネクターはSnowflakeエンドポイント接続時に設定された`ssl`オプションを適用するようになりました。以前は`ssl`設定を無視し、サーバー証明書を検証しませんでした。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Serverアクションおよびバッチ挿入有効時のMySQLアクションでのテンプレート`INSERT`文の検証と安全なレンダリングを改善しました。EMQXはSQL文を作成時に解析し、無効なSQLを拒否します。レンダリング時はSQLコンテキストに応じて値をエスケープします。

  ClickHouse、TDengine、SQL Serverは無効なテンプレートを作成時に拒否します。MySQLは解析エラーをログに出しますが作成は可能で、実行時にバッチリクエストが失敗します。

  これは互換性破壊変更です。コメントやサポートされないSQL構文を含む既存テンプレートは新パーサーで使用前に更新が必要です。サポート構文は定数、文字列と文字列補間、算術、関数、条件、条件演算子です。MySQLは`ON DUPLICATE KEY UPDATE`を、ClickHouseは`FORMAT Values`と`FORMAT JSONCompactEachRow`を、TDengineは`INSERT ... USING ... TAGS`とテーブル識別子補間をサポートします。

  MySQLブリッジは全接続で`ANSI_QUOTES`と`NO_BACKSLASH_ESCAPES`を無効化します。ClickHouseブリッジはSQLテンプレートからバッチ値区切り文字を推測し、設定された`batch_value_separator`を無視します。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合のSQLテンプレートレンダリングを修正しました。Dorisバッチ挿入はDoris互換の構文とエスケープを使用します。MySQLテンプレートはエスケープされたドル記号を正しく処理します。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengineアクションで報告されたエラーを修正しました。アクションが見つからない場合、エラーはコネクターIDではなくアクションIDを示すようにしました。以前は有効なコネクターIDが無効と誤認されていました。

#### プラグイン

- [#17875](https://github.com/emqx/emqx/pull/17875) クラスターのプラグイン設定に存在せずローカルで実行されていない古い解凍済みプラグインディレクトリを無視するようプラグイン管理HTTP APIを修正しました。これらの古いパッケージはプラグイン一覧・詳細・設定・スキーマ応答に表示されず、プラグイン操作APIで操作できず、HTTPインストールAPIで同じパッケージの再インストールを妨げません。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。

  EMQXは起動時およびHTTP APIアクセス時に、プラグインパッケージが解凍済みで`plugins.states`で有効化も無効化もされていない場合にエラーをログに記録します。

- [#17710](https://github.com/emqx/emqx/pull/17710) CLI経由でプラグインをインストールする際の`failed_to_get_plugin_config_from_cluster`警告のノイズを修正しました。

  `emqx ctl plugins install`コマンドは`fresh_install`モードでプラグインをインストールし、新規インストールプラグインのクラスター設定検索をスキップし、クラスター内のすべてのノードでの`config_not_found_on_node`警告を回避します。

  クラスター全体インストール用に`emqx ctl plugins install`に`--cluster`フラグを追加しました。指定時、プラグインパッケージはすべての稼働ノードに配布され一括インストールされます。

- [#17934](https://github.com/emqx/emqx/pull/17934) プラグインパッケージのインストール時に、コードをロードする前にパッケージのアプリケーション宣言、設定スキーマ、デフォルト設定を検証するよう修正しました。

- [#18334](https://github.com/emqx/emqx/pull/18334) ノード再起動後にプラグインが起動に失敗する問題を修正しました。`emqx_plugins`アプリケーションを依存関係に宣言するプラグインはノード起動が10秒遅くなり、再起動後に有効だが実行されていない状態になります。EMQXはこの依存宣言を無視し警告をログに出します。バンドルプラグインは宣言しません。起動タイムアウト時のエラーログには起動していない宣言済みアプリケーションが列挙されます。

- [#18338](https://github.com/emqx/emqx/pull/18338) プラグインの起動順序を変更し、すべてのEMQXアプリケーション起動後にプラグインが起動するようにしました。プラグインは`applications`リストに任意のEMQXアプリケーションを宣言可能です。以前は`emqx_management`など起動が遅いアプリケーションを宣言したプラグインはノード再起動後に起動に失敗していました。

- [#18469](https://github.com/emqx/emqx/pull/18469) ホットアップグレード（relup）プラグインはターゲットバージョン文字列の検証とアップグレードパス互換性チェックを行い、不適合または不正なアップグレードパッケージはインストール済みリリースを削除・上書きせずに拒否します。

#### ゲートウェイ

- [#17885](https://github.com/emqx/emqx/pull/17885) LwM2Mゲートウェイが登録/更新MQTTレポートに`password`、`secret`、`private_key`、`access_token`などの機密REGISTERクエリフィールドを含める問題を修正しました。

- [#18044](https://github.com/emqx/emqx/pull/18044) LwM2M登録クエリパラメータを含む構造化CoAPパケットのデバッグログから機密フィールドをマスクしました。

- [#17395](https://github.com/emqx/emqx/pull/17395) CoAPゲートウェイのObserve通知が`gateway.coap.notify_type`設定を尊重し、ACK待ち中の確認可能Observe通知をキューイングし、静かに破棄しないよう修正しました。

- [#17427](https://github.com/emqx/emqx/pull/17427) JT/T 808ゲートウェイのスキーマ検証を修正し、`allow_anonymous`が`true`の場合に`registry`および`authentication`のURLが空または省略されていても許可しました。以前は`not_empty`バリデータが両フィールドに適用され、匿名モードで使用しないにもかかわらず空文字列送信時に400エラーが発生していました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイは認証時に受け入れた電話番号を接続IDとして使用し、不一致の登録コード認証試行や異なる電話番号のアップリンクフレームを拒否します。

- [#18825](https://github.com/emqx/emqx/pull/18825) CoAP Observe通知がACK欠落後に再送されず、後続通知が保留キューでブロックされる問題を修正しました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SNはスリープクライアントのスリープ期間終了時に設定されたWillメッセージをパブリッシュし、正常切断時はWillメッセージをパブリッシュしなくなりました。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) クラスタRPC層が予期しない理由（例：`{no_exists, cluster_rpc_mfa}`）で中断された場合に、設定更新コマンド（REST APIおよびCLI）が`function_clause`クラッシュレポートでクラッシュする問題を修正しました。これらの失敗は構造化エラーとして呼び出し元に返されます。

- [#18000](https://github.com/emqx/emqx/pull/18000) クラスタリング可能なライセンスを持つピアがいるクラスターにコミュニティ（シングルノード）ライセンスのノードが参加すると起動クラッシュループが発生する問題を修正しました。以前はピアのライセンスが同期される前にクラスターメンバーシップが確立されると`SINGLE_NODE_LICENSE`エラーで起動拒否され、自動再起動監督下でクラッシュループしました。ノードはクラスタリングライセンスの同期を限定的猶予期間待機し、その期間内に取得できなければ拒否します。猶予期間経過後もクラスタリングライセンスを取得できない場合は起動拒否されます。

- [#18013](https://github.com/emqx/emqx/pull/18013) 永続化された`mqtt.max_packet_size`がローカル設定と異なるクラスター参加時にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQXアプリケーション起動時に同期済み設定からリスナーを作成します。

- [#18861](https://github.com/emqx/emqx/pull/18861) `emqx_router_tool:scan_missing_routes/1`および`emqx_router_tool:reconcile_missing_routes/1`に渡されるオプションの検証を追加しました。無効な`chunk`や`sleep_ms`値はスキャンスロットリングを無効化したり低レベルのランタイムエラーを引き起こしていました。ツールは無効な値や未知のオプションキー（例：誤字の`chunks`）を拒否し、不正なオプションを特定するエラーを発生させます。

#### 可観測性

- [#17709](https://github.com/emqx/emqx/pull/17709) タプル値を持つログフィールド（例：`authenticator_result`や`authentication_result`の認証トレースイベントの`result`フィールド）で、`chars_limit`設定がない場合にJSONログフォーマッターがクラッシュし、一部のデバッグレベルログやトレースイベントが`FORMATTER CRASH`行に置き換わる問題を修正しました。これらのイベントは正しくフォーマットされるようになりました。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクォータ超過パケットメトリクスをPrometheusで`emqx_packets_publish_quota_exceeded`として公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) ノードがクラスター参加中にダッシュボードメトリクスAPI（`GET /api/v5/monitor_current`および`GET /api/v5/monitor`）が`500 INTERNAL_ERROR`を返す問題を修正しました。参加ノードがアプリケーションを再起動中はメトリクスのサンプリングに失敗しますが、この失敗は許容され、APIは残りの到達可能ノードの集計を返し、警告をログに記録します。`DELETE /api/v5/monitor`の成功時に毎回ログされていた不要な`clear_monitor_metrics_rpc_errors`警告も修正しました。

- [#18694](https://github.com/emqx/emqx/pull/18694) SSO認証ユーザーによる監査レコードを含む結果ページで`GET /api/v5/audit`がHTTP 500を返す問題を修正しました。

#### API

- [#18067](https://github.com/emqx/emqx/pull/18067) 非ASCII文字（例：中国語）を含むファイル名のファイルをリストできないファイル転送ファイルAPI（`GET /api/v5/file_transfer/files`）の問題を修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効なUnicodeエスケープシーケンスを含む設定を`PUT /configs`で送信すると内部エラーになる問題を修正しました。無効なエスケープを特定する検証エラーを返します。

- [#18816](https://github.com/emqx/emqx/pull/18816) [#18820](https://github.com/emqx/emqx/pull/18820) リクエストボディに`enable`フィールドがない場合に`PUT /api/v5/telemetry/status`が`500 INTERNAL_ERROR`とErlangスタックトレースを返す問題を修正しました。エンドポイントは検証メッセージ付き`400 BAD_REQUEST`を返します。APIドキュメントは`enable`を必須とし、デフォルト値を表示しません。これはエンドポイントがデフォルトを適用したことがないためです。

#### CLI

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners`出力のフィールド名の誤字を修正しました。リスナーの有効フラグが`enbale`と表示されていましたが、`enable`に修正されました。出力を解析するスクリプトは修正に合わせて更新してください。

## 5.10.4

*リリース日: 2026-06-01*

EMQX 5.10.4へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### セキュリティ強化

- [#17039](https://github.com/emqx/emqx/pull/17039) APIキーによるダッシュボードユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は`administrator`ロールのAPIキーがHTTP Basic認証で`POST/DELETE /users/:username/mfa`および`POST /users/:username/change_pwd`を呼び出せました。これによりAPIキーが他のダッシュボードユーザーのMFAをリセット・無効化したり、パスワードを変更でき、人間のダッシュボードセッションと機械APIキーの分離を回避していました。

  これらのエンドポイントはAPIキー経由でアクセスすると`401 API_KEY_NOT_ALLOW`を返し、既存の`/users`、`/users/:username`、`/logout`、`/api_key`へのAPIキーアクセス制限と整合します。ダッシュボードユーザーは引き続きベアラートークン（JWT）セッションで自身のMFAやパスワードを管理できます。

- [#17169](https://github.com/emqx/emqx/pull/17169) データバックアップエンドポイント経由でのダッシュボードアカウントおよびAPIキーのエクスポート・インポートをAPIキーから制限しました。

  APIキーで呼び出された`POST /data/export`は結果アーカイブから`dashboard_users`と`api_keys`のmnesiaテーブルセットを静かに除外します。APIキーで呼び出された`POST /data/import`はアップロードされたバックアップにこれらのテーブルセットが含まれている場合`403 FORBIDDEN`を返します。

  ダッシュボードのベアラートークン（ログイン）呼び出しは影響を受けず、ダッシュボードユーザーとAPIキーを含む完全なデータベースのバックアップと復元を継続して行えます。

  これは特権昇格のギャップを解消します。既存の`/users`および`/api_key`エンドポイントはAPIキーによるダッシュボードログイン資格情報とAPIキー記録へのアクセスを拒否しますが、APIキー保有者はデータバックアップエンドポイント経由でこれらの制限を回避できました。

- [#17188](https://github.com/emqx/emqx/pull/17188) 認証されていない`GET /status?format=json`応答からEMQXリリースバージョン（`rel_vsn`）を削除し、ブローカーバージョンの非認証呼び出し者への漏洩を防止しました。バージョンは認証済みノード情報APIで引き続き取得可能です。

- [#17200](https://github.com/emqx/emqx/pull/17200) アップロードされたtarballのパス・トラバーサルに対するプラグインインストールエンドポイントを強化しました。インストールパスは`..`セグメントを含むかプラグインインストールディレクトリ外に解決されるtarballの展開を拒否します。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびそれをラップするダッシュボードアップロード）による成功したプラグインインストールは、アップロードを許可したクラスター全体の`emqx ctl plugins allow <name-vsn>`エントリーを即座に取り消し、同じ許可が別のtarballに再利用されるのを防ぎます。5分のTTLは維持されますが、共通パスのウィンドウを早期に閉じます。

- [#17253](https://github.com/emqx/emqx/pull/17253) 公式ダウンロードサイトでプラグインパッケージの`.sha256`チェックサムサイドカーを公開し、ユーザーがダウンロードしたプラグインアーカイブの整合性を検証可能にしました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式EMQX Dockerイメージを強化し、イメージスキャナーの指摘を解消しました。

  - ランタイムイメージビルド時にDebianのセキュリティアップグレードを適用し、最新のパッチ済み`libssl3t64`を取得します。
  - 未使用の`libgnutls30t64`パッケージを削除しました。EMQXはErlang/OTPを通じてOpenSSLでTLSを扱い、GnuTLSはリンクしません。`curl`の推移的依存として存在していました。
  - Debianの`curl`パッケージを<https://github.com/stunnel/static-curl>の静的リンク済み`curl`バイナリ（OpenSSL、HTTP/2、HTTP/3対応、RTMP・GnuTLS非対応）に置き換えました。これにより`librtmp1`経由で`libgnutls30t64`が再導入されるのを回避し、`curl`を呼ぶコンテナヘルスチェックは変更なしで動作します。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2のSSL Common NameおよびSubjectフィールドをサニタイズし、制御文字がクライアントIDに混入するのを防止しました。`proxy_protocol = true`設定のリスナーは、PROXY-Protocol SSL TLVバイトにASCII制御文字が含まれる接続を拒否し、同様のバイトはMQTT取り込みの`clientid`、`username`、`password`でも拒否されます。これにより攻撃者制御のバイトが`${cert_common_name}`や`${cert_subject}`テンプレート経由でHTTP認証・認可・ルールエンジンヘッダーに混入するのを防ぎます。

  HTTP認証・認可クライアントはレンダリングされたヘッダー名または値にCR、LF、NULバイトが含まれる場合、リクエスト送信を拒否します。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTTの`clientid`、`username`、`password`に適用されるバイトクラスチェックを`ClientInfo`およびHTTPリクエストテンプレートの他のフィールドに拡張しました。

  - `peersni`（TLSサーバー名指示、PROXY-Protocol v2の`authority`TLVも含む）は接続取り込み境界で検証されます。制御文字があると接続は拒否され警告がログに出ます。
  - `mqtt.client_attrs_init`のVariform式で生成されたクライアント属性値は制御文字を含む場合破棄され（警告付き）、`${client_attrs.tns}`のようなテンプレートがバイト注入を下流に伝搬しません。
  - HTTPアクション・ブリッジコネクタのヘッダー描画はレンダリングされた名前または値にNUL、CR、LFを含むヘッダーを破棄します。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイは認証時に受け入れた電話番号を接続IDとして使用し、不一致の登録コード認証試行や異なる電話番号のアップリンクフレームを拒否します。

---

（以下、5.10.3以前のリリースノートは省略）
