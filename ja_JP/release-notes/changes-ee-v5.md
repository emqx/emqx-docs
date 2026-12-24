# EMQX Enterprise Version 5

## 5.10.6

*リリース日: 2026-12-07*

### 概要

EMQX Enterprise 5.10.6では、アイドル状態のMQTT接続のメモリ使用量を削減し、クラスター分割後の共有サブスクリプションを復元し、プラグインとデータ統合のリカバリを改善しました。Ubuntu 26.04パッケージを追加しています。アップグレード前に、混在バージョンクラスター設定、CONNECTのUser Property制限、および遅延応答を受ける可能性のあるHTTPアクションを確認してください。

### アップグレードノート

- [#19454](https://github.com/emqx/emqx/pull/19454) クラスターに5.3.0未満のノードが含まれる場合、アップグレード前に`gen_rpc_insecure_fallback`のログを確認してください。`rpc.insecure_fallback`のデフォルトは`false`に変更されました。古いピアが接続を維持する必要がある場合は、すべてのノードで明示的に`true`に設定してください。

- [#18983](https://github.com/emqx/emqx/pull/18983) MQTT 5クライアントはデフォルトでCONNECTプロパティに最大100ペア、Willプロパティにさらに100ペアのUser Propertyを送信できます。必要に応じて`mqtt.max_connect_user_properties`を調整するか、`infinity`に設定してください。MQTTリスナーはCONNECTを最初のパケットとして要求するようになりました。

- [#19253](https://github.com/emqx/emqx/pull/19253) 長いリクエストタイムアウトを持つHTTPベースのコネクターでは、`max_inactive`を最長の期待応答時間以上に設定してください。HTTP接続に未処理のリクエストがある場合、EMQXは最後のリクエスト送信から60秒と`max_inactive`の大きい方の時間が経過すると再接続を試みます。デフォルトのタイムアウト設定は変更ありません。

- [#19716](https://github.com/emqx/emqx/pull/19716) [#20116](https://github.com/emqx/emqx/pull/20116) バンドルされたCA証明書を使用する送信HTTPSコネクターを確認してください。本リリースではMozilla CAセット（2026年10月20日版）に更新し、Hackneyの証明書パス検証も更新しました。特定の信頼アンカーが必要なコネクターは`cacertfile`を明示的に設定してください。

- [#20156](https://github.com/emqx/emqx/pull/20156) 大きなHTTPヘッダーを送信するクライアントと統合を確認してください。ダッシュボード、REST API、WebSocketリスナーはデコード済みHTTP/2ヘッダーに32KBの制限を設け、HTTP/1.1リクエストで100行を超えるヘッダーはHTTP 431を返します。この32KB制限はExHookおよびExProtoサーバーからのgRPC応答ヘッダーとトレーラーにも適用されます。

- [#20192](https://github.com/emqx/emqx/pull/20192) `plugins.install_dir`を変更するには、設定ファイルまたは`EMQX_PLUGINS__INSTALL_DIR`で設定し、ノードを再起動してください。

- [#19883](https://github.com/emqx/emqx/pull/19883) `jq`を使用するルールSQLを更新しました。`env`と`$ENV`は空のオブジェクトを返します。

- [#19030](https://github.com/emqx/emqx/pull/19030) [#19305](https://github.com/emqx/emqx/pull/19305) `GET /api/v5/configs`からのプレーンテキストエクスポートはグローバル管理者アカウントを使用し、バックアップファイルのダウンロードは管理者アカウントを使用します。ビューアは編集済みJSON設定とバックアップファイルリストへのアクセスを維持します。

### 強化点

#### メモリとネットワーク

- [#19850](https://github.com/emqx/emqx/pull/19850) アイドルMQTT接続は`mqtt.idle_timeout`の半分経過後にハイバネートし、3秒から15秒の範囲に制限されます。ハイバネートした接続はキープアライブチェック間隔中にスリープ状態を維持できます。キープアライブの期限は変更ありません。

- [#19750](https://github.com/emqx/emqx/pull/19750) [#19852](https://github.com/emqx/emqx/pull/19852) 定期的なグローバルガベージコレクションはデフォルトで15分毎に実行されます。各スイープはCPUスパイクを減らすため、間隔の前半に分散して処理されます。`node.global_gc_interval`を`disabled`に設定すると無効化されます。

- [#19764](https://github.com/emqx/emqx/pull/19764) Erlang分散およびクラスターRPCソケットバッファのデフォルトは1088 KiBに増加しました。これにより、大きな読み込みの後に小さな読み込みが続く際のメモリ保持が削減されます。

#### プラグインとデプロイメント

- [#19106](https://github.com/emqx/emqx/pull/19106) [#19285](https://github.com/emqx/emqx/pull/19285) パブリッシュフックはプラグインがメッセージを永続化したことを報告可能になりました。HTTPパブリッシュAPIは、サブスクリプションが一致しなくてもHTTP 200とメッセージIDを返します。クラスターリンクは永続化状態をメッセージを保存したクラスター内に限定します。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04パッケージを追加しました。

### バグ修正

#### MQTTとクラスタリング

- [#20065](https://github.com/emqx/emqx/pull/20065) [#20142](https://github.com/emqx/emqx/pull/20142) ルーティングスキーマv3では、コアノード間のパーティションが解消された後に共有サブスクリプションが回復します。EMQXはダウンまたはクラスターから離脱したノード上のメンバーへのメッセージ配信を停止し、クラスターを離脱したノードのメンバーや15分間ダウン状態のレプリカントノード上のメンバーを削除します。

- [#19147](https://github.com/emqx/emqx/pull/19147) [#20141](https://github.com/emqx/emqx/pull/20141) クライアントがスイープ中に切断してもセッションレジストリのクリーンアップは継続されます。ノード再起動直後に接続するクライアントは登録を保持し、同じクライアントIDでの後続接続がセッションを引き継げます。

- [#19643](https://github.com/emqx/emqx/pull/19643) [#19730](https://github.com/emqx/emqx/pull/19730) [#20140](https://github.com/emqx/emqx/pull/20140) WebSocket接続は、完全なMQTTパケットの後に不完全または無効なパケットがあるフレームでパケット順序を保持します。EMQXは不正な可変長バイト整数とUser Propertyを一貫して処理します。避難やリバランス後の通常のセッション期限切れはエラーログを生成しません。

- [#20239](https://github.com/emqx/emqx/pull/20239) コアノードの参加・離脱やノードの正常シャットダウン時に発生する断続的なローカルルーティングシャードクラッシュを修正しました。

- [#20029](https://github.com/emqx/emqx/pull/20029) [#20203](https://github.com/emqx/emqx/pull/20203) MQTT-SNはQoS -1のパブリッシュにゲートウェイ認証とパブリッシュ認可を適用します。クラスターリンクはルートレプリケーション操作を検証します。

- [#20124](https://github.com/emqx/emqx/pull/20124) [#20233](https://github.com/emqx/emqx/pull/20233) Erlang/OTPを27.3.4.2-11に更新しました。これにより、JWKSを更新するJWT認証などの長時間実行プロセスで発生していたHTTPクライアントのメモリリークが修正され、Erlang外部タームのデコード信頼性が向上しました。

- [#19431](https://github.com/emqx/emqx/pull/19431) [#19989](https://github.com/emqx/emqx/pull/19989) [#20149](https://github.com/emqx/emqx/pull/20149) [#20194](https://github.com/emqx/emqx/pull/20194) QUICスタックを更新し、`gen_rpc`を3.5.4にアップグレードしました。クラスターRPCのセキュリティが強化されています。

#### データ統合

- [#18976](https://github.com/emqx/emqx/pull/18976) [#19490](https://github.com/emqx/emqx/pull/19490) [#20111](https://github.com/emqx/emqx/pull/20111) GreptimeDBアクションは恒久的に拒否された書き込みの再試行を停止します。バッチ内の一部メッセージがローカル変換に失敗した場合、EMQXは有効なポイントをGreptimeDBに送信し、変換失敗した各メッセージのエラー理由を保持します。コネクターは引用符付き文字列、整数範囲、タグテンプレートを一貫して処理します。数値またはブールタグ列を文字列に変更する必要がある場合、新しい測定値に書き込みます。GreptimeDBは既存のタグ列の型変更をサポートしません。

- [#19534](https://github.com/emqx/emqx/pull/19534) [#19107](https://github.com/emqx/emqx/pull/19107) [#20061](https://github.com/emqx/emqx/pull/20061) [#19081](https://github.com/emqx/emqx/pull/19081) HTTPアクションは`resume_interval`と`request_ttl`で制御されるアクションバッファに回復可能なHTTPレスポンスエラーを返します。HTTPアクションとGCP Pub/Subプロデューサーは一時的な接続切断を再試行します。GCP Pub/Subコンシューマーの接続テストは稼働中のソースを切断しません。

- [#19921](https://github.com/emqx/emqx/pull/19921) コネクターのヘルスチェックはアクションやソースの追加に成功した後、保留中の再試行をキャンセルします。これにより回復中に同じチャネルが重複追加されるのを防ぎます。

- [#19369](https://github.com/emqx/emqx/pull/19369) [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQLアクションはヘルスチェックとSQL準備後にテーブルロックを解放します。接続は`emqx`というアプリケーション名でPostgreSQLに識別されます。

- [#19994](https://github.com/emqx/emqx/pull/19994) [#20145](https://github.com/emqx/emqx/pull/20145) [#19844](https://github.com/emqx/emqx/pull/19844) KafkaおよびConfluentプロデューサーの`required_acks = none`でのメモリ使用増加を修正しました。RocketMQアクションの再作成は古いプロデューサーオプションを破棄します。MongoDBアクションは接続チェックアウトタイムアウトを引き起こす冗長なヘルスチェックを回避します。

#### プラグイン、ダッシュボード、運用

- [#18957](https://github.com/emqx/emqx/pull/18957) [#19364](https://github.com/emqx/emqx/pull/19364) [#19406](https://github.com/emqx/emqx/pull/19406) [#20115](https://github.com/emqx/emqx/pull/20115) プラグインアップロードは不完全なインストールから回復可能で、拒否または失敗したアップロード時にインストール済みパッケージを保持します。EMQXが既に提供するアプリケーションをバンドルするプラグインは、EMQXが読み込んだコピーを使用します。インストールエラーは競合するプラグインバージョンを特定し、対処方法を説明します。

- [#19368](https://github.com/emqx/emqx/pull/19368) [#19372](https://github.com/emqx/emqx/pull/19372) プラグインのクラスタ同期は要求されたバージョンを維持します。ノードローカルの`plugins.states`設定はプラグインアプリケーション起動時にローカルに留まります。

- [#18886](https://github.com/emqx/emqx/pull/18886) [#19617](https://github.com/emqx/emqx/pull/19617) バックアップ同期は間隔とタイムアウトを検証し、HTTP同期成功後の誤検証TLS証明書パスエラーを回避します。バックアップエクスポートはデータディレクトリ名で始まるだけの設定値に関する警告を出しません。

- [#19003](https://github.com/emqx/emqx/pull/19003) [#18877](https://github.com/emqx/emqx/pull/18877) 部分的なAPIキー更新は省略されたフィールドを保持します。ロールベースアクセス制御で拒否されたリクエストの監査記録は認証済みIDとパスパラメータを含みます。

- [#20088](https://github.com/emqx/emqx/pull/20088) [#19056](https://github.com/emqx/emqx/pull/19056) [#20135](https://github.com/emqx/emqx/pull/20135) [#20189](https://github.com/emqx/emqx/pull/20189) ダッシュボードユーザーはユーザーメニューから自身のパスワードを変更可能です。OIDC設定更新はマスク済みJWKSファイルを保持します。管理者はSAMLサービスプロバイダーメタデータをダウンロードでき、LDAPシングルサインオンは空パスワードを認証失敗として扱います。

- [#20165](https://github.com/emqx/emqx/pull/20165) ダッシュボードおよびREST APIの認証とCORS応答のHTTP/2レスポンスヘッダーを修正しました。

- [#19773](https://github.com/emqx/emqx/pull/19773) [#19802](https://github.com/emqx/emqx/pull/19802) [#19564](https://github.com/emqx/emqx/pull/19564) [#19896](https://github.com/emqx/emqx/pull/19896) 大きなTCP、TLS、WebSocket入力のデバッグログは短いプレフィックスを表示します。GCP Pub/Subのログとトレースはリクエストボディを編集し、`payload_encode = hidden`設定のログハンドラーはログフォーマッターをクラッシュさせずにペイロードを編集可能です。ライセンス情報は非ASCII名を正しく表示します。

## 5.10.5

*リリース日: 2026-09-17*

EMQX 5.10.5へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### プラグイン

- [#17449](https://github.com/emqx/emqx/pull/17449) EMQX Backup Syncプラグインを追加しました。これはData Backup APIを通じてプライマリクラスターからセカンダリクラスターへ選択した設定とサポートされるテーブルデータを定期的に同期します。プラグインはセカンダリクラスターのみでインストール・実行され、プライマリクラスターへのHTTPS接続にTLSオプションの設定をサポートします。ダッシュボードユーザーやAPIキーは同期しません。

- [#17887](https://github.com/emqx/emqx/pull/17887) EMQX REST APIを介した同期MQTTリクエスト/レスポンスフロー用の`emqx_sync_request`プラグインを追加しました。リクエストカウンターと現在の保留状態のノードローカルCLI診断も提供します。

#### パフォーマンス

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証・認可リソース用のバッファワーカープールの生成を停止しました。これらのリソースは常に`simple_sync_query`を介してクエリされ、バッファワーカーをバイパスするため、以前生成されたワーカーはアイドル状態で未使用でした。

- [#18138](https://github.com/emqx/emqx/pull/18138) [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプションHTTP APIのディープページクエリを改善しました。各ターゲットノードでメモリ内サブスクリプション行を蓄積し、ページネーションバッチごとに1回のRPCを回避します。

#### アクセス制御

- [#17864](https://github.com/emqx/emqx/pull/17864) ダッシュボードユーザーとAPIキーのスコープリストで特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）と他のスコープの混合を拒否するようになりました。これら4つの特権スコープは管理者相当の効果を持つため、制限付きスコープリストと組み合わせても意味のある制限になりません。アカウントに管理者相当の権限を持たせるか否かに応じて、特権のみまたは非特権のみのスコープリストを使用してください。混在した既存レコードは次回更新まで機能しますが、次回更新時には分割が必要です。

#### データ統合

- [#17948](https://github.com/emqx/emqx/pull/17948) DynamoDBコネクターにAWS IAMロール認証を追加しました。アクセスキーIDとシークレットアクセスキーが省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的資格情報を取得し、有効期限前に更新します。

- [#17472](https://github.com/emqx/emqx/pull/17472) IoTDB REST APIコネクターのヘルスチェックのオーバーヘッドを削減しました。各チェックで全データベースを列挙する代わりにバウンデッドバージョンクエリを使用します。

- [#18917](https://github.com/emqx/emqx/pull/18917) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - `bootstrap_hosts`は`[::1]:9092`や`[fd00::5]:9092,host2:9093`のようなブラケット付きIPv6アドレスを受け入れます。
  - コネクターはIPv6のみ解決するホスト名やIPv6アドレスを広告するブローカーに接続可能です。
  - 新しい`socket_opts.ip_family`オプションはIPアドレスファミリーを選択します。デフォルトの`auto`はIPv4を優先し、次にIPv6を試します。`ipv6`に設定するとIPv6のみ、`ipv4`に設定するとIPv4のみを使用します。

  Kafkaクライアントライブラリのアップグレードにより、SASL再認証中に保留中の同期プロデュースリクエストがタイムアウトする問題が修正されました。

#### デプロイメント

- [#17593](https://github.com/emqx/emqx/pull/17593) `emqx ctl relup upgrade`に`--force`フラグを追加しました。デフォルトでは`data/patches/`に`*.beam`ホットパッチファイルがある場合、アップグレードは拒否されます。`--force`を指定するとパッチを保持してアップグレードを続行します。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、互換ディストリビューション向けにEnterprise Linux 10 (EL10)パッケージを追加しました。

- [#18118](https://github.com/emqx/emqx/pull/18118) macOS 26 (Tahoe)パッケージのリリースを開始しました。

### バグ修正

#### コアMQTT機能

- [#17729](https://github.com/emqx/emqx/pull/17729) WS/WSSリスナーのオプション更新時に発生する一時的な「address already in use」エラーを修正しました。TLS証明書のローテーションなどでリスナーのポートを再バインドする際、OSが古いソケットをまだ解放していない場合、EMQXは短時間再バインドをリトライします。

- [#17522](https://github.com/emqx/emqx/pull/17522) グローバルセッションレジストリからの古いエントリを削除するスロットル付きバックグラウンドスイープを追加しました。セッション所有者がクリーンに登録解除せず終了した場合にエントリが残ることがあります。スイープはノードあたり毎秒最大500行を走査し、10分に1回以下の頻度で実行され、クリーンアップのオーバーヘッドを制限します。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5のUser Property解析コストを二次関数的から線形に削減しました。以前は多数のUser Propertyを持つCONNECT、PUBLISH、SUBSCRIBEパケットで、各プロパティがリストの末尾に追加されるため、所有コネクションプロセスのスケジューラ時間が超線形に増加していました。解析はエントリ数に線形スケールしつつ、ワイヤ順序を保持します。

- [#18356](https://github.com/emqx/emqx/pull/18356) MQTT接続はノード起動完了まで拒否されるようになりました。これにより認証、認可、プラグインのセキュリティフックが有効になる前にリスナーがトラフィックを処理することがなくなります。`GET /status`エンドポイントは起動中にHTTP 503を返し、ロードバランサーがノードを迂回できます。

- [#18538](https://github.com/emqx/emqx/pull/18538) マルチテナンシークライアントリストが異なるネームスペースで再接続した永続セッションを追従しない問題を修正しました。以前は`clean_start=false`で既存セッションを再開した際、`GET /api/v5/mt/ns/{ns}/client_list`が古いネームスペースにクライアントをリストし続け、新しいネームスペースのリストに含まれませんでした。クライアントリストとネームスペース別クライアント数は常に接続時のネームスペースを反映します。

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。以前はアプリケーションが停止してもリスナーがクライアントトラフィックを受け入れ続け、パブリッシュクライアントがルールエンジンなどで`hook_callback_exception`エラーを引き起こし、数秒後にリスナー停止で収束していました。リスナーを先に停止することでアプリケーション停止中のクライアントトラフィック処理を防止します。シャットダウン開始時点で`GET /status`はノード非稼働を報告し、ロードバランサーは新規接続を停止します。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECTパケット前に受信した不正パケットは接続を閉じ、接続プロセスのクラッシュを防止します。

#### セキュリティ強化

- [#18205](https://github.com/emqx/emqx/pull/18205) インポート時のデータバックアップアーカイブ検証を強化し、バックアップファイルの内容が対象テーブルにのみ復元されるようにしました。

- [#17451](https://github.com/emqx/emqx/pull/17451) [#17553](https://github.com/emqx/emqx/pull/17553) バックアップファイルのダウンロードをダッシュボード管理者のみに制限しました。APIキー呼び出しはダッシュボードアカウントやAPIキーを含まないアーカイブのダウンロードを継続可能です。

- [#17531](https://github.com/emqx/emqx/pull/17531) JSON処理中のまれなメモリ安全性問題を修正するため`jiffy`を1.1.4にアップグレードしました。

- [#17652](https://github.com/emqx/emqx/pull/17652) Prometheus設定APIがプッシュゲートウェイヘッダーに保存された`Authorization`ヘッダー値を返す問題を修正しました。APIはこれらの値を応答で編集します。

- [#17857](https://github.com/emqx/emqx/pull/17857) 認証・認可バックエンドのクエリトレース、JWT署名鍵、HTTPコネクターのリクエストヘッダー、Prometheus設定API応答、認証作成応答などのログ・トレース・API応答での機密情報の編集を改善しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期のデバッグログに成功した設定変更結果を含めるのを停止しました。結果にはHTTP認証ヘッダーテンプレートなどの秘密情報が含まれており、ログ編集でカバーされていませんでした。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用RESTエンドポイントは秘密情報を平文で返しません：

  - `GET /listeners`および`GET /listeners/{id}`はリスナーの`ssl_options.password`を`******`で表示します。
  - `GET /exhooks`および`GET /exhooks/{name}`はgRPCクライアントの`ssl.password`を`******`で表示します。
  - `POST /license`の監査ログはリクエストボディを`******`で記録し、ライセンスキーが`GET /audit`に表示されないようにします。

  `******`プレースホルダーを含むボディでリスナーやexhookサーバーを更新しても保存済みの秘密は変更されません。

  HOCONを0.46.3にアップグレードし、配列型設定フィールド内の機密値を`******`で表示し、設定検証エラーログで機密値を印刷しません。

- [#18262](https://github.com/emqx/emqx/pull/18262) [#18867](https://github.com/emqx/emqx/pull/18867) QUICスタックをquicer 0.4.9 (msquic 2.5.7)にアップグレードしました。CVE-2026-32179のセキュリティ修正が含まれます。

#### アクセス制御

- [#17645](https://github.com/emqx/emqx/pull/17645) PingFederateなどの厳格なIDプロバイダーでJWKS取得が失敗する問題を修正しました。Erlang/OTPのHTTPクライアントが空の`TE`ヘッダーを送信していたため、503応答やTCPリセットが発生していました。EMQXはJWKS取得時にユーザー指定の`TE`ヘッダーがない場合、`TE: trailers`を明示的に送信します。

- [#17643](https://github.com/emqx/emqx/pull/17643) `plain`パスワードハッシュアルゴリズムが大文字小文字違いのパスワードを認証時に受け入れていた問題を修正しました。

- [#17651](https://github.com/emqx/emqx/pull/17651) `POST /authentication`で認証器作成時にJWT HMAC秘密鍵、HTTP `Authorization`ヘッダー、リクエストボディパスワードなどのプロバイダー秘密が編集されずに返されていた問題を修正しました。作成応答はリスト・取得エンドポイントと同様の編集を適用します。

- [#18147](https://github.com/emqx/emqx/pull/18147) ダッシュボードおよび管理APIのスコープベース認可を強化しました。HTTPルーターと同様にリクエストパスをパーセントデコードし、`.`および`..`セグメントを解決します。既知のAPIルートにマップされないリクエストは、明示的なスコープ制限のあるダッシュボードユーザーに拒否されます。

- [#18200](https://github.com/emqx/emqx/pull/18200) APIキーのスコープが明示的に設定されていない場合の更新失敗を修正しました。APIキー作成・更新リクエストは`unset`またはロールデフォルトと一致するスコープリストを明示的スコープなしとみなし、読み取り結果の再送信を許可し、将来互換の暗黙スコープを保持します。デフォルト管理者も明示的リストではなく暗黙のロールデフォルトスコープを使用します。既存の明示的ロールデフォルトスコープを持つデフォルト管理者レコードは起動時に`unset`に変換されます。

- [#18997](https://github.com/emqx/emqx/pull/18997) ダッシュボードユーザーのスコープがロールのデフォルトセットと一致する場合の保存エラーを修正しました。APIは`unset`または要求されたロールのデフォルトと一致するスコープリストを明示的スコープなしとみなし、ユーザーは将来のロールデフォルト変更に従います。

- [#18963](https://github.com/emqx/emqx/pull/18963) リクエストボディの`desc`または`enable`フィールドが省略された場合に`POST /api/v5/api_key`がHTTP 500を返す問題を修正しました。キーは空のメモとデフォルトで有効状態で作成されます。未知のリクエストフィールドは無視されます（例：`description`は`desc`のエイリアスではありません）。

#### データ統合

- [#17538](https://github.com/emqx/emqx/pull/17538) Redis Sentinelリソースが単一のグローバルSentinelマネージャーを共有していた問題を修正しました。同一ノードの複数Redis Sentinelリソースは独立したSentinelサーバーリストと認証情報を保持し、他のリソースのSentinel設定経由の接続を防ぎます。

- [#17627](https://github.com/emqx/emqx/pull/17627) PostgreSQLコネクターのプリペアドステートメント無効時のバッチ実行を修正しました。異なるSQLテンプレートを使う同時バッチアクションが同一PostgreSQL接続でインターリーブし、`protocol_violation`や`invalid_sql_statement_name`エラーを引き起こしていました。

- [#17701](https://github.com/emqx/emqx/pull/17701) PostgreSQLアクションのバッチSQLテンプレートが行を返す場合（例：`SELECT ...`）、混乱を招く`badarith`エラーを修正しました。バッチは行返却SQLをサポートしません。EMQXはクラッシュせず明確な非対応SQLエラーを返します。

- [#17954](https://github.com/emqx/emqx/pull/17954) 低書き込みレート時にフラッシュされないGreptimeDB非同期バッチを修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) ストレージアカウントにコンテナが多すぎる場合にAzure Blob Storageコネクターのヘルスチェックがタイムアウトまたは大きな帯域幅コストを発生させる問題を修正しました。#16935の補完修正です。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafkaクライアントライブラリ`brod`を4.5.4から4.5.5にアップグレードしました。Kafka 2.2.0に対するコンシューマーグループ参加失敗（`member_id_required`）を修正し、`brod`が割り当てられたメンバーIDを破棄せず再試行に使用します。

- [#17597](https://github.com/emqx/emqx/pull/17597) 認証が必要なMongoDB 8.0+への接続失敗を修正しました。ドライバーは認証前に`buildInfo`を問い合わせて認証方式を選択していましたが、MongoDB 8.0は認証済み呼び出し元のみ許可します。ドライバーはプローブをスキップし、すべてのサポート対象MongoDBで受け入れられるSCRAM-SHA-1を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備・状態チェックを修正し、SQLを実行せずに解析し、サポートされないトップレベルDDL/DCL/TCL文を拒否します。ペイロードプレースホルダーが最後のバインドパラメータの場合、4000バイト超のテキストペイロードのサポートを改善しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) サービスアカウントが設定トピックのサブスクリプション作成権限を欠くGCP PubSubコンシューマーソースが、権限付与後も`connected`にならない問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) ConfluentプロデューサーコネクターのTLSピア検証を有効化するオプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSubプロデューサー・コンシューマーコネクターのTLSピア検証を有効化するオプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクター更新時にアクションバッファワーカーがブロックされ、メッセージが次の再試行間隔までキューに残る問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) ヘルスチェックタイムアウト時にKafkaおよびPulsarコネクターが`disconnected`状態になる問題を修正しました。`connecting`状態に入り、内部バッファメッセージの破棄を防ぎます。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafkaプロデューサーアクションの再試行メトリクスを修正しました。`retried`、`retried.success`、`retried.failed`カウンターはブローカー再接続後に内部バッファが再送したメッセージを反映し、再試行メッセージの最終成功・失敗を判別可能にしました。以前は内部再試行数に関わらず`0`のままでした。`success`と`failed`カウンターは影響を受けず二重計上されません。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafkaプロデューサーの`max_linger_time`がメモリモードバッファで再び有効になりました（Kafkaクライアントライブラリwolffを4.1.11にアップグレード）。バッチ未満のメッセージがバッファされている場合、`max_linger_time`まで待機して追加メッセージを集め、プロデュースリクエストの頻度を減らします。フルバッチ分のデータが揃うと即時送信し、パブリッシュパスは遅延しません。デフォルト`max_linger_time=0`は従来の即時送信動作を維持します。

  Azure Event HubsおよびConfluentプロデューサーコネクターも同じクライアントライブラリを使用しているため同様です。

- [#18251](https://github.com/emqx/emqx/pull/18251) 強制停止されたワーカー後に古いgRPCチャネルが残ると再起動に失敗するGreptimeDBコネクターを修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷時に接続・切断を繰り返すGreptimeDBコネクターを修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDBが応答しない場合のみ失敗します。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearchアクションの`index`と`id`値をリクエストパス作成時にURLエンコードするようにしました。これにより、テンプレート値内の`#`や`/`などの文字がリクエストターゲットを変更せず単一パスセグメントのリテラルテキストとして扱われます。JSONリクエストボディは影響を受けません。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSubプロデューサー・コンシューマーコネクターのAPI応答で`service_account_json`値が編集されずに返されていた問題を修正しました。コネクター作成・取得時に`******`として返されます。

- [#18328](https://github.com/emqx/emqx/pull/18328) SnowflakeコネクターがSnowflakeエンドポイント接続時に設定された`ssl`オプションを適用するようになりました。以前は`ssl`設定を無視し、サーバー証明書を検証していませんでした。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL ServerアクションおよびMySQLアクション（バッチ挿入有効時）のテンプレート`INSERT`文の検証と安全なレンダリングを改善しました。EMQXはSQL文を作成時に解析し、無効なSQLを拒否します。レンダリング時にはSQL文脈に応じた適切なエスケープを行います。

  許容される構文は定数、文字列と文字列補間、算術、関数、条件式、条件演算子の大部分です。MySQLは`ON DUPLICATE KEY UPDATE`を、ClickHouseは`FORMAT Values`と`FORMAT JSONCompactEachRow`を、TDengineは`INSERT ... USING ... TAGS`とテーブル識別子補間をサポートします。

  MySQLブリッジはすべての接続で`ANSI_QUOTES`と`NO_BACKSLASH_ESCAPES`を無効化します。ClickHouseブリッジはSQLテンプレートからバッチ値区切り文字を推測し、設定値を無視します。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合のSQLテンプレートレンダリングを修正しました。Dorisバッチ挿入はDoris互換の構文とエスケープを使用し、MySQLテンプレートはエスケープされたドル記号を正しく処理します。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengineアクションのエラーを修正しました。アクションが見つからない場合、エラーはアクションIDではなくコネクターIDを示していました。

#### プラグイン

- [#17875](https://github.com/emqx/emqx/pull/17875) クラスタープラグイン設定に存在せずローカルで実行されていない古い展開済みプラグインディレクトリを無視するようにプラグイン管理HTTP APIを修正しました。これらの古いパッケージはプラグイン一覧/詳細/設定/スキーマ応答に表示されず、プラグイン操作APIで操作できず、HTTPインストールAPIで同じパッケージの再インストールを妨げません。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。

  EMQXはプラグインパッケージが展開されているが`plugins.states`で有効化・無効化されていない場合、起動時とHTTP APIアクセス時にエラーをログに出力します。

- [#17710](https://github.com/emqx/emqx/pull/17710) CLI経由のプラグインインストール時の`failed_to_get_plugin_config_from_cluster`警告を修正しました。

  `emqx ctl plugins install`コマンドはHTTP APIと同様に`fresh_install`モードでプラグインをインストールし、新規インストールプラグインのクラスタ設定検索をスキップし、クラスタ内の各ノードでの`config_not_found_on_node`警告の繰り返しを回避します。

  `emqx ctl plugins install`に`--cluster`フラグを追加し、指定時はプラグインパッケージを全稼働ノードに配布・インストールします。

- [#17934](https://github.com/emqx/emqx/pull/17934) プラグインパッケージインストール時に、コードをロードする前にアプリケーション宣言、設定スキーマ、デフォルト設定を検証するように修正しました。

- [#18334](https://github.com/emqx/emqx/pull/18334) ノード再起動後にプラグインが起動に失敗する問題を修正しました。`emqx_plugins`アプリケーションを依存として宣言するプラグインはノード起動が10秒遅延し、再起動後に有効だが起動していない状態になります。EMQXはこの依存宣言を無視し警告をログに出力します。バンドルプラグインは宣言しません。起動タイムアウト内にプラグインが起動しない場合、エラーログに起動していない宣言済みアプリケーションを列挙します。

- [#18338](https://github.com/emqx/emqx/pull/18338) プラグインの起動順序を変更し、すべてのEMQXアプリケーション起動後にプラグインが起動するようにしました。プラグインは`applications`リストに任意のEMQXアプリケーションを宣言可能です。以前は`emqx_management`など起動が遅いアプリケーションを宣言するとノード再起動後にプラグインが起動しませんでした。

- [#18469](https://github.com/emqx/emqx/pull/18469) ホットアップグレード（relup）プラグインはターゲットバージョン文字列の検証とアップグレードパスの互換性チェックを行い、不適合または不正なアップグレードパッケージはインストール済みリリースのファイルを削除・上書きせずに拒否します。

#### ゲートウェイ

- [#17885](https://github.com/emqx/emqx/pull/17885) LwM2Mゲートウェイが`password`、`secret`、`private_key`、`access_token`などの機密REGISTERクエリフィールドを登録・更新MQTTレポートに含める問題を修正しました。

- [#18044](https://github.com/emqx/emqx/pull/18044) LwM2M登録クエリパラメータを含む構造化CoAPパケットのデバッグログから機密フィールドを編集しました。

- [#17395](https://github.com/emqx/emqx/pull/17395) LwM2MゲートウェイのObserve通知が`gateway.coap.notify_type`設定を尊重し、ACK待ち中の確認可能Observe通知をキューイングし、静かに破棄しないように修正しました。

- [#17427](https://github.com/emqx/emqx/pull/17427) JT/T 808ゲートウェイのスキーマ検証を修正し、`allow_anonymous`が`true`の場合に`registry`と`authentication`のURLが空または省略可能になりました。以前は`not_empty`バリデータが両フィールドに適用され、匿名モードで使用しなくても空文字列送信時に400エラーが発生していました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイは認証時に受け入れた電話番号を接続IDとして使用し、登録コード認証試行や異なる電話番号のアップリンクフレームを拒否します。

- [#18825](https://github.com/emqx/emqx/pull/18825) CoAP Observe通知がACK未受信後に再送されず、後続通知が保留キューでブロックされる問題を修正しました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SNはスリープクライアントのスリープ期間満了時に設定されたWillメッセージをパブリッシュし、クライアントが正常切断した場合はWillメッセージをパブリッシュしません。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) クラスターRPC層が予期しない理由で中断した際に、設定更新コマンド（REST APIおよびCLI）が`function_clause`クラッシュレポートでクラッシュする問題を修正しました。例えば、クラスターRPCテーブルがノード起動やリカバリ中にまだ利用できない場合の`{no_exists, cluster_rpc_mfa}`などです。これらの失敗は構造化エラーとして呼び出し元に返されます。

- [#18000](https://github.com/emqx/emqx/pull/18000) コミュニティ（シングルノード）ライセンスのノードがクラスタリング対応ライセンスを持つクラスターに参加する際に発生する起動クラッシュループを修正しました。以前はピアのライセンス複製前にクラスターメンバーシップが確立されると`SINGLE_NODE_LICENSE`エラーで起動拒否され、自動再起動監督下でクラッシュループしていました。ノードはクラスタリングライセンス同期のための猶予期間を待機し、猶予期間終了後もクラスタリングライセンスがなければ拒否されます。

- [#18013](https://github.com/emqx/emqx/pull/18013) 永続化された`mqtt.max_packet_size`がローカル設定と異なるクラスターに参加中にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQXアプリケーション起動時に同期済み設定からリスナーを作成します。

- [#18861](https://github.com/emqx/emqx/pull/18861) `emqx_router_tool:scan_missing_routes/1`と`emqx_router_tool:reconcile_missing_routes/1`に渡されるオプションの検証を追加しました。無効な`chunk`や`sleep_ms`値はスキャンスロットリングを無効化したり低レベルのランタイムエラーを引き起こしていました。ツールは無効値や未知のオプションキー（例：誤字の`chunks`）を拒否し、問題のあるオプションを特定するエラーを発生させます。

#### 可観測性

- [#17709](https://github.com/emqx/emqx/pull/17709) JSONログフォーマッターのクラッシュを修正しました。ログフィールドにタプル値（例：認証トレースイベントの`result`フィールド）が含まれ、アクティブなフォーマッター設定に`chars_limit`がない場合に発生していました。このため、どの認証器が接続を許可・拒否したかを示すイベントが出力に欠落していました。これらのイベントは正しくフォーマットされるようになりました。

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheusでパブリッシュクォータ超過パケットメトリクスを`emqx_packets_publish_quota_exceeded`として公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) ノードがクラスター参加中にダッシュボードメトリクスAPI（`GET /api/v5/monitor_current`および`GET /api/v5/monitor`）が`500 INTERNAL_ERROR`を返す問題を修正しました。参加中ノードのアプリケーション再起動時にメトリクス取得が失敗しても許容し、残りの到達可能ノードの集計を返し警告をログに出します。`DELETE /api/v5/monitor`の成功時に毎回ログされていた`clear_monitor_metrics_rpc_errors`警告も修正しました。

- [#18694](https://github.com/emqx/emqx/pull/18694) SSO認証ユーザーによる監査レコードが含まれる結果ページで`GET /api/v5/audit`がHTTP 500を返す問題を修正しました。

#### API

- [#18067](https://github.com/emqx/emqx/pull/18067) 非ASCII文字（例：中国語）を含むファイル名のファイルを`GET /api/v5/file_transfer/files`で一覧表示できない問題を修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効なUnicodeエスケープシーケンスを含む設定を`PUT /configs`で送信すると内部エラーになる問題を修正しました。無効なエスケープを特定する検証エラーを返します。

- [#18816](https://github.com/emqx/emqx/pull/18816) [#18820](https://github.com/emqx/emqx/pull/18820) `PUT /api/v5/telemetry/status`でリクエストボディに`enable`フィールドがない場合に`500 INTERNAL_ERROR`とErlangスタックトレースを返す問題を修正しました。エンドポイントは`400 BAD_REQUEST`と検証メッセージを返します。APIドキュメントは`enable`を必須とし、デフォルト値を表示しません。エンドポイントはこれまでデフォルト値を適用していませんでした。

#### CLI

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners`の出力で誤記されていたフィールド名`enbale`を修正し`enable`にしました。出力を解析するスクリプトは修正が必要です。

## 5.10.4

*リリース日: 2026-06-01*

EMQX 5.10.4へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### セキュリティ強化

- [#17039](https://github.com/emqx/emqx/pull/17039) APIキーによるダッシュボードユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は`administrator`ロールのAPIキーがHTTP Basic認証で`POST/DELETE /users/:username/mfa`や`POST /users/:username/change_pwd`を呼び出せました。これによりAPIキーが他ユーザーのMFAリセット・無効化やパスワード変更を行え、ダッシュボードの人間セッションと機械APIキーの分離を回避していました。

  これらのエンドポイントはAPIキー経由アクセス時に`401 API_KEY_NOT_ALLOW`を返し、既存の`/users`、`/users/:username`、`/logout`、`/api_key`へのAPIキーアクセス制限と整合します。ダッシュボードユーザーは従来通りBearerトークン（JWT）セッションで自身のMFAとパスワードを管理可能です。

- [#17169](https://github.com/emqx/emqx/pull/17169) APIキーによるダッシュボードアカウントとAPIキーのデータバックアップエクスポート・インポートを制限しました。

  APIキーで呼び出された`POST /data/export`は結果アーカイブから`dashboard_users`と`api_keys`のmnesiaテーブルセットを静かに除外します。APIキーで呼び出された`POST /data/import`はアップロードされたバックアップにこれらのテーブルセットが含まれる場合`403 FORBIDDEN`を返します。

  ダッシュボードのBearerトークン（ログイン）呼び出しは影響を受けず、ダッシュボードユーザーとAPIキーを含む完全なデータベースのバックアップと復元を継続可能です。

  これは特権昇格のギャップを解消します。既存の`/users`と`/api_key`エンドポイントはAPIキーによるダッシュボードログイン資格情報とAPIキー記録へのアクセスを拒否しますが、APIキー保持者はデータバックアップエンドポイント経由でこれらの制限を回避可能でした。

- [#17188](https://github.com/emqx/emqx/pull/17188) 認証されていない`GET /status?format=json`応答からEMQXリリースバージョン（`rel_vsn`）を削除し、ブローカーバージョンの非認証者への漏洩を防止しました。バージョンは認証済みノード情報APIで利用可能です。

- [#17200](https://github.com/emqx/emqx/pull/17200) アップロードされたtarballのパス・トラバーサルに対するプラグインインストールエンドポイントを強化しました。インストールパスは`..`セグメントを含むかプラグインインストールディレクトリ外に解決されるtarballの展開を拒否します。

  これは防御層の強化です。エンドポイントはダッシュボードログイン/APIキー認証と`emqx ctl plugins allow <name-vsn>`許可リストエントリの両方で保護されており、未認証または未認可呼び出しはこのコードパスに到達できません。両ゲートが意図的に開かれた場合もインストールディレクトリを保護します。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびそれをラップするダッシュボードアップロード）によるプラグインインストール成功時に、アップロードを許可したクラスターワイドの`emqx ctl plugins allow <name-vsn>`エントリを即座に取り消すようにしました。これにより同じ許可が別の（潜在的に異なる）tarballに再利用されるのを防ぎます。5分のTTLは維持されますが、一般的なパスでの窓口は早まります。

- [#17253](https://github.com/emqx/emqx/pull/17253) 公式ダウンロードサイトでプラグインパッケージの`.sha256`チェックサムサイドカーを公開し、ユーザーがダウンロードしたプラグインアーカイブの整合性を検証可能にしました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式EMQX Dockerイメージのイメージスキャナー検出を解消しました。

  - ランタイムイメージビルド時にDebianセキュリティアップグレードを適用し、最新のパッチ済み`libssl3t64`を取り込みます。
  - 未使用の`libgnutls30t64`パッケージを削除しました。EMQXはErlang/OTP経由でOpenSSLを使用し、GnuTLSはリンクしません。`curl`の推移的依存としてのみ存在し、スキャナーの警告対象でした。
  - Debianの`curl`パッケージを<https://github.com/stunnel/static-curl>の静的リンク済みバイナリ（OpenSSL、HTTP/2、HTTP/3対応、RTMP・GnuTLS非対応）に置き換えました。これにより`librtmp1`経由で`libgnutls30t64`が再導入されるのを防ぎます。`curl`を呼ぶコンテナヘルスチェックは変更なく動作します。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2のSSL Common Name / Subjectをクライアント識別に取り込む前にサニタイズしました。

  `proxy_protocol = true`設定のリスナーは、PROXY-Protocol SSL TLVバイトにASCII制御文字が含まれる接続を拒否します（これはMQTT取り込みの`clientid`、`username`、`password`で既に拒否されているバイトクラスと同じです）。これにより、攻撃者制御のバイトが`${cert_common_name}`や`${cert_subject}`テンプレート経由でHTTP認証・認可・ルールエンジンヘッダー値に密輸されるのを防ぎます。

  HTTP認証・認可クライアントは、レンダリングされたヘッダー名または値にCR、LF、NULバイトが含まれる場合、リクエスト送信を拒否します。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTTの`clientid`、`username`、`password`に適用されるバイトクラスチェックを`ClientInfo`とHTTPリクエストテンプレートに供給される他のフィールドに拡張しました。

  - `peersni`（TLSサーバー名指示、PROXY-Protocol v2の`authority` TLV由来も含む）を接続取り込み境界で検証し、制御文字がある場合は接続を拒否し警告をログに出します。
  - `mqtt.client_attrs_init`のVariform式で生成されるクライアント属性値は制御文字を含む場合破棄（警告付き）され、`${client_attrs.tns}`のようなテンプレートが注入バイトを下流に運べません。
  - HTTPアクション・ブリッジコネクターのヘッダー描画は、レンダリングされた名前または値にNUL、CR、LFが含まれるヘッダーを破棄します。

#### ゲートウェイ

- [#16655](https://github.com/emqx/emqx/pull/16655) JT/T 808ゲートウェイのダウンリンクメッセージでカスタム`msg_sn`をサポートしました。

  ダウンリンクMQTTメッセージペイロードのヘッダーに`msg_sn`フィールドがある場合、ゲートウェイは自動生成チャネルシーケンス番号の代わりにその値を使用します。これにより外部システムが特定ユースケースのメッセージシーケンスを制御可能です。

  またJT/T 808ゲートウェイの`string_encoding`がダウンリンクメッセージのシリアライズに適用されていなかった問題を修正しました。`string_encoding: gbk`設定時はアップリンク解析（GBK→UTF-8）とダウンリンクシリアライズ（UTF-8→GBK）が正しく動作します。

#### データ統合

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafkaソースのポーリング動作を改善しました。レコードがない場合に空バッチを即返すのではなく、データを短時間待機してから返すようにし、不必要なポーリング遅延を減らし、Kafkaコンシューマーが新規レコードをより安定的に受信できるようにしました。

- [#17098](https://github.com/emqx/emqx/pull/17098) influxdb-client-erlを1.1.13から1.1.18にアップグレードし、InfluxDBコネクターに`ping_with_auth`オプション（デフォルトfalse）を追加しました。これにより一部InfluxDB互換サービスで認証情報を含むヘルスチェックが可能です。

#### デプロイメント

- [#16853](https://github.com/emqx/emqx/pull/16853) v5ライセンサー解析をv6ライセンスキーに対応するように前方互換化しました。

## 5.10.3

*リリース日: 2026-01-28*

EMQX 5.10.3へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### デプロイメント

- [#16491](https://github.com/emqx/emqx/pull/16491) macOS 15 (Sequoia)パッケージのリリースを開始しました。

#### 可観測性

- [#16135](https://github.com/emqx/emqx/pull/16135) `GET /monitor_current` HTTP APIに新たに`rules_matched`と`actions_executed`の2つのメトリクスと対応するレートを追加しました。これらはマッチしたルール数とアクション実行率（成功＋失敗）を追跡します。

- [#16324](https://github.com/emqx/emqx/pull/16324) HTTP API経由でパブリッシュされたメッセージのエンドツーエンドトレーシングをサポートしました。

#### セキュリティ

- [#16456](https://github.com/emqx/emqx/pull/16456) EMQXはTLS 1.3のステートレスセッションチケットを使用したセッション再開をサポートしました。これによりサーバー側のセッション状態保存なしにクライアントがTLSセッションを再開可能です。

  **設定**

  - **ノードレベル**: `node.tls_stateless_tickets_seed`

    TLS 1.3ステートレスセッションチケット生成用の秘密鍵シード。

  - **リスナーレベル**: `listeners.ssl.<name>.ssl_options.session_tickets`

    TLS 1.3セッション再開を有効化。サポート値:

    - `disabled`（デフォルト）
    - `stateless`
    - `stateless_with_cert`（チケットに証明書情報を含む）

  **注意**

  - `node.tls_stateless_tickets_seed`が設定され（空でない）かつリスナーSSLオプションで`session_tickets`が有効な場合にのみチケットが生成されます。
  - `session_tickets`が有効でも`node.tls_stateless_tickets_seed`が空の場合、チケットは生成されず、リスナー起動時にエラーログが出ます。

#### ゲートウェイ

- [#16220](https://github.com/emqx/emqx/pull/16220) JT808ゲートウェイに`jt808.frame.parse_unknown_message`設定オプションを追加し、不明なメッセージIDのメッセージを解析して透過的に転送可能にしました。

- [#16596](https://github.com/emqx/emqx/pull/16596) JT/T 808プロトコル2019をサポートしました。

#### データ統合

- [#16511](https://github.com/emqx/emqx/pull/16511) IoTDBテーブルモデルのサポートを追加しました。

### バグ修正

#### コアMQTT機能

- [#16349](https://github.com/emqx/emqx/pull/16349) リクエストレスポンス情報プロパティ処理時の型不一致によるMQTT v5接続のクラッシュを修正しました。

- [#16514](https://github.com/emqx/emqx/pull/16514) クライアントの広告`Maximum-Packet-Size`を超えるブローカーからのメッセージ受信時にWebSocket接続がクラッシュする問題を修正しました。

#### ルールエンジン

- [#16489](https://github.com/emqx/emqx/pull/16489) 以下のルール関数が常に`undefined`を返す問題を修正しました：`msgid/0`、`qos/0`、`topic/0`、`topic/1`、`flags/0`、`flag/1`、`clientid/0`、`username/0`、`peerhost/0`、`payload/0`、`payload/1`。

  注：これはEMQX v4の後方互換性修正です。これらの関数はEMQX v5以降で非推奨です。推奨される使用法はルール評価コンテキストのフィールドを直接参照することです（例：`SELECT clientid ...`）。

#### データ統合

- [#16263](https://github.com/emqx/emqx/pull/16263) Kafkaソースコネクターのヘルスチェックは現在のEMQXノードに割り当てられたパーティションのみのリーダー接続性を検証し、不要なアイドル接続と誤警報を防止します。

- [#16336](https://github.com/emqx/emqx/pull/16336) ダッシュボードからの接続テストやコネクター停止時のタイムアウトを引き起こす競合状態を修正しました。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDBコネクターのREST APIドライバー使用時にヘルスチェックでクライアント認証情報が検証されなかった問題を修正しました。ヘルスチェックは軽量なNOPクエリを送信し、誤設定を早期検出可能にしました。

- [#16415](https://github.com/emqx/emqx/pull/16415) Apache Pulsarクライアントを2.1.2にアップグレードしました。Pulsarプロデューサーアクションの`batch_size`が`1`の場合、単一メッセージを単一要素バッチとしてではなくエンコードします。これによりKey Share戦略での負荷分散が可能になります。

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTTソースのコネクターが接続喪失から復旧後にトピックを再サブスクライブしなかった問題を修正しました。ソースは再接続時に自動的に再サブスクライブします。

- [#16585](https://github.com/emqx/emqx/pull/16585) GreptimeDB TLS接続失敗問題を修正しました。

- [#16622](https://github.com/emqx/emqx/pull/16622) 非同期クエリモードのアクションが複数のヘルスチェック失敗後に切断されるとフォールバックアクションが2回トリガーされる問題を修正しました。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) リモート側が再ブートストラップを必要とする場合に誤ってスキップしていたCluster Linkルートレプリケーションプロトコルの回復シーケンスを修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) 複数の独立したCluster Linkが設定され、いくつかが長期間ダウンした場合に、古いルートレプリケーション状態のクリーンアップ中に生存ルートが誤って内部ルーティングテーブルから削除される問題を修正しました。

- [#16543](https://github.com/emqx/emqx/pull/16543) クラスターの自動クリーン手順の堅牢性を改善しました。初回起動時に自動クリーン機能が無効化されていると、設定変更後も有効化されませんでした。

#### セキュリティ

- [#16625](https://github.com/emqx/emqx/pull/16625) SAML SSOバックエンドの署名検証オプション`idp_signs_envelopes`と`idp_signs_assertions`を追加しました。これらはデフォルトで`false`で、IdPがSAMLレスポンスに署名する場合に明示的に有効化が必要です。

#### アクセス制御

- [#16304](https://github.com/emqx/emqx/pull/16304) EMQX 5.3.0未満からのアップグレード後にMFAが有効化できなかった問題を修正しました。これはログインユーザーデータベースレコードの非互換性によるものでした。

- [#16541](https://github.com/emqx/emqx/pull/16541) OIDC発行者URLの末尾スラッシュが保存時に自動付加され、OIDCプロバイダーの発行者不一致エラーを引き起こしていた問題を修正しました。

#### 可観測性

- [#16672](https://github.com/emqx/emqx/pull/16672) Erlang PIDがログデータフィールドとして出力されるようにしました。

- [#16699](https://github.com/emqx/emqx/pull/16699) 競合状態で以下のような長く難解なログが出力される問題を修正しました。

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

  EMQXはより意味のある情報をログに出力し、問題のデバッグを支援します。

- [#16785](https://github.com/emqx/emqx/pull/16785) シングルノード展開時のプラグイン起動警告のノイズを削減しました。EMQXはクラスタ設定同期中にローカルノードからプラグイン設定を取得しなくなり、`config_not_found_on_node`警告の繰り返しを回避します。

- [#16862](https://github.com/emqx/emqx/pull/16862) 既に期限切れのリクエストに対する非同期応答受信時に警告ログを追加しました。

- [#16954](https://github.com/emqx/emqx/pull/16954) 理由が`emsgsize`（受信パケットが`mqtt.max_packet_size`を超過）であるクライアント接続終了を警告レベルでログ出力するようにしました。

- [#17255](https://github.com/emqx/emqx/pull/17255) コンテナ内のメモリ使用報告を改善しました。ブローカーはcgroup v2、cgroup v1、ホストの`/proc/meminfo`のうち最も制約の厳しいメモリ読み取り値を選択します。最小の非ゼロ合計値が勝ち、合計が同じ場合は使用率の大きい方が勝ちます。以前はコンテナのcgroup制限が厳しい場合にホストビューが誤った高使用率を示す、またはcgroupにメモリ制限が設定されていない場合に使用率が約0%に崩壊するなど誤解を招く読み取りがありました。過負荷保護閾値と`Memory used`メトリクスは実際にプロセスを制約する制限を反映します。

#### 管理

- [#17365](https://github.com/emqx/emqx/pull/17365) `emqx ctl trace`がトレースフィルタータイプ`ruleid`を受け付けるように修正しました。以前は`emqx ctl trace start <name> ruleid <rule-id> <log-level>`（および対応する`trace add ...`）がCLI引数パーサーに`ruleid`フィルターがなく一般エラーとなっていました。他のフィルタータイプ（`client`、`topic`、`ip_address`）は影響ありません。

## 5.10.2

*リリース日: 2025-11-11*

EMQX 5.10.2へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### データ統合

- [#16183](https://github.com/emqx/emqx/pull/16183) 期限切れメッセージのドロップに関するログ（`buffer_worker_dropped_expired_messages`）を警告レベルで出力し、リソースIDごとにスロットルします。これにより特定の外部リソースが受信メッセージレートに追いついていない状況を特定しやすくなります。

- [#16206](https://github.com/emqx/emqx/pull/16206) Kafkaプロデューサーコネクターに`allow_auto_topic_creation`設定オプションを追加しました。有効化すると、クライアントがメタデータフェッチリクエスト時に存在しないトピックを指定した場合、Kafkaが自動的にトピックを作成します。

- [#16209](https://github.com/emqx/emqx/pull/16209) GreptimeDBコネクターにカスタムタイムスタンプ列名（`ts_column`）パラメータ指定を追加しました。

#### パフォーマンス

- [#15949](https://github.com/emqx/emqx/pull/15949) リスナー設定の`parse_unit`のデフォルト値を`chunk`から`frame`に変更しました。ペイロードサイズがソケットバッファ（デフォルト4KB）を超える場合のCPU使用率を大幅に削減できます。

  **注意**: `parse_unit = frame`では、`PUBLISH`パケットが最大許容サイズを超えると、EMQXは`DISCONNECT`パケットを送信せず接続を閉じます。

- [#16165](https://github.com/emqx/emqx/pull/16165) `GET /clients_v2` APIのパフォーマンスを最適化しました。クラスターに約5万クライアント以上存在する場合、クライアントリスト取得API呼び出しが非常に遅くなるかタイムアウトすることがありました。

### バグ修正

#### コアMQTT機能

- [#15884](https://github.com/emqx/emqx/pull/15884) ごくまれに、グローバルルーティングテーブルが長期間クラスターを離脱したノードのルーティング情報を無期限に保持する問題を修正しました。

- [#15518](https://github.com/emqx/emqx/pull/15518) 多数の共有サブスクライバーが同時に切断した際に、クラスター内のルーティングテーブルと共有サブスクリプション状態に蓄積的不整合が発生する競合状態を修正しました。

#### アクセス制御

- [#16081](https://github.com/emqx/emqx/pull/16081) 拡張認証とメモリベースセッションを使用するクライアントが`session_stepdown_request_exception`エラーおよび`calling_self`理由でクラッシュする問題を修正しました。

    <details> <summary>エラーログ例</summary>

    ```
    2025-09-24T07:13:08.973954+08:00 [error] clientid: someclientid, msg: session_stepdown_request_exception, peername: 127.0.0.1:41782, username: admin, error: exit, reason: calling_self, stacktrace: [{gen_server,call,3,[{file,"gen_server.erl"},{line,1222}]},{emqx_cm,request_stepdown,4,[{file,"emqx_cm.erl"},{line,427}]},{emqx_cm,do_takeover_begin,2,[{file,"emqx_cm.erl"},{line,398}]},{emqx_cm,takeover_session,2,[{file,"emqx_cm.erl"},{line,384}]},{emqx_cm,takeover_session_begin,2,[{file,"emqx_cm.erl"},{line,305}]},{emqx_session_mem,open,4,[{file,"emqx_session_mem.erl"},{line,210}]},{emqx_session,open,3,[{file,"emqx_session.erl"},{line,263}]},{emqx_cm,'-open_session/4-fun-1-',4,[{file,"emqx_cm.erl"},{line,290}]},{emqx_cm_locker,trans,2,[{file,"emqx_cm_locker.erl"},{line,32}]},{emqx_channel,post_process_connect,2,[{file,"emqx_channel.erl"},{line,575}]},{emqx_connection,with_channel,3,[{file,"emqx_connection.erl"},{line,852}]},{emqx_connection,process_msg,2,[{file,"emqx_connection.erl"},{line,470}]},{emqx_connection,process_msgs,2,[{file,"emqx_connection.erl"},{line,462}]},{emqx_connection,handle_recv,3,[{file,"emqx_connection.erl"},{line,406}]},{proc_lib,wake_up,3,[{file,"proc_lib.erl"},{line,340}]}], action: {takeover,'begin'}, ...
    ```

    </details>

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) ルールエンジンの`jq`関数のメモリリークを修正しました。`jq`組み込み関数`index`（例：`.key | index("name")`）の使用時にメモリリークが発生していました。

#### データ統合

- [#16010](https://github.com/emqx/emqx/pull/16010) ルールのSQLに`metadata`フィールドが含まれない場合、Republishフォールバックアクションが`function_clause`エラーで失敗する問題を修正しました。

- [#16043](https://github.com/emqx/emqx/pull/16043) Kafkaデータ統合で`not_all_kafka_partitions_connected`イベント発生時のログ詳細を改善しました。

- [#16046](https://github.com/emqx/emqx/pull/16046) 数百のアクションを持つコネクターの設定読み込み・再起動時に発生する潜在的なOOMクラッシュを修正しました。

- [#16138](https://github.com/emqx/emqx/pull/16138) Redisクラスターフェイルオーバー問題を修正しました。以前は定期的な`PING`コマンド失敗時にトポロジー更新が行われず、フェイルオーバー後に古いトポロジーを使い続けることがありました。修正により`PING`失敗時にトポロジー更新がトリガーされ、コネクターが迅速に回復します。

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) ルールエンジンの`jq`関数のメモリリークを修正しました。`jq`組み込み関数`index`（例：`.key | index("name")`）の使用時にメモリリークが発生していました。

#### スマートデータハブ

- [#15706](https://github.com/emqx/emqx/pull/15706) メッセージ変換とスキーマ検証のトピックインデックス破損を修正しました。1つの項目削除でインデックスが破損し、無効化済み項目が有効のままになることがありました。

- [#15708](https://github.com/emqx/emqx/pull/15708) 外部スキーマレジストリがノード再起動後にリロードされない問題を修正しました。

- [#15810](https://github.com/emqx/emqx/pull/15810) `bytes_value`メトリクスの処理を修正する`spb_{en,de}code`関数を導入しました。従来の`sparkplug_{en,de}code`関数はProtobuf仕様に従い`bytes_value`をBase64エンコード/デコードしていませんでした。新関数は正しいエンコード/デコードを行い、旧関数は後方互換のため非推奨です。

#### 可観測性

- [#15639](https://github.com/emqx/emqx/pull/15639) `packets.subscribe.auth_error`メトリクスのカウントが誤っていた問題を修正しました。

- [#15785](https://github.com/emqx/emqx/pull/15785) MQTTユーザー名に非ASCII文字が含まれる場合のネットワーク輻輳アラームメッセージのフォーマッタークラッシュを修正しました。

- [#15963](https://github.com/emqx/emqx/pull/15963) リモートシェル（`remsh`）でのループ評価時に過剰な監査ログ生成を削減しました。

- [#15967](https://github.com/emqx/emqx/pull/15967) 大量の監査ログクリーンアップ時にMnesiaトランザクションブロックが発生し急激なメモリ増加を招く問題を修正しました。

#### ゲートウェイ

- [#15679](https://github.com/emqx/emqx/pull/15679) ExProto、JT/T 808、GB/T 32960、OCPPゲートウェイのグローバルチェーン名を修正しました。これらのゲートウェイの組み込み認証データは以前`unknown:global`にまとめられ、ゲートウェイ間で競合していました。

- [#15699](https://github.com/emqx/emqx/pull/15699) ゲートウェイ（例：CoAP）の組み込み認証データがノード停止・再起動時に誤って削除される問題を修正しました。

- [#15822](https://github.com/emqx/emqx/pull/15822) OCPP接続が一定数のメッセージ送信後にクラッシュする問題を修正しました。

#### レート制限

- [#15794](https://github.com/emqx/emqx/pull/15794) リスナー設定更新後に接続レート制限の変更が即時適用されるように修正しました。以前は内部リミッター状態の一部が正しく更新されず、設定より厳しいレート制限が適用されることがありました。

#### ExHook

- [#15683](https://github.com/emqx/emqx/pull/15683) gRPCクライアントのTLSオプションを修正し、TLSハンドシェイク時にサーバーホスト名を正しく検証できるようにしました。

## 5.9.4

*リリース日: 2026-11-27*

EMQX 5.9.4へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### プラットフォームサポートとライセンス

- [#16853](https://github.com/emqx/emqx/pull/16853) v5ライセンサー解析をv6ライセンスキーに対応するように前方互換化しました。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、互換ディストリビューション向けにEnterprise Linux 10 (EL10)パッケージを追加しました。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04パッケージを追加しました。

#### 可観測性とパフォーマンス

- [#16746](https://github.com/emqx/emqx/pull/16746) `os_mon`をデフォルトでシステム全体のメモリ統計のみ収集するように設定し、プロセスごとのメモリスキャンオーバーヘッドを削減しました。

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheusメトリクス収集のオーバーヘッドを、Mria統計の誤った繰り返しクエリを回避することで削減しました。

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafkaソースのポーリング動作を改善し、レコードがない場合に空バッチを即返すのではなく短時間待機するようにしました。これにより不必要なポーリング遅延を減らし、Kafkaコンシューマーが新規レコードをより安定的に受信できるようになりました。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5のUser Property解析コストを二次関数的から線形に削減しました。

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証・認可バックエンドのアイドルプロセスとメモリオーバーヘッドを、未使用のバッファワーカープールを生成しないことで削減しました。

- [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプションHTTP APIのディープページクエリを改善しました。各ターゲットノードでメモリ内サブスクリプション行を蓄積し、ページネーションバッチごとに1回のRPCを回避します。

#### セキュリティ強化

- [#17200](https://github.com/emqx/emqx/pull/17200) プラグインパッケージのファイルがプラグインインストールディレクトリ外に展開されるのを防止しました。`emqx ctl plugins allow <name-vsn>`の許可は発行から5分で期限切れ、パッケージのSHA-256ダイジェストにピン留め可能です。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびダッシュボードアップロード）によるプラグインインストール成功時に、アップロードを許可したクラスターワイドの`emqx ctl plugins allow <name-vsn>`エントリを即座に取り消すようにしました。5分のTTLは維持されますが、一般的なパスでの窓口は早まります。

- [#17039](https://github.com/emqx/emqx/pull/17039) APIキーによるダッシュボードユーザーアカウント管理エンドポイントへのアクセスを制限しました。

- [#17169](https://github.com/emqx/emqx/pull/17169) APIキーによるダッシュボードアカウントとAPIキーのデータバックアップエクスポート・インポートを制限しました。

- [#17188](https://github.com/emqx/emqx/pull/17188) 認証されていない`GET /status?format=json`応答からEMQXリリースバージョン（`rel_vsn`）を削除しました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式EMQX Dockerイメージを強化し、イメージスキャナー検出を解消しました。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2のSSL Common NameとSubjectをサニタイズし、クライアント識別への制御文字混入を防止しました。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTTの`clientid`、`username`、`password`に適用されるバイトクラスチェックを`ClientInfo`とHTTPリクエストテンプレートに供給される他のフィールドに拡張しました。

- [#17539](https://github.com/emqx/emqx/pull/17539) `esaml`を1.1.5にアップグレードし、SAMLレスポンスとメタデータ読み込み時のXMLエンティティ展開を無効化しました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイは認証時に受け入れた電話番号を接続IDとして使用し、登録コード認証試行や異なる電話番号のアップリンクフレームを拒否します。

- [#17857](https://github.com/emqx/emqx/pull/17857) ログ、トレース、API応答における機密データの編集を改善しました。

- [#18205](https://github.com/emqx/emqx/pull/18205) インポート時のデータバックアップアーカイブ検証を強化しました。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSubプロデューサー・コンシューマーコネクターの`service_account_json`を編集済みで返すようにしました。

- [#18328](https://github.com/emqx/emqx/pull/18328) SnowflakeコネクターがSnowflakeエンドポイント接続時に設定された`ssl`オプションを適用するようになりました。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用RESTエンドポイントは秘密情報を平文で返しません。

- [#18356](https://github.com/emqx/emqx/pull/18356) ノード起動完了までMQTT接続を拒否し、認証・認可・プラグインセキュリティフックが有効になる前にリスナーがトラフィックを処理しないようにしました。

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name`を強化し、リクエストボディに存在するフィールドのみ更新します。

- [#19030](https://github.com/emqx/emqx/pull/19030) 非管理者ダッシュボードユーザーとAPIキーは`GET /api/v5/configs`の`text/plain`形式グローバル設定取得で`403`を返します。

- [#17451](https://github.com/emqx/emqx/pull/17451) [#17553](https://github.com/emqx/emqx/pull/17553) バックアップファイルのダウンロードを管理者に制限しました。

- [#19716](https://github.com/emqx/emqx/pull/19716) バンドルされたCA信頼ストアを2026-10-20版Mozilla CAセットに更新しました。

- [#19802](https://github.com/emqx/emqx/pull/19802) GCP PubSubプロデューサーのリクエストボディ編集漏れを修正しました。

- [#19883](https://github.com/emqx/emqx/pull/19883) ルールエンジンSQLの`jq`関数で`env`と`$ENV`が空オブジェクトを返すようにしました。

- [#20029](https://github.com/emqx/emqx/pull/20029) MQTT-SNのQoS -1パブリッシュにゲートウェイ認証とパブリッシュ認可を適用しました。

- [#20116](https://github.com/emqx/emqx/pull/20116) HackneyをバンドルCA証明書で標準TLS証明書パス検証を使うように更新しました。

- [#16452](https://github.com/emqx/emqx/pull/16452) [#19989](https://github.com/emqx/emqx/pull/19989) [#20149](https://github.com/emqx/emqx/pull/20149) [#20194](https://github.com/emqx/emqx/pull/20194) `gen_rpc`を3.5.4にアップグレードし、クラスターRPCの認証ハンドシェイクを強化しました。

- [#20154](https://github.com/emqx/emqx/pull/20154) ダッシュボード、REST API、WebSocketリスナーのHTTPリクエスト解析を厳格化しました。

- [#20203](https://github.com/emqx/emqx/pull/20203) クラスターリンクがルートレプリケーション操作タイプを検証するようになりました。

- [#20209](https://github.com/emqx/emqx/pull/20209) REST APIやダッシュボード経由のプラグインパッケージアップロードでファイル名がプラグイン命名規則に合わない場合、`BAD_PLUGIN_INFO`でアップロードを拒否するようになりました。

### バグ修正

#### コアMQTT機能

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECTパケット前に受信した不正パケットは接続を閉じ、接続プロセスのクラッシュを防止します。

- [#19643](https://github.com/emqx/emqx/pull/19643) WebSocket上のMQTTパケット順序を修正し、不正パケット処理時のクラッシュを防止しました。

- [#19730](https://github.com/emqx/emqx/pull/19730) 様々な不正MQTTパケットをプロトコルエラーとして拒否し、接続を閉じるようにしました。

- [#20140](https://github.com/emqx/emqx/pull/20140) 残り長が4バイト超のMQTTパケットを不正として拒否します。

#### データ統合

- [#16263](https://github.com/emqx/emqx/pull/16263) Kafkaソースコネクターのヘルスチェックは現在のノードに割り当てられたパーティションのみのリーダー接続性を検証し、誤警報を防止します。

- [#16336](https://github.com/emqx/emqx/pull/16336) ダッシュボードからの接続テストやコネクター停止時のタイムアウトを引き起こす競合状態を修正しました。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDBコネクターのREST APIドライバー使用時にヘルスチェックで認証情報を検証しない問題を修正しました。

- [#16415](https://github.com/emqx/emqx/pull/16415) Apache Pulsarクライアントを2.1.2にアップグレードしました。

- [#16508](https://github.com/emqx/emqx/pull/16508) MQTTソースのコネクターが接続喪失後にトピックを再サブスクライブしなかった問題を修正しました。

- [#16618](https://github.com/emqx/emqx/pull/16618) Kafkaリクエストタイムアウトをメタデータリクエストタイムアウトの2倍以上（最低30秒）に自動設定し、メタデータリクエスト遅延時の不要な再接続と再試行を削減しました。

- [#16724](https://github.com/emqx/emqx/pull/16724) RabbitMQ Connector/Action/Sourceが予期せず終了した際に再起動しない問題を修正しました。

- [#16935](https://github.com/emqx/emqx/pull/16935) Azure Blob Storageアクションのヘルスチェックがコンテナ多数でタイムアウトする問題を修正しました。

- [#16971](https://github.com/emqx/emqx/pull/16971) HTTPおよびGCP PubSubアクションは一時的な接続エラー`closing`を回復可能エラーとして扱い、ログノイズを削減しました。

- [#17085](https://github.com/emqx/emqx/pull/17085) `clean_start = false`のMQTTソースコネクターがセッション内メッセージを再接続後にルールアクションにトリガーしなかった問題を修正しました。

- [#17109](https://github.com/emqx/emqx/pull/17109) PostgreSQLコネクターのプリペアドステートメント無効時のクエリ実行を修正しました。

- [#17112](https://github.com/emqx/emqx/pull/17112) RocketMQコネクターの分離性を修正し、誤設定や到達不能なコネクターが同一ノードの他のRocketMQコネクターを不安定化させないようにしました。

- [#17184](https://github.com/emqx/emqx/pull/17184) 高負荷時にMongoDBプロセスへのタイムアウト呼び出しが回復不能エラーと誤認され再試行されなかった問題を修正しました。

- [#17210](https://github.com/emqx/emqx/pull/17210) `$events/client/connack`ルールイベントに`connected_at`フィールドを追加しました。

- [#17302](https://github.com/emqx/emqx/pull/17302) Kafkaクライアントライブラリをアップグレードし、SASL再認証時の接続競合やリーダー接続再接続を改善しました。

- [#17346](https://github.com/emqx/emqx/pull/17346) RocketMQクライアント依存を`v0.7.2`にアップグレードし、非同期プロデューサーリクエストのメモリ増加を修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storageコネクターのヘルスチェックタイムアウトと帯域幅コスト問題を修正しました。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafkaクライアントライブラリ`brod`を4.5.4から4.5.5にアップグレードし、Kafka 2.2.0のコンシューマーグループ参加失敗を修正しました。

- [#17597](https://github.com/emqx/emqx/pull/17597) 認証が必要なMongoDB 8.0+への接続失敗を修正しました。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備・状態チェックを修正し、サポートされないトップレベルDDL/DCL/TCL文を拒否し、4000バイト超のテキストペイロードサポートを改善しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) GCP PubSubコンシューマーソースのサービスアカウント権限不足による接続失敗問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) ConfluentプロデューサーコネクターのTLSピア検証オプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSubプロデューサー・コンシューマーコネクターのTLSピア検証オプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクター更新時にアクションバッファワーカーがブロックされる問題を修正しました。

- [#17954](https://github.com/emqx/emqx/pull/17954) 低書き込みレート時にフラッシュされないGreptimeDB非同期バッチを修正しました。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafkaプロデューサーアクションの再試行メトリクスを修正しました。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafkaプロデューサーの`max_linger_time`がメモリモードバッファで再び有効になりました。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearchアクションの`index`と`id`値をURLエンコードするようにしました。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server、MySQLのテンプレート`INSERT`文処理を修正しました。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengineアクションのエラーを修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷時に接続・切断を繰り返すGreptimeDBコネクターを修正しました。

- [#19107](https://github.com/emqx/emqx/pull/19107) 高負荷時にGCP PubSubプロデューサーとHTTPアクションが`{error,closed}`の回復不能エラーを報告する問題を修正しました。

- [#19369](https://github.com/emqx/emqx/pull/19369) Postgresアクションのヘルスチェック中にテーブル存在確認トランザクションが次のヘルスチェックまでロックを保持する問題を修正しました。

- [#19534](https://github.com/emqx/emqx/pull/19534) HTTPアクションは回復可能なHTTPレスポンスエラーを非同期クエリ内で即時再試行しません。

- [#19802](https://github.com/emqx/emqx/pull/19802) GCP PubSubプロデューサーのリクエストボディ編集漏れを修正しました。

- [#19844](https://github.com/emqx/emqx/pull/19844) MongoDBアクションの冗長なヘルスチェックを削除しました。

- [#19994](https://github.com/emqx/emqx/pull/19994) KafkaおよびConfluentプロデューサーアクションのメモリ使用増加を修正しました。

- [#20061](https://github.com/emqx/emqx/pull/20061) 高負荷時にGCP PubSubプロデューサーとHTTPアクションが`{error,einval}`の回復不能エラーを報告する問題を修正しました。

- [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQLアクションのSQL解析トランザクションが早期に終了し、テーブルロックを解放するように修正しました。PostgreSQLクライアント接続は`emqx`というアプリケーション名で識別されます。

#### ゲートウェイ

- [#16606](https://github.com/emqx/emqx/pull/16606) DTLS上のCoAPゲートウェイの接続モードを修正しました。

- [#17426](https://github.com/emqx/emqx/pull/17426) JT/T 808ゲートウェイの匿名モード時に`registry`と`authentication`のURLが空または省略可能になりました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SNはスリープクライアントのスリープ期間満了時にWillメッセージをパブリッシュし、正常切断時はパブリッシュしません。

#### アクセス制御

- [#16541](https://github.com/emqx/emqx/pull/16541) OIDC発行者URLの末尾スラッシュ設定を保持するように修正しました。

- [#16304](https://github.com/emqx/emqx/pull/16304) EMQX 5.3.0未満からのアップグレード後にMFAが有効化できなかった問題を修正しました。

- [#16690](https://github.com/emqx/emqx/pull/16690) CRLキャッシュの`emqx_crl_cache:evict/1`が内部URL状態を完全にクリアしなかった問題を修正しました。

- [#17012](https://github.com/emqx/emqx/pull/17012) パスワードなしのCONNECTパケット時に認証チェーンが継続するよう修正しました。

#### Erlangランタイム

- [#20124](https://github.com/emqx/emqx/pull/20124) [#20233](https://github.com/emqx/emqx/pull/20233) Erlang/OTPを27.3.4.2-11に更新しました。JWKS更新時のHTTPクライアントメモリリークと不正な外部タームデコードによるノードクラッシュを修正しました。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) Cluster Linkingのルートレプリケーションプロトコル回復シーケンスで、リモート側が再ブートストラップを必要とする場合に誤ってスキップしていた問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) Cluster Linkingのガベージコレクションロジックで、複数独立Cluster Linkが設定され一部が長期間ダウンした場合に生存ルートが誤って削除される問題を修正しました。

- [#16543](https://github.com/emqx/emqx/pull/16543) クラスター自動クリーン手順の堅牢性を改善しました。

#### 可観測性

- [#17709](https://github.com/emqx/emqx/pull/17709) JSONログフォーマッターのクラッシュを修正しました。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクォータ超過パケットメトリクスをPrometheusで公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) クラスター参加中のノードでダッシュボードメトリクスAPIが`500 INTERNAL_ERROR`を返す問題を修正しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期デバッグログに成功した設定変更結果を含めるのを停止しました。

- [#18877](https://github.com/emqx/emqx/pull/18877) 役割ベースアクセス制御で拒否されたリクエストの監査記録に認証済みダッシュボードユーザーまたはAPIキーとリクエストのパスパラメータを含めるようにしました。

#### 管理

- [#18067](https://github.com/emqx/emqx/pull/18067) 非ASCII文字を含むファイル名のファイルリスト取得APIを修正しました。

- [#18820](https://github.com/emqx/emqx/pull/18820) `PUT /api/v5/telemetry/status`で`enable`フィールド省略時の`500 INTERNAL_ERROR`を修正しました。

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners`出力の誤記を修正しました。

- [#19617](https://github.com/emqx/emqx/pull/19617) バックアップエクスポート時の誤警告を修正しました。

- [#19896](https://github.com/emqx/emqx/pull/19896) 非ASCII顧客名の表示を修正しました。

## 5.8.11

*リリース日: 2026-06-22*

### 強化点

#### セキュリティ強化

- [#17188](https://github.com/emqx/emqx/pull/17188) 認証されていない`GET /status?format=json`応答からEMQXリリースバージョン（`rel_vsn`）を削除しました。

- [#17200](https://github.com/emqx/emqx/pull/17200) [#17202](https://github.com/emqx/emqx/pull/17202) プラグインインストールエンドポイントのパス・トラバーサル対策と許可リストの強化を行いました。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2のSSL Common NameとSubjectをサニタイズし、HTTP認証・認可ヘッダーへの制御文字混入を防止しました。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTTクライアントID、ユーザー名、パスワードに適用されるバイトクラスチェックを`ClientInfo`とHTTPリクエストテンプレートに供給される他のフィールドに拡張しました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイは認証時に受け入れた電話番号を接続IDとして使用し、認証不一致や異なる電話番号のアップリンクフレームを拒否します。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式EMQX Dockerイメージのイメージスキャナー検出を解消しました。

### バグ修正

#### MQTTコア機能

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5のUser Property解析コストを二次関数的から線形に削減しました。

#### ルールエンジン

- [#17210](https://github.com/emqx/emqx/pull/17210) `$events/client/connack`ルールイベントに`connected_at`フィールドを追加しました。

#### データ統合

- [#17085](https://github.com/emqx/emqx/pull/17085) `clean_start = false`のMQTTソースコネクターがセッション内メッセージを再接続後にルールアクションにトリガーしなかった問題を修正しました。

- [#17109](https://github.com/emqx/emqx/pull/17109) PostgreSQLコネクターのプリペアドステートメント無効時のクエリ実行を修正しました。

- [#17112](https://github.com/emqx/emqx/pull/17112) RocketMQコネクターの分離性を修正しました。

- [#17179](https://github.com/emqx/emqx/pull/17179) 高負荷時にMongoDBプロセスへのタイムアウト呼び出しが回復不能エラーと誤認され再試行されなかった問題を修正しました。

- [#17301](https://github.com/emqx/emqx/pull/17301) Kafkaクライアントライブラリをアップグレードしました。

- [#17346](https://github.com/emqx/emqx/pull/17346) RocketMQクライアント依存をアップグレードしました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storageコネクターのヘルスチェック問題を修正しました。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafkaクライアントライブラリをアップグレードしました。

- [#17597](https://github.com/emqx/emqx/pull/17597) MongoDB 8.0+認証接続問題を修正しました。

- [#17605](https://github.com/emqx/emqx/pull/17605) OracleアクションのSQL解析とテキストペイロードサポートを修正しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) GCP PubSubコンシューマーソースの権限不足問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) ConfluentプロデューサーコネクターのTLSピア検証オプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSubプロデューサー・コンシューマーコネクターのTLSピア検証オプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクター更新時のアクションバッファワーカーのブロック問題を修正しました。

- [#17954](https://github.com/emqx/emqx/pull/17954) GreptimeDB非同期バッチのフラッシュ問題を修正しました。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafkaプロデューサーアクションの再試行メトリクスを修正しました。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafkaプロデューサーの`max_linger_time`をメモリモードバッファで再び有効にしました。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearchアクションのリクエストパス値をURLエンコードするようにしました。

- [#18465](https://github.com/emqx/emqx/pull/18465) SQLテンプレートレンダリングを修正しました。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengineアクションのエラーを修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) GreptimeDBコネクターの接続・切断問題を修正しました。

- [#19107](https://github.com/emqx/emqx/pull/19107) GCP PubSubプロデューサーとHTTPアクションの回復不能エラーを修正しました。

- [#19369](https://github.com/emqx/emqx/pull/19369) Postgresアクションのトランザクションロック問題を修正しました。

- [#19534](https://github.com/emqx/emqx/pull/19534) HTTPアクションの非同期クエリ内即時再試行を停止しました。

- [#19802](https://github.com/emqx/emqx/pull/19802) GCP PubSubプロデューサーのログ編集漏れを修正しました。

- [#19844](https://github.com/emqx/emqx/pull/19844) MongoDBアクションの冗長ヘルスチェックを削除しました。

- [#19994](https://github.com/emqx/emqx/pull/19994) KafkaおよびConfluentプロデューサーのメモリ使用増加を修正しました。

- [#20061](https://github.com/emqx/emqx/pull/20061) GCP PubSubプロデューサーとHTTPアクションの回復不能エラーを修正しました。

- [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQLアクションのSQL解析トランザクションを早期終了しテーブルロックを解放しました。

#### ゲートウェイ

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SNのWillメッセージパブリッシュ動作を修正しました。

#### アクセス制御

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name`の部分更新問題を修正しました。

- [#19030](https://github.com/emqx/emqx/pull/19030) 非管理者のグローバル設定テキストエクスポートを制限しました。

- [#19305](https://github.com/emqx/emqx/pull/19305) バックアップファイルダウンロードを管理者に制限しました。

#### Erlangランタイム

- [#20123](https://github.com/emqx/emqx/pull/20123) [#20231](https://github.com/emqx/emqx/pull/20231) Erlang/OTPを26.2.5.14-3に更新しました。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) 設定更新コマンドのクラッシュを修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効なUnicodeエスケープシーケンスの設定送信時のエラーを修正しました。

#### 可観測性

- [#17709](https://github.com/emqx/emqx/pull/17709) JSONログフォーマッターのクラッシュを修正しました。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクォータ超過パケットメトリクスを公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) クラスター参加中のダッシュボードメトリクスAPIのエラーを修正しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期デバッグログの結果出力を停止しました。

- [#18877](https://github.com/emqx/emqx/pull/18877) 役割ベースアクセス制御拒否リクエストの監査記録を修正しました。

#### 管理

- [#18067](https://github.com/emqx/emqx/pull/18067) ファイル転送APIの非ASCIIファイル名問題を修正しました。

- [#18820](https://github.com/emqx/emqx/pull/18820) テレメトリエンドポイントのエラーを修正しました。

- [#18823](https://github.com/emqx/emqx/pull/18823) CLI出力の誤記を修正しました。

- [#19617](https://github.com/emqx/emqx/pull/19617) バックアップエクスポートの誤警告を修正しました。

- [#19896](https://github.com/emqx/emqx/pull/19896) 非ASCII顧客名の表示を修正しました。

## 5.8.10

*リリース日: 2026-04-16*

### 強化点

#### 可観測性とパフォーマンス

- [#16746](https://github.com/emqx/emqx/pull/16746) `os_mon`をデフォルトでシステム全体のメモリ統計のみ収集するように設定し、プロセスごとのメモリスキャンオーバーヘッドを削減しました。

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheusメトリクス収集のオーバーヘッドを削減しました。

#### データ統合

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafkaソースのポーリング動作を改善しました。

#### ライセンス

- [#16853](https://github.com/emqx/emqx/pull/16853) v5ライセンサー解析をv6ライセンスキーに対応するように前方互換化しました。

### バグ修正

#### クラスタリング

- [#16729](https://github.com/emqx/emqx/pull/16729) 全ノード同時再起動後のクラスター回復時間を改善しました。

#### データ統合

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTTソースのコネクターが接続喪失後にトピックを再サブスクライブしなかった問題を修正しました。

- [#16618](https://github.com/emqx/emqx/pull/16618) Kafkaリクエストタイムアウトをメタデータリクエストタイムアウトの2倍以上（最低30秒）に自動設定しました。

- [#16724](https://github.com/emqx/emqx/pull/16724) RabbitMQ Connector/Action/Sourceの予期せぬ終了時の再接続問題を修正しました。

- [#16935](https://github.com/emqx/emqx/pull/16935) Azure Blob Storageアクションのヘルスチェックタイムアウト問題を修正しました。

- [#16971](https://github.com/emqx/emqx/pull/16971) HTTPおよびGCP PubSubアクションの一時的接続エラーを回復可能エラーとして扱うように修正しました。

#### ゲートウェイ

- [#16606](https://github.com/emqx/emqx/pull/16606) DTLS上のCoAPゲートウェイの接続モードを修正しました。

- [#17030](https://github.com/emqx/emqx/pull/17030) [#17042](https://github.com/emqx/emqx/pull/17042) UDPおよびDTLS接続のCoAPクライアントテイクオーバー処理を修正しました。

#### 運用

- [#16732](https://github.com/emqx/emqx/pull/16732) 共有サブスクリプション存在時の`emqx ctl subscriptions list`クラッシュを修正しました。

#### セキュリティ

- [#16690](https://github.com/emqx/emqx/pull/16690) CRLキャッシュの`emqx_crl_cache:evict/1`が内部URL状態を完全にクリアしなかった問題を修正しました。

- [#17012](https://github.com/emqx/emqx/pull/17012) パスワードなしのCONNECTパケット時に認証チェーンが継続するよう修正しました。

#### 可観測性

- [#16672](https://github.com/emqx/emqx/pull/16672) Erlang PIDがログデータフィールドとして出力されるようにしました。

- [#16699](https://github.com/emqx/emqx/pull/16699) 競合状態での長く難解なログを意味のある情報に改善しました。

---

（以下省略）
