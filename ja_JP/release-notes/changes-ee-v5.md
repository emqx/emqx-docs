# EMQX Enterprise Version 5

## 5.10.6

*リリース日: 2026-12-07*

### 概要

EMQX Enterprise 5.10.6 は、アイドル状態の MQTT 接続のメモリ使用量を削減し、クラスター分割後の共有サブスクリプションを復元し、プラグインおよびデータ統合のリカバリーを改善します。Ubuntu 26.04 パッケージを追加しました。アップグレード前に、混在バージョンクラスター設定、CONNECT User Property の制限、および遅延応答を受ける可能性のある HTTP アクションを確認してください。

### アップグレードノート

- [#19454](https://github.com/emqx/emqx/pull/19454) クラスターに 5.3.0 より古いノードが含まれる場合、アップグレード前にログの `gen_rpc_insecure_fallback` を確認してください。`rpc.insecure_fallback` のデフォルトは `false` に変更されました。古いピアが接続を維持する必要がある場合は、すべてのノードで明示的に `true` に設定してください。

- [#18983](https://github.com/emqx/emqx/pull/18983) MQTT 5 クライアントはデフォルトで CONNECT プロパティに最大 100 ペアの User Property、Will プロパティにさらに 100 ペアを送信できます。必要に応じて `mqtt.max_connect_user_properties` を調整するか、`infinity` に設定してください。MQTT リスナーは CONNECT を最初のパケットとして要求するようになりました。

- [#19253](https://github.com/emqx/emqx/pull/19253) 長いリクエストタイムアウトを持つ HTTP ベースのコネクターでは、`max_inactive` を最長応答時間以上に設定してください。HTTP 接続に未処理のリクエストがある場合、EMQX は最後にリクエストを送信してからの時間が 60 秒と `max_inactive` の大きい方に達すると再接続を試みます。デフォルトのタイムアウト設定は変更されません。

- [#19716](https://github.com/emqx/emqx/pull/19716) [#20116](https://github.com/emqx/emqx/pull/20116) バンドルされた CA 証明書を使用するアウトゴーイング HTTPS コネクターを確認してください。本リリースでは、Mozilla CA セット（2026-10-20版）に更新し、Hackney の証明書パス検証も更新しました。特定の信頼アンカーが必要な場合は `cacertfile` を明示的に設定してください。

- [#20156](https://github.com/emqx/emqx/pull/20156) 大きな HTTP ヘッダーを送信するクライアントおよび統合を確認してください。ダッシュボード、REST API、WebSocket リスナーはデコード済み HTTP/2 ヘッダーに 32 KB の制限を課し、HTTP/1.1 リクエストで 100 行を超えるヘッダーは HTTP 431 を返します。32 KB 制限は ExHook および ExProto サーバーからの gRPC レスポンスヘッダーおよびトレーラーにも適用されます。

- [#20192](https://github.com/emqx/emqx/pull/20192) `plugins.install_dir` を変更するには、設定ファイルまたは環境変数 `EMQX_PLUGINS__INSTALL_DIR` で設定し、ノードを再起動してください。

- [#19883](https://github.com/emqx/emqx/pull/19883) プロセス環境変数を読み取るルール SQL を `jq` に更新しました。`env` と `$ENV` は空のオブジェクトを返します。

- [#19030](https://github.com/emqx/emqx/pull/19030) [#19305](https://github.com/emqx/emqx/pull/19305) `GET /api/v5/configs` のプレーンテキストエクスポートにはグローバル管理者アカウントを使用し、バックアップファイルのダウンロードには管理者アカウントを使用します。ビューアは編集済み JSON 設定とバックアップファイル一覧へのアクセスを維持します。

### 強化点

#### メモリとネットワーク

- [#19850](https://github.com/emqx/emqx/pull/19850) アイドル MQTT 接続は `mqtt.idle_timeout` の半分経過後にハイバネートし、3～15秒の範囲に制限されます。ハイバネート中の接続はキープアライブチェック間も休止可能です。キープアライブの有効期限タイミングは変更ありません。

- [#19750](https://github.com/emqx/emqx/pull/19750) [#19852](https://github.com/emqx/emqx/pull/19852) 定期的なグローバルガベージコレクションはデフォルトで 15 分毎に実行されます。各スイープは CPU スパイクを減らすため、間隔の前半に作業を分散します。`node.global_gc_interval` を `disabled` に設定すると無効化できます。

- [#19764](https://github.com/emqx/emqx/pull/19764) Erlang 分散およびクラスター RPC ソケットバッファのデフォルトは 1088 KiB になりました。これにより、大きい読み込みの後に小さい読み込みが続いた場合のメモリ保持が減少します。

#### プラグインとデプロイメント

- [#19106](https://github.com/emqx/emqx/pull/19106) [#19285](https://github.com/emqx/emqx/pull/19285) パブリッシュフックはプラグインがメッセージをパーシステンスしたことを報告可能になりました。HTTP パブリッシュ API は、サブスクリプションが一致しなくても HTTP 200 とメッセージ ID を返します。クラスターリンクはメッセージを保存したクラスター内でパーシステンス状態を保持します。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04 パッケージを追加しました。

### バグ修正

#### MQTT とクラスタリング

- [#20065](https://github.com/emqx/emqx/pull/20065) [#20142](https://github.com/emqx/emqx/pull/20142) ルーティングスキーマ v3 では、コアノード間のパーティションが修復された後に共有サブスクリプションが復元されます。EMQX はダウンまたはクラスターから離脱したノード上のメンバーへのメッセージ配信を停止し、クラスターから離脱したノードのメンバーや 15 分間ダウン状態のレプリカントノードのメンバーを削除します。

- [#19147](https://github.com/emqx/emqx/pull/19147) [#20141](https://github.com/emqx/emqx/pull/20141) セッションレジストリのクリーンアップはスイープ中にクライアントが切断しても継続されます。ノード再起動直後に接続するクライアントは登録を保持し、同じクライアント ID での後続接続がセッションを引き継げます。

- [#19643](https://github.com/emqx/emqx/pull/19643) [#19730](https://github.com/emqx/emqx/pull/19730) [#20140](https://github.com/emqx/emqx/pull/20140) WebSocket 接続は、完全な MQTT パケットに続く不完全または無効なパケットを含むフレームでパケット順序を保持します。EMQX は不正な可変長バイト整数や User Properties を一貫して処理します。避難やリバランス後の通常のセッション期限切れはエラーログを出しません。

- [#20239](https://github.com/emqx/emqx/pull/20239) コアノードの参加・離脱やノードの正常シャットダウン時に発生する断続的なローカルルーティングシャードクラッシュを修正しました。

- [#20029](https://github.com/emqx/emqx/pull/20029) [#20203](https://github.com/emqx/emqx/pull/20203) MQTT-SN は QoS -1 パブリッシュにゲートウェイ認証とパブリッシュ認可を適用します。クラスターリンクはルート複製操作を検証します。

- [#20124](https://github.com/emqx/emqx/pull/20124) [#20233](https://github.com/emqx/emqx/pull/20233) バンドルされた Erlang/OTP を 27.3.4.2-11 に更新しました。JWT 認証で JWKS を更新する長時間プロセスの HTTP クライアントメモリリークを修正し、Erlang 外部タームデコードの信頼性を向上させました。

- [#19431](https://github.com/emqx/emqx/pull/19431) [#19989](https://github.com/emqx/emqx/pull/19989) [#20149](https://github.com/emqx/emqx/pull/20149) [#20194](https://github.com/emqx/emqx/pull/20194) QUIC スタックを更新し、`gen_rpc` を 3.5.4 にアップグレードしてクラスター RPC のセキュリティを強化しました。

#### データ統合

- [#18976](https://github.com/emqx/emqx/pull/18976) [#19490](https://github.com/emqx/emqx/pull/19490) [#20111](https://github.com/emqx/emqx/pull/20111) GreptimeDB アクションは恒久的に拒否された書き込みの再試行を停止します。バッチ内の一部メッセージのローカル変換に失敗した場合、EMQX は有効なポイントを GreptimeDB に送信し、変換失敗した各メッセージのエラー理由を保持します。コネクターは引用符付き文字列、整数範囲、タグテンプレートを一貫して処理します。数値またはブールタグ列を文字列に変更する必要がある場合は新しいメジャメントに書き込みます。GreptimeDB は既存のタグ列の型変更をサポートしません。

- [#19534](https://github.com/emqx/emqx/pull/19534) [#19107](https://github.com/emqx/emqx/pull/19107) [#20061](https://github.com/emqx/emqx/pull/20061) [#19081](https://github.com/emqx/emqx/pull/19081) HTTP アクションは回復可能な HTTP 応答エラーをアクションバッファに返し、`resume_interval` と `request_ttl` で再試行を制御します。HTTP アクションと GCP Pub/Sub プロデューサーは一時的な接続切断も再試行します。GCP Pub/Sub コンシューマーの接続テストは実行中のソースを切断しなくなりました。

- [#19921](https://github.com/emqx/emqx/pull/19921) コネクターのヘルスチェックはアクションやソースの追加に成功すると保留中の再試行をキャンセルします。これにより回復中に同じチャネルが重複追加されるのを防ぎます。

- [#19369](https://github.com/emqx/emqx/pull/19369) [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQL アクションはヘルスチェックと SQL 準備後にテーブルロックを解放します。接続はアプリケーション名 `emqx` を PostgreSQL に通知します。

- [#19994](https://github.com/emqx/emqx/pull/19994) [#20145](https://github.com/emqx/emqx/pull/20145) [#19844](https://github.com/emqx/emqx/pull/19844) `required_acks = none` の Kafka と Confluent プロデューサーで増加するメモリ使用量を修正しました。RocketMQ アクションの再作成は古いプロデューサーオプションを破棄します。MongoDB アクションは接続チェックアウトタイムアウトを引き起こす冗長なヘルスチェックを回避します。

#### プラグイン、ダッシュボード、運用

- [#18957](https://github.com/emqx/emqx/pull/18957) [#19364](https://github.com/emqx/emqx/pull/19364) [#19406](https://github.com/emqx/emqx/pull/19406) [#20115](https://github.com/emqx/emqx/pull/20115) プラグインアップロードは不完全なインストールから回復可能で、拒否または失敗したアップロード時にインストール済みパッケージを保持します。プラグインが EMQX で既に提供されているアプリケーションをバンドルする場合、EMQX がロードしたコピーを使用します。インストールエラーは競合するプラグインバージョンを特定し、対処方法を説明します。

- [#19368](https://github.com/emqx/emqx/pull/19368) [#19372](https://github.com/emqx/emqx/pull/19372) プラグインのクラスター同期は要求されたバージョンを維持します。ノードローカルの `plugins.states` 設定はプラグインアプリケーション起動時にローカルのままです。

- [#18886](https://github.com/emqx/emqx/pull/18886) [#19617](https://github.com/emqx/emqx/pull/19617) バックアップ同期は間隔とタイムアウトを検証し、HTTP 同期成功後の誤った TLS 証明書パスエラーを回避します。バックアップエクスポートはデータディレクトリ名で始まるだけの設定値に関する警告を出しません。

- [#19003](https://github.com/emqx/emqx/pull/19003) [#18877](https://github.com/emqx/emqx/pull/18877) 部分的な API キー更新は省略されたフィールドを保持します。ロールベースアクセス制御で拒否されたリクエストの監査記録は認証済み ID とパスパラメータを含みます。

- [#20088](https://github.com/emqx/emqx/pull/20088) [#19056](https://github.com/emqx/emqx/pull/19056) [#20135](https://github.com/emqx/emqx/pull/20135) [#20189](https://github.com/emqx/emqx/pull/20189) ダッシュボードユーザーはユーザーメニューから自身のパスワードを変更可能です。OIDC 設定更新はマスク済み JWKS ファイルを保持します。管理者は SAML サービスプロバイダーメタデータをダウンロード可能で、LDAP シングルサインオンは空パスワードを認証失敗として扱います。

- [#20165](https://github.com/emqx/emqx/pull/20165) ダッシュボードと REST API の認証および CORS 応答の HTTP/2 レスポンスヘッダーを修正しました。

- [#19773](https://github.com/emqx/emqx/pull/19773) [#19802](https://github.com/emqx/emqx/pull/19802) [#19564](https://github.com/emqx/emqx/pull/19564) [#19896](https://github.com/emqx/emqx/pull/19896) 大きな TCP、TLS、WebSocket 入力のデバッグログは短いプレフィックスを表示します。GCP Pub/Sub のログとトレースはリクエストボディをマスクし、`payload_encode = hidden` 設定のログハンドラーはログフォーマッターのクラッシュなしにペイロードをマスク可能です。ライセンス情報は非 ASCII 名を正しく表示します。

## 5.10.5

*リリース日: 2026-09-17*

EMQX 5.10.5 へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### プラグイン

- [#17449](https://github.com/emqx/emqx/pull/17449) EMQX Backup Sync プラグインを追加しました。これは Data Backup API を通じてプライマリクラスターからセカンダリクラスターへ選択された設定およびサポートされるテーブルデータを定期的に同期します。プラグインはセカンダリクラスターのみにインストール・実行され、プライマリクラスターへの HTTPS 接続に TLS オプションの設定をサポートします。ダッシュボードユーザーや API キーは同期されません。

- [#17887](https://github.com/emqx/emqx/pull/17887) EMQX REST API を通じた同期 MQTT リクエスト/レスポンスフロー用に `emqx_sync_request` プラグインを追加しました。リクエストカウンターと現在の保留状態のノードローカル CLI 診断も提供します。

#### パフォーマンス

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証・認可リソース用のバッファーワーカープールの生成を停止しました。これらのリソースは常に `simple_sync_query` を通じてクエリされ、バッファーワーカーをバイパスするため、以前生成されたワーカーはアイドル状態で未使用でした。

- [#18138](https://github.com/emqx/emqx/pull/18138) [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプション HTTP API の深いページクエリを改善しました。各ターゲットノードでメモリ内にサブスクリプション行を蓄積し、ページネーションバッチごとに 1 RPC を回避します。

#### アクセス制御

- [#17864](https://github.com/emqx/emqx/pull/17864) ダッシュボードユーザーおよび API キーのスコープリストで特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他のスコープが混在するものを拒否します。4 つの特権スコープは管理者相当の効果を持つため、制限付きスコープリストと組み合わせても意味のある制限になりません。アカウントが管理者相当の権限を持つべきか否かに応じて、特権のみまたは非特権のみのスコープリストを使用してください。混在スコープの既存レコードは次回更新まで機能しますが、更新時には分割が必要です。

#### データ統合

- [#17948](https://github.com/emqx/emqx/pull/17948) DynamoDB コネクターに AWS IAM ロール認証を追加しました。アクセスキー ID とシークレットアクセスキーが省略された場合、EMQX は ECS タスクロールまたは EC2 インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#17472](https://github.com/emqx/emqx/pull/17472) IoTDB REST API コネクターのヘルスチェックのオーバーヘッドを削減しました。各チェックで全データベースをリストする代わりに制限付きバージョンクエリを使用します。

- [#18917](https://github.com/emqx/emqx/pull/18917) Kafka、Confluent、Azure Event Hubs コネクターに IPv6 サポートを追加しました。

  - `bootstrap_hosts` は `[::1]:9092` や `[fd00::5]:9092,host2:9093` のような括弧付き IPv6 アドレスを受け入れます。
  - コネクターは IPv6 アドレスのみを解決するホスト名や IPv6 アドレスを広告するブローカーに接続可能です。
  - 新しい `socket_opts.ip_family` オプションで IP アドレスファミリーを選択可能です。デフォルトの `auto` は IPv4 を優先し、次に IPv6 を試行します。`ipv6` は IPv6 のみ、`ipv4` は IPv4 のみ接続します。

  Kafka クライアントライブラリのアップグレードは、SASL 再認証中に保留中の同期プロデュース要求がタイムアウトする問題も修正します。

#### デプロイメント

- [#17593](https://github.com/emqx/emqx/pull/17593) `emqx ctl relup upgrade` に `--force` フラグを追加しました。デフォルトでは `data/patches/` に `*.beam` ホットパッチファイルがある場合、アップグレードを拒否します。`--force` を指定するとパッチを保持して強制的に進行します。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、および互換ディストリビューション向けに Enterprise Linux 10 (EL10) パッケージを追加しました。

- [#18118](https://github.com/emqx/emqx/pull/18118) macOS 26 (Tahoe) パッケージのリリースを開始しました。

### バグ修正

#### コア MQTT 機能

- [#17729](https://github.com/emqx/emqx/pull/17729) WS/WSS リスナーのオプション更新時に発生する一時的な「address already in use」エラーを修正しました。TLS 証明書のローテーションなどでポートを再バインドする際、OS が古いソケットを解放していない場合に発生します。EMQX は再バインドを短時間リトライします。

- [#17522](https://github.com/emqx/emqx/pull/17522) グローバルセッションレジストリの古いエントリを削除するスロットル付きバックグラウンドスイープを追加しました。セッション所有者がクリーンに登録解除しなかった場合に残存する可能性があるエントリを対象とします。スイープはノードごとに毎秒最大 500 行を走査し、10 分に 1 回以下に制限してオーバーヘッドを抑制します。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5 の User Property 解析コストを二次から線形に削減しました。以前は多くの User Property を含む CONNECT、PUBLISH、SUBSCRIBE パケットが接続プロセスのスケジューラ時間を超線形に増加させていました。解析はエントリ数に線形にスケールし、ワイヤー順序を保持します。

- [#18356](https://github.com/emqx/emqx/pull/18356) MQTT 接続はノード起動完了まで拒否されます。これにより認証、認可、プラグインのセキュリティフックが有効になる前にリスナーがトラフィックを処理しません。`GET /status` は起動中に HTTP 503 を返し、ロードバランサーがノードを迂回可能にします。

- [#18538](https://github.com/emqx/emqx/pull/18538) マルチテナンシークライアントリストが異なるネームスペースで再接続した永続セッションを追従しない問題を修正しました。以前はクライアントが `clean_start=false` で既存セッションを再開しネームスペースが変わった場合、古いネームスペースにリストされ、新しいネームスペースのリストに含まれませんでした。現在は常に接続時のネームスペースを反映します。

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時に MQTT リスナーをアプリケーション停止前に停止するようにしました。以前はアプリケーションが停止している間もリスナーがクライアントトラフィックを受け入れ処理し、ルールエンジンなどで `hook_callback_exception` エラーが多発していました。リスナーを先に停止することでアプリケーション停止中のトラフィック処理を防ぎます。ノードはシャットダウン開始時点で `GET /status` にて非稼働を報告し、ロードバランサーが新規接続を停止します。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECT パケット前に受信した不正パケットは接続を閉じ、接続プロセスのクラッシュを防止します。

#### セキュリティ強化

- [#18205](https://github.com/emqx/emqx/pull/18205) インポート時のデータバックアップアーカイブ検証を強化し、バックアップファイルの内容が意図したテーブルにのみ復元されるようにしました。

- [#17451](https://github.com/emqx/emqx/pull/17451) [#17553](https://github.com/emqx/emqx/pull/17553) バックアップファイルのダウンロードをダッシュボード管理者のみに制限しました。API キー呼び出しはダッシュボードアカウントや API キー情報を含まないアーカイブのダウンロードは可能です。

- [#17531](https://github.com/emqx/emqx/pull/17531) JSON 処理中のまれなメモリ安全性問題を修正するため `jiffy` を 1.1.4 にアップグレードしました。

- [#17652](https://github.com/emqx/emqx/pull/17652) Prometheus 設定 API がプッシュゲートウェイヘッダーに格納された `Authorization` ヘッダー値を返す問題を修正しました。API はこれらの値をマスクして返します。

- [#17857](https://github.com/emqx/emqx/pull/17857) 認証・認可バックエンドのクエリトレース、JWT 署名鍵、HTTP コネクターのリクエストヘッダー、Prometheus 設定 API 応答、認証作成応答などの機密データのマスキングを改善しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期のデバッグログに成功した設定変更の結果を含めなくなりました。結果には HTTP 認証ヘッダーテンプレートなどの秘密情報が含まれており、ログマスキングでカバーされませんでした。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用 REST エンドポイントは秘密情報を平文で返しません。

  - `GET /listeners` と `GET /listeners/{id}` はリスナーの `ssl_options.password` を `******` と表示します。
  - `GET /exhooks` と `GET /exhooks/{name}` は gRPC クライアントの `ssl.password` を `******` と表示します。
  - `POST /license` の監査ログはリクエストボディを `******` と記録し、ライセンスキーが `GET /audit` に表示されません。

  `******` プレースホルダーを含むボディでリスナーや exhook サーバーを更新しても、保存済みの秘密は変更されません。

  HOCON を 0.46.3 にアップグレードし、配列型設定内の機密値を `******` として安全にレンダリングし、検証エラーログに機密値を出力しなくなりました。

- [#18356](https://github.com/emqx/emqx/pull/18356) ノード起動完了まで MQTT 接続を拒否し、認証・認可・プラグインのセキュリティフックが有効になる前にリスナーがトラフィックを処理しないようにしました。`GET /status` は起動中に HTTP 503 を返し、ロードバランサーがノードを迂回可能にします。

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name` はリクエストボディに存在するフィールドのみを更新します。部分更新で言及されていないフィールドを書き換えてしまう問題を修正しました。呼び出しには管理者権限が必要です。

- [#19030](https://github.com/emqx/emqx/pull/19030) 非管理者のダッシュボードユーザーと API キーは、`GET /api/v5/configs` でグローバル設定を `text/plain` 形式で要求すると 403 を返します。管理者のみがこのドキュメントのエクスポートが可能です。`application/json` の編集済みバリアントはすべての認証ユーザーが利用可能です。

- [#17451](https://github.com/emqx/emqx/pull/17451), [#17553](https://github.com/emqx/emqx/pull/17553), [#19305](https://github.com/emqx/emqx/pull/19305) バックアップファイルのダウンロード (`GET /api/v5/data/files/:filename`) は管理者に制限されました。ビューア API キーはダッシュボードビューアと同様に 403 を返します。ビューアは `GET /api/v5/data/files` でバックアップファイル一覧を取得可能です。

- [#19716](https://github.com/emqx/emqx/pull/19716) バンドルされた CA 信頼ストアを 2026-10-20 時点の Mozilla CA セットに更新しました。

  証明書数は certifi 2.10.0 (142 証明書) から 118 証明書に減少しました。削除されたルートには `emSign ECC Root CA - G3`、`AAA Certificate Services`、`emSign Root CA - C1`、`emSign ECC Root CA - C3`、`SecureSign Root CA12`、`Atos TrustedRoot 2011` などが含まれ、新たに `SECOM TLS RSA Root CA 2024`、`SECOM TLS ECC Root CA 2024`、`Telia RSA TLS Root CA v3`、`Telia EC TLS Root CA v3` などが追加されました。

  Hackney はデフォルトでバンドルされた CA 証明書を使用して HTTPS サーバー証明書を検証します。コネクターが `cacertfile` をサポートする場合は、送信接続の信頼アンカーをカスタム CA ファイルで固定できます。

- [#19802](https://github.com/emqx/emqx/pull/19802) GCP PubSub プロデューサーのリクエストボディがログやトレースで適切にマスクされない問題を修正しました。大きなボディは CPU とメモリ使用量の増加、`long_schedule` と `large_heap` 警告を引き起こしていました。

- [#19883](https://github.com/emqx/emqx/pull/19883) ルールエンジン SQL の `jq` 関数で `env` と `$ENV` は空のオブジェクトを返すようになりました。

- [#20029](https://github.com/emqx/emqx/pull/20029) MQTT-SN の QoS -1 パブリッシュはゲートウェイ認証とパブリッシュ認可を通過するようになりました。

- [#20116](https://github.com/emqx/emqx/pull/20116) Hackney をバンドルされた CA 証明書で標準的な TLS 証明書パス検証を行うように更新しました。

- [#16452](https://github.com/emqx/emqx/pull/16452) [#19989](https://github.com/emqx/emqx/pull/19989) [#20149](https://github.com/emqx/emqx/pull/20149) [#20194](https://github.com/emqx/emqx/pull/20194) `gen_rpc` を 3.5.4 にアップグレードしました。クラスター RPC 接続の認証ハンドシェイクは認証パケットサイズを制限し、チャレンジ交換を厳密にチェックします。専用デコーダーが認証パケットを解析します。パケット形式は変更ありません。

- [#20188](https://github.com/emqx/emqx/pull/20188) ダッシュボード LDAP シングルサインオンおよび `bind` メソッドを使った LDAP 認証で、EMQX は空パスワードを LDAP サーバーにバインドせず不正として拒否します。

- [#20203](https://github.com/emqx/emqx/pull/20203) クラスターリンクはルート複製操作タイプを検証します。

## 5.10.4

*リリース日: 2026-06-01*

EMQX 5.10.4 へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### セキュリティ強化

- [#17039](https://github.com/emqx/emqx/pull/17039) API キーのダッシュボードユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は `administrator` ロールの API キーが HTTP Basic 認証でダッシュボードユーザー管理の `POST/DELETE /users/:username/mfa` および `POST /users/:username/change_pwd` を呼び出せました。これにより、API キーが他のユーザーの MFA をリセット・無効化したりパスワードを変更できていました。

  これらのエンドポイントは API キー経由のアクセスで `401 API_KEY_NOT_ALLOW` を返し、既存の `/users`、`/users/:username`、`/logout`、`/api_key` への API キーアクセス制限と整合します。ダッシュボードユーザーは従来通りダッシュボード UI からベアラートークン（JWT）セッションで自身の MFA とパスワードを管理可能です。

- [#17169](https://github.com/emqx/emqx/pull/17169) API キーによるダッシュボードアカウントおよび API キーのデータバックアップエクスポート・インポートを制限しました。

  API キーで呼び出された `POST /data/export` は `dashboard_users` と `api_keys` の mnesia テーブルセットをアーカイブから静かに除外します。API キーで呼び出された `POST /data/import` はアップロードされたバックアップにこれらのテーブルセットが含まれる場合 `403 FORBIDDEN` を返します。

  ダッシュボードのベアラートークン（ログイン）呼び出しは影響を受けず、ダッシュボードユーザーや API キーを含む完全なデータベースのバックアップと復元が可能です。

  これにより特権昇格のギャップを解消します。既存の `/users` と `/api_key` エンドポイントは API キーによるダッシュボードログイン資格情報と API キーレコードへのアクセスを拒否していますが、API キーホルダーはデータバックアップエンドポイント経由でこれらの制限を回避可能でした。

- [#17188](https://github.com/emqx/emqx/pull/17188) 認証されていない `GET /status?format=json` レスポンスから EMQX リリースバージョン (`rel_vsn`) を削除し、ブローカーのバージョン情報が非認証呼び出し者に漏れないようにしました。バージョン情報は認証済みノード情報 API で取得可能です。

- [#17200](https://github.com/emqx/emqx/pull/17200) アップロードされた tarball のパス・トラバーサルに対するプラグインインストールエンドポイントを強化しました。インストールパスはエントリに `..` セグメントを含むかプラグインインストールディレクトリ外に解決される tarball の抽出を拒否します。

  これは防御層の強化です。エンドポイントはダッシュボードログイン/API キー認証と `emqx ctl plugins allow <name-vsn>` の許可リストエントリの両方で制限されており、認証されていないまたは権限のない呼び出しはこのコードパスに到達できません。新たなチェックは両方のゲートが意図的に開かれた場合でもインストールディレクトリを保護します。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびそれをラップするダッシュボードアップロード）による成功したプラグインインストールは、アップロードを許可したクラスター全体の `emqx ctl plugins allow <name-vsn>` エントリを即座に取り消します。同じ許可が別の（潜在的に異なる） tarball で再利用されるのを防ぎます。5 分の TTL は継続しますが、この変更により一般的なパスでのウィンドウが早期に閉じられます。

- [#17253](https://github.com/emqx/emqx/pull/17253) 公式ダウンロードサイトでプラグインパッケージに `.sha256` チェックサムサイドカーを公開し、ユーザーがダウンロードしたプラグインアーカイブの整合性を検証可能にしました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式 EMQX Docker イメージのイメージスキャナー検出結果を解消しました。

  - ランタイムイメージビルド時に Debian セキュリティアップグレードを適用し、最新のパッチ済み `libssl3t64` を取得します。
  - 未使用の `libgnutls30t64` パッケージを削除しました。EMQX は Erlang/OTP を通じて OpenSSL で TLS を扱い、GnuTLS はリンクしません。`curl` の推移的依存として存在していました。
  - Debian の `curl` パッケージを <https://github.com/stunnel/static-curl> の静的リンク済みバイナリ（OpenSSL、HTTP/2、HTTP/3 対応、RTMP・GnuTLS 非対応）に置き換えました。これにより `librtmp1` 経由で `libgnutls30t64` が再導入されるのを防ぎます。`curl` を呼ぶコンテナヘルスチェックは変更なく動作します。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2 の SSL Common Name / Subject をクライアント識別に取り込む前にサニタイズしました。

  `proxy_protocol = true` のリスナーは、PROXY-Protocol SSL TLV バイトに ASCII 制御文字が含まれる接続を拒否します（これは MQTT 取り込みの clientid/username/password で既に拒否されているバイトクラスと同じです）。これにより攻撃者制御のバイトが `${cert_common_name}` や `${cert_subject}` テンプレートを通じて HTTP 認証・認可・ルールエンジンのヘッダー値に密輸されるのを防ぎます。

  追加の防御層として、HTTP 認証・認可クライアントはレンダリングされたヘッダー名または値に CR、LF、NUL バイトが含まれる場合、リクエスト送信を拒否します。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTT の clientid / username / password に適用されるバイトクラスチェックを `ClientInfo` と HTTP リクエストテンプレートに供給される他のフィールドに拡張しました。

  - `peersni`（TLS Server Name Indication。PROXY-Protocol v2 の `authority` TLV からも受け入れ）は接続取り込み境界で検証されます。制御文字があると接続は拒否され警告がログに出ます。
  - `mqtt.client_attrs_init` Variform 式で生成されるクライアント属性値は制御文字を含む場合破棄され（警告付き）、`${client_attrs.tns}` のようなテンプレートが注入バイトを下流に運ぶのを防ぎます。
  - HTTP アクション・ブリッジコネクタのヘッダー描画は、レンダリングされた名前または値に NUL、CR、LF が含まれるヘッダーを破棄します。

#### ゲートウェイ

- [#16655](https://github.com/emqx/emqx/pull/16655) JT/T 808 ゲートウェイのダウンリンクメッセージでカスタム `msg_sn` をサポートしました。

  ダウンリンク MQTT メッセージペイロードのヘッダーに `msg_sn` フィールドがある場合、ゲートウェイは自動生成のチャネルシーケンス番号の代わりにその値を使用します。これにより外部システムが特定ユースケース向けにメッセージシーケンスを制御可能です。

  また、JT/T 808 ゲートウェイの `string_encoding` がダウンリンクメッセージのシリアライズに適用されていなかった問題を修正しました。`string_encoding: gbk` 設定時はアップリンク解析（GBK→UTF-8）とダウンリンクシリアライズ（UTF-8→GBK）が正しく動作します。

#### データ統合

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafka ソースのポーリング動作を改善しました。レコードがない場合、空バッチを即返すのではなく短時間データ待ちを行い、不要なポーリング遅延を減らし Kafka コンシューマーが新規レコードをより確実に受信できるようにしました。

- [#17098](https://github.com/emqx/emqx/pull/17098) influxdb-client-erl を 1.1.13 から 1.1.18 にアップグレードし、InfluxDB コネクターに `ping_with_auth` オプション（デフォルト false）を追加しました。これにより一部の InfluxDB 互換サービスで認証情報を含むヘルスチェックが可能になります。

#### デプロイメント

- [#16853](https://github.com/emqx/emqx/pull/16853) v5 ライセンスパーサーを v6 ライセンスキーに対して前方互換対応しました。

### バグ修正

#### コア MQTT 機能

- [#17097](https://github.com/emqx/emqx/pull/17097) リテイナーサブシステムの実際のランタイムスイッチとして `retainer.enable` を復元しました。これにより、`mqtt.retain_available` に頼らず、MQTT リテインドメッセージプロトコルサポートを有効にしたままリテインドメッセージストレージを無効化可能です。

- [#16671](https://github.com/emqx/emqx/pull/16671) セッションテイクオーバーや破棄シナリオで `disconnected_at` が `connected_at` より遅くなるタイムスタンプ順序問題を修正しました。

  以前は `disconnected_at` が遅すぎて新しいセッションの `connected_at` より後に記録され、`disconnected_at > connected_at` の競合が発生し、外部でのクライアントプレゼンス状態追跡が困難でした。

  修正ではテイクオーバー開始時または破棄受信時に即座に `disconnected_at` を記録し、新しいセッションの `connected_at` より遅くならないようにしました。これにより外部プレゼンス追跡システムで正しいタイムスタンプ順序が保証されます。

  注：これらのイベントが異なるクラスター ノードから発せられる場合、観測される順序はノード間の時計同期にも依存します。

- [#16732](https://github.com/emqx/emqx/pull/16732) 共有サブスクリプションが存在する場合に `emqx ctl subscriptions list` がクラッシュする問題を修正しました。修正前は一部クライアントのサブスクリプション一覧取得が失敗し出力がありませんでした。修正後は通常のサブスクリプションと共有サブスクリプションの両方で確実に動作します。

- [#17386](https://github.com/emqx/emqx/pull/17386) セッションテイクオーバー後、ダッシュボードと REST API のチャネル情報（`mqueue_len`、`inflight_cnt`）はテイクオーバーリプレイ完了直後に即時更新され、15 秒ごとの統計更新まで待たなくなりました。

#### ルールエンジン

- [#17210](https://github.com/emqx/emqx/pull/17210) ドキュメントに記載されているが実際のイベントデータに存在しなかった `$events/client/connack` ルールイベントに `connected_at` フィールドを追加しました。

#### データ統合

- [#16724](https://github.com/emqx/emqx/pull/16724) RabbitMQ コネクター/アクション/ソースで接続やチャネルプロセスが予期せず終了した場合に、再起動なしで自己回復しなかった問題を修正しました。

- [#16854](https://github.com/emqx/emqx/pull/16854) ブリッジ設定の一括インポートでクラッシュする問題を修正しました。

- [#16935](https://github.com/emqx/emqx/pull/16935) Azure Blob Storage アクションの集約モードで、コンテナ内に多数の BLOB がある場合にヘルスチェックがタイムアウトする問題を修正しました。

- [#16971](https://github.com/emqx/emqx/pull/16971) HTTP および GCP PubSub アクションは、理由が `closing` の一時的な接続エラーを回復可能として扱い、ログノイズを削減しました。

- [#17085](https://github.com/emqx/emqx/pull/17085) MQTT ソースで、`clean_start = false` のコネクターがセッションを持つブローカーに再接続した場合にメッセージがルールアクションをトリガーしなかった問題を修正しました。

- [#17109](https://github.com/emqx/emqx/pull/17109) PostgreSQL コネクターでプリペアドステートメント無効時のクエリ実行を修正しました。以前は同時クエリがインターリーブしエラーを発生させていました。

- [#17112](https://github.com/emqx/emqx/pull/17112) RocketMQ コネクターのアイソレーションを修正しました。誤設定や到達不能なコネクターが同一ノードの他の RocketMQ コネクターを不安定化させなくなりました。以前は到達不能なブローカーが共有クライアントスーパーバイザを最大 60 秒停止させ、兄弟コネクターが `resource_health_check_timed_out` でフラップし、ダッシュボード操作がハングしました。

  TCP/TLS 接続タイムアウトのデフォルトは 60 秒から 10 秒に短縮され、誤設定サーバーが迅速に失敗として検出されるようになりました。

- [#17179](https://github.com/emqx/emqx/pull/17179) 高負荷時に MongoDB プロセスへのタイムアウト呼び出しが回復不能エラーと解釈され再試行されなかった問題を修正しました。該当イベントではメッセージが再試行されます。

- [#17256](https://github.com/emqx/emqx/pull/17256) Redis Sentinel コネクターで Redis データノードと Sentinel ノードの認証設定を分離してサポートしました。

- [#17292](https://github.com/emqx/emqx/pull/17292) Parquet ファイル書き込み時に必須キーが `undefined` または `null` のオブジェクトがあると破損ファイルを生成していた問題を修正しました。

- [#17301](https://github.com/emqx/emqx/pull/17301) Kafka クライアントライブラリを `brod` 4.5.2 → 4.5.4、`wolff` 4.1.7 → 4.1.10 にアップグレードしました。SASL 再認証中の接続競合やリーダー接続の再接続改善を含みます。

- [#17346](https://github.com/emqx/emqx/pull/17346) RocketMQ クライアント依存を `v0.7.2` にアップグレードし、非同期プロデューサー要求のメモリ増加を修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storage コネクターのヘルスチェックがタイムアウトまたは大きな帯域幅コストを発生させる問題を修正しました（#16935 の補完修正）。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafka クライアントライブラリ `brod` を 4.5.4 から 4.5.5 にアップグレードしました。Kafka 2.2.0 でのコンシューマグループ参加失敗を修正しました。

- [#17597](https://github.com/emqx/emqx/pull/17597) MongoDB 8.0+ で認証が必要な場合の接続失敗を修正しました。ドライバーは認証前に `buildInfo` を問い合わせて認証方式を選択していましたが、MongoDB 8.0 は認証済み呼び出し元に制限しています。ドライバーはプローブをスキップし、すべてのサポート対象バージョンが受け入れる SCRAM-SHA-1 を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracle アクションの準備/状態チェックを実行せずに SQL を解析し、サポート対象外のトップレベル DDL/DCL/TCL 文を拒否するよう修正しました。ペイロードプレースホルダーが最後のバインドパラメータの場合の 4000 バイト超テキストペイロード対応も改善しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) サービスアカウントにトピックのサブスクリプション作成権限がない状態で作成された GCP PubSub コンシューマーソースが、権限付与後も `connected` にならなかった問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) Confluent プロデューサーコネクター向けに TLS ピア検証を有効化するオプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSub プロデューサーおよびコンシューマーコネクター向けに TLS ピア検証を有効化するオプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTP コネクター更新時にアクションバッファワーカーがブロックされる問題を修正しました。これによりメッセージが次の再試行間隔までキューに残る問題を解消しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) Kafka と Pulsar コネクターがヘルスチェックタイムアウト時に `disconnected` 状態になる問題を修正しました。`connecting` 状態になり、内部バッファメッセージの破棄を防ぎます。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafka プロデューサーアクションの再試行メトリクスを修正しました。アクションの `retried`、`retried.success`、`retried.failed` カウンターは、ブローカー再接続後に内部バッファが再送したメッセージを反映し、再試行メッセージの最終成功・失敗を判別可能にしました。以前は内部再試行回数に関わらず 0 のままでした。`success` と `failed` カウンターは影響を受けず重複カウントされません。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafka プロデューサーでメモリモードバッファの `max_linger_time` が再び有効になりました（Kafka クライアントライブラリ wolff を 4.1.11 にアップグレード）。バッチ未満のメッセージがバッファされている場合、`max_linger_time` まで待ってからプロデュースリクエストを形成し、高負荷時のリクエスト率を低減します。フルバッチ分のデータがあれば即送信し、パブリッシュパスは遅延しません。デフォルトの `max_linger_time = 0` は従来の即時送信動作を維持します。

  Azure Event Hubs と Confluent プロデューサーコネクターも同じクライアントライブラリを使用するため同様です。

- [#18251](https://github.com/emqx/emqx/pull/18251) スタート時に強制停止されたワーカー後に古い gRPC チャネルが残ると GreptimeDB コネクターが再起動に失敗する問題を修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷書き込み時に接続と切断を繰り返す GreptimeDB コネクターを修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDB が応答しない場合のみ失敗します。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearch アクションの `index` と `id` 値はリクエストパス作成時に URL エンコードされるようになりました。これによりテンプレート値に含まれる `#` や `/` などの文字はリクエストターゲットを変更せず単一パスセグメント内のリテラルテキストとして扱われます。JSON リクエストボディは影響を受けません。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSub プロデューサーおよびコンシューマーコネクターの API 応答で `service_account_json` がマスクされず返されていた問題を修正しました。コネクター作成・取得時に `******` として返されます。

- [#18328](https://github.com/emqx/emqx/pull/18328) Snowflake コネクターが Snowflake エンドポイント接続時に設定された `ssl` オプションを適用するようになりました。以前は `ssl` 設定を無視し、サーバー証明書を検証していませんでした。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server アクションおよびバッチ挿入有効時の MySQL アクションでテンプレート化された `INSERT` 文の検証と安全なレンダリングを改善しました。EMQX は SQL 文を作成時に完全に解析し、不正な SQL を拒否します。レンダリング時には SQL コンテキストに応じたエスケープを適用します。

  SQL 構文は制限され、コメントやサポートされない構文は拒否されます。サポートされる構文には定数、文字列と文字列補間、算術、関数、条件式、条件演算子が含まれます。MySQL は `ON DUPLICATE KEY UPDATE` を、ClickHouse は `FORMAT Values` と `FORMAT JSONCompactEachRow` を、TDengine は `INSERT ... USING ... TAGS` とテーブル識別子補間をサポートします。

  MySQL ブリッジはすべての接続で `ANSI_QUOTES` と `NO_BACKSLASH_ESCAPES` を無効化します。ClickHouse ブリッジは SQL テンプレートからバッチ値区切り文字を推測し、設定された `batch_value_separator` を無視します。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合の SQL テンプレートレンダリングを修正しました。Doris バッチ挿入は Doris 互換の構文とエスケープを使用し、MySQL テンプレートはエスケープされたドル記号を正しく処理します。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengine アクションのエラー報告を修正しました。アクションが見つからない場合、エラーはアクション ID ではなくコネクター ID を示していました。

#### プラグイン

- [#17875](https://github.com/emqx/emqx/pull/17875) クラスターのプラグイン設定に存在せずローカルで実行されていない古い展開済みプラグインディレクトリを無視するようプラグイン管理 HTTP API を修正しました。

  これらの古いパッケージはプラグイン一覧/詳細/設定/スキーマ応答に表示されず、プラグイン操作 API で操作できず、HTTP インストール API で同じパッケージの再インストールをブロックしません。設定済みの事前インストールプラグインは引き続き表示され、ドキュメント化された事前インストールワークフローに従います。

  EMQX は起動時と HTTP API アクセス時に、プラグインパッケージが展開されているが `plugins.states` で有効化・無効化されていない場合にエラーをログに出します。

- [#17710](https://github.com/emqx/emqx/pull/17710) CLI 経由のプラグインインストール時の `failed_to_get_plugin_config_from_cluster` 警告を修正しました。

  `emqx ctl plugins install` コマンドは HTTP API と同様に `fresh_install` モードでプラグインをインストールし、新規インストールプラグインのクラスター設定検索をスキップし、クラスター内のすべてのノードで繰り返される `config_not_found_on_node` 警告を回避します。

  クラスター全体インストール用に `emqx ctl plugins install` に `--cluster` フラグを追加しました。指定すると、プラグインパッケージは単一コマンドで稼働中のすべてのノードに配布・インストールされます。

- [#17934](https://github.com/emqx/emqx/pull/17934) プラグインパッケージインストール時に、コードをロードする前にパッケージのアプリケーション宣言、設定スキーマ、デフォルト設定を検証するよう修正しました。

- [#18334](https://github.com/emqx/emqx/pull/18334) ノード再起動後にプラグインが起動に失敗する問題を修正しました。

  `emqx_plugins` アプリケーションを依存関係に宣言するプラグインはノード起動が 10 秒遅くなり、再起動後に有効だが実行されていない状態になります。EMQX はこの依存宣言を無視し警告をログに出します。バンドルプラグインは宣言しません。起動タイムアウト内にプラグインが起動しない場合、エラーログに起動していない宣言済みアプリケーションを列挙します。

- [#18338](https://github.com/emqx/emqx/pull/18338) プラグインの起動順序を変更し、すべての EMQX アプリケーション起動後にプラグインが起動するようにしました。プラグインは `applications` リストに任意の EMQX アプリケーションを宣言可能です。以前は起動遅延するアプリケーション（例：`emqx_management`）を宣言したプラグインはノード再起動後に起動失敗していました。

- [#18469](https://github.com/emqx/emqx/pull/18469) ホットアップグレード（relup）プラグインはターゲットバージョン文字列の検証とアップグレードパス互換性チェックを行い、不適合または不正なアップグレードパッケージはインストール済みリリースを削除・上書きせずに拒否します。

#### ゲートウェイ

- [#17885](https://github.com/emqx/emqx/pull/17885) LwM2M ゲートウェイが登録/更新 MQTT レポートに `password`、`secret`、`private_key`、`access_token` などの機密 REGISTER クエリフィールドを含める問題を修正しました。

- [#18044](https://github.com/emqx/emqx/pull/18044) LwM2M 登録クエリパラメータを含む構造化 CoAP パケットのデバッグログから機密フィールドをマスクしました。

- [#17395](https://github.com/emqx/emqx/pull/17395) CoAP ゲートウェイのオブザーブ通知は `gateway.coap.notify_type` 設定を尊重し、ACK 待ち中の確認可能なオブザーブ通知をキューイングし、無音破棄しないように修正しました。

- [#17427](https://github.com/emqx/emqx/pull/17427) JT/T 808 ゲートウェイのスキーマ検証を修正しました。`allow_anonymous` が `true` の場合、`registry` と `authentication` の URL が空または省略可能になりました。以前は `not_empty` バリデータが両フィールドに適用され、匿名モードで空文字を送信すると 400 エラーになっていました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイは認証時に受け入れた電話番号を接続識別子として使用し、不一致の登録コード認証試行や異なる電話番号のアップリンクフレームを拒否します。

- [#18825](https://github.com/emqx/emqx/pull/18825) CoAP オブザーブ通知が ACK 欠落後に再送されず、後続通知がペンディングキューでブロックされる問題を修正しました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SN はスリーピングクライアントのスリープ期間満了時に設定された Will メッセージをパブリッシュし、クライアントが正常切断した場合は Will メッセージをパブリッシュしなくなりました。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) クラスター RPC レイヤーが予期しない理由（例：`{no_exists, cluster_rpc_mfa}`）で中断した場合、設定更新コマンド（REST API と CLI）が `function_clause` クラッシュレポートでクラッシュする問題を修正しました。これらの失敗は構造化エラーとして呼び出し元に返されます。

- [#18000](https://github.com/emqx/emqx/pull/18000) コミュニティ（シングルノード）ライセンスを使用するノードが、クラスタリング対応ライセンスを持つピアのクラスターに参加すると発生する起動クラッシュループを修正しました。

  以前はピアのライセンスが参加ノードに複製される前にクラスター参加が確立されると、ノードは `SINGLE_NODE_LICENSE` エラーで起動を拒否し、自動再起動監督下でクラッシュループに陥っていました。現在はクラスタリングライセンスの同期を限定的猶予期間待機します。猶予期間終了時にクラスタリングライセンスがない場合は起動を拒否します。

- [#18013](https://github.com/emqx/emqx/pull/18013) 永続化された `mqtt.max_packet_size` がローカル設定と異なるクラスターに参加中にノードが終了する問題を修正しました。EMQX はリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQX アプリケーション起動時に同期済み設定からリスナーを作成します。

- [#18861](https://github.com/emqx/emqx/pull/18861) `emqx_router_tool:scan_missing_routes/1` と `emqx_router_tool:reconcile_missing_routes/1` に渡されるオプションの検証を追加しました。

  以前は無効な `chunk` や `sleep_ms` 値がスキャンスロットリングを無効化したり低レベルのランタイムエラーを引き起こしていました。ツールは無効な値や未知のオプションキー（例：誤字 `chunks`）を拒否し、問題のあるオプションを特定するエラーを発生させます。

#### オブザーバビリティ

- [#17709](https://github.com/emqx/emqx/pull/17709) JSON ログフォーマッターのクラッシュを修正しました。タプル値を持つログフィールド（例：`authenticator_result` と `authentication_result` の認証トレースイベントの `result` フィールド）で、アクティブなフォーマッター設定に `chars_limit` がない場合に発生していました。これにより接続を受け入れた認証器がログに表示されなかった問題を修正しました。

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheus にパブリッシュクォータ超過パケットメトリクス `emqx_packets_publish_quota_exceeded` を公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) ノードがクラスター参加中にダッシュボードメトリクス API (`GET /api/v5/monitor_current` と `GET /api/v5/monitor`) が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加中ノードがアプリケーションを再起動中はメトリクスのサンプリングに失敗しますが、この失敗を許容し、残りの到達可能ノードの集計を返し警告をログに出します。リクエスト全体の失敗は防止します。

  また、`DELETE /api/v5/monitor` の成功時に毎回ログされていた不要な `clear_monitor_metrics_rpc_errors` 警告を修正しました。

- [#18694](https://github.com/emqx/emqx/pull/18694) SSO 認証ユーザーが作成した監査レコードを含む結果ページで `GET /api/v5/audit` が HTTP 500 を返す問題を修正しました。

#### API

- [#18067](https://github.com/emqx/emqx/pull/18067) 非 ASCII 文字（例：中国語）を含むファイル名のファイルを一覧表示できなかったファイル転送ファイル API (`GET /api/v5/file_transfer/files`) を修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効な Unicode エスケープシーケンスを含む設定を `PUT /configs` で送信すると内部エラーになる問題を修正しました。無効なエスケープを特定する検証エラーを返します。

- [#18816](https://github.com/emqx/emqx/pull/18816) [#18820](https://github.com/emqx/emqx/pull/18820) `PUT /api/v5/telemetry/status` でリクエストボディに `enable` フィールドがない場合に Erlang スタックトレース付きで `500 INTERNAL_ERROR` を返す問題を修正しました。

  エンドポイントは現在 `400 BAD_REQUEST` と検証メッセージを返します。API ドキュメントは `enable` を必須とし、デフォルト値を表示しません。これはエンドポイントがデフォルト値を適用したことがないためです。

#### CLI

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners` 出力のフィールド名の誤字を修正しました。

  リスナーの有効フラグが `enbale` と表示されていました。`enable` に修正されました。出力を解析するスクリプトは修正に合わせて更新してください。

## 5.10.3

*リリース日: 2026-01-28*

EMQX 5.10.3 へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### デプロイメント

- [#16491](https://github.com/emqx/emqx/pull/16491) macOS 15 (Sequoia) 用パッケージのリリースを開始しました。

#### オブザーバビリティ

- [#16135](https://github.com/emqx/emqx/pull/16135) `GET /monitor_current` HTTP API に新しいメトリクス `rules_matched` と `actions_executed` および対応するレートを追加しました。これらはルールのマッチ数とアクション実行率（成功＋失敗）を追跡します。

- [#16324](https://github.com/emqx/emqx/pull/16324) HTTP API 経由でパブリッシュされたメッセージのエンドツーエンドトレースをサポートしました。

#### セキュリティ

- [#16456](https://github.com/emqx/emqx/pull/16456) EMQX は TLS 1.3 のステートレスセッションチケットを使ったセッション再開をサポートします。

  **設定**

  - **ノードレベル**: `node.tls_stateless_tickets_seed`

    TLS 1.3 ステートレスセッションチケット生成に使う秘密鍵シード。

  - **リスナーレベル**: `listeners.ssl.<name>.ssl_options.session_tickets`

    TLS 1.3 セッション再開を有効化。サポート値:

    - `disabled` (デフォルト)
    - `stateless`
    - `stateless_with_cert` (チケットに証明書情報を含む)

  **注意**

  - `node.tls_stateless_tickets_seed` が設定され（空でない）かつリスナーの `session_tickets` が有効な場合のみチケットが生成されます。
  - `session_tickets` が有効でも `node.tls_stateless_tickets_seed` が空の場合、チケットは生成されず、リスナー起動時にエラーログが出ます。

#### ゲートウェイ

- [#16220](https://github.com/emqx/emqx/pull/16220) JT808 ゲートウェイの `jt808.frame.parse_unknown_message` 設定を追加し、未知のメッセージ ID のメッセージをパースして透過的に転送可能にしました。

- [#16596](https://github.com/emqx/emqx/pull/16596) JT/T 808 プロトコル 2019 をサポートしました。

#### データ統合

- [#16511](https://github.com/emqx/emqx/pull/16511) IoTDB テーブルモデルをデータ統合でサポートしました。

### バグ修正

#### コア MQTT 機能

- [#16349](https://github.com/emqx/emqx/pull/16349) リクエストレスポンス情報プロパティ処理時の型不一致による MQTT v5 接続のクラッシュを修正しました。

- [#16514](https://github.com/emqx/emqx/pull/16514) ブローカーがクライアントに通知した `Maximum-Packet-Size` を超えるメッセージを受信した WebSocket 接続のクラッシュを修正しました。

#### ルールエンジン

- [#16489](https://github.com/emqx/emqx/pull/16489) 以下のルール関数が常に `undefined` を返す問題を修正しました: `msgid/0`、`qos/0`、`topic/0`、`topic/1`、`flags/0`、`flag/1`、`clientid/0`、`username/0`、`peerhost/0`、`payload/0`、`payload/1`。

  注: これは EMQX v4 との互換性修正です。これらの関数は EMQX v5 以降では非推奨で、ルール評価コンテキストのフィールドを直接参照することが推奨されます（例: `SELECT clientid ...`）。

#### データ統合

- [#16263](https://github.com/emqx/emqx/pull/16263) Kafka ソースコネクターのヘルスチェックは現在の EMQX ノードに割り当てられたパーティションのみのリーダー接続を検証し、不要なアイドル接続と誤警報を防止します。

- [#16618](https://github.com/emqx/emqx/pull/16618) Kafka リクエストタイムアウトはメタデータリクエストタイムアウトの 2 倍以上（最小 30 秒）に自動設定され、メタデータリクエストが長引く場合の不要な再接続と再試行を削減します。特に小さいメタデータリクエストタイムアウト設定時に有効です。

- [#16336](https://github.com/emqx/emqx/pull/16336) ダッシュボードからのコネクター接続テストや停止時のタイムアウトを引き起こす競合状態を修正しました。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDB コネクターの REST API ドライバー使用時にヘルスチェックで認証情報が検証されなかった問題を修正しました。軽量な no-op クエリを送信し、誤設定を早期検出可能にしました。

- [#16415](https://github.com/emqx/emqx/pull/16415) Apache Pulsar クライアントを 2.1.2 にアップグレードしました。

  Pulsar プロデューサーアクションの `batch_size` が `1` の場合、単一メッセージを単一要素バッチの代わりにエンコードします。これにより Key Share 戦略を使ったコンシューマーの負荷分散が可能になります。

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTT ソースのコネクターが再接続後にトピックを再サブスクライブしなかった問題を修正しました。これによりソースは再接続時に自動的に再サブスクライブします。

- [#16585](https://github.com/emqx/emqx/pull/16585) GreptimeDB TLS 接続失敗を修正しました。

- [#16622](https://github.com/emqx/emqx/pull/16622) 非同期クエリモードのアクションが複数回のヘルスチェック失敗後にコネクターが切断されるとフォールバックアクションが 2 回トリガーされる問題を修正しました。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのルート複製プロトコルのリカバリーシーケンスで、リモート側が再ブートストラップを必要としているにもかかわらず誤ってスキップされていた問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) クラスターリンクのガベージコレクションロジックで、複数の独立したクラスターリンクが設定され、一部が長期間ダウンした場合にライブルートが誤って内部ルーティングテーブルから削除される問題を修正しました。

- [#16543](https://github.com/emqx/emqx/pull/16543) クラスターのオートクリーン処理の堅牢性を改善しました。初期起動時にオートクリーン機能が無効化されていると、設定変更後も有効化されませんでした。

#### セキュリティ

- [#16625](https://github.com/emqx/emqx/pull/16625) SAML SSO バックエンドに署名検証用の `idp_signs_envelopes` と `idp_signs_assertions` オプションを追加しました。これらはデフォルトで `false` で、IdP が SAML 応答に署名する場合に明示的に有効化する必要があります。

#### アクセス制御

- [#16304](https://github.com/emqx/emqx/pull/16304) 5.3.0 より前のバージョンからアップグレード後に Multi-Factor Authentication (MFA) が有効化できなかった問題を修正しました。

- [#16541](https://github.com/emqx/emqx/pull/16541) OIDC 発行者 URL の末尾スラッシュが保存時に自動付加され、OIDC プロバイダーの発行者不一致エラーを引き起こす問題を修正しました。

#### オブザーバビリティ

- [#16672](https://github.com/emqx/emqx/pull/16672) Erlang PID をログデータフィールドとして確実に出力するようにしました。

- [#16699](https://github.com/emqx/emqx/pull/16699) 競合状態で以下のような長く難解なログが出る問題を修正しました。問題のデバッグに役立つ意味のある情報をログに出力します。

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

## 5.10.2

*リリース日: 2025-11-11*

EMQX 5.10.2 へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### データ統合

- [#16183](https://github.com/emqx/emqx/pull/16183) 期限切れメッセージのドロップに関するログ（`buffer_worker_dropped_expired_messages`）を警告レベルで出力し、リソース ID ごとにスロットルするようにしました。これにより特定の外部リソースが受信メッセージレートに追いついていない場合の特定が容易になります。

- [#16206](https://github.com/emqx/emqx/pull/16206) Kafka プロデューサーコネクターに `allow_auto_topic_creation` 設定を追加しました。有効にすると、クライアントがメタデータフェッチリクエストで存在しないトピックを指定した場合に Kafka が自動的にトピックを作成します。

- [#16209](https://github.com/emqx/emqx/pull/16209) GreptimeDB コネクターにカスタムタイムスタンプ列名（`ts_column`）パラメータの指定を追加しました。

#### パフォーマンス

- [#15949](https://github.com/emqx/emqx/pull/15949) リスナー設定の `parse_unit` のデフォルト値を `chunk` から `frame` に変更しました。これによりペイロードサイズがソケットバッファ（デフォルト 4 KB）を超える場合の CPU 使用率が大幅に削減されます。

  **注意**: `parse_unit = frame` の場合、`PUBLISH` パケットが最大許容サイズを超えると、EMQX は `DISCONNECT` パケットを送信せず接続を閉じます。

- [#16165](https://github.com/emqx/emqx/pull/16165) `GET /clients_v2` API のパフォーマンスを最適化しました。クラスターに約 5 万クライアント以上存在する場合、クライアント一覧取得 API 呼び出しが非常に遅くなるかタイムアウトする問題を改善しました。

### バグ修正

#### コア MQTT 機能

- [#15884](https://github.com/emqx/emqx/pull/15884) まれにグローバルルーティングテーブルが長期間クラスターを離脱したノードのルーティング情報を保持し続ける問題を修正しました。

- [#15518](https://github.com/emqx/emqx/pull/15518) 多数の共有サブスクライバーが同時に切断された際に、クラスター内のルーティングテーブルと共有サブスクリプション状態に不整合が蓄積する競合状態を修正しました。

#### アクセス制御

- [#16081](https://github.com/emqx/emqx/pull/16081) 拡張認証とメモリベースセッションを使用するクライアントが `session_stepdown_request_exception` と `calling_self` エラーでクラッシュする問題を修正しました。

    <details> <summary>エラーログ例</summary>

    ```
    2025-09-24T07:13:08.973954+08:00 [error] clientid: someclientid, msg: session_stepdown_request_exception, peername: 127.0.0.1:41782, username: admin, error: exit, reason: calling_self, stacktrace: [{gen_server,call,3,[{file,"gen_server.erl"},{line,1222}]},{emqx_cm,request_stepdown,4,[{file,"emqx_cm.erl"},{line,427}]},{emqx_cm,do_takeover_begin,2,[{file,"emqx_cm.erl"},{line,398}]},{emqx_cm,takeover_session,2,[{file,"emqx_cm.erl"},{line,384}]},{emqx_cm,takeover_session_begin,2,[{file,"emqx_cm.erl"},{line,305}]},{emqx_session_mem,open,4,[{file,"emqx_session_mem.erl"},{line,210}]},{emqx_session,open,3,[{file,"emqx_session.erl"},{line,263}]},{emqx_cm,'-open_session/4-fun-1-',4,[{file,"emqx_cm.erl"},{line,290}]},{emqx_cm_locker,trans,2,[{file,"emqx_cm_locker.erl"},{line,32}]},{emqx_channel,post_process_connect,2,[{file,"emqx_channel.erl"},{line,575}]},{emqx_connection,with_channel,3,[{file,"emqx_connection.erl"},{line,852}]},{emqx_connection,process_msg,2,[{file,"emqx_connection.erl"},{line,470}]},{emqx_connection,process_msgs,2,[{file,"emqx_connection.erl"},{line,462}]},{emqx_connection,handle_recv,3,[{file,"emqx_connection.erl"},{line,406}]},{proc_lib,wake_up,3,[{file,"proc_lib.erl"},{line,340}]}], action: {takeover,'begin'}, ...
    ```

    </details>

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) `jq` 関数のメモリリークを修正しました。`jq` の組み込み関数 `index`（例: `.key | index("name")`）の使用時にメモリリークが発生していました。

#### データ統合

- [#16010](https://github.com/emqx/emqx/pull/16010) ルールの SQL に `metadata` フィールドが含まれない場合に Republish フォールバックアクションが `function_clause` エラーで失敗する問題を修正しました。

- [#16043](https://github.com/emqx/emqx/pull/16043) Kafka データ統合で `not_all_kafka_partitions_connected` イベント発生時のログ詳細を改善しました。

- [#16046](https://github.com/emqx/emqx/pull/16046) 数百のアクションを持つコネクターの設定読み込みや再起動時に発生する可能性のあるメモリ不足（OOM）クラッシュを修正しました。

- [#16138](https://github.com/emqx/emqx/pull/16138) Redis クラスターのフェイルオーバー問題を修正しました。Redis クラスタークライアントは通常クエリ失敗時にクラスタートポロジーを更新しますが、定期 PING 失敗時は更新しませんでした。これによりフェイルオーバー後に古いトポロジーを使い続け、回復できない問題がありました。今回の修正で PING 失敗時もトポロジー更新がトリガーされ、迅速な回復が可能になりました。

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) `jq` 関数のメモリリークを修正しました。`jq` の組み込み関数 `index`（例: `.key | index("name")`）の使用時にメモリリークが発生していました。

#### スマートデータハブ

- [#15706](https://github.com/emqx/emqx/pull/15706) メッセージ変換とスキーマ検証のインデックス問題を修正しました。1 件の削除がトピックインデックスを破損し、無効化済みの項目が有効なまま残る問題がありました。

- [#15708](https://github.com/emqx/emqx/pull/15708) 外部スキーマレジストリがノード再起動後にリロードされなかった問題を修正しました。

- [#15810](https://github.com/emqx/emqx/pull/15810) `bytes_value` メトリクスの処理を修正するために `spb_{en,de}code` 関数を導入しました。従来の `sparkplug_{en,de}code` 関数は Protobuf 仕様に準拠した base64 エンコード/デコードを行っていませんでした。新関数は正しい処理を行い、旧関数は後方互換のため非推奨としました。

#### オブザーバビリティ

- [#15639](https://github.com/emqx/emqx/pull/15639) `packets.subscribe.auth_error` メトリクスのカウントが増加しなかった問題を修正しました。

- [#15785](https://github.com/emqx/emqx/pull/15785) MQTT ユーザー名に非 ASCII 文字が含まれる場合のネットワーク輻輳アラームメッセージのフォーマッタークラッシュを修正しました。

- [#15963](https://github.com/emqx/emqx/pull/15963) リモートシェル (`remsh`) のループ評価中に発生する過剰な監査ログの生成を削減しました。

- [#15967](https://github.com/emqx/emqx/pull/15967) 大量の監査ログをクリーンアップする際の Mnesia トランザクションブロックによる急激なメモリ増加を修正しました。

#### ゲートウェイ

- [#15679](https://github.com/emqx/emqx/pull/15679) ExProto、JT/T 808、GB/T 32960、OCPP ゲートウェイのグローバルチェーン名を修正しました。これらのゲートウェイの組み込み認証データは以前 `unknown:global` にまとめられ、ゲートウェイ間で競合していました。

- [#15699](https://github.com/emqx/emqx/pull/15699) ノード停止・再起動時にゲートウェイ（例：CoAP）の組み込み認証データが誤って削除される問題を修正しました。

- [#15822](https://github.com/emqx/emqx/pull/15822) OCPP 接続が一定数のメッセージ送信後にクラッシュする問題を修正しました。

#### レートリミット

- [#15794](https://github.com/emqx/emqx/pull/15794) リスナー設定更新後に接続レート制限の変更（バーストレートやレート閾値など）が即時適用されるように改善しました。以前は内部リミッター状態の一部が正しくリフレッシュされず、レート制限が設定より厳しく見えることがありました。

#### ExHook

- [#15683](https://github.com/emqx/emqx/pull/15683) gRPC クライアントが TLS ハンドシェイク中にサーバーホスト名を正しく検証できるように ExHook TLS オプションを修正しました。

## 5.9.4

*リリース日: 2026-11-27*

EMQX 5.9.4 へのアップグレード前に破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### プラットフォームサポートとライセンス

- [#16853](https://github.com/emqx/emqx/pull/16853) v5 ライセンスパーサーを v6 ライセンスキーに対して前方互換対応しました。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、および互換ディストリビューション向けに Enterprise Linux 10 (EL10) パッケージを追加しました。

- [#19972](https://github.com/emqx/emqx/pull/19972) Ubuntu 26.04 パッケージを追加しました。

#### オブザーバビリティとパフォーマンス

- [#16746](https://github.com/emqx/emqx/pull/16746) `os_mon` をデフォルトでシステム全体のメモリ統計のみ収集するよう設定し、プロセスごとのメモリスキャンオーバーヘッドを削減しました。

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheus メトリクス収集のオーバーヘッドを、Mria 統計の重複クエリ回避により削減しました。

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafka ソースのポーリング動作を改善し、レコードがない場合に空バッチを即返すのではなく短時間データ待ちを行い、不要なポーリング遅延を減らしました。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5 の User Property 解析コストを二次から線形に削減しました。

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証・認可バックエンドのアイドルプロセスとメモリオーバーヘッドを、未使用のバッファーワーカープールを作成しないことで削減しました。

- [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプション HTTP API の深いページクエリを改善しました。

#### セキュリティ強化

- [#17200](https://github.com/emqx/emqx/pull/17200) プラグインパッケージのファイルがプラグインインストールディレクトリ外に展開されるのを防止しました。`emqx ctl plugins allow <name-vsn>` の許可リストエントリは発行後 5 分で期限切れとなり、SHA-256 ハッシュで固定可能です。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびダッシュボードアップロード）による成功したプラグインインストールは許可エントリを即座にクラスター全体で取り消します。

- [#17039](https://github.com/emqx/emqx/pull/17039) API キーのダッシュボードユーザーアカウント管理エンドポイントへのアクセスを制限しました。

- [#17169](https://github.com/emqx/emqx/pull/17169) API キーによるダッシュボードアカウントおよび API キーのデータバックアップエクスポート・インポートを制限しました。

- [#17188](https://github.com/emqx/emqx/pull/17188) 非認証 `GET /status?format=json` レスポンスから EMQX リリースバージョンを削除しました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式 EMQX Docker イメージのイメージスキャナー検出結果を解消しました。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2 の SSL Common Name / Subject をサニタイズしました。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTT clientid / username / password に適用されるバイトクラスチェックを拡張しました。

- [#17539](https://github.com/emqx/emqx/pull/17539) `esaml` を 1.1.5 にアップグレードし、SAML 応答とメタデータの XML エンティティ展開を無効化しました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイは認証時に受け入れた電話番号を接続識別子として使用します。

- [#17857](https://github.com/emqx/emqx/pull/17857) ログ、トレース、API 応答の機密データマスキングを改善しました。

- [#18205](https://github.com/emqx/emqx/pull/18205) データバックアップアーカイブのインポート検証を強化しました。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSub コネクターの `service_account_json` をマスクするように HTTP API を修正しました。

- [#18328](https://github.com/emqx/emqx/pull/18328) Snowflake コネクターが `ssl` オプションを適用するように修正しました。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用 REST エンドポイントは秘密情報を平文で返しません。

- [#18356](https://github.com/emqx/emqx/pull/18356) ノード起動完了まで MQTT 接続を拒否します。

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name` はリクエストボディに存在するフィールドのみを更新します。

- [#19030](https://github.com/emqx/emqx/pull/19030) 非管理者ダッシュボードユーザーと API キーはグローバル設定のプレーンテキストエクスポートを拒否されます。

- [#17451](https://github.com/emqx/emqx/pull/17451), [#17553](https://github.com/emqx/emqx/pull/17553), [#19305](https://github.com/emqx/emqx/pull/19305) バックアップファイルのダウンロードを管理者に制限しました。

- [#19716](https://github.com/emqx/emqx/pull/19716) バンドルされた CA 信頼ストアを更新しました。

- [#19802](https://github.com/emqx/emqx/pull/19802) GCP PubSub プロデューサーのリクエストボディのマスキングを修正しました。

- [#19844](https://github.com/emqx/emqx/pull/19844) MongoDB アクションの冗長なヘルスチェックを削除しました。

- [#19994](https://github.com/emqx/emqx/pull/19994) Kafka と Confluent プロデューサーアクションのメモリ増加を修正しました。

- [#20061](https://github.com/emqx/emqx/pull/20061) GCP PubSub と HTTP アクションの一部エラーを回復可能にしました。

- [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQL アクションの SQL 解析トランザクションを早期終了し、テーブルロックを解放するように修正しました。

#### ゲートウェイ

- [#16606](https://github.com/emqx/emqx/pull/16606) CoAP ゲートウェイの DTLS 接続モードを修正しました。

- [#17426](https://github.com/emqx/emqx/pull/17426) JT/T 808 ゲートウェイの匿名認証時に `registry` と `authentication` URL が空または省略可能になりました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SN はスリーピングクライアントのスリープ期間満了時に Will メッセージをパブリッシュし、正常切断時はパブリッシュしません。

#### アクセス制御

- [#16541](https://github.com/emqx/emqx/pull/16541) OIDC 発行者 URL の末尾スラッシュを保持するよう修正しました。

- [#16304](https://github.com/emqx/emqx/pull/16304) 5.3.0 より前のバージョンからアップグレード後に MFA が有効化できなかった問題を修正しました。

- [#16690](https://github.com/emqx/emqx/pull/16690) CRL キャッシュの不具合を修正しました。

- [#17012](https://github.com/emqx/emqx/pull/17012) パスワードなしの CONNECT パケットで認証チェーンが継続するよう修正しました。

- [#17645](https://github.com/emqx/emqx/pull/17645) JWKS 取得クライアントの HTTP/1.1 プロトコル準拠を強化しました。

#### Erlang ランタイム

- [#20124](https://github.com/emqx/emqx/pull/20124) [#20233](https://github.com/emqx/emqx/pull/20233) Erlang/OTP を 27.3.4.2-11 にアップグレードしました。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのリカバリーシーケンスの問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) クラスターリンクのガベージコレクションロジックの問題を修正しました。

- [#16543](https://github.com/emqx/emqx/pull/16543) クラスターオートクリーン処理を改善しました。

- [#16729](https://github.com/emqx/emqx/pull/16729) 全ノード同時再起動後のクラスター回復時間を改善しました。

- [#17770](https://github.com/emqx/emqx/pull/17770) 設定更新コマンドのクラッシュを修正しました。

- [#18000](https://github.com/emqx/emqx/pull/18000) シングルノードライセンスノードのクラッシュループを修正しました。

- [#18013](https://github.com/emqx/emqx/pull/18013) クラスター参加時のノード終了問題を修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効な Unicode エスケープシーケンスの設定送信時のエラーを修正しました。

#### オブザーバビリティ

- [#17709](https://github.com/emqx/emqx/pull/17709) JSON ログフォーマッターのクラッシュを修正しました。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクォータ超過パケットメトリクスを公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) クラスター参加中のダッシュボードメトリクス API エラーを修正しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期デバッグログの成功結果を除外しました。

- [#18877](https://github.com/emqx/emqx/pull/18877) ロールベースアクセス制御で拒否されたリクエストの監査記録に認証ユーザーとパスパラメータを含めるようにしました。

#### 管理

- [#18067](https://github.com/emqx/emqx/pull/18067) 非 ASCII 文字を含むファイル名のファイル一覧表示を修正しました。

- [#18820](https://github.com/emqx/emqx/pull/18820) `PUT /api/v5/telemetry/status` の必須フィールド欠落時のエラーを修正しました。

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners` 出力のフィールド名誤字を修正しました。

- [#19617](https://github.com/emqx/emqx/pull/19617) バックアップエクスポート時の誤警告を修正しました。

- [#19896](https://github.com/emqx/emqx/pull/19896) 非 ASCII 顧客名の表示を修正しました。

## 5.8.11

*リリース日: 2026-06-22*

### セキュリティ強化

- [#17188](https://github.com/emqx/emqx/pull/17188) 非認証 `GET /status?format=json` レスポンスから EMQX リリースバージョンを削除しました。

- [#17200](https://github.com/emqx/emqx/pull/17200) [#17202](https://github.com/emqx/emqx/pull/17202) プラグインインストールエンドポイントのパス・トラバーサル対策と許可リスト強化を行いました。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2 の SSL Common Name と Subject の制御文字を除去しました。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTT clientid / username / password に適用されるバイトクラスチェックを拡張しました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイは認証時に受け入れた電話番号を接続識別子として使用します。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式 EMQX Docker イメージのイメージスキャナー検出結果を解消しました。

### バグ修正

#### MQTT

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5 User Property 解析コストを二次から線形に削減しました。

#### ルールエンジン

- [#17210](https://github.com/emqx/emqx/pull/17210) `$events/client/connack` ルールイベントに `connected_at` フィールドを追加しました。

#### データ統合

- [#17085](https://github.com/emqx/emqx/pull/17085) MQTT ソースの `clean_start = false` コネクター再接続時にメッセージがルールアクションをトリガーしなかった問題を修正しました。

- [#17109](https://github.com/emqx/emqx/pull/17109) プリペアドステートメント無効時の PostgreSQL コネクターのクエリ実行を修正しました。

- [#17112](https://github.com/emqx/emqx/pull/17112) RocketMQ コネクターのアイソレーションを修正しました。

- [#17179](https://github.com/emqx/emqx/pull/17179) 高負荷時の MongoDB プロセスのタイムアウト呼び出しを再試行するよう修正しました。

- [#17301](https://github.com/emqx/emqx/pull/17301) Kafka クライアントライブラリをアップグレードしました。

- [#17346](https://github.com/emqx/emqx/pull/17346) RocketMQ クライアント依存をアップグレードしました。

- [#17414](https://github.com/emqx/emqx/pull/17414) Azure Blob Storage コネクターのヘルスチェック問題を修正しました。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafka クライアントライブラリをアップグレードしました。

- [#17597](https://github.com/emqx/emqx/pull/17597) MongoDB 8.0+ の認証接続問題を修正しました。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracle アクションの準備/状態チェックを修正しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) GCP PubSub コンシューマーソースの権限不足問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) Confluent プロデューサーコネクターの TLS ピア検証オプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSub プロデューサー/コンシューマーコネクターの TLS ピア検証オプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTP コネクター更新時のバッファワーカーのブロック問題を修正しました。

- [#17954](https://github.com/emqx/emqx/pull/17954) GreptimeDB 非同期バッチの未フラッシュ問題を修正しました。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafka プロデューサーアクションの再試行メトリクスを修正しました。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafka プロデューサーの `max_linger_time` を再度有効化しました。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearch アクションのリクエストパスを URL エンコードするよう修正しました。

- [#18465](https://github.com/emqx/emqx/pull/18465) SQL テンプレートのレンダリングを修正しました。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengine アクションのエラー報告を修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) GreptimeDB コネクターの接続状態切り替え問題を修正しました。

- [#19107](https://github.com/emqx/emqx/pull/19107) GCP PubSub プロデューサーと HTTP アクションの一部エラーを回復可能にしました。

- [#19369](https://github.com/emqx/emqx/pull/19369) Postgres アクションのヘルスチェックでテーブルロックを早期解放するよう修正しました。

- [#19534](https://github.com/emqx/emqx/pull/19534) HTTP アクションの非同期クエリ内での回復可能な HTTP 応答の即時再試行を停止しました。

- [#19802](https://github.com/emqx/emqx/pull/19802) GCP PubSub プロデューサーのリクエストボディのマスキングを修正しました。

- [#19844](https://github.com/emqx/emqx/pull/19844) MongoDB アクションの冗長なヘルスチェックを削除しました。

- [#19994](https://github.com/emqx/emqx/pull/19994) Kafka と Confluent プロデューサーアクションのメモリ増加を修正しました。

- [#20061](https://github.com/emqx/emqx/pull/20061) GCP PubSub と HTTP アクションの一部エラーを回復可能にしました。

- [#20084](https://github.com/emqx/emqx/pull/20084) PostgreSQL アクションの SQL 解析トランザクションを早期終了し、テーブルロックを解放するように修正しました。

#### ゲートウェイ

- [#16606](https://github.com/emqx/emqx/pull/16606) CoAP ゲートウェイの DTLS 接続モードを修正しました。

- [#17426](https://github.com/emqx/emqx/pull/17426) JT/T 808 ゲートウェイの匿名認証時に `registry` と `authentication` URL が空または省略可能になりました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SN はスリーピングクライアントのスリープ期間満了時に Will メッセージをパブリッシュし、正常切断時はパブリッシュしません。

#### アクセス制御

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name` はリクエストボディに存在するフィールドのみを更新します。

- [#19030](https://github.com/emqx/emqx/pull/19030) 非管理者ダッシュボードユーザーと API キーはグローバル設定のプレーンテキストエクスポートを拒否されます。

- [#19305](https://github.com/emqx/emqx/pull/19305) バックアップファイルのダウンロードを管理者に制限しました。

#### Erlang ランタイム

- [#20123](https://github.com/emqx/emqx/pull/20123) [#20231](https://github.com/emqx/emqx/pull/20231) Erlang/OTP を 26.2.5.14-3 にアップグレードしました。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) 設定更新コマンドのクラッシュを修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効な Unicode エスケープシーケンスの設定送信時のエラーを修正しました。

#### オブザーバビリティ

- [#17709](https://github.com/emqx/emqx/pull/17709) JSON ログフォーマッターのクラッシュを修正しました。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュクォータ超過パケットメトリクスを公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) クラスター参加中のダッシュボードメトリクス API エラーを修正しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期デバッグログの成功結果を除外しました。

- [#18877](https://github.com/emqx/emqx/pull/18877) ロールベースアクセス制御で拒否されたリクエストの監査記録に認証ユーザーとパスパラメータを含めるようにしました。

#### 管理

- [#18067](https://github.com/emqx/emqx/pull/18067) 非 ASCII 文字を含むファイル名のファイル一覧表示を修正しました。

- [#18820](https://github.com/emqx/emqx/pull/18820) `PUT /api/v5/telemetry/status` の必須フィールド欠落時のエラーを修正しました。

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners` 出力のフィールド名誤字を修正しました。

- [#19617](https://github.com/emqx/emqx/pull/19617) バックアップエクスポート時の誤警告を修正しました。

- [#19896](https://github.com/emqx/emqx/pull/19896) 非 ASCII 顧客名の表示を修正しました。

## 5.8.10

*リリース日: 2026-04-16*

### 強化点

#### オブザーバビリティとパフォーマンス

- [#16746](https://github.com/emqx/emqx/pull/16746) `os_mon` をデフォルトでシステム全体のメモリ統計のみ収集するよう設定し、プロセスごとのメモリスキャンオーバーヘッドを削減しました。

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheus メトリクス収集のオーバーヘッドを、Mria 統計の重複クエリ回避により削減しました。

#### データ統合

- [#16961](https://github.com/emqx/emqx/pull/16961) Kafka ソースのポーリング動作を改善し、レコードがない場合に空バッチを即返すのではなく短時間データ待ちを行い、不要なポーリング遅延を減らしました。

#### ライセンス

- [#16853](https://github.com/emqx/emqx/pull/16853) v5 ライセンスパーサーを v6 ライセンスキーに対して前方互換対応しました。

### バグ修正

#### クラスタリング

- [#16729](https://github.com/emqx/emqx/pull/16729) 全ノード同時再起動後のクラスター回復時間を改善しました。Mria 内部テーブルの完全同期待ちを行わなくなりました。

#### データ統合

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTT ソースのコネクター再接続後にトピックが再サブスクライブされなかった問題を修正しました。

- [#16618](https://github.com/emqx/emqx/pull/16618) Kafka リクエストタイムアウトをメタデータリクエストタイムアウトの 2 倍以上（最小 30 秒）に自動設定し、不要な再接続と再試行を削減しました。

- [#16724](https://github.com/emqx/emqx/pull/16724) RabbitMQ コネクター/アクション/ソースの予期せぬ終了後に自己回復しなかった問題を修正しました。

- [#16935](https://github.com/emqx/emqx/pull/16935) Azure Blob Storage アクションの集約モードでコンテナ内に多数の BLOB がある場合のヘルスチェックタイムアウトを修正しました。

- [#16971](https://github.com/emqx/emqx/pull/16971) HTTP と GCP PubSub アクションが理由 `closing` の一時的接続エラーを回復可能として扱うよう修正しました。

#### ゲートウェイ

- [#16606](https://github.com/emqx/emqx/pull/16606) CoAP ゲートウェイの DTLS 接続モードを修正しました。

- [#17030](https://github.com/emqx/emqx/pull/17030) [#17042](https://github.com/emqx/emqx/pull/17042) CoAP クライアントのテイクオーバー処理を修正しました。

#### 運用

- [#16732](https://github.com/emqx/emqx/pull/16732) 共有サブスクリプション存在時に `emqx ctl subscriptions list` がクラッシュする問題を修正しました。

#### セキュリティ

- [#16690](https://github.com/emqx/emqx/pull/16690) CRL キャッシュの不具合を修正しました。

- [#17012](https://github.com/emqx/emqx/pull/17012) パスワードなしの CONNECT パケットで認証チェーンが継続するよう修正しました。

#### オブザーバビリティ

- [#16672](https://github.com/emqx/emqx/pull/16672) Erlang PID をログデータフィールドとして確実に出力するようにしました。

- [#16699](https://github.com/emqx/emqx/pull/16699) 競合状態での長く難解なログを意味のある情報に改善しました。

---

（以降のバージョンも同様の形式で翻訳可能です）
