# EMQX Enterprise Version 6

## 6.3.4

*リリース日: 2026-12-23*

### 概要

EMQX Enterprise 6.3.4 では、高負荷時のリテインドメッセージの配信、耐久セッションの復旧、および再接続が集中した際のリスナーの動作を改善しました。管理者は、再接続を繰り返している接続元の IP アドレスを特定し、再接続の間隔を延ばすことができます。アップグレード前に、ファイルに保存したシークレット、リスナーのマウントポイント、クライアント認証の設定を確認してください。

### アップグレードノート

以下の変更により、既存のデプロイメントの動作が変わる可能性があります。

- **ファイルに保存した認証情報**：ネームスペースの設定を編集またはインポートする前に、シークレットフィールドの `file://` 参照をシークレットの値に置き換えてください。それ以外の設定では、シークレットファイルは UTF-8 テキストを含む通常ファイルで、サイズが `node.secret_file_max_size`（デフォルトは `1MB`）以下である必要があります。EMQX はタブ、改行（LF）、復帰（CR）以外の制御文字を許可しません。シンボリックリンクの参照先にも同じチェックが適用されます ([#20287](https://github.com/emqx/emqx/pull/20287), [#20329](https://github.com/emqx/emqx/pull/20329))。

- **クライアントの識別情報とマウントポイント**：SCRAM または Kerberos を使用するクライアントは、再認証時も含め、MQTT セッションで実際に使用されるユーザー名で認証を受ける必要があります。`peer_cert_as_username` でセッションのユーザー名を設定している場合は、証明書から取得した識別情報を使用してください。リスナーとゲートウェイのマウントポイントテンプレートも確認してください。ユーザー名やクライアント ID に含まれるワイルドカードなど、変数の展開後にマウントポイントに `+` または `#` が含まれていると、接続が拒否されます ([#20395](https://github.com/emqx/emqx/pull/20395), [#20322](https://github.com/emqx/emqx/pull/20322))。

- **マネージド証明書**：TLS 設定のバンドル名を確認してください。名前の先頭には英数字を使用し、名前全体には英数字、アンダースコア、ハイフンのみを使用できます。アップグレードしても、機密ファイルの既存のアクセス権限は変わりません。権限を `0600` に設定するには、各ノードで `emqx eval 'emqx_managed_certs:ensure_private_file_modes().'` を実行してください ([#20406](https://github.com/emqx/emqx/pull/20406), [#20307](https://github.com/emqx/emqx/pull/20307))。

- **ルールと設定**：ダッシュボードと REST API では `rule_engine.ssrf` が読み取り専用になりました。ポリシーを変更するには、設定ファイルを編集して各ノードで `emqx ctl conf reload` を実行するか、`emqx ctl conf load --merge <path>` でクラスター全体を更新してください。ダッシュボードまたは REST API からバックアップをインポートしても、現在のポリシーが維持されます。バックアップからポリシーも復元するには、`emqx ctl data import <File>` を使用してください。再パブリッシュが連鎖するルールも確認してください。ルールの Republish アクションは、最初のアクションを含めて最大 5 階層までネストできます。次のアクションを実行するとこの上限を超える場合や、一連の再パブリッシュ処理で同じルールの Republish アクションがまだ実行中の場合、EMQX は次の Republish アクションをスキップします。実行を終えたアクションと、Sink のフォールバックとして実行される Republish アクションは、ネストの深さに含めません ([#20388](https://github.com/emqx/emqx/pull/20388), [#20345](https://github.com/emqx/emqx/pull/20345))。

- **管理 API クライアント**：アップグレード後は、保存済みのカーソルや読み取り位置を使用せずに、クライアント一覧（`GET /api/v5/clients_v2`）とトレースログ（`GET /api/v5/trace/{name}/log`）のページ単位の取得を最初からやり直してください。アップグレード前の値を再利用すると HTTP 400 が返されます。インフライトメッセージの一覧（`GET /api/v5/clients/{clientid}/inflight_messages`）も、保存した位置が単純な整数でない場合は最初から取得し直してください ([#20225](https://github.com/emqx/emqx/pull/20225), [#20226](https://github.com/emqx/emqx/pull/20226))。

- **クライアント統計と監視**：クライアント統計の更新頻度を調整するために `mqtt.idle_timeout` を変更していた場合は、希望する間隔を `mqtt.stats_emit_interval` に設定してください。デフォルトは 15 秒です。この間隔で、バイトカウンター、送信キューのサイズ、セッションのゲージを更新し、輻輳の有無とセッションバッファの高水位しきい値への到達を確認します。既存の接続のリミッターもこの間隔で更新します。`mqtt.idle_timeout` は、新しい接続で CONNECT を待つ時間を制御するようになりました。パケット数とメッセージ数のカウンターは引き続きパケットごとに更新されます。カスタムダッシュボードから `erlang_vm_ets_limit` を削除してください ([#19792](https://github.com/emqx/emqx/pull/19792), [#20051](https://github.com/emqx/emqx/pull/20051))。

- **プラグイン**：`plugins.install_dir` を変更した場合はノードの再起動が必要です。MQTT Agent でビルダーツールを使用する場合は、明示的に有効にしてください。特殊文字を含むツール ID と、`$cap/mqtt_response/` 配下の `message__request` への応答について、トピック ACL を確認してください。ツール、接続、パイプラインの ID はそれぞれのリスト内で一意にし、各 LLM ステップ内ではツール名が重複しないようにしてください ([#20191](https://github.com/emqx/emqx/pull/20191), [#20151](https://github.com/emqx/emqx/pull/20151), [#20399](https://github.com/emqx/emqx/pull/20399))。

- **データベースアクション**：GreptimeDB では、テンプレートの展開結果が数値を表す文字列であるタグ値を、意図したとおり文字列型で書き込むようになりました。初回の書き込みで互換性のない型のタグ列が作成された場合は、新しいメジャーメントに書き込んでください。既存の行の型は変わりません。Datalayers コネクターでは空のデータベース名を使用できなくなりました ([#19490](https://github.com/emqx/emqx/pull/19490), [#19707](https://github.com/emqx/emqx/pull/19707), [#20058](https://github.com/emqx/emqx/pull/20058))。

- **遅延メッセージの有効期限**：MQTT 5.0 のメッセージ有効期限間隔（Message Expiry Interval）が設定された遅延メッセージでは、EMQX がメッセージを再パブリッシュした時点から有効期限を計算します。設定した遅延時間中に元の有効期限が過ぎても、メッセージが配信されることがあります。ローリングアップグレード中、旧バージョンのノードは再パブリッシュ時に引き続き元のタイムスタンプを使用します ([#19899](https://github.com/emqx/emqx/pull/19899))。

### 強化点

#### 接続、ストレージ、監視

- [#20265](https://github.com/emqx/emqx/pull/20265) [#20286](https://github.com/emqx/emqx/pull/20286) [#20398](https://github.com/emqx/emqx/pull/20398) EMQX は接続を閉じるタイミングを遅らせて再接続の繰り返しを抑制できるようになりました。接続元 IP アドレスごとに接続数を集計し、再接続が集中する原因を調べることもできます。

  **接続の終了を遅らせる**：TCP または TLS リスナーで `tarpit.delay` を設定すると、レート制限の対象となった接続の終了を遅らせることができます。TCP、TLS、WebSocket リスナーで禁止されたクライアントからの接続の終了を遅らせるには、`banned.tarpit.delay` を設定します。どちらもデフォルトでは無効です。

  **接続を監視する**：`emqx ctl listeners monitor <Identifier> <Duration> --out <Path>` を実行すると、ローカルの TCP または TLS リスナーを監視し、接続元 IP アドレスごとに接続数を集計できます。監視はバックグラウンドで実行され、コマンドはすぐに終了します。サンプリング期間が終了すると集計結果を JSON 形式でファイルに書き込みます。途中で監視を停止し、それまでの結果を保存するには、`emqx ctl listeners monitor <Identifier> --abort` を実行してください。

  監視を開始または停止すると、リスナーのアクセプターが再起動し、レート制限により終了を保留していた接続がリセットされます。

- [#19947](https://github.com/emqx/emqx/pull/19947) [#20498](https://github.com/emqx/emqx/pull/20498) TLS リスナーは、複数のハンドシェイクが同時に行われる際に接続確立の処理を分散します。EMQX が OpenSSL 3.5 以降を使用している場合、TLS 1.3 のリスナーとアウトバウンドクライアントはデフォルトで SLH-DSA 証明書を受け入れます。

- [#20005](https://github.com/emqx/emqx/pull/20005) [#20584](https://github.com/emqx/emqx/pull/20584) [#19787](https://github.com/emqx/emqx/pull/19787) `mqtt.min_heap_size` で、新しい TCP および TLS の MQTT 接続プロセスの最小ヒープサイズをグローバルまたはゾーンごとに設定できます。デフォルトは 233 ワードです。翻訳済みの設定と API の説明に使用するキャッシュキーを小さくし、起動時のメモリ使用量をノードあたり約 1.5 MB 削減しました。

- [#19818](https://github.com/emqx/emqx/pull/19818) [#19909](https://github.com/emqx/emqx/pull/19909) [#20501](https://github.com/emqx/emqx/pull/20501) サブスクリプションの負荷が高い場合のリテインドメッセージの配信効率を改善し、パブリッシュ時にリテインドメッセージ数の上限を確認する際の負荷を軽減しました。

  **サブスクライブ時の配信**：ワイルドカードを含まないトピックのサブスクリプションでは、ワイルドカード用のディスパッチャーを経由せず、その配信レート制限も受けずにリテインドメッセージを受信します。ワイルドカードによる検索は接続プロセスの外で実行されます。該当するリテインドメッセージがない場合、配信クォータは消費されません。`retainer.max_dispatcher_queue_length` で各ディスパッチャーのキューの長さを制限できます。キューが満杯になると、新しいサブスクリプションにリテインドメッセージが配信されない場合があり、EMQX は警告をログに記録します。

  **メッセージ数に上限がある場合のパブリッシュ**：リテインドメッセージ数に上限を設定すると、EMQX は約 1 秒ごとに更新される件数を使って上限を確認します。次の更新までに新しいトピックにリテインドメッセージをパブリッシュすると、一時的に上限を超えることがあります。

- [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) [#20102](https://github.com/emqx/emqx/pull/20102) 耐久セッションでトランザクションの追跡に使用するメモリを削減し、QoS 2 のパブリッシュ時に不要なストレージへの書き込みを省くようにしました。Raft ストレージバックエンドはセグメントへの同時書き込み数を制限し、書き込み遅延の急増を抑えます。

- [#20106](https://github.com/emqx/emqx/pull/20106) [#20118](https://github.com/emqx/emqx/pull/20118) [#20320](https://github.com/emqx/emqx/pull/20320) Replicant ノードは、切断されたクライアントの登録をグローバルレジストリから削除するよう、複数のクライアント分をまとめて Core ノードに要求します。これにより、多数のクライアントが一斉に切断した後の再接続までの待ち時間が短くなりました。メトリクスのゲージの更新とヒストグラムの収集にかかる負荷も軽減しました。

#### ルール、データ統合、デプロイ

- [#20010](https://github.com/emqx/emqx/pull/20010) 新しいベータ版プラグイン `emqx_rule_udf` を使用すると、ルール SQL から外部の関数サーバー上のユーザー定義関数を呼び出せます。プログラムは EMQX に保存されます。リファレンス実装のサーバーは WebAssembly 上で Python を実行します。

- [#19743](https://github.com/emqx/emqx/pull/19743) [#20252](https://github.com/emqx/emqx/pull/20252) Kafka プロデューサーコネクターにオプションの `kafka_client_id` を設定できるようになりました。Amazon Kinesis アクションでは `stream_name` にストリーム ARN を指定できます。クロスアカウントの書き込みには、ストリームのリソースポリシーとコネクターの IAM アイデンティティポリシーの両方で許可が必要です。コネクターのヘルスチェックには `ListStreams` が必要です。ARN を指定した場合、アクションのヘルスチェックには `DescribeStreamSummary` が使用されます。

- [#19948](https://github.com/emqx/emqx/pull/19948) `emqx_maptabs` プラグインにマッピングテーブルを管理する REST API を追加しました。アップロードと削除では、稼働中のすべてのノードからの確認を待ちます。確認が取れないノードがあると、API は 503 と該当するノード名を返します。操作を完了するにはリクエストを再送してください。

- [#19931](https://github.com/emqx/emqx/pull/19931) [#19801](https://github.com/emqx/emqx/pull/19801) プラグイン開発者は `emqx_message:mark_persisted/1` でパブリッシュされたメッセージに永続化済みの印を付けられるようになりました。外部サブスクリプションハンドラーではタグ付きプロセスモニターを使用できます。

- [#20580](https://github.com/emqx/emqx/pull/20580) EMQX にダッシュボード 2.3.4 が同梱されました。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04 用のパッケージを追加しました。Debian パッケージの依存関係に `procps`、`adduser`、`awk` を明記しました。

### バグ修正

#### MQTT メッセージの配信、セッション、クラスタリング

- [#20427](https://github.com/emqx/emqx/pull/20427) [#20004](https://github.com/emqx/emqx/pull/20004) 耐久セッションを使用するサブスクライバーの接続中にストレージの世代が追加されても、メッセージを引き続き受信できるようになりました。起動中に作成または再開されたメッセージキューのサブスクリプションは、キューサブシステムの準備が整うまで待機し、SUBSCRIBE を再送しなくてもメッセージを受信できます。

- [#20122](https://github.com/emqx/emqx/pull/20122) [#20229](https://github.com/emqx/emqx/pull/20229) [#20143](https://github.com/emqx/emqx/pull/20143) 永続 MQTT セッションの再開処理中に、そのセッションを引き継ごうとする WebSocket の再接続を拒否するようになりました。キュー内のメッセージは保持され、セッションの再開後にクライアントは再試行できます。`Clean Session = 0` で接続中の MQTT 3.1 または 3.1.1 クライアントが `mqtt.max_packet_size` を超えるパケットを送信した場合、EMQX は接続を閉じ、サブスクリプションと保留中のメッセージを含むセッションを保持します。ノードの再起動直後に接続したクライアントの登録も維持され、後から同じ ID で接続したクライアントがセッションを引き継げます。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20488](https://github.com/emqx/emqx/pull/20488) [#20283](https://github.com/emqx/emqx/pull/20283) クライアントの最大パケットサイズ（Maximum Packet Size）を超えたためにメッセージの配信を取りやめても、後続の QoS 1 または 2 の配信が妨げられなくなりました。EMQX は再送された PUBREC に対し、理由コード `0x00`（成功）の PUBREL パケットを返します。正常な DISCONNECT の後に不正な形式のデータを受信した場合は、Will メッセージをパブリッシュせずに接続を正常に終了します。

- [#20210](https://github.com/emqx/emqx/pull/20210) [#20170](https://github.com/emqx/emqx/pull/20170) [#20444](https://github.com/emqx/emqx/pull/20444) [#20441](https://github.com/emqx/emqx/pull/20441) [#20103](https://github.com/emqx/emqx/pull/20103) EMQX は MQTT パケット全体のサイズ、残りの長さ（Remaining Length）のエンコード、および CONNECT と PUBLISH パケットの MQTT 5.0 プロパティの値の範囲を検証します。CONNECT の Will プロパティも対象です。ペイロードフォーマットインジケーター（Payload Format Indicator）は引き続き変更せずに転送します。`client.connect` フックの実行前に CONNECT を検証し、CONNACK または AUTH がクライアントの最大パケットサイズを超える場合は接続を閉じます。サイズ超過の CONNECT パケットに対しては、実際に適用される上限を一貫して報告するようになりました。TCP および TLS では、CONNECT 後のサイズ超過パケットを `frame_too_large` としてカウントします。

- [#20568](https://github.com/emqx/emqx/pull/20568) MQTT CONNECT が成功してから、設定した更新間隔が経過した時点で接続統計の更新を開始するようになりました。これにより、TCP の多段階認証中に統計が更新される問題が解消されました。アイドル状態の WebSocket クライアントが追加のフレームを送信しなくても、EMQX はそのクライアントの接続統計を更新します。また、認証によってゾーンが変わっても WebSocket クライアントの接続が維持されます。

- [#20545](https://github.com/emqx/emqx/pull/20545) ネットワーク分断の解消後、復旧中に多数のクライアントが切断しても、接続を維持している他のクライアントの再登録が完了するようになりました。

- [#20056](https://github.com/emqx/emqx/pull/20056) [#20147](https://github.com/emqx/emqx/pull/20147) [#19899](https://github.com/emqx/emqx/pull/19899) デフォルトの v3 ルーティングスキーマでは、Core ノードはクラスターから離脱したノード、または 15 分間停止しているReplicant ノードに登録された共有サブスクリプションのメンバーを削除します。Core ノード間のネットワーク分断が解消すると、各ノードはローカルの共有サブスクリプションのメンバー情報を復元します。また、低速サブスクリプションの統計から、遅延メッセージに設定した遅延時間を除外しました。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#20503](https://github.com/emqx/emqx/pull/20503) リテインドメッセージの配信レートとパブリッシュレートを実行時に変更すると、すぐに反映されるようになりました。既存の設定で旧名称の `deliver_rate` を使用している場合も、`delivery_rate` を更新できます。

- [#20085](https://github.com/emqx/emqx/pull/20085) [#20040](https://github.com/emqx/emqx/pull/20040) [#20126](https://github.com/emqx/emqx/pull/20126) [#20080](https://github.com/emqx/emqx/pull/20080) 大きな Sparkplug B の Birth メッセージを処理する際に、メトリクスのエイリアス用に接続ごとに使用するメモリを削減しました。読み取り中に TCP クライアントが切断した場合や、送信処理中に TLS クライアントが切断した場合も正常に終了するようになりました。ノードの Erlang プロセス数が上限の 90% に達すると、リスナーは新しい接続を拒否し、既存の接続とクラスター操作に必要な余力を確保します。

- [#20583](https://github.com/emqx/emqx/pull/20583) Replicant ノードが低速なネットワーク経由でクラスターに再接続する際、クラスター API のバージョンを取得する前にライセンスのリソースチェックが実行されると、ノードが停止することがありました。EMQX はバージョンを再び取得できるまでこのチェックをスキップし、最後にキャッシュしたセッション数と TPS を保持します。

- [#20438](https://github.com/emqx/emqx/pull/20438) [#20403](https://github.com/emqx/emqx/pull/20403) クラスター RPC に `gen_rpc` 4.0.5 を採用しました。受信側の TLS ハンドシェイクはそれぞれ独立して実行されます。通信形式を維持したまま認証チェックを厳格化しました。`rpc.compress_threshold` に負の値を指定すると、EMQX はその設定を拒否します。

- [#20250](https://github.com/emqx/emqx/pull/20250) [#20339](https://github.com/emqx/emqx/pull/20339) [#19931](https://github.com/emqx/emqx/pull/19931) クラスターリンクはレプリケーションの操作タイプとメッセージサイズを検証します。サポートされているメッセージヘッダーとパブリッシャーヘッダーのみを転送し、送信元クラスターのプラグインが設定したカスタムヘッダーは破棄します。

- [#20495](https://github.com/emqx/emqx/pull/20495) [#20223](https://github.com/emqx/emqx/pull/20223) [#20126](https://github.com/emqx/emqx/pull/20126) [#20232](https://github.com/emqx/emqx/pull/20232) [#19967](https://github.com/emqx/emqx/pull/19967) etcd v3 によるノード検出を使用する複数のクラスターが同じ etcd 環境を共有する場合に、`cluster.etcd.prefix` が適用されるようになりました。グローバルガベージコレクションのサービスが停止すると、スイープワーカーも停止します。Erlang/OTP 28.4.1-13 では外部タームの検証を更新し、JWKS の更新などで HTTP リクエストを繰り返すとメモリ使用量が増加する問題を修正しました。QUIC では quicer 0.4.13 と msquic 2.5.12 を使用します。

#### ゲートウェイと認証

- [#20317](https://github.com/emqx/emqx/pull/20317) [#20366](https://github.com/emqx/emqx/pull/20366) [#20259](https://github.com/emqx/emqx/pull/20259) [#20410](https://github.com/emqx/emqx/pull/20410) [#20475](https://github.com/emqx/emqx/pull/20475) DTLS 経由でセッションを再開した CoAP クライアントのサブスクリプションが保持され、クライアント一覧にも引き続き表示されるようになりました。REST API で作成したサブスクリプションに CoAP のマウントポイントが適用され、再び削除できるようになりました。ゲートウェイは接続の移動時に接続元の識別情報を確認し、UDP の再送と新しいリクエストを区別します。接続モードで、接続済みのクライアントを指定した新しい接続リクエストを受け取ると、ゲートウェイはそのリクエストの認証情報を確認します。認証情報が無効な場合は `Login Failed` を返します。

- [#20259](https://github.com/emqx/emqx/pull/20259) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SN では、スリープ中のクライアントが新しいアドレスからセッションを再開した場合も ACL を保持します。また、QoS −1 のパブリッシュにもゲートウェイ認証とパブリッシュの認可を適用します。

- [#19855](https://github.com/emqx/emqx/pull/19855) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20461](https://github.com/emqx/emqx/pull/20461) NATS、GB/T 32960、JT/T 808 では、複数回の読み取りに分割されたフレームを受け付けるようになりました。STOMP はハートビートの直後に続くフレームを処理できます。ゲートウェイの WebSocket リスナーはオプションのサブプロトコルを正しくネゴシエートし、ライセンス上限に達するとゲートウェイクライアントにはプロトコルに応じた応答が返されます。LwM2M のクライアント操作では、登録テーブルを利用できない場合に 404 が返されます。

- [#20180](https://github.com/emqx/emqx/pull/20180) [#20181](https://github.com/emqx/emqx/pull/20181) [#20190](https://github.com/emqx/emqx/pull/20190) [#20499](https://github.com/emqx/emqx/pull/20499) [#20246](https://github.com/emqx/emqx/pull/20246) [#20394](https://github.com/emqx/emqx/pull/20394) ダッシュボードの SCRAM ログインでアカウントのロックアウトが適用され、誤った MFA コードの入力も設定した試行回数の上限にカウントされるようになりました。LDAP パスワード認証とダッシュボードの LDAP SSO は、いずれも空のパスワードを拒否します。形式が不正な SAML アサーションに対しては HTTP 403 を返します。HTTP 認証および認可のバックエンドは、リクエストの送信前にテンプレート展開後の URL パスを検証します。

- [#20380](https://github.com/emqx/emqx/pull/20380) [#20406](https://github.com/emqx/emqx/pull/20406) [#20307](https://github.com/emqx/emqx/pull/20307) [#20379](https://github.com/emqx/emqx/pull/20379) [#20472](https://github.com/emqx/emqx/pull/20472) [#20341](https://github.com/emqx/emqx/pull/20341) ACME は認証局との通信時と発行された証明書の検証時に `node.trusted_certs` を使用します。MQTT コネクターとクラスターリンクは、設定されたマネージド証明書バンドルを使用し、TLS 1.2 のみが有効な場合も動作します。バンドルのアップロード時に PEM の内容を検証し、秘密鍵（アカウントキーを含む）と鍵のパスワードファイルのアクセス権限を所有者のみに制限します。TLS クライアントで `server_name_indication = disable` を指定すると SNI が正しく無効になります。HTTP データ統合とクラスター検出で使用するホスト名および証明書の検証ライブラリも更新しました。

#### ルールとデータ統合

- [#19925](https://github.com/emqx/emqx/pull/19925) 遅延再パブリッシュアクションでは、キューに受け入れられたメッセージを成功としてカウントし、パブリッシュがブロックされた場合やキューが満杯の場合は失敗としてカウントします。受け入れられたメッセージは受信カウンターに加算され、TPS アラームに影響する場合があります。

- [#20083](https://github.com/emqx/emqx/pull/20083) [#19934](https://github.com/emqx/emqx/pull/19934) [#20003](https://github.com/emqx/emqx/pull/20003) [#19894](https://github.com/emqx/emqx/pull/19894) データ統合のワーカーは再試行時にバッチの部分的な処理結果を扱えるようになり、遅れて届いた応答に関するログの出力頻度を制限します。シャットダウン時には、`emqx_bridge` アプリケーションがアクションとソースのチャネルの削除を待ち、`emqx_connector` アプリケーションが自身のコネクターを停止して削除します。ヘルスチェックが成功すると、不要になったチャネルの再試行はキャンセルされます。

- [#19870](https://github.com/emqx/emqx/pull/19870) [#20037](https://github.com/emqx/emqx/pull/20037) [#20096](https://github.com/emqx/emqx/pull/20096) プリペアドステートメントが無効な場合に、PostgreSQL アクションは接続が途切れても書き込みを再試行するようになりました。Redis アクションは一時的な接続エラーやクラスターエラーが発生した場合に再試行します。Kafka および Pulsar のプロデューサーアクションが非同期クエリモードで失敗した際に、設定済みのフォールバックアクションを呼び出せないことがある問題を修正しました。

- [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) [#20048](https://github.com/emqx/emqx/pull/20048) GreptimeDB で引用符付きの文字列、タグ値、整数リテラルの接尾辞を一貫して処理するようになりました。一時的な書き込みエラーが発生した場合や書き込み結果が不明な場合に再試行するため、データベースの障害時には重複して書き込まれることがあります。

- [#20509](https://github.com/emqx/emqx/pull/20509) TDengine コネクターはワーカーの終了時に HTTP 接続プールを閉じるようになりました。以前はワーカーの再起動や置き換えを繰り返すと、プロセスとメモリのリークが発生していました。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) [#19823](https://github.com/emqx/emqx/pull/19823) Datalayers Arrow Flight コネクターはクライアントの終了後に保留中のリクエストを回収します。また、クライアントの異常終了後にアクションを削除できなくなる問題を修正しました。InfluxDB、GreptimeDB、Datalayers のアクションの `write_syntax` など、必須フィールドが不足している場合は、設定エラーに該当するフィールド名が表示されます。

- [#20449](https://github.com/emqx/emqx/pull/20449) [#20561](https://github.com/emqx/emqx/pull/20561) [#20462](https://github.com/emqx/emqx/pull/20462) [#20060](https://github.com/emqx/emqx/pull/20060) GCP Pub/Sub プロデューサーアクションは、スロットリングや一時的なサーバーエラーが発生した場合、エラー応答の本文が空でもリクエストを再試行します。Pub/Sub ソースのテスト後に残るサブスクリプションは、使用されない状態が 1 日続くと期限切れになります。HTTP アクションと Pub/Sub プロデューサーは、一時的な `einval` エラーが発生した場合に再試行します。

- [#20512](https://github.com/emqx/emqx/pull/20512) [#19995](https://github.com/emqx/emqx/pull/19995) GCP Pub/Sub ソースは HTTP 429、500、502、503、504 を受け取ると、CPU 使用率を抑えるためにプルの再試行間隔を延ばします。HTTP 403 を受け取った場合はサブスクリプションを再確認し、権限の取り消しをより早く報告します。RabbitMQ ソースはサーバーがコンシューマーをキャンセルすると再サブスクライブします。

- [#19708](https://github.com/emqx/emqx/pull/19708) [#20448](https://github.com/emqx/emqx/pull/20448) [#20511](https://github.com/emqx/emqx/pull/20511) [#20378](https://github.com/emqx/emqx/pull/20378) [#20426](https://github.com/emqx/emqx/commit/b7745b60a54947cbfb4820342878625f3d79fa12) 静的クライアント ID が割り当てられていないノード上の MQTT アクションは、再試行できないエラーを報告するようになりました。MQTT コネクターは各静的クライアント ID に実際に適用されるパスワードを確認します。すべてのクライアントがデフォルトのパスワードを上書きしている場合、デフォルトのパスワードファイルがなくても起動できます。ダッシュボードの OIDC SSO はシークレットファイルが見つからない場合にエラーを報告し、設定を更新しても OIDC シークレットのファイル参照を保持します。S3 コネクターは非 ASCII 文字を含む無効なホスト名が指定された場合、異常終了せずにエラーを報告します。

#### プラグイン、管理、診断

- [#20520](https://github.com/emqx/emqx/pull/20520) 設定のインポート時に、メッセージ変換とスキーマ検証のトピックフィルターリストが空の場合は、その設定を拒否します。設定のエクスポート時には、静的クラスターのシードノードのリストが空の場合も配列（`[]`）として保持します。

- [#20513](https://github.com/emqx/emqx/pull/20513) [#20551](https://github.com/emqx/emqx/pull/20551) ExHook サーバーが再接続すると、EMQX はそのサーバーが要求しなくなったフックを解放します。再接続を繰り返した場合も、同じフックを共有する他のサーバーは、最後のサーバーがフックを解放するまでコールバックを受け取り続けます。

- [#20144](https://github.com/emqx/emqx/pull/20144) [#20151](https://github.com/emqx/emqx/pull/20151) [#20153](https://github.com/emqx/emqx/pull/20153) [#20157](https://github.com/emqx/emqx/pull/20157) [#20399](https://github.com/emqx/emqx/pull/20399) MQTT Agent はダッシュボード以外で編集されたフィールドを保持し、認証情報をマスクします。ダッシュボードでの操作時に、引用符などの特殊文字を含む識別子も扱えるようになりました。ツールのリクエストトピックでは識別子を個別にエンコードし、応答トピックではツールごとにスコープを指定できます。MQTT Agent プラグインにデモページは同梱されなくなりました。2 つのデモは引き続き独立したサンプルとして利用できます。

- [#19968](https://github.com/emqx/emqx/pull/19968) [#20481](https://github.com/emqx/emqx/pull/20481) Broadcast プラグインは再接続時やインデックスの所有者が変わった場合に、保留中の QoS 1 の配信を復旧し、部分的な確認応答を正しく追跡します。A2A レジストリが無効な場合、レジストリの CLI は失敗を示す終了ステータスを返します。

- [#19700](https://github.com/emqx/emqx/pull/19700) [#20212](https://github.com/emqx/emqx/pull/20212) [#20296](https://github.com/emqx/emqx/pull/20296) プラグインのアップロードが一部のノードでのみ成功した場合、パッケージを受け入れたノードが報告され、管理者はクラスター全体からパッケージを削除できます。プラグイン設定 API は読み取り時に認証情報をマスクします。クライアントが更新時にマスクされた値を送り返した場合、EMQX は該当するフィールドに保存されている認証情報を保持します。ダウンロードした設定には引き続き保存済みの認証情報が含まれます。その他の API 応答とログでは、空のシークレットをマスクしなくなりました。

- [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) [#20423](https://github.com/emqx/emqx/pull/20423) [#20424](https://github.com/emqx/emqx/pull/20424) [#20146](https://github.com/emqx/emqx/pull/20146) ダッシュボードと REST API で `401` を返す場合や CORS が有効な場合の HTTP/2 応答を修正しました。既存のパスでサポートされていないメソッドを使用すると、`Allow` ヘッダー付きの HTTP 405 が返されます。PATCH リクエストでは宣言されたコンテンツタイプを検証します。`GET /api/v5/rules` は単一の値を取るクエリパラメータが複数回指定された場合に最初の値を使用し、無効なクエリパラメータには `400` を返します。HTTP パーサーを更新し、デコード後の HTTP/2 ヘッダーを 32 KB まで、HTTP/1.1 ヘッダーを 100 行までとするなど、受信ヘッダーのサイズに上限を設けました。

- [#19505](https://github.com/emqx/emqx/pull/19505) [#19877](https://github.com/emqx/emqx/pull/19877) [#19895](https://github.com/emqx/emqx/pull/19895) [#20489](https://github.com/emqx/emqx/pull/20489) [#20494](https://github.com/emqx/emqx/pull/20494) ネームスペースに属する Prometheus の呼び出し元には、自身のネームスペースのトピックメトリクスのみが表示されます。ペイロードの上限が `0` の場合、ログトレースにはペイロード全体が表示されます。監査レコードにはエクスポートしたバックアップのファイル名を記録し、アップロードしたファイルの内容は含めず、`password_hash` と `salt` の値をマスクします。

- [#20447](https://github.com/emqx/emqx/pull/20447) [#20326](https://github.com/emqx/emqx/pull/20326) [#19943](https://github.com/emqx/emqx/pull/19943) [#20093](https://github.com/emqx/emqx/pull/20093) [#20284](https://github.com/emqx/emqx/pull/20284) [#20285](https://github.com/emqx/emqx/pull/20285) ゲートウェイのログに生のフレームを記録せず、認証後はゲートウェイのクライアント情報から認証情報を削除するようになりました。接続のクラッシュレポートと耐久ストレージのトランザクションログでは、保留中のメッセージについて記録する情報を制限します。通常の接続拒否、MQTT WebSocket 接続でのテキストフレームの受信、およびエビクションエージェントによるセッションのクリーンアップで、不要なエラーが報告されなくなりました。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) [#19897](https://github.com/emqx/emqx/pull/19897) `emqx start` はノードがすでに実行中かどうかを検出します。`emqx ertspath` は `ERTS_DIR` が設定されていなくてもランタイムディレクトリを表示し、`emqx ctl license info` は非 ASCII 文字を含む名前を正しく表示します。

## 6.3.3

*リリース日: 2026-11-11*

EMQX 6.3.3 へのアップグレード前に、破壊的変更を必ずご確認ください。

### 概要

本リリースはパフォーマンスとリソース使用量の改善に注力しています。42件の強化のうち26件は、各接続、各メッセージ、または各セッションに対して EMQX が使用するCPUやメモリを削減します。その他の強化では、アウトバウンドTLSクライアント向けのノード全体の信頼ストア、耐久ストレージとTLSハンドシェイクの過負荷保護、ピン留めプラグイン、新しいコネクターオプションが追加されています。さらに127件のバグ修正も含まれています。

### アップグレードノート

既存のデプロイメントの動作を変更する可能性のある変更点は以下の通りです。

- `mq.auto_create` と `streams.auto_create` のデフォルトが無効になり、`$queue/...` または `$stream/...` トピックへのサブスクライブがキューやストリームを自動作成しなくなりました ([#18788](https://github.com/emqx/emqx/pull/18788))。
- `authentication_settings.ignore_backend_failures` と `authorization.ignore_backend_failures` のデフォルトが `per_security_profile` に変更され、`legacy` プロファイルではバックエンド障害時に `false` が保存されているとクライアントを拒否します ([#19088](https://github.com/emqx/emqx/pull/19088))。
- MQTT v5 の CONNECT および Will プロパティは最大100組のユーザープロパティペアを受け入れます。新設定 `mqtt.max_connect_user_properties` で制御されます ([#18974](https://github.com/emqx/emqx/pull/18974))。
- ダッシュボードのOIDCおよびSAML SSOログインは、ログインを開始したブラウザで完了する必要があります。SAMLは `dashboard_addr` にHTTPSアドレスが必要で、`skip_login_cookie_check = true` がバックエンドに設定されていない限り必須です ([#18810](https://github.com/emqx/emqx/pull/18810))。
- 起動時に、EMQXは既存のネームスペース付きダッシュボードビューアのストアドスコープリストから `gateways`、`publish`、`audit`、`mfa_management` を削除します。既存のAPIキーは変更されません ([#19125](https://github.com/emqx/emqx/pull/19125))。
- MQTTおよびゲートウェイのWebSocketリスナーは、完全なメッセージに対して `websocket.max_frame_size` を適用します。MQTTリスナーではデフォルトの `infinity` が `mqtt.max_packet_size` の2倍に制限され、ゲートウェイリスナーはデフォルトで2 MiBです ([#18882](https://github.com/emqx/emqx/pull/18882), [#19518](https://github.com/emqx/emqx/pull/19518))。
- HTTPおよびWebSocketパーサーが厳格になり、HTTPクライアントはデフォルトでレスポンスヘッダーとフレームサイズの制限を適用します。レガシーまたは非準拠のHTTP/WebSocketサービスと通信する統合はアップグレード後に検証してください。REST APIは100を超えるクエリパラメータを拒否します ([#19694](https://github.com/emqx/emqx/pull/19694))。
- MQTTコネクターとクラスターリンクは、設定された `retry_interval` を秒単位で解釈し、1000倍しなくなりました。これによりQoS 1およびQoS 2の再送間隔が設定通りになります ([#19885](https://github.com/emqx/emqx/pull/19885))。
- RabbitMQコネクターは `heartbeat` を1000倍しなくなり、既存の値がそのまま意味を持ちます ([#19910](https://github.com/emqx/emqx/pull/19910))。
- `verify_peer` を設定し `cacertfile` が空のアウトバウンドTLSクライアントは `node.trusted_certs` を使用し、組み込みHTTPクライアントは独自のCAバンドルを持ちません ([#19756](https://github.com/emqx/emqx/pull/19756))。
- Datalayers Arrow Flight ドライバーはサーバー証明書を検証し、`verify_none` を拒否します ([#19815](https://github.com/emqx/emqx/pull/19815))。
- TLSリスナーは、大量のハンドシェイクが開始待ちの間、新規接続を拒否します ([#19940](https://github.com/emqx/emqx/pull/19940))。
- QUICリスナーの `ssl_options.hibernate_after` 設定は非推奨で無効になり、QUIC接続は `mqtt.hibernate_after` に従います ([#19407](https://github.com/emqx/emqx/pull/19407))。
- `socket` TCPバックエンドはパケット間で受信バッファを解放します。新設定 `tcp_options.buffer_retention_strategy` のデフォルトは `packet` です ([#19785](https://github.com/emqx/emqx/pull/19785))。
- `recv_cnt` と `send_cnt` はTCPパケット数からMQTTパケット数に変更されました ([#19790](https://github.com/emqx/emqx/pull/19790))。
- `GET /clients` は耐久セッションの `seqno_q1_*` および `seqno_q2_*` フィールドを返さなくなりました ([#19651](https://github.com/emqx/emqx/pull/19651))。
- 監査ログはグローバル管理者とグローバルビューアのみが読み取れます ([#18883](https://github.com/emqx/emqx/pull/18883))。
- `topic_match` は、`#`で終わるフィルターが `#/a` のような無効なトピックにマッチした場合に `true` を返します ([#19710](https://github.com/emqx/emqx/pull/19710))。
- クライアント情報テーブルを直接読むプラグインは、`conninfo` 下に `sock`、`clientid`、`username` を見なくなりました ([#19419](https://github.com/emqx/emqx/pull/19419), [#19761](https://github.com/emqx/emqx/pull/19761))。
- メモリ内セッションヘッダーの `deliver_begin_at` を読むプラグインやフックは、マイクロ秒単位の `deliver_begin_at_us` を使う必要があります ([#19774](https://github.com/emqx/emqx/pull/19774))。

### 強化点

#### セキュリティ

- [#19756](https://github.com/emqx/emqx/pull/19756) `node.trusted_certs` 設定を追加しました。アウトバウンドTLSクライアントがCAを指定しない場合に信頼するCA証明書を選択します。デフォルトの `system_default` はOSのCAバンドルを使用します。別のPEMファイルを使う場合は `file:///絶対パス` を設定してください。

  `verify = verify_peer` で `cacertfile` が空のTLSクライアントはこれらのCA証明書でサーバーを検証します。以前は接続に失敗していました。

  組み込みHTTPクライアント（AI Completion、ClickHouse、OpenTSDB、TDengine、Tablestore、HTTP認証・認可、S3などで使用）は独自のCAバンドルを持たず、`node.trusted_certs` を使います。

  `cacertfile = system_default` を設定すると `node.trusted_certs` のCA証明書を信頼します。`node.trusted_certs` にCAバンドルがない場合はErlang/OTPがOSから読み込むCAを使います。リスナーはこの値を受け付けません。

  Dockerイメージはビルド時にcurl.seから最新のMozilla CAバンドルをインストールします。

  アウトバウンド接続の信頼アンカーを固定したい場合は `cacertfile` を明示的に設定してください。

- [#19088](https://github.com/emqx/emqx/pull/19088) `authentication_settings.ignore_backend_failures` と `authorization.ignore_backend_failures` 設定が `legacy` と `hardened` の両方のセキュリティプロファイルで適用されるようになりました。以前は `hardened` のみ有効でした。

  設定は以下の3値を受け入れます。

  - `per_security_profile`（新デフォルト）：セキュリティプロファイルに従います。`legacy` はバックエンド障害を無視し、`hardened` はクライアントを拒否します。
  - `true`：バックエンド障害を無視し、次の認証器や認可ソースに進みます。
  - `false`：バックエンド障害時にクライアントを拒否します。

  アップグレードノート：`legacy` プロファイルで保存されている `false` はバックエンド障害時にクライアントを拒否します。以前の `legacy` 動作を維持するには、アップグレード後に値を `per_security_profile` に設定してください。

- [#19096](https://github.com/emqx/emqx/pull/19096) `mqtt.max_connect_packet_size` 設定を追加しました。CONNECTパケットのサイズを `mqtt.max_packet_size` に加えて制限します。CONNECTパケットが大きすぎるクライアントの接続を切断し、リスナーのシャットダウンカウンター `connect_packet_too_large` にカウントします。デフォルトは `1MB` で、`mqtt.max_packet_size` と同じなので既存設定は影響を受けません。`mqtt.max_packet_size` を1MB以上に設定して大きなCONNECTパケットを許可する場合は、こちらも適切に引き上げてください。

#### パフォーマンスとリソース使用量

- [#19642](https://github.com/emqx/emqx/pull/19642) `gen_tcp` TCPバックエンドのリスナーオプション `tcp_options.low_watermark` を追加しました。

  Erlangのソケットバッファが `high_watermark` を超えるとソケットはビジー状態になり、バッファが `low_watermark` を下回るまでビジー状態が続きます。従来は `low_watermark` が常に4KBで、`high_watermark` 1MBでビジーになるとほぼ全データ送信までビジー状態が続いていました。

  設定しない場合は `high_watermark` の4分の1（ただし4KB未満にはならない）がデフォルトです。`socket` TCPバックエンドはこのオプションを無視します。`low_watermark` が `high_watermark` より大きい場合は `high_watermark` に制限されます。

- [#19240](https://github.com/emqx/emqx/pull/19240) MQTT PUBLISHメッセージ受信時の一時メモリ割り当てを削減しました。パケット検証は変更ありません。

- [#19256](https://github.com/emqx/emqx/pull/19256) TLS接続ごとのメモリ使用量を削減しました。共有ソケットオプション用のETSテーブルを廃止し、アイドル状態のTLS 1.3接続は暗号状態を解放します。

- [#19277](https://github.com/emqx/emqx/pull/19277) MQTT接続ごとのメモリ使用量を削減しました。同一ゾーン内の接続はパケットパーサー、シリアライザー、ゾーン設定を共有し、10,000のアイドルTCP接続で約170バイト節約します。

- [#19278](https://github.com/emqx/emqx/pull/19278) MQTT接続と外部サブスクリプションのメモリ使用量を削減しました。

- [#19419](https://github.com/emqx/emqx/pull/19419) クライアント情報テーブルの接続ごとのメモリ使用量を削減しました。`conninfo.sock` にソケット情報を保存しなくなり、TCP接続で16バイト、`socket` バックエンドで32バイト、TLS接続で約128バイト節約します。

  保存されるコピーのみの変更で、フックコールバックは依然として接続の `conninfo` を受け取り、`sock` を含みます。REST APIのレスポンスも変更ありません。`emqx_cm:get_chan_info/1,2` などで直接テーブルを読むプラグインは `conninfo` 下に `sock` を見なくなりました。接続プロセス内で `emqx_channel:info(conninfo, Channel)` を使って読み取ってください。

- [#19420](https://github.com/emqx/emqx/pull/19420) TLSハンドシェイクごとのファイルサーバー呼び出しを2回から1回に削減しました。TLS接続のバースト時に `file_server_2` プロセスのメッセージバックログを解消します。

- [#19514](https://github.com/emqx/emqx/pull/19514) PUBLISHパケット処理のCPUコストを削減しました。

  - トピックスプリットとトピック検証の処理を軽減。
  - Sparkplug Bのエイリアスマッピングフックはトピックを先にチェックし、Sparkplug B名前空間外では処理しません。
  - A2Aレジストリ、スキーマ検証、メッセージ変換、レガシートピックメトリクスは初回使用時のみメッセージフックを追加し、それまではコストを追加しません。
  - クライアントにレート制限が設定されていない場合、パブリッシュ時にリミッター設定をチェックしません。

  60,000クライアントがそれぞれ1秒あたり1KBのQoS 0メッセージをパブリッシュするテストで、`gen_tcp` と `socket` バックエンド両方でブローカーのCPU使用率が低下しました。

- [#19554](https://github.com/emqx/emqx/pull/19554) 大きすぎるソケットバッファのメモリ保持を削減しました。Erlang分散と `gen_rpc` のソケットバッファサイズを1088 KiBに増加し、Erlangの再利用可能バッファ制限を超えました。

- [#19556](https://github.com/emqx/emqx/pull/19556) クラスター表への書き込みは、呼び出しプロセスのメッセージキューが100件以上の場合にのみヘルパープロセスで実行されます。以前は10件でした。高頻度のサブスクライブ時にSUBSCRIBE遅延を改善します。

- [#19627](https://github.com/emqx/emqx/pull/19627) `gen_tcp` バックエンドのTCPリスナー上の接続は、送信パケットごとにソケットドライバを待たなくなりました。これによりメッセージあたりのCPU使用率が低下します。QoS 0の1対1パブリッシュ/サブスクライブベンチマークで約12%削減しました。

- [#19651](https://github.com/emqx/emqx/pull/19651) 接続ごとの統計を接続プロセス所有のアトミック配列に保持します。テーブルの行は配列への参照を保持し、パケット・メッセージカウンターはインプレースで増加します。`GET /clients` などはリアルタイムにカウンターを報告します。`SUBACK` や統計タイマーごとの行書き換えを削減し、接続プロセスのヒープにカウンターを置きません。

  耐久セッションの7つの `seqno_q1_*` と `seqno_q2_*` フィールドはレスポンスから削除されます。`n_streams` は残ります。

- [#19710](https://github.com/emqx/emqx/pull/19710) トピックマッチングで以下の場所でトピックをレベルに分割しなくなりました。

  - 共有サブスクリプションのトピックマッチング
  - ルールエンジンSQLおよびバリフォーム式の `topic_match` 関数
  - クラスターリンクのルート更新

  有効なトピックでは結果は変わりません。`topic_match` 関数は実行時データを取り、`#` レベルが最後でないトピックは無効なトピックです。これらは `#` で終わるフィルターにマッチするようになりました。例：`topic_match('#/a', '#')` は `true` を返します。

  デフォルトの `acl.conf` は `dashboard` ユーザー名を正規表現ではなく等価比較でチェックします。

- [#19718](https://github.com/emqx/emqx/pull/19718) アイドルMQTT接続はキープアライブチェックで毎回ハイバネーションから復帰しなくなりました。クライアントがキープアライブ期限を過ぎた時に一度だけ復帰します。クライアント検出時間は変わりません。多くのアイドルクライアントでブローカーのCPU使用率が低下します。

- [#19719](https://github.com/emqx/emqx/pull/19719) メモリ内セッションのメモリ使用量とガベージコレクション時のセッションデータコピー量を削減しました。

- [#19732](https://github.com/emqx/emqx/pull/19732) クラスターリンクが有効でないノードでのメッセージパブリッシュはクラスタリンクを呼び出さなくなりました。

- [#19733](https://github.com/emqx/emqx/pull/19733) 配信レート制限がないリスナーでは、メッセージごとにリスナーのレートリミッター設定を読みません。

  ランタイムでリスナーに配信レート制限が追加された場合、既存のクライアントセッションに統計間隔内（デフォルト15秒）に適用されます。新規セッションは最初のメッセージから制限されます。

- [#19739](https://github.com/emqx/emqx/pull/19739) クラスター内にサブスクライブしているクライアントがなく、ルールエンジンが `$SYS` メッセージを無視する場合（デフォルト）、`$SYS/brokers/<node>/clients/<clientid>/connected` と `.../disconnected` メッセージを構築・パブリッシュしなくなりました。これにより接続ごとのCPU使用率が約4%削減されます。

  トピックにサブスクライブしているサブスクライバーはイベントを受信します。`rule_engine.ignore_sys_message = false` の場合は従来通りパブリッシュされます。`subscribed` と `unsubscribed` クライアントイベントも同様です（デフォルトはオフ）。

- [#19740](https://github.com/emqx/emqx/pull/19740) シングルノード展開でのクライアント接続ごとのCPUコストを約7%削減しました。EMQXがCONNECTごとに取るセッションロックは、クラスターが単一ノードの場合はローカルノードへの内部リモートコールを送信しません。

- [#19761](https://github.com/emqx/emqx/pull/19761) クライアント情報テーブルの接続ごとのメモリ使用量を、クライアントIDとユーザー名の長さ分削減しました。

  `conninfo` 下の `clientid` と `username` は、`clientinfo` と同じ値の場合保存しなくなりました。CONNECTパケットの値が最終的な値と異なる場合は `conninfo` に残ります。

  保存されるコピーのみの変更で、フックコールバックは依然として両方のフィールドを含む接続情報を受け取り、REST APIのレスポンスも変更ありません。

- [#19774](https://github.com/emqx/emqx/pull/19774) メモリ内セッションを介したQoS 1およびQoS 2メッセージ配信時のメモリ割り当てとCPUオーバーヘッドを削減しました。

  ローリングアップグレード中のインフライトメッセージREST APIページネーションには2つの制限があります。

  - 古いノードは、6.3.3ノードから古いノードに切り替わる連続したRESTリクエストのページネーションカーソルをHTTP 400で拒否します。
  - 6.3.3ノードから古いノードへのセッション引き継ぎ後、同じマイクロ秒の配信タイムスタンプを持つインフライトメッセージが複数ページにまたがる場合、スキップされることがあります。

  MQTTメッセージ配信は影響を受けません。

- [#19785](https://github.com/emqx/emqx/pull/19785) `socket` バックエンドを使うTCP接続のメモリ保持を削減しました。新設定 `tcp_options.buffer_retention_strategy` のデフォルトは `packet` で、次のMQTTパケットを待つ間に受信バッファを解放します。以前の動作を維持したい場合は `always` に設定してください。

  パケット長が既知の読み取りは16 MiBに制限されます。より大きなパケットは複数回に分けて読み取られます。

- [#19790](https://github.com/emqx/emqx/pull/19790) クライアント統計からソケットの受信・送信操作数のカウントを削除しました。

  クライアントごとの `recv_cnt` と `send_cnt` はMQTTパケット数を示すようになり、`recv_pkt` と `send_pkt` と同じ値になります。以前はTCPパケット数でした。REST APIの `/clients`、`emqx ctl clients stats` のCSVエクスポート、耐久セッションの保存情報に適用されます。互換性のためフィールドは残ります。

- [#19800](https://github.com/emqx/emqx/pull/19800) MQTTメッセージをサブスクライバーに配信する際のCPUオーバーヘッドとメモリ割り当てを削減しました。

- [#19810](https://github.com/emqx/emqx/pull/19810) 受信MQTTメッセージ処理時のCPUオーバーヘッドと一時メモリ割り当てを削減しました。

- [#19811](https://github.com/emqx/emqx/pull/19811) ファイル（ACL）認可ソースおよびその他のルールベース認可ソースでの認可チェックのCPUコストを削減しました。チェックはトピックを最大1回だけレベルに分割します。`$SYS/#` のように固定レベルで始まるトピックフィルターは、トピックが異なるレベルで始まる場合に分割されません。

#### MQTTリスナー

- [#19407](https://github.com/emqx/emqx/pull/19407) QUIC接続のハイバネーションタイムアウトは、TCPやSSL接続と同様にリスナーのゾーンの `mqtt.hibernate_after` を使用します。コントロールストリームとデータストリームの両方がこの値を使います。

  QUICリスナーの `listeners.quic.<name>.ssl_options.hibernate_after` 設定は非推奨で効果がありません。変更は受け付けますが無視されます。変更前はQUICリスナー設定が使われており、`mqtt.hibernate_after` の変更はQUIC接続に影響しませんでした。

  両設定のデフォルトは `5s` です。どちらも変更されていない場合、QUIC接続のハイバネーション動作は変わりません。

#### クラスタリング

- [#19242](https://github.com/emqx/emqx/pull/19242) クラスターノード間で送信されるデータ（転送MQTTメッセージを含む）を圧縮するための `rpc.compress_level` と `rpc.compress_threshold` 設定を追加しました。

  `rpc.compress_level` はzlibレベルで、`1`（高速）から `9`（最小出力）まで設定可能です。デフォルトは `0`（圧縮無効）で、アップグレード時の動作は変わりません。`rpc.compress_threshold` は圧縮する最小パケットサイズで、デフォルトは1KBです。

  圧縮は送信ノードと受信ノードの両方でCPUを使用してトラフィックを削減します。ノード間の帯域幅が制限されている場合や課金対象の場合に有効です。レベル1は最小のCPUコストでほとんどのサイズ削減を実現します。0.5～1 KBのJSONペイロードで、レベル1はトラフィックを約60%削減し、送信ノードのCPU使用率を約10%、受信ノードを約5%増加させました。すでに圧縮または暗号化されたペイロードはサイズが小さくならないため、CPUコストだけが増えます。

#### 耐久ストレージ、メッセージキュー、ストリーム

- [#19217](https://github.com/emqx/emqx/pull/19217) メッセージキューとメッセージストリームの通常メッセージ保持期間の上限49.71日を撤廃しました。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのリプレイ性能を改善しました。コンシューマがイテレータを開始または再作成する際、保持期間より古いレコードをスキップします。保存済みのアックは保持されます。

- [#19624](https://github.com/emqx/emqx/pull/19624) 耐久ストレージの書き込みパスに過負荷保護を追加しました。楽観的トランザクションマネージャが設定されたメッセージキュー制限に達すると、EMQXは回復可能な `overloaded` エラーでキューイングされたトランザクションを中止します。呼び出し元は再試行可能です。操作数の最大値を超えるトランザクションも拒否されます。

#### データ統合

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - `bootstrap_hosts` に括弧付きIPv6アドレス（例 `[::1]:9092`、`[fd00::5]:9092,host2:9093`）を指定可能です。
  - IPv6のみ解決するホスト名やIPv6アドレスを広告するブローカーに接続可能です。
  - 新オプション `socket_opts.ip_family` でIPアドレスファミリを選択します。デフォルトの `auto` はIPv4を先に試し、次にIPv6を試します。`ipv6` はIPv6のみ、`ipv4` はIPv4のみ接続します。

  Kafkaクライアントライブラリのアップグレードで、SASL再認証中に保留中のリクエストがある場合の同期プロデュースタイムアウトが修正されました。

- [#19204](https://github.com/emqx/emqx/pull/19204) Amazon KinesisコネクターにAWS IAMロール認証を追加しました。

  アクセスキーIDとシークレットアクセスキーが省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#19544](https://github.com/emqx/emqx/pull/19544) S3コネクターおよびファイル転送のS3エクスポーターにオプションの `region` フィールドを追加しました。設定すると、リクエストと署名付きURLの署名にこのリージョンが使用され、エンドポイントホストから推測されるリージョンより優先されます。

  `region` が設定されていない場合、AWS S3インターフェースVPCエンドポイント（PrivateLink）ホストから正しくリージョンを推測します。例えば `bucket.vpce-1a2b3c4d-5e6f.s3.us-west-2.vpce.amazonaws.com`。以前はこのようなエンドポイントへのリクエストは `us-east-1` で署名され、他リージョンのエンドポイントへのリクエストは拒否されていました。

- [#19815](https://github.com/emqx/emqx/pull/19815) Datalayersコネクターの `arrow_flight` ドライバーを `datalayers-adapter-erl` 0.1.6 に更新しました。

  Arrow Flight TLS接続はDatalayersサーバー証明書を検証し、デフォルトで `cacertfile = "system_default"` と `verify = verify_peer` です。`system_default` は `node.trusted_certs` のCAバンドルを使います。PEM CAパスで置き換え可能です。`verify_none`、クライアント証明書設定、`managed_certs` は拒否されます。

  デフォルトの `influxdb_v1` ドライバーは既存のTLS動作を維持します。

#### プラグインと拡張

- [#17917](https://github.com/emqx/emqx/pull/17917) 新プラグイン `emqx_bcast` を追加しました。製品レベルのデバイスメッセージングAPIを提供します：`PubBroadcast`（製品の全オンラインデバイスへのブロードキャスト）、`BatchPub`（オフラインストレージとQoS 1アック追跡付きのデバイスリストへのバッチ配信）、`RegisterMessage`（コンテンツ重複排除とTTL更新を伴うメッセージ事前登録）。

  プラグインは統一エンドポイント `POST /api/v5/plugin_api/emqx_bcast/pub` を公開し、接続済みクライアントチャネルに直接メッセージを配信し、デバイス再接続時に保留中のQoS 1配信を再生し、`GET /api/v5/plugin_api/emqx_bcast/metrics` でPrometheusメトリクスをエクスポートします。

  プラグインの再起動、インデックス所有者の引き継ぎ、コアシャットダウンは、クライアントの再パブリッシュや再サブスクライブを必要とせずに、キューイングされた配信進捗、デバイスごとの公開順序、QoS 1配信台帳を保持します。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しいAPIスコープ `plugin_api` を追加しました。これはプラグイン拡張APIエンドポイント(`/plugin_api/...`)へのアクセスのみを許可します。

  APIキーやダッシュボードユーザーに割り当てると、プラグインが公開するエンドポイントを呼び出せますが、管理者相当の `system` スコープは不要です。`plugin_api` スコープはプラグインのインストール、起動、停止、設定変更を許可しません。これらは `system` スコープに残ります。

  `system` スコープを持つ既存のAPIキーとダッシュボードユーザーはプラグイン拡張APIへのアクセスを維持します。

- [#19126](https://github.com/emqx/emqx/pull/19126) パブリッシュフックにメッセージ永続化成功を報告する機能を追加しました。プラグインが永続化を報告した場合、HTTPパブリッシュAPIはサブスクリプションがなくてもHTTP 200とメッセージIDを返します。

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` 設定を追加しました。これはノードがクラスタープラグイン設定に関係なく実行するプラグインを列挙します。例えばコンテナイメージに組み込まれたプラグインです。

  カンマ区切りの名前-バージョンリスト（例 `EMQX_NODE__PINNED_PLUGINS="my_plugin-1.0.0"`）または配列で設定します。ピン留めプラグインは `<plugins.install_dir>/<name-vsn>` ディレクトリから実行され、既に展開済みである必要があります。常に有効で、`plugins.states` エントリや `plugins allow` 権限、インストールコマンドは不要です。ファイルや設定は他ノードからコピーされません。設定はパッケージのデフォルトで、`etc/plugins/<name>.hocon` があればマージされます。APIやダッシュボードで他プラグインと同様に変更可能です。保存された設定は `data/plugins/<name>/config.hocon` に保存され、それ以降はこのファイルが全設定です。変更はそのプラグインバージョンを実行するノードに適用されます。プラグイン自身のAPIエンドポイントは他プラグインと同様に動作します。ノードは同名の `plugins.states` エントリを無視し、他ノードからのクラスタープラグイン操作はスキップします。ピン留めプラグインディレクトリがなかったり起動に失敗した場合、ノードはエラーをログに記録しアラームを上げつつ稼働を続けます。

  `GET /api/v5/plugins` と `GET /api/v5/plugins/{name}` はプラグインとノードごとに `pinned` フラグを返します。ピン留めプラグインはローカルCLIのみで停止・起動可能で、`emqx ctl plugins stop|start|restart` をピン留めノードで実行します。停止はノードが全プラグインを再起動するまで続きます。ピン留めノードではプラグインのライフサイクル操作（インストール、アンインストール、起動、停止、起動順変更、クラスタ同期）でHTTP 409とコード `PLUGIN_PINNED` を返します。

  ノードは同一クラスタ内で異なるバージョンの同一プラグインを実行可能です。プラグインはこれらのバージョン間で互換性を保つ必要があります（共有DBテーブル、RPC間通信、設定など）。

### バグ修正

#### セキュリティ

- [#16389](https://github.com/emqx/emqx/pull/16389) OAuth2の `client_secret` が認証、認可、ゲートウェイ、HTTPコネクターの設定読み取りAPIで平文で返される問題を修正しました。APIレスポンスではマスクされ、マスクされた値を再送信しても保存済みのシークレットは変更されません。

- [#18810](https://github.com/emqx/emqx/pull/18810) ダッシュボードのシングルサインオンは、ログインを開始したブラウザでのみOIDCまたはSAMLログインを完了します。EMQXはログインに値を割り当て、ブラウザのクッキーに保持し、IDプロバイダーがブラウザを戻す際に照合します。異なるブラウザでのログインは誰もサインインしません。

  運用者向けの注意点：

  - SSOログイン開始前に `dashboard_addr` で設定されたアドレスでダッシュボードを開いてください。IDプロバイダーはそのアドレスにブラウザを戻し、クッキーはそのアドレスに属します。
  - SAMLシングルサインオンは `dashboard_addr` にHTTPSアドレスが必要です。SAML IDプロバイダーはクロスサイトフォームポストでブラウザを戻し、ブラウザはHTTPSでのみクッキーを送信します。
  - ブラウザがクッキーを保持できずSSOログインが失敗する場合、OIDCまたはSAMLバックエンドで `skip_login_cookie_check = true` を設定してください。これはそのバックエンドのブラウザチェックを無効にします。リスクを理解した上で有効にしてください。

- [#18879](https://github.com/emqx/emqx/pull/18879) ロールベースアクセス制御で拒否されたリクエストの監査記録に、認証済みダッシュボードユーザーまたはAPIキーとリクエストのパスパラメータを含めるように修正しました。

  変更前は認証に成功しロールベースアクセス制御で拒否されたリクエストは `source` が空で `http_request.bindings` がなく、`GET /api/v5/audit` で誰が何を対象にリクエストしたか表示できませんでした。未認証リクエストの記録は変更ありません。

- [#18883](https://github.com/emqx/emqx/pull/18883) 監査ログの閲覧をグローバルユーザーに制限しました。監査ログは全ネームスペースの操作を記録するため、`GET /api/v5/audit` はグローバル管理者とグローバルビューアのみが閲覧可能です。ネームスペース所属のダッシュボードユーザーとAPIキーは閲覧できません。

- [#18964](https://github.com/emqx/emqx/pull/18964) SCRAM HTTP認証バックエンドがダッシュボードから送信されたOAuth2設定を拒否する問題を修正しました。OAuth2有効な `SCRAM` + `HTTP Server` 認証器の作成が成功し、アクセストークンはユーザー照会リクエストの `Bearer` 認可ヘッダーとして送信されます。

- [#19036](https://github.com/emqx/emqx/pull/19036) ゲートウェイログの認証情報漏洩を修正しました。DTLSハンドシェイク失敗後など起動中にゲートウェイ接続が切断された際、スーパーバイザのオフェンダーレポートに接続引数全体が含まれ、`clientinfo_override.password` とゲートウェイ認証設定が露出していました。これらはログに記録されなくなりました。

- [#19037](https://github.com/emqx/emqx/pull/19037) ゲートウェイのデバッグログに生のデータグラムを含めなくなりました。`received_data`、`received_udp_proxy_data`、`send_data` はバイトサイズのみをログに記録し、パケットはプロトコルレベルでマスクしてログに残します。

  CoAPゲートウェイは `POST /mqtt/connection` で発行されるセッショントークンと、短縮クエリアライアス（`t`、`p`）で送信される認証情報を、解析済みパケットログと拒否リクエストログの両方でマスクします。

- [#19098](https://github.com/emqx/emqx/pull/19098) `GET /api/v5/schema_registry`、`GET /api/v5/schema_registry/:name`、`GET /api/v5/opentelemetry` の設定レスポンスで認証情報をマスクしました。対応する作成・更新エンドポイントはマスクされた値を受け入れ、保存済みの値を上書きしません。

- [#19125](https://github.com/emqx/emqx/pull/19125) 既存のネームスペース付きダッシュボードユーザーとAPIキーのデフォルトスコープの不整合を修正しました。

  - 明示的なスコープリストを持たないネームスペース管理者はグローバル管理者のスコープを取得していました。これは `"scopes": "unset"` で作成・更新された場合や、更新時にデフォルトスコープリストが変更されずに返された場合に発生しました。現在はネームスペース管理者のデフォルトを取得します。
  - スコープなしで作成されたネームスペースビューアはネームスペース管理者より多くのスコープ（`gateways`、`publish`、`audit`）を持っていました。ネームスペースビューアとネームスペースビューアAPIキーは、ログイン専用スコープを除くネームスペース管理者と同じ管理スコープをデフォルトで持ちます。ネームスペースビューアに `gateways`、`publish`、`audit`、`mfa_management` を付与できなくなりました。
  - 起動時にEMQXは既存のネームスペースビューアのストアドスコープリストから `gateways`、`publish`、`audit`、`mfa_management` を削除します。これによりゲートウェイエンドポイントへの読み取りアクセスを失います。`publish` と `audit` エンドポイントは既にネームスペースユーザーに拒否されていました。既存APIキーのストアドスコープリストは変更されません。

- [#19142](https://github.com/emqx/emqx/pull/19142) ゲートウェイのルックアップCLIコマンドが認証情報と `clientinfo_override.password` を露出する問題を修正しました。機密性の高いゲートウェイ設定値はルックアップ出力からマスクされます。

- [#19175](https://github.com/emqx/emqx/pull/19175) RPCの安全でない認証フォールバックを削除しました。

  クラスターノードは常にチャレンジレスポンスハンドシェイクでバックプレーン（RPC）接続を認証します。以前のフォールバックはハンドシェイク失敗時にピアにErlangクッキーを送信していました。

  `rpc.insecure_fallback` 設定キーは無効になりました。これは5.3.0より古いEMQXリリースとのクラスタリング用でした。設定ファイルに残っていても無視されます。

#### MQTTプロトコルとリスナー

- [#18882](https://github.com/emqx/emqx/pull/18882) MQTTおよびゲートウェイリスナーのWebSocketメッセージサイズ制限をプロトコル制限に合わせました。

  - MQTT WebSocketリスナーでは、`websocket.max_frame_size = infinity`（デフォルト）はゾーンの `mqtt.max_packet_size` の2倍を意味します。クライアントが1つのWebSocketメッセージで複数のMQTTパケットを送信する場合は明示的な値を設定してください。
  - ゲートウェイWebSocketリスナーでは `websocket.max_frame_size` が有効になり、デフォルトは2097152（2 MiB）です。`infinity` はこのデフォルトを選択します。
  - `websocket.max_frame_size` は最大268435455まで設定可能です。

  制限はフラグメント結合後、圧縮解除後のWebSocketメッセージに適用されます。制限を超えるメッセージを送信したクライアントはWebSocketステータスコード1009で切断されます。

- [#19174](https://github.com/emqx/emqx/pull/19174) `parse_unit = frame`（デフォルト）の場合、TCPおよびSSLリスナーはトランスポート層で `mqtt.max_connect_packet_size` を適用します。制限を超える最初のパケットは固定ヘッダーで拒否され、ボディはバッファリングされません。以前はトランスポートが `mqtt.max_packet_size` までバッファリングしてからチェックしていました。クライアント接続後は制限は `mqtt.max_packet_size` に戻ります。両方のデフォルトは `1MB` で、既存設定に影響ありません。`mqtt.max_packet_size` を1MB以上に設定する場合は `mqtt.max_connect_packet_size` も引き上げてください。

- [#19239](https://github.com/emqx/emqx/pull/19239) 解析不能な `Sec-WebSocket-Protocol` ヘッダーに対するWebSocketリスナーの応答を修正しました。該当リクエストはヘッダーなしのリクエストと同様に処理されます（`fail_if_no_subprotocol` 有効時は400応答、無効時はサブプロトコルなしでアップグレード）。以前はリクエストプロセスが終了し、クライアントに空の400応答が返り、ログにクラッシュレポートが記録されていました。

- [#19374](https://github.com/emqx/emqx/pull/19374) MQTT 5のセッション有効期限が0の場合に異常なWebSocket切断で保留中のWillメッセージがパブリッシュされない問題を修正しました。

- [#19511](https://github.com/emqx/emqx/pull/19511) クライアントがDISCONNECT後に同じ接続で送信するMQTTパケットの処理を修正しました。ブローカーはこれらを無視します。修正前はDISCONNECT直後のCONNECTで `session_stepdown_request_exception` エラーがログに記録され、Clean Sessionがfalseのクライアントのセッションが破棄されることがありました。

- [#19518](https://github.com/emqx/emqx/pull/19518) MQTTおよびゲートウェイリスナーのWebSocketメッセージサイズ制限を圧縮メッセージにも適用するよう強化しました。

- [#19522](https://github.com/emqx/emqx/pull/19522) メッセージキューやヒープが大きすぎるため `force_shutdown` ポリシーで切断されたクライアント接続はエラーレベルのスーパーバイザーレポートを出さなくなりました。リスナーシャットダウンカウンターは `mailbox_overflow` または `proc_heap_too_large` でカウントします。EMQXは警告レベルで切断をログに記録し続けます。

- [#19531](https://github.com/emqx/emqx/pull/19531) TLSアラートで確立済み接続が切断された場合、エラーレベルのスーパーバイザーレポートを出さなくなりました。各アラートはアラート種別名のリスナーシャットダウンカウンターを増加させ、通知レベルでログに記録されます。TLSスタックが認識しないアラートコードは `unsupported/unknown_alert` にまとめられます。以前同様のエラーレポートを出していた無効なプロキシプロトコルヘッダーなどのソケットエラーは `sock_error` として通知レベルでログに記録されます。カウンターは `emqx ctl listeners` と `emqx_client_disconnected_reason` Prometheusメトリクスで確認可能です。

- [#19574](https://github.com/emqx/emqx/pull/19574) クライアントIDにMQTTワイルドカードが含まれる `$SYS` クライアントイベントトピックでのパブリッシュフックエラーを修正しました。クライアントID中の `#`、`+`、`%` はこれらのトピック名で `%23`、`%2B`、`%25` にエンコードされます。イベントペイロード中のクライアントIDは変更されません。

- [#19632](https://github.com/emqx/emqx/pull/19632) Ranchライブラリを2.2.0-emqx-4にアップグレードし、WSSリスナーのTLS接続処理を改善しました。

- [#19640](https://github.com/emqx/emqx/pull/19640) WebSocketでメッセージに完全なパケットが含まれ、続くパケットが不完全または無効な場合のMQTTパケット順序を修正し、不正パケット処理時の接続プロセスクラッシュを防止しました。

  ノード退避やリバランス後のセッション有効期限切れ時の不要なエラーログも修正しました。

- [#19649](https://github.com/emqx/emqx/pull/19649) `ssl_options.cacertfile` が空文字列に設定されたTLSリスナーで発生していた `cert_file_not_found` エラーログを修正しました。

- [#19674](https://github.com/emqx/emqx/pull/19674) WSSリスナーで `ssl_options.handshake_timeout` が無効だった問題を修正しました。WSSリスナーは常に15秒のTLSハンドシェイクタイムアウトを使っていましたが、設定値を使うようになりました。

- [#19737](https://github.com/emqx/emqx/pull/19737) 共有サブスクライバーが同じトピックフィルターの他のサブスクライバーの解除や切断後にメッセージ受信を停止する問題を修正しました。

- [#19940](https://github.com/emqx/emqx/pull/19940) TLS接続試行の大規模バーストがTLSリスナーの接続受け入れ停止を引き起こす問題を修正しました。クライアントは接続タイムアウトを報告し、ノードはメモリを増加させ、リスナーは回復せず、クライアントが接続を試み続けるため再起動が必要でした。

  EMQXはバースト中に一部の新規TLS接続を即座に切断します。リスナーは他の接続を受け入れ続け、切断されたクライアントは再試行で成功します。拒否された接続は `too_many_handshakes` 理由でカウントされ、`emqx ctl listeners` と `emqx_client_disconnected_reason` メトリクスで確認可能です。

#### クラスタリング

- [#19136](https://github.com/emqx/emqx/pull/19136) クラスターリンクがピアクラスタへの接続を失った際にインフライトメッセージを破棄する問題を修正しました。接続が失われた、または確立されていないことを示す失敗（接続タイムアウト、DNS解決失敗、トランスポートエラーなど）は回復可能とみなし、リクエストの有効期限までメッセージを再試行します。

- [#19139](https://github.com/emqx/emqx/pull/19139) クラスターリンクのヘルスチェックはリモートブローカーへの接続をエンドツーエンドで検証するようになりました。MQTT `PINGREQ` を送り、`PINGRESP` を待ちます。パケットが破棄されるリンクはプローブ応答がないとすぐに `disconnected` と報告され、バッファ内のメッセージは保持されリソースが再起動されます。リンクのメッセージ転送クライアントはクライアントキープアライブを設定しません。

- [#19556](https://github.com/emqx/emqx/pull/19556) etcdベースのクラスターディスカバリが一時的なetcd障害を耐えられるようになりました。ノードはバックオフ付きでetcdに再接続し、接続復旧後に自身の登録キーを復元します。以前はetcdが到達不能になるとディスカバリが失敗し、etcd復旧後もノードは登録解除されたままでした。

#### データ統合

- [#18945](https://github.com/emqx/emqx/pull/18945) RocketMQアクションがブローカーに存在しないトピックを扱う際の問題を修正しました。

  トピックがネームサーバーにルートを持たず、ブローカーがトピックを自動作成しない場合（例：Alibaba Cloudの名前空間ごとにコンソールでトピックを作成する場合）、すべてのメッセージが `case_clause` エラーで破棄され、メッセージ全体がログに書き込まれていました。修正後：

  - プレースホルダーを含まないトピックを持つアクションは毎回ヘルスチェックで確認され、トピックが存在しない場合はトピック名と名前空間を含むメッセージで `disconnected` を報告し、メッセージはバッファに保持され再試行され、トピック作成後の最初のヘルスチェックで回復します。
  - プレースホルダー付きトピックが存在しないメッセージは読みやすい `topic_not_found` エラーで破棄され、ログにペイロードは含まれません。
  - 名前空間が設定されている場合、自動作成のデフォルトトピック `TBW102` は `<namespace>%TBW102` として要求されていましたが存在しないため名前空間内で自動作成できませんでした。デフォルトトピックはJavaクライアントと同様に素の名前で要求されます。

  また、プロデューサーが動作していない間に2分ごとに上がったコネクターアラームを修正しました。ネームサーバーは120秒後にアイドル接続を切断し、クライアントはすぐに再接続します。

- [#18987](https://github.com/emqx/emqx/pull/18987) 一部のコネクター、アクション、ソースが `resource_opts.health_check_timeout` をヘルスチェックのタイムアウトに使っていなかった問題を修正しました。

  対象統合：

  - Cassandraコネクター
  - DynamoDBコネクター
  - GCP PubSubコンシューマソース
  - IoTDBコネクター（Thriftドライバー）
  - Snowflake集約コネクター
  - SQL Serverコネクター
  - TDengineコネクター
  - MySQLコネクター
  - Dorisコネクター
  - Postgresコネクター

- [#19055](https://github.com/emqx/emqx/pull/19055) 一部のコネクターが初回ヘルスチェックで詳細な接続失敗理由を報告せず、単に「resource down: disconnected」と報告していた問題を修正しました。影響を受けたコネクターはPostgreSQLファミリー、MySQL、Redis、Cassandra、TDengine、SQL Server、IoTDB、Couchbase、DynamoDB、Snowflake集約、Syskeeperです。

- [#19099](https://github.com/emqx/emqx/pull/19099) ルールエンジンのSQL関数を改善し、各ルールが同じネームスペース内のルールが書き込んだデータにのみアクセスできるようにしました。グローバルネームスペースのルールは引き続きグローバルデータ空間を共有します。

- [#19108](https://github.com/emqx/emqx/pull/19108) 負荷が高い場合にGCP PubSubプロデューサーとHTTPアクションがリモートサーバーの切断で `{error,closed}` の回復不能エラーを報告することが稀にありました。これらのエラーは回復可能とみなされます。

- [#19109](https://github.com/emqx/emqx/pull/19109) コネクターとアクション/ソースのヘルスチェック失敗時に返す詳細情報を改善しました。

  対象コネクター/アクション/ソース：

  - ディスクログ
  - GreptimeDB
  - HTTP
  - InfluxDB
  - Kafkaコンシューマ
  - Kafkaプロデューサファミリー
  - OpenTS
  - Pulsarプロデューサ
  - Redis
  - RocketMQ
  - Syskeeper
  - Tablestore

- [#19117](https://github.com/emqx/emqx/pull/19117) MQTTアクションのバッファ内メッセージがリモートブローカーに到達できない場合に失われなくなりました。接続レベルの障害（`ssl_closed`、`econnrefused`、キープアライブやソケットタイムアウト、DNSエラーなど）は再試行可能になり、`request_ttl` が切れるまでバッファに残ります。

- [#19122](https://github.com/emqx/emqx/pull/19122) MQTTコネクターのヘルスチェックはリモートブローカーへの接続をエンドツーエンドで検証するようになりました。MQTT `PINGREQ` を送り、設定された `resource_opts.health_check_timeout` の半分の時間で `PINGRESP` を待ちます。ローカルクライアント状態のみを検査していた従来の動作から改善されました。パケットが破棄されるリモートブローカーはプローブ応答がないとすぐに `disconnected` と報告され、リソースが再作成され、アクションのバッファワーカーはメッセージをキューに保持します。クライアント自身のキープアライブは沈黙を検知しません（従来は1～2倍のキープアライブ、デフォルト160秒）。

  コネクター状態理由はピアによる接続切断をリスナー容量問題として説明しなくなりました。

- [#19186](https://github.com/emqx/emqx/pull/19186) S3サーバーが非成功HTTPステータスでボディなし応答した場合、コネクター/アクションの状態とログにクラッシュログが出る問題を修正しました。

- [#19222](https://github.com/emqx/emqx/pull/19222) Pulsarコネクターのヘルスチェックは内部呼び出しで常に5秒のタイムアウトを使っていました。設定された `resource_opts.health_check_timeout`（デフォルト10秒）を使うように修正しました。

- [#19249](https://github.com/emqx/emqx/pull/19249) 一部のコネクター/アクション/ソースが `resource_opts.health_check_timeout` をヘルスチェックのタイムアウトに使っていなかった問題を修正しました。

  対象統合：

  - MongoDBコネクター
  - Redisコネクター

- [#19261](https://github.com/emqx/emqx/pull/19261) HTTPベースのコネクター（HTTP Server、GCP PubSub、BigQuery、Couchbase、Snowflake）およびHTTP認証・認可の接続でTCPキープアライブを有効にしました。

  これらの接続は30秒のキープアライブで開かれますが、以前は効果がありませんでした。LinuxとmacOSではアイドル接続は30秒後にキープアライブプローブを送り、その後5秒ごとに送り、3回応答がないと切断されます。他のシステムではOSのタイマーでキープアライブが有効になります。

- [#19287](https://github.com/emqx/emqx/pull/19287) GreptimeDBアクションで設定された書き込み構文に合わない値（例：`i` サフィックスのフィールドに浮動小数点値）が原因で失敗する問題を修正しました。無効なメッセージはバッファワーカーをブロックせず失敗としてカウントされ、有効なメッセージは書き込みます。

  整数、符号なし整数、タイムスタンプは書き込み前に対応範囲を検証します。`i` や `u` サフィックスのない整数はInfluxDBラインプロトコルに従い `float64` として書き込みます。

- [#19363](https://github.com/emqx/emqx/pull/19363) 一部のコネクター/アクション/ソースが `resource_opts.health_check_timeout` をヘルスチェックのタイムアウトに使っていなかった問題を修正しました。

  対象統合：

  - Postgresアクションとコネクター

- [#19364](https://github.com/emqx/emqx/pull/19364) Postgresアクションのヘルスチェック中にテーブル存在確認トランザクションが次のヘルスチェックまでアクティブなままロックを保持する問題を修正しました。トランザクションはテーブル存在確認終了時に閉じられます。

- [#19386](https://github.com/emqx/emqx/pull/19386) 一部のコネクター/アクション/ソースが `resource_opts.health_check_timeout` をヘルスチェックのタイムアウトに使っていなかった問題を修正しました。

  対象統合：

  - Couchbaseコネクター

- [#19412](https://github.com/emqx/emqx/pull/19412) Sparkplug Bの `NDATA` と `DDATA` のメトリックエイリアスマッピングがトピックマウントポイント使用時に正しく動作しない問題を修正しました。これらはマウントポイント使用時にも正しく動作します。

- [#19521](https://github.com/emqx/emqx/pull/19521) HTTPアクションがHTTP 502、504応答や一時的なDNS解決失敗（`nxdomain`）でメッセージを破棄する問題を修正しました。これらのエラーは回復可能で、アクションバッファがリトライします。

  同時に、同期・非同期クエリモードで `parameters.max_retries` を無視する問題を修正しました。このパラメータはアクションクエリ内のリトライを制御し、アクションバッファのリトライとは独立しています。通常の接続シャットダウン競合の無料リトライは変更ありません。

- [#19533](https://github.com/emqx/emqx/pull/19533) OAuth2クライアント資格情報を使うHTTPコネクターがHTTP 401応答後に拒否されたキャッシュトークンを送り続ける問題を修正しました。コネクターはトークンを更新し1回だけリトライします。リフレッシュは同時リクエスト間で共有され、HTTPリトライ予算はリセットされません。失敗したトークンリフレッシュはバッファリングされたアクションで回復可能です。HTTP認証・認可も同様です。

- [#19619](https://github.com/emqx/emqx/pull/19619) HTTPアクションは非同期クエリ内で回復可能なHTTP応答を即時リトライしなくなりました。これらのエラーはアクションバッファに返され、リトライは `resume_interval` と `request_ttl` で制御されます。

- [#19647](https://github.com/emqx/emqx/pull/19647) S3アクションのDirect Uploadモードが設定のカスタムHTTPヘッダーを無視する問題を修正しました。

- [#19650](https://github.com/emqx/emqx/pull/19650) 一部アクションの再接続コールバック関数が蓄積される可能性のあるリークを修正しました。

  対象アクション：

  - Oracle
  - Postgresファミリー（TimescaleDB、MatrixDB、CockroachDB、AlloyDB、Redshift）
  - Cassandra
  - Datalayers Arrow Flight

  また、Oracleアクションが削除されたりSQLテンプレートが変更された後に、古いSQLが再接続時に送信されエラー（例：ORA-00904）をログに出す問題を修正しました。削除されたアクションの再接続コールバックはクリーンアップされます。Oracleコネクターはプールワーカーを自動再接続し、再接続ごとにSQLを再検証します。

- [#19663](https://github.com/emqx/emqx/pull/19663) MongoDB認証、認可、データ統合が `overflow_ttl` と `overflow_check_period` 設定を無視する問題を修正しました。クエリのバースト時に余分なMongoDB接続が各クエリ後に閉じられていました。EMQXはこれらの接続をアイドルタイムアウトまで再利用可能に保持します。

- [#19664](https://github.com/emqx/emqx/pull/19664) RocketMQアクションの再作成後も以前のプロデューサーオプションが残るリークを修正しました。

- [#19669](https://github.com/emqx/emqx/pull/19669) QuasarDB接続プールがコネクター停止/削除後も動作し続ける問題を修正しました。

- [#19670](https://github.com/emqx/emqx/pull/19670) 2つ目のTablestoreアクションをコネクターに追加すると既存アクションのクエリが `channel_not_found` で失敗する問題を修正しました。

- [#19690](https://github.com/emqx/emqx/pull/19690) 応答しないEMQX Tablesバックエンドがノード全体のファイル・ログ操作をブロックし、ノードが応答しなくなる問題を修正しました。

- [#19703](https://github.com/emqx/emqx/pull/19703) SparkplugBのメトリックエイリアスマッピングで、`DBIRTH` メッセージ前に `NDATA` メッセージをパブリッシュするとデバイスのマッピングがノードのマッピングの一部を継承する問題を修正しました。

- [#19778](https://github.com/emqx/emqx/pull/19778) 複数のコネクターでTLSオプションを設定可能にしました。

  - ClickHouse
  - OpenTSDB
  - TDengine
  - Tablestore

  Tablestoreは設定スキーマでTLSオプションを受け入れていましたが、ドライバークライアントに渡されていませんでした。修正しました。

- [#19779](https://github.com/emqx/emqx/pull/19779) GCPベースのコネクター（GCP Pub/Sub Producer/Consumer、BigQuery）のWIF認証の初期トークン取得にTLSオプションを指定可能にしました。チェーン内の他のトークンは常に `node.trusted_certs` のCAバンドルでGoogleエンドポイントの証明書を検証します。

- [#19841](https://github.com/emqx/emqx/pull/19841) `resource_opts` 設定がない状態でS3アクションを作成するとHTTP 500エラーになる問題を修正しました。

- [#19845](https://github.com/emqx/emqx/pull/19845) MongoDBアクションの冗長なヘルスチェックを削除しました。以前は各アクションがコネクターのチェックを繰り返し、チェック数が増えて接続プールの競合や `mongodb_connector_pool_checkout_timeout` エラーを引き起こしていました。

- [#19885](https://github.com/emqx/emqx/pull/19885) MQTTコネクターとクラスターリンクMQTTクライアントの `retry_interval` 処理を修正しました。設定値が1000倍されており、QoS 1およびQoS 2の再送間隔が設定より長くなっていました。

- [#19888](https://github.com/emqx/emqx/pull/19888) コネクターのチャネルの自動追加再試行が成功後も繰り返される可能性のある競合状態を修正しました。

  実際の発生報告はありませんが、RabbitMQコネクターで以下のログが繰り返される場合があります。

  ```
  tag: CONNECTOR/RABBITMQ, msg: add_channel_failed, reason: already_exists
  ```

#### ゲートウェイ

- [#19027](https://github.com/emqx/emqx/pull/19027) GB/T 32960ゲートウェイで、ログイン時に認証されたVINと異なるVINのフレームを拒否し、既に確立された接続での車両ログインを拒否するよう修正しました。以前は1つの車両として認証された接続が別の車両のテレメトリをパブリッシュでき、VINを切り替えても前の車両のセッション状態を保持していました。

- [#19059](https://github.com/emqx/emqx/pull/19059) STOMP、NATS、JT/T 808ゲートウェイでフレームサイズ制限の不整合を修正し、STOMPトランザクションの使用を制限し、非正のSTOMPトランザクションタイムアウトを拒否し、LwM2Mの異なるクライアントIDのセッション再登録を防止しました。NATSゲートウェイは制御行に `max_control_line` を適用し、メッセージデータとINFO.max_payloadには `max_payload_size` を保持します。

- [#19176](https://github.com/emqx/emqx/pull/19176) NATSゲートウェイのサブジェクト変換を修正し、NATSサブジェクトがMQTTワイルドカードや共有サブスクリプションの意味を持たず、あいまいなトークン境界を持つMQTTトピックがNATSサブスクライバーに配信されないようにしました。

  `/`、`+`、`#` を含むか、`$share.`、`$queue.`、`$exclusive.` で始まるサブジェクトは拒否されます。これらの制限は `PUB` と `HPUB` の返信サブジェクトにも適用されます。返信サブジェクトはNATSワイルドカードを含めません。

  NATSの `>` サブスクリプションとJWT権限は少なくとも1つの末尾トークンを必要とします。サポートされないサブジェクトはNATSユーザーJWT権限の認証時に拒否されます。

  MQTTセパレータやワイルドカードを含むキューグループ名は拒否され、結果のサブスクリプションフィルターは要求されたNATSサブジェクトと整合性を保ちます。

  JWTのパブリッシュ・サブスクライブ権限はNATSサブジェクト意味論で直接マッチされます。ワイルドカード拒否ルールは `$` で始まるサブジェクトをカバーし、MQTTワイルドカード除外によるJWT制限回避を防ぎます。

  パブリッシュJWT権限はメッセージ受信前の元のフレームサブジェクトに対してチェックされます。EMQX ACL認可はイングレスリライト後のMQTTトピックに適用されます。

- [#19179](https://github.com/emqx/emqx/pull/19179) CoAPおよびLwM2Mのブロック単位交換とセッションごとの保持ペイロードバイト数を制限しました。交換数制限到達時は4.29、バイト制限到達時は4.13を返します。ブロック単位アップロードは制限到達時に拒否されます。ブロック単位通知やLwM2Mダウンリンクはキューに保持され、容量復帰時に再開します。

  失敗したLwM2M転送は次のコマンド送信前にブロック単位リソースを解放します。アクティブ転送はコマンドがキューにない場合や受信デバイスメッセージが期限切れの状態を削除済みの場合でもタイムアウトを報告します。キューモードデバイスは次のアクティビティまでコマンドをキャッシュします。LwM2Mトランスポートタイマーは再送とコマンドタイムアウトを管理し、状態遷移は不要なアックタイマーをキャンセルします。

- [#19546](https://github.com/emqx/emqx/pull/19546) 各LwM2Mセッションの保留中ダウンリンクコマンドを1,000件に制限しました。キューが満杯の場合、EMQXはMQTTで4.29応答を返して新規コマンドを拒否し、受理済みコマンドはFIFO順に保持します。保留数と固定制限はmqueue統計で報告されます。これにより同一パス・タイプの繰り返しコマンドがコマンド記録削除キューを無限に増やすのを防ぎます。

  LwM2M受信ウィンドウは単調時刻を使うようになり、壁時計の調整でダウンリンクコマンドがスリープ中のデバイスに送信されるのを防ぎます。

- [#19582](https://github.com/emqx/emqx/pull/19582) MQTT-SN接続拒否理由をフックとログに正しく報告するよう修正しました。未知の戻りコードは `accepted` ではなく `unknown_error` を報告し、`rejected_invaild_topic_id` は正しい `rejected_invalid_topic_id` に修正されました。誤記理由にマッチするコンシューマは修正名を使う必要があります。クライアントに送信される戻りコードは変更ありません。

- [#19676](https://github.com/emqx/emqx/pull/19676) CoAP Observeクライアントは各リクエストで異なるトークンを使って後続のBlock2ブロックを取得可能になりました。トークンを使い回すObserveクライアントも引き続きサポートされます。同一トピックの再登録はトークンとサブスクリプションオプションを置き換えます。保留中通知とキャッシュ済みブロックは現在の観測ライフサイクルに従います。管理APIでサブスクリプションオプションを更新しても観測はアクティブなままです。

- [#19693](https://github.com/emqx/emqx/pull/19693) CoAPゲートウェイは有効なトピック名でないトピックへのパブリッシュと、有効なトピックフィルターでないトピックへのサブスクライブを `4.00 Bad Request` で拒否します。例：`a/#` や `+/a` へのパブリッシュは以前は受け入れられていました。

- [#19741](https://github.com/emqx/emqx/pull/19741) STOMPゲートウェイで、`receipt` ヘッダー付きトランザクションコミット時に `RECEIPT` を送信するよう修正しました。`COMMIT` に `receipt` が含まれる場合、トランザクション内のコマンドのレシートはコマンド順に届き、その後に `COMMIT` のレシートが届きます。

- [#19742](https://github.com/emqx/emqx/pull/19742) ゲートウェイWebSocketのキープアライブチェックはバイト数ではなくプロトコルパケット数をカウントするようになりました。TCP/UDP接続と整合します。

- [#19746](https://github.com/emqx/emqx/pull/19746) CoAPおよびLwM2Mゲートウェイはブロック単位の `max_body_size` と `exchange_lifetime` に正の値を要求します。無効な設定は保存済み設定を変更せず拒否されます。アップグレード前に0または負の値を正の値に置き換えてください。

- [#19747](https://github.com/emqx/emqx/pull/19747) CoAPおよびLwM2Mゲートウェイはブロック単位の `max_total_size` に正の値を要求します。無効な設定は保存済み設定を変更せず拒否されます。アップグレード前に0または負の値を正のバイト予算に置き換えてください。

#### ダッシュボードとREST API

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name` を強化し、リクエストボディに存在するフィールドのみを更新するようにしました。以前は部分更新でも言及されていないフィールドを書き換えてしまい、管理者がAPIキーの権限を意図せず変更する可能性がありました。このエンドポイントは既に管理者権限が必要です。

- [#19085](https://github.com/emqx/emqx/pull/19085) 不正な `Authorization` ヘッダーのREST APIレスポンスを修正しました。該当リクエストは `AUTHORIZATION_HEADER_ERROR` コード付きの401応答を受けます。以前はリクエストプロセスが終了し、クライアントに空の400応答が返り、ログにクラッシュレポートが記録されていました。

- [#19116](https://github.com/emqx/emqx/pull/19116) REST APIリクエストでテキストが期待される箇所にテキストでないデータ（例：PEMでなくDER形式の証明書）が送信された場合のエラーメッセージを改善しました。EMQXは値を拒否し、UTF-8テキストでないこととサイズを報告します。以前は値の内容を長い数値リストとして表示し、型が違うと誤って報告していました。

  任意の値を受け入れる設定フィールドはこのようなデータを保存しなくなりました。以前は内部エラーを値の代わりに保存していました。

- [#19228](https://github.com/emqx/emqx/pull/19228) 一部の認証済み呼び出し元がAPIドキュメントエンドポイント（`/api-docs/swagger.json`、`/api-spec.json`、`/api-spec.md`、`/api-spec/:tag`）を読めなかった問題を修正しました。

  - 明示的なスコープリストを持つダッシュボードユーザーとAPIキーは、保持しているスコープに関わらずこれらのエンドポイントを読めます。
  - ビューワーロールまたはネームスペース管理者ロールのダッシュボードユーザーとAPIキーもこれらのエンドポイントを読めます。

  認証情報なしのリクエストは引き続きHTTP 401を返します。

- [#19435](https://github.com/emqx/emqx/pull/19435) REST APIハンドラーが内部エラーで失敗した場合、HTTP 500応答と警告ログに失敗した関数の引数（リクエストヘッダーとボディ）を含めていました。これにより `authorization` ヘッダー（ベアラートークンやAPIキーとシークレット）やリクエストボディの値がログに書き込まれていました。応答とログはこれらの構造のみを保持し、ヘッダー名とボディフィールド名は表示され、文字列値は長さに置き換えられます。

- [#19448](https://github.com/emqx/emqx/pull/19448) protobufバンドルREST APIで、フォームフィールドが誤った形式で送信された場合にHTTP 400と `BAD_FORM_DATA` コード、フィールド名を含むメッセージを返すように修正しました。誤った形式は `bundle` をテキストフィールドとして送信した場合、`name`、`root_proto_file`、`description` をアップロードファイルとして送信した場合です。以前は `POST` または `PUT /api/v5/schema_registry_protobuf/bundle` でHTTP 500を返していました（`description` はHTTP 400で内部検証メッセージ）。

- [#19503](https://github.com/emqx/emqx/pull/19503) REST APIのJSONボディで不正なUTF-8や対になっていないUnicodeサロゲートエスケープが送信された場合、スキーマ検証前に固定のHTTP 400エラーを返すように修正しました。誤った設定エラーや過大なエラー応答を防ぎます。絵文字を含む有効なUnicodeは引き続きサポートされます。

- [#19520](https://github.com/emqx/emqx/pull/19520) ダッシュボードLDAP SSOバックエンドの繰り返し削除で、以降の削除リクエストや再作成が内部エラーで失敗する問題を修正しました。

  バックエンド削除後の追加削除リクエストは一貫してHTTP 404を返し、バックエンドは正常に再作成可能です。

- [#19565](https://github.com/emqx/emqx/pull/19565) 不正な `Authorization` ヘッダーはHTTP 401 `AUTHORIZATION_HEADER_ERROR` を返し、内容はエラーログに書き込まれなくなりました。

  HTTP仕様で解析できない認証情報（`:` 区切りのないBasic認証、無効文字を含むBearerトークンなど）は以前リクエストプロセスを終了させていました。続くクラッシュレポートはエラーレベルでヘッダー値を含み、フォーマットミスのクライアントが自分の認証情報をログに書き込み、未認証呼び出し元が任意のログエントリを追加できていました。

#### プラグインと拡張

- [#18957](https://github.com/emqx/emqx/pull/18957) ダッシュボードからのプラグインパッケージアップロードで、パッケージtarballがプラグインインストールディレクトリに既に存在し展開されていない場合に `ALREADY_INSTALLED` を返してインストールを拒否するバグを修正しました。アップロードはインストール許可リストを先に通過し、許可されていない場合は `403 FORBIDDEN` と `emqx ctl plugins allow` の指示を返します。中断・失敗したインストールの残骸（読み取り可能な `release.json` のないディレクトリや展開されていないマニフェスト）はインストール済みと誤認されず削除され、アップロードされたパッケージはクリーンなディレクトリに展開されます。アプリケーションが読み込まれているインストールは削除されず、`plugin_is_in_use` で拒否されプラグインを停止する必要があります。拒否または失敗したアップロードは置き換えたパッケージファイルを削除しないため、ローカルのインストール済みパッケージのコピーは残り、拒否されたアップロード後も修復に使えます。置き換え対象のパッケージファイルが読み取れない場合はアップロードを拒否し、すでに完全にインストール済みのノードはファイルを保持します。

- [#19034](https://github.com/emqx/emqx/pull/19034) プラグインパッケージのインストールと読み込みを強化しました。

- [#19035](https://github.com/emqx/emqx/pull/19035) プラグインパッケージのインストールと同期を強化しました。

- [#19115](https://github.com/emqx/emqx/pull/19115) プラグイン設定読み取りエンドポイント（`GET /api/v5/plugins/:name/config` と `GET /api/v5/plugins/:name/config/download`）をグローバル管理者に限定しました。

- [#19195](https://github.com/emqx/emqx/pull/19195) プラグインパッケージ名の検証を強化しました。

- [#19339](https://github.com/emqx/emqx/pull/19339) EMQXが既に提供するアプリケーションをバンドルするプラグインパッケージのインストール問題を修正しました。

  例えば `emqx_acme` プラグインは `jose` をバンドルします。以前は `plugin_app_loaded_outside_package` で拒否されていました。パッケージはインストールされ、プラグインはEMQXがロードしたアプリケーションを使います。バージョンが異なる場合は `plugin_app_already_loaded` 警告をログに出します。プラグイン停止やアンインストールはEMQXのコピーを停止・アンロードしません。

  `mix emqx.plugin` でビルドされたプラグインパッケージはEMQXが提供する依存関係をバンドルしなくなりました。

- [#19358](https://github.com/emqx/emqx/pull/19358) プラグインクラスタ同期（`POST /api/v5/plugins/cluster_sync`）が指定されたプラグインバージョンを停止していた問題を修正しました。指定バージョンは全ノードでインストール済み、起動済みのままになり、他のバージョンのみ削除されます。

- [#19373](https://github.com/emqx/emqx/pull/19373) ノード起動時にプラグイン状態がクラスタ設定で書き換えられる問題を修正しました。`plugins.states` が1ノードのみで設定されている場合、他ノードに公開されます。ノード起動は他ノードの適用完了を待つため、遅延ノードがあると起動状態が `starting` のままになります。

- [#19391](https://github.com/emqx/emqx/pull/19391) 同じプラグインの別バージョンがロード済みでアップロード拒否された場合、ロード済みバージョンを名前で示すようエラーメッセージを改善しました。部分的なクラスタアップロード後のエラーは受け入れたノードを列挙し、クラスタ全体削除で削除可能です。

- [#19433](https://github.com/emqx/emqx/pull/19433) プラグインとprotobufバンドルのアップロードAPIが、リクエストボディが期待される単一アップロードファイルでない場合にHTTP 400と `BAD_FORM_DATA` コード、期待フォームを示すメッセージを返すように修正しました。

#### 運用と可観測性

- [#18886](https://github.com/emqx/emqx/pull/18886) バックアップ同期の間隔とタイムアウトの無効値を拒否し、成功したHTTP同期での誤検知TLS証明書パスエラーを抑制しました。

- [#19040](https://github.com/emqx/emqx/pull/19040) 古いEMQXバージョン（6.1以前）からのネームスペース構成インポートで、存在しないリミッター設定（`delivery_bytes`、`delivery_messages`、`subscribes`）が原因で失敗する問題を修正しました。

- [#19120](https://github.com/emqx/emqx/pull/19120) `emqx ctl conf load --merge` と `PUT /api/v5/configs?mode=merge` が省略されたフィールドをデフォルトにリセットしなくなりました。以前は1つのフィールドのみを読み込むと他のフィールドがデフォルトに戻っていました。省略されたフィールドは保存値を保持します。ストアド構成に既にある構造体の必須フィールドを繰り返し指定する必要はなくなりました。リミッター設定が含まれない場合も保存済み認可ソースを保持します。置換モードは変更ありません。

- [#19148](https://github.com/emqx/emqx/pull/19148) ライセンス期限切れアラームのメッセージに、期限切れ直前か期限切れ済みかと期限日を含めるようにしました。以前はアラーム名のみで、30日前警告でも期限切れと誤解されていました。アラーム詳細に `days_left` フィールドが追加され、アラームがアクティブな間は詳細とメッセージが更新され続けます。

- [#19163](https://github.com/emqx/emqx/pull/19163) `emqx ctl conf load --namespace <ns> --merge` がロードした構成をネームスペースの保存済み構成にマージするよう修正しました。以前はグローバル構成にマージされ、ネームスペースにグローバル値がコピーされることがありました。

#### 耐久ストレージ、メッセージキュー、ストリーム

- [#19008](https://github.com/emqx/emqx/pull/19008) シャードメタデータ読み取り失敗時にメッセージキューのガベージコレクションが耐久ストレージ世代を連続生成し、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

- [#19010](https://github.com/emqx/emqx/pull/19010) シャードメタデータ読み取り失敗時にストリームのガベージコレクションが耐久ストレージ世代を連続生成し、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

- [#19211](https://github.com/emqx/emqx/pull/19211) ラストバリュキューとメッセージ数・バイト数制限付き通常キューの期限切れメッセージ削除に失敗する問題を修正しました。

- [#19259](https://github.com/emqx/emqx/pull/19259) メッセージキューのコンシューマが、ノード再起動やすべてのサブスクライバー切断後の再接続時にストレージシャードから新規メッセージ配信を停止する問題を修正しました。これはキューがシャードの前世代のすべてのメッセージを読み込みアック済みの場合に発生しました。

- [#19264](https://github.com/emqx/emqx/pull/19264) 耐久ストレージサブスクリプション復旧中のストリームのメッセージをサブスクライブがアックするとコンシューマがクラッシュする問題を修正しました。

- [#19304](https://github.com/emqx/emqx/pull/19304) 耐久セッションのクリーンアップと有効期限処理の問題を修正しました。

  - セッション引き継ぎ中の新規接続が古いセッションデータを読むのを防止。
  - セッション削除を一方向にして半閉じセッションの復元と再利用を防止。
  - RocksDBのカラムファミリハンドルをスラブ削除後に解放し、ノード再起動なしでディスク空き容量を回復可能に。
  - 耐久セッション有効期限タイマーのリトライを追加。
  - チャンネルクッキーで有効期限タイマーを保護し、古いタイマーが引き継ぎ後にセッションを削除できないように（ネットワーク分断時も含む）。
  - 切断済み耐久セッションの `awaiting_rel_cnt` カウンターを修正。

- [#19551](https://github.com/emqx/emqx/pull/19551) トランザクションプロセス停止中に遅延したトランザクション開始通知が届くと耐久ストレージシャードがクラッシュする可能性のあるラフトリーダー変更時の競合を修正しました。

- [#19572](https://github.com/emqx/emqx/pull/19572) 耐久セッションが状態をデータベースにコミットできずハングする問題を修正しました。

- [#19621](https://github.com/emqx/emqx/pull/19621) 耐久セッションの堅牢性を改善しました。`sessions` データベースが過負荷の場合、コミットタイムアウトを回復可能とみなし、チェックポイントタイマーにジッターを加えて同時コミットのピークを軽減します。

- [#19652](https://github.com/emqx/emqx/pull/19652) 非同期状態チェックポイント中の回復可能な障害で耐久セッションが不整合状態になる問題を修正しました。

- [#19668](https://github.com/emqx/emqx/pull/19668) ストリームや保持メッセージを消費するクライアントがメッセージ受信を停止したり、接続プロセスクラッシュで切断される稀なケースを修正しました。セッション引き継ぎ後、No Localやメッセージ期限切れ、配信レート制限到達時に発生していました。

  配信レート制限到達時、ストリームとメッセージキューのメッセージはソースで待機します。ドロップされたQoS 0メッセージは `delivery.dropped` メトリクスをインクリメントし、対応イベントを発行します。

- [#19753](https://github.com/emqx/emqx/pull/19753) `DELETE /api/v5/clients/{clientid}` がオフライン耐久セッションを削除するよう修正しました。以前はHTTP 204を返すだけで削除していませんでした。

## 6.3.2

*リリース日: 2026-10-16*

### 強化点

#### コアMQTT機能

- [#19438](https://github.com/emqx/emqx/pull/19438) 混雑していない接続では、メモリ内セッションがキューイングされたQoS 0メッセージの排出を継続します。以前はQoS 1/2メッセージのアック待ちで停止していました。トピック優先度が有効な場合は早期に停止することがあります。

#### パフォーマンス

本リリースはMQTT接続、セッション、ノードローカルクライアントデータのメモリ使用量を削減し、CPUオーバーヘッドを低減し、サブスクリプション検索と起動性能を改善します。

- **接続とセッションのメモリ**

  - [#19092](https://github.com/emqx/emqx/pull/19092) 接続は `mqtt.hibernate_after`（デフォルト5秒無通信）後にハイバネートします。ハイバネーションでプロセスヒープが使用中データに縮小され、接続ごとに約5KB節約します。以前はTCPとTLS接続は `mqtt.idle_timeout`（デフォルト15秒）後にハイバネートし、WebSocket接続は最初のパケット後も起きていました。`mqtt.hibernate_after = infinity` でハイバネーションを無効化可能です。クライアントがこの間隔に近い間隔で送信する場合は値を上げてください。ハイバネーションはガベージコレクションを1回発生させ、復帰時にヒープが再成長します。
  - [#19181](https://github.com/emqx/emqx/pull/19181) メッセージ、バイト、サブスクライブレート制限がないゾーン・リスナーの接続はレートリミッター状態を割り当てません。後から制限を設定すると既存接続に適用されます。
  - [#19262](https://github.com/emqx/emqx/pull/19262) キューイングメッセージがないセッション（パブリッシュのみクライアントや配信に追いつくサブスクライバー）は48バイト節約します。
  - [#19563](https://github.com/emqx/emqx/pull/19563) Erlang/OTPを28.4.1-7に、`emqx-builder` を6.2-3にアップグレードしました。TLS接続は共有ソケットオプションにETSテーブルを使わずメモリ使用量が減少し、アイドルTLS 1.3接続は暗号状態を解放します。TLSハンドシェイクは絶対パスの `cacertfile` を解決するためのファイルサーバー呼び出しを2回行わず、TLS接続バースト時のファイルサーバーバックログを防止します。

- **ノードローカルクライアントデータ**

  - [#19306](https://github.com/emqx/emqx/pull/19306) チャネル情報テーブルはクライアントの遺言メッセージ、CONNECTプロパティ、サブスクリプションリストを保存しなくなりました。SUBACK・UNSUBACK後のテーブル書き換えコストとメモリ使用量を削減します。
  - [#19263](https://github.com/emqx/emqx/pull/19263) テーブルは `conninfo` の `sockinfo` マップと `peerhost`、`peerport`、`peername`、`sockport` を保存しなくなり、接続ごとに約100バイト節約します。
  - [#19303](https://github.com/emqx/emqx/pull/19303) 値が0のクライアント統計を保存しなくなり、アイドルクライアントごとに約145バイト節約します。
  - [#19245](https://github.com/emqx/emqx/pull/19245) TCP、TLS、WebSocketでサブスクライブするクライアントはサブスクライバーIDテーブルに行を持たなくなり、クライアントごとに約110バイト、100万クライアントで約110MB節約します。

  REST APIレスポンス、CLI出力、フックコールバック引数は変更ありません。`emqx_cm:get_chan_info/1,2` などで直接テーブルを読むプラグインは `will_msg`、`conninfo.conn_props`、`session.subscriptions` を含まなくなりました。クライアントのサブスクリプションは `emqx_broker:subscriptions/1`、CONNECTプロパティは `client.connected` フック、単一属性は `emqx_channel:info/2` を使ってください。

- **CPUとレイテンシ**

  - [#19527](https://github.com/emqx/emqx/pull/19527) フックはメッセージ処理やクライアントライフサイクル操作中に名前で直接呼び出されます。
  - [#19516](https://github.com/emqx/emqx/pull/19516) [#19536](https://github.com/emqx/emqx/pull/19536) メトリックの更新と読み取りでルックアップ回数を削減しました。受信・送信MQTTパケットメトリックの更新は名前空間内のすべてのカウンターで参照を再利用します。
  - [#19528](https://github.com/emqx/emqx/pull/19528) `socket` バックエンドのTCPリスナー上の接続は、平均で受信パケットあたりの受信システムコール数を削減しました。1KBまでのパケットでQoS 0の受信パケットあたりのCPU使用率が約7%低下しました。大きなパケットでは同等か低下します。
  - [#19532](https://github.com/emqx/emqx/pull/19532) SUBACK・UNSUBACK後のクライアントテーブル更新は1回の書き込みで行い、新規サブスクライブ接続の高負荷時の遅延を低減します。
  - [#19555](https://github.com/emqx/emqx/pull/19555) `mria` を1.0.2にアップグレードしました。クラスターテーブルへの書き込みは、呼び出しプロセスのメッセージキューが100件以上の場合にのみヘルパープロセスで実行されます。これにより高頻度の新規サブスクライブ時の遅延を削減します。
  - [#19545](https://github.com/emqx/emqx/pull/19545) リテイナー有効時のSUBSCRIBE処理のCPU使用率を削減しました。ワイルドカードなしのトピックフィルターにサブスクライブする場合、リテインメッセージの有無を先にチェックし、なければ保持済みメッセージ処理を行いません。

- **サブスクリプション検索と起動**

  - [#19245](https://github.com/emqx/emqx/pull/19245) `emqx ctl subscriptions show <ClientId>` はノード上のすべてのサブスクリプションをスキャンしなくなりました。
  - [#19183](https://github.com/emqx/emqx/pull/19183) リリースパッケージに含まれる `nodetool` ヘルパーは事前コンパイル済みです。

### バグ修正

#### コアMQTT機能

- [#19489](https://github.com/emqx/emqx/pull/19489) MQTT TCPリスナーのデフォルト `tcp_backend` を `gen_tcp` に戻しました。

  6.3.0でUnix/Linuxのデフォルトが `socket` になりました。接続ごとのメモリ使用量が多いため、問題が解決されるまでデフォルトを `gen_tcp` に戻します。メッセージトラフィックなしの接続でのみコストが測定されており、メッセージトラフィックありのテストはありません。`tcp_backend = socket` を明示的に設定したリスナーは影響を受けません。デフォルトに依存するリスナーはアップグレード時に `gen_tcp` に切り替わり、再起動されてアクティブ接続が切断されます。

- [#19298](https://github.com/emqx/emqx/pull/19298) 6.3.0で導入された `socket` バックエンドのTCPリスナーで、大量のQoS 1メッセージバースト時にCPU使用率が高くメッセージ配信が遅くなる性能劣化を修正し、バーストスループットを改善しました。

- [#19326](https://github.com/emqx/emqx/pull/19326) メッセージ配信で満杯のインフライトウィンドウを接続混雑とみなさないよう修正しました。QoS 0メッセージはインフライトウィンドウが満杯でも配信され、不要なキューイングとメッセージドロップを減らします。QoS 1/2のメッセージ再順序付けを修正し、キューイングメッセージが送信前に配信クォータを消費しないようにしました。

- [#19351](https://github.com/emqx/emqx/pull/19351) `esockd` を5.17.4から5.17.8にアップグレードし、リスナーの問題を修正しました。

  - `socket` バックエンドで小さい `tcp_options.recbuf` の場合に高MTUリンクでTCPスループットが著しく低下する問題を修正。
  - PROXY Protocol v2ヘッダーのゼロ長プロキシ情報がMQTTデータを消費する問題を修正し、切断されたIPv4/IPv6アドレス情報を拒否するようにしました。
  - 不完全なPROXY Protocol v1ヘッダーは `socket` バックエンド接続で拒否されます。
  - リスナーオプションのマージとソケットチューニングを修正し、未初期化カウンター更新時のアクセプタークラッシュを防止。

- [#19630](https://github.com/emqx/emqx/pull/19630) `gen_tcp` バックエンドのリスナーで、読み取りを停止したサブスクライバーに対するQoS 0配信遅延を修正しました。サブスクライバーが読み取りを再開すると、配信は即座に再開されます。

- [#19144](https://github.com/emqx/emqx/pull/19144) クライアント切断中にセッションレジストリクリーンアップが停止する問題を修正しました。切断クライアントをスキップしてクリーンアップを継続します。

- [#19316](https://github.com/emqx/emqx/pull/19316) リミッター登録が再起動やノードシャットダウン時にクリーンアップされず `persistent_term` にバケットエントリがリークする問題を修正しました。

#### ゲートウェイ

- [#19422](https://github.com/emqx/emqx/pull/19422) MQTT-SNセッション引き継ぎが混在バージョンクラスタで失敗する問題を修正しました。異なるバージョンのノードでの再接続や復帰で失敗やクラッシュが発生し、セッション再開と保留メッセージ配信が阻害されていました。

- [#19459](https://github.com/emqx/emqx/pull/19459) MQTT-SNゲートウェイで送信パケットから `DUP` と `RETAIN` フラグが欠落する問題を修正しました。クライアントは再送メッセージとサブスクライブ時の保持メッセージを識別可能になりました。

- [#19393](https://github.com/emqx/emqx/pull/19393) セッションを復帰したゲートウェイクライアントへのQoS 1/2配信でエラーログが出る問題を修正しました。メッセージキューやストリーム使用時にフックコールバック内で例外が発生していました。MQTT-SNのスリープクライアントはセッションライフサイクルフックを実行しません。

#### アクセス制御

- [#19282](https://github.com/emqx/emqx/pull/19282) `hostname_resolution = dynamic` のHTTP認証が `Content-Type` ヘッダー名が小文字でない応答を拒否する問題を修正しました。例えば `Content-Type: application/json` は受け入れられます。以前は `unsupported_content_type` を返し接続できませんでした。

#### データ統合

- [#19313](https://github.com/emqx/emqx/pull/19313) HTTPベースのコネクター（HTTP Server、GCP PubSub Producer、Couchbase、Snowflake）の応答待ち接続の再接続を改善しました。

  以前はリクエストタイムアウト（`resource_opts.request_ttl`）＋ `max_inactive` 経過まで再接続されませんでした。`request_ttl` が大きいと時間がかかり、`infinity` の場合は再接続されません。

  現在はリクエスト待ちで60秒間リクエスト送信がない場合、または `max_inactive` がそれより長い場合は `max_inactive` 後に再接続されます。デフォルトは `request_ttl` 45秒、`max_inactive` 10秒です。

  `request_ttl` が約50秒を超える設定のコネクターは動作が変わります。60秒を超える応答は再接続で中断される可能性があります。応答が60秒以上かかる場合は `max_inactive` を最長応答時間以上に設定してください。

#### 可観測性

- [#19561](https://github.com/emqx/emqx/pull/19561) `payload_encode = hidden` 設定時のログフォーマッタークラッシュを修正しました。デバッグログイベントのフィールドがタームの場合に `FORMATTER CRASH` になっていました。フィールドは `Encoded(hidden)=******` としてマスクされ、正常にログが書き込まれます。

#### ノードとクラスタ

- [#19444](https://github.com/emqx/emqx/pull/19444) CPUクォータ下でのErlangスケジューラー数を修正しました。

  6.3.0以降、EMQXはホストのCPUコア数分のスケジューラーを起動していましたが、コンテナが少数のコアしか使えない場合も同様でした。スケジューラーはCPUクォータを奪い合い、同じメッセージレートで約30%多くCPUを消費していました。EMQXはCPUクォータに応じたスケジューラー数を起動します。明示的に設定する場合は `node.schedulers` を使ってください。

- [#19160](https://github.com/emqx/emqx/pull/19160) クラスター参加・離脱時に `mria` アプリケーションで発生していたクラッシュを修正しました。

- [#19578](https://github.com/emqx/emqx/pull/19578) ローリングアップグレード中のセッション引き継ぎで、リスナーのメタデータがない場合にクラッシュする問題を修正しました。

- [#19580](https://github.com/emqx/emqx/pull/19580) ローリングアップグレード中にノード退避が完了しない問題を修正しました。

  - **送信元ノードバージョン:** EMQX 5.8～5.10、6.0.0～6.0.3、6.1.0～6.1.4、6.2.0～6.2.3、6.3.0
  - **宛先ノードバージョン:** EMQX 6.0.4、6.1.5、6.3.1
  - **影響:** 宛先ノードがセッション退避呼び出しに応答せず、送信元ノードはクライアントセッションを保持し無限に再試行していました。
  - **修正:** EMQXノードは再び呼び出しに応答し、ノード退避が完了するようになりました。

#### パッケージング

- [#19141](https://github.com/emqx/emqx/pull/19141) Dockerイメージの `/etc/passwd` から `root` エントリを復元しました。これにより `docker run --user root` が再び動作します。6.3.1でハードニングベースに移行した際に削除され、数値形式の `--user 0:0` のみが動作していました。

## 6.3.1

*リリース日: 2026-09-17*

EMQX 6.3.1 へのアップグレード前に、破壊的変更を必ずご確認ください。

### 強化点

#### アクセス制御

- [#18777](https://github.com/emqx/emqx/pull/18777) ダッシュボードJSON APIログインにSCRAM-SHA-256チャレンジレスポンス認証をオプションで追加し、埋め込みAPI SpecログインページをデフォルトでSCRAMに切り替えました。従来のパスワードログインはデフォルトで有効です。

  `dashboard.password_login = scram_only` の場合、`POST /api/v5/login` を使うスクリプトやサードパーティクライアントはSCRAMチャレンジレスポンスフローに移行するかAPIキーを使う必要があります。

#### パッケージング

- [#18977](https://github.com/emqx/emqx/pull/18977) 公式EMQX Enterprise DockerリリースイメージをDocker Hardened Debian 13 (Trixie) に切り替えました。ランタイムイメージに `apt` や `dpkg` などのパッケージマネージャは含まれません。

  リリースイメージにはビルド由来情報とソフトウェア部品表（SBOM）証明書が含まれ、Docker Scoutがハードニングベースイメージの脆弱性評価（VEXステートメント）を適用可能です。

#### パフォーマンス

- [#18806](https://github.com/emqx/emqx/pull/18806) MQTT接続のメモリ使用量を削減しました。

  接続はレートリミッター状態を接続時に割り当てていましたが、レート制限が設定されていない場合は最初のパブリッシュまたはサブスクライブ時に割り当てるようにしました。接続のみの接続は約2KB節約されます。設定済みレート制限の動作は従来通りです。

- [#18807](https://github.com/emqx/emqx/pull/18807) MQTTセッションのメモリ使用量を削減しました。

  配信レート制限が設定されていない場合でもセッションは配信レートリミッター状態を割り当てていましたが、配信レート制限が設定されて初回配信時に割り当てるようにしました。約0.5KB節約されます。設定済み配信レート制限の動作は従来通りです。

- [#18808](https://github.com/emqx/emqx/pull/18808) パブリッシュまたはサブスクライブするMQTT接続のメモリ使用量を削減しました。

  接続ごとのレートリミッター状態は、実際に設定されたレート制限のみ割り当てます。デフォルト設定（レート制限なし）ではアクティブ接続で約1.6KB節約されます。設定済みレート制限の動作は従来通りで、ランタイム追加も含みます。

- [#18809](https://github.com/emqx/emqx/pull/18809) レート制限が設定されているMQTT接続のメモリ使用量を削減しました。

  すべての接続で共有されていたレートリミッターの管理情報を各接続にコピーしなくなりました。レート制限有効時は接続ごとに約0.5KB節約されます。動作は従来通りです。

- [#18875](https://github.com/emqx/emqx/pull/18875) マルチテナントネームスペースに属するMQTT接続のメモリ使用量を削減しました。

  テナントクライアントのレートリミッター状態は、クライアントが初めてパブリッシュ、サブスクライブ、メッセージ受信した時に割り当て、実際に設定された制限のみ割り当てます。通常接続と同様の動作です。テナント・クライアントレート制限の動作は従来通りです。ネームスペースのリミッター設定が削除されると、そのクライアントのリミッターは引き続き拒否します。

### バグ修正

#### コアMQTT機能

- [#18734](https://github.com/emqx/emqx/pull/18734) デフォルトの `socket` バックエンドで `tcp_options.buffer = 0` が新規接続失敗を引き起こすTCPリスナーの問題を修正しました。

  `tcp_options.active_n` は1～1000に制限され、`tcp_options.buffer` は最大MQTT固定ヘッダーサイズの5バイト以上に制限されます。すべてのリスナータイプで有効です。範囲外の値は受け入れられますが静かに調整されます。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTTおよびゲートウェイリスナーの作成で、64バイトを超える名前や制限された名前形式に合わない名前を拒否し、明確な `BAD_REQUEST` 応答を返すようにしました。既存の長い名前は編集可能です。

- [#18811](https://github.com/emqx/emqx/pull/18811) 6.3.0の回帰を修正し、トピックエイリアスを受け入れないMQTT v5クライアントにトピックエイリアスを送信しなくなりました。

  `Topic Alias Maximum` プロパティを省略または0に設定したクライアントに対し、SCRAMなどの拡張認証で認証した場合にトピックエイリアス付きPUBLISHパケットを送信していました。

- [#18828](https://github.com/emqx/emqx/pull/18828) MQTTリスナーは最初のパケットがCONNECTでない場合、パケット本文を解析せずに接続を閉じるようになりました。

#### アクセス制御

- [#18681](https://github.com/emqx/emqx/pull/18681) REST API認証エラーメッセージを対象エンドポイントに合わせて修正しました。APIキーを拒否するエンドポイント（例：`POST /api/v5/logout`）でベアラートークンが拒否されたり認可ヘッダーがない場合、APIキー使用を推奨しなくなりました。メッセージは `api_key.bootstrap_file` 設定キーを名前に含みません。

- [#18724](https://github.com/emqx/emqx/pull/18724) ダッシュボードSSO OIDCは、発行者URLのスキームとTLSオプションが一致しない設定（TLS無効で https、TLS有効で http）を設定時に拒否し、実行時の不明瞭なTLSエラーやTLSオプション無視を防止します。

- [#18737](https://github.com/emqx/emqx/pull/18737) 認証・認可リクエストテンプレートで `${peerport}` が空文字列になる問題を修正しました。

  `${peername}` もクライアント情報に追加されました。例：`192.168.0.1:51544`

- [#18852](https://github.com/emqx/emqx/pull/18852) 6.2から6.3へのローリングアップグレードで、6.2ノードがブートストラップAPIキーを拒否する問題を修正しました。

  6.3ノード起動時にクラスタ共有APIキーのレコードが6.2ノードで検証できない秘密ハッシュに書き換えられていたため、6.2ノードがキーを拒否していました。ブートストラップファイルローダーは秘密が同じなら保存済みハッシュを保持し、ロールとスコープなどのメタデータのみ更新します。

  秘密を変更するとハッシュは置き換えられます。クラスタ全体が6.3になってからブートストラップ秘密をローテーションしてください。

- [#18904](https://github.com/emqx/emqx/pull/18904) 有効なダッシュボードSSOバックエンドの作成・更新が、開始タイムアウトまでリソースが `connecting` 状態のままで内部エラーになる問題を修正しました。

  バックエンドはリソースIDで追跡され、開始タイムアウト後にクリーンアップ可能です。

#### マルチテナンシー

- [#18774](https://github.com/emqx/emqx/pull/18774) リソースクリーンアップ中に削除済みマルチテナンシーネームスペースにクライアントが接続できる問題を修正しました。

---

（以下、6.3.0以降のリリースノートは省略しました）
