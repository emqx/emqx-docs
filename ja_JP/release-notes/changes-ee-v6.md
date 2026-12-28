# EMQX Enterprise Version 6

## 6.3.4

*リリース日: 2026-12-25*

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

- [#20601](https://github.com/emqx/emqx/pull/20601) [#20618](https://github.com/emqx/emqx/pull/20618) アクティブな接続のメモリ使用量を抑えるため、TCP、TLS、QUIC リスナーの MQTT 接続プロセスでは、デフォルトで内部メッセージを 4 件以上処理し、処理待ちのメッセージがなくなった時点でマイナー GC を実行します。`mqtt.minor_gc_every` でしきい値をグローバルまたはゾーン単位で設定できます。`infinity` に設定すると、メッセージ数に基づくマイナー GC が無効になります。変更は新しい接続にのみ適用されます。`socket` バックエンドを使用する TCP 接続では、`mqtt.minor_gc_after` のデフォルト値が 10 ms から `infinity` に変更され、アイドル時のマイナー GC がデフォルトで無効になりました。明示的に設定した値は引き続き有効です。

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

- [#19756](https://github.com/emqx/emqx/pull/19756) `node.trusted_certs` 設定を追加しました。アウトバウンドTLSクライアントがCAを指定しない場合に信頼するCA証明書を選択します。デフォルトの `system_default` はOSのCAバンドルを使用します。別のPEMファイルを使う場合は `file:///absolute/path` を設定してください。

  `verify = verify_peer` で `cacertfile` が空のTLSクライアントはこれらのCA証明書でサーバーを検証します。以前は接続に失敗していました。

  組み込みHTTPクライアント（AI Completion、ClickHouse、OpenTSDB、TDengine、Tablestore、HTTP認証・認可、S3などで使用）は独自のCAバンドルを持たず、`node.trusted_certs` を使います。

  `cacertfile = system_default` を設定すると `node.trusted_certs` のCA証明書を信頼します。`node.trusted_certs` にCAバンドルがない場合はErlang/OTPがOSから読み込むCAを使います。リスナーはこの値を受け付けません。

  Dockerイメージはビルド時にcurl.seから最新のMozilla CAバンドルをインストールします。

  関連 PR は [#19702](https://github.com/emqx/emqx/pull/19702), [#19799](https://github.com/emqx/emqx/pull/19799) です。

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

- [#19419](https://github.com/emqx/emqx/pull/19419) クライアント情報テーブルの `conninfo.sock` にソケット情報を保存しなくなり、1 接続当たりのメモリ使用量が TCP の `gen_tcp` バックエンドでは 16 バイト、`socket` バックエンドでは 32 バイト、TLS では約 128 バイト減少しました。

  変更されるのは保存されるコピーのみです。フックコールバックが受け取る接続自身の `conninfo` には引き続き `sock` が含まれます。REST API のレスポンスも変わりません。テーブルを直接参照するプラグインや、`emqx_cm:get_chan_info/1,2`、`emqx_cm:lookup_client/1`、`emqx_mgmt:lookup_client/2`、`emqx_channel:info/1`、`emqx_connection:info/1` を使用するプラグインは、`conninfo` から `sock` を取得できなくなります。接続プロセス内で `emqx_channel:info(conninfo, Channel)` を使用してください。

- [#19420](https://github.com/emqx/emqx/pull/19420) TLS ハンドシェイクごとに `cacertfile` のパスを解決するために行っていたファイルサーバーへの 2 回の呼び出しをなくしました。TLS 接続が集中したときに `file_server_2` プロセスにメッセージが滞留しなくなります。

- [#19514](https://github.com/emqx/emqx/pull/19514) PUBLISHパケット処理のCPUコストを削減しました。

  - トピックスプリットとトピック検証の処理を軽減。
  - Sparkplug Bのエイリアスマッピングフックはトピックを先にチェックし、Sparkplug B名前空間外では処理しません。
  - A2Aレジストリ、スキーマ検証、メッセージ変換、レガシートピックメトリクスは初回使用時のみメッセージフックを追加し、それまではコストを追加しません。
  - クライアントにレート制限が設定されていない場合、パブリッシュ時にリミッター設定をチェックしません。

  60,000クライアントがそれぞれ1秒あたり1KBのQoS 0メッセージをパブリッシュするテストで、`gen_tcp` と `socket` バックエンド両方でブローカーのCPU使用率が低下しました。

- [#19554](https://github.com/emqx/emqx/pull/19554) 大きすぎるソケットバッファのメモリ保持を削減しました。Erlang分散と `gen_rpc` のソケットバッファサイズを1088 KiBに増加し、Erlangの再利用可能バッファ制限を超えました。

- [#19556](https://github.com/emqx/emqx/pull/19556) クラスター表への書き込みは、呼び出しプロセスのメッセージキューが100件以上の場合にのみヘルパープロセスで実行されます。以前は10件でした。高頻度のサブスクライブ時にSUBSCRIBE遅延を改善します。

- [#19627](https://github.com/emqx/emqx/pull/19627) `gen_tcp` バックエンドのTCPリスナー上の接続は、送信パケットごとにソケットドライバを待たなくなりました。これによりメッセージあたりのCPU使用率が低下します。QoS 0の1対1パブリッシュ/サブスクライブベンチマークで約12%削減しました。

- [#19651](https://github.com/emqx/emqx/pull/19651) 接続ごとの統計情報を `emqx_channel_info` テーブルに書き込む代わりに、接続プロセスが所有するアトミック配列に保持するようにしました。

  テーブルの各行には配列への参照が格納されます。パケットとメッセージのカウンターをその場で更新するため、`GET /clients`、`GET /clients/{clientid}`、`emqx ctl clients show` は最大 1 統計間隔の遅延なく現在値を返します。`SUBACK` の送信や統計タイマーの作動のたびに行を書き換える必要がなくなり、行の展開と再圧縮が不要になりました。カウンターも接続プロセスのヒープを使用しません。

  永続セッションについて、`GET /clients` と `GET /clients/{clientid}` のレスポンスから使用されていない `seqno_q1_*` と `seqno_q2_*` の計 7 フィールドを削除しました。`n_streams` は引き続き含まれます。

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

  ランタイムでリスナーに配信レート制限が追加された場合、既存のクライアントセッションに次のメッセージ配信時ではなく、1 統計間隔以内（`mqtt.idle_timeout`、デフォルト 15 秒）に適用されます。新規セッションは最初のメッセージから制限されます。

- [#19739](https://github.com/emqx/emqx/pull/19739) クラスター内にサブスクライブしているクライアントがなく、ルールエンジンが `$SYS` メッセージを無視する場合（`rule_engine.ignore_sys_message = true`、デフォルト）、`$SYS/brokers/<node>/clients/<clientid>/connected` と `.../disconnected` メッセージを構築・パブリッシュしなくなりました。これにより接続ごとのCPU使用率が約4%削減されます。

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

  カンマ区切りの名前-バージョンリスト（例 `EMQX_NODE__PINNED_PLUGINS="my_plugin-1.0.0"`）または配列で設定します。ピン留めプラグインは `<plugins.install_dir>/<name-vsn>` ディレクトリから実行され、既に展開済みである必要があります。常に有効で、`plugins.states` エントリや `plugins allow` 権限、インストールコマンドは不要です。ファイルや設定はノード間でコピーされません。設定はパッケージのデフォルトで、`etc/plugins/<name>.hocon` があればマージされます。APIやダッシュボードで他プラグインと同様に変更可能です。保存された設定は `data/plugins/<name>/config.hocon` に保存され、それ以降はこのファイルが全設定です。変更はそのプラグインバージョンを実行するノードに適用されます。プラグイン自身のAPIエンドポイントは他プラグインと同様に動作します。ノードは同名の `plugins.states` エントリを無視し、他ノードからのクラスタープラグイン操作はスキップします。`/api/v5/plugin_api/` 以下のプラグイン独自の API も通常どおり利用できます。ピン留めプラグインディレクトリがなかったり起動に失敗した場合、ノードはエラーをログに記録しアラームを上げつつ稼働を続けます。

  `GET /api/v5/plugins` と `GET /api/v5/plugins/{name}` はプラグインごと、および `running_status` 内のノードごとに `pinned` フラグを返します。ピン留めプラグインはローカルCLIのみで停止・起動可能で、`emqx ctl plugins stop|start|restart` をピン留めノードで実行します。停止はノードが起動時またはクラスター参加後に全プラグインを再起動するまで続きます。ピン留めノードではプラグインのライフサイクル操作（インストール、アンインストール、起動、停止、起動順変更、クラスタ同期）でHTTP 409とコード `PLUGIN_PINNED` を返します。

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

- [#19254](https://github.com/emqx/emqx/pull/19254) `GET /api/v5/configs` で設定を `text/plain` としてエクスポートできるのはグローバル管理者のみになりました。閲覧者やネームスペースに属するユーザーなど、それ以外のダッシュボードユーザーと API キーには HTTP `403` が返されます。この出力は完全にはマスクされず、`PUT /api/v5/configs` と組み合わせて使用します。同じエンドポイントのマスク済みの `application/json` 出力に変更はありません。

- [#19294](https://github.com/emqx/emqx/pull/19294) 閲覧者はバックアップファイルをダウンロードできなくなりました。グローバルとネームスペースの両方の閲覧者ロールを持つダッシュボードユーザーと API キーが対象です。グローバル閲覧者が `namespace` クエリパラメーターを指定する場合も含め、`GET /api/v5/data/files/:filename` は HTTP 403 を返します。閲覧者は引き続きバックアップファイルの一覧を表示できます。管理者には影響しません。

- [#19600](https://github.com/emqx/emqx/pull/19600) プロキシが相互 TLS を終端し、EMQX への接続を再暗号化するとクライアント証明書の情報が失われる問題を修正しました。リスナーで `proxy_protocol = true` を設定し、PROXY プロトコル v2 ヘッダーに SSL TLV が含まれている場合、EMQX はヘッダーからクライアント証明書の情報を読み取ります。ヘッダーに証明書情報がない場合にのみ自身の TLS セッションを参照します。以前は TLS 対応リスナーが常に自身の TLS セッションを参照していたため、5.x からアップグレードすると HAProxy が転送したクライアントのコモンネームが失われていました。

  リスナーのソケットオプションも修正しました。`v6only` と `{tune_buffer, false}` を正しく処理し、無効なソケット調整オプションは適用せずに拒否します。断片化された PROXY プロトコル v1 ヘッダーも誤って解析せずに拒否します。

- [#19694](https://github.com/emqx/emqx/pull/19694) `gun` と `cowlib` を更新し、HTTP と WebSocket の処理を強化しました。HTTP/1.1 と WebSocket の解析が厳格になり、HTTP クライアントがデフォルトでレスポンスヘッダーとフレームのサイズを制限します。古いサービスや仕様に準拠していない HTTP または WebSocket サービスとの連携が失敗する場合があるため、アップグレード後に確認してください。

  REST API はクエリパラメーターが 100 個を超えるリクエストを拒否します。生成される API 仕様にもこの上限を明記しました。

- [#19803](https://github.com/emqx/emqx/pull/19803) GCP PubSub Producer のリクエストボディがログとトレースで適切にマスクされない問題を修正しました。ボディが大きい場合、CPU とメモリの使用量が増加し、ログメッセージを整形する `ehttpc` プロセスに関する `long_schedule` や `large_heap` の警告が発生することがありました。

- [#19884](https://github.com/emqx/emqx/pull/19884) ルールエンジン SQL の `jq` 関数で、`env` と `$ENV` の評価結果が空のオブジェクトになりました。

#### MQTTプロトコルとリスナー

- [#18882](https://github.com/emqx/emqx/pull/18882) MQTTおよびゲートウェイリスナーのWebSocketメッセージサイズ制限をプロトコル制限に合わせました。

  - MQTT WebSocketリスナーでは、`websocket.max_frame_size = infinity`（デフォルト）はゾーンの `mqtt.max_packet_size` の2倍を意味します。クライアントが1つのWebSocketメッセージで複数のMQTTパケットを送信する場合は明示的な値を設定してください。
  - ゲートウェイWebSocketリスナーでは `websocket.max_frame_size` が有効になり、デフォルトは2097152（2 MiB）です。`infinity` はこのデフォルトを選択します。
  - `websocket.max_frame_size` は最大268435455まで設定可能です。

  制限はフラグメント結合後、`compress` が有効な場合は圧縮解除後のWebSocketメッセージに適用されます。制限を超えるメッセージを送信したクライアントはWebSocketステータスコード1009で切断されます。

- [#19174](https://github.com/emqx/emqx/pull/19174) `parse_unit = frame`（デフォルト）の場合、TCPおよびSSLリスナーはトランスポート層で `mqtt.max_connect_packet_size` を適用します。制限を超える最初のパケットは固定ヘッダーで拒否され、ボディはバッファリングされません。以前はトランスポートが `mqtt.max_packet_size` までバッファリングしてからチェックしていました。クライアント接続後は制限は `mqtt.max_packet_size` に戻ります。両方のデフォルトは `1MB` で、既存設定に影響ありません。`mqtt.max_packet_size` を1MB以上に設定する場合は `mqtt.max_connect_packet_size` も引き上げてください。

- [#19239](https://github.com/emqx/emqx/pull/19239) 解析不能な `Sec-WebSocket-Protocol` ヘッダーに対するWebSocketリスナーの応答を修正しました。該当リクエストはヘッダーなしのリクエストと同様に処理されます（`fail_if_no_subprotocol` 有効時は400応答、無効時はサブプロトコルなしでアップグレード）。以前はリクエストプロセスが終了し、クライアントに空の400応答が返り、ログにクラッシュレポートが記録されていました。

- [#19374](https://github.com/emqx/emqx/pull/19374) MQTT 5のセッション有効期限が0の場合に異常なWebSocket切断で保留中のWillメッセージがパブリッシュされない問題を修正しました。

- [#19511](https://github.com/emqx/emqx/pull/19511) クライアントがDISCONNECT後に同じ接続で送信するMQTTパケットの処理を修正しました。ブローカーはこれらを無視します。修正前はDISCONNECT直後のCONNECTで `session_stepdown_request_exception` エラーがログに記録され、Clean Sessionがfalseのクライアントのセッションが破棄されることがありました。

- [#19518](https://github.com/emqx/emqx/pull/19518) MQTTおよびゲートウェイリスナーのWebSocketメッセージサイズ制限を圧縮メッセージにも適用するよう強化しました。

- [#19522](https://github.com/emqx/emqx/pull/19522) メッセージキューやヒープが大きすぎるため `force_shutdown` ポリシーで切断されたクライアント接続はエラーレベルのスーパーバイザーレポートを出さなくなりました。リスナーシャットダウンカウンターは `mailbox_overflow` または `proc_heap_too_large` でカウントします。EMQXは警告レベルで切断をログに記録し続けます。

- [#19531](https://github.com/emqx/emqx/pull/19531) TLSアラートで確立済み接続が切断された場合、エラーレベルのスーパーバイザーレポートを出さなくなりました。各アラートはアラート種別名（`user_canceled` や `bad_record_mac` など）のリスナーシャットダウンカウンターを増加させ、通知レベルでログに記録されます。TLSスタックが認識しないアラートコードは `unsupported/unknown_alert` にまとめられます。以前同様のエラーレポートを出していた無効なプロキシプロトコルヘッダーなどのソケットエラーは `sock_error` として通知レベルでログに記録されます。カウンターは `emqx ctl listeners` と `emqx_client_disconnected_reason` Prometheusメトリクスで確認可能です。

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

- [#19139](https://github.com/emqx/emqx/pull/19139) クラスターリンクのヘルスチェックはリモートブローカーへの接続をエンドツーエンドで検証するようになりました。MQTT `PINGREQ` を送り、`PINGRESP` を待ちます。パケットが破棄されるリンクはプローブ応答がないとすぐに `disconnected` と報告され、バッファ内のメッセージは保持されリソースが再起動されます。リンクのメッセージ転送クライアントはクライアントキープアライブ（`keepalive`）を設定しません。

- [#19556](https://github.com/emqx/emqx/pull/19556) etcdベースのクラスターディスカバリが一時的なetcd障害を耐えられるようになりました。ノードはバックオフ付きでetcdに再接続し、接続復旧後に自身の登録キーを復元します。以前はetcdが到達不能になるとディスカバリが失敗し、etcd復旧後もノードは登録解除されたままでした。

#### データ統合

- [#18945](https://github.com/emqx/emqx/pull/18945) RocketMQアクションがブローカーに存在しないトピックを扱う際の問題を修正しました。

  トピックがネームサーバーにルートを持たず、ブローカーがトピックを自動作成しない場合（例：Alibaba Cloudの名前空間ごとにコンソールでトピックを作成する場合）、すべてのメッセージが `case_clause` エラーで破棄され、メッセージ全体がログに書き込まれていました。修正後：

  - プレースホルダーを含まないトピックを持つアクションは毎回ヘルスチェックで確認され、トピックが存在しない場合はトピック名と名前空間を含むメッセージで `disconnected` を報告し、メッセージはバッファに保持され再試行され、トピック作成後の最初のヘルスチェックで回復します。
  - プレースホルダー付きトピックが存在しないメッセージは読みやすい `topic_not_found` エラーで破棄され、ログにペイロードは含まれません。
  - 名前空間が設定されている場合、自動作成のデフォルトトピック `TBW102` は `<namespace>%TBW102` として要求されていましたが存在しないため名前空間内で自動作成できませんでした。デフォルトトピックはJavaクライアントと同様に素の名前で要求されます。

  また、プロデューサーが動作していない間に2分ごとに上がったコネクターアラームを修正しました。ネームサーバーは120秒後にアイドル接続を切断し、クライアントはヘルスチェックで一時的に `connecting` と報告することなく、すぐに再接続します。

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

- [#19117](https://github.com/emqx/emqx/pull/19117) リモートブローカーに到達できないときに `mqtt` アクションがバッファー内のメッセージを失う問題を修正しました。`ssl_closed`、`econnrefused`、キープアライブやソケットのタイムアウト、DNS エラーなどの接続障害では、クエリを `failed` として集計せず、`request_ttl` の期限までバッファーに保持して再試行します。フォールバックアクションが設定されている場合は、障害発生時ではなく期限切れ時に実行されます。

- [#19122](https://github.com/emqx/emqx/pull/19122) `mqtt` コネクターのヘルスチェックはリモートブローカーへの接続をエンドツーエンドで検証するようになりました。MQTT `PINGREQ` を送り、設定された `resource_opts.health_check_timeout` の半分の時間で `PINGRESP` を待ちます。ローカルクライアント状態のみを検査していた従来の動作から改善されました。パケットが破棄されるリモートブローカーはプローブ応答がないとすぐに `disconnected` と報告され、リソースが再作成され、アクションのバッファワーカーはメッセージをキューに保持します。クライアント自身のキープアライブ（`keepalive`）は沈黙を検知しません（従来は1～2倍のキープアライブ、デフォルト160秒）。

  コネクター状態理由はピアによる接続切断をリスナー容量問題として説明しなくなりました。

- [#19186](https://github.com/emqx/emqx/pull/19186) S3サーバーが非成功HTTPステータスでボディなし応答した場合、コネクター/アクションの状態とログにクラッシュログが出る問題を修正しました。

  ```
  2026-09-23T17:08:36.310622+00:00 [warning] msg: s3_http_request_partial_fail, pid: <0.5904.0>, reason: req_not_found, status: 307, ...
  [error] tag: ERROR, msg: resource_exception, ..., stacktrace => [{unicode,characters_to_list,[undefined],...
  ```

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

- [#19228](https://github.com/emqx/emqx/pull/19228) 一部の認証済み呼び出し元がAPIドキュメントエンドポイント（`/api-docs/swagger.json`、`/api-spec.json`、`/api-spec.md`、`/api-spec.html`、`/api-spec/:tag`）を読めなかった問題を修正しました。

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

- [#19373](https://github.com/emqx/emqx/pull/19373) ノード起動時にクラスター設定のプラグイン状態が書き換えられる問題を修正しました。以前は `etc/emqx.conf` や環境変数などで 1 つのノードにのみ設定された `plugins.states` が他の全ノードに配布されていました。また、他の全ノードが変更を適用するまで起動処理が待機するため、適用が遅れたノードがあると `starting` 状態が続く場合がありました。

- [#19391](https://github.com/emqx/emqx/pull/19391) 同じプラグインの別バージョンがロード済みでアップロード拒否された場合、ロード済みバージョンを名前で示すようエラーメッセージを改善しました。部分的なクラスタアップロード後のエラーは受け入れたノードを列挙し、クラスタ全体削除で削除可能です。

- [#19433](https://github.com/emqx/emqx/pull/19433) プラグイン設定のアップロード API（`POST /api/v5/plugins/{name}/config/upload`）とインストール API（`POST /api/v5/plugins/install`）で、所定のフォームフィールドにファイルが 1 つだけ含まれているという条件をリクエストボディが満たさない場合、HTTP 500 の代わりに HTTP 400、コード `BAD_FORM_DATA`、期待されるフォーム形式を示すメッセージを返すようにしました。

#### 運用と可観測性

- [#18886](https://github.com/emqx/emqx/pull/18886) バックアップ同期の間隔とタイムアウトの無効値を拒否し、成功したHTTP同期での誤検知TLS証明書パスエラーを抑制しました。

- [#19040](https://github.com/emqx/emqx/pull/19040) 古いEMQXバージョン（6.1以前）からのネームスペース構成インポートで、存在しないリミッター設定（`delivery_bytes`、`delivery_messages`、`subscribes`）が原因で失敗する問題を修正しました。

- [#19120](https://github.com/emqx/emqx/pull/19120) `emqx ctl conf load --merge` と `PUT /api/v5/configs?mode=merge` で省略したフィールドがデフォルト値に戻る問題を修正しました。以前は構造体の 1 フィールドのみを読み込むと他のフィールドがリセットされました。例えば、`listeners.tcp.default.tcp_options.active_n` のみを読み込むと `parse_unit`、`bind`、`acceptors`、`max_connections` が、`mqtt.max_packet_size` のみを読み込むと `mqtt.idle_timeout` と `mqtt.max_inflight` がリセットされました。現在は省略したフィールドの保存値を保持します。コネクターの `bootstrap_hosts` やスキーマレジストリエントリの `type` など保存済みの必須フィールドを再指定する必要もありません。読み込むファイルに `authorization.sources` がなければ保存済みの認可ソースを保持します。置換モードに変更はありません。

- [#19148](https://github.com/emqx/emqx/pull/19148) ライセンス期限切れアラーム（`license_expiry`）のメッセージに、期限切れ直前か期限切れ済みかと期限日を含めるようにしました。以前はアラーム名のみで、30日前警告でも期限切れと誤解されていました。アラーム詳細に `days_left` フィールドが追加され、アラームがアクティブな間は詳細とメッセージが更新され続けます。

- [#19163](https://github.com/emqx/emqx/pull/19163) `emqx ctl conf load --namespace <ns> --merge` がロードした構成をネームスペースの保存済み構成にマージするよう修正しました。以前はグローバル構成にマージされ、ネームスペースにグローバル値がコピーされることがありました。

- [#19166](https://github.com/emqx/emqx/pull/19166) クライアント接続・切断中に `emqx ctl clients stats` コマンドがエラーで停止し、部分的な CSV ファイルを残す問題を修正。

- [#19269](https://github.com/emqx/emqx/pull/19269) `emqx ctl clients list` と `emqx ctl exclusive list` の実行中にクライアントが接続、切断、サブスクリプションの解除を行っても、コマンドがエラーで停止しなくなりました。`emqx ctl clients list` は表示前に切断されたクライアントをスキップします。

- [#19430](https://github.com/emqx/emqx/pull/19430) 一部の `emqx ctl` コマンドが結果を出力した後に終了コード 1 を返し、成功しても `set -e` や `&&` を使用するシェルスクリプトが停止する問題を修正しました。`broker stats`、`broker metrics`、`vm`、`vm all`、`vm load`、`vm memory`、`vm process`、`vm io`、`vm ports`、`mnesia`、`topics show`、`subscriptions show`、`traces list`、`gateway-clients list`、`rebalance start`、`rebalance stop` は成功時に終了コード 0 を返します。監査ログでも成功時の記録レベルを `error` から `info` に変更しました。

  `emqx ctl rebalance` と `emqx ctl a2a_registry` は失敗時に終了コード 1 を返すようになりました。

- [#19441](https://github.com/emqx/emqx/pull/19441) `emqx ctl` コマンドの出力の誤りと欠落を修正しました。

  - `emqx ctl conf reload` はローカルノードで設定ルートを適用できない場合、理由、現在有効な設定、適用しようとした設定を表示します。成功時は `cluster` の代わりにノード名を表示します。

  - `emqx ctl conf load --namespace <ns> --replace` は設定ルートを適用できない場合、グローバル設定ではなく対象ネームスペースに保存された設定を表示します。

  - `emqx ctl listeners enable` は存在しないリスナーに対して `Listener not found` を表示します。

  - `emqx ctl topics show <Topic>` はトピックのルートを表示します。以前は何も表示せず終了コード 1 を返していました。

- [#19616](https://github.com/emqx/emqx/pull/19616) ライセンスが一時的に利用できないときにライセンスリソースモニターがクラッシュを繰り返す問題を修正しました。以前はチェックのたびにクラッシュして再起動し、毎回エラーが記録されていました。現在はモニターが稼働し続け、ライセンスが再び利用可能になるとライセンスアラームも動作します。

- [#19618](https://github.com/emqx/emqx/pull/19618) バックアップのエクスポート中に誤って `failed_to_read_data_file` 警告が記録される問題を修正しました。Tablestore アクションの `data_source` など、データディレクトリ名と同じ文字列で始まるだけの設定値が対象でした。問題はログのみで、エクスポートされたバックアップは正常でした。

- [#19660](https://github.com/emqx/emqx/pull/19660) `PUT /api/v5/configs?mode=merge` で `mq` ルートを部分更新する際、メッセージキューの `auto_create` 設定を省略すると `converter_crashed` エラーで失敗する問題を修正しました。

- [#19679](https://github.com/emqx/emqx/pull/19679) 実行時に設定を更新した後も `emqx ctl listeners` に変更前の WS または WSS 接続上限が表示される問題を修正しました。

- [#19689](https://github.com/emqx/emqx/pull/19689) `PUT /api/v5/configs?mode=merge` で部分更新を行うと、省略した設定によってリクエストが失敗したり保存値が上書きされたりする問題を修正しました。

  - `log { console { ... } }` のみのマージなどで `log.file` を省略すると、`converter_crashed` エラーが発生していました。`dashboard` ルートの部分マージ、InfluxDB、Elasticsearch、Datalayers コネクターの `server`、メッセージ変換操作の `key` についても同じ問題がありました。

  - TLS の `ciphers` を省略すると、設定済みの暗号スイート一覧がデフォルトに戻っていました。

  - `listeners` ルートの部分マージで、削除済みのデフォルトリスナーが復活していました。

#### 耐久ストレージ、メッセージキュー、ストリーム

- [#19008](https://github.com/emqx/emqx/pull/19008) シャードメタデータ読み取り失敗時にメッセージキューのガベージコレクションが耐久ストレージ世代を連続生成し、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

- [#19010](https://github.com/emqx/emqx/pull/19010) シャードメタデータ読み取り失敗時にストリームのガベージコレクションが耐久ストレージ世代を連続生成し、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

- [#19211](https://github.com/emqx/emqx/pull/19211) ラストバリュキューとメッセージ数・バイト数制限付き通常キューの期限切れメッセージ削除に失敗する問題を修正しました。

- [#19216](https://github.com/emqx/emqx/pull/19216) ラストバリューストリームとメッセージ数・バイト数制限付き通常ストリームの期限切れメッセージ削除に失敗する問題を修正。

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

  REST APIレスポンス、CLI出力、フックコールバック引数は変更ありません。`emqx_cm:get_chan_info/1,2`、`emqx_cm:lookup_client/1`、`emqx_mgmt:lookup_client/2`、`emqx_channel:info/1`、`emqx_connection:info/1` でテーブルを直接読み取るプラグインに返されるマップには `will_msg`、`conninfo.conn_props`、`session.subscriptions` を含まなくなりました。クライアントのサブスクリプションは `emqx_broker:subscriptions/1`、CONNECTプロパティは `client.connected` フック、単一属性は `emqx_channel:info/2` を使ってください。

- **CPUとレイテンシ**

  - [#19527](https://github.com/emqx/emqx/pull/19527) フックはメッセージ処理やクライアントライフサイクル操作中に名前で直接呼び出されます。
  - [#19516](https://github.com/emqx/emqx/pull/19516) [#19536](https://github.com/emqx/emqx/pull/19536) メトリックの更新と読み取りでルックアップ回数を削減しました。受信・送信MQTTパケットメトリックの更新は名前空間内のすべてのカウンターで参照を再利用します。
  - [#19528](https://github.com/emqx/emqx/pull/19528) `tcp_backend = socket` を設定した TCP リスナー上の接続は、平均で受信パケットあたりの受信システムコール数を削減しました。1KBまでのパケットでQoS 0の受信パケットあたりのCPU使用率が約7%低下しました。大きなパケットでは同等か低下します。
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

- [#19630](https://github.com/emqx/emqx/pull/19630) `gen_tcp` バックエンドのリスナーで、読み取りを一時停止したサブスクライバーへの QoS 0 配信が遅れる問題を修正しました。以前は読み取りを再開しても最大で `mqtt.idle_timeout`（デフォルト 15 秒）の間、配信が停止することがありました。TCP 受信バッファーが小さい場合、接続中に送信された QoS 0 メッセージの一部しか受信できないこともありました。現在は輻輳した接続の送信キューをタイマーで確認するため、読み取りの再開後すぐに配信を再開できます。

- [#19144](https://github.com/emqx/emqx/pull/19144) クライアント切断中にセッションレジストリクリーンアップが停止する問題を修正しました。切断クライアントをスキップしてクリーンアップを継続します。

- [#19316](https://github.com/emqx/emqx/pull/19316) リミッター登録が再起動やノードシャットダウン時にクリーンアップされず `persistent_term` にバケットエントリがリークする問題を修正しました。

#### ゲートウェイ

- [#19422](https://github.com/emqx/emqx/pull/19422) MQTT-SNセッション引き継ぎが混在バージョンクラスタで失敗する問題を修正しました。異なるバージョンのノードでの再接続や復帰で失敗やクラッシュが発生し、セッション再開と保留メッセージ配信が阻害されていました。

- [#19459](https://github.com/emqx/emqx/pull/19459) MQTT-SNゲートウェイで送信パケットから `DUP` と `RETAIN` フラグが欠落する問題を修正しました。クライアントは再送メッセージとサブスクライブ時の保持メッセージを識別可能になりました。

- [#19393](https://github.com/emqx/emqx/pull/19393) セッションを復帰したゲートウェイクライアントへのQoS 1/2配信でエラーログが出る問題を修正しました。メッセージキューやストリーム使用時にフックコールバック内で例外が発生していました。EMQX は例外を捕捉して `hook_callback_exception` をエラーレベルで記録していましたが、配信自体には影響しませんでした。スリープから復帰した MQTT-SN クライアントなど、セッションを再開するゲートウェイチャネルではセッションライフサイクルフックが実行されず、コールバックに必要なチャネルのメタデータが設定されていませんでした。

#### アクセス制御

- [#19282](https://github.com/emqx/emqx/pull/19282) `hostname_resolution = dynamic` のHTTP認証が `Content-Type` ヘッダー名が小文字でない応答を拒否する問題を修正しました。例えば `Content-Type: application/json` は受け入れられます。以前は `unsupported_content_type` を返し接続できませんでした。

#### データ統合

- [#19313](https://github.com/emqx/emqx/pull/19313) HTTPベースのコネクター（HTTP Server、GCP PubSub Producer、Couchbase、Snowflake）の応答待ち接続の再接続を改善しました。

  以前はリクエストタイムアウト（`resource_opts.request_ttl`）＋ `max_inactive` 経過まで再接続されませんでした。`request_ttl` が大きいと時間がかかり、`request_ttl = infinity` の場合は再接続されません。

  現在はリクエスト待ちで60秒間リクエスト送信がない場合、または `max_inactive` がそれより長い場合は `max_inactive` 後に再接続されます。デフォルトは `request_ttl` 45秒、`max_inactive` 10秒です。

  `request_ttl` が約50秒を超える設定のコネクターは動作が変わります。60秒を超える応答は再接続で中断される可能性があります。応答が60秒以上かかる場合は `max_inactive` を最長応答時間以上に設定してください。

#### 可観測性

- [#19561](https://github.com/emqx/emqx/pull/19561) ログハンドラーで `payload_encode = hidden` を設定した場合にログフォーマッターがクラッシュする問題を修正しました。以前はクラスターリンクの `recv_data` イベントの `data` など、項を含むフィールドを持つデバッグログイベントが `FORMATTER CRASH` レポートに置き換わっていました。現在はフィールドが `Encoded(hidden)=******` としてマスクされ、ログが正常に記録されます。

#### ノードとクラスタ

- [#19444](https://github.com/emqx/emqx/pull/19444) `docker run --cpus` や Kubernetes の CPU 制限など、CPU クォータ下でのErlangスケジューラー数を修正しました。

  6.3.0以降、EMQXはホストのCPUコア数分のスケジューラーを起動していましたが、コンテナが少数のコアしか使えない場合も同様でした。スケジューラーはCPUクォータを奪い合い、同じメッセージレートで約30%多くCPUを消費していました。EMQXはCPUクォータに応じたスケジューラー数を起動します。明示的に設定する場合は `node.schedulers` を使ってください。

- [#19160](https://github.com/emqx/emqx/pull/19160) コアノードがクラスターに参加またはクラスターから離脱するときに `mria` アプリケーションがクラッシュする問題を修正しました。クラスター変更時に再起動する業務アプリケーションの一覧から、`mria` が依存する `gproc` を除外しました。

  ```
  Reason: {badarg,[{ets,select,[gproc,[{{{{n,l,{mria_rlog_replica,route_shard_m,'$1'}},n},'$2','_'},[],[{{'$1','$2'}}]]],[{error_info,#{cause => id...
  ```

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

#### コア MQTT 機能

- [#18734](https://github.com/emqx/emqx/pull/18734) デフォルトの `socket` バックエンドで `tcp_options.buffer = 0` が新規接続失敗を引き起こすTCPリスナーの問題を修正しました。

  `tcp_options.active_n` は1～1000に制限され、`tcp_options.buffer` は最大MQTT固定ヘッダーサイズの5バイト以上に制限されます。すべてのリスナータイプで有効です。範囲外の値は受け入れられますが静かに調整されます。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTTおよびゲートウェイリスナーの作成で、64バイトを超える名前や制限された名前形式に合わない名前を拒否し、明確な `BAD_REQUEST` 応答を返すようにしました。既存の長い名前は編集可能です。

- [#18811](https://github.com/emqx/emqx/pull/18811) MQTT v5 クライアントがトピックエイリアスを受け付けない場合にもエイリアスを送信していた 6.3.0 のリグレッションを修正しました。`Topic Alias Maximum` プロパティを省略するか 0 に設定したクライアントが SCRAM などの拡張認証を使用すると、`Topic-Alias` プロパティを含む PUBLISH パケットを受信していました。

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

#### データ統合

- [#18763](https://github.com/emqx/emqx/pull/18763) TDengine アクションのエラー報告を修正。アクションが見つからない場合、アクション ID ではなくコネクター ID を名前に含めていました。

- [#18775](https://github.com/emqx/emqx/pull/18775) RocketMQ コネクターの `namespace` 設定フィールドを `rocketmq_namespace` に改名しました。

  旧名は引き続き受け入れられるため、既存の設定、API 呼び出し、インポート済みバックアップは変更不要です。名前の衝突を避けるための改名で、コネクター API が報告する EMQX ネームスペースと区別されます。Dashboard では API 応答や表示で `rocketmq_namespace` として表示されます。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合の SQL テンプレートレンダリングを修正しました。Doris のバッチ挿入は Doris 互換の構文とテキスト・バイナリ値のエスケープを使用し、MySQL テンプレートはエスケープされたドル記号を正しく処理します。

- [#18925](https://github.com/emqx/emqx/pull/18925) QuasarDB アクションで SQL テンプレートの検証と SQL コンテキストに応じた値のエスケープを修正しました。

- [#18941](https://github.com/emqx/emqx/pull/18941) 高負荷の書き込み時に接続と切断を繰り返す GreptimeDB コネクターを修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDB が応答しない場合のみ失敗します。

#### クラスタリング

- [#18826](https://github.com/emqx/emqx/pull/18826) バックアップインポート時に、クラスタ内のすべてのノードが同じバージョンを実行していることを確認するようにしました。

  ローリングアップグレード中にインポートすると、まだアップグレードされていないノードが異なる解釈をする呼び出しでバックアップが適用される可能性がありました。インポートは開始前に停止し、アップグレード待ちのノードを表示してクラスタを元の状態に保ちます。

- [#18862](https://github.com/emqx/emqx/pull/18862) `emqx_router_tool:scan_missing_routes/1` と `emqx_router_tool:reconcile_missing_routes/1` に渡されるオプションの検証を追加しました。

  以前は無効な `chunk` や `sleep_ms` の値がスキャンスロットリングを無効化したり、低レベルのランタイムエラーを引き起こしていました。ツールは無効な値や未知のオプションキー（例: 誤字の `chunks`）を拒否し、問題のあるオプションを特定するエラーを発生させます。

- [#18899](https://github.com/emqx/emqx/pull/18899) ローリングアップグレード中に一部ノードが 6.3.0 より前のバージョンを実行している混在クラスタで、`GET /api/v5/listeners` と `GET /api/v5/listeners_status` が `500 INTERNAL_ERROR` を返す回帰を修正しました。

#### 耐久ストレージ

- [#18822](https://github.com/emqx/emqx/pull/18822) ノード再起動やリーダーシップ変更後に Durable Storage シャードが回復できない稀な問題を修正しました。EMQX は追加の一時的な DS Raft リーダーシップエラーを再試行可能とみなし、不完全な RocksDB スキーマ初期化がシャードの回復を妨げなくなりました。

#### ゲートウェイ

- [#18755](https://github.com/emqx/emqx/pull/18755) ダッシュボードから既存の NATS ゲートウェイ設定を保存すると、フォームに表示されるマスク済みの認証情報で置き換わり、NATS クライアントの認証に失敗する問題を修正しました。

  認証情報は、認証設定を変更せずに他のゲートウェイ設定を更新する場合に保持されます。

  NATS ゲートウェイの認証設定は、重複する認証方法や認証情報エントリ（重複する NKeys や JWT アカウントエントリを含む）を拒否し、あいまいな認証動作を防止します。

- [#18776](https://github.com/emqx/emqx/pull/18776) MQTT-SN は、スリーピングクライアントのスリープ期間が切れたときに設定された Will メッセージをパブリッシュし、クライアントが正常に切断した場合は Will メッセージをパブリッシュしなくなりました。

- [#18842](https://github.com/emqx/emqx/pull/18842) ゲートウェイプロトコルはクライアント ID オーバーライドをサポートしません。ゲートウェイ接続は認証バックエンドから返された `clientid_override` 値を無視し、警告をログに記録します。

  ゲートウェイ接続のマウントポイントテンプレートは、認証結果がマージされた後の共有ゲートウェイ認証フローで評価されます。

- [#18855](https://github.com/emqx/emqx/pull/18855) クライアント証明書で認証された DTLS クライアントの MQTT-SN セッションウェイクアップ認可を修正しました。証明書に紐づくセッションは、同じピア証明書を提示した場合にのみ新しい関連付けから再開可能です。証明書なし、異なる証明書、または再発行された証明書でのウェイクアップは拒否されます。

  証明書なしの平文 UDP および DTLS クライアントは、従来の ClientId のみの PINGREQ ウェイクアップ動作を維持します。

#### プラグイン

- [#18891](https://github.com/emqx/emqx/pull/18891) EMQX 6.x で Sync Request プラグインのインストールと起動が `missing_i18n_ref` エラーで失敗する問題を修正しました。プラグインは正常に起動し、API エンドポイントが利用可能になりました。

#### 可観測性

- [#18664](https://github.com/emqx/emqx/pull/18664) ネームスペース付きリクエストの監査ログに対象ネームスペースを記録。以前は異なるネームスペースの同名トピックメトリクスコレクションのリセットが区別できませんでした。クエリパラメータも記録されます。

- [#18677](https://github.com/emqx/emqx/pull/18677) データバックアップリクエストの監査ログに対象ネームスペースを記録。以前は異なるネームスペースのバックアップ操作が区別できませんでした。クエリパラメータも記録されます。

- [#18678](https://github.com/emqx/emqx/pull/18678) A2A レジストリリクエストの監査ログに対象ネームスペースを記録。以前は異なるネームスペースのエージェントカード操作が区別できませんでした。クエリパラメータも記録されます。

- [#18684](https://github.com/emqx/emqx/pull/18684) OpenTelemetry トレース有効時に MQTT 5 クライアントの CONNECT パケットに Will User-Property が含まれる場合の接続クラッシュを修正。

- [#18686](https://github.com/emqx/emqx/pull/18686) 認可、認証、コネクター、ブリッジ、ルールエンジン、トレースリクエストの監査ログに対象ネームスペースを記録。以前はネームスペース間で区別できませんでした。クエリパラメータも記録されます。

- [#18754](https://github.com/emqx/emqx/pull/18754) ヘルプのみを表示する CLI コマンドで監査ログを作成しないようにしました。

  例: `emqx ctl api_keys` はサブコマンドなしで使用すると使用法を表示しますが、以前は空引数で操作が行われたように監査ログが記録されていました。実際に操作を行うコマンドは監査されます。

- [#18853](https://github.com/emqx/emqx/pull/18853) SSO MFA 設定・検証認証情報が監査ログにマスクされずに保存される問題を修正。

  SSO MFA リクエストボディは `username` と `backend` のみ監査記録に残し、一時トークン、TOTP コード、未知の認証情報フィールドは監査ファイル・監査 DB に書き込む前にマスクされます。

- [#18961](https://github.com/emqx/emqx/pull/18961) `emqx ctl plugins ...` コマンドの監査ログで全引数が `******` でマスクされるリグレッションを修正。`plugins` 引数は機密情報でないためそのまま記録します。`plugins install --cluster` オプションは CLI リファクタリングで誤って削除されていたため復活しました。

#### 管理

- [#18600](https://github.com/emqx/emqx/pull/18600) Durable セッション有効時のクライアントリスト API フィルタリングを修正。

  `GET /api/v5/clients` は切断済み durable セッションをすべて結果に追加しており、`conn_state`, `username`, `clientid` などのクエリフィルターを無視していました。例: `conn_state=connected` でも切断済み durable セッションを返していました。現在は切断済み durable セッションにもフィルターが適用されます。

  フィルター適用時に切断済み durable セッションが存在するとき、レスポンスは誤った数を返す代わりに `meta.count` フィールドを省略します。`conn_state=connected` フィルター時は正確な `meta.count` を返します。

- [#18666](https://github.com/emqx/emqx/pull/18666) `GET /api/v5/topics` は durable 共有サブスクリプションの完全な共有トピック（例: `$share/group/a/1`）を返すようになりました。

  以前はトピックのみ（例: `a/1`）を返しており、通常の durable サブスクリプションと区別できませんでした。

- [#18817](https://github.com/emqx/emqx/pull/18817) リクエストボディに `enable` フィールドがない場合、`PUT /api/v5/telemetry/status` が Erlang スタックトレース付きで `500 INTERNAL_ERROR` を返す問題を修正。

  現在は検証メッセージ付きで `400 BAD_REQUEST` を返します。API ドキュメントは `enable` を必須とし、デフォルト値を表示しません。エンドポイントは以前からデフォルトを適用していません。

- [#18859](https://github.com/emqx/emqx/pull/18859) 設定更新時に HTTP ヘッダー名の大文字小文字だけを変更すると保存済み値が消える問題を修正。

- [#18860](https://github.com/emqx/emqx/pull/18860) クライアントメッセージページネーションで最終ページに継続位置を返す問題を修正。

  `GET /clients/{clientid}/mqueue_messages` と `GET /clients/{clientid}/inflight_messages` は、メッセージがなくなると `meta.position` に `end_of_data` を返し、API クライアントは追加の空ページをリクエストせずに停止できます。

#### デプロイメントとセキュリティ

- [#18836](https://github.com/emqx/emqx/pull/18836) クラスター設定同期のデバッグログに成功した設定変更結果を含めるのをやめました。

  結果には HTTP 認証ヘッダーのテンプレートなどのコンパイル済みランタイム状態が含まれ、ログのマスク対象外の秘密情報を含んでいました。

## 6.3.0

*リリース日: 2026-09-03*

EMQX 6.3.0 へのアップグレード前に破壊的変更と既知の問題を必ずご確認ください。

### 強化点

#### コア MQTT 機能

- [#16694](https://github.com/emqx/emqx/pull/16694) QUIC 接続からピア証明書を抽出する機能を追加し、QUIC mTLS リスナーで `peer_cert_as_username` を有効にできるようにしました。

- [#17307](https://github.com/emqx/emqx/pull/17307) リスナーの SUBSCRIBE パケットに対するクライアント単位レートリミッターを追加。デフォルトは無効。有限レート設定時、制限超過パケットは Quota Exceeded 理由コード付き SUBACK で応答し処理しません。ネームスペースごとに独立したレートを設定でき、リスナーレベルのレートを上書きします。

- [#17546](https://github.com/emqx/emqx/pull/17546) [#18477](https://github.com/emqx/emqx/pull/18477) MQTT 5.0 クライアントが `Session-Expiry-Interval` プロパティで要求できるセッション有効期限の上限を設定する `mqtt.max_session_expiry_interval` を追加。クライアントが上限を超える値を要求した場合、サーバーは黙って制限値に丸めて CONNACK に反映します。デフォルトは `infinity`（制限なし）で従来動作を維持。`mqtt.session_expiry_interval` が適用される MQTT 3.1.1/3.1 クライアントには影響ありません。

  この制限は DISCONNECT パケットのセッション有効期限にも適用され、クライアントが切断時に期限を延長できなくなります。

- [#17603](https://github.com/emqx/emqx/pull/17603) TLS クライアント証明書の Subject Alternative Name を MQTT クライアント属性に抽出する機能を追加。`mqtt.client_attrs_init` で `cert_san.dns`、`cert_san.ip`、`cert_san.email`、`cert_san.uri` を使用可能。

- [#17854](https://github.com/emqx/emqx/pull/17854) MQTT TCP リスナーのデフォルト `tcp_backend` を `socket` に変更し、メッセージレイテンシとリソース使用を改善。`tcp_backend = gen_tcp` で従来のバックエンドも利用可能。

- [#17870](https://github.com/emqx/emqx/pull/17870) 遅いまたは混雑したサブスクライバー向けのインメモリセッション配信動作を改善。

  - EMQX は接続送信キューの混雑を追跡し、必要に応じて QoS 0 配信をセッションメッセージキュー経由に切り替えます。
  - セッションメッセージキューは容量到達時に古い QoS 0 メッセージを優先的に削除し、QoS 1/2 配信の進行を助けます。
  - 配信レート制限到達時の配信順序を修正し、後続メッセージが先行キューイングメッセージを追い越さないようにしました。
  - ソケットバック接続の `send_timeout` 処理を改善し、ソケットキューがウォーターマークを超えた後にのみタイムアウトを設定します。

#### アクセス制御

- [#17145](https://github.com/emqx/emqx/pull/17145) 認可ソースが Variform ベースの前提条件をサポート。前提条件が `true` の場合にのみ認可ソースが呼び出され、クライアント属性、アクション、トピックなどのコンテキストに応じて異なる認可バックエンドを選択可能。

- [#17487](https://github.com/emqx/emqx/pull/17487) Dashboard 管理者パスワードと API キー秘密のハッシュ強化。

  Dashboard 管理者パスワードは PBKDF2-HMAC-SHA256（60万回反復）と16バイトランダムソルトでハッシュ。API キー秘密は同じ自己記述形式で16バイトランダムソルトを使い反復なし。従来の単一 SHA-256 + 2バイトソルト方式は両者で置き換え。

  既存ハッシュは認証に使用可能。ユーザーがパスワードを変更するか API キーを再作成すると新形式に書き換え。

- [#17671](https://github.com/emqx/emqx/pull/17671) 認証・認可拒否ログにバックエンド識別情報を追加。

  認証拒否時は拒否を出した認証器 ID とプロバイダーを警告ログで出力。認可拒否時は認可ソース種別、モジュール、トピック、アクションを警告ログで出力（従来はクライアントトレースでのみ可視）。

  複数認証器や認可ソースがある環境で、クライアントトレースなしにどのバックエンドが決定を出したか判別可能。新ログは認証器・認可ソースごとにスロットリング。

- [#18130](https://github.com/emqx/emqx/pull/18130) HTTP 認証器・認可器の URL ホストにテンプレート変数をサポート。例: `https://${client_attrs.tns}.auth.example.com/authn`。外部ルーティング層なしでテナント別認証・認可エンドポイントを実現。

  `hostname_resolution` 設定でホストの扱いを制御。デフォルト `static` は従来動作で、設定時に固定ホスト名を解決し接続プールを作成。`dynamic`（テンプレートホスト時必須）は毎リクエストでホスト名を解決し、リクエストごとに接続を作成。TLS オプションを適用。`pool_size` はアイドル接続数上限。パイプラインは無効。

  テンプレートホストの場合、`allowed_hosts` 設定に許可ホスト名リスト（完全一致または `*.suffix` ワイルドカード）を指定。レンダリング結果がリスト外ならリクエストを送らずチェック失敗。リテラルホストは従来通り接続プールを利用。

- [#18239](https://github.com/emqx/emqx/pull/18239) [#18371](https://github.com/emqx/emqx/pull/18371) フラッピング検出がクライアント ID に加え、ユーザー名と接続元 IP アドレスにも対応。

  各次元は独自の検出ウィンドウ、接続試行閾値、禁止期間を持ち、`flapping_detect.by_clientid`、`flapping_detect.by_username`、`flapping_detect.by_peerhost` で設定（ユーザー名・IP 検出はデフォルト無効）。従来の `flapping_detect` 直下の `enable`、`window_time`、`max_count`、`ban_time` は非推奨ですが、引き続き受け入れられ、`by_clientid` に自動的にマッピングされます。検出期間内にユーザー名または送信元 IP アドレスが閾値を超えると、認証前に新規接続を一時的に拒否します。既存の接続には影響しません。禁止エントリは自動的に期限切れになり、 `/banned` REST API で確認・削除可能。エントリはタイプ（`as` が `clientid`、`username`、`peerhost`）と検出元（`by` が `flapping detector`）を持ち、タイプでフィルター可能。

  ゾーン・次元ごとにカウンターを分離し、異なる検出ウィンドウのゾーン間でカウンターが破棄されません。

  新メトリクス: `flapping.detected.clientid`、`flapping.detected.username`、`flapping.detected.peerhost`（次元別フラッピングトリガー数）、`client.banned`（禁止エントリによる接続拒否数）。

#### マルチテナンシー

- [#17454](https://github.com/emqx/emqx/pull/17454) `/api/v5/prometheus/data_integration` の Prometheus データをリクエスト元のアクターのネームスペースに限定。グローバル管理者は全ネームスペースのデータを閲覧・フィルタ可能。

#### データ統合

- [#17129](https://github.com/emqx/emqx/pull/17129) GCP ベースコネクター（GCP PubSub Producer、Consumer、BigQuery）にアタッチドサービスアカウント認証を追加。GCP VM にサービスアカウントがアタッチされている場合、内部メタデータエンドポイントからトークンを取得可能。

- [#17222](https://github.com/emqx/emqx/pull/17222) Bigtable へのデータ追加をサポートするデータ統合を追加。

- [#17547](https://github.com/emqx/emqx/pull/17547) Kafka Producer/Consumer コネクターに AWS IAM Roles Anywhere を追加。認証ヘルパープロセスの HTTP エンドポイントを設定可能。

  認証ヘルパープロセスは EMQX からアクセス可能で稼働している必要があります。詳細は [AWS IAM Roles Anywhere credential helper documentation](https://docs.aws.amazon.com/rolesanywhere/latest/userguide/credential-helper.html#credential-helper-serve) を参照。

- [#17783](https://github.com/emqx/emqx/pull/17783) PostgreSQL 系コネクターに `application_name` オプションを追加。デフォルトは `emqx`。PostgreSQL のアクティビティビューやログでコネクターセッションを識別可能。

- [#18119](https://github.com/emqx/emqx/pull/18119) Disk Log コネクターに時間ベースのファイルローテーションを追加。

  新しいオプション `rotation` を追加:

  - `rotation.period`: `none`（デフォルト）、`day`、`hour`。`day` または `hour` 設定時は期間境界で別ログセットを開始し、ファイル名に期間の日付スタンプ（`YYYYMMDDHH`）を付与（`mqtt-trace.log` の日次ローテーションの例: `mqtt-trace-2026062400.log.1`）。サイズベースのローテーション（`max_file_size` と `max_file_number`）は期間内で適用。
  - `rotation.retention_period`: 過去期間のファイル保持期間（例: `30d`）。期間外ファイルは期間ローテーションごとに自動削除。デフォルトは `infinity`。
  - `rotation.timezone`: 期間境界のタイムゾーン。`UTC`（デフォルト）、`local`、`+02:00` などの固定オフセット。

  デフォルト動作（`rotation` 未設定または `rotation.period = none`）は変更なし。

- [#18319](https://github.com/emqx/emqx/pull/18319) BigQuery アクションにアクション固有のプロジェクト ID 指定を追加。

- [#18624](https://github.com/emqx/emqx/pull/18624) `emqx ctl actions show` と `emqx ctl actions status` コマンドを追加。ローカルノードのアクションステータスを JSON で表示。REST API 認証やネットワーク呼び出し不要。

  `status` は `{"<type>:<name>": "<status>"}` の JSON 配列をコンパクトに表示。`show` は `GET /api/v5/actions/{id}` と同様の情報を表示（コネクター秘密はマスク）。両コマンドは `--name <type:name>` でアクション選択、`--ns <namespace>` でネームスペース選択可能。デフォルトはグローバルネームスペースの全アクション。

  ローカルノードの準備状況確認に適します。クラスタ集約された REST API の `status` フィールドはローカルノードの準備状況を示しません。

#### 可観測性

- [#17493](https://github.com/emqx/emqx/pull/17493) セッションバッファのオブザーバビリティを追加。クライアント API は `total_payload_bytes` を報告し、`sysmon.session.total_payload_bytes_high_watermark` はペイロードバイト閾値超過セッションで警告を抑制付きで発行。`emqx ctl session-top` はクラスタートップセッションを `total_payload_bytes` または `mqueue_length` でエクスポート可能。

- [#17582](https://github.com/emqx/emqx/pull/17582) Prometheus メトリック収集を `prometheus.erl` 6.1.2 に更新し、パフォーマンスとスケーラビリティを改善。

  `vm_dist`、`vm_statistics`、`vm_system_info`、`vm_memory` コレクターはデフォルトで有効。廃止された `emqx_vm_process_messages_in_queues` メトリックは Prometheus 出力から削除。

- [#17607](https://github.com/emqx/emqx/pull/17607) [#17998](https://github.com/emqx/emqx/pull/17998) 名前付きコレクション、ワイルドカードトピックフィルター、ネームスペース所有権、REST CRUD、Prometheus スクレイプエンドポイントを備えた v2 トピックメトリクスを追加。

  - `/api/v5/mqtt/topic_metrics2/:name` でユーザー指定名（`my-pressure`、`vehicle-events` など）のトピックメトリクスコレクションを登録可能。ワイルドカード（例: `t/#`, `sensor/+/temp`）をトピックフィルターに使用可能。1つのパブリッシュメッセージが複数コレクションにマッチ可能。
  - コレクションはネームスペーススコープ。ネームスペース管理者が作成したコレクションは `client_attrs.tns` が一致するパブリッシャーのみカウント。グローバル管理者が作成したコレクションは全パブリッシャーをカウント。ネームスペース管理者は自分のコレクションのみ閲覧・変更可能。グローバル管理者は `ns` クエリパラメータで個別コレクションにアクセス可能（`GET`、`DELETE`、`PUT .../reset`）。名前空間外の `ns` 指定は `403 Forbidden`。`ns` 省略時はアクター自身のネームスペース。
  - カウンターは `/api/v5/prometheus/topic_metrics` で Prometheus 形式で公開。ラベルは `name`、`topic_filter`、`namespace`。レートは Prometheus の `rate()` で計算可能。
  - v1 API（`/api/v5/mqtt/topic_metrics` と `/api/v5/mqtt/topic_metrics/:topic`）は変更なく動作継続。Swagger 仕様で非推奨とされ、統合は v2 を推奨。

- [#18148](https://github.com/emqx/emqx/pull/18148) OpenTelemetry 経由の Dynatrace 統合を追加。対応信号はトレースとログ。OAuth2 トークンで認証。

#### デプロイメントとセキュリティ

- [#17381](https://github.com/emqx/emqx/pull/17381) OpenAPI 仕様エンドポイントをデフォルトで認証必須に。対象は `GET /api-docs/swagger.json`、`GET /api-spec.json`、`GET /api-spec.md`、`GET /api-spec/:tag[/:name]`。

  未認証リクエストは 401 を返し、`WWW-Authenticate` ヘッダーと最小限の有効な OpenAPI ドキュメント（または Markdown）を返します。ドキュメントにはサポートされるセキュリティスキームと公開ブートストラップエンドポイント（`POST /api/v5/login`、`GET /api/v5/status`）が含まれ、Dashboard の匿名アクセスでの API 表示を制限しつつ認証方法を案内します。

  Dashboard の `api-spec.html` エクスプローラーは匿名で読み込み、既存のセッション Cookie またはトークンで仕様を取得します。

- [#17407](https://github.com/emqx/emqx/pull/17407) [#17808](https://github.com/emqx/emqx/pull/17808) Feature Gates を追加。

  `EMQX_FEATURES` 環境変数で起動時に利用する機能セットを制限可能。無効なプリセットや機能名はノード起動を阻止。依存機能は自動有効化。

  プリセット:

  - `FULL`: デフォルト。全機能を有効化。
  - `ESSENTIAL`: 最小機能セット。コア MQTT ブローカーと認証・認可のみ。

  カスタムリストで選択可能な機能:

  - `dashboard`: Dashboard UI（SSO、RBAC含む）、REST API
  - `data_integration`: コネクター、アクション、ソース、ルールエンジン
  - `message_transformation`: メッセージ変換
  - `schema_validation`: スキーマ検証
  - `schema_registry`: スキーマレジストリ
  - `gateways`: ゲートウェイプロトコル
  - `cluster_link`: クラスターリンク
  - `multi_tenancy`: マルチテナンシーとネームスペース
  - `ai`: AI 機能（A2A レジストリ、AI 補完）
  - `metrics`: Prometheus メトリックエクスポート
  - `mqtt_extensions`: MQTT 拡張（遅延パブリッシュ、トピック書き換え、自動サブスクライブ、遅延サブスクリプション、メッセージキュー、ストリーム）
  - `plugins`: サードパーティプラグイン管理フレームワーク
  - `file_transfer`: MQTT ファイル転送拡張
  - `exhook`: 外部 gRPC フック
  - `opentelemetry`: OpenTelemetry エクスポーター

  自動有効化される依存関係:

  | 機能 | 自動有効化される依存機能 |
  | --- | --- |
  | `data_integration` | `schema_registry` |
  | `message_transformation` | `schema_registry` |
  | `schema_validation` | `schema_registry` |
  | `ai` | `schema_registry` |
  | `metrics` | `dashboard` |
  | `opentelemetry` | `dashboard` |

  他の機能に依存関係はありません。

- [#17768](https://github.com/emqx/emqx/pull/17768) `file://` URL 形式で `node.cookie` をファイルから読み込む機能を追加。

  オペレーターは `node.cookie = "file:///path/to/cookie"`（または環境変数 `EMQX_NODE__COOKIE` に `file://` URL）を設定可能。クラスター秘密を設定ファイルに平文で保存せずに済みます。参照先は通常ファイルまたは FIFO（名前付きパイプ）で、ノード起動時に一度読み込みます。FIFO 使用時は起動時にオーケストレーターが書き込む必要があります。`emqx ctl` などのコマンドは既存ノードからクッキーを取得するため、ファイルを再読み込みしません。

  解決されたクッキーは Erlang VM に直接渡され、`data/configs/vm.*.args` に書き込まれなくなり、起動時のディスクへの秘密保存を防止します。

- [#17803](https://github.com/emqx/emqx/pull/17803) `EMQX_FEATURES=ESSENTIAL` で起動した場合、Erlang コード読み込みモードをデフォルトで `interactive` に変更。無効化された機能の `.beam` ファイルは起動時に全て読み込まれず、必要時にオンデマンドで読み込まれます。これにより、ESSENTIAL モードのノードの常駐メモリフットプリントが大幅に削減されます。`CODE_LOADING_MODE` で上書き可能。

- [#18451](https://github.com/emqx/emqx/pull/18451) 起動時環境変数を `etc/emqx.env`（RPM/DEB は `/etc/emqx/emqx.env`、Docker は `/opt/emqx/etc/emqx.env`）から読み込む機能を追加。

  ファイルには `EMQX_FEATURES` と `EMQX_SECURITY_PROFILE` のデフォルトコメントと説明が含まれます。`emqx.conf` 解析前に読み込まれるため、`emqx.conf` 内で設定できません。`emqx` コマンドは毎回このファイルをソースし、サービス起動、フォアグラウンド起動、`emqx ctl` で同じ値を使用します。パッケージアップグレードで編集内容は維持されます。

- [#18452](https://github.com/emqx/emqx/pull/18452) `GET /nodes` と `GET /nodes/{node}` のノード情報に `security_profile` と `feature_preset` を追加。

  `security_profile` は `legacy` または `hardened`。`feature_preset` は `full`、`essential`、`custom`。ノード起動時に固定され、クラスター内で異なる設定のノードがある場合に一覧で確認可能。停止ノードはこれらのフィールドを返しません。

- [#18453](https://github.com/emqx/emqx/pull/18453) `security_profile_divergence` アラームを追加。

  `hardened` セキュリティプロファイル（`EMQX_SECURITY_PROFILE`）のノードはクラスター内の他ノードのプロファイルを定期チェックし、`legacy` プロファイルのノードがある場合にアラームを発報。`legacy` ノードはチェックしません。古い EMQX リリースは `legacy` とみなします。アラームメッセージに `legacy` ノード名を含み、アラーム詳細はアラーム中のノードリストを保持。すべてのノードが `hardened` になるか最後の `legacy` ノードが離脱するとアラームは自動解除。

  ローリングアップグレード中は一時的に発生する想定。長期間アクティブな場合は新しい `EMQX_SECURITY_PROFILE` の値で再起動されていないノードが存在します。

- [#18471](https://github.com/emqx/emqx/pull/18471) `node_dump` 診断スクリプトに起動時環境ファイル `etc/emqx.env` の `EMQX_FEATURES` と `EMQX_SECURITY_PROFILE` 設定を追加（ファイルが存在する場合）。他の変数は収集しません。

- [#18557](https://github.com/emqx/emqx/pull/18557) [#18609](https://github.com/emqx/emqx/pull/18609) `node.default_listener_address` 設定を追加。MQTT リスナー、ゲートウェイリスナー、Dashboard HTTP リスナーの `bind` に明示的なアドレスがない場合（例：`bind = 1883`）のバインドアドレスを指定可能。値は `loopback`（127.0.0.1）、`nodename`（Erlang ノード名のホスト部のアドレス）、`all`（0.0.0.0）、IPv4/IPv6 リテラルアドレス、または起動時に解決するホスト名。未設定時はセキュリティプロファイルが従来通り決定。明示的な `IP:port` バインドが優先。

  公式 Docker イメージは `EMQX_NODE__DEFAULT_LISTENER_ADDRESS=all` を設定し、セキュリティプロファイルに関係なくデフォルトリスナーがコンテナ公開ポート経由で到達可能。

  リスナービューは `resolved_address` を追加し、ノード上で実際にバインドされた IP アドレスを表示。`bind` は設定値（ポート含む）を表示し続け、`resolved_address` はセキュリティプロファイルや `node.default_listener_address` 適用後の IP アドレス（ポート除く）を表示。`resolved_address_from` は値の由来を示す。

  両フィールドはノードローカル。`GET /api/v5/listeners/:id` はリクエスト処理ノードの値を返し、`GET /api/v5/listeners` はノードごとに `node_status` 配下で返す。同一クラスター内でノードごとに異なる値になる場合があります（例: `node.default_listener_address=nodename`）。

  `emqx ctl listeners` は既存の `listen_on` と並べて両フィールドを表示。

- [#18628](https://github.com/emqx/emqx/pull/18628) データバックアップのエクスポートにエクスポート元ノードのセキュリティプロファイルを記録。

  `legacy` プロファイルでエクスポートされたバックアップを `hardened` プロファイルのノードに復元すると、以下の動作差異が発生する可能性があります：

  - MQTT、ゲートウェイ、Dashboard HTTP リスナーの裸ポートバインドが全インターフェースからループバックに変わる
  - 空または無効化された認証チェーンが全クライアント拒否に変わる
  - 復元された Dashboard アカウントはデフォルトパスワードでログイン不可になる
  - 以前は無視されていた認証・認可バックエンド失敗が操作拒否になる

  このようなバックアップの復元には CLI フラグ `--allow-security-profile-mismatch` または API パラメータ `allow_security_profile_mismatch` が必要で、オペレーターが差異を確認可能に。変更前のバックアップは `legacy` と同等に扱われます。`legacy` ノードへの復元は影響なし。

#### プラグイン

- [#18455](https://github.com/emqx/emqx/pull/18455) `hardened` セキュリティプロファイル下で `emqx ctl plugins allow <Name-Vsn>` は `sha256:<hex>` 引数を必須化。プラグインパッケージを指定された SHA-256 ダイジェストに紐付け、バイトが一致しないアップロードは拒否。引数なしは拒否し、必要なコマンドを表示。クラスターピアから送られたダイジェストなしの許可も拒否。

  `legacy` プロファイルは変更なしで引数は任意。

#### パッケージング

- [#17335](https://github.com/emqx/emqx/pull/17335) RPM/DEB インストール後に `/opt/emqx` ディレクトリを作成し、パッケージで使用される散在する FHS パスを指す便利なシンボリックリンク（`bin`、`data`、`etc`、`lib`、`log`、`plugins`、`releases`、`erts-*`）を配置。オペレーターは公式 Docker イメージと同じ `/opt/emqx/...` パスを使用可能。

#### パフォーマンス

- [#17583](https://github.com/emqx/emqx/pull/17583) JSON エンコード・デコードのパフォーマンスを改善。

  Erlang/OTP 標準に準拠した浮動小数点数のフォーマットに変更され、以前と若干異なる場合があります（例: 科学記数法の使用開始が早くなる）。

- [#18033](https://github.com/emqx/emqx/pull/18033) ESSENTIAL 機能モード（および Dashboard/管理クライアントの client-info API 無効時）で、`GET /clients` エンドポイントのみに利用される接続ごとの統計報告を停止し、高接続数時のオーバーヘッドを削減。

- [#18424](https://github.com/emqx/emqx/pull/18424) プラグイン設定スキーマ（`config_schema.avsc`）をプラグイン設定検証時に毎回インストール済みプラグインパッケージから読み込み、メモリに保持しなくなりました。

  インストール済みプラグインのスキーマファイルが欠落または読み込み不可の場合は設定検証でファイルエラーを報告。

- [#18688](https://github.com/emqx/emqx/pull/18688) ダーティ I/O スケジューラースレッド数（`+SDio`）を `node.dirty_io_schedulers` で設定可能に。デフォルト `auto` は `node.schedulers` が2以上のノードで従来の8、2以下の小規模ノード（例: 2 vCPU コンテナ）で4を使用。小規模ノードの起動時メモリフットプリントを削減しつつ、ブロッキング I/O オーバーラップに十分なスレッド数を確保。

### バグ修正

#### コア MQTT 機能

- [#18010](https://github.com/emqx/emqx/pull/18010) クライアントから送信された不正な MQTT パケットをブローカーエラーとしてログに記録しなくなりました。

  不正入力はリスナーの接続シャットダウンカウンターにカウントされ、ポートスキャンやプロトコルファザー、誤動作クライアントのアラートノイズを削減。パケット固有の詳細を持つ解析エラーは単一の `frame_error` カウンターを共有し、新規カウンター名を生成しません。

  解析エラーの詳細（問題のバイト列など）はトレースで報告されます。クライアント ID、IP アドレス、トピックでトレースを開始して確認可能。

- [#18027](https://github.com/emqx/emqx/pull/18027) 共有サブスクリプションが無効な場合、共有サブスクライブを試みるクライアントを切断するように共有サブスクリプション処理を変更。

  `mqtt.shared_subscription = false` でクライアントが `$share/...` または `$queue/...` を含む SUBSCRIBE を送信すると、MQTT 仕様に従い接続を閉じます。MQTT 5.0 クライアントには理由コード `0x9E`（Shared Subscriptions not supported）付き DISCONNECT パケットを送信。MQTT 3.1/3.1.1 クライアントは単に接続を閉じます。

  以前は失敗理由コード付き SUBACK を返し接続は維持されていました。

- [#18116](https://github.com/emqx/emqx/pull/18116) `strict_mode` 有効時（デフォルト）、MQTT v5 パケットで非繰り返しプロパティが複数回含まれる場合（例: CONNECT パケットに `Session-Expiry-Interval` が2つ以上）はプロトコルエラーとして拒否。最後の値を黙って使う動作から変更。繰り返し許可の `User-Property` は影響なし。

  従来の寛容な動作はリスナー設定で `strict_mode = false` により復元可能。

- [#18438](https://github.com/emqx/emqx/pull/18438) 送信パケットサイズチェックのオフバイワンを修正。

  クライアントの `Maximum Packet Size` と同じサイズのパケットは破棄され `frame_is_too_large` とログに記録されていました。MQTT 5.0 仕様では制限超過パケットのみ破棄すべきであり、同サイズは送信されます。制限未満のパケットは影響なし。

- [#18470](https://github.com/emqx/emqx/pull/18470) 元のパケットがパブリッシャー切断前に受信されていなかった場合に、再送された QoS 2 PUBLISH パケットをアックするが配信しない問題を修正。

  [#16721](https://github.com/emqx/emqx/pull/16721) で導入された QoS 2 重複処理の変更を部分的に元に戻しました。PUBREL 待ち状態が期限切れ後、再送された QoS 2 PUBLISH は新規 QoS 2 交換として扱われ、購読者に複数回配信される可能性があります。EMQX 7.0.0 以降は PUBREL 待ち状態期限切れをデフォルトで無効にし、再配信を防止予定。

- [#18487](https://github.com/emqx/emqx/pull/18487) 不明なパケット識別子を持つ PUBACK、PUBREC、PUBREL、PUBCOMP パケットのログ量を削減。これらはデバッグレベルでログされ、クライアントトレースで確認可能。

- [#18523](https://github.com/emqx/emqx/pull/18523) ノードシャットダウン時の停止順序を修正し、アプリケーション停止前に MQTT リスナーを停止。

  以前はリスナーがクライアントトラフィックを受け付け続け、パブリッシュパスのアプリケーションが停止済みであったため、ルールエンジンなどで `hook_callback_exception` エラーが多発。リスナーを先に停止することでアプリケーション停止中にトラフィック処理を防止。

  ノードはシャットダウン開始時点で `GET /status` で非稼働と報告し、ロードバランサーが新規接続を停止。

- [#18585](https://github.com/emqx/emqx/pull/18585) MQTT 仕様に従い、同一クライアント ID で新接続がセッションを引き継がない場合は古いセッションを終了するように修正。

  MQTT 5.0 クライアントの Session Expiry Interval 0、MQTT 3.1.1 クライアントの Clean Session 1 が対象。以前は新接続が古いセッションのサブスクリプションやキューイングメッセージを引き継ぎ、Will Delay Interval > 0 の遺言メッセージが黙って破棄されていました。現在は新接続が新規セッション（CONNACK Session Present 0）を開始し、古い接続は理由コード 0x8E（Session taken over）付き DISCONNECT を受け、遺言メッセージがあればテイクオーバー時にパブリッシュされます。

#### アクセス制御

- [#18246](https://github.com/emqx/emqx/pull/18246) ハードニングセキュリティプロファイルで遅延メッセージ認可を追加。

  - 遅延メッセージは再生時に再認可されます。MQTT とゲートウェイクライアントの遅延メッセージは制限付き認可コンテキストを持ち、現在のパブリッシュ認可ルールと禁止レコードをチェック。スケジュール時に認可済みでも再生時に破棄される場合があります。
  - ハードニングプロファイルでは、アップグレード前に作成された認可コンテキストを持たない保留遅延メッセージは再生時に破棄されます。レガシープロファイルは再生します。
  - 複数ゲートウェイでのマウントポイント処理を修正。ゲートウェイは論理トピック（マウント解除済み）を認可に渡します。`authorization.include_mountpoint = false` なら論理トピックをチェック。`true` なら認可チェック前にマウントポイントを1回適用。パブリッシュ・サブスクライブ時は常にマウントポイントを1回適用。
  - GBT 32960、JT/T 808、LwM2M、NATS、STOMP ゲートウェイはマウント済みトピックをパブリッシュ認可に渡さなくなりました。`authorization.include_mountpoint = true` の場合に重複マウントによる認可チェックを防止。
  - GBT 32960 の `dnstream`、JT/T 808 の `proto.dn_topic`、LwM2M のコマンド自動サブスクライブは認可前にマウントポイントを適用しません。
  - JT/T 808 の `proto.up_topic` と `proto.dn_topic` はゲートウェイマウントポイント相対に変更。デフォルトは `jt808/${clientid}/${phone}/up` と `jt808/${clientid}/${phone}/dn` から `${phone}/up` と `${phone}/dn` に変更。
  - MQTT-SN のアイドル QoS -1 パブリッシュと遺言メッセージは設定されたマウントポイントを適用。以前は適用されていませんでした。
  - NATS パブリッシュ認可は NATS サブジェクトから変換した MQTT トピックに対してマウントポイント適用前にチェック。NATS JWT 権限と EMQX 認可はマウント済みトピックをチェックしません。
  - 遅延メッセージの重複処理を修正。ブリッジ、リテイナー、スキーマバリデーターなど他システムは遅延メッセージを再生時のみ処理。プラグインなどの直接内部パブリッシャーは遅延メッセージスケジューリングに `message.ingress` フックを呼び出す必要があります。`emqx:publish/1` 直接呼び出しや管理 API の `$delayed/...` パブリッシュはメッセージイングレスをバイパスし、遅延メッセージをスケジューリングしません。

- [#18458](https://github.com/emqx/emqx/pull/18458) `oidcc` を 3.2.3 にアップグレード。

  プロバイダー設定ワーカーがキャッシュ更新中に忙しい場合の Dashboard SSO（OIDC）ログインタイムアウト（`INTERNAL_ERROR: exit,{timeout,{gen_server,call,[...]}}`）を修正。

- [#18576](https://github.com/emqx/emqx/pull/18576) OIDC SSO 設定 API (`GET /api/v5/sso/oidc`) はクライアント JWKS 未設定時に `client_jwks` を `none` で返すように修正。CLI 出力と一致。以前は未設定でもマスクされた `******` を返していました。設定済み JWKS はマスクのまま。

- [#18580](https://github.com/emqx/emqx/pull/18580) `bin/node_dump` スクリプトが生成する `conf.hocon` ファイルで機密設定値をマスク。

  設定スキーマで機密指定された `dashboard.default_password` や `license.key` などの値は `******` として書き込み。修正前は固定のキー名リストのみマスクされ、これらは平文で書き込まれていました。

#### マルチテナンシー

- [#18423](https://github.com/emqx/emqx/pull/18423) ネームスペース管理者によるデータバックアップインポートは自身のネームスペース設定のみ適用。認証、認可、ExHook、リスナーなどのクラスタ全体設定は警告付きでスキップされ、グローバル設定に書き込まれません。

- [#18466](https://github.com/emqx/emqx/pull/18466) 特殊文字を含むネームスペース名のバックアップファイル一覧表示を修正。

  以前は `*`、`?`、`{}`、`[]` などを含むネームスペースでバックアップファイルが存在しても一覧が空でした。ネームスペース名をリテラルディレクトリ名として扱います。

- [#18539](https://github.com/emqx/emqx/pull/18539) ネームスペースが変わって再接続した永続セッションをマルチテナンシークライアント一覧が追従しない問題を修正。

  以前は `clean_start=false` で既存セッションを再開した際、`GET /api/v5/mt/ns/{ns}/client_list` で古いネームスペースにクライアントが残り、新しいネームスペースの一覧に含まれませんでした。クライアント一覧とネームスペースごとのクライアント数は常に接続時のネームスペースを反映し、永続セッション再開後にクライアントが消える問題も修正。

#### データ統合

- [#18300](https://github.com/emqx/emqx/pull/18300) コネクターの TLS 設定で証明書ファイルフィールドが空白の場合、`verify` モードに関わらず未設定として扱うようにしました。以前は `verify_peer` 設定時にクライアント証明書が空白だと検証エラーになっていましたが、クライアント証明書はピア検証で任意です。

- [#18392](https://github.com/emqx/emqx/pull/18392) 名前空間が異なる同名の集約アクション（S3、S3Tables、Azure Blob Storage、Snowflake Aggregated）が同じ作業ディレクトリを共有していた問題を修正しました。

- [#18449](https://github.com/emqx/emqx/pull/18449) PostgreSQL アクションで書き込み中に `sock_closed` エラーが発生した稀な競合状態を修正しました。EMQX はこのエラーを回復可能とみなします。

- [#18767](https://github.com/emqx/emqx/pull/18767) RocketMQ コネクターが RocketMQ インスタンスのネームスペースを EMQX ネームスペースとして誤認識していた問題を修正しました。

  RocketMQ コネクターの `namespace` 設定は RocketMQ インスタンスのネームスペースを保持しますが、コネクター API 応答では EMQX ネームスペースと同じ JSON キーで返していました。そのため Dashboard はコネクターをその名前の EMQX ネームスペースに属すると誤認し、「ネームスペース `<name>` の管理者のみ操作可能」と表示し、「管理対象ネームスペースが見つかりません」で開けませんでした。

  コネクター API 応答の `namespace` フィールドは常に EMQX ネームスペースを表し、RocketMQ インスタンスのネームスペースは含まれません。更新リクエストで RocketMQ `namespace` 設定を省略すると既存値を保持します。

#### ルールエンジン

- [#18527](https://github.com/emqx/emqx/pull/18527) スキーマ検証、メッセージ変換、ルールエンジントピックインデックステーブルが利用不可時にメッセージパブリッシュで繰り返し発生していた `badarg` エラーを修正しました。

  そのようなパブリッシュは、検証・変換・ルールマッチなしとして処理され、ブローカーはスロットルされた `topic_index_table_missing` メッセージをログに記録します。インデックステーブルは所有プロセスの再起動に耐え、アプリケーション停止時にはテーブルより先にフックが削除されるため、テーブル欠落の既知のウィンドウを除去します。

#### クラスタリング

- [#18409](https://github.com/emqx/emqx/pull/18409) 複数アドレスを持つ `server` フィールドのクラスタリンクの接続を修正しました。

  リンクはリストされたすべてのアドレスに接続し、各接続は順にアドレスを選択し接続できなければ他のアドレスにフェイルオーバーします。以前は接続できず、ノード再起動までリンクの作成・更新・削除もできませんでした。

- [#18447](https://github.com/emqx/emqx/pull/18447) ノードが他のクラスタメンバーから設定を同期した後に `base.hocon` の変更が無視される問題を修正しました。

  設定同期はピアの `base.hocon` を `cluster.hocon` に永続化しなくなり、ローカルの `base.hocon` 変更は明示的にクラスタ設定に上書きされない限り再起動後に有効になります。

- [#18537](https://github.com/emqx/emqx/pull/18537) クラスタリンクの一時的なメッセージ転送接続エラーを回復可能として分類するよう修正しました。ネットワークの一時的障害で影響を受けたメッセージは失敗としてカウントせずバッファリングして再試行します。

#### ゲートウェイ

- [#18312](https://github.com/emqx/emqx/pull/18312) コネクションモード有効な平文 CoAP UDP リスナーで、他の送信元からの拒否リクエストが後続のダウンリンクメッセージをリダイレクトする問題を修正しました。

- [#18436](https://github.com/emqx/emqx/pull/18436) NATS ゲートウェイの内部 JWT 認証でアカウント JWT の `exp`/`nbf` クレームやアカウントレベルのユーザー無効化を適用するよう修正しました。

  期限切れまたは未有効なアカウント JWT とアカウントにより無効化されたユーザー JWT は認証時に拒否されます。既存接続はユーザー JWT またはアカウント JWT の早い方の期限切れ時に切断されます。破損したリゾルバープリロード済みアカウント JWT はゲートウェイ設定検証時に拒否されます。

- [#18494](https://github.com/emqx/emqx/pull/18494) CoAP ゲートウェイクライアントが内部キープアライブチェック間隔を設定されたハートビート間隔ではなく報告していた問題を修正しました。

  ゲートウェイ API と `emqx ctl gateway-clients list coap` が秒単位の設定済みハートビート値を返します。

- [#18504](https://github.com/emqx/emqx/pull/18504) STOMP フレームのエスケープされたヘッダー文字と CRLF 行末の解析を修正しました。

  STOMP ゲートウェイは STOMP 1.2 仕様に従い、ヘッダー名と値のエスケープシーケンス `\c`、`\r`、`\n`、`\\` をデコードします。CONNECT と CONNECTED フレームは除外され、STOMP 1.0 との後方互換性のためエスケープされません。未定義のエスケープシーケンスはフレームエラーとして拒否します。

  フレームとハートビートの行末に CRLF (`\r\n`) を許容するようにしました。修正前は CRLF 行末を使うクライアントが接続できませんでした。

- [#18700](https://github.com/emqx/emqx/pull/18700) ダッシュボードから既存の NATS ゲートウェイ設定を保存すると、フォームに表示されるマスク済みの認証情報で置き換わり、NATS クライアントの認証に失敗する問題を修正しました。

  認証情報は、認証設定を変更せずに他のゲートウェイ設定を更新する場合に保持されます。

  NATS ゲートウェイの認証設定は、重複する認証方法や認証情報エントリ（重複する NKeys や JWT アカウントエントリを含む）を拒否し、あいまいな認証動作を防止します。

#### プラグイン

- [#18188](https://github.com/emqx/emqx/pull/18188) プラグインフレームワークのパッケージとランタイムの整合性チェックを強化しました。

  - オペレーターは `emqx ctl plugins install` の前に `emqx ctl plugins allow` を実行する必要があり、HTTP アップロード APIと同じ許可ゲートを強制します。
  - プラグイン API コールバックのレスポンスヘッダーは安全な許可リストに制限されます。ブラウザに影響するヘッダー（`set-cookie`、`location`、`access-control-*`、`content-security-policy`、その他認証・セキュリティポリシーヘッダー）や `x-plugin-` プレフィックスなしのカスタムヘッダーは削除されます。
  - プラグインパッケージ抽出の制限を `plugins.package_limits` 設定で追加しました。`max_package_size`（デフォルト 10MB）、`max_decompressed_size`（デフォルト 50MB）、`max_file_count`（デフォルト 10000）、`max_path_depth`（デフォルト 32）、`max_extraction_time_ms`（デフォルト `60s`、クラスタパッケージコピーの RPC タイムアウトにも使用）。これらの制限を超えるパッケージは抽出前または抽出中に拒否されます。インストールディレクトリ外にパスが抜ける tar エントリ（パストラバーサル）も拒否されます。

- [#18468](https://github.com/emqx/emqx/pull/18468) ホットアップグレード（relup）プラグインがターゲットバージョン文字列の検証とアップグレードパス互換性チェックを追加しました。互換性のないまたは不正なアップグレードパッケージは、インストール済みリリースのファイルを削除・上書きせずに拒否されます。

- [#18540](https://github.com/emqx/emqx/pull/18540) `emqx_relup` プラグインパッケージにデフォルト設定ファイル（`priv/config.hocon`）を同梱しました。プラグインインストール時の `failed_to_copy_plugin_default_hocon_config` 警告が繰り返し出る問題を修正しました。

#### ExHook

- [#18464](https://github.com/emqx/emqx/pull/18464) 設定更新中に ExHook サーバーが不健康になった際の稀なクラッシュを修正しました。マネージャーは設定済みサーバー順序を保持し、サーバー再接続中も設定変更を継続提供します。

- [#18473](https://github.com/emqx/emqx/pull/18473) コールバックサーバーが稼働していない場合の ExHook 認証・認可動作を修正しました。レガシーセキュリティプロファイルは設定済み `failed_action` を尊重し、ハードンドプロファイルはフェイルクローズのままです。

#### 可観測性

- [#17602](https://github.com/emqx/emqx/pull/17602) ロガー出力設定を設定ファイルで管理し、CLI の `emqx ctl log outputs` コマンドで設定変更が HTTP API やダッシュボードの設定と整合するようにしました。

- [#17912](https://github.com/emqx/emqx/pull/17912) OpenTelemetry W3C Baggage ヘッダー抽出のセキュリティ脆弱性を修正しました（GHSA-64w2-whjg-q7q7）。受信した `baggage` ヘッダーは 8192 バイト、180 エントリに制限され、不正なキー値ペアはクラッシュせずスキップされます。

- [#18521](https://github.com/emqx/emqx/pull/18521) 接続が強制シャットダウン制限（`force_shutdown.max_mailbox_size` または `force_shutdown.max_heap_size`）を超えた際のシャットダウン報告に識別ラベル（`label`）を追加しました。

  確立済み接続はクライアント ID を、CONNECT 完了前にシャットダウンした接続はリスナー名とピアアドレスを保持します。以前は制限値と計測値のみで、影響を受けた接続を特定できませんでした。

- [#18696](https://github.com/emqx/emqx/pull/18696) SSO 認証ユーザーが作成した監査ログレコードのクエリでエラーが返される問題を修正しました。

#### 管理

- [#18289](https://github.com/emqx/emqx/pull/18289) HOCON 文字列とキーの JSON 互換 Unicode エスケープシーケンスがデコードされずエスケープされたままになる問題を修正しました。

- [#18403](https://github.com/emqx/emqx/pull/18403) UTF-8 ロケールが設定されていないシェル（非対話 SSH、cron、`LANG` 未設定など）で `emqx ctl` コマンドが非 ASCII 文字を `\x{...}` エスケープや無効バイトで出力する問題を修正しました。

  `emqx` スクリプトで起動される Erlang VM（ノード本体、`emqx ctl`、`emqx eval`、`emqx remote_console`、`emqx escript`）は標準入出力を常に UTF-8 で読み書きします。

- [#18444](https://github.com/emqx/emqx/pull/18444) 設定ファイルでバイトサイズ単位 `b` と `B` に引用符が必要だった問題を修正しました。

  `max_packet_size = 1MB` は受け入れられましたが、`max_packet_size = 1B` は解析エラーで `"1B"` と書く必要がありました。すべてのバイトサイズ単位は引用符なしで受け入れられます。

- [#18509](https://github.com/emqx/emqx/pull/18509) `GET /clients/{clientid}/mqueue_messages` と `GET /clients/{clientid}/inflight_messages` のメッセージページングを修正しました。

  これらの API は 1 ページのペイロードサイズを `max_payload_bytes` パラメータ（デフォルト 1MB）で制限します。制限でページが途中で切られた場合、返される `meta.position` が残りのメッセージの先を指していたため、次ページリクエストでそれらをスキップしていました。これによりメッセージが失われたように見え、`mqueue_len` カウントが API の返すメッセージ数より多くなることがありました。現在は `meta.position` は最後に返したメッセージを指し、次ページは残りの最初のメッセージから開始します。

- [#18544](https://github.com/emqx/emqx/pull/18544) `GET /clients_v2` がメモリセッションの全クライアントを返した後にカーソルを返し、続くカーソルで空ページを返す問題を修正しました。データがない場合はカーソルを返しません。

- [#18558](https://github.com/emqx/emqx/pull/18558) `GET /clients_v2` が `fields` クエリパラメータを無視する問題を修正しました。

- [#18590](https://github.com/emqx/emqx/pull/18590) ノードが起動していない場合の `emqx stop` の出力を修正しました。

  コマンドは`Node <name> not responding to pings.` を 2 回報告し、その後 `Graceful shutdown failed PID=[]` で失敗していました。現在は一度だけ報告し、見つからないノードに対してシャットダウン失敗を表示しません。終了コードは変更ありません。

- [#18619](https://github.com/emqx/emqx/pull/18619) `GET /nodes/{node}` が対象ノードが API の生存確認と情報取得 RPC の間に到達不能になると 400 ではなく 500 エラーを返していた問題を修正しました。

#### デプロイメントとセキュリティ

- [#17921](https://github.com/emqx/emqx/pull/17921) `protobuf` 依存を v0.17.0 にアップグレードしました。これは SBOM 生成にのみ使われ、EMQX ランタイムには含まれません。深くネストされたメッセージのデコード時の無限再帰 DoS（GHSA-rv48-qqj5-crxg）修正と Elixir 1.19/1.20 のコンパイラ警告修正を含みます。以前の開発リファレンスから正式リリースに切り替えました。

- [#18706](https://github.com/emqx/emqx/pull/18706) デバッグモードで機密情報をログに出力しないようにしました。

  `bin/emqx` コマンドを `DEBUG=1` または `DEBUG=2` で実行しても Erlang クッキーやライセンスキーがシェルトレースに表示されなくなりました。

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

- [#19881](https://github.com/emqx/emqx/pull/19881) [#19882](https://github.com/emqx/emqx/pull/19882) ルール SQL の `jq` 関数は、`env` と `$ENV` に対して空のオブジェクトを返すようになりました。プロセスの環境変数を読み取るルールを更新してください。

- [#19694](https://github.com/emqx/emqx/pull/19694) [#20146](https://github.com/emqx/emqx/pull/20146) 古いHTTPまたはWebSocketサービスとの連携を確認してください。HTTPクライアントはレスポンスヘッダーとフレーム制限を強制します。REST APIは最大100個のクエリパラメータを受け入れます。インバウンドリクエストでは、HTTP/2ストリームはヘッダーが32KBを超えるとリセットされ、HTTP/1.1ヘッダー行が100を超えると431を返し、1パートのマルチパートヘッダーが2048バイトを超え不完全な場合は拒否します。完全なマルチパートヘッダーはより大きくても構いません。

- [#20191](https://github.com/emqx/emqx/pull/20191) `plugins.install_dir` の変更はノード再起動が必要です。設定ファイルか `EMQX_PLUGINS__INSTALL_DIR` で設定してください。

- [#19885](https://github.com/emqx/emqx/pull/19885) [#19910](https://github.com/emqx/emqx/pull/19910) MQTTコネクターとクラスターリンクの `retry_interval`、RabbitMQコネクターの `heartbeat` を見直してください。EMQXは設定された期間を秒単位でクライアントに渡します。`15s` や `30s` のような期間構文は引き続き有効です。以前の挙動回避のために選択した値は再確認してください。

### 改善点

#### 接続、ストレージ、スループット

- [#19947](https://github.com/emqx/emqx/pull/19947) [#19420](https://github.com/emqx/emqx/pull/19420) [#19256](https://github.com/emqx/emqx/pull/19256) TLSリスナーはクライアントのバースト再接続時に接続を並列開始します。ハンドシェイクはCA証明書パスの繰り返しファイルアクセスを回避します。アイドル状態のTLS 1.3接続は暗号状態を解放し、TLS接続は共有ソケットオプションのメモリ使用を削減します。

- [#19247](https://github.com/emqx/emqx/pull/19247) [#19860](https://github.com/emqx/emqx/pull/19860) [#19278](https://github.com/emqx/emqx/pull/19278) `gen_tcp` バックエンドのアイドルMQTT接続は `mqtt.idle_timeout` の半分経過後にハイバネートし、3〜15秒の範囲に制限されます。接続はレートリミッター状態をオンデマンドで割り当て、共通設定を共有し、レート制限設定時に接続あたり約0.5KBのメモリを節約します。外部サブスクリプションも接続ごとのメモリ使用を削減します。

- [#19751](https://github.com/emqx/emqx/pull/19751) [#19901](https://github.com/emqx/emqx/pull/19901) [#20223](https://github.com/emqx/emqx/pull/20223) 定期的なグローバルガベージコレクションはデフォルトで15分ごとに実行されます。各スイープはプロセステーブルを段階的に走査し、作業を時間に分散し、サービス停止時に停止します。無効化するには `node.global_gc_interval = disabled` を設定しノードを再起動してください。

- [#19763](https://github.com/emqx/emqx/pull/19763) [#19787](https://github.com/emqx/emqx/pull/19787) [#19240](https://github.com/emqx/emqx/pull/19240) 起動時のメモリ使用量を約 1.5 MB 削減し、小さなデータを読み取った後に過大なソケットバッファーが保持するメモリも削減しました。Erlang 分散通信とクラスター RPC のソケットバッファーのデフォルトサイズは 1088 KiB になりました。MQTT PUBLISH パケットの受信時に一時的に割り当てるメモリも削減しました。

- [#19556](https://github.com/emqx/emqx/pull/19556) [#20106](https://github.com/emqx/emqx/pull/20106) 高いサブスクリプション変動時のSUBSCRIBEレイテンシを削減しました。レプリカノードは切断されたクライアントをバッチでレジストリから削除し、コアノードへの往復が遅い場合でもクライアントが早く再接続できます。

- [#19624](https://github.com/emqx/emqx/pull/19624) [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) 耐久ストレージはトランザクションあたりの操作を制限し、書き込みキューが設定値を超えると古いトランザクションを破棄します。耐久セッションはトランザクション競合の追跡に使うメモリを削減し、QoS 2パブリッシュ処理時に冗長なストレージ操作をスキップします。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのコンシューマはリプレイ開始・再開時に保持期間外のレコードをスキップし、保存済みアックを保持します。

- [#19217](https://github.com/emqx/emqx/pull/19217) メッセージキューとメッセージストリームは通常メッセージの保持期間が49.71日を超えても受け入れます。

#### プラグインとデプロイ

- [#20454](https://github.com/emqx/emqx/pull/20454) 同梱のダッシュボードを 2.2.4 に更新しました。

- [#17917](https://github.com/emqx/emqx/pull/17917) [#19608](https://github.com/emqx/emqx/pull/19608) [#19968](https://github.com/emqx/emqx/pull/19968) 新しい `emqx_bcast` プラグインは製品のオンラインデバイスへのブロードキャスト、選択デバイスへのバッチ配信、重複排除と有効期限付きのメッセージ事前登録をサポートします。`POST /api/v5/plugin_api/emqx_bcast/pub` でパブリッシュし、`GET /api/v5/plugin_api/emqx_bcast/metrics` でPrometheusメトリクスを取得します。バージョン0.4.5は再接続や所有権変更時にデバイスごとのQoS 1アック進捗を保持します。

- [#19948](https://github.com/emqx/emqx/pull/19948) Mapping Tables 0.2.0は `/api/v5/plugin_api/emqx_maptabs/` 以下にRESTエンドポイントを追加し、テーブルのアップロード、置換、読み取り、一覧、削除、再読み込みを可能にします。`plugin_api` スコープ付きAPIキーを使用します。ノードがアップロードや削除を確認できない場合、APIはHTTP 503を返しノード名を示します。再リクエストで変更適用を完了します。

- [#19801](https://github.com/emqx/emqx/pull/19801) プラグイン開発者は外部サブスクリプションハンドラでタグ付きプロセスモニターを使用可能です。各ハンドラは自身のモニター通知を受け取ります。

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` を設定すると特定ノードで事前インストール済みプラグインバージョンを起動します。パッケージは `plugins.install_dir` に展開済みでなければなりません。ノードはクラスター全体のプラグイン状態に関係なく起動時にプラグインを開始します。APIは `pinned` と報告し、ローカルCLIでライフサイクルを制御します。クラスター内で異なるバージョンを動かす場合は互換性が必要です。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しい `plugin_api` スコープはAPIキーとDashboardユーザーにプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、設定、ライフサイクル操作は引き続き `system` スコープが必要です。

- [#19931](https://github.com/emqx/emqx/pull/19931) [#19126](https://github.com/emqx/emqx/pull/19126) パブリッシュフックでメッセージを保存したことをプラグインが通知できるように、`emqx_message:mark_persisted/1` を追加しました。プラグインが保存を通知すると、一致するサブスクリプションがなくても HTTP パブリッシュ API はメッセージ ID とともに HTTP 200 を返します。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04パッケージを追加しました。Debianパッケージは依存関係に `procps`、`adduser`、`awk` を宣言します。

#### データ統合

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event Hubs コネクターで、角括弧で囲んだ IPv6 ブローカーアドレスと、IPv6 アドレスのみに解決されるホスト名を使用できます。`socket_opts.ip_family` でアドレスファミリーを選択してください。

- [#19544](https://github.com/emqx/emqx/pull/19544) S3コネクターとファイル転送S3エクスポーターは明示的な署名用 `region` を受け入れます。省略時はエンドポイントからリージョンを推測し、AWS PrivateLinkホスト名も含みます。署名付きURLにも同じリージョンが適用されます。

### バグ修正

#### MQTT、セッション、ルーティング

- [#18470](https://github.com/emqx/emqx/pull/18470) [#18585](https://github.com/emqx/emqx/pull/18585) ブローカーが最初のパケットを受信しなかった場合、再接続後に再送された QoS 2 の PUBLISH メッセージが配信されるようになりました。ブローカーの PUBREL 待機時間が経過した後に再送すると、新しいやり取りが始まり、重複配信される場合があります。また、セッション有効期限が 0 の場合、または Clean Session が有効な場合は、クライアント ID の引き継ぎ時に既存のセッションが終了し、新しい接続はサブスクリプションやキューを継承しません。

- [#18523](https://github.com/emqx/emqx/pull/18523) シャットダウン時に、アプリケーションが停止する前に MQTT リスナーがトラフィックの受け入れを停止するようになりました。

- [#18527](https://github.com/emqx/emqx/pull/18527) 所有プロセスが再起動してもトピックインデックステーブルが保持されるようになり、ルール、メッセージ変換、スキーマ検証の検索時にエラーが繰り返し発生することが少なくなりました。

- [#18959](https://github.com/emqx/emqx/pull/18959) MQTTリスナーは最初のパケットがCONNECTでない場合、パケットボディを読む前に即座に接続を閉じます。

- [#19144](https://github.com/emqx/emqx/pull/19144) [#18862](https://github.com/emqx/emqx/pull/18862) スキャン中にクライアントが切断されても、クライアントレジストリのクリーンアップが続行されます。ルートのスキャンおよび整合性調整ツールは、未知のオプションや無効なスロットリング値を拒否します。

- [#18438](https://github.com/emqx/emqx/pull/18438) 送信 MQTT パケットのサイズがクライアントの最大許容サイズと等しい場合にも、パケットを配信するようになりました。

- [#19174](https://github.com/emqx/emqx/pull/19174) [#20210](https://github.com/emqx/emqx/pull/20210) [#20103](https://github.com/emqx/emqx/pull/20103) 受信 MQTT パケットのサイズチェックに固定ヘッダーを含めるようになりました。`parse_unit = frame` の場合、TCP および TLS リスナーは CONNECT の本体をバッファリングする前に `mqtt.max_connect_packet_size` を適用します。接続確立後に `mqtt.max_packet_size` を超える MQTT パケットを受信すると、EMQX は `frame_too_large` エラーを報告します。

- [#20170](https://github.com/emqx/emqx/pull/20170) ストリーミングパーサーは 4 バイトを超える Remaining Length フィールドを拒否します。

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

- [#18822](https://github.com/emqx/emqx/pull/18822) [#19008](https://github.com/emqx/emqx/pull/19008) [#19010](https://github.com/emqx/emqx/pull/19010) 一時的な Raft リーダーの変更や RocksDB の初期化中断後に永続ストレージのシャードが復旧するようになりました。シャードのメタデータの読み取りに失敗した場合、メッセージキューとメッセージストリームのクリーンアップで余分なストレージ世代が作成されなくなりました。

- [#19668](https://github.com/emqx/emqx/pull/19668) メッセージストリームや保持メッセージを消費するクライアントの接続プロセスクラッシュによるメッセージ受信停止や切断の稀なケースを修正しました。これはセッションテイクオーバー後、`No Local` やメッセージ期限切れ、配信レート制限到達時に起こり得ました。配信レート制限到達時、メッセージキューとストリームはソースにメッセージを保持します。レート制限されたQoS 0ドロップは `delivery.dropped` メトリクスを増加させ、対応イベントを発行します。

- [#19216](https://github.com/emqx/emqx/pull/19216) [#19551](https://github.com/emqx/emqx/pull/19551) 期限切れレコードはラストバリューストリームとカウント・バイト制限付き通常ストリームから削除されます。耐久ストレージシャードはRaftリーダーシップ変更時の遅延トランザクション通知も許容します。

- [#19304](https://github.com/emqx/emqx/pull/19304) ネットワーク分断時の耐久セッションテイクオーバー、終了、期限切れを修正しました。期限切れタイマーはリトライし、セッション所有権を尊重します。切断セッションは正しい `awaiting_rel_cnt` を報告します。耐久ストレージはスラブ破棄後に再起動不要でディスクスペースを解放します。

- [#19572](https://github.com/emqx/emqx/pull/19572) [#19621](https://github.com/emqx/emqx/pull/19621) [#19652](https://github.com/emqx/emqx/pull/19652) 耐久セッションはコミットタイムアウトや非同期チェックポイント失敗から復旧します。チェックポイントタイマーはセッション間で負荷を分散します。

- [#19211](https://github.com/emqx/emqx/pull/19211) [#19259](https://github.com/emqx/emqx/pull/19259) [#19264](https://github.com/emqx/emqx/pull/19264) ラストバリューキューやカウント・サイズ制限付きキューの期限切れレコードのガベージコレクションを修正しました。コンシューマは再起動後に配信を再開し、ストレージサブスクリプション復元中に到着したアックを受け入れます。

- [#19753](https://github.com/emqx/emqx/pull/19753) [#19943](https://github.com/emqx/emqx/pull/19943) オフライン耐久セッションをREST API経由でキックできなかった問題を修正しました。耐久ストレージトランザクションリーダー停止時の過剰ログも削減しました。

#### リスナー、ゲートウェイ、クラスターリンク

- [#18537](https://github.com/emqx/emqx/pull/18537) [#19136](https://github.com/emqx/emqx/pull/19136) クラスターリンクは一時的な接続障害が発生しても送信中のメッセージをバッファリングし、リクエストの有効期限が切れるまで再試行します。

- [#19160](https://github.com/emqx/emqx/pull/19160) コアノードがクラスターに参加またはクラスターから離脱したときに、レジストリに関連して `mria` がクラッシュする問題を修正しました。

- [#18789](https://github.com/emqx/emqx/pull/18789) [#18824](https://github.com/emqx/emqx/pull/18824) 新しい MQTT リスナーとゲートウェイリスナーの名前には、サポートされる形式で 64 バイト以内の名前を指定してください。既存の長い名前は引き続き編集できます。`emqx ctl listeners` の出力を解析するスクリプトでは、修正後のフィールド名 `enable`（旧 `enbale`）を使用してください。

- [#18436](https://github.com/emqx/emqx/pull/18436) [#18755](https://github.com/emqx/emqx/pull/18755) NATS ゲートウェイはアカウント JWT の有効期間と失効状態を検証し、ユーザーまたはアカウントのトークンが期限切れになると接続を閉じます。ダッシュボードで設定を更新しても、認証設定に変更がなければ保存済みの認証情報が保持されます。重複する認証エントリは拒否されます。

- [#18776](https://github.com/emqx/emqx/pull/18776) [#18855](https://github.com/emqx/emqx/pull/18855) MQTT-SN はスリープ中のクライアントがスリープ時間を超過すると Will をパブリッシュし、正常切断後はパブリッシュしません。証明書に紐付いたセッションを再開する DTLS クライアントは、同じ証明書を提示する必要があります。

- [#18504](https://github.com/emqx/emqx/pull/18504) [#19027](https://github.com/emqx/emqx/pull/19027) [#18842](https://github.com/emqx/emqx/pull/18842) STOMP がエスケープされたヘッダーと CRLF 改行を正しく解析するようになりました。GB/T 32960 は各フレームをログイン時に確定した VIN と照合します。ゲートウェイは認証バックエンドによる未対応のクライアント ID の上書きを無視し、認証後にマウントポイントを評価します。

- [#19036](https://github.com/emqx/emqx/pull/19036) [#19037](https://github.com/emqx/emqx/pull/19037) [#19142](https://github.com/emqx/emqx/pull/19142) ゲートウェイのログと CLI 出力で認証情報をマスクするようになりました。データグラムのデバッグイベントにはパケットサイズが記録され、CoAP のログではセッショントークンがマスクされます。

- [#19581](https://github.com/emqx/emqx/pull/19581) [#20285](https://github.com/emqx/emqx/pull/20285) 6.1.0〜6.1.4を含む旧ノードからのローリングアップグレード時のノード退避を復元しました。退避後にエビクションエージェントが保持するセッションのキックや置換はクラッシュレポートを生成しません。

- [#19556](https://github.com/emqx/emqx/pull/19556) 一時的な障害後のetcdクラスター検出を修正しました。ノードはバックオフ付きで再接続し再登録します。

- [#19190](https://github.com/emqx/emqx/pull/19190) [#19600](https://github.com/emqx/emqx/pull/19600) ソケットバックエンドを使うTCPリスナーはリスニングソケットに受信・送信バッファサイズと `nodelay` を適用します。リスナーシャットダウンカウンターは早期クローズとアクセスルール拒否を区別します。IPv6専用やソケットチューニングオプション、PROXYプロトコルヘッダー処理を修正しました。TLS終端プロキシ背後のリスナーはPROXY v2ヘッダーが提供するクライアント証明書情報を利用します。

- [#19999](https://github.com/emqx/emqx/pull/19999) [#20126](https://github.com/emqx/emqx/pull/20126) [#20093](https://github.com/emqx/emqx/pull/20093) TLSリスナーはOTP 28で `ssl_options.gc_after_handshake` 有効時にポストハンドシェイクメモリを解放します。送信中のTLS接続のクローズは速やかに完了します。リスナーが拒否済みの接続クローズは不要なアクセプター警告をログしません。

- [#19632](https://github.com/emqx/emqx/pull/19632) Ranch を 2.2.0-emqx-4 に更新し、TLS ハンドシェイク完了前の WSS 接続処理を改善しました。

- [#19674](https://github.com/emqx/emqx/pull/19674) WSSリスナーで `ssl_options.handshake_timeout` が無効だった問題を修正しました。WSSリスナーは常に15秒のTLSハンドシェイクタイムアウトを使っていましたが、設定値を使うようになりました。

- [#19679](https://github.com/emqx/emqx/pull/19679) 実行時に WS および WSS の接続上限を変更すると、CLI に変更後の値が表示されます。

- [#19641](https://github.com/emqx/emqx/pull/19641) WebSocket メッセージの末尾に不完全な MQTT パケットが含まれていても、MQTT over WebSocket でパケットの順序が保持されます。

- [#20259](https://github.com/emqx/emqx/pull/20259) CoAPは新しいアドレスのクライアントIDとトークン検証まで現在のUDPダウンリンクアドレスを保持します。DTLSセッションがクライアントを再開すると認可属性を保持し、最初にクライアント証明書を使った場合は同じ証明書を提示する必要があります。MQTT-SNのスリーピングクライアントは新しいアドレスで起床時にACLを保持します。

- [#20317](https://github.com/emqx/emqx/pull/20317) CoAPクライアントがクライアントIDとトークンで新しいDTLSセッションを再開すると、ゲートウェイクライアントリストと接続数に残ります。`GET /gateways/coap/clients/{clientid}` でクライアントを取得可能です。

- [#20410](https://github.com/emqx/emqx/pull/20410) UDP接続モードのCoAPは、メッセージIDが一致しても送信元アドレスが異なる接続要求を区別します。確立済みクライアントはアドレス変更後もクライアントIDとトークンが一致する再送を認識します。

- [#19676](https://github.com/emqx/emqx/pull/19676) [#20366](https://github.com/emqx/emqx/pull/20366) CoAP Observeクライアントは各Block2リクエストで新しいトークンを使えます。再登録はトークンとサブスクリプションオプションを更新します。DTLSセッション再開後も通知配信を継続し、REST API経由で追加されたサブスクリプションはゲートウェイマウントポイントを尊重します。

- [#19393](https://github.com/emqx/emqx/pull/19393) 再開したゲートウェイセッションはキューやストリーム有効時にフックエラーをログせずQoS 1/2メッセージを受信します。

- [#19059](https://github.com/emqx/emqx/pull/19059) [#19855](https://github.com/emqx/emqx/pull/19855) [#19741](https://github.com/emqx/emqx/pull/19741) STOMP、NATS、JT/T 808、GB/T 32960ゲートウェイのフレーム制限と断片化フレーム処理を修正しました。STOMPはハートビート後のフレームを処理し、トランザクション使用を制限し、コミット時に要求されたレシートを返します。NATSは制御ラインとペイロードに別々の制限を適用します。LwM2Mは再登録時にクライアントIDを検証します。

- [#19582](https://github.com/emqx/emqx/pull/19582) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SNはQoS -1パブリッシュに認証とパブリッシュ認可を適用します。フックとログは正しい接続拒否理由を報告します。

- [#19742](https://github.com/emqx/emqx/pull/19742) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20284](https://github.com/emqx/emqx/pull/20284) ゲートウェイWebSocketのキープアライブはプロトコルパケットをカウントします。WebSocketゲートウェイは省略可能なサブプロトコルの省略を受け入れ、要求されたサブプロトコルのみ返します。クライアントが省略した場合、OCPPはバージョン1.6を使います。ゲートウェイはライセンス拒否をクリーンに報告し、制限回復時に再接続を許可します。予期しないMQTTテキストフレームやOCPPバイナリフレームはデバッグレベルでログされます。

- [#19139](https://github.com/emqx/emqx/pull/19139) [#19885](https://github.com/emqx/emqx/pull/19885) [#19931](https://github.com/emqx/emqx/pull/19931) [#20250](https://github.com/emqx/emqx/pull/20250) [#20339](https://github.com/emqx/emqx/pull/20339) クラスターリンクはMQTT PINGでリモートブローカーをプローブし、設定されたQoS再送間隔を尊重し、レプリケーション操作タイプを検証します。リンクはMQTTプロパティとパブリッシャーID属性を転送し、プラグインローカルヘッダーは発信クラスターに留まります。デコード前に受信クラスターは約512MiBを超える転送ペイロードを拒否します。圧縮ペイロードは宣言された非圧縮サイズが同じ制限を超える場合も拒否します。

- [#19990](https://github.com/emqx/emqx/pull/19990) [#20150](https://github.com/emqx/emqx/pull/20150) [#20205](https://github.com/emqx/emqx/pull/20205) [#19175](https://github.com/emqx/emqx/pull/19175) [#20438](https://github.com/emqx/emqx/pull/20438) `gen_rpc` を 4.0.5 に更新しました。クラスター RPC の受信接続は、それぞれ独立して TLS ハンドシェイクを完了します。すべてのノードが RPC にチャレンジレスポンス認証を使用し、廃止された `rpc.insecure_fallback` 設定は無視されます。

#### データ統合

- [#18392](https://github.com/emqx/emqx/pull/18392) S3、S3Tables、Azure Blob Storage、Snowflake の集約アクションは、名前が同じでもネームスペースごとに別の一時ディレクトリを使用します。

- [#18846](https://github.com/emqx/emqx/pull/18846) [#18763](https://github.com/emqx/emqx/pull/18763) Doris のバッチ挿入でテキスト値とバイナリ値が正しくエスケープされるようになりました。MySQL テンプレートはエスケープされたドル記号を処理し、TDengine のエラーには該当するアクションが表示されます。

- [#18767](https://github.com/emqx/emqx/pull/18767) [#18775](https://github.com/emqx/emqx/pull/18775) [#18945](https://github.com/emqx/emqx/pull/18945) RocketMQ のインスタンスのネームスペースを `rocketmq_namespace` で指定できるようになりました。従来の `namespace` 設定も引き続き使用できます。固定トピックが存在しない場合、アクションはトピックが利用可能になるまでメッセージをバッファリングします。動的に選択したトピックが存在しない場合は、そのメッセージに対して `topic_not_found` が報告されます。RocketMQ のネームスペース内でもトピックが自動作成されます。

- [#18925](https://github.com/emqx/emqx/pull/18925) [#19669](https://github.com/emqx/emqx/pull/19669) QuasarDB アクションは SQL テンプレートを検証し、文中の位置に応じて値をエスケープします。コネクターを停止または削除すると、その接続プールが解放されます。

- [#18941](https://github.com/emqx/emqx/pull/18941) 高負荷書き込み時にGreptimeDBコネクターが接続・切断を繰り返す問題を修正しました。ヘルスチェックは保留中の書き込み待ちをせず、GreptimeDBが応答しない場合のみ失敗します。

- [#20406](https://github.com/emqx/emqx/pull/20406) MQTTコネクターとクラスターリンクは `ssl.managed_certs` で参照される管理対象証明書バンドルのTLSファイルを使用します。`ssl.versions` がTLS 1.2のみ許可する場合の接続失敗も修正しました。

- [#19117](https://github.com/emqx/emqx/pull/19117) [#19122](https://github.com/emqx/emqx/pull/19122) [#19885](https://github.com/emqx/emqx/pull/19885) MQTTアクションは接続障害時にメッセージをバッファリングします。コネクターのヘルスチェックはリモートブローカーのPINGRESPを待ち、QoS再送は設定された `retry_interval` を使います。

- [#19222](https://github.com/emqx/emqx/pull/19222) [#19249](https://github.com/emqx/emqx/pull/19249) [#19363](https://github.com/emqx/emqx/pull/19363) [#19386](https://github.com/emqx/emqx/pull/19386) [#18987](https://github.com/emqx/emqx/pull/18987) Pulsar、MongoDB、Redis、PostgreSQL、Couchbase のヘルスチェックに `resource_opts.health_check_timeout` が適用されるようになりました。このタイムアウトは DynamoDB、GCP Pub/Sub コンシューマーソース、IoTDB（Thrift）、Snowflake Aggregated、SQL Server、TDengine、MySQL、Doris にも適用されます。

- [#19619](https://github.com/emqx/emqx/pull/19619) [#19261](https://github.com/emqx/emqx/pull/19261) [#20060](https://github.com/emqx/emqx/pull/20060) [#19108](https://github.com/emqx/emqx/pull/19108) HTTP アクションは、非同期クエリ内で回復可能な HTTP レスポンスを受け取っても直ちに再試行せず、アクションバッファーが `resume_interval` と `request_ttl` に従って再試行します。HTTP ベースのコネクター、認証器、認可器では TCP キープアライブが有効になります。高負荷時にリモートサーバーが接続を閉じた際に発生することがある `einval` および `closed` ソケットエラーを、HTTP アクションと GCP Pub/Sub プロデューサーが回復可能なエラーとして扱うようになりました。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) Datalayers Arrow Flightコネクターはタイムアウトやソケット終了後に進行中のリクエストを解放します。アクションはDatalayersクライアントプロセスがクラッシュしても削除可能です。データベース選択エラーはデータベース名を示します。

- [#19287](https://github.com/emqx/emqx/pull/19287) [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) GreptimeDBは一部のポイントが検証失敗しても有効なポイントをバッチで書き込みます。書き込みテンプレートの文字列補間と整数サフィックス処理を修正しました。型付きタグは単一プレースホルダーの後にリテラル `i` または `u` サフィックスを指定します。既存タグ列の型が異なる場合は新しいメジャーメントに書き込み、GreptimeDBが意図した型で作成します。

- [#18892](https://github.com/emqx/emqx/pull/18892) [#19690](https://github.com/emqx/emqx/pull/19690) EMQX Tables は既存のテーブルに不足している列を追加し、その値を保存します。

- [#19690](https://github.com/emqx/emqx/pull/19690) 応答しないEMQX Tablesバックエンドがノード全体のファイル・ログ操作をブロックし、ノードが応答しなくなる問題を修正しました。

- [#19364](https://github.com/emqx/emqx/pull/19364) [#19870](https://github.com/emqx/emqx/pull/19870) [#18449](https://github.com/emqx/emqx/pull/18449) PostgreSQL アクションがテーブルのヘルスチェック後にトランザクションを開いたままにする問題と、プリペアドステートメントが無効な場合に障害中にバッファリングしたメッセージが失われる問題を修正しました。ソケットの切断で書き込みが失敗した場合も再試行します。

- [#19650](https://github.com/emqx/emqx/pull/19650) Oracle、PostgreSQL系、Cassandra、Datalayers Arrow Flightアクションは再接続コールバックをクリーンアップします。Oracleワーカーは削除済みアクションのSQLをリプレイせず現在のSQLテンプレートを検証し再接続します。

- [#19663](https://github.com/emqx/emqx/pull/19663) [#19845](https://github.com/emqx/emqx/pull/19845) MongoDB認証、認可、データ統合は接続再利用時に `overflow_ttl` と `overflow_check_period` を尊重します。MongoDBアクション追加は冗長なヘルスチェックの増加を防止します。

- [#20037](https://github.com/emqx/emqx/pull/20037) Redisアクションは一時的な接続、リダイレクト、サーバーエラーを再試行します。Redis認証タイムアウトはコネクター復旧中のバッファリングを許容します。

- [#19910](https://github.com/emqx/emqx/pull/19910) [#19995](https://github.com/emqx/emqx/pull/19995) RabbitMQは設定されたハートビート間隔を使用し、サーバーがサブスクリプションをキャンセルした後にソースを再サブスクライブします。

- [#19647](https://github.com/emqx/emqx/pull/19647) S3アクションのDirect Uploadモードが設定のカスタムHTTPヘッダーを無視する問題を修正しました。

- [#19664](https://github.com/emqx/emqx/pull/19664) [#19777](https://github.com/emqx/emqx/pull/19777) RocketMQ アクションを削除するとプロデューサーのオプションとキャッシュされた状態が消去され、アクションを再作成しても再利用されなくなりました。

- [#19670](https://github.com/emqx/emqx/pull/19670) 2つ目のTablestoreアクションをコネクターに追加すると既存アクションのクエリが `channel_not_found` で失敗する問題を修正しました。

- [#19888](https://github.com/emqx/emqx/pull/19888) [#20003](https://github.com/emqx/emqx/pull/20003) [#20096](https://github.com/emqx/emqx/pull/20096) コネクターチャンネルは登録成功後に再試行を停止します。データ統合の再起動はソース、アクション、コネクター接続をクリーンアップします。KafkaとPulsarのプロデューサーアクションは非同期クエリモードでフォールバックアクションを呼び出します。

- [#19803](https://github.com/emqx/emqx/pull/19803) [#19934](https://github.com/emqx/emqx/pull/19934) GCP Pub/Subプロデューサーはログとトレースからリクエストボディをマスクします。バッファーワーカーは期限切れリクエスト後の繰り返しログを抑制します。

#### アクセス制御、設定、プラグイン

- [#18423](https://github.com/emqx/emqx/pull/18423) [#18539](https://github.com/emqx/emqx/pull/18539) [#18774](https://github.com/emqx/emqx/pull/18774) [#19040](https://github.com/emqx/emqx/pull/19040) [#19099](https://github.com/emqx/emqx/pull/19099) ネームスペースへのバックアップのインポートでは、そのネームスペースの設定のみが適用され、新しいリミッターフィールドを含まない古いバックアップも受け入れます。別のネームスペースで再接続したセッションがクライアント一覧と件数に反映されます。削除したネームスペースはクリーンアップ中の接続を拒否します。共有データを保存するルール SQL 関数は、データをネームスペースごとに分離します。

- [#19120](https://github.com/emqx/emqx/pull/19120) [#19163](https://github.com/emqx/emqx/pull/19163) [#18444](https://github.com/emqx/emqx/pull/18444) 設定のマージ時に省略したフィールドが保持されます。ネームスペース内のマージでは、そのネームスペースに保存されている設定を基にします。`1B` などのバイトサイズ値は引用符なしで指定できます。

- [#16389](https://github.com/emqx/emqx/pull/16389) [#19098](https://github.com/emqx/emqx/pull/19098) [#18859](https://github.com/emqx/emqx/pull/18859) 認証、認可、ゲートウェイ、HTTP コネクターの設定 API で OAuth2 クライアントシークレットをマスクするようになりました。スキーマレジストリと OpenTelemetry の API も認証情報フィールドをマスクします。機密性の高い HTTP ヘッダー名の大文字と小文字だけを変更した場合を含め、マスクされた値を再送信しても保存済みの認証情報は保持されます。

- [#19115](https://github.com/emqx/emqx/pull/19115) プラグイン設定読み取りエンドポイント（`GET /api/v5/plugins/:name/config`および`GET /api/v5/plugins/:name/config/download`）をグローバル管理者に制限しました。

- [#18458](https://github.com/emqx/emqx/pull/18458) [#18576](https://github.com/emqx/emqx/pull/18576) [#18724](https://github.com/emqx/emqx/pull/18724) [#18904](https://github.com/emqx/emqx/pull/18904) プロバイダーのメタデータ更新中もダッシュボードに OIDC でログインできます。設定 API はクライアント JWKS の設定有無を区別し、発行者 URL と TLS 設定が一致しない場合は拒否します。起動がタイムアウトした後でも SSO バックエンドをクリーンアップできます。

- [#18737](https://github.com/emqx/emqx/pull/18737) [#18964](https://github.com/emqx/emqx/pull/18964) [#18464](https://github.com/emqx/emqx/pull/18464) 認証と認可のテンプレートで `${peerport}` にポート番号が設定され、アドレスとポートには `${peername}` を使用できます。SCRAM HTTP 認証器はダッシュボードからの OAuth2 設定を受け入れます。ExHook はサーバーの順序を保持し、異常なサーバーへの再接続中も設定更新を処理します。

- [#18963](https://github.com/emqx/emqx/pull/18963) [#19003](https://github.com/emqx/emqx/pull/19003) [#18681](https://github.com/emqx/emqx/pull/18681) API キーの作成時に `desc` と `enable` を省略できます。部分更新では権限を含む未指定のフィールドが保持されます。認証エラーにはエンドポイントが受け入れる認証情報の種類が表示されます。

- [#18468](https://github.com/emqx/emqx/pull/18468) [#18540](https://github.com/emqx/emqx/pull/18540) [#18957](https://github.com/emqx/emqx/pull/18957) [#19195](https://github.com/emqx/emqx/pull/19195) ホットアップグレードプラグインにデフォルト設定を同梱し、リリースファイルを変更する前にパッケージの互換性を確認するようにしました。プラグインのインストール時にはパッケージ名が検証され、アップロード済みのアーカイブもインストールできます。

- [#18886](https://github.com/emqx/emqx/pull/18886) [#18891](https://github.com/emqx/emqx/pull/18891) Backup Sync は間隔とタイムアウトを検証し、HTTP 同期の成功後に TLS 証明書のパスエラーを誤って報告しなくなりました。Sync Request の起動時から API を使用できます。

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

- [#18509](https://github.com/emqx/emqx/pull/18509) [#18860](https://github.com/emqx/emqx/pull/18860) [#18544](https://github.com/emqx/emqx/pull/18544) [#18558](https://github.com/emqx/emqx/pull/18558) [#18600](https://github.com/emqx/emqx/pull/18600) クライアントのメッセージ一覧は、レスポンスのバイト数が上限に達すると次回は最初の未読メッセージから再開し、最終ページで `end_of_data` を返します。`GET /clients_v2` は `fields` を反映し、不要な最終カーソルを省略します。クライアント一覧のフィルターは切断された永続セッションにも適用されます。

- [#18677](https://github.com/emqx/emqx/pull/18677) [#18678](https://github.com/emqx/emqx/pull/18678) [#18686](https://github.com/emqx/emqx/pull/18686) [#18697](https://github.com/emqx/emqx/pull/18697) [#18879](https://github.com/emqx/emqx/pull/18879) バックアップ、A2A レジストリ、アクセス制御、データ統合、ルール、トレースのリクエストの監査記録に、対象のネームスペースとクエリパラメーターが含まれます。アクセス拒否の記録には認証済みの呼び出し元と対象が示されます。監査クエリで SSO ユーザーの記録も処理できます。

- [#18580](https://github.com/emqx/emqx/pull/18580) [#18708](https://github.com/emqx/emqx/pull/18708) [#18836](https://github.com/emqx/emqx/pull/18836) [#18853](https://github.com/emqx/emqx/pull/18853) ノードダンプでは機密性の高い設定値をマスクします。CLI のデバッグ出力、設定同期ログ、SSO MFA の監査記録でも認証情報をマスクします。

- [#18619](https://github.com/emqx/emqx/pull/18619) [#18817](https://github.com/emqx/emqx/pull/18817) [#19116](https://github.com/emqx/emqx/pull/19116) 指定されたノードに到達できなくなった場合やテレメトリーの更新で `enable` を省略した場合、REST API は HTTP 400 を返します。テキストが必要な箇所にバイナリデータを含むリクエストに対しては、サイズと拒否理由を報告します。

- [#18521](https://github.com/emqx/emqx/pull/18521) [#18590](https://github.com/emqx/emqx/pull/18590) 強制シャットダウンのレポートにクライアントの識別情報が含まれます。CONNECT の完了前はリスナーと接続元アドレスが示されます。到達できないノードに対して `emqx stop` を実行した場合、エラーを 1 回だけ報告します。

- [#18684](https://github.com/emqx/emqx/pull/18684) OpenTelemetryトレーシング有効時に、MQTT 5クライアントのCONNECTパケットがwill User-Propertyエントリを含む場合の接続クラッシュを修正しました。

- [#19148](https://github.com/emqx/emqx/pull/19148) ライセンスの有効期限アラームは期限切れ間近と期限切れを区別し、有効期限と残り日数を表示します。

- [#19435](https://github.com/emqx/emqx/pull/19435) [#19565](https://github.com/emqx/emqx/pull/19565) [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) DashboardとREST APIは認証失敗時やCORS有効時に有効なHTTP/2レスポンスを返します。MalformedなAuthorizationヘッダーはHTTP 401を返します。内部エラー応答とログはリクエスト値をマスクします。既存APIパスの未対応メソッドは `Allow` ヘッダー付きHTTP 405を返します。

- [#20326](https://github.com/emqx/emqx/pull/20326) エビクションエージェントが保持するMQTT接続・セッションのクラッシュレポートはタイプとサイズでデータを要約します。プロセスクラッシュレポートは最大16個のメールボックスエントリと16個のプロセス辞書エントリを要約し、省略数も示します。

- [#19560](https://github.com/emqx/emqx/pull/19560) [#19877](https://github.com/emqx/emqx/pull/19877) [#20296](https://github.com/emqx/emqx/pull/20296) `payload_encode = hidden` でのログフォーマットを修正し、トレースペイロード制限が無制限時に完全なペイロードを復元しました。空のシークレットはAPI応答とログで設定済み認証情報と区別可能です。

- [#19269](https://github.com/emqx/emqx/pull/19269) [#19441](https://github.com/emqx/emqx/pull/19441) [#19897](https://github.com/emqx/emqx/pull/19897) [#19166](https://github.com/emqx/emqx/pull/19166) 設定リロード、ネームスペースロード、リスナー検索、トピックルート、非ASCII名のライセンス情報のCLI出力を修正しました。クライアント一覧と排他サブスクリプションは同時変更に耐性があります。

- [#19616](https://github.com/emqx/emqx/pull/19616) [#19618](https://github.com/emqx/emqx/pull/19618) [#19895](https://github.com/emqx/emqx/pull/19895) [#18466](https://github.com/emqx/emqx/pull/18466) ライセンス監視はライセンス復活時に回復します。バックアップエクスポートは偽陽性のファイル読み込み警告を回避し、生成されたファイル名を監査ログに記録します。特殊文字を含むネームスペースはバックアップファイル一覧を取得可能です。

- [#19967](https://github.com/emqx/emqx/pull/19967) [#20126](https://github.com/emqx/emqx/pull/20126) [#20232](https://github.com/emqx/emqx/pull/20232) [#20234](https://github.com/emqx/emqx/pull/20234) QUICをquicer 0.4.13、Erlang/OTPを28.4.1-13に更新しました。ランタイムはHTTPクライアントのメモリ増加問題（JWKSリフレッシュ繰り返し含む）を修正し、外部ターム検証を改善しました。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) `emqx start` は既に起動中のノードを検出します。`emqx ertspath` は呼び出し元環境の `ERTS_DIR` を必要とせずErlangランタイムディレクトリを表示します。

## 6.2.3

*リリース日: 2026-08-21*

EMQX 6.2.3 にアップグレードする前に、互換性のない変更点と既知の問題を必ず確認してください。

### 強化点

#### アクセス制御

- [#17813](https://github.com/emqx/emqx/pull/17813) ダッシュボードユーザーおよび API キーのエンドポイントで、特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他のスコープが混在したスコープリストを拒否するようになりました。これら4つの特権スコープは管理者相当の権限を持つため、これらと制限されたスコープリストを組み合わせてもアカウントを意味のある形で制限できません。アカウントに管理者相当の権限を持たせるかどうかに応じて、特権スコープのみのリストか非特権スコープのみのリストを使用してください。既存の混在したスコープセットを持つレコードは次回更新まで動作を継続します。次回更新時にはリストを分割する必要があります。

- [#17980](https://github.com/emqx/emqx/pull/17980) 強化されたセキュリティプロファイルにおいて、EMQX はサーバー発行のサブスクライブに対してもトピック検証、認可、MQTT 機能チェック、クライアントサブスクライブフックを適用するようになりました。

- [#18002](https://github.com/emqx/emqx/pull/18002) 強化されたセキュリティプロファイルで、SAML レスポンスおよびアサーションの署名検証をデフォルトで有効化しました。

- [#18296](https://github.com/emqx/emqx/pull/18296) 認証器の `precondition` 式（および Variform 式が許される任意の場所）で使用可能な新関数 `is_jwt(value)` を追加しました。これは値が構造的に JWT（JWS コンパクト形式）である場合にのみ true を返し、署名検証は行いません。これにより、非 JWT パスワードを提示するクライアントに対して JWT 認証器をスキップでき、特に強化されたセキュリティプロファイル下で非 JWT 資格情報が JWT 認証器により拒否される状況で有用です。

#### マルチテナンシー

- [#17732](https://github.com/emqx/emqx/pull/17732) API キー作成および更新エンドポイントに `namespace` フィールドを追加しました。これにより、オペレーターは `role` 文字列内にネームスペースをエンコードする必要がなくなりました（既存の `ns:<namespace>::<role>` 形式は引き続き有効です）。両方の形式が指定された場合は一致している必要があります。

- [#17855](https://github.com/emqx/emqx/pull/17855) ネームスペーススコープのダッシュボード管理者は、自身のネームスペース内の API キーを作成、一覧表示、読み取り、更新、削除できるようになりました。グローバル API キーや他のネームスペースのキーは作成できず、また自身のネームスペース外の API キーは非表示となります。

#### データ統合

- [#17933](https://github.com/emqx/emqx/pull/17933) RabbitMQ コネクターでマルチノードの `servers` リスト（例：`rmq1:5672,rmq2:5672`）をサポートしました。接続時のフェイルオーバーとプール開始オフセットのローテーションを提供します。`servers` が未設定の場合は従来の `server` と `port` 設定を使用します。

- [#17944](https://github.com/emqx/emqx/pull/17944) HTTP コネクターおよび HTTP 認証・認可に OAuth2 クライアントクレデンシャル認証を追加しました。有効化すると、EMQX は設定されたトークンエンドポイントからアクセストークンを取得・更新し、アウトバウンドリクエストに Bearer 認証ヘッダーとして追加します。

  トークン取得に失敗した場合、コネクターのヘルスチェックは `disconnected` を報告します。OAuth2 を有効にしつつ `Authorization` ヘッダーを提供する設定は拒否されます。

  クライアントIDとクライアントシークレットはトークンリクエストボディのフォームフィールドとして送信され、HTTP Basic 認証ヘッダーでの送信はサポートされません。

- [#18014](https://github.com/emqx/emqx/pull/18014) Datalayers Arrow Flight コネクターで準備済みステートメントの自動再構築を有効化しました。サーバーが準備済みステートメントを失った場合（例：再起動後）、クライアントは自動的に再作成し、書き込み操作を再試行して書き込み失敗を回避します。

- [#18042](https://github.com/emqx/emqx/pull/18042) DynamoDB コネクターに AWS IAM ロール認証情報サポートを追加しました。アクセスキーIDとシークレットアクセスキーが省略された場合、EMQX は ECS タスクロールまたは EC2 インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#18081](https://github.com/emqx/emqx/pull/18081) Snowflake Streaming アクションのレジリエンスを改善しました。チャネルの内部状態が同期外になる特定のエラー時に、失敗した行を再試行し、手動介入なしにチャネルを再オープンしようとします。

- [#18085](https://github.com/emqx/emqx/pull/18085) Kafka、Confluent、Azure Event Hubs のプロデューサーに以下の新設定を追加しました：

  - `max_batch_age`（アクション）：プロデューサーバッファ内でこの期間を超えて滞留したメッセージを破棄し、`dropped.expired` メトリクスにカウントします。デフォルトは `infinity`（破棄しない）。
  - `max_retries`（アクション）：失敗したリトライ回数がこの値を超えたメッセージバッチを破棄し、`failed` メトリクスにカウントします。リトライカウンターは Kafka が明示的にエラーコードを返した場合のみ増加し、接続喪失後の再送はカウントしません。デフォルトは `infinity`（無限リトライ）。
  - `reconnect_delay`（アクション）：接続喪失後の再接続遅延。デフォルトは `2s`（従来はハードコード）。
  - `request_timeout`（コネクター）：Kafka からの応答待ち時間。これを超えると接続は古くなったと見なされ再確立されます。デフォルトは `30s`。

  また、Kafka クライアントライブラリ（wolff 4.2.1）をアップグレードし、メモリモードバッファの `max_linger_time` サポートを復活させました。小規模バッチは `max_linger_time` まで待機してメッセージを集約し、送信リクエスト頻度を低減します。満杯バッチは遅延なく送信されます。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリで JSON Schema draft 2019-09 および 2020-12 をサポートしました。

- [#18137](https://github.com/emqx/emqx/pull/18137) GCP Pub/Sub プロデューサーとコンシューマーで、トピック設定に完全修飾トピックパス（`projects/<project-id>/topics/<topic-name>`）を受け入れるようになりました。これにより、サービスアカウントのプロジェクトとは異なる GCP プロジェクトのトピックにパブリッシュまたはサブスクライブ可能です。ベアトピック名は従来通りサービスアカウントのプロジェクトに解決されます。コンシューマーの場合、サブスクリプションはサービスアカウントのプロジェクトに作成され、トピック参照のみ別プロジェクトを指すことができます。

#### ルールエンジン

- [#18253](https://github.com/emqx/emqx/pull/18253) ルールエンジン SQL 関数 `map_to_range(value, min, max)` と `hash_to_range(value, min, max)` を追加しました。値（またはそのハッシュ）を包含的な整数範囲にマップします。シャーディングやバケット分割に便利です。例：トピックのセグメントからシャードインデックスを導出して複数ルールにデバイス群を分散する場合 `hash_to_range(nth(2, tokens(topic, '/')), 0, 3)`。

- [#18306](https://github.com/emqx/emqx/pull/18306) LZ4 Frame 圧縮・解凍のルール関数 `lz4_compress` と `lz4_uncompress` を追加しました。

#### プラグイン

- [#18012](https://github.com/emqx/emqx/pull/18012) EMQX REST API 経由の同期 MQTT リクエスト/レスポンスフロー用プラグイン `emqx_sync_request` を追加しました。ノードローカル CLI 診断でリクエストカウンターや現在の保留状態を確認可能です。

- [#18353](https://github.com/emqx/emqx/pull/18353) ルール SQL 用の名前付きマッピングテーブルを提供する新プラグイン `emqx_maptabs` を追加しました。

  テーブルは JSON ファイルから初期化され、ルールエンジンのホットパスで高速なメモリ内ルックアップに利用されます。`maptab_lookup(Table, Key)`、`maptab_lookup(Table, Key, Field)`、`maptab_lookup(Table, Key, Field, Default)` のルール SQL 関数は長大な `CASE ... WHEN ... THEN` 構造を単一のテーブルルックアップに置き換え、ルックアップしたフィールドは組み込みの `subbits` 関数を直接駆動してバイナリペイロードをデコード可能です。

  テーブルは `emqx ctl maptabs` CLI で管理します。1ノードでのテーブルのロードや削除はクラスター全ノードに複製され、更新時にダウンしていたノードも再参加時に自動追従します。

  プラグイン設定で安全限界を指定可能です：`max_tables`（デフォルト100）、`max_rows_per_table`（デフォルト10000）、`max_table_file_bytes`（デフォルト10000000）。

#### パッケージング

- [#18037](https://github.com/emqx/emqx/pull/18037) Enterprise Linux 10（EL10）パッケージを追加しました。Red Hat Enterprise Linux 10、Rocky Linux 10、互換ディストリビューション向けです。

- [#18127](https://github.com/emqx/emqx/pull/18127) macOS 26（Tahoe）パッケージのリリースを開始しました。

#### パフォーマンス

- [#18185](https://github.com/emqx/emqx/pull/18185) サブスクリプション HTTP API の深いページングクエリを改善しました。各ターゲットノードでメモリ内にサブスクリプション行を蓄積し、ページネーションごとに RPC を1回に削減します。

- [#18229](https://github.com/emqx/emqx/pull/18229) データ統合送信パスの CPU オーバーヘッドを削減しました。アクションやソースでないリソース（例：クラスターリンクのメッセージ転送）を経由するメッセージごとにフォーマット済みエラー文字列を生成しなくなり、高メッセージボリューム時の長スケジューラ警告を回避します。

### バグ修正

#### コア MQTT 機能

- [#17895](https://github.com/emqx/emqx/pull/17895) [#18062](https://github.com/emqx/emqx/pull/18062) TLS/WSS リスナーで管理証明書バンドルからファイルベースの証明書に戻す際、参照先のバンドルが削除済みでも切り替えられるようになりました。ダッシュボードのように `managed_certs` を `null` に設定して参照を解除する場合も同様です。

- [#17911](https://github.com/emqx/emqx/pull/17911) Erlang/OTP の `ssl` アプリケーションがサポートしている場合、DTLS リスナーで `ECDHE-PSK-CHACHA20-POLY1305` 暗号スイートの検証を許可しました。

- [#18102](https://github.com/emqx/emqx/pull/18102) 配信レート制限が有効な場合に MQTT クライアントが QoS 1 および QoS 2 メッセージを順不同で受信する問題を修正しました。EMQX はブロックされたメッセージが送信可能になるまで後続メッセージをキューイングします。

  影響バージョン: 6.1.2、6.1.3、6.2.0～6.2.2。`delivery_messages_rate` または `delivery_bytes_rate` が設定されたセッションのみ影響。デフォルトではレート制限は設定されていません。

  影響を受けるバージョンは 6.1.2、6.1.3、6.2.0～6.2.2 です。配信レート制限（`delivery_messages_rate` または `delivery_bytes_rate`）を設定したセッションのみが対象です。デフォルトでは制限は設定されていません。

- [#18108](https://github.com/emqx/emqx/pull/18108) まだ参照されている管理証明書バンドル（またはその中の単一ファイル）を削除しようとすると、参照元設定を明示したエラーで常に失敗するようになりました。`force_delete` クエリパラメータはこのチェックをバイパスしなくなり、API スキーマから削除されました。

  さらに、リスナーがディスク上に存在しない証明書バンドルを参照している場合、Prometheus ステータスエンドポイントが完全に失敗しなくなりました。該当リスナーは証明書有効期限メトリクスから除外され、警告がログに記録されます。

- [#18111](https://github.com/emqx/emqx/pull/18111) `mqtt.strict_mode` 有効時、MQTT v3.1 の CONNECT パケットでパスワードフラグがセットされているがユーザー名フラグがセットされていない場合は拒否するようになりました。これは MQTT v3.1.1 の既存動作と一致します。MQTT v3.1 仕様ではユーザー名なしでパスワードを送ることは無効とされています。

  さらに接続ログの可読性を向上しました。CONNECT パケットのトレースでパスワード未指定時は `Password=undefined` と表示し、空パスワードと区別可能にしました。ログの `peername` フィールドは常に `10.0.0.1:54123` のようなプレーン文字列で表示されます。

- [#18181](https://github.com/emqx/emqx/pull/18181) バースト値 `0` で設定されたレートリミッターが追加のバーストを許可してしまう問題を修正しました。これにより MQTT 配信メッセージレート制限などが設定より緩くなることがありました。

- [#18236](https://github.com/emqx/emqx/pull/18236) ソケットベースの TCP リスナーを使用するクライアントが高負荷時に予期せず切断される問題を修正しました。準備完了信号がまだ準備できていないソケットに届くことが原因でした。

  ```
  [error] crasher: initial call: emqx_socket_connection:init/4, ..., error: {{case_clause,{select,{select_info,recv,#Ref<...>}}},[{emqx_socket_connection,handle_msg,2,[{file,"emqx_socket_connection.erl"},{line,827}]}, ...
  ```

- [#18293](https://github.com/emqx/emqx/pull/18293) QUIC スタックを quicer-0.4.8（msquic 2.5.7）にアップグレードしました。CVE-2026-32179 のセキュリティアップデートを含みます。

- [#18357](https://github.com/emqx/emqx/pull/18357) [#18375](https://github.com/emqx/emqx/pull/18375) ノードの起動完了まで MQTT 接続を拒否するようになりました。これにより認証、認可、プラグインフックが有効になる前にリスナーがトラフィックを処理しなくなります。

  `GET /status` API は起動完了まで HTTP 503 を返し、ロードバランサーが新規接続を他ノードにルーティング可能にします。

  起動完了していないノードへのクラスタ参加要求は「後で再試行してください」というメッセージで拒否されます。

#### 永続ストレージ

- [#18143](https://github.com/emqx/emqx/pull/18143) 永続共有サブスクリプションで、サブスクライバーが別ノードに接続している場合に共有サブスクリプションリーダーとの通信が失敗し、CPU 使用率が異常に上昇する問題を修正しました。

#### ルールエンジン

- [#17957](https://github.com/emqx/emqx/pull/17957) `rule_engine.limit_selects_in_namespace = true` 設定時に複数のルールイベント（例：`$events/client/connack`）がグローバルネームスペースでルールをトリガーしない問題を修正しました。

- [#18049](https://github.com/emqx/emqx/pull/18049) `rule_engine.limit_selects_in_namespace = true` 設定時にアラームの有効化/無効化トリガーによるグローバルルールが発火しない問題を修正しました。

- [#18388](https://github.com/emqx/emqx/pull/18388) ネームスペースに属するルールの `republish` アクションを修正しました。`rule_engine.limit_selects_in_namespace` が有効な場合（デフォルト）、再パブリッシュされたメッセージはルールのネームスペース（`<namespace>/<topic>`）下でパブリッシュされます。これにより `republish` アクションがルールと同じネームスペース境界を遵守します。すでに `<namespace>/` で始まるレンダリング済みトピックは変更されません。`rule_engine.limit_selects_in_namespace = false` に設定すると従来の動作を維持します。

#### データ統合

- [#17859](https://github.com/emqx/emqx/pull/17859) MQTT コネクターで IPv6 ブローカーへの接続を修正しました。

  以前は IPv6 リテラル（例：`[::1]:1883`）が保存時に `bad_host_port` バリデーションエラーで拒否され、IPv6 アドレス（`AAAA`）のみに解決されるホスト名は IPv4 で接続しようとして「ホスト解決不可」エラーになっていました。

  サーバーアドレスパーサーはブラケット付き IPv6 リテラル（例：`[::1]`、`[::1]:1883`、`mqtt://[::1]:1883`）を受け入れ、MQTT コネクターは接続時に IPv6 プロービングを有効にして IPv6 専用ブローカーに到達可能にしました。

  MQTT コネクターとクラスターリンクの `server` アドレスは公式 MQTT URI スキーム `mqtt`（平文 TCP）と `mqtts`（TLS）を受け入れます（例：`mqtt://broker:1883`、`mqtts://broker:8883`）。スキームなしの `host:port` も引き続き受け入れます。その他のスキームは `unsupported_scheme` バリデーションエラーで拒否されます。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTP コネクターの更新後にアクションバッファワーカーがブロックされ、メッセージが次のリトライ間隔までキューに残る問題を修正しました。

- [#17955](https://github.com/emqx/emqx/pull/17955) GreptimeDB 非同期バッチが低書き込みレート時にヘルスチェック後もフラッシュされない問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) Kafka または Pulsar コネクターがヘルスチェックタイムアウト時に `disconnected` 状態に遷移し、内部キューを再生成する問題を修正しました。現在は `connecting` 状態に遷移します。

- [#17970](https://github.com/emqx/emqx/pull/17970) SSRF 保護有効時に、ポリシーでブロックされたアドレスを持つ既存コネクターが原因でコネクター管理操作が妨害される問題を修正しました。

  以前は SSRF 保護有効化（または拒否リスト拡張）後に既存コネクターが存在すると、無関係なコネクター操作が内部エラーで失敗し、影響を受けたコネクターの削除時にアクションやルールは削除済みでもコネクターが残ることがありました。

  SSRF 保護は HTTP と MQTT コネクターに適用され、作成・更新時にブロックされたアドレスは拒否されます。コネクターの有効化・無効化・削除はブロックされず、他のコネクター種別は対象外です。

- [#17973](https://github.com/emqx/emqx/pull/17973) Kafka プロデューサーアクションのリトライメトリクスを修正しました。アクションの `retried`、`retried.success`、`retried.failed` カウンターは、ブローカー再接続後に内部バッファが再送したメッセージを反映し、オペレーターがリトライメッセージの最終結果を判別可能になりました。以前は内部リトライ回数に関わらずこれらのカウンターは常に `0` でした。`success` と `failed` カウンターは影響を受けず二重計上されません。

- [#17982](https://github.com/emqx/emqx/pull/17982) GCP PubSub コンシューマーが HTTP/2 を使用し、タイムアウト時にプルリクエストをキャンセルするようになりました。これにより GCP サーバーにリクエスト終了が明確に通知され、メッセージのリースが新しいプルリクエストに移譲されやすくなり、テールレイテンシが低減します。

- [#18055](https://github.com/emqx/emqx/pull/18055) クラスター内の異なるノードで Snowflake Streaming アクションが以下のエラーで失敗し始める問題を修正しました。

  ```
  {unrecoverable_error,#{body => <<"{\"code\":\"STALE_CONTINUATION_TOKEN_SEQUENCER\",\"message\":\"Channel sequencer in the continuation token is stale. Please reopen the channel\"}">>,...
  ```

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリで draft-06 JSON Schema の `examples` アノテーションを使用すると有効なデータが無効と判定される問題を修正しました。

- [#18174](https://github.com/emqx/emqx/pull/18174) MQTTコネクターは、サーバーアドレスのスキームとSSL設定が不整合な場合に明確なエラーメッセージを報告します（例：SSL無効で`mqtts://`指定など）。

  以前はTLSポートへのプレーンTCP接続を試みて内部エラーと騒々しいログが発生していました。サーバーから非MQTTデータを受け取った場合も明確な説明を出力します。

- [#18193](https://github.com/emqx/emqx/pull/18193) GCP Pub/Sub コンシューマーのコネクターまたはソースで「Test Connection」を実行すると、稼働中のソースが `disconnected`（理由は `timeout`）と表示され、手動で無効化して再度有効にするまで復旧しない問題を修正しました。

  影響を受けるバージョンは 6.1.3 と 6.2.2 です。

  以前は接続テスト用の一時ワーカープールと稼働中のソースのプールがヘルスステータスの管理情報を共有していたため、一時プールの破棄時に稼働中のソースの情報も失われていました。現在はプールごとに管理するため、接続テストは稼働中のソースに影響しません。旧バージョンで起動したコンシューマーにも新しい管理方式を適用するため、ホットアップグレード時に再起動するフックを追加しました。

- [#18198](https://github.com/emqx/emqx/pull/18198) JSONスキーマレジストリの2つの問題を修正しました：

  - 非ASCII文字（例：中国語のプロパティ名や例値）を含むスキーマがHTTP API経由で登録可能になりました。以前は内部`badarg`エラーで登録に失敗していました。
  - 非ASCII文字を含む定義名への`$ref`参照が、パーセントエンコード形式（例：`#/definitions/%E5%A7%93%E5%90%8D%E7%B1%BB%E5%9E%8B`）および生のUTF-8形式の両方で検証・デコード時に正しく解決されるようになりました。以前は解決に失敗し、内部`badmatch`エラーが発生していました。

  さらに、ペイロードがJSONスキーマに準拠しない場合、ルールエンジンのデコード時に内部エラーではなく明確なスキーマ検証エラーが発生します。

- [#18242](https://github.com/emqx/emqx/pull/18242) データレイヤーコネクターでデータベースや認証情報が空欄の場合に`function_clause`で失敗する問題を修正し、明確な設定エラーを報告するようにしました。

- [#18270](https://github.com/emqx/emqx/pull/18270) GreptimeDBコネクターが強制停止後に残った古いgRPCチャネルで再起動に失敗する問題を修正しました。

- [#18274](https://github.com/emqx/emqx/pull/18274) Tablestoreコネクターのヘルスチェックが毎回全時系列テーブルを列挙する問題を修正しました。ヘルスチェックは設定された`probe_table_name`に対する`DescribeTimeseriesTable`プローブを使用し、未設定時のみ全時系列テーブル列挙にフォールバックします。

- [#18299](https://github.com/emqx/emqx/pull/18299) SnowflakeコネクターのTLS（`ssl`）設定がアウトバウンドHTTPS接続（ストリーミング・集約モード両方）に適用されていなかった問題を修正しました。`verify`、`cacertfile`、クライアント証明書、`server_name_indication`などの設定は受け入れられ表示されていましたが実際の接続には反映されていませんでした。設定値は正しく反映されます。`ssl`設定をカスタマイズしなかったコネクターは従来の動作を維持します。

- [#18302](https://github.com/emqx/emqx/pull/18302) Elasticsearchアクションの `index` と `id` 値をリクエストパス作成時にURLエンコードするようにしました。`#` や `/` などの文字がテンプレート値内にあってもリクエストターゲットを変更せず、JSONリクエストボディには影響しません。

- [#18303](https://github.com/emqx/emqx/pull/18303) Sparkplug Bのエイリアス名マッピングはMQTTクライアントが直接パブリッシュしたメッセージのみで維持されます。ブリッジや内部経路経由のメッセージは共有しません。これにより、あるパブリッシャーのマッピングが他のパブリッシャーのメトリックに適用されることを防ぎます。結果として、`spb_decode` はMQTTブリッジ経由のデータメッセージでエイリアスをメトリック名に解決しなくなりました。

#### クラスター

- [#17995](https://github.com/emqx/emqx/pull/17995) 永続化された `mqtt.max_packet_size` がローカル設定と異なるクラスターに参加する際にノードが終了する問題を修正しました。EMQX はリスナー起動前にリスナー更新の副作用をスキップし、EMQX アプリケーション起動時に同期済み設定からリスナーを作成します。

- [#17999](https://github.com/emqx/emqx/pull/17999) コミュニティ（シングルノード）ライセンスのノードがクラスター対応ライセンスを持つノードのクラスターに参加すると、起動時にクラッシュを繰り返す問題を修正しました。

  以前はライセンスの複製前に参加が完了すると、`SINGLE_NODE_LICENSE` エラーで起動に失敗し、自動再起動を繰り返す場合がありました。現在は起動前に一定の猶予期間を設けてライセンスの同期を待ちます。どのノードもクラスター対応ライセンスを取得しない場合は、猶予期間の終了後に引き続き拒否されます。

- [#18077](https://github.com/emqx/emqx/pull/18077) ノードが完全に起動する前に `cluster join` リクエスト（CLI または API）を受信するとクラッシュする問題を修正しました。起動中に内部データベースを再起動しようとし、ノード全体がダウンしていました。こうしたリクエストは明確なエラーメッセージで拒否され、ノード起動後に再試行する必要があります。

- [#18277](https://github.com/emqx/emqx/pull/18277) `cluster.hocon` への設定変更永続化の信頼性を改善しました。更新はファイルの原子置換前に書き込みと同期を行い、バックアップ用の前ファイル読み込み失敗が新設定保存を妨げなくなりました。

- [#18287](https://github.com/emqx/emqx/pull/18287) クラスター内ノードがリクエスト処理中に到達不能または失敗した場合の REST API の耐障害性を改善しました。RPC が完了しない場合、以前は不透明な 500 エラーや一部失敗を含む成功応答を返していたエンドポイントが説明的なエラー応答を返し、クラスター全体の読み取りは到達可能ノードの結果にグレースフルに劣化します。

  対象領域：プラグイン一覧・詳細・設定、クライアント一覧（v2）、トレースログのストリーミング・ダウンロード、特定ノードからの HOCON 設定読み取り、特定ノードの遅延メッセージ削除、トピックメトリクスリセット、データバックアップインポート、ノード単位のアクション/ソース操作、ルール一覧、ファイル転送ダウンロード、メッセージキュー削除。保持メッセージ再インデックスとセッションテイクオーバーも到達不能ノードを許容します。

- [#18347](https://github.com/emqx/emqx/pull/18347) コアノードでキー削除時にテーブル不整合を引き起こす Mnesia RocksDB バックエンドの問題を修正しました。

  EMQX ではこれによりダッシュボードのログインロック解放遅延やスキーマレジストリのディスク容量浪費が発生していました。

- [#18383](https://github.com/emqx/emqx/pull/18383) 無効な Unicode エスケープシーケンスを含む設定を `PUT /configs` で送信すると内部エラーになる問題を修正しました。今後は無効なエスケープを示すバリデーションエラーを返します。

#### アクセス制御

- [#17806](https://github.com/emqx/emqx/pull/17806) データバックアップのインポート・エクスポートエンドポイントを最小権限の原則に合わせました。`user_management` と `api_key_management` の両方を含まないスコープセットのダッシュボードユーザーは、`dashboard_users` または `api_keys` テーブルセットを含むアーカイブのインポート・エクスポートができなくなりました。グローバル管理者および必要なスコープを持つ API キー呼び出しは影響を受けません。

- [#17853](https://github.com/emqx/emqx/pull/17853) コネクターのデバッグログにおける機密 HTTP リクエストヘッダーのマスキングを改善しました。`x-api-key`、`x-auth-token`、`api-key`、`cookie` ヘッダーは `Authorization` / `Proxy-Authorization` と同様にコネクター状態内でシークレットとして扱われ、トレース/デバッグレベルで状態が出力されても値は表示されません。共有ヘッダーマスキングヘルパーはコネクターのテンプレートパーサーが生成する iolist 形式のヘッダー名も認識するようになりました。

- [#17871](https://github.com/emqx/emqx/pull/17871) ネームスペース外でスーパーユーザーを作成することが、ビルトインデータベースユーザーの一括インポートやブートストラップファイル経由で拒否されるようになりました。これはユーザー管理 API と整合します。該当行は失敗として報告され、保存されません。

- [#17974](https://github.com/emqx/emqx/pull/17974) 接続ログで生の MQTT パケットデータがデフォルトでマスクされるようになりました。診断用に信頼済みクライアント IP アドレスをリスナーごとに許可リスト化可能です。

- [#18005](https://github.com/emqx/emqx/pull/18005) CLI 監査ログに機密コマンド引数が記録される問題を修正しました。

- [#18009](https://github.com/emqx/emqx/pull/18009) 管理者および API キーレコードのスコープ処理を、ロールの暗黙的なデフォルトスコープ（`unset` 表示）を使う場合に一貫化しました。読み書きは `unset` 相当のスコープリストを受け入れ、これらのレコードは固定リストではなく将来のリリースで追加されるスコープを自動的に得る暗黙的スコープを保持します。

  - ダッシュボードユーザー API でデフォルト管理者のメモ（説明）だけを編集しても失敗しなくなりました。ユーザー API はロールの暗黙的完全セットに一致するスコープリスト（`unset` 値も含む）を「明示的スコープなし」と扱います。
  - [#18196](https://github.com/emqx/emqx/pull/18196) API キーの作成・更新リクエストも同様の `unset` 相当スコープリストを受け入れ、読み取り時に返された値を再送信しても失敗しなくなりました。
  - [#18221](https://github.com/emqx/emqx/pull/18221) デフォルト管理者は起動時に明示的スコープリストで作成されなくなり、明示的リストを持つ既存のレコードは起動時に暗黙的形式に更新されます。

- [#18146](https://github.com/emqx/emqx/pull/18146) ダッシュボードおよび管理 API のスコープベース認可を強化し、同等のリクエストパス間でアクセス制御チェックが一貫して適用されるようにしました。

- [#18177](https://github.com/emqx/emqx/pull/18177) `frame_parse_error` ログが `allow_log_packet_data_from` で許可されていないクライアントのパケットデータを `received_prefix` に露出する問題を修正しました。

- [#18204](https://github.com/emqx/emqx/pull/18204) インポート時のデータバックアップアーカイブの検証を強化し、バックアップファイルの内容が対象テーブルにのみ復元されるようにしました。

- [#18225](https://github.com/emqx/emqx/pull/18225) API キーブートストラップファイルのエントリに含まれるスコープが読み込み時にドロップされる場合の警告を改善しました。ドロップ理由ごとにスコープ名をグループ化し、未知のスコープ名、パブリッシャーロールに許可されないスコープ、他のスコープと組み合わせられない特権スコープに分類します。以前はすべて未知のスコープ名として報告されていました。

- [#18314](https://github.com/emqx/emqx/pull/18314) HTTP API 経由で JSON サービスアカウント認証を使う GCP コネクター（GCP PubSub Producer/Consumer、BigQuery）を読み取る際、サービスアカウント JSON 値をマスクするようにしました。

- [#18330](https://github.com/emqx/emqx/pull/18330) 読み取り専用 REST エンドポイントでのシークレットマスキングを強化しました。対象はリスナー、ExHook、監査ログエンドポイントです。

- [#18344](https://github.com/emqx/emqx/pull/18344) HOCON を 0.46.3 にアップグレードしました。このリリースでは配列型設定フィールド内の機密値を `******` と表示し、設定検証エラーログに機密フィールド値を出力しなくなりました。

- [#18386](https://github.com/emqx/emqx/pull/18386) クエリ文字列認証を使う InfluxDB v1 コネクター（Datalayers コネクター含む）でパスワードがログに漏洩する問題を修正しました。パスワードがクライアントの `path` および `auth_path` フィールドの一部として平文で記録されていました。

- [#18391](https://github.com/emqx/emqx/pull/18391) 認証キャッシュキーの衝突を修正しました。フィールド値を連結したバイト列が同一になる異なる認証情報がキャッシュエントリを共有し、あるクライアントが別のクライアントのキャッシュ済み認証結果をキャッシュ TTL 内に受け取る可能性がありました。

#### マルチテナンシー

- [#17807](https://github.com/emqx/emqx/pull/17807) ネームスペース管理者向けに、ネームスペースごとに独立したバックアップ領域を設けました。`/data/export`、`/data/import`、`/data/files`、`/data/files/:filename` でのエクスポート、アップロード、一覧表示、ダウンロード、インポート、削除は自分のネームスペースに限定され、グローバルや他のネームスペースのバックアップは閲覧、ダウンロード、削除できません。

  グローバル管理者はデフォルトで従来のバックアップを含むグローバルバックアップを管理します。`GET` または `DELETE /data/files` と `GET /data/files/:filename` に `namespace` クエリパラメーターを指定すると、特定のネームスペースのバックアップを確認または削除できます。

- [#17975](https://github.com/emqx/emqx/pull/17975) `/tracing` 設定エンドポイント（`PUT /api/v5/tracing`）の操作をグローバル管理者に制限しました。ネームスペーススコープのダッシュボード管理者および API キーはグローバルな `[trace]` 設定を変更できず、HTTP 403 を返します。

- [#18008](https://github.com/emqx/emqx/pull/18008) データバックアップ：グローバル管理者は `namespace` クエリパラメータを渡してネームスペーススコープのバックアップをインポートまたはアップロード可能になりました。これは一覧表示・ダウンロードと整合します。以前はネームスペーススコープのバックアップを直接インポートすると失敗し、アップロードはグローバルスコープに移動して成功していました。両者の動作を統一しました。ネームスペーススコープ管理者は操作対象が自身のネームスペースに限定されます。

- [#18117](https://github.com/emqx/emqx/pull/18117) ネームスペース削除時に、そのネームスペースのビルトインデータベース認証ユーザー（パスワードベースと SCRAM 両方）および認可ルールも削除されるようになりました。以前はこれらレコードがネームスペース削除後も残存し、同名ネームスペース再作成時に復活していました。

  さらに新 CLI コマンド `emqx ctl mt purge_ns <namespace>` を追加し、ネームスペースを削除して関連データを完全にパージ可能にしました。このコマンドは冪等で、ネームスペースの存在を要求しません。削除処理が中断された場合の最終手段として利用できます。

- [#18164](https://github.com/emqx/emqx/pull/18164) 名前空間内でのバックアップインポート時のフィードバックを改善しました。対象の名前空間に属さないアーカイブ（例えば別の名前空間からエクスポートされたものやグローバルバックアップ）をインポートしようとした場合、何もインポートされず成功したように見えるのではなく、明確なエラーを返すようになりました。グローバル管理者は引き続き `namespace` クエリパラメータを使って特定名前空間のバックアップを復元できます。

  グローバルバックアップは完全なクラスターのスナップショットになりました。グローバルエクスポートはすべての名前空間の設定を含み、グローバルインポートは各名前空間の設定をそれぞれの名前空間に復元します。名前空間を持たないクラスターは、以前とまったく同じアーカイブを生成・読み込みします。

- [#18222](https://github.com/emqx/emqx/pull/18222) ネームスペース管理者APIキーはネームスペースダッシュボードユーザーと同じデフォルトスコープリストを取得します。特に`publish`スコープはデフォルトから除外されます。`publish`はグローバル専用APIであり、ネームスペースAPIキーは使用できません。`publish`を含む明示的スコープリストで新規作成または既存APIキーの変更は検証エラーとなります。既存APIキーは影響を受けず、保存済みスコープリストはそのまま機能します。

- [#18227](https://github.com/emqx/emqx/pull/18227) 削除された管理名前空間のクライアントが、非同期のクライアントキック処理中に一時的に名前空間のレート制限なしでパブリッシュできてしまう問題を修正しました。

- [#18339](https://github.com/emqx/emqx/pull/18339) データバックアップインポートの分離問題を修正しました。アップロードされたアーカイブが他のネームスペースのバックアップファイルを削除・書き込みできていました。インポートは呼び出し元のネームスペースディレクトリ内で展開・クリーンアップされます。シンボリックリンクやハードリンクを含むバックアップアーカイブは拒否されます。

- [#18372](https://github.com/emqx/emqx/pull/18372) [#18378](https://github.com/emqx/emqx/pull/18378) ネームスペースのバックアップファイルおよび管理証明書バンドル操作は常にそのネームスペースのディレクトリ内に限定されるようにしました。`.`、`..`、空文字、パス区切り文字を含む名前のネームスペースは操作できません。

#### ゲートウェイ

- [#17796](https://github.com/emqx/emqx/pull/17796) UDP ソースポートが最近切断されたデバイスと同じポートから新デバイスが接続した際に MQTT-SN ゲートウェイクラッシュする問題を修正しました。ループバックや NAT 環境で OS や NAT ボックスが同一ポートを再割り当てすることが多い状況で発生します。古いチャネルは正常に破棄され、新接続は新規セッションとして処理されます。

- [#17805](https://github.com/emqx/emqx/pull/17805) ゲートウェイの再読み込みで、無効な設定やリスナーポートの競合により途中で中断した場合に `already_started` エラーが発生する問題を修正しました。失敗時のロック保持プロセスを自動回収し、次回の `load` やオペレーターの再試行がクリーンな状態から開始されます。

- [#17815](https://github.com/emqx/emqx/pull/17815) MQTT-SN UDP セッションルーティングを修正しました。UDP ソースタプルが変化または再利用された場合、`esockd_udp_proxy` を通じてパケットの ClientId によるルーティングを行い、スリープ中のセッションが異なる UDP ソースタプルから再開可能にしつつ、再利用された UDP ソースタプルが別 ClientId のパケットを古いセッションに送らないようにします。

- [#17888](https://github.com/emqx/emqx/pull/17888) LwM2M ゲートウェイが登録・更新 MQTT レポートに `password`、`secret`、`private_key`、`access_token` といった機密 REGISTER クエリフィールドを含める問題を修正しました。

- [#18051](https://github.com/emqx/emqx/pull/18051) CoAP デバッグログが機密 URI クエリ値を漏洩する問題を修正しました。

#### プラグイン

- [#17861](https://github.com/emqx/emqx/pull/17861) ノード起動やクラスター再参加時に、クラスターのプラグイン設定に存在しないローカルプラグインパッケージを削除しないようにし、以前のプラグイン起動動作を復元しました。

- [#17884](https://github.com/emqx/emqx/pull/17884) クラスターのプラグイン設定に存在せずローカルで実行されていない古いプラグイン展開ディレクトリを無視するようにプラグイン管理 HTTP API を修正しました。これらの古いパッケージはプラグイン一覧・詳細・設定・スキーマ応答に表示されず、プラグイン操作 API で操作できず、HTTP インストール API での再インストールを妨げません。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。ノード起動時や HTTP API アクセス時に、展開済みで `plugins.states` に有効・無効のいずれにも登録されていないプラグインパッケージがある場合はエラーをログに記録します。

- [#17932](https://github.com/emqx/emqx/pull/17932) CLI でプラグインをインストールする際の `failed_to_get_plugin_config_from_cluster` 警告のノイズを削減しました。`emqx ctl plugins install` コマンドは HTTP API と同様に新規インストール時にクラスタ設定検索をスキップする `fresh_install` モードでインストールします。これによりクラスター内の各ノードで繰り返される `config_not_found_on_node` 警告を回避します。`emqx ctl plugins install` にクラスタ全体インストール用の `--cluster` フラグを追加しました。指定時はプラグインパッケージを全稼働ノードに配布・インストールします。

- [#18018](https://github.com/emqx/emqx/pull/18018) プラグインパッケージインストール時にパッケージのアプリケーション宣言、設定スキーマ、デフォルト設定の検証前にコードをロードしていた問題を修正しました。

- [#18153](https://github.com/emqx/emqx/pull/18153) [#18172](https://github.com/emqx/emqx/pull/18172) プラグイン設定 API で JSON のルート値の型が正しくない場合、`500 INTERNAL_ERROR` の代わりにわかりやすい検証エラーを返すようにしました。

- [#18304](https://github.com/emqx/emqx/pull/18304) UNS Governance プラグインで、ガバナンス対象トピックへのすべてのパブリッシュでメッセージペイロードの検証を行うようにしました。以前は認可キャッシュがウォーム状態の間、同一トピックへの繰り返しパブリッシュでペイロード検証がスキップされることがありました。

- [#18333](https://github.com/emqx/emqx/pull/18333) `emqx_plugins` をアプリケーション依存リストに含むプラグインのノード再起動後の起動失敗を修正しました。

  プラグインはプラグインサブシステム起動中に起動されます。`emqx_plugins` を依存に含むプラグインはプラグインサブシステムの起動完了を待つためタイムアウトし、ノード再起動後に有効だが実行されていない状態になります。EMQX はこの依存宣言を無視し、プラグイン作者に削除を促す警告をログに出します。

  タイムアウトでプラグイン起動に失敗した場合、エラーログに当時実行されていなかった依存アプリケーションが一覧表示されます。

- [#18337](https://github.com/emqx/emqx/pull/18337) すべての EMQX アプリケーション起動完了後にプラグインを起動するように変更しました。プラグインは任意の EMQX アプリケーションを `applications` リストに宣言可能です。以前は起動シーケンスの後半で起動するアプリケーション（例：`emqx_management`）を宣言したプラグインはノード再起動後に起動失敗していました。

#### 可観測性

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheus でパブリッシュクオータ超過パケットメトリクスを `emqx_packets_publish_quota_exceeded` として公開しました。

- [#18114](https://github.com/emqx/emqx/pull/18114) ノードがクラスター参加中にダッシュボードメトリクス API（`GET /api/v5/monitor_current` および `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加中ノードがアプリケーションを再起動している間はメトリクスのサンプリングに失敗しますが、この失敗を許容し、残りの到達可能ノードの集計値を返し、警告ログを出すようにしました。

  また、`DELETE /api/v5/monitor` の成功時に毎回ログされていた不要な `clear_monitor_metrics_rpc_errors` 警告を修正しました。

- [#18183](https://github.com/emqx/emqx/pull/18183) マルチテナンシー機能が有効でない場合に Prometheus メトリクス収集が繰り返し失敗し（スクレイプごとにエラーをログ出力）、収集が停止する問題を修正しました。ネームスペーススコープのセッション、認証、認可メトリクスは対応機能が無効な場合は単に省略されます。

- [#18292](https://github.com/emqx/emqx/pull/18292) 存在しないネームスペースの `/prometheus/namespaced_stats` エンドポイントがゼロ値メトリクスを返す問題を修正しました。要求されたネームスペースが不明な場合はメトリクスを出力から省略し、すべてのネームスペースのメトリクス収集と整合させました。

#### ファイル転送

- [#18069](https://github.com/emqx/emqx/pull/18069) ファイル転送ファイル一覧 API（`GET /api/v5/file_transfer/files`）が非 ASCII 文字（例：漢字）を含むファイル名のファイル一覧取得時に 500 エラーになる問題を修正しました。

- [#18315](https://github.com/emqx/emqx/pull/18315) MQTT ファイル転送のファイル一覧およびダウンロード REST エンドポイントをグローバル（非ネームスペース）ダッシュボードユーザーおよび API キーのみに制限しました。ネームスペースユーザーおよび API キーは自身のネームスペース外のクライアントがアップロードしたファイルを読み取れなくなりました。

#### デプロイメント

- [#17877](https://github.com/emqx/emqx/pull/17877) `emqx-enterprise` Helm チャートがノードのホスト名に `svc.cluster.local` をハードコードしていた問題を修正しました。DNS ドメインが `cluster.local` でない Kubernetes クラスターでノードが解決不能な FQDN を名乗り、Erlang 分散が開始できずクラスター形成に失敗していました。ホスト名はチャートの `clusterDomain` 値に合わせて設定されるようになりました。

#### AI 相互運用性

- [#17936](https://github.com/emqx/emqx/pull/17936) HTTP APIでグローバルネームスペースに属するA2Aカードのフォーマットを修正しました。以前は文字列 `"global"` と表示されていましたが、`null` として特定ネームスペースと区別されます。

## 6.2.2

*リリース日: 2026-07-02*

EMQX 6.2.2 にアップグレードする前に、互換性のない変更点と既知の問題を必ず確認してください。

### 強化点

#### クラスター

- [#17530](https://github.com/emqx/emqx/pull/17530) クラスターリンクは非コミュニティライセンスが必要になりました。デフォルトのコミュニティライセンス下では設定済みリンクは非アクティブ（メッセージ転送やルート複製なし）となり、REST API は非コミュニティライセンスのロードを促す明確なヒント付きでリンク有効化を拒否します。リンクの無効化・削除は引き続き可能で、レガシー設定の整理に利用できます。ライセンスアップグレード後はダッシュボードや REST API からノード再起動不要でリンクを有効化可能です。

- [#17549](https://github.com/emqx/emqx/pull/17549) EMQX Backup Sync プラグインを追加しました。データバックアップ API を使い、プライマリクラスターからセカンダリクラスターへ選択した設定を定期的に同期します。プラグインはプライマリクラスターへの HTTPS 呼び出しに TLS オプションを設定可能です。

- [#17620](https://github.com/emqx/emqx/pull/17620) ルーティングテーブルの検査・調整用オペレーター向け診断モジュール `emqx_router_tool` を追加しました。`emqx ctl eval` で実行します。以下のヘルパーを提供します：

  - `cluster_schema_view/0`：各クラスター ノードが使用するルートストレージスキーマを報告。
  - `scan_missing_routes/0,1`：ローカルサブスクリプションテーブルをストリームし、このノードにルートエントリが存在しないトピックを報告。2パスで実行し、スロットリングされ、同時のサブスクライブ・アンサブスクライブを許容。
  - `reconcile_missing_routes/0,1`：既存の `emqx_router:add_route/2` API を使い欠落ルートを再追加。

  スキーマ非依存でライブクラスター上で安全に実行可能です。

#### マルチテナンシー

- [#17665](https://github.com/emqx/emqx/pull/17665) マルチテナンシーアプリにネームスペースごとのドロップメッセージ数・ドロップ配信数カウンターを追加しました。これらは既存のネームスペース別メトリクスとともに `/api/v5/prometheus/namespaced_stats` で `namespace` ラベル付きで公開されます。オペレーターはログ調査なしに Prometheus からテナントごとのドロップ率を診断可能です。

  既知の制限：QoS 2 PUBREL 待機タイムアウトドロップはまだネームスペース別帰属されません。これはドロップパスがグローバルカウンターを増加させるのみで `message.dropped` フックを発火しないためです。

- [#17711](https://github.com/emqx/emqx/pull/17711) ビルトインデータベース認証ユーザー HTTP API でネームスペース選択を一貫化し、削除済みネームスペースに残ったレコードのクリーンアップを可能にしました。

  以前はユーザー作成時のみリクエストボディで `namespace` フィールドを受け入れ、更新・削除は `ns` クエリパラメータのみ受け入れていました。更新・削除エンドポイントもリクエストボディの `namespace` を受け入れるようになり、両方指定時は `ns` クエリパラメータが優先されます。ユーザー一覧は引き続き `ns` クエリパラメータを使用します。

#### アクセス制御

- [#17564](https://github.com/emqx/emqx/pull/17564) 強化されたセキュリティプロファイルで認可バックエンド障害時にフェイルクローズ動作を追加しました。強化モードではバックエンド障害や不正な応答はアクセス拒否となり、従来モードは既存の無視およびフォールバック動作を維持します。

- [#17589](https://github.com/emqx/emqx/pull/17589) 強化されたセキュリティプロファイルでアクセス制御フックコールバック障害時にフェイルクローズ動作を追加しました。認証・認可フックコールバックのクラッシュは無視されずアクセス拒否となります。

- [#17674](https://github.com/emqx/emqx/pull/17674) 強化されたセキュリティプロファイルで認証バックエンド障害や不正応答時にフェイルクローズ動作を追加しました。従来動作は `authentication_settings.ignore_backend_failures` で維持可能です。

- [#17696](https://github.com/emqx/emqx/pull/17696) 強化されたセキュリティプロファイルで JWKS エンドポイントの TLS 証明書検証をデフォルトで有効化し、JWKS キーが利用不可の場合は提示された JWT を拒否し、JWT 資格情報が欠如した場合は拒否するようにしました。

#### データ統合

- [#17481](https://github.com/emqx/emqx/pull/17481) MQTT ブリッジのイングレス（ソース）サブスクリプションに `retain_as_published` オプションを追加しました。ブリッジが MQTT 5.0 でリモートブローカーに接続し、`retain_as_published = true` の場合、転送メッセージの元の `retain` フラグを保持し、上流の保持メッセージを忠実に再パブリッシュします。デフォルトは `false` で既存動作を維持します。`proto_ver` が `v3` または `v4` の場合は無効です。

  また、`bridge_mode = true` と `proto_ver = v5` の同時設定時に警告ログを出すようにしました。MQTT 5.0 では従来のブリッジモードフラグは無効であり、個別サブスクリプションで `retain_as_published` を設定してください。

- [#17508](https://github.com/emqx/emqx/pull/17508) PostgreSQL および TimescaleDB コネクター接続時に `application_name` スタートアップパラメータを `emqx` に設定しました。

  これにより PostgreSQL のログや `pg_stat_activity` などで EMQX のデータベースセッションを識別しやすくなります。

- [#17576](https://github.com/emqx/emqx/pull/17576) GreptimeDB コネクターで既存の `ssl.ciphers` フィールドを通じた TLS 暗号スイート設定をサポートしました。暗号リスト指定時はそのスイートに限定され、サポート外の暗号はコネクター起動時に拒否されます。

- [#17594](https://github.com/emqx/emqx/pull/17594) Google Cloud Pub/Sub および BigQuery コネクターの `service_account_json` 値に `file://` シークレットファイルを指定可能にし、外部ファイルからサービスアカウント認証情報を注入できるようにしました。

#### 可観測性

- [#17558](https://github.com/emqx/emqx/pull/17558) `GET /monitor_current` HTTP API に新たに `rules_matched` と `actions_executed` のメトリクスおよびレートを追加しました。これらはマッチしたルール数とアクション実行率（成功＋失敗）を追跡します。

  また、非バッチモード（`batch_size = 1`）での `actions.executed` の過小計測を修正しました。カウンターはバッファワーカーテレメトリのフラッシュウィンドウに依存せず、アクションコールバック呼び出しごとに1回インクリメントされます。

- [#17712](https://github.com/emqx/emqx/pull/17712) オペレーターがリモートコンソールから呼び出せる診断モジュール `emqx_session_tool` を追加しました。`emqx_session_tool:top_by(mqueue_len)` などで多接続クラスターのセッションをゲージやカウンター値で上位 K 件まで抽出できます。`mqueue_dropped` や `inflight_cnt` などの指標にも対応し、クライアント一覧を手動でページ送りせずに負荷の高いセッションを特定できます。チャネルレジストリをストリームし、上限付きトップK結果のみ保持し、接続プロセスにメッセージを送らずにセッションメトリクスをキャッシュから読み取ります。`emqx_session_tool:cluster_top_by/1` はクラスター全ノードで集約します。

- [#17758](https://github.com/emqx/emqx/pull/17758) Prometheus の `emqx_messages_retained` カウンターが実際の保持メッセージの書き込み回数を示すようになりました。以前はメトリクスが公開されていても加算されず、常に 0 でした。現在は保持メッセージの保存に成功するたびに加算されます。

### バグ修正

#### コア MQTT 機能

- [#17540](https://github.com/emqx/emqx/pull/17540) SSL リスナーで `password = "file://..."` を設定し、キーファイルが暗号化されている場合に設定検証が `bad_password_or_invalid_keyfile` で失敗する問題を修正しました。`file://` 参照は実行時だけでなく検証時にも解決されるようになりました。

- [#17569](https://github.com/emqx/emqx/pull/17569) MQTT v5 のユーザープロパティ解析コストを二次関数的から線形に削減しました。

  以前は多数のユーザープロパティを含む CONNECT、PUBLISH、SUBSCRIBE パケットで、各プロパティをリスト末尾に追加するため所有接続プロセスのスケジューラ時間が超線形に増加していました。解析はエントリ数に対して線形にスケールし、ワイヤ順序は保持されます。

- [#17731](https://github.com/emqx/emqx/pull/17731) WS/WSS リスナーのオプション更新時に一時的な「アドレス使用中」エラーが発生する問題を修正しました。TLS 証明書のローテーションなどでリスナーを更新するとポート再バインドが発生し、OS が古いソケットを解放していない場合がありました。EMQX は再バインドを短時間リトライし、更新失敗を回避します。

- [#17798](https://github.com/emqx/emqx/pull/17798) 保持メッセージがワイルドカードサブスクリプションの QoS 制限ではなく元のパブリッシュ QoS で配信される問題を修正しました。

- [#17801](https://github.com/emqx/emqx/pull/17801) `ssl_opts.ciphers` バリデーターが OpenSSL または IANA/RFC 命名の暗号名を受け入れるようになりました。以前は OpenSSL 形式のみ認識し、IANA 名（例：`TLS_ECDHE_ECDSA_WITH_AES_256_GCM_SHA384`）は `bad_ciphers` として拒否されていました。TLS 1.3 暗号は IANA と OpenSSL 名が同一のため影響ありません。

#### キューとストリーム

- [#17515](https://github.com/emqx/emqx/pull/17515) QoS 0 を使うメッセージキューサブスクリプションが、キューサブスクライバーのローカルインフライトウィンドウが満杯になるとメッセージ受信を停止する問題を修正しました。

- [#17529](https://github.com/emqx/emqx/pull/17529) QoS 0 メッセージがメッセージキューサブスクリプション経由で配信された際、内部的にアックされず、ローカルインフライト制限到達後にキューサブスクライバーがメッセージ受信を停止する問題を修正しました。

- [#17733](https://github.com/emqx/emqx/pull/17733) メッセージキューコンシューマーが永続ストレージサブスクリプション回復後に空のストリームバッファを復元できない問題を修正しました。

#### ルールエンジン

- [#17725](https://github.com/emqx/emqx/pull/17725) 6.0.3、6.1.2、6.2.1 で導入されたバグを修正しました。パブリッシュクライアントがテナントネームスペース（`client_attrs.tns`）を持つ場合、グローバルルールが `FROM` トピックでメッセージにマッチしなくなる問題です。

  `rule_engine.limit_selects_in_namespace` 有効時（デフォルト）、グローバルルールはシステム全体の可視性を保持し、任意のネームスペースのメッセージにマッチします。ネームスペース内作成ルールは自身のネームスペースに限定されます。ネームスペース制限を完全に無効化したい場合は `rule_engine.limit_selects_in_namespace = false` に設定可能です。

#### データ統合

- [#17568](https://github.com/emqx/emqx/pull/17568) Kafka クライアントライブラリ `brod` を 4.5.5 にアップグレードしました。

  コンシューマグループ：`member_id_required` エラーコードを返す古い Kafka ブローカー（例：2.2.0）からの参加応答でブローカー割当メンバー ID を尊重します。以前はエラー時にメンバー ID が破棄され、リトライが成功しませんでした。

- [#17579](https://github.com/emqx/emqx/pull/17579) Redis Sentinel コネクターでリソースごとに分離された Sentinel マネージャーを使用し、リソース停止時にクリーンアップするよう修正しました。これによりコネクター間で Sentinel 状態が共有される問題を回避します。

- [#17584](https://github.com/emqx/emqx/pull/17584) Snowflake 集約コネクターのヘルスチェックで返されるデータ量を制限しました。既存スキーマ数が非常に多い場合のみ効果があります。

- [#17588](https://github.com/emqx/emqx/pull/17588) Kinesis 統合のコネクターおよびアクションのヘルスチェックで返されるデータ量を制限しました。既存スキーマ数が非常に多い場合のみ効果があります。

- [#17595](https://github.com/emqx/emqx/pull/17595) S3 および S3 Tables 統合のコネクターのヘルスチェックで返されるデータ量を制限しました。既存バケット数が非常に多い場合のみ効果があります。

- [#17598](https://github.com/emqx/emqx/pull/17598) 認証が必要な MongoDB 8.0+ への接続失敗を修正しました。ドライバーは認証前に `buildInfo` を問い合わせて認証方式を選択していましたが、MongoDB 8.0 は認証済み呼び出し元に制限しています。ドライバーはプローブをスキップして SCRAM-SHA-1 を直接使用し、サポート対象のすべての MongoDB バージョンで受け入れられます。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracle アクションの準備・状態チェックで SQL を実行せずに解析し、サポートされないトップレベルの DDL/DCL/TCL 文を拒否するようにしました。プレースホルダーが最後のバインドパラメータの場合の 4000 バイト超テキストペイロード対応も改善しました。

- [#17625](https://github.com/emqx/emqx/pull/17625) GCP PubSub コンシューマーソースで、サービスアカウントに設定トピックのサブスクリプション作成権限がない場合に、権限付与後も `connected` 状態にならない問題を修正しました。

- [#17633](https://github.com/emqx/emqx/pull/17633) 6.1.2 および 6.2.1 で導入された問題を修正しました。TLS 経由の MQTT ブリッジおよびクラスターリンク接続が短時間のトラフィック後にスタックすることがありました。影響ノードは `unexpected_event ... ssl_passive ...` のエラーメッセージを繰り返しログに出していました。EMQX は `emqtt` 1.15.3 をバンドルし、このバグを修正しました。

- [#17649](https://github.com/emqx/emqx/pull/17649) GCP PubSub コンシューマーコネクターの起動・停止応答性を改善しました。以前は接続が遅延または多忙な場合、タイムアウトで設定と不整合な状態でコネクターが稼働し続けることがありました。

- [#17681](https://github.com/emqx/emqx/pull/17681) 準備済みステートメント無効時の PostgreSQL コネクターのバッチ書き込みを修正しました。

  同一接続での並行バッチが生の SQL 解析をインターリーブし、PostgreSQL プロトコルエラーで失敗していました。テーブル存在チェックもコネクターのワーカーで直列化し、バッチ実行とのインターリーブを回避します。

- [#17701](https://github.com/emqx/emqx/pull/17701) バッチ SQL テンプレートが行を返す場合（例：`SELECT ...`）に PostgreSQL アクションがわかりにくい `badarith` エラーを返す問題を修正しました。

  PostgreSQL アクションのバッチ処理は行返却 SQL をサポートしません。EMQX はクラッシュせず明確な未サポート SQL エラーを返します。

- [#17717](https://github.com/emqx/emqx/pull/17717) Confluent Producer コネクターで TLS ピア検証を有効化するオプションを追加しました。

- [#17718](https://github.com/emqx/emqx/pull/17718) GCP PubSub Producer/Consumer および BigQuery コネクターで TLS ピア検証を有効化するオプションを追加しました。

#### クラスター

- [#17586](https://github.com/emqx/emqx/pull/17586) グローバルセッションレジストリから古いエントリを定期的に削除する機能を追加しました。

  セッションの所有プロセスがクリーンな登録解除なしに死んだ場合、同一クライアント ID が再接続しなければレジストリ行が永続的に残ることがありました。これはネットワーク分断やコアノードのコンセンサスチェックタイムアウト時に発生します。

  各コアノードでスロットリングされたバックグラウンドスイープがこれらの行を削除します。スイープはノードごとに最大 1 秒あたり 500 行、10 分に 1 回以下の頻度で実行され、数百万セッションを持つレジストリでもブローカーのスループットに影響しません。

- [#17773](https://github.com/emqx/emqx/pull/17773) クラスター RPC レイヤーが予期せず中断した際に REST API や CLI の設定更新コマンドが `function_clause` でクラッシュする問題を修正しました。例：ノード起動やリカバリー中にクラスター RPC テーブルが未作成で `{no_exists, cluster_rpc_mfa}` が返る場合。こうした失敗は構造化エラーとして呼び出し元に返されます。

- [#17764](https://github.com/emqx/emqx/pull/17764) ノードがオフライン中にアンインストールされたプラグインがクラスター再参加後にノードに残る問題を修正しました。プラグイン起動時にクラスター設定に存在しないローカルプラグインパッケージを削除します。

#### アクセス制御

- [#17575](https://github.com/emqx/emqx/pull/17575) `emqx_username_quota` プラグインの競合状態を修正しました。ユーザー名ごとのセッションカウンターが実際のクライアント数と不整合になり、カウンターが 0 未満に減算されて削除される一方で、同時にセッション登録が増加すると増加分が失われていました。

- [#17644](https://github.com/emqx/emqx/pull/17644) `plain` パスワードハッシュアルゴリズムが大文字・小文字のみ異なるパスワードを認証時に受け入れる問題を修正しました。

- [#17646](https://github.com/emqx/emqx/pull/17646) JWT 認証で使用する JWKS 取得クライアントの HTTP/1.1 プロトコル準拠問題を修正しました。旧バージョンは Erlang/OTP `inets` HTTP クライアントの長年のデフォルトにより空の `TE:` ヘッダーを送信していました（inets 9.4.2 / OTP 28.1 で修正済み）。一部 ID プロバイダー（特に PingFederate）がこのリクエストを拒否します。EMQX は JWKS 取得時に明示的かつ有効な `TE: trailers` ヘッダーを送信するようになりました。

- [#17653](https://github.com/emqx/emqx/pull/17653) Prometheus 設定 API がプッシュゲートウェイヘッダーに保存された `Authorization` ヘッダー値を返すセキュリティ問題を修正しました。API はこれらの値を応答でマスクします。

- [#17654](https://github.com/emqx/emqx/pull/17654) `POST /authentication` で認証器作成時に JWT HMAC シークレット、HTTP `Authorization` ヘッダー、リクエストボディパスワードなどのプロバイダーシークレットをマスクせずに返す問題を修正しました。作成応答は一覧・取得エンドポイントと同様にマスクします。

- [#17657](https://github.com/emqx/emqx/pull/17657) 生の `authorization` および `cookie` ヘッダーがプラグイン API コールバックに転送されるセキュリティ問題を修正しました。これらの認証情報を含むヘッダーはプラグインコードに到達する前にマスクされます。

- [#17711](https://github.com/emqx/emqx/pull/17711) ビルトインデータベースユーザーの作成・更新時に、対象ネームスペースが既知の管理ネームスペースでない場合は「Managed namespace not found」エラーで失敗するようになりました。以前はリクエストボディに存在するネームスペースで存在しないものを指定するとユーザーが作成されていました。

  さらに、グローバル管理者は既に削除されたネームスペースに属するビルトインデータベースユーザーを削除可能になりました。以前は「Managed namespace not found」エラーとなっていました。

- [#17736](https://github.com/emqx/emqx/pull/17736) JWT 認証器が設定されたキータイプに一致する JWS アルゴリズムのみを検証するように制限しました。HMAC ベース認証器は `HS256`、`HS384`、`HS512` のみ受け入れます。公開鍵および JWKS 認証器は `RS*`、`PS*`、`ES*`、`EdDSA` を受け入れます。`alg` ヘッダーが設定と一致しないトークン（`alg=none` を含む）は拒否されます。

- [#17739](https://github.com/emqx/emqx/pull/17739) ログ、トレース、監査レコードの機密データマスキングを改善しました。

- [#17787](https://github.com/emqx/emqx/pull/17787) HTTP コネクターの `ehttpc` ワーカーがリクエスト完了前に終了した場合にリクエストヘッダーを含むエラーログが出力される問題を修正しました。

  以前はリクエスト中に `ehttpc` ワーカーが終了すると、EXIT 理由に元の `gen_server:call` 引数が含まれ、リクエストヘッダーがそのままエラーログに書き出されていました。EMQX はログ出力前に呼び出し引数を削除します。

- [#17790](https://github.com/emqx/emqx/pull/17790) 初回 MFA 設定時に `dashboard_login_failed` サーバーログに TOTP 共有シークレットを書き込むのを停止しました。

- [#17791](https://github.com/emqx/emqx/pull/17791) 設定更新時に出力される `cluster_rpc_apply_result` および `cluster_rpc_apply_ok` のデバッグログに JWT HMAC キーバイトが表示される問題を修正しました。

  ロガーは内部 JWK レコード構造を認識してプレースホルダーに置換し、`jwk` フィールドも機密として扱います。

#### マルチテナンシー

- [#17715](https://github.com/emqx/emqx/pull/17715) `multi_tenancy.post_auth_tns_expression` が空文字列またはエラーを返した場合にネームスペースゲート（`allow_only_managed_namespaces` 適用、セッションクォータなど）がスキップされてクライアントが通過する問題を修正しました。

  空文字列およびエラー結果は「ネームスペース未割当」とみなされ、認証前にネームスペースを指定しなかったクライアントと同じゲートを通過します。`allow_only_managed_namespaces = true` なら拒否され、`false` ならネームスペースなしで受け入れられます。この場合、認証前に `client_attrs.tns` に含まれていたネームスペース値もクリアされ、式が割当を拒否した場合に保持されません。

- [#17757](https://github.com/emqx/emqx/pull/17757) `/prometheus/namespaced_stats` でネームスペース管理者・API キーが自身のネームスペースのデータのみ閲覧可能になりました。グローバル管理者・API キーは引き続き全ネームスペースのデータを閲覧可能です。

#### ゲートウェイ

- [#17528](https://github.com/emqx/emqx/pull/17528) MQTT-SN Will メッセージパブリッシュ、JT/T 808 上流パブリッシュおよび自動ダウンリンクサブスクライブ、GBT32960 上流パブリッシュおよび自動ダウンリンクサブスクライブ、OCPP 上流パブリッシュおよび自動ダウンリンクサブスクライブの認可チェック漏れを修正しました。これらの操作前に認可をチェックします。

- [#17556](https://github.com/emqx/emqx/pull/17556) OCPP ゲートウェイがリスナーの `enable_authn` オプションを共有認証フローに渡していなかった問題を修正しました。オプションが誤ったクライアント情報キーに保存されていました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイで認証時に受け入れた電話番号を接続識別子として使用し、不一致の登録コード認証試行や異なる電話番号のアップリンクフレームを拒否するように修正しました。

- [#17604](https://github.com/emqx/emqx/pull/17604) GBT32960 ゲートウェイのルーティングを修正しました。下流コマンド（パラメータクエリ、パラメータ設定、端末制御）への車両応答は `upstream/response` に正しくパブリッシュされ、`upstream/transparent` にはされなくなりました。

#### 可観測性

- [#17497](https://github.com/emqx/emqx/pull/17497) 非バッチモード（`batch_size = 1`）で設定されたアクションの `actions.executed` メトリクスが `actions.messages` を過小計測する問題を修正しました。

  以前はバッファワーカーテレメトリフラッシュごとに `actions.executed` を1回インクリメントしていたため、多数の個別完了を1イベントに集約し、バッチなしでも `actions.executed` が `actions.messages` に追いつきませんでした。

  2つのメトリクスは独立した呼び出し位置でインクリメントされます：`actions.executed` はアクションコールバック呼び出しごと（バッチモードはバッチごと、単一モードはメッセージごと）、`actions.messages` は処理したメッセージごとです。

- [#17513](https://github.com/emqx/emqx/pull/17513) Prometheus のマッチした認可の許可・拒否メトリクスが実際の認可決定を反映するよう修正しました。

---

- [#17536](https://github.com/emqx/emqx/pull/17536) ダッシュボードのSSLリスナー`password`やその他のシークレット型設定フィールド（MQTTブリッジパスワード、クラスターリンクパスワード、ダッシュボードOIDCクライアントシークレット、S3シークレットアクセスキー、AI補完APIキー、Pulsar/RocketMQ認証情報など）において、`file://`オプションをツールチップで明示しました。ジェネリックなシークレット型説明では既にこの慣習が記載されていましたが、フィールド固有の説明がそれを隠していたため、ユーザーがリテラル値のみ受け付けると誤認していました。

- [#17708](https://github.com/emqx/emqx/pull/17708) ログの JSON フォーマッターがクラッシュし、一部のデバッグレベルのトレースイベントが `FORMATTER CRASH` 行に置き換わる問題を修正しました。

## 6.2.1

*リリース日: 2026-06-11*

EMQX 6.2.1 にアップグレードする前に、互換性のない変更点と既知の問題を必ず確認してください。

### 強化点

#### セキュリティの強化

- [#17040](https://github.com/emqx/emqx/pull/17040) APIキーによるダッシュボードのユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は、`administrator` ロールを持つAPIキーがHTTP Basic認証を使い、ダッシュボードのユーザー管理エンドポイント `POST/DELETE /users/:username/mfa` と `POST /users/:username/change_pwd` を呼び出せました。これにより、APIキーで他のダッシュボードユーザーのMFAをリセットまたは無効化したり、パスワードを変更したりでき、ヒューマンダッシュボードセッションとマシンAPIキーの分離が回避されていました。

  これらのエンドポイントは現在、APIキー経由のアクセスに対して `401 API_KEY_NOT_ALLOW` を返します。これは `/users`、`/users/:username`、`/logout`、`/api_key` へのAPIキーアクセスをブロックする既存ポリシーと一貫しています。ダッシュボードユーザーは引き続きダッシュボードUIからベアラートークン（JWT）セッションを使って自身のMFAとパスワードを管理できます。

- [#17065](https://github.com/emqx/emqx/pull/17065) ルールエンジンから到達可能なコネクターおよびブリッジ設定に対するSSRF保護を追加しました。

  `rule_engine.ssrf.enable` を `true` に設定すると、EMQXはコネクター、ブリッジ、アクション設定にアウトバウンドSSRFポリシーを適用します。ポリシーは各ターゲットを評価し、`rule_engine.ssrf.deny_hosts` に完全一致するものは即座に拒否し、解決されたIPは `rule_engine.ssrf.allow_cidrs` と `rule_engine.ssrf.deny_cidrs` でチェックされます。デフォルトの拒否範囲にはループバック、リンクローカル（クラウドインスタンスメタデータエンドポイント含む）、RFC1918、ULA、未指定、マルチキャスト範囲が含まれます。チェックは設定更新時に実行され、HTTPの `url` フィールドやすべてのコネクター系の `server`、`servers`、`bootstrap_hosts` フィールドを対象とします。

  この機能はデフォルトで無効です。正当な内部サービスを指すコネクターがある展開との互換性を保つためです。マルチテナントや外部公開環境の運用者は、ネットワーク層のイグレスファイアウォールと合わせて有効化を推奨します。

- [#17173](https://github.com/emqx/emqx/pull/17173) APIキーによるダッシュボードアカウントおよびAPIキーのエクスポート・インポートをデータバックアップエンドポイントで制限しました。

  APIキーで呼び出された `POST /data/export` は、結果のアーカイブから `dashboard_users` と `api_keys` のmnesiaテーブルセットを静かに除外します。APIキーで呼び出された `POST /data/import` は、アップロードされたバックアップにこれらのテーブルセットが含まれる場合に `403 FORBIDDEN` を返します。

  ダッシュボードのベアラートークン（ログイン）呼び出しは影響を受けず、ダッシュボードユーザーは引き続きダッシュボードユーザーとAPIキーを含む完全なデータベースのバックアップと復元が可能です。

  これは権限昇格のギャップを解消します。既存の `/users` と `/api_key` エンドポイントはAPIキーによるダッシュボードログイン認証情報とAPIキー記録へのアクセスを拒否していますが、APIキー保持者はデータバックアップ経由でこれらの制限を回避できていました。

- [#17187](https://github.com/emqx/emqx/pull/17187) 認証不要の `GET /status?format=json` 応答からEMQXリリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報を非認証呼び出し者に漏らさないようにしました。バージョン情報は認証済みのノード情報APIで引き続き取得可能です。

- [#17201](https://github.com/emqx/emqx/pull/17201) アップロードされたtarballのパス・トラバーサルに対するプラグインインストールエンドポイントの強化とインストール許可リストの厳格化を行いました。

  - インストールパスは、プラグインインストールディレクトリ外に展開されるtarballの抽出を拒否します。
  - `emqx ctl plugins allow <name-vsn>` エントリは発行から5分後に期限切れとなり、`emqx ctl plugins allow <name-vsn> sha256:<HEX>` でSHA-256ハッシュに固定可能です。固定ハッシュと一致しないアップロードは `403 Forbidden` で拒否されます。`sha256:` 引数を省略すると、従来通り `<name-vsn>.tar.gz` という名前の任意のペイロードを受け入れます。
  - HTTPプラグインインストールエンドポイント（およびそれをラップするダッシュボードアップロード）での成功したインストールは、即座にクラスター全体で許可エントリを取り消し、同じ許可を異なるtarballに再利用できなくします。

- [#17252](https://github.com/emqx/emqx/pull/17252) 公式ダウンロードサイトでプラグインパッケージと共に`.sha256`チェックサムサイドカーを公開し、ダウンロードしたプラグインアーカイブの整合性検証が可能になりました。

- [#17271](https://github.com/emqx/emqx/pull/17271) 公式EMQX Dockerイメージのセキュリティ強化を行い、イメージスキャナーの指摘を解消しました：

  - ランタイムイメージビルド時にDebianのセキュリティアップグレードを適用し、最新のパッチ済み`libssl3t64`を使用。
  - 未使用の`libgnutls30t64`パッケージを削除。EMQXはErlang/OTP経由でOpenSSLを使用し、GnuTLSはリンクしないため、`curl`の依存としてのみ存在していました。
  - Debianの`curl`パッケージを[stunnel/static-curl](https://github.com/stunnel/static-curl)の静的リンク済みバイナリに置き換え（OpenSSL、HTTP/2、HTTP/3対応、RTMPやGnuTLSなし）。Debian版は`librtmp1`経由で`libgnutls30t64`を再導入していましたが、静的バイナリはこれを回避しつつ、コンテナのヘルスチェックで`curl`を呼ぶ動作は維持します。

- [#17309](https://github.com/emqx/emqx/pull/17309) PROXY-Protocol v2のSSL Common NameとSubjectフィールドの制御文字を除去し、クライアント識別に制御文字が紛れ込むのを防止しました。

  リスナーが `proxy_protocol = true` に設定されている場合、PROXY-Protocol SSL TLVバイトにASCII制御文字が含まれる接続は拒否されます（これはMQTTの `clientid`、`username`、`password` に対して既に拒否されているバイトクラスと同じです）。これにより、攻撃者制御のバイトが `${cert_common_name}` や `${cert_subject}` テンプレート経由でHTTP認証、認可、ルールエンジンヘッダー値に到達するのを防ぎます。

  HTTP認証・認可クライアントも、レンダリングされたヘッダー名や値にCR、LF、NULバイトが含まれる場合はリクエスト送信を拒否します。

- [#17315](https://github.com/emqx/emqx/pull/17315) MQTTの `clientid` / `username` / `password` に適用されるバイトクラスチェックを、`ClientInfo` とHTTPリクエストテンプレートにフィードされる他のフィールドにも拡張しました。

  - `peersni`（TLS Server Name Indication、PROXY-Protocol v2の `authority` TLVからも受け取る）は接続受け入れ境界で検証され、制御文字があれば接続拒否と警告ログを出します。
  - `mqtt.client_attrs_init` のVariform式で生成されるクライアント属性値は制御文字を含む場合は破棄し（警告付き）、`${client_attrs.tns}` のようなテンプレートが制御文字を下流に注入できないようにします。
  - HTTPアクション・ブリッジコネクタのヘッダーレンダリングは、レンダリングされた名前や値にNUL、CR、LFが含まれるヘッダーを破棄します。

- [#17440](https://github.com/emqx/emqx/pull/17440) `GET /api/v5/data/files/<filename>`（バックアップファイルダウンロード）をグローバルダッシュボード管理者に限定しました。バックアップアーカイブにはダッシュボードアカウント（パスワードハッシュやMFA/TOTP状態含む）やAPIキー記録が含まれるため、APIキー呼び出し者、ダッシュボード閲覧者、名前空間付き管理者はダウンロードできなくなりました。バックアップディレクトリの一覧表示（`GET /api/v5/data/files`）は従来通りアクセス可能です。

- [#17491](https://github.com/emqx/emqx/pull/17491) ゲートウェイ認証API、エラーパス、デバッグログでパスワードやシークレットが露出する問題を修正しました。ゲートウェイ認証APIの応答はシークレットをマスクしつつ元の設定構造は保持します。以下のログパスは生のパスワードやシークレットを出力しなくなりました：ゲートウェイ認証失敗、リスナー起動エラー、ExProto認証ログ、CoAPトークン必須ログ、LwM2M無効登録ログ。

- [#17501](https://github.com/emqx/emqx/pull/17501) 名前空間付きダッシュボードユーザーが名前空間の境界を越えてMQTTメッセージ内容を読み取れないようにしました。

  - 以下のエンドポイントは非グローバル呼び出し者に対して `403 FORBIDDEN` を返します。これらは呼び出し者の名前空間外のMQTTペイロードを露出する可能性があるためです。以前は名前空間付きユーザーが他の名前空間のメッセージを読み取り・削除できました。
    - `GET /clients/:clientid/mqueue_messages`
    - `GET /clients/:clientid/inflight_messages`
    - `GET|DELETE /mqtt/retainer/messages`
    - `GET|DELETE /mqtt/retainer/message/:topic`
    - `GET /mqtt/delayed/messages`
    - `GET|DELETE /mqtt/delayed/messages/:node/:msgid`
    - `DELETE /mqtt/delayed/messages/:topic`
  - トレースAPIは名前空間スコープになりました。`GET /trace` は呼び出し者の名前空間で作成されたトレースのみを一覧表示します。トレース個別エンドポイント（`/trace/:name`、`/trace/:name/download`、`/trace/:name/log`、`/trace/:name/log_detail`、`/trace/:name/stop`）は異なる名前空間のトレースに対して `404` を返し、他名前空間のトレース存在を発見できないようにします。バルク削除 `DELETE /trace` はグローバル管理者専用で、名前空間付き呼び出し者は `403` を受けます。名前空間付き管理者は自身のトレースに対して作成、一覧、ダウンロード、ストリーミング、停止、削除を完全に行えます。

#### クラスター

- [#17076](https://github.com/emqx/emqx/pull/17076) 新しいルーティングテーブル同期メカニズムを導入しました。ルーティングテーブルのスキーマバージョンは `v3` に更新され、`v2` との後方互換性が提供されます。

  スキーマv3では、各ノード（コアまたはレプリカント）が自分に向かうルーティングテーブルエントリの完全な所有権を持ち、ピアノードはこれらのエントリを読み取り専用でしかアクセスできません。これにより、パーティション耐性が向上し、パーティション化されたクラスターのピアノードが他ノードの代理でルーティングテーブルを変更できなくなります。また、レプリカントノードの `SUBACK` レイテンシが改善されます。

  **後方互換性:** v3対応ノードがv2のみ対応クラスターに参加すると互換性のためv2を使い続けます。クラスターをv3に切り替えるにはアップグレード後にクラスター全体を再起動してください。自動切り替えを防ぐには `broker.routing.storage_schema` を `v2` に設定します。

  **ダウングレード注意:** クラスターがv3に切り替わるとローリングダウングレードはできません。

  ノードの現在のルーティングスキーマバージョンを確認するには:

  ```
  emqx eval 'emqx_router:get_schema_vsn()'
  ```

- [#17152](https://github.com/emqx/emqx/pull/17152) Erlang inet ポートオプションを分散ポートに設定可能にし、デフォルトの `buffer` サイズを 1 MB にしました。

  以前は Erlang 分散ポートのデフォルトバッファが非常に小さく（1460 バイト、一部プラットフォームで約9 KB）、分散ポートバッファ（`+zdbbl`）を 32 MB などの大きな値に設定してもパフォーマンスボトルネックが発生していました。これによりクラスター通信の信頼性が低下し、`erpc timeout` エラー、Mnesia トランザクションの輻輳、多コアノードサポートの劣化が生じていました。

#### 可観測性

- [#17018](https://github.com/emqx/emqx/pull/17018) PrometheusスクレイピングAPI呼び出し時の他ノードへの呼び出し回数を削減し、API応答速度を向上、クラスター負荷時のタイムアウト発生率を低減しました。

  特に、レプリカントノードが関心を持つ `emqx_mria_lag` メトリクスは、API呼び出しごとにオンデマンドで更新するのではなく、デフォルトで10秒ごとに定期更新されます。

- [#17162](https://github.com/emqx/emqx/pull/17162) ノードごとのライセンス情報を Prometheus ゲージ（`emqx_license_max_sessions`、`emqx_license_expiry_at`、`emqx_license_issued_at`）で公開し、クラスター全体のライセンス整合性をノードごとのCLIチェックなしにアラート可能にしました。

  実装は単一の `emqx_license_checker:dump/0` gen_server呼び出しで3つの値を取得し、Prometheusスクレイプの冗長な往復を排除しています。

- [#17176](https://github.com/emqx/emqx/pull/17176) ノードごとのルートテーブルエントリ数をエクスポートする Prometheus メトリクス `emqx_routes_count` と `emqx_routes_max` を追加しました。

- [#17329](https://github.com/emqx/emqx/pull/17329) `/api/v5/prometheus/stats` エンドポイントにノード全体のゲージメトリクスを2つ追加しました。

  - `emqx_vm_uptime_ms`: EMQXノードのアップタイム（ミリ秒）
  - `emqx_vm_max_fds`: ノードが利用可能な最大ファイルディスクリプタ数

- [#17031](https://github.com/emqx/emqx/pull/17031) ライセンス使用状況監査のためのセッションハイウォーターマーク履歴を追加しました。

  EMQXは日次のピークセッション数を記録し、少なくとも24ヶ月分の履歴を保持します。運用者は `emqx ctl license history` でオプションの `--period daily|monthly` と `--json` フラグを使ってクエリ可能です。新しい設定 `license.high_watermark_timezone` は日付の境界を制御します。

#### アクセス制御

- [#16942](https://github.com/emqx/emqx/pull/16942), [#17235](https://github.com/emqx/emqx/pull/17235) APIキーとダッシュボードログインユーザーの両方に対し、細粒度のスコープベースアクセス制御を導入しました。

  API キーは OpenAPI タグに基づくスコープで、アクセスできる API パスのカテゴリを制限できます。後方互換性のため、スコープ未設定のキーは従来どおりすべてのパスにアクセスできます。空のリストを指定すると、スコープの対象となるすべてのパスへのアクセスが拒否されます。`publisher` ロールの API キーに指定できるのは `[publish]` のみです。

  ダッシュボードのログインユーザーにオプションの `scopes` を設定すると、ロールの確認に加え、API キーと同じパスとスコープの対応表に基づいてリクエストを認可します。4つのログイン専用スコープ（`user_management`、`mfa_management`、`sso_management`、`api_key_management`）はダッシュボード専用エンドポイントをカバーします。`user_management`、`sso_management`、`api_key_management` は管理者専用、`mfa_management` は自身を MFA の強制対象から除外するためにどのロールでも保持できます。API キーにはこれら 4 つのログイン専用スコープを割り当てられません。HTTP API とブートストラップファイルの読み込みの両方で制限が適用され、ファイル内の互換性のないスコープは警告とともに破棄されます。

  新しいカタログエンドポイント `GET /api_key_scopes` と `GET /user_scopes` はベアラー認証呼び出し者にスコープ語彙を公開します。`GET /users`、`POST /users`、`PUT /users/:username` はレスポンスに `scopes` を含み、明示的に設定されていない場合はロールのデフォルトスコープを表示します。

  新しいスコープモデルに伴う挙動変更:

  - `dashboard.default_username` ユーザーは保護されたブレークグラスアカウントになりました。削除、管理者からの降格、スコープ割り当てはできず、`description` のみ変更可能です。他の管理者がスコープを失ったり誤って設定したりしても、管理者アクセスを確保できます。
  - 自身のレコードに対する `PUT /users/:self` などの操作にもスコープが適用されます。自身のパスワード変更と MFA 管理専用のエンドポイントのみが例外です。
  - `PUT /users/:username` と `PUT /api_key/:name` は、リクエストに `scopes` がない場合に永続化されたスコープと照合してロール変更を検証し、互換性のない降格やロール変更を拒否します。
  - APIキーのブートストラップファイルはオプションのスコープ列（`key:secret:role:scopes`）を受け入れます。未知またはロール非互換のスコープは警告付きで破棄され、既存の3列ファイルは読み込み可能です。
  - SAML SPメタデータエンドポイント（`GET /sso/saml/metadata`）は認証不要でアクセス可能になり、`/sso/saml/acs` と整合しました。

- [#16943](https://github.com/emqx/emqx/pull/16943) SSO（OIDC/SAML/LDAP）用にバックエンドごとの `force_mfa` オプションを追加しました。

  有効化すると、SSO ユーザーは IDP 側 MFA 設定に関わらず、Dashboard トークンを受け取る前に TOTP MFA のセットアップまたは検証を完了する必要があります。3つの MFA 状態をサポートします：`not_configured`（セットアップ強制）、`enabled`（検証必須）、`admin_disabled`（MFA スキップ）。新 API エンドポイント `POST /sso/mfa/setup` と `POST /sso/mfa/verify` が MFA フローを処理します。

  既存ユーザーは管理者が `/users/:username/mfa` の DELETE/POST で個別に免除または必須に設定でき、これはライブバックエンドポリシーより優先されます。`force_mfa = true` のバックエンドの SSO ユーザーが自身で MFA を無効化した場合、次回ログイン時に再セットアップが必要です。管理者による無効化のみが免除となります。

- [#17178](https://github.com/emqx/emqx/pull/17178) CLIコマンド `emqx ctl api_keys add` が `--scopes <scope1,scope2,...>` オプションを受け付けるようになりました。これはREST APIで既にサポートされているスコープベースの権限管理と一致します。

- [#17218](https://github.com/emqx/emqx/pull/17218) RFC 8555 準拠の任意の ACME 認証局（Let’s Encrypt など）から TLS 証明書を取得し、EMQX の管理証明書バンドルに保存して更新する ACME クライアントプラグイン（`emqx_acme`）を追加しました。指定した SSL/WSS リスナーやダッシュボードの HTTPS リスナーの設定も、このバンドルを使用するように書き換えます。

#### マルチテナンシー

- [#17053](https://github.com/emqx/emqx/pull/17053) 新しいマルチテナンシー設定オプション `multi_tenancy.post_auth_tns_expression` を追加しました。

  設定すると、認証チェーン完了後に評価される [Variform](https://docs.emqx.com/en/emqx/latest/configuration/configuration.html#variform-expressions) 式となります。レンダリング結果は `client_attrs.tns` に書き込まれ、マルチテナンシーのクォータやルーティング決定に用いられるテナントネームスペースキーとなります。

  これにより、オペレーターは認証レスポンス属性（例：HTTP 認証バックエンドが返す `tag` フィールド）からテナントネームスペースを導出でき、認証前の `mqtt.client_attrs_init` に依存しなくて済みます。例：`client_attrs.tag`、またはフォールバック付きの `coalesce(client_attrs.tag, username)`。

  式が空文字（デフォルト）の場合は動作変更ありません。

- [#17078](https://github.com/emqx/emqx/pull/17078) `GET /api/v5/mt/managed_ns_list_details` のレスポンスに各管理ネームスペースの設定（セッションおよびリミッター）をインライン化し、管理 UI がネームスペースごとに追加呼び出しなしで一覧を描画可能にしました。

#### ゲートウェイ

- [#17013](https://github.com/emqx/emqx/pull/17013) GBT32960ゲートウェイにGBT32960-2025プロトコルのサポートを追加しました。

  ゲートウェイはフレームヘッダー（2016年版は `##`、2025年版は `$$`）でプロトコルバージョンを自動検出し、バージョン固有の解析とシリアライズを処理します。内容は以下の通りです：

  - 新しい2025年版の情報タイプ：Vehicle、DriveMotor、FuelCell、Engine、Location、Alarm、PowerBatteryVoltage/Temp、FuelCellStack、SuperCapacitor、SuperCapacitorExtreme、Digital Signature。
  - 新コマンド：Activation（0x09/0x0A）。
  - パラメータクエリ/設定（0x02/0x03）におけるバージョン依存のパラメータサイズ（2025年版はBYTE、2016年版はWORD）。
  - 2025年版車両ログインにBMSバッテリーパックエンコードフィールドを追加。

#### データ統合

- [#17011](https://github.com/emqx/emqx/pull/17011) EMQX Tables（Rust NIF ドライバー）コネクターに `ts_column` と `ttl` 設定フィールドを追加しました。

  - `ts_column`：自動作成テーブルのカスタムタイムスタンプ列名（未設定時は `ts`）
  - `ttl`：自動作成テーブルの有効期限ヒント（例：`3 days`）

  これらは基盤となる `greptimedb-ingester-erlnif` ドライバー（0.1.8 以降）で既にサポートされており、EMQX Tables コネクター設定で公開されました。

- [#17025](https://github.com/emqx/emqx/pull/17025) InfluxDBデータベースのヘルスチェックと認証検証の方法を変更しました。

  これまでは `SHOW DATABASES` を実行していましたが、一部の監査システムで誤ってシステム侵入と判定される可能性がありました。

  詳細は [emqx/influxdb-client-erl#54](https://github.com/emqx/influxdb-client-erl/pull/54) を参照してください。

- [#17027](https://github.com/emqx/emqx/pull/17027) A2A レジストリ HTTP API がネームスペース対応になりました。エージェントカードの一覧、削除、アップサートは API ユーザーのネームスペースに制限されます。

- [#17046](https://github.com/emqx/emqx/pull/17046) ルールエンジンのアクション実行によって処理されたメッセージ総数をカウントする新メトリクス `actions.messages`（および Dashboard モニター API の対応する `actions_messages_rate`）を追加しました。

  単一のアクション実行はメッセージのバッチを処理する場合があるため、`actions.messages` は `actions.executed` 以上となり、`actions_messages_rate` はアクションの真のメッセージ単位スループットを反映します。

- [#17089](https://github.com/emqx/emqx/pull/17089) MQTTイングレスブリッジが、リモートブローカーがMQTT 5のサブスクリプション識別子をサポートしている場合に、リモートメッセージキュー（`$queue/{name}/{bind-filter}`）からの消費をサポートするようになりました。サブスクリプション識別子が利用できない場合はキューサブスクリプションは拒否され、通常のトピックサブスクリプションはリモートブローカーが受け入れない場合に識別子なしで自動リトライします。

- [#17104](https://github.com/emqx/emqx/pull/17104) 集約アップロードアクション（Azure Blob Storage、Amazon S3、GCS、Snowflake、S3 Tables）のblob名テンプレートに日付パートのプレースホルダーを追加しました。プレースホルダーは集約開始時刻に対して評価され、デフォルトはUTCです。これにより、Spark、Databricks、Synapseで直接利用可能なHiveパーティション形式（例：`year=2025/month=04/day=22/hour=07/...`）のオブジェクトレイアウトが可能になります。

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

- [#17120](https://github.com/emqx/emqx/pull/17120) `GET /clients_v2` に新しいクエリ文字列フィルターオプション `node` を追加しました。指定すると、指定されたノード名に接続されているオンラインのクライアントと、最後にそのノードに接続していた切断済みクライアントが返されます。

- [#17136](https://github.com/emqx/emqx/pull/17136) InfluxDBコネクターに `ping_with_auth` オプションを追加。これを有効にすると、認証が必要なInfluxDB互換サービスのヘルスチェックに設定済みの認証情報を含めます。また、InfluxDBコネクター/アクションで `write_syntax` リテラルやMQTTペイロードから書き込む際にUnicodeテキストが保持されるよう修正しました。

- [#17165](https://github.com/emqx/emqx/pull/17165) アクションに `resource_opts.dispatch_strategy` オプションを追加。

  デフォルトは `per_clientid` で、従来のバッファワーカーディスパッチ動作を維持します。`random` に設定すると、明示的な `pick_key` がないクエリはランダムなディスパッチキーを使用し、少数のクライアントが大量のメッセージをパブリッシュする際に複数バッファワーカー間でトラフィックを分散できます。

- [#17170](https://github.com/emqx/emqx/pull/17170) [#17282](https://github.com/emqx/emqx/pull/17282) [#17297](https://github.com/emqx/emqx/pull/17297) MQTTブリッジコネクターとクラスターリンク設定に `tcp_opts`（`nodelay`, `sndbuf`, `recbuf`, `buffer`, `keepalive`, `delay_send`, `active_n`）を追加し、アウトバウンドMQTTクライアントのTCPソケットを接続ごとに調整可能にしました。未設定のフィールドはOS/`gen_tcp`のデフォルトを使用します。`delay_send`（デフォルトオフ）は小さな書き込みをまとめてスループットを向上させる代わりに若干のレイテンシ増加を許容します。

#### クラスターリンク

- [#17221](https://github.com/emqx/emqx/pull/17221) MQTTメッセージ転送のクラスタリンク診断を改善しました。

  メッセージ転送接続に接続問題が発生した場合、リンクリソースの状態と対応するアラームに切断理由が含まれ、設定問題の特定が容易になりました。

#### デプロイメント

- [#17079](https://github.com/emqx/emqx/pull/17079) Helmチャートに `service.wsEnabled` オプションを追加。MQTT WebSocketリスナーが無効な場合にws/wssのServiceポートエントリを抑制可能です。既存の動作を維持するためデフォルトは `true` です。

### バグ修正

#### コア MQTT 機能

- [#17139](https://github.com/emqx/emqx/pull/17139) 保持サブシステムの実行時スイッチとして `retainer.enable` を復活。

  これにより、MQTT保持メッセージプロトコルサポートを有効にしたまま保持メッセージストレージのみを無効化可能になり、`mqtt.retain_available` によるプロトコルレイヤでの保持パブリッシュ拒否に依存しなくなります。

- [#17172](https://github.com/emqx/emqx/pull/17172) クライアントが切断直前に送信したMQTTパケット（例：PUBACK）が、接続プロセスのメールボックスに未処理のアウトバウンドメッセージがある場合に失われる問題を修正。接続プロセスはシャットダウン前にメールボックスを正しく排出し、ソケットクローズ後もインバウンドパケットを処理します。

- [#17353](https://github.com/emqx/emqx/pull/17353) `socket` TCPバックエンドで、クライアント接続が繰り返し送信輻輳した際にアウトバウンドMQTTパケットが誤った順序で送信される可能性がある問題を修正。実際には非常に稀なケースです。

- [#17383](https://github.com/emqx/emqx/pull/17383) セッションテイクオーバー後、ダッシュボードおよびREST APIのチャネル情報（`mqueue_len`, `inflight_cnt`）がテイクオーバーリプレイ完了直後に即時更新されるように修正。以前は次の15秒間隔の統計更新まで遅延していました。

#### MQTT ストリーム

- [#17175](https://github.com/emqx/emqx/pull/17175) Streamsから配信されたメッセージに、ストリームサブスクリプションのSubscription Identifierなどのサブスクリプションオプションが適用されない問題を修正しました。

#### ルールエンジン

- [#17211](https://github.com/emqx/emqx/pull/17211) ドキュメントに記載されていたが実際のデータに存在しなかった `$events/client/connack` ルールイベントに `connected_at` フィールドを追加。

#### データ統合

- [#17001](https://github.com/emqx/emqx/pull/17001) リモートブローカーでMessage Queue（mq）機能が有効な場合に、MQTTソースが `$queue/` サブスクリプションからメッセージを受信できない問題を修正しました。

  原因はMQメッセージ配信時にMQTT v5のSubscription-IdentifierプロパティがPUBLISHパケットに含まれておらず、MQTTブリッジイングレスがキューサブスクリプションのメッセージルーティングに依存していたためです。

- [#17010](https://github.com/emqx/emqx/pull/17010) A2A エージェントカードに `a2a-status` と `a2a-status-source` のユーザープロパティがある場合、重複を避けるために EMQX が取得した稼働状態の情報で上書きします。

- [#17068](https://github.com/emqx/emqx/pull/17068) `ssl.verify` が `verify_none` で証明書ファイルパスが空の場合のEMQX Tables TLSコネクター起動問題を修正し、Rust NIF TLS検証の伝播をコネクター設定に合わせました。

- [#17084](https://github.com/emqx/emqx/pull/17084) MQTTソースで、`clean_start = false` のコネクターがメッセージを含むセッションを持つブローカーに再接続した場合に、メッセージがルールアクションをトリガーしない問題を修正。

- [#17111](https://github.com/emqx/emqx/pull/17111) PostgreSQLコネクターのプリペアドステートメント無効モードでのクエリ実行を修正。以前は同時クエリが干渉しエラーを起こしていました。

- [#17113](https://github.com/emqx/emqx/pull/17113) RocketMQコネクターの分離を修正。設定ミスや到達不能なRocketMQコネクターが同一ノード上の他のコネクターを不安定化させなくなりました。以前は1つの接続不能なブローカーが共有クライアントスーパーバイザーを最大60秒間停止させ、他のコネクターが `resource_health_check_timed_out` でフラップし、ダッシュボード操作がハングしていました。

  TCP/TLS接続タイムアウトのデフォルトも60秒から10秒に短縮し、設定ミスのサーバーが速やかに失敗として検出されるようにしました。

- [#17180](https://github.com/emqx/emqx/pull/17180) 高負荷時にMongoDBプロセスへのタイムアウト呼び出しが回復不能エラーと誤認され再試行されない問題を修正。現在は該当イベントで再試行されます。

- [#17216](https://github.com/emqx/emqx/pull/17216) Timescale/PostgreSQLアクションで、引用符付きJSON数値文字列が `FLOAT` カラムにマッピングされた際にデータベース接続プロセスがクラッシュする代わりに構造化されたパラメータエラーを報告するよう修正。

- [#17250](https://github.com/emqx/emqx/pull/17250) Redis Sentinelコネクターで、RedisデータノードとSentinelノードの認証設定を分離してサポート。

- [#17293](https://github.com/emqx/emqx/pull/17293) Parquetファイル書き込み時に必須キーを持つオブジェクトの値が `undefined` または `null` の場合に破損ファイルが生成される問題を修正。代わりにエラーを発生させます。

- [#17303](https://github.com/emqx/emqx/pull/17303) Kafkaクライアントライブラリをアップグレード：`brod` を4.5.2から4.5.4へ、`wolff` を4.1.9から4.1.10へ。

  主な修正点：

  - `brod`：Kafka接続の再認証時の競合状態を修正（`kafka_protocol` 4.3.4）。
  - `wolff`：高メモリ負荷制御（`drop_if_highmem`）下で、プロデューサーがインフライトデータを枯渇させないよう最小バッファリザーブを維持し、それを超過するバイトのみを破棄。

- [#17343](https://github.com/emqx/emqx/pull/17343) クラスター設定複製のバグを修正。`file` タイプの認可ソースを含むデータバックアップのインポートやHOCON設定のロード（`emqx ctl conf load` または `PUT /api/v5/configs`）時に、ACLファイルをローカルに書き込み、インラインの `rules` を `path` に置き換えてクラスターに配布していたため、ピアノードがファイルを持たず`cluster_rpc_apply_failed` / `failed_to_read_acl_file` エラーで変更の適用に失敗していました。現在は `rules` をインラインのまま保持し、各ピアノードが複製された内容からACLファイルを自前で書き込みます。

- [#17347](https://github.com/emqx/emqx/pull/17347) RocketMQクライアント依存関係を `v0.7.2` にアップグレードし、非同期プロデューサーリクエストのメモリ増加問題を修正。

- [#17439](https://github.com/emqx/emqx/pull/17439) Azure Blob Storageコネクターのヘルスチェックが、ストレージアカウントにコンテナが多すぎるとタイムアウトや大きな帯域コストを発生させる問題を修正。#16935の関連修正。

- [#17450](https://github.com/emqx/emqx/pull/17450) `/prometheus/data_integration` Prometheusエンドポイントが `mode=node` 使用時に500エラーを返す問題を修正。これはアクションとコネクターの設定を手動編集し、存在しないコネクターを持つアクションがある場合に発生。

- [#17474](https://github.com/emqx/emqx/pull/17474) IoTDB REST APIコネクターのヘルスチェックのオーバーヘッドを、全データベース一覧取得の代わりにバージョンクエリに制限して削減しました。

#### クラスター

- [#17055](https://github.com/emqx/emqx/pull/17055) EMQX 6.2.0 へのローリングアップグレード中に特定の条件下で DS Raft の内部アップグレード処理が停止し、コアノードを再起動するまで永続ストレージが利用できなくなる問題を修正しました。

- [#17099](https://github.com/emqx/emqx/pull/17099) 切断されたコアノードが再接続するときにルーティングテーブルに不整合が生じる問題を修正しました。

- [#17132](https://github.com/emqx/emqx/pull/17132) レプリカノードの生設定またはランタイム状態がずれている場合にトピックメトリクスの追加や削除が失敗し、`cluster_rpc_apply_failed` アラームが発生しクラスターRPC複製が停止する問題を修正。重複追加や欠落削除はイニシエーター側で拒否し、レプリカは冪等的に適用します。

- [#17182](https://github.com/emqx/emqx/pull/17182) mria向けにemqx-OTPを27.3.4.2-8に更新。

  この変更がないと、EMQX起動時にmriaアプリのブートがクラスター未接続時に停止することがあります。

- [#17198](https://github.com/emqx/emqx/pull/17198) OTP を 28.4.1-3、ビルダーを 6.1-4 に更新しました。以前は EMQX の起動時にクラスターに接続していないと、Mria アプリケーションの起動処理が停止する場合がありました。

- [#17214](https://github.com/emqx/emqx/pull/17214) クラスターリンクのメッセージ転送MQTTクライアントの切断イベントに関する難解なエラーレベルログを削除し、トラブルシューティングに十分な文脈を持つユーザーフレンドリーなメッセージに変更。以下のようなエラーは今後表示されません：

  ```
  2026-05-06T03:00:48.738654+00:00 [error] [PoolWorker] unexpected info: {disconnected,141,#{}}
  ```

- [#17218](https://github.com/emqx/emqx/pull/17218) `bin/emqx` と `bin/emqx_ctl` が起動する一時的な補助ノードを非表示の Erlang ノードとして登録するようにしました。実行中のブローカーで `nodeup` や `nodedown` イベントが発生し、誤解を招く `cm_registry_node_down` 警告が記録される問題を解消しました。

- [#17269](https://github.com/emqx/emqx/pull/17269) ネットワーク分断後のクラスター回復を改善。

  - 以前はレプリカノードに接続していた一部クライアントがグローバルレジストリから失われ、テイクオーバー時の不整合やダッシュボード表示の誤りを引き起こしていました。この修正でネットワーク分断回復時に既存クライアントを再登録するバックグラウンドプロセスを追加し、「Broker is recovering after a network partition」アラームを追加しました。
  - 重複するネットワーク分断を自動回復する新しいクラスター自動修復アルゴリズムを導入。

- [#17342](https://github.com/emqx/emqx/pull/17342) エクスポートされた`cluster.hocon`に部分的な`node`セクションが含まれている場合、クラスタ設定インポート時に`required_field: node.cookie`のスキーマチェックエラーが発生する問題を修正しました。読み取り専用のルート（`node`、`rpc`）はデータインポート対象外のため、インポート前に設定から削除し、実行中ノードの値を検証に使用します。

- [#17348](https://github.com/emqx/emqx/pull/17348) クラスター化ノードで同じ実効設定だが生設定表現が異なる場合に `emqx ctl conf cluster_sync status` のノイズが多く誤解を招く問題を修正。

  生設定のみの差異で実効設定が同一なら警告を抑制し、実効設定が不整合な場合のみ警告を出します。また、一方のノードにしか存在しない生設定キーがあってもクラッシュしません。さらに、アクション、ソース、ブリッジ、ルールメタデータの `created_at` と `last_modified_at` のタイムスタンプ差異は無視します。データインポートや起動時設定ロードで一部ノードだけにタイムスタンプが更新されることがあるためです。

- [#17349](https://github.com/emqx/emqx/pull/17349) 応答しないターゲットクラスターへの接続でルート複製が詰まった場合のクラスターリンクの応答性を改善。該当クラスターリンクの削除が若干早く完了します。

- [#17382](https://github.com/emqx/emqx/pull/17382) ネットワーク分断時に発生する可能性があるグローバルチャネルレジストリの破損を修正。

- [#17424](https://github.com/emqx/emqx/pull/17424) ネットワーク分断後のMnesia自動修復で、同一クライアントIDの重複または古いグローバルセッションレジストリエントリが残るリークを修正。

  破棄およびテイクオーバーキックRPCハンドラーは対象プロセスが生存しない場合にレジストリ行も削除し、接続パスの登録スロットルはトゥームストーン行（ローカルチャネル状態なし）を認識して新規接続を無期限にブロックしないようにしました。

- [#17432](https://github.com/emqx/emqx/pull/17432) 同時発生するクラスターリンクAPIリクエストが一般的なエラー応答を返す問題を修正。成功または未検出のいずれかを返すようにしました。

- [#17469](https://github.com/emqx/emqx/pull/17469) アクティブなクラスターリンクの有効化/無効化時に以下のような警告が出る問題を修正。

  ```
  [warning] tag: RESOURCE, msg: handle_resource_metrics_failed, reason: {badkey, matched}, event: matched, ...
  ```

#### アクセス制御

- [#17045](https://github.com/emqx/emqx/pull/17045) パスワードなしのCONNECTパケットでパスワードベース認証バックエンドがチェーン処理を継続するよう修正。以前はパスワードなし接続時に最初のパスワードベース認証器がエラーを返し、後続認証器が試行されませんでした。

- [#17064](https://github.com/emqx/emqx/pull/17064) `/authentication/:id/users` RESTエンドポイントの認可ギャップを修正し、ネームスペース管理者が `ns` クエリパラメーターや `namespace` ボディフィールドを省略してグローバルまたは他テナントのネームスペースのユーザーを一覧・作成できないようにしました。非グローバルネームスペースの認証ユーザーは `is_superuser` に設定できず、そのようなユーザーの作成・更新リクエストは拒否され、テナントMQTTクライアントに対して明示的なACLルールが常に適用されます。

- [#17100](https://github.com/emqx/emqx/pull/17100) OIDC SSOログインで、IDプロバイダーが `+json` 構造化シンタックスサフィックスを持つ `Content-Type`（例：`application/jwk-set+json; charset=utf-8`）のJWKSレスポンスを返す場合に `provider_not_ready` エラーになる問題を修正。これらのレスポンスを有効なJWKSとして受け入れます。

- [#17122](https://github.com/emqx/emqx/pull/17122) URLエンコードされたユーザー名（メールアドレスなど）を持つSSOユーザーのダッシュボードRBACチェックを修正。`force_mfa` 無効時にビューアーのセルフサービスMFA無効リクエストが正しく動作します。

- [#17140](https://github.com/emqx/emqx/pull/17140) EMQX が HTTP 経由で DER 形式の証明書失効リスト（CRL）を取得すると、エラーを記録せずに失敗する問題を修正しました。DER は RFC 5280 §5 が規定する形式（`Content-Type: application/pkix-crl`）です。

  以前は PEM 形式のみをデコードし、DER の場合は空のリストをキャッシュしていたため、`enable_crl_check = true` のリスナーですべての TLS ハンドシェイクが `bad_crls, no_relevant_crls` で失敗し、原因がログに記録されませんでした。現在は PEM と DER の両方をデコードし、どちらでもない場合は URL を含む警告を記録します。

- [#17171](https://github.com/emqx/emqx/pull/17171) 名前空間管理者が自身のアカウントのMFAを有効/無効化できないRBAC問題を修正。名前空間管理者は他のダッシュボードユーザーのMFA設定管理は引き続き制限されます。

- [#17177](https://github.com/emqx/emqx/pull/17177) ダッシュボード作成のREST APIキーをAPIキー名から派生させるのではなくランダム生成に変更。

- [#17223](https://github.com/emqx/emqx/pull/17223) TCPパススルー型プロキシ（例：GCP TCP Proxy NLB、AWS NLB）を `proxy_protocol = true` の SSL リスナーの前段に置いた場合にクライアント証明書が欠落する問題を修正。TLSハンドシェイクは成功し証明書は存在しましたが、認証やルールイベントに露出されていませんでした。CN、subject、完全なPEMなどクライアント証明書に依存する関数、ACLルール、認証バックエンドが正しく動作します。

- [#17330](https://github.com/emqx/emqx/pull/17330) `proxy_protocol` 有効なTCPおよびSSLリスナーのPROXY Protocol v2 TLVパーサーを強化しました。以前は宣言長がバッファを超過するTLVがあってもパーサーが静かにTLVストリームを切り詰め、後続フィールドを破棄していました。現在は厳密に解析し、不正なTLVストリームは接続拒否と警告ログで処理します。

- [#17428](https://github.com/emqx/emqx/pull/17428) ダッシュボードのOIDC SSOクラッシュを修正。プロバイダーの `.well-known/openid-configuration` レスポンスに `Cache-Control` ヘッダー（例：`max-age=0`、Kanidmで観測）が含まれると、OIDCスーパーバイザーが再起動予算を使い果たし、SSOが設定再保存なしに回復不能になる問題。キャッシュコントロールパーサーを寛容にし、ワーカーが異常終了しないようにし、スーパーバイザーは1分間に複数回の再起動を許容して一時的な障害をクリーンにリトライします。

#### ゲートウェイ

- [#17141](https://github.com/emqx/emqx/pull/17141) CoAP接続モードのトークンテイクオーバーを修正。再接続するUDP/DTLSクライアントが有効なトークンで再開でき、無効なトークン/クライアントID組み合わせは拒否されます。CoAPテイクオーバー接続フック実行前に必要な接続情報フィールドが存在することを保証。

- [#17258](https://github.com/emqx/emqx/pull/17258) MQTT-SNゲートウェイで、同一セッションに対して2回目のCONNECTパケットを送信した接続クライアントがクラッシュする問題を修正。ゲートウェイはDISCONNECTで応答しセッションを正常に閉じます。

- [#17287](https://github.com/emqx/emqx/pull/17287) MQTT-SNクライアントが接続またはWill状態で予期しないパケット（接続セットアップ中のDISCONNECT、Willハンドシェイク完了前のREGISTER、Willトピック存在前のWILLMSGUPD）を受信してクラッシュする問題を修正。

- [#17419](https://github.com/emqx/emqx/pull/17419) CoAPゲートウェイのオブザーブ通知が `gateway.coap.notify_type` 設定を尊重するよう修正しました。

  オブザーブ通知は現在、セッションごとに1つの確認応答可能なインフライトウィンドウと、すべてのオブザーブトークンで共有される固定長100エントリの保留キューを使用します。確認応答可能な通知がインフライト中は、後続の通知はキューに蓄積され、キューが満杯になると最も古い通知が破棄され、`delivery.dropped.queue_full` がインクリメントされ、抑制された警告がログに出ます。

  オブザーブ関係のキャンセル時には、観測中のトピック/フィルターおよびオブザーブトークンに対応する保留通知も削除され、ワイルドカードオブザーブフィルターを含め、クライアントがオブザーブをキャンセルした後に通知が配信されることはありません。

- [#17507](https://github.com/emqx/emqx/pull/17507) 認証が完了する前にパブリッシュまたはサブスクライブ処理に進む可能性があったゲートウェイの処理経路を修正しました。

  MQTT-SN の QoS -1 のパブリッシュでは、負の QoS 用の既存の固定クライアント ID を使用し、配信前にゲートウェイ認証とパブリッシュの認可チェックに合格する必要があります。

  NATS は認証が設定されていない場合もセキュリティプロファイルに従います。強化プロファイルでは、リスナー認証を明示的に無効にしない限り、匿名のパブリッシュ、サブスクライブ、接続を拒否します。

  STOMP は CONNECT が完了する前に受信した SEND および SUBSCRIBE フレームを拒否します。トランザクション内の SEND も対象です。

  CoAP のコネクションレスモードでは、`/ps` のパブリッシュおよび Observe リクエストをパブリッシュ・サブスクライブ処理の前に認証します。強化プロファイルで認証が設定されていない場合、リスナー認証を明示的に無効にしない限り、これらのリクエストを拒否します。

#### 可観測性

- [#16956](https://github.com/emqx/emqx/pull/16956) クライアント接続終了理由が `emsgsize`（受信パケットが `mqtt.max_packet_size` を超過）時のログレベルを情報から警告に変更。

- [#17002](https://github.com/emqx/emqx/pull/17002) `minirest`ライブラリをバージョン1.4.12に更新しました。このバージョンでは、EMQX APIが`204 No Content`ステータスラインで不正な`content-length`ヘッダーを生成するバグを修正しています。

- [#17024](https://github.com/emqx/emqx/pull/17024) ダッシュボードのHTTPリスナーがIPv6アドレスの場合、自動的にIPv6を使用するようになり、`inet6 = true`の明示設定が不要になりました。

- [#17054](https://github.com/emqx/emqx/pull/17054) `GET /api/v5/configs?key=...`が`Accept: application/json`設定時に不完全なデータを返す問題を修正しました。

  以前はJSONレスポンスが`key`クエリパラメータを無視し、`multi_tenancy`などのキーを含まない固定のルート設定のサブセットを常に返していました。現在はJSONレスポンスでもhocon（text/plain）レスポンスと一貫して`key`パラメータを正しく反映します。

- [#17118](https://github.com/emqx/emqx/pull/17118) マルチテナンシーのリストエンドポイント（`/mt/ns_list`, `/mt/ns_list_details`, `/mt/managed_ns_list`, `/mt/managed_ns_list_details`, `/mt/ns/{ns}/client_list`）のページネーションを改善：

  - RFC 8288準拠の `Link: <?...>; rel="next"` レスポンスヘッダーを追加。次ページがある場合はクエリのみのURIリファレンスを含み、存在しない場合は最終ページを示します。これにより、完全なページ（`len(results) == limit`）が「データなし」と区別できない問題を解消。
  - 既存の排他的カーソル（`last_ns`, `last_clientid`）に加え、包括的なキーセットカーソル（`first_ns`, `first_clientid`）を追加。包括的カーソルは完全一致検索（例：`?first_ns=foo&limit=1`）をサポートし、ページネーションのLinkヘッダーで維持可能。両者は同一リクエストで排他であり、両方指定するとHTTP 400を返します。

- [#17134](https://github.com/emqx/emqx/pull/17134) 6.2.0以前に作成されたクライアントIDおよびユーザー名の正規表現禁止リストAPIで `invalid json term` エラーが返される問題を修正しました。古いリリースからデータベースに保持されていたコンパイル済み正規表現を、レスポンスシリアライズ時に元のパターン文字列に戻すようにしました。

- [#17227](https://github.com/emqx/emqx/pull/17227) クラスター設定ファイル保存エラー時にファイル名と原因をログに明示するようにしました。

  `cluster.hocon`（またはそのディレクトリ）が読み取り専用、イミュータブル、または書き込み不可の場合（例：コンテナに読み取り専用マウント）、ダッシュボードやREST API経由の設定変更は以前は HTTP 400 と `{config_update_crashed,{badmatch,{error,ebusy}}}` を返し、ファイル名がログに出ませんでした。

  現在は：

  - 実際のファイルパスと理由（`eacces`、`eperm`、`ebusy`など）を含む`failed_to_save_conf_file`ログを出力し、運用者向けの原因例もヒントとして表示。
  - HTTP 400レスポンスボディにファイル名と理由を構造化して返し、ダッシュボード上で原因を容易に確認可能。

  以前は一時ファイル書き込み失敗時（例：読み取り専用ディレクトリ）にAPIがHTTP 200を返しつつ変更が永続化されない問題もありましたが、これも正しく失敗を報告するようになりました。

- [#17246](https://github.com/emqx/emqx/pull/17246) `jose`ライブラリを1.11.10から1.11.12にアップグレードし、新しいOTPリリース向けのECおよびEdDSAキーの修正を取り込みました。

- [#17247](https://github.com/emqx/emqx/pull/17247) プラグインのREST APIコールバックがクラッシュしたりタイムアウト時間を超過した場合、ブローカーは失敗したAPIメソッドとパス、設定されたタイムアウトをログに記録するようになりました。これにより、混在するトラフィックログの中でも問題のある呼び出しを特定できます。タイムアウトは警告（エラーではなく）としてログに記録され、プラグインコールバックが正当により多くの時間を必要とする場合に設定を上げるべき`plugins.api_endpoint.timeout`のヒントが含まれます。

- [#17254](https://github.com/emqx/emqx/pull/17254) コンテナ内のメモリ使用量報告を改善しました。ブローカーはcgroup v2、cgroup v1、ホストの`/proc/meminfo`のうち最も制約の厳しいメモリ値を選択します（最小の非ゼロ合計値を選び、使用率が大きい方が優先）。以前はcgroup制限が厳しいコンテナでホスト側の値が70%以上を示す一方、cgroup制限は10%未満だったり、その逆もありました。また、メモリ制限なしのcgroupでは使用率が約0%と誤認されていました。過負荷保護閾値や`Memory used`メトリクスは実際にプロセスを制約する制限を反映します。

- [#17319](https://github.com/emqx/emqx/pull/17319) `GET /api/v5/schemas/{hotconf,actions,connectors}`が`Content-Type: application/json`でレスポンスを返すようになりました。以前はレスポンスボディは有効なJSONでしたが、ヘッダーが`text/plain; charset=utf-8`であり、コンテンツタイプで処理するクライアントが動作しませんでした。

- [#17406](https://github.com/emqx/emqx/pull/17406) 名前空間管理者が開始したトレースでキャプチャされるイベントを、その管理者の名前空間に制限。トピック、IPアドレス、クライアントIDタイプのトレースに適用。ルールIDタイプのトレースは既にこの動作でした。

- [#17473](https://github.com/emqx/emqx/pull/17473) プラグインのErlangアプリケーションが停止できない場合（他の実行中のアプリケーションが依存しているため）、`unabled_to_stop_plugin_apps`のログレベルを警告から情報に引き下げました。これはプラグインアンロード時に予期される対応不要の状態であり、もはや警告を発しません。

#### デプロイメント

- [#17311](https://github.com/emqx/emqx/pull/17311) コンテナのホスト名が解決できない場合のDocker起動を修正しました。エントリポイントはノード名自動生成前にインターフェースのIPアドレスにフォールバックし、ノードホストが特定できなければ明確なエラーで失敗します。

- [#17369](https://github.com/emqx/emqx/pull/17369) ダッシュボードリスナーのデフォルト設定（`http.bind`およびプレースホルダーのHTTPS用`ssl_options`）をユーザー編集可能な`etc/emqx.conf`から配布済みの`etc/base.hocon`に移動しました。以前は`emqx.conf`のハードコードされたブロックが再起動時にデフォルトの自己署名証明書へのランタイム更新を静かに元に戻していました。ダッシュボード、REST API、`emqx_acme`プラグインの自動HTTPS設定によるランタイム更新は再起動後も正しく保持されます。

## 6.2.0

*リリース日: 2026-03-31*

EMQX 6.2.0 にアップグレードする前に、互換性のない変更点と既知の問題を必ず確認してください。

### 強化点

#### AI 相互運用性

- [#16840](https://github.com/emqx/emqx/pull/16840) Agent-to-Agent（A2A）カードレジストリを実装しました。自律型 AI エージェントは、標準化されたイベント駆動型の MQTT 5.0 の仕組みを通じて互いを検出し、連携できます。

- [#16958](https://github.com/emqx/emqx/pull/16958) AI エージェントなどのツールが EMQX HTTP API の仕様全体を一度に取得せず、必要な部分だけを段階的に取得できるように、`/api-spec.md` と `/api-spec.html` エンドポイントを追加しました。

#### コア MQTT 機能

- [#16612](https://github.com/emqx/emqx/pull/16612) `$SETOPTS` トピックを通じてサーバー側でオプションを更新する `emqx_setopts` アプリケーションを導入しました。キープアライブの制御や、未知の `$SETOPTS/*` へのパブリッシュに対する警告の抑制に対応します。

- [#16887](https://github.com/emqx/emqx/pull/16887) `mqtt.subscription_message_filter` で制御するオプションのサブスクリプションメッセージフィルターを追加しました。

  有効にすると、クライアントは `sensor/+/temperature?location=roomA&value>25` のように `?` で始まる条件を末尾に付けてサブスクライブできます。EMQX は MQTT 5.0 ユーザープロパティがフィルター式を満たすメッセージのみを配信します。無効の場合、`?` はトピックフィルターの文字列の一部として扱われ、追加のフィルタリングは行われません。

  フィルターに一致せず破棄されたメッセージは、既存の `delivery.dropped` イベントで理由 `subscription_filter` とともに報告され、新しい `delivery.dropped.filter` メトリクスで集計されます。

- [#16929](https://github.com/emqx/emqx/pull/16929) 新しいリミッタータイプ `delivery_messages` と `delivery_bytes` を導入しました。既存の `messages` と `bytes` リミッターが「単一クライアントによるパブリッシュ」を制限するのに対し、新リミッターは「単一クライアントが任意のソースから受信するメッセージ」を制限します。制限に達すると、QoS 0 メッセージは破棄され、QoS > 0 は内部キューイングされ、リトライがスケジュールされます。リトライ時間はリミッター設定から導出されます。

  新リミッターはメモリーセッション（`durable_sessions.enable = false`）のみサポートします。

  未指定の場合は無制限で、後方互換性を維持します。

- [#16779](https://github.com/emqx/emqx/pull/16779) 不正な最初のパケットを無効なCONNECTパケットとして分類し、ログにより良いプロトコルヒントを追加することで処理を改善。

#### データ統合

- [#16589](https://github.com/emqx/emqx/pull/16589) ルールエンジンで使用する `jq` ライブラリを 1.8.1 に更新しました。

  jq 1.8.1 には 1.6.1 と比べて以下の互換性のない変更があります。

  - 空文字列を jq プログラムに指定するとエラーになります。代わりに `"."` を使用してください。 ([jq#2790](https://github.com/jqlang/jq/pull/2790))
  - 文字列関数 `indices/1`、`index/1`、`rindex/1` はバイト単位からコードポイント単位のインデックスに変更されました。バイト単位の位置を求めるには `utf8bytelength/0` を使用してください。 ([jq#3065](https://github.com/jqlang/jq/pull/3065))
  - `tonumber/0` は前後に空白のある数値を拒否します。呼び出す前に `trim/0` を使用してください。 ([jq#3055](https://github.com/jqlang/jq/pull/3055), [jq#3195](https://github.com/jqlang/jq/pull/3195))
  - `last(empty)` は `first(empty)` と同様に何も出力しません。 ([jq#3179](https://github.com/jqlang/jq/pull/3179))
  - `limit/2` に負の件数を指定するとエラーになります。 ([jq#3181](https://github.com/jqlang/jq/pull/3181))
  - Tcl 形式の複数行コメントがサポートされ、既存コードの解析結果が変わる場合があります。 ([jq#2989](https://github.com/jqlang/jq/pull/2989))
  - 10 進数の変換先が decimal64 から binary64（倍精度）に変わりました。 ([jq#2949](https://github.com/jqlang/jq/pull/2949))
  - `nth/2` に範囲外のインデックスを指定すると、エラーを返さず何も出力しません。 ([jq#2674](https://github.com/jqlang/jq/pull/2674))
  - 文字列に 0 または 1 未満の値を掛けると空文字列を出力します。 ([jq#2142](https://github.com/jqlang/jq/pull/2142))

- [#16634](https://github.com/emqx/emqx/pull/16634) 外部 HTTP スキーマ検証で GET リクエストをサポートしました。スキーマレジストリのエントリで HTTP メソッドを指定できます。デフォルトは引き続き POST です。

- [#16647](https://github.com/emqx/emqx/pull/16647) GreptimeDB と EMQX Tables のアクションでは、接尾辞 `i` または `u` のない整数値をデータベースへの送信前に自動的に `float64` に変換します。

  InfluxDB の書き込み構文では浮動小数点数がデフォルトの数値型で、整数には明示的な指定が必要です。以前は EMQX が指定のない整数を 1 文字の文字列として解釈し、対象列が浮動小数点型の場合に挿入が失敗していました。

- [#16707](https://github.com/emqx/emqx/pull/16707) Azure Event Grid とのデータ統合をサポートしました。

- [#16750](https://github.com/emqx/emqx/pull/16750) GCP コネクター（GCP Pub/Sub プロデューサーとコンシューマー、BigQuery）で、サービスアカウントの権限借用による Workload Identity Federation（WIF）認証をサポートしました。現在は Client Credentials グラントを使用する OIDC ワークロード ID プールプロバイダーのみが対象です。

- [#16773](https://github.com/emqx/emqx/pull/16773) SSL を有効にした MQTT コネクターで Server Name Indication（SNI）を指定しなかった場合に、サーバーのホスト名が自動的に設定されるようになりました。

- [#16893](https://github.com/emqx/emqx/pull/16893) QuasarDB とのデータ統合をサポートしました。

- [#16962](https://github.com/emqx/emqx/pull/16962) Kafkaソースのポーリング動作を改善。レコードがない場合に空バッチを即座に返すのではなく、データが来るまで短時間待機するようにし、不必要なポーリング遅延を減らしKafkaコンシューマーが新規レコードをより安定して受信できるようにしました。

#### アクセス制御

- [#16597](https://github.com/emqx/emqx/pull/16597) MySQL および PostgreSQL の認証と認可で、SQL テンプレート内の許可されていない変数と引用符で囲まれた変数の処理を改善しました。

- [#16616](https://github.com/emqx/emqx/pull/16616) ダッシュボードユーザーの新規作成時にロールとネームスペースを抽出する `jq` 式を指定できるよう、SSO OIDC バックエンドに設定項目を追加しました。

- [#16759](https://github.com/emqx/emqx/pull/16759) 現在のシステム時刻を秒単位とミリ秒単位でそれぞれ取得する `timestamp_s` 関数と `timestamp_ms` 関数を Variform 式に追加しました。接続時に追加のクライアント属性を設定する場合などに使用できます。

- [#16817](https://github.com/emqx/emqx/pull/16817) 認証と認可のメトリクスカウンターをリセットする REST API エンドポイントを追加しました。

  - `POST /authentication/:id/metrics/reset` は特定の認証器のカウンターをリセットします。

  - `POST /authorization/sources/:type/metrics/reset` は特定の認可ソースのカウンターをリセットします。

#### 管理

- [#16958](https://github.com/emqx/emqx/pull/16958) コマンドラインで API キーの一覧表示、詳細表示、追加、削除、有効化、無効化を行う `emqx ctl api_keys` コマンドを追加しました。

#### プラグイン

- [#16849](https://github.com/emqx/emqx/pull/16849) プラグインAPIエンドポイントに対してクッキー認証のフォールバックを追加。

  ダッシュボードが提供するプラグインUIのiframeは、`Authorization` ヘッダーがない場合に `emqx_auth` クッキーで認証可能になりました。対象は `/api/v5/plugin_api/...` パスのみです。

#### ゲートウェイ

- [#16734](https://github.com/emqx/emqx/pull/16734) NATS Server との認証機能の差を縮めるため、NATS ゲートウェイに順序を指定できる内部認証方式 `token`、`nkey`、`jwt` を追加しました。

#### デプロイメントとセキュリティ

- [#16653](https://github.com/emqx/emqx/pull/16653) `node.dist_bind_address` で Erlang 分散通信のリスナーアドレスを設定できるようになりました。

  例えば、`node.dist_bind_address = "10.0.1.5"` と指定します。以前は `vm.args` で `-kernel inet_dist_use_interface {10,0,1,5}` と指定する必要がありました。

- [#16888](https://github.com/emqx/emqx/pull/16888) ローカルでの開発とテスト用に EMQX パッケージに同梱されるデフォルトの TLS 証明書バンドルを更新しました。新しいサーバー証明書の対象は `localhost` とループバックアドレス（`localhost`、`127.0.0.1`、`::1`）のみです。これらのデフォルト証明書は本番環境で使用しないでください。

- [#16916](https://github.com/emqx/emqx/pull/16916) `emqx_cert_expiry_at` Prometheus メトリクスが、MQTT リスナーで使用される管理証明書バンドルに属する証明書の有効期限を考慮するようになりました。

#### パフォーマンス

- [#16500](https://github.com/emqx/emqx/pull/16500) アイドル時のメモリ使用量を最適化し、レートメトリクスの維持コストを削減しました。5 分間の平均レートは、厳密な移動平均から指数加重移動平均（EWMA）に変更されました。

- [#16547](https://github.com/emqx/emqx/pull/16547) TLS ハンドシェイクのオーバーヘッドを削減するため、TLS 1.2 のセッション再利用をデフォルトで無効にしました。TLS 1.2 のセッションキャッシュはノードごとに 1,000 件が上限で、特に接続数の多い大規模クラスターでは再利用率が非常に低いためです。

- [#16794](https://github.com/emqx/emqx/pull/16794) ノードレベルの認証キャッシュと認可キャッシュをデフォルトで有効にしました。同じクライアントの繰り返しのチェックでバックエンドへの問い合わせが減り、一般的な環境で認証と認可の性能が向上します。

- [#16829](https://github.com/emqx/emqx/pull/16829) NATS ゲートウェイのパブリッシュ処理を最適化し、フレーム解析、サブジェクトとトピックの処理、メトリクスの更新、ACK とメッセージの構築に伴うメッセージごとの負荷を削減しました。

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheusメトリクス収集のオーバーヘッドを削減し、Mria統計の誤った繰り返しクエリを回避しました。

- [#16550](https://github.com/emqx/emqx/pull/16550) サブスクライブの ACL チェック結果のキャッシュを停止しました。MQTT のサブスクライブは通常、接続ごとに 1 回しか行われず、キャッシュの効果が小さい一方でメモリを消費するためです。

### バグ修正

#### コア MQTT 機能

- [#16721](https://github.com/emqx/emqx/pull/16721) `await_rel_timeout` 経過後の QoS 2 の重複処理を修正しました。以前はブローカーの PUBREL 待機状態が期限切れ（デフォルトは 300 秒）になった後にクライアントが `DUP=1` で QoS 2 PUBLISH を再送すると、メッセージが再び配信される場合がありました。現在は重複したハンドシェイクパケットとして扱い、アプリケーションメッセージを再配信せずに `PUBREC` を返します。

- [#16725](https://github.com/emqx/emqx/pull/16725) デフォルトのゾーン設定およびグローバル設定で `conn_congestion.enable_alarm = false` とし、TCP 接続の輻輳アラームをデフォルトで無効にしました。

- [#16781](https://github.com/emqx/emqx/pull/16781) 保持メッセージが利用不可の場合のCONNECT検証を修正。

  `mqtt.retain_available` が `false` の場合、Will RetainがセットされたCONNECTパケットは正しく拒否され、CONNACK理由コード `Retain not supported (0x9A)` が返されます。

- [#16783](https://github.com/emqx/emqx/pull/16783) MQTT v5 SUBSCRIBEの `Subscription-Identifier` の上限検証を修正。

  MQTT仕様で定義された最大有効値 `268435455`（0x0FFFFFFF）を受け入れるようになりました。

- [#16974](https://github.com/emqx/emqx/pull/16974) EMQX 6.1.1で、保持メッセージを含むトピックフィルターにサブスクライブしていたセッションが、再サブスクライブなしで引き継がれた場合にメッセージを再受信していた問題を修正し、以前の動作に戻しました。つまり、明示的な再サブスクライブなしのセッション再開や引き継ぎ時には保持メッセージの反復は停止します。

- [#16876](https://github.com/emqx/emqx/pull/16876) ログメッセージ`msg_publish_not_allowed`を`msg_not_routed_to_subscribers`に変更しました。

#### データ統合

- [#16803](https://github.com/emqx/emqx/pull/16803) MySQL アクションでバッチ処理を設定する際のエラー報告を改善しました。

- [#16796](https://github.com/emqx/emqx/pull/16796) コネクターアクションでの複数行SQL文の処理を修正。

- [#16936](https://github.com/emqx/emqx/pull/16936) Azure Blob Storageアクションの集約モードで、コンテナ内のblob数が多すぎるとヘルスチェックがタイムアウトする問題を修正。

- [#16955](https://github.com/emqx/emqx/pull/16955) Kafkaプロデューサーアクションの誤検知によるヘルスチェック警告ログを排除。

  Kafkaプロデューサーが長時間アイドルすると接続が切断されることがあり（通常10分）、そのタイミングでヘルスチェックが行われると `"not_all_kafka_partitions_connected"` という誤警告が発生していました。

- [#16972](https://github.com/emqx/emqx/pull/16972) HTTPおよびGCP PubSubアクションで、`closing` 理由の一時的接続エラーを回復可能エラーとして扱うように修正し、ログノイズを削減。

- [#16863](https://github.com/emqx/emqx/pull/16863) 既に期限切れのリクエストに対する非同期応答受信時に警告ログを追加。

- [#16847](https://github.com/emqx/emqx/pull/16847) メッセージ変換式で非ASCIIのユニコード文字列を使用した際のクラッシュを修正。

- [#16979](https://github.com/emqx/emqx/pull/16979) MQTT 受信ブリッジでリモートメッセージキュー `$queue/{name}/{bind-filter}` からメッセージを取得できるようになりました。

#### アクセス制御

- [#16780](https://github.com/emqx/emqx/pull/16780) 認可ソース検証で `type` フィールドが欠落したリクエストが内部エラーを引き起こす問題を修正。現在は明確な `BAD_REQUEST` バリデーションエラーを返します。

- [#16805](https://github.com/emqx/emqx/pull/16805) 動的ACL判定のため認可キャッシュ保存をオプトアウト可能にするauthzフック結果のサポートを追加。

- [#16865](https://github.com/emqx/emqx/pull/16865) `mqtt.client_attrs_init` 式に `cert_common_name` と `cert_subject` のエイリアスを追加。既存の `cn` と `dn` 変数に加え利用可能です。

- [#16868](https://github.com/emqx/emqx/pull/16868) REST API認証エラーメッセージを改善し、プログラムクライアントがベアラートークンの繰り返しログインではなくAPIキー（Basic認証）を使用するよう誘導。エラー応答に `api_key.bootstrap_file` 設定オプションと永続APIキー作成用の `POST /api_key` エンドポイントを明記。

- [#16928](https://github.com/emqx/emqx/pull/16928) ダッシュボードで作成する REST API キーは、キー名から生成する方式からランダムに生成する方式に変更されました。

- [#16939](https://github.com/emqx/emqx/pull/16939) 組み込みデータベース認証器が、デフォルトのブートストラップファイルパスが設定されているがファイルが存在しない場合に警告をログに出さないよう修正。

#### 永続ストレージ

- [#16874](https://github.com/emqx/emqx/pull/16874) DS RaftによるDurable Storageで、クラスターリーダーシップの急速な変更後に新規メッセージ受け入れが停止する稀な問題を修正しました。ノード再起動が必要でしたが、改善されました。

#### クラスター

- [#16534](https://github.com/emqx/emqx/pull/16534) クラスターノードの障害検出を早めるため、`net_ticktime` のデフォルト値を 2 分から 1 分に短縮しました。

#### プラグイン

- [#16842](https://github.com/emqx/emqx/pull/16842) ピアノードにまだプラグイン設定がない場合のノイズの多い警告ログを削減。

  以前は起動時にピアからプラグイン設定を取得しようとして全ピアが設定なしの場合でも警告を出していました。現在はこの無害なケースをデバッグレベルでログ出力し、RPC失敗やタイムアウトなどの実際のエラーのみ警告として残します。

- [#16843](https://github.com/emqx/emqx/pull/16843) HTTPヘッダーおよびクエリ文字列パラメータがプラグインAPIハンドラーに渡されず、プラグインが空のヘッダーや欠落したクエリパラメータを受け取っていた問題を修正。

- [#16904](https://github.com/emqx/emqx/pull/16904) 同時に複数バージョンの同一プラグインを有効化または起動できないように制限。新しいバージョンを有効化すると古いバージョンは自動的に無効化され、管理APIアクションは他のバージョンがまだアクティブな場合に成功ではなく明確なエラーを返します。

#### ゲートウェイ

- [#16536](https://github.com/emqx/emqx/pull/16536) DTLS 接続モードで動作する CoAP ゲートウェイの問題を修正しました。

#### 可観測性

- [#16879](https://github.com/emqx/emqx/pull/16879) 監査ログDBキャッシュサイズの主要設定キーとして`log.audit.cache_size`を追加し、後方互換性のために`log.audit.max_filter_size`も維持しました。

#### デプロイメント

- [#16901](https://github.com/emqx/emqx/pull/16901) RHEL 9.6 LTS向けRPMパッケージのOpenSSL依存関係を修正しました。RHEL 9.7以降は `openssl >= 3.5.1`、それ以前のRHEL 9は `openssl >= 3.0.7` に固定しました。

#### ExHook

- [#16890](https://github.com/emqx/emqx/pull/16890) ExHookで再接続成功時に同じサーバー名が重複してリストに追加され、コールバックが繰り返し発行される問題を修正。

#### ライセンス

- [#16764](https://github.com/emqx/emqx/pull/16764) ライセンスの適用ロジックに `STANDARD` と `VIP` の顧客区分を導入しました。正式ライセンスの `STANDARD` では、有効期限が切れてから新しいセッションが制限されるまでの猶予期間を 90 日から 15 日に短縮しました。

## 6.1.6

*リリース日: 2026-12-11*

### 概要

EMQX Enterprise 6.1.6 は、TLS接続のバーストを並列で処理し、アイドル接続のメモリ使用量を削減し、耐久セッション、メッセージキュー、およびメッセージストリームからの配信を改善しました。2つのプラグインAPIにより、オペレーターはデバイスへのブロードキャストやHTTP経由でのマッピングテーブル管理が可能です。Ubuntu 26.04パッケージも利用可能になりました。

### アップグレードノート

- [#20307](https://github.com/emqx/emqx/pull/20307) **管理証明書。** 新規アップロードされた秘密鍵および鍵パスワードファイルはモード `0600` を使用します。クラスタにノードが参加した際にコピーされた既存ファイルを含め、同じ権限を適用するには、各ノードで `emqx eval 'emqx_managed_certs:ensure_private_file_modes().'` を実行してください。成功すると `ok` が返ります。

- [#20406](https://github.com/emqx/emqx/pull/20406) アップグレード前に既存の `ssl.managed_certs` の `bundle_name` を確認してください。EMQXは証明書REST APIの命名規則を適用します。名前は1～254バイトで、ASCIIの英数字で始まり、ASCIIの英数字、アンダースコア、ハイフンのみを含む必要があります。無効なバンドル名の設定はEMQXによって拒否されます。

- [#20388](https://github.com/emqx/emqx/pull/20388) **ルールエンジン設定。** `rule_engine.ssrf` は設定ファイルと各ノードでの `emqx ctl conf reload` で管理するか、クラスタ全体では `emqx ctl conf load` を使用してください。この設定はダッシュボードとREST APIでは読み取り専用です。バックアップから復元する場合は `emqx ctl data import` を使用します。ダッシュボードやREST API経由のバックアップインポートでは `rule_engine.ssrf` は変更されません。ネームスペース管理者は `rule_engine.rules` 以下で自身のルールを管理可能です。他のルールエンジン設定はクラスタ全体に適用されます。

- [#19746](https://github.com/emqx/emqx/pull/19746) **CoAPおよびLwM2M。** アップグレード前にブロックワイズの `max_body_size` と `exchange_lifetime` を正の値に設定してください。ゲートウェイはゼロまたは負の値を拒否します。

- [#19968](https://github.com/emqx/emqx/pull/19968) **ブロードキャストプラグイン。** 既に `emqx_bcast` を実行している場合、クラスタ全体で同じプラグインバージョンを使用してください。バージョン変更時は古いバージョンをクラスタ全体でアンインストールし、新しいバージョンをインストールします。ローリングブローカーアップグレード中は、全ノードでプラグインを停止し、最後のノードのアップグレード後に有効化してください。

- [#20322](https://github.com/emqx/emqx/pull/20322) リスナーおよびゲートウェイのマウントポイントを、`${username}` などのプレースホルダー置換値も含めて確認してください。EMQXは結果のマウントポイントが無効なMQTTトピック名の場合、接続を拒否します。例えば、`user+tag@example.com` のようなユーザー名は `+` を含むため `${username}/` は無効です。同様に `#` も制限されます。影響を受けるクライアントは `connection_refused_due_to_invalid_mountpoint` 警告で確認可能です。

- [#20287](https://github.com/emqx/emqx/pull/20287) ネームスペースのシークレットフィールドにある `file://` 参照は、更新またはインポート前にシークレット値に置き換えてください。既存の参照があるとコネクター、アクション、ソースの更新が妨げられます。拒否されたリクエストはHTTP 400を返し、該当フィールド名を通知します。

- [#20225](https://github.com/emqx/emqx/pull/20225) アップグレード後はクライアント一覧とトレースログの読み取りを再起動してください。`GET /clients_v2` の `cursor` と `GET /trace/{name}/log` の `position` は新フォーマットを使用します。アップグレード前の値を使うとHTTP 400が返ります。パラメータなしで再リクエストしてください。Username Quota 1.2.3では、`GET /quota/usernames` のページネーションも古いカーソルなしで再起動してください。

- [#20048](https://github.com/emqx/emqx/pull/20048) **GreptimeDB。** ネイティブアクションは、書き込み結果が不明なタイムアウトを含む一時的な書き込み失敗を再試行します。再試行により失敗書き込みが回復するか、元の書き込み成功時は重複または上書きされる可能性があります。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#20058](https://github.com/emqx/emqx/pull/20058) Datalayersコネクターでは空でないデータベース名を指定してください。Arrow Flight over TLSではPEM CAファイルを指定し `verify_peer` を使用します。`verify_none` は拒否され、クライアント証明書、管理証明書、SNI無効はサポートされません。デフォルトの `influxdb_v1` ドライバーはTLS動作を維持します。

- [#19254](https://github.com/emqx/emqx/pull/19254) [#19294](https://github.com/emqx/emqx/pull/19294) `GET /api/v5/configs` のプレーンテキスト設定エクスポートはグローバル管理者アカウントを使用します。マスク済みJSONエクスポートは変更ありません。ビューアーはバックアップファイルの一覧を取得できますが、ダウンロードは管理者のみ可能です。

- [#19882](https://github.com/emqx/emqx/pull/19882) ルールSQLの `jq` 関数は `env` と `$ENV` に空オブジェクトを返すようになりました。プロセス環境変数を読むルールは更新してください。

- [#19694](https://github.com/emqx/emqx/pull/19694) [#20146](https://github.com/emqx/emqx/pull/20146) 古いHTTPまたはWebSocketサービスとの統合を確認してください。HTTPクライアントは応答ヘッダーとフレーム制限を強制します。REST APIは最大100クエリパラメータを受け入れます。インバウンドリクエストでは、HTTP/2ストリームはデコードヘッダーが32 KB超でリセットされ、HTTP/1.1ヘッダーラインが100超で431を返し、不完全なマルチパートヘッダーは2,048バイト超で拒否されます。完全なマルチパートヘッダーはより大きくても構いません。

- [#20191](https://github.com/emqx/emqx/pull/20191) `plugins.install_dir` の変更はノード再起動が必要です。設定ファイルまたは `EMQX_PLUGINS__INSTALL_DIR` でディレクトリを設定してください。

- [#19885](https://github.com/emqx/emqx/pull/19885) [#19910](https://github.com/emqx/emqx/pull/19910) MQTTコネクターとクラスタリンクの `retry_interval`、RabbitMQコネクターの `heartbeat` を見直してください。EMQXは設定された秒数をクライアントに渡します。`15s` や `30s` の書式は有効です。以前の挙動を回避するために選択した値は再確認してください。

- [#20395](https://github.com/emqx/emqx/pull/20395) **SCRAMおよびKerberos認証。** 組み込みSCRAM、HTTP SCRAM、Kerberosを使用するクライアントは、CONNECT時および再認証時に非空のMQTTセッションユーザー名と一致するIDで認証する必要があります。デフォルトではCONNECTに一致するユーザー名を送信します。`peer_cert_as_username` がセッションユーザー名を供給する場合は、証明書由来の名前で認証します。この場合、CONNECTのユーザー名は省略または異なっていても構いません。

### 強化点

#### 接続、ストレージ、スループット

- [#19947](https://github.com/emqx/emqx/pull/19947) [#19420](https://github.com/emqx/emqx/pull/19420) [#19256](https://github.com/emqx/emqx/pull/19256) TLSリスナーは、クライアントがバーストで再接続する際に接続を並列で開始します。ハンドシェイクはCA証明書パスの繰り返しファイル参照を回避します。アイドル状態のTLS 1.3接続は暗号状態を解放し、TLS接続は共有ソケットオプションのメモリ使用量を削減します。

- [#19247](https://github.com/emqx/emqx/pull/19247) [#19860](https://github.com/emqx/emqx/pull/19860) [#19278](https://github.com/emqx/emqx/pull/19278) `gen_tcp` バックエンドのアイドルMQTT接続は `mqtt.idle_timeout` の半分経過後にハイバネートします（3～15秒の範囲）。接続はレートリミッター状態をオンデマンドで割り当て、共通設定を共有し、レート制限設定時に接続あたり約0.5 KB節約します。外部サブスクリプションも接続ごとのメモリ使用量を削減します。

- [#19751](https://github.com/emqx/emqx/pull/19751) [#19901](https://github.com/emqx/emqx/pull/19901) [#20223](https://github.com/emqx/emqx/pull/20223) 定期的なグローバルガベージコレクションはデフォルトで15分毎に実行されます。各スイープはプロセステーブルを段階的に走査し、作業を時間的に分散し、サービス停止時に停止します。無効化するには `node.global_gc_interval = disabled` に設定しノードを再起動してください。

- [#19763](https://github.com/emqx/emqx/pull/19763) [#19787](https://github.com/emqx/emqx/pull/19787) 起動時のメモリ使用量を約1.5 MB削減し、小さい読み込み後の過剰なソケットバッファのメモリ保持を減らしました。デフォルトのErlang分散およびクラスタRPCソケットバッファは1088 KiBです。

- [#19556](https://github.com/emqx/emqx/pull/19556) [#20106](https://github.com/emqx/emqx/pull/20106) 高頻度のサブスクライブ変更時のSUBSCRIBEレイテンシを削減しました。レプリカントノードは切断されたクライアントをバッチでレジストリから削除し、コアノードへの往復が遅い場合でもクライアントの再接続を早めます。

- [#19624](https://github.com/emqx/emqx/pull/19624) [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) 耐久ストレージはトランザクションごとの操作数を制限し、書き込みキューが設定上限を超えると古いトランザクションを破棄可能です。耐久セッションはトランザクション競合の追跡に必要なメモリを削減し、QoS 2パブリッシュ処理時に冗長なストレージ操作をスキップします。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのコンシューマーはリプレイ開始または再開時に保持期間外のレコードをスキップし、保存済みのアックを保持します。

- [#19217](https://github.com/emqx/emqx/pull/19217) メッセージキューとメッセージストリームは、49.71日を超える通常メッセージの保持期間を受け入れるようになりました。

#### プラグインとデプロイメント

- [#17917](https://github.com/emqx/emqx/pull/17917) [#19608](https://github.com/emqx/emqx/pull/19608) [#19968](https://github.com/emqx/emqx/pull/19968) 新しい `emqx_bcast` プラグインは、製品のオンラインデバイスへのブロードキャスト、選択デバイスへのバッチ配信、メッセージの事前登録（重複排除と有効期限付き）をサポートします。`POST /api/v5/plugin_api/emqx_bcast/pub` でパブリッシュし、`GET /api/v5/plugin_api/emqx_bcast/metrics` でPrometheusメトリクスを取得します。バージョン0.4.5は再接続や所有権変更時にデバイスごとのQoS 1アック進捗を保持します。

- [#19948](https://github.com/emqx/emqx/pull/19948) Mapping Tables 0.2.0 は `/api/v5/plugin_api/emqx_maptabs/` 以下にRESTエンドポイントを追加し、テーブルのアップロード、置換、読み取り、一覧、削除、リロードを可能にします。`plugin_api` スコープのAPIキーを使用してください。ノードがアップロードや削除の確認に失敗するとHTTP 503を返し、該当ノード名を通知します。リクエストを繰り返して変更適用を完了してください。

- [#19801](https://github.com/emqx/emqx/pull/19801) プラグイン作者は外部サブスクリプションハンドラーでタグ付きプロセスモニターを使用可能です。各ハンドラーは自身のモニター通知を受け取ります。

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` を設定すると特定ノードで事前インストール済みプラグインバージョンを実行できます。展開済みパッケージは `plugins.install_dir` に存在する必要があります。ノードはクラスタ全体のプラグイン状態に関係なく起動時に開始します。APIは `pinned` と報告し、ローカルCLIでライフサイクルを制御可能です。クラスタ内で異なるバージョンが動作する場合は互換性が必要です。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しい `plugin_api` スコープはAPIキーとダッシュボードユーザーにプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、設定、ライフサイクル操作は引き続き `system` スコープが必要です。

- [#19931](https://github.com/emqx/emqx/pull/19931) プラグインがパブリッシュフックでメッセージの永続化を報告するための `emqx_message:mark_persisted/1` を追加しました。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04パッケージを追加しました。Debianパッケージは依存関係に `procps`、`adduser`、`awk` を宣言します。

#### データ統合

- [#19544](https://github.com/emqx/emqx/pull/19544) S3コネクターおよびファイル転送用S3エクスポーターは明示的な署名用 `region` を受け入れます。省略時はエンドポイントからリージョンを推測し、AWS PrivateLinkホスト名も含みます。同じリージョンが事前署名URLにも適用されます。

### バグ修正

#### MQTT、セッション、ルーティング

- [#18438](https://github.com/emqx/emqx/pull/18438) [#19174](https://github.com/emqx/emqx/pull/19174) [#20103](https://github.com/emqx/emqx/pull/20103) [#20170](https://github.com/emqx/emqx/pull/20170) [#20210](https://github.com/emqx/emqx/pull/20210) MQTTパケットサイズチェックは固定ヘッダーを含み、クライアントの最大サイズと同じ大きさの送信パケットも配信します。`parse_unit = frame` ではTCPおよびTLSリスナーがCONNECTボディのバッファリング前に `mqtt.max_connect_packet_size` を強制します。確立済み接続では、EMQXは `mqtt.max_packet_size` を超える受信MQTTパケットを `frame_too_large` エラーとして報告します。ストリーミングパーサーは4バイト超のRemaining Lengthフィールドを拒否します。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20229](https://github.com/emqx/emqx/pull/20229) サブスクライバーの最大パケットサイズを超えたメッセージ破棄後も、後続のQoS 1およびQoS 2配信が継続されます。MQTT 3.1または3.1.1の永続セッションクライアントが過大パケットを送信した場合、EMQXは接続を切断し、サブスクライブや保留メッセージを含むセッションを保持します。

- [#19511](https://github.com/emqx/emqx/pull/19511) [#20283](https://github.com/emqx/emqx/pull/20283) EMQXは同一接続上でDISCONNECT後に続くパケットや解析不能なバイトを無視し、正常なDISCONNECTを完了します。

- [#19737](https://github.com/emqx/emqx/pull/19737) 同じトピックフィルターの他のサブスクライバーがサブスクライブ解除または切断した後に、サブスクライバーがメッセージ受信を停止する問題を修正しました。

- [#20056](https://github.com/emqx/emqx/pull/20056) ルーティングスキーマv3では、クラスタを離脱またはダウン中のノードのメンバーを共有サブスクリプションがスキップします。定期的なクリーンアップでこれらの古いメンバーを削除します。

- [#20143](https://github.com/emqx/emqx/pull/20143) [#19612](https://github.com/emqx/emqx/pull/19612) ノード再起動直後に接続するクライアントの信頼性の高いセッションテイクオーバーを復元しました。MQTT 5.0は再認証時にインメモリセッションのWill Delayルールも適用します。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#19899](https://github.com/emqx/emqx/pull/19899) レテイナーの配信およびパブリッシュレート制限のランタイム変更は即時に反映されます。遅延パブリッシュ保持時間は遅延時間に含まれません。

- [#19412](https://github.com/emqx/emqx/pull/19412) [#19703](https://github.com/emqx/emqx/pull/19703) [#20085](https://github.com/emqx/emqx/pull/20085) Sparkplug Bのメトリックエイリアスに関するトピックマウントポイントと、ノードデータがデバイス誕生メッセージ前に到着する場合の問題を修正しました。大きな誕生メッセージはペイロード全体のデコードを必要としなくなりました。

- [#19925](https://github.com/emqx/emqx/pull/19925) 再パブリッシュは遅延メッセージをキューに入った時点で成功とカウントし、`messages.received` と対応するQoSカウンターを増加させます。これによりTPSアラームに影響する可能性があります。拒否またはキュー満杯は失敗とカウントされます。HTTPパブリッシュAPIは拒否された遅延パブリッシュに406を返します。`retainer.stop_publish_clear_msg = true` の場合、新しい遅延保持クリアは拒否され、既存のキュー内クリアはスケジュールされたままです。

#### 耐久セッション、メッセージキュー、ストリーム

- [#20427](https://github.com/emqx/emqx/pull/20427) 耐久セッションの接続クライアントは、耐久ストレージで学習したワイルドカードにマッチするトピックのメッセージを引き続き受信します。以前はストレージ世代追加時に配信が中断され、再接続まで待機していました。

- [#19668](https://github.com/emqx/emqx/pull/19668) メッセージストリームや保持メッセージを消費するクライアントが、セッションテイクオーバー後やNo Local、メッセージ期限切れ、配信レート制限到達時に接続プロセスがクラッシュしメッセージ受信停止または切断する稀なケースを修正しました。配信レート制限到達時はメッセージキューとメッセージストリームはソースでメッセージを保持します。レート制限されたQoS 0ドロップは `delivery.dropped` メトリックを増加させ対応イベントを発行します。

- [#19216](https://github.com/emqx/emqx/pull/19216) [#19551](https://github.com/emqx/emqx/pull/19551) 期限切れレコードは最終値ストリームおよびカウントやバイト制限付きの通常ストリームから削除されます。耐久ストレージシャードはRaftリーダー変更時の遅延トランザクション通知も許容します。

- [#19304](https://github.com/emqx/emqx/pull/19304) ネットワーク分断時の耐久セッションテイクオーバー、終了、期限切れを修正しました。期限切れタイマーはリトライしセッション所有権を尊重します。切断済みセッションは正しい `awaiting_rel_cnt` を報告します。耐久ストレージはスラブ破棄後に再起動不要でディスク空間を解放します。

- [#19572](https://github.com/emqx/emqx/pull/19572) [#19621](https://github.com/emqx/emqx/pull/19621) [#19652](https://github.com/emqx/emqx/pull/19652) 耐久セッションはコミットタイムアウトや非同期チェックポイント失敗から回復します。チェックポイントタイマーはセッション間で負荷を分散します。

- [#19211](https://github.com/emqx/emqx/pull/19211) [#19259](https://github.com/emqx/emqx/pull/19259) [#19264](https://github.com/emqx/emqx/pull/19264) 最終値キューおよびカウントやサイズ制限付きキューの期限切れレコードのガベージコレクションを修正しました。コンシューマーは再起動後に配信を再開し、ストレージサブスクリプション復元中に到着したアックも受け入れます。

- [#19753](https://github.com/emqx/emqx/pull/19753) [#19943](https://github.com/emqx/emqx/pull/19943) REST API経由でオフライン耐久セッションをキックできなかった問題を修正しました。耐久ストレージトランザクションリーダー停止時の過剰ログも削減しました。

#### リスナー、ゲートウェイ、クラスタリンク

- [#19581](https://github.com/emqx/emqx/pull/19581) [#20285](https://github.com/emqx/emqx/pull/20285) 6.1.0～6.1.4を含む古いノードからのローリングアップグレード時のノード退避を復元しました。退避後にエビクションエージェントが保持するセッションをキックまたは置換してもクラッシュレポートは発生しません。

- [#19556](https://github.com/emqx/emqx/pull/19556) 一時的な障害後のetcdクラスタ検出を修正しました。ノードはバックオフ付きで再接続し再登録します。

- [#19190](https://github.com/emqx/emqx/pull/19190) [#19600](https://github.com/emqx/emqx/pull/19600) ソケットバックエンドを使用するTCPリスナーはリスニングソケットに受信・送信バッファサイズと `nodelay` を適用します。リスナーシャットダウンカウンターは早期クローズとアクセスルール拒否を区別します。IPv6専用やソケットチューニングオプション、PROXYプロトコルヘッダー処理を修正しました。TLS終端プロキシ背後のリスナーはPROXY v2ヘッダーで提供されるクライアント証明書情報を使用します。

- [#19999](https://github.com/emqx/emqx/pull/19999) [#20126](https://github.com/emqx/emqx/pull/20126) [#20093](https://github.com/emqx/emqx/pull/20093) TLSリスナーはOTP 28で `ssl_options.gc_after_handshake` 有効時にハンドシェイク後のメモリを解放します。多忙な送信者がいるTLS接続のクローズは迅速に完了します。リスナーが既に拒否した接続のクローズは誤検知のアクセプター警告をログに残しません。

- [#19632](https://github.com/emqx/emqx/pull/19632) [#19674](https://github.com/emqx/emqx/pull/19674) [#19679](https://github.com/emqx/emqx/pull/19679) [#19641](https://github.com/emqx/emqx/pull/19641) WSSリスナーは `ssl_options.handshake_timeout` を尊重します。CLIはランタイム変更後にWSおよびWSS接続制限を報告します。WebSocket経由のMQTTは部分的なMQTTパケットで終わるWebSocketメッセージでもパケット順序を保持します。

- [#20259](https://github.com/emqx/emqx/pull/20259) CoAPはクライアントIDとトークンの検証完了まで現在のUDPダウンリンクアドレスを保持します。DTLSセッションがクライアントを再開すると認可属性を保持し、初回に証明書を使用していた場合は同じ証明書を提示する必要があります。MQTT-SNのスリーピングクライアントは新しいアドレスからの復帰時にACLを保持します。

- [#20317](https://github.com/emqx/emqx/pull/20317) CoAPクライアントがクライアントIDとトークンで新しいDTLSセッションを再開すると、ゲートウェイクライアントリストと接続数に残ります。`GET /gateways/coap/clients/{clientid}` でクライアントを取得可能です。

- [#19676](https://github.com/emqx/emqx/pull/19676) [#20366](https://github.com/emqx/emqx/pull/20366) CoAP ObserveクライアントはBlock2リクエストごとに新しいトークンを使用可能です。再登録はトークンとサブスクリプションオプションを更新します。DTLSセッション再開後も通知配信が継続し、REST API経由で追加されたサブスクリプションはゲートウェイマウントポイントを尊重します。

- [#20410](https://github.com/emqx/emqx/pull/20410) UDP上のCoAP接続モードで再送検出を修正しました。ゲートウェイは送信元アドレスとメッセージIDで再送接続要求を識別します。クライアントIDとトークンが有効なリクエストは、クライアントが送信元アドレスを変更しても同じメッセージIDの再送を認識可能です。

- [#19393](https://github.com/emqx/emqx/pull/19393) 再開されたゲートウェイセッションはキューまたはストリーム有効時にQoS 1およびQoS 2メッセージをフックエラーなしで受信します。

- [#19059](https://github.com/emqx/emqx/pull/19059) [#19855](https://github.com/emqx/emqx/pull/19855) [#19741](https://github.com/emqx/emqx/pull/19741) STOMP、NATS、JT/T 808、GB/T 32960ゲートウェイのフレーム制限と断片化フレーム処理を修正しました。STOMPはハートビート後のフレームを処理し、トランザクション使用を制限し、コミット時に要求されたレシートを返します。NATSは制御ラインとペイロードに別々の制限を適用します。LwM2Mは再登録時にクライアントIDをチェックします。

- [#19582](https://github.com/emqx/emqx/pull/19582) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SNはQoS -1パブリッシュに認証とパブリッシュ認可を適用します。フックとログは正しい接続拒否理由を報告します。

- [#19742](https://github.com/emqx/emqx/pull/19742) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20284](https://github.com/emqx/emqx/pull/20284) ゲートウェイWebSocketキープアライブはプロトコルパケットをカウントします。WebSocketゲートウェイは省略されたオプションのサブプロトコルを受け入れ、要求されたサブプロトコルのみ返します。クライアントがオプションのWebSocketサブプロトコルを省略した場合、OCPPはバージョン1.6を使用します。ゲートウェイはライセンス拒否をクリーンに報告し、制限回復時に再接続を許可します。予期しないMQTTテキストフレームとOCPPバイナリフレームはデバッグレベルでログ出力されます。

- [#19139](https://github.com/emqx/emqx/pull/19139) [#19885](https://github.com/emqx/emqx/pull/19885) [#19931](https://github.com/emqx/emqx/pull/19931) [#20250](https://github.com/emqx/emqx/pull/20250) [#20339](https://github.com/emqx/emqx/pull/20339) クラスタリンクはMQTT PINGでリモートブローカーをプローブし、設定されたQoS再送間隔を尊重し、レプリケーション操作タイプを検証します。リンクはMQTTプロパティとパブリッシャーID属性を転送します。プラグインローカルヘッダーは発信クラスタに留まります。デコード前に受信クラスタは約512 MiBを超える転送ペイロードサイズを拒否します。圧縮ペイロードは宣言された非圧縮サイズも同様に制限されます。

- [#19990](https://github.com/emqx/emqx/pull/19990) [#20150](https://github.com/emqx/emqx/pull/20150) [#20205](https://github.com/emqx/emqx/pull/20205) [#20438](https://github.com/emqx/emqx/pull/20438) クラスタRPC認証改善を含む `gen_rpc` 4.0.5に更新しました。着信クラスタRPC接続はTLSハンドシェイクを独立して完了します。

#### データ統合

- [#20406](https://github.com/emqx/emqx/pull/20406) MQTTコネクターとクラスタリンクは `ssl.managed_certs` で参照される管理証明書バンドルのTLSファイルを使用します。これにより `ssl.versions` がTLS 1.2のみ設定時の接続失敗も修正されます。

- [#19117](https://github.com/emqx/emqx/pull/19117) [#19122](https://github.com/emqx/emqx/pull/19122) [#19885](https://github.com/emqx/emqx/pull/19885) MQTTアクションは接続障害時にメッセージをバッファリングします。コネクターのヘルスチェックはリモートブローカーのPINGRESPを待ち、QoS再送は設定された `retry_interval` を使用します。

- [#19222](https://github.com/emqx/emqx/pull/19222) [#19249](https://github.com/emqx/emqx/pull/19249) [#19363](https://github.com/emqx/emqx/pull/19363) [#19386](https://github.com/emqx/emqx/pull/19386) Pulsar、MongoDB、Redis、PostgreSQL、Couchbase統合はヘルスチェックに `resource_opts.health_check_timeout` を尊重します。

- [#19619](https://github.com/emqx/emqx/pull/19619) [#19261](https://github.com/emqx/emqx/pull/19261) [#20060](https://github.com/emqx/emqx/pull/20060) HTTPアクションは非同期クエリ内で回復可能なHTTP応答を即時再試行しなくなりました。アクションバッファは `resume_interval` と `request_ttl` に従って再試行を処理します。HTTPベースのコネクター、認証器、認可器はTCPキープアライブを有効にします。高負荷時、HTTPアクションとGCP Pub/Subプロデューサーは接続クローズ時の稀な `einval` ソケットエラーを回復可能とみなします。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) Datalayers Arrow Flightコネクターはタイムアウトやソケット終了後に進行中リクエストを解放します。アクションはDatalayersクライアントプロセスクラッシュ時でも削除可能です。データベース選択エラーはデータベース名を特定します。

- [#19287](https://github.com/emqx/emqx/pull/19287) [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) GreptimeDBは別のポイントが検証失敗しても有効なポイントをバッチで書き込みます。書き込みテンプレートの文字列補間と整数サフィックス処理を修正しました。型付きタグは単一プレースホルダーの後にリテラル `i` または `u` サフィックスを指定してください。既存タグ列の型が誤っている場合は新しいメジャメントに書き込み、GreptimeDBが意図した型で作成します。

- [#19690](https://github.com/emqx/emqx/pull/19690) [#18892](https://github.com/emqx/emqx/pull/18892) EMQX Tablesは既存テーブルに欠落カラムを追加し値を保存します。応答しないTablesバックエンドはノードのファイルおよびログ操作を停止させません。

- [#19364](https://github.com/emqx/emqx/pull/19364) [#19870](https://github.com/emqx/emqx/pull/19870) PostgreSQLアクションはテーブルヘルスチェック後にトランザクションを開いたままにせず、準備済みステートメント無効時の障害中にバッファされたメッセージを失わなくなりました。

- [#19650](https://github.com/emqx/emqx/pull/19650) Oracle、PostgreSQL系、Cassandra、Datalayers Arrow Flightアクションは再接続コールバックをクリーンアップします。Oracleワーカーは再接続し、削除済みアクションのSQLを再生せずに現在のSQLテンプレートを検証します。

- [#19663](https://github.com/emqx/emqx/pull/19663) [#19845](https://github.com/emqx/emqx/pull/19845) MongoDB認証、認可、データ統合は接続再利用時に `overflow_ttl` と `overflow_check_period` を尊重します。MongoDBアクション追加は冗長なヘルスチェックを増やしません。

- [#20037](https://github.com/emqx/emqx/pull/20037) Redisアクションは一時的な接続、リダイレクト、サーバーエラーを再試行します。Redis認証タイムアウトはコネクター回復中のバッファリングを許可します。

- [#19910](https://github.com/emqx/emqx/pull/19910) [#19995](https://github.com/emqx/emqx/pull/19995) RabbitMQは設定されたハートビート間隔を使用し、サーバーがサブスクリプションをキャンセルした後にソースを再サブスクライブします。

- [#19647](https://github.com/emqx/emqx/pull/19647) [#19664](https://github.com/emqx/emqx/pull/19664) [#19777](https://github.com/emqx/emqx/pull/19777) [#19670](https://github.com/emqx/emqx/pull/19670) S3 Direct Uploadは設定されたカスタムHTTPヘッダーを送信します。RocketMQアクションの削除と再作成は以前のプロデューサーオプションをクリアします。コネクターを共有するTablestoreアクションは別のアクション追加時も書き込みを継続可能です。

- [#19888](https://github.com/emqx/emqx/pull/19888) [#20003](https://github.com/emqx/emqx/pull/20003) [#20096](https://github.com/emqx/emqx/pull/20096) コネクターチャンネルは登録成功後に再試行を停止します。データ統合の再起動はソース、アクション、コネクター接続をクリーンアップします。KafkaおよびPulsarプロデューサーアクションは非同期クエリモードでフォールバックアクションを呼び出します。

- [#19803](https://github.com/emqx/emqx/pull/19803) [#19934](https://github.com/emqx/emqx/pull/19934) GCP Pub/Subプロデューサーはログとトレースからリクエストボディをマスクします。バッファワーカーは期限切れ後に到着した返信の繰り返しログを抑制します。

#### アクセス制御、設定、プラグイン

- [#20379](https://github.com/emqx/emqx/pull/20379) 管理証明書アップロードはPEM証明書、秘密鍵、鍵パスワードを検証してからバンドルを適用します。無効なアップロードはHTTP 400を返し既存ファイルを保持します。

- [#20378](https://github.com/emqx/emqx/pull/20378) [#20375](https://github.com/emqx/emqx/pull/20375) ダッシュボードのOIDCシングルサインオンは設定更新と再起動時にファイルベースのクライアントシークレットを保持します。ACMEプラグインはバージョン0.2.1で証明書クライアントを2.0.6に更新しました。

- [#20190](https://github.com/emqx/emqx/pull/20190) [#19520](https://github.com/emqx/emqx/pull/19520) ダッシュボードLDAPシングルサインオンとLDAPバインド認証器は空パスワードを不正としてLDAPサーバーにバインド要求を送らず拒否します。認証器はバインドエラーをログに残しません。LDAP SSOバックエンドの繰り返し削除はHTTP 404を返し、バックエンドは再作成可能です。

- [#20246](https://github.com/emqx/emqx/pull/20246) [#20394](https://github.com/emqx/emqx/pull/20394) HTTP認証と認可はプレースホルダー置換後のURLパスにドットセグメントが含まれる場合拒否します。検証はエンコードされたパス区切りも認識します。設定済みURLからドットセグメントを除去してください。認証は次の認証器に継続し、認可はアクションを拒否します。

- [#19660](https://github.com/emqx/emqx/pull/19660) [#19689](https://github.com/emqx/emqx/pull/19689) メッセージキュー、ログ、ダッシュボード、コネクターアドレス、メッセージ変換の部分的設定マージを修正しました。TLS暗号スイート省略時は設定済みリストを保持し、リスナー設定マージは削除済みデフォルトリスナーを保持します。

- [#19823](https://github.com/emqx/emqx/pull/19823) 設定検証はInfluxDB、GreptimeDB、Datalayersアクションの操作キー・値不足および `write_syntax` 欠落を特定します。

- [#19034](https://github.com/emqx/emqx/pull/19034) [#19339](https://github.com/emqx/emqx/pull/19339) [#19358](https://github.com/emqx/emqx/pull/19358) [#19373](https://github.com/emqx/emqx/pull/19373) プラグインインストールとロードを改善しました。EMQXが既に提供するアプリケーションをバンドルするパッケージも含みます。クラスタ同期は要求されたプラグインバージョンを維持します。ノード起動はローカルオーバーライドがあってもクラスタ全体のプラグイン状態を保持します。

- [#19391](https://github.com/emqx/emqx/pull/19391) [#19700](https://github.com/emqx/emqx/pull/19700) 拒否されたプラグインアップロードは競合するロード済みバージョンを通知します。部分的クラスタアップロード後のエラーはパッケージを受け入れたノードを列挙し、クラスタ全体削除で削除可能です。

- [#19433](https://github.com/emqx/emqx/pull/19433) [#19448](https://github.com/emqx/emqx/pull/19448) プラグインおよびprotobufバンドルアップロードAPIはHTTP 400を返し `BAD_FORM_DATA` と期待されるフォームフィールドを通知します。

- [#19702](https://github.com/emqx/emqx/pull/19702) [#20341](https://github.com/emqx/emqx/pull/20341) 明示的な `cacertfile` を持たないアウトバウンドHTTPコネクターが使用するバンドル済みMozilla CAトラストストアを更新しました。特定のトラストアンカーが必要なサービスは明示的なCAファイルを設定してください。アウトバウンドHTTP統合、etcd、Kubernetesクラスタ検出も国際化ドメイン名と証明書検証用の更新済みライブラリを使用します。

#### 管理、診断、ランタイム

- [#19435](https://github.com/emqx/emqx/pull/19435) [#19565](https://github.com/emqx/emqx/pull/19565) [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) ダッシュボードとREST APIは認証失敗時およびCORS有効時に有効なHTTP/2レスポンスを返します。不正なAuthorizationヘッダーはHTTP 401を返します。内部エラー応答とログはリクエスト値をマスクします。既存APIパスの未対応メソッドはHTTP 405と `Allow` ヘッダーを返します。

- [#20326](https://github.com/emqx/emqx/pull/20326) エビクションエージェントが保持するMQTT接続とセッションのクラッシュレポートはタイプとサイズ別にデータを要約します。プロセスクラッシュレポートは最大16件のメールボックスエントリと16件のプロセス辞書エントリを要約し、省略数を示します。

- [#19560](https://github.com/emqx/emqx/pull/19560) [#19877](https://github.com/emqx/emqx/pull/19877) [#20296](https://github.com/emqx/emqx/pull/20296) `payload_encode = hidden` のログフォーマットを修正し、トレースペイロード制限無制限時に完全なペイロードを復元しました。空のシークレットはAPI応答とログで設定済み認証情報と区別可能です。

- [#19269](https://github.com/emqx/emqx/pull/19269) [#19441](https://github.com/emqx/emqx/pull/19441) [#19897](https://github.com/emqx/emqx/pull/19897) 設定リロード、ネームスペースロード、リスナー検索、トピックルート、ライセンス情報の非ASCII名のCLI出力を修正しました。クライアント一覧と排他サブスクリプションは同時変更を許容します。

- [#19616](https://github.com/emqx/emqx/pull/19616) [#19618](https://github.com/emqx/emqx/pull/19618) [#19895](https://github.com/emqx/emqx/pull/19895) ライセンス監視はライセンス再取得時に復旧します。バックアップエクスポートは誤検知のファイル読み取り警告を回避し、生成ファイル名を監査ログに記録します。

- [#19967](https://github.com/emqx/emqx/pull/19967) [#20126](https://github.com/emqx/emqx/pull/20126) [#20232](https://github.com/emqx/emqx/pull/20232) [#20234](https://github.com/emqx/emqx/pull/20234) QUICをquicer 0.4.13、Erlang/OTPを28.4.1-13に更新しました。ランタイムはHTTPクライアントのメモリ増加問題（繰り返しのJWKSリフレッシュ含む）を修正し、外部ターム検証を改善しました。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) `emqx start` は既に起動中のノードを検出します。`emqx ertspath` は呼び出し元環境の `ERTS_DIR` を必要とせずErlangランタイムディレクトリを表示します。

## 6.1.5

*リリース日: 2026-09-30*

EMQX 6.1.5にアップグレードする前に、破壊的変更と既知の問題を必ず確認してください。

### 強化点

#### コアMQTT機能

- [#18974](https://github.com/emqx/emqx/pull/18974) `mqtt.max_connect_user_properties` を追加しました。これはCONNECTプロパティとWillプロパティで別々に受け入れるMQTT v5ユーザープロパティペアの最大数を制限します。デフォルトは100で、制限を無効にするには `infinity` に設定してください。

- [#19096](https://github.com/emqx/emqx/pull/19096) `mqtt.max_connect_packet_size` 設定を追加しました。これは `mqtt.max_packet_size` に加えてCONNECTパケットのサイズを制限します。CONNECTパケットがこの制限を超えるとEMQXはクライアント接続を切断し、リスナーシャットダウンカウンター `connect_packet_too_large` を増加させます。デフォルトは `1MB` で、`mqtt.max_packet_size` のデフォルトと同じため、設定を下げるまで挙動は変わりません。

#### データ統合

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - コネクターは `bootstrap_hosts` に括弧付きIPv6アドレス（例: `[::1]:9092`、`[fd00::5]:9092,host2:9093`）を指定可能です。
  - IPv6アドレスのみを解決するホスト名やIPv6アドレスを広告するブローカーにも接続可能です。
  - 新しい `socket_opts.ip_family` オプションでIPアドレスファミリーを選択できます。デフォルトの `auto` はIPv4を優先し次にIPv6を試します。`ipv6` はIPv6のみ、`ipv4` はIPv4のみ接続します。

  アップグレードされたKafkaクライアントライブラリは同期プロデュースのタイムアウトも修正しました。SASL再認証が保留中のリクエスト中に発生した場合に起こる可能性がありました。

- [#18515](https://github.com/emqx/emqx/pull/18515) Azure Blob Storageアクションの `blob` テンプレートフィールドはAggregated S3アクションの `key` フィールドと同じスキーマ検証を使用し、許可されたバインディングのみを使用するようにしました。

#### プラグイン

- [#18353](https://github.com/emqx/emqx/pull/18353) ルールSQL用の名前付きマッピングテーブルを提供する新プラグイン `emqx_maptabs` を追加しました。

  テーブルはJSONファイルからシードされ、ルールエンジンのホットパスから高速に参照できるようメモリ上に保持されます。新しいルールSQL関数 `maptab_lookup(Table, Key)`, `maptab_lookup(Table, Key, Field)`, `maptab_lookup(Table, Key, Field, Default)` は長い `CASE ... WHEN ... THEN` 構造を単一のテーブル参照に置き換えます。参照したフィールドは組み込みの `subbits` 関数を直接駆動し、バイナリペイロードをデコード可能です。

  テーブルは `emqx ctl maptabs` CLIで管理します。1ノードでのテーブルのロードまたは削除はクラスタ内の全ノードにレプリケートされ、更新時にダウンしていたノードは再参加時に追いつきます。

  プラグイン設定には安全制限があります：`max_tables`（デフォルト100）、`max_rows_per_table`（デフォルト10,000）、`max_table_file_bytes`（デフォルト10,000,000）。

- [#19126](https://github.com/emqx/emqx/pull/19126) 永続化成功を報告するパブリッシュフックのサポートを追加しました。プラグインが永続化を報告した場合、HTTPパブリッシュAPIはマッチするサブスクライブがなくてもメッセージID付きでHTTP 200を返します。

#### オブザーバビリティ

- [#18528](https://github.com/emqx/emqx/pull/18528) OpenTelemetry統合エクスポーターのエンドポイントはスキームと明示的なポートを含む有効なURLである必要があります。サポートされるスキームは `http` と `https` です。

#### パフォーマンス

- [#18229](https://github.com/emqx/emqx/pull/18229) データ統合送信パスのCPUオーバーヘッドを削減しました。ブローカーはアクションやソースでないリソース経由でルーティングされるメッセージごとにフォーマット済みエラーストリングを生成しなくなり、高負荷時の長スケジューラー警告を減らします。

- [#19240](https://github.com/emqx/emqx/pull/19240) MQTT PUBLISHパケット処理時の一時メモリ割り当てを削減し、パケット検証動作は変更しません。

### バグ修正

#### コアMQTT機能

- [#18181](https://github.com/emqx/emqx/pull/18181) バースト値が `0` のレートリミッターが追加のバーストを許可していた問題を修正しました。これによりMQTT配信メッセージレート制限などの制限が設定より緩くなる場合がありました。

- [#18236](https://github.com/emqx/emqx/pull/18236) ソケットバックエンドのTCPリスナーを使用するクライアントが高負荷時に予期せず切断される問題を修正しました。これは準備完了していないソケットに対する準備完了シグナルが稀に届くことが原因でした。

  ```
  [error] crasher: initial call: emqx_socket_connection:init/4, ..., error: {{case_clause,{select,{select_info,recv,#Ref<...>}}},[{emqx_socket_connection,handle_msg,2,[{file,"emqx_socket_connection.erl"},{line,827}]}, ...
  ```

- [#18357](https://github.com/emqx/emqx/pull/18357) [#18375](https://github.com/emqx/emqx/pull/18375) ノード起動完了までMQTT接続を拒否するようにし、認証、認可、プラグインフックが有効になる前にリスナーがトラフィックを処理しなくなりました。

  `GET /status` APIは起動完了までHTTP 503を返し、ロードバランサーが新規接続を他ノードにルーティング可能にしました。

  起動完了していないノードへのクラスタ参加要求は後で再試行するよう拒否メッセージを返します。

- [#18585](https://github.com/emqx/emqx/pull/18585) MQTT仕様に従い、同一クライアントIDの新接続がテイクオーバーした場合、接続を保持しないセッションを終了するようにしました。これはSession Expiry Interval 0のMQTT 5.0クライアントやClean Session 1のMQTT 3.1.1クライアントに適用されます。

この修正以前は、新しい接続が古いセッションのサブスクリプションやキューイングされたメッセージを引き継ぎ、Will Delay Interval がゼロより大きい遺言メッセージが黙って破棄されていました。現在は、新しい接続は新規セッション（CONNACK Session Present 0）を開始し、古い接続は理由コード 0x8E（セッションの引き継ぎ）付きのDISCONNECTを受け取り、遺言メッセージがあれば引き継ぎ時にパブリッシュされます。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTTおよびゲートウェイリスナーの作成時に、64バイトを超える名前やrestricted-name形式に合致しない名前は明確な`BAD_REQUEST`レスポンスで拒否されるようになりました。既存の長い名前のリスナーは編集可能なままです。

- [#18959](https://github.com/emqx/emqx/pull/18959) MQTTリスナーは、最初のパケットがCONNECTでない場合、パケット本体を読み込む前に接続を即座に切断するようになりました。

- [#19144](https://github.com/emqx/emqx/pull/19144) クライアントが切断されている間にセッションレジストリのクリーンアップ処理が停止してしまう問題を修正しました。切断されたクライアントはスキップされ、古い登録の削除処理は継続されます。

#### ルールエンジン

- [#18303](https://github.com/emqx/emqx/pull/18303) Sparkplug Bのエイリアスから名前へのマッピングは、MQTTクライアントが直接パブリッシュしたメッセージのみに限定されるようになりました。ブリッジや他の内部経路を経由したメッセージはエイリアスマッピングを共有しなくなり、あるパブリッシャーのマッピングが別のパブリッシャーのデコード済みメトリクスに適用されることを防止します。その結果、`spb_decode`はMQTTブリッジ経由で取り込まれたデータメッセージのエイリアスをメトリクス名に解決しなくなりました。

- [#18388](https://github.com/emqx/emqx/pull/18388) ネームスペースに属するルールの`republish`アクションを修正しました。`rule_engine.limit_selects_in_namespace`が有効（デフォルト）な場合、再パブリッシュされたメッセージはルールのネームスペース（`<namespace>/<topic>`）の下でパブリッシュされ、ルールの`SELECT`側に適用されているネームスペース制限と一致します。すでに`<namespace>/`で始まるレンダリング済みトピックは変更されず、そのままパブリッシュされるため、プレフィックスを自分で付加する再パブリッシュテンプレートも動作を維持します。以前はネームスペースプレフィックスなしでレンダリング済みトピックにパブリッシュされていました。`rule_engine.limit_selects_in_namespace = false`に設定すると以前の動作を維持します。

- [#18527](https://github.com/emqx/emqx/pull/18527) スキーマ検証、メッセージ変換、ルールエンジントピックインデックステーブルが利用不可の際にメッセージがパブリッシュされるとログに繰り返し`badarg`エラーが出る問題を修正しました。現在は検証・変換・ルールマッチがない場合と同様に処理され、ブローカーはパブリッシュごとのエラーではなくスロットルされた`topic_index_table_missing`メッセージをログに出します。インデックステーブルは所有プロセスの再起動にも耐え、アプリケーションシャットダウン時にはテーブルより先にフックが削除されるため、パブリッシュ時にテーブルが見つからない既知の問題を解消しています。

#### データ統合

- [#18174](https://github.com/emqx/emqx/pull/18174) MQTTコネクターは、サーバーアドレスのスキームがSSL設定と矛盾する場合（例：SSL無効なのに`mqtts://`）に明確なエラーメッセージを報告するようになりました。

  以前は、コネクターがTLSポートに対してプレーンTCP接続を試みてサーバーの応答を解釈できず、内部エラーと騒がしいログが発生していました。サーバーから非MQTTデータを受け取った接続試行（例：TLSを期待するポート）も内部エラーではなく明確な説明を出します。

- [#18242](https://github.com/emqx/emqx/pull/18242) データレイヤーコネクターでデータベースや認証情報が空欄の場合に`function_clause`で失敗する問題を修正し、明確な設定エラーを報告するようにしました。

- [#18270](https://github.com/emqx/emqx/pull/18270) GreptimeDBコネクターで、ワーカーの強制停止後に古いgRPCチャネルが残り再起動に失敗する問題を修正しました。

- [#18274](https://github.com/emqx/emqx/pull/18274) Tablestoreコネクターのヘルスチェックが毎回すべての時系列テーブルをリストアップしていた問題を修正しました。ヘルスチェックは設定された`probe_table_name`に対する`DescribeTimeseriesTable`プローブを使用し、未設定時のみすべての時系列テーブルをリストアップします。

- [#18299](https://github.com/emqx/emqx/pull/18299) SnowflakeコネクターのTLS（`ssl`）設定がアウトバウンドHTTPS接続（ストリーミングおよび集約モード両方）に適用されていなかった問題を修正しました。`verify`、`cacertfile`、クライアント証明書、`server_name_indication`などの設定は受け入れられ表示されていましたが実際の接続には反映されていませんでした。設定値は正しく反映されるようになりました。`ssl`設定をカスタマイズしていないコネクターは従来の接続動作を維持します。

- [#18302](https://github.com/emqx/emqx/pull/18302) Elasticsearchアクションの`index`および`id`値はリクエストパスを構成する際にURLエンコードされるようになりました。これにより、テンプレート値内の`#`や`/`などの文字が単一パスセグメント内のリテラルテキストとして扱われ、リクエストターゲットを変更しなくなります。JSONリクエストボディは影響を受けません。

- [#18449](https://github.com/emqx/emqx/pull/18449) PostgreSQLアクションでデータ書き込み中に`sock_closed`エラーを受けた際、回復不能として扱っていた稀な競合状態を修正しました。現在は回復可能なエラーとして扱います。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server、MySQLブリッジのテンプレート化されたINSERT SQL文の処理を修正しました（バッチインサート有効時）。

  以前は、手動入力テンプレートの構文エラーや補間の問題によりSQLが不正になることが多々ありました。

  現在は、アクション作成時にSQL文を完全に解析し、不正なSQLは拒否されます。レンダリング時には正しいエスケープが強制されます。EMQXは一貫性と予測可能な動作を提供するため、使用可能なSQL機能を制限しています。特にSQL文中のコメントは拒否されますが、定数値、文字列と文字列補間、算術、関数、条件、条件演算子の大部分はサポートされます。

  MySQLは`ON DUPLICATE KEY UPDATE`をサポートし、ClickHouseは`FORMAT Values`と`FORMAT JSONCompactEachRow`をサポートし、TDengineは`INSERT ... USING ... TAGS`とテーブル識別子補間をサポートします。

  MySQLテンプレートの一貫したレンダリングのため、MySQLブリッジはすべての接続で`ANSI_QUOTES`と`NO_BACKSLASH_ESCAPES`モードを無条件に無効化し、それに応じて文を扱います。

  ClickHouseブリッジはSQLテンプレートからバッチ値区切り文字を推測し、設定された`batch_value_separator`値を無視します。

- [#18763](https://github.com/emqx/emqx/pull/18763) TDengineアクションのエラー報告を修正しました。アクションが見つからない場合、エラーにコネクターIDではなくアクションIDが表示されるべきところが逆になっていました。

- [#18767](https://github.com/emqx/emqx/pull/18767) RocketMQコネクターが属さないネームスペースに属すると誤って報告される問題を修正しました。

  RocketMQコネクターはRocketMQインスタンスのネームスペースを保持する独自の`namespace`設定フィールドを持ちますが、コネクターAPIレスポンスでEMQXネームスペースと同じJSONキーで返されていたため、ダッシュボードがコネクターをその名前のネームスペースに属すると誤認していました。これにより「ネームスペース`<name>`の管理者のみがコネクター操作可能」と表示され、「管理ネームスペースが見つかりません」となっていました。

  コネクターAPIレスポンスの`namespace`フィールドは常にEMQXネームスペースを保持するようになりました。

- [#18775](https://github.com/emqx/emqx/pull/18775) RocketMQコネクターの`namespace`設定フィールドを`rocketmq_namespace`に改名しました。

  旧名は引き続き受け入れられるため、既存の設定、API呼び出し、インポート済みバックアップは変更なしで動作します。名前の衝突によりダッシュボードがRocketMQインスタンスの名前空間として誤認する問題を防止するための改名です。

  APIレスポンスとダッシュボードでは`rocketmq_namespace`として表示されます。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合のSQLテンプレートレンダリングを修正しました。DorisのバッチインサートはDoris互換の構文とテキスト・バイナリ値のエスケープを使用します。MySQLテンプレートはエスケープされたドル記号を正しく処理します。

- [#18941](https://github.com/emqx/emqx/pull/18941) 重負荷時にGreptimeDBコネクターが接続・切断を繰り返す問題を修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDBが応答しない場合のみ失敗します。

- [#18945](https://github.com/emqx/emqx/pull/18945) RocketMQアクションがブローカーに存在しないトピックを扱う際の問題を修正しました。

  名前サーバーにルートがなく、ブローカーがトピックを自動作成しない場合（例：Alibaba Cloudのコンソールで名前空間ごとにトピックを作成する場合）、すべてのメッセージが`case_clause`エラーで破棄され、メッセージ全体が毎回ログに書き込まれていました。現在は以下のように動作します：

  - プレースホルダーを含まないトピックのアクションは毎回のヘルスチェックで存在確認され、存在しない場合はトピック名とネームスペースを含むメッセージとともに`disconnected`を報告し、メッセージはバッファに保持され再試行されます。トピック作成後の最初のヘルスチェックで復旧します。
  - テンプレート化されたトピックが存在しないメッセージは読みやすい`topic_not_found`エラーで破棄され、ログにペイロードは含まれません。
  - ネームスペースが設定されている場合、自動作成のデフォルトトピック`TBW102`は`<namespace>%TBW102`として要求されていましたが、この名前は存在しないため名前空間内でトピックが自動作成できませんでした。デフォルトトピックはJavaクライアントと同様に素の名前で要求されるようになりました。

  また、プロデューサーが稼働していない間に2分ごとに発生・解除されていたコネクターアラームも修正しました。名前サーバーは120秒後にアイドル接続を切断し、クライアントは`connecting`を報告せず即座に再接続します。

- [#18987](https://github.com/emqx/emqx/pull/18987) 一部のコネクター、アクション、ソースで`resource_opts.health_check_timeout`をヘルスチェックのタイムアウトに使用していなかった問題を修正しました。

  対象は以下の統合です：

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

- [#19108](https://github.com/emqx/emqx/pull/19108) 高負荷時にGCP Pub/SubプロデューサーおよびHTTPアクションがリモートサーバーの接続切断でまれに`{error,closed}`を回復不能エラーとして報告する問題を修正しました。これらのエラーは回復可能として扱われます。

- [#19313](https://github.com/emqx/emqx/pull/19313) HTTPベースのコネクター（HTTPサーバー、GCP Pub/Subプロデューサー、Couchbase、Snowflake）で応答なし接続の検出を改善しました。

  以前は、応答待ちのリクエストがある接続は、リクエストのタイムアウト（`resource_opts.request_ttl`）＋`max_inactive`経過後に再接続されていました。大きな`request_ttl`は再接続を遅延させ、`request_ttl = infinity`は再接続を妨げていました。

  現在は、リクエスト待ちで接続を通じてリクエストが60秒以上送信されていない場合、または`max_inactive`がそれより長ければ`max_inactive`経過時に再接続します。デフォルト設定（`request_ttl`45秒、`max_inactive`10秒）は影響を受けません。

  この変更は約50秒以上の`request_ttl`設定のコネクターに影響します。60秒を超える応答時間が予想される場合は、`max_inactive`を最長応答時間以上に設定してください。

#### メッセージキューとストリーム

- [#19008](https://github.com/emqx/emqx/pull/19008) シャードメタデータ読み込み失敗時にメッセージキューのガベージコレクションが耐久ストレージ世代を継続的に作成し、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

- [#19010](https://github.com/emqx/emqx/pull/19010) シャードメタデータ読み込み失敗時にストリームのガベージコレクションが耐久ストレージ世代を継続的に作成し、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

#### クラスターリンク

- [#18537](https://github.com/emqx/emqx/pull/18537) クラスターリンクで一時的なメッセージ転送接続エラーを回復可能として分類するように修正しました。ネットワークの一時的な障害で影響を受けたメッセージは失敗としてカウントされず、バッファリングされて再試行されます。

- [#19136](https://github.com/emqx/emqx/pull/19136) クラスターリンクでピアクラスターへの接続が失われた際に飛行中メッセージが破棄される問題を修正しました。接続が失われた、または確立されなかったことを示す接続失敗（接続タイムアウト、DNS解決失敗、トランスポートエラーなど）は回復可能として扱われ、影響を受けたメッセージはリクエスト期限まで再試行されます。破棄や失敗としては扱われません。

#### クラスタリング

- [#18277](https://github.com/emqx/emqx/pull/18277) `cluster.hocon`への設定変更永続化の信頼性を向上しました。更新はファイルを原子置換する前にディスクに書き込み・同期され、バックアップ用の前ファイル読み込み失敗が新設定保存を妨げなくなりました。

- [#18347](https://github.com/emqx/emqx/pull/18347) Mnesia RocksDBバックエンドの問題を修正しました。コアノードがダウン中にキー削除が行われるとテーブル不整合が発生していました。

  EMQXではこの問題によりダッシュボードのログインロック解放遅延やスキーマレジストリのディスクスペース浪費が発生していました。

- [#18826](https://github.com/emqx/emqx/pull/18826) バックアップインポート開始前にクラスター内のすべてのノードが同じバージョンを実行していることを確認するようになりました。

  ローリングアップグレード中のインポートは、まだアップグレードされていないノードが異なる解釈をする呼び出しでバックアップを適用してしまう可能性がありました。インポートは開始前に停止し、未アップグレードのノードを名前で通知してクラスター状態を維持します。

- [#18836](https://github.com/emqx/emqx/pull/18836) クラスター設定同期のデバッグログに成功した設定変更の結果を含めるのをやめました。

  結果にはHTTP認証ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、ログの秘匿処理でカバーされない秘密情報が含まれていました。

- [#19160](https://github.com/emqx/emqx/pull/19160) コアノードのクラスター参加・離脱時に発生する可能性のあった`mria`アプリケーションのクラッシュを修正しました。

  ```text
  Reason: {badarg,[{ets,select,[gproc,[{{{{n,l,{mria_rlog_replica,route_shard_m,'$1'}},n},'$2','_'},[],[{{'$1','$2'}}]}]],[{error_info,#{cause => id...
  ```

  修正では、クラスターのメンバーシップ変更時に再起動されるアプリケーションリストから`mria`の依存である`gproc`を除外しています。

#### MQTT over QUIC

- [#18293](https://github.com/emqx/emqx/pull/18293) QUICスタックをquicer-0.4.8（msquic 2.5.7）にアップグレードしました。これにはCVE-2026-32179のセキュリティアップデートが含まれます。

#### アクセス制御

- [#18225](https://github.com/emqx/emqx/pull/18225) APIキーのブートストラップファイルに含まれるスコープがロード時に破棄される場合の警告を改善しました。破棄理由ごとに破棄されたスコープ名をグループ化して報告します：不明なスコープ名、パブリッシャーロールで許可されないスコープ、他のスコープと組み合わせ不可の特権スコープ。以前はすべて不明なスコープ名として報告されていました。

- [#18391](https://github.com/emqx/emqx/pull/18391) 認証キャッシュキーの衝突を修正しました。異なる認証情報が同じバイト列に連結される場合、キャッシュエントリを共有し、一方のクライアントが他方のキャッシュ済み認証結果をTTL内に受け取る可能性がありました。

- [#18458](https://github.com/emqx/emqx/pull/18458) `oidcc`を`3.2.3`にアップグレードし、ダッシュボードSSO（OIDC）ログインタイムアウト（`INTERNAL_ERROR: exit,{timeout,{gen_server,call,[...]}}`）を修正しました。これはプロバイダー設定ワーカーがキャッシュ設定のリフレッシュ中に発生していました。

- [#18576](https://github.com/emqx/emqx/pull/18576) OIDC SSO設定API（`GET /api/v5/sso/oidc`）は、クライアントJWKSが設定されていない場合に`client_jwks`をCLI出力と一致する`none`で返すようになりました。以前は設定なしでも`******`でマスクされていました。設定済みのクライアントJWKSは引き続きマスクされます。

- [#18724](https://github.com/emqx/emqx/pull/18724) ダッシュボードSSO OIDCは、発行者のURLスキームとTLSオプションが矛盾する設定（TLS無効で`https`、TLS有効で`http`）を設定時に拒否し、実行時に不明瞭なTLSエラーで繰り返し失敗したりTLSオプションを無視したりする問題を修正しました。

- [#18737](https://github.com/emqx/emqx/pull/18737) 認証・認可リクエストテンプレートで`${peerport}`が空文字列になる問題を修正しました。

  また、`${peername}`をクライアント情報として追加しました。例：`192.168.0.1:51544`のようにクライアントのアドレスとポートをレンダリングします。

- [#18904](https://github.com/emqx/emqx/pull/18904) 有効なダッシュボードSSOバックエンドの作成・更新時に、リソースが開始タイムアウトまで`connecting`状態のままになると内部エラーで失敗する問題を修正しました。

  バックエンドはリソースIDで追跡され、開始タイムアウト後にクリーンアップされます。

- [#18964](https://github.com/emqx/emqx/pull/18964) SCRAM HTTP認証バックエンドがダッシュボードから送信されるOAuth2設定を拒否する問題を修正しました。OAuth2有効な`SCRAM`＋`HTTP Server`認証器の作成が成功し、アクセストークンはユーザー照会リクエストの`Bearer`認可ヘッダーとして送信されます。

#### マルチテナンシー

- [#18222](https://github.com/emqx/emqx/pull/18222) ネームスペース管理者APIキーは、ネームスペースダッシュボードユーザーと同じデフォルトスコープリストを取得するようになりました。特に、`publish`スコープはデフォルトに含まれなくなりました。`publish`はグローバルのみのAPIであり、ネームスペースAPIキーでは使用できないため誤解を招いていました。`publish`を含む明示的なスコープリストで新規作成または既存APIキーのスコープ変更を行うと検証エラーになります。既存のAPIキーは影響を受けず、以前のスコープリストはそのまま機能し続けます。

- [#18227](https://github.com/emqx/emqx/pull/18227) 削除された管理ネームスペースのクライアントが非同期キック中に一時的にネームスペースレート制限なしでパブリッシュできる問題を修正しました。

- [#18339](https://github.com/emqx/emqx/pull/18339) データバックアップインポートの分離問題を修正しました。アップロードされたアーカイブが他のネームスペースのバックアップファイルを削除・書き込みできていました。インポートは呼び出し元のネームスペースディレクトリ内で展開・クリーンアップされます。シンボリックリンクやハードリンクを含むバックアップアーカイブは拒否されます。

- [#18372](https://github.com/emqx/emqx/pull/18372) ネームスペースのバックアップファイル操作は常にそのネームスペースのバックアップディレクトリ内に限定されます。`.`、`..`、パス区切り文字を含む名前など、ディレクトリ名として使えないネームスペースはバックアップ操作不可です。

- [#18378](https://github.com/emqx/emqx/pull/18378) ネームスペースの管理証明書バンドル操作は常にそのネームスペースのディレクトリ内に限定されます。`.`、`..`、空文字などディレクトリ名として使えないネームスペースは証明書操作不可です。

- [#18392](https://github.com/emqx/emqx/pull/18392) 同名で異なるネームスペースにある集約アクション（S3、S3Tables、Azure Blob Storage、Snowflake Aggregated）が一時ファイル用の作業ディレクトリを共有していた問題を修正しました。

- [#18423](https://github.com/emqx/emqx/pull/18423) ネームスペース管理者によるデータバックアップインポートは、そのネームスペースの設定のみを適用します。認証、認可、ExHook、リスナーなどのクラスター全体設定はスキップされ、警告が出てグローバル設定に書き込まれません。

- [#18466](https://github.com/emqx/emqx/pull/18466) 特殊文字を含むネームスペースのバックアップファイル一覧表示を修正しました。

  以前は`*`、`?`、`{`、`}`、`[`、`]`などを含むネームスペース名でバックアップファイルが存在しても一覧が空でした。現在はネームスペース名をリテラルなディレクトリ名として扱います。

- [#18539](https://github.com/emqx/emqx/pull/18539) マルチテナンシークライアントリストが、セッション再接続時に以前のネームスペースに永続セッションを関連付け続ける問題を修正しました。

  以前は、`clean_start=false`で既存セッションを再開した際に、`GET /api/v5/mt/ns/{ns}/client_list`がクライアントを古いネームスペースにリストし、新しいネームスペースのリストに含まれませんでした。クライアントリストとネームスペースごとのクライアント数は常にクライアントが接続したネームスペースを反映します。これにより、耐久セッション再開後にクライアントがリストから消える問題も修正されます。

- [#18630](https://github.com/emqx/emqx/pull/18630) ネームスペース管理者APIキーは、ネームスペースロールで許可されていないスコープ（例：`gateways`や`audit`）を持つように作成・更新・ブートストラップできなくなりました。これは既存のダッシュボードユーザールールと一致します。

  既にそのようなスコープを持つAPIキーはローテートしてください。ローテートまでは動作し続けます。

- [#18774](https://github.com/emqx/emqx/pull/18774) クライアントがリソースクリーンアップ中の削除済みマルチテナンシーネームスペースに接続できる問題を修正しました。

- [#18883](https://github.com/emqx/emqx/pull/18883) 監査ログの閲覧をグローバルユーザーに制限しました。監査ログはすべてのネームスペースの操作を記録するため、`GET /api/v5/audit`はグローバル管理者とグローバル閲覧者のみが閲覧可能です。ネームスペースに属するダッシュボードユーザーやAPIキーは閲覧できません。

- [#19099](https://github.com/emqx/emqx/pull/19099) ルールエンジンの一部SQL関数を改善し、各ルールが同じネームスペースのルールによって書き込まれたデータにのみアクセスできるようにしました。グローバルネームスペースのルールは引き続きグローバルデータ空間を共有します。

- [#19125](https://github.com/emqx/emqx/pull/19125) ネームスペースダッシュボードユーザーとAPIキーのデフォルトスコープの不整合を修正しました。

  - 明示的なスコープリストなしのネームスペース管理者はグローバル管理者のスコープを取得していました。これは`"scopes": "unset"`で作成・更新された場合や、更新時にデフォルトスコープリストが変更されなかった場合に発生しました。現在はネームスペース管理者のデフォルトを取得します。
  - スコープなしで作成されたネームスペース閲覧者は、ネームスペース管理者より多くのスコープ（`gateways`、`publish`、`audit`）を持っていました。ネームスペース閲覧者と閲覧者ロールのAPIキーは、ログイン専用スコープを除きネームスペース管理者と同じ管理スコープをデフォルトで持ちます。閲覧者に`gateways`、`publish`、`audit`、`mfa_management`は付与できなくなりました。
  - 起動時にEMQXは既存のネームスペース閲覧者の保存済みスコープリストから`gateways`、`publish`、`audit`、`mfa_management`を削除します。これにより閲覧者はゲートウェイエンドポイントの読み取り権限を失います。`publish`と`audit`エンドポイントは既にネームスペースユーザーに拒否されていました。既存APIキーの保存済みスコープリストは変更されません。

- [#19163](https://github.com/emqx/emqx/pull/19163) `emqx ctl conf load --namespace <ns> --merge`が、読み込んだ設定をネームスペースの保存済み設定にマージするよう修正しました。以前はグローバル設定にマージされていたため、ネームスペースマージでグローバル値がコピーされていました。

#### セキュリティ強化

- [#16389](https://github.com/emqx/emqx/pull/16389) OAuth2の`client_secret`が認証、認可、ゲートウェイ、HTTPコネクターの設定読み取りAPIでプレーンテキストで返される問題を修正しました。APIレスポンスではマスクされ、マスクされた値を再送信しても保存済みの秘密は変更されません。

- [#18177](https://github.com/emqx/emqx/pull/18177) `frame_parse_error`ログで`allow_log_packet_data_from`で許可されていないクライアントのパケットデータが`received_prefix`に露出する問題を修正しました。

- [#18314](https://github.com/emqx/emqx/pull/18314) HTTP APIは、GCP Pub/Subプロデューサー、GCP Pub/Subコンシューマー、BigQueryコネクターのJSONサービスアカウント認証を使う設定読み取り時にサービスアカウントJSON値を秘匿するようになりました。

- [#18330](https://github.com/emqx/emqx/pull/18330) 読み取り専用RESTエンドポイントは秘密情報をプレーンテキストで返さなくなりました：

  - `GET /listeners`および`GET /listeners/{id}`はリスナーの`ssl_options.password`を`******`で表示します。
  - `GET /exhooks`および`GET /exhooks/{name}`はgRPCクライアントの`ssl.password`を`******`で表示します。
  - `POST /license`の監査ログはリクエストボディを`******`で記録し、`GET /audit`にライセンスキーが表示されません。

  リスナーやexhookサーバーの更新時に`******`プレースホルダーを含むボディを送信しても保存済み秘密は変更されません。

- [#18344](https://github.com/emqx/emqx/pull/18344) HOCONを0.46.3にアップグレードしました。このリリースでは配列型設定フィールド内の機微な値を`******`で表示し、設定検証エラーログに機微な値を出力しなくなりました。

- [#18580](https://github.com/emqx/emqx/pull/18580) `bin/node_dump`スクリプトで生成される`conf.hocon`ファイルの機微な設定値を秘匿しました。

  設定スキーマで機微とマークされた値（例：`dashboard.default_password`、`license.key`）は`******`で書き込まれます。修正前は固定のキー名リストのみが秘匿されており、これらはプレーンテキストでした。

- [#18708](https://github.com/emqx/emqx/pull/18708) デバッグモード有効時にErlangクッキーとライセンスキーがシェルトレース出力に表示されるのを防止しました。

  `bin/emqx`コマンドを`DEBUG=1`または`DEBUG=2`で実行しても、Erlangクッキーやライセンスキーは表示されません。

- [#18853](https://github.com/emqx/emqx/pull/18853) 監査ログ有効時にSSO MFAセットアップ・検証の認証情報が秘匿されずに保存される問題を修正しました。

  SSO MFAリクエストボディは`username`と`backend`のみ監査記録に残し、一時トークン、TOTPコード、不明な認証情報フィールドは監査ファイルや監査データベースに書き込む前に秘匿されます。

- [#18859](https://github.com/emqx/emqx/pull/18859) 設定更新時に機微なHTTPヘッダー名の大文字小文字のみの変更で保存済み値が削除される問題を修正しました。

- [#19036](https://github.com/emqx/emqx/pull/19036) ゲートウェイログで認証情報が漏洩する問題を修正しました。起動中にゲートウェイ接続が終了した場合（例：DTLSハンドシェイク失敗後）、スーパーバイザーのオフェンダーレポートに`clientinfo_override.password`やゲートウェイ認証設定が含まれていました。これらはログに出力されなくなりました。

- [#19037](https://github.com/emqx/emqx/pull/19037) ゲートウェイのデバッグログに生のデータグラムが含まれなくなりました。`received_data`、`received_udp_proxy_data`、`send_data`イベントはパケットサイズのみをログに記録します。パケットには認証情報が含まれる可能性があるためです。解析済みパケットはプロトコルレベルで秘匿しつつログに残します。

  CoAPゲートウェイは`POST /mqtt/connection`で発行されるセッショントークンと短縮クエリアイリアス（`t`、`p`）の認証情報を、解析済みパケットログと拒否リクエストログの両方で秘匿します。

- [#19098](https://github.com/emqx/emqx/pull/19098) `GET /api/v5/schema_registry`、`GET /api/v5/schema_registry/:name`、`GET /api/v5/opentelemetry`の設定レスポンスを強化し、認証情報を含む値をマスクしました。対応する作成・更新エンドポイントはマスク値を受け入れ、保存済み値を上書きしません。

- [#19115](https://github.com/emqx/emqx/pull/19115) プラグイン設定読み取りエンドポイント（`GET /api/v5/plugins/:name/config`および`GET /api/v5/plugins/:name/config/download`）をグローバル管理者に制限しました。

- [#19142](https://github.com/emqx/emqx/pull/19142) ゲートウェイのルックアップCLIコマンドが認証情報や`clientinfo_override.password`を露出する問題を修正しました。機微なゲートウェイ設定値はコマンド出力から秘匿されます。

- [#19175](https://github.com/emqx/emqx/pull/19175) 安全でないRPC認証フォールバックを削除しました。

  クラスターのノードはバックプレーン（RPC）接続を常にチャレンジレスポンスハンドシェイクで認証します。ハンドシェイク失敗時にErlangクッキーを送信する旧フォールバックは削除されました。

  `rpc.insecure_fallback`設定キーは無効化されました。これはEMQX 5.3.0未満の古いリリースとのクラスタリング用でした。設定ファイルにキーがあっても読み込みはされますが値は無視されます。

- [#19195](https://github.com/emqx/emqx/pull/19195) プラグインパッケージ名の検証を強化しました。

#### ゲートウェイ

- [#18504](https://github.com/emqx/emqx/pull/18504) STOMPフレームのエスケープされたヘッダー文字とCRLF行末の解析を修正しました。

  STOMPゲートウェイはSTOMP 1.2に準拠し、ヘッダー名と値のエスケープシーケンス`\c`、`\r`、`\n`、`\\`をデコードします。CONNECTおよびCONNECTEDフレームはSTOMP 1.0との互換性のためエスケープ対象外で、パスワードにコロンやバックスラッシュが含まれていても変更されません。その他のフレームでは未定義のエスケープシーケンスはフレームエラーとして拒否されます。

  また、フレームとハートビートでCRLF（`\r\n`）の行末を受け入れるようになりました。修正前はCRLF行末のクライアントは接続できませんでした。

- [#18776](https://github.com/emqx/emqx/pull/18776) MQTT-SNはスリープクライアントがスリープ時間を超過した際に設定されたWillメッセージをパブリッシュし、クライアントが正常切断した場合はWillメッセージをパブリッシュしなくなりました。

- [#18842](https://github.com/emqx/emqx/pull/18842) ゲートウェイ接続は認証バックエンドから返される`clientid_override`値を無視します。ゲートウェイプロトコルはこれをサポートしないためです。該当時は警告がログに出ます。

  ゲートウェイ接続のマウントポイントテンプレートは、認証結果がマージされた後の共有ゲートウェイ認証フローで評価されます。

- [#18855](https://github.com/emqx/emqx/pull/18855) 検証済みクライアント証明書で認証されたDTLSクライアントのMQTT-SNセッションウェイクアップ認可を修正しました。証明書に紐づくセッションは同一のピア証明書を提示した場合のみ新しい関連付けから再開可能です。証明書なし、異なる証明書、再発行証明書の場合は拒否されます。

  プレーンテキストUDPおよび証明書なしDTLSクライアントは従来のClientIdのみのPINGREQウェイクアップ動作を維持します。

- [#19027](https://github.com/emqx/emqx/pull/19027) GB/T 32960ゲートウェイで、ログイン時のVINと異なるヘッダーVINのフレームを拒否し、既存接続での車両ログインを拒否するように修正しました。以前は1台の車両として認証された接続が別の車両のテレメトリをパブリッシュしたり、VINを切り替えて以前の車両のセッション状態を保持したまま再ログインできていました。

#### プラグイン

- [#18304](https://github.com/emqx/emqx/pull/18304) UNS Governanceプラグインは管理対象トピックへのすべてのパブリッシュでメッセージペイロードを検証するようになりました。以前は認可キャッシュがウォーム状態の間、同じトピックへの繰り返しパブリッシュで検証がスキップされることがありました。

- [#18333](https://github.com/emqx/emqx/pull/18333) `emqx_plugins`をアプリケーション依存リストに宣言するプラグインのノード再起動後の起動失敗を修正しました。

  プラグインはプラグインサブシステムの起動中に起動します。`emqx_plugins`を依存に宣言するとプラグイン自身の起動がサブシステムの起動待ちとなり、タイムアウトしてプラグインは有効だが起動していない状態になります。EMQXはこの依存宣言を無視し、プラグイン作者に削除を促す警告をログに出します。

  タイムアウトでプラグイン起動に失敗した場合、エラーログに当時起動していなかった依存アプリケーションが一覧表示されます。

- [#18337](https://github.com/emqx/emqx/pull/18337) すべてのEMQXアプリケーションが起動した後にプラグインを起動するようになりました。プラグインは`applications`リストに任意のEMQXアプリケーションを宣言可能です。以前は起動シーケンス後半に起動するアプリケーション（例：`emqx_management`）を宣言したプラグインがノード再起動後に起動失敗していました。

- [#18468](https://github.com/emqx/emqx/pull/18468) ホットアップグレード（relup）プラグインは、ファイルを変更する前にターゲットバージョン文字列の検証とアップグレードパスの互換性チェックを行うようになりました。互換性のない、または不正なアップグレードパッケージはインストール済みリリースを削除・上書きせずに拒否されます。

- [#18540](https://github.com/emqx/emqx/pull/18540) `emqx_relup`プラグインパッケージにデフォルト設定ファイル（`priv/config.hocon`）を同梱しました。プラグインインストール時の`failed_to_copy_plugin_default_hocon_config`警告が繰り返されなくなりました。

- [#18891](https://github.com/emqx/emqx/pull/18891) EMQX 6.xでSync Requestプラグインのインストール・起動が`missing_i18n_ref`エラーで失敗する問題を修正しました。プラグインは正常に起動し、APIエンドポイントが利用可能になります。

- [#18957](https://github.com/emqx/emqx/pull/18957) ダッシュボードからのプラグインパッケージアップロードで、パッケージtarballがインストールディレクトリに存在するが展開されていない場合に`ALREADY_INSTALLED`で拒否されるバグを修正しました。アップロードはまずインストール許可リストを通過し、許可されない場合は`403 FORBIDDEN`と`emqx ctl plugins allow`指示を返します。

  中断・失敗したインストールの残骸（読み取り可能な`release.json`がないディレクトリ、展開されていない宣言済みアプリケーションのマニフェスト）はインストールと誤認されず削除され、アップロードされたパッケージはクリーンなディレクトリに展開されます。アプリケーションがまだロードされているインストールは削除されず、`plugin_is_in_use`でアップロードが拒否され、プラグインを先に停止する必要があります。

  拒否または失敗したアップロードは置き換え対象のパッケージファイルを削除しません。これにより拒否されたアップロード後もローカルのインストール済みパッケージが残り、修復に使えます。置き換え対象のパッケージファイルが読み取れない場合はアップロードが拒否され、プラグインが完全にインストール済みのノードはファイルを保持します。

#### オブザーバビリティ

- [#18183](https://github.com/emqx/emqx/pull/18183) マルチテナンシー機能が有効でない場合にPrometheusメトリクス収集が繰り返し失敗（スクレイプごとにエラーをログ）する問題を修正しました。ネームスペースセッション、認証、認可メトリクスは対応機能が無効時は単純に省略されます。

- [#18292](https://github.com/emqx/emqx/pull/18292) 存在しないネームスペースの`/prometheus/namespaced_stats`エンドポイントがゼロ値のメトリクスを返す問題を修正しました。要求されたネームスペースが不明な場合、そのメトリクスは出力から省略され、すべてのネームスペースのメトリクス収集と一貫します。

- [#18521](https://github.com/emqx/emqx/pull/18521) 接続が強制シャットダウン制限（`force_shutdown.max_mailbox_size`または`force_shutdown.max_heap_size`）を超えた際に発行される接続シャットダウンレポートでクライアントを識別するようにしました。

  シャットダウン理由に`label`フィールドが追加されました。確立済み接続の場合はクライアントIDを保持し、CONNECT完了前にシャットダウンされた接続はリスナー名とピアアドレスを保持します。以前は制限値と測定値のみで、どのクライアントがシャットダウンされたか判別できませんでした。

- [#18677](https://github.com/emqx/emqx/pull/18677) データバックアップリクエストの監査記録に対象ネームスペースを追加しました。以前は異なるネームスペースのエクスポート、インポート、アップロード、削除が同一の監査記録に見え、どのネームスペースのバックアップか判別できませんでした。監査ログはリクエストのクエリパラメーターも記録します。

- [#18684](https://github.com/emqx/emqx/pull/18684) OpenTelemetryトレース有効時にMQTT 5クライアントのCONNECTパケットのWill PropertiesフィールドにUser Propertyが含まれると接続時にクラッシュする問題を修正しました。

- [#18686](https://github.com/emqx/emqx/pull/18686) 認可、認証、コネクター、ブリッジ、ルールエンジン、トレースリクエストの監査記録に対象ネームスペースを追加しました。以前はネームスペース間で同一に見え、どのネームスペースのリソースか判別できませんでした。監査ログはリクエストのクエリパラメーターも記録します。

- [#18697](https://github.com/emqx/emqx/pull/18697) SSO認証ユーザーによる監査ログクエリでエラーが返される問題を修正しました。

- [#18879](https://github.com/emqx/emqx/pull/18879) ロールベースアクセス制御で拒否されたリクエストの監査記録に認証済みダッシュボードユーザーまたはAPIキーとリクエストのパスパラメーターを含めるようにしました。

  変更前は認証は通るがロールベースアクセス制御で拒否されたリクエストは`source`が空で`http_request.bindings`がなく、`GET /api/v5/audit`で誰が何を対象にしたか表示できませんでした。未認証リクエストの記録は変更ありません。

- [#19148](https://github.com/emqx/emqx/pull/19148) `license_expiry`アラームに、有効期限が近いか既に期限切れかを示すメッセージと有効期限日を含めるようにしました。以前はアラーム名のみで、30日前警告時でも期限切れと誤解されていました。アラーム詳細に`days_left`フィールドが追加され、アラームがアクティブな間は詳細とメッセージが更新され続けます。

#### REST API

- [#18287](https://github.com/emqx/emqx/pull/18287) クラスターノードがリクエスト処理中に到達不能または障害発生した際のREST APIの耐障害性を改善しました。以前はRPCが完了しないと不透明な500エラーを返したり、一部処理失敗を成功として返すことがありました。現在は詳細なエラー応答を返し、クラスター全体の読み取りは到達可能ノードの結果にグレースフルに劣化します。

  影響を受ける領域は、プラグインの一覧・詳細、クライアント一覧（v2）、トレースログのストリーミング・ダウンロード、特定ノードからのHOCON設定読み取り、特定ノードの遅延メッセージ削除、トピックメトリクスリセット、データバックアップインポート、ノード単位のアクション・ソース操作、ルール一覧、ファイル転送ダウンロード、メッセージキュー削除などです。保持メッセージの再インデックスやセッションの引き継ぎも到達不能ノードを許容するようになりました。

- [#18383](https://github.com/emqx/emqx/pull/18383) `PUT /configs` を通じて無効なUnicodeエスケープシーケンスを含む設定を送信した際に内部エラーが返される問題を修正しました。現在は、無効なエスケープを特定する検証エラーが返されます。

- [#18509](https://github.com/emqx/emqx/pull/18509) `GET /clients/{clientid}/mqueue_messages` および `GET /clients/{clientid}/inflight_messages` のメッセージページングを修正しました。

  これらのAPIは、`max_payload_bytes` パラメータ（デフォルト1MB）で1ページあたりのペイロードサイズを制限しています。この制限によりページが途中で切られた場合、返される `meta.position` が省略されたメッセージの先を指していたため、次ページのリクエストでそれらがスキップされていました。これにより、例えば `mqueue_len` のカウントがAPIが返すメッセージ数より多いように見えることがありました。現在は `meta.position` が最後に返されたメッセージを指し、次ページは省略された最初のメッセージから続きます。

- [#18544](https://github.com/emqx/emqx/pull/18544) `GET /clients_v2` がメモリーセッションを使用する全クライアントを返した後もカーソルを返し、続けて空のページを返していた問題を修正しました。結果がなくなった場合はカーソルを返さなくなりました。

- [#18558](https://github.com/emqx/emqx/pull/18558) `GET /clients_v2` が `fields` クエリパラメータを無視していた問題を修正しました。

- [#18600](https://github.com/emqx/emqx/pull/18600) Durableセッションが有効な場合のクライアント一覧APIのフィルタリングを修正しました。

  `GET /api/v5/clients` は切断されたdurableセッションをすべて結果に追加しており、`conn_state`、`username`、`clientid` などのクエリ文字列フィルタを無視していました。例えば `conn_state=connected` でも切断されたdurableセッションが返されていました。現在は切断されたdurableセッションにもフィルタが適用されます。

  フィルタが適用されて切断されたdurableセッションが存在する場合、誤った数値を報告する代わりにレスポンスから `meta.count` フィールドを省略します。`conn_state=connected` のようなフィルタでは正確な `meta.count` を維持します。

- [#18619](https://github.com/emqx/emqx/pull/18619) `GET /nodes/{node}` が対象ノードがAPIの生存確認と情報取得RPCの間に到達不能になった場合（例：ノードが同時にクラスターを離脱した場合）に400 Bad Requestではなく500 Internal Server Errorを返していた問題を修正しました。

- [#18681](https://github.com/emqx/emqx/pull/18681) REST APIの認証エラーメッセージを、対象エンドポイントが受け入れる内容に合わせて修正しました。例えば `POST /api/v5/logout` のようにAPIキーを拒否するエンドポイントで、拒否されたBearerトークンや認証ヘッダーがない場合にAPIキーを使うよう示唆しなくなりました。また、メッセージに `api_key.bootstrap_file` 設定キー名を含めなくなりました。

- [#18817](https://github.com/emqx/emqx/pull/18817) `PUT /api/v5/telemetry/status` でリクエストボディに `enable` フィールドがない場合にErlangスタックトレース付きで `500 INTERNAL_ERROR` を返していた問題を修正しました。

  現在は `400 BAD_REQUEST` と検証エラーメッセージを返します。APIドキュメントでは `enable` を必須としてマークし、デフォルト値は表示しません。これはエンドポイントがこれまでデフォルトを適用していなかったためです。

- [#18860](https://github.com/emqx/emqx/pull/18860) クライアントメッセージのページングで最終ページに継続位置を返していた問題を修正しました。

  `GET /clients/{clientid}/mqueue_messages` および `GET /clients/{clientid}/inflight_messages` は、メッセージがもうない場合に `meta.position` を `end_of_data` として返します。APIクライアントは追加の空ページをリクエストせずに停止できます。

- [#18963](https://github.com/emqx/emqx/pull/18963) `POST /api/v5/api_key` でオプションの `desc` または `enable` フィールドがリクエストボディにない場合にHTTP 500を返していた問題を修正しました。現在は空のメモと有効状態でキーが作成されます。APIキーのスキーマに含まれないフィールド（例：`description`）は引き続き検証で無視されます。

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name` の堅牢性を向上させ、リクエストボディにあるフィールドのみを更新するようにしました。以前は部分更新時に言及されていないフィールドも書き換えられることがあり、管理者が注意しないとAPIキーの権限を意図せず変更する恐れがありました。このエンドポイントの呼び出しには管理者権限が必要です。

- [#19116](https://github.com/emqx/emqx/pull/19116) REST APIリクエストに非テキストバイト（例えばPEMファイルが期待される箇所にDER証明書がある場合）が含まれる際のエラーを改善しました。レスポンスは理由と値のサイズを報告し、入力全体をバイト値のリストとして引用したり、バイナリ値がバイナリでないと誤って報告したりしません。

  自由形式の設定値は無効な入力の代わりに変換エラーを保持しなくなりました。

#### ファイル転送

- [#18315](https://github.com/emqx/emqx/pull/18315) MQTTファイル転送のファイル一覧およびダウンロードRESTエンドポイントは、グローバル（ネームスペースなし）ダッシュボードユーザーおよびAPIキーのみに制限されました。ネームスペース付きユーザーやAPIキーは、自分のネームスペース外のクライアントがアップロードしたファイルを読み取れなくなりました。

#### デプロイメント

- [#18523](https://github.com/emqx/emqx/pull/18523) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。

  以前は、パブリッシュパスの背後にあるアプリケーションが停止している間もリスナーがクライアントトラフィックを受け入れて処理していました。パブリッシャークライアントは数秒後にリスナーが停止するまで、例えばルールエンジンからの `hook_callback_exception` エラーのバーストを引き起こすことがありました。現在はリスナーが先に停止し、アプリケーション停止中にクライアントトラフィックは処理されません。

  また、シャットダウン開始時点で `GET /status` がノードを実行中でないと報告するようになり、ロードバランサーが新規接続のルーティングを停止します。

- [#18590](https://github.com/emqx/emqx/pull/18590) ノードが実行中でない場合の `emqx stop` の出力を修正しました。

  以前は `Node <name> not responding to pings.` が2回表示され、その後 `Graceful shutdown failed PID=[]` で失敗していました。現在は到達不能ノードを1回報告し、見つからないノードに対するシャットダウン失敗は表示しません。終了コードは変更ありません。

- [#18886](https://github.com/emqx/emqx/pull/18886) 無効なBackup Syncの間隔およびタイムアウト値を拒否し、成功したHTTP同期でのTLS証明書パスの誤検知エラーを抑制しました。

#### パッケージング

- [#19049](https://github.com/emqx/emqx/pull/19049) リリースダウンロードディレクトリに各プラットフォーム用のオフラインDockerイメージtarballを公開しました。ファイル名は `emqx-enterprise-<version>-docker-amd64.tar.gz` および `emqx-enterprise-<version>-docker-arm64.tar.gz` です。

  Snowflake ODBC Dockerイメージ（`-sf` サフィックス付きタグ）の公開を停止しました。既存の `-sf` タグはDocker Hubで利用可能ですが、新しいリリースには含まれません。

#### その他

- [#18444](https://github.com/emqx/emqx/pull/18444) 設定ファイルでバイトサイズ単位の `b` と `B` にクォートが必要だった問題を修正しました。

  `max_packet_size = 1MB` は受け入れられていましたが、`max_packet_size = 1B` は解析に失敗し `"1B"` と書く必要がありました。現在はすべてのバイトサイズ単位がクォートなしで受け入れられます。

- [#18464](https://github.com/emqx/emqx/pull/18464) 設定更新中にExHookサーバーが異常状態になるとまれにExHookマネージャーがクラッシュする問題を修正しました。マネージャーは設定されたサーバー順序を保持し、サーバー再接続中も設定変更の提供を継続します。

- [#18824](https://github.com/emqx/emqx/pull/18824) `emqx ctl listeners` の出力で誤ったフィールド名を修正しました。

  コマンドはリスナーの有効フラグを `enbale` と出力していました。現在は `enable` と表示します。出力を解析するスクリプトは修正が必要です。

- [#18862](https://github.com/emqx/emqx/pull/18862) `emqx_router_tool:scan_missing_routes/1` と `emqx_router_tool:reconcile_missing_routes/1` に渡されるオプションの検証を追加しました。

  無効な `chunk` や `sleep_ms` の値は無視されてスキャンのスロットリングが無効になり、オペレーターはスキャンが制限されていると誤認していました。現在は不正なオプション名を含め、問題のあるオプション名を指定するとエラーを返します。

- [#19120](https://github.com/emqx/emqx/pull/19120) `emqx ctl conf load --merge` と `PUT /api/v5/configs?mode=merge` が省略されたフィールドをデフォルトにリセットしていた問題を修正しました。

  以前は設定構造の一部のフィールドのみをロードすると、他のフィールドがリセットされていました。例えば `listeners.tcp.default.tcp_options.active_n` のみをロードすると、`parse_unit`、`bind`、`acceptors`、`max_connections` がリセットされていました。マージモードは省略されたフィールドの保存値を保持します。すでに保存されている必須フィールド（例：コネクターの `bootstrap_hosts` やスキーマレジストリの `type`）を繰り返す必要はありません。`authorization.sources` を含まないファイルをロードしても保存済みの認可ソースは保持されます。置換モードは変更ありません。

- [#19166](https://github.com/emqx/emqx/pull/19166) `emqx ctl clients stats` コマンド実行中にクライアントが接続または切断するとエラーで停止し、CSVファイルが部分的にしか生成されなかった問題を修正しました。

## 6.1.4

*リリース日: 2026-08-03*

EMQX 6.1.4 へのアップグレード前に破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### マルチテナンシー

- [#17732](https://github.com/emqx/emqx/pull/17732) APIキー作成および更新エンドポイントに `namespace` フィールドを追加しました。オペレーターはもはや `role` 文字列にネームスペースをエンコードする必要がありません。`ns:<namespace>::<role>` 形式は引き続きサポートされます。両方が指定された場合はネームスペース値が一致する必要があります。
- [#17855](https://github.com/emqx/emqx/pull/17855) ネームスペーススコープのEMQXダッシュボード管理者が、自分のネームスペース内でAPIキーの作成、一覧、読み取り、更新、削除を行えるようになりました。グローバルAPIキーや他のネームスペースのキーは作成できません。自分のネームスペース外のAPIキーは表示されません。

#### アクセス制御

- [#17813](https://github.com/emqx/emqx/pull/17813) ダッシュボードユーザーおよびAPIキーのエンドポイントに、管理者相当のスコープ（EMQX検証メッセージで `privilege scopes` と呼ばれる）である `system`、`user_management`、`api_key_management`、`sso_management` と他のスコープを混在させたスコープリストを拒否する検証を追加しました。これらのスコープは管理者相当の権限を付与するため、他のスコープを追加しても制限されません。必要な権限に応じて管理者相当のスコープのみ、またはその他のスコープのみを使用してください。

  既存の混在スコープのレコードは引き続き動作します。更新時に明示的なスコープリストを送信する場合は、管理者相当のスコープのみかその他のスコープのみを含める必要があります。ネームスペーススコープのダッシュボード管理者はこの相互排除ルールの対象外で、ネームスペースRBACに従います。

#### データ統合

- [#17933](https://github.com/emqx/emqx/pull/17933) RabbitMQコネクターで複数ノードの `servers` リスト（例：`rmq1:5672,rmq2:5672`）をサポートしました。コネクターは接続時のフェイルオーバーと接続プールの開始オフセットのローテーションを提供します。`server` と `port` 設定は `servers` が未設定の場合に引き続きサポートされます。

- [#17944](https://github.com/emqx/emqx/pull/17944) HTTPコネクターおよびHTTPベースの認証・認可にOAuth2クライアントクレデンシャル認証を追加しました。有効化すると、EMQXは設定されたトークンエンドポイントからアクセストークンを取得・更新し、送信リクエストにBearer認証ヘッダーとして追加します。

  コネクターのヘルスチェックはトークン取得失敗時に `disconnected` を報告します。OAuth2を有効にしつつ `Authorization` ヘッダーを提供する設定は拒否されます。

  クライアントIDとシークレットはトークンリクエストボディのフォームフィールドとして送信されます。HTTP Basic認証ヘッダーでの送信はサポートされません。

- [#18014](https://github.com/emqx/emqx/pull/18014) Datalayers Arrow Flightコネクターに自動プリペアドステートメント再構築を追加しました。サーバーがプリペアドステートメントを失った場合（再起動後など）、クライアントは自動でステートメントを再作成し、書き込み操作を再試行して書き込み失敗を回避します。

- [#18042](https://github.com/emqx/emqx/pull/18042) DynamoDBコネクターにAWS IAMロール認証情報サポートを追加しました。

  アクセスキーIDとシークレットアクセスキーが省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時認証情報を取得し、有効期限前に更新します。

- [#18081](https://github.com/emqx/emqx/pull/18081) Snowflake Streaming Actionのレジリエンスを向上しました。チャネルの内部状態が同期外になった場合、エラーを回復可能とみなし、失敗した行を再試行し、手動介入なしでチャネルを再オープンしようとします。

- [#18085](https://github.com/emqx/emqx/pull/18085) Kafka、Confluent、Azure Event Hubsプロデューサーに以下の設定オプションを追加しました：

  - `max_batch_age`（アクション）：メッセージがプロデューサーバッファに留まる最大時間。超過したメッセージは破棄され、`dropped` と `dropped.expired` メトリクスが増加します。期限切れメッセージは `failed` や `success` にカウントされません。デフォルトは `infinity`（バッファ内でメッセージは期限切れになりません）。
  - `max_retries`（アクション）：メッセージバッチのKafka再試行許容回数。設定回数を超えるとバッチは破棄され、影響を受けたメッセージは `failed` としてカウントされます。再試行カウンターはKafkaがエラーコードを返した場合のみ増加し、接続喪失後の再送はカウントしません。デフォルトは `infinity`（無限再試行）。
  - `reconnect_delay`（アクション）：接続喪失後のプロデューサー再接続までの遅延。デフォルトは以前ハードコードされていた `2s`。
  - `request_timeout`（コネクター）：Kafka応答待ち時間。超過すると接続を古くみなし再確立します。デフォルトは `30s`。

  Kafkaクライアントライブラリを `wolff` 4.2.1 にアップグレードし、メモリモードバッファの `max_linger_time` サポートを復活させました。小さなバッチは追加メッセージを待つため最大 `max_linger_time` 待機し、送信リクエスト頻度を減らします。満杯バッチは遅延なく送信されます。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリでJSON Schemaドラフト2019-09および2020-12をサポートしました。

- [#18137](https://github.com/emqx/emqx/pull/18137) GCP Pub/Subプロデューサーとコンシューマーがトピック設定で完全修飾トピックパス（`projects/<project-id>/topics/<topic-name>`）を受け入れるようになりました。これによりサービスアカウントのプロジェクト外のトピックにパブリッシュやサブスクライブが可能です。トピック名のみの場合は従来通りサービスアカウントのプロジェクトに解決されます。コンシューマーはサブスクリプションをサービスアカウントのプロジェクトに作成し、トピック参照のみ別プロジェクトを指せます。

#### プラグイン

- [#18012](https://github.com/emqx/emqx/pull/18012) EMQX REST APIを通じた同期MQTTリクエスト/レスポンスフローのための `emqx_sync_request` プラグインを追加しました。ノードローカルのCLI診断機能としてリクエストカウンターや現在の保留状態も提供します。

#### パッケージング

- [#18037](https://github.com/emqx/emqx/pull/18037) Red Hat Enterprise Linux 10、Rocky Linux 10、および互換ディストリビューション向けのEnterprise Linux 10（EL10）パッケージを追加しました。
- [#18127](https://github.com/emqx/emqx/pull/18127) macOS 26（Tahoe）向けパッケージのリリースを開始しました。

### バグ修正

#### コアMQTT機能

- [#17895](https://github.com/emqx/emqx/pull/17895) TLSリスナーを管理証明書バンドルからファイルベース証明書に切り替える際、参照していたバンドルが既に削除されていても成功するようにしました。

- [#17911](https://github.com/emqx/emqx/pull/17911) Erlang/OTPの `ssl` アプリケーションがサポートする場合、DTLSリスナーで `ECDHE-PSK-CHACHA20-POLY1305` 暗号スイートの検証を追加しました。

- [#18062](https://github.com/emqx/emqx/pull/18062) TLS/WSSリスナーを管理証明書バンドルからファイルベース証明書に切り替える際、Dashboardが送信するように `managed_certs` を `null` にクリアしても成功するようにしました。バンドルが既に削除されていても動作します。

- [#18102](https://github.com/emqx/emqx/pull/18102) EMQX 6.1.2および6.2.0で導入された、配信レート制限が設定されている場合にQoS 1およびQoS 2メッセージが順不同で届く問題を修正しました。EMQXはレート制限されたメッセージが送信されるまで後続メッセージをキューに保持します。

- [#18108](https://github.com/emqx/emqx/pull/18108) まだ参照されている管理証明書バンドル（またはその中の単一ファイル）を削除しようとすると、参照元設定を一覧表示する明確なエラーで常に失敗するようにしました。`force_delete` クエリパラメータはこのチェックをバイパスしなくなり、APIスキーマから削除されました。

  さらに、リスナーがディスク上に存在しない証明書バンドルを参照していてもPrometheus統計エンドポイントが完全に失敗しなくなりました。該当リスナーは証明書有効期限メトリクスから除外され、警告がログに記録されます。

- [#18111](https://github.com/emqx/emqx/pull/18111) `mqtt.strict_mode` の検証をMQTT v3.1のCONNECTパケットにも拡張しました。EMQXはユーザー名なしでパスワードフラグが立っているパケットを拒否し、MQTT v3.1.1と同様の動作にしました。MQTT v3.1仕様ではユーザー名なしのパスワードは許可されていません。

  接続ログの可読性を向上しました。CONNECTパケットのトレースはパスワードがない場合に `Password=undefined` と表示し、空パスワードと区別します。ログは `peername` フィールドを `10.0.0.1:54123` のような単純な文字列で表示します。

#### ルールエンジン

- [#17957](https://github.com/emqx/emqx/pull/17957) `rule_engine.limit_selects_in_namespace = true` 設定時に複数のルールイベント（例：`$events/client/connack`）がグローバルネームスペースのルールをトリガーしない問題を修正しました。
- [#18049](https://github.com/emqx/emqx/pull/18049) `rule_engine.limit_selects_in_namespace = true` 設定時にアラームの有効化・無効化イベントでトリガーされるグローバルルールが発火しない問題を修正しました。

#### データ統合

- [#17859](https://github.com/emqx/emqx/pull/17859) MQTTコネクターがIPv6ブローカーに接続できるよう修正しました。

  以前はIPv6リテラル（例：`[::1]:1883`）は保存時に `bad_host_port` 検証エラーで拒否され、IPv6のみのホスト名はIPv4接続を試みて「ホスト解決不可」エラーになっていました。

  サーバーアドレスパーサーは角括弧付きIPv6リテラル（例：`[::1]`、`[::1]:1883`、`mqtt://[::1]:1883`）を受け入れ、MQTTコネクターは接続時にIPv6プローブを有効にしてIPv6専用ブローカーに接続可能にしました。

  MQTTコネクターとクラスターリンクの `server` アドレスは、公式MQTT URIスキーム `mqtt`（プレーンTCP）と `mqtts`（TLS）を受け入れます。例：`mqtt://broker:1883`、`mqtts://broker:8883`。スキームなしの `host:port` も引き続き受け入れます。その他のスキームは `unsupported_scheme` 検証エラーで拒否されます。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクターの更新時に、コネクター再作成後にアクションバッファワーカーがブロックされ、メッセージが次の再試行間隔までキューに残る問題を修正しました。

- [#17955](https://github.com/emqx/emqx/pull/17955) GreptimeDBの非同期バッチが低書き込みレート時のヘルスチェック後にフラッシュされない問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) KafkaまたはPulsarコネクターがヘルスチェックタイムアウト後に `disconnected` に遷移し、内部キューが再作成される問題を修正しました。現在はタイムアウト後に `connecting` に遷移します。

- [#17970](https://github.com/emqx/emqx/pull/17970) SSRF保護が有効な場合に、既存のブロックされたアドレスを持つコネクターが原因で他のコネクター管理操作が失敗する問題を修正しました。

  以前はSSRF保護を有効化または拒否リストを拡張した後、無関係なコネクター操作が内部エラーで失敗し、影響を受けたコネクターの削除が不完全になることがありました。

  SSRF保護はHTTPおよびMQTTコネクターに適用され、作成・更新時にブロックされたアドレスのコネクターは拒否されます。有効化・無効化・削除はブロックされず、他のコネクタータイプは対象外です。

- [#17973](https://github.com/emqx/emqx/pull/17973) Kafkaプロデューサーアクションの再試行メトリクスを修正しました。アクションの `retried`、`retried.success`、`retried.failed` カウンターは、ブローカー再接続後に内部バッファが再送したメッセージを反映するようになり、オペレーターは再試行メッセージが最終的に成功したか失敗したかを判別できます。以前はこれらのカウンターは内部再試行回数に関わらず常に0でした。`success` と `failed` カウンターは影響を受けず重複カウントされません。

- [#17982](https://github.com/emqx/emqx/pull/17982) GCP Pub/SubコンシューマーをHTTP/2に更新し、タイムアウト時にアクティブなプルリクエストをキャンセルするようにしました。HTTP/2ストリームのキャンセルはGCPサーバーにリクエスト終了を明確に伝え、メッセージの再リースを促し、テールレイテンシを削減します。

- [#18055](https://github.com/emqx/emqx/pull/18055) Snowflake Streaming Actionsが異なるクラスターのノードで以下のエラーで失敗する問題を修正しました：

  ```text
  {unrecoverable_error,#{body => <<"{\"code\":\"STALE_CONTINUATION_TOKEN_SEQUENCER\",\"message\":\"Channel sequencer in the continuation token is stale. Please reopen the channel\"}">>,...
  ```

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリのドラフト-06 JSON Schemaで `examples` アノテーションを使用すると有効なデータが無効と判定される問題を修正しました。

#### クラスタリング

- [#17995](https://github.com/emqx/emqx/pull/17995) 永続化された `mqtt.max_packet_size` がローカル設定と異なるクラスターにノードが参加する際にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQXアプリケーション起動時に同期された設定からリスナーを作成します。

- [#17999](https://github.com/emqx/emqx/pull/17999) コミュニティ（単一ノード）ライセンスを使用するノードがクラスタリング対応ライセンスを持つクラスターに参加すると起こる起動クラッシュループを修正しました。

  以前はピアのライセンスが同期される前にクラスター参加が確立すると、ノードは `SINGLE_NODE_LICENSE` エラーで起動を拒否し、自動再起動監督下でクラッシュループしました。現在は起動前にクラスタリングライセンスの同期を一定期間待機します。期間内にクラスタリングライセンスが得られなければ参加は拒否されます。

- [#18077](https://github.com/emqx/emqx/pull/18077) ノードが完全に起動する前に `cluster join` リクエスト（CLIまたはAPI）を受け取るとクラッシュする問題を修正しました。参加はアプリケーション起動中に内部データベースを再起動し、ノード全体をダウンさせていました。現在は明確なエラーメッセージで拒否し、ノード起動後に再試行するよう促します。

#### アクセス制御

- [#17806](https://github.com/emqx/emqx/pull/17806) データバックアップのインポート・エクスポートエンドポイントを最小権限の原則に合わせました。`user_management` と `api_key_management` の両方を含まないスコープセットのダッシュボードユーザーは、`dashboard_users` や `api_keys` テーブルセットを含むアーカイブのインポート・エクスポートができなくなりました。グローバル管理者および必要なスコープを持つAPIキー呼び出しは影響を受けません。

- [#17853](https://github.com/emqx/emqx/pull/17853) コネクターのデバッグログでHTTPリクエストヘッダーの機微情報のマスキングを改善しました。`x-api-key`、`x-auth-token`、`api-key`、`cookie` ヘッダーは `Authorization` や `Proxy-Authorization` と同様にコネクター状態で秘密として保存され、トレースやデバッグレベルのログでは値が省略されます。

  共有ヘッダーマスキングヘルパーはiolistsとして保存されたヘッダー名も認識します。これはコネクターのテンプレートパーサーで生成された名前も含みます。

- [#17871](https://github.com/emqx/emqx/pull/17871) ネームスペース外でスーパーユーザーを作成しようとすると、組み込みデータベースユーザーの一括インポートやブートストラップファイル経由でも拒否されるようになりました。これはユーザー管理APIと一致します。該当行は失敗として報告され保存されません。

- [#17974](https://github.com/emqx/emqx/pull/17974) 接続ログで生のMQTTパケットデータをデフォルトでマスキングするようにしました。診断用に信頼されたクライアントIPアドレスはリスナーごとに許可リスト化できます。

- [#18005](https://github.com/emqx/emqx/pull/18005) CLI監査ログに機微なコマンド引数が保存される問題を修正しました。

- [#18009](https://github.com/emqx/emqx/pull/18009) 管理者およびAPIキーのロールの暗黙的デフォルトスコープ（`unset` と表示）を使用するレコードのスコープ処理を一貫化しました。読み書き操作は `unset` 相当のスコープリストを受け入れます。これらのレコードは固定リストではなく将来互換の暗黙的スコープを保持し、後続リリースで追加されたスコープが自動的に適用されます。

  - `PUT /api/v5/users/{username}` がデフォルト管理者のメモ（説明）だけを更新するリクエストを拒否していた問題を修正しました。EMQXはそのようなリクエストに含まれるデフォルトスコープリストを明示的割当てとみなしません。送信値が `unset` または管理者ロールの完全なデフォルトスコープセットと一致する場合、「明示的スコープなし」とみなしてメモ更新を許可します。
  - [#18196](https://github.com/emqx/emqx/pull/18196) APIキー作成・更新時に `unset` またはロールのデフォルトスコープと一致するリストを「明示的スコープなし」とみなすようにしました。これにより、APIキー取得時に返される `scopes` 値を変更せずに送信してもリクエストが失敗しません。
  - [#18221](https://github.com/emqx/emqx/pull/18221) EMQXは起動時に明示的スコープリストを持つデフォルト管理者レコードを暗黙的形式に更新し、明示的スコープリストを持つデフォルト管理者を作成しなくなりました。

#### マルチテナンシー

- [#17807](https://github.com/emqx/emqx/pull/17807) ネームスペーススコープ管理者向けに分離されたバックアップ領域を追加しました。データバックアップエンドポイント（`/data/export`、`/data/import`、`/data/files`、`/data/files/:filename`）のエクスポート、アップロード、一覧、ダウンロード、インポート、削除操作は自分のネームスペース内のバックアップに限定されます。ネームスペーススコープ管理者はグローバルバックアップや他のネームスペースのバックアップを閲覧、ダウンロード、削除できません。

  グローバル管理者は引き続きデフォルトでグローバルバックアップを管理でき、変更前に作成されたバックアップも含みます。`GET /data/files`、`DELETE /data/files`、`GET /data/files/:filename` に `namespace` クエリパラメータを渡して特定のネームスペースのバックアップを操作できます。

- [#17975](https://github.com/emqx/emqx/pull/17975) ネームスペーススコープの呼び出し元が `PUT /api/v5/tracing` を通じてグローバルトレーシング設定を更新することを防止しました。ネームスペーススコープのダッシュボードユーザーとAPIキーはHTTPステータスコード `403` を受け取ります。グローバルダッシュボード管理者は引き続きアクセス可能です。

- [#18008](https://github.com/emqx/emqx/pull/18008) グローバル管理者がバックアップインポートやアップロード時に特定のネームスペースを指定できるように、`POST /api/v5/data/import` と `POST /api/v5/data/files` に任意の `namespace` クエリパラメータを追加しました。パラメータが省略された場合はグローバルバックアップスコープが使われます。

  ネームスペーススコープ管理者は `namespace` クエリパラメータを無視し、自分のネームスペースに操作を制限します。これはバックアップ一覧やダウンロード操作と一貫しています。

- [#18117](https://github.com/emqx/emqx/pull/18117) ネームスペース削除時に、そのネームスペースの組み込みデータベース認証ユーザー（パスワードベースおよびSCRAM）と認可ルールも削除するようにしました。以前はこれらのレコードが残存し、同名のネームスペースを再作成すると再出現していました。

  さらに、`emqx ctl mt purge_ns <namespace>` CLIコマンドを追加し、ネームスペースを削除して関連データをすべて消去できます。このコマンドは冪等でネームスペースの存在を要求しないため、途中で削除が中断された場合の残留データの最終手段として利用可能です。

#### ゲートウェイ

- [#17796](https://github.com/emqx/emqx/pull/17796) UDPソースポートが最近切断されたデバイスで使用されていた場合（ループバックやNAT背後でOSやNAT機器が同じポートを再割り当てする一般的なケース）、新しいデバイス接続時にMQTT-SNゲートウェイクラッシュする問題を修正しました。古いチャネルは正常に退役され、新しい接続は新規セッションとして処理されます。

- [#17805](https://github.com/emqx/emqx/pull/17805) ゲートウェイの再ロードが途中で失敗した後（無効な設定やリスナーポートの競合など）に `already_started` エラーで失敗する問題を修正しました。失敗時に残ったロッカープロセスは自動回収され、次のロードまたは再試行はクリーンな状態から開始されます。

- [#17815](https://github.com/emqx/emqx/pull/17815) UDPソースタプルが変更または再利用された場合のMQTT-SN UDPセッションルーティングを修正しました。

  MQTT-SN UDPリスナーはパケットから解析したClientIdで `esockd_udp_proxy` を通じてパケットをルーティングし、スリープ中のセッションが異なるUDPソースタプルから再開できるようにしつつ、再利用されたUDPソースタプルが別のClientIdのパケットを古いセッションに届けるのを防ぎます。

- [#17888](https://github.com/emqx/emqx/pull/17888) LwM2Mゲートウェイが登録・更新MQTTレポートに `password`、`secret`、`private_key`、`access_token` などの機微なREGISTERクエリフィールドを含める問題を修正しました。

- [#18051](https://github.com/emqx/emqx/pull/18051) CoAPデバッグログで機微なURIクエリ値が露出する問題を修正しました。

#### プラグイン

- [#17861](https://github.com/emqx/emqx/pull/17861) ノード起動時やクラスター再参加時にクラスタープラグイン設定にないローカルプラグインパッケージを削除しないようにし、以前のプラグイン起動動作を復元しました。

- [#17884](https://github.com/emqx/emqx/pull/17884) プラグイン管理HTTP APIがクラスタープラグイン設定に存在せずローカルで実行されていない古い展開済みプラグインディレクトリを無視するように修正しました。

  これらの古いパッケージはプラグイン一覧、詳細、設定、スキーマレスポンスに表示されず、操作APIで操作できません。HTTPインストールAPIでの再インストールもブロックしません。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。

  起動時やHTTP APIアクセス時に、プラグインパッケージが展開されているが `plugins.states` で有効化も無効化もされていない場合はエラーをログに記録します。

- [#17932](https://github.com/emqx/emqx/pull/17932) CLI経由でプラグインをインストールする際の `failed_to_get_plugin_config_from_cluster` 警告のノイズを修正しました。

  `emqx ctl plugins install` コマンドはHTTP APIと同様に `fresh_install` モードを使用し、新規インストールプラグインのクラスタ設定検索をスキップして、すべてのクラスター・ノードでの `config_not_found_on_node` 警告の繰り返しを防止します。

  `--cluster` フラグを追加し、指定時はコマンドがすべての稼働ノードにプラグインパッケージを配布・インストールします。

- [#18018](https://github.com/emqx/emqx/pull/18018) プラグインインストール時にパッケージのアプリケーション宣言、設定スキーマ、デフォルト設定の検証前にコードをロードする問題を修正しました。

#### 可観測性

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheusでパブリッシュクォータ超過パケットメトリクスを `emqx_packets_publish_quota_exceeded` として公開しました。

- [#18114](https://github.com/emqx/emqx/pull/18114) ノードがクラスター参加中にダッシュボードメトリクスAPI（`GET /api/v5/monitor_current` と `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加中のノードがアプリケーションを再起動してメトリクスを取得できない場合、APIは残りの到達可能ノードから集計したメトリクスを返し、警告をログに記録してリクエスト全体の失敗を防ぎます。

  また、`DELETE /api/v5/monitor` の成功後に毎回ログされていた不要な `clear_monitor_metrics_rpc_errors` 警告を修正しました。

#### ファイル転送

- [#18069](https://github.com/emqx/emqx/pull/18069) ファイル転送API（`GET /api/v5/file_transfer/files`）で、ファイル名に非ASCII文字（例：中国語）が含まれるファイル一覧取得時に500エラーになる問題を修正しました。

#### デプロイメント

- [#17877](https://github.com/emqx/emqx/pull/17877) `emqx-enterprise` Helmチャートがノードのホスト名に `svc.cluster.local` をハードコードしていた問題を修正しました。

  KubernetesクラスタのDNSドメインが `cluster.local` でない場合、ノードは解決不能なFQDNを名乗り、Erlang分散が起動できずノード間のクラスター形成に失敗していました。ホスト名はチャートの `clusterDomain` 値に従うようになり、DNSおよびKubernetes検出設定と整合します。

## 6.1.3

*リリース日: 2026-07-01*

EMQX 6.1.3 へのアップグレード前に破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### クラスタリング

- [#17530](https://github.com/emqx/emqx/pull/17530) クラスターリンクは非コミュニティライセンスが必要になりました。デフォルトのコミュニティライセンス下では、設定済みリンクは非アクティブ（メッセージ転送やルート複製なし）となり、REST APIは非コミュニティライセンスのロードを明示的に促すエラーでリンクの有効化を拒否します。リンクの無効化および削除は可能で、レガシー設定の整理に使えます。ライセンスアップグレード後はダッシュボードやREST APIからリンクを有効化でき、ノード再起動は不要です。
- [#17549](https://github.com/emqx/emqx/pull/17549) EMQX Backup Syncプラグインを追加し、データバックアップAPIを使ってプライマリクラスターからセカンダリクラスターへ選択した設定を定期同期できるようにしました。プラグインはHTTPSコール用のTLSオプションを設定可能です。

- [#17620](https://github.com/emqx/emqx/pull/17620) オペレーター向け診断モジュール `emqx_router_tool` を追加しました。`emqx ctl eval` で実行し、以下のヘルパーを提供します：

  - `cluster_schema_view/0`：各クラスター・ノードが実行するルートストレージスキーマを報告。
  - `scan_missing_routes/0,1`：ローカルのサブスクリプションテーブルをストリームし、このノードでルートエントリが欠落しているトピックを報告。スキャンは2パスで実行され、スロットリングされ、同時のサブスクライブ・アンサブスクライブを許容。
  - `reconcile_missing_routes/0,1`：既存の `emqx_router:add_route/2` APIを使って欠落ルートを再追加。

  モジュールはスキーマ非依存でライブクラスター上で安全に実行可能です。

#### マルチテナンシー

- [#17711](https://github.com/emqx/emqx/pull/17711) 組み込みデータベース認証ユーザーのHTTP APIでネームスペース選択を一貫化し、削除されたネームスペースに残ったレコードのクリーンアップを可能にしました。

  以前はユーザー作成のみリクエストボディに `namespace` フィールドを受け入れ、更新・削除は `ns` クエリパラメータのみを受け入れていました。更新・削除エンドポイントもリクエストボディの `namespace` を受け入れるようになり、両方指定時は `ns` クエリパラメータが優先されます。ユーザー一覧は引き続き `ns` クエリパラメータを使用します。

- [#17665](https://github.com/emqx/emqx/pull/17665) マルチテナンシーアプリにテナント別のドロップメッセージ数およびドロップ配信数カウンターを追加しました。これらは既存のテナント別メトリクスファミリーと共に `/api/v5/prometheus/namespaced_stats` で `namespace` ラベル付きで公開されます。オペレーターはPrometheusからテナントごとのドロップ率をログ調査なしに診断可能です。

  既知の制限：QoS 2 PUBRELの待機タイムアウトドロップはまだテナント別に帰属されません。このドロップ経路はグローバルカウンターのみを増加させ、`message.dropped` フックは発火しません。

#### データ統合

- [#17481](https://github.com/emqx/emqx/pull/17481) MQTTブリッジのイングレス（ソース）サブスクリプションに `retain_as_published` オプションを追加しました。ブリッジがMQTT 5.0で接続し、`retain_as_published = true` の場合、転送されるメッセージの元の `retain` フラグを保持し、上流の保持メッセージを忠実に再パブリッシュします。デフォルトは既存動作を維持するため `false` です。`proto_ver` が `v3` または `v4` の場合は効果がありません。

  また、`bridge_mode = true` と `proto_ver = v5` の組み合わせは無効であるため、設定時に警告ログを出すようにしました。個別サブスクリプションで `retain_as_published` を設定してください。

- [#17508](https://github.com/emqx/emqx/pull/17508) PostgreSQLおよびTimescaleDBコネクターの接続で、PostgreSQLの `application_name` スタートアップパラメータを `emqx` に設定しました。

  これにより、PostgreSQLのログや `pg_stat_activity` ビューでEMQXのデータベースセッションを識別しやすくなります。

- [#17576](https://github.com/emqx/emqx/pull/17576) GreptimeDBコネクターにTLS暗号スイート設定を追加しました。既存の `ssl.ciphers` フィールドで指定可能です。暗号リストが指定されるとTLS交渉はそれらのスイートに制限され、サポートされない暗号はコネクター起動時に拒否されます。

- [#17594](https://github.com/emqx/emqx/pull/17594) Google Cloud Pub/SubおよびBigQueryコネクターの `service_account_json` 設定で、`file://` 形式のシークレットファイルを使ったサービスアカウント認証情報の注入をサポートしました。

- [#17717](https://github.com/emqx/emqx/pull/17717) Confluent ProducerコネクターにTLSピア検証を有効化するオプションを追加しました。

- [#17718](https://github.com/emqx/emqx/pull/17718) GCP PubSub Producer/ConsumerおよびBigQueryコネクターにTLSピア検証を有効化するオプションを追加しました。

#### 可観測性

- [#17712](https://github.com/emqx/emqx/pull/17712) オペレーターがリモートコンソールから呼び出せる診断モジュール `emqx_session_tool` を追加しました。`emqx_session_tool:top_by(mqueue_len)` で多数の接続があるクラスターでゲージまたはカウンター値によるトップKセッションを見つけられます。`mqueue_dropped` や `inflight_cnt` など他のセッションメトリクスもサポートします。これによりクライアント一覧を手動でページングせずに最も負荷の高いセッションを特定できます。

  スキャンはチャネルレジストリをストリームし、結果は上位K件に制限され、接続プロセスにメッセージを送らずにキャッシュ済みのセッションメトリクスを読み取ります。`emqx_session_tool:cluster_top_by/1` はクラスター全ノードで集計します。

- [#17558](https://github.com/emqx/emqx/pull/17558) `GET /monitor_current` HTTP APIに新たに `rules_matched` と `actions_executed` の2つのメトリクスおよび対応するレートを追加しました。これらはそれぞれマッチしたルール数とアクション実行率（成功＋失敗）を追跡します。

`actions.executed` の非バッチモード（`batch_size = 1`）におけるアクション呼び出しの過小計測の修正：カウンターはバッファーワーカのテレメトリフラッシュウィンドウに依存せず、アクションコールバックの呼び出しごとに1回インクリメントされるようになりました。

### バグ修正

#### コア MQTT 機能

- [#17529](https://github.com/emqx/emqx/pull/17529) QoS 0 メッセージが Message Queue サブスクリプション経由で配信された際に、内部でアックが完了しない問題を修正しました。この問題により、キューサブスクライバーがローカルのインフライト制限に達すると、それ以上メッセージを受信しなくなることがありました。
- [#17540](https://github.com/emqx/emqx/pull/17540) SSL リスナーで `password = "file://..."` を設定し、かつキーが暗号化されている場合に、設定検証が `bad_password_or_invalid_keyfile` エラーで失敗するバグを修正しました。`file://` の参照はこれまで実行時のみ解決されていましたが、検証時にも解決されるようになりました。
- [#17569](https://github.com/emqx/emqx/pull/17569) MQTT v5 のユーザープロパティ解析コストを二次関数的から線形に削減しました。

  以前は、多数のユーザープロパティを含む CONNECT、PUBLISH、SUBSCRIBE パケットが、所有する接続プロセスのスケジューラ時間を超線形に増加させていました。これは、解析された各プロパティが蓄積リストの末尾に追加されていたためです。現在は、エントリ数に対して線形にスケールし、ワイヤー順序を保持します。

- [#17731](https://github.com/emqx/emqx/pull/17731) WS または WSS リスナーのオプション更新時（例：TLS証明書のローテーション）に発生する一時的な「address already in use」エラーを修正しました。リスナーの更新はポートの再バインドを伴いますが、OS が古いソケットをまだ解放していない場合があります。EMQX は更新失敗の代わりに短時間リトライするようになりました。

- [#17798](https://github.com/emqx/emqx/pull/17798) 保持メッセージがワイルドカードサブスクリプションの QoS 制限ではなく、元のパブリッシュ QoS で配信される問題を修正しました。

- [#17801](https://github.com/emqx/emqx/pull/17801) `ssl_opts.ciphers` バリデータが OpenSSL 形式または IANA/RFC 形式のどちらの暗号名も受け入れるようになりました。以前は OpenSSL 形式のみが認識されていたため、IANA 名（例：`TLS_ECDHE_ECDSA_WITH_AES_256_GCM_SHA384`）の TLS 1.2 暗号は Erlang の `ssl` モジュールで受け入れられても `bad_ciphers` として拒否されていました。TLS 1.3 暗号は IANA と OpenSSL 名が同一のため影響ありません。

#### キューとストリーム

- [#17515](https://github.com/emqx/emqx/pull/17515) QoS 0 を使用する Message Queue サブスクリプションで、キューサブスクライバーのローカルインフライトウィンドウが満杯になるとメッセージ受信が停止する問題を修正しました。
- [#17733](https://github.com/emqx/emqx/pull/17733) Message Queue コンシューマが耐久ストレージサブスクリプションの復旧後に空のストリームバッファを復元できない問題を修正しました。

#### ルールエンジン

- [#17725](https://github.com/emqx/emqx/pull/17725) 6.0.3、6.1.2、6.2.1 で導入されたバグを修正しました。グローバルルールが、パブリッシュクライアントがテナントネームスペース（`client_attrs.tns`）を持つ場合に `FROM` トピックでメッセージをマッチしなくなる問題です。

  `rule_engine.limit_selects_in_namespace` が有効（デフォルト）な場合、グローバルルールはシステム全体の可視性を保持し、任意のネームスペースのメッセージにマッチします。ネームスペース内で作成されたルールは自身のネームスペースに限定されます。ネームスペース制限を完全に無効化したい場合は、`rule_engine.limit_selects_in_namespace = false` を設定してください。

#### データ統合

- [#17568](https://github.com/emqx/emqx/pull/17568) Kafka クライアントライブラリ `brod` を 4.5.5 にアップグレードしました。

  コンシューマグループ：`member_id_required` エラーコードを返す古い Kafka ブローカー（例：2.2.0）に対応し、ジョインレスポンスのメンバーIDを尊重するようにしました。以前はエラー時にメンバーIDが破棄され、リトライが成功しませんでした。

- [#17579](https://github.com/emqx/emqx/pull/17579) Redis Sentinel コネクターで、リソースごとに分離された Sentinel マネージャを使用し、リソース停止時にクリーンアップするように修正しました。これによりコネクター間で Sentinel 状態が共有される問題を回避します。

- [#17584](https://github.com/emqx/emqx/pull/17584) Snowflake 集約コネクターのヘルスチェック時に返されるデータ量を制限しました。既存スキーマが非常に多い場合にのみ効果があり、ヘルスチェックの実行時間が大幅に短縮されます。

- [#17588](https://github.com/emqx/emqx/pull/17588) Kinesis 統合のコネクターおよびアクションのヘルスチェック時に返されるデータ量を制限しました。既存スキーマが非常に多い場合にのみ効果があります。

- [#17595](https://github.com/emqx/emqx/pull/17595) S3 および S3 Tables 統合のコネクターのヘルスチェック時に返されるデータ量を制限しました。既存バケット数が非常に多い場合にのみ効果があります。

- [#17598](https://github.com/emqx/emqx/pull/17598) 認証が必要な MongoDB 8.0+ への接続失敗を修正しました。ドライバーは認証前に `buildInfo` を問い合わせて認証機構を選択していましたが、MongoDB 8.0 ではこのコマンドが認証済み呼び出し元に制限されています。ドライバーはプローブをスキップし、すべてのサポート対象バージョンで受け入れられる SCRAM-SHA-1 を直接使用するようになりました。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracle アクションの準備／ステータスチェックを、SQL を実行せずに解析するよう修正し、サポート外のトップレベル DDL/DCL/TCL 文を拒否するようにしました。また、ペイロードプレースホルダーが最後のバインドパラメータの場合の 4000 バイト超テキストペイロードのサポートを改善しました。

- [#17625](https://github.com/emqx/emqx/pull/17625) GCP PubSub コンシューマソースで、サービスアカウントにトピックのサブスクリプション作成権限がない状態で初期作成した場合、その後権限を付与してもソースが `connected` 状態にならない問題を修正しました。

- [#17633](https://github.com/emqx/emqx/pull/17633) 6.1.2 および 6.2.1 で導入された問題を修正しました。TLS 経由の MQTT ブリッジおよびクラスターリンク接続が短時間のトラフィック後に停止することがありました。影響ノードは `emqtt` クライアントからの `unexpected_event ... ssl_passive ...` エラーメッセージを繰り返しログに出力します。EMQX は `emqtt` 1.15.3 をバンドルし、この問題を解決しました。

- [#17649](https://github.com/emqx/emqx/pull/17649) GCP PubSub コンシューマコネクターの開始および停止の応答性を改善しました。接続が遅いまたはビジーな場合、タイムアウトによりコネクターが設定と不整合な状態で動作し続けることがありました。

- [#17681](https://github.com/emqx/emqx/pull/17681) PostgreSQL コネクターのバッチ書き込みで、プリペアドステートメントが無効な場合の問題を修正しました。

  以前は同一接続での同時バッチが生の SQL 解析をインターリーブし、PostgreSQL プロトコルエラーで失敗していました。テーブル存在チェックもコネクターのワーカーを通じて直列化され、バッチ実行とインターリーブしないようになりました。

- [#17701](https://github.com/emqx/emqx/pull/17701) PostgreSQL アクションで、バッチ化された SQL テンプレートが行を返す（例：`SELECT ...`）場合に発生する混乱を招く `badarith` エラーを修正しました。

  PostgreSQL アクションのバッチ処理は行返却 SQL をサポートしていません。EMQX はクラッシュせず、明確な未サポート SQL エラーを返すようになりました。

#### クラスター

- [#17586](https://github.com/emqx/emqx/pull/17586) グローバルセッションレジストリからの古いエントリの定期的なパージを追加しました。

  以前は、セッションの所有プロセスが正常に登録解除されずに終了すると、同じクライアントIDが再接続しない限りレジストリ行が永続的に残ることがありました。これは、短時間のネットワーク分断で登録解除のレプリケーションが失敗した場合や、コアノードのコンセンサスチェックがダウンイベントクリーンアップ中にタイムアウトした場合などに発生しました。

  新しいスロットル付きのバックグラウンドスイープが各コアノードで動作し、最大毎秒500行まで、10分に1回以下の頻度でこれらの行を削除します。これにより、数百万セッションを保持するレジストリでもブローカーのスループットにほとんど影響しません。

- [#17773](https://github.com/emqx/emqx/pull/17773) クラスター RPC レイヤーが予期せず中断した際に、設定更新コマンド（REST API および CLI）が `function_clause` クラッシュを起こす問題を修正しました。例えば、ノード起動やリカバリ中にクラスター RPC テーブルが未準備の場合に `{no_exists, cluster_rpc_mfa}` が発生していました。これらの失敗は呼び出し元に構造化エラーとして返されるようになりました。

- [#17764](https://github.com/emqx/emqx/pull/17764) ノードがオフライン中にプラグインがアンインストールされ、その後ノードがクラスターに再参加した際に、古いプラグインエントリが残る問題を修正しました。プラグイン起動時に、クラスターのプラグイン設定に存在しないローカルプラグインパッケージは削除されます。

#### アクセス制御

- [#17575](https://github.com/emqx/emqx/pull/17575) `emqx_username_quota` プラグインの競合状態を修正しました。ユーザー名ごとのセッションカウンターが実際のクライアントレコード数と不整合になることがありました。カウンターがゼロ以下にデクリメントされて削除された後、同時にセッション登録でインクリメントされると、その増分が永久に失われていました。

- [#17644](https://github.com/emqx/emqx/pull/17644) `plain` パスワードハッシュアルゴリズムが認証時に大文字小文字のみ異なるパスワードを受け入れる問題を修正しました。

- [#17646](https://github.com/emqx/emqx/pull/17646) JWT 認証で使用される JWKS 取得クライアントの HTTP/1.1 プロトコル準拠問題を修正しました。以前のバージョンは Erlang/OTP の `inets` HTTP クライアントの既定動作により空の `TE:` ヘッダーを送信していました（`inets` 9.4.2 / OTP 28.1 で修正済み）。一部の ID プロバイダー（特に PingFederate）がこれを拒否していました。EMQX は JWKS 取得時に明示的かつ有効な `TE: trailers` ヘッダーを送信するようになりました。

- [#17653](https://github.com/emqx/emqx/pull/17653) Prometheus 設定 API がプッシュゲートウェイヘッダーに保存された `Authorization` ヘッダー値を返すセキュリティ問題を修正しました。API はレスポンスでこれらの値をマスクします。

- [#17654](https://github.com/emqx/emqx/pull/17654) `POST /authentication` で認証器を作成した際に、JWT HMAC シークレット、HTTP `Authorization` ヘッダー、リクエストボディのパスワードなどのプロバイダーシークレットがマスクされずに返される問題を修正しました。作成レスポンスはリストおよび取得エンドポイントと同様のマスクを適用します。

- [#17657](https://github.com/emqx/emqx/pull/17657) 生の `authorization` および `cookie` ヘッダーがプラグイン API コールバックに転送されるセキュリティ問題を修正しました。これらの認証情報を含むヘッダーはプラグインコードに到達する前にマスクされます。

- [#17711](https://github.com/emqx/emqx/pull/17711) 組み込みデータベースユーザーの作成・更新時に、対象ネームスペースが既知の管理ネームスペースでない場合に「Managed namespace not found」エラーで失敗するようになりました。以前はリクエストボディに存在しないネームスペースを指定してユーザーを作成できていました。

  さらに、グローバル管理者は既に削除されたネームスペースに属する組み込みデータベースユーザーを削除できるようになりました。以前は「Managed namespace not found」エラーが返されていました。

- [#17736](https://github.com/emqx/emqx/pull/17736) JWT 認証器が、設定された鍵タイプに一致する JWS アルゴリズムのみを検証するよう制限しました。HMAC ベースの認証器は `HS256`、`HS384`、`HS512` のみ受け入れます。公開鍵および JWKS 認証器は `RS*`、`PS*`、`ES*`、`EdDSA` を受け入れます。`alg=none` を含む、設定と一致しない `alg` ヘッダーのトークンは拒否されます。

- [#17739](https://github.com/emqx/emqx/pull/17739) ログ、トレース、監査記録における機密データのマスクを改善しました。

- [#17787](https://github.com/emqx/emqx/pull/17787) HTTP コネクターのエラーログにリクエストヘッダーが含まれる問題を修正しました。`ehttpc` ワーカーがリクエスト完了前に終了すると、`gen_server:call` の引数（リクエストヘッダーを含む）が EXIT 理由に含まれ、エラーログにそのまま書き込まれていました。EMQX はログ出力前に呼び出し引数を削除します。

- [#17790](https://github.com/emqx/emqx/pull/17790) TOTP 共有シークレットが `dashboard_login_failed` サーバーログに書き込まれなくなりました。以前は初回 MFA 設定時にこのログに含まれていました。

- [#17791](https://github.com/emqx/emqx/pull/17791) JWT HMAC 鍵バイトが設定更新時の `cluster_rpc_apply_result` および `cluster_rpc_apply_ok` デバッグログに表示されなくなりました。マスク処理は内部 JWK レコード形状を認識し、ログ前にプレースホルダーに置換します。`jwk` フィールドも機密扱いです。

#### マルチテナンシー

- [#17715](https://github.com/emqx/emqx/pull/17715) マルチテナンシーのゲーティングの抜け穴を修正しました。`multi_tenancy.post_auth_tns_expression` が設定され、空文字またはエラーを返した場合、ネームスペースゲート（`allow_only_managed_namespaces` の適用、セッションクォータなど）がスキップされ、クライアントが通過していました。

  空文字およびエラー結果は「ネームスペース未割当」として扱われ、認証前にネームスペースを指定しなかったクライアントと同じゲートを通過します。`allow_only_managed_namespaces = true` の場合は拒否され、`false` の場合はネームスペースなしで許可されます。この場合、認証前に `client_attrs.tns` に含まれていたネームスペース値もクリアされ、式が割当を拒否しても保持されません。

- [#17757](https://github.com/emqx/emqx/pull/17757) `/prometheus/namespaced_stats` を修正し、ネームスペース管理者および API キーが自身のネームスペースのデータのみ参照できるようにしました。グローバル管理者および API キーは引き続き全ネームスペースのデータを参照可能です。

#### ゲートウェイ

- [#17556](https://github.com/emqx/emqx/pull/17556) OCPP ゲートウェイがリスナーの `enable_authn` オプションを共有認証フローに渡していなかった問題を修正しました。オプションが誤ったクライアント情報キーに保存されていました。
- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイで、認証時に受け入れた電話番号を接続識別子として使用し、登録コード認証の不一致や異なる電話番号のアップリンクフレームを拒否するよう修正しました。
- [#17604](https://github.com/emqx/emqx/pull/17604) GBT32960 ゲートウェイのルーティングを修正しました。下流コマンド（パラメータ問い合わせ、設定、端末制御）への車両応答は正しく `upstream/response` にパブリッシュされるようになり、誤って `upstream/transparent` に送信されることはなくなりました。
- [#17765](https://github.com/emqx/emqx/pull/17765) 複数のゲートウェイのパブリッシュおよびサブスクリプションフローで認可チェックが抜けていた問題を修正しました。以下の操作前に認可がチェックされます：MQTT-SN の Will メッセージパブリッシュ、JT808 上流パブリッシュおよび自動下流サブスクライブ、GBT32960 上流パブリッシュおよび自動下流サブスクライブ、OCPP 上流パブリッシュおよび自動下流サブスクライブ。

#### オブザーバビリティ

- [#17497](https://github.com/emqx/emqx/pull/17497) 非バッチモード（`batch_size = 1`）で設定されたアクションの `actions.executed` メトリクスが `actions.messages` を過小計測していた問題を修正しました。

  以前は `actions.executed` がバッファーワーカーのテレメトリフラッシュごとに1回インクリメントされており、多数の個別完了が1つのイベントに集約されていました。そのため、バッチが設定されていなくても `actions.executed` が `actions.messages` に追いつかないことがありました。

  現在は2つのメトリクスが独立した呼び出し箇所でインクリメントされます：`actions.executed` はアクションコールバックの呼び出しごと（バッチモードではバッチごと、シングルモードではメッセージごと）に1回、`actions.messages` は処理したメッセージごとに1回。

- [#17513](https://github.com/emqx/emqx/pull/17513) Prometheus のマッチした認可の許可／拒否メトリクスが実際の認可判定を反映するよう修正しました。

- [#17536](https://github.com/emqx/emqx/pull/17536) Dashboard の SSL リスナー `password` およびその他シークレット型設定フィールド（MQTT ブリッジパスワード、クラスターリンクパスワード、Dashboard OIDC クライアントシークレット、S3 シークレットアクセスキー、AI 補完 API キー、Pulsar/RocketMQ 認証情報など）のツールチップに `file://` オプションの説明を追加しました。ジェネリックなシークレット型説明では既にこの慣例を記載していましたが、フィールド固有の説明が Dashboard で上書きしていたため、ユーザーがリテラル値のみ受け付けると誤解していました。

- [#17708](https://github.com/emqx/emqx/pull/17708) ロガーの JSON フォーマッターがクラッシュし、一部のデバッグレベルトレースイベントが `FORMATTER CRASH` 行に置き換わる問題を修正しました。

## 6.1.2

*リリース日: 2026-06-09*

EMQX 6.1.2 へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化

#### セキュリティ強化

- [#17040](https://github.com/emqx/emqx/pull/17040) API キーによる Dashboard ユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は、`administrator` ロールの API キーが HTTP Basic 認証で Dashboard のユーザー管理エンドポイント `POST/DELETE /users/:username/mfa` および `POST /users/:username/change_pwd` を呼び出せました。これにより、API キーで他ユーザーの MFA をリセットまたは無効化したり、パスワードを変更したりできていました。これは人間の Dashboard セッションと機械の API キーの分離を回避するものでした。

  これらのエンドポイントは API キー経由のアクセス時に `401 API_KEY_NOT_ALLOW` を返すようになり、既存の `/users`、`/users/:username`、`/logout`、`/api_key` への API キーアクセス制限と整合します。Dashboard ユーザーは引き続き Dashboard UI からベアラートークン（JWT）セッションで自身の MFA とパスワードを管理できます。

- [#17065](https://github.com/emqx/emqx/pull/17065) ルールエンジンから到達可能なコネクターおよびブリッジ設定に対する SSRF 保護を追加しました。

  `rule_engine.ssrf.enable` を `true` に設定すると、EMQX はコネクター、ブリッジ、アクション設定に対してアウトバウンド SSRF ポリシーを適用します。ポリシーは各ターゲットを評価し、`rule_engine.ssrf.deny_hosts` に完全一致するものを即時拒否し、解決された IP を `rule_engine.ssrf.allow_cidrs` で許可し、次に `rule_engine.ssrf.deny_cidrs` で拒否します。デフォルトの拒否範囲はループバック、リンクローカル（クラウドのインスタンスメタデータエンドポイント含む）、RFC 1918、ULA、未指定、マルチキャスト範囲をカバーします。チェックは設定更新時に実行され、HTTP の `url` フィールドやすべてのコネクター種別の `server`、`servers`、`bootstrap_hosts` フィールドを対象とします。

  この機能はデフォルトで無効化されており、内部サービスを正当に指すコネクターとの互換性を維持します。マルチテナントや外部公開環境の運用者はネットワーク層のイグレスファイアウォールと併せて有効化を推奨します。

- [#17173](https://github.com/emqx/emqx/pull/17173) API キーによる Dashboard アカウントおよび API キーのエクスポート／インポートをデータバックアップエンドポイントで制限しました。

  API キーで呼び出された `POST /data/export` は、生成されるアーカイブから `dashboard_users` と `api_keys` の mnesia テーブルセットを静かに除外します。API キーで呼び出された `POST /data/import` は、アップロードされたバックアップにこれらのテーブルセットが含まれる場合に `403 FORBIDDEN` を返します。

  Dashboard のベアラートークン（ログイン）呼び出しは影響を受けず、Dashboard ユーザーと API キーを含む完全なデータベースのバックアップと復元が引き続き可能です。

  これは特権昇格の抜け穴を閉じます。既存の `/users` および `/api_key` エンドポイントは API キーによる Dashboard ログイン資格情報および API キー記録へのアクセスを拒否していますが、API キー保持者はデータバックアップ経由でこれらの制限を回避できていました。

- [#17187](https://github.com/emqx/emqx/pull/17187) 未認証の `GET /status?format=json` レスポンスから EMQX リリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報の漏洩を防止しました。バージョン情報は認証済みのノード情報 API で引き続き取得可能です。

- [#17201](https://github.com/emqx/emqx/pull/17201) プラグインインストールエンドポイントをパス・トラバーサル攻撃から強化し、インストール許可リストを厳格化しました。

  - インストールパスは、プラグインインストールディレクトリ外に展開される tarball の抽出を拒否します。
  - `emqx ctl plugins allow <name-vsn>` エントリは発行後5分で期限切れとなり、`emqx ctl plugins allow <name-vsn> sha256:<HEX>` でパッケージの SHA-256 ハッシュに固定可能です。内容が固定ハッシュと一致しないアップロードは `403 Forbidden` で拒否されます。`sha256:` 引数を省略した場合は従来通り `<name-vsn>.tar.gz` の名前のみで受け入れます。
  - HTTP プラグインインストールエンドポイント（およびそれをラップする Dashboard アップロード）での成功時に、クラスタ全体で許可エントリを即時取り消し、同じ許可を異なる tarball に再利用できないようにしました。

- [#17252](https://github.com/emqx/emqx/pull/17252) 公式ダウンロードサイトでプラグインパッケージに `.sha256` チェックサムサイドカーを公開し、ユーザーがダウンロードしたプラグインアーカイブの整合性を検証可能にしました。

- [#17271](https://github.com/emqx/emqx/pull/17271) 公式 EMQX Docker イメージを強化し、イメージスキャナーの指摘を解消しました。

  - ランタイムイメージビルド時に Debian セキュリティアップグレードを適用し、最新のパッチ済み `libssl3t64` を取得します。
  - 未使用の `libgnutls30t64` パッケージを削除しました。EMQX は Erlang/OTP 経由で OpenSSL を使用し、GnuTLS はリンクしません。`curl` の推移的依存として存在していました。
  - Debian の `curl` パッケージを [stunnel/static-curl](https://github.com/stunnel/static-curl) の静的リンク済みバイナリ（OpenSSL、HTTP/2、HTTP/3 対応、RTMP・GnuTLS 非対応）に置き換えました。Debian パッケージは `librtmp1` 経由で `libgnutls30t64` を再導入していましたが、静的バイナリはこれを回避しつつ、`curl` を呼ぶコンテナのヘルスチェックは変更なしで動作します。

- [#17309](https://github.com/emqx/emqx/pull/17309) PROXY-Protocol v2 の SSL Common Name および Subject フィールドの制御文字をサニタイズし、クライアント識別子に制御文字が混入するのを防止しました。

  リスナーで `proxy_protocol = true` が設定されている場合、PROXY-Protocol SSL TLV バイト列に ASCII 制御文字が含まれる接続は拒否されます（MQTT の `clientid`、`username`、`password` で既に拒否されているバイトクラスと同じ）。これにより、攻撃者が制御文字を `${cert_common_name}` や `${cert_subject}` テンプレート経由で HTTP 認証、認可、ルールエンジンのヘッダー値に注入するのを防ぎます。

  HTTP 認証・認可クライアントも、レンダリングされたヘッダー名や値に CR、LF、NUL バイトが含まれる場合はリクエスト送信を拒否します。

- [#17315](https://github.com/emqx/emqx/pull/17315) MQTT の `clientid`、`username`、`password` に適用されているバイトクラスチェックを、`ClientInfo` および HTTP リクエストテンプレートに供給される他のフィールドにも拡張しました。

  - `peersni`（TLS Server Name Indication、および PROXY-Protocol v2 の `authority` TLV からも受け入れ）は接続受信境界で検証され、制御文字が含まれる場合は接続拒否と警告ログ出力を行います。
  - `mqtt.client_attrs_init` の Variform 式で生成されるクライアント属性値は、制御文字を含む場合は破棄され（警告付き）、`${client_attrs.tns}` のようなテンプレートが下流に制御文字を注入できないようにします。
  - HTTP アクション／ブリッジコネクターのヘッダー描画は、レンダリングされた名前または値に NUL、CR、LF が含まれるヘッダーを破棄します。

- [#17440](https://github.com/emqx/emqx/pull/17440) `GET /api/v5/data/files/<filename>`（バックアップファイルダウンロード）をグローバル Dashboard 管理者に制限しました。バックアップアーカイブには Dashboard アカウント（パスワードハッシュや MFA/TOTP 状態含む）や API キー記録が含まれるため、API キー呼び出し元、Dashboard ビューアー、ネームスペース管理者はダウンロードできなくなりました。バックアップディレクトリの一覧取得（`GET /api/v5/data/files`）は従来通りアクセス可能です。

- [#17491](https://github.com/emqx/emqx/pull/17491) ゲートウェイ認証 API、エラーパス、デバッグログでパスワードやシークレットが露出する問題を修正しました。ゲートウェイ認証 API レスポンスはシークレットをマスクしつつ、元の設定構造は保持します。以下のログパスは生パスワードやシークレットを出力しなくなりました：ゲートウェイ認証失敗、リスナー起動エラー、ExProto 認証ログ、CoAP トークン必須ログ、LwM2M 無効登録ログ。

- [#17501](https://github.com/emqx/emqx/pull/17501) ネームスペース管理者がネームスペース境界を越えて MQTT メッセージ内容を読み取れないように制限しました。

  - 以下のエンドポイントは非グローバル呼び出し元に対し `403 FORBIDDEN` を返します。これらは呼び出し元のネームスペース外の MQTT ペイロードを露出する可能性がありました。

    - `GET /clients/:clientid/mqueue_messages`
    - `GET /clients/:clientid/inflight_messages`
    - `GET|DELETE /mqtt/retainer/messages`
    - `GET|DELETE /mqtt/retainer/message/:topic`
    - `GET /mqtt/delayed/messages`
    - `GET|DELETE /mqtt/delayed/messages/:node/:msgid`
    - `DELETE /mqtt/delayed/messages/:topic`

  - トレース API はネームスペーススコープ化されました：`GET /trace` は呼び出し元のネームスペースが作成したトレースのみを一覧表示します。個別トレースエンドポイント（`/trace/:name`、`/trace/:name/download`、`/trace/:name/log`、`/trace/:name/log_detail`、`/trace/:name/stop`）は他ネームスペースのトレースに対して `404` を返し、存在を発見できなくします。一括削除 `DELETE /trace` はグローバル管理者専用で、ネームスペース呼び出し元は `403` となります。ネームスペース管理者は自身のトレースの作成、一覧、ダウンロード、ストリーミング、停止、削除が引き続き可能です。

#### クラスター

- [#17076](https://github.com/emqx/emqx/pull/17076) 新しいルーティングテーブル同期機構を導入しました。ルーティングテーブルのスキーマバージョンは `v3` に上げられ、`v2` との後方互換性が提供されます。

  スキーマ v3 では、各ノード（コアまたはレプリカント）が自身に向けられたルーティングテーブルエントリの完全な所有権を持ち、他ノードはこれらのエントリに対して読み取り専用アクセスのみを持ちます。これにより、クラスターのパーティション耐性が向上し、パーティション化されたクラスターのピアノードが他ノードの代理でルーティングテーブルを変更できなくなります。また、レプリカントノードでの `SUBACK` レイテンシも改善されます。

  **後方互換性:** v3 対応ノードが v2 のみ対応ノードのクラスターに参加すると、互換性のため v2 を使い続けます。クラスターを v3 に切り替えるには、アップグレード後にクラスター全体を再起動してください。自動切り替えを防ぐには `broker.routing.storage_schema` を `v2` に設定します。

  **ダウングレード注意:** クラスターが v3 に切り替わると、ローリングダウングレードは不可能です。

  ノードの現在のルーティングスキーマバージョンを確認するには：

  ```
  emqx eval 'emqx_router:get_schema_vsn()'
  ```

- [#17152](https://github.com/emqx/emqx/pull/17152) Erlang inet ポートオプションを分散ポートに設定可能にし、デフォルトのバッファサイズを 1 MB にしました。

  以前は Erlang 分散ポートのデフォルトバッファが非常に小さく（1460 バイト、一部プラットフォームで約9 KB）、分散ポートバッファ（`+zdbbl`）を大きく設定してもパフォーマンスボトルネックが発生していました。これによりクラスター通信の信頼性が低下し、`erpc timeout` エラー、Mnesia トランザクションの輻輳、多コアノードサポートの劣化が生じていました。

#### オブザーバビリティ

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheus メトリクス収集のオーバーヘッドを削減するため、Mria 統計の誤った繰り返しクエリを回避しました。

- [#16916](https://github.com/emqx/emqx/pull/16916) `emqx_cert_expiry_at` Prometheus メトリクスが、MQTT リスナーで使用される管理証明書バンドルに属する証明書の有効期限を考慮するようになりました。

- [#16958](https://github.com/emqx/emqx/pull/16958) EMQX HTTP API ドキュメントの閲覧を容易にするため、集中した `/api-spec` エンドポイントと Dashboard API スペックエクスプローラーを追加しました。

  Dashboard はタグスコープおよびドリルダウン可能な OpenAPI スライスを提供し、`dashboard.swagger_support` が `false` の場合は Swagger と共に無効化されます。CLI コマンド `emqx ctl api_keys` により、API キーの一覧表示、詳細表示、追加、削除、有効化、無効化が可能です。

- [#17018](https://github.com/emqx/emqx/pull/17018) Prometheus スクレイピング API エンドポイント呼び出し時の他ノードへの呼び出し回数を削減し、応答速度を向上させ、クラスター負荷時のタイムアウト発生を減らしました。

  特に、レプリカントノードが関心を持つ `emqx_mria_lag` メトリクスは、API 呼び出しごとにオンデマンド更新するのではなく、デフォルトで10秒ごとに定期更新されます。

- [#17162](https://github.com/emqx/emqx/pull/17162) ノードごとのライセンス情報を Prometheus ゲージ（`emqx_license_max_sessions`、`emqx_license_expiry_at`、`emqx_license_issued_at`）として公開し、クラスター全体のライセンス整合性をノードごとの CLI チェックなしで監視可能にしました。

  オペレーターはこれらのゲージを比較してクラスター内のライセンス不整合を検知できます。実装は単一の `emqx_license_checker:dump/0` gen_server 呼び出しで3つの値を取得し、Prometheus スクレイプごとの冗長な往復を排除しています。

- [#17176](https://github.com/emqx/emqx/pull/17176) ノードごとのルートテーブルエントリ数をエクスポートする Prometheus メトリクス `emqx_routes_count` と `emqx_routes_max` を追加しました。

- [#17329](https://github.com/emqx/emqx/pull/17329) `/api/v5/prometheus/stats` エンドポイントにノード全体のゲージメトリクスを2つ追加しました：

  - `emqx_vm_uptime_ms`：EMQX ノードのアップタイム（ミリ秒）
  - `emqx_vm_max_fds`：ノードが使用可能な最大ファイルディスクリプタ数

- [#17031](https://github.com/emqx/emqx/pull/17031) ライセンス使用状況監査のためのセッションハイウォーターマーク履歴を追加しました。

  EMQX は日次のピークセッション数を記録し、少なくとも24か月分の履歴を保持します。オペレーターは `emqx ctl license history` コマンドで `--period daily|monthly` および `--json` オプションを指定してクエリ可能です。新しい設定 `license.high_watermark_timezone` は日付区切りのタイムゾーンを制御します。

#### アクセス制御

- [#16849](https://github.com/emqx/emqx/pull/16849) プラグイン API エンドポイントのクッキー認証フォールバックを追加しました。

  Dashboard が提供するプラグイン UI iframe は、`Authorization` ヘッダーが存在しない場合に `emqx_auth` クッキーで認証可能になりました。対象は `/api/v5/plugin_api/...` パスのみです。

- [#16942](https://github.com/emqx/emqx/pull/16942) [#17235](https://github.com/emqx/emqx/pull/17235) API キーおよび Dashboard ログインユーザーのスコープベースの細粒度アクセス制御を導入しました。

  API キーは OpenAPI タグ由来のスコープで特定の API パスカテゴリに制限可能です。スコープなしのキーは従来通り全アクセス可能です。空のスコープリストはすべてのスコープ付き API パスを拒否します。`publisher` ロールの API キーは `[publish]` のみ許可されます。

  Dashboard ログインユーザーもオプションの `scopes` フィールドを持ち、設定されている場合は API キーと同じパスからスコープを認可判定に用います。4つの新スコープ（`user_management`、`mfa_management`、`sso_management`、`api_key_management`）は Dashboard 専用エンドポイントをカバーし、`mfa_management` を除き管理者のみが保持可能です。API キーはこれらのログイン専用スコープを持てません。両者のチェックは HTTP API とブートストラップファイル読み込みに適用され、不整合なスコープは警告付きで破棄されます。

  新たに公開されたカタログエンドポイント（`GET /api_key_scopes`、`GET /user_scopes`）はベアラー認証済み呼び出し元が利用可能で、UI でスコープ語彙を参照できます。`scopes` フィールドは `GET /users`、`POST /users`、`PUT /users/:username` のレスポンスにも含まれ、未設定時はロールデフォルトのスコープリストを返します。

  新スコープモデルに伴う追加の挙動変更：

  - `dashboard.default_username` ユーザーはブレイクグラスアカウントとして保護され、削除、管理者降格、`scopes` 設定変更はできず、説明文のみ変更可能です。これにより他の管理者がスコープを失った場合でも管理者アクセスが保証されます。
  - ユーザー自身のレコードに対するセルフサービスはスコープを尊重します。パスワード変更と MFA セルフエンドポイントのみスコープチェックをバイパスし、`PUT /users/:self` などはスコープの対象です。
  - `PUT /users/:username` および `PUT /api_key/:name` は、リクエストボディに `scopes` フィールドがない場合、永続化されたスコープに基づきロール変更を検証します。ユーザー降格や API キーロール変更はスコープ不整合時に拒否されます。
  - API キーブートストラップファイルはスコープ用の4列目（`key:secret:role:scopes`）をオプションで受け入れます。未知またはロール不整合のスコープ名は警告付きで破棄され、既存の3列ファイルは引き続き読み込み可能です。
  - SAML SP メタデータエンドポイント（`GET /sso/saml/metadata`）は認証不要でアクセス可能になり、`/sso/saml/acs` と整合します。

- [#16943](https://github.com/emqx/emqx/pull/16943) SSO（OIDC/SAML/LDAP）用にバックエンドごとの `force_mfa` オプションを追加しました。

  有効化すると、SSO ユーザーは IDP 側 MFA 設定に関わらず、Dashboard トークンを受け取る前に TOTP MFA のセットアップまたは検証を完了する必要があります。3つの MFA 状態をサポートします：`not_configured`（セットアップ強制）、`enabled`（検証必須）、`admin_disabled`（MFA スキップ）。新 API エンドポイント `POST /sso/mfa/setup` と `POST /sso/mfa/verify` が MFA フローを処理します。

  既存ユーザーは管理者が `/users/:username/mfa` の DELETE/POST で個別に免除または必須に設定でき、これはライブバックエンドポリシーより優先されます。`force_mfa = true` のバックエンドの SSO ユーザーが自身で MFA を無効化した場合、次回ログイン時に再セットアップが必要です。管理者による無効化のみが免除となります。

- [#17178](https://github.com/emqx/emqx/pull/17178) CLI コマンド `emqx ctl api_keys add` に `--scopes <scope1,scope2,...>` オプションを追加し、REST API で既にサポートされているスコープベースの権限制御に対応しました。

- [#17218](https://github.com/emqx/emqx/pull/17218) ACME クライアントプラグイン（`emqx_acme`）を追加しました。RFC 8555 ACME CA（例：Let's Encrypt）から TLS 証明書を発行・更新し、EMQX 管理証明書バンドルに組み込み、設定済みの SSL/WSS および Dashboard HTTPS リスナーをそのバンドルを使用するよう書き換えます。

#### マルチテナンシー

- [#17053](https://github.com/emqx/emqx/pull/17053) 新しいマルチテナンシー設定オプション `multi_tenancy.post_auth_tns_expression` を追加しました。

  設定すると、認証チェーン完了後に評価される [Variform](https://docs.emqx.com/en/emqx/latest/configuration/configuration.html#variform-expressions) 式となります。レンダリング結果は `client_attrs.tns` に書き込まれ、マルチテナンシーのクォータやルーティング決定に用いられるテナントネームスペースキーとなります。

  これにより、オペレーターは認証レスポンス属性（例：HTTP 認証バックエンドが返す `tag` フィールド）からテナントネームスペースを導出でき、認証前の `mqtt.client_attrs_init` に依存しなくて済みます。例：`client_attrs.tag`、またはフォールバック付きの `coalesce(client_attrs.tag, username)`。

  式が空文字（デフォルト）の場合は動作変更ありません。

- [#17078](https://github.com/emqx/emqx/pull/17078) `GET /api/v5/mt/managed_ns_list_details` のレスポンスに各管理ネームスペースの設定（セッションおよびリミッター）をインライン化し、管理 UI がネームスペースごとに追加呼び出しなしで一覧を描画可能にしました。

#### ゲートウェイ

- [#17013](https://github.com/emqx/emqx/pull/17013) GBT32960-2025 プロトコルを GBT32960 ゲートウェイに追加しました。

  ゲートウェイはフレームヘッダー（2016 は `##`、2025 は `$$`）でプロトコルバージョンを自動検出し、バージョン固有の解析とシリアライズを処理します。

  - 新しい 2025 情報タイプ：車両、駆動モーター、燃料電池、エンジン、位置、アラーム、パワーバッテリー電圧／温度、燃料電池スタック、スーパーキャパシタ、スーパーキャパシタ極限、デジタル署名
  - 新コマンド：Activation（0x09/0x0A）
  - パラメータ問い合わせ／設定のバージョン依存サイズ（0x02/0x03：2025 は BYTE、2016 は WORD）
  - 2025 車両ログインで BMS バッテリーパックエンコードフィールド対応

#### データ統合

- [#16929](https://github.com/emqx/emqx/pull/16929) 新しいリミッタータイプ `delivery_messages` と `delivery_bytes` を導入しました。既存の `messages` と `bytes` リミッターが「単一クライアントによるパブリッシュ」を制限するのに対し、新リミッターは「単一クライアントが任意のソースから受信するメッセージ」を制限します。制限に達すると、QoS 0 メッセージは破棄され、QoS > 0 は内部キューイングされ、リトライがスケジュールされます。リトライ時間はリミッター設定から導出されます。

  新リミッターはメモリーセッション（`durable_sessions.enable = false`）のみサポートします。

  未指定の場合は無制限で、後方互換性を維持します。

- [#16962](https://github.com/emqx/emqx/pull/16962) Kafka ソースのポーリング動作を改善し、レコードがない場合に空バッチを即座に返すのではなく、データを待つために短時間待機するようにしました。これにより不要なポーリング遅延が減り、Kafka コンシューマが新しいレコードをより確実に受信できます。

- [#17011](https://github.com/emqx/emqx/pull/17011) EMQX Tables（Rust NIF ドライバー）コネクターに `ts_column` と `ttl` 設定フィールドを追加しました。

  - `ts_column`：自動作成テーブルのカスタムタイムスタンプ列名（未設定時は `ts`）
  - `ttl`：自動作成テーブルの有効期限ヒント（例：`3 days`）

  これらは基盤となる `greptimedb-ingester-erlnif` ドライバー（0.1.8 以降）で既にサポートされており、EMQX Tables コネクター設定で公開されました。

- [#17025](https://github.com/emqx/emqx/pull/17025) InfluxDB データベースのヘルスチェックおよび認証情報検証方法を変更しました。

  これまで `SHOW DATABASES` を実行していましたが、一部の監査システムで誤ってシステム侵入と判定されることがありました。

  詳細は [emqx/influxdb-client-erl#54](https://github.com/emqx/influxdb-client-erl/pull/54) を参照してください。

- [#17046](https://github.com/emqx/emqx/pull/17046) ルールエンジンのアクション実行によって処理されたメッセージ総数をカウントする新メトリクス `actions.messages`（および Dashboard モニター API の対応する `actions_messages_rate`）を追加しました。

  単一のアクション実行はメッセージのバッチを処理する場合があるため、`actions.messages` は `actions.executed` 以上となり、`actions_messages_rate` はアクションの真のメッセージ単位スループットを反映します。

- [#17089](https://github.com/emqx/emqx/pull/17089) MQTTイングレスブリッジは、リモートブローカーがMQTT 5のSubscription Identifiersをサポートしている場合に、`$queue/{name}/{bind-filter}`として公開されているリモートメッセージキューからの消費をサポートするようになりました。Subscription Identifiersが利用できない場合、キューのサブスクリプションは拒否され、リモートブローカーがSubscription Identifiersを受け入れない場合は通常のトピックサブスクリプションが自動的にSubscription Identifiersなしで再試行されます。

- [#17104](https://github.com/emqx/emqx/pull/17104) 集約アップロードアクション（Azure Blob Storage、Amazon S3、GCS、Snowflake、S3 Tables）におけるブロブ名テンプレートに日付パートのプレースホルダーを追加しました。プレースホルダーは集約開始時刻に基づいてレンダリングされ、デフォルトはUTCです。これにより、Spark、Databricks、Synapseで直接利用可能なHiveパーティション化されたオブジェクトレイアウト（例：`year=2025/month=04/day=22/hour=07/...`）が可能になります。

  対応プレースホルダー:

  - `${datetime.YYYY}`
  - `${datetime.MM}`
  - `${datetime.DD}`
  - `${datetime.hh}`
  - `${datetime.mm}`
  - `${datetime.ss}`
  - `${datetime.DOY}`（年内日数）

  各プレースホルダーは明示的なタイムゾーンをプレフィックスとして付与可能です：

  - `utc`（デフォルト）：例 `${datetime.utc.YYYY}`
  - `local`（EMQXノードのシステムタイムゾーン）：例 `${datetime.local.YYYY}`

- [#17120](https://github.com/emqx/emqx/pull/17120) `GET /clients_v2` に新しいクエリ文字列フィルターオプション `node` を追加しました。指定すると、指定されたノード名に接続されているオンラインのクライアントと、最後にそのノードに接続していた切断済みクライアントが返されます。

- [#17136](https://github.com/emqx/emqx/pull/17136) InfluxDBコネクターに `ping_with_auth` オプションを追加しました。有効にすると、認証が必要なInfluxDB互換サービスのヘルスチェックに設定された認証情報が含まれます。また、InfluxDBコネクター/アクションの `write_syntax` リテラルやMQTTペイロードからの値書き込み時にUnicodeテキストが保持されるよう修正しました。

- [#17165](https://github.com/emqx/emqx/pull/17165) アクションのために `resource_opts.dispatch_strategy` オプションを追加しました。

  新しいオプションのデフォルトは `per_clientid` で、従来のバッファワーカーディスパッチ動作を維持します。これを `random` に設定すると、明示的な `pick_key` がないクエリはランダムなディスパッチキーを使用し、少数のクライアントが大量のメッセージをパブリッシュする際に複数のバッファワーカー間でトラフィックを分散できます。

- [#17170](https://github.com/emqx/emqx/pull/17170) [#17282](https://github.com/emqx/emqx/pull/17282) [#17297](https://github.com/emqx/emqx/pull/17297) MQTTブリッジコネクターおよびクラスターリンク設定に `tcp_opts`（`nodelay`、`sndbuf`、`recbuf`、`buffer`、`keepalive`、`delay_send`、`active_n`）を追加し、アウトバウンドMQTTクライアントのTCPソケットを接続ごとに調整可能にしました。未設定のフィールドはOS/`gen_tcp`のデフォルトを維持します。`delay_send`（デフォルトはオフ）は小さな書き込みをまとめてスループットを向上させますが、わずかなレイテンシ増加を伴います。

- [#17245](https://github.com/emqx/emqx/pull/17245) MQTT Disk-Queueブリッジプラグインの設定UIに中国語と英語の翻訳をダッシュボードに追加しました。

#### クラスターリンク

- [#17221](https://github.com/emqx/emqx/pull/17221) MQTTメッセージ転送におけるクラスターリンクの診断機能を改善しました。

  メッセージ転送接続で接続問題が発生した場合、リンクリソースの状態および対応するアラームに切断理由が含まれるようになり、設定問題の特定が容易になりました。

#### デプロイメント

- [#17079](https://github.com/emqx/emqx/pull/17079) Helmチャートに `service.wsEnabled` オプションを追加し、MQTT WebSocketリスナーが無効の場合にws/wss Serviceポートエントリを抑制可能にしました。既存の動作を維持するためデフォルトは `true` です。

### バグ修正

#### コアMQTT機能

- [#16779](https://github.com/emqx/emqx/pull/16779) 不正な最初のパケットの処理を改善し、無効なCONNECTパケットとして分類し、ログにより良いプロトコルヒントを追加しました。

- [#16781](https://github.com/emqx/emqx/pull/16781) 保持メッセージが利用できない場合のCONNECT検証を修正しました。

  `mqtt.retain_available` が `false` の場合、Will RetainがセットされたCONNECTパケットは正しく拒否され、CONNACK理由コード `Retain not supported (0x9A)` が返されます。

- [#16783](https://github.com/emqx/emqx/pull/16783) MQTT v5 SUBSCRIBEの `Subscription-Identifier` の上限検証を修正しました。

  EMQXはMQTT仕様で定義された最大有効値 `268435455`（0x0FFFFFFF）を受け入れるようになりました。

- [#16847](https://github.com/emqx/emqx/pull/16847) メッセージ変換式で非ASCIIのUnicode文字列を使用した際のクラッシュを修正しました。

- [#16874](https://github.com/emqx/emqx/pull/16874) DS RaftによるDurable Storageで、クラスターリーダーシップの急速な変更後に新規メッセージ受け入れが停止する稀な問題を修正しました。ノード再起動が必要でしたが、改善されました。

- [#16876](https://github.com/emqx/emqx/pull/16876) ログメッセージ `msg_publish_not_allowed` を `msg_not_routed_to_subscribers` に変更しました。

- [#16974](https://github.com/emqx/emqx/pull/16974) EMQX 6.1.1で、保持メッセージを含むトピックフィルターにサブスクライブしていたセッションが、再サブスクライブなしで引き継がれた場合にメッセージを再受信していた問題を修正し、以前の動作に戻しました。つまり、明示的な再サブスクライブなしのセッション再開や引き継ぎ時には保持メッセージの反復は停止します。

- [#17139](https://github.com/emqx/emqx/pull/17139) `retainer.enable` を保持サブシステムの実際のランタイムスイッチとして復元しました。

  これにより、`mqtt.retain_available` に依存せずに、MQTT保持メッセージプロトコルサポートを有効のまま保持メッセージストレージのみ無効化できます。

- [#17172](https://github.com/emqx/emqx/pull/17172) クライアントが切断直前に送信したPUBACKなどのMQTTパケットが、接続プロセスのメールボックスに保留中のアウトバウンドメッセージがある場合に失われる問題を修正しました。接続プロセスはシャットダウン前にメールボックスを正しく排出し、ソケットクローズ後もインバウンドパケットを処理します。

- [#17175](https://github.com/emqx/emqx/pull/17175) Streamsから配信されたメッセージに、ストリームサブスクリプションのSubscription Identifierなどのサブスクリプションオプションが適用されない問題を修正しました。

- [#17353](https://github.com/emqx/emqx/pull/17353) `socket` TCPバックエンドで、クライアント接続が繰り返し送信輻輳した際にアウトバウンドMQTTパケットが誤った順序で送信される可能性がある問題を修正しました。このシナリオは実際には非常に稀です。

- [#17383](https://github.com/emqx/emqx/pull/17383) セッション引き継ぎ後、ダッシュボードとREST APIで反映されるチャネル情報（`mqueue_len`、`inflight_cnt`）が、次の15秒統計更新を待たずに引き継ぎリプレイ完了直後に即時更新されるようになりました。

#### ルールエンジン

- [#16699](https://github.com/emqx/emqx/pull/16699) 以前は特定のレースコンディションで以下のような長く難解なログが出力されていました：

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

  現在は問題のデバッグに役立つより意味のある情報を出力します。

- [#16780](https://github.com/emqx/emqx/pull/16780) 認可ソース検証で、`type` フィールドが欠落したリクエストが内部エラーを引き起こす問題を修正しました。

  現在はこの場合に明確な `BAD_REQUEST` 検証エラーを返します。

- [#16796](https://github.com/emqx/emqx/pull/16796) コネクターアクションでの複数行SQL文の処理を修正しました。

- [#17211](https://github.com/emqx/emqx/pull/17211) ドキュメントに記載されていたが実際には存在しなかった `$events/client/connack` ルールイベントに `connected_at` フィールドを追加しました。

#### データ統合

- [#16936](https://github.com/emqx/emqx/pull/16936) 集約モードのAzure Blob Storageアクションのヘルスチェックが、コンテナ内に多数のブロブがある場合にタイムアウトする問題を修正しました。

- [#16955](https://github.com/emqx/emqx/pull/16955) Kafkaプロデューサーアクションの誤ったヘルスチェック警告ログを排除しました。

  Kafkaプロデューサーが長時間アイドルするとKafkaが接続を切断する場合があり（通常10分）、そのタイミングでヘルスチェックが行われると「not_all_kafka_partitions_connected」という誤警告が発生していました。

- [#16972](https://github.com/emqx/emqx/pull/16972) HTTPおよびGCP PubSubアクションで、`closing` 理由の一時的な接続エラーを回復可能なエラーとして扱うよう修正し、ログノイズを低減しました。

- [#17001](https://github.com/emqx/emqx/pull/17001) リモートブローカーでMessage Queue（mq）機能が有効な場合に、MQTTソースが `$queue/` サブスクリプションからメッセージを受信できない問題を修正しました。

  原因はMQメッセージ配信時にMQTT v5のSubscription-IdentifierプロパティがPUBLISHパケットに含まれておらず、MQTTブリッジイングレスがキューサブスクリプションのメッセージルーティングに依存していたためです。

- [#17068](https://github.com/emqx/emqx/pull/17068) `ssl.verify` が `verify_none` で証明書ファイルパスが空の場合のEMQX Tables TLSコネクター起動問題を修正し、Rust NIF TLS検証の伝播をコネクター設定に合わせました。

- [#17084](https://github.com/emqx/emqx/pull/17084) MQTTソースで、`clean_start = false` のコネクターがセッションにメッセージがあるブローカーに再接続した際に、メッセージがルールアクションをトリガーしなかった問題を修正しました。

- [#17111](https://github.com/emqx/emqx/pull/17111) PostgreSQLコネクターのプリペアドステートメント無効モードでのクエリ実行を修正しました。以前は同時クエリが混在しエラーを引き起こしていました。

- [#17113](https://github.com/emqx/emqx/pull/17113) RocketMQコネクターの分離を修正しました。設定ミスや到達不能なRocketMQコネクターが同一ノード上の他のRocketMQコネクターを不安定化させる問題を解消しました。以前は到達不能なブローカーのコネクターが共有クライアントスーパーバイザーを最大60秒停止させ、兄弟コネクターが `resource_health_check_timed_out` でフラップし、ダッシュボード操作がハングしていました。

  デフォルトのTCP/TLS接続タイムアウトも60秒から10秒に短縮され、誤設定サーバーが速やかに失敗として検出されるようになりました。

- [#17180](https://github.com/emqx/emqx/pull/17180) 高負荷時にMongoDBプロセスへのタイムアウト呼び出しが回復不能エラーと解釈され再試行されない問題を修正しました。現在はそのようなイベントでメッセージが再試行されます。

- [#17216](https://github.com/emqx/emqx/pull/17216) Timescale/PostgreSQLアクションで、引用符付きJSON数値文字列が `FLOAT` カラムにマッピングされた際にデータベース接続プロセスがクラッシュするのを防ぎ、構造化された不正パラメーターエラーを報告するよう修正しました。

- [#17250](https://github.com/emqx/emqx/pull/17250) Redis Sentinelコネクターで、RedisデータノードとSentinelノードの認証設定を分離してサポートするよう修正しました。

- [#17293](https://github.com/emqx/emqx/pull/17293) Parquetファイル書き込み時に、必須キーを含むオブジェクトの値が `undefined` または `null` の場合にエラーを発生させず破損ファイルを書き込んでしまう問題を修正しました。

- [#17303](https://github.com/emqx/emqx/pull/17303) Kafkaクライアントライブラリをアップグレードしました：`brod` を4.5.2から4.5.4へ、`wolff` を4.1.9から4.1.10へ。

  主な修正点：

  - `brod`：Kafka接続再認証時のレースコンディションを修正（`kafka_protocol` 4.3.4）。
  - `wolff`：高メモリ負荷制御（`drop_if_highmem`）下で、プロデューサーがインフライトデータ不足にならないよう最小バッファ予約を維持し、予約を超えるバイトのみドロップ。

- [#17343](https://github.com/emqx/emqx/pull/17343) クラスター設定の複製バグを修正しました。`file` タイプの認可ソースを含むデータバックアップのインポートや `emqx ctl conf load` / `PUT /api/v5/configs` でのHOCON設定読み込み時に、ピアノードが `cluster_rpc_apply_failed` / `failed_to_read_acl_file` エラーで遅延する問題です。

  インポーターはACLファイルをローカルに書き込み、インラインの `rules` を `path` に置き換えてクラスターに配布していました。ピアノードはそのファイルを持たず適用できません。現在はインラインの `rules` を保持し、各ピアが複製された内容から自身でACLファイルを書き込みます。

- [#17347](https://github.com/emqx/emqx/pull/17347) RocketMQクライアント依存関係を `v0.7.2` にアップグレードし、非同期プロデューサーリクエストのメモリ増加問題を修正しました。

- [#17439](https://github.com/emqx/emqx/pull/17439) ストレージアカウントに多数のコンテナがある場合にAzure Blob Storageコネクターのヘルスチェックがタイムアウトまたは大きな帯域コストを発生させる問題を修正しました。#16935の補完修正です。

- [#17450](https://github.com/emqx/emqx/pull/17450) `/prometheus/data_integration` Prometheusエンドポイントで `mode=node` 使用時に500ステータスを返す問題を修正しました。この問題はActionsとConnectorsの設定が手動で編集され不整合がある場合に発生し、存在しないコネクターを持つアクションがあるときに起きます。

#### クラスター

- [#17132](https://github.com/emqx/emqx/pull/17132) 複製ノードでトピックメトリクスの追加・削除が失敗し、`cluster_rpc_apply_failed` アラームが発生しクラスターRPC複製が停止する問題を修正しました。重複追加や欠落削除はイニシエーター側で拒否され、複製側は冪等的に適用されます。

- [#17182](https://github.com/emqx/emqx/pull/17182) emqx-OTPを27.3.4.2-8に更新しました。

  この変更がないと、EMQX起動時にMriaアプリの起動がクラスター未接続で停止することがあります。

- [#17214](https://github.com/emqx/emqx/pull/17214) クラスターリンクのメッセージ転送MQTTクライアントの切断イベントにおける難解なエラーレベルログを削除し、トラブルシューティングに十分な文脈を持つユーザーフレンドリーなメッセージに置き換えました。以下のようなエラーは今後表示されません：

  ```
  2026-05-06T03:00:48.738654+00:00 [error] [PoolWorker] unexpected info: {disconnected,141,#{}}
  ```

- [#17218](https://github.com/emqx/emqx/pull/17218) `bin/emqx` と `bin/emqx_ctl` の呼び出しが稼働中ブローカーの `nodeup`/`nodedown` イベントをトリガーし、誤解を招く `cm_registry_node_down` 警告をログに出す問題を回避しました。これらスクリプトが起動する一時的なヘルパーノードは隠しErlangノードとして登録されます。

- [#17269](https://github.com/emqx/emqx/pull/17269) ネットワークパーティション後のクラスター回復を改善しました。

  - 以前は複製ノードに接続されたクライアントの一部がグローバルレジストリから失われ、引き継ぎ時の不整合やダッシュボードの誤表示を招いていました。

    この修正で、ネットワークパーティション回復時に既存クライアントを再登録するバックグラウンドプロセスを追加し、グローバルレジストリ再構築中に「Broker is recovering after a network partition」という新しいアラームを発生させます。

  - 重複するネットワークパーティションを自動回復する新しいクラスター自動修復アルゴリズムを導入しました。

- [#17342](https://github.com/emqx/emqx/pull/17342) エクスポートされた `cluster.hocon` に部分的な `node` セクションが含まれる場合に、クラスター設定インポートが「required_field: node.cookie」スキーマチェックエラーで失敗する問題を修正しました。読み取り専用ルート（`node`、`rpc`）はデータインポート対象外のため、インポート前に削除し、実行中ノードの値を検証に使用します。

- [#17348](https://github.com/emqx/emqx/pull/17348) クラスター化されたノード間で実効的に同じ設定にもかかわらず、生の設定表現が異なる場合に発生する騒音的で誤解を招く `emqx ctl conf cluster_sync status` 診断を修正しました。

  コマンドは生の表現差分で実効設定に影響しないものを抑制し、一方で実効設定が不整合な場合は警告を維持します。また、生の設定キーが一方のノードにのみ存在し他方にない場合のクラッシュも回避します。

  また、アクション、ソース、ブリッジ、ルールメタデータの `created_at` と `last_modified_at` のタイムスタンプのみの差分も無視します。データインポートや起動時の設定読み込みで一部ノードのみ生成日時が更新される場合があります。

- [#17349](https://github.com/emqx/emqx/pull/17349) 応答しないターゲットクラスターへのルート複製が停滞した状況でのクラスターリンクの応答性を改善しました。これにより、そのようなクラスターリンクの削除がやや早く完了します。

- [#17382](https://github.com/emqx/emqx/pull/17382) ネットワークパーティション発生時にグローバルチャネルレジストリが破損する問題を修正しました。

- [#17424](https://github.com/emqx/emqx/pull/17424) ネットワークパーティション後のMnesia自動修復で、同一クライアントIDの重複または古いグローバルセッションレジストリエントリが残るリークを修正しました。

  廃棄および引き継ぎキックRPCハンドラーは、対象プロセスが生存しない場合にレジストリ行を削除し、接続パスの登録スロットルはトゥームストーン行（ローカルチャネル状態なし）を認識して回収し、同じクライアントIDの新規接続を無期限にブロックしないようにしました。

- [#17432](https://github.com/emqx/emqx/pull/17432) 同時のクラスターリンクAPIリクエストが成功または未検出のいずれかを返すべきところで一般的なエラー応答を返す問題を修正しました。

- [#17469](https://github.com/emqx/emqx/pull/17469) アクティブなクラスターリンクの有効化または無効化時に以下のような警告が出る問題を修正しました。

  ```
  [warning] tag: RESOURCE, msg: handle_resource_metrics_failed, reason: {badkey, matched}, event: matched, ...
  ```

#### アクセス制御

- [#16805](https://github.com/emqx/emqx/pull/16805) 動的ACL判定のために認可フック結果が認可キャッシュ保存をオプトアウトできる機能を追加しました。

- [#17045](https://github.com/emqx/emqx/pull/17045) パスワードなしのCONNECTパケットでパスワードベース認証バックエンドが接続を即時拒否せず、認証チェーンを継続するよう修正しました。

  以前はパスワードなしで接続すると、チェーン内の最初のパスワードベース認証器（組み込みDB、MySQL、PostgreSQL、MongoDB、Redis、LDAP）がエラーを返し、後続の認証器が試行されませんでした。

- [#17064](https://github.com/emqx/emqx/pull/17064) `/authentication/:id/users` RESTエンドポイントの認可ギャップを修正し、ネームスペース管理者が `ns` クエリパラメーターや `namespace` ボディフィールドを省略してグローバルまたは他テナントのネームスペースのユーザーを一覧・作成できないようにしました。非グローバルネームスペースの認証ユーザーは `is_superuser` に設定できず、そのようなユーザーの作成・更新リクエストは拒否され、テナントMQTTクライアントに対して明示的なACLルールが常に適用されます。

- [#17100](https://github.com/emqx/emqx/pull/17100) OIDC SSOログインで、IDプロバイダーが `+json` 構造化シンタックスサフィックスを持つJWKSレスポンス（例：`application/jwk-set+json; charset=utf-8`）を返した際に発生する `provider_not_ready` エラーを修正しました。これらのレスポンスは有効なJWKSコンテンツとして受け入れられます。

- [#17122](https://github.com/emqx/emqx/pull/17122) ダッシュボードのRBACチェックを修正し、URLエンコードされたユーザー名（メールアドレスなど）を持つSSOユーザーのビューアーによる自己サービスMFA無効化リクエストが正しく動作するようにしました（`force_mfa` 無効時）。

- [#17140](https://github.com/emqx/emqx/pull/17140) HTTP経由で取得した証明書失効リスト（CRL）がDERエンコード形式（`Content-Type: application/pkix-crl`、RFC 5280 §5準拠）で返された場合にEMQXが無音で失敗する問題を修正しました。

  以前はPEMエンコードのみをデコードし、DERボディはゼロCRLとして扱いキャッシュされていました。そのため、`enable_crl_check = true` のリスナーでのTLSハンドシェイクが `bad_crls, no_relevant_crls` エラーで失敗し、原因を示すログがありませんでした。

  現在はPEMとDERの両方をデコードし、どちらでもない場合はURL付きの警告ログを出して設定ミスを可視化します。

- [#17171](https://github.com/emqx/emqx/pull/17171) ネームスペース管理者が自身のアカウントに対してMFAの有効化・無効化を行えないRBAC問題を修正しました。

  ネームスペース管理者は他のダッシュボードユーザーのMFA設定管理は引き続き制限されます。

- [#17177](https://github.com/emqx/emqx/pull/17177) ダッシュボードで作成されるREST APIキーは、APIキー名から派生するのではなくランダムに生成されるようになりました。

- [#17223](https://github.com/emqx/emqx/pull/17223) TCPパススループロキシ（例：GCP TCP Proxy NLB、AWS NLB）をSSLリスナーの前に配置した場合にクライアント証明書が欠落する問題を修正しました。TLSハンドシェイクは成功しクライアント証明書は存在していましたが、認証やルールイベントに露出されていませんでした。クライアント証明書（CN、subject、完全なPEM）に依存する関数、ACLルール、認証バックエンドはこの配置でも正しく動作します。

- [#17330](https://github.com/emqx/emqx/pull/17330) `proxy_protocol` 有効なTCPおよびSSLリスナーのPROXY Protocol v2 TLVパーサーを強化しました。以前は宣言された長さがバッファを超過するTLVがあると、パーサーが無音でTLVストリームを切り詰め、末尾のフィールドを破棄していました。現在は厳格に処理し、不正なTLVストリームは接続拒否と警告ログ出力で対応します。

- [#17428](https://github.com/emqx/emqx/pull/17428) プロバイダーの `.well-known/openid-configuration` レスポンスに `Cache-Control` ヘッダー（例：`max-age=0`、Kanidmで観測）が含まれる場合にEMQXがOIDCプロバイダー検出を完了できずクラッシュする問題を修正しました。クラッシュによりOIDCスーパーバイザーが再起動予算を使い果たし、設定再保存なしにSSOが回復不能になる問題でした。キャッシュコントロールパーサーはこれらの値に寛容になり、ワーカーは不正な有効期限でハードクラッシュせず、スーパーバイザーは1分間に複数回の再起動を許容し、一時的な障害をクリーンに再試行します。

#### ゲートウェイ

- [#17141](https://github.com/emqx/emqx/pull/17141) CoAP接続モードのトークン引き継ぎを修正し、再接続するUDP/DTLSクライアントが有効なトークンで再開でき、無効なトークン/クライアントID組み合わせは拒否されるようにしました。また、CoAP引き継ぎ接続フック実行前に必要な接続情報フィールドが存在することを保証しました。

- [#17258](https://github.com/emqx/emqx/pull/17258) MQTT-SNゲートウェイで、同一セッションに対して2回目のCONNECTパケットを送信した接続済みクライアントが接続プロセスをクラッシュさせる問題を修正しました。ゲートウェイは現在、DISCONNECTで応答しセッションを正常に閉じます。

- [#17287](https://github.com/emqx/emqx/pull/17287) MQTT-SNクライアントのクラッシュを修正しました。接続設定中の `DISCONNECT`、Willハンドシェイク完了前の `REGISTER`、Willトピック未設定時の `WILLMSGUPD` など、予期しない状態で受信したパケットによるものです。

- [#17419](https://github.com/emqx/emqx/pull/17419) CoAPゲートウェイのオブザーブ通知が `gateway.coap.notify_type` 設定を尊重するよう修正しました。

  オブザーブ通知は現在、セッションごとに1つの確認応答可能なインフライトウィンドウと、すべてのオブザーブトークンで共有される固定長100エントリの保留キューを使用します。確認応答可能な通知がインフライト中は、後続の通知はキューに蓄積され、キューが満杯になると最も古い通知が破棄され、`delivery.dropped.queue_full` がインクリメントされ、抑制された警告がログに出ます。

  オブザーブ関係のキャンセル時には、観測中のトピック/フィルターおよびオブザーブトークンに対応する保留通知も削除され、ワイルドカードオブザーブフィルターを含め、クライアントがオブザーブをキャンセルした後に通知が配信されることはありません。

#### オブザーバビリティ

- [#16842](https://github.com/emqx/emqx/pull/16842) プラグイン設定取得時にピアノードが設定を持たない場合の騒音的な警告ログを減らしました。

  以前はノード起動時にピアからプラグイン設定を取得しようとして、すべてのピアが設定を持たない場合でも警告をログに出していました。現在はこの無害なケースはデバッグレベルで記録し、真のエラー（RPC失敗、タイムアウト）のみ警告として残します。

- [#16843](https://github.com/emqx/emqx/pull/16843) HTTPヘッダーとクエリ文字列パラメーターがプラグインAPIハンドラーに正しく渡されず、プラグインが空のヘッダーや欠落したクエリパラメーターを受け取っていた問題を修正しました。

- [#16863](https://github.com/emqx/emqx/pull/16863) 既に期限切れのリクエストに対する非同期応答を受信した場合に警告ログを追加しました。

- [#16868](https://github.com/emqx/emqx/pull/16868) REST API認証エラーメッセージを改善し、プログラムクライアントがベアラートークンの繰り返しログインではなくAPIキー（Basic認証）を使用するよう案内します。エラー応答に `api_key.bootstrap_file` 設定オプションと永続APIキー作成用の `POST /api_key` エンドポイントを記載しています。

- [#16879](https://github.com/emqx/emqx/pull/16879) 監査ログDBキャッシュサイズの主要設定キーとして `log.audit.cache_size` を追加し、互換性維持のため `log.audit.max_filter_size` も残しました。

- [#16890](https://github.com/emqx/emqx/pull/16890) ExHookで再接続の成功時に同じサーバー名が重複してランタイムリストに追加され、コールバックが繰り返しディスパッチされる問題を修正しました。

- [#16939](https://github.com/emqx/emqx/pull/16939) 組み込みデータベース認証器が、デフォルトのブートストラップファイルパスが設定されているがファイルが存在しない場合に警告ログを出さないよう修正しました。

- [#16956](https://github.com/emqx/emqx/pull/16956) クライアント接続終了時のログレベルを、理由が `emsgsize`（受信パケットが `mqtt.max_packet_size` 超過）の場合に情報レベルから警告レベルに変更しました。

- [#17002](https://github.com/emqx/emqx/pull/17002) `minirest` ライブラリをバージョン1.4.12に更新しました。このバージョンは、EMQX APIが `204 No Content` ステータスラインで不正な `content-length` ヘッダーを出力するバグを修正しています。

- [#17024](https://github.com/emqx/emqx/pull/17024) ダッシュボードHTTPリスナーは、バインドアドレスがIPv6の場合に自動的にIPv6を使用するようになり、`inet6 = true` の明示設定が不要になりました。

- [#17054](https://github.com/emqx/emqx/pull/17054) `GET /api/v5/configs?key=...` が `Accept: application/json` 設定時に不完全なデータを返す問題を修正しました。

  以前はJSON応答が `key` クエリパラメーターを無視し、`multi_tenancy` などのキーを含まない固定のルート設定サブセットを返していました。現在はJSON応答もHOCON（text/plain）応答と一貫して `key` パラメーターを尊重します。

- [#17118](https://github.com/emqx/emqx/pull/17118) マルチテナンシーリストエンドポイント（`/mt/ns_list`、`/mt/ns_list_details`、`/mt/managed_ns_list`、`/mt/managed_ns_list_details`、`/mt/ns/{ns}/client_list`）のページネーションを改善しました：

  - RFC 8288準拠の `Link: <?...>; rel="next"` レスポンスヘッダーを追加。次ページがある場合はクエリのみのURIリファレンスを含み、ない場合は現在のレスポンスが最終ページであることを示します。これにより、ページが完全（`len(results) == limit`）でも追加リクエストなしに「データなし」と区別可能になります。
  - 既存の排他的カーソル（`last_ns`、`last_clientid`）に加え、包括的キーセットカーソル（`first_ns`、`first_clientid`）を追加。包括的カーソルは正確一致検索（例：`?first_ns=foo&limit=1`）をサポートし、ページネーション中にLinkヘッダーで維持されます。両方のカーソルを同時に指定するとHTTP 400を返します。

- [#17134](https://github.com/emqx/emqx/pull/17134) 6.2.0以前に作成されたクライアントIDおよびユーザー名の正規表現禁止リストAPIで `invalid json term` エラーが返される問題を修正しました。古いリリースからデータベースに保持されていたコンパイル済み正規表現を、レスポンスシリアライズ時に元のパターン文字列に戻すようにしました。

- [#17227](https://github.com/emqx/emqx/pull/17227) クラスター設定ファイル保存エラーでファイル名と原因を明示するようにしました。

  `cluster.hocon`（またはそのディレクトリ）が読み取り専用、変更不可、または書き込み不可（例：コンテナに読み取り専用でマウント）である場合、ダッシュボードやREST APIでの設定変更は以前は不透明なHTTP 400を返し、ファイル名を示さないbadmatchクラッシュをログに出していました。

  現在は：

  - 実際のファイルパスと原因（`eacces`、`eperm`、`ebusy`など）を含む `failed_to_save_conf_file` ログを出し、運用者側の一般的な原因を示すヒントも付加。
  - ファイル名と原因を含む構造化HTTP 400ボディを返し、ダッシュボード上で原因が容易に把握可能。

  以前は一時ファイル書き込み失敗時（例：読み取り専用ディレクトリ）にAPIがHTTP 200を返していましたが、現在は正しく失敗を報告します。

- [#17246](https://github.com/emqx/emqx/pull/17246) `jose` ライブラリを1.11.10から1.11.12にアップグレードし、新しいOTPリリース向けのECおよびEdDSAキー修正を取り込みました。

- [#17247](https://github.com/emqx/emqx/pull/17247) プラグインのREST APIコールバックがクラッシュまたはタイムアウトした場合、ブローカーは失敗したAPIメソッドとパス、設定されたタイムアウトをログに記録し、混在トラフィックログで問題の呼び出しを特定可能にしました。タイムアウトは警告（エラーではなく）としてログ出力され、正当な長時間処理が必要な場合に設定を上げるべき `plugins.api_endpoint.timeout` キーのヒントを含みます。

- [#17254](https://github.com/emqx/emqx/pull/17254) コンテナ内のメモリ使用報告を改善しました。ブローカーはcgroup v2、cgroup v1、ホストの `/proc/meminfo` の中で最も制約の厳しいメモリ読み取り値を選択します（ゼロでない最小合計値が勝ち、使用率が大きい方が優先）。以前はcgroup制限が厳しいコンテナでホスト視点が70%以上、cgroup制限は10%未満など誤解を招くことがありました。過負荷保護閾値と `Memory used` メトリクスは実際にプロセスを制約する制限を反映します。

- [#17319](https://github.com/emqx/emqx/pull/17319) `GET /api/v5/schemas/{hotconf,actions,connectors}` のレスポンスに `Content-Type: application/json` を返すようにしました。以前はレスポンスボディは有効なJSONでしたがヘッダーが `text/plain; charset=utf-8` で、コンテンツタイプで振り分けるクライアントが動作しませんでした。

- [#17406](https://github.com/emqx/emqx/pull/17406) ネームスペース管理者によるトレースでキャプチャされるイベントを、その管理者のネームスペースに制限しました。トピック、IPアドレス、クライアントIDタイプのトレースが対象です。ルールIDタイプのトレースは既にこの動作でした。

- [#17473](https://github.com/emqx/emqx/pull/17473) プラグインのErlangアプリケーションが他の実行中アプリに依存しているため停止できない場合のログレベルを警告から情報に下げました。プラグインアンロード時の予期される非対応状態であり警告を発生させません。

#### プラグイン

- [#16904](https://github.com/emqx/emqx/pull/16904) 同時に同一プラグインの複数バージョンを有効化または起動できないようにしました。新しいバージョンを有効化すると、古いバージョンは自動的に無効化され、管理APIは別バージョンがアクティブな状態で成功を返すのではなく明確なエラーを返します。

#### デプロイメント

- [#16901](https://github.com/emqx/emqx/pull/16901) RHEL 9.6 LTS向けRPMパッケージのOpenSSL依存関係を修正しました。RHEL 9.7以降は `openssl >= 3.5.1`、それ以前のRHEL 9は `openssl >= 3.0.7` に固定しました。

- [#17311](https://github.com/emqx/emqx/pull/17311) コンテナのホスト名が解決できない場合のDocker起動を修正しました。エントリポイントはノード名自動生成前にインターフェイスのIPアドレスにフォールバックし、ノードホストが特定できなければ明確なエラーで失敗します。

- [#17369](https://github.com/emqx/emqx/pull/17369) ダッシュボードリスナーのデフォルト設定（`http.bind` とプレースホルダーのHTTPS `ssl_options`）をユーザー編集可能な `etc/emqx.conf` から配布済みの `etc/base.hocon` に移動しました。以前はハードコードされた `emqx.conf` ブロックが再起動時にデフォルト自己署名証明書のランタイム更新を静かに元に戻していました。ダッシュボード、REST API、`emqx_acme` プラグインの自動HTTPS設定によるランタイム更新は再起動後も正しく保持されます。

- [#17504](https://github.com/emqx/emqx/pull/17504) コマンドラインが端末幅より長い場合に `bin/emqx` が稼働中ノードを検出できない問題を修正しました。プロセス検出呼び出しを `ps -ef` から `ps -efww` に変更し、長い `-root <path>` 引数の切り捨てを防止し、稼働中のEMQXプロセスを確実に検出します。

## 6.1.1

*リリース日: 2026-02-27*

EMQX 6.1.1にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化

#### コアMQTT機能

- [#16637](https://github.com/emqx/emqx/pull/16637) セッション引き継ぎ時の保持メッセージ配信を改善しました。以前はワイルドカードサブスクリプションからの保持メッセージ配信中にセッションが引き継がれるとプロセスが再起動し、重複メッセージが発生していました。EMQXは前セッションの最後に確定したメッセージから配信を再開し、重複を大幅に削減します。

#### Durable Storage

- [#16704](https://github.com/emqx/emqx/pull/16704) RocksDBストレージシャードのディスクスペース事前割当を最適化しました。以前はDurable Storageの各シャードが大量のディスクスペースを事前割当しており、特にデフォルトの16シャード構成でストレージ消費が大きかったです。EMQXは積極的な事前割当を抑制し、Durable Storageデータベースの初期ディスクフットプリントを削減します。

#### メッセージキューとストリーム

- [#16551](https://github.com/emqx/emqx/pull/16551), [#16714](https://github.com/emqx/emqx/pull/16714) メッセージストリームとメッセージキューのサブスクリプションインターフェースを改良しました。

  - **名前付きストリーム:** ユーザーはサブスクライブ時に `$stream` プレフィックスを使用し、名前を指定する必要があります。構文は `SUBSCRIBE $stream/<name>/<topic_filter>` または既存ストリームの場合は `SUBSCRIBE $stream/<name>` です。消費開始位置はユーザーサブスクリプションプロパティ `stream-offset` で定義します。
  - **名前付きキュー:** 同様に、メッセージキューは `$queue` プレフィックスを使用します。サブスクリプションは名前を指定し、構文は `SUBSCRIBE $queue/<name>/<topic_filter>` または既存キューの場合は `SUBSCRIBE $queue/<name>` です。
  - **命名規則:** 名前は英数字、アンダースコア、ハイフン、ドットに制限されます。既存の名前なしエンティティは自動的にトピックフィルターを名前として採用し（先頭に `/` を付加）ます。
  - **互換性:** 旧インターフェース `$q`（v6.0.0）および `$s`（v6.1.0）は非推奨ですが互換性のため残っています。メッセージキューが有効な場合、標準共有サブスクリプションに `$queue` プレフィックスは使用できません。

- [#16820](https://github.com/emqx/emqx/pull/16820) メッセージキューとメッセージストリーム管理APIに短縮APIパスエイリアス `/queues/*` と `/streams/*` を追加しました。

  以前の `/message_queues/*` と `/message_streams/*` パスは後方互換性のため残っていますが、APIドキュメントには表示されなくなりました。

#### ゲートウェイ

- [#16719](https://github.com/emqx/emqx/pull/16719) CoAPおよびLwM2Mゲートウェイにブロック転送（Block-Wise Transfer）を追加しました。

  - `enable`、`max_block_size`、`max_body_size`、`exchange_lifetime` のブロック転送設定を追加。
  - 大きなブロック転送メッセージに対応する `POST /gateways/coap/clients/:clientid/request` とLwM2Mダウンリンク処理を改善。

- [#16736](https://github.com/emqx/emqx/pull/16736) <!-- ported from PRs #16220, #16596, #16609, #16619, #16627, #16655 -->JT/T 808ゲートウェイの機能とプロトコルサポートを強化しました。

  - `jt808.frame.parse_unknown_message` オプションを追加し、JT808ゲートウェイが不明メッセージを透過的に転送可能に。
  - JT/T 808プロトコル2019年版を追加。
  - JT/T 808ゲートウェイにGBK文字エンコーディングを追加。

    JT/T 808プロトコルはSTRING型フィールドにGBKエンコーディングを指定しています。新しい `frame.string_encoding` 設定を追加：

    - `utf8`（デフォルト）：文字列をそのまま通過（後方互換）
    - `gbk`：デバイスからのGBK文字列をUTF-8に変換しMQTTに渡し、MQTTからのUTF-8をデバイス向けにGBKに変換

    これにより、ナンバープレート、運転手名、テキストメッセージ、地域名、クライアントパラメーターなどの文字列フィールドのアップリンク解析とダウンリンクシリアライズが影響を受けます。

    MQTTペイロードはこの設定に関係なく常にUTF-8です。

  - JT/T 808ゲートウェイのダウンリンクメッセージでカスタム `msg_sn` をサポート。

    ダウンリンクMQTTメッセージペイロードのヘッダーに `msg_sn` フィールドがある場合、ゲートウェイは自動生成のチャネルシーケンス番号の代わりにその値を使用します。これにより外部システムが特定用途のメッセージシーケンスを制御可能です。

  - JT/T 808ゲートウェイのパラメーター設定（0x8103）およびクエリ応答（0x0104）メッセージで、CANバスIDパラメーター（0x0110～0x01FF）がJSONで文字列型ではなくbase64エンコードのBYTE[8]型を使用するよう修正。

  - JT/T 808 0x0702運転手識別報告メッセージ解析を修正。

#### セキュリティ

- [#16447](https://github.com/emqx/emqx/pull/16447) 証明書管理APIに `force_delete` パラメーターを追加しました。グローバルおよびネームスペース固有の証明書エンドポイントの `DELETE` メソッドで以下をサポート：

  - `DELETE /certs/global/name/:name`
  - `DELETE /certs/ns/:ns/name/:name`

  このパラメーターが `false`（デフォルト）の場合、EMQXはすべてのネームスペースで安全性チェックを行い、リスナーや設定で証明書が参照されている場合は削除を防止します。`true` に設定するとこれらのチェックをバイパスして即時削除します。

- [#16461](https://github.com/emqx/emqx/pull/16461) TLS 1.3のステートレスセッション再開をサポートしました。EMQXはTLS 1.3のステートレスセッションチケットをサポートし、サーバー側の状態保存なしにクライアントがセキュアセッションを再開可能です。これにより高頻度のクライアント再接続時のパフォーマンスとメモリ使用が改善されます。

  **設定:**

  - **グローバルシークレット:** ノード全体でセッションチケットを暗号化するための秘密鍵シードを `node.tls_stateless_tickets_seed` に設定します。
  - **リスナー設定:** `listeners.ssl.<name>.ssl_options.session_tickets` に以下のいずれかを設定します：
    - `disabled`（デフォルト）：再開無効
    - `stateless`：ステートレスチケットによる再開を有効化
    - `stateless_with_cert`：再開を有効化し、チケットにクライアント証明書情報を含める

**重要な注意:** チケットを生成するには、空でないグローバルシードとリスナー単位の有効化の両方が必要です。リスナーが有効になっているにもかかわらずグローバルシードが存在しない場合、EMQXはエラーをログに記録し、チケットは発行されません。

#### アクセス制御

- [#16504](https://github.com/emqx/emqx/pull/16504) シングルサインオン（SSO）ユーザー作成時に、EMQXダッシュボードのユーザー名を生成するために使用するOIDCデータソースフィールド（クレーム）を指定する新しい設定オプションを追加しました。
- [#16741](https://github.com/emqx/emqx/pull/16741) <!-- ported from PRs #16625, #16639 -->SAML SSOバックエンドにおいて、署名検証の挙動を正確に制御するための`idp_signs_envelopes`および`idp_signs_assertions`オプションを導入しました。
  - メタデータからIdP証明書のフィンガープリントが正しく抽出されずにSAML署名検証が失敗する問題を解決しました。
  - 両オプションは後方互換性のためデフォルトで`false`に設定されています。SAMLレスポンスに署名するIdPを使用している場合は、明示的に`true`に設定してください。
- [#16684](https://github.com/emqx/emqx/pull/16684) `mqtt.client_attrs_init`式でクライアントパスワードの使用をサポートしました。これにより、接続フェーズでのカスタムクライアント属性初期化に関数（例：`jwt_value`）を用いてパスワードを処理できます。
- [#16730](https://github.com/emqx/emqx/pull/16730) Redis認可に対して、EMQX v4のレガシーデータスキーマをサポートする`compatibility_mode`設定を導入しました。
  - **有効化方法:** `compatibility_mode = v4`に設定します。
  - **レガシーマッピング:** `%u/%c`プレースホルダーを自動変換し、レガシーACLアクセス値（`1`, `2`, `3`）をそれぞれ`subscribe`, `publish`, `all`にマッピングします。
  - **注意:** 既存のv5構成に影響を与えないよう、このモードはデフォルトで無効になっています。

#### データ統合

- [#16511](https://github.com/emqx/emqx/pull/16511) IoTDBデータ統合でテーブルモデルをサポートし、Apache IoTDBへのより構造化されたデータ取り込みを可能にしました。
- [#16516](https://github.com/emqx/emqx/pull/16516) 集約アップロードアクション（S3、Azure Blob Storage、Snowflake、S3 Tables対応）のパフォーマンスを追跡するための2つのメトリクスを追加しました：
  - `aggregated_upload.success`: 集約配信成功時にインクリメントされます。
  - `aggregated_upload.failure`: 集約配信失敗時にインクリメントされます。
- [#16658](https://github.com/emqx/emqx/pull/16658) EMQX Tablesコネクターのデフォルト設定とエラーハンドリングを更新しました。
  - EMQX Tablesコネクターのデフォルトサーバーポートを`80`から`4001`に変更しました。
  - SSL有効化時に`cacertfile`、`certfile`、`keyfile`が設定にない場合、トラブルシューティングを支援するためにより詳細なエラーメッセージを返すように改善しました。

#### ルールエンジン

- [#16524](https://github.com/emqx/emqx/pull/16524) ルールエンジンSQLのbase64エンコード・デコード関数を強化し、パディングおよびURLセーフオプションをサポートしました。

  `base64_encode`および`base64_decode`関数は、エンコード動作を制御するオプションパラメータをサポートします：

  - **`no_padding`**: パディング文字（`=`）なしでエンコードまたはデコードします。パディングを除去したい場合や、パディングなしの文字列をデコードする際に有用です。
  - **`urlsafe`**: URLセーフなbase64エンコード／デコードを行います。`+`を`-`に、`/`を`_`に置換し、URLで安全に使用できるようにします。

  これらのオプションは単独または組み合わせて使用可能で、組み合わせ時の順序は問いません。

  **ルールSQLの例:**

  パディングなしでエンコード：

  ```sql
  SELECT base64_encode(payload, 'no_padding') as encoded FROM "t/#"
  ```

  URLセーフでエンコード：

  ```sql
  SELECT base64_encode(payload, 'urlsafe') as encoded FROM "t/#"
  ```

  両方のオプションでエンコード（パディングなし＋URLセーフ）：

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

- [#16533](https://github.com/emqx/emqx/pull/16533) Variform式に`json_value`および`jwt_value`ヘルパー関数を追加し、ドット区切りのキー経路を使ってJSONデータやJWTトークンから値を抽出可能にしました。

  - **`json_value(json_string, path)`**: JSONエンコードされたバイナリ文字列を解析し、ネストされた構造を辿って特定の値を抽出します。
    - *例:* `json_value(username, 'shop.floor')`は、username文字列内のネストされた`shop`オブジェクトから`floor`フィールドを抽出します。
  - **`jwt_value(jwt_string, path)`**: JWTトークンをデコードし、ペイロード内の特定クレーム値を取得します。
    - *例:* `jwt_value(password, 'client_attrs.unitid')`は、パスワードフィールドにあるJWTからカスタムクレーム`unitid`を抽出します。

- [#16539](https://github.com/emqx/emqx/pull/16539) `spb_decode`にSparkplug Bメトリックエイリアス追跡を追加しました。ルールエンジンの`spb_decode`関数は、Sparkplug B Birth証明書に基づきメトリックのエイリアスマッピングを自動的に追跡・解決します。

  - **動的マッピング:** デバイスまたはエッジノードが`DBIRTH`または`NBIRTH`メッセージをパブリッシュすると、EMQXは含まれるエイリアスと名前のマッピングを保存します。
  - **自動解決:** その後の`DDATA`または`NDATA`メッセージは、`spb_decode`で処理される際に保存済みマッピングを用いて元のメトリック名をペイロードに埋め込みます。
  - **制限:** フォールバックアクションの実行環境内ではメトリックマッピングは利用できません。フォールバックアクションが未デコードペイロードを再パブリッシュする場合、メトリック名フィールドは空のままになります。

- [#16581](https://github.com/emqx/emqx/pull/16581) Sparkplug Bデータ正規化のための`spb_zip_kvs`ルールSQL関数を導入しました。

  `spb_zip_kvs`は、デコード済みSparkplug Bメッセージの構造を簡素化します。この関数は、分離された`keys`と`values`配列を統合したキー・バリューマップに変換し、下流の統合処理を大幅に容易にします。

  **主な変換内容:**

  - `PropertySets`: `keys`と`values`フィールドを再帰的に「ジップ」し、元の配列は削除され統合マップに置き換えられます。
  - `PropertySetLists`: `propertyset`ラッパーを除去し、変換済みPropertySetsの配列にフラット化します。
  - `DataSets`: `columns`と`rows`を単一オブジェクトに統合し、`types`や`num_of_columns`などのメタデータフィールドは除去してクリーンな出力とします。
  - 非破壊的: その他のフィールドや値は変更しません。

  例えば、以下の入力Sparkplug Bメッセージ：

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

  `spb_zip_kvs`の出力は以下の通りです：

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

- [#16718](https://github.com/emqx/emqx/pull/16718) Swagger UIでの可読性向上のため、REST API仕様の概要と説明を分離しました。

  以前は概要と説明が混在していましたが、概要は簡潔で句読点なし、説明は詳細情報を提供する形に改善されました。

- [#16735](https://github.com/emqx/emqx/pull/16735) EMQXはプラグイン定義のHTTP APIコールバックを`/api/v5/plugin_api/{plugin}/...`パスでサポートするようになりました。

  これにより、プラグイン開発者はダッシュボードAPIサービスを通じてプラグイン固有のAPIエンドポイントを公開でき、一貫した認証およびHTTPエラー処理が可能になります。

#### オブザーバビリティ

- [#16656](https://github.com/emqx/emqx/pull/16656) `busy_port`や`long_schedule`などのシステムモニター報告にプロセスラベルを含め、トラブルシューティングを容易にしました。

- [#16744](https://github.com/emqx/emqx/pull/16744) <!-- ported from PR #16324 -->HTTP API経由でパブリッシュされたメッセージのエンドツーエンドトレーシングをサポートしました。

#### パフォーマンス

- [#16413](https://github.com/emqx/emqx/pull/16413) サブスクリプション処理のパフォーマンスを改善しました。

- [#16492](https://github.com/emqx/emqx/pull/16492) アイドル時のシステムメモリ使用量をわずかに改善しました。

- [#16757](https://github.com/emqx/emqx/pull/16757) デフォルトで`os_mon`がシステム全体のメモリ統計のみを収集するように設定し、プロセスごとのメモリスキャンのオーバーヘッドを削減しました。

### バグ修正

#### コアMQTT機能

- [#16480](https://github.com/emqx/emqx/pull/16480) ピアが接続を閉じた後にWebSocket接続がクラッシュする問題を修正しました。これは中程度の負荷下でよく観測されていました。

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

- [#16515](https://github.com/emqx/emqx/pull/16515) クライアントが広告した`Maximum-Packet-Size`を超えるブローカーメッセージを受信した際にWebSocket接続がクラッシュするバグを修正しました。

- [#16553](https://github.com/emqx/emqx/pull/16553) ディスパッチレート制限に達した場合、一部の保持メッセージが配信されずスキップされる問題を修正しました。現在は、クライアントが保持トピックを反復中にレート制限に達しても配信処理を終了せず、指数的バックオフ（最小300ms〜最大10秒）で再試行し、全メッセージ送信を保証します。

  また、リテーナのフロー制御に関する設定変更も導入しました：

  - `retainer.flow_control.batch_deliver_number`設定は非推奨となりました。
  - `retainer.flow_control.batch_read_number`は`0`（無制限バッチサイズ）をサポートしなくなりました。`0`に設定された場合はデフォルトで`1000`メッセージに設定され、大量バッチ読み込みによるシステム不安定化を防止します。

- [#16569](https://github.com/emqx/emqx/pull/16569) 高負荷時にフラッピング検出用の`emqx_flapping`プロセスがクラッシュする稀な競合状態を修正しました。

- [#16651](https://github.com/emqx/emqx/pull/16651) シャットダウン時に既に閉じられたソケットを操作して接続プロセスクラッシュが発生する稀な問題を修正しました。高負荷時に発生し、以前は`{badmatch,{ok,{sock_error,closed}...`のエラーログが記録されていました。

- [#16675](https://github.com/emqx/emqx/pull/16675) セッションのテイクオーバーや破棄時に`disconnected_at`が`connected_at`より後になるタイムスタンプ順序の問題を修正しました。

  以前は`disconnected_at`が遅れて記録され、新しいセッションの`connected_at`より後になるため、外部でのクライアントプレゼンス状態追跡が困難でした。

  現在はテイクオーバー開始時または破棄要求受信時に即座に`disconnected_at`を記録し、切断イベントが常に新しい接続時間より前に来るようにして、信頼性の高い順序付けデータを提供します。

- [#16715](https://github.com/emqx/emqx/pull/16715) 保持された`$SYS`メッセージ（例：ブローカー／ノード識別トピック）が有効期限なしで保存され、StatefulSetのローテーション後にダッシュボードに古いノードIDが残る問題を修正しました。

  新規発行される保持`$SYS`メッセージには`Message-Expiry-Interval = 3600`（1時間）が設定されます。

  既存の古い保持`$SYS`エントリは、空の保持メッセージを対象トピックにパブリッシュして手動でクリア可能です：

  ```bash
  emqx eval 'emqx:publish(emqx_message:set_flag(retain, true, emqx_message:make(emqx_sys, <<"$SYS/brokers/emqx@127.0.0.1/sysdescr">>, <<>>))).'
  ```

  コマンド内のトピックは削除したい古い`$SYS/...`トピックに置き換えてください。

- [#16731](https://github.com/emqx/emqx/pull/16731) 共有サブスクリプションが存在する場合に`emqx ctl subscriptions list`コマンドがクラッシュする問題を修正しました。以前は特定クライアントのサブスクリプション一覧取得に失敗し、出力が得られないことがありました。現在は標準および共有サブスクリプションの両方で安定して動作します。

- [#16782](https://github.com/emqx/emqx/pull/16782) MQTT v5プロトコルで無効なPUBLISHプロパティを処理する際の問題を修正しました。クライアントが`Subscription-Identifier`を含むPUBLISHパケットを送信した場合、EMQXはプロトコルエラーとして扱いクライアントを切断します。

#### ゲートウェイ

- [#16603](https://github.com/emqx/emqx/pull/16603) DTLS接続モードで動作するCoAPゲートウェイの問題を修正しました。

- [#16670](https://github.com/emqx/emqx/pull/16670) NATSゲートウェイで最大許容パブリッシュペイロードサイズを強制し、ローカルメッセージ配信（ループバック）を防ぐ`echo`オプションを正しく処理するようにしました。さらに、パブリッシュおよびサブスクライブトピックの検証を改善し、より詳細なエラーメッセージを提供します。

#### アクセス制御

- [#16423](https://github.com/emqx/emqx/pull/16423) JWT認証における`aud`（オーディエンス）クレームの検証をサポートしました。

  `verify_claims`で`aud`が設定されている場合、JWTトークンは有効な`aud`クレームを含む必要があります。検証は文字列および配列形式の両方に対応しています：

  - `aud`が文字列の場合、期待値と完全一致する必要があります。
  - `aud`が配列の場合、配列内の少なくとも1要素が期待値と一致する必要があります。
  - 空文字列または空配列は検証失敗となります。
  - `aud`クレームが欠落している場合、`verify_claims`で設定されていると検証に失敗します。

- [#16459](https://github.com/emqx/emqx/pull/16459) SCRAM認証HTTP APIの問題を修正しました。以前はユーザー作成API呼び出しで誤ったユーザーIDが返されていました。

#### データ統合

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTTソースがコネクター再接続後にメッセージ受信を停止する問題を修正しました。

  以前はMQTTソースのコネクターが接続回復後にトピックの再サブスクライブが行われず、コネクター再起動まで動作停止していました。現在は再接続時に自動的に再サブスクライブします。

- [#16542](https://github.com/emqx/emqx/pull/16542) Kafkaプロデューサー接続がKafka過負荷時に早期切断され、過剰なリトライが発生する問題を修正しました。

  プロデュースリクエストのタイムアウトはメタデータリクエストタイムアウトの少なくとも2倍、最低30秒に自動設定されるようになりました。これにより、メタデータリクエストが長引いた場合の不必要な再接続やリトライを減らします。

- [#16622](https://github.com/emqx/emqx/pull/16622) 非同期クエリモードを使用し、複数回のヘルスチェック後にコネクターが切断された場合にフォールバックアクションが2回トリガーされる問題を修正しました。

- [#16657](https://github.com/emqx/emqx/pull/16657) 古いEMQXバージョンからインポートしたデータが新バージョンとの互換性のためのスキーマ変換を受けられず失敗する設定マイグレーション問題を修正しました。

  例として、v5.10.0からv6.0.0へのMQTTコネクターの静的ClientID移行時に、クライアントIDに関連付けられた認証情報の内部表現が変わりましたが、変換処理が適用されていませんでした。この修正により、すべてのインポート設定は適切な変換器を通過し、機能的整合性が保たれます。

- [#16659](https://github.com/emqx/emqx/pull/16659) v5.10.0以前から移行したMQTTコネクターで、静的ClientID使用時にルートレベルの認証情報が無視される互換性問題を修正しました。

  以前はルートのユーザー名・パスワードが個別ClientIDエントリに渡されず、アップグレード後にリモートブローカー接続が失敗していました。

  現在はルートの認証情報が個別ClientIDのものとマージされ、後者が優先されます。

- [#16723](https://github.com/emqx/emqx/pull/16723) RabbitMQコネクター、アクション、ソースコンポーネントの自己修復問題を解決しました。基盤となる接続やチャネルプロセスが予期せず終了すると、コンポーネントが「Disconnected」状態のまま手動再起動が必要になる問題でした。

- [#16742](https://github.com/emqx/emqx/pull/16742) <!-- ported from PR #16585 -->GreptimeDBのTLS接続失敗問題を修正しました。

#### 永続ストレージ

- [#16512](https://github.com/emqx/emqx/pull/16512) 永続セッションにおける回復可能なエラー処理を改善しました。ネットワーク障害で永続ストレージイテレーター作成が失敗した場合、以前はセッション全体が切断されていましたが、現在は再試行します。

  `emqx_ds_client`コンポーネントのリトライ機構で、回復可能なエラーのリトライ回数制限問題を修正しました。

  共有サブスクリプションに関する複数の問題も修正：

  - ノード再起動後に共有サブスクリプションリーダーが起動しない問題を修正。
  - 共有サブスクリプションリーダーがリプレイ終了したストリームをクライアントに広告しなくなりました。
  - 共有サブスクリプションリーダーの状態チェックポイントトランザクションオプション設定をサポート。

- [#16614](https://github.com/emqx/emqx/pull/16614) 永続ストレージ機能の改善とバグ修正：

  - ノード間の設定不整合を改善。以前は初期永続ストレージ設定が不一致だとレプリカ収束が阻害されていましたが、シャードリーダーの設定をすべてのレプリカに複製するようにしました。

    ::: warning 注意

    この変更は**後方互換性がありません**。ローリングアップグレード中、シャードは過半数のレプリカがアップグレードされるまで停止します。過半数アップグレード後は旧バージョンへのダウングレードが不可能です。

    :::

  - 新しいイテレーターで作成されたサブスクリプションが、イテレーターのタイムスタンプと完全一致するメッセージをスキップする問題を修正。

- [#16770](https://github.com/emqx/emqx/pull/16770) テイクオーバーおよびガベージコレクション時の永続セッションの安定性を向上。

#### クラスター

- [#16393](https://github.com/emqx/emqx/pull/16393) 不安定なネットワーク環境下でのクラスターリンク経路複製の安定性を改善。

- [#16465](https://github.com/emqx/emqx/pull/16465) `gen_rpc`を`3.5.1`にアップグレード。

  以前はピアノードが到達不能時に接続タイムアウトによる長いクラッシュログが発生していましたが、新バージョンでは長いクラッシュログがなくなり、クラッシュログは読みやすいエラーログに変わりました。また、頻繁な`"failed_to_connect_server"`ログはスロットリングされます。

- [#16544](https://github.com/emqx/emqx/pull/16544) クラスターの自動クリーン処理の堅牢性を向上。初回起動時に自動クリーン機能を無効化していると、その後の設定変更で有効化されない問題を修正。

- [#16739](https://github.com/emqx/emqx/pull/16739) 全ノード同時再起動後のクラスター回復時間を改善。内蔵のMriaデータベース管理システムがトランザクション同期イベント生成用の内部テーブルの完全同期を待たなくなりました。

#### オブザーバビリティ

- [#16537](https://github.com/emqx/emqx/pull/16537) 特定の`gen_rpc`エラーメッセージで発生するフォーマッタークラッシュを修正。

  以前は`gen_rpc`が特定のエラー（例：送信タイムアウト）をログ出力するとEMQXがクラッシュしていましたが、現在は安全に処理されます。

- [#16661](https://github.com/emqx/emqx/pull/16661) 無効なトピックリクエスト処理時の`topic_metrics`および`cluster_rpc`のログを改善。

- [#16674](https://github.com/emqx/emqx/pull/16674) Erlangプロセス識別子（PID）をログ出力の構造化データフィールドとして明示的に含めるようにログシステムを更新。

- [#16699](https://github.com/emqx/emqx/pull/16699) ルールエンジンメトリクスワーカーのエラーハンドリングとログを改善。以前は競合状態で長く難解なログが出力されていましたが、現在はより意味のある情報を出力します。

#### セキュリティ

- [#16545](https://github.com/emqx/emqx/pull/16545) `node.cookie`で`#`文字を含む場合、`#`以降が無視される問題を修正。

  例：`abc#d`が設定されていると`abc`のみがクッキーとして使用されていました。

  バックスラッシュ、シングルクォート、ダブルクォート、スペースなどの問題文字は拒否するバリデーションを追加しました。

- [#16664](https://github.com/emqx/emqx/pull/16664) 存在しない管理ネームスペースに関連付けられた管理証明書ファイルのアップロードを防止するため、アップロード前にネームスペースの存在チェックを追加しました。

- [#16692](https://github.com/emqx/emqx/pull/16692) CRLキャッシュの回帰を修正。`emqx_crl_cache:evict/1`が内部URL状態を完全にクリアしていませんでした。

  削除後、同じCRL URLは次回使用時に正しく再登録され、リフレッシュタイマーが復元され、接続ごとのHTTPフェッチの繰り返しを回避します。

#### プラグイン

- [#16784](https://github.com/emqx/emqx/pull/16784) シングルノード展開でのプラグイン起動時の不要な警告を削減。

  クラスター設定同期時にローカルノードからプラグイン設定を取得しようとしなくなり、起動時の`config_not_found_on_node`警告の連続発生を回避します。

- [#16823](https://github.com/emqx/emqx/pull/16823) 事前インストール済みプラグインのダッシュボードプラグイン管理問題を修正。

  ノード起動前に`plugins/`にパッケージを展開した場合、ダッシュボードから起動してもプラグイン設定ページで`Plugin Config Not Found`が発生しなくなりました。

#### その他

- [#16620](https://github.com/emqx/emqx/pull/16620) aarch64環境でのCRC32C動的ライブラリ読み込み問題を修正。

## 6.1.0

*リリース日: 2025-12-30*

EMQX 6.1.0へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 主な新機能

EMQX 6.1.0では、MQTT Streams、強化されたネームスペース機能、新しいデータ統合、集中証明書管理を導入しています。

**MQTT Streams**

MQTT Streamsは、トピックフィルターで識別されるメッセージの永続的なコレクションで、明示的なライフサイクル管理を備えています。ストリームのトピックフィルターにマッチするメッセージは自動的に追加され、順序保証付きで複数のコンシューマーが消費可能です。クライアントは特殊なトピック形式`$s/<timestamp>/topic/filter`でサブスクライブし、特定の時点からメッセージを消費できます。

**強化されたネームスペース機能**

- ネームスペースおよびアイソレーション設定がダッシュボードでまとめて管理可能に。
- ネームスペース対応のメトリクス、認証、認可機能を拡張。
- メッセージ、セッション、データ統合操作に対するネームスペース別メトリクスをPrometheusエンドポイントで公開。
- 組み込み認証・認可バックエンドがネームスペース別ユーザーおよびルールをサポートし、マルチテナントアイソレーションを強化。
- クライアントネームスペースをマウントポイントとして使用する自動トピックアイソレーションを追加。

**新しいデータ統合**

- AWS Timestream for InfluxDBコネクター
- EMQX Tablesコネクター
- InfluxDBおよびAWS Timestreamコネクター向けInfluxDB API v3サポート
- KafkaおよびConfluent Producerコネクター向けOAuth認証
- Azure Blob StorageおよびS3アクションの集約モードでのParquetファイル対応

**証明書管理**

HTTP APIによる集中証明書管理を追加し、証明書を独立して管理し、リスナーやコネクターのSSLオプションで参照可能に。

### 改善点

#### メッセージキューとMQTTストリーム

- [#16326](https://github.com/emqx/emqx/pull/16326) MQTT Streamsを実装。

  MQTT Streamsはトピックフィルターで識別される永続的なメッセージコレクションです。
  明示的なライフサイクルを持ち、ストリームのトピックフィルターにマッチするパブリッシュメッセージは自動的にストリームに追加されます。
  ストリームは順序保証付きでメッセージを消費でき、複数回の消費も可能です。
  メッセージを消費するには、クライアントは特殊トピック`$s/<timestamp>/topic/filter`にサブスクライブします。`topic/filter`は既存のストリームを指し、タイムスタンプを指定することで特定時点からの消費が可能です。タイムスタンプはマイクロ秒単位のUnixタイムスタンプか、`earliest`または`latest`の2つの特別な値のいずれかです。

- [#16454](https://github.com/emqx/emqx/pull/16454) メッセージキューおよびMQTT Streamsで、ガベージコレクション間隔の再設定が即時適用されるように変更。以前は次回GCサイクルまで新間隔が適用されませんでした。

#### コアMQTT機能

- [#16099](https://github.com/emqx/emqx/pull/16099) 新しいルールエンジンイベント`$events/client/ping`を追加。クライアントが`PINGREQ`パケットを送信した際にトリガーされます。

#### アクセス制御

- [#16132](https://github.com/emqx/emqx/pull/16132) 証明書を集中管理するためのHTTP APIを追加。

- [#16154](https://github.com/emqx/emqx/pull/16154) リスナーおよびクライアントのSSLオプションで管理証明書ファイルを参照可能に。

- [#16266](https://github.com/emqx/emqx/pull/16266) 新しい設定`authorization.include_mountpoint`を追加。有効化すると、トピックは認可バックエンド評価前にリスナーのマウントポイントでプレフィックスされます。

- [#16272](https://github.com/emqx/emqx/pull/16272) 組み込み認可バックエンドでネームスペース別ルールを指定可能に。ネームスペースに属するMQTTクライアントは、自身のネームスペースルールのみを認可に使用します。

- [#16345](https://github.com/emqx/emqx/pull/16345) 組み込み認証バックエンドでネームスペース別ユーザーを指定可能に。ネームスペースに属するMQTTクライアントは、自身のネームスペースデータのみを認証に使用します。

#### データ統合

- [#15905](https://github.com/emqx/emqx/pull/15905) HTTPアクションで、HTTPリクエストタイムアウトを`resource_opts.request_ttl`と同じ値に設定。以前は固定の30秒でした。

- [#16169](https://github.com/emqx/emqx/pull/16169) `parquer`依存関係を更新し、Icebergの`timestamp`型をParquetファイルにエンコード可能に。

- [#16179](https://github.com/emqx/emqx/pull/16179) Azure Blob StorageおよびS3アクションの集約モードでParquetファイル書き込みをサポート。

- [#16267](https://github.com/emqx/emqx/pull/16267) AWS Timestream for InfluxDBとのデータ統合をサポート。

- [#16290](https://github.com/emqx/emqx/pull/16290) KafkaおよびConfluent ProducerコネクターでOAuth認証をサポート。

- [#16316](https://github.com/emqx/emqx/pull/16316) 複数アクションのデフォルトバッチサイズと時間を変更。以前はバッチ操作対応アクションのデフォルトが小さかったため、現在はバッチ処理がデフォルト動作です。

- [#16372](https://github.com/emqx/emqx/pull/16372) InfluxDBおよびAWS TimestreamコネクターでInfluxDB API v3をサポート。

- [#16396](https://github.com/emqx/emqx/pull/16396) EMQX Tablesとのデータ統合をサポート。

#### 永続ストレージ

- [#16136](https://github.com/emqx/emqx/pull/16136) 永続ストレージのリソース管理とパフォーマンスを改善。

  永続ストレージデータベースグループの概念を導入。メンバー間でメモリテーブルサイズやディスク使用量クォータなどのリソースを共有可能に。

  新たに以下のメトリクス（DBグループ単位）を追加：

  - `emqx_ds_disk_usage`: SSTファイルの合計サイズ
  - `emqx_ds_write_buffer_memory_usage`: RocksDBメモリテーブルサイズ
  - `emqx_ds_total_trash_size`: ゴミSSTファイルのディスク使用量

  新規グループ設定：

  - `durable_storage.db_groups.<group>.storage_quota`: SSTファイルサイズのソフトクォータ
  - `durable_storage.db_groups.<group>.write_buffer_size`: 最大メモリテーブルサイズ
  - `durable_storage.db_groups.<group>.rocksdb_nthreads_high`および`rocksdb_nthreads_low`: RocksDBスレッドプールサイズ

  クォータ超過時に発生する新しいアラーム`db_storage_quota_exceeded:<DB>`を追加。詳細はドキュメントの「ストレージクォータ」セクションを参照してください。

  セッションチェックポイントのデフォルト間隔を15秒に変更。

- [#16286](https://github.com/emqx/emqx/pull/16286) CPU負荷軽減のため永続ストレージのデフォルト設定を最適化。使用しないDBのサブスクリプションを無効化。

#### ネームスペース

- [#16211](https://github.com/emqx/emqx/pull/16211) ネームスペース別メトリクスの初期サポートを追加。

  - 受信メッセージ数（件数、バイト数）
  - 送信メッセージ数（件数、バイト数）
  - セッション数
  - データ統合（トリガーされたアクション数）
  - DBレコード数
  - 認証レコード数
  - 認可レコード数

  管理ネームスペース内のクライアントは上記ネームスペース別メトリクスを増加させるとともに、従来のグローバルメトリクスも増加させます。

  これらのメトリクスはPrometheus形式で`GET /prometheus/ns/stats`エンドポイントから取得可能。`ns=NAMESPACE`クエリパラメータを指定すると特定ネームスペースのみ、指定しない場合は全ネームスペースのデータが取得されます。ネームスペースはメトリクスのラベルとして付加されます。

- [#16314](https://github.com/emqx/emqx/pull/16314) グローバル管理者ユーザーはデフォルトで全ネームスペースのリソース（コネクター、ソース、アクション、ルール）を一覧表示可能に。CRUD操作時には`ns=NS`クエリパラメータで特定ネームスペースに絞り込み可能。グローバルネームスペースのみを表示したい場合は`ns`を省略し`only_global=true`を指定。ネームスペースリソースは`namespace`フィールドを返し、グローバルリソースは`null`となり、`"global"`というネームスペース名との区別が可能。

- [#16360](https://github.com/emqx/emqx/pull/16360) `GET /mt/ns/:ns/metrics`エンドポイントを追加し、ネームスペース別メトリクスをJSON形式で返します。

- [#16472](https://github.com/emqx/emqx/pull/16472) 新しい設定`namespace_as_mountpoint`を追加し、クライアントネームスペースを用いた自動トピックアイソレーションを有効化可能に。

  有効化すると、リスナーにマウントポイントが設定されていない場合、EMQXはクライアントのネームスペース（`client_attrs.tns`）をトピックのマウントポイントとして使用します。

  PUBLISH、SUBSCRIBE、UNSUBSCRIBE、Willメッセージのトピックに自動的にネームスペースがプレフィックスされ、クライアントへの配信時にプレフィックスは除去されます。

  リスナーに既にマウントポイントが設定されている場合、この設定は無視され、既存設定が優先されます。

#### オブザーバビリティ

- [#16135](https://github.com/emqx/emqx/pull/16135) `GET /monitor_current` HTTP APIに新たに2つのメトリクスと対応するレートを追加：`rules_matched`（マッチしたルール数）と`actions_executed`（実行されたアクション数＝成功＋失敗）。

- [#16213](https://github.com/emqx/emqx/pull/16213) MQTTクライアントIDをプロセスラベルとして追加し、クラッシュログ（最大ヒープ、強制シャットダウンエラー含む）にクライアントIDを含めてトラブルシューティングを容易に。

#### パフォーマンス

- [#16368](https://github.com/emqx/emqx/pull/16368) ランタイムシステムをErlang/OTP 27からErlang/OTP 28にアップグレード。

- [#16377](https://github.com/emqx/emqx/pull/16377) 事前割り当てメトリクスカウンター数を削減し、特に多数のネームスペースを使用するクラスターでのメモリ使用量を低減。

#### MQTT over QUIC

- [#16133](https://github.com/emqx/emqx/pull/16133) MQTT over QUICで、データグラムを用いた接続プロービングをサポート。

  クライアントがゼロ長のデータグラムパケットを送信して接続性をテスト可能に。非ゼロ長のデータグラムも送信可能ですが、EMQXは無視します。

### バグ修正

#### コアMQTT機能

- [#16344](https://github.com/emqx/emqx/pull/16344) MQTT v5接続で`request-response-information`プロパティ処理時の型不一致によるクラッシュを修正。

- [#16354](https://github.com/emqx/emqx/pull/16354) MQTT v5の`request-response-information`スキーマタイプ修正を6.0.xリリースラインにバックポート。

#### アクセス制御

- [#16308](https://github.com/emqx/emqx/pull/16308) EMQX 5.3.0未満からのアップグレード後に多要素認証（MFA）が有効化できない問題を修正。ログインユーザーデータベースの互換性問題が原因。

- [#16446](https://github.com/emqx/emqx/pull/16446) SCRAM使用時の認証メトリクスで、`Total`カウントが2回増加し、`Success`カウントが増加しない問題を修正。

#### データ統合

- [#16265](https://github.com/emqx/emqx/pull/16265) ヘルスチェックで現在のEMQXノードに割り当てられたパーティションのリーダー接続のみを検証し、不要なアイドル接続と誤警報を防止。

  以前はKafkaソースコネクターが全パーティションのリーダー接続をチェックしており、クラスター展開で未割当パーティションの接続がアイドル状態となり、Kafkaのタイムアウト（デフォルト10分）で誤警報が発生していました。

- [#16352](https://github.com/emqx/emqx/pull/16352) Apache Pulsarクライアントを2.1.2にアップグレード。Pulsarプロデューサーアクションの`batch_size`が`1`に設定されている場合、単一メッセージを単一要素バッチではなく単独でエンコードし、Key Share戦略による負荷分散を可能に。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDBコネクターのRestAPIドライバー使用時にヘルスチェックで認証情報が検証されない問題を修正。現在はヘルスチェック時にno-opクエリを送信し、誤設定を早期検出可能に。

#### メッセージキュー

- [#16270](https://github.com/emqx/emqx/pull/16270) EMQXメッセージキューコンシューマーのシャットダウン処理問題を修正。

#### クラスター

- [#16453](https://github.com/emqx/emqx/pull/16453) `gen_rpc`を`3.5.1`にアップグレード。

  以前はピアノードが到達不能時に接続タイムアウトによる長いクラッシュログが発生していましたが、新バージョンでは長いクラッシュログがなくなり、読みやすい`error`ログに変わりました。また、頻繁な`"failed_to_connect_server"`ログはスロットリングされます。

#### クラスターリンク

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのルート複製プロトコル回復シーケンスで、リモート側が再ブートストラップを必要としているにもかかわらずスキップされる問題を修正。

- [#16317](https://github.com/emqx/emqx/pull/16317) クラスターリンクのガベージコレクションロジックで、複数の独立したクラスターリンクが設定され、一部が長期間ダウンした場合に内部ルーティングテーブルから生存ルートが誤って削除される問題を修正。

#### オブザーバビリティ

- [#16417](https://github.com/emqx/emqx/pull/16417) リソース例外発生時のログ量を削減。ログはスロットリングされ、一部の大きな用語はマスクされます。

- [#16434](https://github.com/emqx/emqx/pull/16434) アラーム名のクリアが全ノードで反映されるように修正。以前はHTTP APIで強制的にアラームを無効化しても全ノードでクリアされませんでした。

#### ゲートウェイ

- [#16425](https://github.com/emqx/emqx/pull/16425) HTTP API経由でゲートウェイを作成・更新する際のエラー応答を改善。

#### その他

- [#16397](https://github.com/emqx/emqx/pull/16397) リスナー起動前にTLS証明書の検証を追加。無効な証明書設定時は早期に失敗します。

- [#16311](https://github.com/emqx/emqx/pull/16311) エラーコードの誤記`REST_FAILED`を正しい`RESET_FAILED`に修正。

## 6.0.5

*リリース日: 2026-12-04*

### 概要

EMQX Enterprise 6.0.5は、アイドルMQTT接続のメモリ使用量を削減し、永続セッションの回復を改善、旧リリースからのローリングアップグレード時のノード退避を復元します。また、ノードローカルのピン留めプラグインとUbuntu 26.04パッケージを追加しました。アップグレード前にネームスペース別シークレット、Datalayers TLS設定、およびページネーションカーソルを保存するAPIクライアントを確認してください。

### アップグレードノート

- [#20322](https://github.com/emqx/emqx/pull/20322) リスナーおよびゲートウェイのマウントポイントをチェックし、`${username}` のようなプレースホルダーに置換された値も含めて検証します。EMQXは、結果として得られるマウントポイントが無効なMQTTトピック名の場合、接続を拒否するようになりました。例えば、マウントポイントが `${username}/` の場合、ユーザー名 `user+tag@example.com` は `+` を含むため、EMQXは接続を拒否します。同様の制限は `#` にも適用されます。影響を受けるクライアントを特定するには、`connection_refused_due_to_invalid_mountpoint` 警告を確認してください。

- [#20287](https://github.com/emqx/emqx/pull/20287) ネームスペースのシークレットフィールド内の `file://` 参照を、ネームスペースの更新またはインポート前にシークレット値に置き換えます。既存の参照があると、コネクター、アクション、ソースの更新が妨げられることがあります。拒否されたリクエストはHTTP 400を返し、該当フィールド名を示します。

- [#20225](https://github.com/emqx/emqx/pull/20225) アップグレード後にクライアントリストおよびトレースログの読み取りを再起動します。`GET /clients_v2` の `cursor` と `GET /trace/{name}/log` の `position` は新しいフォーマットを使用します。アップグレード前の値を使用するとHTTP 400が返されます。`cursor` または `position` パラメータなしでリクエストを再試行してください。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#20058](https://github.com/emqx/emqx/pull/20058) Datalayersコネクターで空でないデータベース名を指定するようになりました。Arrow FlightドライバーでTLSを使用する場合は、PEM形式のCAファイルを指定し、`verify_peer` を使用してください。ドライバーは `verify_none` を拒否し、クライアント証明書、管理証明書、SNI無効化をサポートしません。デフォルトの `influxdb_v1` ドライバーは従来のTLS動作を維持します。

- [#19254](https://github.com/emqx/emqx/pull/19254) [#19294](https://github.com/emqx/emqx/pull/19294) `GET /api/v5/configs` からのプレーンテキスト設定エクスポートにグローバル管理者アカウントを使用するようになりました。マスク済みJSONエクスポートは変更ありません。ビューアーはバックアップファイルの一覧を表示できますが、ダウンロードには管理者権限が必要です。

- [#19882](https://github.com/emqx/emqx/pull/19882) ルールSQLの `jq` 関数が `env` および `$ENV` に対して空のオブジェクトを返すようになりました。プロセス環境変数を読み取るルールを更新してください。

- [#19694](https://github.com/emqx/emqx/pull/19694) [#20146](https://github.com/emqx/emqx/pull/20146) 古いHTTPまたはWebSocketサービスとの統合をチェックします。HTTPクライアントはレスポンスヘッダーとフレームの制限を強制します。REST APIは最大100個のクエリパラメータを受け付けます。受信リクエストでは、HTTPサーバーはデコード済みヘッダーが32KBを超えるHTTP/2ストリームをリセットし、HTTP/1.1ヘッダー行が100行を超える場合は431を返し、不完全なマルチパートヘッダーを2,048バイト超で拒否します。完全なマルチパートヘッダーはより大きくても構いません。

- [#20191](https://github.com/emqx/emqx/pull/20191) `plugins.install_dir` の変更はノード再起動が必要になりました。設定ファイルまたは `EMQX_PLUGINS__INSTALL_DIR` でディレクトリを設定してください。

### 強化

#### メモリ、ストレージ、スループット

- [#19247](https://github.com/emqx/emqx/pull/19247) [#19860](https://github.com/emqx/emqx/pull/19860) アイドル状態のMQTT接続は `mqtt.idle_timeout` の半分経過後にハイバネートし、3秒から15秒の範囲に制限されます。接続はレートリミッターの状態をオンデマンドで割り当て、共通設定を共有するため、レート制限が設定されている場合、接続あたり約0.5KBのメモリ節約になります。

- [#19751](https://github.com/emqx/emqx/pull/19751) [#19824](https://github.com/emqx/emqx/pull/19824) [#20223](https://github.com/emqx/emqx/pull/20223) グローバルガベージコレクションがデフォルトで15分ごとに実行されるようになりました。各スイープは作業を時間に分散し、サービス停止時に停止します。無効化するには `node.global_gc_interval = disabled` を設定し、ノードを再起動してください。

- [#19763](https://github.com/emqx/emqx/pull/19763) [#19787](https://github.com/emqx/emqx/pull/19787) 起動時のメモリ使用量を約1.5MB削減し、小さな読み取り後に過剰なソケットバッファが保持するメモリも削減しました。デフォルトのErlang分散およびクラスターRPCソケットバッファは1088KiBになりました。

- [#19556](https://github.com/emqx/emqx/pull/19556) [#20106](https://github.com/emqx/emqx/pull/20106) 高頻度のサブスクリプション変更時のSUBSCRIBEレイテンシを削減しました。レプリカントノードは切断されたクライアントをバッチでレジストリから削除し、コアノードへの往復が遅い場合でもクライアントがより早く再接続できるようにします。

- [#19624](https://github.com/emqx/emqx/pull/19624) [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) パーシステントストレージはトランザクションごとの操作数を制限し、書き込みキューが設定上限を超えると古いトランザクションを破棄できます。パーシステントセッションはトランザクション競合の追跡に使用するメモリを削減し、QoS 2パブリッシュ処理時の冗長なストレージ操作をスキップします。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのコンシューマーはリプレイ開始または再開時に保持期間外のレコードをスキップし、保存済みのアックを保持します。

#### プラグインとデプロイメント

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` を設定すると、特定のノードで事前インストール済みのプラグインバージョンを実行できます。展開済みパッケージは `plugins.install_dir` に存在している必要があります。ノードはクラスタ全体のプラグイン状態に関係なく起動時にこれを開始します。APIは `pinned` と報告し、ローカルCLIでライフサイクルを制御します。クラスタ内で異なるバージョンを実行する場合は互換性が必要です。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新しい `plugin_api` スコープが追加され、APIキーとダッシュボードユーザーにプラグインが公開するエンドポイントへのアクセスを許可します。プラグインのインストール、設定、ライフサイクル操作は引き続き `system` スコープが必要です。

- [#19931](https://github.com/emqx/emqx/pull/19931) プラグインがパブリッシュフックでメッセージの永続化を報告するための `emqx_message:mark_persisted/1` を追加しました。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04パッケージを追加しました。Debianパッケージは `procps`、`adduser`、`awk` への依存関係を宣言するようになりました。

### バグ修正

#### MQTT、セッション、ルーティング

- [#18438](https://github.com/emqx/emqx/pull/18438) [#19174](https://github.com/emqx/emqx/pull/19174) [#20103](https://github.com/emqx/emqx/pull/20103) [#20170](https://github.com/emqx/emqx/pull/20170) [#20210](https://github.com/emqx/emqx/pull/20210) MQTTパケットサイズチェックに固定ヘッダーを含めるようになり、クライアントの最大サイズと等しいサイズの送信パケットも送信されます。`parse_unit = frame` の場合、TCPおよびTLSリスナーはCONNECTボディをバッファリングする前に `mqtt.max_connect_packet_size` を強制します。CONNECT後の過大パケットは `frame_too_large` としてカウントされます。パーサーは4バイトを超えるRemaining Lengthフィールドを拒否します。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20229](https://github.com/emqx/emqx/pull/20229) サブスクライバーの最大パケットサイズを超えるメッセージの破棄後も、後続のQoS 1およびQoS 2配信が継続されます。MQTT 3.xクライアントが過大パケットを送信しても、サブスクリプションや保留中メッセージを含む永続セッションは維持されます。

- [#19511](https://github.com/emqx/emqx/pull/19511) [#20283](https://github.com/emqx/emqx/pull/20283) EMQXは同一接続上でDISCONNECT後に続くパケットや解析不能なバイトがあっても正常にDISCONNECTを完了し、余分なデータは無視します。

- [#19737](https://github.com/emqx/emqx/pull/19737) [#20056](https://github.com/emqx/emqx/pull/20056) トピックフィルターを共有するサブスクライバーへの配信で、他のサブスクライバーが離脱した場合の問題を修正しました。ルーティングスキーマv3では、共有サブスクリプショングループがクラスタを離脱したノードのメンバーを削除します。

- [#20143](https://github.com/emqx/emqx/pull/20143) [#19612](https://github.com/emqx/emqx/pull/19612) ノード再起動直後に接続するクライアントの信頼性の高いセッションテイクオーバーを復元しました。MQTT 5.0は再認証時のインメモリセッションテイクオーバー時にWill Delayルールも適用します。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#19899](https://github.com/emqx/emqx/pull/19899) レテイナーの配信およびパブリッシュレート制限のランタイム変更が即座に反映されるようになりました。遅延パブリッシュが意図的に保持されていた時間は遅いサブスクリプション統計から除外されます。

- [#19412](https://github.com/emqx/emqx/pull/19412) [#19703](https://github.com/emqx/emqx/pull/19703) [#20085](https://github.com/emqx/emqx/pull/20085) Sparkplug Bのメトリックエイリアスをトピックマウントポイントやデバイスバースメッセージ前のノードデータ受信時に修正しました。大きなバースメッセージはペイロード全体をデコードせずにエイリアスを追跡可能です。

#### パーシステントセッションとメッセージキュー

- [#19304](https://github.com/emqx/emqx/pull/19304) ネットワーク分断時のパーシステントセッションのテイクオーバー、終了、期限切れを修正しました。期限切れタイマーは再試行し、セッション所有権を尊重します。切断されたセッションは正しい `awaiting_rel_cnt` を報告します。パーシステントストレージはスラブ破棄後に再起動不要でディスクスペースを解放します。

- [#19572](https://github.com/emqx/emqx/pull/19572) [#19621](https://github.com/emqx/emqx/pull/19621) [#19652](https://github.com/emqx/emqx/pull/19652) パーシステントセッションはコミットタイムアウトや非同期チェックポイント失敗から回復します。チェックポイントタイマーはセッション間で負荷を分散します。

- [#19211](https://github.com/emqx/emqx/pull/19211) [#19259](https://github.com/emqx/emqx/pull/19259) [#19264](https://github.com/emqx/emqx/pull/19264) 最終値キューおよびカウント・サイズ制限付きキューの期限切れレコードのガベージコレクションを修正しました。コンシューマーは再起動後に配信を再開し、ストレージサブスクリプション復元中に到着したアックを受け入れます。

- [#19753](https://github.com/emqx/emqx/pull/19753) [#19943](https://github.com/emqx/emqx/pull/19943) オフラインのパーシステントセッションをREST APIでキックできなかった問題を修正しました。パーシステントストレージのトランザクションリーダー停止時の過剰なログも削減しました。

#### リスナー、ゲートウェイ、クラスターリンク

- [#19581](https://github.com/emqx/emqx/pull/19581) [#20285](https://github.com/emqx/emqx/pull/20285) 6.0.0～6.0.3を含む古いノードからのローリングアップグレード時のノード退避を復元しました。退避後にエビクションエージェントが保持するセッションのキックや置換でクラッシュレポートが出なくなりました。

- [#19556](https://github.com/emqx/emqx/pull/19556) 一時的な障害後のetcdクラスター検出を修正しました。ノードはバックオフ付きで再接続し、再登録します。

- [#19190](https://github.com/emqx/emqx/pull/19190) [#19600](https://github.com/emqx/emqx/pull/19600) ソケットバックエンドを使用するTCPリスナーはリスニングソケットに受信・送信バッファサイズと `nodelay` を適用します。リスナーシャットダウンカウンターは早期クローズとアクセスルール拒否を区別します。IPv6専用オプション、ソケットチューニング、PROXYプロトコルヘッダー処理を修正しました。TLS終端プロキシ背後のリスナーは、PROXY v2ヘッダーで提供されたクライアント証明書情報を使用します。

- [#19632](https://github.com/emqx/emqx/pull/19632) [#19674](https://github.com/emqx/emqx/pull/19674) [#19679](https://github.com/emqx/emqx/pull/19679) [#19641](https://github.com/emqx/emqx/pull/19641) WSSリスナーは `ssl_options.handshake_timeout` を尊重します。CLIはランタイム変更後のWSおよびWSS接続制限を報告します。WebSocket上のMQTTは、WebSocketメッセージが部分的なMQTTパケットで終わる場合でもパケット順序を保持します。

- [#20259](https://github.com/emqx/emqx/pull/20259) CoAPは新しいUDPダウンリンクアドレスのクライアントIDとトークンを検証するまで現在のアドレスを保持します。DTLSセッションでクライアントを再開する場合、認可属性を保持し、初回使用したクライアント証明書があれば同じ証明書を提示する必要があります。MQTT-SNのスリーピングクライアントは新しいアドレスからの復帰時にACLを保持します。

- [#20317](https://github.com/emqx/emqx/pull/20317) CoAPクライアントがクライアントIDとトークンで新しいDTLSセッション上でセッションを再開すると、ゲートウェイクライアントリストに残り接続数に含まれます。`GET /gateways/coap/clients/{clientid}` はクライアントを返します。

- [#19059](https://github.com/emqx/emqx/pull/19059) [#19855](https://github.com/emqx/emqx/pull/19855) [#19741](https://github.com/emqx/emqx/pull/19741) STOMP、NATS、JT/T 808、GB/T 32960ゲートウェイのフレーム制限と断片化フレーム処理を修正しました。STOMPはハートビート後のフレームを処理し、トランザクション使用を制限し、コミット時に要求されたレシートを返します。NATSは制御ラインとペイロードに別々の制限を適用します。LwM2Mは再登録時にクライアントIDをチェックします。

- [#19582](https://github.com/emqx/emqx/pull/19582) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SNはQoS -1パブリッシュに認証とパブリッシュ認可を適用します。フックとログは正しい接続拒否理由を報告します。

- [#19742](https://github.com/emqx/emqx/pull/19742) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20284](https://github.com/emqx/emqx/pull/20284) ゲートウェイのWebSocketキープアライブはプロトコルパケットをカウントします。WebSocketゲートウェイは省略されたオプションのサブプロトコルを受け入れ、要求されたサブプロトコルのみを返します。OCPPは要求がない場合1.6をデフォルトとします。ゲートウェイはライセンス拒否をクリーンに報告し、制限回復時に再接続を許可します。予期しないMQTTテキストフレームとOCPPバイナリフレームはデバッグレベルでログ出力されます。

- [#19139](https://github.com/emqx/emqx/pull/19139) [#19885](https://github.com/emqx/emqx/pull/19885) [#19931](https://github.com/emqx/emqx/pull/19931) [#20250](https://github.com/emqx/emqx/pull/20250) クラスターリンクはMQTT PINGでリモートブローカーをプローブし、設定されたQoS再送間隔を尊重し、レプリケーション操作タイプを検証します。リンクはMQTTプロパティとパブリッシャーID属性を転送します。プラグインローカルヘッダーは発生元クラスタに留まります。

- [#19990](https://github.com/emqx/emqx/pull/19990) [#20150](https://github.com/emqx/emqx/pull/20150) [#20205](https://github.com/emqx/emqx/pull/20205) クラスターRPC認証改善を含む `gen_rpc` 4.0.4に更新しました。ワイヤフォーマットは変更ありません。

#### データ統合

- [#19117](https://github.com/emqx/emqx/pull/19117) [#19122](https://github.com/emqx/emqx/pull/19122) [#19885](https://github.com/emqx/emqx/pull/19885) MQTTアクションは接続障害時にメッセージをバッファリングします。コネクターのヘルスチェックはリモートブローカーのPINGRESPを待ち、QoS再送は設定された `retry_interval` を使用します。

- [#19222](https://github.com/emqx/emqx/pull/19222) [#19249](https://github.com/emqx/emqx/pull/19249) [#19363](https://github.com/emqx/emqx/pull/19363) [#19386](https://github.com/emqx/emqx/pull/19386) Pulsar、MongoDB、Redis、PostgreSQL、Couchbase統合はヘルスチェックに `resource_opts.health_check_timeout` を尊重します。

- [#19619](https://github.com/emqx/emqx/pull/19619) [#19261](https://github.com/emqx/emqx/pull/19261) [#20060](https://github.com/emqx/emqx/pull/20060) HTTPアクションはアクションバッファに回復可能なレスポンスを返し、`resume_interval` と `request_ttl` が再試行を制御します。HTTPベースのコネクター、認証器、認可器はTCPキープアライブを有効にします。HTTPアクションとGCP Pub/Subプロデューサーは負荷下で一時的なソケットエラーを再試行します。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) Datalayers Arrow Flightコネクターはタイムアウトやソケット終了後にインフライトリクエストを解放します。アクションはDatalayersクライアントプロセスがクラッシュしても削除可能です。データベース選択エラーはデータベース名を特定します。

- [#19287](https://github.com/emqx/emqx/pull/19287) [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) GreptimeDBはバリデーション失敗ポイントがあっても有効なポイントをバッチで書き込みます。書き込みテンプレートの文字列補間と整数サフィックス処理を修正しました。型付きタグの場合、単一プレースホルダーの後にリテラルの `i` または `u` サフィックスを指定してください。既存タグ列の型が異なる場合は、新しいメジャーメントに書き込み、GreptimeDBが意図した型で作成します。

- [#19364](https://github.com/emqx/emqx/pull/19364) [#19870](https://github.com/emqx/emqx/pull/19870) PostgreSQLアクションはテーブルヘルスチェック後にトランザクションを開いたままにする問題を修正し、プリペアドステートメント無効時の障害中にバッファリングされたメッセージを失わなくなりました。

- [#19650](https://github.com/emqx/emqx/pull/19650) Oracle、PostgreSQL系、Cassandra、Datalayers Arrow Flightアクションは再接続コールバックをクリーンアップします。Oracleワーカーは再接続時に現在のSQLテンプレートを検証し、削除済みアクションのSQLをリプレイしません。

- [#19663](https://github.com/emqx/emqx/pull/19663) [#19845](https://github.com/emqx/emqx/pull/19845) MongoDB認証、認可、データ統合は接続再利用時に `overflow_ttl` と `overflow_check_period` を尊重します。MongoDBアクション追加時の冗長なヘルスチェック増加を防止しました。

- [#20037](https://github.com/emqx/emqx/pull/20037) Redisアクションは一時的な接続、リダイレクト、サーバーエラーを再試行します。Redis認証タイムアウト中もコネクター回復時にバッファリングを許可します。

- [#19910](https://github.com/emqx/emqx/pull/19910) [#19995](https://github.com/emqx/emqx/pull/19995) RabbitMQは設定されたハートビート間隔を使用し、サーバーがサブスクリプションをキャンセルした後にソースを再サブスクライブします。

- [#19647](https://github.com/emqx/emqx/pull/19647) [#19664](https://github.com/emqx/emqx/pull/19664) [#19777](https://github.com/emqx/emqx/pull/19777) [#19670](https://github.com/emqx/emqx/pull/19670) S3 Direct Uploadは設定されたカスタムHTTPヘッダーを送信します。RocketMQアクションの削除と再作成は以前のプロデューサーオプションをクリアします。コネクター共有のTablestoreアクションは他のアクション追加後も書き込みを続けられます。

- [#19888](https://github.com/emqx/emqx/pull/19888) [#20003](https://github.com/emqx/emqx/pull/20003) [#20096](https://github.com/emqx/emqx/pull/20096) コネクターチャンネルは登録成功後に再試行を停止します。データ統合の再起動はソース、アクション、コネクター接続をクリーンアップします。KafkaおよびPulsarプロデューサーアクションは非同期クエリモードでフォールバックアクションを呼び出します。

- [#19803](https://github.com/emqx/emqx/pull/19803) [#19934](https://github.com/emqx/emqx/pull/19934) GCP Pub/Subプロデューサーはログおよびトレースからリクエストボディをマスクします。バッファワーカーは期限切れリクエストの繰り返しログを抑制します。

#### アクセス制御、設定、プラグイン

- [#20190](https://github.com/emqx/emqx/pull/20190) [#19520](https://github.com/emqx/emqx/pull/19520) ダッシュボードのLDAPシングルサインオンとLDAPバインド認証器は空パスワードを誤ったパスワードとして扱います。認証器はバインドエラーをログに記録しません。LDAP SSOバックエンドの繰り返し削除はHTTP 404を返し、バックエンドは再作成可能です。

- [#20246](https://github.com/emqx/emqx/pull/20246) HTTP認証および認可はプレースホルダー置換後にドットセグメントを含むURLパスを拒否します。設定済みURLからこれらのセグメントを削除してください。認証は次の認証器へ継続し、認可はアクションを拒否します。

- [#19660](https://github.com/emqx/emqx/pull/19660) [#19689](https://github.com/emqx/emqx/pull/19689) Message Queues、ログ、ダッシュボード、コネクターアドレス、メッセージ変換の部分的な設定マージを修正しました。TLS暗号スイートを省略すると設定済みリストを保持し、リスナー設定のマージは削除済みデフォルトリスナーを保持します。

- [#19823](https://github.com/emqx/emqx/pull/19823) 設定検証でInfluxDB、GreptimeDB、Datalayersアクションの操作キー・値の欠落および `write_syntax` フィールドの欠落を特定します。

- [#19034](https://github.com/emqx/emqx/pull/19034) [#19339](https://github.com/emqx/emqx/pull/19339) [#19358](https://github.com/emqx/emqx/pull/19358) [#19373](https://github.com/emqx/emqx/pull/19373) プラグインのインストールとロードを改善しました。EMQXが既に提供するアプリケーションをバンドルするパッケージも含みます。クラスタ同期は要求されたプラグインバージョンを維持します。ノード起動はローカルオーバーライドがあってもクラスタ全体のプラグイン状態を保持します。

- [#19391](https://github.com/emqx/emqx/pull/19391) [#19700](https://github.com/emqx/emqx/pull/19700) 拒否されたプラグインアップロードは競合するロード済みバージョンを示します。部分的なクラスタアップロード後のエラーは受け入れたノードをリストし、クラスタ全体の削除で削除可能です。

- [#19433](https://github.com/emqx/emqx/pull/19433) [#19448](https://github.com/emqx/emqx/pull/19448) プラグインおよびprotobufバンドルアップロードAPIはHTTP 400と `BAD_FORM_DATA` を返し、期待されるフォームフィールドを示します。

- [#19702](https://github.com/emqx/emqx/pull/19702) 明示的な `cacertfile` がないアウトバウンドHTTPコネクターで使用されるバンドル済みMozilla CAトラストストアを更新しました。特定のトラストアンカーが必要なサービスは明示的なCAファイルを設定してください。

#### 管理、診断、ランタイム

- [#19435](https://github.com/emqx/emqx/pull/19435) [#19565](https://github.com/emqx/emqx/pull/19565) [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) ダッシュボードとREST APIは認証失敗時およびCORS有効時に有効なHTTP/2レスポンスを返します。不正なAuthorizationヘッダーはHTTP 401を返します。内部エラー応答とログはリクエスト値をマスクします。既存APIパスの未サポートメソッドはHTTP 405と `Allow` ヘッダーを返します。

- [#19560](https://github.com/emqx/emqx/pull/19560) [#19877](https://github.com/emqx/emqx/pull/19877) [#20296](https://github.com/emqx/emqx/pull/20296) `payload_encode = hidden` のログフォーマットを修正し、トレースペイロード制限が無制限の場合に完全なペイロードを復元しました。空のシークレットはAPIレスポンスとログで設定済み認証情報と区別されます。

- [#19269](https://github.com/emqx/emqx/pull/19269) [#19441](https://github.com/emqx/emqx/pull/19441) [#19897](https://github.com/emqx/emqx/pull/19897) 設定リロード、ネームスペースロード、リスナー検索、トピックルート、ライセンス情報の非ASCII名のCLI出力を修正しました。クライアント一覧と排他的サブスクリプションは同時変更を許容します。

- [#19616](https://github.com/emqx/emqx/pull/19616) [#19618](https://github.com/emqx/emqx/pull/19618) [#19895](https://github.com/emqx/emqx/pull/19895) ライセンス監視はライセンス再取得時に回復します。バックアップエクスポートは誤検知のファイル読み取り警告を回避し、生成ファイル名を監査ログに記録します。

- [#19967](https://github.com/emqx/emqx/pull/19967) [#20125](https://github.com/emqx/emqx/pull/20125) [#20232](https://github.com/emqx/emqx/pull/20232) QUICをquicer 0.4.13、Erlang/OTPを27.3.4.2-11に更新しました。ランタイムはHTTPクライアントのメモリ増加問題（繰り返しのJWKSリフレッシュ含む）を修正し、外部ターム検証を改善しました。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) `emqx start` は既に起動中のノードを検出するようになりました。`emqx ertspath` は呼び出し元環境に `ERTS_DIR` がなくてもErlangランタイムディレクトリを表示します。

## 6.0.4

*リリース日: 2026-09-30*

EMQX 6.0.4へのアップグレード前に破壊的変更と既知の問題を必ずご確認ください。

### 強化

#### コアMQTT機能

- [#18974](https://github.com/emqx/emqx/pull/18974) `mqtt.max_connect_user_properties` を追加しました。CONNECTプロパティおよびWillプロパティで受け入れるMQTT v5ユーザープロパティペアの数を制限します。デフォルトは100で、制限を無効にするには `infinity` に設定します。

- [#19096](https://github.com/emqx/emqx/pull/19096) `mqtt.max_connect_packet_size` 設定を追加しました。CONNECTパケットのサイズを `mqtt.max_packet_size` に加えて制限します。CONNECTパケットがこの制限を超えるとEMQXはクライアント接続を切断し、リスナーシャットダウンカウンター `connect_packet_too_large` をインクリメントします。デフォルトは `1MB` で、既定の `mqtt.max_packet_size` と同じため、設定を下げない限り動作は変わりません。

- [#19126](https://github.com/emqx/emqx/pull/19126) パブリッシュフックがメッセージの永続化成功を報告できるようになりました。プラグインが永続化を報告した場合、HTTPパブリッシュAPIはマッチするサブスクリプションがなくてもHTTP 200とメッセージIDを返します。

#### アクセス制御

- [#17732](https://github.com/emqx/emqx/pull/17732) APIキー作成・更新エンドポイントに `namespace` フィールドを追加しました。これによりオペレーターは `role` 文字列内にネームスペースをエンコードする必要がなくなりました（既存の `ns:<namespace>::<role>` 形式も引き続き有効です）。両方が指定された場合は一致している必要があります。

- [#17813](https://github.com/emqx/emqx/pull/17813) ダッシュボードのユーザーおよびAPIキーエンドポイントは、特権スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他のスコープを混在させたスコープリストを拒否します。これら4つの特権スコープはいずれも管理者相当の権限を持つため、制限付きスコープと組み合わせても意味のある制限になりません。アカウントに管理者相当の権限を持たせる場合は特権のみのスコープリストを、そうでなければ非特権のみのスコープリストを使用してください。既存の混合スコープレコードは次の更新まで機能しますが、次回更新時には分割が必要です。

- [#17855](https://github.com/emqx/emqx/pull/17855) ネームスペーススコープのダッシュボード管理者は自ネームスペース内のAPIキーを作成、一覧、読み取り、更新、削除できます。グローバルAPIキーや他ネームスペースのキーは作成できず、他ネームスペースのAPIキーは非表示になります。

#### データ統合

- [#17933](https://github.com/emqx/emqx/pull/17933) RabbitMQコネクターはマルチノードの `servers` リスト（例：`rmq1:5672,rmq2:5672`）をサポートし、接続時のフェイルオーバーとプール開始オフセットのローテーションを行います。`server` と `port` の既存設定は `servers` 未設定時に引き続きサポートされます。

- [#17944](https://github.com/emqx/emqx/pull/17944) HTTPコネクターおよびHTTP認証・認可にOAuth2クライアントクレデンシャル認証を追加しました。有効化すると、EMQXは設定されたトークンエンドポイントからアクセストークンを取得・更新し、アウトバウンドリクエストにBearer認証ヘッダーとして追加します。

  コネクターのヘルスチェックはトークン取得失敗時に `disconnected` を報告します。OAuth2を有効にしつつ `Authorization` ヘッダーを指定した設定は拒否されます。

  EMQXはトークンリクエストボディにクライアントIDとシークレットをフォームフィールドとして送信します。HTTP Basic認証ヘッダーでの送信はサポートしません。

- [#18014](https://github.com/emqx/emqx/pull/18014) Datalayers Arrow Flightコネクターはプリペアドステートメントを自動的に再構築するようになりました。サーバーがプリペアドステートメントを失った場合（例：再起動後）、クライアントは再作成して書き込み操作を再試行し、書き込み失敗を回避します。

- [#18042](https://github.com/emqx/emqx/pull/18042) DynamoDBコネクターにAWS IAMロール認証を追加しました。

  アクセスキーIDとシークレットアクセスキーが両方省略された場合、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時的な認証情報を取得し、有効期限前に更新します。

- [#18081](https://github.com/emqx/emqx/pull/18081) Snowflake Streamingアクションのレジリエンスを改善しました。チャネルの内部状態が同期外になった場合、失敗した行を再試行し、手動介入なしでチャネルを再オープンしようとします。

- [#18085](https://github.com/emqx/emqx/pull/18085) Kafka、Confluent、Azure Event Hubsプロデューサーに新しい設定オプションを追加しました：

  - `max_batch_age`（アクション）：プロデューサーバッファにこの期間以上滞留したメッセージを送信せず破棄します。`dropped.expired` メトリックにカウントされます。デフォルトは `infinity`（破棄しない）。
  - `max_retries`（アクション）：この回数の再試行失敗後にメッセージバッチを破棄します。`failed` メトリックにカウントされます。再試行カウンターはKafkaが明示的にエラーコードを返した場合のみ増加し、接続喪失後の再送はカウントしません。デフォルトは `infinity`（無限再試行）。
  - `reconnect_delay`（アクション）：接続喪失後の再接続遅延。デフォルトは `2s`（従来はハードコード）。
  - `request_timeout`（コネクター）：Kafkaからの応答待機時間。タイムアウトすると接続を再確立します。デフォルトは `30s`。

  さらに、Kafkaクライアントライブラリのアップグレード（wolff 4.2.1）により、メモリモードバッファの `max_linger_time` サポートが復活しました。小さなバッチは最大 `max_linger_time` まで待機し、送信要求頻度を減らします。満杯バッチは遅延なく送信されます。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリでJSON Schemaドラフト2019-09および2020-12をサポートしました。

- [#18137](https://github.com/emqx/emqx/pull/18137) GCP Pub/Subプロデューサーとコンシューマーはトピック設定に完全修飾トピックパス（`projects/<project-id>/topics/<topic-name>`）を受け入れます。これにより、サービスアカウントのプロジェクトとは異なるGCPプロジェクトのトピックにパブリッシュまたはサブスクライブ可能です。トピック名のみの場合は従来通りサービスアカウントのプロジェクトが使用されます。コンシューマーのサブスクリプションはサービスアカウントのプロジェクトに作成されます。

- [#18515](https://github.com/emqx/emqx/pull/18515) Azure Blob Storageアクションの `blob` テンプレートフィールドはAggregated S3アクションの `key` フィールドと同じスキーマ検証を使用し、許可されたバインディングのみを許可します。

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event HubsコネクターにIPv6サポートを追加しました。

  - コネクターは `bootstrap_hosts` に括弧付きIPv6アドレス（例：`[::1]:9092`、`[fd00::5]:9092,host2:9093`）を指定可能です。
  - IPv6のみ解決されるホスト名やIPv6アドレスを広告するブローカーに接続可能です。
  - 新しい `socket_opts.ip_family` オプションでIPアドレスファミリーを選択できます。デフォルトの `auto` はIPv4優先で次にIPv6を試行します。`ipv6` はIPv6のみ、`ipv4` はIPv4のみ接続します。

  アップグレードされたKafkaクライアントライブラリはSASL再認証中に保留中リクエストがある場合の同期プロデュースタイムアウトも修正しました。

#### プラグイン

- [#18012](https://github.com/emqx/emqx/pull/18012) EMQX REST API経由の同期MQTTリクエスト/レスポンスフロー用プラグイン `emqx_sync_request` を追加しました。ノードローカルCLI診断でリクエストカウンターや現在の保留状態を確認できます。

#### 可観測性

- [#17712](https://github.com/emqx/emqx/pull/17712) 運用者向け診断モジュール `emqx_session_tool` を追加しました。リモートコンソールから呼び出せます。`emqx_session_tool:top_by(mqueue_len)`（または `mqueue_dropped`、`inflight_cnt` など）で多数の接続があるクラスターでゲージやカウンター値の上位Kセッションを手動ページングなしに特定できます。スキャンはチャネルレジストリをストリームし、上位K結果のみ保持し、接続プロセスへのメッセージングなしにキャッシュ済みセッションメトリックを読み取ります。`emqx_session_tool:cluster_top_by/1` は全ノードの結果を集約します。

- [#18528](https://github.com/emqx/emqx/pull/18528) OpenTelemetry統合エクスポーターのエンドポイントはスキームと明示的なポートを含む有効なURLである必要があります。サポートされるスキームは `http` と `https` です。

#### パフォーマンス

- [#18185](https://github.com/emqx/emqx/pull/18185) サブスクリプションHTTP APIの深いページングクエリを改善しました。各ターゲットノードでメモリ内にサブスクリプション行を蓄積し、ページングバッチごとに1回のRPCを回避します。

- [#18229](https://github.com/emqx/emqx/pull/18229) データ統合送信パスのCPUオーバーヘッドを削減しました。ブローカーはアクションやソースでないリソースを経由するメッセージごとにフォーマット済みエラーストリングを生成しなくなり、高負荷時の長スケジューラー警告を減らします。

- [#19240](https://github.com/emqx/emqx/pull/19240) MQTT PUBLISHメッセージ受信時の一時メモリ割り当てを削減し、パケット検証動作は変更しません。

#### デプロイメント

- [#18037](https://github.com/emqx/emqx/pull/18037) Enterprise Linux 10（RHEL 10、Rocky Linux 10、互換ディストリビューション）パッケージを追加しました。

- [#18127](https://github.com/emqx/emqx/pull/18127) macOS 26（Tahoe）パッケージのリリースを開始しました。

### バグ修正

#### セキュリティ

- [#16389](https://github.com/emqx/emqx/pull/16389) OAuth2の `client_secret` が認証、認可、ゲートウェイ、HTTPコネクターの設定読み取りAPIでプレーンテキストで返される問題を修正しました。APIレスポンスではマスクされ、マスク済み値の再送信で秘密は変更されません。

- [#17644](https://github.com/emqx/emqx/pull/17644) `plain` パスワードハッシュアルゴリズムが認証時に大文字小文字のみ異なるパスワードを受け入れていた問題を修正しました。

- [#17653](https://github.com/emqx/emqx/pull/17653) Prometheus設定APIがプッシュゲートウェイヘッダーの `Authorization` 値を返していたセキュリティ問題を修正しました。APIはこれらの値をマスクします。

- [#17654](https://github.com/emqx/emqx/pull/17654) `POST /authentication` で認証器作成時にJWT HMACシークレット、HTTP `Authorization` ヘッダー、リクエストボディのパスワードなどのプロバイダーシークレットがマスクされず返されていた問題を修正しました。作成レスポンスは一覧・取得エンドポイントと同様にマスクします。

- [#17657](https://github.com/emqx/emqx/pull/17657) 生の `authorization` および `cookie` ヘッダーがプラグインAPIコールバックに転送されていたセキュリティ問題を修正しました。これらの認証情報を含むヘッダーはプラグインコードに到達する前にマスクされます。

- [#17739](https://github.com/emqx/emqx/pull/17739) ログ、トレース、監査記録の機微データのマスクを改善しました。

- [#17765](https://github.com/emqx/emqx/pull/17765) 複数のゲートウェイブローカー経路で認可チェック漏れを修正しました。

  MQTT-SNのメッセージパブリッシュ、JT808上流パブリッシュと自動ダウンリンクサブスクライブ、GBT32960上流パブリッシュと自動ダウンリンクサブスクライブ、OCPP上流パブリッシュと自動ダウンリンクサブスクライブはパブリッシュやサブスクライブ前に認可をチェックします。

- [#17787](https://github.com/emqx/emqx/pull/17787) HTTPコネクターの `ehttpc` ワーカーがリクエスト中に強制終了された場合のエラーログにリクエストヘッダーが含まれていた問題を修正しました。

  リクエスト中に `ehttpc` ワーカーが削除された場合（例：リクエストが未完了のままソースを削除）、EXIT理由に元の `gen_server:call` 引数（リクエストヘッダー含む）が含まれていました。これらの引数はログ出力前に除去されます。

- [#17790](https://github.com/emqx/emqx/pull/17790) TOTP共有シークレットが初回MFAセットアップ時の `dashboard_login_failed` サーバーログに書き込まれていた問題を修正しました。

- [#17791](https://github.com/emqx/emqx/pull/17791) JWT HMACキーのバイト列が設定更新時の `cluster_rpc_apply_result` および `cluster_rpc_apply_ok` デバッグログに表示されていた問題を修正しました。

  ロガーは内部JWKレコード構造を認識し、ログ出力前にプレースホルダーに置換します。`jwk` フィールドも機微情報として扱います。

- [#17853](https://github.com/emqx/emqx/pull/17853) コネクターデバッグログの機微HTTPリクエストヘッダーのマスクを改善しました。`x-api-key`、`x-auth-token`、`api-key`、`cookie` ヘッダーはコネクター状態でシークレットとして保持され、トレース/デバッグレベルで値が出力されません。共通ヘッダーマスクヘルパーはコネクターのテンプレートパーサーが生成するiolist形式のヘッダー名も認識し、感度チェック漏れを防止します。

- [#17888](https://github.com/emqx/emqx/pull/17888) LwM2Mゲートウェイが `password`、`secret`、`private_key`、`access_token` などの機微なREGISTERクエリフィールドをMQTTレポートに含めていた問題を修正しました。

- [#17974](https://github.com/emqx/emqx/pull/17974) 接続ログの生MQTTパケットデータをデフォルトでマスクするようになりました。信頼済みクライアントIPアドレスはリスナーごとに許可リスト化可能です。

- [#18005](https://github.com/emqx/emqx/pull/18005) CLI監査ログが機微なコマンド引数を保存していた問題を修正しました。

- [#18051](https://github.com/emqx/emqx/pull/18051) CoAPデバッグログが機微なURIクエリ値を漏洩していた問題を修正しました。

- [#18146](https://github.com/emqx/emqx/pull/18146) ダッシュボードと管理APIのスコープベース認可を強化し、同等のリクエストパスで一貫してアクセス制御チェックを適用するようにしました。

- [#18293](https://github.com/emqx/emqx/pull/18293) QUICスタックをquicer-0.4.8（msquic 2.5.7）にアップグレードしました。CVE-2026-32179のセキュリティ更新を含みます。

- [#18302](https://github.com/emqx/emqx/pull/18302) Elasticsearchアクションの `index` と `id` 値をリクエストパス作成時にURLエンコードするようにしました。`#` や `/` などの文字がテンプレート値内にあってもリクエストターゲットを変更せず、JSONリクエストボディには影響しません。

- [#18314](https://github.com/emqx/emqx/pull/18314) HTTP APIはGCP Pub/Subプロデューサー、コンシューマー、BigQueryコネクターのJSONサービスアカウント認証設定読み取り時にサービスアカウントJSON値をマスクします。

- [#18330](https://github.com/emqx/emqx/pull/18330) 読み取り専用RESTエンドポイントはシークレットをプレーンテキストで返しません：

  - `GET /listeners` および `GET /listeners/{id}` はリスナーの `ssl_options.password` を `******` と表示します。
  - `GET /exhooks` および `GET /exhooks/{name}` はgRPCクライアントの `ssl.password` を `******` と表示します。
  - `POST /license` の監査ログはリクエストボディを `******` と記録し、ライセンスキーが `GET /audit` 結果に表示されません。

  リスナーやexhookサーバーの更新時に `******` プレースホルダーを含むボディを送信すると、保存済みシークレットは変更されません。

- [#18344](https://github.com/emqx/emqx/pull/18344) HOCONを0.46.3にアップグレードしました。このリリースは配列型設定フィールド内の機微値を `******` と表示し、設定検証エラーログに機微値を出力しません。

- [#18391](https://github.com/emqx/emqx/pull/18391) 認証キャッシュキーの衝突を修正しました。異なる資格情報が同じバイト列に連結される場合、キャッシュエントリを共有し、あるクライアントが別のクライアントのキャッシュ済み認証結果をTTL内に受け取る可能性がありました。

- [#18580](https://github.com/emqx/emqx/pull/18580) `bin/node_dump` スクリプトで生成される `conf.hocon` ファイルの機微設定値をマスクしました。

  設定スキーマで機微とマークされた値（例：`dashboard.default_password`、`license.key`）は `******` と書き込まれます。修正前は固定のキー名リストのみマスクされていました。

- [#18708](https://github.com/emqx/emqx/pull/18708) デバッグモード有効時にErlangクッキーとライセンスキーがシェルトレース出力に表示される問題を修正しました。

  `bin/emqx` コマンドを `DEBUG=1` または `DEBUG=2` で実行しても、Erlangクッキーやライセンスキーはシェルトレースに表示されません。

- [#18836](https://github.com/emqx/emqx/pull/18836) 設定変更成功結果をクラスタ設定同期のデバッグログに含めるのをやめました。

  結果にHTTP認証器ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、マスク対象の秘密情報がログに出力されていました。

- [#18853](https://github.com/emqx/emqx/pull/18853) 監査ログが有効な場合に、SSO MFAのセットアップおよび検証資格情報がマスクされずに保存される問題を修正しました。

  SSO MFAのリクエストボディは、監査レコードに `username` と `backend` のみを保持し、一時トークン、TOTPコード、および不明な資格情報フィールドは監査ファイルや監査データベースに書き込まれる前にマスクされます。

- [#18855](https://github.com/emqx/emqx/pull/18855) 検証済みクライアント証明書で認証されたDTLSクライアントのMQTT-SNセッションのウェイクアップ認可を修正しました。証明書に紐づくセッションは、同一のピア証明書を提示した場合にのみ新しい関連付けから再開できます。クライアント証明書なし、異なる証明書、または再発行された証明書でのウェイクアップは拒否されます。

  証明書を持たないプレーンテキストUDPおよびDTLSクライアントは、従来のClientIdのみのPINGREQウェイクアップ動作を維持します。

- [#18959](https://github.com/emqx/emqx/pull/18959) MQTTリスナーは、最初のパケットがCONNECTでない場合、パケット本体を読み込む前に接続を即座に閉じるようになりました。

- [#19027](https://github.com/emqx/emqx/pull/19027) GB/T 32960ゲートウェイで、ヘッダーのVINがログイン時に認証されたVINと異なるフレームを拒否し、既に確立された接続での車両ログインを拒否するよう修正しました。以前は、ある車両として認証された接続が別の車両に紐づくテレメトリをパブリッシュでき、VINを切り替えても前の車両のセッション状態を保持できました。

- [#19036](https://github.com/emqx/emqx/pull/19036) ゲートウェイログの資格情報漏洩を修正しました。起動中にゲートウェイ接続が終了した場合（例：DTLSハンドシェイク失敗後）、スーパーバイザーの違反者レポートに接続引数全体が含まれ、`clientinfo_override.password`やゲートウェイ認証設定が露出していました。これらの値はログに記録されなくなりました。

- [#19037](https://github.com/emqx/emqx/pull/19037) ゲートウェイのデバッグログで生のデータグラムに含まれる資格情報が露出するのを防止しました。`received_data`、`received_udp_proxy_data`、`send_data`イベントはバイトサイズのみをログに記録し、解析済みパケットはプロトコルレベルでマスクされた状態でログに残ります。

  CoAPゲートウェイも`POST /mqtt/connection`で発行されるセッショントークンや、短縮クエリアリアス`t`および`p`で渡される資格情報をマスクします。マスクは解析済みパケットログおよび拒否されたリクエストログに適用されます。

- [#19098](https://github.com/emqx/emqx/pull/19098) `GET /api/v5/schema_registry`、`GET /api/v5/schema_registry/:name`、`GET /api/v5/opentelemetry`の設定応答を強化し、返却される設定内の資格情報をマスクしました。対応する作成および更新エンドポイントはマスクされた値を受け入れ、保存済みの値を上書きしません。

- [#19142](https://github.com/emqx/emqx/pull/19142) GatewayのルックアップCLIコマンドが認証資格情報やクライアント情報のオーバーライドパスワードを露出する問題を修正しました。機密性の高いGateway設定値はルックアップ出力からマスクされます。

- [#19175](https://github.com/emqx/emqx/pull/19175) RPC認証の安全でないフォールバックを削除しました。クラスターのノードは常にチャレンジレスポンスハンドシェイクでバックプレーンRPC接続を認証します。以前はハンドシェイク失敗時にErlangクッキーを送信していました。

  `rpc.insecure_fallback`設定キーは無効となりました。これは5.3.0未満のEMQXバージョンとのクラスター形成に使用されていました。設定ファイルに残っていても値は無視されます。

#### Core MQTT Functionalities

- [#18111](https://github.com/emqx/emqx/pull/18111) `mqtt.strict_mode`が有効な場合、MQTT v3.1のCONNECTパケットでユーザー名フラグなしにパスワードフラグが設定されていると拒否されるようになりました。これはMQTT v3.1.1の既存動作と一致します。MQTT v3.1仕様ではユーザー名なしでパスワードを提供するのは無効とされています。

  さらに接続ログの可読性を向上し、パスワードが提供されなかった場合はCONNECTパケットトレースに`Password=undefined`と表示されるようになりました（以前は空パスワードと区別できませんでした）。ログの`peername`フィールドは常に`10.0.0.1:54123`のようなプレーン文字列で表示されます。

- [#18181](https://github.com/emqx/emqx/pull/18181) バースト値が`0`に設定されたレートリミッターが追加のバーストを許可してしまう問題を修正しました。これにより、MQTT配信メッセージレート制限などが設定より緩くなっていました。

- [#18236](https://github.com/emqx/emqx/pull/18236) ソケットバックのTCPリスナーを使用するクライアントが高負荷時に予期せず切断される問題を修正しました。準備ができていないソケットに対して準備完了シグナルが届くことが原因でした。

  ```
  [error] crasher: initial call: emqx_socket_connection:init/4, ..., error: {{case_clause,{select,{select_info,recv,#Ref<...>}}},[{emqx_socket_connection,handle_msg,2,[{file,"emqx_socket_connection.erl"},{line,827}]}, ...
  ```

- [#18357](https://github.com/emqx/emqx/pull/18357) [#18375](https://github.com/emqx/emqx/pull/18375) ノードの起動完了までMQTT接続を拒否するようになり、認証、認可、プラグインフックが有効になる前にリスナーがトラフィックを処理しなくなりました。

  `GET /status` APIは起動完了までHTTP 503を返すようになり、ロードバランサーが新規接続を他のノードにルーティングできます。

  起動完了していないノードへのクラスター参加要求は「後で再試行してください」というメッセージで拒否されます。

- [#18523](https://github.com/emqx/emqx/pull/18523) ノードシャットダウン時にアプリケーション停止前にMQTTリスナーを停止するようにしました。

  以前はリスナーがクライアントトラフィックを受け入れ続け、パブリッシュ経路のアプリケーションが停止しているため、ルールエンジンなどで`hook_callback_exception`エラーが一時的に多発していました。リスナーを先に停止することで、アプリケーション停止中にクライアントトラフィックを処理しなくなりました。

  またシャットダウン開始時点で`GET /status`がノードを非稼働として報告し、ロードバランサーが新規接続を停止します。

- [#18585](https://github.com/emqx/emqx/pull/18585) MQTT仕様に従い、同一クライアントIDの新規接続が既存接続を引き継ぐ際、既存のセッションを終了するようにしました。MQTT 5.0のSession Expiry Interval 0およびMQTT 3.1.1のClean Session 1に対応します。

  修正前は新接続が旧セッションのサブスクライブやキューイングメッセージを引き継ぎ、Will Delay Intervalが0より大きい遺言メッセージが黙って破棄されていました。修正後は新接続が新規セッション（CONNACK Session Present 0）を開始し、旧接続は理由コード0x8E（Session taken over）でDISCONNECTされ、遺言メッセージが引き継ぎ時にパブリッシュされます。

- [#18789](https://github.com/emqx/emqx/pull/18789) MQTTおよびGatewayリスナーの作成時に、64バイトを超えるリスナー名や制限付き名前形式に合致しない名前を明確な`BAD_REQUEST`レスポンスで拒否するようになりました。既存の長い名前のリスナーは編集可能なままです。

#### Durable Storage and Message Queue

- [#17733](https://github.com/emqx/emqx/pull/17733) パーシステントストレージのサブスクリプション復旧後に空のストリームバッファを復元できないMQコンシューマの問題を修正しました。

- [#18143](https://github.com/emqx/emqx/pull/18143) パーシステント共有サブスクリプションで、サブスクライバーが別ノードに接続している場合に共有サブスクリプションリーダーと通信できない問題を修正しました。CPU使用率の異常上昇を引き起こしていました。

- [#19008](https://github.com/emqx/emqx/pull/19008) メッセージキューのガベージコレクションで、シャードメタデータ読み込み失敗時にパーシステントストレージ世代が連続生成され、ETSテーブルとメモリ使用量が過剰になる問題を修正しました。

#### Rule Engine

- [#17725](https://github.com/emqx/emqx/pull/17725) 6.0.3、6.1.2、6.2.1で導入されたバグを修正しました。テナントネームスペース（`client_attrs.tns`）を持つパブリッシャークライアントがいる場合、グローバルルールが`FROM`トピックでメッセージマッチングを停止していました。

  `rule_engine.limit_selects_in_namespace`が有効（デフォルト）の場合、グローバルルールはシステム全体の可視性を保持し、任意のネームスペースのメッセージにマッチします。ネームスペース内で作成されたルールは自身のネームスペースに限定されます。

  ネームスペース制限を完全に無効化したい場合は、`rule_engine.limit_selects_in_namespace = false`を設定可能です。

- [#17957](https://github.com/emqx/emqx/pull/17957) `rule_engine.limit_selects_in_namespace = true`のときに、複数のルールイベント（例：`$events/client/connack`）がグローバルネームスペースのルールをトリガーしない問題を修正しました。

- [#18049](https://github.com/emqx/emqx/pull/18049) `rule_engine.limit_selects_in_namespace = true`設定で、アラームの有効化/無効化トリガーのグローバルルールが発火しない問題を修正しました。

- [#18110](https://github.com/emqx/emqx/pull/18110) スキーマレジストリのdraft-06 JSON Schemaで`examples`アノテーションを使用すると、有効なデータが無効と判定される問題を修正しました。

- [#18198](https://github.com/emqx/emqx/pull/18198) JSONスキーマレジストリの2つの問題を修正しました：

  - 非ASCII文字（例：中国語のプロパティ名や例値）を含むスキーマがHTTP API経由で登録可能になりました。以前は内部`badarg`エラーで登録に失敗していました。
  - 非ASCII文字を含む定義名への`$ref`参照が、パーセントエンコード形式（例：`#/definitions/%E5%A7%93%E5%90%8D%E7%B1%BB%E5%9E%8B`）および生のUTF-8形式の両方で検証・デコード時に正しく解決されるようになりました。以前は解決に失敗し、内部`badmatch`エラーが発生していました。

  さらに、ペイロードがJSONスキーマに準拠しない場合、ルールエンジンのデコード時に内部エラーではなく明確なスキーマ検証エラーが発生します。

- [#18303](https://github.com/emqx/emqx/pull/18303) Sparkplug Bのエイリアスから名前へのマッピングは、MQTTクライアントが直接パブリッシュしたメッセージのみで維持されるようになりました。ブリッジや内部経路経由のメッセージはエイリアスマッピングを共有しなくなり、異なるパブリッシャーのマッピングが適用されるのを防止します。その結果、`spb_decode`はMQTTブリッジ経由のデータメッセージでエイリアスをメトリック名に解決しなくなりました。

- [#18527](https://github.com/emqx/emqx/pull/18527) スキーマ検証、メッセージ変換、ルールエンジントピックインデックステーブルが利用不可の際にメッセージパブリッシュで繰り返し発生していた`badarg`エラーを修正しました。現在は検証・変換・ルールマッチなしとして処理され、ブローカーはスロットルされた`topic_index_table_missing`メッセージをログに記録します。インデックステーブルは所有プロセスの再起動に耐え、アプリケーション停止時はテーブルより先にフックが削除されるため、テーブル欠落のタイミングが解消されました。

- [#19099](https://github.com/emqx/emqx/pull/19099) ルールエンジンの一部SQL関数を改善し、各ルールが同一ネームスペース内のルールによって書き込まれたデータのみアクセス可能にしました。グローバルネームスペースのルールは引き続きグローバルデータ空間を共有します。

#### Data Integration

- [#17598](https://github.com/emqx/emqx/pull/17598) 認証が必要なMongoDB 8.0+への接続失敗を修正しました。ドライバーは認証前に`buildInfo`を問い合わせて認証機構を選択していましたが、MongoDB 8.0は認証済み呼び出し元に制限しました。ドライバーはプローブをスキップし、すべての対応MongoDBバージョンが受け入れるSCRAM-SHA-1を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracleアクションの準備およびステータスチェックを修正し、SQLを実行せずに解析し、サポートされないトップレベルのDDL/DCL/TCL文を拒否するようにしました。ペイロードプレースホルダーが最後のバインドパラメータの場合の4000バイト超のテキストペイロード対応も改善しました。

- [#17625](https://github.com/emqx/emqx/pull/17625) GCP PubSubコンシューマソースで、サービスアカウントにトピックのサブスクリプション作成権限がない場合、権限付与後も`connected`にならない問題を修正しました。

- [#17649](https://github.com/emqx/emqx/pull/17649) GCP Pub/Subコンシューマコネクターの開始・停止の応答性を改善しました。遅延や過負荷の接続がタイムアウトを引き起こし、設定と不整合な状態でコネクターが動作し続ける問題を解消しました。

- [#17681](https://github.com/emqx/emqx/pull/17681) PostgreSQLコネクターのバッチ書き込みで、プリペアドステートメント無効時の問題を修正しました。以前は同一接続での同時バッチがSQL解析を混在させ、PostgreSQLプロトコルエラーを引き起こしていました。テーブル存在チェックもコネクターのワーカーで直列化され、バッチ実行と混在しません。

- [#17717](https://github.com/emqx/emqx/pull/17717) Confluent ProducerコネクターのTLSピア検証を有効にするオプションを追加しました。

- [#17718](https://github.com/emqx/emqx/pull/17718) GCP Pub/Sub Producer、GCP Pub/Sub Consumer、BigQueryコネクターのTLSピア検証を有効にするオプションを追加しました。

- [#17859](https://github.com/emqx/emqx/pull/17859) MQTTコネクターがIPv6ブローカーに接続できるよう修正しました。

  以前はIPv6リテラル（例：`[::1]:1883`）が保存時に`bad_host_port`検証エラーで拒否され、IPv6のみ解決するホスト名はIPv4接続を試みて「ホスト解決不可」エラーになっていました。

  サーバーアドレスパーサーは角括弧付きIPv6リテラル（例：`[::1]`、`[::1]:1883`、`mqtt://[::1]:1883`）を受け入れ、MQTTコネクターは接続時にIPv6プローブを有効化し、IPv6専用ブローカーに到達可能です。

  MQTTコネクターとクラスターリンクの`server`アドレスは、公式MQTT URIスキーム`mqtt`（プレーンTCP）と`mqtts`（TLS）を受け入れます（例：`mqtt://broker:1883`、`mqtts://broker:8883`）。スキームなしの`host:port`も許容されます。その他のスキームは`unsupported_scheme`検証エラーで拒否されます。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTPコネクター更新時にアクションバッファワーカーがブロックされ、再試行間隔までメッセージがキューに残る問題を修正しました。

- [#17955](https://github.com/emqx/emqx/pull/17955) GreptimeDBの非同期バッチが低書き込みレート時のヘルスチェック後にフラッシュされない問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) KafkaやPulsarコネクターがヘルスチェックタイムアウトで`disconnected`に遷移し、内部キューを再作成する問題を修正しました。現在は`connecting`に遷移します。

- [#17970](https://github.com/emqx/emqx/pull/17970) SSRF保護が有効な場合、ポリシーでブロックされた既存コネクターがあるとコネクター管理が妨げられる問題を修正しました。

  以前はSSRF保護有効化後に関連しないコネクター操作が内部エラーで失敗し、影響を受けたコネクター削除時にアクションやルール削除後も残存していました。

  SSRF保護はHTTPおよびMQTTコネクターに適用され、作成・更新時にブロックされたアドレスは拒否されます。有効化・無効化・削除はブロックされず、他のコネクタータイプは対象外です。

- [#17973](https://github.com/emqx/emqx/pull/17973) Kafkaプロデューサーアクションのリトライメトリクスを修正しました。`retried`、`retried.success`、`retried.failed`カウンターは、ブローカー再接続後に内部バッファが再送したメッセージを反映し、オペレーターがリトライメッセージの最終結果を把握可能です。以前は内部リトライ数に関わらず`0`のままでした。`success`と`failed`カウンターは影響を受けず二重計上されません。

- [#17982](https://github.com/emqx/emqx/pull/17982) GCP Pub/SubコンシューマはHTTP/2を使用し、プルリクエストがタイムアウトするとキャンセルします。これによりGCPサーバーにメッセージを新しいプルリクエストにリース可能であることを明確に通知し、テールレイテンシを削減します。

- [#18055](https://github.com/emqx/emqx/pull/18055) クラスター内の異なるノードでSnowflakeストリーミングアクションが以下のエラーで失敗し始める問題を修正しました：

  ```
  {unrecoverable_error,#{body => <<"{\"code\":\"STALE_CONTINUATION_TOKEN_SEQUENCER\",\"message\":\"Channel sequencer in the continuation token is stale. Please reopen the channel\"}">>,...
  ```

- [#18174](https://github.com/emqx/emqx/pull/18174) MQTTコネクターは、サーバーアドレスのスキームとSSL設定が不整合な場合に明確なエラーメッセージを報告します（例：SSL無効で`mqtts://`指定など）。

  以前はTLSポートへのプレーンTCP接続を試みて内部エラーと騒々しいログが発生していました。サーバーから非MQTTデータを受け取った場合も明確な説明を出力します。

- [#18270](https://github.com/emqx/emqx/pull/18270) GreptimeDBコネクターが強制停止後に残った古いgRPCチャネルで再起動に失敗する問題を修正しました。

- [#18274](https://github.com/emqx/emqx/pull/18274) Tablestoreコネクターのヘルスチェックが毎回全時系列テーブルを列挙する問題を修正しました。ヘルスチェックは設定された`probe_table_name`に対する`DescribeTimeseriesTable`プローブを使用し、未設定時のみ全時系列テーブル列挙にフォールバックします。

- [#18299](https://github.com/emqx/emqx/pull/18299) SnowflakeコネクターのTLS（`ssl`）設定がアウトバウンドHTTPS接続（ストリーミング・集約モード両方）に適用されていなかった問題を修正しました。`verify`、`cacertfile`、クライアント証明書、`server_name_indication`などの設定は受け入れられ表示されていましたが実際の接続には反映されていませんでした。設定値は正しく反映されます。`ssl`設定をカスタマイズしなかったコネクターは従来の動作を維持します。

- [#18392](https://github.com/emqx/emqx/pull/18392) 名前は同じだが異なるネームスペースの集約アクション（S3、S3Tables、Azure Blob Storage、Snowflake Aggregated）が一時ファイルの作業ディレクトリを共有していた問題を修正しました。

- [#18449](https://github.com/emqx/emqx/pull/18449) PostgreSQLアクションでデータ書き込み中に`sock_closed`エラーを受け取り、回復不能と誤認する稀な競合状態を修正しました。現在は回復可能として扱います。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server、MySQLブリッジのテンプレート化INSERT SQL文の処理を修正しました（バッチインサート有効時）。

  以前は手動入力テンプレートの構文エラーや補間の問題で不正なSQLが生成されることがありました。

  現在はアクション作成時にSQL文を完全に解析し、不正なSQLは拒否されます。レンダリング時は正しいエスケープが強制されます。EMQXは一貫性と予測可能性のためSQL機能を制限し、コメントは拒否しますが、定数値、文字列、文字列補間、算術、関数、条件式、条件演算子は広くサポートします。

  MySQLは`ON DUPLICATE KEY UPDATE`を、ClickHouseは`FORMAT Values`と`FORMAT JSONCompactEachRow`を、TDengineは`INSERT ... USING ... TAGS`とテーブル識別子補間をサポートします。

  MySQLテンプレートの一貫したレンダリングのため、MySQLブリッジはすべての接続で`ANSI_QUOTES`と`NO_BACKSLASH_ESCAPES`モードを無条件に無効化し、それに応じてSQL文を扱います。

  ClickHouseブリッジはSQLテンプレートからバッチ値区切り文字を推測し、設定された`batch_value_separator`を無視します。

- [#18763](https://github.com/emqx/emqx/pull/18763) TDengineアクションのエラー報告を修正しました。アクションが見つからない場合にコネクターIDではなくアクションIDを表示するようにしました。以前は有効なコネクターIDが無効と誤認されていました。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合のSQLテンプレートレンダリングを修正しました。DorisのバッチインサートはDoris互換の構文とテキスト・バイナリ値のエスケープを使用し、MySQLテンプレートはエスケープされたドル記号を正しく扱います。

- [#18859](https://github.com/emqx/emqx/pull/18859) 設定更新時にHTTPヘッダー名の大文字・小文字のみ変更すると保存済み値が消失する問題を修正しました。

- [#18941](https://github.com/emqx/emqx/pull/18941) 高負荷書き込み時にGreptimeDBコネクターが接続・切断を繰り返す問題を修正しました。ヘルスチェックは保留中の書き込み待ちをせず、GreptimeDBが応答しない場合のみ失敗します。

- [#18945](https://github.com/emqx/emqx/pull/18945) RocketMQアクションで、ブローカーに存在しないトピックを扱う際の問題を修正しました。

  名前サーバーにルートがなく、ブローカーがトピックを自動作成しない場合（例：Alibaba Cloudの名前空間単位トピック作成）、すべてのメッセージが`case_clause`エラーで破棄され、ログにメッセージ全体が毎回書き込まれていました。現在は：

  - プレースホルダーなしのトピックを持つアクションは毎回ヘルスチェックで存在確認し、存在しない場合はトピック名とネームスペースを含むメッセージで`disconnected`を報告し、メッセージはバッファに保持されリトライされます。トピック作成後の最初のヘルスチェックで回復します。
  - プレースホルダーありのトピックが存在しない場合は読みやすい`topic_not_found`エラーで破棄され、ログにペイロードは含まれません。
  - ネームスペース設定時、デフォルトトピック`TBW102`は`<namespace>%TBW102`としてリクエストされていましたが存在しないため、Javaクライアントと同様にベア名でリクエストされるようになりました。

  また、プロデューサーが稼働していない間に2分毎に発生・解除されていたコネクターアラームを修正しました。名前サーバーは120秒後にアイドル接続を切断し、クライアントは直ちに再接続します。

- [#18987](https://github.com/emqx/emqx/pull/18987) ヘルスチェックのタイムアウト時に`resource_opts.health_check_timeout`が適用されない統合を修正しました。

  対象は以下の統合です：

  - Cassandraコネクター
  - DynamoDBコネクター
  - GCP PubSubコンシューマソース
  - IoTDBコネクター（Thriftドライバー）
  - Snowflake集約コネクター
  - SQLServerコネクター
  - TDEngineコネクター
  - MySQLコネクター
  - Dorisコネクター
  - Postgresコネクター

- [#19108](https://github.com/emqx/emqx/pull/19108) 高負荷時にGCP Pub/Sub ProducerおよびHTTPアクションがリモートサーバー切断時に稀に`{error,closed}`を回復不能エラーとして報告する問題を修正しました。これらのエラーは回復可能として扱われます。

- [#19313](https://github.com/emqx/emqx/pull/19313) HTTPベースコネクター（HTTP Server、GCP Pub/Sub Producer、Couchbase、Snowflake）で応答なし接続検出を改善しました。

  以前はリクエスト応答待ちの接続が`resource_opts.request_ttl`＋`max_inactive`経過後に再接続されていました。大きな`request_ttl`は再接続遅延を招き、`request_ttl = infinity`は再接続を妨げていました。

  現在はリクエスト応答待ちで接続を通じてリクエスト送信が60秒以上ない場合、または`max_inactive`がそれ以上なら`max_inactive`経過で再接続します。デフォルト設定（`request_ttl`45秒、`max_inactive`10秒）は影響を受けません。

  この変更は`request_ttl`が約50秒以上のコネクターに影響します。60秒以上応答がかかる可能性がある場合は`max_inactive`を最長応答時間以上に設定してください。

#### Clustering

- [#17995](https://github.com/emqx/emqx/pull/17995) 永続化された`mqtt.max_packet_size`がローカル設定と異なるクラスター参加時にノードが終了する問題を修正しました。EMQXはリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQXアプリケーション起動時に同期済み設定からリスナーを作成します。

- [#17999](https://github.com/emqx/emqx/pull/17999) コミュニティ（シングルノード）ライセンスのノードがクラスタリング対応ライセンスを持つピアのクラスターに参加する際に発生する起動クラッシュループを修正しました。

  以前はピアのライセンス同期前にクラスターメンバーシップが確立されると、ノードは`SINGLE_NODE_LICENSE`エラーで起動拒否され、自動再起動監督下でクラッシュループしていました。現在はクラスタリングライセンスの同期を待つ猶予期間を設けています。猶予期間終了後もクラスタリングライセンスがない場合は参加拒否されます。

- [#18077](https://github.com/emqx/emqx/pull/18077) ノードが完全起動前に`cluster join`要求（CLIまたはAPI）を受け取るとクラッシュする問題を修正しました。参加時に内部データベースが起動中のアプリケーションで再起動され、ノード全体がダウンしていました。現在は明確なエラーメッセージで拒否し、ノード完全起動後に再試行するよう案内します。

- [#18347](https://github.com/emqx/emqx/pull/18347) Mnesia RocksDBバックエンドで、コアノードがオフライン中にキー削除が行われた際にテーブル不整合が発生する問題を修正しました。これによりダッシュボードログインロックの解放遅延やEMQXスキーマレジストリのディスク容量浪費が発生していました。

- [#18537](https://github.com/emqx/emqx/pull/18537) クラスターリンクで一時的なメッセージ転送接続エラーを回復可能として分類するよう修正しました。ネットワークの一時的障害で影響を受けたメッセージはバッファリングされリトライされ、失敗としてカウントされません。

- [#19136](https://github.com/emqx/emqx/pull/19136) クラスターリンクでピアクラスター接続が失われた際に飛行中のメッセージが破棄される問題を修正しました。接続タイムアウト、DNS解決失敗、トランスポートエラーなど接続が失われたまたは確立されなかったことを示す失敗は回復可能として扱われ、影響を受けたメッセージはリクエスト期限までリトライされます。

- [#19144](https://github.com/emqx/emqx/pull/19144) クライアント切断時にセッションレジストリクリーンアップ処理が停止する問題を修正しました。切断クライアントに遭遇しても古い登録削除を継続します。

- [#19160](https://github.com/emqx/emqx/pull/19160) コアノードのクラスター参加・離脱時に発生する`mria`クラッシュを修正しました。

#### Configuration Management

- [#17773](https://github.com/emqx/emqx/pull/17773) クラスターRPC層が予期しない理由で中断した際に設定更新コマンド（REST APIおよびCLI）が`function_clause`クラッシュレポートを出す問題を修正しました。例えばノード起動や復旧中にクラスターRPCテーブルが未準備の場合です。現在は構造化エラーとして呼び出し元に返されます。

- [#18277](https://github.com/emqx/emqx/pull/18277) `cluster.hocon`への設定変更永続化の信頼性を改善しました。更新はファイルを原子置換する前に書き込みと同期を行い、バックアップ用の前ファイル読み込み失敗が新設定保存を妨げなくなりました。

- [#18383](https://github.com/emqx/emqx/pull/18383) `PUT /configs`で無効なUnicodeエスケープシーケンスを含む設定を送信すると内部エラーになる問題を修正しました。現在は無効なエスケープを特定した検証エラーを返します。

- [#18444](https://github.com/emqx/emqx/pull/18444) 設定ファイルでバイトサイズ単位`b`および`B`が引用符必須だった問題を修正しました。

  `max_packet_size = 1MB`は許容されていましたが、`max_packet_size = 1B`は解析失敗し`"1B"`と書く必要がありました。現在はすべてのバイトサイズ単位で引用符なしを許容します。

- [#18464](https://github.com/emqx/emqx/pull/18464) 設定更新中にExHookサーバーが不健康になるとExHookマネージャーが稀にクラッシュする問題を修正しました。マネージャーは設定されたサーバー順序を保持し、サーバー再接続中も設定変更を継続処理します。

- [#19120](https://github.com/emqx/emqx/pull/19120) `emqx ctl conf load --merge`および`PUT /api/v5/configs?mode=merge`で、読み込んだ設定に含まれないフィールドの保存値をデフォルトにリセットせず保持するよう修正しました。マージは既存フィールドを要求せず、`authorization.sources`が省略されても保存済みの認可ソースを維持します。置換モードは変更ありません。

- [#19163](https://github.com/emqx/emqx/pull/19163) `emqx ctl conf load --namespace <ns> --merge`が読み込んだ設定をネームスペースの保存設定にマージするよう修正しました。以前はグローバル設定にマージされ、グローバル値がネームスペースにコピーされていました。

#### Access Control

- [#17646](https://github.com/emqx/emqx/pull/17646) JWT認証で使用するJWKS取得クライアントのHTTP/1.1準拠問題を修正しました。旧バージョンはErlang/OTPの`inets` HTTPクライアントの長年のデフォルトにより空の`TE:`ヘッダーを送信していました（`inets` 9.4.2 / OTP 28.1で修正済み）。一部のIDプロバイダー（特にPingFederate）がこれを拒否します。EMQXはJWKS取得時に明示的で有効な`TE: trailers`ヘッダーを送信します。

- [#17975](https://github.com/emqx/emqx/pull/17975) `/tracing`設定エンドポイント（`PUT /api/v5/tracing`）をグローバル管理者のみに制限しました。ネームスペースのダッシュボード管理者およびAPIキーはグローバル`[trace]`設定を変更できなくなり、HTTP 403で拒否されます。

- [#18009](https://github.com/emqx/emqx/pull/18009) ダッシュボードユーザーAPIでデフォルト管理者の注釈（説明）だけを編集するとエラーになる問題を修正しました。

  ユーザーAPIはロールの暗黙的完全セットと一致するスコープリスト（および`unset`値）を「明示的スコープなし」と同等に扱い、管理者の読み取り-修正-書き込みが失敗しなくなりました。該当ユーザーは将来互換性のある暗黙スコープを保持します。

- [#18196](https://github.com/emqx/emqx/pull/18196) スコープが空白で作成されたAPIキーの更新時エラーを修正しました。

  APIキー作成・更新リクエストはロールの暗黙的デフォルト（および`unset`値）と一致するスコープリストを「明示的スコープなし」と同等に扱い、読み取りで返された値を再送信しても失敗しません。該当キーは将来互換性のある暗黙スコープを保持し、ダッシュボードユーザーと整合します。

- [#18221](https://github.com/emqx/emqx/pull/18221) デフォルト管理者ユーザーが起動時に明示的スコープリストで作成される問題を修正しました。

  デフォルト管理者はロールの暗黙的デフォルトスコープ（`unset`表示）に従い、将来リリースで追加されたスコープを自動的に取得します。既存の明示的リストを持つデフォルト管理者レコードは起動時に暗黙形式に更新されます。

- [#18222](https://github.com/emqx/emqx/pull/18222) ネームスペース管理者APIキーはネームスペースダッシュボードユーザーと同じデフォルトスコープリストを取得します。特に`publish`スコープはデフォルトから除外されます。`publish`はグローバル専用APIであり、ネームスペースAPIキーは使用できません。`publish`を含む明示的スコープリストで新規作成または既存APIキーの変更は検証エラーとなります。既存APIキーは影響を受けず、保存済みスコープリストはそのまま機能します。

- [#18225](https://github.com/emqx/emqx/pull/18225) APIキーのブートストラップファイルに含まれるスコープが読み込み時に削除される場合の警告を改善しました。削除理由（不明なスコープ名、パブリッシャーロールに許可されないスコープ、他のスコープと併用不可の特権スコープ）ごとに削除されたスコープ名をグループ化して報告します。以前はすべて不明なスコープ名として報告していました。

- [#18315](https://github.com/emqx/emqx/pull/18315) MQTTファイル転送のファイル一覧およびダウンロードRESTエンドポイントをグローバル（非ネームスペース）ダッシュボードユーザーおよびAPIキーのみに制限しました。ネームスペースユーザーおよびAPIキーは自身のネームスペース外のクライアントがアップロードしたファイルを読み取れなくなりました。

- [#18576](https://github.com/emqx/emqx/pull/18576) OIDC SSO設定API（`GET /api/v5/sso/oidc`）は、クライアントJWKSが未設定の場合に`client_jwks`をCLI出力と一致する`none`で返すようになりました。以前は未設定でも`******`でマスクされていました。設定済みのクライアントJWKSはマスクされたままです。

- [#18630](https://github.com/emqx/emqx/pull/18630) ネームスペース管理者APIキーは、ネームスペースロールが保持できないスコープ（例：`gateways`や`audit`）で作成、更新、ブートストラップできなくなりました。これは既存のダッシュボードユーザールールと一致します。

  既に該当スコープを持つネームスペースAPIキーはローテーションまで有効です。ローテーションしてください。

- [#18681](https://github.com/emqx/emqx/pull/18681) REST API認証エラーメッセージを対象エンドポイントの受け入れ仕様に合わせて修正しました。APIキーを拒否するエンドポイント（例：`POST /api/v5/logout`）で拒否されたベアラートークンや認可ヘッダー欠落はAPIキー使用を示唆しません。メッセージは`api_key.bootstrap_file`設定キーを名前に含みません。

- [#18724](https://github.com/emqx/emqx/pull/18724) ダッシュボードSSO OIDCは、発行者URLスキームとTLSオプションが矛盾する設定（`https`でTLS無効、`http`でTLS有効）を設定時に拒否するようになりました。以前は不明瞭なTLSエラーで繰り返し失敗したり、TLSオプションを無視していました。

- [#18737](https://github.com/emqx/emqx/pull/18737) 認証・認可リクエストテンプレートで`${peerport}`が空文字列になる問題を修正しました。

  さらに`${peername}`をクライアント情報に追加しました。これはクライアントのアドレスとポート（例：`192.168.0.1:51544`）としてレンダリングされます。

- [#18883](https://github.com/emqx/emqx/pull/18883) 監査ログの閲覧をグローバルユーザーに制限しました。監査ログはすべてのネームスペースの操作を記録するため、グローバル管理者およびグローバルビューアのみが`GET /api/v5/audit`で閲覧可能です。ネームスペースに属するダッシュボードユーザーおよびAPIキーは閲覧できません。

- [#18904](https://github.com/emqx/emqx/pull/18904) 有効なダッシュボードSSOバックエンドの作成・更新時に、リソースが開始タイムアウトまで`connecting`状態のままの場合に内部エラーで失敗する問題を修正しました。

  バックエンドはリソースIDで追跡され、開始タイムアウト後にクリーンアップされます。

- [#18963](https://github.com/emqx/emqx/pull/18963) `POST /api/v5/api_key`でリクエストボディの任意フィールド`desc`または`enable`が省略された場合にHTTP 500を返す問題を修正しました。キーは空のノートで作成され、デフォルトで有効になります。APIキーのスキーマに含まれないフィールド（例：`description`）は引き続きリクエスト検証で無視されます。

- [#18964](https://github.com/emqx/emqx/pull/18964) SCRAM HTTP認証バックエンドがダッシュボードから送信されるOAuth2設定を拒否する問題を修正しました。OAuth2有効の`SCRAM`＋`HTTP Server`認証器作成は成功し、アクセストークンはユーザー照会リクエストの`Bearer`認可ヘッダーとして送信されます。

- [#19003](https://github.com/emqx/emqx/pull/19003) `PUT /api/v5/api_key/:name`を強化し、リクエストボディに存在するフィールドのみ更新するようにしました。以前は部分更新で言及されていないフィールドも書き換えられ、管理者が意図せずAPIキーの権限を変更する可能性がありました。このエンドポイントは管理者権限が必要です。

- [#19115](https://github.com/emqx/emqx/pull/19115) プラグイン設定読み取りエンドポイント（`GET /api/v5/plugins/:name/config`および`GET /api/v5/plugins/:name/config/download`）をグローバル管理者に制限しました。

- [#19125](https://github.com/emqx/emqx/pull/19125) ネームスペースダッシュボードユーザーとAPIキーのデフォルトスコープの不整合を修正しました。

  - 明示的スコープリストなしのネームスペース管理者はグローバル管理者のスコープを取得していました。これはユーザー作成・更新時に`"scopes": "unset"`を指定した場合や、更新でデフォルトスコープリストを変えずに送信した場合に発生しました。現在はネームスペース管理者のデフォルトを取得します。
  - ネームスペースビューアは`scopes`なしで作成するとネームスペース管理者より多くのスコープ（`gateways`、`publish`、`audit`）を持っていました。ネームスペースビューアと対応APIキーは管理者と同じ管理スコープを持ち、ログイン専用スコープは含みません。ビューアは`gateways`、`publish`、`audit`、`mfa_management`を持てなくなりました。
  - 起動時にEMQXは既存のネームスペースビューアの保存済みスコープリストから`gateways`、`publish`、`audit`、`mfa_management`を削除します。このビューアはゲートウェイエンドポイントの読み取り権限を失います。`publish`と`audit`エンドポイントは既にネームスペースユーザーに拒否されていました。既存APIキーの保存済みスコープリストは変更されません。

#### Data Backup

- [#17806](https://github.com/emqx/emqx/pull/17806) データバックアップのインポート・エクスポートエンドポイントを最小権限の原則に合わせました。`user_management`と`api_key_management`の両方を含まないスコープセットのダッシュボードユーザーは、`dashboard_users`や`api_keys`テーブルセットを含むアーカイブのインポート・エクスポートができなくなりました。グローバル管理者および必要なスコープを持つAPIキー呼び出しは影響を受けません。

- [#17807](https://github.com/emqx/emqx/pull/17807) ネームスペース管理者は分離されたデータバックアップ領域を持ちます。データバックアップエンドポイント（`/data/export`、`/data/import`、`/data/files`、`/data/files/:filename`）でのエクスポート、アップロード、一覧表示、ダウンロード、インポート、削除は自身のネームスペースのバックアップにのみ作用します。ネームスペース管理者はグローバルバックアップや他ネームスペースのバックアップを閲覧・ダウンロード・削除できなくなりました。

  グローバル管理者は引き続きデフォルトでグローバルバックアップを管理でき（本変更前に作成されたものも含む）、`GET`/`DELETE /data/files`および`GET /data/files/:filename`に`namespace`クエリパラメータを渡して特定ネームスペースのバックアップを確認・削除できます。

- [#18008](https://github.com/emqx/emqx/pull/18008) データバックアップ: グローバル管理者は、`namespace` クエリパラメータを渡すことで名前空間付きバックアップのインポートまたはアップロードが可能になりました。これは、一覧表示やダウンロードと一貫しています。以前は、名前空間付きバックアップを直接インポートすると失敗しましたが、先にアップロードすると（静かにグローバルスコープに移動して）成功していました。これらの動作は現在同じになっています。名前空間付き管理者は、すべての操作において自分の名前空間に制限され続けます。

- [#18164](https://github.com/emqx/emqx/pull/18164) 名前空間内でのバックアップインポート時のフィードバックを改善しました。対象の名前空間に属さないアーカイブ（例えば別の名前空間からエクスポートされたものやグローバルバックアップ）をインポートしようとした場合、何もインポートされず成功したように見えるのではなく、明確なエラーを返すようになりました。グローバル管理者は引き続き `namespace` クエリパラメータを使って特定名前空間のバックアップを復元できます。

  グローバルバックアップは完全なクラスターのスナップショットになりました。グローバルエクスポートはすべての名前空間の設定を含み、グローバルインポートは各名前空間の設定をそれぞれの名前空間に復元します。名前空間を持たないクラスターは、以前とまったく同じアーカイブを生成・読み込みします。

- [#18204](https://github.com/emqx/emqx/pull/18204) インポート時のデータバックアップアーカイブの検証を強化し、バックアップファイルの内容が意図されたテーブルにのみ復元されるようにしました。

- [#18372](https://github.com/emqx/emqx/pull/18372) 名前空間のバックアップファイル操作が常にその名前空間のバックアップディレクトリ内に留まることを保証しました。`.`、`..`、パス区切り文字を含む名前など、ディレクトリ名として使用できない名前空間に対するバックアップ操作は利用できません。

- [#18423](https://github.com/emqx/emqx/pull/18423) 名前空間付き管理者によるデータバックアップのインポートは、その名前空間の設定のみに適用されるようになりました。認証、認可、ExHook、リスナーなど名前空間設定内のクラスター全体の設定は、グローバル設定に書き込まれる代わりに警告を出してスキップされます。

- [#18466](https://github.com/emqx/emqx/pull/18466) 名前空間名に特殊文字を含む名前空間のバックアップファイル一覧表示を修正しました。

  以前は、`*`、`?`、`{`、`}`、`[`、`]` などの文字を含む名前空間のバックアップファイルがディスク上に存在していても、バックアップファイル一覧が空でした。現在は名前空間名をリテラルのディレクトリ名として扱います。

- [#18677](https://github.com/emqx/emqx/pull/18677) データバックアップ要求の監査記録に、対象となった名前空間を識別できる情報を追加しました。以前は異なる名前空間でのエクスポート、インポート、アップロード、削除操作が同一の監査記録に見え、どの名前空間のバックアップに影響があったか判別できませんでした。監査ログはリクエストに含まれるクエリパラメータも記録します。

- [#18826](https://github.com/emqx/emqx/pull/18826) バックアップインポート開始前にクラスター内のすべてのノードが同じバージョンを実行していることを確認するようになりました。

  ローリングアップグレード中のインポートは、まだアップグレードされていないノードが異なる解釈をする呼び出しを通じてバックアップを適用する可能性がありました。現在は開始前に停止し、アップグレードが必要なノードを特定してクラスターを元の状態に保ちます。

- [#18886](https://github.com/emqx/emqx/pull/18886) EMQX Backup Sync の間隔およびタイムアウト値の検証を追加し、HTTP同期が成功している場合に誤検知されるTLS証明書パスのエラーを抑制しました。

#### マルチテナンシー

- [#18227](https://github.com/emqx/emqx/pull/18227) 削除された管理名前空間のクライアントが、非同期のクライアントキック処理中に一時的に名前空間のレート制限なしでパブリッシュできてしまう問題を修正しました。

- [#18539](https://github.com/emqx/emqx/pull/18539) 再接続時に異なる名前空間に属する永続セッションを追跡しないマルチテナンシークライアントリストの問題を修正しました。

  以前は、クライアントが既存のセッション（`clean_start=false`）を再開した後に名前空間が変わると、`GET /api/v5/mt/ns/{ns}/client_list` は古い名前空間のリストにクライアントを表示し続け、新しい名前空間のリストには含まれませんでした。現在はクライアントリストと名前空間ごとのクライアント数が常にクライアントが接続した名前空間を反映します。これにより、永続セッション再開後にクライアントがリストから消える問題も修正されました。

- [#18774](https://github.com/emqx/emqx/pull/18774) リソースのクリーンアップ中に削除されたマルチテナンシー名前空間にクライアントが接続できてしまう問題を修正しました。

#### ゲートウェイ

- [#17556](https://github.com/emqx/emqx/pull/17556) OCPPゲートウェイがリスナーの `enable_authn` オプションを共有認証フローに渡さなかった問題を修正しました。これはオプションが誤ったクライアント情報キーに保存されていたためです。

- [#17796](https://github.com/emqx/emqx/pull/17796) UDPソースポートが最近切断されたデバイスで使用されていた場合に、新しいデバイス接続時に MQTT-SN ゲートウェイクラッシュが発生する問題を修正しました。古いチャネルは正常に終了され、新しい接続は新規セッションとして処理されます。

- [#17805](https://github.com/emqx/emqx/pull/17805) ゲートウェイの再ロードが、前回のロードが途中で中断された後に `already_started` エラーで失敗する問題を修正しました。失敗した試行のロッカープロセスは自動的に回収され、次のロードや再試行はクリーンな状態から開始されます。

- [#17815](https://github.com/emqx/emqx/pull/17815) UDPソースタプルが変更または再利用された場合の MQTT-SN UDPセッションルーティングを修正しました。

  MQTT-SN UDPリスナーは、`esockd_udp_proxy` を通じてパケット内の ClientId によってパケットをルーティングし、スリープ中のセッションが異なるUDPソースタプルから再開できるようにし、再利用されたUDPソースタプルが別のClientIdのパケットを古いセッションに届けることを防ぎます。

- [#18504](https://github.com/emqx/emqx/pull/18504) STOMPフレームのエスケープされたヘッダー文字とCRLF行末の解析を修正しました。

  STOMPゲートウェイはSTOMP 1.2の仕様に従い、ヘッダー名と値内のエスケープシーケンス `\c`、`\r`、`\n`、`\\` をデコードします。CONNECTおよびCONNECTEDフレームは例外で、STOMP 1.0との互換性のためヘッダーのエスケープを行いません。未定義のエスケープシーケンスはフレームエラーとして拒否されます。

  また、フレームおよびハートビートでCRLF（`\r\n`）の行末を受け入れるようになりました。修正前はCRLF行末を使うクライアントが接続できませんでした。

- [#18776](https://github.com/emqx/emqx/pull/18776) MQTT-SNは、スリープ中のクライアントがスリープ時間を超過した場合に設定されたWillメッセージをパブリッシュし、クライアントが正常に切断した場合はWillメッセージをパブリッシュしなくなりました。

- [#18842](https://github.com/emqx/emqx/pull/18842) ゲートウェイ接続は、認証バックエンドから返される `clientid_override` 値を無視するようになりました。これはゲートウェイプロトコルでサポートされていません。発生時には警告がログに記録されます。

  ゲートウェイ接続のマウントポイントテンプレートは、認証結果がマージされた後の共有ゲートウェイ認証フローで評価されます。

#### プラグイン

- [#17861](https://github.com/emqx/emqx/pull/17861) ノードの起動時またはクラスター再参加時に、クラスターのプラグイン設定に存在しないローカルプラグインパッケージを削除しないようにして、以前のプラグイン起動動作を復元しました。

- [#17884](https://github.com/emqx/emqx/pull/17884) クラスターのプラグイン設定に存在せず、ローカルで実行されていない古い展開済みプラグインディレクトリをプラグイン管理HTTP APIが無視するように修正しました。

  これらの古いパッケージはプラグイン一覧、詳細、設定、スキーマのレスポンスに表示されず、プラグイン操作APIから操作できず、HTTPインストールAPIで同じパッケージの再インストールを妨げなくなりました。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。

  EMQXは、プラグインパッケージが展開されているが `plugins.states` で有効化も無効化もされていない場合、起動時およびHTTP APIアクセス時にエラーをログに記録します。

- [#17932](https://github.com/emqx/emqx/pull/17932) CLI経由でプラグインをインストールする際の `failed_to_get_plugin_config_from_cluster` 警告の多発を修正しました。

  `emqx ctl plugins install` コマンドは現在、HTTP APIの動作に合わせて `fresh_install` モードでプラグインをインストールし、新規インストールプラグインのクラスター設定検索をスキップするため、クラスター内のすべてのノードでの `config_not_found_on_node` 警告の繰り返しを回避します。

  また、クラスタ全体インストール用の `--cluster` フラグを追加しました。指定すると、プラグインパッケージがすべての稼働中ノードに一括配布・インストールされます。

- [#18018](https://github.com/emqx/emqx/pull/18018) プラグインパッケージのインストール時に、パッケージのアプリケーション宣言、設定スキーマ、デフォルト設定を検証する前にコードを読み込んでいた問題を修正しました。

- [#18153](https://github.com/emqx/emqx/pull/18153) ルートJSON値の型が誤っている場合に、プラグイン設定APIが `500 INTERNAL_ERROR` を返す代わりに読みやすい検証エラーを返すように修正しました。

- [#18333](https://github.com/emqx/emqx/pull/18333) `emqx_plugins` をアプリケーション依存リストに宣言するプラグインのノード再起動後の起動問題を修正しました。

  プラグインはプラグインサブシステムの起動中に起動されます。`emqx_plugins` を依存に宣言したプラグインはプラグインサブシステムの起動完了を待つため、起動がタイムアウトし、ノード再起動後にプラグインが有効だが実行されていない状態になっていました。EMQXはこの依存宣言を無視し、プラグイン作者に削除を促す警告をログに出します。

  タイムアウトでプラグイン起動に失敗した場合、エラーログにその時点で実行されていなかった依存アプリケーションが一覧表示されます。

- [#18337](https://github.com/emqx/emqx/pull/18337) EMQXのすべてのアプリケーションが起動した後にプラグインを起動するようにしました。プラグインは `applications` リストに任意のEMQXアプリケーションを宣言可能です。以前は、起動シーケンスの後半で起動するアプリケーション（例: `emqx_management`）を宣言したプラグインはノード再起動後に起動に失敗していました。

- [#18468](https://github.com/emqx/emqx/pull/18468) ホットアップグレード（relup）プラグインが、ファイルを変更する前にターゲットバージョン文字列の検証とアップグレードパスの互換性チェックを行うようになりました。互換性がないか不正なアップグレードパッケージは、インストール済みリリースを削除・上書きせずに拒否されます。

- [#18540](https://github.com/emqx/emqx/pull/18540) `emqx_relup` プラグインパッケージにデフォルト設定ファイル（`priv/config.hocon`）を同梱しました。プラグインインストール時に繰り返し発生していた `failed_to_copy_plugin_default_hocon_config` 警告が解消されます。

- [#18891](https://github.com/emqx/emqx/pull/18891) EMQX 6.xでSync Requestプラグインのインストールと起動が `missing_i18n_ref` エラーで失敗する問題を修正しました。プラグインは正常に起動し、APIエンドポイントが利用可能になります。

- [#18957](https://github.com/emqx/emqx/pull/18957) ダッシュボードからプラグインパッケージをアップロードすると、パッケージのtarballがプラグインインストールディレクトリに既に存在していて展開されていない場合に `ALREADY_INSTALLED` と応答してインストールを拒否するバグを修正しました。アップロードはまずインストール許可リストを通過し、許可されていないパッケージは `403 FORBIDDEN` と `emqx ctl plugins allow` の指示を返します。中断または失敗したインストールの残骸（読み取り可能な `release.json` を持たないディレクトリや、展開されていない宣言済みアプリケーションのマニフェスト）はインストールと誤認されず、削除されてアップロードされたパッケージはクリーンなディレクトリに展開されます。アプリケーションがまだロードされているインストールは削除されず、`plugin_is_in_use` で拒否され、プラグインを停止する必要があります。拒否または失敗したインストールは置き換えたパッケージファイルを削除しないため、ローカルのインストール済みパッケージが残り、拒否されたアップロード後も修復に使用可能です。置き換え対象のパッケージファイルが読み取れない場合はアップロードが拒否されます。プラグインが完全にインストール済みのノードは、ファイルと一致するパッケージを保持します。

- [#19195](https://github.com/emqx/emqx/pull/19195) プラグインパッケージ名の検証を強化しました。

#### REST API

- [#18069](https://github.com/emqx/emqx/pull/18069) ファイル転送API（`GET /api/v5/file_transfer/files`）で、ファイル名に非ASCII文字（例：漢字）を含むファイルの一覧取得が500エラーになる問題を修正しました。

- [#18114](https://github.com/emqx/emqx/pull/18114) ノードがクラスターに参加中にダッシュボードのメトリクスAPI（`GET /api/v5/monitor_current` と `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加中のノードがアプリケーションを再起動している間はメトリクスのサンプリングに失敗しますが、この失敗を許容し、APIは残りの到達可能なノードの集計結果を返し、警告をログに出すようにしました。これによりリクエスト全体の失敗を防ぎます。

  また、`DELETE /api/v5/monitor` の成功時に毎回ログされていた不要な `clear_monitor_metrics_rpc_errors` 警告も修正しました。

- [#18287](https://github.com/emqx/emqx/pull/18287) クラスター内のノードがリクエスト処理中に到達不能または障害が発生した場合のREST APIのレジリエンスを改善しました。以前はRPCが完了しないと不透明な500エラーを返したり、一部の処理が失敗しても成功と報告することがありましたが、現在は説明的なエラー応答を返し、クラスター全体の読み取りは到達可能なノードの結果にグレースフルにフォールバックします。

  影響を受ける領域には、プラグインの一覧・詳細取得、クライアント一覧（v2）、トレースログのストリーミング・ダウンロード、特定ノードからのHOCON形式設定読み取り、特定ノードの遅延メッセージ削除、トピックメトリクスリセット、データバックアップインポート、ノードごとのアクション/ソース操作、ルール一覧、ファイル転送ダウンロード、メッセージキュー削除などがあります。保持メッセージの再インデックスやセッションテイクオーバーも到達不能ノードを許容するようになりました。

- [#18509](https://github.com/emqx/emqx/pull/18509) `GET /clients/{clientid}/mqueue_messages` と `GET /clients/{clientid}/inflight_messages` のメッセージページングを修正しました。

  これらのAPIは1ページのペイロードサイズを `max_payload_bytes` パラメータ（デフォルト1MB）で制限しています。制限でページが途中で切られた場合、返される `meta.position` が省略されたメッセージの先を指していたため、次ページのリクエストでそれらのメッセージがスキップされることがありました。これにより、APIが返すメッセージ数より `mqueue_len` のカウントが多く見えるなどの問題が発生していました。現在は `meta.position` が最後に返したメッセージを指し、次ページは省略された最初のメッセージから続きます。

- [#18544](https://github.com/emqx/emqx/pull/18544) メモリセッションクライアントの最終ページで `GET /clients_v2` がカーソルを返し、そのカーソルを使うと空ページが返る問題を修正しました。結果がこれ以上ない場合はカーソルを返さなくなりました。

- [#18558](https://github.com/emqx/emqx/pull/18558) `GET /clients_v2` で `fields` クエリパラメータが無視される問題を修正しました。

- [#18600](https://github.com/emqx/emqx/pull/18600) 永続セッション有効時のクライアント一覧APIのフィルタリングを修正しました。

  `GET /api/v5/clients` は切断済みの永続セッションをすべて結果に追加しており、`conn_state`、`username`、`clientid` などのクエリフィルタを無視していました。例えば `conn_state=connected` でも切断済み永続セッションが返されていました。現在は切断済み永続セッションにもフィルタが適用されます。

  フィルタ適用時に切断済み永続セッションが存在すると、誤った数を報告する代わりに `meta.count` フィールドを省略します。`conn_state=connected` のクエリは正確な `meta.count` を維持します。

- [#18619](https://github.com/emqx/emqx/pull/18619) `GET /nodes/{node}` が、APIの生存確認とノード情報取得RPCの間に対象ノードが到達不能になると400 Bad Requestではなく500 Internal Server Errorを返す問題を修正しました。例えばノードが同時にクラスターを離脱した場合などです。

- [#18817](https://github.com/emqx/emqx/pull/18817) `PUT /api/v5/telemetry/status` がリクエストボディに `enable` フィールドがない場合に Erlangスタックトレース付きで `500 INTERNAL_ERROR` を返す問題を修正しました。

  現在は検証メッセージ付きの `400 BAD_REQUEST` を返します。APIドキュメントは `enable` を必須にし、デフォルト値の記載を削除しました。このエンドポイントはこれまでデフォルト値を適用していませんでした。

- [#18860](https://github.com/emqx/emqx/pull/18860) クライアントメッセージページングで最終ページに継続位置を返す問題を修正しました。

  `GET /clients/{clientid}/mqueue_messages` と `GET /clients/{clientid}/inflight_messages` は、メッセージがこれ以上ない場合に `meta.position` を `end_of_data` と返すようになりました。APIクライアントは追加の空ページを要求せずに停止できます。

- [#19116](https://github.com/emqx/emqx/pull/19116) REST APIリクエストに非テキストバイト（PEMファイルが期待されるところにDER証明書など）が含まれる場合のエラー応答を改善しました。応答は理由と値のサイズを報告し、入力全体をバイト値のリストとして引用したり、バイナリ値でないと誤報告したりしません。

  フリーフォーム設定値は無効な入力の代わりに変換エラーを保持しなくなりました。

#### オブザーバビリティ

- [#17708](https://github.com/emqx/emqx/pull/17708) ロガーフォーマッターのクラッシュを修正し、一部のデバッグレベルのトレースイベントが `FORMATTER CRASH` 行に置き換わる問題を解消しました。

  クラッシュは、ログフィールドがタプル値（例: `authenticator_result` と `authentication_result` の `result` フィールド）を持ち、かつアクティブなフォーマッター設定に `chars_limit` がない場合に発生していました。その結果、どの認証器が接続を受け入れまたは拒否したかを示すイベントがトレース出力に欠落していました。これらのイベントは現在正しくフォーマットされます。

- [#17886](https://github.com/emqx/emqx/pull/17886) パブリッシュのクォータ超過パケットメトリクスを Prometheus に `emqx_packets_publish_quota_exceeded` として公開しました。

- [#18521](https://github.com/emqx/emqx/pull/18521) 強制シャットダウン制限（`force_shutdown.max_mailbox_size` または `force_shutdown.max_heap_size`）を超えた接続のシャットダウンレポートにクライアント識別情報を追加しました。

  シャットダウン理由に `label` フィールドが含まれます。確立済み接続の場合はクライアントID、CONNECT完了前にシャットダウンされた接続の場合はリスナー名とピアアドレスが格納されます。以前は制限値と測定値のみで、どのクライアントがシャットダウンされたか判別できませんでした。

- [#18684](https://github.com/emqx/emqx/pull/18684) OpenTelemetryトレーシング有効時に、MQTT 5クライアントのCONNECTパケットがwill User-Propertyエントリを含む場合の接続クラッシュを修正しました。

- [#18697](https://github.com/emqx/emqx/pull/18697) SSO認証ユーザーによる監査ログクエリでエラーが返る問題を修正しました。

- [#18879](https://github.com/emqx/emqx/pull/18879) ロールベースアクセス制御で拒否されたリクエストの監査記録に、認証済みダッシュボードユーザーまたはAPIキーとリクエストのパスパラメータを含めるようにしました。

  これ以前は、認証に成功してもロールベースアクセス制御で拒否されたリクエストは `source` が空で `http_request.bindings` がなく、`GET /api/v5/audit` で誰がリクエストを行い何を対象にしたかが表示されませんでした。未認証リクエストの記録は変更ありません。

- [#19148](https://github.com/emqx/emqx/pull/19148) `license_expiry` アラームに、ライセンスがまもなく期限切れになるか既に期限切れかを示すメッセージと期限日を含めるようにしました。以前はアラーム名のみで、期限切れまで30日未満の場合でも期限切れと誤解されていました。アラーム詳細に `days_left` フィールドを追加し、アラームが有効な間は詳細とメッセージを最新の状態に保ちます。

#### CLI

- [#18590](https://github.com/emqx/emqx/pull/18590) ノードが稼働していない場合の `emqx stop` の出力を修正しました。

  コマンドは `Node <name> not responding to pings.` を2回報告し、その後 `Graceful shutdown failed PID=[]` で失敗していました。現在は到達不能ノードを1回だけ報告し、見つからないノードに対してシャットダウン失敗を表示しません。終了コードは変更ありません。

- [#18824](https://github.com/emqx/emqx/pull/18824) `emqx ctl listeners` の出力で誤ったフィールド名を修正しました。

  リスナーの有効フラグが `enbale` と表示されていましたが、現在は `enable` と表示されます。これを解析するスクリプトは修正が必要です。

- [#18862](https://github.com/emqx/emqx/pull/18862) `emqx_router_tool:scan_missing_routes/1` と `emqx_router_tool:reconcile_missing_routes/1` に渡されるオプションの検証を追加しました。

  無効な `chunk` または `sleep_ms` 値は無視され、スキャンのスロットリングが無効になって全速力で走る問題がありました。現在は不正なオプション名を指定するとエラーを発生させ、誤ったキー（例: `chunks`）も拒否します。

- [#19166](https://github.com/emqx/emqx/pull/19166) `emqx ctl clients stats` コマンドが実行中にクライアントが接続または切断するとエラーで停止し、部分的なCSVファイルを残す問題を修正しました。

#### デプロイメント

- [#17877](https://github.com/emqx/emqx/pull/17877) `emqx-enterprise` Helmチャートがノードのホスト名に `svc.cluster.local` をハードコードしていた問題を修正しました。DNSドメインが `cluster.local` でないKubernetesクラスターでは、ノードが解決不能なFQDNを名乗り、Erlang分散が開始できずクラスター形成に失敗していました。ホスト名はチャートの `clusterDomain` 値に従うようになりました。これはDNSとKubernetesディスカバリ設定に既に適用されていました。

- [#19049](https://github.com/emqx/emqx/pull/19049) 各プラットフォーム向けのオフラインDockerイメージtarballをリリースダウンロードディレクトリに公開しました。ファイル名は `emqx-enterprise-<version>-docker-amd64.tar.gz` と `emqx-enterprise-<version>-docker-arm64.tar.gz` です。

  Snowflake ODBC Dockerイメージ（`-sf` サフィックス付きタグ）の公開を停止しました。既存の `-sf` タグはDocker Hubで利用可能ですが、新リリースには含まれません。

## 6.0.3

*リリース日: 2026-06-17*

EMQX 6.0.3 にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化点

#### セキュリティ強化

- [#17040](https://github.com/emqx/emqx/pull/17040) APIキーによるダッシュボードのユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は、`administrator` ロールを持つAPIキーがHTTP Basic認証を使い、ダッシュボードのユーザー管理エンドポイント `POST/DELETE /users/:username/mfa` と `POST /users/:username/change_pwd` を呼び出せました。これにより、APIキーで他のダッシュボードユーザーのMFAをリセットまたは無効化したり、パスワードを変更したりでき、ヒューマンダッシュボードセッションとマシンAPIキーの分離が回避されていました。

  これらのエンドポイントは現在、APIキー経由のアクセスに対して `401 API_KEY_NOT_ALLOW` を返します。これは `/users`、`/users/:username`、`/logout`、`/api_key` へのAPIキーアクセスをブロックする既存ポリシーと一貫しています。ダッシュボードユーザーは引き続きダッシュボードUIからベアラートークン（JWT）セッションを使って自身のMFAとパスワードを管理できます。

- [#17065](https://github.com/emqx/emqx/pull/17065) ルールエンジンから到達可能なコネクターおよびブリッジ設定に対するSSRF保護を追加しました。

  `rule_engine.ssrf.enable` を `true` に設定すると、EMQXはコネクター、ブリッジ、アクション設定にアウトバウンドSSRFポリシーを適用します。ポリシーは各ターゲットを評価し、`rule_engine.ssrf.deny_hosts` に完全一致するものは即座に拒否し、解決されたIPは `rule_engine.ssrf.allow_cidrs` と `rule_engine.ssrf.deny_cidrs` でチェックされます。デフォルトの拒否範囲にはループバック、リンクローカル（クラウドインスタンスメタデータエンドポイント含む）、RFC1918、ULA、未指定、マルチキャスト範囲が含まれます。チェックは設定更新時に実行され、HTTPの `url` フィールドやすべてのコネクター系の `server`、`servers`、`bootstrap_hosts` フィールドを対象とします。

  この機能はデフォルトで無効です。正当な内部サービスを指すコネクターがある展開との互換性を保つためです。マルチテナントや外部公開環境の運用者は、ネットワーク層のイグレスファイアウォールと合わせて有効化を推奨します。

- [#17173](https://github.com/emqx/emqx/pull/17173) APIキーによるダッシュボードアカウントおよびAPIキーのエクスポート・インポートをデータバックアップエンドポイントで制限しました。

  APIキーで呼び出された `POST /data/export` は、結果のアーカイブから `dashboard_users` と `api_keys` のmnesiaテーブルセットを静かに除外します。APIキーで呼び出された `POST /data/import` は、アップロードされたバックアップにこれらのテーブルセットが含まれる場合に `403 FORBIDDEN` を返します。

  ダッシュボードのベアラートークン（ログイン）呼び出しは影響を受けず、ダッシュボードユーザーは引き続きダッシュボードユーザーとAPIキーを含む完全なデータベースのバックアップと復元が可能です。

  これは権限昇格のギャップを解消します。既存の `/users` と `/api_key` エンドポイントはAPIキーによるダッシュボードログイン認証情報とAPIキー記録へのアクセスを拒否していますが、APIキー保持者はデータバックアップ経由でこれらの制限を回避できていました。

- [#17187](https://github.com/emqx/emqx/pull/17187) 認証不要の `GET /status?format=json` 応答からEMQXリリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョン情報を非認証呼び出し者に漏らさないようにしました。バージョン情報は認証済みのノード情報APIで引き続き取得可能です。

- [#17201](https://github.com/emqx/emqx/pull/17201) アップロードされたtarballのパス・トラバーサルに対するプラグインインストールエンドポイントの強化とインストール許可リストの厳格化を行いました。

  - インストールパスは、プラグインインストールディレクトリ外に展開されるtarballの抽出を拒否します。
  - `emqx ctl plugins allow <name-vsn>` エントリは発行から5分後に期限切れとなり、`emqx ctl plugins allow <name-vsn> sha256:<HEX>` でSHA-256ハッシュに固定可能です。固定ハッシュと一致しないアップロードは `403 Forbidden` で拒否されます。`sha256:` 引数を省略すると、従来通り `<name-vsn>.tar.gz` という名前の任意のペイロードを受け入れます。
  - HTTPプラグインインストールエンドポイント（およびそれをラップするダッシュボードアップロード）での成功したインストールは、即座にクラスター全体で許可エントリを取り消し、同じ許可を異なるtarballに再利用できなくします。

- [#17309](https://github.com/emqx/emqx/pull/17309) PROXY-Protocol v2のSSL Common NameとSubjectフィールドの制御文字を除去し、クライアント識別に制御文字が紛れ込むのを防止しました。

  リスナーが `proxy_protocol = true` に設定されている場合、PROXY-Protocol SSL TLVバイトにASCII制御文字が含まれる接続は拒否されます（これはMQTTの `clientid`、`username`、`password` に対して既に拒否されているバイトクラスと同じです）。これにより、攻撃者制御のバイトが `${cert_common_name}` や `${cert_subject}` テンプレート経由でHTTP認証、認可、ルールエンジンヘッダー値に到達するのを防ぎます。

  HTTP認証・認可クライアントも、レンダリングされたヘッダー名や値にCR、LF、NULバイトが含まれる場合はリクエスト送信を拒否します。

- [#17315](https://github.com/emqx/emqx/pull/17315) MQTTの `clientid` / `username` / `password` に適用されるバイトクラスチェックを、`ClientInfo` とHTTPリクエストテンプレートにフィードされる他のフィールドにも拡張しました。

  - `peersni`（TLS Server Name Indication、PROXY-Protocol v2の `authority` TLVからも受け取る）は接続受け入れ境界で検証され、制御文字があれば接続拒否と警告ログを出します。
  - `mqtt.client_attrs_init` のVariform式で生成されるクライアント属性値は制御文字を含む場合は破棄し（警告付き）、`${client_attrs.tns}` のようなテンプレートが制御文字を下流に注入できないようにします。
  - HTTPアクション・ブリッジコネクタのヘッダーレンダリングは、レンダリングされた名前や値にNUL、CR、LFが含まれるヘッダーを破棄します。

- [#17330](https://github.com/emqx/emqx/pull/17330) `proxy_protocol` 有効なTCPおよびSSLリスナーのPROXY Protocol v2 TLVパーサーを強化しました。以前は宣言長がバッファを超過するTLVがあってもパーサーが静かにTLVストリームを切り詰め、後続フィールドを破棄していました。現在は厳密に解析し、不正なTLVストリームは接続拒否と警告ログで処理します。

- [#17440](https://github.com/emqx/emqx/pull/17440) `GET /api/v5/data/files/<filename>`（バックアップファイルダウンロード）をグローバルダッシュボード管理者に限定しました。バックアップアーカイブにはダッシュボードアカウント（パスワードハッシュやMFA/TOTP状態含む）やAPIキー記録が含まれるため、APIキー呼び出し者、ダッシュボード閲覧者、名前空間付き管理者はダウンロードできなくなりました。バックアップディレクトリの一覧表示（`GET /api/v5/data/files`）は従来通りアクセス可能です。

- [#17491](https://github.com/emqx/emqx/pull/17491) ゲートウェイ認証API、エラーパス、デバッグログでパスワードやシークレットが露出する問題を修正しました。ゲートウェイ認証APIの応答はシークレットをマスクしつつ元の設定構造は保持します。以下のログパスは生のパスワードやシークレットを出力しなくなりました：ゲートウェイ認証失敗、リスナー起動エラー、ExProto認証ログ、CoAPトークン必須ログ、LwM2M無効登録ログ。

- [#17501](https://github.com/emqx/emqx/pull/17501) 名前空間付きダッシュボードユーザーが名前空間の境界を越えてMQTTメッセージ内容を読み取れないようにしました。

  - 以下のエンドポイントは非グローバル呼び出し者に対して `403 FORBIDDEN` を返します。これらは呼び出し者の名前空間外のMQTTペイロードを露出する可能性があるためです。以前は名前空間付きユーザーが他の名前空間のメッセージを読み取り・削除できました。
    - `GET /clients/:clientid/mqueue_messages`
    - `GET /clients/:clientid/inflight_messages`
    - `GET|DELETE /mqtt/retainer/messages`
    - `GET|DELETE /mqtt/retainer/message/:topic`
    - `GET /mqtt/delayed/messages`
    - `GET|DELETE /mqtt/delayed/messages/:node/:msgid`
    - `DELETE /mqtt/delayed/messages/:topic`
  - トレースAPIは名前空間スコープになりました。`GET /trace` は呼び出し者の名前空間で作成されたトレースのみを一覧表示します。トレース個別エンドポイント（`/trace/:name`、`/trace/:name/download`、`/trace/:name/log`、`/trace/:name/log_detail`、`/trace/:name/stop`）は異なる名前空間のトレースに対して `404` を返し、他名前空間のトレース存在を発見できないようにします。バルク削除 `DELETE /trace` はグローバル管理者専用で、名前空間付き呼び出し者は `403` を受けます。名前空間付き管理者は自身のトレースに対して作成、一覧、ダウンロード、ストリーミング、停止、削除を完全に行えます。

#### クラスタリング

- [#17076](https://github.com/emqx/emqx/pull/17076) 新しいルーティングテーブル同期メカニズムを導入しました。ルーティングテーブルのスキーマバージョンは `v3` に更新され、`v2` との後方互換性が提供されます。

  スキーマv3では、各ノード（コアまたはレプリカント）が自分に向かうルーティングテーブルエントリの完全な所有権を持ち、ピアノードはこれらのエントリを読み取り専用でしかアクセスできません。これにより、パーティション耐性が向上し、パーティション化されたクラスターのピアノードが他ノードの代理でルーティングテーブルを変更できなくなります。また、レプリカントノードの `SUBACK` レイテンシが改善されます。

  **後方互換性:** v3対応ノードがv2のみ対応クラスターに参加すると互換性のためv2を使い続けます。クラスターをv3に切り替えるにはアップグレード後にクラスター全体を再起動してください。自動切り替えを防ぐには `broker.routing.storage_schema` を `v2` に設定します。

  **ダウングレード注意:** クラスターがv3に切り替わるとローリングダウングレードはできません。

  ノードの現在のルーティングスキーマバージョンを確認するには:

  ```
  emqx eval 'emqx_router:get_schema_vsn()'
  ```

- [#17152](https://github.com/emqx/emqx/pull/17152), [#17181](https://github.com/emqx/emqx/pull/17181) Erlangのinetポートオプション（接続とリッスン両方）を分散ポート向けに設定可能にし、デフォルトのバッファサイズを1MBにしました。

  以前は分散ポートのデフォルトバッファが非常に小さく（1460バイト、一部プラットフォームで約9KB）、分散ポートバッファ（`+zdbbl`）を大きく設定してもパフォーマンスボトルネックが発生していました。これによりクラスター通信の信頼性が低下し、`erpc timeout` エラー、Mnesiaトランザクションの混雑、多コアノードサポートの劣化が発生していました。

- [#17221](https://github.com/emqx/emqx/pull/17221) MQTTメッセージ転送のクラスタリンク診断を改善しました。

  メッセージ転送接続に接続問題が発生した場合、リンクリソースの状態と対応するアラームに切断理由が含まれ、設定問題の特定が容易になりました。

- [#17530](https://github.com/emqx/emqx/pull/17530) クラスターリンクは非コミュニティライセンスを必要とするようになりました。デフォルトのコミュニティライセンス下では、設定済みリンクは非アクティブ（メッセージ転送やルート複製なし）で、REST APIはリンク有効化を拒否し、非コミュニティライセンスのロードを明示的に促します。リンクの無効化と削除は可能で、レガシー設定の整理ができます。ライセンスをアップグレード後は、ダッシュボードやREST APIからノード再起動なしにリンクを有効化可能です。

#### オブザーバビリティ

- [#16656](https://github.com/emqx/emqx/pull/16656) `busy_port` や `long_schedule` などのシステムモニター報告にプロセスラベルを含め、トラブルシューティングを容易にしました。

- [#16744](https://github.com/emqx/emqx/pull/16744) HTTP API経由でパブリッシュされたメッセージのエンドツーエンドトレーシングをサポートしました。

- [#16757](https://github.com/emqx/emqx/pull/16757) `os_mon` をデフォルトでシステム全体のメモリ統計のみ収集するようにし、プロセスごとのメモリスキャンのオーバーヘッドを削減しました。

- [#16911](https://github.com/emqx/emqx/pull/16911) Prometheusメトリクス収集のオーバーヘッドを削減し、Mria統計の誤った繰り返しクエリを回避しました。

- [#17018](https://github.com/emqx/emqx/pull/17018) PrometheusスクレイピングAPI呼び出し時の他ノードへの呼び出し回数を削減し、API応答速度を向上、クラスター負荷時のタイムアウト発生率を低減しました。

  特に、レプリカントノードが関心を持つ `emqx_mria_lag` メトリクスは、API呼び出しごとにオンデマンドで更新するのではなく、デフォルトで10秒ごとに定期更新されます。

- [#17031](https://github.com/emqx/emqx/pull/17031) ライセンス使用状況監査のためのセッションハイウォーターマーク履歴を追加しました。

  EMQXは日次のピークセッション数を記録し、少なくとも24ヶ月分の履歴を保持します。運用者は `emqx ctl license history` でオプションの `--period daily|monthly` と `--json` フラグを使ってクエリ可能です。新しい設定 `license.high_watermark_timezone` は日付の境界を制御します。

- [#17162](https://github.com/emqx/emqx/pull/17162) ノードごとのライセンス情報を Prometheus ゲージ（`emqx_license_max_sessions`、`emqx_license_expiry_at`、`emqx_license_issued_at`）で公開し、クラスター全体のライセンス整合性をノードごとのCLIチェックなしにアラート可能にしました。

  実装は単一の `emqx_license_checker:dump/0` gen_server呼び出しで3つの値を取得し、Prometheusスクレイプの冗長な往復を排除しています。

- [#17176](https://github.com/emqx/emqx/pull/17176) ノードごとのルートテーブルエントリ数をエクスポートする Prometheus メトリクス `emqx_routes_count` と `emqx_routes_max` を追加しました。

- [#17329](https://github.com/emqx/emqx/pull/17329) `/api/v5/prometheus/stats` エンドポイントにノード全体のゲージメトリクスを2つ追加しました。

  - `emqx_vm_uptime_ms`: EMQXノードのアップタイム（ミリ秒）
  - `emqx_vm_max_fds`: ノードが利用可能な最大ファイルディスクリプタ数

- [#17558](https://github.com/emqx/emqx/pull/17558) `GET /monitor_current` HTTP APIに新たに2つのメトリクスと対応するレートを追加しました：`rules_matched` と `actions_executed`。それぞれルールマッチ数とアクション実行率（成功＋失敗）を追跡します。

  また、バッチモードでない場合（`batch_size = 1`）に `actions.executed` がアクション呼び出し回数を過小計上していた問題を修正し、アクションコールバック呼び出しごとにカウンターを1増加させるようにしました。

#### アクセス制御

- [#16741](https://github.com/emqx/emqx/pull/16741) SAML SSOバックエンドの署名検証挙動を制御する設定オプション `idp_signs_envelopes` と `idp_signs_assertions` を追加しました。

  以前はIdP証明書のフィンガープリントがメタデータから抽出されず、esamlへの検証に渡されなかったため、SAML署名検証が正しく動作していませんでした。

  既存設定との互換性のため両オプションはデフォルトで `false` です。署名検証を有効にしたい場合は、IdPがSAMLレスポンスに署名する設定の場合に明示的に `true` に設定してください。

- [#16942](https://github.com/emqx/emqx/pull/16942), [#17235](https://github.com/emqx/emqx/pull/17235) APIキーとダッシュボードログインユーザーの両方に対し、細粒度のスコープベースアクセス制御を導入しました。

  APIキーはオプションの `scopes` フィールドをサポートします。設定されると、リクエストはロールチェックに加えて固定の管理スコープカタログに対して認可されます。`publisher` ロールのAPIキーは `publish` スコープのみに制限されます。

  ダッシュボードログインユーザーもロールベースチェックに加えて `scopes` をサポートします。4つのログイン専用スコープ（`user_management`、`mfa_management`、`sso_management`、`api_key_management`）はダッシュボード専用エンドポイントをカバーします。`user_management`、`sso_management`、`api_key_management` は管理者専用、`mfa_management` は自己除外のため任意のロールが保持可能です。APIキーはこれらログイン専用スコープを使用できません。

  新しいカタログエンドポイント `GET /api_key_scopes` と `GET /user_scopes` はベアラー認証呼び出し者にスコープ語彙を公開します。`GET /users`、`POST /users`、`PUT /users/:username` はレスポンスに `scopes` を含み、明示的に設定されていない場合はロールのデフォルトスコープを表示します。

  新しいスコープモデルに伴う挙動変更:

  - `dashboard.default_username` ユーザーは保護されたブレークグラスアカウントになりました。削除、管理者からの降格、スコープ割り当てはできず、`description` のみ変更可能です。既存の最後の管理者チェックは他の管理者に適用され続けます。
  - セルフサービス更新はスコープを尊重しますが、パスワード変更とMFAセルフエンドポイントは例外です。例えば、`user_management` を持たないビューアは自身のパスワード変更とMFA管理は可能ですが、他のプロフィール編集はできません。
  - `PUT /users/:username` と `PUT /api_key/:name` は、リクエストに `scopes` がない場合に永続化されたスコープと照合してロール変更を検証し、互換性のない降格やロール変更を拒否します。
  - APIキーのブートストラップファイルはオプションのスコープ列（`key:secret:role:scopes`）を受け入れます。未知またはロール非互換のスコープは警告付きで破棄され、既存の3列ファイルは読み込み可能です。
  - SAML SPメタデータエンドポイント（`GET /sso/saml/metadata`）は認証不要でアクセス可能になり、`/sso/saml/acs` と整合しました。

- [#16943](https://github.com/emqx/emqx/pull/16943), [#17361](https://github.com/emqx/emqx/pull/17361) SSO（LDAP、OIDC、SAML）向けにバックエンドごとの `force_mfa` 強制を追加しました。

  有効化すると、IDP側のMFA設定に関わらず、SSOユーザーはダッシュボードトークンを受け取る前にTOTP MFAのセットアップまたは検証を完了する必要があります。MFAフローは新しいAPIエンドポイント `POST /sso/mfa/setup` と `POST /sso/mfa/verify` で処理されます。

  管理者は `/users/:username/mfa` に対する `POST` / `DELETE` で既存ユーザーを個別に免除または必須に設定でき、その決定は管理者が変更するまでライブバックエンドポリシーを上書きします。`force_mfa = true` のバックエンドにいるSSOユーザーが自身でMFAを無効化した場合、次回ログイン時に再設定が必要です。管理者による無効化のみがライブポリシーからの免除となります。

- [#17178](https://github.com/emqx/emqx/pull/17178) CLIコマンド `emqx ctl api_keys add` が `--scopes <scope1,scope2,...>` オプションを受け付けるようになりました。これはREST APIで既にサポートされているスコープベースの権限管理と一致します。

#### ゲートウェイ

- [#16736](https://github.com/emqx/emqx/pull/16736) JT/T 808ゲートウェイをプロトコル更新、エンコーディング対応、メッセージ処理修正で改善しました。

  - JT/T 808プロトコル2019年版のサポートを追加。
  - 不明メッセージを透過的に転送する `jt808.frame.parse_unknown_message` オプションを追加。
  - 新しい `frame.string_encoding` オプションでGBK文字エンコーディングをサポート。デフォルトの `utf8` モードは従来のパススルー動作を維持し、`gbk` はデバイスからのGBKエンコード文字列をMQTT用にUTF-8に変換し、MQTTからデバイスへはUTF-8をGBKに変換します。対象フィールドはナンバープレート、運転手名、テキストメッセージ、エリア名、クライアントパラメータなどです。MQTTペイロードは常にUTF-8を使用します。
  - ダウンリンクメッセージでカスタム `msg_sn` 値をサポート。ダウンリンクMQTTペイロードのヘッダーに `msg_sn` が含まれる場合、ゲートウェイは自動生成のチャネルシーケンス番号の代わりに使用します。
  - CANバスIDパラメータ（0x0110〜0x01FF）に対するJT/T 808ゲートウェイのパラメータ設定（0x8103）およびクエリ応答（0x0104）メッセージ処理を修正。これらはJSONで文字列型ではなく、BYTE[8]のbase64エンコードデータ型を使用すべきです。
  - JT/T 808 0x0702運転手識別報告メッセージの解析を修正。

- [#17013](https://github.com/emqx/emqx/pull/17013) GBT32960ゲートウェイにGBT32960-2025プロトコルのサポートを追加しました。

  ゲートウェイはフレームヘッダー（2016年版は `##`、2025年版は `$$`）でプロトコルバージョンを自動検出し、バージョン固有の解析とシリアライズを処理します。内容は以下の通りです：

  - 新しい2025年版の情報タイプ：Vehicle、DriveMotor、FuelCell、Engine、Location、Alarm、PowerBatteryVoltage/Temp、FuelCellStack、SuperCapacitor、SuperCapacitorExtreme、Digital Signature。
  - 新コマンド：Activation（0x09/0x0A）。
  - パラメータクエリ/設定（0x02/0x03）におけるバージョン依存のパラメータサイズ（2025年版はBYTE、2016年版はWORD）。
  - 2025年版車両ログインにBMSバッテリーパックエンコードフィールドを追加。

#### データ統合

- [#16511](https://github.com/emqx/emqx/pull/16511) データ統合でIoTDBテーブルモデルのサポートを追加しました。

- [#16962](https://github.com/emqx/emqx/pull/16962) Kafkaソースのポーリング動作を改善。レコードがない場合に空バッチを即座に返すのではなく、データが来るまで短時間待機するようにし、不必要なポーリング遅延を減らしKafkaコンシューマーが新規レコードをより安定して受信できるようにしました。

- [#17025](https://github.com/emqx/emqx/pull/17025) InfluxDBデータベースのヘルスチェックと認証検証の方法を変更しました。

  これまでは `SHOW DATABASES` を実行していましたが、一部の監査システムで誤ってシステム侵入と判定される可能性がありました。

  詳細は [emqx/influxdb-client-erl#54](https://github.com/emqx/influxdb-client-erl/pull/54) を参照してください。

- [#17089](https://github.com/emqx/emqx/pull/17089) MQTTイングレスブリッジが、リモートブローカーがMQTT 5のサブスクリプション識別子をサポートしている場合に、リモートメッセージキュー（`$queue/{name}/{bind-filter}`）からの消費をサポートするようになりました。サブスクリプション識別子が利用できない場合はキューサブスクリプションは拒否され、通常のトピックサブスクリプションはリモートブローカーが受け入れない場合に識別子なしで自動リトライします。

- [#17104](https://github.com/emqx/emqx/pull/17104) 集約アップロードアクション（Azure Blob Storage、Amazon S3、GCS、Snowflake、S3 Tables）のblob名テンプレートに日付パートのプレースホルダーを追加しました。プレースホルダーは集約開始時刻に対して評価され、デフォルトはUTCです。これにより、Spark、Databricks、Synapseで直接利用可能なHiveパーティション形式（例：`year=2025/month=04/day=22/hour=07/...`）のオブジェクトレイアウトが可能になります。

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

- [#17136](https://github.com/emqx/emqx/pull/17136) InfluxDBコネクターに `ping_with_auth` オプションを追加。これを有効にすると、認証が必要なInfluxDB互換サービスのヘルスチェックに設定済みの認証情報を含めます。また、InfluxDBコネクター/アクションで `write_syntax` リテラルやMQTTペイロードから書き込む際にUnicodeテキストが保持されるよう修正しました。

- [#17165](https://github.com/emqx/emqx/pull/17165) アクションに `resource_opts.dispatch_strategy` オプションを追加。

  デフォルトは `per_clientid` で、従来のバッファワーカーディスパッチ動作を維持します。`random` に設定すると、明示的な `pick_key` がないクエリはランダムなディスパッチキーを使用し、少数のクライアントが大量のメッセージをパブリッシュする際に複数バッファワーカー間でトラフィックを分散できます。

- [#17170](https://github.com/emqx/emqx/pull/17170) [#17282](https://github.com/emqx/emqx/pull/17282) [#17297](https://github.com/emqx/emqx/pull/17297) MQTTブリッジコネクターとクラスターリンク設定に `tcp_opts`（`nodelay`, `sndbuf`, `recbuf`, `buffer`, `keepalive`, `delay_send`, `active_n`）を追加し、アウトバウンドMQTTクライアントのTCPソケットを接続ごとに調整可能にしました。未設定のフィールドはOS/`gen_tcp`のデフォルトを使用します。`delay_send`（デフォルトオフ）は小さな書き込みをまとめてスループットを向上させる代わりに若干のレイテンシ増加を許容します。

- [#17474](https://github.com/emqx/emqx/pull/17474) IoTDB REST APIコネクターのヘルスチェックのオーバーヘッドを、全データベース一覧取得の代わりにバージョンクエリに制限して削減しました。

- [#17481](https://github.com/emqx/emqx/pull/17481) MQTTブリッジのイングレス（ソース）サブスクリプションに `retain_as_published` オプションを追加。ブリッジがMQTT 5.0でリモートブローカーに接続し、`retain_as_published = true` の場合、転送されるメッセージの元の `retain` フラグをクリアせずに保持し、上流の保持メッセージを忠実に再パブリッシュ可能にします。このオプションはデフォルトで有効で、`proto_ver` が `v3` または `v4` の場合は効果がありません。

  また、`bridge_mode = true` と `proto_ver = v5` の同時設定時に警告ログを出すようにしました。MQTT 5.0では従来のブリッジモードフラグは無効であり、個別サブスクリプションで `retain_as_published` を設定してください。

- [#17508](https://github.com/emqx/emqx/pull/17508) PostgreSQLおよびTimescaleDBコネクター接続の起動パラメータ `application_name` を `emqx` に設定しました。

  これにより、PostgreSQLのログや `pg_stat_activity` などのビューでEMQXのデータベースセッションを識別しやすくなります。

- [#17594](https://github.com/emqx/emqx/pull/17594) Google Cloud Pub/SubおよびBigQueryコネクターの `service_account_json` に `file://` 形式のシークレットファイルを指定可能にし、外部ファイルからサービスアカウント認証情報を注入できるようにしました。

#### プラグイン

- [#16735](https://github.com/emqx/emqx/pull/16735) EMQXはプラグイン定義のHTTP APIコールバックを `/api/v5/plugin_api/{plugin}/...` でサポートするようになりました。

  これによりプラグイン開発者はダッシュボードAPIサービス経由でプラグイン固有のAPIエンドポイントを公開でき、一貫した認証とHTTPエラー処理が可能です。

- [#16849](https://github.com/emqx/emqx/pull/16849) プラグインAPIエンドポイントに対してクッキー認証のフォールバックを追加。

  ダッシュボードが提供するプラグインUIのiframeは、`Authorization` ヘッダーがない場合に `emqx_auth` クッキーで認証可能になりました。対象は `/api/v5/plugin_api/...` パスのみです。

- [#17549](https://github.com/emqx/emqx/pull/17549) EMQX Backup Syncプラグインを追加。Data Backup APIを使い、プライマリクラスターからセカンダリクラスターへ選択した設定を定期同期します。HTTPS呼び出しに対するTLSオプションの設定もサポートします。

#### REST API

- [#16718](https://github.com/emqx/emqx/pull/16718) REST APIのSwagger仕様を改善。

  これまでは要約と説明が混在していましたが、要約は簡潔で句読点なし、説明は詳細を提供する形に分離しました。

- [#16958](https://github.com/emqx/emqx/pull/16958) EMQX HTTP APIドキュメントの閲覧を容易にするため、タグスコープ化された `/api-spec` エンドポイントとダッシュボードAPI仕様エクスプローラーを追加。

  ダッシュボードはタグ別およびドリルダウン可能なOpenAPIスライスを提供し、`dashboard.swagger_support` が `false` の場合はこれらのエンドポイントも無効化されます。CLIコマンド `emqx ctl api_keys` によるAPIキーの一覧表示、詳細表示、追加、削除、有効化、無効化も追加しました。

#### デプロイメント

- [#17079](https://github.com/emqx/emqx/pull/17079) Helmチャートに `service.wsEnabled` オプションを追加。MQTT WebSocketリスナーが無効な場合にws/wssのServiceポートエントリを抑制可能です。既存の動作を維持するためデフォルトは `true` です。

### バグ修正

#### コアMQTT機能

- [#16651](https://github.com/emqx/emqx/pull/16651) シャットダウン時に既に閉じられたソケットを操作して発生する稀な接続プロセスクラッシュを修正しました。高負荷時に発生しやすく、修正前は `{badmatch,{ok,{sock_error,closed}...` の `error` レベルログが典型的でした。

- [#16675](https://github.com/emqx/emqx/pull/16675) セッションテイクオーバーや破棄時に `disconnected_at` が `connected_at` より後になるタイムスタンプ順序の問題を修正。

  以前は `disconnected_at` が新しいセッションの `connected_at` 設定後に遅れて記録され、`disconnected_at > connected_at` となる競合状態が発生していました。修正後はテイクオーバー開始時または破棄受信時に即座に `disconnected_at` を記録し、常に新しいセッションの `connected_at` より前になるようにしました。これにより外部のプレゼンス状態追跡が正しく行えます。

- [#16684](https://github.com/emqx/emqx/pull/16684) `mqtt.client_attrs_init` 式でパスワードを使用可能にしました。例えば `jwt_value` にパスワードを渡せます。

  以前は `client_attrs_init` がパスワードをレンダリングコンテキストに追加する前に実行されていたため、パスワード依存の式が解決できませんでした。

- [#16715](https://github.com/emqx/emqx/pull/16715) 保持された `$SYS` メッセージ（例：ブローカー/ノード識別トピック）が有効期限なしで保存され、StatefulSetのローテーション後にダッシュボードに古いノード識別子が残る問題を修正。

  新規にパブリッシュされる保持 `$SYS` メッセージには `Message-Expiry-Interval = 3600`（1時間）が含まれます。

  既存の古い保持 `$SYS` エントリは、空の保持メッセージを該当トピックにパブリッシュして手動でクリア可能です：

  ```
  emqx eval 'emqx:publish(emqx_message:set_flag(retain, true, emqx_message:make(emqx_sys, <<"$SYS/brokers/emqx@127.0.0.1/sysdescr">>, <<>>))).'
  ```

  コマンド内のトピックは削除したい古い `$SYS/...` トピックに置き換えてください。

- [#16731](https://github.com/emqx/emqx/pull/16731) 共有サブスクリプションが存在する場合に `emqx ctl subscriptions list` がクラッシュする問題を修正。

  修正前は一部クライアントでサブスクリプション一覧取得が失敗し、出力が返らないことがありました。修正後は通常および共有サブスクリプションの両方で安定して動作します。

- [#16779](https://github.com/emqx/emqx/pull/16779) 不正な最初のパケットを無効なCONNECTパケットとして分類し、ログにより良いプロトコルヒントを追加することで処理を改善。

- [#16781](https://github.com/emqx/emqx/pull/16781) 保持メッセージが利用不可の場合のCONNECT検証を修正。

  `mqtt.retain_available` が `false` の場合、Will RetainがセットされたCONNECTパケットは正しく拒否され、CONNACK理由コード `Retain not supported (0x9A)` が返されます。

- [#16782](https://github.com/emqx/emqx/pull/16782) MQTT v5で無効なPUBLISHプロパティの処理を修正。

  クライアントが `Subscription-Identifier` を含むPUBLISHパケットを送信した場合、EMQXはプロトコルエラーとして扱いクライアントを切断します。

- [#16783](https://github.com/emqx/emqx/pull/16783) MQTT v5 SUBSCRIBEの `Subscription-Identifier` の上限検証を修正。

  MQTT仕様で定義された最大有効値 `268435455`（0x0FFFFFFF）を受け入れるようになりました。

- [#16956](https://github.com/emqx/emqx/pull/16956) クライアント接続終了理由が `emsgsize`（受信パケットが `mqtt.max_packet_size` を超過）時のログレベルを情報から警告に変更。

- [#17139](https://github.com/emqx/emqx/pull/17139) 保持サブシステムの実行時スイッチとして `retainer.enable` を復活。

  これにより、MQTT保持メッセージプロトコルサポートを有効にしたまま保持メッセージストレージのみを無効化可能になり、`mqtt.retain_available` によるプロトコルレイヤでの保持パブリッシュ拒否に依存しなくなります。

- [#17172](https://github.com/emqx/emqx/pull/17172) クライアントが切断直前に送信したMQTTパケット（例：PUBACK）が、接続プロセスのメールボックスに未処理のアウトバウンドメッセージがある場合に失われる問題を修正。接続プロセスはシャットダウン前にメールボックスを正しく排出し、ソケットクローズ後もインバウンドパケットを処理します。

- [#17353](https://github.com/emqx/emqx/pull/17353) `socket` TCPバックエンドで、クライアント接続が繰り返し送信輻輳した際にアウトバウンドMQTTパケットが誤った順序で送信される可能性がある問題を修正。実際には非常に稀なケースです。

- [#17383](https://github.com/emqx/emqx/pull/17383) セッションテイクオーバー後、ダッシュボードおよびREST APIのチャネル情報（`mqueue_len`, `inflight_cnt`）がテイクオーバーリプレイ完了直後に即時更新されるように修正。以前は次の15秒間隔の統計更新まで遅延していました。

- [#17515](https://github.com/emqx/emqx/pull/17515) QoS 0のメッセージキューサブスクリプションが、キューサブスクライバーのローカルインフライトウィンドウが満杯になるとメッセージ受信を停止する問題を修正。

- [#17569](https://github.com/emqx/emqx/pull/17569) MQTT v5のユーザープロパティ解析コストを二次関数的から線形に削減。

  以前は多くのユーザープロパティを含むCONNECT、PUBLISH、SUBSCRIBEパケットで、解析済みプロパティをリスト末尾に追加するためスケジューラ時間が超線形に増加していました。現在はエントリ数に比例して解析時間が増加し、ワイヤ順序も保持されます。

#### ルールエンジン

- [#16699](https://github.com/emqx/emqx/pull/16699) 以前は特定の競合条件下で以下のような長く意味不明なログが出力されることがありました：

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

  現在は問題のデバッグに役立つより意味のある情報を出力します。

- [#16847](https://github.com/emqx/emqx/pull/16847) メッセージ変換式で非ASCIIのユニコード文字列を使用した際のクラッシュを修正。

- [#17211](https://github.com/emqx/emqx/pull/17211) ドキュメントに記載されていたが実際のデータに存在しなかった `$events/client/connack` ルールイベントに `connected_at` フィールドを追加。

#### データ統合

- [#16622](https://github.com/emqx/emqx/pull/16622) アクションが非同期クエリモードを使用し、コネクターが複数回のヘルスチェック後に切断された場合にフォールバックアクションが2回トリガーされる問題を修正。

- [#16659](https://github.com/emqx/emqx/pull/16659) 古いMQTTコネクター設定（5.10.0以前）で静的clientidを使用し、後のEMQXバージョンにアップグレードした際に、設定ルートのユーザー名・パスワードが無視される問題を修正。これにより、アップグレード後も認証情報が正しく使用されます。

- [#16685](https://github.com/emqx/emqx/pull/16685) EMQXノードを5.10.xから6.0.yにアップグレードした際、Sparkplug Bのメトリクスエイリアスマッピングが失敗する問題を修正。

  6.0.0以前のProtobufコード生成の違いにより、古いバージョンで起動したノードが新バージョンの期待と合わないキャッシュを保持していたためです。

- [#16723](https://github.com/emqx/emqx/pull/16723) RabbitMQコネクター/アクション/ソースで、接続やチャネルプロセスが予期せず終了した場合に再起動なしでは回復しない問題を修正。

- [#16742](https://github.com/emqx/emqx/pull/16742) GreptimeDBのTLS接続失敗を修正。

- [#16796](https://github.com/emqx/emqx/pull/16796) コネクターアクションでの複数行SQL文の処理を修正。

- [#16863](https://github.com/emqx/emqx/pull/16863) 既に期限切れのリクエストに対する非同期応答受信時に警告ログを追加。

- [#16890](https://github.com/emqx/emqx/pull/16890) ExHookで再接続成功時に同じサーバー名が重複してリストに追加され、コールバックが繰り返し発行される問題を修正。

- [#16936](https://github.com/emqx/emqx/pull/16936) Azure Blob Storageアクションの集約モードで、コンテナ内のblob数が多すぎるとヘルスチェックがタイムアウトする問題を修正。

- [#16955](https://github.com/emqx/emqx/pull/16955) Kafkaプロデューサーアクションの誤検知によるヘルスチェック警告ログを排除。

  Kafkaプロデューサーが長時間アイドルすると接続が切断されることがあり（通常10分）、そのタイミングでヘルスチェックが行われると誤警告が発生していました。

- [#16972](https://github.com/emqx/emqx/pull/16972) HTTPおよびGCP PubSubアクションで、`closing` 理由の一時的接続エラーを回復可能エラーとして扱うように修正し、ログノイズを削減。

- [#17084](https://github.com/emqx/emqx/pull/17084) MQTTソースで、`clean_start = false` のコネクターがメッセージを含むセッションを持つブローカーに再接続した場合に、メッセージがルールアクションをトリガーしない問題を修正。

- [#17111](https://github.com/emqx/emqx/pull/17111) PostgreSQLコネクターのプリペアドステートメント無効モードでのクエリ実行を修正。以前は同時クエリが干渉しエラーを起こしていました。

- [#17113](https://github.com/emqx/emqx/pull/17113) RocketMQコネクターの分離を修正。設定ミスや到達不能なRocketMQコネクターが同一ノード上の他のコネクターを不安定化させなくなりました。以前は1つの接続不能なブローカーが共有クライアントスーパーバイザーを最大60秒間停止させ、他のコネクターが `resource_health_check_timed_out` でフラップし、ダッシュボード操作がハングしていました。

  TCP/TLS接続タイムアウトのデフォルトも60秒から10秒に短縮し、設定ミスのサーバーが速やかに失敗として検出されるようにしました。

- [#17180](https://github.com/emqx/emqx/pull/17180) 高負荷時にMongoDBプロセスへのタイムアウト呼び出しが回復不能エラーと誤認され再試行されない問題を修正。現在は該当イベントで再試行されます。

- [#17216](https://github.com/emqx/emqx/pull/17216) Timescale/PostgreSQLアクションで、引用符付きJSON数値文字列が `FLOAT` カラムにマッピングされた際にデータベース接続プロセスがクラッシュする代わりに構造化されたパラメータエラーを報告するよう修正。

- [#17250](https://github.com/emqx/emqx/pull/17250) Redis Sentinelコネクターで、RedisデータノードとSentinelノードの認証設定を分離してサポート。

- [#17293](https://github.com/emqx/emqx/pull/17293) Parquetファイル書き込み時に必須キーを持つオブジェクトの値が `undefined` または `null` の場合に破損ファイルが生成される問題を修正。代わりにエラーを発生させます。

- [#17303](https://github.com/emqx/emqx/pull/17303) Kafkaクライアントライブラリをアップグレード：`brod` を4.5.2から4.5.4へ、`wolff` を4.1.9から4.1.10へ。

  主な修正点：

  - `brod`：Kafka接続の再認証時の競合状態を修正（`kafka_protocol` 4.3.4）。
  - `wolff`：高メモリ負荷制御（`drop_if_highmem`）下で、プロデューサーがインフライトデータを枯渇させないよう最小バッファリザーブを維持し、それを超過するバイトのみを破棄。

- [#17347](https://github.com/emqx/emqx/pull/17347) RocketMQクライアント依存関係を `v0.7.2` にアップグレードし、非同期プロデューサーリクエストのメモリ増加問題を修正。

- [#17439](https://github.com/emqx/emqx/pull/17439) Azure Blob Storageコネクターのヘルスチェックが、ストレージアカウントにコンテナが多すぎるとタイムアウトや大きな帯域コストを発生させる問題を修正。#16935の関連修正。

- [#17450](https://github.com/emqx/emqx/pull/17450) `/prometheus/data_integration` Prometheusエンドポイントが `mode=node` 使用時に500エラーを返す問題を修正。これはアクションとコネクターの設定を手動編集し、存在しないコネクターを持つアクションがある場合に発生。

- [#17568](https://github.com/emqx/emqx/pull/17568) Kafkaクライアントライブラリ `brod` を4.5.5にアップグレード。

  コンシューマーグループ：古いKafkaブローカー（例：2.2.0）がサポートしない静的メンバーインスタンスIDのために `member_id_required` エラーコードを返す場合、ジョイン応答のブローカー割当メンバーIDを尊重。以前はエラー時にメンバーIDが破棄されリトライが失敗していました。

- [#17579](https://github.com/emqx/emqx/pull/17579) Redis Sentinelコネクターでリソースごとに分離されたSentinelマネージャーを使用し、リソース停止時にクリーンアップするよう修正。これによりコネクター間でSentinel状態が共有されなくなります。

- [#17584](https://github.com/emqx/emqx/pull/17584) Snowflake集約コネクターのヘルスチェックで返されるデータ量を制限。スキーマ数が非常に多い場合にヘルスチェック実行時間を大幅に短縮。

- [#17588](https://github.com/emqx/emqx/pull/17588) Kinesis統合のコネクターおよびアクションのヘルスチェックで返されるデータ量を制限。スキーマ数が非常に多い場合にヘルスチェック実行時間を大幅に短縮。

- [#17595](https://github.com/emqx/emqx/pull/17595) S3およびS3 Tables統合のコネクターのヘルスチェックで返されるデータ量を制限。バケット数が非常に多い場合にヘルスチェック実行時間を大幅に短縮。

#### クラスター

- [#16393](https://github.com/emqx/emqx/pull/16393) 不安定なネットワーク環境下でのクラスターリンクのルート複製の安定性を向上。

- [#16739](https://github.com/emqx/emqx/pull/16739) 全ノード同時再起動後のクラスター回復時間を改善。

  内部トランザクション同期イベント生成に使用される内部テーブルの完全同期を待たなくなりました。

- [#17132](https://github.com/emqx/emqx/pull/17132) レプリカノードの生設定またはランタイム状態がずれている場合にトピックメトリクスの追加や削除が失敗し、`cluster_rpc_apply_failed` アラームが発生しクラスターRPC複製が停止する問題を修正。重複追加や欠落削除はイニシエーター側で拒否し、レプリカは冪等的に適用します。

- [#17182](https://github.com/emqx/emqx/pull/17182) mria向けにemqx-OTPを27.3.4.2-8に更新。

  この変更がないと、EMQX起動時にmriaアプリのブートがクラスター未接続時に停止することがあります。

- [#17214](https://github.com/emqx/emqx/pull/17214) クラスターリンクのメッセージ転送MQTTクライアントの切断イベントに関する難解なエラーレベルログを削除し、トラブルシューティングに十分な文脈を持つユーザーフレンドリーなメッセージに変更。以下のようなエラーは今後表示されません：

  ```
  2026-05-06T03:00:48.738654+00:00 [error] [PoolWorker] unexpected info: {disconnected,141,#{}}
  ```

- [#17218](https://github.com/emqx/emqx/pull/17218) `bin/emqx` および `bin/emqx_ctl` の呼び出しが実行中ブローカーで `nodeup`/`nodedown` イベントをトリガーしないように修正。これにより以前は誤解を招く `cm_registry_node_down` 警告がログに出ていました。これらスクリプトが起動する一時的ヘルパーノードは隠しErlangノードとして登録されます。

- [#17269](https://github.com/emqx/emqx/pull/17269) ネットワーク分断後のクラスター回復を改善。

  - 以前はレプリカノードに接続していた一部クライアントがグローバルレジストリから失われ、テイクオーバー時の不整合やダッシュボード表示の誤りを引き起こしていました。この修正でネットワーク分断回復時に既存クライアントを再登録するバックグラウンドプロセスを追加し、「Broker is recovering after a network partition」アラームを追加しました。
  - 重複するネットワーク分断を自動回復する新しいクラスター自動修復アルゴリズムを導入。

- [#17343](https://github.com/emqx/emqx/pull/17343) クラスター設定複製のバグを修正。`file` タイプの認可ソースを含むデータバックアップのインポートやHOCON設定のロード時に、ACLファイルをローカルに書き込み、インラインの `rules` を `path` に置き換えてクラスターに配布していたため、ピアノードがファイルを持たず変更適用に失敗していました。現在は `rules` をインラインのまま保持し、各ピアノードが複製された内容からACLファイルを自前で書き込みます。

- [#17348](https://github.com/emqx/emqx/pull/17348) クラスター化ノードで同じ実効設定だが生設定表現が異なる場合に `emqx ctl conf cluster_sync status` のノイズが多く誤解を招く問題を修正。

  生設定のみの差異で実効設定が同一なら警告を抑制し、実効設定が不整合な場合のみ警告を出します。また、一方のノードにしか存在しない生設定キーがあってもクラッシュしません。さらに、アクション、ソース、ブリッジ、ルールメタデータの `created_at` と `last_modified_at` のタイムスタンプ差異は無視します。データインポートや起動時設定ロードで一部ノードだけにタイムスタンプが更新されることがあるためです。

- [#17349](https://github.com/emqx/emqx/pull/17349) 応答しないターゲットクラスターへの接続でルート複製が詰まった場合のクラスターリンクの応答性を改善。該当クラスターリンクの削除が若干早く完了します。

- [#17382](https://github.com/emqx/emqx/pull/17382) ネットワーク分断時に発生する可能性があるグローバルチャネルレジストリの破損を修正。

- [#17424](https://github.com/emqx/emqx/pull/17424) ネットワーク分断後のMnesia自動修復で、同一クライアントIDの重複または古いグローバルセッションレジストリエントリが残るリークを修正。

  破棄およびテイクオーバーキックRPCハンドラーは対象プロセスが生存しない場合にレジストリ行も削除し、接続パスの登録スロットルはトゥームストーン行（ローカルチャネル状態なし）を認識して新規接続を無期限にブロックしないようにしました。

- [#17432](https://github.com/emqx/emqx/pull/17432) 同時発生するクラスターリンクAPIリクエストが一般的なエラー応答を返す問題を修正。成功または未検出のいずれかを返すようにしました。

- [#17469](https://github.com/emqx/emqx/pull/17469) アクティブなクラスターリンクの有効化/無効化時に以下のような警告が出る問題を修正。

  ```
  [warning] tag: RESOURCE, msg: handle_resource_metrics_failed, reason: {badkey, matched}, event: matched, ...
  ```

- [#17586](https://github.com/emqx/emqx/pull/17586) グローバルセッションレジストリから古いエントリを定期的に削除。

  セッション所有プロセスが正常に登録解除せず死亡した場合（例：短時間のネットワーク分断で解除が複製されなかった、またはコアのコンセンサスチェックがタイムアウトした場合）、同じクライアントIDが再接続しない限りレジストリ行が永続的に残ることがありました。新たにスロットルされたバックグラウンドスイープが各コアノードで最大毎秒500行、10分に1回以下の頻度で実行され、数百万セッション保持時でもブローカーのスループットに影響を与えません。

#### アクセス制御

- [#16692](https://github.com/emqx/emqx/pull/16692) `emqx_crl_cache:evict/1` が内部のURL状態を完全にクリアしなかったCRLキャッシュの回帰を修正。削除後に同じCRL URLが次回使用時に正しく再登録され、リフレッシュタイマーが復元され、接続ごとの繰り返しHTTP取得を回避します。

- [#16780](https://github.com/emqx/emqx/pull/16780) 認可ソース検証で `type` フィールドが欠落したリクエストが内部エラーを引き起こす問題を修正。現在は明確な `BAD_REQUEST` バリデーションエラーを返します。

- [#16805](https://github.com/emqx/emqx/pull/16805) 動的ACL判定のため認可キャッシュ保存をオプトアウト可能にするauthzフック結果のサポートを追加。

- [#16865](https://github.com/emqx/emqx/pull/16865) `mqtt.client_attrs_init` 式に `cert_common_name` と `cert_subject` のエイリアスを追加。既存の `cn` と `dn` 変数に加え利用可能です。

- [#16868](https://github.com/emqx/emqx/pull/16868) REST API認証エラーメッセージを改善し、プログラムクライアントがベアラートークンの繰り返しログインではなくAPIキー（Basic認証）を使用するよう誘導。エラー応答に `api_key.bootstrap_file` 設定オプションと永続APIキー作成用の `POST /api_key` エンドポイントを明記。

- [#16939](https://github.com/emqx/emqx/pull/16939) 組み込みデータベース認証器が、デフォルトのブートストラップファイルパスが設定されているがファイルが存在しない場合に警告をログに出さないよう修正。

- [#17045](https://github.com/emqx/emqx/pull/17045) パスワードなしのCONNECTパケットでパスワードベース認証バックエンドがチェーン処理を継続するよう修正。以前はパスワードなし接続時に最初のパスワードベース認証器がエラーを返し、後続認証器が試行されませんでした。

- [#17100](https://github.com/emqx/emqx/pull/17100) OIDC SSOログインで、IDプロバイダーが `+json` 構造化シンタックスサフィックスを持つ `Content-Type`（例：`application/jwk-set+json; charset=utf-8`）のJWKSレスポンスを返す場合に `provider_not_ready` エラーになる問題を修正。これらのレスポンスを有効なJWKSとして受け入れます。

- [#17122](https://github.com/emqx/emqx/pull/17122) URLエンコードされたユーザー名（メールアドレスなど）を持つSSOユーザーのダッシュボードRBACチェックを修正。`force_mfa` 無効時にビューアーのセルフサービスMFA無効リクエストが正しく動作します。

- [#17140](https://github.com/emqx/emqx/pull/17140) EMQXがHTTP経由でDERエンコードされた証明書失効リスト（CRL）を取得した際に無音で失敗する問題を修正。以前はPEMエンコードのみをデコードし、DERは空リストとしてキャッシュされTLSハンドシェイクが失敗していました。現在はPEMとDERの両方をデコードし、どちらでもない場合はURL付きで警告ログを出します。

- [#17171](https://github.com/emqx/emqx/pull/17171) 名前空間管理者が自身のアカウントのMFAを有効/無効化できないRBAC問題を修正。名前空間管理者は他のダッシュボードユーザーのMFA設定管理は引き続き制限されます。

- [#17177](https://github.com/emqx/emqx/pull/17177) ダッシュボード作成のREST APIキーをAPIキー名から派生させるのではなくランダム生成に変更。

- [#17223](https://github.com/emqx/emqx/pull/17223) TCPパススルー型プロキシ（例：GCP TCP Proxy NLB、AWS NLB）をSSLリスナーの前段に置いた場合にクライアント証明書が欠落する問題を修正。TLSハンドシェイクは成功し証明書は存在しましたが、認証やルールイベントに露出されていませんでした。CN、subject、完全なPEMなどクライアント証明書に依存する関数、ACLルール、認証バックエンドが正しく動作します。

- [#17428](https://github.com/emqx/emqx/pull/17428) ダッシュボードのOIDC SSOクラッシュを修正。プロバイダーの `.well-known/openid-configuration` レスポンスに `Cache-Control` ヘッダー（例：`max-age=0`、Kanidmで観測）が含まれると、OIDCスーパーバイザーが再起動予算を使い果たし、SSOが設定再保存なしに回復不能になる問題。キャッシュコントロールパーサーを寛容にし、ワーカーが異常終了しないようにし、スーパーバイザーは1分間に複数回の再起動を許容して一時的な障害をクリーンにリトライします。

#### ゲートウェイ

- [#16603](https://github.com/emqx/emqx/pull/16603) DTLS接続モードでのCoAPゲートウェイを修正。

- [#16670](https://github.com/emqx/emqx/pull/16670) NATSゲートウェイが最大パブリッシュペイロードを強制し、`echo` オプション（ローカル配信なし）を尊重し、パブリッシュ/サブスクライブのサブジェクト処理と関連エラーメッセージを改善。

- [#17141](https://github.com/emqx/emqx/pull/17141) CoAP接続モードのトークンテイクオーバーを修正。再接続するUDP/DTLSクライアントが有効なトークンで再開でき、無効なトークン/クライアントID組み合わせは拒否されます。CoAPテイクオーバー接続フック実行前に必要な接続情報フィールドが存在することを保証。

- [#17258](https://github.com/emqx/emqx/pull/17258) MQTT-SNゲートウェイで、同一セッションに対して2回目のCONNECTパケットを送信した接続クライアントがクラッシュする問題を修正。ゲートウェイはDISCONNECTで応答しセッションを正常に閉じます。

- [#17287](https://github.com/emqx/emqx/pull/17287) MQTT-SNクライアントが接続またはWill状態で予期しないパケット（接続セットアップ中のDISCONNECT、Willハンドシェイク完了前のREGISTER、Willトピック存在前のWILLMSGUPD）を受信してクラッシュする問題を修正。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808ゲートウェイで、認証時に受け入れた電話番号を接続識別子として使用し、不一致の登録コード認証試行や異なる電話番号のアップリンクフレームを拒否するよう修正。

#### マルチテナンシー

- [#17118](https://github.com/emqx/emqx/pull/17118) マルチテナンシーのリストエンドポイント（`/mt/ns_list`, `/mt/ns_list_details`, `/mt/managed_ns_list`, `/mt/managed_ns_list_details`, `/mt/ns/{ns}/client_list`）のページネーションを改善：

  - RFC 8288準拠の `Link: <?...>; rel="next"` レスポンスヘッダーを追加。次ページがある場合はクエリのみのURIリファレンスを含み、存在しない場合は最終ページを示します。これにより、完全なページ（`len(results) == limit`）が「データなし」と区別できない問題を解消。
  - 既存の排他的カーソル（`last_ns`, `last_clientid`）に加え、包括的なキーセットカーソル（`first_ns`, `first_clientid`）を追加。包括的カーソルは完全一致検索（例：`?first_ns=foo&limit=1`）をサポートし、ページネーションのLinkヘッダーで維持可能。両者は同一リクエストで排他であり、両方指定するとHTTP 400を返します。

- [#17406](https://github.com/emqx/emqx/pull/17406) 名前空間管理者が開始したトレースでキャプチャされるイベントを、その管理者の名前空間に制限。トピック、IPアドレス、クライアントIDタイプのトレースに適用。ルールIDタイプのトレースは既にこの動作でした。

#### プラグイン

- [#16784](https://github.com/emqx/emqx/pull/16784) シングルノード展開時のプラグイン起動時のノイズの多い警告を削減。

  クラスター設定同期中にローカルノードからプラグイン設定を取得しようとすることをやめ、起動時の `config_not_found_on_node` 警告の繰り返しを回避。

- [#16823](https://github.com/emqx/emqx/pull/16823) 事前インストール済みプラグインのダッシュボードによる管理問題を修正。

  プラグインパッケージをノード起動前に `plugins/` に展開している場合、ダッシュボードから起動してもプラグイン設定ページで `Plugin Config Not Found` が発生しなくなりました。

- [#16842](https://github.com/emqx/emqx/pull/16842) ピアノードにまだプラグイン設定がない場合のノイズの多い警告ログを削減。

  以前は起動時にピアからプラグイン設定を取得しようとして全ピアが設定なしの場合でも警告を出していました。現在はこの無害なケースをデバッグレベルでログ出力し、RPC失敗やタイムアウトなどの実際のエラーのみ警告として残します。

- [#16843](https://github.com/emqx/emqx/pull/16843) HTTPヘッダーおよびクエリ文字列パラメータがプラグインAPIハンドラーに渡されず、プラグインが空のヘッダーや欠落したクエリパラメータを受け取っていた問題を修正。

- [#16904](https://github.com/emqx/emqx/pull/16904) 同時に複数バージョンの同一プラグインを有効化または起動できないように制限。新しいバージョンを有効化すると古いバージョンは自動的に無効化され、管理APIアクションは他のバージョンがまだアクティブな場合に成功ではなく明確なエラーを返します。

- [#17247](https://github.com/emqx/emqx/pull/17247) プラグインのREST APIコールバックがクラッシュしたりタイムアウト時間を超過した場合、ブローカーは失敗したAPIメソッドとパス、設定されたタイムアウトをログに記録するようになりました。これにより、混在するトラフィックログの中でも問題のある呼び出しを特定できます。タイムアウトは警告（エラーではなく）としてログに記録され、プラグインコールバックが正当により多くの時間を必要とする場合に設定を上げるべき`plugins.api_endpoint.timeout`のヒントが含まれます。

- [#17473](https://github.com/emqx/emqx/pull/17473) プラグインのErlangアプリケーションが停止できない場合（他の実行中のアプリケーションが依存しているため）、`unabled_to_stop_plugin_apps`のログレベルを警告から情報に引き下げました。これはプラグインアンロード時に予期される対応不要の状態であり、もはや警告を発しません。

- [#17575](https://github.com/emqx/emqx/pull/17575) `emqx_username_quota`プラグインの競合状態を修正しました。これにより、ユーザー名ごとのセッションカウンターが実際のトラッキングされているクライアント数と不整合になる問題が解消されました。カウンターが0未満に減算されてから削除される間に、同時にセッション登録で増加すると増加分が永久に失われる可能性がありました。

#### REST API

- [#17002](https://github.com/emqx/emqx/pull/17002) `minirest`ライブラリをバージョン1.4.12に更新しました。このバージョンでは、EMQX APIが`204 No Content`ステータスラインで不正な`content-length`ヘッダーを生成するバグを修正しています。

- [#17054](https://github.com/emqx/emqx/pull/17054) `GET /api/v5/configs?key=...`が`Accept: application/json`設定時に不完全なデータを返す問題を修正しました。

  以前はJSONレスポンスが`key`クエリパラメータを無視し、`multi_tenancy`などのキーを含まない固定のルート設定のサブセットを常に返していました。現在はJSONレスポンスでもhocon（text/plain）レスポンスと一貫して`key`パラメータを正しく反映します。

- [#17319](https://github.com/emqx/emqx/pull/17319) `GET /api/v5/schemas/{hotconf,actions,connectors}`が`Content-Type: application/json`でレスポンスを返すようになりました。以前はレスポンスボディは有効なJSONでしたが、ヘッダーが`text/plain; charset=utf-8`であり、コンテンツタイプで処理するクライアントが動作しませんでした。

#### オブザーバビリティ

- [#16661](https://github.com/emqx/emqx/pull/16661) 無効なトピックが要求された際の`topic_metrics`および`cluster_rpc`のログを改善しました。
- [#16674](https://github.com/emqx/emqx/pull/16674) ErlangのPIDをログデータフィールドとして確実に出力するようにしました。
- [#16876](https://github.com/emqx/emqx/pull/16876) ログメッセージ`msg_publish_not_allowed`を`msg_not_routed_to_subscribers`に変更しました。
- [#16879](https://github.com/emqx/emqx/pull/16879) 監査ログDBキャッシュサイズの主要設定キーとして`log.audit.cache_size`を追加し、後方互換性のために`log.audit.max_filter_size`も維持しました。
- [#17513](https://github.com/emqx/emqx/pull/17513) Prometheusのマッチした認可の許可/拒否メトリクスを修正し、実際の認可判定を正しく反映するようにしました。

#### デプロイメント

- [#16545](https://github.com/emqx/emqx/pull/16545) `node.cookie`の`#`文字の取り扱いを修正しました。以前は`#`を含む場合、`#`より前の部分のみが有効でした（例：`abc#d`なら`abc`のみがクッキーとして使用されていました）。

  バックスラッシュ、シングルクォート、ダブルクォート、スペースなどの問題文字を拒否するバリデーションを追加しました。

- [#16620](https://github.com/emqx/emqx/pull/16620) aarch64環境でのCRC32C動的ライブラリ読み込み問題を修正しました。

- [#16657](https://github.com/emqx/emqx/pull/16657) 古いノードバージョンから新しいノードへの設定インポート時に、値が新しいコードに合わせてアップグレードされず異常動作する問題を修正しました。

  例として、5.10.0から6.0.0へのMQTTコネクターの静的clientidのインポートがあります。5.10.0ではユーザー名とパスワードは特定の静的clientidに関連付けられず、内部的に特定の表現でした。後のバージョンではこれを関連付け可能にし、内部表現も異なります。以前のEMQXバージョンではこの内部表現変換が欠落していました。

- [#17024](https://github.com/emqx/emqx/pull/17024) ダッシュボードのHTTPリスナーがIPv6アドレスの場合、自動的にIPv6を使用するようになり、`inet6 = true`の明示設定が不要になりました。

- [#17227](https://github.com/emqx/emqx/pull/17227) クラスター設定ファイル保存エラー時にファイル名と原因をログに明示するようにしました。

  `cluster.hocon`（またはそのディレクトリ）が読み取り専用、イミュータブル、または書き込み不可の場合（例：コンテナに読み取り専用マウント）、ダッシュボードやREST API経由の設定変更は以前はHTTP 400で不透明なエラーを返し、ファイル名がログに出ませんでした。

  現在は：

  - 実際のファイルパスと理由（`eacces`、`eperm`、`ebusy`など）を含む`failed_to_save_conf_file`ログを出力し、運用者向けの原因例もヒントとして表示。
  - HTTP 400レスポンスボディにファイル名と理由を構造化して返し、ダッシュボード上で原因を容易に確認可能。

  以前は一時ファイル書き込み失敗時（例：読み取り専用ディレクトリ）にAPIがHTTP 200を返しつつ変更が永続化されない問題もありましたが、これも正しく失敗を報告するようになりました。

- [#17246](https://github.com/emqx/emqx/pull/17246) `jose`ライブラリを1.11.10から1.11.12にアップグレードし、新しいOTPリリース向けのECおよびEdDSAキーの修正を取り込みました。

- [#17252](https://github.com/emqx/emqx/pull/17252) 公式ダウンロードサイトでプラグインパッケージと共に`.sha256`チェックサムサイドカーを公開し、ダウンロードしたプラグインアーカイブの整合性検証が可能になりました。

- [#17254](https://github.com/emqx/emqx/pull/17254) コンテナ内のメモリ使用量報告を改善しました。ブローカーはcgroup v2、cgroup v1、ホストの`/proc/meminfo`のうち最も制約の厳しいメモリ値を選択します（最小の非ゼロ合計値を選び、使用率が大きい方が優先）。以前はcgroup制限が厳しいコンテナでホスト側の値が70%以上を示す一方、cgroup制限は10%未満だったり、その逆もありました。また、メモリ制限なしのcgroupでは使用率が約0%と誤認されていました。過負荷保護閾値や`Memory used`メトリクスは実際にプロセスを制約する制限を反映します。

- [#17271](https://github.com/emqx/emqx/pull/17271) 公式EMQX Dockerイメージのセキュリティ強化を行い、イメージスキャナーの指摘を解消しました：

  - ランタイムイメージビルド時にDebianのセキュリティアップグレードを適用し、最新のパッチ済み`libssl3t64`を使用。
  - 未使用の`libgnutls30t64`パッケージを削除。EMQXはErlang/OTP経由でOpenSSLを使用し、GnuTLSはリンクしないため、`curl`の依存としてのみ存在していました。
  - Debianの`curl`パッケージを[stunnel/static-curl](https://github.com/stunnel/static-curl)の静的リンク済みバイナリに置き換え（OpenSSL、HTTP/2、HTTP/3対応、RTMPやGnuTLSなし）。Debian版は`librtmp1`経由で`libgnutls30t64`を再導入していましたが、静的バイナリはこれを回避しつつ、コンテナのヘルスチェックで`curl`を呼ぶ動作は維持します。

- [#17311](https://github.com/emqx/emqx/pull/17311) コンテナのホスト名が解決できない場合のDocker起動を修正しました。エントリポイントはノード名自動生成前にインターフェースのIPアドレスにフォールバックし、ノードホストが特定できなければ明確なエラーで失敗します。

- [#17342](https://github.com/emqx/emqx/pull/17342) エクスポートされた`cluster.hocon`に部分的な`node`セクションが含まれている場合、クラスタ設定インポート時に`required_field: node.cookie`のスキーマチェックエラーが発生する問題を修正しました。読み取り専用のルート（`node`、`rpc`）はデータインポート対象外のため、インポート前に設定から削除し、実行中ノードの値を検証に使用します。

- [#17369](https://github.com/emqx/emqx/pull/17369) ダッシュボードリスナーのデフォルト設定（`http.bind`およびプレースホルダーのHTTPS用`ssl_options`）をユーザー編集可能な`etc/emqx.conf`から配布済みの`etc/base.hocon`に移動しました。以前は`emqx.conf`のハードコードされたブロックが再起動時にデフォルトの自己署名証明書へのランタイム更新を静かに元に戻していました。ダッシュボード、REST API、`emqx_acme`プラグインの自動HTTPS設定によるランタイム更新は再起動後も正しく保持されます。

- [#17536](https://github.com/emqx/emqx/pull/17536) ダッシュボードのSSLリスナー`password`やその他のシークレット型設定フィールド（MQTTブリッジパスワード、クラスターリンクパスワード、ダッシュボードOIDCクライアントシークレット、S3シークレットアクセスキー、AI補完APIキー、Pulsar/RocketMQ認証情報など）において、`file://`オプションをツールチップで明示しました。ジェネリックなシークレット型説明では既にこの慣習が記載されていましたが、フィールド固有の説明がそれを隠していたため、ユーザーがリテラル値のみ受け付けると誤認していました。

- [#17540](https://github.com/emqx/emqx/pull/17540) SSLリスナーで`password = "file://..."`を設定し、かつキーファイルが暗号化されている場合に、設定検証で`bad_password_or_invalid_keyfile`エラーとなるバグを修正しました。`file://`参照はランタイムだけでなく検証時にも解決されます。

## 6.0.2

*リリース日: 2026-01-16*

EMQX 6.0.2にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化点

#### セキュリティ

- [#16461](https://github.com/emqx/emqx/pull/16461) EMQXはTLS 1.3のステートレスセッションチケットによるセッション再開をサポートし、サーバー側のセッション状態を必要とせずにクライアントがTLS接続を再開できるようになりました。

  **設定**

  - **ノードレベル**: `node.tls_stateless_tickets_seed`

    TLS 1.3ステートレスセッションチケット生成に使用する秘密鍵シード。

  - **リスナーレベル**: `listeners.ssl.<name>.ssl_options.session_tickets`

    TLS 1.3セッション再開を有効化。サポートされる値：

    - `disabled`（デフォルト）
    - `stateless`
    - `stateless_with_cert`（チケットに証明書情報を含む）

  **注意**

  - セッションチケットは`node.tls_stateless_tickets_seed`が設定（空でない）され、かつリスナーの`session_tickets`が有効な場合にのみ生成されます。
  - `session_tickets`が有効でも`node.tls_stateless_tickets_seed`が空の場合、セッションチケットは生成されず、リスナー起動時にエラーログが出力されます。

  このPRではTLS 1.2セッション再開設定の修正も含まれています。以前はSSLリスナーの`reuse_sessions`オプションが無効で、EMQXは常にTLS 1.2セッション再開を有効化していました。現在は無効化可能です。なおTLS 1.2セッション再開は6.2.0以降デフォルトで無効になります。

#### ルールエンジン

- [#16524](https://github.com/emqx/emqx/pull/16524) ルールエンジンSQLのbase64エンコード/デコード関数を強化し、パディングとURLセーフオプションをサポートしました。

  `base64_encode`および`base64_decode`関数は以下のオプションパラメータをサポートします：

  - **`no_padding`**：パディング文字（`=`）なしでエンコード/デコード。エンコード文字列からパディングを除去したい場合やパディングなし文字列をデコードする際に有用です。
  - **`urlsafe`**：URLセーフなbase64エンコード/デコード。`+`を`-`に、`/`を`_`に置換し、URLでエンコード不要な文字列にします。

  これらのオプションは単独または任意の順序で組み合わせて使用可能です。

  **ルールSQLの例：**

  パディングなしでエンコード：

  ```sql
  SELECT base64_encode(payload, 'no_padding') as encoded FROM "t/#"
  ```

  URLセーフ文字でエンコード：

  ```sql
  SELECT base64_encode(payload, 'urlsafe') as encoded FROM "t/#"
  ```

  両方のオプションでエンコード（パディングなし＋URLセーフ）：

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

- [#16533](https://github.com/emqx/emqx/pull/16533) JSONデータやJWTトークンからドット区切りのキー経路で値を抽出する可変長式ヘルパー関数`json_value`と`jwt_value`を追加しました。

  - `json_value`はJSONバイナリ文字列からドット区切りのキーでネストされたオブジェクトの値を抽出します。
  - `jwt_value`はJWTのペイロードをデコードし、同様のドット区切りパスでクレーム値を抽出します。

  **例**：

  - `username`がJSONオブジェクトの場合、`json_value(username, 'shop.floor')`でネストされたフィールドにアクセス可能。
  - `password`がJWTでカスタムクレームを含む場合、`jwt_value(password, 'client_attrs.unitid')`でネスト値にアクセス可能。

- [#16539](https://github.com/emqx/emqx/pull/16539) ルールエンジンの`spb_decode`関数使用時にSparkplug Bメトリックのエイリアス追跡をサポートしました。

  デバイスやエッジノード（EoN）が`NBIRTH`または`DBIRTH`メッセージをパブリッシュした後、EMQXはメッセージ内のエイリアスと名前のマッピングを記録します。同じセッションの`NDATA`または`DDATA`メッセージに`spb_decode`を適用すると、元のメトリック名が自動的に復元され、デコード出力に含まれます。

  注意：フォールバックアクション実行時は環境にマッピングが存在しないため、フォールバックアクションが未デコードの`DDATA`/`NDATA`ペイロードをSparkplug Bトピックに再パブリッシュすると、メトリックの`name`フィールドはエイリアスマッピングで補完されません。

#### Durable Storage

- [#16136](https://github.com/emqx/emqx/pull/16136) Durable Storageのリソース管理とパフォーマンスを改善しました。

  Durable Storageデータベースグループの概念を導入し、メンバー間でメモリテーブルサイズやディスク使用量クォータなどのリソースを共有可能にしました。

  新たに以下のメトリクス（DBグループ単位）を追加：

  - `emqx_ds_disk_usage`：SSTファイルの合計サイズ
  - `emqx_ds_write_buffer_memory_usage`：RocksDBメモリテーブルサイズ
  - `emqx_ds_total_trash_size`：ゴミSSTファイルのディスク使用量

  新たに以下のグループ設定を追加：

  - `durable_storage.db_groups.<group>.storage_quota`：SSTファイルサイズのソフトクォータ
  - `durable_storage.db_groups.<group>.write_buffer_size`：最大メモリテーブルサイズ
  - `durable_storage.db_groups.<group>.rocksdb_nthreads_high`および`rocksdb_nthreads_low`：RocksDBスレッドプールサイズ

  クォータ超過時に発生する新しいアラーム`db_storage_quota_exceeded:<DB>`も追加しました。詳細はドキュメントの「Storage Quota」セクションを参照してください。

  セッションチェックポイントのデフォルト間隔は15秒に変更されました。

- [#16286](https://github.com/emqx/emqx/pull/16286) デフォルトのDurable Storage設定を最適化しCPU負荷を低減しました。このPRではDBでサブスクリプションを使用しない場合に無効化します。

#### パフォーマンス

- [#16413](https://github.com/emqx/emqx/pull/16413) MQTTセッションプロセスの冗長な監視を減らし、サブスクリプション処理のパフォーマンスを向上させました。

### バグ修正

#### Core MQTT機能

- [#16354](https://github.com/emqx/emqx/pull/16354) MQTT v5接続で`request-response-information`プロパティ処理時の型不一致によるクラッシュを修正しました。

- [#16515](https://github.com/emqx/emqx/pull/16515) ブローカーがクライアントが通知した`Maximum-Packet-Size`を超えるメッセージを送信した際にWebSocket接続がクラッシュする問題を修正しました。

- [#16569](https://github.com/emqx/emqx/pull/16569) 高負荷時にフラッピング検出用の`emqx_flapping`プロセスがクラッシュする稀な競合状態を修正しました。

#### データ統合

- [#16265](https://github.com/emqx/emqx/pull/16265) ヘルスチェックで現在のEMQXノードに割り当てられたパーティションのみリーダー接続を検証するようにし、不要なアイドル接続や誤警報を防止しました。

  以前はKafkaソースコネクターが全パーティションのリーダー接続をチェックしていました。クラスター環境では各ノードが一部のパーティションのみ所有するため、未割り当てパーティションのリーダー接続がアイドル状態となり、Kafkaのタイムアウト（デフォルト10分）で切断され誤警報が発生していました。

- [#16542](https://github.com/emqx/emqx/pull/16542) Kafkaが過負荷時にプロデューサー接続が早期切断される問題を修正し、過剰なリトライを防止しました。

  プロデュースリクエストのタイムアウトはメタデータリクエストの2倍以上（最低30秒）に自動設定され、メタデータリクエストが長引いても不要な再接続やリトライが減少します。特にメタデータリクエストタイムアウトが小さい設定時に効果的です。

- [#16352](https://github.com/emqx/emqx/pull/16352) Apache Pulsarクライアントを2.1.2にアップグレードしました。Pulsarプロデューサーアクションの`batch_size`が`1`の場合、単一メッセージを単一要素バッチではなく単独でエンコードするようになりました。これによりKey Share戦略でのコンシューマー負荷分散が可能になります。

- [#16383](https://github.com/emqx/emqx/pull/16383) IoTDBコネクターのREST APIドライバー使用時のヘルスチェックを改善しました。

  以前はクライアント認証情報を検証していませんでしたが、現在は軽量なno-opクエリを送信し、誤設定された認証情報を早期に検出可能です。

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTTソースがコネクター再接続後にメッセージ受信を停止する問題を修正しました。

  以前はMQTTソースのコネクターが接続回復後にトピックの再サブスクライブを行わず、コネクター再起動まで動作が停止していました。現在は再接続時に自動的に再サブスクライブします。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) クラスターリンクのルート複製プロトコル回復シーケンスで、リモート側が再ブートストラップを必要としているにもかかわらず誤ってスキップしていた問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) クラスターリンクのガベージコレクションロジックで、複数の独立したクラスターリンクが長期間ダウンしている環境において、内部ルーティングテーブルからアクティブルートを誤って削除する問題を修正しました。

- [#16465](https://github.com/emqx/emqx/pull/16465) `gen_rpc`を3.5.1にアップグレードしました。

  旧バージョンではピアノードが到達不能時に接続タイムアウトのクラッシュログが長時間続く問題がありました。新バージョンでは長いクラッシュログがなくなり、クラッシュログは読みやすいエラーログに変わりました。また、頻発する`failed_to_connect_server`ログはスロットリングされ、スパムを防止します。

- [#16544](https://github.com/emqx/emqx/pull/16544) クラスターの自動クリーン処理の堅牢性を改善しました。以前はノード起動時に自動クリーンが無効化されていると、その後の設定変更でも有効化されませんでした。

#### アップグレード

- [#16308](https://github.com/emqx/emqx/pull/16308) EMQX 5.3.0以前のバージョンからアップグレード後に多要素認証（MFA）が有効化できない問題を修正しました。これはログインユーザーデータベースの互換性がないことが原因でした。

#### 設定管理

- [#16397](https://github.com/emqx/emqx/pull/16397) リスナー起動前にTLS証明書およびキーのファイル検証を追加しました。

  EMQXはSSLリスナー設定解析時に基本的な検証を行い、無効なPEMファイル検出時にエラーレベルのログ（例：`invalid_pem_file_ignored`、`bad_keyfile_ignored`）を出力します。これによりTLSハンドシェイク失敗のトラブルシューティングが容易になります。

#### アクセス制御

- [#16423](https://github.com/emqx/emqx/pull/16423) 認証時のJWT `aud`（オーディエンス）クレーム検証を追加しました。

  `verify_claims`で`aud`が設定されている場合、JWTは有効な`aud`値を含む必要があります。文字列と配列の両形式をサポートします：

  - `aud`が文字列の場合、設定値と完全一致する必要があります。
  - `aud`が配列の場合、少なくとも1つの要素が設定値と一致する必要があります。
  - 空文字列または空配列は検証失敗となります。
  - `verify_claims`で設定されているのに`aud`クレームが欠落している場合も検証失敗となります。

- [#16459](https://github.com/emqx/emqx/pull/16459) SCRAM認証HTTP APIの問題を修正しました。ユーザー作成API呼び出しで誤ったユーザーIDが返されていました。

#### オブザーバビリティ

- [#16417](https://github.com/emqx/emqx/pull/16417) `resource_exception`イベントのログ量を削減しました。リソース例外発生時のログはスロットリングされ、大きなタームはマスクされて過剰なログ出力を防止します。

- [#16537](https://github.com/emqx/emqx/pull/16537) 特定の`gen_rpc`エラーメッセージで発生するフォーマッタークラッシュを修正しました。

  以前は`gen_rpc`が特定のエラー（例：送信タイムアウト）をログ出力する際にEMQXが「FORMATTER CRASH」エラーでクラッシュすることがありました。現在はフォーマッターが安全に処理します。

## 6.0.1

*リリース日: 2025-11-11*

EMQX 6.0.1にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 強化点

#### メッセージキュー

- [#16080](https://github.com/emqx/emqx/pull/16080) メッセージキュー機能を無効化する設定オプションを追加しました。メッセージキューを無効化するとクラスターのリソース使用量がわずかに削減されます。Durable Sessionsも無効化すると、Durable Storageの維持を回避でき、管理負荷軽減とパフォーマンス向上が期待できます。

- [#16096](https://github.com/emqx/emqx/pull/16096) クライアントが存在しない`$q/`トピックにサブスクライブした際にメッセージキューを自動作成するサポートを追加しました。通常キューとラストバリューセマンティクスキューの両方で自動作成を有効化する設定オプションがあります。

- [#16097](https://github.com/emqx/emqx/pull/16097) 通常メッセージキューへのメッセージ書き込みを最適化し、トランザクション付き追加をダーティ追加関数に置き換えました。QoS 0メッセージは非同期追加操作を使用します。これにより通常キューへのメッセージ挿入性能が大幅に向上します。

- [#16098](https://github.com/emqx/emqx/pull/16098) システム内のメッセージキュー総数を制限する最大キュー数設定オプションを追加しました。

- [#16152](https://github.com/emqx/emqx/pull/16152) キューごとの最大メッセージ数および総メッセージサイズの制限を導入しました。メッセージ追加レイテンシを監視する新たなメトリクスも追加し、パフォーマンスやキュー制限問題の診断に役立ちます。

#### データ統合

- [#16121](https://github.com/emqx/emqx/pull/16121) GreptimeDBインジェスタークライアントを[v0.2.3](https://github.com/GreptimeTeam/greptimedb-ingester-erl/releases/tag/v0.2.3)にアップグレードしました。複数のバグ修正と行ベースgRPCプロトコルのサポート追加（列ベースプロトコルは非推奨）を含みます。

  さらにCIイメージを最新の安定版GreptimeDBに更新しました。

- [#16127](https://github.com/emqx/emqx/pull/16127) [#16121](https://github.com/emqx/emqx/pull/16121)の変更に伴うGreptimeDBコネクターの不正な文字列値問題を修正しました。

#### パフォーマンス

- [#15949](https://github.com/emqx/emqx/pull/15949) リスナー設定の`parse_unit`オプションのデフォルト値を`chunk`から`frame`に変更しました。ペイロードサイズがソケットバッファ（デフォルト4KB）を超える場合にCPU使用率を大幅に削減できます。

  **注意**：`parse_unit = frame`の場合、`PUBLISH`パケットが最大許容サイズを超えると、EMQXは`DISCONNECT`パケットを送信せず接続を切断します。

- [#16165](https://github.com/emqx/emqx/pull/16165) `GET /clients_v2` APIのパフォーマンスを最適化しました。クラスターに約5万クライアント以上存在する場合、クライアントリスト取得APIの呼び出しが非常に遅くなるかタイムアウトする問題を解消しました。

### バグ修正

#### Core MQTT機能

- [#15884](https://github.com/emqx/emqx/pull/15884) 稀にグローバルルーティングテーブルが長期間クラスターから離脱したノードのルーティング情報を無期限に保持する問題を解決しました。

- [#15518](https://github.com/emqx/emqx/pull/15518) 多数の共有サブスクライバーが同時に切断された際に、クラスターのルーティングテーブルおよび共有サブスクリプション状態に不整合が蓄積される競合状態を解消しました。

#### アップグレード

- [#16047](https://github.com/emqx/emqx/pull/16047) EMQX Enterpriseベースバージョン5.8.0以降から6.0へのローリングアップグレードをサポートしました。アップグレード時に旧設定は6.0でサポートされる新フォーマットに自動変換されます。具体的には非推奨の`bridges`設定ルートが新しい`connectors`、`sources`、`actions`ルートに変換されます。

  ただしGCP PubSub ConsumerおよびKafka Consumerソースは手動変更が必要です。`topic_mapping`フィールドが含まれている場合は削除し、以前の`topic_mapping`の各エントリごとに「Source + Rule」ペアを手動で作成してください。

#### セキュリティ

- [#16156](https://github.com/emqx/emqx/pull/16156) EMQX 5.10と比較して一部依存関係のデフォルト設定が欠落し、RSA署名検証に失敗する可能性がある問題を修正しました。欠落したデフォルト設定により以下のようなログエラーが発生していました：

  ```
  {sign_unsupported,[[{rsa_padding,rsa_pkcs1_padding}]]}, [{jose_jwa_unsupported,verify,5,[{file,"src/jwa/jose_jwa_unsupported.erl"},{line,55}]}
  ```

- [#16175](https://github.com/emqx/emqx/pull/16175) TLS証明書の定期的なガベージコレクション処理で、管理されたネームスペースの設定で使用中の証明書ファイルを誤って削除する問題を修正しました。

#### アクセス制御

- [#16081](https://github.com/emqx/emqx/pull/16081) 拡張認証およびメモリベースセッションを使用するクライアントが`session_stepdown_request_exception`でクラッシュする問題を修正しました。

  <details> <summary>エラーログ例</summary>

  ```
  2025-09-24T07:13:08.973954+08:00 [error] clientid: someclientid, msg: session_stepdown_request_exception, peername: 127.0.0.1:41782, username: admin, error: exit, reason: calling_self, stacktrace: [{gen_server,call,3,[{file,"gen_server.erl"},{line,1222}]},{emqx_cm,request_stepdown,4,[{file,"emqx_cm.erl"},{line,427}]},{emqx_cm,do_takeover_begin,2,[{file,"emqx_cm.erl"},{line,398}]},{emqx_cm,takeover_session,2,[{file,"emqx_cm.erl"},{line,384}]},{emqx_cm,takeover_session_begin,2,[{file,"emqx_cm.erl"},{line,305}]},{emqx_session_mem,open,4,[{file,"emqx_session_mem.erl"},{line,210}]},{emqx_session,open,3,[{file,"emqx_session.erl"},{line,263}]},{emqx_cm,'-open_session/4-fun-1-',4,[{file,"emqx_cm.erl"},{line,290}]},{emqx_cm_locker,trans,2,[{file,"emqx_cm_locker.erl"},{line,32}]},{emqx_channel,post_process_connect,2,[{file,"emqx_channel.erl"},{line,575}]},{emqx_connection,with_channel,3,[{file,"emqx_connection.erl"},{line,852}]},{emqx_connection,process_msg,2,[{file,"emqx_connection.erl"},{line,470}]},{emqx_connection,process_msgs,2,[{file,"emqx_connection.erl"},{line,462}]},{emqx_connection,handle_recv,3,[{file,"emqx_connection.erl"},{line,406}]},{proc_lib,wake_up,3,[{file,"proc_lib.erl"},{line,340}]}], action: {takeover,'begin'}, ...
  ```

  </details>

#### クラスタリング

- [#16123](https://github.com/emqx/emqx/pull/16123) Mriaレプリケーション管理コンポーネントのバグを修正し、コアレプリカントクラスターでクラスタージョインがハングまたは未完了になる問題を解決しました。

  新しいコアノードの追加を伴うクラスタ変更時に、これら新コアノードがレプリカントに必要なレプリケーション関連プロセスを起動できず、アップグレード済みまたは新規追加のレプリカントが起動時にハングすることがありました。

  Kubernetes環境ではレディネスプローブ失敗によりコントローラーが該当レプリカントPodを繰り返し再起動する原因となっていました。

  この問題は通常、新しいコアとレプリカントノードを既存クラスターに追加するアップグレードロールアウトで発生しました（例：既存2コア2レプリカントに2コア2レプリカントを追加）。

#### ルールエンジン

- [#16028](https://github.com/emqx/emqx/pull/16028) ルールエンジンの`jq`関数のメモリリークを修正しました。

  以前は`jq`組み込み関数`index`（例：`.key | index("name")`）使用時にメモリリークが発生していました。

#### データ統合

- [#16010](https://github.com/emqx/emqx/pull/16010) フォールバックアクションの`Republish`で、元のルールSQLに`metadata`フィールドが含まれていない場合に`function_clause`エラーで失敗する問題を修正しました。

  エラーログ例：

  ```
  [error] tag: RESOURCE, msg: failed_to_trigger_fallback_action, reason: {error,function_clause}, fallback_kind: republish, primary_action_resource_id: <<"action:type:name:connector:type:name">>, republish_topic: <<"republish/topic">>
  ```

- [#16046](https://github.com/emqx/emqx/pull/16046) 数百のアクションを含むコネクター設定のロードや再起動時に発生するOOMクラッシュの可能性を修正しました。

- [#16140](https://github.com/emqx/emqx/pull/16140) Redisクラスターのフェイルオーバー問題を修正し、コネクターが「接続中」状態に固まるのを防止しました。

  以前はEMQXのRedisクラスタークライアントが通常のクエリ失敗時のみクラスタートポロジーを更新し、定期的な`PING`失敗では更新しませんでした。そのためフェイルオーバー後に他のコマンドが発行されないと古いトポロジーを使い続け、復旧できませんでした。

  修正後は失敗した`PING`応答もトポロジー更新をトリガーし、フェイルオーバー検知と迅速な復旧を保証します。

#### MQTT Durable Sessions

- [#16105](https://github.com/emqx/emqx/pull/16105) Durable Storageのパフォーマンス最適化を行い、Durable Session使用クライアントの`CONNACK`レイテンシを低減しました。

- [#16129](https://github.com/emqx/emqx/pull/16129) Durable Storageのトランザクション設定をランタイムで変更可能にしました。以前はノード再起動が必要でした。

#### オブザーバビリティ

- [#15963](https://github.com/emqx/emqx/pull/15963) リモートシェル（`remsh`）のループ評価中に生成される過剰な監査ログエントリを削減しました。

- [#15967](https://github.com/emqx/emqx/pull/15967) 大量の監査ログクリーンアップ中にMnesiaトランザクションがブロックされ、急激なメモリ増加を招く問題を修正しました。

- [#16060](https://github.com/emqx/emqx/pull/16060) 非ASCII文字を含む深いネストのデバッグレベルログメッセージで発生するロガーフォーマッタークラッシュを修正しました。

  <details> <summary>エラーログ例</summary>

  ```
  2025-09-29T06:55:34.120640+00:00 debug: FORMATTER CRASH: {report,#{request => #{messages => [#{role => <<"user">>,content => <<"{\"msg\": \"hello\"}">>}],system => <<"将输入的 JSON 数据中，值为数字的 value 相加起来，并输出，只需返回输出结果。"/utf8>>,model => <<"claude-3-haiku-20240307">>,max_tokens => 100},msg => emqx_ai_completion_request}}
  2025-09-29T06:55:34.120780+00:00 [debug] formatter_crashed: emqx_logger_textfmt, config: #{time_offset => [],chars_limit => unlimited,depth => 100,single_line => true,template => ["[",level,"] ",msg,"\n"],with_mfa => false,timestamp_format => auto,payload_encode => text}, log_event: #{meta => #{line => 44,pid => <0.281254.0>,time => 1759128934120640,file => "emqx_ai_completion_anthropic.erl",gl => <0.4317.0>,mfa => {emqx_ai_completion_anthropic,call_completion,3},report_cb => fun logger:format_otp_report/1,matched => <<"t/1">>,namespace => global,clientid => <<"c_emqx">>,trigger => <<"t/1">>,rule_id => <<"r1sczoo0">>,rule_trigger_ts => [1759128934120]},msg => {report,#{request => #{messages => [#{role => <<"user">>,content => <<"{\"msg\": \"hello\"}">>}],system => <<"将输入的 JSON 数据中，值为数字的 value 相加起来，并输出，只需返回输出结果。"/utf8>>,model => <<"claude-3-haiku-20240307">>,max_tokens => 100},msg => emqx_ai_completion_request}},level => debug}, reason: {error,badarg,[{erlang,iolist_to_binary,[["[",[["messages",": ",[[91,[[#...
  ```

  </details>

- [#16134](https://github.com/emqx/emqx/pull/16134) 新しいLog Tracesが一部のケースで作成されない後方互換性問題を修正しました。

#### レートリミット

- [#16160](https://github.com/emqx/emqx/pull/16160) 個別クライアント接続のレートリミットアルゴリズムを改善しました。以前は接続直後や非アクティブ期間後に一時的にパブリッシュレート制限を超過することがありました。

  この更新によりリミッターの挙動がより予測可能かつ一貫し、接続開始時から正しくレート制限が適用されます。

## 6.0.0

*リリース日: 2025-09-30*

EMQX 6.0.0にアップグレードする前に、破壊的変更と既知の問題を必ずご確認ください。

### 主な新機能

EMQX Enterprise 6.0.0はEMQX Enterpriseバージョン6シリーズの最初のリリースであり、大幅なアーキテクチャ改善と新機能をもたらします。

#### メッセージキュー

ネイティブのメッセージキュー機能はリアルタイムのMQTTパブリッシュ/サブスクライブと永続的な非同期キューイングを統合します。サーバーはトピックフィルターにマッチするメッセージをバッファリングし、サブスクライバーがオフラインでも保持します。クライアントは特殊な`$q/{topic}`トピックを通じてこれらのメッセージを消費でき、信頼性の高いメッセージ配信を実現します。

メッセージキューはオフラインメッセージ保存、ラストバリュー保持、柔軟なディスパッチ戦略をサポートし、MQTTにリアルタイムと耐久性の両方のメッセージング機能を拡張します。

#### ネームスペース

ネームスペース機能はダッシュボードでのネームスペース単位のロール管理によりマルチテナンシーとオブザーバビリティを向上させます。ユーザーは自身のリソース（ルール、アクション、コネクターなど）に限定され、管理者や閲覧者などの細かい権限を持ちます。ロールはダッシュボード、API、CLIで管理可能で、マルチテナント運用を簡素化します。

セッション数追跡も最適化され、接続数が1,000未満の場合はオンデマンドで更新し、それ以上は5秒ごとに更新します。旧バージョンからのローリングアップグレード中は一時的に不整合が見られますが、全ノード更新後に安定します。

#### MQTT Durable Sessions

Durable Storageはセッションデータをブローカーの他のメタデータから分離し、RAM使用量を大幅に削減しストレージ効率を向上させました。

新しい設定オプションによりRocksDBのメモリ使用量とパフォーマンスを細かく制御可能です。さらに、保存メッセージのデフォルトシリアライズスキーマをASN.1に更新し、効率をさらに高めています。

#### 新しいデータ統合

- Google BigQuery
- AWS AlloyDB
- CockroachDB
- AWS Redshift

#### 強化された統合

- **AWS**：
  - S3またはS3Tablesデータ統合使用時にEC2インスタンスのインスタンスメタデータサービスv2 APIをサポート。これによりAWS認証情報の手動設定なしにIAMロールを利用してS3バケットにシームレスにアクセス可能。
  - S3 TablesアクションでParquetフォーマットをサポート。

- **RabbitMQ**：RabbitMQシンクでカスタムヘッダーおよびプロパティテンプレートを定義可能にし、メッセージルーティングとRabbitMQ内互換性を強化。

- **Snowflake**：SnowflakeアクションのSnowpipeストリーミングアップロードモード（プレビュー機能）。

- **RocketMQ**：アクションに新しい`key`および`tag`テンプレートフィールドを追加し、Produce Strategyの`key_dispatch`オプションを追加。メッセージメタデータのカスタマイズ性を向上。

#### Elixirサポート

すべてのパッケージがMixビルドシステムを通じてElixirサポートを提供し、EMQXをElixirコミュニティに開放し、IExコンソールなどの優れたツールを利用可能にしました。

#### LDAPサポート強化

LDAP認可はJSON形式の拡張ACLルールをサポートし、LDAP認証はLDAPから直接ACLルールを取得可能に。クライアント側でキャッシュし、追加のLDAPクエリなしで認可を実行します。

#### トレーシング改善

最大トレース数（`trace.max_traces`）およびトレースファイルサイズ（`trace.max_file_size`）の設定可能な制限を追加。`max_file_size`到達時にトレースログは停止せず新ファイルにローテーションします。

#### クラスター管理

新しい`cluster.description`設定オプションにより、EMQXダッシュボードにカスタムクラスター説明を設定・表示可能になりました。

### 強化点

#### メッセージキュー

- [#15789](https://github.com/emqx/emqx/pull/15789) メッセージキューを実装しました。これは`topic_filter`で識別されるメッセージの集合で、各キューは明示的なライフサイクルを持ち、キューの存続期間中にキューのトピックフィルターにマッチするパブリッシュメッセージで自動的に補充されます。クライアントは`$q/{topic}`形式の特殊トピックをサブスクライブすることで協調的にキューからメッセージを消費できます。

#### Core MQTT機能

- [#15805](https://github.com/emqx/emqx/pull/15805) シャーディングされたファンアウトメッセージ配信を処理する専用ワーカープールを導入しました。

  以前はブローカープールがサブスクリプション管理とメッセージ配信の両方を処理しており、スケジューリング競合が発生していました。この変更によりファンアウト配信の負荷を専用プールに分離し、pub/sub操作のバランスと効率を向上させます。

#### アクセス制御

- [#15349](https://github.com/emqx/emqx/pull/15349) 認証および認可の外部リソース管理を最適化しました。以前は無効化された認証器や認可器に設定されたリソースに接続したままになることがありました。

- [#15294](https://github.com/emqx/emqx/pull/15294) LDAP認証および認可を強化しました。LDAP認可はJSON形式の拡張ACLルールをサポートし、LDAP認証はLDAPからACLルールを取得可能になりました。これらはクライアントメタデータにキャッシュされ、追加LDAPクエリなしで認可が実行されます。

- [#15730](https://github.com/emqx/emqx/pull/15730) 認証結果に基づくクライアントIDのオーバーライドをサポートしました。認証バックエンドが成功時に`clientid_override`属性を返すと、クライアントの元のクライアントIDを置き換えます。

  以下のバックエンドが`clientid_override`をサポートします：

  - HTTP
  - JWT
  - LDAP
  - MongoDB
  - MySQL
  - Postgres
  - Redis

- [#15820](https://github.com/emqx/emqx/pull/15820) 設定`authorization.no_match`のデフォルト値を`allow`から`deny`に変更し、より安全なデフォルトにしました。

#### クラスタリング

- [#15600](https://github.com/emqx/emqx/pull/15600) EMQXクラスターに説明ラベルを追加できる新設定`cluster.description`を導入しました。この説明は`PUT /cluster`で更新可能で、`GET /cluster` APIで取得できます。

#### LLMベースのMQTTデータ処理

（該当部分の詳細は省略されています）

- [#15467](https://github.com/emqx/emqx/pull/15467) AI Completion Providers向けのトランスポート設定オプションを公開しました。ユーザーはAI Completion Providersへの接続タイムアウトや最大接続数を設定できるようになりました。これにより、メッセージのスループットが高くプロバイダーに負荷がかかっている場合でも、`checkout_timeout` エラーの発生を防止できます。
- Flowデザイナーは[Google Geminiモデル](https://docs.mqttce.com/en/emqx/v6.0/flow-designer/gemini-node-quick-start.html)との統合をサポートしています。

- [#15631](https://github.com/emqx/emqx/pull/15631) AIプロバイダーで利用可能なすべてのモデルを一覧表示する新しいAPIエンドポイントを追加しました。
- [#15467](https://github.com/emqx/emqx/pull/15467) AI Completion Providers向けのトランスポートオプションを公開しました。これらのオプションにより、AI Completion Providerへの接続タイムアウトや最大接続数を設定できます。
- [#15724](https://github.com/emqx/emqx/pull/15724) AI Completion ProvidersおよびcompletionプロファイルでOpenAIの`response` APIを使用するための`openai_response`タイプを導入しました。

#### データ統合

- [#15418](https://github.com/emqx/emqx/pull/15418) EMQXはBigQueryとのデータ統合をサポートしました。

- [#15401](https://github.com/emqx/emqx/pull/15401) SnowflakeアクションにSnowpipe Streamingアップロードモードのサポートを追加しました。
  *注：Snowpipe Streamingは現在* [*プレビュー機能*](https://docs.snowflake.com/en/release-notes/preview-features) *であり、AWS上にホストされたSnowflakeアカウントのみで利用可能です。*

- [#15387](https://github.com/emqx/emqx/pull/15387) Kinesis Producerコネクターおよびアクションのヘルスチェックにレート制限を追加し、AWS APIのクォータに準拠するとともにクラスターの挙動を改善しました。

  - `ListStreams`および`DescribeStream`へのヘルスチェック呼び出しは、それぞれコネクターごとに5回/秒および10回/秒に制限され、AWSのレート制限に合わせています。
  - 分散リミッターはクラスター内のコアノードによって調整され、これらの制限を一貫して適用します。
  - ヘルスチェックがスロットリングされたりタイムアウトした場合、コネクターやアクションは切断状態とせず、以前の状態を維持します。

  また、`resource_opts.health_check_interval_jitter`を新たに導入し、`resource_opts.health_check_interval`に一様ランダム遅延を加えることで、同一コネクター配下の複数アクションが同時にヘルスチェックを実行する可能性を減らしています。

- [#15176](https://github.com/emqx/emqx/pull/15176) GreptimeDBコネクタークライアントをアップグレードし、自動作成されるテーブルのデフォルトTTLを設定するオプションパラメータ`ttl`をサポートしました。

- [#15649](https://github.com/emqx/emqx/pull/15649) EMQXはAWS AlloyDB、CockroachDB、AWS Redshiftとのデータ統合をサポートしました。

- [#15635](https://github.com/emqx/emqx/pull/15635) RocketMQアクションに新しいテンプレートフィールド`key`と`tag`を追加し、メッセージのキーとタグのカスタマイズを可能にしました。また、`Produce Strategy`フィールドに新しい`key_dispatch`オプションを導入しました。

- [#15621](https://github.com/emqx/emqx/pull/15621) S3 Tablesコネクターの`access_key_id`と`secret_access_key`をオプション化しました。省略した場合は、EMQXがデプロイされているEC2インスタンスのInstance Metadata Service v2 APIから取得します。

- [#15628](https://github.com/emqx/emqx/pull/15628) HStreamDBとのデータ統合を削除しました。

- [#15544](https://github.com/emqx/emqx/pull/15544) Datalayers統合向けにArrow Flight SQL NIFドライバーのサポートを追加しました。

- [#15637](https://github.com/emqx/emqx/pull/15637) RabbitMQアクションでメッセージヘッダーおよびプロパティのテンプレート化をサポートしました。

- [#15864](https://github.com/emqx/emqx/pull/15864) 廃止された「Bridges V1」APIおよび設定スキーマを削除しました。`/bridges/*`以下のすべてのエンドポイントおよび`bridges`ルートキーの設定項目は利用できなくなりました。データ統合は完全に「Connectors/Actions/Sources」モデルに移行しています。

- [#15583](https://github.com/emqx/emqx/pull/15583) `brod`クライアントをバージョン4.4.4に更新し、より広範なKafka APIのサポートを拡充しました。このアップデートは`JoinGroups` APIのバージョン`v0`〜`v1`の非推奨対応も含みます。

#### Smart Data Hub

- [#15525](https://github.com/emqx/emqx/pull/15525) 使用中の内部スキーマの削除を防止しました。スキーマがスキーマ検証やメッセージ変換で参照されている場合、ランタイムエラーや設定の不整合を避けるため削除できなくなりました。

#### Durable Storage

- [#15463](https://github.com/emqx/emqx/pull/15463) Durable StorageのRAM使用量とストレージ効率を改善しました。
  - RocksDBのメモリ使用量とストレージパフォーマンスを制御するために、以下の設定パラメータを導入しました：
    - `durable_storage.messages.rocksdb.write_buffer_size`：シャードごとのRocksDBメムテーブルサイズ
    - `durable_storage.messages.rocksdb.cache_size`：シャードごとのRocksDBブロックサイズ
    - `durable_storage.messages.rocksdb.max_open_files`：シャードごとのRocksDBが使用するファイルディスクリプタ数の上限
    - `durable_storage.messages.layout.wildcard_thresholds`：`wildcard_optimized_v2`ストレージレイアウトのワイルドカード閾値調整
  - さらに、保存メッセージのデフォルト`serialization_schema`を`asn1`に変更しました。

- [#16044](https://github.com/emqx/emqx/pull/16044) Durable Sessionsの設定項目の一部を削除または名称変更し、旧設定値は非推奨としました：

    - `durable_sessions.heartbeat_interval`は`durable_sessions.checkpoint_interval`に名称変更
    - `durable_sessions.idle_poll_interval`および`durable_sessions.renew_streams_interval`は削除（セッションは完全にイベント駆動に移行）
    - `durable_sessions.session_gc_interval`および`durable_sessions.session_gc_batch_size`は廃止

#### CLI

- [#15399](https://github.com/emqx/emqx/pull/15399) `node_dump`ツールが現在のシステム設定をHOCON形式でエクスポートするようになりました。パスワードやシークレットなどの機密情報は自動的にマスクされます。

#### ネームスペース

- [#15841](https://github.com/emqx/emqx/pull/15841) ネームスペースセッションのセッション数更新頻度を改善しました。

  - 接続数が1000未満のネームスペースは、要求に応じてセッション数を更新します。
  - 1000以上のネームスペースは、5秒ごとにセッション数を更新します。

  バージョン6.0未満からのローリングアップグレード中は、内部トラッキングテーブルの変更によりセッション数が一時的に不整合に見えることがあります。これは想定内であり、クライアントがアップグレード済みノードに再接続するにつれて、セッション数は徐々に安定し正確になります。

#### オブザーバビリティ

- [#15594](https://github.com/emqx/emqx/pull/15594) クラスター全体でのアクティブなトレース数の最大値を制御する新しい設定オプション`trace.max_traces`を導入しました。この制限は`emqx ctl trace`で管理されるノードローカルトレースには適用されません。

  また、トレース作成ごとの潜在的なatomリークを排除するためにトレース実装を最適化しました。

- [#15556](https://github.com/emqx/emqx/pull/15556) 個々のトレースファイルの最大サイズを制限する新しい設定オプション`trace.max_file_size`を導入しました。

- [#15650](https://github.com/emqx/emqx/pull/15650) トレースログの自動ローテーションを実装しました。

  トレースファイルサイズが`trace.max_file_size`を超えた場合、EMQXはそれ以降のイベントをすべて破棄して`stderr`に理解不能な警告を出すのではなく、古いイベントの一部を破棄しつつ最新のイベントは保持します。

  これに伴い以下が変更されました：

  * EMQXはアクティブなトレースごとに複数のトレースログファイルを保持します。トレースディレクトリの構成も変更されています。
  * トレースAPIもこの挙動を反映するよう更新されました。ログストリームAPIは、遅いコンシューマによるストリームの陳腐化など、新たなエラーを返す可能性があります。

- [#15904](https://github.com/emqx/emqx/pull/15904) トレースAPIを通じてトレース設定の閲覧および更新をサポートしました。

#### パフォーマンス

- [#15451](https://github.com/emqx/emqx/pull/15451) TCPリスナー向けの実験的な`socket`バックエンドを導入しました。これによりメッセージ処理のレイテンシ削減と計算リソース使用量の低減を目指します。新しい`tcp_backend`リスナーオプションで有効化可能です。

#### ビルドとツール

- [#15484](https://github.com/emqx/emqx/pull/15484) ビルドシステムを[Elixir](https://elixir-lang.org/)の[Mix](https://hexdocs.pm/elixir/introduction-to-mix.html)に切り替え、すべてのパッケージでネイティブなElixirサポートを可能にしました。この変更により開発者ツールが向上し、必要に応じてElixir依存関係との統合が可能になり、[IEx](https://hexdocs.pm/iex/IEx.html)シェルをより強力なEMQXコンソールとして利用できます。

#### ライセンス

- [#15921](https://github.com/emqx/emqx/pull/15921) クラスター全体の最大トランザクション数（TPS）に対するライセンスアラームを導入しました。
  - 各ノードは過去10秒間のMQTTメッセージ送受信の平均数をTPSとして計算します。
  - クラスター全体のTPSは5秒ごとに集計されます。
  - 観測されたTPSがライセンス上限を超えた場合、アラームが発生します。
  - アラームはより高いTPS許容量のライセンスが適用されるまで継続します。

#### MQTT over QUIC

- [#15997](https://github.com/emqx/emqx/pull/15997) 環境変数`QUICER_SKIP_NIF_LOAD=1`を設定することでQUICスタックのロードを無効化する機能を追加しました。

### バグ修正

#### Core MQTT機能

- [#15396](https://github.com/emqx/emqx/pull/15396) 切断されたクライアントの共有サブスクライブに対する冗長なクリーンアップ処理を削除しました。これらの処理は切断数が多い場合にクラッシュを引き起こし、グローバルブローカー状態の不整合を招く可能性がありました。

- [#15361](https://github.com/emqx/emqx/pull/15361) 不正（長さ不足）な`User-Property`ペアの解析時に発生していた`function_clause`エラーを修正しました。

- [#15783](https://github.com/emqx/emqx/pull/15783) リスナー更新完了後に接続レート制限の変更が即時反映されるようにしました。以前は内部リミッター状態の一部が設定変更に直接影響されず、バーストレート増加後も制限が厳しく見えることがありました。

#### アクセス制御

- [#15489](https://github.com/emqx/emqx/pull/15489) シングルサインオン（SSO）設定におけるOIDC発行者URL検証を修正しました。ポート番号を含むURL（例：`https://xxxxxxxx:8443/webman/sso/.well-known/openid-configuration`）が`bad_port_number`エラーで拒否されていた問題を解消し、これらのURLをサポートしました。

#### ルールエンジン

- [#15569](https://github.com/emqx/emqx/pull/15569) Republish Rule Actionで`direct_dispatch`テンプレートが空または非ブール値の場合に失敗する問題を修正しました。これらの場合はデフォルト値`false`を使用するようにしました。

#### データ統合

- [#15522](https://github.com/emqx/emqx/pull/15522) Snowflakeコネクターで`username`未指定時に起動失敗する問題を修正しました。
- [#15476](https://github.com/emqx/emqx/pull/15476) `emqx_connector_aggreg_delivery`のコールバック不足により、Azure Blob Storage、Snowflake、S3 Tablesなどの集約モードアクションの配信プロセス状態フォーマット時にクラッシュする問題を修正しました。`gen_server:format_status/1`での検査時も含みます。詳細な配信状態情報がログに記録されるようになりました。
- [#15394](https://github.com/emqx/emqx/pull/15394) アクションメトリクスが予期しない非同期応答により不整合になる稀な競合状態を修正しました。
- [#15647](https://github.com/emqx/emqx/pull/15647) MongoDBコネクターで、指定されたMongoDBアカウントに`foo`コレクションの`find`クエリ権限がない場合に`Disconnected`とマークされる問題を修正しました。
- [#15603](https://github.com/emqx/emqx/pull/15603) MQTTブリッジで古い接続が`Connected`のまま表示され、自動再接続されない問題を修正しました。
- [#15383](https://github.com/emqx/emqx/pull/15383) MQTTブリッジで起動失敗時にトピックインデックステーブルが適切にクリーンアップされない潜在的なリソースリークを修正しました。
- [#15786](https://github.com/emqx/emqx/pull/15786) RocketMQコネクターのプローブ時に発生する可能性のあるatomリークを修正しました。
- [#15806](https://github.com/emqx/emqx/pull/15806) Oracleアクションの作成時のバリデーションを改善しました。稀に無効なSQL文を含むアクションが正常に追加されてしまう問題を修正しました。
- [#15848](https://github.com/emqx/emqx/pull/15848) Oracleコネクターのエラー報告を改善しました。コネクターが切断状態になる際に、より具体的な理由をステータスに含めるようにし、診断を容易にしました。
- [#15693](https://github.com/emqx/emqx/pull/15693) Postgresベースのブリッジで、プール初期化時の競合条件によりコネクター削除後も接続プールが残るリソースリークを修正しました。接続プールが適切にクリーンアップされるようになりました。
- [#15543](https://github.com/emqx/emqx/pull/15543) HTTPサーバーデータ統合で、ペイロードサイズが10MB以上の場合にHTTPリクエストが失敗する問題を修正しました。

#### Smart Data Hub

- [#15839](https://github.com/emqx/emqx/pull/15839) `map<_, _>`フィールドを含むProtobufスキーマのエンコード問題を修正しました。
  以前は`map<string, string>`フィールドを含むスキーマで有効なペイロードのエンコードに失敗し、理解しづらいランタイムエラーが発生していました。

  スキーマ例：

  ```protobuf
  syntax = "proto3";

  message test {
  map<string, string> args = 1;
  }
  ```

  ルール例：

  ```sql
  SELECT
  schema_encode('xxx', json_decode(payload), 'test') as protobuf_test
  FROM
  "t/#"
  ```

  エンコードに失敗したペイロード例：

  ```json
  {
  "args": {
  "env": "stag"
  }
  }
  ```

  以前のエラー例：

  ```
  2025-06-17T06:59:22.725785+00:00 [warning] tag: RULE_SQL_EXEC, clientid: c_emqx, msg: SELECT_clause_exception, reason: {error,{gpb_type_error,{bad_unicode_string,[{value,env},{path,"test.args.key"}]}},[{'$schema_parser_xxx',mk_type_error,3,[{file,"$schema_parser_xxx.erl"},{line,437}]},{'$schema_parser_xxx','-v_map<string,string>/3-lc$^0/1-0-',3,[{file,"$schema_parser_xxx.erl"},{line,429}]},{'$schema_parser_xxx','v_map<string,string>',3,[{file,"$schema_parser_xxx.erl"},{line,429}]},{'$schema_parser_xxx',v_msg_test,3,[{file,"$schema_parser_xxx.erl"},{line,404}]},{'$schema_parser_xxx',encode_msg,3,[{file,"$schema_parser_xxx.erl"},{line,73}]},{emqx_schema_registry_serde,with_serde,2,[{file,"emqx_schema_registry_serde.erl"},{line,212}]}...
  ```

#### オブザーバビリティ

- [#15931](https://github.com/emqx/emqx/pull/15931) ノード起動時に発生することがある無害なエラーログの誤検出を修正しました：
    ```
    [error] Generic event handler emqx_alarm_handler crashed ...
    Reason: {aborted,{no_exists,[emqx_activated_alarm,runq_overload]}}
    ```

- [#15973](https://github.com/emqx/emqx/pull/15973) アラーム有効化のタイムアウトが特定条件下で接続プロセスをクラッシュさせるバグを修正しました。

#### MQTT over QUIC

- [#15614](https://github.com/emqx/emqx/pull/15614) QUICリスナーでTLSキーのログ出力（`SSLKEYLOGFILE`）が有効な場合、ハンドシェイク失敗時でもTLSキーをダンプするようにしました。

#### クラスターリング

- [#16021](https://github.com/emqx/emqx/pull/16021) 既存ノードが新しいクラスターに参加し、DSレプリカセットのメンバーになる際にDS Raftバックエンドが正常に動作しないことがある問題を修正しました。

#### クラスターリンク

- [#15894](https://github.com/emqx/emqx/pull/15894) `GET /cluster/links`で全クラスターリンクを一覧表示する際、無効化されたリンクが`inconsistent`ステータスで返されていた問題を修正し、`disconnected`として返すようにしました。

#### パフォーマンス

- [#15696](https://github.com/emqx/emqx/pull/15696) WebSocket（WS）およびWebSocket Secure（WSS）リスナーに接続レート制限を追加しました。
  `max_conn_rate`および`max_conn_burst`設定オプションが適用され、定義されたレートを超える接続は受け入れ時に即座に切断されます。これは既存のTCPリスナーの挙動と一貫しています。

  また、`max_connections`の挙動も更新されました。接続数制限を超えた場合、WS/WSSリスナーはHTTPハンドシェイク前に接続を即座に閉じるため、HTTP 429レスポンスではなくソケットの突然切断となります。

- [#15854](https://github.com/emqx/emqx/pull/15854) デフォルトの`active_n`値を`100`から`10`に引き下げ、特に小さいペイロードで高メッセージレート時のMQTTクライアントの応答性を改善しました。

  低い`active_n`はTCPレイヤーでより強いバックプレッシャーを発生させ、デフォルトの`Receive-Maximum` 32よりも厳しくなります。これにより以下のようなシナリオで効果があります：

  - クライアントプロセスが外部認可チェックでブロックされている場合
  - データ統合処理がメッセージ処理を遅延させている場合
  - システムが高負荷またはリソース制限に近い場合

- [#15981](https://github.com/emqx/emqx/pull/15981) 大量の監査ログのクリーンアップ時にMnesiaトランザクションのブロックによる過剰なメモリ増加を防止しました。これにより監査ログのメンテナンス負荷が高い場合でもシステムの安定性とメモリ効率が向上します。
