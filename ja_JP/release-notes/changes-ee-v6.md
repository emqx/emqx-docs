# EMQX Enterprise Version 6

## 6.3.4

*リリース日: 2026-12-25*

### 概要

EMQX Enterprise 6.3.4 は、負荷下での保持メッセージ配信、耐久セッションの復旧、再接続ストーム時のリスナー動作を改善しました。運用者は関与するピアIPアドレスを特定し、繰り返される接続試行を遅延させることが可能です。アップグレード前に、ファイルバックドシークレット、リスナーのマウントポイント、クライアント認証設定を確認してください。

### アップグレードノート

既存のデプロイメントの動作を変更する可能性のある変更点は以下の通りです。

- **ファイルバックド認証情報。** ネームスペース設定を編集またはインポートする前に、シークレットフィールド内の `file://` 参照をシークレット値に置き換えてください。その他の箇所では、シークレットファイルはUTF-8テキストで、通常のファイルであり、`node.secret_file_max_size`（デフォルト1MB）を超えてはなりません。EMQXはタブ、改行、復帰以外の制御文字を拒否します。シンボリックリンクのターゲットにも同様のチェックが適用されます（[#20287](https://github.com/emqx/emqx/pull/20287), [#20329](https://github.com/emqx/emqx/pull/20329)）。

- **クライアントIDとマウントポイント。** SCRAMまたはKerberosを使用するクライアントは、再認証時も含めて有効なMQTTセッションユーザー名として認証する必要があります。`peer_cert_as_username` がセッションユーザー名を供給する場合は、証明書由来のIDを使用してください。テンプレート化されたリスナーおよびゲートウェイのマウントポイントも確認してください。`+` または `#` を含むレンダリング済みマウントポイント（ユーザー名やクライアントID由来のワイルドカードを含む場合も含む）は接続拒否の原因となります（[#20395](https://github.com/emqx/emqx/pull/20395), [#20322](https://github.com/emqx/emqx/pull/20322)）。

- **管理された証明書。** TLS設定内のバンドル名を確認してください。名前は英数字で始まり、英数字、アンダースコア、ハイフンのみを含む必要があります。アップグレードは既存のプライベートファイルの権限を保持します。権限を `0600` に設定する必要がある場合は、各ノードで `emqx eval 'emqx_managed_certs:ensure_private_file_modes().'` を実行してください（[#20406](https://github.com/emqx/emqx/pull/20406), [#20307](https://github.com/emqx/emqx/pull/20307)）。

- **ルールと設定。** `rule_engine.ssrf` はダッシュボードおよびREST APIで読み取り専用です。ポリシーを変更するには設定ファイルを編集し、各ノードで `emqx ctl conf reload` を実行するか、クラスター全体の更新には `emqx ctl conf load --merge <path>` を使用してください。ダッシュボードおよびREST APIのバックアップインポートは現在のポリシーを保持します。バックアップインポートの一部としてポリシーを復元するには `emqx ctl data import <File>` を使用してください。ネストされたRepublishアクションをトリガーするルールを見直してください。EMQXは初期アクションを含めて5階層を超えるRepublishアクションを制限し、深さを超えるか同じルールがチェーン内でRepublish中の場合はネストアクションをスキップします。完了したアクションは制限にカウントされず、SinkのフォールバックRepublishアクションは除外されます（[#20388](https://github.com/emqx/emqx/pull/20388), [#20345](https://github.com/emqx/emqx/pull/20345)）。

- **管理APIクライアント。** アップグレード後、クライアントリストのページネーション読み取り（`GET /api/v5/clients_v2`）およびトレースログ（`GET /api/v5/trace/{name}/log`）は保存されたカーソルや位置なしで再起動してください。アップグレード前の値を再利用するとHTTP 400が返ります。保存された位置が整数でない場合は、インフライトメッセージ一覧（`GET /api/v5/clients/{clientid}/inflight_messages`）を再起動してください（[#20225](https://github.com/emqx/emqx/pull/20225), [#20226](https://github.com/emqx/emqx/pull/20226)）。

- **クライアント統計と監視。** `mqtt.idle_timeout` をカスタマイズしてクライアント統計の更新頻度を制御している場合は、`mqtt.stats_emit_interval` を希望の間隔に設定してください。デフォルトは15秒です。この間隔はバイトカウンター、送信キューサイズ、セッションゲージの更新、輻輳チェック、セッションバッファのハイウォーターマークチェック、既存接続のリミッター更新を制御します。`mqtt.idle_timeout` は新規接続のCONNECT待機時間を制御します。パケットおよびメッセージカウンターはパケット単位で更新されます。カスタムダッシュボードから `erlang_vm_ets_limit` を削除してください（[#19792](https://github.com/emqx/emqx/pull/19792), [#20051](https://github.com/emqx/emqx/pull/20051)）。

- **プラグイン。** `plugins.install_dir` の変更にはノード再起動が必要になりました。MQTT Agentではビルダーツールを使用する場合は明示的に有効化してください。ツールIDに特殊文字を含むトピックACLや、`$cap/mqtt_response/` 下の `message__request` 返信を確認してください。ツール、接続、パイプラインはそれぞれのリスト内で固有のIDを持ち、各LLMステップ内で固有のツール名を使用してください（[#20191](https://github.com/emqx/emqx/pull/20191), [#20151](https://github.com/emqx/emqx/pull/20151), [#20399](https://github.com/emqx/emqx/pull/20399)）。

- **データベース操作。** GreptimeDBは数値タグ値を意図した文字列型としてテキストで書き込みます。最初の書き込みで互換性のない型のタグ列が作成された場合、新しいメジャメントに書き込みます。既存行は型を保持します。Datalayersコネクターは空でないデータベース名を要求します（[#19490](https://github.com/emqx/emqx/pull/19490), [#19707](https://github.com/emqx/emqx/pull/19707), [#20058](https://github.com/emqx/emqx/pull/20058)）。

- **スケジュールメッセージの有効期限。** MQTT 5.0のMessage Expiry Intervalを持つ遅延メッセージでは、間隔はEMQXがメッセージを再パブリッシュした時点から開始します。元の有効期限が遅延中に経過していてもメッセージは配信される可能性があります。ローリングアップグレード中、旧バージョンのノードは再パブリッシュ時に元のタイムスタンプを使用します（[#19899](https://github.com/emqx/emqx/pull/19899)）。

### 改善点

#### 接続、ストレージ、スループット

- [#20265](https://github.com/emqx/emqx/pull/20265) [#20286](https://github.com/emqx/emqx/pull/20286) [#20398](https://github.com/emqx/emqx/pull/20398) EMQXは再接続ループを遅延させることで緩和し、ピアIPごとの接続数をカウントして再接続ストームの診断を支援します。

  **接続閉鎖の遅延。** TCPまたはTLSリスナーで `tarpit.delay` を設定すると、レート制限された接続の閉鎖を遅延させます。禁止クライアントからの接続を閉じる遅延は、TCP、TLS、WebSocketリスナーで `banned.tarpit.delay` を設定します。両方ともデフォルトは無効です。

  **接続の監視。** `emqx ctl listeners monitor <Identifier> <Duration> --out <Path>` を実行すると、ローカルのTCPまたはTLSリスナーを監視し、ピアIPごとの接続数をカウントします。コマンドは即座に戻り、サンプリング期間終了時にJSONでカウントを出力します。途中で停止して部分結果を保存するには `emqx ctl listeners monitor <Identifier> --abort` を実行してください。

  監視の開始・停止はリスナーのアクセプターを再起動し、レートリミットターピットに保持された接続をリセットします。

- [#19947](https://github.com/emqx/emqx/pull/19947) [#20498](https://github.com/emqx/emqx/pull/20498) TLSリスナーは同時ハンドシェイク時に接続設定作業を分散します。EMQXがOpenSSL 3.5以降を使用する場合、TLS 1.3リスナーとアウトバウンドクライアントはデフォルトでSLH-DSA証明書を受け入れます。

- [#20005](https://github.com/emqx/emqx/pull/20005) [#20584](https://github.com/emqx/emqx/pull/20584) [#19787](https://github.com/emqx/emqx/pull/19787) `mqtt.min_heap_size` を使用して新規TCPおよびTLS MQTT接続プロセスの最小ヒープサイズをグローバルまたはゾーン単位で設定します。デフォルトは233ワードです。設定ファイルやAPI説明のキャッシュキーを小さくして、ノード起動時に約1.5MBのメモリ節約を実現します。

- [#20601](https://github.com/emqx/emqx/pull/20601) [#20618](https://github.com/emqx/emqx/pull/20618) デフォルトで、TCP、TLS、QUICリスナーのMQTT接続プロセスは、内部メッセージを4件以上処理し、待機メッセージがない場合にマイナーGCを実行します。これによりアクティブ接続のメモリ使用量が減少します。`mqtt.minor_gc_every` で閾値を調整可能で、`infinity` に設定すると無効化します。TCPの `socket` バックエンドでは `mqtt.minor_gc_after` のデフォルトが10msから `infinity` に変わり、アイドル時のGCが無効化されます。明示的設定は引き続き有効です。

- [#19818](https://github.com/emqx/emqx/pull/19818) [#19909](https://github.com/emqx/emqx/pull/19909) [#20501](https://github.com/emqx/emqx/pull/20501) EMQXは負荷の高いサブスクライブ時に保持メッセージをより効率的に配信し、パブリッシュ時の保持メッセージ数制限チェックのオーバーヘッドを削減しました。

  **サブスクライブ時の配信。** ワイルドカードを含まないトピックへのサブスクライブは、ワイルドカードディスパッチャーや配信レート制限を経由せずに保持メッセージを受け取ります。ワイルドカードの検索は接続プロセス外で実行され、保持メッセージが見つからない検索は配信クォータを消費しません。`retainer.max_dispatcher_queue_length` は各ディスパッチャーキューを制限します。キューが満杯になると、新規サブスクライブは保持メッセージを受け取れず、EMQXは警告ログを出します。

  **数制限付きパブリッシュ。** 保持メッセージ数制限が設定されている場合、EMQXは約1秒ごとに更新されるカウントでチェックします。更新間隔中に新規トピックへの保持パブリッシュがあると、一時的に制限を超えることがあります。

- [#19997](https://github.com/emqx/emqx/pull/19997) [#20171](https://github.com/emqx/emqx/pull/20171) [#20102](https://github.com/emqx/emqx/pull/20102) 耐久セッションはトランザクション追跡に使用するメモリを削減し、QoS 2パブリッシュの不要なストレージ書き込みをスキップします。Raftストレージバックエンドは書き込み遅延のスパイクを減らすため同時セグメント書き込みを制限します。

- [#20106](https://github.com/emqx/emqx/pull/20106) [#20118](https://github.com/emqx/emqx/pull/20118) [#20320](https://github.com/emqx/emqx/pull/20320) レプリカントノードはコアノードで切断クライアントのクリーンアップをバッチ処理し、切断バースト後にクライアントがより早く再接続できるようにしました。メトリックゲージの更新やヒストグラム収集も軽量化されています。

#### ルール、統合、デプロイメント

- [#20010](https://github.com/emqx/emqx/pull/20010) 新しいベータプラグイン `emqx_rule_udf` により、ルールSQLが外部関数サーバー上のユーザー定義関数を呼び出せるようになりました。EMQXはプログラムを保存し、リファレンスサーバーはWebAssembly上でPythonを実行します。

- [#19743](https://github.com/emqx/emqx/pull/19743) [#20252](https://github.com/emqx/emqx/pull/20252) Kafkaプロデューサーコネクターはオプションの `kafka_client_id` を受け入れます。Amazon Kinesisアクションは `stream_name` にストリームARNを受け入れます。クロスアカウント書き込みはストリームのリソースポリシーとコネクターのIAMポリシー両方で認可が必要です。コネクターのヘルスチェックは `ListStreams` を要求します。ARN設定時は `DescribeStreamSummary` をヘルスチェックに使用します。

- [#19948](https://github.com/emqx/emqx/pull/19948) `emqx_maptabs` プラグインはマッピングテーブルを管理するREST APIを提供します。アップロードや削除は全ノードの完了を待ちます。ノードが確認できない場合はAPIが503を返しノード名を示します。再度リクエストを送ると操作が完了します。

- [#19931](https://github.com/emqx/emqx/pull/19931) [#19801](https://github.com/emqx/emqx/pull/19801) プラグイン作者は発行済みメッセージを永続化済みとしてマークする `emqx_message:mark_persisted/1` を使用でき、外部サブスクリプションハンドラーでタグ付きプロセスモニターを利用できます。

- [#20580](https://github.com/emqx/emqx/pull/20580) EMQXはDashboard 2.3.4を同梱します。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04パッケージを追加しました。Debianパッケージは `procps`、`adduser`、`awk` への依存を宣言します。

### バグ修正

#### MQTT配信、セッション、クラスタリング

- [#20427](https://github.com/emqx/emqx/pull/20427) [#20004](https://github.com/emqx/emqx/pull/20004) 耐久サブスクライバーは接続中にストレージ世代が追加されてもメッセージ受信を継続します。起動中に作成または再開されたメッセージキューサブスクリプションはキューサブシステムを待ち、再SUBSCRIBEなしでメッセージを受信します。

- [#20122](https://github.com/emqx/emqx/pull/20122) [#20229](https://github.com/emqx/emqx/pull/20229) [#20143](https://github.com/emqx/emqx/pull/20143) EMQXは永続MQTTセッションの再開中に共有MQTTセッションを奪おうとするWebSocket再接続を拒否します。キューイング済みメッセージは保持され、セッション再開後にクライアントは再試行可能です。`Clean Session = 0` のMQTT 3.1/3.1.1クライアントが `mqtt.max_packet_size` を超えるパケットを送ると接続を閉じ、サブスクリプションと保留メッセージを含むセッションを保持します。ノード再起動直後に接続するクライアントは登録を保持し、後続の同ID接続が引き継げます。

- [#19812](https://github.com/emqx/emqx/pull/19812) [#20488](https://github.com/emqx/emqx/pull/20488) [#20283](https://github.com/emqx/emqx/pull/20283) クライアントの最大パケットサイズを超える配信の破棄は後続のQoS 1/2配信をブロックしません。EMQXは繰り返しのPUBRECに成功理由コード `0x00` を含むPUBRELで応答します。正常なDISCONNECT後に不正なデータが続く場合、EMQXはWillをパブリッシュせず正常に接続を閉じます。

- [#20210](https://github.com/emqx/emqx/pull/20210) [#20170](https://github.com/emqx/emqx/pull/20170) [#20444](https://github.com/emqx/emqx/pull/20444) [#20441](https://github.com/emqx/emqx/pull/20441) [#20103](https://github.com/emqx/emqx/pull/20103) EMQXはCONNECTおよびPUBLISHパケットのMQTTパケットサイズ、Remaining Lengthのエンコーディング、MQTT 5.0プロパティ範囲（CONNECTのWill Properties含む）を検証します。Payload Format Indicatorは変更せず転送します。`client.connect`フック実行前にCONNECTを検証し、CONNACKまたはAUTHがクライアントの最大パケットサイズを超える場合は接続を閉じます。CONNECT超過パケットは一貫して有効制限として報告されます。CONNECT後の超過パケットはTCP/TLSで `frame_too_large` としてカウントされます。

- [#20568](https://github.com/emqx/emqx/pull/20568) 接続統計はMQTT CONNECT成功後の設定間隔経過後に更新開始します。これにより多段TCP認証中の早期更新が修正され、アイドルWebSocketクライアントは追加フレーム送信なしに統計を報告可能です。認証変更時もWebSocketクライアントは接続維持します。

- [#20545](https://github.com/emqx/emqx/pull/20545) ネットワーク分断回復後、EMQXは多くのクライアントが切断されても残存接続クライアントの再登録を完了します。

- [#20056](https://github.com/emqx/emqx/pull/20056) [#20147](https://github.com/emqx/emqx/pull/20147) [#19899](https://github.com/emqx/emqx/pull/19899) デフォルトのv3ルーティングスキーマで、コアノードはクラスターを離脱したノードや15分間ダウンしているレプリカントに登録された共有サブスクリプションメンバーを削除します。ネットワーク分断回復後、コアノードはローカル共有サブスクリプションメンバーシップを復元します。遅延サブスクリプション統計はスケジュール済みメッセージの遅延時間を除外します。

- [#19826](https://github.com/emqx/emqx/pull/19826) [#20503](https://github.com/emqx/emqx/pull/20503) 保持配信およびパブリッシュレートのランタイム変更は即時反映されます。`delivery_rate` 更新はレガシー名 `deliver_rate` 使用時も有効です。

- [#20085](https://github.com/emqx/emqx/pull/20085) [#20040](https://github.com/emqx/emqx/pull/20040) [#20126](https://github.com/emqx/emqx/pull/20126) [#20080](https://github.com/emqx/emqx/pull/20080) 大きなSparkplug Bバーストメッセージはメトリックエイリアスの接続メモリを削減します。読み込み中に閉じるTCPクライアントおよび送信中に閉じるTLSクライアントは正常にシャットダウンします。ノードがErlangプロセス上限の90%に達するとリスナーは新規クライアントを拒否し、既存接続とクラスター操作のための容量を確保します。

- [#20583](https://github.com/emqx/emqx/pull/20583) レプリカントが遅いネットワークで再接続中に、クラスターAPIバージョンが利用可能になる前にライセンスリソースチェックが実行されるとシャットダウンする問題を修正。EMQXはチェックをスキップし、バージョンが再度利用可能になるまで最後のキャッシュ済みセッション数とTPSを保持します。

- [#20438](https://github.com/emqx/emqx/pull/20438) [#20403](https://github.com/emqx/emqx/pull/20403) クラスターRPCは `gen_rpc` 4.0.5を使用します。TLSハンドシェイクは独立して実行され、厳格な認証チェックは既存のワイヤフォーマットを維持します。`rpc.compress_threshold` の負値は拒否されます。

- [#20250](https://github.com/emqx/emqx/pull/20250) [#20339](https://github.com/emqx/emqx/pull/20339) [#19931](https://github.com/emqx/emqx/pull/19931) クラスターリンクはレプリケーション操作タイプとメッセージサイズを検証します。サポートされるメッセージおよびパブリッシャーヘッダーのみを転送し、ソースクラスターのプラグインが設定したカスタムヘッダーは破棄します。

- [#20495](https://github.com/emqx/emqx/pull/20495) [#20223](https://github.com/emqx/emqx/pull/20223) [#20126](https://github.com/emqx/emqx/pull/20126) [#20232](https://github.com/emqx/emqx/pull/20232) [#19967](https://github.com/emqx/emqx/pull/19967) etcd v3発見を使用するクラスターは、etcd展開共有時に `cluster.etcd.prefix` を尊重します。サービス停止時にグローバルGCはスイープワーカーを停止します。Erlang/OTP 28.4.1-13は外部ターム検証を更新し、JWKSリフレッシュなどの繰り返しHTTP要求時のメモリ増加を修正し、QUICはquicer 0.4.13およびmsquic 2.5.12を使用します。

#### ゲートウェイと認証

- [#20317](https://github.com/emqx/emqx/pull/20317) [#20366](https://github.com/emqx/emqx/pull/20366) [#20259](https://github.com/emqx/emqx/pull/20259) [#20410](https://github.com/emqx/emqx/pull/20410) [#20475](https://github.com/emqx/emqx/pull/20475) CoAPクライアントはDTLS再開時にサブスクリプションを保持し、クライアントリストに表示され続けます。REST API経由で作成されたサブスクリプションはCoAPマウントポイントを尊重し、削除可能です。ゲートウェイは接続移動時にピアIDを検証し、UDP再送を新規リクエストと区別します。接続モードでは、新しい接続要求が既に接続済みクライアントを指定した場合、資格情報を検証し、無効なら `Login Failed` で応答します。

- [#20259](https://github.com/emqx/emqx/pull/20259) [#20030](https://github.com/emqx/emqx/pull/20030) MQTT-SNは新しいアドレスから再開するスリーピングクライアントのACLを保持し、QoS −1パブリッシュにゲートウェイ認証とパブリッシュ認可を適用します。

- [#19855](https://github.com/emqx/emqx/pull/19855) [#19758](https://github.com/emqx/emqx/pull/19758) [#19856](https://github.com/emqx/emqx/pull/19856) [#20461](https://github.com/emqx/emqx/pull/20461) NATS、GB/T 32960、JT/T 808は読み取り分割フレームを受け入れます。STOMPはハートビート直後のフレームを処理します。ゲートウェイWebSocketリスナーはオプションのサブプロトコルを正しく交渉し、ライセンス制限時にプロトコル適合応答を返します。LwM2Mクライアント操作は登録テーブルが利用不可の場合404を返します。

- [#20180](https://github.com/emqx/emqx/pull/20180) [#20181](https://github.com/emqx/emqx/pull/20181) [#20190](https://github.com/emqx/emqx/pull/20190) [#20499](https://github.com/emqx/emqx/pull/20499) [#20246](https://github.com/emqx/emqx/pull/20246) [#20394](https://github.com/emqx/emqx/pull/20394) DashboardのSCRAMログインはアカウントロックアウトを考慮し、誤ったMFAコードも設定された制限にカウントします。LDAPパスワード認証とDashboard LDAP SSOは空パスワードを一貫して拒否します。不正なSAMLアサーションはHTTP 403を返します。HTTP認証・認可バックエンドはリクエスト送信前にレンダリング済みURLパスを検証します。

- [#20380](https://github.com/emqx/emqx/pull/20380) [#20406](https://github.com/emqx/emqx/pull/20406) [#20307](https://github.com/emqx/emqx/pull/20307) [#20379](https://github.com/emqx/emqx/pull/20379) [#20472](https://github.com/emqx/emqx/pull/20472) [#20341](https://github.com/emqx/emqx/pull/20341) ACMEは証明書発行元との通信および発行証明書検証時に `node.trusted_certs` を使用します。MQTTコネクターとクラスターリンクは設定された管理証明書バンドルを使用し、TLS 1.2のみ有効な場合も動作します。バンドルアップロードはPEM内容を検証し、秘密鍵（アカウントキー含む）とパスワードファイルの所有者専用権限を設定します。TLSクライアントは `server_name_indication = disable` でSNIを正しく無効化します。HTTP統合およびクラスター検出で使用するホスト名と証明書検証ライブラリを更新しました。

#### ルールとデータ統合

- [#19925](https://github.com/emqx/emqx/pull/19925) 遅延Republishアクションはキューに受け入れられたメッセージを成功とカウントし、ブロックされたパブリッシュや満杯キューは失敗とカウントします。受け入れたメッセージは受信カウンターを増やし、TPSアラームに影響を与えます。

- [#20083](https://github.com/emqx/emqx/pull/20083) [#19934](https://github.com/emqx/emqx/pull/19934) [#20003](https://github.com/emqx/emqx/pull/20003) [#19894](https://github.com/emqx/emqx/pull/19894) データ統合ワーカーはリトライ時に部分的なバッチ結果を処理し、遅延応答のログを抑制します。シャットダウン時、`emqx_bridge` アプリはアクションとソースチャネルの削除を待ち、`emqx_connector` アプリはコネクターを停止・削除します。冗長なチャネルリトライはヘルスチェック成功後にキャンセルされます。

- [#19870](https://github.com/emqx/emqx/pull/19870) [#20037](https://github.com/emqx/emqx/pull/20037) [#20096](https://github.com/emqx/emqx/pull/20096) PostgreSQLアクションは準備済みステートメント無効時に接続障害で書き込みをリトライします。Redisアクションは一時的な接続およびクラスタエラーをリトライします。KafkaおよびPulsarプロデューサーアクションは非同期クエリモードでの失敗時に設定されたフォールバックアクションを呼び出せない問題を修正しました。

- [#19490](https://github.com/emqx/emqx/pull/19490) [#19707](https://github.com/emqx/emqx/pull/19707) [#20048](https://github.com/emqx/emqx/pull/20048) GreptimeDBは引用符付き文字列、タグ値、整数サフィックスを一貫して処理します。書き込み失敗はリトライされ、データベース障害で重複書き込みが発生する可能性があります。

- [#20509](https://github.com/emqx/emqx/pull/20509) TDengineコネクターはワーカー終了時にHTTP接続プールを閉じます。繰り返されるワーカー再起動や置換でプロセスとメモリがリークしていました。

- [#18878](https://github.com/emqx/emqx/pull/18878) [#19976](https://github.com/emqx/emqx/pull/19976) [#19823](https://github.com/emqx/emqx/pull/19823) Datalayers Arrow Flightコネクターはクライアント終了後に保留リクエストを回収します。クライアントクラッシュ後にアクション削除ができない問題も修正しました。InfluxDB、GreptimeDB、Datalayersアクションの設定エラーは必須フィールド不足を特定します。

- [#20449](https://github.com/emqx/emqx/pull/20449) [#20561](https://github.com/emqx/emqx/pull/20561) [#20462](https://github.com/emqx/emqx/pull/20462) [#20060](https://github.com/emqx/emqx/pull/20060) GCP Pub/Subプロデューサーアクションはスロットリングや一時的サーバエラー後にリクエストをリトライします。Pub/Subソースのテストは1日間非アクティブ後に期限切れとなるサブスクリプションを残します。HTTPアクションとPub/Subプロデューサーは一時的な `einval` エラーをリトライします。

- [#20512](https://github.com/emqx/emqx/pull/20512) [#19995](https://github.com/emqx/emqx/pull/19995) GCP Pub/SubソースはHTTP 429、500、502、503、504後のプルリトライを遅延させCPU使用率を下げます。HTTP 403後はサブスクリプションを再確認し、権限剥奪を早期報告します。RabbitMQソースはサーバがコンシューマーをキャンセルすると再サブスクライブします。

- [#19708](https://github.com/emqx/emqx/pull/19708) [#20448](https://github.com/emqx/emqx/pull/20448) [#20511](https://github.com/emqx/emqx/pull/20511) [#20378](https://github.com/emqx/emqx/pull/20378) [#20426](https://github.com/emqx/emqx/commit/b7745b60a54947cbfb4820342878625f3d79fa12) 静的クライアントIDが割り当てられていないノードのMQTTアクションは恒久的エラーを報告します。MQTTコネクターは各静的クライアントIDの有効パスワードをチェックします。デフォルトパスワードファイルが欠落していても、すべてのクライアントが上書きしていれば起動は妨げられません。Dashboard OIDC SSOはシークレットファイル欠落を報告し、ファイルバックドOIDCシークレットを設定更新間で保持します。無効な非ASCIIホストを持つS3コネクターはクラッシュせずエラーを報告します。

#### プラグイン、管理、診断

- [#20520](https://github.com/emqx/emqx/pull/20520) メッセージ変換とスキーマ検証のトピックフィルターリストが空の場合、設定インポートは拒否されます。エクスポート設定は空の静的クラスターシードリストを配列 (`[]`) として保持します。

- [#20513](https://github.com/emqx/emqx/pull/20513) [#20551](https://github.com/emqx/emqx/pull/20551) ExHookサーバーが再接続すると、EMQXはサーバーが要求しなくなったフックを解放します。フックを共有する他のサーバーは最後のサーバーが解放するまでコールバックを受け取り続けます。

- [#20144](https://github.com/emqx/emqx/pull/20144) [#20151](https://github.com/emqx/emqx/pull/20151) [#20153](https://github.com/emqx/emqx/pull/20153) [#20157](https://github.com/emqx/emqx/pull/20157) [#20399](https://github.com/emqx/emqx/pull/20399) MQTT Agentはダッシュボード外で編集されたフィールドを保持し、資格情報をマスクし、引用符や特殊文字を含む識別子をダッシュボードアクションで処理します。ツールリクエストトピックは各識別子を独立してエンコードし、返信トピックはツール単位のスコープをサポートします。MQTT Agentプラグインはデモページをバンドルしなくなりましたが、両デモはスタンドアロン例として利用可能です。

- [#19968](https://github.com/emqx/emqx/pull/19968) [#20481](https://github.com/emqx/emqx/pull/20481) Broadcastプラグインは保留中のQoS 1配信を回復し、再接続やインデックス所有者変更時に部分的アックを正しく追跡します。A2AレジストリCLIはレジストリ無効時に失敗ステータスを返します。

- [#19700](https://github.com/emqx/emqx/pull/19700) [#20212](https://github.com/emqx/emqx/pull/20212) [#20296](https://github.com/emqx/emqx/pull/20296) 部分的プラグインアップロードはパッケージを受け入れたクラスター内ノードを報告し、オペレーターがクラスタ全体で削除可能にします。プラグイン設定APIは読み取り時に資格情報をマスクし、クライアントがマスク済み値を更新で送信すると保存済み資格情報を保持します。設定ダウンロードは保存済み資格情報を含みます。他のAPI応答とログは空のシークレットをマスク解除しません。

- [#20160](https://github.com/emqx/emqx/pull/20160) [#20303](https://github.com/emqx/emqx/pull/20303) [#20423](https://github.com/emqx/emqx/pull/20423) [#20424](https://github.com/emqx/emqx/pull/20424) [#20146](https://github.com/emqx/emqx/pull/20146) DashboardとREST APIは認証失敗時およびCORS有効時にHTTP/2応答を正しく返します。MalformedなAuthorizationヘッダーはHTTP 401を返します。内部エラー応答とログはリクエスト値をマスクします。既存パスの未対応メソッドは `Allow` ヘッダー付きHTTP 405を返します。

- [#19505](https://github.com/emqx/emqx/pull/19505) [#19877](https://github.com/emqx/emqx/pull/19877) [#19895](https://github.com/emqx/emqx/pull/19895) [#20489](https://github.com/emqx/emqx/pull/20489) [#20494](https://github.com/emqx/emqx/pull/20494) ネームスペース付きPrometheus呼び出しは自身のトピックメトリクスのみ参照します。ペイロード制限0のログトレースは全ペイロードを表示します。監査記録はエクスポートされたバックアップファイル名を含み、アップロードファイル内容を省略し、`password_hash` と `salt` をマスクします。

- [#20447](https://github.com/emqx/emqx/pull/20447) [#20326](https://github.com/emqx/emqx/pull/20326) [#19943](https://github.com/emqx/emqx/pull/19943) [#20093](https://github.com/emqx/emqx/pull/20093) [#20284](https://github.com/emqx/emqx/pull/20284) [#20285](https://github.com/emqx/emqx/pull/20285) ゲートウェイログは生フレームを省略し、ゲートウェイクライアント情報は認証後に資格情報を破棄します。接続クラッシュレポートと耐久トランザクションログは保留メッセージのログ情報を制限します。ルーチン拒否、MQTT WebSocketのテキストフレーム、エビクションエージェントのセッションクリーンアップは誤検知エラーレポートを生成しなくなりました。

- [#20036](https://github.com/emqx/emqx/pull/20036) [#20295](https://github.com/emqx/emqx/pull/20295) [#19897](https://github.com/emqx/emqx/pull/19897) `emqx start` は既に起動中のノードを検出します。`emqx ertspath` は `ERTS_DIR` を要求せずにランタイムディレクトリを表示し、`emqx ctl license info` は非ASCII名を正しく表示します。

## 6.3.3

*リリース日: 2026-11-11*

EMQX 6.3.3へのアップグレード前に破壊的変更を必ず確認してください。

### 概要

本リリースはパフォーマンスとリソース使用量に注力しています。42件の改善のうち26件は接続、メッセージ、セッションごとのCPUまたはメモリ使用量を削減します。その他の改善はアウトバウンドTLSクライアントのノードワイド信頼ストア、耐久ストレージとTLSハンドシェイクの過負荷保護、ピン留めプラグイン、新しいコネクターオプションを追加します。127件のバグ修正も含みます。

### アップグレードノート

既存のデプロイメントの動作を変更する可能性のある変更点は以下の通りです。

- `mq.auto_create` と `streams.auto_create` はデフォルトで無効になりました。これにより `$queue/...` または `$stream/...` トピックへのサブスクライブはキューやストリームを自動作成しなくなります（[#18788](https://github.com/emqx/emqx/pull/18788)）。
- `authentication_settings.ignore_backend_failures` と `authorization.ignore_backend_failures` はデフォルトで `per_security_profile` に変更され、`legacy` プロファイルではバックエンド失敗時にクライアントを拒否します（[#19088](https://github.com/emqx/emqx/pull/19088)）。
- MQTT v5 CONNECTおよびWillプロパティは最大100ペアのユーザープロパティを受け入れます。新設定 `mqtt.max_connect_user_properties` で制御します（[#18974](https://github.com/emqx/emqx/pull/18974)）。
- DashboardのOIDCおよびSAML SSOログインは開始したブラウザでのみ完了可能です。SAMLは `dashboard_addr` にHTTPSアドレスが必要です（`skip_login_cookie_check = true` が設定されている場合を除く）（[#18810](https://github.com/emqx/emqx/pull/18810)）。
- 起動時にEMQXは既存の名前空間付きDashboardビューアのスコープリストから `gateways`、`publish`、`audit`、`mfa_management` を削除します。既存のAPIキーは変更されません（[#19125](https://github.com/emqx/emqx/pull/19125)）。
- MQTTおよびゲートウェイWebSocketリスナーは完全メッセージに対して `websocket.max_frame_size` を強制します。MQTTリスナーのデフォルト `infinity` はゾーンの `mqtt.max_packet_size` の2倍に制限されます。ゲートウェイリスナーのデフォルトは2MiBです（[#18882](https://github.com/emqx/emqx/pull/18882), [#19518](https://github.com/emqx/emqx/pull/19518)）。
- HTTPおよびWebSocketパーサーはより厳格になり、HTTPクライアントはデフォルトで応答ヘッダーとフレームサイズ制限を適用します。レガシーまたは非準拠HTTP/WebSocketサービスと通信する統合はアップグレード後に検証してください。REST APIは100を超えるクエリパラメータを拒否します（[#19694](https://github.com/emqx/emqx/pull/19694)）。
- MQTTコネクターとクラスターリンクは設定した秒数のまま `retry_interval` を解釈します。QoS 1およびQoS 2の再送は設定間隔を使用します（[#19885](https://github.com/emqx/emqx/pull/19885)）。
- RabbitMQコネクターは `heartbeat` を1000倍しなくなり、既存値はそのままの意味になります（[#19910](https://github.com/emqx/emqx/pull/19910)）。
- `verify_peer` を設定し `cacertfile` が空のアウトバウンドTLSクライアントは `node.trusted_certs` を使用し、組み込みHTTPクライアントは独自のCAバンドルを持ちません（[#19756](https://github.com/emqx/emqx/pull/19756)）。
- Datalayers Arrow Flightドライバーはサーバ証明書を検証し `verify_none` を拒否します（[#19815](https://github.com/emqx/emqx/pull/19815)）。
- TLSリスナーは大量のハンドシェイク待機中は新規接続を拒否します（[#19940](https://github.com/emqx/emqx/pull/19940)）。
- QUICリスナーの `ssl_options.hibernate_after` 設定は非推奨で無効化され、QUIC接続は `mqtt.hibernate_after` に従います（[#19407](https://github.com/emqx/emqx/pull/19407)）。
- `socket` TCPバックエンドはパケット間で受信バッファを解放します。新設定 `tcp_options.buffer_retention_strategy` のデフォルトは `packet` です（[#19785](https://github.com/emqx/emqx/pull/19785)）。
- `recv_cnt` と `send_cnt` はTCPパケット数からMQTTパケット数に変更されました（[#19790](https://github.com/emqx/emqx/pull/19790)）。
- `GET /clients` は耐久セッションの `seqno_q1_*` と `seqno_q2_*` フィールドを返さなくなりました（[#19651](https://github.com/emqx/emqx/pull/19651)）。
- 監査ログはグローバル管理者とグローバルビューアのみが読めます（[#18883](https://github.com/emqx/emqx/pull/18883)）。
- `topic_match` は `#` で終わるフィルターが無効トピック（例：`#/a`）にマッチした場合に `true` を返します（[#19710](https://github.com/emqx/emqx/pull/19710)）。
- クライアント情報テーブルを直接読むプラグインは `conninfo` 下の `sock`、`clientid`、`username` を見なくなりました（[#19419](https://github.com/emqx/emqx/pull/19419), [#19761](https://github.com/emqx/emqx/pull/19761)）。
- インメモリセッションの `deliver_begin_at` はマイクロ秒単位の `deliver_begin_at_us` を使う必要があります（[#19774](https://github.com/emqx/emqx/pull/19774)）。

### 改善点

#### セキュリティ

- [#19756](https://github.com/emqx/emqx/pull/19756) `node.trusted_certs` 設定を追加。アウトバウンドTLSクライアントがCAを指定しない場合に信頼するCA証明書を選択します。デフォルト `system_default` はOSのCAバンドルを使用します。別のPEMファイルを使うには `file:///絶対パス` を設定します。

  `verify = verify_peer` かつ空の `cacertfile` のアウトバウンドTLSクライアントはこれらのCA証明書でサーバを検証します。以前は接続失敗していました。

  組み込みHTTPクライアントも `node.trusted_certs` を使用し、独自のCAバンドルを持ちません。

  `cacertfile = system_default` を設定すると `node.trusted_certs` のCA証明書を信頼します。リスナーはこの値を受け入れません。

  Dockerイメージはビルド時にcurl.seのMozilla CAバンドルをインストールします。

  詳細PR: [#19702](https://github.com/emqx/emqx/pull/19702), [#19799](https://github.com/emqx/emqx/pull/19799)。

  アウトバウンド接続の信頼アンカーをピン留めするには `cacertfile` を明示的に設定してください。

- [#19088](https://github.com/emqx/emqx/pull/19088) `authentication_settings.ignore_backend_failures` と `authorization.ignore_backend_failures` は `legacy` と `hardened` セキュリティプロファイル両方で適用されます。以前は `hardened` のみでした。

  各設定は以下の3値を受け入れます：

  - `per_security_profile`（新デフォルト）：セキュリティプロファイルに従います。`legacy` はバックエンド失敗を無視し、`hardened` はクライアントを拒否します。
  - `true`：バックエンド失敗を無視して次の認証器や認可ソースへ進みます。
  - `false`：バックエンド失敗時にクライアントを拒否します。

  アップグレード時の注意：`legacy` プロファイルで保存済みの `false` はバックエンド失敗時にクライアントを拒否します。以前の `legacy` 動作を維持するにはアップグレード後に `per_security_profile` に設定してください。

- [#19096](https://github.com/emqx/emqx/pull/19096) `mqtt.max_connect_packet_size` 設定を追加。CONNECTパケットサイズを `mqtt.max_packet_size` と別に制限します。超過したクライアントの接続を閉じ、リスナーのシャットダウンカウンター `connect_packet_too_large` を増やします。デフォルトは1MBで、`mqtt.max_packet_size` と同じです。`mqtt.max_packet_size` を1MB超に設定する場合は `mqtt.max_connect_packet_size` も引き上げてください。

#### パフォーマンスとリソース使用量

- [#19642](https://github.com/emqx/emqx/pull/19642) `gen_tcp` TCPバックエンドのリスナーに `tcp_options.low_watermark` を追加。

  Erlangソケットバッファが `high_watermark` を超えるとソケットはビジーになり、バッファが `low_watermark` 未満に減るまでビジー状態が続きます。変更前は `low_watermark` は常に4KBで、1MBの `high_watermark` でビジーになった接続はほぼ全データ送信までビジーでした。

  設定しない場合、`low_watermark` は `high_watermark` の4分の1（ただし4KB未満にはならない）です。`socket` TCPバックエンドはこのオプションを無視します。`high_watermark` より大きい値は `high_watermark` に制限されます。

- [#19240](https://github.com/emqx/emqx/pull/19240) MQTT PUBLISH受信時の一時メモリ割当を削減しました。パケット検証は変更ありません。

- [#19256](https://github.com/emqx/emqx/pull/19256) TLS接続ごとのETSテーブルを廃止し、アイドルTLS 1.3接続は暗号状態を解放します。

- [#19277](https://github.com/emqx/emqx/pull/19277) MQTT接続ごとのメモリ使用を削減。ゾーン内の接続はパーサー、シリアライザー、ゾーン設定を共有します。1万のアイドルTCP接続で約170バイト節約。

- [#19278](https://github.com/emqx/emqx/pull/19278) MQTT接続と外部サブスクリプションのメモリ使用を削減。

- [#19419](https://github.com/emqx/emqx/pull/19419) クライアント情報テーブルの接続ごとのメモリ使用を削減。`conninfo.sock` のソケット情報を保存しなくなりました。TCP接続で16バイト、`socket` バックエンドで32バイト、TLS接続で約128バイト節約。

  REST API応答やフックコールバックは変更ありません。直接テーブルを読むプラグインは `conninfo` 下の `sock` を見なくなりました。接続プロセス内で `emqx_channel:info(conninfo, Channel)` を使って読み取ってください。

- [#19420](https://github.com/emqx/emqx/pull/19420) TLSハンドシェイクは `cacertfile` パス解決でファイルサーバーへの2回の呼び出しをしなくなりました。TLS接続急増時のファイルサーバープロセスのバックログを解消します。

- [#19514](https://github.com/emqx/emqx/pull/19514) PUBLISHパケット処理のCPUコストを削減。

  - トピックスプリットと検証の処理を軽減。
  - Sparkplug Bエイリアスマッピングフックはトピックを先にチェックし、Sparkplug B名前空間外は処理しません。
  - A2Aレジストリ、スキーマ検証、メッセージ変換、レガシートピックメトリクスは初回使用時のみフックを追加し、それまではメッセージ処理コストを増やしません。
  - クライアントにレート制限がない場合、パブリッシュごとにリミッター設定をチェックしません。

  60,000クライアントが1秒ごとに1KBのQoS 0メッセージをパブリッシュするテストで、`gen_tcp` と `socket` バックエンド両方でブローカーCPU使用率が低下しました。

- [#19554](https://github.com/emqx/emqx/pull/19554) 大きなソケットバッファを小さなネットワーク読み込みに再利用する際のメモリ保持を削減。Erlang分散および `gen_rpc` のソケットバッファサイズを1088KiBに増加し、Erlangの再利用可能バッファ制限を超えました。

- [#19556](https://github.com/emqx/emqx/pull/19556) クラスター表への書き込みは、呼び出しプロセスのメッセージキューが100件以上の場合にのみヘルパープロセスで実行されます。以前は10件以上で実行されていました。新規サブスクライブの高頻度時のSUBSCRIBE遅延を削減します。

- [#19627](https://github.com/emqx/emqx/pull/19627) `gen_tcp` バックエンドのTCPリスナー上の接続は、送信パケットごとにソケットドライバーを待たなくなりました。これによりメッセージあたりのCPU使用率が低下します。QoS 0の1対1パブリッシュ/サブスクライブベンチで約12%低減。

- [#19651](https://github.com/emqx/emqx/pull/19651) 接続統計は接続プロセスが所有するアトミクス配列に保持し、`emqx_channel_info` テーブルに書き込まなくなりました。テーブルの各行は配列への参照を持ち、パケット・メッセージカウンターはインプレースでインクリメントされます。これにより `GET /clients` 等はリアルタイムにカウンターを報告し、`SUBACK` 後や統計タイマーごとの行書き換えが不要になります。耐久セッションの7つの `seqno_q1_*` と `seqno_q2_*` フィールドはレスポンスから削除されました。`n_streams` は残ります。

- [#19710](https://github.com/emqx/emqx/pull/19710) トピックマッチングは以下の箇所でトピックをレベルに分割しなくなりました：

  - 共有サブスクリプショントピックマッチング
  - ルールエンジンSQLおよびバリフォーム式の `topic_match` 関数
  - クラスターリンクのルート更新

  有効なトピックでは結果は従来通りです。`topic_match` は実行時データを受け取り、`#` レベルが最後でないトピックは無効です。このようなトピックは、以前はマッチしなかった末尾 `#` フィルターにマッチします。例：`topic_match('#/a', '#')` は現在 `true` を返します。

  デフォルトの `acl.conf` はダッシュボードユーザー名を正規表現ではなく等価比較で照合します。

- [#19718](https://github.com/emqx/emqx/pull/19718) アイドルMQTT接続はキープアライブチェックごとにハイバネーションから復帰しなくなりました。クライアントがキープアライブ期限を過ぎたときに一度だけ復帰します。クライアント検出時間は変わりません。多数のアイドルクライアントでブローカーのCPU使用率が低下します。

- [#19719](https://github.com/emqx/emqx/pull/19719) インメモリセッションのメモリ使用量とガベージコレクション時のセッションデータコピー量を削減。

- [#19732](https://github.com/emqx/emqx/pull/19732) メッセージパブリッシュはクラスターリンクが有効でないノードでクラスターリンク呼び出しを行いません。

- [#19733](https://github.com/emqx/emqx/pull/19733) 配信時、リスナーに配信レート制限がない場合はメッセージごとにリスナーのレートリミッター設定を読みません。

  ランタイムでリスナーに配信レート制限を追加すると、既存クライアントセッションには1統計間隔（デフォルト15秒）以内に適用されます。新規セッションは最初の配信メッセージから制限されます。

- [#19739](https://github.com/emqx/emqx/pull/19739) クラスター内のどのクライアントもトピックをサブスクライブしておらず、ルールエンジンが `$SYS` メッセージを無視する設定（`rule_engine.ignore_sys_message = true`）の場合、`$SYS/brokers/<node>/clients/<clientid>/connected` および `.../disconnected` メッセージは生成されません。これにより接続ごとのCPU使用率が約4%削減されます。

  トピックにサブスクライブするサブスクライバーはイベントを受け取ります。`rule_engine.ignore_sys_message = false` の場合は従来通りメッセージがパブリッシュされます。`subscribed` と `unsubscribed` クライアントイベントも同様にデフォルトで無効です。

- [#19740](https://github.com/emqx/emqx/pull/19740) シングルノード展開でクライアント接続ごとのCPUコストを約7%削減。クラスターが1ノードのみの場合、EMQXはCONNECTごとのセッションロックでローカルノードへの内部リモートコールを送信しなくなりました。

- [#19761](https://github.com/emqx/emqx/pull/19761) クライアント情報テーブルの接続ごとのメモリ使用をクライアントIDとユーザー名の長さ分削減。

  `conninfo` は `clientinfo` と同じ `clientid` と `username` を保存しなくなりました。CONNECTパケットの値が異なる場合（例：ブローカーがクライアントIDを割り当てた場合）は `conninfo` に残ります。

  REST API応答やフックコールバックは変更ありません。

- [#19774](https://github.com/emqx/emqx/pull/19774) インメモリセッションを通じたQoS 1/2メッセージ配信時のメモリ割当とCPUオーバーヘッドを削減。

  ローリングアップグレード中、インフライトメッセージREST APIページネーションには2つの制限があります：

  - 古いノードは6.3.3ノードから古いノードに切り替わる連続RESTリクエストでHTTP 400を返します。
  - 6.3.3ノードから古いノードへのセッションテイクオーバー後、同一マイクロ秒配信タイムスタンプのインフライトメッセージが複数ページにまたがる場合にスキップされることがあります。

  MQTTメッセージ配信には影響ありません。

- [#19785](https://github.com/emqx/emqx/pull/19785) `socket` バックエンドのTCP接続で保持されるメモリを削減。新設定 `tcp_options.buffer_retention_strategy` のデフォルトは `packet` で、次のMQTTパケットを待つ間に受信バッファを解放します。以前の動作を維持するには `always` に設定してください。

  既知パケット長の読み込みは16MiBに制限され、より大きなパケットは複数回に分けて読み込みます。

- [#19790](https://github.com/emqx/emqx/pull/19790) クライアント統計の `recv_cnt` と `send_cnt` はソケット受信・送信操作数からMQTTパケット数に変更されました。REST API、CLI、耐久セッション情報に適用されます。互換性のためフィールドは残ります。

- [#19800](https://github.com/emqx/emqx/pull/19800) MQTTメッセージ配信時のCPUオーバーヘッドとメモリ割当を削減。

- [#19810](https://github.com/emqx/emqx/pull/19810) 受信MQTTメッセージ処理時のCPUオーバーヘッドと一時メモリ割当を削減。

- [#19811](https://github.com/emqx/emqx/pull/19811) ファイル（ACL）認可ソースやその他ルールベース認可のチェック時のCPUコストを削減。トピックはルールのトピックフィルターごとに分割されず、固定レベルで始まるフィルターは異なるレベルのトピックに対して分割されません。

#### MQTTリスナー

- [#19407](https://github.com/emqx/emqx/pull/19407) QUIC接続はTCP/SSL接続と同様にリスナーゾーンの `mqtt.hibernate_after` をハイバネーションタイムアウトに使用します。接続の制御ストリームとデータストリームは両方ともこの値を使用します。

  QUICリスナーの `listeners.quic.<name>.ssl_options.hibernate_after` 設定は非推奨で無効です。変更前はこの設定が使われており、`mqtt.hibernate_after` の変更はQUIC接続に影響しませんでした。

  両設定のデフォルトは5秒です。どちらも変更されていない場合、QUIC接続のハイバネーション動作は変わりません。

#### クラスタリング

- [#19242](https://github.com/emqx/emqx/pull/19242) クラスターノード間のデータ圧縮設定 `rpc.compress_level` と `rpc.compress_threshold` を追加。MQTTメッセージ転送も圧縮対象です。

  `rpc.compress_level` はzlibレベル（1〜9）、デフォルト0（圧縮なし）。`rpc.compress_threshold` は圧縮対象最小パケットサイズでデフォルト1KB。

  圧縮は送信・受信ノード両方でCPUを使用し、ノード間トラフィックを削減します。帯域制限や課金対象のクラスターに有効です。レベル1は最小CPUコストで大半のサイズ削減を実現します。既に圧縮・暗号化済みペイロードはサイズが小さくならずCPUコストだけ増えます。

#### 耐久ストレージ、メッセージキュー、ストリーム

- [#19217](https://github.com/emqx/emqx/pull/19217) メッセージキューとメッセージストリームの通常メッセージ保持期間の上限49.71日を撤廃。

- [#19623](https://github.com/emqx/emqx/pull/19623) メッセージキューのリプレイ性能を改善。コンシューマーがイテレータを開始または再作成する際、保持期間を超えた古いレコードをスキップします。保存済みアックは保持されます。

- [#19624](https://github.com/emqx/emqx/pull/19624) 耐久ストレージ書き込みパスに過負荷保護を追加。楽観的トランザクションマネージャーがメッセージキュー制限に達すると、EMQXは回復可能な `overloaded` エラーでキューイング済みトランザクションを中止します。呼び出し元はリトライ可能です。操作数最大値を超えるトランザクションも拒否します。

#### データ統合

- [#18926](https://github.com/emqx/emqx/pull/18926) Kafka、Confluent、Azure Event HubsコネクターにIPv6対応を追加。

  - `bootstrap_hosts` で括弧付きIPv6アドレスを指定可能（例：`[::1]:9092`、`[fd00::5]:9092,host2:9093`）。
  - IPv6のみ解決するホスト名およびIPv6アドレスを広告するブローカーに接続可能。
  - 新設定 `socket_opts.ip_family` でIPアドレスファミリを選択。デフォルト `auto` はIPv4優先でIPv6を試行。`ipv6` はIPv6のみ、`ipv4` はIPv4のみ。

  KafkaクライアントライブラリのアップグレードでSASL再認証中の同期プロデュースタイムアウトを修正。

- [#19204](https://github.com/emqx/emqx/pull/19204) Amazon KinesisコネクターにAWS IAMロール認証を追加。

  アクセスキーIDとシークレットアクセスキーが省略されると、EMQXはECSタスクロールまたはEC2インスタンスメタデータから一時認証情報を取得し、有効期限前に更新します。

- [#19544](https://github.com/emqx/emqx/pull/19544) S3コネクターとファイル転送S3エクスポーターにオプションの `region` フィールドを追加。設定時はリクエストと署名付きURLにこのリージョンを使用します。

  未設定時はAWS PrivateLinkホスト名からリージョンを正しく推測します。以前は `us-east-1` で署名し、他リージョンのエンドポイントは拒否されていました。

- [#19815](https://github.com/emqx/emqx/pull/19815) Datalayersコネクターの `arrow_flight` ドライバーを `datalayers-adapter-erl` 0.1.6に更新。

  Arrow Flight TLS接続はDatalayersサーバ証明書を検証し、デフォルトで `cacertfile = "system_default"` と `verify = verify_peer` を使用します。`system_default` は `node.trusted_certs` のCAバンドルを使用します。PEM CAパスで置き換え可能。`verify_none`、クライアント証明書設定、管理証明書は拒否します。

  デフォルトの `influxdb_v1` ドライバーは既存のTLS動作を維持します。

#### プラグインと拡張

- [#17917](https://github.com/emqx/emqx/pull/17917) 新プラグイン `emqx_bcast` を追加。製品レベルのデバイスメッセージAPIを提供：`PubBroadcast`（製品のオンライン全デバイスへブロードキャスト）、`BatchPub`（デバイスリストへのバッチ配信、オフライン保存とQoS 1アック追跡付き）、`RegisterMessage`（重複排除とTTL更新付きメッセージ事前登録）。

  プラグインは統一エンドポイント `POST /api/v5/plugin_api/emqx_bcast/pub` を公開し、接続済みクライアントチャネルへ直接メッセージを配信、デバイス再接続時に保留中のQoS 1配信をリプレイし、`GET /api/v5/plugin_api/emqx_bcast/metrics` でPrometheusメトリクスを公開します。

  プラグイン再起動、インデックス所有者移譲、コアシャットダウンはキューイング済み配信進捗、デバイスごとの公開順序、QoS 1配信台帳を保持し、クライアントの再パブリッシュや再サブスクライブを不要にします。

- [#18843](https://github.com/emqx/emqx/pull/18843) 新APIスコープ `plugin_api` を追加。プラグイン拡張APIエンドポイント（`/plugin_api/...`）へのアクセスを付与します。

  APIキーまたはDashboardユーザーに割り当てると、管理者相当の `system` スコープを付与せずにプラグイン公開エンドポイントを呼び出せます。`plugin_api` スコープはプラグインのインストール、起動、停止、設定を許可しません。これらは `system` スコープに残ります。

  `system` スコープを持つ既存のAPIキーとDashboardユーザーはプラグイン拡張APIエンドポイントへのアクセスを維持します。

- [#19126](https://github.com/emqx/emqx/pull/19126) パブリッシュフックでメッセージ永続化成功を報告する機能を追加。プラグインが永続化を報告すると、HTTPパブリッシュAPIは該当メッセージIDとともにHTTP 200を返します。サブスクリプションがマッチしなくても同様です。

- [#19359](https://github.com/emqx/emqx/pull/19359) `node.pinned_plugins` 設定を追加。ノードが特定プラグインバージョンを独立して実行します。抽出済みパッケージは `plugins.install_dir` に存在する必要があります。ノードはクラスタープラグイン状態に関係なく起動時にプラグインを開始します。APIは `pinned` フラグを返し、ローカルCLIでライフサイクルを制御します。クラスタ内で異なるバージョンを実行可能ですが、互換性が必要です。

- [#19974](https://github.com/emqx/emqx/pull/19974) [#20025](https://github.com/emqx/emqx/pull/20025) Ubuntu 26.04パッケージを追加。Debianパッケージは `procps`、`adduser`、`awk` への依存を宣言します。

### バグ修正

#### セキュリティ

- [#16389](https://github.com/emqx/emqx/pull/16389) OAuth2の `client_secret` が認証、認可、ゲートウェイ、HTTPコネクターの設定読み取りAPIで平文で返される問題を修正。API応答でマスクされ、マスク済み値の再送信は保存済みシークレットを保持します。

- [#18810](https://github.com/emqx/emqx/pull/18810) DashboardのSSOログインは開始したブラウザでのみ完了します。EMQXはログインに値を付与しブラウザCookieに保持、IDプロバイダーがブラウザを返す際に照合します。異なるブラウザで到着したログインはサインインしません。

  運用者向け注意点：

  - SSOログイン開始前に `dashboard_addr` 設定のアドレスでDashboardを開くこと。IDプロバイダーはそのアドレスにブラウザを返し、Cookieはそのアドレスに属します。
  - SAML SSOは `dashboard_addr` にHTTPSアドレスが必要です。SAML IDプロバイダーはクロスサイトフォームポストでブラウザを返し、ブラウザはHTTPSでのみCookieを送信します。
  - ブラウザがCookieを保持できずSSOログインに失敗する場合、OIDCまたはSAMLバックエンドで `skip_login_cookie_check = true` を設定しブラウザチェックを無効化できます。ただし自己責任で有効化してください。

- [#18879](https://github.com/emqx/emqx/pull/18879) 役割ベースアクセス制御で拒否されたリクエストの監査記録に認証済みDashboardユーザーまたはAPIキーとリクエストのパスパラメータを含めるよう修正。

  変更前は認証は通るがアクセス制御で拒否されたリクエストは `source` が空で `http_request.bindings` がなく、`GET /api/v5/audit` で誰が何をしたか表示できませんでした。未認証リクエストの記録は変更ありません。

- [#18883](https://github.com/emqx/emqx/pull/18883) 監査ログはグローバルユーザーに制限。監査ログは全ネームスペースの操作を記録するため、`GET /api/v5/audit` はグローバル管理者とグローバルビューアのみが読み取れます。名前空間ユーザーとAPIキーは読み取れません。

- [#18964](https://github.com/emqx/emqx/pull/18964) Dashboardが送信するSCRAM HTTP認証バックエンドのOAuth2設定を拒否する問題を修正。OAuth2有効な `SCRAM` + `HTTP Server` 認証器の作成は成功し、アクセストークンはユーザー検索リクエストのBearer認可ヘッダーとして送信されます。

- [#19036](https://github.com/emqx/emqx/pull/19036) ゲートウェイログの資格情報漏洩を修正。DTLSハンドシェイク失敗後のゲートウェイ接続終了時に、スーパーバイザーのオフェンダーレポートに `clientinfo_override.password` とゲートウェイ認証設定が含まれていました。これらはログに記録されなくなりました。

- [#19037](https://github.com/emqx/emqx/pull/19037) ゲートウェイのデバッグログは生のデータグラムを含みません。`received_data`、`received_udp_proxy_data`、`send_data` はバイトサイズのみログに記録されます。解析済みパケットはプロトコルレベルでマスクしてログに残ります。

  CoAPゲートウェイは `POST /mqtt/connection` で発行されるセッショントークンと短縮クエリアリース `t`、`p` に含まれる資格情報を、解析済みパケットログと拒否リクエストログでマスクします。

- [#19098](https://github.com/emqx/emqx/pull/19098) `GET /api/v5/schema_registry`、`GET /api/v5/schema_registry/:name`、`GET /api/v5/opentelemetry` の設定応答を強化し、資格情報を含む値をマスク。対応する作成・更新エンドポイントはマスク済み値を受け入れ、保存済み値を上書きしません。

- [#19115](https://github.com/emqx/emqx/pull/19115) プラグイン設定読み取りエンドポイント（`GET /api/v5/plugins/:name/config`、`GET /api/v5/plugins/:name/config/download`）をグローバル管理者のみに制限。

- [#19142](https://github.com/emqx/emqx/pull/19142) ゲートウェイのルックアップCLIコマンドが認証資格情報と `clientinfo_override.password` を露出する問題を修正。機密ゲートウェイ設定値は出力からマスクされます。

- [#19175](https://github.com/emqx/emqx/pull/19175) RPCの安全でない認証フォールバックを削除。

  クラスターのノードは常にチャレンジレスポンスハンドシェイクでバックプレーン（RPC）接続を認証します。以前はハンドシェイク失敗時にErlangクッキーを送信していました。

  `rpc.insecure_fallback` 設定キーは無効化されました。これは5.3.0未満のEMQXとのクラスタリング用でした。設定ファイルに残っていても無視されます。

#### ゲートウェイ

- [#18504](https://github.com/emqx/emqx/pull/18504) STOMPフレームのエスケープ文字とCRLF行末の解析を修正。

  STOMPゲートウェイはヘッダー名・値のエスケープシーケンス `\c`、`\r`、`\n`、`\\` をデコードします（STOMP 1.2準拠）。CONNECTとCONNECTEDフレームは除外され、STOMP 1.0との後方互換性のためヘッダーは変更されません。未定義のエスケープシーケンスはフレームエラーで拒否されます。

  CRLF行末とCRLFハートビートも受け入れます。修正前はCRLF行末のクライアントは接続できませんでした。

- [#18776](https://github.com/emqx/emqx/pull/18776) MQTT-SNはスリーピングクライアントのスリープ期間超過時に設定されたWillメッセージをパブリッシュし、正常切断時はWillメッセージをパブリッシュしません。

- [#18842](https://github.com/emqx/emqx/pull/18842) ゲートウェイ接続は認証バックエンドから返された `clientid_override` を無視し、警告ログを出します。ゲートウェイプロトコルはクライアントIDオーバーライドをサポートしません。

  ゲートウェイ接続のマウントポイントテンプレートは認証結果統合後の共有ゲートウェイ認証フローで評価されます。

- [#18855](https://github.com/emqx/emqx/pull/18855) 証明書検証済みクライアント証明書で認証されたDTLSクライアントのMQTT-SNセッションウェイクアップ認可を修正。証明書バインドされたセッションは同一証明書提示時のみ新しい関連付けから再開可能です。証明書なしまたは異なる証明書・再発行証明書の場合は拒否されます。

  平文UDPおよび証明書なしDTLSクライアントはレガシーのClientIdのみPINGREQウェイクアップ動作を保持します。

- [#19027](https://github.com/emqx/emqx/pull/19027) GB/T 32960ゲートウェイはログイン時に認証されたVINと異なるヘッダーVINのフレームを拒否し、既存接続での車両ログインを拒否します。以前は1台の車両として認証された接続が別車両のテレメトリをパブリッシュし、VINを切り替えても前の車両のセッション状態を保持できました。

#### プラグイン

- [#18304](https://github.com/emqx/emqx/pull/18304) UNSガバナンスプラグインは統治対象トピックへのパブリッシュ時にペイロード検証を毎回実施します。以前は認可キャッシュがウォーム状態の間は繰り返しパブリッシュで検証がスキップされていました。

- [#18333](https://github.com/emqx/emqx/pull/18333) `emqx_plugins` をアプリケーション依存リストに含むプラグインのノード再起動後の起動を修正。

  プラグインはプラグインサブシステム起動中に起動しますが、`emqx_plugins` を依存に含むとプラグイン自身の起動がプラグインサブシステムの起動待ちとなり、タイムアウトして有効だが実行されない状態になります。EMQXはこの依存を無視し、プラグイン作者に削除を促す警告をログに出します。

  タイムアウトで起動失敗した場合、エラーログに起動時に実行されていなかった依存アプリケーションを列挙します。

- [#18337](https://github.com/emqx/emqx/pull/18337) すべてのEMQXアプリケーション起動後にプラグインを起動するように変更。`emqx_management` など起動が遅いアプリケーションを依存に含むプラグインはノード再起動後に起動失敗しなくなりました。

- [#18468](https://github.com/emqx/emqx/pull/18468) ホットアップグレード（relup）プラグインはターゲットバージョン文字列の検証とアップグレードパス互換性チェックを追加。非互換または不正なアップグレードパッケージはインストール済みリリースを削除・上書きせず拒否されます。

- [#18540](https://github.com/emqx/emqx/pull/18540) `emqx_relup` プラグインパッケージにデフォルト設定ファイル `priv/config.hocon` を同梱。プラグインインストール時の `failed_to_copy_plugin_default_hocon_config` 警告が解消されました。

- [#18891](https://github.com/emqx/emqx/pull/18891) EMQX 6.xでSync Requestプラグインのインストール・起動が `missing_i18n_ref` エラーで失敗する問題を修正。プラグインは正常に起動しAPIエンドポイントが利用可能です。

- [#18957](https://github.com/emqx/emqx/pull/18957) Dashboardからのプラグインパッケージアップロードで、パッケージtarballがプラグインインストールディレクトリに既に存在し未展開の場合に `ALREADY_INSTALLED` を返してインストールを拒否するバグを修正。アップロードはまずインストール許可リストを通過し、許可されていなければ `403 FORBIDDEN` と `emqx ctl plugins allow` コマンドを返します。中断または失敗したインストールの残骸（読み取り可能な `release.json` がないディレクトリや展開されていないマニフェスト）はインストール済みと誤認されず削除され、アップロードされたパッケージはクリーンなディレクトリに展開されます。アプリケーションがロード済みのインストールは削除されず、停止が必要です。拒否または失敗したアップロードは置換前のパッケージファイルを削除しません。読み取り不能なパッケージファイルのアップロードは拒否され、完全にインストール済みのノードは一致するパッケージを保持します。

#### 運用・可観測性

- [#18886](https://github.com/emqx/emqx/pull/18886) バックアップ同期の無効な間隔とタイムアウト値を拒否し、成功したHTTP同期時の誤検知TLS証明書パスエラーを抑制。

- [#19040](https://github.com/emqx/emqx/pull/19040) 古いEMQXバージョン（6.1以前）からの名前空間設定インポートでリミッター設定（`delivery_bytes`、`delivery_messages`、`subscribes`）が欠落して失敗する問題を修正。

- [#19120](https://github.com/emqx/emqx/pull/19120) `emqx ctl conf load --merge` と `PUT /api/v5/configs?mode=merge` は省略されたフィールドをデフォルトにリセットしなくなりました。以前は設定構造体の1フィールドを読み込むと他のフィールドがリセットされていました。マージモードは省略されたフィールドの保存値を保持し、保存済み構成にある必須フィールドを繰り返す必要がなくなりました。認可ソースも省略時に保存値を保持します。置換モードは変更ありません。

- [#19148](https://github.com/emqx/emqx/pull/19148) ライセンス有効期限アラームは、ライセンスがまもなく切れるか既に切れているかを示すメッセージと有効期限日を含むようになりました。以前はアラーム名のみで、30日前警告でも期限切れと誤認されていました。アラーム詳細に `days_left` フィールドが追加され、アラームがアクティブな間は詳細とメッセージが更新され続けます。

- [#19163](https://github.com/emqx/emqx/pull/19163) `emqx ctl conf load --namespace <ns> --merge` は読み込んだ設定をネームスペースの保存済み設定にマージします。以前はグローバル設定にマージされ、ネームスペースにグローバル値がコピーされることがありました。

- [#19166](https://github.com/emqx/emqx/pull/19166) `emqx ctl clients stats` コマンドは実行中にクライアントが接続・切断してもエラーで停止せず、部分的なCSVファイルを残しません。

---

以降のバージョン（6.3.2〜6.0.0）についても同様に、原文の構造と用語を保持しつつ、上記の翻訳方針に従って詳細な日本語訳を行います。
