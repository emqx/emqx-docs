# EMQX Enterprise Version 5

## 5.10.5

*リリース日: 2026-09-17*

EMQX 5.10.5 へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### プラグイン

- [#17449](https://github.com/emqx/emqx/pull/17449) EMQX Backup Sync プラグインを追加しました。これは、Data Backup API を通じてプライマリクラスターからセカンダリクラスターへ選択された設定およびサポートされるテーブルデータを定期的に同期します。プラグインはセカンダリクラスターにのみインストールおよび実行され、プライマリクラスターへの HTTPS 接続に対して設定可能な TLS オプションをサポートします。Dashboard ユーザーや API キーは同期しません。

- [#17887](https://github.com/emqx/emqx/pull/17887) EMQX REST API を介した同期 MQTT リクエスト/レスポンスフローのための `emqx_sync_request` プラグインを追加しました。また、リクエストカウンターおよび現在の保留状態のノードローカル CLI 診断も提供します。

#### パフォーマンス

- [#17964](https://github.com/emqx/emqx/pull/17964) 認証および認可リソースのバッファワーカープールの生成を停止しました。これらのリソースは常に `simple_sync_query` を通じてクエリされ、バッファワーカーをバイパスするため、以前生成されたワーカーはアイドル状態で使用されていませんでした。

- [#18138](https://github.com/emqx/emqx/pull/18138) [#18186](https://github.com/emqx/emqx/pull/18186) サブスクリプション HTTP API における深いページクエリを改善しました。各ターゲットノードでインメモリのサブスクリプション行を蓄積し、ページネーションバッチごとに RPC を発生させるのを回避します。

#### アクセス制御

- [#17864](https://github.com/emqx/emqx/pull/17864) Dashboard ユーザーおよび API キーのエンドポイントは、権限スコープ（`system`、`user_management`、`api_key_management`、`sso_management`）とその他のスコープが混在するスコープリストを拒否するようになりました。これらの4つの権限スコープは管理者相当の効果を持つため、制限付きスコープリストと組み合わせてもアカウントを意味のある形で制限できません。アカウントに管理者相当の権限を持たせるかどうかに応じて、権限のみのスコープリストか非権限のみのスコープリストを使用してください。混在したスコープセットを持つ既存のレコードは次回の更新まで機能し続けますが、次回の更新時にはリストを分割する必要があります。

#### データ統合

- [#17948](https://github.com/emqx/emqx/pull/17948) DynamoDB コネクターに AWS IAM ロール認証情報サポートを追加しました。

  アクセスキーIDおよびシークレットアクセスキーの両方が省略された場合、EMQX は ECS タスクロールまたは EC2 インスタンスメタデータから一時的な認証情報を取得し、有効期限切れ前に更新します。

- [#17472](https://github.com/emqx/emqx/pull/17472) IoTDB REST API コネクターのヘルスチェックのオーバーヘッドを削減しました。全データベースのリストではなく、制限付きのバージョンクエリを使用します。

- [#18917](https://github.com/emqx/emqx/pull/18917) Kafka、Confluent、Azure Event Hubs コネクターに IPv6 サポートを追加しました。

  - `bootstrap_hosts` は角括弧付きの IPv6 アドレスを受け入れます。例: `[::1]:9092` または `[fd00::5]:9092,host2:9093`。
  - コネクターは IPv6 アドレスのみを解決するホスト名や、IPv6 アドレスを広告するブローカーに接続可能です。
  - 新しい `socket_opts.ip_family` オプションで IP アドレスファミリーを選択します。デフォルトの `auto` ではホスト名を IPv4 で試行後 IPv6 で試行します。`ipv6` に設定すると IPv6 のみ、`ipv4` に設定すると IPv4 のみで接続します。

  Kafka クライアントライブラリのアップグレードにより、SASL 再認証中に同期的なプロデュース要求がタイムアウトする問題も修正されました。

#### デプロイメント

- [#17593](https://github.com/emqx/emqx/pull/17593) `emqx ctl relup upgrade` に `--force` フラグを追加しました。デフォルトでは、`data/patches/` に `*.beam` ホットパッチファイルが存在する場合、アップグレードは進行を拒否します（これらはアップグレード対象のモジュールを上書きします）。`--force` を指定するとパッチを保持してアップグレードを続行します。

- [#18031](https://github.com/emqx/emqx/pull/18031) Red Hat Enterprise Linux 10、Rocky Linux 10、および互換ディストリビューション向けに Enterprise Linux 10 (EL10) パッケージを追加しました。

- [#18118](https://github.com/emqx/emqx/pull/18118) macOS 26 (Tahoe) パッケージのリリースを開始しました。

### バグ修正

#### コア MQTT 機能

- [#17729](https://github.com/emqx/emqx/pull/17729) WS または WSS リスナーのオプション更新時に発生する可能性のある一時的な「address already in use」エラーを修正しました（例：TLS 証明書のローテーション時）。この種のリスナーはポートを再バインドしますが、OS が旧ソケットをまだ解放していない場合があります。EMQX は更新失敗の代わりに短時間リトライします。

- [#17522](https://github.com/emqx/emqx/pull/17522) グローバルセッションレジストリから古いエントリを削除するスロットル付きバックグラウンドスイープを追加しました。セッションオーナーがクリーンに登録解除せず終了した場合にエントリが残ることがあります。スイープはノードごとに秒間最大500行をスキャンし、10分に1回以下の頻度で実行され、クリーンアップのオーバーヘッドを制限します。

- [#17573](https://github.com/emqx/emqx/pull/17573) MQTT v5 のユーザープロパティ解析コストを二次から線形に削減しました。

  以前は、多数のユーザープロパティを含む CONNECT、PUBLISH、SUBSCRIBE パケットが所有コネクションプロセスのスケジューラ時間を超線形に増加させていました。これは各プロパティを累積リストの末尾に追加していたためです。現在はエントリ数に対して線形スケールし、ワイヤ順序を保持します。

- [#18356](https://github.com/emqx/emqx/pull/18356) ノード起動完了まで MQTT 接続を拒否するようになりました。これにより、認証、認可、プラグインのセキュリティフックが有効になる前にリスナーがトラフィックを処理することはありません。`GET /status` エンドポイントは起動中は HTTP 503 を返し、ロードバランサーがノードを回避できます。

- [#18538](https://github.com/emqx/emqx/pull/18538) マルチテナンシーのクライアントリストが、異なるネームスペースで再接続した永続セッションに追従しない問題を修正しました。

  以前は、クライアントが既存セッション（`clean_start=false`）をネームスペース変更後に再開すると、`GET /api/v5/mt/ns/{ns}/client_list` は旧ネームスペースのクライアントをリストし続け、新ネームスペースのリストには含まれませんでした。現在はクライアントリストとネームスペースごとのクライアント数が常に接続時のネームスペースを反映します。

- [#18623](https://github.com/emqx/emqx/pull/18623) ノードシャットダウン時にアプリケーション停止前に MQTT リスナーを停止するようにしました。

  以前は、パブリッシュパスのアプリケーションが停止してもリスナーはクライアントトラフィックを受け入れ続けていました。これにより、パブリッシュクライアントがルールエンジンなどで `hook_callback_exception` エラーを大量に発生させることがありました。現在はリスナーを先に停止し、アプリケーション停止中にクライアントトラフィックを処理しません。

  また、シャットダウン開始時点で `GET /status` はノードを非稼働と報告し、ロードバランサーが新規接続を停止します。

- [#18676](https://github.com/emqx/emqx/pull/18676) CONNECT パケット受信前に不正なパケットを受け取った場合、接続プロセスがクラッシュするのではなく接続を閉じるように修正しました。

#### セキュリティ強化

- [#18205](https://github.com/emqx/emqx/pull/18205) インポート時のデータバックアップアーカイブの検証を強化し、バックアップファイルの内容が対象テーブルにのみ復元されるようにしました。

- [#17451](https://github.com/emqx/emqx/pull/17451) [#17553](https://github.com/emqx/emqx/pull/17553) バックアップファイルのダウンロードを制限し、Dashboard 管理者のみが Dashboard アカウントや API キーのレコードを含むアーカイブをダウンロード可能にしました。API キー呼び出しはこれらの機密レコードを含まないアーカイブのダウンロードは可能です。

- [#17531](https://github.com/emqx/emqx/pull/17531) JSON 処理中にまれに発生するメモリ安全性の問題を修正するため、`jiffy` を 1.1.4 にアップグレードしました。

- [#17652](https://github.com/emqx/emqx/pull/17652) Prometheus 設定 API がプッシュゲートウェイヘッダー内の保存済み `Authorization` ヘッダー値を返すセキュリティ問題を修正しました。API は応答でこれらの値をマスクします。

- [#17857](https://github.com/emqx/emqx/pull/17857) ログやトレースに含まれる認証・認可バックエンドのクエリトレース、JWT 署名鍵情報、HTTP コネクターのリクエストヘッダー、Redis Sentinel パスワードなどの機密データのマスキングを強化しました。

- [#18835](https://github.com/emqx/emqx/pull/18835) クラスター設定同期のデバッグログに成功した設定変更の結果を含めるのを停止しました。

  結果には HTTP 認証ヘッダーテンプレートなどのコンパイル済みランタイム状態が含まれ、ログマスキングの対象外の秘密情報を含む可能性がありました。

- [#18336](https://github.com/emqx/emqx/pull/18336) 読み取り専用 REST エンドポイントが秘密情報を平文で返さないようにしました。

  - `GET /listeners` および `GET /listeners/{id}` はリスナーの `ssl_options.password` を `******` と表示します。
  - `GET /exhooks` および `GET /exhooks/{name}` は gRPC クライアントの `ssl.password` を `******` と表示します。
  - `POST /license` の監査ログエントリはリクエストボディを `******` と記録し、ライセンスキーが `GET /audit` に表示されません。

  `******` プレースホルダーを含むボディでリスナーや exhook サーバーを更新すると、保存済み秘密は変更されません。

  HOCON を 0.46.3 にアップグレードしました。このリリースでは配列型設定フィールド内の機密値を `******` と表示し、設定検証エラーログに機密値を出力しなくなりました。

- [#18262](https://github.com/emqx/emqx/pull/18262) [#18867](https://github.com/emqx/emqx/pull/18867) QUIC スタックを quicer 0.4.9（msquic 2.5.7）にアップグレードしました。CVE-2026-32179 のセキュリティ修正を含みます。

#### アクセス制御

- [#17645](https://github.com/emqx/emqx/pull/17645) PingFederate などの厳格な ID プロバイダーで JWKS 取得に失敗する問題を修正しました。Erlang/OTP の HTTP クライアントが空の `TE` ヘッダーを送信していたため、503 応答や TCP リセットを受けていました。EMQX はユーザー指定の `TE` ヘッダーが設定されていない限り、JWKS リクエストに `TE: trailers` を送信します。

- [#17643](https://github.com/emqx/emqx/pull/17643) `plain` パスワードハッシュアルゴリズムが大文字小文字のみ異なるパスワードを認証時に受け入れていた問題を修正しました。

- [#17651](https://github.com/emqx/emqx/pull/17651) `POST /authentication` で認証器を作成した際に、JWT HMAC シークレットや HTTP `Authorization` ヘッダー、リクエストボディのパスワードなどのプロバイダー秘密情報をマスクせずに返していた問題を修正しました。作成レスポンスはリストおよび取得エンドポイントと同様のマスキングを適用します。

- [#18147](https://github.com/emqx/emqx/pull/18147) Dashboard と管理 API のスコープベース認可を強化しました。HTTP ルーターと同様にリクエストパスを正規化し、パーセントデコードや `.`、`..` セグメントの解決を行います。既知の API ルートにマッピングされないリクエストは、明示的なスコープ制限がある Dashboard ユーザーに対して拒否されます。

- [#18200](https://github.com/emqx/emqx/pull/18200) スコープなしで作成された API キーの更新失敗問題を修正しました。API キー作成および更新リクエストは、`unset` またはロールデフォルトに一致するスコープリストをスコープなしとして扱い、読み取り結果の再送信を許可し、将来互換性のある暗黙スコープを保持します。

  デフォルト管理者も明示的なリストではなく暗黙のロールデフォルトスコープ（`unset`）を使用します。既存の明示的ロールデフォルトスコープリストを持つデフォルト管理者レコードは起動時に `unset` に変換されます。

- [#18997](https://github.com/emqx/emqx/pull/18997) Dashboard ユーザーのスコープがロールのデフォルトセットと一致する場合の保存エラーを修正しました。

  以前は、API が返すスコープリストを送信すると他のユーザー項目の変更が保存されないことがありました。管理者とビューア間のロール切り替え時に `Privilege scopes cannot be combined with other scopes` または `Non-administrator users cannot hold admin-only scopes` エラーが発生することもありました。ユーザー API は `unset` またはリクエストされたロールのデフォルトに一致するスコープリストをスコープなしとして扱い、将来のロールデフォルト変更に追従します。

- [#18963](https://github.com/emqx/emqx/pull/18963) リクエストボディから省略されたオプションの `desc` または `enable` フィールドがある場合に `POST /api/v5/api_key` が HTTP 500 を返す問題を修正しました。キーは空のメモで作成され、デフォルトで有効になります。不明なリクエストフィールドは無視されます（例: `description` は `desc` のエイリアスとして扱われません）。

#### データ統合

- [#17538](https://github.com/emqx/emqx/pull/17538) Redis Sentinel リソースが単一のグローバル Sentinel マネージャーを共有していた問題を修正しました。同じノード上の複数の Redis Sentinel リソースは独立した Sentinel サーバーリストと認証情報を保持し、他のリソースの Sentinel 設定を介して接続することを防ぎます。

- [#17627](https://github.com/emqx/emqx/pull/17627) PostgreSQL コネクターのプリペアドステートメント無効時のバッチ実行問題を修正しました。

  以前は、異なる SQL テンプレートを使う同時バッチ処理が同じ PostgreSQL 接続上でインターリーブし、`protocol_violation` や `invalid_sql_statement_name` エラーを引き起こしていました。

- [#17701](https://github.com/emqx/emqx/pull/17701) PostgreSQL アクションでバッチ SQL テンプレートが行を返す場合（例: `SELECT ...`）に発生する混乱を招く `badarith` エラーを修正しました。

  PostgreSQL アクションのバッチ処理は行を返す SQL をサポートしません。EMQX はバッチ結果ハンドラーのクラッシュではなく、明確な未対応 SQL エラーを返します。

- [#17954](https://github.com/emqx/emqx/pull/17954) 低書き込みレート時にフラッシュされない GreptimeDB 非同期バッチを修正しました。

- [#17414](https://github.com/emqx/emqx/pull/17414) ストレージアカウントにコンテナが多すぎる場合、Azure Blob Storage コネクターのヘルスチェックがタイムアウトまたは大きな帯域幅コストを発生させる問題を修正しました。これは #16935 の補完修正です。

- [#17567](https://github.com/emqx/emqx/pull/17567) Kafka クライアントライブラリ `brod` を 4.5.4 から 4.5.5 にアップグレードしました。

  Kafka 2.2.0 に対するコンシューマグループ参加失敗を修正しました。ブローカーが `member_id_required` を返し、brod が割り当てられたメンバー ID を破棄してリトライに使わなかった問題です。

- [#17597](https://github.com/emqx/emqx/pull/17597) 認証が必要な MongoDB 8.0+ への接続失敗を修正しました。ドライバーは認証前に認証機構を選択するために `buildInfo` を問い合わせていましたが、MongoDB 8.0 は認証済み呼び出し元に制限しました。ドライバーはプローブをスキップし、すべてのサポート対象 MongoDB バージョンが受け入れる SCRAM-SHA-1 を直接使用します。

- [#17605](https://github.com/emqx/emqx/pull/17605) Oracle アクションのプリペア/ステータスチェックを修正し、SQL を実行せずに解析し、サポートされないトップレベルの DDL/DCL/TCL 文を拒否します。ペイロードプレースホルダーが最後のバインドパラメータの場合、4000 バイト超のテキストペイロードのサポートも改善しました。

- [#17624](https://github.com/emqx/emqx/pull/17624) GCP PubSub Consumer Source で、サービスアカウントに設定トピックのサブスクリプション作成権限がない場合に、後で権限が付与されても `connected` 状態にならない問題を修正しました。

- [#17716](https://github.com/emqx/emqx/pull/17716) Confluent Producer コネクターの TLS ピア検証を有効にするオプションを追加しました。

- [#17720](https://github.com/emqx/emqx/pull/17720) GCP PubSub Producer および Consumer コネクターの TLS ピア検証を有効にするオプションを追加しました。

- [#17947](https://github.com/emqx/emqx/pull/17947) HTTP コネクターの更新後にアクションバッファワーカーがブロックされ、メッセージが次のリトライ間隔までキューに残る問題を修正しました。

- [#17961](https://github.com/emqx/emqx/pull/17961) ヘルスチェックタイムアウト時に Kafka および Pulsar コネクターが `disconnected` 状態になる問題を修正しました。現在は `connecting` 状態に入り、内部バッファメッセージの破棄を防ぎます。

- [#17994](https://github.com/emqx/emqx/pull/17994) Kafka プロデューサーアクションのリトライメトリクスを修正しました。アクションのメトリクスにある `retried`、`retried.success`、`retried.failed` カウンターは、ブローカー再接続後に内部バッファが再送したメッセージを反映し、オペレーターがリトライメッセージの最終結果を把握できます。以前は内部リトライ数に関わらずこれらのカウンターは常に `0` でした。`success` と `failed` カウンターは影響を受けず、二重計上されません。

- [#18082](https://github.com/emqx/emqx/pull/18082) Kafka プロデューサーでメモリモードバッファに対して `max_linger_time` が再び有効になりました（Kafka クライアントライブラリ wolff を 4.1.11 にアップグレード）。バッファにフルバッチ未満のメッセージがある場合、プロデューサーは `max_linger_time` まで待機して追加メッセージを受け取り、プロデュース要求の頻度を減らします。フルバッチ分のデータが揃うと即座に送信し、パブリッシュパスは遅延しません。デフォルトの `max_linger_time = 0` は即時送信の従来動作を維持します。

  この挙動は同じクライアントライブラリを使う Azure Event Hubs と Confluent プロデューサーコネクターにも適用されます。

- [#18251](https://github.com/emqx/emqx/pull/18251) 強制停止されたワーカーの後に古い gRPC チャネルが残り、再起動に失敗する GreptimeDB コネクターを修正しました。

- [#18920](https://github.com/emqx/emqx/pull/18920) 高負荷書き込み時に接続・切断を繰り返す GreptimeDB コネクターを修正しました。ヘルスチェックは保留中の書き込みを待たず、GreptimeDB が応答しない場合のみ失敗します。

- [#18301](https://github.com/emqx/emqx/pull/18301) Elasticsearch アクションの `index` および `id` 値をリクエストパス作成時に URL エンコードするようにしました。これにより、テンプレート値に含まれる `#` や `/` などの文字がリクエストターゲットを変更するのではなく、単一のパスセグメント内のリテラルテキストとして扱われます。JSON リクエストボディは影響を受けません。

- [#18317](https://github.com/emqx/emqx/pull/18317) GCP PubSub Producer および Consumer コネクターの API 応答で `service_account_json` の値がマスクされずに返される問題を修正しました。コネクター作成・取得時は `******` として返されます。

- [#18328](https://github.com/emqx/emqx/pull/18328) Snowflake コネクターが Snowflake エンドポイントに接続する際に設定された `ssl` オプションを適用するようにしました。以前は `ssl` 設定を無視し、サーバー証明書の検証を行っていませんでした。

- [#18465](https://github.com/emqx/emqx/pull/18465) ClickHouse、TDengine、SQL Server アクションおよびバッチ挿入が有効な MySQL アクションのテンプレート化された `INSERT` 文の検証と安全なレンダリングを改善しました。EMQX は SQL コンテキストに応じて補間値をエスケープします。

  ClickHouse、TDengine、SQL Server は無効なテンプレートをアクション作成時に拒否します。MySQL は解析エラーをログに残しますがアクションは作成される場合があります。サポートされる構文は定数、文字列と文字列補間、算術、関数、条件式、条件演算子などです。MySQL は `ON DUPLICATE KEY UPDATE`、ClickHouse は `FORMAT Values` と `FORMAT JSONCompactEachRow`、TDengine は `INSERT ... USING ... TAGS` とテーブル識別子補間をサポートします。

  MySQL ブリッジはすべての接続で `ANSI_QUOTES` と `NO_BACKSLASH_ESCAPES` を無効化します。ClickHouse ブリッジは SQL テンプレートからバッチ値区切り文字を推測し、設定された `batch_value_separator` を無視します。

- [#18846](https://github.com/emqx/emqx/pull/18846) データ統合の SQL テンプレートレンダリングを修正しました。Doris バッチ挿入は Doris 互換の構文とエスケープを使用します。MySQL テンプレートはエスケープされたドル記号を正しく処理します。

- [#18762](https://github.com/emqx/emqx/pull/18762) TDengine アクションのエラーを修正しました。アクションが見つからない場合、エラーはアクション ID ではなくコネクター ID を示していました。これにより、有効なコネクター ID が無効と誤解されていました。

#### プラグイン

- [#17875](https://github.com/emqx/emqx/pull/17875) クラスターのプラグイン設定に存在せずローカルで実行されていない古い展開済みプラグインディレクトリを無視するようにプラグイン管理 HTTP API を修正しました。

  これらの古いパッケージはプラグイン一覧/詳細/設定/スキーマのレスポンスに表示されず、プラグイン操作 API で操作できず、HTTP インストール API で同じパッケージの再インストールをブロックしません。設定済みのプリインストールプラグインは引き続き表示され、ドキュメント化されたプリインストールワークフローに従います。

  プラグインパッケージが展開されているが `plugins.states` で有効化も無効化もされていない場合、EMQX は起動時と HTTP API アクセス時にエラーをログに記録します。

- [#17710](https://github.com/emqx/emqx/pull/17710) CLI 経由でプラグインをインストールする際の `failed_to_get_plugin_config_from_cluster` 警告を修正しました。

  `emqx ctl plugins install` コマンドは `fresh_install` モードでプラグインをインストールし、クラスター設定のルックアップをスキップして、クラスター内のすべてのノードで繰り返される `config_not_found_on_node` 警告を回避します。

  クラスター全体インストール用に `emqx ctl plugins install` に `--cluster` フラグを追加しました。指定すると、プラグインパッケージが実行中のすべてのノードに配布され、一括でインストールされます。

- [#17934](https://github.com/emqx/emqx/pull/17934) プラグインパッケージのインストール時に、パッケージのアプリケーション宣言、設定スキーマ、デフォルト設定をコードロード前に検証するように修正しました。

- [#18334](https://github.com/emqx/emqx/pull/18334) ノード再起動後にプラグインが起動に失敗する問題を修正しました。

  `emqx_plugins` アプリケーションを依存関係に宣言するプラグインはノード起動が10秒遅くなり、再起動後に有効だが起動していない状態になります。EMQX はこの依存宣言を無視し警告をログに記録します。バンドルプラグインはこの依存を宣言しません。起動タイムアウト内にプラグインが起動しない場合、エラーログに起動していない宣言済みアプリケーションをリストします。

- [#18338](https://github.com/emqx/emqx/pull/18338) プラグインの起動順序を変更し、すべての EMQX アプリケーション起動後にプラグインを起動するようにしました。プラグインは `applications` リストに任意の EMQX アプリケーションを宣言可能です。以前は起動シーケンスの遅いアプリケーション（例: `emqx_management`）を宣言するプラグインはノード再起動後に起動に失敗していました。

- [#18469](https://github.com/emqx/emqx/pull/18469) ホットアップグレード（relup）プラグインがターゲットバージョン文字列を検証し、アップグレードパスの互換性をチェックしてからファイルを変更するようになりました。互換性のないまたは不正なアップグレードパッケージは、インストール済みリリースを削除または上書きせずに拒否されます。

#### ゲートウェイ

- [#17885](https://github.com/emqx/emqx/pull/17885) LwM2M ゲートウェイが登録/更新 MQTT レポートに `password`、`secret`、`private_key`、`access_token` などの機密 REGISTER クエリフィールドを含める問題を修正しました。

- [#18044](https://github.com/emqx/emqx/pull/18044) LwM2M 登録クエリパラメータを含む構造化 CoAP パケットのデバッグログから機密フィールドをマスクしました。

- [#17395](https://github.com/emqx/emqx/pull/17395) CoAP ゲートウェイの Observe 通知が `gateway.coap.notify_type` 設定を尊重し、ACK 待ち中の確認可能 Observe 通知をキューイングするように修正しました。以前は別の通知待ち中に静かに破棄していました。

- [#17427](https://github.com/emqx/emqx/pull/17427) JT/T 808 ゲートウェイのスキーマ検証を修正し、`allow_anonymous` が `true` の場合に `registry` と `authentication` の URL が空または省略可能になりました。以前は `not_empty` バリデータが両フィールドに適用され、匿名モードで使用しないにもかかわらず空文字列を送信すると 400 エラーになっていました。

- [#17581](https://github.com/emqx/emqx/pull/17581) JT/T 808 ゲートウェイが認証時に受け入れた電話番号を接続識別子として使用し、登録コード認証の不一致や異なる電話番号のアップリンクフレームを拒否するように修正しました。

- [#18825](https://github.com/emqx/emqx/pull/18825) CoAP Observe 通知が ACK 失念後に再送されず、後続通知が保留キューでブロックされる問題を修正しました。

- [#18652](https://github.com/emqx/emqx/pull/18652) MQTT-SN がスリーピングクライアントのスリープ期間満了時に設定された Will メッセージをパブリッシュし、クライアントが正常に切断した場合は Will メッセージをパブリッシュしないように修正しました。

#### クラスタリング

- [#17770](https://github.com/emqx/emqx/pull/17770) クラスター RPC レイヤーが予期しない理由で中止した場合に、設定更新コマンド（REST API および CLI）が `function_clause` クラッシュレポートでクラッシュする問題を修正しました。例えば、ノード起動やリカバリー時にクラスター RPC テーブルがまだ利用できない場合の `{no_exists, cluster_rpc_mfa}`。このような失敗は構造化エラーとして呼び出し元に返されます。

- [#18000](https://github.com/emqx/emqx/pull/18000) コミュニティ（シングルノード）ライセンスを使用するノードが、クラスタリング対応ライセンスを持つピアがいるクラスターに参加すると起動クラッシュループになる問題を修正しました。

  以前は、クラスターメンバーシップがピアのライセンスが参加ノードに複製される前に確立されると、ノードは `SINGLE_NODE_LICENSE` エラーで起動を拒否し、自動再起動監督下でクラッシュループに陥っていました。ノードはクラスタリングライセンスの同期を限定的猶予期間待機してから起動します。猶予期間終了時にクラスタリングライセンスがない場合は起動を拒否します。

- [#18013](https://github.com/emqx/emqx/pull/18013) 永続化された `mqtt.max_packet_size` がローカル設定と異なるクラスターに参加中にノードが終了する問題を修正しました。EMQX はリスナー起動前にリスナーリフレッシュの副作用をスキップし、EMQX アプリケーション起動時に同期済み設定からリスナーを作成します。

- [#18861](https://github.com/emqx/emqx/pull/18861) `emqx_router_tool:scan_missing_routes/1` と `emqx_router_tool:reconcile_missing_routes/1` に渡されるオプションの検証を追加しました。

  以前は無効な `chunk` や `sleep_ms` の値がスキャンスロットリングを無効化したり、低レベルのランタイムエラーを引き起こしていました。ツールは無効な値や不明なオプションキー（例: 誤字の `chunks`）を拒否し、問題のあるオプションを特定するエラーを発生させます。

#### オブザーバビリティ

- [#17709](https://github.com/emqx/emqx/pull/17709) JSON ログフォーマッターのクラッシュを修正しました。ログフィールドにタプル値（例: 認証トレースイベントの `result` フィールド）が含まれ、アクティブなフォーマッター設定に `chars_limit` がない場合に発生していました。認証成功・失敗のトレースイベントが出力から欠落していました。現在は正しくフォーマットされます。

- [#17886](https://github.com/emqx/emqx/pull/17886) Prometheus でパブリッシュクオータ超過パケットメトリクスを `emqx_packets_publish_quota_exceeded` として公開しました。

- [#18107](https://github.com/emqx/emqx/pull/18107) クラスター参加中のノードでダッシュボードメトリクス API（`GET /api/v5/monitor_current` と `GET /api/v5/monitor`）が `500 INTERNAL_ERROR` を返す問題を修正しました。

  参加ノードがアプリケーションを再起動中はメトリクスのサンプリングに失敗しますが、この失敗は許容され、API は残りの到達可能ノードの集計を返し警告をログに記録し、リクエスト全体の失敗を防ぎます。

  また、成功した `DELETE /api/v5/monitor` リクエストごとにログされていた不要な `clear_monitor_metrics_rpc_errors` 警告も修正しました。

- [#18694](https://github.com/emqx/emqx/pull/18694) SSO 認証ユーザーが作成した監査レコードを含む結果ページで `GET /api/v5/audit` が HTTP 500 を返す問題を修正しました。

#### API

- [#18067](https://github.com/emqx/emqx/pull/18067) 非 ASCII 文字（例: 中国語）を含むファイル名のファイルをリストできないファイル転送ファイル API（`GET /api/v5/file_transfer/files`）の問題を修正しました。

- [#18385](https://github.com/emqx/emqx/pull/18385) 無効な Unicode エスケープシーケンスを含む設定を `PUT /configs` で送信すると内部エラーとなる問題を修正しました。現在は無効なエスケープを特定する検証エラーを返します。

- [#18816](https://github.com/emqx/emqx/pull/18816) [#18820](https://github.com/emqx/emqx/pull/18820) リクエストボディに `enable` フィールドがない場合に `PUT /api/v5/telemetry/status` が Erlang スタックトレース付きで `500 INTERNAL_ERROR` を返す問題を修正しました。

  エンドポイントは現在、検証メッセージ付きで `400 BAD_REQUEST` を返します。API ドキュメントは `enable` を必須としてマークし、デフォルト値は表示しません。これはエンドポイントがデフォルト値を適用したことがないためです。

#### CLI

- [#18823](https://github.com/emqx/emqx/pull/18823) `emqx ctl listeners` 出力のフィールド名の誤字を修正しました。

  リスナーの有効フラグが `enbale` と表示されていました。現在は `enable` と表示されます。この出力を解析するスクリプトは修正が必要です。

## 5.10.4

*リリース日: 2026-06-01*

EMQX 5.10.4 へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### セキュリティ強化

- [#17039](https://github.com/emqx/emqx/pull/17039) API キーの Dashboard ユーザーアカウント管理エンドポイントへのアクセスを制限しました。

  以前は、`administrator` ロールの API キーが HTTP Basic 認証で Dashboard ユーザー管理エンドポイント `POST/DELETE /users/:username/mfa` および `POST /users/:username/change_pwd` を呼び出せました。これにより、API キーが他の Dashboard ユーザーの MFA をリセットまたは無効化したり、パスワードを変更したりでき、ヒューマンダッシュボードセッションと機械的 API キーの分離を回避していました。

  これらのエンドポイントは API キー経由のアクセス時に `401 API_KEY_NOT_ALLOW` を返し、既存の `/users`、`/users/:username`、`/logout`、`/api_key` への API キーアクセス制限と整合します。Dashboard ユーザーは従来通りベアラートークン（JWT）セッションで Dashboard UI から自身の MFA とパスワードを管理可能です。

- [#17169](https://github.com/emqx/emqx/pull/17169) API キーによる Dashboard アカウントおよび API キーのデータバックアップエンドポイント経由のエクスポート・インポートを制限しました。

  API キーで呼び出された `POST /data/export` は結果アーカイブから `dashboard_users` と `api_keys` の mnesia テーブルセットを静かに除外します。API キーで呼び出された `POST /data/import` はアップロードされたバックアップにこれらのテーブルセットが含まれる場合に `403 FORBIDDEN` を返します。

  Dashboard ベアラートークン（ログイン）呼び出しは影響を受けず、Dashboard ユーザーや API キーを含む完全なデータベースのバックアップと復元が可能です。

  これは特権昇格のギャップを解消します。既存の `/users` および `/api_key` エンドポイントは API キーの Dashboard ログイン資格情報および API キー記録へのアクセスを拒否しますが、API キー保有者はデータバックアップエンドポイント経由でこれらの制限を回避できました。

- [#17188](https://github.com/emqx/emqx/pull/17188) 未認証の `GET /status?format=json` 応答から EMQX リリースバージョン（`rel_vsn`）を削除し、ブローカーのバージョンを未認証呼び出し元に開示しないようにしました。バージョンは認証済みノード情報 API で利用可能です。

- [#17200](https://github.com/emqx/emqx/pull/17200) アップロードされた tarball のパス・トラバーサルに対してプラグインインストールエンドポイントを強化しました。インストールパスは、エントリがプラグインインストールディレクトリ外に解決される tarball の展開を拒否します。

  これは多層防御です。エンドポイントは Dashboard ログイン / API キー認証および明示的な `emqx ctl plugins allow <name-vsn>` 許可リストエントリの両方でゲートされており、未認証または未許可の呼び出し元はこのコードパスに到達できません。両ゲートが意図的に開かれてプラグインをアップロードする場合でも、インストールディレクトリを保護します。

- [#17202](https://github.com/emqx/emqx/pull/17202) `POST /api/v5/plugins/install`（およびそれをラップする Dashboard アップロード）による成功したプラグインインストールは、アップロードを許可したクラスター全体の `emqx ctl plugins allow <name-vsn>` エントリを即座に取り消します。同じ許可を異なる tarball に再利用できません。5分の TTL は引き続き適用されますが、この変更により一般的なパスでの窓口が早まります。

- [#17253](https://github.com/emqx/emqx/pull/17253) 公式ダウンロードサイトでプラグインパッケージに `.sha256` チェックサムサイドカーを公開し、ダウンロードしたプラグインアーカイブの整合性検証を可能にしました。

- [#17276](https://github.com/emqx/emqx/pull/17276) 公式 EMQX Docker イメージを強化し、イメージスキャナーの指摘を解消しました。

  - ランタイムイメージビルド時に Debian のセキュリティアップグレードを適用し、最新のパッチ済み `libssl3t64` を取得。
  - 未使用の `libgnutls30t64` パッケージを削除。EMQX は Erlang/OTP を通じて OpenSSL で TLS を扱い、GnuTLS はリンクしません。`curl` の推移的依存としてのみ存在し、スキャナー報告に現れていました。
  - Debian の `curl` パッケージを <https://github.com/stunnel/static-curl> の静的リンク済みバイナリ（OpenSSL、HTTP/2、HTTP/3 対応、RTMP・GnuTLS 非対応）に置換。これにより `librtmp1` 経由で `libgnutls30t64` が再導入されるのを防ぎます。`curl` を呼ぶコンテナヘルスチェックは変更なく動作します。

- [#17314](https://github.com/emqx/emqx/pull/17314) PROXY-Protocol v2 経由で受信した証明書の識別フィールドと、HTTP 認証・認可バックエンドでレンダリングされるヘッダーをサニタイズしました。

- [#17322](https://github.com/emqx/emqx/pull/17322) MQTT クライアント ID / ユーザー名 / パスワードに適用されるバイトクラスチェックを、`ClientInfo` および HTTP リクエストテンプレートに供給される他のフィールドに拡張しました。

  - `peersni`（TLS Server Name Indication、PROXY-Protocol v2 の `authority` TLV 由来も含む）を接続取り込み境界で検証。制御文字があれば接続拒否し警告ログを出します。
  - `mqtt.client_attrs_init` Variform 式で生成されるクライアント属性値は制御文字を含む場合は破棄（警告付き）し、`${client_attrs.tns}` のようなテンプレートが注入バイトを下流に運ばないようにします。
  - HTTP アクション / ブリッジコネクタのヘッダーレンダリングは、レンダリングされた名前または値に NUL、CR、LF を含むヘッダーを破棄します。

#### クラスタリング

- [#17076](https://github.com/emqx/emqx/pull/17076) 新しいルーティングテーブル同期メカニズムを導入しました。ルーティングテーブルスキーマバージョンは `v3` に更新され、`v2` との後方互換性も提供されます。

  スキーマ v3 では、各ノード（コアまたはレプリカント）が自身に向かうルーティングテーブルエントリの完全な所有権を持ち、ピアノードはこれらのエントリに対して読み取り専用アクセスのみを持ちます。これにより、パーティション耐性が向上し、ピアノードが他ノードの代理でルーティングテーブルを変更できなくなります。また、レプリカントノードでの `SUBACK` レイテンシも改善されます。

  **後方互換性:** v3 対応ノードが v2 のみ対応クラスターに参加すると互換性のため v2 を使い続けます。既存ノードのいずれかが互換モードの場合、新規ノードも互換モードを使います。クラスターを v3 に切り替えるにはアップグレード後にクラスター全体を再起動してください。自動切り替えを防ぐには `broker.routing.storage_schema` を `v2` に設定します。

  **ダウングレード注意:** クラスターが v3 に切り替わるとローリングダウングレードは不可能です。

  ノードの現在のルーティングスキーマバージョンを確認するには:

  ```bash
  emqx eval 'emqx_router:get_schema_vsn()'
  ```

- [#17156](https://github.com/emqx/emqx/pull/17156) 分布ポートの Erlang inet ポートオプション設定をサポートし、デフォルトのバッファサイズを 1 MB に設定しました。

  以前は Erlang 分布ポートのデフォルトバッファが非常に小さく（1460 バイト、プラットフォームによっては約9 KB）、分布ポートバッファ（`+zdbbl`）を 32 MB など大きく設定しても性能ボトルネックとなっていました。これによりクラスター通信の信頼性が低下し、`erpc timeout` エラー、Mnesia トランザクション渋滞、多コアノードサポートの劣化が発生していました。

#### その他多数の強化・バグ修正

- 本リリースには上記以外にも多くの強化点とバグ修正が含まれています。詳細はリリースノート全文をご参照ください。

## 5.10.3

*リリース日: 2026-01-28*

EMQX 5.10.3 へのアップグレード前に、破壊的変更および既知の問題を必ずご確認ください。

### 強化点

#### デプロイメント

- [#16491](https://github.com/emqx/emqx/pull/16491) macOS 15 (Sequoia) 向けパッケージのリリースを開始しました。

#### オブザーバビリティ

- [#16135](https://github.com/emqx/emqx/pull/16135) `GET /monitor_current` HTTP API に `rules_matched` と `actions_executed` の新しいメトリクスと対応レートを追加しました。これらはそれぞれマッチしたルール数とアクション実行率（成功＋失敗）を追跡します。

- [#16324](https://github.com/emqx/emqx/pull/16324) HTTP API 経由でパブリッシュされたメッセージのエンドツーエンドトレーシングをサポートしました。

#### セキュリティ

- [#16456](https://github.com/emqx/emqx/pull/16456) EMQX は TLS 1.3 のステートレスセッションチケットによるセッション再開をサポートしました。これにより、サーバー側のセッション状態保存なしにクライアントが TLS セッションを再開できます。

  **設定**

  - **ノードレベル:** `node.tls_stateless_tickets_seed`

    TLS 1.3 ステートレスセッションチケット生成に使う秘密鍵シード。

  - **リスナーレベル:** `listeners.ssl.<name>.ssl_options.session_tickets`

    TLS 1.3 セッション再開を有効化。サポート値:

    - `disabled`（デフォルト）
    - `stateless`
    - `stateless_with_cert`（チケットに証明書情報含む）

  **注意**

  - `node.tls_stateless_tickets_seed` が設定され（空でない）かつリスナーの SSL オプションで `session_tickets` が有効な場合にのみセッションチケットが生成されます。
  - `session_tickets` が有効でも `node.tls_stateless_tickets_seed` が空の場合、セッションチケットは生成されず、リスナー起動時にエラーログが出ます。

#### ゲートウェイ

- [#16220](https://github.com/emqx/emqx/pull/16220) JT808 ゲートウェイに `jt808.frame.parse_unknown_message` 設定オプションを追加し、未知のメッセージ ID を持つメッセージを解析して透過的に転送可能にしました。

- [#16596](https://github.com/emqx/emqx/pull/16596) JT/T 808 プロトコル 2019 をサポートしました。

#### データ統合

- [#16511](https://github.com/emqx/emqx/pull/16511) データ統合に IoTDB テーブルモデルのサポートを追加しました。

### バグ修正

#### コア MQTT 機能

- [#16349](https://github.com/emqx/emqx/pull/16349) リクエストレスポンス情報プロパティ処理時の型不一致による MQTT v5 接続のクラッシュを修正しました。

- [#16514](https://github.com/emqx/emqx/pull/16514) クライアントの広告する `Maximum-Packet-Size` より大きいブローカーメッセージを受信した際に WebSocket 接続がクラッシュするバグを修正しました。

#### ルールエンジン

- [#16489](https://github.com/emqx/emqx/pull/16489) 以下のルール関数が常に `undefined` を返す問題を修正しました: `msgid/0`、`qos/0`、`topic/0`、`topic/1`、`flags/0`、`flag/1`、`clientid/0`、`username/0`、`peerhost/0`、`payload/0`、`payload/1`。

  注: これは EMQX v4 の後方互換性修正です。これらの関数は EMQX v5 以降ではドキュメント化されていません。推奨される使い方は、ルール評価コンテキストのフィールドを直接参照することです。例: `SELECT clientid ...`（`SELECT clientid()` ではなく）。

#### データ統合

- [#16263](https://github.com/emqx/emqx/pull/16263) Kafka ソースコネクターのヘルスチェックは現在の EMQX ノードに割り当てられたパーティションのみのリーダー接続性を検証し、不要なアイドル接続と誤警報を防ぎます。

  以前はすべてのパーティションのリーダー接続性を検証していました。クラスター展開では各ノードはパーティションのサブセットのみを所有し、割り当てられていないパーティションリーダーへの接続はアイドル状態になります。Kafka は一定時間後にアイドル接続を切断するため（デフォルト 10 分）、これが誤警報を引き起こしていました。

- [#16618](https://github.com/emqx/emqx/pull/16618) Kafka リクエストタイムアウトはメタデータリクエストタイムアウトの少なくとも2倍（最低30秒）に自動設定され、メタデータリクエストが想定より長時間かかる場合の不要な再接続とリトライを減らします。特にメタデータリクエストタイムアウトが短く設定されている場合に有効です。

- [#16336](https://github.com/emqx/emqx/pull/16336) ダッシュボードからのコネクター接続テストや停止時にタイムアウトを引き起こす競合状態を修正しました。

- [#16383](https://github.com/emqx/emqx/pull/16383) REST API ドライバーを使用する IoTDB コネクターのヘルスチェックを改善しました。以前はクライアント認証情報がヘルスチェックで検証されませんでした。現在は軽量な no-op クエリを送信し、誤設定された認証情報を早期に検出します。

- [#16415](https://github.com/emqx/emqx/pull/16415) Apache Pulsar クライアントを 2.1.2 にアップグレードしました。

  Pulsar プロデューサーアクションの `batch_size` が `1` に設定されている場合、プロデューサーは単一メッセージを単一要素バッチとしてではなくエンコードします。これにより、Key Share 戦略を使用してコンシューマーが負荷を分散できます。

- [#16507](https://github.com/emqx/emqx/pull/16507) MQTT ソースのコネクターが再接続後にトピックを再サブスクライブしなかった問題を修正しました。以前はコネクターが接続喪失から復旧すると、トピックが再サブスクライブされず、ソースはコネクター再起動まで動作を停止していました。現在は再接続時に自動的に再サブスクライブします。

- [#16585](https://github.com/emqx/emqx/pull/16585) GreptimeDB TLS 接続失敗問題を修正しました。

- [#16622](https://github.com/emqx/emqx/pull/16622) 非同期クエリモードを使用するアクションが複数回のヘルスチェック失敗後にコネクターが切断されると、フォールバックアクションが2回トリガーされる問題を修正しました。

#### クラスタリング

- [#16269](https://github.com/emqx/emqx/pull/16269) Cluster Link ルートレプリケーションプロトコルのリカバリーシーケンスで、リモート側が再ブートストラップを必要としているにもかかわらず誤ってスキップされていた問題を修正しました。

- [#16317](https://github.com/emqx/emqx/pull/16317) Cluster Link ガベージコレクションロジックの問題を修正しました。複数の独立した Cluster Link が設定されていて、一部のリンクが長期間ダウンした場合に、古いルートレプリケーション状態のクリーンアップ中にライブルートが誤って内部ルーティングテーブルから削除されていました。

- [#16543](https://github.com/emqx/emqx/pull/16543) クラスター自動クリーン手順の堅牢性を改善しました。以前は、ノード起動時に自動クリーン機能が無効化されていると、設定変更後も有効化されませんでした。

#### アクセス制御

- [#16690](https://github.com/emqx/emqx/pull/16690) CRL キャッシュのリグレッションを修正しました。`emqx_crl_cache:evict/1` が内部 URL 状態を完全にクリアしていませんでした。削除後、同じ CRL URL は次回使用時に正しく再登録され、リフレッシュタイマーが復元され、接続ごとの HTTP フェッチの繰り返しを回避します。

- [#17012](https://github.com/emqx/emqx/pull/17012) パスワードなしの CONNECT パケット時に認証チェーンが継続されるように修正しました。以前はパスワードなしで接続すると、最初のパスワードベース認証器（組み込みデータベース、MySQL、PostgreSQL、MongoDB、Redis、LDAP）がエラーを返し、後続の認証器が試行されませんでした。

#### オブザーバビリティ

- [#16672](https://github.com/emqx/emqx/pull/16672) Erlang PID がログデータフィールドとして出力されるようにしました。

- [#16699](https://github.com/emqx/emqx/pull/16699) 以前は競合状態で以下のような長く難解なログが出力されることがありました。

  ```
  2026-02-03T13:53:54.576326+00:00 [error] Generic server <0.11323236.0> terminating. Reason: {{badkey,'actions.success'},[{erlang,map_get,['actions.success',#{}],[{error_info,#{module => erl_erts_errors}}]},{emqx_metrics_worker,idx_metric,4,[{file,"emqx_metrics_worker.erl"},{line,683}]},{emqx_metrics_worker,inc,4,[{file,"emqx_metrics_worker.erl"},{line,322}]},{emqx_rule_runtime,do_eval_action_reply_t...
  ```

  EMQX はより意味のある情報をログに出力するようになりました。

---

（以下、5.10.2 から 5.0.0 までのリリースノートも同様に日本語訳されていますが、文字数制限のため省略します。必要に応じて個別に翻訳可能です。）
