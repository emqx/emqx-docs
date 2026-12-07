# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前に確認するためのものです。セキュリティ層ごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初回展開時、大規模なトポロジー変更後、および定期的なセキュリティレビューの際にご利用ください。

## フェーズ1：インフラストラクチャとOS

- ノードが通常または悪意のある接続負荷下で失敗しないように、オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの `LimitNOFILE` 設定を接続規模に合わせて引き上げてください。
- SYNフラッド保護、接続トラッキング容量、信頼できるインターフェースのみでのリスナー公開など、長時間接続されるMQTTトラフィック向けにTCPスタックとファイアウォールの設定を強化してください。
- クライアントが実際に必要とするリスナーのみを公開してください。信頼できないネットワークでは、`8883` や `8084` のような暗号化リスナーを優先し、`1883` のような平文リスナーは内部または一時的な用途に制限してください。[Listener Configuration](../configuration/listener.md) および [Enable SSL/TLS Connection](../network/emqx-mqtt-tls.md) を参照してください。
- クラスター内部で使用されるポートマッピングについては、セキュリティグループやファイアウォールルールでノード間ポートを制限してください。[Cluster Security](../cluster/security.md) を参照してください。
- ノードに複数のインターフェースがある場合、Erlang分散トラフィックはプライベートネットワークインターフェースのみにバインドしてください。
- EMQXをロードバランサーやTCPプロキシの背後にデプロイする場合、実際のクライアントIPアドレスやクライアント証明書情報が必要なリスナーのみで [Proxy Protocol](../cluster/lb.md) を有効にしてください。
- リスナーでProxy Protocolを有効にした場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーにのみ公開してください。EMQXでは `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせて強制します。これを怠ると、ポートに直接到達したクライアントが任意のpeer-certフィールドを持つPROXY v2フレームを偽造し、任意のIDをなりすますことが可能です。
- WebSocketリスナー（`ws` または `wss`）が `x-forwarded-for` ヘッダーを書き換える信頼できるプロキシの背後にない場合、`listeners.{type}.{name}.websocket.proxy_address_header = ""`（および `websocket.proxy_port_header = ""`）を設定し、IPベースの認可ルール、禁止クライアント、フラッピング検出、監査ログが実際のTCPピアアドレスを使用するようにしてください。ヘッダーが有効な場合、派生元のIPはクライアントが提供したものであり、信頼できるプロキシがヘッダーを書き換えない限り保護されません。プロキシがヘッダーに追記するだけでは保護されません。[Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners) を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを置き換え、すべてのメンバーで同じ高エントロピーのシークレットを使用してください。[Set Node Cookie](../cluster/security.md#set-node-cookie) を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、その他の秘密情報は厳格なファイル権限と安全なシークレット管理プロセスで保護してください。
- グローバル設定のシークレット型フィールドには可能な限り `file://` 参照を使用してください。例えば、SSLキーのパスフレーズやコネクタのパスワードを `file:///path/to/secret` に設定すると、EMQXは起動時および設定リロード時にファイルから値を読み込みます。これにより、平文のシークレットが設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理から排除されます。EMQX 6.1.6以降、ネームスペース設定に直接シークレット値を入力し、それらを含むエクスポート設定を保護してください。[Load Secrets from a File](../configuration/secret-from-file.md) を参照してください。
- クラスタリングポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はノード間通信にTLSを有効にしてください。[Cluster Security](../cluster/security.md) を参照してください。
- ノード追加、ネットワーク移動、デプロイトポロジー変更後はファイアウォールルール、証明書、クラスター参加制御を再確認してください。

## フェーズ3：トランスポートセキュリティ

- トラフィックが信頼できないネットワークを越える場合は、本番MQTTリスナーにTLSを使用してください。[Network and TLS](../network/overview.md) を参照してください。
- 組織のセキュリティ基準に従い、レガシープロトコルバージョンや弱い暗号スイートは無効化し、ステージング環境で最終的なリスナー設定を検証してください。
- 信頼されたCAまたは内部PKIが発行した証明書を使用し、有効期限前にローテーションしてください。
- クライアント証明書によるデバイス認証が必要な場合は相互TLSを有効にしてください。このモデルではTLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。[X.509 Certificate Authentication](./authn/x509.md) を参照してください。
- ピア証明書のフィールドをMQTTのユーザー名やクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLSを強制してください（`verify = verify_peer`、`fail_if_no_peer_cert = true`）かつ管理するCAバンドルを使用してください。これを怠ると、クライアントは攻撃者が選んだCN/DNを持つ自己署名証明書を提示して任意のIDをなりすますことが可能です。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous` を設定してください。[Certificate Information Mapping](./authn/x509.md#certificate-information-mapping) を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../network/crl.md) または [OCSPスタップリング](../network/ocsp.md) の導入を検討してください。
- HTTP認証、データベース、その他の統合先へのアウトバウンド接続にはTLSを有効にしてください。

## フェーズ4：クライアントアクセス制御とリソース保護

- パブリックリスナーを公開する前に少なくとも1つの認証機構を設定してください。認証が有効でない場合、EMQXはすべてのクライアントの接続を許可します。[Authentication](./authn/authn.md) を参照してください。
- 共有のユーザー名、パスワード、証明書ではなく、デバイス単位またはアプリケーション単位の認証情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースからのID値または認証機構で検証された値のみを使用してください。認証機構がクライアント提供フィールドを検証しない場合は、別途検証するか信頼できるソースからの値を使用してください。[Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials) を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。例えば、JWTの `clientid` クレーム検証、証明書フィールドの [`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping) マッピング、HTTP認証機構による不一致拒否、または認証機構と [Client-Info](./authn/cinfo.md) ルールの組み合わせなどです。バインドしない場合：
  - 資格情報漏洩により攻撃者が無制限にセッションを作成し、長い [Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md) でアイドル状態の永続セッションが蓄積し、ブローカーのメモリを枯渇させる恐れがあります。
  - 攻撃者が有効な資格情報を持ち、被害者のクライアントIDを知っている場合、被害者のセッションを乗っ取れます。MQTTはクライアントIDのみでセッションを識別・再開するため、攻撃者が同じクライアントIDで接続するとEMQXは被害者を切断します。MQTT 5.0クライアントでは、EMQXは理由コード `0x8E`（`Session taken over`）付きの `DISCONNECT` パケットを送信します。
  - `Clean Start = 0` の場合、攻撃者は被害者のセッションを再開し、既存のサブスクリプションを継承します。EMQXはサブスクリプション作成時に認可を行い、再開時のIDに対して継承されたサブスクリプションを再評価しません。そのため攻撃者は自身の認可ルールで拒否されるメッセージも受信可能です。

  クライアントIDを認証済みIDにバインドすることで、接続時に認証機構がID不一致を拒否し、乗っ取りを防止します。この継承サブスクリプションのリスクはパブリッシュには影響しません。EMQXはパブリッシュごとに現在のIDで認可を行うためです。
- 認証機構がユーザー名を検証しない場合も同様にバインドしてください。例えば、JWTクレームによる `${username}` チェックや、相互TLSを強制するリスナーでの [`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping) などです。そうしないと、EMQXはクライアントが選択したユーザー名で認可ルールを評価する可能性があります。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPのチャージポイントID、GB/T 32960の車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを派生させることがあります。パスワードなどの秘密認証情報を含まないプロトコルメッセージの場合、信頼できるネットワークからのみゲートウェイリスナーにアクセスを許可してください。[Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities) を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合、属性の元となるフィールドが検証済みである場合に限り使用してください。信頼できるJWT発行者やHTTP認証サービスが検証済みIDに基づき設定または検証した属性も使用可能です。EMQXは `mqtt.client_attrs_init` で設定された属性を認証前にクライアント提供フィールドから抽出します。[Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes) を参照してください。
- X.509、JWT、SCRAM、または安全なデータベースをバックエンドとするパスワード認証など、信頼モデルに合った認証機構を選択してください。
- パスワード認証を使用する場合は、平文の秘密ではなくソルト付きパスワードハッシュを保存し、`bcrypt` や `pbkdf2` のような強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには、認証と認可に必要なデータの読み取り権限のみを付与してください。EMQXはこれらのデータを読み取るだけです。SQLバックエンドはプリペアドステートメントで `SELECT` を実行し、MongoDBバックエンドは `find` クエリを発行し、Redis認証・認可用の `cmd` はそれぞれ `HGET` と `HMGET` または `HMGET` と `HGETALL` のみを受け付けます。書き込みや管理権限がある場合、攻撃者が資格情報を入手したり誤ったカスタムクエリが実行されると認証データや認可ルールが変更される恐れがあります。テーブル作成やレコード管理は別の管理用アカウントで行ってください。[Authentication](./authn/authn.md) および [Authorization](./authz/authz.md) を参照してください。
- トピック権限はできるだけ狭く定義し、ワイルドカードの使用は慎重に見直してください。[Authorization](./authz/authz.md) を参照してください。
- ACLトピックテンプレート内で `${clientid}`、`${username}`、`${client_attrs.X}` を使用する場合（[Authorization Placeholders](./authz/authz.md#authorization-placeholders) 参照）、MQTTトピックのワイルドカード（`+`、`#`）やトピック区切り文字（`/`）を含まないようにID値を検証してください。未検証のIDが `clients/${clientid}/data` のようなテンプレートに代入され、クライアントIDが `+` の場合はすべての他クライアントのサブトピックにアクセス可能になるなど、ワイルドカードパターンに展開されてしまいます。また、`tenantA/+` や `/` を含む値は割り当てられたサブツリーから逸脱します。上流で厳格なID形式を強制し、[Client-Info](./authn/cinfo.md) ルール、JWTクレームパターン、HTTP認証機構での拒否などで対応してください。ACLに頼らず、接続を拒否することが望ましいです。
- リスナーのマウントポイントでクライアント由来の値を使用する場合は検証してください。[Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint) を参照してください。マウントポイントに `${client_attrs.tns}` を使ってテナントを分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true` を設定し、管理者が作成したネームスペースのみを受け入れてください。[Create a Namespace](../multi-tenancy/create-namespace.md) を参照してください。
- 各 [Republishアクション](../../develop/data-integration/rule-get-started.md#add-republish-action) のトピックテンプレートを見直してください。EMQXはメッセージを再パブリッシュする際、元のパブリッシャーの権限をチェックしません。テンプレートに `${payload.target}` のようなクライアント制御値を使うと、ルールをトリガーしたクライアントが対象トピックに影響を与え、直接パブリッシュできないトピックに送信可能になります。固定のターゲットトピックまたは固定のトピックプレフィックスを使用し、ペイロードからターゲットトピックを取得しないでください。
- 認証や認可で値を制御していない限り、アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使用しないでください。値はリクエストボディで送信してください。これはHTTP [authenticator](./authn/http.md)、HTTP [authorizer](./authz/http.md)、および [HTTPアクション](../../develop/data-integration/data-bridge-webhook.md)に該当します。パス内の値はHTTPサーバーやリバースプロキシが選択するリソースを変更できます。
  - HTTP認証機構：認証決定前にリクエストを送信するため、クライアントID、ユーザー名、パスワード、未検証のクライアント属性などのクライアント提供値は信頼できないものとして扱ってください。
  - HTTP認可機構：`${topic}` はクライアント由来でまだ認可されていません。`${clientid}` と `${username}` は認証機構が認証済みIDにバインドした場合のみ制御されます。クライアントIDとユーザー名のバインドに関する上記の2つの推奨事項を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどのメッセージデータはパブリッシュクライアント由来です。URLのクエリ文字列やパスも含みます。認可が信頼できるパブリッシャーにソーストピックを限定している場合や、ルールが厳格なパターンで値を検査する（例：`WHERE` 条件）場合のみ使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなど外部サービスへのアウトバウンドリクエストを設計する際は、各シークレットをEMQXが機密として認識するフィールドやヘッダーに含めてください。これにより、関連ログ、トレース、設定APIレスポンスのマスキング処理で値が `******` に置き換えられます。マスキングはフィールド名やヘッダー名に依存します。HTTPヘッダーに配置する資格情報は標準の `Authorization`（または `Proxy-Authorization`）ヘッダーを使用してください。EMQXは常にこれらをマスクします。その他の設定フィールドのシークレットは、`password`、`token`、`secret`、`secret_key`、`jwt` など認識される機密キーで命名してください。`x-custom-secret` のような非標準カスタムヘッダーや慣習外のフィールド名は認識されず、`debug` レベルのログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールを削除または調整してください。
- ファイルベースのACLでは、適切な場合はデフォルト拒否の姿勢を採用してください。例えば、ルールの末尾に `{deny, all}` を付け、`authorization.no_match = deny` を設定します。[Use ACL File](./authz/file.md) を参照してください。
- 信頼できないまたはパブリックネットワークに公開するブローカーでは、`authorization.deny_action = disconnect`（デフォルトは `ignore`）の設定を検討してください。クライアントが認可されていないトピックにパブリッシュやサブスクライブを試みると、EMQXは接続を切断します。これにより、[フラッピング検出](./flapping-detect.md) と組み合わせて、繰り返し再接続して認可拒否を引き起こすクライアントを自動的に禁止できます。`deny_action` はグローバル設定であり、許可されたトピック以外の操作を試みる正当なクライアントも切断されます。クライアントが通常は認可されたトピックのみを使用する場合に適用し、フラッピング検出の閾値を調整して正常な再接続の嵐で禁止されないようにしてください。[Authorization](./authz/authz.md) を参照してください。
- 認可キャッシュ設定と認可機構の順序を見直し、ポリシー変更が期待通りに反映されるようにしてください。
- 不正または悪意のあるクライアントの影響を軽減するため、MQTTリソース使用量を制限してください。パケットサイズ、トピックレベル数、サブスクリプション数、インフライトウィンドウ、キューイングされたメッセージ数などの制限を見直してください。[MQTT Configuration](../configuration/mqtt.md) を参照してください。
- 必要に応じてリスナー単位のレート制御を適用し、接続やパブリッシュのバーストを制限してください。[Rate Limiter Configuration](../configuration/limiter.md) を参照してください。
- 悪質または不安定なクライアントを抑制するために、[Banned Clients](./blacklist.md) と [Flapping Detect](./flapping-detect.md) を活用してください。
- [Message Queue](../../develop/message-queue/message-queue-concept.md) または [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) を有効にしている場合は、`$queue/` と `$stream/` ネームスペース（廃止予定の `$q/` と `$s/` プレフィックスも含む）に対して別個の認可ルールを定義してください。EMQXはプレフィックス付きのサブスクリプショントピックフィルター全体を認可し、`$queue/<name>/` や `$stream/<name>/` の後の `<topic_filter>` 部分は個別に認可しません。`#` や `+/#` のルールは `$` で始まるフィルターにはマッチしません。自動作成が有効な場合、この `<topic_filter>` 部分を制限してください。これは新しいキューやストリームが受信・保存するメッセージを決定するためです。[Message Queue Security Considerations](../../develop/message-queue/message-queue-concept.md#security-considerations) および [MQTT Streams Security Considerations](../../develop/mqtt-stream/mqtt-stream-concept.md#security-considerations) を参照してください。
- Cluster Linkingを有効にしている場合、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/` 制御ネームスペースは専用のCluster LinkingクライアントIDに制限し、その他は拒否してください。[Secure Cluster Linking](../../develop/cluster-linking/security.md) を参照してください。

## フェーズ5：管理とメンテナンス

- 本番利用前にデフォルトのダッシュボードパスワードを変更し、管理者アクセス権を見直してください。[System](../dashboard/system.md) を参照してください。
- ダッシュボードは信頼できるネットワーク内に限定してください。管理者アクセスにはHTTPSを推奨し、可能な場合はダッシュボードリスナーをlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。[Dashboard Configuration](../configuration/dashboard.md) を参照してください。
- **Management** -> **Cluster Settings** -> **Rule Engine Security** でSSRF保護を有効にし、コネクター設定のテスト、作成、更新時にHTTPおよびMQTTコネクターのターゲットを検証してください。EMQX 6.0.4以降、このポリシーは他のコネクタータイプやランタイム接続には適用されません。委任管理者がルールエンジンリソースを作成・変更できる場合や完全なアウトバウンドネットワーク境界が必要な場合はホストレベルのイグレス制御を追加してください。[Rule Engine Security](../dashboard/cluster_settings.md#rule-engine-security) および [Mitigate SSRF with Rule Engine Policy and Firewall Rules](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。
- 管理APIを公開する場合は、ダッシュボード資格情報ではなくAPIキーを使用し、必要最小限のロールを付与し、可能な限り有効期限を設定してください。[REST API](../api.md) および [System](../dashboard/system.md#api-key) を参照してください。
- EMQX Enterpriseを使用している場合は、管理ユーザー向けに[シングルサインオン（SSO）](../dashboard/sso.md) の導入を検討し、利用可能な場合はIDプロバイダーで多要素認証（MFA）を強制してください。
- 定期的なバックアップをスケジュールし、復元手順のリハーサルを行ってください。証明書やACLファイルがEMQXデータディレクトリ外に保存されている場合は別途バックアップが必要です。[Backup and Restore](../backup-restore.md) を参照してください。
- 監査ログを有効にし、ログやメトリクスを可観測性スタックに集約して異常検知やインシデント対応に活用してください。[Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md) を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後は、このチェックリストを再実行してください。
- 匿名クライアントの拒否、無効証明書によるTLSハンドシェイク失敗、許可されていないトピックへのパブリッシュやサブスクライブの拒否など、想定される失敗モードを本番切り替え前に検証してください。
