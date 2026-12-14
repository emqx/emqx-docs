# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前に確認するためのものです。セキュリティ層ごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初回展開時、主要なトポロジー変更後、および定期的なセキュリティレビューの一環としてご利用ください。

## フェーズ1：インフラストラクチャとOS

- ノードが通常または攻撃的な接続負荷下で失敗しないように、オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの `LimitNOFILE` 設定を接続規模に合わせて引き上げてください。
- 長時間接続されるMQTTトラフィックに対して、TCPスタックとファイアウォールの設定を強化してください。具体的にはSYNフラッド保護、接続追跡容量、信頼できるインターフェースのみでのリスナー公開などを含みます。
- クライアントが実際に必要とするリスナーのみを公開してください。信頼できないネットワークでは、`8883` や `8084` のような暗号化リスナーを優先し、`1883` のような平文リスナーは内部または移行用ケースに限定してください。[Listener Configuration](../configuration/listener.md) および [Enable SSL/TLS Connection](../network/emqx-mqtt-tls.md) を参照してください。
- クラスター内で使用されるポートマッピングについては、セキュリティグループやファイアウォールルールでノード間ポートを制限してください。[Cluster Security](../cluster/security.md) を参照してください。
- ノードに複数のインターフェースがある場合は、Erlang分散トラフィックをプライベートネットワークインターフェースのみにバインドしてください。
- EMQXをロードバランサーやTCPプロキシの背後にデプロイする場合、実際のクライアントIPアドレスやクライアント証明書情報が必要なリスナーにのみ [Proxy Protocol](../cluster/lb.md) を有効にしてください。
- リスナーでProxy Protocolが有効な場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーのみに公開してください。EMQXでは `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせてこれを強制します。そうしないと、直接ポートに到達したクライアントが任意のpeer-certフィールドを持つPROXY v2フレームを作成し、任意のIDを偽装できます。
- WebSocketリスナー（`ws` または `wss`）が `x-forwarded-for` ヘッダーを書き換える信頼できるプロキシの背後にない場合は、`listeners.{type}.{name}.websocket.proxy_address_header = ""`（および `websocket.proxy_port_header = ""`）に設定し、IPベースの認可ルール、禁止クライアント、フラッピング検出、監査ログが実際のTCPピアアドレスを使用するようにしてください。ヘッダーが有効な場合、派生した送信元IPはクライアント提供であり、信頼できるプロキシがヘッダーを書き換えない限り保護されません。プロキシが受信ヘッダーに追記するだけでは保護されません。[Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners) を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを置き換え、すべてのメンバーで同じ高エントロピーのシークレットを使用してください。[Set Node Cookie](../cluster/security.md#set-node-cookie) を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、その他の秘密情報は厳格なファイル権限と安全なシークレット管理プロセスで保護してください。
- グローバル設定のシークレット型フィールドには可能な限り `file://` 参照を使用してください。たとえば、SSLキーのパスフレーズやコネクタのパスワードを `file:///path/to/secret` に設定すると、EMQXは起動時および設定リロード時にファイルから値を読み込みます。これにより、平文のシークレットが設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理に含まれなくなります。EMQX 6.2.4以降は、ネームスペース設定に直接シークレット値を入力し、それらを含むエクスポートされた設定を保護してください。[Load Secrets from a File](../configuration/secret-from-file.md) を参照してください。
- クラスタリングポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はノード間通信にTLSを有効にしてください。[Cluster Security](../cluster/security.md) を参照してください。
- ノード追加、ネットワーク移動、デプロイトポロジー変更後は、ファイアウォールルール、証明書、クラスター参加制御を再確認してください。

## フェーズ3：トランスポートセキュリティ

- トラフィックが信頼できないネットワークを越える場合は、本番MQTTリスナーにTLSを使用してください。[Network and TLS](../network/overview.md) を参照してください。
- 組織のセキュリティ基準に従い、レガシープロトコルバージョンや弱い暗号スイートを無効化し、ステージング環境で最終リスナー設定を検証してください。
- 信頼されたCAまたは社内PKIが発行した証明書を使用し、有効期限前にローテーションしてください。
- デバイスのIDをクライアント証明書で検証する場合は相互TLSを有効にしてください。このモデルではTLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。[X.509 Certificate Authentication](./authn/x509.md) を参照してください。
- ピア証明書のフィールドをMQTTのユーザー名やクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLSを強制してください（`verify = verify_peer`、`fail_if_no_peer_cert = true`）かつ管理するCAバンドルを使用してください。これがないと、クライアントは自己署名証明書を提示し、攻撃者が選んだCN/DNで任意のIDを偽装できます。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous` を設定してください。[Certificate Information Mapping](./authn/x509.md#certificate-information-mapping) を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../network/crl.md)や[OCSPスタップリング](../network/ocsp.md)の導入を検討してください。
- HTTP認証者、データベース、その他の統合先へのアウトバウンド接続にはTLSを有効にしてください。

## フェーズ4：クライアントアクセス制御とリソース保護

- 公開リスナーを公開する前に少なくとも1つの認証機構を設定してください。認証が有効でない場合、EMQXはすべてのクライアントの接続を許可します。[Authentication](./authn/authn.md) を参照してください。
- 共有ユーザー名、パスワード、証明書の代わりに、デバイス単位またはアプリケーション単位の認証情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースからのID値または認証機構で検証された値のみを使用してください。認証機構がクライアント提供フィールドを検証しない場合は、別途検証するか信頼できるソースの値を使用してください。[Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials) を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。たとえば、JWTの `clientid` クレームを検証する、証明書フィールドを [`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping) でマッピングする、HTTP認証者が不一致を拒否する、または認証機構を [Client-Info](./authn/cinfo.md) ルールと組み合わせるなどです。このバインドがないと：
  - 漏洩した認証情報で攻撃者が無制限にセッションを作成でき、長い[Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md)によりアイドル状態の永続セッションが蓄積され、ブローカーのメモリを枯渇させる恐れがあります。
  - 攻撃者が有効な認証情報を持ち、被害者のクライアントIDを知っている場合、被害者のセッションを乗っ取れます。MQTTはクライアントIDのみでセッションを識別・再開し、攻撃者が同じクライアントIDで接続するとEMQXは被害者を切断します。MQTT 5.0クライアントの場合、EMQXは理由コード `0x8E`（`Session taken over`）付きの `DISCONNECT` パケットを送信します。
  - `Clean Start = 0` の場合、攻撃者は被害者のセッションを再開し、その既存のサブスクリプションを引き継ぎます。EMQXはサブスクリプション作成時に認可を行い、再開時の継承サブスクリプションを再評価しません。攻撃者は自身の認可ルールで拒否されるメッセージを受信できます。

  クライアントIDを認証済みIDにバインドすることで、接続時にID不一致を認証機構が拒否し、この乗っ取りを防止します。この継承サブスクリプションのリスクはパブリッシュには影響しません。EMQXは各パブリッシュ操作を現在のIDに対して認可します。
- 認証機構がユーザー名を検証しない場合も同様にバインドしてください。たとえば、JWTクレームで `${username}` を検証するか、相互TLSを強制するリスナーで [`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping) を使用します。そうしないと、EMQXはクライアントが選択したユーザー名で認可ルールを評価する可能性があります。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPのチャージポイントID、GB/T 32960の車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを導出する場合があります。パスワードなどの秘密認証情報を含まないプロトコルメッセージの場合、信頼できるネットワークのみがゲートウェイリスナーに到達できるようにしてください。[Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities) を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合、元のフィールドが検証済みである場合に限り抽出属性を使用してください。信頼できるJWT発行者やHTTP認証サービスが検証済みIDに基づいて設定または検証した属性も使用できます。EMQXは認証前に `mqtt.client_attrs_init` で設定された属性をクライアント提供フィールドから抽出します。[Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes) を参照してください。
- X.509、JWT、SCRAM、パスワード認証（安全なデータベースバックエンド）など、信頼モデルに合った認証機構を選択してください。
- パスワード認証を使用する場合は、平文の秘密ではなくソルト付きパスワードハッシュを保存し、`bcrypt` や `pbkdf2` のような強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには、認証と認可に必要なデータの読み取り専用アクセス権を付与してください。EMQXはこのデータを読み取るだけです。SQLバックエンドはプリペアドステートメントで `SELECT` を実行し、MongoDBバックエンドは `find` クエリを発行し、Redis認証・認可用の `cmd` はそれぞれ `HGET` と `HMGET` または `HMGET` と `HGETALL` のみを受け付けます。書き込みや管理権限があると、攻撃者が認証情報を取得した場合や誤ったカスタムクエリにより認証データや認可ルールを変更される恐れがあります。テーブル作成やレコード管理には別の管理用アカウントを使用してください。[Authentication](./authn/authn.md) と [Authorization](./authz/authz.md) を参照してください。
- トピック権限は可能な限り狭く定義し、ワイルドカードの使用は慎重に見直してください。[Authorization](./authz/authz.md) を参照してください。
- ACLトピックテンプレート内で `${clientid}`、`${username}`、`${client_attrs.X}` を使用する場合（[Authorization Placeholders](./authz/authz.md#authorization-placeholders) 参照）、それらのID値にMQTTトピックのワイルドカード（`+`、`#`）やトピック区切り文字（`/`）が含まれないように検証してください。検証されていないIDが `clients/${clientid}/data` のようなテンプレートに代入されると、クライアントIDが `+` の場合はすべての他クライアントのサブトピックへのアクセスを許可するワイルドカードパターンに展開され、`tenantA/+` や `/` を含む場合は割り当てられたサブツリーから逸脱します。上流で厳格なID形式を強制してください。たとえば、[Client-Info](./authn/cinfo.md) ルール、JWTクレームパターン、HTTP認証者での拒否などです。ACLに頼って不正な代入を検出するのではなく、接続を拒否してください。
- リスナーのマウントポイントに使用されるクライアント由来の値を検証してください。[Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint) を参照してください。マウントポイントで `${client_attrs.tns}` を使用してテナントを分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true` を設定し、管理者が作成したネームスペースのクライアントのみを受け入れてください。[Create a Namespace](../multi-tenancy/create-namespace.md) を参照してください。
- 各 [Republishアクション](../../develop/data-integration/rule-get-started.md#add-republish-action) のトピックテンプレートを見直してください。EMQXはメッセージを再パブリッシュする際に元のパブリッシャーの権限をチェックしません。テンプレートに `${payload.target}` のようなクライアント制御値が含まれる場合、ルールをトリガーしたクライアントがターゲットトピックに影響を与えられます。アクションはクライアントが直接パブリッシュできないトピックにパブリッシュ可能です。固定のターゲットトピックまたは固定トピックプレフィックスを使用し、ペイロードからターゲットトピックを取得しないでください。
- アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使用しないでください（認証や認可で値が制御されている場合を除く）。代わりにリクエストボディで値を送信してください。これはHTTP [認証者](./authn/http.md)、HTTP [認可者](./authz/http.md)、および [HTTPアクション](../../develop/data-integration/data-bridge-webhook.md) に適用されます。パス内の値はHTTPサーバーやリバースプロキシが選択するリソースを変更できます。
  - HTTP認証者：認証判断前にリクエストを送信します。クライアントID、ユーザー名、パスワード、未検証フィールド由来のクライアント属性などのクライアント提供値は、他の機構で検証されていない限り信頼しないでください。
  - HTTP認可者：`${topic}` はクライアント由来でまだ認可されていません。`${clientid}` と `${username}` は認証者が認証済みIDにバインドした場合のみ制御されます。クライアントIDとユーザー名のバインドに関する上記の2つの推奨を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどのメッセージデータはパブリッシュクライアント由来です。URLのクエリ文字列およびパスにも適用されます。認可が信頼できるパブリッシャーにソーストピックを制限している場合や、ルールが値を厳密なパターンでチェックする `WHERE` 条件などで事前検証する場合のみ、このようなプレースホルダーを使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなどの外部サービスへのアウトバウンドリクエスト設計時は、各シークレットをEMQXが機密情報として認識するフィールドまたはヘッダーに含めてください。これにより、関連ログ、トレース、設定APIレスポンスなどで値が `******` にマスクされます。マスクはフィールド名やヘッダー名で制御されます。HTTPヘッダー内の認証情報には標準の `Authorization`（または `Proxy-Authorization`）ヘッダーを使用してください。EMQXは常にこれらをマスクします。その他の設定フィールドのシークレットには、`password`、`token`、`secret`、`secret_key`、`jwt` などの認識された機密キー名を付けてください。`x-custom-secret` のような非標準カスタムヘッダーや慣例外のフィールド名は認識されず、`debug` レベルのログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールを削除または調整してください。
- ファイルベースのACLでは、適切な場合はデフォルト拒否の姿勢を採用してください。たとえば、ルールの末尾に `{deny, all}` を付け、`authorization.no_match = deny` を設定します。[Use ACL File](./authz/file.md) を参照してください。
- 信頼できないまたはパブリックネットワークに公開されたブローカーでは、`authorization.deny_action = disconnect`（デフォルトは `ignore`）の設定を検討してください。クライアントが認可されていないトピックへのパブリッシュやサブスクライブを試みた場合、EMQXは接続を切断します。これにより、[フラッピング検出](./flapping-detect.md) と組み合わせて、繰り返し再接続して認可拒否を引き起こすクライアントを自動的に禁止できます。`deny_action` はグローバル設定であり、拒否された操作を試みる正当なクライアントも切断されます。クライアントが通常、認可されたトピックのみでパブリッシュ・サブスクライブする場合に適用してください。フラッピング検出の閾値は通常の再接続ラッシュ時にクライアントが禁止されないよう調整してください。[Authorization](./authz/authz.md) を参照してください。
- 認可キャッシュ設定と認可者の順序を見直し、ポリシー変更が期待通りに反映されるようにしてください。
- 不正または悪意のあるクライアントの影響を軽減するため、MQTTリソース使用を制限してください。パケットサイズ、トピックレベル、サブスクリプション数、インフライトウィンドウ、キューイングメッセージ数などの制限を見直してください。[MQTT Configuration](../configuration/mqtt.md) を参照してください。
- 必要に応じてリスナーレベルでレート制御を適用し、接続やパブリッシュのバーストを制限してください。[Rate Limiter Configuration](../configuration/limiter.md) を参照してください。
- 必要に応じて [Banned Clients](./blacklist.md) と [Flapping Detect](./flapping-detect.md) を使用して悪質または不安定なクライアントを制御してください。
- [Message Queue](../../develop/message-queue/message-queue-concept.md) または [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) が有効な場合、`$queue/` と `$stream/` ネームスペース（非推奨の `$q/` と `$s/` プレフィックスを含む）に対して別個の認可ルールを定義してください。EMQXは完全なプレフィックス付きサブスクリプショントピックフィルターを認可し、`$queue/<name>/` や `$stream/<name>/` の後の `<topic_filter>` 部分を個別に認可しません。`#` や `+/#` のルールは `$` で始まるフィルターにはマッチしません。自動作成が有効な場合、この `<topic_filter>` 部分を制限してください。これは新しいキューやストリームが受信・保存するパブリッシュメッセージを決定します。[Message Queue Security Considerations](../../develop/message-queue/message-queue-concept.md#security-considerations) および [MQTT Streams Security Considerations](../../develop/mqtt-stream/mqtt-stream-concept.md#security-considerations) を参照してください。
- Cluster Linkingが有効な場合、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/` 制御ネームスペースを専用のCluster LinkingクライアントIDに制限し、それ以外は拒否してください。[Secure Cluster Linking](../../develop/cluster-linking/security.md) を参照してください。

## フェーズ5：管理と保守

- 本番利用前にデフォルトのダッシュボードパスワードを変更し、管理アクセス権を持つユーザーを見直してください。[System](../dashboard/system.md) を参照してください。
- ダッシュボードは信頼できるネットワークのみに配置してください。管理者アクセスにはHTTPSを推奨し、可能な限りダッシュボードリスナーをlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。[Dashboard Configuration](../configuration/dashboard.md) を参照してください。
- ルールエンジンのSSRFポリシーを有効にしてください。委任管理者がルールエンジンリソースを作成・変更できる場合や、すべてのコネクタータイプのアウトバウンドトラフィックを制限する必要がある場合は、ホストレベルのイグレス制御も追加してください。[SSRF mitigation in Cluster Security](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。
- 管理APIを公開する場合は、ダッシュボードの資格情報ではなくAPIキーを使用し、必要最小限のロールを付与し、可能な限り有効期限を設定してください。[REST API](../api.md) および [System](../dashboard/system.md#api-key) を参照してください。
- EMQX Enterpriseを使用している場合は、管理ユーザー向けに[シングルサインオン（SSO）](../dashboard/sso.md) の導入を検討し、IDプロバイダーで多要素認証（MFA）が利用可能なら強制してください。
- 定期的なバックアップをスケジュールし、復元手順をリハーサルしてください。証明書やACLファイルがEMQXデータディレクトリ外に保存されている場合は別途バックアップが必要です。[Backup and Restore](../backup-restore.md) を参照してください。
- 監査ログが利用可能な場合は有効にし、ログやメトリクスを可観測性スタックに集約して異常検知やインシデント対応に活用してください。[Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md) を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後にこのチェックリストを再実行してください。
- 匿名クライアントの拒否、無効証明書によるTLSハンドシェイク失敗、許可されていないトピックへのパブリッシュやサブスクライブの拒否など、想定される失敗モードを本番切り替え前に検証してください。
