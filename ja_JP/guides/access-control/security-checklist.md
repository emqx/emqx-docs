# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前に確認するためのものです。セキュリティ層ごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初回展開時、主要なトポロジー変更後、および定期的なセキュリティレビューの際にご利用ください。

## フェーズ1：インフラストラクチャとOS

- オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの `LimitNOFILE` 設定を、接続規模に合わせて引き上げ、ノードが通常または悪意のある接続負荷下で失敗しないようにします。
- 長時間維持されるMQTTトラフィック向けにTCPスタックとファイアウォールの設定を強化します。SYNフラッド保護、接続追跡容量、信頼できるインターフェースのみでのリスナー公開を含みます。
- クライアントが実際に必要とするリスナーのみを公開します。信頼できないネットワークでは、`8883` や `8084` のような暗号化されたリスナーを優先し、`1883` のような平文リスナーは内部または移行用ケースに制限してください。詳細は [Listener Configuration](../configuration/listener.md) と [Enable SSL/TLS Connection](../network/emqx-mqtt-tls.md) を参照してください。
- クラスター内で使用されるポートマッピングについては、セキュリティグループやファイアウォールルールでノード間ポートを制限します。詳細は [Cluster Security](../cluster/security.md) を参照してください。
- ノードに複数のインターフェースがある場合、Erlang分散トラフィックはプライベートネットワークインターフェースのみにバインドします。
- ロードバランサーやTCPプロキシの背後にEMQXをデプロイする場合、実際のクライアントIPアドレスやクライアント証明書情報が必要なリスナーのみで [Proxy Protocol](../cluster/lb.md) を有効にします。
- リスナーでProxy Protocolが有効な場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーのみに公開します。EMQXでは `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせてこれを強制します。そうしないと、ポートに直接アクセスしたクライアントが任意のpeer-certフィールドを持つPROXY v2フレームを偽造し、任意のIDをなりすます可能性があります。
- EMQX 6.3.0以降では、WebSocketリスナー（`ws` または `wss`）が信頼されたプロキシから転送ヘッダーを上書きしてクライアントアドレスやポートを取得する必要がない限り、`proxy_address_header` と `proxy_port_header` は空のデフォルトのままにしてください。
- これらのオプションは適切なパスで設定します：
  - MQTTリスナー：`listeners.{type}.{name}.websocket`
  - OCPPおよびNATSゲートウェイリスナー：`gateway.<gateway-name>.listeners.{type}.{name}.websocket`
- クライアントがリスナーに直接アクセスできる場合、任意の設定済みヘッダーを送信可能です。これらのヘッダーは、プロキシがクライアント送信値を上書きする場合のみ信頼してください。値の追加はなりすましを防ぎません。ヘッダーが存在しないか無効な場合、EMQXは対応するTCPピアアドレスまたはポートを使用します。詳細は [Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners) を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを置き換え、すべてのメンバーで同じ高エントロピーのシークレットを使用します。詳細は [Set Node Cookie](../cluster/security.md#set-node-cookie) を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、およびその他の秘密情報は厳格なファイル権限と安全なシークレット管理プロセスで保護します。
- グローバル設定のシークレット型フィールドには可能な限り `file://` 参照を使用します。例えば、SSLキーのパスフレーズやコネクターパスワードを `file:///path/to/secret` に設定し、EMQXが起動時および設定リロード時にファイルから値を読み取るようにします。これにより平文の秘密情報が設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理から排除されます。EMQX 6.3.4以降は、ネームスペース設定に直接シークレット値を入力し、それらの値を含むエクスポート設定を保護できます。詳細は [Load Secrets from a File](../configuration/secret-from-file.md) を参照してください。
- クラスタリングポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はノード間通信にTLSを有効にします。詳細は [Cluster Security](../cluster/security.md) を参照してください。
- ノード追加、ネットワーク移動、デプロイトポロジー変更後はファイアウォールルール、証明書、クラスター参加制御を再確認してください。

## フェーズ3：トランスポートセキュリティ

- 本番MQTTリスナーでは、トラフィックが信頼できないネットワークを越える場合はTLSを使用してください。詳細は [Network and TLS](../network/overview.md) を参照してください。
- 組織のセキュリティ基準に従い、レガシープロトコルバージョンや弱い暗号スイートは無効化し、最終的なリスナー設定をステージング環境で検証してください。
- 信頼されたCAまたは内部PKIによる証明書を使用し、有効期限前にローテーションしてください。
- デバイスのIDをクライアント証明書で検証する場合は相互TLSを有効にします。このモデルではTLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。詳細は [X.509 Certificate Authentication](./authn/x509.md) を参照してください。
- ピア証明書のフィールドをMQTTのユーザー名やクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLS（`verify = verify_peer`、`fail_if_no_peer_cert = true`）をCAバンドル付きで強制してください。これがないと、クライアントは攻撃者が選んだCN/DNを持つ自己署名証明書を提示して任意のIDをなりすますことが可能です。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous` を設定してください。詳細は [Certificate Information Mapping](./authn/x509.md#certificate-information-mapping) を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../network/crl.md) または [OCSPスタップリング](../network/ocsp.md) の利用を検討してください。
- HTTP認証サービス、データベース、その他の統合先へのアウトバウンド接続にはTLSを有効にしてください。

## フェーズ4：クライアントアクセス制御とリソース保護

- 公開リスナーを公開する前に少なくとも1つの認証機構を設定してください。認証が有効でない場合、EMQXはすべてのクライアントの接続を許可します。詳細は [Authentication](./authn/authn.md) を参照してください。
- 共有ユーザー名、パスワード、証明書ではなく、デバイス単位またはアプリケーション単位の資格情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースからのID値または認証機構で検証された値のみを使用してください。認証機構がクライアント提供フィールドを検証しない場合は、別途検証するか信頼できるソースの値を使用してください。詳細は [Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials) を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。例えば、JWTの `clientid` クレームを検証したり、証明書フィールドを [`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping) でマッピングしたり、HTTP認証機構が不一致を拒否したり、認証機構を [Client-Info](./authn/cinfo.md) ルールと組み合わせたりします。これをしないと：
  - 資格情報が漏洩した場合、攻撃者は長い [Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md) を持つランダムなクライアントIDで無制限にセッションを作成でき、アイドル状態のパーシステントセッションが蓄積されてブローカーのメモリが枯渇します。
  - 攻撃者が有効な資格情報を持ち、被害者のクライアントIDを知っている場合、被害者のセッションを乗っ取れます。MQTTはクライアントIDのみでセッションを識別・再開します。攻撃者が同じクライアントIDで接続すると、EMQXは被害者を切断します。MQTT 5.0クライアントでは、理由コード `0x8E`（`Session taken over`）付きの `DISCONNECT` パケットを送信します。
  - `Clean Start = 0` の場合、攻撃者は被害者のセッションを再開し既存のサブスクリプションを継承します。EMQXはサブスクリプション作成時に認可し、継承されたサブスクリプションを再評価しません。攻撃者は自身の認可ルールで拒否されるメッセージを受信可能になります。

  クライアントIDを認証済みIDにバインドすると、接続時に認証機構がID不一致を拒否し、この乗っ取りを防止します。この継承サブスクリプションのリスクはパブリッシュには影響しません。EMQXは各パブリッシュ操作を現在のIDで認可します。
- 認証機構がユーザー名を検証しない場合も同様にバインドしてください。例えば、JWTクレームで `${username}` を検証したり、相互TLSを強制するリスナーで [`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping) を使用したりします。そうしないと、EMQXはクライアントが選択したユーザー名で認可ルールを評価する可能性があります。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPのチャージポイントID、GB/T 32960の車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを導出する場合があります。プロトコルメッセージにパスワードなどの秘密資格情報が含まれない場合は、信頼できるネットワークのみがゲートウェイリスナーにアクセスできるようにしてください。詳細は [Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities) を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合、属性の元となるフィールドが検証済みである場合に限り使用してください。信頼できるJWT発行者やHTTP認証サービスが検証済みのIDに基づいて設定または検証した属性も使用可能です。EMQXは `mqtt.client_attrs_init` で設定された属性を認証前にクライアント提供フィールドから抽出します。詳細は [Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes) を参照してください。
- X.509、JWT、SCRAM、または安全なデータベースに裏付けられたパスワード認証など、信頼モデルに合った認証機構を選択してください。
- パスワード認証を使用する場合は、平文ではなくソルト付きパスワードハッシュを保存し、`bcrypt` や `pbkdf2` のような強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには、認証と認可に必要なデータへの読み取り専用アクセスのみを付与してください。EMQXはこのデータを読み取るだけです：SQLバックエンドはプリペアドステートメントで `SELECT` 文を実行し、MongoDBバックエンドは `find` クエリを発行し、Redis認証・認可用の `cmd` はそれぞれ `HGET` と `HMGET`、または `HMGET` と `HGETALL` のみを受け付けます。アカウントに書き込みや管理権限があると、攻撃者が資格情報を取得した場合や誤ったカスタムクエリにより認証データや認可ルールが変更される恐れがあります。テーブル作成やレコード管理には別の管理アカウントを使用してください。詳細は [Authentication](./authn/authn.md) と [Authorization](./authz/authz.md) を参照してください。
- トピック権限は可能な限り狭く定義し、ワイルドカードの使用は慎重にレビューしてください。詳細は [Authorization](./authz/authz.md) を参照してください。
- 認可トピックテンプレート内で `${clientid}`、`${username}`、`${client_attrs.X}` を使用する場合、補間値にこれらの文字を含める必要がない限り、`authorization.topic_template_allow.plus`、`authorization.topic_template_allow.hash`、`authorization.topic_template_allow.slash` を `false` に設定してください。EMQX 6.3.0以降のデフォルト設定で、クライアント由来の値にMQTTトピックワイルドカード（`+`、`#`）やトピック区切り文字（`/`）が含まれても、ルールがマッチするトピックフィルターの範囲が広がるのを防ぎます。例えば、クライアントIDに `+` や `tenantA/+` を `clients/${clientid}/data` に補間すると、クライアントの割り当てトピックサブツリー外へのアクセスを許可してしまう可能性があります。
- 追加の安全対策として、認可トピックテンプレートで使用するクライアントID値を接続前に検証してください。[Client-Info](./authn/cinfo.md) ルールやJWTクレームパターンで厳格な形式を強制するか、HTTP認証機構で不適合値を拒否する設定も可能です。組み込み検証やセキュリティプロファイルの動作については [Topic Placeholders](./authz/authz.md#topic-placeholders) を参照してください。
- リスナーのマウントポイントで使用するクライアント由来の値も検証してください。詳細は [Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint) を参照してください。マウントポイントで `${client_attrs.tns}` を使用してテナントを分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true` を設定し、管理者が作成したネームスペースのみを許可してください。詳細は [Create a Namespace](../multi-tenancy/create-namespace.md) を参照してください。
- 各 [Republishアクション](../../develop/data-integration/rule-get-started.md#add-republish-action) のトピックテンプレートをレビューしてください。EMQXはメッセージを再パブリッシュする際、元のパブリッシャーの権限をチェックしません。テンプレートに `${payload.target}` のようなクライアント制御値を使用すると、ルールをトリガーしたクライアントがターゲットトピックを操作でき、クライアントが直接パブリッシュできないトピックにパブリッシュされる可能性があります。固定のターゲットトピックまたは固定のトピックプレフィックスを使用し、ペイロードからターゲットトピックを取得しないでください。
- 認証や認可で値が制御されていない限り、アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使用しないでください。代わりにリクエストボディで値を送信してください。これはHTTP [authenticator](./authn/http.md)、HTTP [authorizer](./authz/http.md)、および [HTTP action](../../develop/data-integration/data-bridge-webhook.md) に適用されます。URLパスの値はHTTPサーバーやリバースプロキシが選択するリソースを変更する可能性があります。
  - HTTP認証機構：認証決定前にリクエストを送信します。クライアントID、ユーザー名、パスワード、未検証フィールド由来のクライアント属性などは、他の機構で検証済みでない限り信頼しないでください。
  - HTTP認可機構：`${topic}` はクライアント由来でまだ認可されていません。`${clientid}` と `${username}` は認証機構が認証済みIDにバインドした場合のみ制御されます。クライアントIDとユーザー名のバインドに関する上記2つの推奨事項を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどのメッセージデータはパブリッシュクライアント由来です。URLのクエリ文字列やパスも含みます。認可が信頼できるパブリッシャーにソーストピックを制限する場合や、ルールが厳格なパターンで値をチェックする場合（例：`WHERE` 条件）にのみ、このようなプレースホルダーを使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなどの外部サービスへのアウトバウンドリクエスト設計時は、各シークレットをEMQXが機密として認識するフィールドまたはヘッダーに格納してください。これにより、関連ログ、トレース、設定APIレスポンスで値が `******` にマスクされるリダクションロジックが適用されます。リダクションはフィールド名やヘッダー名で制御されます。HTTPヘッダーに配置する資格情報は標準の `Authorization`（または `Proxy-Authorization`）ヘッダーを使用してください。EMQXはこれらを常にマスクします。その他の設定フィールドでは、`password`、`token`、`secret`、`secret_key`、`jwt` のような認識済みの機密キー名を使用してください。`x-custom-secret` のような非標準カスタムヘッダーや慣例にないフィールド名は認識されず、`debug` レベルのログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールを削除または調整してください。
- ファイルベースのACLでは、適切な場合はデフォルト拒否の姿勢を採用してください。例えば、ルールの末尾に `{deny, all}` を付け、`authorization.no_match = deny` を設定します。詳細は [Use ACL File](./authz/file.md) を参照してください。
- 信頼できないまたは公開ネットワークに公開するブローカーでは、`authorization.deny_action = disconnect`（デフォルトは `ignore`）の設定を検討してください。クライアントが認可されていないトピックへのパブリッシュやサブスクライブを試みた場合、EMQXは接続を維持せず切断します。[flapping detection](./flapping-detect.md) と組み合わせると、繰り返し再接続して認可拒否を引き起こすクライアントは自動的に禁止されます。`deny_action` はグローバル設定のため、正当なクライアントが拒否操作を試みた場合も切断されます。通常、クライアントが認可済みトピックのみでパブリッシュ・サブスクライブする場合に適用してください。再接続の嵐で誤って禁止されないよう、flapping検出の閾値は調整してください。詳細は [Authorization](./authz/authz.md) を参照してください。
- 認可キャッシュ設定と認可機構の順序をレビューし、ポリシー変更が期待通りに反映されることを確認してください。
- 不正または悪意のあるクライアントの影響を軽減するため、MQTTリソース使用量を制限してください。パケットサイズ、トピックレベル数、サブスクリプション数、inflightウィンドウ、キューイングされたメッセージ数などの制限を確認してください。詳細は [MQTT Configuration](../configuration/mqtt.md) を参照してください。
- 必要に応じてリスナー単位のレート制御を適用し、接続やパブリッシュのバーストを制限してください。詳細は [Rate Limiter Configuration](../configuration/limiter.md) を参照してください。
- 悪質または不安定なクライアントを制御するために、[Banned Clients](./blacklist.md) と [Flapping Detect](./flapping-detect.md) を活用してください。
- [Message Queue](../../develop/message-queue/message-queue-concept.md) または [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) が有効な場合、`$queue/` と `$stream/` ネームスペース（非推奨の `$q/` と `$s/` プレフィックスを含む）に対して別々の認可ルールを定義してください。EMQXはプレフィックス付きのサブスクリプショントピックフィルター全体を認可します。`$queue/<name>/` または `$stream/<name>/` の後の `<topic_filter>` 部分は個別に認可しません。`#` や `+/#` のルールは `$` で始まるフィルターにはマッチしません。自動作成が有効な場合、この `<topic_filter>` 部分を制限してください。これは新しいキューやストリームが受信・保存するパブリッシュメッセージを決定するためです。詳細は [Message Queue Security Considerations](../../develop/message-queue/message-queue-concept.md#security-considerations) と [MQTT Streams Security Considerations](../../develop/mqtt-stream/mqtt-stream-concept.md#security-considerations) を参照してください。
- Cluster Linkingが有効な場合、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/` 制御ネームスペースを専用のCluster LinkingクライアントIDに制限し、その他すべてに対して拒否してください。詳細は [Secure Cluster Linking](../../develop/cluster-linking/security.md) を参照してください。

## フェーズ5：管理とメンテナンス

- 本番利用前にデフォルトのダッシュボードパスワードを変更し、管理者アクセス権を確認してください。詳細は [System](../dashboard/system.md) を参照してください。
- ダッシュボードは信頼できるネットワーク内に限定してください。管理者アクセスにはHTTPSを推奨し、ダッシュボードリスナーは可能な限りlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。詳細は [Dashboard Configuration](../configuration/dashboard.md) を参照してください。
- ルールエンジンのSSRFポリシーを有効にしてください。委譲管理者がルールエンジンリソースを作成・変更できる場合や、すべてのコネクタータイプのアウトバウンドトラフィックを制限する必要がある場合は、ホストレベルのイグレス制御を追加してください。詳細は [SSRF mitigation in Cluster Security](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。
- 管理APIを公開する場合は、ダッシュボードの資格情報ではなくAPIキーを使用し、必要最小限のロールを付与し、可能な場合は有効期限を設定してください。詳細は [REST API](../api.md) と [System](../dashboard/system.md#api-key) を参照してください。
- `POST /api/v5/publish` および `POST /api/v5/publish/bulk` へのアクセスは信頼できるサービスのみに制限してください。これらのAPIは管理APIのロールとスコープを使用し、MQTTクライアントの認可ルールは評価しません。認可済みのREST呼び出し元はブローカー内の任意のトピックにパブリッシュ可能であり、`publish` スコープはトピック名を制限しません。アプリケーションでトピックレベルの制限が必要な場合は、認可ルールの対象となるMQTTクライアントを使用してください。詳細は [REST API](../api.md) を参照してください。
- EMQX Enterpriseを使用している場合は、管理ユーザー向けに [Single Sign-On (SSO)](../dashboard/sso.md) を検討し、IDプロバイダーでMFAを利用可能なら強制してください。
- 定期的なバックアップをスケジュールし、復元手順をリハーサルしてください。証明書やACLファイルがEMQXデータディレクトリ外に保存されている場合は別途バックアップが必要です。詳細は [Backup and Restore](../backup-restore.md) を参照してください。
- 監査ログを有効にし、ログやメトリクスをオブザーバビリティスタックに集約して異常検知やインシデント対応に活用してください。詳細は [Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md) を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後にこのチェックリストを再実行してください。
- 匿名クライアントの拒否、無効な証明書によるTLSハンドシェイク失敗、許可されていないトピックへのパブリッシュやサブスクライブの拒否など、想定される失敗モードを本番切り替え前に検証してください。
