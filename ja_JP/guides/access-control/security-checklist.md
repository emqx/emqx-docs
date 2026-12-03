# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前にレビューするためのものです。セキュリティレイヤーごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初回展開時、主要なトポロジー変更後、および定期的なセキュリティレビューの一環としてご利用ください。

## フェーズ1：インフラストラクチャとOS

- オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの `LimitNOFILE` 設定を接続規模に合わせて引き上げ、通常または悪意のある接続負荷下でもノードが失敗しないようにします。
- 長時間接続されるMQTTトラフィックに対して、TCPスタックとファイアウォールの設定を強化します。SYNフラッド保護、接続追跡容量、信頼できるインターフェースのみでのリスナー公開を含みます。
- クライアントが実際に必要とするリスナーのみを公開します。信頼できないネットワークでは、`8883` や `8084` のような暗号化リスナーを優先し、`1883` のような平文リスナーは内部または一時的なユースケースに制限してください。[Listener Configuration](../configuration/listener.md) および [Enable SSL/TLS Connection](../network/emqx-mqtt-tls.md) を参照してください。
- クラスター内のポートマッピングについては、[Cluster Security](../cluster/security.md) を参照し、ノード間ポートをセキュリティグループやファイアウォールルールで制限します。
- ノードに複数のインターフェースがある場合は、Erlang分散トラフィックをプライベートネットワークインターフェースのみにバインドします。
- EMQXをロードバランサーやTCPプロキシの背後にデプロイする場合、実際のクライアントIPアドレスやクライアント証明書の詳細が必要なリスナーにのみ [Proxy Protocol](../cluster/lb.md) を有効にします。
- リスナーでProxy Protocolが有効な場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーのみに公開します。EMQXでは `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせてこれを強制します。そうしないと、直接ポートに到達したクライアントが任意のpeer-certフィールドを持つPROXY v2フレームを作成し、任意のIDを偽装できます。
- WebSocketリスナー（`ws` または `wss`）が `x-forwarded-for` ヘッダーを書き換える信頼できるプロキシの背後にない場合は、`listeners.{type}.{name}.websocket.proxy_address_header = ""`（および `websocket.proxy_port_header = ""`）を設定し、IPベースの認可ルール、禁止クライアント、フラッピング検出、監査ログが実際のTCPピアアドレスを使用するようにします。ヘッダーが有効な場合、派生元のソースIPはクライアント提供の値であり、信頼できるプロキシがヘッダーを書き換えない限り保護されません。詳細は [Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners) を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを置き換え、すべてのメンバーで同じ高エントロピーのシークレットを使用します。[Set Node Cookie](../cluster/security.md#set-node-cookie) を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、その他の秘密情報は厳格なファイル権限と安全なシークレット管理プロセスで保護します。
- グローバル設定のシークレット型フィールドには可能な限り `file://` 参照を使用します。例えば、SSLキーのパスフレーズやコネクターのパスワードを `file:///path/to/secret` に設定すると、EMQXは起動時および設定リロード時にファイルから値を読み込みます。これにより、平文のシークレットが設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理から排除されます。EMQX 6.0.5以降は、ネームスペース設定に直接シークレット値を入力し、それらの値を含むエクスポート設定を保護してください。[Load Secrets from a File](../configuration/secret-from-file.md) を参照してください。
- クラスター間通信のポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はTLSを有効にします。[Cluster Security](../cluster/security.md) を参照してください。
- ノード追加、ネットワーク移動、デプロイトポロジー変更後はファイアウォールルール、証明書、クラスター参加制御を再確認します。

## フェーズ3：トランスポートセキュリティ

- 本番MQTTリスナーでは、トラフィックが信頼できないネットワークを越える場合はTLSを使用してください。[Network and TLS](../network/overview.md) を参照してください。
- 組織のセキュリティ基準に従い、レガシープロトコルバージョンや弱い暗号スイートを無効化し、ステージング環境で最終リスナー設定を検証してください。
- 信頼されたCAまたは内部PKIによる証明書を使用し、有効期限前にローテーションしてください。
- デバイスのIDをクライアント証明書で検証する場合は相互TLSを有効にします。このモデルでは、TLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。[X.509 Certificate Authentication](./authn/x509.md) を参照してください。
- ピア証明書のフィールドをMQTTのユーザー名またはクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLSを強制する必要があります（`verify = verify_peer`、`fail_if_no_peer_cert = true`）かつ管理下のCAバンドルを使用してください。これがないと、クライアントは自己署名証明書を提示し、攻撃者が選んだCN/DNで任意のIDを偽装できます。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous` を設定してください。[Certificate Information Mapping](./authn/x509.md#certificate-information-mapping) を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../network/crl.md) または [OCSPスタップリング](../network/ocsp.md) の評価を行ってください。
- HTTP認証サーバー、データベース、その他の統合先など外部リソースへのアウトバウンド接続にはTLSを有効にしてください。

## フェーズ4：クライアントアクセス制御とリソース保護

- 公開リスナーを公開する前に少なくとも1つの認証機構を設定してください。認証が有効でない場合、EMQXはすべてのクライアントの接続を許可します。[Authentication](./authn/authn.md) を参照してください。
- 共有ユーザー名、パスワード、証明書ではなく、デバイス単位またはアプリケーション単位の資格情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースからのID値または認証機構で検証された値のみを使用してください。認証機構がクライアント提供フィールドを検証しない場合は、別途検証するか信頼できるソースの値を使用してください。[Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials) を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。例えば、JWTの `clientid` クレームを検証したり、証明書フィールドを [`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping) でマッピングしたり、HTTP認証機構で不一致を拒否したり、認証機構と [Client-Info](./authn/cinfo.md) ルールを組み合わせたりします。これをしないと以下のリスクがあります：
  - 資格情報が漏洩すると、攻撃者は無制限のセッションをランダムなクライアントIDで作成でき、長い[Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md)によりアイドル状態の永続セッションが蓄積し、ブローカーのメモリを枯渇させる可能性があります。
  - 攻撃者が有効な資格情報を持ち、被害者のクライアントIDを知っている場合、被害者のセッションを乗っ取れます。MQTTはクライアントIDだけでセッションを識別・再開し、攻撃者が同じクライアントIDで接続するとEMQXは被害者を切断します。MQTT 5.0クライアントの場合、EMQXは理由コード `0x8E`（`Session taken over`）の `DISCONNECT` パケットを送信します。
  - `Clean Start = 0` の場合、攻撃者は被害者のセッションを再開し、既存のサブスクリプションを継承します。EMQXはサブスクリプション作成時に認可を行い、継承されたサブスクリプションを再評価しません。攻撃者は自身の認可ルールで拒否されるメッセージを受信できます。

  クライアントIDを認証済みIDにバインドすると、接続時にID不一致を認証機構が拒否し、乗っ取りを防止します。この継承サブスクリプションのリスクはパブリッシュには影響しません。EMQXは各パブリッシュ操作を現在のIDで認可します。
- 認証機構がユーザー名を検証しない場合も同様にバインドしてください。例えば、JWTの `${username}` クレーム検証や、相互TLSを強制するリスナーでの [`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping) などです。そうしないと、EMQXはクライアントが選択したユーザー名で認可ルールを評価する可能性があります。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPの充電ポイントID、GB/T 32960の車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを派生させる場合があります。パスワードなどの秘密資格情報を含まないプロトコルメッセージの場合は、信頼できるネットワークからのみゲートウェイリスナーにアクセスを許可してください。[Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities) を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合は、属性の元となるフィールドが検証済みである場合にのみ使用してください。信頼できるJWT発行者やHTTP認証サービスが検証済みのIDに基づいて設定または検証した属性も使用可能です。EMQXは認証前に `mqtt.client_attrs_init` で設定されたクライアント提供フィールドから属性を抽出します。[Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes) を参照してください。
- X.509、JWT、SCRAM、パスワードベース認証（安全なデータベースバックエンド）など、信頼モデルに合った認証機構を選択してください。
- パスワードベース認証を使用する場合は、平文の秘密ではなくソルト付きパスワードハッシュを保存し、`bcrypt` や `pbkdf2` のような強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには、認証および認可に必要なデータの読み取り専用アクセスを付与してください。EMQXはこれらのデータを読み取るだけです。SQLバックエンドはプリペアドステートメントで `SELECT` を実行し、MongoDBバックエンドは `find` クエリを発行し、Redis認証・認可用の `cmd` は `HGET` と `HMGET` または `HMGET` と `HGETALL` のみを受け付けます。書き込みや管理権限を持つアカウントは、資格情報が漏洩した場合や誤ったカスタムクエリにより認証データや認可ルールを変更されるリスクがあります。テーブル作成やレコード管理には別の管理用アカウントを使用してください。[Authentication](./authn/authn.md) および [Authorization](./authz/authz.md) を参照してください。
- トピック権限は可能な限り狭く定義し、ワイルドカードの使用は慎重にレビューしてください。[Authorization](./authz/authz.md) を参照してください。
- ACLトピックテンプレート内で `${clientid}`、`${username}`、`${client_attrs.X}` を使用する場合（[Authorization Placeholders](./authz/authz.md#authorization-placeholders)）、これらのID値にMQTTトピックのワイルドカード（`+`、`#`）やトピック区切り文字（`/`）が含まれないよう検証してください。検証されていないIDが `clients/${clientid}/data` のようなテンプレートに挿入されると、クライアントIDが `+` の場合は全クライアントのサブトピックにアクセスできるワイルドカードパターンに展開され、`tenantA/+` や `/` を含む場合は割り当てられたサブツリーを逸脱します。厳格なID形式を上流で強制し、[Client-Info](./authn/cinfo.md) ルール、JWTクレームパターン、HTTP認証機構での拒否などで対応してください。ACLに頼るのではなく、接続を拒否してください。
- リスナーのマウントポイントにクライアント由来の値を使用する場合は検証してください。[Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint) を参照してください。マウントポイントで `${client_attrs.tns}` を使ってテナントを分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true` を設定し、管理者が作成したネームスペースのクライアントのみを受け入れてください。[Create a Namespace](../multi-tenancy/create-namespace.md) を参照してください。
- 各 [Republishアクション](../../develop/data-integration/rule-get-started.md#add-republish-action) のトピックテンプレートをレビューしてください。EMQXはメッセージを再パブリッシュする際に元のパブリッシャーの権限をチェックしません。テンプレートに `${payload.target}` のようなクライアント制御値を使うと、ルールをトリガーしたクライアントがターゲットトピックに影響を与え、直接パブリッシュできないトピックにパブリッシュされる可能性があります。固定のターゲットトピックまたは固定のトピックプレフィックスを使用し、ペイロードからターゲットトピックを取得しないでください。
- アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使う場合は、認証や認可で値が既に制御されている場合に限ってください。その他の値はリクエストボディで送信してください。これはHTTP [authenticator](./authn/http.md)、HTTP [authorizer](./authz/http.md)、および [HTTPアクション](../../develop/data-integration/data-bridge-webhook.md) に適用されます。パスの値はHTTPサーバーやリバースプロキシが選択するリソースを変える可能性があります。
  - HTTP認証機構：認証判断前にリクエストを送信するため、クライアントID、ユーザー名、パスワード、未検証のクライアント属性などクライアント提供値は信頼しないでください。
  - HTTP認可機構：`${topic}` はクライアント由来で未認可です。`${clientid}` と `${username}` は認証機構が認証済みIDにバインドした場合のみ制御されます。上記のクライアントIDとユーザー名のバインド推奨を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどメッセージデータはパブリッシュクライアント由来です。URLのクエリ文字列やパスにも適用されます。認可で信頼できるパブリッシャーにソーストピックを制限するか、ルールで値を厳格なパターンでチェックする場合のみ使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなど外部サービスへのアウトバウンドリクエスト設計時は、EMQXが機密情報として認識するフィールドやヘッダーにシークレットを格納してください。これにより、関連ログ、トレース、設定APIレスポンスで値が `******` にマスクされます。マスクはフィールド名やヘッダー名で制御されます。HTTPヘッダーに資格情報を置く場合は標準の `Authorization`（または `Proxy-Authorization`）ヘッダーを使用してください。EMQXは常にこれらをマスクします。その他の設定フィールドでは、`password`、`token`、`secret`、`secret_key`、`jwt` のような認識された機密キー名を使用してください。`x-custom-secret` のような非標準カスタムヘッダーや慣例外のフィールド名は認識されず、`debug` レベルのログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールを削除または調整してください。
- ファイルベースのACLでは、適切な場合はデフォルト拒否の姿勢を採用してください。例えば、ルールの末尾に `{deny, all}` を付け、`authorization.no_match = deny` を設定します。[Use ACL File](./authz/file.md) を参照してください。
- 信頼できないまたは公開ネットワークに公開するブローカーでは、`authorization.deny_action = disconnect`（デフォルトは `ignore`）の設定を検討してください。クライアントが認可されていないトピックにパブリッシュやサブスクライブを試みた場合、EMQXは接続を切断します。これにより、[フラッピング検出](./flapping-detect.md) と組み合わせて、繰り返し再接続し認可拒否をトリガーするクライアントを自動的に禁止できます。`deny_action` はグローバル設定であり、拒否された操作を試みる正当なクライアントも切断されます。クライアントが通常は認可済みトピックにのみパブリッシュ・サブスクライブする場合に適用し、フラッピング検出の閾値を調整して通常の再接続時の禁止を避けてください。[Authorization](./authz/authz.md) を参照してください。
- 認可キャッシュ設定と認可機構の順序を見直し、ポリシー変更が期待通りに反映されるようにしてください。
- MQTTリソース使用量を制限し、不正または悪意のあるクライアントの影響を軽減してください。パケットサイズ、トピック階層数、サブスクリプション数、インフライトウィンドウ、キューイングメッセージ数などの制限をレビューしてください。[MQTT Configuration](../configuration/mqtt.md) を参照してください。
- 必要に応じてリスナーレベルのレート制御を適用し、接続やパブリッシュのバーストを制限してください。[Rate Limiter Configuration](../configuration/limiter.md) を参照してください。
- [Banned Clients](./blacklist.md) と [Flapping Detect](./flapping-detect.md) を使い、悪質または不安定なクライアントを制御してください。
- Cluster Linkingを有効にしている場合は、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/` コントロールネームスペースを専用のCluster Linking ClientIDに制限し、それ以外は拒否してください。[Secure Cluster Linking](../../develop/cluster-linking/security.md) を参照してください。

## フェーズ5：管理とメンテナンス

- 本番利用前にデフォルトのダッシュボードパスワードを変更し、管理者アクセス権を確認してください。[System](../dashboard/system.md) を参照してください。
- ダッシュボードは信頼できるネットワーク内に限定し、管理者アクセスにはHTTPSを推奨します。可能な場合はダッシュボードリスナーをlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。[Dashboard Configuration](../configuration/dashboard.md) を参照してください。
- **Management** -> **Cluster Settings** -> **Rule Engine Security** でSSRF保護を有効にし、コネクター設定のテスト、作成、更新時にHTTPおよびMQTTコネクターのターゲットを検証してください。EMQX 6.0.4以降、このポリシーは他のコネクタータイプやランタイム接続には適用されません。委任管理者がルールエンジンリソースを作成・変更できる場合や完全なアウトバウンドネットワーク境界が必要な場合はホストレベルのイグレス制御を追加してください。[Rule Engine Security](../dashboard/cluster_settings.md#rule-engine-security) および [Mitigate SSRF with Rule Engine Policy and Firewall Rules](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。
- 管理APIを公開する場合は、ダッシュボードの資格情報ではなくAPIキーを使用し、必要最小限のロールを付与し、可能な限り有効期限を設定してください。[REST API](../api.md) および [System](../dashboard/system.md#api-key) を参照してください。
- EMQX Enterpriseを使用している場合は、管理ユーザー向けに [Single Sign-On (SSO)](../dashboard/sso.md) を検討し、利用可能な場合はIDプロバイダーでMFAを強制してください。
- 定期的なバックアップをスケジュールし、復元手順をリハーサルしてください。証明書やACLファイルがEMQXデータディレクトリ外に保存されている場合は別途バックアップが必要です。[Backup and Restore](../backup-restore.md) を参照してください。
- 監査ログを有効にし、ログやメトリクスをオブザーバビリティスタックに集約して異常検知やインシデント対応に活用してください。[Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md) を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後にこのチェックリストを再実行してください。
- 本番切り替え前に、匿名クライアントの拒否、無効証明書によるTLSハンドシェイク失敗、許可されていないトピックへのパブリッシュやサブスクライブの拒否など、期待される失敗モードを検証してください。
