# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前にレビューするためのものです。セキュリティレイヤーごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初回展開時、主要なトポロジー変更後、および定期的なセキュリティレビューの一環としてご利用ください。

## フェーズ1：インフラストラクチャとOS

- ノードが通常または悪意のある接続負荷下で失敗しないように、オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの`LimitNOFILE`設定を接続規模に合わせて引き上げます。
- SYNフラッド保護、接続トラッキング容量、信頼できるインターフェースのみでのリスナー公開など、長時間接続されるMQTTトラフィック向けにTCPスタックとファイアウォールの設定を強化します。
- クライアントが実際に必要とするリスナーのみを公開します。信頼できないネットワークでは、`8883`や`8084`などの暗号化リスナーを優先し、`1883`のような平文リスナーは内部または移行用ケースに限定してください。[Listener Configuration](../configuration/listener.md)および[Enable SSL/TLS Connection](../network/emqx-mqtt-tls.md)を参照してください。
- ノード間通信ポートはセキュリティグループやファイアウォールルールで制限します。クラスター内で使用されるポートマッピングは[Cluster Security](../cluster/security.md)を参照してください。
- ノードに複数のインターフェースがある場合、Erlang分散トラフィックはプライベートネットワークインターフェースのみにバインドします。
- EMQXをロードバランサーやTCPプロキシの背後にデプロイする場合、実際のクライアントIPアドレスやクライアント証明書情報が必要なリスナーのみで[Proxy Protocol](../cluster/lb.md)を有効にします。
- リスナーでProxy Protocolを有効にした場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーのみに公開します。EMQXでは`listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]`とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせてこれを強制します。そうしないと、ポートに直接到達したクライアントが任意のpeer-certフィールドを持つPROXY v2フレームを作成し、任意のIDを偽装できます。
- WebSocketリスナー（`ws`または`wss`）が`x-forwarded-for`ヘッダーを書き換える信頼できるプロキシの背後にない場合、`listeners.{type}.{name}.websocket.proxy_address_header = ""`（および`websocket.proxy_port_header = ""`）に設定し、IPベースの認可ルール、禁止クライアント、フラッピング検出、監査ログが実際のTCPピアアドレスを使用するようにします。ヘッダーが有効な場合、導出される送信元IPはクライアント提供であり、信頼できるプロキシがヘッダーを書き換えない限り保護されません。インバウンドヘッダーに追記するだけのプロキシは保護しません。[Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners)を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを置き換え、すべてのメンバーで同じ高エントロピーの秘密を使用します。[Set Node Cookie](../cluster/security.md#set-node-cookie)を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、その他の秘密情報は厳格なファイル権限と安全な秘密管理プロセスで保護します。
- グローバル設定の秘密型フィールドには可能な限り`file://`参照を使用します。例えば、SSLキーのパスフレーズやコネクターのパスワードを`file:///path/to/secret`に設定すると、EMQXは起動時および設定リロード時にファイルから値を読み込みます。これにより、平文の秘密が設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理から排除されます。EMQX 6.1.6以降はネームスペース設定に直接秘密値を入力し、それらの値を含むエクスポート設定を保護できます。[Load Secrets from a File](../configuration/secret-from-file.md)を参照してください。
- クラスター通信ポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はノード間通信にTLSを有効にします。[Cluster Security](../cluster/security.md)を参照してください。
- ノード追加、ネットワーク移動、デプロイメントトポロジー変更後はファイアウォールルール、証明書、クラスター参加制御を再確認します。

## フェーズ3：トランスポートセキュリティ

- トラフィックが信頼できないネットワークを越える場合は、本番MQTTリスナーでTLSを使用します。[Network and TLS](../network/overview.md)を参照してください。
- 組織のセキュリティ基準に従い、旧式のプロトコルバージョンや弱い暗号スイートを無効化し、ステージング環境で最終リスナー設定を検証します。
- 信頼されたCAまたは内部PKIが発行した証明書を使用し、有効期限前にローテーションします。
- デバイスのIDをクライアント証明書で検証する場合は相互TLSを有効にします。このモデルではTLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。[X.509 Certificate Authentication](./authn/x509.md)を参照してください。
- ピア証明書フィールドをMQTTのユーザー名またはクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLSを強制する必要があります（`verify = verify_peer`、`fail_if_no_peer_cert = true`）かつ管理するCAバンドルを使用してください。これがないと、クライアントは攻撃者が選んだCN/DNを持つ自己署名証明書を提示して任意のIDを偽装できます。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous`を設定してください。[Certificate Information Mapping](./authn/x509.md#certificate-information-mapping)を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../network/crl.md)や[OCSPスタップリング](../network/ocsp.md)を評価してください。
- HTTP認証、データベース、その他の統合先へのアウトバウンド接続にTLSを有効にします。

## フェーズ4：クライアントアクセス制御とリソース保護

- パブリックリスナーを公開する前に少なくとも1つの認証機構を設定してください。デフォルトでは、EMQXは認証が有効でない場合すべてのクライアントの接続を許可します。[Authentication](./authn/authn.md)を参照してください。
- 共有ユーザー名、パスワード、証明書の代わりに、デバイスまたはアプリケーション単位の認証情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースからのID値または認証機構で検証済みの値のみを使用してください。認証機構がクライアント提供フィールドをチェックしない場合は、別途検証するか信頼できるソースの値を使用してください。[Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials)を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。例えば、JWTの`clientid`クレームを検証したり、証明書フィールドを[`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping)でマッピングしたり、HTTP認証機構で不一致を拒否したり、[Client-Info](./authn/cinfo.md)ルールと組み合わせます。これをしないと：
  - 流出した認証情報で攻撃者が無制限にセッションを作成し、長い[Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md)によりアイドル状態の永続セッションが蓄積され、ブローカーのメモリを圧迫します。
  - 攻撃者が有効な認証情報を持ち、被害者のクライアントIDを知っていれば、被害者のセッションを乗っ取れます。MQTTはクライアントIDのみでセッションを識別・再開し、攻撃者が同じクライアントIDで接続するとEMQXは被害者を切断します。MQTT 5.0クライアントの場合、EMQXは理由コード`0x8E`（`Session taken over`）付きの`DISCONNECT`パケットを送信します。
  - `Clean Start = 0`の場合、攻撃者は被害者のセッションを再開し、既存のサブスクリプションを引き継ぎます。EMQXはサブスクリプション作成時に認可を行い、再開時の継承サブスクリプションは再評価しません。攻撃者は自身の認可ルールで拒否されるメッセージも受信可能です。

  クライアントIDを認証済みIDにバインドすることで、接続時にID不一致を認証機構が拒否し、この乗っ取りを防止します。パブリッシュは現在のIDに対して都度認可されるため、この継承サブスクリプションのリスクは影響しません。
- 認証機構がユーザー名をチェックしない場合も同様にバインドしてください。例えば、JWTクレームで`${username}`を検証したり、相互TLSを強制するリスナーで[`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping)を使用します。そうしないと、EMQXはクライアントが選んだユーザー名で認可ルールを評価する可能性があります。
- 信頼できないネットワークから接続するクライアントにはMQTTの厳格モード（`mqtt.strict_mode = true`）を有効にしてください。EMQX 6.3.0未満のバージョンではデフォルトで無効です。有効化すると、無効なUTF-8や制御文字（NULを含む）を含むクライアントID、ユーザー名、トピック名を拒否します。無効化すると以下のセキュリティリスクがあります：
  - クライアントIDやユーザー名に改行コードが含まれると、複数行テキストログに偽造エントリを注入できます。端末のエスケープシーケンスもログやCLI出力の表示を変える可能性があります。
  - 単一クライアントキックアウトAPI（`DELETE /api/v5/clients/{clientid}`）は、パラメータ検証時にNUL文字や無効なUTF-8を含むクライアントIDを拒否します（IDがURLパスでパーセントエンコードされていても）。
  - JSONリクエストのデコードは無効なUTF-8シーケンスを置換するため、バルクキックアウトAPI（`POST /api/v5/clients/kickout/bulk`）やクライアントID禁止作成（`POST /api/v5/banned`の`as`が`clientid`）で正確に一致しません。
  - NUL文字を含むクライアントIDは`emqx ctl clients kick`のコマンドライン引数として渡せません。NUL文字はJSON文字列で`\u0000`として表現可能です。

  MQTT仕様ではパスワードフィールドに任意のバイトを許容します。厳格モードではEMQXはパスワードをUTF-8文字列として検証します。無効なUTF-8や禁止制御文字を含むバイナリパスワードが必要なクライアントのみ、厳格モードを無効にしてください。専用リスナーを別の[Zone](../configuration/configuration.md#ゾーンの上書き)で設定し、`zones.<zone_name>.mqtt.strict_mode = false`を指定します。クライアントIDとユーザー名の文字種制限と認証済みIDへのバインドを行ってください。

  例えば、パスワード認証の前に[Client-Info](./authn/cinfo.md#クライアントidとユーザー名の形式検証)認証機構を配置し、`regex_match(clientid, '^[A-Za-z0-9_-]+\z')`および`regex_match(username, '^[A-Za-z0-9_-]+\z')`で両方の形式を検証し、いずれかが不正なら接続を拒否します。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPの充電ポイントID、GB/T 32960の車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを導出する場合があります。パスワードなどの秘密認証情報を含まないプロトコルメッセージの場合は、信頼できるネットワークのみがゲートウェイリスナーに到達できるようにしてください。[Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities)を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合、属性の元となるフィールドが検証済みである場合のみ抽出属性を使用してください。信頼できるJWT発行者やHTTP認証サービスが検証済みのIDに基づいて設定または検証した属性も使用可能です。EMQXは認証前に`mqtt.client_attrs_init`で設定された属性をクライアント提供フィールドから抽出します。[Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes)を参照してください。
- X.509、JWT、SCRAM、パスワードベース認証（安全なデータベースバックエンド付き）など、信頼モデルに合った認証機構を選択してください。
- パスワードベース認証を使用する場合は、平文の秘密ではなくソルト付きパスワードハッシュを保存し、`bcrypt`や`pbkdf2`などの強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには、認証と認可に必要なデータの読み取り専用アクセスのみを付与してください。EMQXはこのデータを読み取るだけです。SQLバックエンドはプリペアドステートメントで`SELECT`を実行し、MongoDBバックエンドは`find`クエリを発行し、Redis認証・認可用の`cmd`は`HGET`と`HMGET`または`HMGET`と`HGETALL`のみを受け付けます。書き込みや管理権限があると、攻撃者が資格情報を取得した場合や誤ったカスタムクエリで認証データや認可ルールを変更される恐れがあります。テーブル作成やレコード管理には別の管理アカウントを使用してください。[Authentication](./authn/authn.md)および[Authorization](./authz/authz.md)を参照してください。
- トピック権限はできるだけ狭く定義し、ワイルドカードの使用を慎重にレビューしてください。[Authorization](./authz/authz.md)を参照してください。
- ACLトピックテンプレート内で`${clientid}`、`${username}`、`${client_attrs.X}`を使用する場合（[Authorization Placeholders](./authz/authz.md#authorization-placeholders)参照）、これらのID値にMQTTトピックのワイルドカード（`+`、`#`）やトピック区切り文字（`/`）が含まれないように検証してください。検証されていないIDが`clients/${clientid}/data`のようなテンプレートに代入されると、クライアントIDが`+`の場合はワイルドカードパターンに展開され他のクライアントのサブトピックにアクセス可能となり、`tenantA/+`や`/`を含む場合は割り当てられたサブツリーから逸脱します。上流で[Client-Info](./authn/cinfo.md)ルール、JWTクレームパターン、HTTP認証機構での拒否など厳格なID形式を強制し、ACLに頼らず接続自体を拒否してください。
- リスナーのマウントポイントに使用されるクライアント由来の値を検証してください。[Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint)を参照してください。マウントポイントで`${client_attrs.tns}`を使用してテナントを分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true`を設定し、管理者が作成したネームスペースのみを受け入れるようにしてください。[Create a Namespace](../multi-tenancy/create-namespace.md)を参照してください。
- 各[Republishアクション](../../develop/data-integration/rule-get-started.md#add-republish-action)のトピックテンプレートをレビューしてください。EMQXはメッセージを再パブリッシュする際に元のパブリッシャーの権限をチェックしません。テンプレートに`${payload.target}`のようなクライアント制御値を使うと、そのクライアントがルールをトリガーした際にターゲットトピックに影響を与え、クライアントが直接パブリッシュできないトピックにパブリッシュされる可能性があります。固定のターゲットトピックまたは固定のトピックプレフィックスを使用し、ペイロードからターゲットトピックを取得しないでください。
- 認証や認可で値が制御されていない限り、アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使用しないでください。値はリクエストボディで送信してください。これはHTTP[authenticator](./authn/http.md)、HTTP[authorizer](./authz/http.md)、および[HTTPアクション](../../develop/data-integration/data-bridge-webhook.md)に適用されます。パスの値はHTTPサーバーやリバースプロキシが選択するリソースを変更する可能性があります。
  - HTTP認証機構：認証判断前にリクエストを送信します。クライアントID、ユーザー名、パスワード、未検証フィールド由来のクライアント属性は、他の機構で検証されていない限り信頼しないでください。
  - HTTP認可機構：`${topic}`はクライアント由来でまだ認可されていません。`${clientid}`と`${username}`は認証機構が認証済みIDにバインドした場合のみ制御されます。クライアントIDとユーザー名のバインドに関する上記の2つの推奨事項を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどのメッセージデータはパブリッシュクライアント由来です。URLのクエリ文字列およびパスに適用されます。認可が信頼できるパブリッシャーにソーストピックを限定している場合や、ルールが値を厳格なパターンでチェックする`WHERE`条件を持つ場合のみ、このようなプレースホルダーを使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなどの外部サービスへのアウトバウンドリクエスト設計時は、秘密情報をEMQXが機密として認識するフィールドまたはヘッダーに格納してください。これにより、関連ログ、トレース、設定APIレスポンス内で値が`******`にマスクされます。マスクはフィールド名またはヘッダー名で制御されます。HTTPヘッダーに資格情報を置く場合は、EMQXが常にマスクする標準の`Authorization`（または`Proxy-Authorization`）ヘッダーを使用してください。その他の設定フィールドでは、`password`、`token`、`secret`、`secret_key`、`jwt`など認識される機密キーでフィールド名を付けてください。`x-custom-secret`のような非標準カスタムヘッダーや慣習外のフィールド名は認識されず、`debug`レベルログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールを削除または調整してください。
- ファイルベースのACLには、適切な場合はデフォルト拒否の姿勢を採用してください。例えば、ルールの末尾に`{deny, all}`を付け、`authorization.no_match = deny`を設定します。[Use ACL File](./authz/file.md)を参照してください。
- 信頼できないまたはパブリックネットワークに公開するブローカーでは、`authorization.deny_action = disconnect`（デフォルトは`ignore`）の設定を検討してください。クライアントが認可されていないトピックにパブリッシュまたはサブスクライブしようとした場合、EMQXは接続を切断します。これにより[フラッピング検出](./flapping-detect.md)と組み合わせて、繰り返し接続し認可拒否を引き起こすクライアントを自動的に禁止できます。`deny_action`はグローバル設定であり、拒否操作を試みる正当なクライアントも切断されます。クライアントが通常認可されたトピックのみでパブリッシュ・サブスクライブする場合に適用し、フラッピング検出の閾値を調整して通常の再接続ラッシュでの禁止を避けてください。[Authorization](./authz/authz.md)を参照してください。
- 認可キャッシュ設定と認可機構の順序をレビューし、ポリシー変更が期待通りに反映されるようにしてください。
- 不正または悪意あるクライアントの影響を軽減するため、MQTTリソース使用量を制限してください。パケットサイズ、トピックレベル数、サブスクリプション数、インフライトウィンドウ、キューイングされたメッセージ数などの制限をレビューしてください。[MQTT Configuration](../configuration/mqtt.md)を参照してください。
- 必要に応じてリスナー単位のレート制御を適用し、接続やパブリッシュのバーストを制限してください。[Rate Limiter Configuration](../configuration/limiter.md)を参照してください。
- 悪質または不安定なクライアントを抑制するために、[Banned Clients](./blacklist.md)および[Flapping Detect](./flapping-detect.md)を活用してください。
- [Message Queue](../../develop/message-queue/message-queue-concept.md)または[MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md)を有効にしている場合は、`$queue/`および`$stream/`ネームスペース（廃止予定の`$q/`および`$s/`プレフィックスも含む）に対して別個の認可ルールを定義してください。EMQXは完全なプレフィックス付きサブスクリプショントピックフィルターを認可し、`$queue/<name>/`や`$stream/<name>/`の後の`<topic_filter>`部分を個別に認可しません。`#`や`+/#`のルールは`$`で始まるフィルターにマッチしません。自動作成が有効な場合、この`<topic_filter>`部分を制限してください。これは新しいキューやストリームが受信・保存するパブリッシュメッセージを決定します。[Message Queue Security Considerations](../../develop/message-queue/message-queue-concept.md#security-considerations)および[MQTT Streams Security Considerations](../../develop/mqtt-stream/mqtt-stream-concept.md#security-considerations)を参照してください。
- Cluster Linkingを有効にしている場合は、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/`制御ネームスペースを専用のCluster LinkingクライアントIDに制限し、その他すべてに対して拒否してください。[Secure Cluster Linking](../../develop/cluster-linking/security.md)を参照してください。

## フェーズ5：管理とメンテナンス

- 本番利用前にデフォルトのダッシュボードパスワードを変更し、管理者アクセス権を見直してください。[System](../dashboard/system.md)を参照してください。
- ダッシュボードは信頼できるネットワークのみに配置し、管理者アクセスにはHTTPSを推奨します。可能な限りダッシュボードリスナーはlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。[Dashboard Configuration](../configuration/dashboard.md)を参照してください。
- ルールエンジンのSSRFポリシーを有効にします。委任管理者がルールエンジンリソースを作成・変更できる場合や、すべてのコネクタータイプのアウトバウンドトラフィックを制限する必要がある場合はホストレベルのイーグレス制御を追加してください。[Cluster SecurityのSSRF緩和](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)を参照してください。
- 管理APIを公開する場合は、ダッシュボードの資格情報ではなくAPIキーを使用し、必要最小限のロールを付与し、可能な限り有効期限を設定してください。[REST API](../api.md)および[System](../dashboard/system.md#api-key)を参照してください。
- EMQX Enterpriseを使用している場合は、管理ユーザーに[シングルサインオン（SSO）](../dashboard/sso.md)を検討し、利用可能な場合はIDプロバイダーで多要素認証（MFA）を強制してください。
- 定期的なバックアップをスケジュールし、復元手順をリハーサルしてください。証明書やACLファイルがEMQXデータディレクトリ外に保存されている場合は別途バックアップが必要です。[Backup and Restore](../backup-restore.md)を参照してください。
- 監査ログを有効にし、異常検知やインシデント対応のためにログやメトリクスを可観測性スタックに集約してください。[Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md)を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後にこのチェックリストを再実行してください。
- 匿名クライアントの拒否、無効証明書によるTLSハンドシェイク失敗、許可されていないトピックへのパブリッシュやサブスクライブの拒否など、想定される失敗モードを本番切り替え前に検証してください。
