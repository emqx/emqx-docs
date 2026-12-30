# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前に確認するためのものです。セキュリティレイヤーごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初回展開時、大規模なトポロジー変更後、および定期的なセキュリティレビューの際にご利用ください。

## フェーズ1：インフラストラクチャとOS

- ノードが通常または悪意ある接続負荷下で失敗しないように、オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの `LimitNOFILE` 設定を接続規模に合わせて引き上げます。
- SYNフラッド保護、接続トラッキング容量、信頼できるインターフェースのみでのリスナー公開など、長時間接続されるMQTTトラフィックに対してTCPスタックとファイアウォールの強化を行います。
- クライアントが実際に必要とするリスナーのみを公開します。信頼できないネットワークでは、`8883` や `8084` のような暗号化リスナーを優先し、`1883` のような平文リスナーは内部または移行用ケースに限定してください。[Listener Configuration](../configuration/listener.md) および [Enable SSL/TLS Connection](../../develop/tls/enable.md) を参照してください。
- クラスター内で使用されるポートマッピングについては、セキュリティグループやファイアウォールルールでノード間ポートを制限します。[Cluster Security](../cluster/security.md) を参照してください。
- ノードに複数のインターフェースがある場合は、Erlang分散トラフィックをプライベートネットワークインターフェースのみにバインドします。
- ロードバランサーやTCPプロキシの背後にEMQXをデプロイする場合は、実際のクライアントIPアドレスやクライアント証明書情報が必要なリスナーのみで [Proxy Protocol](../cluster/lb.md) を有効にします。
- リスナーでProxy Protocolが有効な場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーのみに公開します。EMQXでは `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせてこれを強制してください。そうしないと、ポートに直接到達したクライアントが任意のピア証明書フィールドを持つPROXY v2フレームを作成し、任意のIDを偽装できます。
- EMQX 6.3.0以降では、WebSocketリスナー（`ws` または `wss`）が信頼できるプロキシから転送ヘッダーを上書きしてクライアントアドレスやポートを取得する必要がない限り、`proxy_address_header` と `proxy_port_header` は空のデフォルトのままにしてください。
- これらのオプションは以下のパスで設定します：
  - MQTTリスナー：`listeners.{type}.{name}.websocket`
  - OCPPおよびNATSゲートウェイリスナー：`gateway.<gateway-name>.listeners.{type}.{name}.websocket`
- クライアントがリスナーに直接到達可能な場合、任意の設定済みヘッダーを送信可能です。これらのヘッダーは、プロキシがクライアント提供値を上書きする場合のみ信頼してください。値の追加ではなりすましを防げません。ヘッダーが存在しないか無効な場合、EMQXは対応するTCPピアアドレスやポートを使用します。[Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners) を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを置き換え、すべてのメンバーで同じ高エントロピーのシークレットを使用してください。[Set Node Cookie](../cluster/security.md#set-node-cookie) を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、その他の秘密情報は厳格なファイル権限と安全なシークレット管理プロセスで保護します。
- グローバル設定のシークレット型フィールドには可能な限り `file://` 参照を使用してください。たとえば、SSLキーのパスフレーズやコネクターのパスワードを `file:///path/to/secret` に設定すると、コンポーネントがシークレットを使用する際にEMQXがファイルから値を読み込みます。これにより、平文のシークレットが設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理に含まれなくなります。名前空間設定に直接シークレット値を入力し、それらの値を含むエクスポート済み設定を保護してください。[Load Secrets from a File](../configuration/secret-from-file.md) を参照してください。
- クラスタリングポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はノード間通信にTLSを有効にしてください。[Cluster Security](../cluster/security.md) を参照してください。
- ノード追加、ネットワーク移動、デプロイメントトポロジー変更後はファイアウォールルール、証明書、クラスター参加制御を再確認してください。

## フェーズ3：トランスポートセキュリティ

- 本番のMQTTリスナーでは、トラフィックが信頼できないネットワークを越える場合はTLSを使用してください。[Network and TLS](../network/overview.md) を参照してください。
- 組織のセキュリティ基準に従い、レガシープロトコルバージョンや弱い暗号スイートを無効化し、展開前にステージング環境で最終的なリスナー設定を検証してください。
- 信頼されたCAまたは内部PKIが発行した証明書を使用し、有効期限前にローテーションしてください。
- デバイスのIDをクライアント証明書で検証する必要がある場合は相互TLSを有効にしてください。このモデルではTLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。[X.509 Certificate Authentication](./authn/x509.md) を参照してください。
- ピア証明書フィールドをMQTTのユーザー名やクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLSを強制してください（`verify = verify_peer`、`fail_if_no_peer_cert = true`）。管理するCAバンドルを使用しないと、クライアントが自己署名証明書を提示して任意のCN/DNでなりすまし可能です。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous` を設定してください。[Certificate Information Mapping](./authn/x509.md#certificate-information-mapping) を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../../develop/tls/crl.md) や [OCSPスタップリング](../../develop/tls/ocsp.md) の利用を検討してください。
- HTTP認証器、データベース、その他の統合先など外部リソースへのアウトバウンド接続にはTLSを有効にしてください。

## フェーズ4：クライアントアクセス制御とリソース保護

- 公開リスナーを公開する前に少なくとも1つの認証機構を設定してください。認証が有効でない場合、EMQXはすべてのクライアントの接続を許可します。[Authentication](./authn/authn.md) を参照してください。
- 共有のユーザー名、パスワード、証明書よりも、デバイス単位またはアプリケーション単位の認証情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースからのID値または認証機構で検証された値のみを使用してください。認証機構がクライアント提供フィールドを検証しない場合は、別途検証するか信頼できるソースの値を使用してください。[Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials) を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。たとえば、JWTの `clientid` クレームを検証したり、証明書フィールドを [`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping) でマッピングしたり、HTTP認証器が不一致を拒否したり、認証器を [Client-Info](./authn/cinfo.md) ルールと組み合わせたりします。これを行わないと以下のリスクがあります：
  - 認証情報が漏洩すると、攻撃者がランダムなクライアントIDで無制限にセッションを作成し、長い [Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md) によりアイドル状態の永続セッションが蓄積されてブローカーのメモリを枯渇させる可能性があります。
  - 攻撃者が有効な認証情報を持ち、被害者のクライアントIDを知っている場合、被害者のセッションを乗っ取れます。MQTTはクライアントIDのみでセッションを識別・再開します。攻撃者が同じクライアントIDで接続すると、EMQXは被害者を切断します。MQTT 5.0クライアントの場合、EMQXは理由コード `0x8E`（`Session taken over`）の `DISCONNECT` パケットを送信します。
  - `Clean Start = 0` の場合、攻撃者は被害者のセッションを再開し、既存のサブスクリプションを継承します。EMQXはサブスクリプション作成時に認可を行い、継承されたサブスクリプションを再評価しません。攻撃者は自身の認可ルールで拒否されるメッセージを受信可能です。

  クライアントIDを認証済みIDにバインドすることで、接続時に認証機構がID不一致を拒否し、この乗っ取りを防止します。パブリッシュには影響しません。EMQXは各パブリッシュ操作を現在のIDで認可します。
- 認証機構がユーザー名を検証しない場合も同様にバインドしてください。たとえば、JWTクレームで `${username}` を検証したり、相互TLSを強制するリスナーで [`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping) を使用したりします。そうしないと、EMQXはクライアントが選択したユーザー名で認可ルールを評価する可能性があります。
- 信頼できないネットワークから接続するクライアントにはMQTTの厳格モード（`mqtt.strict_mode = true`）を有効にしてください。EMQX 6.3.0以降ではデフォルトで有効です。厳格モードではクライアントID、ユーザー名、トピック名、パスワードが有効なUTF-8であり、ヌル文字（NUL）、復帰（CR）、改行（LF）などの禁止制御文字を含まないことを要求します。厳格モードを無効にすると以下のリスクがあります：
  - クライアントIDやユーザー名に復帰や改行が含まれると、複数行テキストログに偽造エントリを注入可能です。端末のエスケープシーケンスによりログやCLI出力の表示が変わることもあります。
  - 単一クライアントキックアウトAPI（`DELETE /api/v5/clients/{clientid}`）は、パラメータ検証時にヌル文字や無効なUTF-8を含むクライアントIDを拒否します。URLパスでパーセントエンコードされていても同様です。
  - 一括キックアウトAPI（`POST /api/v5/clients/kickout/bulk`）や正確なクライアントID禁止作成API（`POST /api/v5/banned` の `as` を `clientid` に設定）は、ヌル文字や無効なUTF-8を含むクライアントIDを対象にできません。ヌル文字を含むクライアントIDはJSONで `\u0000` 表記でもパラメータ検証に失敗します。EMQX 6.3.0〜6.3.2ではJSON文字列の無効なUTF-8シーケンスをデコード時に置換しますが、6.3.3以降は無効なUTF-8を含むリクエストを拒否します。
  - ヌル文字を含むクライアントIDは `emqx ctl clients kick` のコマンドライン引数として渡せません。

  MQTT仕様はパスワードフィールドに任意のバイトを許容します。無効なUTF-8や禁止制御文字を含むバイナリパスワードを使用するクライアントのみ厳格モードを無効にしてください。専用リスナーを別の [Zone](../configuration/configuration.md#zone-override) で設定し、`zones.<zone_name>.mqtt.strict_mode = false` とします。[Strict MQTT Packet Validation](../configuration/mqtt.md#strict-mqtt-packet-validation) の例を参照してください。クライアントIDを認証済みIDにバインドし、クライアントIDとユーザー名の許可文字を制限してください。

  例として、パスワード認証器の前に [Client-Info](./authn/cinfo.md#validate-client-id-and-username-formats) 認証器を配置し、`regex_match(clientid, '^[A-Za-z0-9_-]+\z')` と `regex_match(username, '^[A-Za-z0-9_-]+\z')` で両値の形式を検証し、どちらかが不合格なら接続を拒否するよう設定します。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPの充電ポイントID、GB/T 32960の車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを導出する場合があります。パスワードなどの秘密認証情報を含まないプロトコルメッセージの場合、信頼できるネットワークのみがゲートウェイリスナーに到達できるようにしてください。[Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities) を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合、属性の元フィールドが検証済みである場合のみ使用してください。信頼できるJWT発行者やHTTP認証サービスが検証済みのIDに基づき設定または検証した属性も使用可能です。EMQXは認証前に `mqtt.client_attrs_init` で設定された属性をクライアント提供フィールドから抽出します。[Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes) を参照してください。
- X.509、JWT、SCRAM、パスワードベース認証（安全なデータベースバックエンド）など、信頼モデルに合った認証機構を選択してください。
- パスワードベース認証を使用する場合は、平文の秘密ではなくソルト付きパスワードハッシュを保存し、`bcrypt` や `pbkdf2` のような強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには認証と認可に必要なデータの読み取り専用アクセスのみを付与してください。SQLバックエンドはプリペアドステートメントで `SELECT` を実行し、MongoDBバックエンドは `find` クエリを発行し、Redis認証・認可の `cmd` はそれぞれ `HGET` と `HMGET`、または `HMGET` と `HGETALL` のみを受け付けます。書き込みや管理権限があると、攻撃者が資格情報を入手した場合や誤ったカスタムクエリで認証情報や認可ルールを変更される恐れがあります。テーブル作成やレコード管理には別の管理アカウントを使用してください。[Authentication](./authn/authn.md) と [Authorization](./authz/authz.md) を参照してください。
- トピック権限は可能な限り狭く定義し、ワイルドカードの使用は慎重にレビューしてください。[Authorization](./authz/authz.md) を参照してください。
- 認可トピックテンプレート内で `${clientid}`、`${username}`、`${client_attrs.X}` を使用する場合、補間値にMQTTトピックのワイルドカード（`+`、`#`）やトピック区切り文字（`/`）を含める必要がない限り、`authorization.topic_template_allow.plus`、`authorization.topic_template_allow.hash`、`authorization.topic_template_allow.slash` を `false` にしてください。EMQX 6.3.0以降のデフォルト設定で、クライアント由来の値がトピックフィルターを広げるのを防ぎます。例えば、クライアントIDが `+` や `tenantA/+` の場合、`clients/${clientid}/data` に代入するとクライアントの割り当てトピックサブツリー外へのアクセスを許可する恐れがあります。
- 追加の安全策として、認可トピックテンプレートで使用するクライアントID値は接続前に検証してください。[Client-Info](./authn/cinfo.md) ルールやJWTクレームパターンで厳格な形式を強制するか、HTTP認証器で非準拠値を拒否してください。組み込みの検証とセキュリティプロファイルの挙動は [Topic Placeholders](./authz/authz.md#topic-placeholders) を参照してください。
- リスナーのマウントポイントで使用するクライアント由来の値も検証してください。[Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint) を参照してください。マウントポイントが `${client_attrs.tns}` でテナントを分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true` を設定し、管理者が作成した名前空間のみを許可してください。[Create a Namespace](../multi-tenancy/create-namespace.md) を参照してください。
- 各 [Republish action](../../develop/data-integration/rule-get-started.md#add-republish-action) のトピックテンプレートをレビューしてください。EMQXは再パブリッシュされたメッセージを元のパブリッシャーの権限で認可しません。固定のターゲットトピックを使用するか、固定プレフィックスとテンプレート変数が生成可能なサフィックスを制限してください。ペイロードフィールドやクライアントIDなどクライアント制御値を直接ターゲットトピックに使用しないでください。
- 認証や認可が既に値を制御していない限り、アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使用しないでください。値はリクエストボディで送信してください。これはHTTP [authenticator](./authn/http.md)、HTTP [authorizer](./authz/http.md)、および [HTTP action](../../develop/data-integration/data-bridge-webhook.md#build-requests-from-rule-results) に適用されます。パス内の値はHTTPサーバーやリバースプロキシが選択するリソースを変更可能です。
  - HTTP認証器：認証決定前にリクエストを送信します。クライアントID、ユーザー名、パスワード、検証されていないクライアント属性は信頼しないでください。
  - HTTP認可器：`${topic}` はクライアント由来でまだ認可されていません。`${clientid}` と `${username}` は認証器が認証済みIDにバインドした場合のみ制御されます。クライアントIDとユーザー名のバインドに関する上記の2つの推奨事項を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどのメッセージデータはパブリッシュクライアント由来です。URLのクエリ文字列やパスにも適用されます。認可が信頼できるパブリッシャーに限定するか、ルールが厳格なパターンで値を事前検証する場合にのみプレースホルダーを使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなど外部サービスへのアウトバウンドリクエスト設計時は、各シークレットをEMQXが機密として認識するフィールドやヘッダーに格納してください。これにより、関連ログ、トレース、設定APIレスポンスで値が `******` にマスクされます。マスクはフィールド名やヘッダー名で制御されます。HTTPヘッダーに認証情報を置く場合は標準の `Authorization`（または `Proxy-Authorization`）ヘッダーを使用してください。EMQXは常にこれらをマスクします。その他の設定フィールドでは、`password`、`token`、`secret`、`secret_key`、`jwt` など認識される機密キー名を使用してください。`x-custom-secret` のような非標準カスタムヘッダーや慣習に反するフィールド名は認識されず、`debug` レベルのログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールを削除または調整してください。
- ファイルベースのACLでは、適切な場合はデフォルト拒否の姿勢を採用し、ルールの末尾に `{deny, all}` を付けたり、`authorization.no_match = deny` を設定したりしてください。[Use ACL File](./authz/file.md) を参照してください。
- 信頼できないまたはパブリックネットワークに公開するブローカーでは、`authorization.deny_action = disconnect`（デフォルトは `ignore`）の設定を検討してください。クライアントが認可されていないトピックへのパブリッシュやサブスクライブを試みた場合、EMQXは接続を切断します。これに [flapping detection](./flapping-detect.md) を組み合わせると、繰り返し再接続して認可拒否を引き起こすクライアントを自動的に禁止できます。`deny_action` はグローバル設定であり、正当なクライアントの拒否操作も切断します。クライアントが通常認可済みトピックのみを使用する場合に適用してください。再接続多発時の禁止を防ぐためにフラッピング検出の閾値を調整してください。[Authorization](./authz/authz.md) を参照してください。
- 認可キャッシュ設定や認可器の順序を見直し、ポリシー変更が期待通りに反映されることを確認してください。
- 不正または悪意あるクライアントの影響を減らすため、MQTTリソース使用を制限してください。パケットサイズ、トピックレベル数、サブスクリプション数、インフライトウィンドウ、キューイングメッセージ数などの制限を確認してください。[MQTT Configuration](../configuration/mqtt.md) を参照してください。
- 必要に応じてリスナーレベルのレート制御を適用し、接続やパブリッシュのバーストを制限してください。[Rate Limiter Configuration](../configuration/limiter.md) を参照してください。
- 悪質または不安定なクライアントを抑制するために [Banned Clients](./blacklist.md) や [Flapping Detect](./flapping-detect.md) を使用してください。
- [Message Queue](../../develop/message-queue/message-queue-concept.md) や [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) を有効にしている場合は、`$queue/` と `$stream/` 名前空間（廃止予定の `$q/` と `$s/` プレフィックスも含む）に対して別々の認可ルールを定義してください。EMQXは完全なプレフィックス付きサブスクリプショントピックフィルターを認可し、`$queue/<name>/` や `$stream/<name>/` の後の `<topic_filter>` 部分を個別に認可しません。`#` や `+/#` のルールは `$` で始まるフィルターにマッチしません。自動作成が有効な場合、この `<topic_filter>` 部分を制限してください。これは新しいキューやストリームが受信・保存するパブリッシュメッセージを決定します。[Message Queue Security Considerations](../../develop/message-queue/message-queue-concept.md#security-considerations) および [MQTT Streams Security Considerations](../../develop/mqtt-stream/mqtt-stream-concept.md#security-considerations) を参照してください。
- Cluster Linkingを有効にしている場合は、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/` 制御名前空間を専用のCluster LinkingクライアントIDに制限し、それ以外には拒否してください。[Secure Cluster Linking](../../develop/cluster-linking/security.md) を参照してください。

## フェーズ5：管理とメンテナンス

- 本番利用前にデフォルトのダッシュボードパスワードを変更し、管理者アクセス権を確認してください。[System](../dashboard/system.md) を参照してください。
- ダッシュボードは信頼できるネットワークのみに配置し、管理者アクセスにはHTTPSを推奨します。可能な場合はダッシュボードリスナーをlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。[Dashboard Configuration](../configuration/dashboard.md) を参照してください。
- 設定ファイルで `rule_engine.ssrf` を設定してください。ダッシュボードとREST APIではポリシーが読み取り専用で表示されます。ルールエンジンのHTTPおよびMQTTコネクターターゲットのテスト、作成、更新時にポリシーが検証されます。委任管理者がルールエンジンリソースを管理する場合や、実行時にアウトバウンド接続を制限する必要がある場合はホストレベルのイグレス制御を使用してください。[SSRF mitigation in Cluster Security](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。
- 管理APIを公開する場合は、ダッシュボード認証情報の代わりにAPIキーを使用し、必要最小限のロールのみを付与し、可能な場合は有効期限を設定してください。[REST API](../api.md) と [System](../dashboard/system.md#api-keys) を参照してください。
- `POST /api/v5/publish` と `POST /api/v5/publish/bulk` へのアクセスは信頼できるサービスのみに制限してください。これらのAPIは管理APIのロールとスコープを使用し、MQTTクライアントの認可ルールは評価しません。認可されたREST呼び出し元はブローカー内の任意のトピックにパブリッシュ可能であり、`publish` スコープはトピック名を制限しません。アプリケーションでトピックレベルの制限が必要な場合は、認可ルールが適用されるMQTTクライアントを使用してください。[REST API](../api.md) を参照してください。
- EMQX Enterpriseを使用している場合は、管理ユーザー向けに [Single Sign-On (SSO)](../dashboard/sso.md) の利用を検討し、可能な場合はIDプロバイダーでMFAを強制してください。
- 定期的なバックアップをスケジュールし、復元手順をリハーサルしてください。証明書やACLファイルがEMQXデータディレクトリ外に保存されている場合は別途バックアップが必要です。[Backup and Restore](../backup-restore.md) を参照してください。
- 監査ログを有効にし、ログやメトリクスをオブザーバビリティスタックに集中管理して異常検知やインシデント対応に活用してください。[Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md) を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後にこのチェックリストを再実行してください。
- 匿名クライアントの拒否、無効な証明書によるTLSハンドシェイク失敗、許可されていないトピックのパブリッシュやサブスクライブの拒否など、期待される失敗モードを本番切り替え前に検証してください。
