# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前に確認するためのものです。セキュリティ層ごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初回展開時、トポロジーの大幅な変更後、および定期的なセキュリティレビューの一環としてご利用ください。

## フェーズ1：インフラストラクチャとOS

- オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの `LimitNOFILE` 設定を、接続規模に合わせて引き上げ、ノードが通常または悪意のある接続負荷下で失敗しないようにします。
- 長時間接続されるMQTTトラフィックに対応するため、TCPスタックとファイアウォールの設定を強化します。SYNフラッド保護、接続追跡容量、信頼できるインターフェースのみでのリスナー公開などを含みます。
- クライアントが実際に必要とするリスナーのみを公開します。信頼できないネットワークでは、`8883` や `8084` のような暗号化されたリスナーを優先し、`1883` のような平文リスナーは内部または一時的なユースケースに限定してください。[Listener Configuration](../configuration/listener.md) および [Enable SSL/TLS Connection](../network/emqx-mqtt-tls.md) を参照してください。
- ノード間通信に使用するポートはセキュリティグループやファイアウォールルールで制限します。クラスター内部で使用されるポートマッピングについては [Cluster Security](../cluster/security.md) を参照してください。
- ノードに複数のインターフェースがある場合、Erlang分散トラフィックはプライベートネットワークインターフェースのみにバインドします。
- EMQXをロードバランサーやTCPプロキシの背後に配置する場合、実際のクライアントIPアドレスやクライアント証明書情報が必要なリスナーにのみ [Proxy Protocol](../cluster/lb.md) を有効にします。
- Proxy Protocolをリスナーで有効にした場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーにのみ公開します。EMQXでは `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせて強制してください。これを怠ると、ポートに直接アクセスしたクライアントが任意のpeer-certフィールドを持つPROXY v2フレームを作成し、任意のIDを偽装できます。
- WebSocketリスナー（`ws` または `wss`）が `x-forwarded-for` ヘッダーを書き換える信頼できるプロキシの背後にない場合、`listeners.{type}.{name}.websocket.proxy_address_header = ""`（および `websocket.proxy_port_header = ""`）に設定してください。これにより、IPベースの認可ルール、禁止クライアント、フラッピング検出、監査ログが実際のTCPピアアドレスを使用します。ヘッダーが有効な場合、派生元のIPはクライアント提供のものとなり、信頼できるプロキシが上書きしない限り保護されません。プロキシがインバウンドヘッダーに追記するだけでは保護されません。[Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners) を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを変更し、すべてのメンバーで同じ高エントロピーのシークレットを使用してください。[Set Node Cookie](../cluster/security.md#set-node-cookie) を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、その他の秘密情報は厳格なファイル権限と安全なシークレット管理プロセスで保護してください。
- グローバル設定のシークレット型フィールドには可能な限り `file://` 参照を使用してください。たとえば、SSLキーのパスフレーズやコネクターのパスワードを `file:///path/to/secret` に設定すると、EMQXは起動時および設定リロード時にファイルから値を読み込みます。これにより、平文の秘密情報が設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理に含まれなくなります。EMQX 6.2.4以降、ネームスペース設定に直接シークレット値を入力し、これらの値を含むエクスポート設定を保護してください。[Load Secrets from a File](../configuration/secret-from-file.md) を参照してください。
- クラスタリングポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はノード間通信にTLSを有効にしてください。[Cluster Security](../cluster/security.md) を参照してください。
- ノード追加、ネットワーク移動、デプロイメントトポロジー変更後はファイアウォールルール、証明書、クラスター参加制御を再確認してください。

## フェーズ3：トランスポートセキュリティ

- 本番MQTTリスナーでは、トラフィックが信頼できないネットワークを越える場合はTLSを使用してください。[Network and TLS](../network/overview.md) を参照してください。
- 組織のセキュリティ基準に従い、レガシープロトコルバージョンや弱い暗号スイートを無効化し、ステージング環境で最終的なリスナー設定を検証してください。
- 信頼できるCAまたは内部PKIが発行した証明書を使用し、有効期限前にローテーションしてください。
- デバイスのIDをクライアント証明書で検証する場合は相互TLSを有効にします。このモデルではTLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。[X.509 Certificate Authentication](./authn/x509.md) を参照してください。
- ピア証明書フィールドをMQTTのユーザー名やクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLSを強制してください（`verify = verify_peer`、`fail_if_no_peer_cert = true`）。CAバンドルは自社管理のものを使用してください。これがないと、クライアントは攻撃者が選択したCN/DNを持つ自己署名証明書を提示し、任意のIDを偽装できます。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous` を設定してください。[Certificate Information Mapping](./authn/x509.md#certificate-information-mapping) を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../network/crl.md) または [OCSPスタップリング](../network/ocsp.md) の導入を検討してください。
- HTTP認証者、データベース、その他の統合先など外部リソースへのアウトバウンド接続にはTLSを有効にしてください。

## フェーズ4：クライアントアクセス制御とリソース保護

- パブリックリスナーを公開する前に少なくとも1つの認証機構を設定してください。認証が有効でない場合、EMQXはすべてのクライアントの接続を許可します。[Authentication](./authn/authn.md) を参照してください。
- 共有のユーザー名、パスワード、証明書ではなく、デバイス単位またはアプリケーション単位の資格情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースからのID値または認証者が検証した値のみを使用してください。認証者がクライアント提供フィールドを検証しない場合は、別途検証するか信頼できるソースの値を使用してください。[Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials) を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。例として、JWTの `clientid` クレーム検証、証明書フィールドの [`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping) マッピング、HTTP認証者による不一致拒否、または認証者と [Client-Info](./authn/cinfo.md) ルールの組み合わせがあります。これをしないと以下のリスクがあります：
  - 資格情報が漏洩すると、攻撃者は長い [Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md) を持つランダムなクライアントIDで無制限にセッションを作成でき、アイドル状態の永続セッションが蓄積してブローカーのメモリを枯渇させる恐れがあります。
  - 攻撃者が有効な資格情報を持ち、被害者のクライアントIDを知っている場合、被害者のセッションを乗っ取れます。MQTTはクライアントIDのみでセッションを識別・再開します。攻撃者が同じクライアントIDで接続すると、EMQXは被害者を切断します。MQTT 5.0クライアントの場合、EMQXは理由コード `0x8E`（`Session taken over`）付きの `DISCONNECT` パケットを送信します。
  - `Clean Start = 0` の場合、攻撃者は被害者のセッションを再開し、既存のサブスクリプションを引き継ぎます。EMQXはサブスクリプション作成時に認可を行い、再開時の継承サブスクリプションを再評価しません。したがって攻撃者は自身の認可ルールで拒否されるメッセージも受信できます。

  クライアントIDを認証済みIDにバインドすると、接続時にID不一致を認証機構が拒否し、この乗っ取りを防止します。パブリッシュは現在のIDで認可されるため、この継承サブスクリプションのリスクはありません。
- 認証者がユーザー名を検証しない場合も同様にバインドしてください。例えば、JWTクレームチェックで `${username}` を検証するか、相互TLSを強制するリスナーで [`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping) を使用します。そうしないと、EMQXはクライアントが選択したユーザー名で認可ルールを評価する可能性があります。
- 信頼できないネットワークから接続するクライアントにはMQTTの厳格モード（`mqtt.strict_mode = true`）を有効にしてください。EMQX 6.3.0未満のバージョンではデフォルトで無効です。有効にすると、無効なUTF-8や制御文字（ヌル文字を含む）を含むクライアントID、ユーザー名、トピック名を拒否します。無効化すると以下のセキュリティリスクがあります：
  - クライアントIDやユーザー名に改行コードが含まれると、複数行テキストログに偽造エントリを注入できます。端末のエスケープシーケンスによりログやCLI出力の表示が変わることもあります。
  - 単一クライアントキックアウトAPI（`DELETE /api/v5/clients/{clientid}`）は、パラメータ検証時にヌル文字や無効なUTF-8を含むクライアントIDを拒否します（URLパスでパーセントエンコードされていても）。
  - JSONリクエストのデコードは無効なUTF-8を置換するため、バルクキックアウトAPI（`POST /api/v5/clients/kickout/bulk`）やクライアントID禁止作成（`POST /api/v5/banned` の `as` を `clientid` に設定）で正確に一致しません。
  - ヌル文字を含むクライアントIDは `emqx ctl clients kick` のコマンドライン引数として渡せません。ヌル文字はJSON文字列で `\u0000` と表現可能です。

  MQTT仕様ではパスワードフィールドに任意のバイト列を許容しています。厳格モードではEMQXはパスワードをUTF-8文字列として検証します。無効なUTF-8や禁止制御文字を含むバイナリパスワードを使用する必要があるクライアントのみ、厳格モードを無効にしてください。専用リスナーを別の [Zone](../configuration/configuration.md#zone-override) で設定し、`zones.<zone_name>.mqtt.strict_mode = false` にします。クライアントIDとユーザー名は認証済みIDにバインドし、許可する文字を制限してください。

  例として、パスワード認証の前に [Client-Info](./authn/cinfo.md#validate-client-id-and-username-formats) 認証者を配置し、`regex_match(clientid, '^[A-Za-z0-9_-]+\z')` と `regex_match(username, '^[A-Za-z0-9_-]+\z')` で両者の形式を検証し、いずれかが不正なら接続を拒否します。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPのチャージポイントID、GB/T 32960の車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを派生させる場合があります。パスワードなどの秘密資格情報を含まないプロトコルメッセージの場合、ゲートウェイリスナーに到達できるのは信頼できるネットワークのみに制限してください。[Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities) を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合、属性の元となるフィールドが検証済みである場合に限り使用してください。信頼できるJWT発行者やHTTP認証サービスが検証・設定した属性も使用可能です。EMQXは認証前に `mqtt.client_attrs_init` で設定されたクライアント提供フィールドから属性を抽出します。[Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes) を参照してください。
- X.509、JWT、SCRAM、パスワード認証（安全なデータベースバックエンド）など、信頼モデルに合った認証機構を選択してください。
- パスワード認証を使用する場合は平文ではなくソルト付きパスワードハッシュを保存し、`bcrypt` や `pbkdf2` のような強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには認証・認可に必要なデータの読み取り専用アクセスを付与してください。EMQXは認証・認可に必要なデータのみ読み取ります。SQLバックエンドはプリペアドステートメントで `SELECT` を実行し、MongoDBバックエンドは `find` クエリを発行し、Redis認証・認可用 `cmd` は `HGET` と `HMGET` または `HMGET` と `HGETALL` のみを受け入れます。書き込みや管理権限があると、攻撃者が資格情報を入手した場合や誤ったカスタムクエリで認証データや認可ルールを変更される恐れがあります。テーブル作成やレコード管理には別の管理アカウントを使用してください。[Authentication](./authn/authn.md) および [Authorization](./authz/authz.md) を参照してください。
- トピック権限は可能な限り狭く定義し、ワイルドカードの使用は慎重にレビューしてください。[Authorization](./authz/authz.md) を参照してください。
- ACLトピックテンプレート内で `${clientid}`、`${username}`、`${client_attrs.X}` を使用する場合（[Authorization Placeholders](./authz/authz.md#authorization-placeholders) 参照）、これらのID値にMQTTトピックのワイルドカード（`+`、`#`）やトピック区切り文字（`/`）が含まれないよう検証してください。未検証のIDが `clients/${clientid}/data` のようなテンプレートに代入され、クライアントIDが `+` の場合はすべての他クライアントのサブトピックにアクセス可能になるなど、権限範囲を逸脱します。上流で厳格なID形式を強制し、[Client-Info](./authn/cinfo.md) ルール、JWTクレームパターン、HTTP認証者での拒否などを利用し、ACLに頼らず接続を拒否してください。
- リスナーのマウントポイントにクライアント由来の値を使用する場合は検証してください。[Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint) を参照。マウントポイントで `${client_attrs.tns}` を使いテナント分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true` を設定し、管理者が作成したネームスペースのクライアントのみ受け入れてください。[Create a Namespace](../multi-tenancy/create-namespace.md) を参照。
- 各 [Republishアクション](../../develop/data-integration/rule-get-started.md#add-republish-action) のトピックテンプレートを確認してください。EMQXはメッセージ再パブリッシュ時に元のパブリッシャーの権限をチェックしません。テンプレートに `${payload.target}` のようなクライアント制御値を使うと、ルールをトリガーしたクライアントが送信先トピックを操作でき、直接パブリッシュできないトピックに送信される恐れがあります。固定の送信先トピックまたは固定トピックプレフィックスを使い、ペイロードから送信先トピックを取得しないでください。
- 認証や認可で制御されていない限り、アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使用しないでください。値はリクエストボディに送信してください。これはHTTP [認証者](./authn/http.md)、HTTP [認可者](./authz/http.md)、および [HTTPアクション](../../develop/data-integration/data-bridge-webhook.md) に適用されます。パスの値はHTTPサーバーやリバースプロキシが選択するリソースを変える可能性があります。
  - HTTP認証者：認証判断前にリクエストを送信するため、クライアントID、ユーザー名、パスワード、未検証フィールド由来のクライアント属性などは信頼できないものとして扱います。
  - HTTP認可者：`${topic}` はクライアント由来でまだ認可されていません。`${clientid}` と `${username}` は認証者が認証済みIDにバインドした場合のみ制御されます。クライアントIDとユーザー名のバインドに関する上記2つの推奨を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどのメッセージデータはパブリッシュクライアント由来です。URLのクエリ文字列やパスにも適用されます。認可が信頼できるパブリッシャーに限定している場合や、ルールが厳格なパターンで値を検査する場合（例：`WHERE` 条件）にのみプレースホルダーを使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなど外部サービスへのアウトバウンドリクエスト設計時は、EMQXが機密情報として認識するフィールドやヘッダーにシークレットを格納してください。これにより、関連ログ、トレース、設定APIレスポンスで値が `******` にマスクされます。マスクはフィールド名やヘッダー名で制御されます。HTTPヘッダーに資格情報を置く場合は標準の `Authorization`（または `Proxy-Authorization`）ヘッダーを使用してください。EMQXは常にこれらをマスクします。その他の設定フィールドでは、`password`、`token`、`secret`、`secret_key`、`jwt` のような認識済みの機密キー名を使用してください。`x-custom-secret` のような非標準カスタムヘッダーや慣例外のフィールド名は認識されず、`debug` レベルのログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールを削除または調整してください。
- ファイルベースのACLでは、適切な場合はデフォルト拒否の姿勢を採用し、ルールの末尾に `{deny, all}` を付けるか、`authorization.no_match = deny` を設定してください。[Use ACL File](./authz/file.md) を参照してください。
- 信頼できないまたはパブリックネットワークに公開するブローカーでは、`authorization.deny_action = disconnect`（デフォルトは `ignore`）の設定を検討してください。クライアントが認可されていないトピックへのパブリッシュやサブスクライブを試みた場合、EMQXは接続を切断します。これに [flapping detection](./flapping-detect.md) を組み合わせると、繰り返し接続し認可拒否を引き起こすクライアントは自動的に禁止されます。`deny_action` はグローバル設定であり、誤って拒否された正当なクライアントも切断されるため、クライアントが通常許可されたトピックのみを使用する場合に適用してください。フラッピング検出の閾値は通常の再接続時の誤禁止を避けるよう調整してください。[Authorization](./authz/authz.md) を参照してください。
- 認可キャッシュ設定と認可者の順序を見直し、ポリシー変更が期待通りに反映されるようにしてください。
- MQTTリソース使用量を制限し、不正または悪意のあるクライアントの影響を軽減してください。パケットサイズ、トピックレベル数、サブスクリプション数、インフライトウィンドウ、キューイングメッセージ数などの制限を確認してください。[MQTT Configuration](../configuration/mqtt.md) を参照してください。
- 接続やパブリッシュのバーストを制限するために必要に応じてリスナーレベルのレート制御を適用してください。[Rate Limiter Configuration](../configuration/limiter.md) を参照してください。
- 必要に応じて [Banned Clients](./blacklist.md) と [Flapping Detect](./flapping-detect.md) を使用して悪質または不安定なクライアントを制御してください。
- [Message Queue](../../develop/message-queue/message-queue-concept.md) または [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) を有効にしている場合、`$queue/` と `$stream/` ネームスペース（廃止予定の `$q/` と `$s/` プレフィックスも含む）に対して別個の認可ルールを定義してください。EMQXは接頭辞付きのサブスクリプショントピックフィルター全体を認可し、`$queue/<name>/` や `$stream/<name>/` の後の `<topic_filter>` 部分を個別に認可しません。`#` や `+/#` のルールは `$` で始まるフィルターにはマッチしません。自動作成が有効な場合、この `<topic_filter>` 部分を制限してください。これは新しいキューやストリームが受信・保存するメッセージを決定するためです。[Message Queue Security Considerations](../../develop/message-queue/message-queue-concept.md#security-considerations) および [MQTT Streams Security Considerations](../../develop/mqtt-stream/mqtt-stream-concept.md#security-considerations) を参照してください。
- クラスターリンクが有効な場合、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/` コントロールネームスペースを専用のクラスターリンククライアントIDに制限し、それ以外は拒否してください。[Secure Cluster Linking](../../develop/cluster-linking/security.md) を参照してください。

## フェーズ5：管理とメンテナンス

- 本番利用前にデフォルトのダッシュボードパスワードを変更し、管理者アクセス権を確認してください。[System](../dashboard/system.md) を参照してください。
- ダッシュボードは信頼できるネットワーク内に限定し、管理者アクセスにはHTTPSを推奨します。可能な場合はダッシュボードリスナーをlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。[Dashboard Configuration](../configuration/dashboard.md) を参照してください。
- ルールエンジンのSSRFポリシーを有効にしてください。委任管理者がルールエンジンリソースを作成・変更できる場合や、すべてのコネクタータイプのアウトバウンドトラフィックを制限する必要がある場合はホストレベルのイーグレス制御を追加してください。[SSRF mitigation in Cluster Security](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。
- 管理APIを公開する場合は、ダッシュボードの資格情報ではなくAPIキーを使用し、必要最小限のロールを付与し、可能な限り有効期限を設定してください。[REST API](../api.md) および [System](../dashboard/system.md#api-key) を参照してください。
- EMQX Enterpriseを使用している場合は、管理ユーザー向けに [シングルサインオン（SSO）](../dashboard/sso.md) を検討し、利用可能な場合はIDプロバイダーで多要素認証（MFA）を強制してください。
- 定期的なバックアップをスケジュールし、復元手順をリハーサルしてください。証明書やACLファイルがEMQXデータディレクトリ外に保存されている場合は別途バックアップが必要です。[Backup and Restore](../backup-restore.md) を参照してください。
- 監査ログを有効にし、異常検知やインシデント対応のためにログやメトリクスをオブザーバビリティスタックに集約してください。[Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md) を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後にこのチェックリストを再実行してください。
- 匿名クライアント拒否、無効証明書によるTLSハンドシェイク失敗、許可されていないトピックへのパブリッシュやサブスクライブ拒否など、想定される失敗モードを本番切り替え前に検証してください。
