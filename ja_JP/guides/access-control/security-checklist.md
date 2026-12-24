# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前に確認するためのものです。セキュリティレイヤーごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初期展開時、主要なトポロジー変更後、および定期的なセキュリティレビューの一環としてご利用ください。

## フェーズ1：インフラストラクチャとOS

- ノードが通常または悪意ある接続負荷下で失敗しないように、オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの `LimitNOFILE` 設定を接続規模に合わせて引き上げてください。
- SYNフラッド保護、接続追跡容量、信頼できるインターフェースのみでのリスナー公開など、長時間接続されるMQTTトラフィックに対してTCPスタックとファイアウォールの強化を行ってください。
- クライアントが実際に必要とするリスナーのみを公開してください。信頼できないネットワークでは、`8883` や `8084` のような暗号化されたリスナーを優先し、`1883` のような平文リスナーは内部または一時的なユースケースに制限してください。詳細は[Listener Configuration](../configuration/listener.md)および[Enable SSL/TLS Connection](../../develop/tls/enable.md)を参照してください。
- クラスター内で使用されるポートマッピングについては、[Cluster Security](../cluster/security.md)を参照し、ノード間ポートをセキュリティグループやファイアウォールルールで制限してください。
- ノードに複数のインターフェースがある場合は、Erlang分散トラフィックをプライベートネットワークインターフェースのみにバインドしてください。
- ロードバランサーやTCPプロキシの背後にEMQXをデプロイする場合は、実際のクライアントIPアドレスやクライアント証明書の詳細が必要なリスナーでのみ[Proxy Protocol](../cluster/lb.md)を有効にしてください。
- リスナーでProxy Protocolが有効な場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーのみに公開してください。EMQXでは `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせてこれを強制します。そうしないと、直接ポートに到達したクライアントが任意のピア証明書フィールドを持つPROXY v2フレームを作成し、任意のIDを偽装できます。
- EMQX 6.3.0以降では、WebSocketリスナー（`ws` または `wss`）が信頼されたプロキシから転送ヘッダーを上書きしてクライアントアドレスやポートを取得する必要がない限り、`proxy_address_header` と `proxy_port_header` は空のデフォルトのままにしてください。
- これらのオプションは適切なパスで設定してください：
  - MQTTリスナー：`listeners.{type}.{name}.websocket`
  - OCPPおよびNATSゲートウェイリスナー：`gateway.<gateway-name>.listeners.{type}.{name}.websocket`
- クライアントがリスナーに直接アクセス可能な場合、任意の設定済みヘッダーを送信できます。これらのヘッダーは、プロキシがクライアント提供値を上書きする場合にのみ信頼してください。値の追加はなりすましを防ぎません。ヘッダーが存在しないか無効な場合、EMQXは対応するTCPピアアドレスまたはポートを使用します。詳細は[Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners)を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを置き換え、すべてのメンバーで同じ高エントロピーのシークレットを使用してください。詳細は[Set Node Cookie](../cluster/security.md#set-node-cookie)を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、その他の秘密情報は厳格なファイル権限と安全なシークレット管理プロセスで保護してください。
- グローバル設定のシークレット型フィールドには可能な限り `file://` 参照を使用してください。たとえば、SSLキーのパスフレーズやコネクターのパスワードを `file:///path/to/secret` に設定すると、コンポーネントがシークレットを使用する際にEMQXがファイルから値を読み込みます。これにより、平文のシークレットが設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理に含まれなくなります。EMQX 6.3.4以降では、ネームスペース設定に直接シークレット値を入力し、それらの値を含むエクスポート済み設定を保護できます。詳細は[Load Secrets from a File](../configuration/secret-from-file.md)を参照してください。
- クラスタリングポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はノード間通信にTLSを有効にしてください。詳細は[Cluster Security](../cluster/security.md)を参照してください。
- ノード追加、ネットワーク移動、デプロイメントトポロジー変更後はファイアウォールルール、証明書、クラスター参加制御を再確認してください。

## フェーズ3：トランスポートセキュリティ

- トラフィックが信頼できないネットワークを越える場合は、本番MQTTリスナーにTLSを使用してください。詳細は[Network and TLS](../network/overview.md)を参照してください。
- 組織のセキュリティ基準に従い、レガシープロトコルバージョンや弱い暗号スイートを無効化し、最終的なリスナー設定をステージング環境で検証してください。
- 信頼されたCAまたは内部PKIが発行した証明書を使用し、有効期限前にローテーションしてください。
- クライアント証明書によるデバイスID検証が必要な場合は相互TLSを有効にしてください。このモデルではTLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。詳細は[X.509 Certificate Authentication](./authn/x509.md)を参照してください。
- ピア証明書フィールドをMQTTのユーザー名またはクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLSを強制してください（`verify = verify_peer`、`fail_if_no_peer_cert = true`）かつ管理するCAバンドルを使用してください。これがないと、クライアントが攻撃者が選んだCN/DNを持つ自己署名証明書を提示して任意のIDを偽装できます。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous` を設定してください。詳細は[Certificate Information Mapping](./authn/x509.md#certificate-information-mapping)を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../../develop/tls/crl.md)や[OCSPスタップリング](../../develop/tls/ocsp.md)を評価してください。
- HTTP認証者、データベース、その他の統合先へのアウトバウンド接続にはTLSを有効にしてください。

## フェーズ4：クライアントアクセス制御とリソース保護

- 公開リスナーを公開する前に少なくとも1つの認証機構を設定してください。デフォルトではEMQXは認証が有効でない場合、すべてのクライアントの接続を許可します。詳細は[Authentication](./authn/authn.md)を参照してください。
- 共有ユーザー名、パスワード、証明書の代わりに、デバイス単位またはアプリケーション単位の資格情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースのID値または認証機構で検証済みの値のみを使用してください。認証機構がクライアント提供フィールドをチェックしない場合は、別途検証するか信頼できるソースの値を使用してください。詳細は[Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials)を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。例として、JWTの `clientid` クレームの検証、証明書フィールドの [`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping) マッピング、HTTP認証者による不一致拒否、または認証者と[Client-Info](./authn/cinfo.md)ルールの組み合わせがあります。これを行わないと：
  - 漏洩した資格情報により、攻撃者が長い[Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md)を持つ無制限のセッションをランダムなクライアントIDで作成し、アイドル状態のパーシステントセッションが蓄積されブローカーのメモリを枯渇させる恐れがあります。
  - 攻撃者が有効な資格情報を持ち、被害者のクライアントIDを知っている場合、被害者のセッションを乗っ取れます。MQTTはクライアントIDのみでセッションを識別・再開するため、同じクライアントIDで接続した攻撃者はEMQXによって被害者を切断されます。MQTT 5.0クライアントの場合、EMQXは理由コード `0x8E`（`Session taken over`）付きの `DISCONNECT` パケットを送信します。
  - `Clean Start = 0` の場合、攻撃者は被害者のセッションを再開し、既存のサブスクリプションを引き継ぎます。EMQXはサブスクリプション作成時に認可を行い、再開時の継承サブスクリプションを再評価しません。そのため攻撃者は自身の認可ルールで拒否されるメッセージも受信可能です。

  クライアントIDを認証済みIDにバインドすることで、接続時に認証機構がID不一致を拒否し、この乗っ取りを防止します。パブリッシュには影響しません。EMQXは現在のIDに対して各パブリッシュ操作を認可するためです。
- 認証機構がユーザー名をチェックしない場合も同様にバインドしてください。例えば、JWTクレームによる `${username}` チェックや、相互TLSを強制するリスナーの [`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping) などです。そうしないとEMQXはクライアントが選択したユーザー名で認可ルールを評価する可能性があります。
- 信頼できないネットワークから接続するクライアントにはMQTTの厳格モード（`mqtt.strict_mode = true`）を有効にしてください。EMQX 6.3.0以降ではデフォルトで有効です。厳格モードではクライアントID、ユーザー名、トピック名、パスワードが有効なUTF-8であり、NUL文字、復帰、改行などの禁止制御文字を含まないことを要求します。厳格モードを無効にすると以下のセキュリティリスクがあります：
  - クライアントIDやユーザー名に復帰や改行が含まれると、複数行テキストログに偽造エントリを注入できます。端末のエスケープシーケンスによりログやCLI出力の表示が変更される恐れもあります。
  - 単一クライアントキックアウトAPI（`DELETE /api/v5/clients/{clientid}`）は、パラメータ検証でNUL文字や無効なUTF-8を含むクライアントIDを拒否します。URLパスでパーセントエンコードされていても同様です。
  - 一括キックアウトAPI（`POST /api/v5/clients/kickout/bulk`）および正確なクライアントID禁止作成API（`POST /api/v5/banned` の `as` が `clientid`）は、NUL文字や無効なUTF-8を含むクライアントIDを対象にできません。NUL文字を含むクライアントIDはJSON内で `\u0000` 表記でもパラメータ検証に失敗します。EMQX 6.3.0–6.3.2ではJSON文字列内の無効なUTF-8シーケンスはデコード時に置換されますが、6.3.3以降は無効なUTF-8を含むリクエストは拒否されます。
  - NUL文字を含むクライアントIDは `emqx ctl clients kick` のコマンドライン引数として渡せません。

  MQTT仕様ではパスワードフィールドに任意のバイト列を許容します。無効なUTF-8や禁止制御文字を含むバイナリパスワードを使用するクライアントがある場合は、そのクライアント専用のリスナーを別の[ゾーン](../configuration/configuration.md#zone-override)で設定し、`zones.<zone_name>.mqtt.strict_mode = false` にしてください。詳細は[Strict MQTT Packet Validation](../configuration/mqtt.md#strict-mqtt-packet-validation)の例を参照してください。クライアントIDを認証済みIDにバインドし、クライアントIDとユーザー名の許可文字を制限してください。

  例えば、パスワード認証の前に[Client-Info](./authn/cinfo.md#validate-client-id-and-username-formats)認証機構を配置し、`regex_match(clientid, '^[A-Za-z0-9_-]+\z')` と `regex_match(username, '^[A-Za-z0-9_-]+\z')` で両者の形式をチェックし、いずれかが不正なら接続を拒否するよう設定します。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPの充電ポイントID、GB/T 32960車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを導出する場合があります。プロトコルメッセージにパスワードなどの秘密資格情報が含まれない場合は、信頼できるネットワークからのみゲートウェイリスナーにアクセスを許可してください。詳細は[Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities)を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合は、ソースフィールドが検証済みである場合に限り抽出属性を使用してください。信頼できるJWT発行者やHTTP認証サービスが検証済みのIDに基づいて設定または検証した属性も使用可能です。EMQXは認証前に `mqtt.client_attrs_init` で設定された属性をクライアント提供フィールドから抽出します。詳細は[Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes)を参照してください。
- X.509、JWT、SCRAM、または安全なデータベースに裏付けられたパスワード認証など、信頼モデルに合った認証機構を選択してください。
- パスワード認証を使用する場合は、平文ではなくソルト付きパスワードハッシュを保存し、`bcrypt` や `pbkdf2` のような強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには、認証と認可に必要なデータの読み取り専用アクセスのみを付与してください。EMQXはSQLバックエンドでプリペアドステートメントの `SELECT` 文を実行し、MongoDBバックエンドは `find` クエリを発行し、Redis認証・認可用の `cmd` はそれぞれ `HGET` と `HMGET` または `HMGET` と `HGETALL` のみを受け付けます。書き込みや管理権限があると、攻撃者が資格情報を入手した場合や誤ったカスタムクエリにより認証データや認可ルールを変更される恐れがあります。テーブル作成やレコード管理は別の管理アカウントを使用してください。詳細は[Authentication](./authn/authn.md)および[Authorization](./authz/authz.md)を参照してください。
- トピック権限は可能な限り狭く定義し、ワイルドカードの使用は慎重に確認してください。詳細は[Authorization](./authz/authz.md)を参照してください。
- 認可トピックテンプレート内で `${clientid}`、`${username}`、`${client_attrs.X}` を使用する場合、補間値にこれらの文字が含まれる必要がない限り、`authorization.topic_template_allow.plus`、`authorization.topic_template_allow.hash`、`authorization.topic_template_allow.slash` は `false` に設定してください。EMQX 6.3.0以降のデフォルト設定で、これによりクライアント由来の値にMQTTトピックワイルドカード（`+`、`#`）やトピック区切り文字（`/`）が含まれても、ルールがマッチするトピックフィルターの範囲が拡大されることを防ぎます。例えば、クライアントIDが `+` や `tenantA/+` の場合、`clients/${clientid}/data` に代入するとクライアントの割り当てトピックサブツリー外へのアクセスを許可してしまいます。
- 追加の安全策として、認可トピックテンプレートで使用するクライアントID値を事前に検証してください。[Client-Info](./authn/cinfo.md)ルールやJWTクレームパターンで厳格な形式を強制するか、HTTP認証者で非準拠値を拒否する設定も可能です。組み込みの検証とセキュリティプロファイルの挙動については[Topic Placeholders](./authz/authz.md#topic-placeholders)を参照してください。
- リスナーのマウントポイントで使用するクライアント由来の値も検証してください。詳細は[Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint)を参照してください。マウントポイントで `${client_attrs.tns}` を使ってテナントを分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true` を設定し、管理者が作成したネームスペースのクライアントのみを受け入れてください。詳細は[Create a Namespace](../multi-tenancy/create-namespace.md)を参照してください。
- 各[Republishアクション](../../develop/data-integration/rule-get-started.md#add-republish-action)の**トピック**テンプレートを確認してください。EMQXは再パブリッシュされたメッセージを元のパブリッシャーの権限で認可しません。固定のターゲットトピックを使用するか、固定プレフィックスとテンプレート変数が生成できるサフィックスを制限してください。ペイロードフィールドやクライアントIDなどクライアント制御値を直接ターゲットトピックに使うことは避けてください。
- 認証や認可で値を制御していない限り、アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使用しないでください。代わりにリクエストボディで値を送信してください。これはHTTP[認証者](./authn/http.md)、HTTP[認可者](./authz/http.md)、および[HTTPアクション](../../develop/data-integration/data-bridge-webhook.md#build-requests-from-rule-results)に適用されます。パスの値はHTTPサーバーやリバースプロキシが選択するリソースを変える可能性があります。
  - HTTP認証者：認証判断前にリクエストを送信するため、クライアントID、ユーザー名、パスワード、未検証フィールド由来のクライアント属性などクライアント提供値は、他の機構で検証済みでない限り信頼しないでください。
  - HTTP認可者：`${topic}` はクライアント由来でまだ認可されていません。`${clientid}` と `${username}` は認証者が認証済みIDにバインドした場合のみ制御されます。クライアントIDとユーザー名のバインドに関する上記2つの推奨事項を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどのメッセージデータはパブリッシュクライアント由来です。URLのクエリ文字列やパスも同様です。認可で送信元トピックを信頼できるパブリッシャーに限定するか、ルールで値を事前に厳格なパターンでチェックする場合にのみ、こうしたプレースホルダーを使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなど外部サービスへのアウトバウンドリクエストを設計する際は、各シークレットをEMQXが機密として認識するフィールドまたはヘッダーに格納してください。これにより、関連ログ、トレース、設定APIレスポンスなどのEMQXのマスキングロジックで値が `******` と表示されます。マスキングはフィールドまたはヘッダー名で制御されます。HTTPヘッダーに資格情報を置く場合は、EMQXが常にマスクする標準の `Authorization`（または `Proxy-Authorization`）ヘッダーを使用してください。その他の設定フィールドでは、`password`、`token`、`secret`、`secret_key`、`jwt` のような認識される機密キー名を使用してください。`x-custom-secret` のような非標準カスタムヘッダーや慣例外のフィールド名は認識されず、`debug` レベルログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールは削除または調整してください。
- ファイルベースのACLでは、適切な場合はデフォルト拒否の姿勢を採用してください。例えばルールの末尾に `{deny, all}` を置き、`authorization.no_match = deny` を設定します。詳細は[Use ACL File](./authz/file.md)を参照してください。
- 信頼できないまたは公開ネットワークに公開するブローカーでは、`authorization.deny_action = disconnect`（デフォルトは `ignore`）の設定を検討してください。クライアントが認可されていないトピックへのパブリッシュやサブスクライブを試みた場合、EMQXは接続を維持せず切断します。[flapping detection](./flapping-detect.md)と組み合わせると、繰り返し再接続して認可拒否を引き起こすクライアントを自動的に禁止できます。`deny_action` はグローバル設定であるため、認可されていない操作を試みる正当なクライアントも切断されます。クライアントが通常は認可済みトピックのみでパブリッシュ・サブスクライブする場合に適用してください。再接続の嵐で誤って禁止されないようにフラッピング検出の閾値を調整してください。詳細は[Authorization](./authz/authz.md)を参照してください。
- 認可キャッシュ設定と認可者の順序を確認し、ポリシー変更が期待通りに反映されるようにしてください。
- 不正または悪意あるクライアントの影響を軽減するため、MQTTリソース使用量を制限してください。パケットサイズ、トピックレベル数、サブスクリプション数、インフライトウィンドウ、キューイングメッセージ数などの制限を確認してください。詳細は[MQTT Configuration](../configuration/mqtt.md)を参照してください。
- 必要に応じてリスナーレベルのレート制御を適用し、接続やパブリッシュのバーストを制限してください。詳細は[Rate Limiter Configuration](../configuration/limiter.md)を参照してください。
- 必要に応じて[禁止クライアント](./blacklist.md)および[フラッピング検出](./flapping-detect.md)を使用して悪質または不安定なクライアントを制御してください。
- [Message Queue](../../develop/message-queue/message-queue-concept.md)または[MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md)が有効な場合は、`$queue/` と `$stream/` ネームスペース（非推奨の `$q/` と `$s/` プレフィックスを含む）に対して個別の認可ルールを定義してください。EMQXは完全なプレフィックス付きサブスクリプショントピックフィルターを認可し、`$queue/<name>/` や `$stream/<name>/` の後の `<topic_filter>` 部分を個別に認可しません。`#` や `+/#` のルールは `$` で始まるフィルターにはマッチしません。自動作成が有効な場合、この `<topic_filter>` 部分を制限してください。これは新しいキューやストリームが受信・保存するパブリッシュメッセージを決定します。詳細は[Message Queue Security Considerations](../../develop/message-queue/message-queue-concept.md#security-considerations)および[MQTT Streams Security Considerations](../../develop/mqtt-stream/mqtt-stream-concept.md#security-considerations)を参照してください。
- Cluster Linkingが有効な場合は、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/` 制御ネームスペースを専用のCluster LinkingクライアントIDに制限し、それ以外は拒否してください。詳細は[Secure Cluster Linking](../../develop/cluster-linking/security.md)を参照してください。

## フェーズ5：管理とメンテナンス

- 本番使用前にデフォルトのダッシュボードパスワードを変更し、管理アクセス権を持つユーザーを確認してください。詳細は[System](../dashboard/system.md)を参照してください。
- ダッシュボードは信頼できるネットワーク内に限定してください。管理者アクセスにはHTTPSを推奨し、可能な限りダッシュボードリスナーをlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。詳細は[Dashboard Configuration](../configuration/dashboard.md)を参照してください。
- 設定ファイルで `rule_engine.ssrf` を設定してください。EMQX 6.3.4以降、ダッシュボードとREST APIはこのポリシーを読み取り専用として表示します。ポリシーはHTTPおよびMQTTコネクターのターゲットをテスト、作成、更新時に検証します。委任管理者がルールエンジンリソースを管理する場合や、実行時のアウトバウンド接続を制限する必要がある場合はホストレベルのイグレス制御を使用してください。詳細は[SSRF mitigation in Cluster Security](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)を参照してください。
- 管理APIを公開する場合は、ダッシュボード資格情報の代わりにAPIキーを使用し、必要最小限のロールを付与し、可能な限り有効期限を設定してください。詳細は[REST API](../api.md)および[System](../dashboard/system.md#api-keys)を参照してください。
- `POST /api/v5/publish` および `POST /api/v5/publish/bulk` へのアクセスは信頼できるサービスのみに限定してください。これらのAPIは管理APIのロールとスコープを使用し、MQTTクライアントの認可ルールを評価しません。認可されたREST呼び出し元はブローカー内の任意のトピックにパブリッシュ可能であり、`publish` スコープはトピック名を制限しません。アプリケーションでトピックレベルの制限が必要な場合は、認可ルールが適用されるMQTTクライアントを使用してください。詳細は[REST API](../api.md)を参照してください。
- EMQX Enterpriseを使用している場合は、管理ユーザー向けに[シングルサインオン（SSO）](../dashboard/sso.md)を検討し、可能な場合はIDプロバイダーで多要素認証（MFA）を強制してください。
- 定期的なバックアップをスケジュールし、リストア手順をリハーサルしてください。証明書やACLファイルがEMQXデータディレクトリ外に保存されている場合は別途バックアップが必要です。詳細は[Backup and Restore](../backup-restore.md)を参照してください。
- 監査ログが利用可能な場合は有効にし、異常検知やインシデント対応のためにログやメトリクスをオブザーバビリティスタックに集約してください。詳細は[Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md)を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後にこのチェックリストを再実行してください。
- 匿名クライアント拒否、無効証明書によるTLSハンドシェイク失敗、許可外トピックへのパブリッシュやサブスクライブ拒否など、想定される失敗モードを本番切り替え前に検証してください。
