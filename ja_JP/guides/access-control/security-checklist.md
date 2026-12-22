# セキュリティチェックリスト

このチェックリストは、EMQXのデプロイメントを本番トラフィックに公開する前に確認するためのものです。セキュリティ層ごとに整理されており、オペレーティングシステムからダッシュボードまでの全経路を検証できます。初回展開時、トポロジーの大幅な変更後、および定期的なセキュリティレビューの一環としてご利用ください。

## フェーズ1：インフラストラクチャとOS

- オペレーティングシステムのファイルディスクリプタ制限およびサービスレベルの `LimitNOFILE` 設定を、接続規模に合わせて引き上げ、ノードが通常または悪意のある接続負荷で失敗しないようにします。
- SYNフラッド保護、接続追跡容量、信頼できるインターフェースのみにリスナーを公開するなど、長時間接続されるMQTTトラフィック向けにTCPスタックとファイアウォールの設定を強化します。
- クライアントが実際に必要とするリスナーのみを公開します。信頼できないネットワークでは、`8883` や `8084` のような暗号化されたリスナーを優先し、`1883` のような平文リスナーは内部または移行用ユースケースに限定してください。[Listener Configuration](../configuration/listener.md) および [Enable SSL/TLS Connection](../network/emqx-mqtt-tls.md) を参照してください。
- クラスター内で使用されるポートマッピングについては、セキュリティグループやファイアウォールルールでノード間ポートを制限します。[Cluster Security](../cluster/security.md) を参照してください。
- ノードに複数のインターフェースがある場合は、Erlang分散トラフィックをプライベートネットワークインターフェースのみにバインドします。
- ロードバランサーやTCPプロキシの背後にEMQXをデプロイする場合、実際のクライアントIPアドレスやクライアント証明書情報が必要なリスナーのみに [Proxy Protocol](../cluster/lb.md) を有効にします。
- リスナーでProxy Protocolが有効な場合、そのアドレスとポートは指定されたプロキシまたはロードバランサーにのみ公開してください。EMQXでは `listeners.{type}.{name}.access_rules = ["allow <trusted-LB-CIDR>", "deny all"]` とネットワークレベルの制御（ファイアウォール、プライベートネットワーク、Unixソケット）を組み合わせてこれを強制します。そうしないと、ポートに直接アクセスしたクライアントが任意のpeer-certフィールドを持つPROXY v2フレームを作成し、任意のIDをなりすます可能性があります。
- EMQX 6.3.0以降では、WebSocketリスナー（`ws` または `wss`）が信頼できるプロキシから転送ヘッダーを上書きしてクライアントアドレスやポートを取得する必要がない限り、`proxy_address_header` と `proxy_port_header` は空のデフォルトのままにしてください。
- これらのオプションは適切なパスで設定します：
  - MQTTリスナー：`listeners.{type}.{name}.websocket`
  - OCPPおよびNATSゲートウェイリスナー：`gateway.<gateway-name>.listeners.{type}.{name}.websocket`
- クライアントがリスナーに直接アクセスできる場合、任意の設定済みヘッダーを送信可能です。これらのヘッダーは、プロキシがクライアント提供値を上書きする場合にのみ信頼してください。値の追加だけではなりすましを防げません。ヘッダーが存在しないか無効な場合、EMQXは対応するTCPピアアドレスまたはポートを使用します。[Forwarded Client Address](../configuration/listener.md#forwarded-client-address-websocket-listeners) を参照してください。

## フェーズ2：Erlangとクラスター

- クラスター内のすべてのノードでデフォルトのノードクッキーを置き換え、すべてのメンバーで同じ高エントロピーの秘密を使用します。[Set Node Cookie](../cluster/security.md#set-node-cookie) を参照してください。
- `emqx.conf`、ACLファイル、証明書、秘密鍵、その他の秘密情報は厳格なファイル権限と安全なシークレット管理プロセスで保護します。
- グローバル設定の秘密型フィールドには可能な限り `file://` 参照を使用します。例えば、SSLキーのパスフレーズやコネクターのパスワードを `file:///path/to/secret` に設定すると、EMQXは起動時および設定リロード時にファイルから値を読み込みます。これにより、平文の秘密が設定ファイル、APIリクエストボディ、設定バックアップ、バージョン管理から除外されます。EMQX 6.3.4以降は、名前空間設定に直接秘密値を入力し、それを含むエクスポート設定を保護できます。[Load Secrets from a File](../configuration/secret-from-file.md) を参照してください。
- クラスター間通信のポートは内部に限定し、トラフィックが信頼度の低いネットワークやパブリッククラウド境界を越える場合はTLSを有効にします。[Cluster Security](../cluster/security.md) を参照してください。
- ノード追加、ネットワーク移動、デプロイメントトポロジー変更後は、ファイアウォールルール、証明書、クラスター参加制御を再確認してください。

## フェーズ3：トランスポートセキュリティ

- トラフィックが信頼できないネットワークを越える場合は、本番MQTTリスナーでTLSを使用してください。[Network and TLS](../network/overview.md) を参照してください。
- 組織のセキュリティ基準に従い、レガシープロトコルバージョンや弱い暗号スイートを無効化し、最終的なリスナー設定をステージング環境で検証してください。
- 信頼されたCAまたは内部PKIが発行した証明書を使用し、有効期限前にローテーションしてください。
- クライアント証明書によるデバイスID検証が必要な場合は相互TLSを有効にします。このモデルでは、TLSハンドシェイク中にクライアント証明書チェーンと証明書の存在を検証します。[X.509 Certificate Authentication](./authn/x509.md) を参照してください。
- ピア証明書フィールドをMQTTのユーザー名やクライアントIDにマッピングする場合（`peer_cert_as_username` / `peer_cert_as_clientid`）、リスナーは必ずmTLS（`verify = verify_peer`、`fail_if_no_peer_cert = true`）をCAバンドルを使って強制してください。これがないと、クライアントが攻撃者が選んだCN/DNを持つ自己署名証明書を提示し、任意のIDをなりすます可能性があります。空のユーザー名の場合の追加対策として、`listeners.{type}.{name}.enable_authn = quick_deny_anonymous` を設定してください。[Certificate Information Mapping](./authn/x509.md#certificate-information-mapping) を参照してください。
- 証明書失効が重要な環境では、[CRLチェック](../network/crl.md) または [OCSPスタップリング](../network/ocsp.md) の導入を検討してください。
- HTTP認証器、データベース、その他の統合先へのアウトバウンド接続にはTLSを有効にしてください。

## フェーズ4：クライアントアクセス制御とリソース保護

- パブリックリスナーを公開する前に少なくとも1つの認証機構を設定してください。認証が有効でない場合、EMQXはすべてのクライアントの接続を許可します。[Authentication](./authn/authn.md) を参照してください。
- 共有ユーザー名、パスワード、証明書よりも、デバイス単位またはアプリケーション単位の認証情報を推奨します。
- セッション、認可、テナント分離には、信頼できるソースからのID値または認証機構で検証済みの値のみを使用してください。認証機構がクライアント提供フィールドを検証しない場合は、別途検証するか信頼できるソースの値を使用してください。[Bind Client Identity to Credentials](./authn/authn.md#bind-client-identity-to-credentials) を参照してください。
- 認証機構が許す場合は、MQTTクライアントIDを認証済みIDにバインドしてください。例えば、JWTの `clientid` クレームを検証したり、証明書フィールドを [`peer_cert_as_clientid`](./authn/x509.md#certificate-information-mapping) でマッピングしたり、HTTP認証器が不一致を拒否したり、[Client-Info](./authn/cinfo.md) ルールと組み合わせたりします。これをしないと：
  - 漏洩した認証情報で攻撃者が無制限のセッションをランダムなクライアントIDで作成し、長い [Session Expiry Interval](../../get-started/messaging/mqtt-concepts.md) によりアイドル状態の永続セッションが蓄積され、ブローカーのメモリを枯渇させる恐れがあります。
  - 攻撃者が有効な認証情報を持ち、被害者のクライアントIDを知っている場合、被害者のセッションを乗っ取れます。MQTTはクライアントIDのみでセッションを識別・再開するため、攻撃者が同じクライアントIDで接続するとEMQXは被害者を切断します。MQTT 5.0クライアントでは、EMQXは理由コード `0x8E`（`Session taken over`）付きの `DISCONNECT` パケットを送信します。
  - `Clean Start = 0` の場合、攻撃者は被害者のセッションを再開し、既存のサブスクリプションを引き継ぎます。EMQXはサブスクリプション作成時に認可を行い、再開時の継承サブスクリプションを再評価しません。攻撃者は自身の認可ルールで拒否されるメッセージも受信可能です。

  クライアントIDを認証済みIDにバインドすることで、接続時に認証機構がID不一致を拒否し、この乗っ取りを防止します。パブリッシュには影響しません。EMQXは各パブリッシュ操作を現在のIDで認可します。
- 認証機構がユーザー名を検証しない場合も同様にバインドしてください。例えば、JWTクレームによる `${username}` の検証や、相互TLSを強制するリスナーでの [`peer_cert_as_username`](./authn/x509.md#certificate-information-mapping) の利用です。そうしないと、EMQXはクライアントが選択したユーザー名で認可ルールを評価する可能性があります。
- 信頼できないネットワークから接続するクライアントには、MQTTの厳格モード（`mqtt.strict_mode = true`）を有効にしてください。EMQX 6.3.0以降、厳格モードはデフォルトで有効です。厳格モードでは、クライアントID、ユーザー名、トピック名、パスワードが有効なUTF-8であり、ヌル文字（NUL）、キャリッジリターン、改行などの禁止制御文字を含まないことを要求します。厳格モードを無効にすると以下のセキュリティリスクがあります：
  - クライアントIDやユーザー名にキャリッジリターンや改行が含まれると、複数行テキストログに偽造エントリを注入できます。端末のエスケープシーケンスもログやCLI出力の表示を変える可能性があります。
  - 単一クライアントキックアウトAPI（`DELETE /api/v5/clients/{clientid}`）は、パラメータ検証時にヌル文字や無効なUTF-8を含むクライアントIDを拒否します。URLパスでパーセントエンコードされていても同様です。
  - 一括キックアウトAPI（`POST /api/v5/clients/kickout/bulk`）および正確なクライアントID禁止作成API（`POST /api/v5/banned` の `as` が `clientid`）は、ヌル文字や無効なUTF-8を含むクライアントIDを対象にできません。ヌル文字をJSON内で `\u0000` 表現してもパラメータ検証に失敗します。EMQX 6.3.0～6.3.2では、JSON文字列内の無効なUTF-8シーケンスはデコード時に置換されます。6.3.3以降は無効なUTF-8を含むリクエストを拒否します。
  - ヌル文字を含むクライアントIDは、`emqx ctl clients kick` のコマンドライン引数として渡せません。

  MQTT仕様ではパスワードフィールドに任意のバイトを許可しています。無効なUTF-8や禁止制御文字を含むバイナリパスワードを使用するクライアントがいる場合は、そのクライアントのみ厳格モードを無効にしてください。専用リスナーを別の [Zone](../configuration/configuration.md#zone-override) で設定し、`zones.<zone_name>.mqtt.strict_mode = false` にします。[Strict MQTT Packet Validation](../configuration/mqtt.md#strict-mqtt-packet-validation) の例を参照してください。クライアントIDを認証済みIDにバインドし、クライアントIDとユーザー名の許可文字を制限してください。

  例えば、パスワード認証機構の前に [Client-Info](./authn/cinfo.md#validate-client-id-and-username-formats) 認証器を配置し、`regex_match(clientid, '^[A-Za-z0-9_-]+\z')` と `regex_match(username, '^[A-Za-z0-9_-]+\z')` で両方の形式を検証し、いずれかが不正なら接続を拒否するように設定します。
- ゲートウェイクライアントにも同様のバインドを適用してください。ゲートウェイはLwM2Mのエンドポイント名、OCPPの充電ポイントID、GB/T 32960の車両識別番号（VIN）などのプロトコルフィールドからクライアントIDを導出することがあります。パスワードなどの秘密認証情報を含まないプロトコルメッセージの場合、信頼できるネットワークからのみゲートウェイリスナーにアクセスを許可してください。[Bind Gateway Client Identities](./authn/authn.md#bind-gateway-client-identities) を参照してください。
- 認可ルールやマルチテナンシーでクライアント属性を使用する場合、ソースフィールドが検証済みである場合に限り抽出属性を使用してください。信頼できるJWT発行者やHTTP認証サービスが設定または検証した属性も使用可能です。EMQXは認証前に `mqtt.client_attrs_init` で設定された属性をクライアント提供フィールドから抽出します。[Use Trusted Client Attributes](./authn/authn.md#use-trusted-client-attributes) を参照してください。
- X.509、JWT、SCRAM、パスワード認証（安全なデータベースバックエンド）など、信頼モデルに合った認証機構を選択してください。
- パスワード認証を使用する場合、平文ではなくソルト付きパスワードハッシュを保存し、`bcrypt` や `pbkdf2` のような強力なアルゴリズムを推奨します。
- EMQXが使用するデータベースアカウントには、認証および認可に必要なデータの読み取り専用アクセス権を付与してください。EMQXは認証・認可用データを読み取るだけです。SQLバックエンドはプリペアドステートメントで `SELECT` を実行し、MongoDBバックエンドは `find` クエリを発行し、Redis認証・認可用の `cmd` はそれぞれ `HGET` と `HMGET`、または `HMGET` と `HGETALL` のみを受け付けます。書き込みや管理権限があると、攻撃者が認証情報を入手した場合や誤ったカスタムクエリで認証データや認可ルールを変更される恐れがあります。テーブル作成やレコード管理は別の管理アカウントで行ってください。[Authentication](./authn/authn.md) と [Authorization](./authz/authz.md) を参照してください。
- トピック権限は可能な限り狭く定義し、ワイルドカードの使用は慎重にレビューしてください。[Authorization](./authz/authz.md) を参照してください。
- 認可トピックテンプレート内で `${clientid}`、`${username}`、`${client_attrs.X}` を使用する場合、補間値にこれらの文字が含まれる必要がない限り、`authorization.topic_template_allow.plus`、`authorization.topic_template_allow.hash`、`authorization.topic_template_allow.slash` はすべて `false` にしてください。EMQX 6.3.0以降のデフォルト設定で、クライアント由来の値にMQTTトピックのワイルドカード（`+`、`#`）やトピック区切り文字（`/`）が含まれても、ルールのトピックフィルターが広がるのを防ぎます。例えば、`clients/${clientid}/data` に `+` や `tenantA/+` のクライアントIDを代入すると、本来の割当トピックサブツリー外へのアクセスが許可される恐れがあります。
- 追加の安全策として、認可トピックテンプレートで使用するクライアントID値は事前に検証してください。[Client-Info](./authn/cinfo.md) ルールやJWTクレームパターンで厳格な形式を強制するか、HTTP認証器で非準拠値を拒否する設定も可能です。組み込みの検証とセキュリティプロファイルの動作については [Topic Placeholders](./authz/authz.md#topic-placeholders) を参照してください。
- リスナーのマウントポイントで使用するクライアント由来の値も検証してください。[Validate Mountpoint Placeholder Values](../configuration/listener.md#mountpoint) を参照してください。マウントポイントに `${client_attrs.tns}` を使ってテナントを分離する場合は、`multi_tenancy.allow_only_managed_namespaces = true` を設定し、管理者が作成したネームスペースのクライアントのみを受け入れてください。[Create a Namespace](../multi-tenancy/create-namespace.md) を参照してください。
- 各 [Republish action](../../develop/data-integration/rule-get-started.md#add-republish-action) のトピックテンプレートをレビューしてください。EMQXはメッセージを再パブリッシュする際、元のパブリッシャーの権限をチェックしません。テンプレートに `${payload.target}` のようなクライアント制御値を使うと、ルールをトリガーしたクライアントがターゲットトピックを操作でき、直接パブリッシュできないトピックにパブリッシュされる可能性があります。固定のターゲットトピックまたは固定のトピックプレフィックスを使用し、ペイロードからターゲットトピックを取得しないでください。
- 認証や認可で制御されていない限り、アウトバウンドHTTPリクエストのURLパスにプレースホルダーを使用しないでください。値はリクエストボディで送信してください。これはHTTP [authenticator](./authn/http.md)、HTTP [authorizer](./authz/http.md)、および [HTTP action](../../develop/data-integration/data-bridge-webhook.md) に適用されます。パスの値はHTTPサーバーやリバースプロキシが選択するリソースを変更する可能性があります。
  - HTTP認証器：認証判断前にリクエストを送信します。クライアントID、ユーザー名、パスワード、検証されていないクライアント属性などのクライアント提供値は信頼しないでください。
  - HTTP認可器：`${topic}` はクライアント由来で未認可です。`${clientid}` と `${username}` は認証器が認証済みIDにバインドした場合のみ制御されます。クライアントIDとユーザー名のバインドに関する上記2つの推奨を参照してください。
  - HTTPアクション：トピック、ペイロード、ユーザープロパティなどのメッセージデータはパブリッシャークライアント由来です。URLのクエリ文字列やパスにも適用されます。認可が信頼できるパブリッシャーに限定しているか、ルールが値を厳格なパターンでチェックする場合（例：`WHERE` 条件）にのみプレースホルダーを使用してください。
- HTTP認証、HTTP認可、データ統合コネクター、ブリッジ、アクションなどの外部サービスへのアウトバウンドリクエスト設計時は、各秘密情報をEMQXが機密として認識するフィールドまたはヘッダーに格納してください。これにより、関連ログ、トレース、設定APIレスポンスで値が `******` とマスクされます。マスクはフィールド名やヘッダー名で制御されます。HTTPヘッダーでは標準の `Authorization`（または `Proxy-Authorization`）ヘッダーを使用してください。EMQXは常にこれらをマスクします。その他の設定フィールドでは、`password`、`token`、`secret`、`secret_key`、`jwt` のような認識済みの機密キー名を使ってください。`x-custom-secret` のような非標準カスタムヘッダーや慣習外のフィールド名は認識されず、`debug` レベルログやエラーメッセージに平文で表示される可能性があります。
- 本番環境で認可に依存する前に、許容的なデフォルトルールを削除または調整してください。
- ファイルベースACLでは、適切な場合はデフォルト拒否の姿勢を取り、ルールの末尾に `{deny, all}` を付けたり、`authorization.no_match = deny` を設定してください。[Use ACL File](./authz/file.md) を参照してください。
- 信頼できないまたはパブリックネットワークに公開するブローカーでは、`authorization.deny_action = disconnect`（デフォルトは `ignore`）の設定を検討してください。クライアントが認可されていないトピックにパブリッシュやサブスクライブを試みた場合、接続を維持せずに切断します。[flapping detection](./flapping-detect.md) と組み合わせると、繰り返し再接続して認可拒否を引き起こすクライアントを自動的に禁止できます。`deny_action` はグローバル設定であり、誤って拒否された正当なクライアントも切断されるため、クライアントが通常許可されたトピックのみを扱う場合に適用してください。再接続ストーム時に誤禁止しないよう、フラッピング検出の閾値を調整してください。[Authorization](./authz/authz.md) を参照してください。
- 認可キャッシュ設定と認可器の順序を見直し、ポリシー変更が期待通りに反映されるようにしてください。
- 不正または悪意のあるクライアントの影響を軽減するため、MQTTリソース使用量を制限してください。パケットサイズ、トピックレベル、サブスクリプション数、インフライトウィンドウ、キューイングメッセージ数などの制限をレビューしてください。[MQTT Configuration](../configuration/mqtt.md) を参照してください。
- 必要に応じてリスナーレベルでレート制御を適用し、接続やパブリッシュのバーストを制限してください。[Rate Limiter Configuration](../configuration/limiter.md) を参照してください。
- 必要に応じて [Banned Clients](./blacklist.md) や [Flapping Detect](./flapping-detect.md) を使って悪質または不安定なクライアントを制御してください。
- [Message Queue](../../develop/message-queue/message-queue-concept.md) または [MQTT Streams](../../develop/mqtt-stream/mqtt-stream-concept.md) を有効にしている場合、`$queue/` と `$stream/` ネームスペース（非推奨の `$q/` と `$s/` プレフィックスも含む）に対して個別の認可ルールを定義してください。EMQXは完全なプレフィックス付きサブスクリプショントピックフィルターを認可し、`$queue/<name>/` や `$stream/<name>/` の後の `<topic_filter>` 部分を個別に認可しません。`#` や `+/#` のルールは `$` で始まるフィルターにマッチしません。自動作成が有効な場合、この `<topic_filter>` 部分を制限してください。これは新しいキューやストリームが受信・保存する公開メッセージを決定するためです。[Message Queue Security Considerations](../../develop/message-queue/message-queue-concept.md#security-considerations) および [MQTT Streams Security Considerations](../../develop/mqtt-stream/mqtt-stream-concept.md#security-considerations) を参照してください。
- クラスターリンクが有効な場合、ピア接続を受け入れるリスナーで認証を強制し、`$LINK/` 制御ネームスペースを専用のクラスターリンククライアントIDに制限し、それ以外は拒否してください。[Secure Cluster Linking](../../develop/cluster-linking/security.md) を参照してください。

## フェーズ5：管理とメンテナンス

- 本番利用前にデフォルトのダッシュボードパスワードを変更し、管理アクセス権を持つユーザーを確認してください。[System](../dashboard/system.md) を参照してください。
- ダッシュボードは信頼できるネットワークのみに配置し、管理者アクセスにはHTTPSを推奨します。可能な限りダッシュボードリスナーをlocalhost、プライベートインターフェース、または保護された管理ネットワークにバインドしてください。[Dashboard Configuration](../configuration/dashboard.md) を参照してください。
- ルールエンジンのSSRFポリシーを有効にしてください。委任管理者がルールエンジンリソースを作成・変更可能な場合や、すべてのコネクタータイプのアウトバウンドトラフィックを制限する必要がある場合は、ホストレベルのイグレス制御を追加してください。[SSRF mitigation in Cluster Security](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。
- 管理APIを公開する場合は、ダッシュボード認証情報ではなくAPIキーを使用し、必要最小限のロールを付与し、可能な限り有効期限を設定してください。[REST API](../api.md) および [System](../dashboard/system.md#api-key) を参照してください。
- `POST /api/v5/publish` および `POST /api/v5/publish/bulk` へのアクセスは信頼できるサービスのみに付与してください。これらのAPIは管理APIのロールとスコープを使用し、MQTTクライアントの認可ルールを評価しません。認可されたREST呼び出し元はブローカー内の任意のトピックにパブリッシュ可能であり、`publish` スコープはトピック名を制限しません。トピックレベルの制限が必要な場合は認可ルールに従うMQTTクライアントを使用してください。[REST API](../api.md) を参照してください。
- EMQX Enterpriseを使用している場合、管理ユーザー向けに [Single Sign-On (SSO)](../dashboard/sso.md) の導入を検討し、可能な場合はIDプロバイダーでMFAを強制してください。
- 定期的なバックアップをスケジュールし、復元手順をリハーサルしてください。証明書やACLファイルがEMQXデータディレクトリ外にある場合は別途バックアップが必要です。[Backup and Restore](../backup-restore.md) を参照してください。
- 監査ログを有効にし、異常検知やインシデント対応のためにログやメトリクスをオブザーバビリティスタックに集約してください。[Audit Log](../dashboard/audit-log.md)、[Logs Configuration](../configuration/logs.md)、[Logs and Observability](../observability/overview.md) を参照してください。

## 変更後の再検証

- 証明書ローテーション、リスナー変更、ロードバランサー更新、クラスター拡張、バックアップポリシー変更、認証・認可チェーンの変更後にこのチェックリストを再実行してください。
- 匿名クライアントの拒否、無効な証明書によるTLSハンドシェイク失敗、許可外トピックへのパブリッシュやサブスクライブ拒否など、想定される失敗モードを本番切り替え前に検証してください。
