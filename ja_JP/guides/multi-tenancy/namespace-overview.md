# Namespace

EMQX 5.9.0以降、Namespace機能により、ユーザーはMQTTクライアントを論理的にグループ化し、単一のEMQXクラスター内でトラフィック制限を適用できるようになりました。この機能は、複数のクライアントグループ（事業部門、アプリケーション、顧客など）が同じインフラを共有しつつ、論理的に分離されたスケーラブルなデプロイメントを可能にします。

EMQXのNamespace機能は以下の2つの部分で構成されています。

- **MQTTクライアントNamespace**は、ユーザー名、SNI、またはその他の接続メタデータによってMQTTクライアントをグループ化します。各Namespaceは独自のクォータ、レート制限、クライアントIDおよびトピックの分離設定を持つことができます。
- **管理ユーザーNamespace**はEMQX 6.0以降で利用可能で、[namespaced roles](../dashboard/system.md#namespaced-roles)を使用して、ダッシュボード、CLI、APIユーザーを特定のNamespaceにスコープし、Namespace対応リソースの管理を行います。MQTTサブスクリプション情報などのクラスター全体のメタデータはNamespace間で共有されます。

::: warning Trusted Deployments Only

**管理ユーザーNamespace**は、同一組織内のチームや事業部門を分離するなど、信頼された内部デプロイメント向けに設計されており、相互の設定変更ミスのリスクを減らすことを目的としています。強力な分離保証は提供せず、パブリックまたは信頼されていないマルチテナント環境のセキュリティ境界としては適しません。パブリックなマルチテナント環境で管理ユーザーNamespaceの利用を検討している場合は、EMQの営業担当にご相談ください。このユースケースは現時点で標準機能としてサポートされていません。

**MQTTクライアントNamespace**では、Namespace間のクライアント分離はオプトインであり、明示的な設定が必要です。Namespace間のクライアントが相互に信頼されていない場合は、[Isolation Mechanisms](#isolation-mechanisms)をご覧いただき、必要なクライアントIDのオーバーライドやトピックマウントポイントの設定を行ってください。

:::

EMQX 6.1以降、Namespace関連の機能強化が行われ、元の意味論を変えずにマルチテナント分離設定の簡素化とトピック分離の挙動統一が実現されています。

## Namespaceとは

EMQX EnterpriseのNamespaceは、MQTTクライアントの論理的分離およびリソース管理のための仕組みです。異なる事業やテナントのクライアントを共有クラスター内で別々のNamespaceに分割し、接続、メッセージ、クォータなどの分離を実現します。

Namespaceは`tns`（tenant namespace）という特別なクライアント属性で識別されます。この属性は自動生成されず、ユーザー名やServer Name Indication（SNI）などのクライアント接続メタデータから設定により派生させる必要があります。

Namespaceは、ダッシュボードやREST APIで明示的に作成された場合でも、クライアント接続時に定義されたルールに基づいて自動的に作成された場合でも、一度作成されると有効になります。

> **典型的なユースケース**：企業内の複数事業部門によるクラスター共有、テナント単位のリソース分離管理、集中アクセス制御など。

### Namespaceで実現できること

- **クライアントとメッセージの論理的分離**

  Namespaceにより、異なるテナント間でクライアントIDやトピックスペースを分離し、論理的にクライアントを区別できます。

  ::: tip Note

  Namespaceを有効にしても、クライアントIDのオーバーライドやトピックプレフィックスは自動的には適用されません。これらは手動で設定する必要があります。詳細は[Isolation Mechanisms](#isolation-mechanisms)をご参照ください。

  :::

- **テナント単位のクォータと接続制御**

  各Namespaceごとに同時接続数やメッセージパブリッシュレートの制限を設定でき、公平な利用とシステムの安定性を確保します。

- **強化されたログと運用可視性**

  ログにNamespace識別子（`tns`）が自動的に含まれ、クライアント活動の追跡や問題検出、テナント単位の診断が容易になります。

- **Namespaceベースのリソース監視**

  Namespaceごとの接続数やメッセージスループットなどのメトリクス収集の境界を明確にし、キャパシティプランニングや運用インサイトに役立てます。

- **管理ユーザーの分離**

  EMQX 6.0以降、Namespaceはダッシュボード、CLI、APIユーザーに[名前空間付きロール](../dashboard/system.md#namespaced-roles)として拡張されています。本ページ冒頭の[Trusted Deployments Only](#namespace)の注意事項にある信頼モデルと必要な対策をご確認ください。

  - 管理ユーザーは特定Namespaceに限定したロール（例：`ns:team_a::administrator`）で作成可能です。
  - 名前空間付きユーザーは、割り当てられたNamespace内でロールとスコープに応じて、ルール、コネクター、アクション、ソースなどのNamespace対応リソースを閲覧・管理できます。
  - Namespace管理者は自Namespace内のルールを作成・編集・削除できます。EMQX 6.1.6以降、`rule_engine`設定で変更可能なのは`rules`のみで、その他のルールエンジン設定はクラスター全体に適用されます。
  - MQTTサブスクリプション情報などのクラスター全体のメタデータは、ユーザーのロール、スコープ、エンドポイント制限に応じてNamespace間で閲覧可能です。
  - Namespace非対応のクラスター設定は名前空間付きユーザーには読み取り専用で表示され、グローバル管理者のみが変更可能です。
  - EMQX 6.0.4以降、Namespace管理者は[自Namespace内のAPIキーを管理可能](../api.md#manage-api-keys-as-a-namespaced-administrator)です。グローバルキーや他Namespaceのキーにはアクセスできません。

- **マルチテナント管理**

  システム管理者は同一クラスター内で複数Namespaceを管理し、Namespace対応リソースの管理権限を各Namespaceのユーザーに委譲できます。

## 管理Namespaceの運用セキュリティ

委譲されたNamespace管理者はコネクター、ブリッジ、アクションのアウトバウンドターゲットを設定できます。アクセス制御がないと、EMQXは意図しない内部や機密宛先へリクエストを送信する可能性があります。

EMQXのサーバーサイドリクエストフォージェリ（SSRF）ポリシーはNamespaceを跨いで適用されます。有効化すると、設定のテスト、作成、更新時にコネクターターゲットを検査します。EMQX 6.1.4以降、この検査はHTTPおよびMQTTコネクターに限定され、実行時接続は対象外です。

EMQX 6.1.6以降、グローバル管理者はダッシュボードやREST APIでSSRFポリシー設定（`rule_engine.ssrf`）を閲覧できますが、変更はできません。Namespaceスコープの設定にはポリシーが含まれません。有効化するには、各ノードの`etc/emqx.conf`で`rule_engine.ssrf.enable = true`を設定し、そのノードで`emqx ctl conf reload`を実行してください。

すべてのコネクタータイプに対してアウトバウンドネットワーク境界を強制するには、EMQXホスト側で以下のイグレス制御を追加してください。

- IdP、Webhook、コネクターバックエンドなど承認済み宛先へのアウトバウンドアクセスのみ許可する。
- インスタンスメタデータサービス、ループバックアドレス、リンクローカルアドレス、内部管理ネットワークへのアクセスは明示的に必要な場合を除き拒否する。典型的なブロック対象は`100.100.100.200`、`169.254.169.253`、`169.254.169.254`、`fd00:ec2::254`などです。
- 新しい統合や管理機能でアウトバウンドHTTP/TCP接続を追加する際は、ファイアウォールルールを見直してください。

詳細は[Rule EngineポリシーとファイアウォールルールによるSSRF緩和](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)をご覧ください。

## Isolation Mechanisms

EMQXは非常に柔軟で、Namespace導入前から複数の分離メカニズムをサポートしています。

Namespaceは統一されたテナント識別子（`client_attrs.tns`）を提供し、クライアントID、トピックマウントポイント、関連設定を一貫したテナントコンテキストで整理可能にします。

しかし、Isolationポリシーはビジネス要件に応じて明示的に設定する必要があります。Namespaceを有効にしただけでは、クライアントIDやトピックの分離は自動的に有効になりません。

### Client ID Override

::: warning 信頼されていないマルチテナント環境で必須

異なるNamespaceのクライアントが相互に信頼されていない場合（例：各Namespaceが外部顧客や別組織を表す場合）、`mqtt.clientid_override`の設定が**必須**です。設定しないと、あるNamespaceのクライアントが他のテナントのクライアントIDを使い回し、そのクライアントをオフラインにしたり、永続セッションを乗っ取ったり、サービス拒否を引き起こす可能性があります。認証はこれを防げません。セッションの乗っ取りはACL適用前の接続レイヤーで発生します。

[トピック分離のためのマウントポイント](#topic-isolation-using-mountpoints)と組み合わせて、トピックレベルのアクセスもNamespace間で跨がらないようにしてください。

:::

異なるNamespaceのクライアントが同じクライアントIDを使えるように、Client IDオーバーライドルールを設定できます。例：

```hocon
mqtt.clientid_override = "concat([client_attrs.tns, '-', clientid])"
```

このルールはクライアントIDにNamespaceをプレフィックスとして付加し、衝突を回避します。

### Topic Isolation Using Mountpoints

異なるNamespaceのクライアントが同じトピック名をパブリッシュやサブスクライブしても干渉しないように、マウントポイントを使ってトピックにNamespaceを自動的にプレフィックスできます。

EMQX 6.0以前では、マウントポイントは通常リスナー単位で設定されていました。例：

```hocon
listener.{TYPE}.{NAME}.mountpoint = "${client_attrs.tns}/"
```

複数リスナー環境では設定の重複が必要でした。

EMQX 6.1以降は、Namespaceを統一されたトピックマウントポイントとして利用可能です。Namespaceが特定されると、EMQXは内部的に`{namespace}/`をトピックプレフィックスとして適用し、リスナーごとの設定不要で同等の分離効果を実現します。

後方互換性のため、デフォルトでは認可（ACL）チェックにマウントポイントプレフィックスは含まれません。

EMQX 6.1以降、以下の設定でこの挙動を有効化できます。

```hocon
authorization.include_mountpoint = true
```

これにより認可バックエンドはマウントポイント付きトピックを受け取れます。

`mqtt.namespace_as_mountpoint`が有効な場合、リスナーにマウントポイント設定がなく、クライアントのNamespaceが特定できると、接続時にEMQXが`{namespace}/`プレフィックスを生成します。EMQX 6.1.6以降はプレフィックスの検証も行い、`+`や`#`など無効なMQTTトピック名を含む場合は接続を拒否します。`/`トピックレベル区切りは許可されます。

::: warning 6.1初期リリースのトピック分離について

6.1の初期リリースでは、Namespaceをプレフィックスとして使用する際に検証がなく、ユーザー名やクライアントIDなどクライアント提供値からNamespaceを派生させる場合、ワイルドカードが含まれると他Namespaceのトピックにマッチする可能性がありました。

クライアントが使用できるNamespace値を制御するには、`multi_tenancy.allow_only_managed_namespaces = true`を設定するか、認証でNamespace派生値の厳格な形式を強制してください。`multi_tenancy.allow_only_managed_namespaces`を有効にすると、管理者が作成したNamespaceに属するクライアントのみを受け入れます。設定手順は[Explicit Namespace Creation](./create-namespace.md#explicit-namespace-creation)をご覧ください。

:::

### Rule Namespace Isolation

`rule_engine.limit_selects_in_namespace`が有効（デフォルト）な場合、この設定は他Namespaceのメッセージやクライアント関連イベントがNamespace付きルールをトリガーするのを防ぎます。EMQXは`client_attrs.tns`でクライアントのNamespaceを識別します。EMQX 6.1.5以降、この設定はルールのRepublishアクションの出力トピックもルールのNamespaceに限定します。

トピックテンプレートのレンダリング後、EMQXはレンダリング結果がすでに`<namespace>/`で始まっていなければ、`<namespace>/`を先頭に付加します。すでに`<namespace>/`で始まるトピックは変更されません。グローバルルールや`rule_engine.limit_selects_in_namespace = false`のデプロイメントは、Namespaceを付加せずにレンダリング済みトピックにパブリッシュします。

このRepublishの挙動は`mqtt.namespace_as_mountpoint`に依存しません。この設定はクライアントのトピックパブリッシュやサブスクライブをNamespace間で制限しません。クライアントのトピックアクセスを分離するには、マウントポイントと認可ルールによるトピック分離を設定してください。

## マルチテナンシー対応状況

NamespaceはEMQXのマルチテナンシーの中核的要素です。EMQX 5.9で導入され、6.1で強化され、複数サブシステムにわたるテナント分離をサポートしています。現在の対応状況は以下の通りです。

- **管理プレーンとMQTT Namespaceの統一管理**（6.0）

  ダッシュボード、CLI、APIとMQTTデータプレーンが共通のNamespaceモデルを共有。

- **組み込みデータベース認証の分離**（6.1）

  組み込みデータベースに保存された認証情報をNamespaceごとに分離可能。

- **組み込みデータベース認可の分離**（6.1）

  認可ルールを特定Namespaceにスコープ可能。

- **Prometheusメトリクスの分離**（6.1）

  Namespaceごとにメトリクスを公開・集約し、マルチテナント環境の可観測性を向上。

- **保持メッセージのクォータ分離**

  保持メッセージに関連するリソース使用をNamespace単位で制限可能。

さらに、EMQX 6.0以降、ルール、アクション、ソース、コネクターのNamespace分離は完全に実装されており、今後のロードマップには含まれていません。

## 次のステップ

Namespaceの概要と実現可能なことを理解したら、EMQXでの利用開始に向けて以下のステップをお勧めします。

- **[Namespaceの作成](./create-namespace.md)**：ダッシュボードやREST APIでの明示的なNamespace作成や、クライアントメタデータに基づく自動作成方法を学びます。
- **[Namespaceの設定と管理](./configure-manage-namespace.md)**：ダッシュボードまたはREST APIでレート制限やセッションクォータを設定します。
- **[Namespaceのグローバル設定](./namespace-global-settings.md)**：Namespace解決、分離メカニズム、トピックマウントポイント、認可処理などクラスター全体のNamespace挙動を設定します。
- **[クイックスタート：Namespaceを体験する](./namespace-quick-start.md)**：MQTTXを使ったNamespaceベースのクライアント・トピック分離のハンズオンガイドです。
