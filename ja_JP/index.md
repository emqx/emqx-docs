---
description: "EMQX Enterpriseドキュメントを参照して、MQTTクライアントの接続、メッセージングアプリケーションの開発、およびデプロイメントの運用を行いましょう。"
prev: false
next: false
aside: false
pageClass: enterprise-home-page
---

<div class="enterprise-home">

<div class="home-eyebrow">はじめに</div>

# EMQX Enterprise

MQTTクライアントを接続し、メッセージをデータシステムにルーティングし、独自のEMQXデプロイメントを運用します。

<div class="home-cta">

[最初のMQTTメッセージをパブリッシュする <span class="vpi-arrow-right" aria-hidden="true"></span>](get-started/quick-start.md)

</div>

DockerでローカルにEMQXを起動します。トピックをサブスクライブし、メッセージをパブリッシュして、到達を確認しましょう。

## タスクを選択

<div class="home-task-grid">

- [MQTTの基本を学ぶ <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](get-started/connect-client.md)

  接続、メッセージング、クライアントアクセス制御をガイド付きで学習します。

- [クライアントを接続する <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/developer-guide.md)

  クライアントライブラリを見つけて、アプリケーションをEMQXに接続します。

- [非MQTTデバイスを接続する <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/gateway/gateway.md)

  プロトコルゲートウェイを設定し、アップリンクおよびダウンリンクメッセージを検証します。

- [アクセス制御を行う <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/authentication/index.md)

  [クライアントの認証](develop/authentication/index.md)、[トピックアクセスの認可](develop/authorization/index.md)、および[TLSによる接続保護](develop/tls/index.md)を実施します。

- [MQTTメッセージを処理および保持する <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](get-started/messaging/introduction.md)

  ルーティング、配信、セッション復旧、キュー、リプレイ動作を選択します。

- [メッセージを他システムにルーティングする <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/data-integration/data-bridges.md)

  MQTTデータをKafka、データベース、HTTPサービス、その他の宛先に送信します。

- [AI連携を構築する <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/emqx-ai/overview.md)

  ペイロードをモデルで処理し、デバイスツールを公開し、エージェントを調整、または音声機能を追加します。

- [MQTT経由でファイルをアップロードする <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/file-transfer/introduction.md)

  分割ファイルを転送し、ストレージを選択し、エクスポート結果を検証します。

- [EMQXを拡張する <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](guides/extensions/introduction.md)

  フック、外部gRPCサービス、またはネイティブプラグインを選択します。

- [デプロイメントをセキュアにする <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](guides/security-guide.md)

  クライアントおよび管理者アクセスを保護します。[ネームスペースの分離制限](guides/multi-tenancy/namespace-overview.md)を確認してからネームスペースを設定してください。

- [本番環境にデプロイする <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](get-started/deploy/install-enterprise.md)

  デプロイメント方法を選択し、環境を準備します。

- [デプロイメントを監視する <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](guides/observability/monitoring-best-practices.md)

  サービスの健全性を追跡し、アラートを設定し、配信問題を調査します。

- [バックアップとリストア <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](guides/backup-restore.md)

  対応する設定およびデータをエクスポートおよびリストアします。

- [既存デプロイメントをマイグレーションする <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](get-started/migration/overview.md)

  AWS IoT Core、Azure IoT Hub、HiveMQ、Mosquittoから検証および復旧ポイントを用いて移行します。

- [リリースとサポートを確認する <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](release-notes/all-changes-ee.md)

  バージョン変更、既知の問題、アップグレードの考慮事項およびライフサイクル情報を確認します。

</div>

## リファレンス

<div class="home-reference-links">

- [設定](guides/configuration/configuration.md)
- [REST API](guides/api.md)
- [CLIコマンド](guides/cli.md)
- [ルールSQL](develop/data-integration/rule-sql-syntax.md)
- [メトリクス](guides/observability/metrics-and-stats.md)
- [運用制限](get-started/restrictions.md)
- [アーキテクチャ](develop/architecture-introduction.md)
- [チュートリアル](develop/tutorial/tutorial.md)
- [AIツールのドキュメント](get-started/llms-txt.md)

</div>

## 本番環境に移行する前に

[セキュリティチェックリスト](guides/access-control/security-checklist.md)を完了し、デプロイメントの[ライセンスオプション](get-started/deploy/license.md)を確認してください。

マネージドサービスの場合は、まず[EMQXの実行方法を選択](get-started/feature-comparison.md)してください。業界別アーキテクチャや顧客事例については、[EMQソリューション](https://www.emqx.com/en/solutions)をご覧ください。

</div>

<style scoped>
/* Page-local VitePress adaptation; navigation and other articles are untouched. */
:global(.enterprise-home-page .VPDoc .content-container) {
  max-width: 1120px !important;
}
:global(.enterprise-home-page .VPDoc .container) { max-width: 1120px !important; }
:global(.enterprise-home-page .VPDoc) { padding-top: 32px; }
@media (min-width: 960px) {
  :global(.enterprise-home-page .VPDoc) {
    padding-left: clamp(64px, 9.7vw, 124px);
    padding-right: 32px;
  }
}
.enterprise-home {
  --home-purple: #5e4eff;
  --home-muted: var(--vp-c-text-2);
  padding: 0 0 48px;
}
.home-eyebrow {
  display: inline-block;
  margin-bottom: 18px;
  padding: 4px 12px;
  border-radius: 999px;
  background: var(--vp-c-brand-soft);
  color: var(--vp-c-brand-1);
  font-size: 11px;
  font-weight: 700;
  line-height: 20px;
  letter-spacing: .4px;
  text-transform: uppercase;
}
.enterprise-home :deep(h1) {
  margin: 0 0 24px;
  font-size: clamp(36px, 4vw, 48px);
  font-weight: 700;
  line-height: 1.17;
  letter-spacing: -1.5px;
}
.enterprise-home :deep(h1 + p) {
  max-width: 900px;
  margin: 0 0 30px;
  color: var(--home-muted);
  font-size: 20px;
  line-height: 1.65;
}
.home-cta :deep(p) { margin: 0; }
.home-cta :deep(a) {
  display: inline-flex;
  align-items: center;
  gap: 18px;
  max-width: 100%;
  min-height: 54px;
  padding: 12px 20px;
  border-radius: 12px;
  background: var(--home-purple);
  color: #fff;
  font-size: 15px;
  font-weight: 600;
  line-height: 1.6;
  text-decoration: none;
  transition: background-color .15s;
}
.home-cta :deep(a:hover) { background: #552cda; }
.home-cta :deep(.vpi-arrow-right) { flex: 0 0 20px; font-size: 20px; }
.home-cta + p { margin: 18px 0 0; }
.enterprise-home :deep(h2#choose-a-task) {
  margin: 50px 0 22px;
  padding: 0;
  border: 0;
  font-size: 26px;
  line-height: 1.35;
  letter-spacing: -.45px;
}
.home-task-grid :deep(ul) {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 16px;
  margin: 0 0 40px;
  padding: 0;
  list-style: none;
}
.home-task-grid :deep(li) {
  position: relative;
  min-width: 0;
  margin: 0;
  padding: 22px;
  border: 1px solid var(--vp-c-divider);
  border-radius: 12px;
  background: var(--vp-c-bg);
  color: var(--home-muted);
  font-size: 14px;
  line-height: 1.65;
  transition: border-color .15s, background-color .15s;
}
.home-task-grid :deep(li:hover), .home-task-grid :deep(li:focus-within) {
  border-color: #b6abff;
  background: var(--vp-c-brand-soft);
}
.home-task-grid :deep(li > p) { margin: 0; }
.home-task-grid :deep(li > p:first-child) { margin-bottom: 12px; }
.home-task-grid :deep(li > p:first-child > a) {
  display: block;
  padding-right: 22px;
  color: var(--vp-c-text-1);
  font-size: 16px;
  font-weight: 600;
  line-height: 1.5;
  text-decoration: none;
}
/* Extend the primary link's hit target, while keeping supplementary links usable. */
.home-task-grid :deep(li > p:first-child > a::after) {
  position: absolute;
  inset: 0;
  border-radius: 12px;
  content: "";
}
.home-task-grid :deep(li > p:not(:first-child) a) { position: relative; z-index: 1; }
.home-card-arrow {
  position: absolute;
  top: 24px;
  right: 20px;
  color: var(--home-purple);
  font-size: 18px;
  transform: rotate(-45deg);
}
.home-reference-links :deep(ul) {
  display: flex;
  flex-wrap: wrap;
  gap: 12px;
  margin: 0 0 40px;
  padding: 0;
  list-style: none;
}
.home-reference-links :deep(li) {
  max-width: 100%;
  margin: 0;
  padding: 0;
}
.home-reference-links :deep(a) {
  display: inline-flex;
  align-items: center;
  max-width: 100%;
  min-height: 44px;
  padding: 10px 16px;
  border: 1px solid var(--vp-c-divider);
  border-radius: 10px;
  background: var(--vp-c-bg);
  color: var(--vp-c-brand-1);
  font-weight: 500;
  line-height: 1.5;
  text-decoration: none;
  overflow-wrap: anywhere;
  transition: border-color .15s, background-color .15s;
}
.home-reference-links :deep(a:hover),
.home-reference-links :deep(a:focus-visible) {
  border-color: var(--vp-c-brand-1);
  background: var(--vp-c-brand-soft);
}
.enterprise-home :deep(a:focus-visible) {
  outline: 3px solid var(--vp-c-brand-1);
  outline-offset: 4px;
}
@media (max-width: 639px) {
  .home-task-grid :deep(ul) { grid-template-columns: minmax(0, 1fr); }
  .home-task-grid :deep(li) { padding: 20px; }
  .enterprise-home :deep(h1) { letter-spacing: -1px; }
  .enterprise-home :deep(h1 + p) { font-size: 18px; }
}
@media (prefers-reduced-motion: reduce) {
  .home-cta :deep(a), .home-task-grid :deep(li), .home-reference-links :deep(a) { transition: none; }
}
</style>
