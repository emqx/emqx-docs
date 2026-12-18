---
description: "查阅 EMQX 企业版文档，了解如何接入 MQTT 客户端、开发消息应用及部署和运维 EMQX。"
prev: false
next: false
aside: false
pageClass: enterprise-home-page
---

<div class="enterprise-home">

<div class="home-eyebrow">快速入门</div>

# EMQX 企业版

接入 MQTT 客户端，将消息转发到业务系统，并部署和管理自己的 EMQX 实例。

<div class="home-cta">

[发送第一条 MQTT 消息 <span class="vpi-arrow-right" aria-hidden="true"></span>](get-started/quick-start.md)

</div>

使用 Docker 在本地运行 EMQX。订阅一个主题，向该主题发布消息，然后确认订阅者收到了消息。

## 按任务查阅

<div class="home-task-grid">

- [学习 MQTT 基础 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](get-started/connect-client.md)

  从连接客户端开始，逐步练习消息收发，并了解如何控制客户端访问。

- [接入应用 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/developer-guide.md)

  选择客户端库，将应用连接到 EMQX。

- [接入非 MQTT 设备 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/gateway/gateway.md)

  配置协议网关，验证上下行消息。

- [控制客户端访问 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/authentication/index.md)

  [验证客户端身份](develop/authentication/index.md)、[设置主题访问权限](develop/authorization/index.md)，并[使用 TLS 加密连接](develop/tls/index.md)。

- [处理和保留 MQTT 消息 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](get-started/messaging/introduction.md)

  了解消息路由、投递、会话恢复、队列和消息重放。

- [将消息转发到其他系统 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/data-integration/data-bridges.md)

  将 MQTT 数据发送到 Kafka、数据库或 HTTP 服务等目标。

- [构建 AI 集成 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/emqx-ai/overview.md)

  使用模型处理消息正文、开放设备工具、协调智能体或接入语音服务。

- [通过 MQTT 上传文件 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](develop/file-transfer/introduction.md)

  分片传输文件、选择存储方式并验证导出结果。

- [扩展 EMQX <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](guides/extensions/introduction.md)

  了解如何使用钩子、外部 gRPC 服务或原生插件。

- [保护部署安全 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](guides/security-guide.md)

  保护客户端和管理员的访问。配置命名空间前，请了解[命名空间的隔离范围](guides/multi-tenancy/namespace-overview.md)。

- [部署到生产环境 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](get-started/deploy/install-enterprise.md)

  选择部署方式并准备运行环境。

- [监控部署 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](guides/observability/monitoring-best-practices.md)

  查看服务状态、设置告警并排查消息投递问题。

- [备份和恢复 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](guides/backup-restore.md)

  导出和恢复受支持的配置及数据。

- [迁移现有部署 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](get-started/migration/overview.md)

  从 AWS IoT Core、Azure IoT Hub、HiveMQ 或 Mosquitto 迁移，并验证结果、准备恢复方案。

- [查看版本和支持信息 <span class="vpi-arrow-right home-card-arrow" aria-hidden="true"></span>](release-notes/all-changes-ee.md)

  查看版本变更、已知问题、升级注意事项及产品生命周期。

</div>

## 参考资料

<div class="home-reference-links">

- [配置](guides/configuration/configuration.md)
- [REST API](guides/api.md)
- [命令行接口](guides/cli.md)
- [规则 SQL](develop/data-integration/rule-sql-syntax.md)
- [监控指标](guides/observability/metrics-and-stats.md)
- [使用限制](get-started/restrictions.md)
- [架构](develop/architecture-introduction.md)
- [教程](develop/tutorial/tutorial.md)
- [面向 AI 工具的文档](get-started/llms-txt.md)

</div>

## 上线前准备

完成[安全检查清单](guides/access-control/security-checklist.md)中的检查，并了解部署所需的[许可证](get-started/deploy/license.md)。

如需使用托管服务，请参见 [EMQX 产品对比](get-started/feature-comparison.md)。如需了解行业架构和客户案例，请参见 [EMQ 解决方案](https://www.emqx.com/zh/solutions)。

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
.enterprise-home :deep(h2#按任务查阅) {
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
