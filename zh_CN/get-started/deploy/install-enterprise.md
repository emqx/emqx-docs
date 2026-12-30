# 安装 EMQX 企业版

在每个 EMQX 版本中，我们都会针对不同的操作系统与平台发布不同的安装包选项，您可点击[这里](https://www.emqx.com/zh/try?product=enterprise)下载。

::: tip

除了私有部署外，我们也提供了全托管的 EMQX Cloud 服务，您只需几步注册即可轻松体验 EMQX 提供的 MQTT 消息服务，欢迎前往 [EMQX Cloud 门户](https://cloud.emqx.com/)页面免费试用。

:::

## 在新的 Linux 主机上快速安装

脚本安装 DEB 或 RPM 软件包，不会添加 EMQX 软件仓库。如需通过 APT 或 DNF 管理后续更新，请跳过脚本，按照 [Debian](./install-debian.md)、[Ubuntu](./install-ubuntu.md) 或 [RHEL 和 Amazon Linux](./install-rhel.md) 的说明配置签名软件仓库。如果主机已安装 EMQX，脚本会停止运行。请参见[升级指南](./rolling-upgrades.md)。

请在支持的 Linux 主机上安装 Bash 和 `curl`，并确保您具有 root 或 `sudo` 权限。脚本会检测操作系统和 CPU 架构，并在安装前验证软件包的 SHA-256 校验和。

1. 安装 EMQX 企业版 `@EE_VERSION@`。

   ```bash
   curl -fsSL https://packages.emqx.cn/repo/install.sh | EMQX_REGION=cn EMQX_VERSION=@EE_VERSION@ bash
   ```

2. 启动 EMQX，确认节点正在运行。

   ```bash
   sudo systemctl start emqx
   sudo emqx ctl status
   ```

## 其他安装方式

**[通过 Docker 运行](./install-docker.md)**

使用官方 Docker 镜像快速安装和运行 EMQX 企业版，并使用 Docker Compose 实现集群搭建。

**[在 Debian 上安装](./install-debian.md)**

在 Debian 上通过 APT 安装，或下载 DEB 软件包或 `.tar.gz` 压缩包进行安装。

**[在 Ubuntu 上安装](./install-ubuntu.md)**

在 Ubuntu 上通过 APT 安装，或下载 DEB 软件包或 `.tar.gz` 压缩包进行安装。

**[在 CentOS/RHEL 上安装](./install-rhel.md)**

在 RHEL 兼容系统或 Amazon Linux 2023 上通过 DNF 安装，或下载 RPM 软件包或 `.tar.gz` 压缩包进行安装。

**[在 macOS 上安装](./install-macOS.md)**

在 macOS 系统中下载 EMQX 企业版并使用 Zip 软件包安装。

**[Kubernetes 部署](https://docs.emqx.com/en/emqx-operator/latest/getting-started/getting-started.html)**

使用 EMQX Operator 部署 EMQX 企业版。

**[配置 License](./license.md)**

获取 EMQX 企业版 License，更新和设置 License。

## 使用 AI 助手安装 EMQX 企业版

如果您要私有部署 EMQX 企业版，可以在 ChatGPT 或 Codex 中使用 `emqx-enterprise-installer` Skill 获取分步指导。AI 助手会根据目标 EMQX 版本、操作系统、CPU 架构和安装方式提供指导。使用 Docker 或 Linux 软件包（DEB 或 RPM）部署时，AI 助手会参考目标版本的官方文档，帮助您选择安装包或镜像、在首次启动前完成配置、检查 License 并验证安装结果。

1. 下载或克隆 [EMQX 文档仓库](https://github.com/emqx/emqx-docs)，找到 `agent-skills/emqx-enterprise-installer` 目录。
2. 将 Skill 添加到您的 AI 助手。
   - 在 ChatGPT 中，如果工作区允许上传 Skill，请依次进入 **Plugins** -> **Skills** -> **Add** -> **Upload from your computer**，然后上传 `emqx-enterprise-installer`。如果使用 ZIP 压缩包，请将 `SKILL.md` 放在压缩包的根目录。参见 [ChatGPT Skills](https://help.openai.com/en/articles/20001066-skills-in-chatgpt)。
   - 如果使用 Codex，请将整个 `emqx-enterprise-installer` 目录复制到 `~/.agents/skills/`。参见 [Codex 加载本地 Skills 的位置](https://learn.chatgpt.com/docs/build-skills#where-codex-loads-local-skills)。
3. 在对话中，从 Skill 列表中选择 `emqx-enterprise-installer`，然后粘贴以下提示词。请根据您的部署环境调整 EMQX 版本、操作系统、CPU 架构和安装方式。

   > 请给出在 Ubuntu 24.04（ARM64）上用 Docker 运行 EMQX 企业版 6.3.3 单节点并验证启动成功的命令。
