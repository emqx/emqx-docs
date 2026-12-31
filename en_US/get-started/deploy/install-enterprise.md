# Install EMQX Enterprise

EMQX releases the corresponding Docker image and the installation packages for different operating systems or platforms in each release. You may click [here](https://www.emqx.com/en/try?product=enterprise) to download it.

:::tip

Besides the above deployment methods, you are also welcome to try our [EMQX Cloud](https://www.emqx.com/en/cloud), a fully managed MQTT service for IoT. You only need to [register for an account](https://accounts.emqx.com/signup?continue=https://cloud-intl.emqx.com/console/) before starting your MQTT services and connecting your IoT devices to any cloud with zero need for infrastructure maintenance.
:::

## Quick Install on a New Linux Host

The script installs a DEB or RPM package without adding an EMQX repository. To manage updates with APT or DNF, skip the script and follow the signed repository instructions for [Debian](./install-debian.md), [Ubuntu](./install-ubuntu.md) or [RHEL and Amazon Linux](./install-rhel.md). If EMQX is already installed, the script stops. Follow the [upgrade instructions](./rolling-upgrades.md).

On a supported Linux host, you need Bash, `curl` and root or `sudo` access. The script detects the operating system and CPU architecture and verifies the SHA-256 checksum before installing the package.

1. Install EMQX Enterprise `@EE_VERSION@`.

   ```bash
   curl -fsSL https://packages.emqx.io/repo/install.sh | EMQX_VERSION=@EE_VERSION@ bash
   ```

2. Start EMQX and check that the node is running.

   ```bash
   sudo systemctl start emqx
   sudo emqx ctl status
   ```

## Other Installation Methods

**[Install Using Docker](./install-docker.md)**

Use the official Docker image to install and run EMQX Enterprise and use Docker Compose to build an EMQX Cluster.

**[Install on Debian](./install-debian.md)**

Use APT or download a DEB or `.tar.gz` package for Debian.

**[Install on Ubuntu](./install-ubuntu.md)**

Use APT or download a DEB or `.tar.gz` package for Ubuntu.

**[Install on CentOS/RHEL](./install-rhel.md)**

Use DNF or download an RPM or `.tar.gz` package for RHEL-compatible systems and Amazon Linux 2023.

**[Install on macOS](./install-macOS.md)**

Install the EMQX Enterprise on macOS with a zip package.

**[Deploy on Kubernetes](https://docs.emqx.com/en/emqx-operator/latest/getting-started/getting-started.html)**

Use the EMQX Operator to deploy the EMQX Enterprise.

**[Work with License](./license.md)**

Apply for a license for EMQX Enterprise, and update and configure the license.

## Install EMQX Enterprise with an AI Assistant

Use the `emqx-enterprise-installer` skill in ChatGPT or Codex for step-by-step guidance on deploying self-managed EMQX Enterprise. The assistant tailors its guidance to your target EMQX version, operating system, CPU architecture, and installation method. For Docker or Linux package (DEB or RPM) deployments, it uses the official documentation for your target release to help you choose a package or image, configure EMQX before the first start, check the license, and verify the installation.

1. Download or clone the [EMQX documentation repository](https://github.com/emqx/emqx-docs) and locate the `agent-skills/emqx-enterprise-installer` folder.
2. Add the skill to your AI assistant.
   - In ChatGPT, if your workspace allows skill uploads, go to **Plugins** -> **Skills** -> **Add** -> **Upload from your computer** and upload `emqx-enterprise-installer`. If you use a ZIP archive, put `SKILL.md` at the root of the archive. See [Skills in ChatGPT](https://help.openai.com/en/articles/20001066-skills-in-chatgpt).
   - For Codex, copy the entire `emqx-enterprise-installer` folder into `~/.agents/skills/`. See [where Codex loads local skills](https://learn.chatgpt.com/docs/build-skills#where-codex-loads-local-skills).
3. In a chat, select `emqx-enterprise-installer` from the skill picker, then paste the following prompt. Adjust the EMQX version, operating system, CPU architecture, and installation method for your deployment.

   > Give me the commands to run a single node of EMQX Enterprise 6.3.3 in Docker on Ubuntu 24.04 (ARM64) and verify that it started successfully.
