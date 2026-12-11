# Install EMQX Enterprise

EMQX releases the corresponding Docker image and the installation packages for different operating systems or platforms in each release. You may click [here](https://www.emqx.com/en/try?product=enterprise) to download it.

:::tip

Besides the above deployment methods, you are also welcome to try our [EMQX Cloud](https://www.emqx.com/en/cloud), a fully managed MQTT service for IoT. You only need to [register for an account](https://accounts.emqx.com/signup?continue=https://cloud-intl.emqx.com/console/) before starting your MQTT services and connecting your IoT devices to any cloud with zero need for infrastructure maintenance.
:::

These pages provide instructions to install the EMQX Enterprise.

**[Install Using Docker](./install-docker.md)**

Use the official Docker image to install and run EMQX Enterprise and use Docker Compose to build an EMQX Cluster.

**[Install on Debian](./install-debian.md)**

Install the EMQX Enterprise on the Debian system with deb and tar.gz.

**[Install on Ubuntu](./install-ubuntu.md)**

Install the EMQX Enterprise on the Ubuntu system with deb and tar.gz.

**[Install on CentOS/RHEL](./install-rhel.md)**

Install the EMQX Enterprise on CentOS/RHEL system with rpm and tar.gz.

**[Install on macOS](./install-macOS.md)**

Install the EMQX Enterprise on macOS with a zip package.

**[Deploy on Kubernetes](https://docs.emqx.com/en/emqx-operator/latest/getting-started/getting-started.html)**

Use the EMQX Operator to deploy the EMQX Enterprise.

**[Work with License](./license.md)**

Apply for a license for EMQX Enterprise, and update and configure the license.

## Install EMQX Enterprise with an AI Assistant

Use the `emqx-enterprise-installer` skill in ChatGPT or Codex for step-by-step guidance on deploying self-managed EMQX Enterprise. The assistant tailors its guidance to your target EMQX version, operating system, CPU architecture, and installation method. For Docker or Linux package (DEB or RPM) deployments, it uses the official documentation for your target release to help you choose a package or image, configure EMQX before the first start, check the license, and verify the installation.

1. Download or clone the [EMQX documentation repository](https://github.com/emqx/emqx-docs) and locate the `agent-skills/chatgpt/emqx-enterprise-installer` folder.
2. Add the skill to your AI assistant.
   - In ChatGPT, if your workspace allows skill uploads, go to **Plugins** -> **Skills** -> **Add** -> **Upload from your computer** and upload `emqx-enterprise-installer`. If you use a ZIP archive, put `SKILL.md` at the root of the archive. See [Skills in ChatGPT](https://help.openai.com/en/articles/20001066-skills-in-chatgpt).
   - For Codex, copy the entire `emqx-enterprise-installer` folder into `~/.agents/skills/`. See [where Codex loads local skills](https://learn.chatgpt.com/docs/build-skills#where-codex-loads-local-skills).
3. In a chat, select `emqx-enterprise-installer` from the skill picker, then paste the following prompt. Adjust the EMQX version, operating system, CPU architecture, and installation method for your deployment.

   > Give me the commands to run a single node of EMQX Enterprise 6.3.3 in Docker on Ubuntu 24.04 (ARM64) and verify that it started successfully.
