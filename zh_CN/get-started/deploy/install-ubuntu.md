# 在 Ubuntu 上安装 EMQX

本页将指导您如何在 Ubuntu 系统中下载安装并启动 EMQX。

支持的 Ubuntu 版本：

- Ubuntu 26.04（EMQX 6.3.4 及以上）
- Ubuntu 24.04
- Ubuntu 22.04

::: tip
从 EMQX 6.3.0 开始，通过 APT 或 DEB 包安装的 EMQX 可使用与 Docker 镜像相同的 `/opt/emqx/...` 路径。路径映射参见[文件和目录](./install.md#文件和目录)。
:::

## 使用 APT 包管理器安装

如需通过 APT 安装和更新 EMQX，请使用 EMQX 企业版 v6 签名软件仓库。一次只启用一个 EMQX 主版本的软件仓库。如果已安装 EMQX，请参见[升级指南](./rolling-upgrades.md)。

1. 安装下载和导入签名密钥所需的工具。

   ```bash
   sudo apt-get update
   sudo apt-get install -y ca-certificates curl gpg
   ```

2. 将公钥保存到单独的 APT 密钥环中。

   ```bash
   sudo install -d -m 0755 /etc/apt/keyrings
   curl -fsSL https://packages.emqx.cn/repo/gpg.key | sudo gpg --dearmor --yes -o /etc/apt/keyrings/emqx-enterprise-keyring.gpg
   sudo chmod 0644 /etc/apt/keyrings/emqx-enterprise-keyring.gpg
   ```

3. 添加 v6 软件仓库。以下命令从 `/etc/os-release` 读取发行版代号，并指定仅在验证此仓库时使用该密钥。

   ```bash
   . /etc/os-release
   echo "deb [signed-by=/etc/apt/keyrings/emqx-enterprise-keyring.gpg] https://packages.emqx.cn/repo/apt/emqx-enterprise-v6 $VERSION_CODENAME main" | sudo tee /etc/apt/sources.list.d/emqx-enterprise-v6.list
   ```

4. 更新软件包列表并安装 EMQX 企业版 `@EE_VERSION@`。

   ```bash
   sudo apt-get update
   sudo apt-get install emqx-enterprise=@EE_VERSION@
   ```

5. 启动 EMQX，确认节点正在运行。

   ```bash
   sudo systemctl start emqx
   sudo emqx ctl status
   ```

## 手动安装软件包

EMQX 支持通过 `.deb` 软件包或 `.tar.gz` 压缩包进行安装。如希望在其他支持系统中进行安装，或体验其他版本，可前往 [EMQX 企业版下载页面](https://www.emqx.com/zh/downloads-and-install/enterprise)获取安装信息。

### 通过 deb 安装

1. 前往官方下载页面，选择 [Ubuntu 页签](https://www.emqx.com/zh/downloads-and-install/enterprise?os=Ubuntu)。
2. 选择要安装的 EMQX 版本，然后在**安装包类型**下拉列表中选择与 Ubuntu 版本和 CPU 架构匹配的 `deb` 安装包。
3. 点击下方的下载链接。您也可以参照命令行指导步骤进行下载与安装。

#### 启动 EMQX

启动为一个 systemd 服务：

```bash
sudo systemctl start emqx
```

::: tip
从 EMQX 6.3.0 开始，可在 `/etc/emqx/emqx.env` 中设置启动期环境变量，例如 `EMQX_SECURITY_PROFILE`。`emqx` 命令每次执行时都会加载该文件，包括以服务方式启动、前台启动以及运行 `emqx ctl` 时。软件包升级会保留对该文件的修改。修改启动期环境变量后，重启 EMQX 节点以使更改生效。参见[启动期环境变量](../../guides/configuration/configuration.md#启动期环境变量)。
:::

#### 卸载 EMQX

安装完成后，可通过如下命令卸载 EMQX：

```shell
sudo apt remove --purge emqx-enterprise
```

### 通过 tar.gz 安装

1. 前往官方下载页面，选择 [Ubuntu 页签](https://www.emqx.com/zh/downloads-and-install/enterprise?os=Ubuntu)。
2. 选择要安装的 EMQX 版本，然后在**安装包类型**下拉列表中选择与 Ubuntu 版本和 CPU 架构匹配的 `tar.gz` 安装包。
3. 点击下方的下载链接。您也可以参照命令行指导步骤进行下载与安装。

安装完成后，可通过如下命令启动 EMQX。

```bash
./emqx/bin/emqx foreground
```
